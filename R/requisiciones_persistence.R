# =============================================================================
# R/requisiciones_persistence.R
# Requisiciones (front E): what Compras sends Tesorería to pay, with its
# evidence, before it has a date. Data only; the screen is
# R/requisiciones_module.R.
#
# Every function takes client_id explicitly and fails closed without one.
# Every write goes through modificar_tabla(): it re-reads S3 strictly and
# applies this action's change to that fresh copy, so two sessions writing
# at once never drop each other's rows, and a failed read never becomes an
# empty table that overwrites the file. A failed save stop()s; the caller
# never announces it as done.
#
# Tables (one file each per client; none ever loses rows -- trash is a mark):
#   requisiciones.rds              one row per requisition
#   requisiciones_carpetas.rds     folders (left panel), optional budget
#   requisiciones_comentarios.rds  comments
#   requisiciones_leidos.rds       per user and requisition, read up to when
#   requisiciones_evidencia.rds    attachments and pasted tables (metadata);
#                                  the bytes live in <cliente>/adjuntos/...
#   requisiciones_historial.rds    what happened to each requisition
# Evidence and comments live in sibling tables, not in requisiciones.rds:
# the list reads one small table, there are no list columns for .normalize()
# to break, and two people adding evidence to the same requisition at once
# each add their own row instead of racing for one cell.
#
# The stage is deduced on read, never stored (requisiciones_vista_en(); the
# list and the approvals door are at REQ_ETAPAS below):
#   sin_provision · provisionada · por_pagar · en_agenda · pagada · papelera
# "pagada" comes only from etapa_de_provision_en(), i.e. a live confirmation
# in Bancos carrying the provision_id. Since CM35 a paid requisition stays in
# the list, read-only, with its confirmacion_id (incluir_pagadas = FALSE
# still hides them). Its trace is its id plus provision_id; its events
# (requisiciones_eventos()) are deduced from tables that only grow.
# =============================================================================

REQ_KEYS <- list(
  requisiciones = "requisiciones.rds",
  carpetas      = "requisiciones_carpetas.rds",
  comentarios   = "requisiciones_comentarios.rds",
  leidos        = "requisiciones_leidos.rds",
  evidencia     = "requisiciones_evidencia.rds",
  historial     = "requisiciones_historial.rds",
  aprobaciones  = "requisiciones_aprobaciones.rds",  # T138: the approval decisions
  etiquetas     = "requisiciones_etiquetas.rds"      # T138 F2: the A/B/C tags
)

# Stages, in order (CM35). Deduced on read, never stored -- two sessions can
# never overwrite one -- from the linked provision, the live Agenda and the
# live confirmations (requisiciones_vista_en()):
#   sin_provision  "Abierta": no live provision
#   provisionada   a provisional provision
#   por_pagar      the provision became an item, no pending Agenda row
#   en_agenda      a pending Agenda row carries its provision_id
#   pagada         a live confirmation carries its provision_id (stays listed)
#   papelera       "Cancelada": in the trash, restorable
# The codes are the ones the screen, the history and the tests already used;
# only the names changed ("Abierta", "Cancelada") and en_pago split in two.
#
# ── Approvals (T138, built on CM35's door) ─────────────────────────────────
# Four stages take the place of sin_provision when the client turned
# approvals on (group_config$req_aprobacion, Ajustes generales):
#     por_aprobar  created (or sent again), waiting for an approver
#     devuelta     the approver asks for a correction (comment required)
#     aprobada     approved: only now can a provision be linked (the server
#                  refuses it otherwise, requisicion_ligar_provision())
#     rechazada    closed, never payable (comment required)
# Deduced like the rest from a table of its own (requisiciones_aprobaciones,
# who decided what and when), never stored on the requisition: the last
# decision decides; none (or "reenviada") is por_aprobar. Nobody decides on
# their own requisition. .req_aprobacion_requerida() says which ones need
# it: switch on, created on or after its date, and not born linked to a
# provision (evidence for one treasury already made). The switch off leaves
# every stage exactly as before, except that a rejection stays (P5).
REQ_ETAPAS          <- c("por_aprobar", "devuelta", "aprobada", "sin_provision", "provisionada",
                         "por_pagar", "en_agenda", "pagada", "rechazada", "papelera")
REQ_ETAPAS_VISIBLES <- REQ_ETAPAS   # paid ones stay in the list (CM35, P5)
REQ_ETAPAS_APROBACION <- c("por_aprobar", "devuelta", "aprobada", "rechazada")
# The decisions, and the stage each one leads to.
REQ_DECISIONES <- c(aprobada = "aprobada", devuelta = "devuelta", rechazada = "rechazada",
                    reenviada = "por_aprobar")
# Changing one of these on an approved requisition sends it back to
# por_aprobar (T138 P2): what was approved is no longer what it says.
REQ_CAMPOS_APROBADOS <- c("monto", "moneda", "proveedor", "empresa")

# The switch, from group_config as read (a list, or NULL when there is no
# file). Anything that is not TRUE is off; a date that cannot be read is NA.
# T165 §3: `periodos`, the spans it was on (inicio/fin UTC, fin NA = still
# on), from req_aprobacion_periodos or, in a file without it, deduced, no
# migration: on with its date = one open period from it; on with no readable
# date = open since always (fail closed); off with a date = [desde, desde],
# empty (it was on, nothing known of when it went off: dev's case); never on
# = none. Saved ones come sorted. All of it inside, no helper or constant of
# its own: tests take .req_config_de alone (test_t95b2_req_pendientes).
.req_config_de <- function(cfg) {
  periodos_de <- function(p, activo, desde) {
    na <- as.POSIXct(NA, tz = "UTC")
    if (is.data.frame(p) && all(c("inicio", "fin") %in% names(p))) {
      ini <- tryCatch(as.POSIXct(p$inicio, tz = "UTC"), error = function(e) NULL)
      fin <- tryCatch(as.POSIXct(p$fin, tz = "UTC"), error = function(e) NULL)
      if (!is.null(ini) && !is.null(fin) && length(ini) == length(fin)) {
        o <- order(ini)[!is.na(ini[order(ini)])]
        return(data.frame(inicio = ini[o], fin = fin[o]))
      }
    }
    if (isTRUE(activo)) return(data.frame(inicio = if (is.na(desde)) as.POSIXct("1900-01-01", tz = "UTC") else desde, fin = na))
    if (!is.na(desde)) return(data.frame(inicio = desde, fin = desde))
    data.frame(inicio = as.POSIXct(character(), tz = "UTC"), fin = as.POSIXct(character(), tz = "UTC"))
  }
  if (is.list(cfg) && !is.null(cfg[["activo"]]) && !is.null(cfg[["desde"]]) && is.null(cfg[["req_aprobacion"]])) {
    if (is.null(cfg[["periodos"]])) cfg$periodos <- periodos_de(NULL, cfg$activo, cfg$desde)
    return(cfg)                                     # already resolved
  }
  # [[ ]], never $: `$` matches partially (req_aprobacion -> req_aprobacion_desde).
  activo <- is.list(cfg) && length(cfg[["req_aprobacion"]]) && isTRUE(cfg[["req_aprobacion"]][[1]])   # only a logical TRUE
  desde <- as.POSIXct(NA, tz = "UTC")
  if (is.list(cfg) && length(cfg[["req_aprobacion_desde"]]))
    desde <- tryCatch(as.POSIXct(cfg[["req_aprobacion_desde"]][[1]], tz = "UTC"), error = function(e) desde)
  list(activo = activo, desde = desde,
       periodos = periodos_de(if (is.list(cfg)) cfg[["req_aprobacion_periodos"]], activo, desde))
}

# T165 §3: what a group_config save writes as periods. `fresco` is S3's copy
# (inside modificar_group_config(), after .group_config_fecha_aprobacion()):
# turning it on opens a period at `ahora`, turning it off closes the open
# one; no flip leaves S3's field as it is (a deduced one stays deduced).
.req_periodos_actualizar <- function(nuevo, fresco, ahora = Sys.time()) {
  p <- .req_config_de(fresco)$periodos
  on <- length(nuevo[["req_aprobacion"]]) && isTRUE(nuevo[["req_aprobacion"]][[1]])
  abierto <- nrow(p) > 0L && is.na(p$fin[nrow(p)])
  if (on == abierto) return(nuevo)
  ahora <- as.POSIXct(ahora, tz = "UTC")
  if (on) p <- rbind(p, data.frame(inicio = ahora, fin = as.POSIXct(NA, tz = "UTC")))
  else p$fin[nrow(p)] <- ahora
  nuevo[["req_aprobacion_periodos"]] <- p
  nuevo
}

# Strict: group_config as S3 holds it now (no file = off); stop() when it
# cannot be read, so the door never opens on a failed read.
.req_config <- function(cid) {
  cfg <- .s3_leer_para_escribir(S3_KEYS$group_config, cid)
  if (!is.null(cfg) && !is.list(cfg)) stop("[requisiciones] group_config is not a list", call. = FALSE)
  .req_config_de(cfg)
}

# Which requisitions need an approval. Pure, vectorized. Switch on and its
# date unreadable: every one does (fail closed). T165 §3: only those created
# inside a period it was on (what was born with no control is never blocked
# afterwards; what was born under it and still waits asks again when it is
# turned back on).
.req_aprobacion_requerida <- function(reqs, cfg = NULL) {
  n <- NROW(reqs)
  if (!n) return(logical())
  cfg <- .req_config_de(cfg)
  if (!isTRUE(cfg$activo)) return(rep(FALSE, n))
  creado <- as.POSIXct(reqs$creado, tz = "UTC")
  p <- cfg$periodos
  despues <- is.na(creado) & is.na(cfg$desde)        # no date at all: as before (fail closed)
  for (k in seq_len(NROW(p)))
    despues <- despues | (!is.na(creado) & creado >= p$inicio[k] & (is.na(p$fin[k]) | creado < p$fin[k]))
  ligada_en <- as.POSIXct(reqs$ligada_en, tz = "UTC")
  nacio_ligada <- !is.na(ligada_en) & !is.na(creado) & ligada_en <= creado
  despues & !nacio_ligada
}

# Row index (in `aprob`) of each requisition's last decision, NA without one.
# Last = the newest `en`; a tie keeps the file's order.
.req_ultima_decision_i <- function(aprob, ids) {
  out <- rep(NA_integer_, length(ids))
  if (!is.data.frame(aprob) || !nrow(aprob) || !length(ids)) return(out)
  ok <- which(aprob$decision %in% names(REQ_DECISIONES) & !is.na(aprob$requisicion_id))
  if (!length(ok)) return(out)
  o <- ok[order(aprob$requisicion_id[ok], as.numeric(aprob$en[ok]), ok, method = "radix")]
  ult <- o[!duplicated(aprob$requisicion_id[o], fromLast = TRUE)]
  ult[match(ids, aprob$requisicion_id[ult])]
}

# Each requisition's approval stage (REQ_ETAPAS_APROBACION), NA when it needs
# none. Pure. A rejection stays even with the switch off (P5).
requisiciones_aprobacion_en <- function(reqs, aprob = NULL, cfg = NULL) {
  n <- NROW(reqs)
  out <- rep(NA_character_, n)
  if (!n) return(out)
  req <- .req_aprobacion_requerida(reqs, cfg)
  i <- .req_ultima_decision_i(aprob, reqs$id)
  ult <- if (is.data.frame(aprob) && nrow(aprob)) aprob$decision[i] else rep(NA_character_, n)
  out[req] <- ifelse(is.na(ult[req]), "por_aprobar", unname(REQ_DECISIONES[ult[req]]))
  out[!req & ult %in% "rechazada"] <- "rechazada"
  out
}

REQ_MAX_TITULO     <- 200L
REQ_MAX_NOTAS      <- 2000L
REQ_MAX_COMENTARIO <- 2000L
REQ_COLOR_DEFECTO  <- "#607d8b"
.REQ_TZ            <- "America/Mexico_City"

.req_t0 <- function() as.POSIXct(character(), tz = "UTC")

.schema_requisiciones <- function() tibble::tibble(
  id              = character(),
  folio           = character(),   # REQ-AAAA-0001, assigned on the fresh table
  titulo          = character(),
  empresa         = character(),
  proveedor       = character(),
  monto           = numeric(),     # estimate; the shown amount is deduced
  moneda          = character(),
  notas           = character(),
  prioridad       = integer(),     # 1-10, optional; 10 = highest
  carpeta_id      = character(),
  creado_por      = character(),
  creado          = .req_t0(),
  actualizado_por = character(),
  actualizado     = .req_t0(),
  provision_id    = character(),   # FK to pasivos_provisions; NA = sin provisión
  ligada_por      = character(),
  ligada_en       = .req_t0(),
  papelera_por    = character(),
  papelera_en     = .req_t0()
)

.schema_req_carpetas <- function() tibble::tibble(
  id           = character(),
  padre_id     = character(),      # T61: parent folder id; NA = top level
  empresas     = character(),      # T61: JSON array of company ids; NA = every company
  nombre       = character(),
  color        = character(),      # #rrggbb
  presupuesto  = numeric(),        # optional estimated budget (costing a project)
  moneda       = character(),
  creado_por   = character(),
  creado       = .req_t0(),
  movido_por   = character(),      # T61: who last moved it, and when
  movido       = .req_t0(),
  papelera_por = character(),
  papelera_en  = .req_t0()
)

.schema_req_comentarios <- function() tibble::tibble(
  id             = character(),
  requisicion_id = character(),
  autor          = character(),
  creado         = .req_t0(),
  texto          = character()
)

.schema_req_leidos <- function() tibble::tibble(
  id             = character(),    # "<usuario>|<requisicion_id>"
  usuario        = character(),
  requisicion_id = character(),
  leido_hasta    = .req_t0()
)

.schema_req_evidencia <- function() tibble::tibble(
  id               = character(),
  requisicion_id   = character(),
  tipo             = character(),  # "adjunto" | "tabla"
  nombre           = character(),  # original file name, shown only (escaped)
  titulo           = character(),  # pasted table title
  ext              = character(),  # stored format: png jpg pdf xlsx json
  mime             = character(),
  es_imagen        = logical(),
  tamano           = numeric(),    # bytes stored
  ancho            = integer(),
  alto             = integer(),
  llave            = character(),  # full S3 key, built by .adj_llave()
  filas            = integer(),    # pasted table: rows kept
  columnas         = integer(),
  filas_pegadas    = integer(),    # rows/cols that were pasted (before the trim)
  columnas_pegadas = integer(),
  encabezado       = logical(),    # first row is a header
  creado_por       = character(),
  creado           = .req_t0(),
  papelera_por     = character(),
  papelera_en      = .req_t0()
)

.schema_req_historial <- function() tibble::tibble(
  id             = character(),
  requisicion_id = character(),
  accion         = character(),    # creada editada movida papelera restaurada ligada
                                   # comentario evidencia evidencia_papelera evidencia_restaurada
  detalle        = character(),
  por            = character(),
  en             = .req_t0()
)

# T138 F2: the tags A / B / C, the same three as the invoices (HD_ETIQUETAS,
# R/hd_columnas.R; a test keeps both lists equal -- this file never reads that
# one at load time). One row per change, never edited: the current tag is the
# last row (`etiqueta` NA = taken off). The row's `en` is the moment it was
# put, the key of F3's delayed email.
REQ_ETIQUETAS <- c("urgent", "both", "important")
.schema_req_etiquetas <- function() tibble::tibble(
  id             = character(),
  requisicion_id = character(),
  etiqueta       = character(),    # REQ_ETIQUETAS, or NA = taken off
  por            = character(),
  en             = .req_t0()
)

# T138: one row per decision, never edited (the table only grows).
.schema_req_aprobaciones <- function() tibble::tibble(
  id             = character(),
  requisicion_id = character(),
  decision       = character(),    # names(REQ_DECISIONES)
  comentario     = character(),    # required on devuelta and rechazada
  motivo         = character(),    # NA, or "cambio:<fields>" (P2: sent back by an edit)
  por            = character(),
  en             = .req_t0()
)

.REQ_SCHEMAS <- list(
  requisiciones = .schema_requisiciones, carpetas = .schema_req_carpetas,
  comentarios = .schema_req_comentarios, leidos = .schema_req_leidos,
  evidencia = .schema_req_evidencia, historial = .schema_req_historial,
  aprobaciones = .schema_req_aprobaciones, etiquetas = .schema_req_etiquetas)

# ── Helpers ──────────────────────────────────────────────────────────────────

.req_cid <- function(client_id) {
  cid <- tolower(trimws(client_id %||% ""))
  if (length(cid) != 1L || is.na(cid) || !nzchar(cid))
    stop("[requisiciones] client_id es obligatorio", call. = FALSE)
  cid
}

.req_ahora <- function() as.POSIXct(Sys.time(), tz = "UTC")
.req_hoy   <- function() as.Date(format(Sys.time(), tz = .REQ_TZ))

# Strict read: the table as S3 holds it now, the empty schema only when S3
# says the file does not exist, stop() when it could not be read.
.req_leer <- function(tabla, cid) {
  df <- leer_tabla_para_escribir(REQ_KEYS[[tabla]], cid, .REQ_SCHEMAS[[tabla]])
  if (identical(tabla, "requisiciones")) .req_recordar_reqs(cid, df)
  df
}

# T72: every write keeps, row by row (by id), what it changed -- read right
# after it by .req_log(), which files it in app_audit (the Actividad log).
# Requisiciones only wrote its own requisiciones_historial.rds, which no
# Actividad screen reads, and its folders left no trace at all.
.req_ultimo <- new.env(parent = emptyenv())
.req_modificar <- function(tabla, cid, cambio) {
  antes <- NULL; despues <- NULL
  .req_ultimo$cambio <- NULL
  res <- modificar_tabla(REQ_KEYS[[tabla]], cid, .REQ_SCHEMAS[[tabla]], function(df) {
    antes <<- df; despues <<- cambio(df); despues
  })
  .req_ultimo$cambio <- tryCatch(.req_diferencia(antes, despues), error = function(e) NULL)
  .req_ultimo$tabla  <- tabla
  if (identical(tabla, "requisiciones")) .req_recordar_reqs(cid, despues)
  invisible(res)
}

# T156: folio and title of the requisitions just read or written, per
# client, so a log line can say WHICH requisition without another S3 read.
# Only trusted for REQ_FOLIOS_VIGENCIA_S; older or missing ids = read again.
.REQ_FOLIOS_VIGENCIA_S <- 120
.req_recordar_reqs <- function(cid, df) {
  if (is.data.frame(df) && all(c("id", "folio", "titulo") %in% names(df)) && length(cid) == 1L && !is.na(cid))
    .req_ultimo$reqs[[cid]] <- list(df = df[, c("id", "folio", "titulo"), drop = FALSE], en = Sys.time())
  invisible(df)
}
.req_folios <- function(cid, ids) {
  ids <- unique(as.character(ids[!is.na(ids)]))
  if (!length(ids)) return(NULL)
  m <- .req_ultimo$reqs[[cid]]
  fresca <- !is.null(m) && as.numeric(difftime(Sys.time(), m$en, units = "secs")) < .REQ_FOLIOS_VIGENCIA_S &&
    all(ids %in% m$df$id)
  df <- if (fresca) m$df else tryCatch(.req_leer("requisiciones", cid), error = function(e) NULL)
  if (!is.data.frame(df)) return(NULL)
  i <- match(ids, as.character(df$id)); i <- i[!is.na(i)]
  if (!length(i)) return(NULL)
  data.frame(id = as.character(df$id[i]), folio = as.character(df$folio[i]),
             titulo = as.character(df$titulo[i]), stringsAsFactors = FALSE)
}
# "REQ-2026-0012 «Pago de renta», REQ-2026-0013 «…» y 2 más".
.REQ_REF_MAX <- 3L
.REQ_REF_TITULO_MAX <- 60L
.req_ref <- function(f) {
  if (is.null(f) || !nrow(f)) return("")
  tit <- ifelse(!is.na(f$titulo) & nchar(f$titulo) > .REQ_REF_TITULO_MAX,
                paste0(substr(f$titulo, 1L, .REQ_REF_TITULO_MAX), "\u2026"), f$titulo)
  uno <- ifelse(is.na(tit) | !nzchar(tit), f$folio, paste0(f$folio, " \u00ab", tit, "\u00bb"))
  uno <- uno[!is.na(uno)]
  if (!length(uno)) return("")
  if (length(uno) <= .REQ_REF_MAX) return(paste(uno, collapse = ", "))
  paste0(paste(uno[seq_len(.REQ_REF_MAX)], collapse = ", "),
         tr("requisiciones.log.y_mas", n = as.character(length(uno) - .REQ_REF_MAX)))
}

# What changed between two versions of a table, by id, capped so that one
# entry stays small: list(n = c(nuevas, cambiadas, quitadas), nuevas = whole
# new rows, cambiadas = {id: {col: {antes, despues}}}, quitadas = ids).
.REQ_LOG_MAX_FILAS <- 50L
.REQ_LOG_MAX_CHARS <- 300L
.req_diferencia <- function(antes, despues) {
  if (!is.data.frame(antes) || !is.data.frame(despues) || !"id" %in% names(despues)) return(NULL)
  corta <- function(v) {
    if (is.null(v) || !length(v)) return(NULL)
    if (inherits(v, "POSIXct")) return(format(v, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
    if (is.character(v) && !is.na(v) && nchar(v) > .REQ_LOG_MAX_CHARS) return(paste0(substr(v, 1L, .REQ_LOG_MAX_CHARS), "\u2026"))
    v
  }
  igual <- function(a, b) identical(a, b) || (length(a) == 1L && length(b) == 1L && is.na(a) && is.na(b))
  ids_a <- as.character(antes$id); ids_d <- as.character(despues$id)
  nuevas <- setdiff(ids_d, ids_a); quitadas <- setdiff(ids_a, ids_d)
  cols <- intersect(names(despues), names(antes))
  cambiadas <- list(); n_camb <- 0L
  for (k in intersect(ids_d, ids_a)) {
    ia <- match(k, ids_a); id <- match(k, ids_d); d <- list()
    for (cl in cols) {
      a <- antes[[cl]][ia]; b <- despues[[cl]][id]
      if (!igual(a, b)) d[[cl]] <- list(antes = corta(a), despues = corta(b))
    }
    if (length(d)) { n_camb <- n_camb + 1L; if (length(cambiadas) < .REQ_LOG_MAX_FILAS) cambiadas[[k]] <- d }
  }
  fila <- function(i) lapply(as.list(despues[i, , drop = FALSE]), function(v) corta(v[[1]]))
  list(n = c(nuevas = length(nuevas), cambiadas = n_camb, quitadas = length(quitadas)),
       nuevas = lapply(utils::head(match(nuevas, ids_d), .REQ_LOG_MAX_FILAS), fila),
       cambiadas = cambiadas, quitadas = utils::head(quitadas, .REQ_LOG_MAX_FILAS))
}

# The acting user's own client, for a writer's home = (staff jumping in).
# NULL when the session has none (a fixture's shared): the client itself.
.req_home_de <- function(shared) tryCatch(shared$home_client_id(), error = function(e) NULL)

# Files the last write in the Actividad log (module "requisiciones"), after
# it succeeded; never turns a saved action into a failure. Nothing changed
# (modificar_tabla wrote nothing) = nothing logged. home: the actor's own
# client (staff jumping in); NULL = the client itself (a client's own user).
#
# T156: the description names the requisitions (folio «título», up to 3,
# "y N más") and the metadata carries `folios`. `extra`: more metadata (a
# decision's etapa_antes / etapa_despues / comentario). `desc`: more
# placeholders for the description. `forzar`: log even without a table
# change of its own (the link made while creating, a refused attempt).
.req_log <- function(cid, accion, por, ids, detalle = NA_character_, home = NULL,
                     extra = NULL, desc = NULL, forzar = FALSE) {
  cambio <- .req_ultimo$cambio; tabla <- .req_ultimo$tabla
  .req_ultimo$cambio <- NULL
  if (!isTRUE(forzar) && (is.null(cambio) || !sum(cambio$n))) return(invisible(FALSE))
  if (isTRUE(forzar) && (is.null(cambio) || !sum(cambio$n))) { cambio <- NULL; tabla <- NULL }
  ids <- as.character(ids %||% character())
  f <- if (!grepl("carpeta", accion, fixed = TRUE))
    tryCatch(.req_folios(cid, ids), error = function(e) NULL)
  ref <- tryCatch(.req_ref(f), error = function(e) "")
  tryCatch(log_action(
    user        = por %||% NA_character_,
    module      = "requisiciones",
    action      = accion,
    description = do.call(tr, c(list(paste0("requisiciones.log.", accion), n = as.character(length(ids)),
                                     detalle = if (length(detalle) != 1L || is.na(detalle)) "" else as.character(detalle),
                                     ref = ref), desc)),
    target_id   = paste(ids, collapse = ","),
    metadata    = c(list(tabla = tabla, ids = as.list(ids), detalle = detalle,
                         folios = if (is.null(f)) list() else as.list(f$folio)),
                    extra, list(cambio = cambio)),
    client_id             = cid,
    viewer_home_client_id = home %||% cid),
    error = function(e) message("[requisiciones] log_action fall\u00f3 (", accion, "): ", conditionMessage(e)))
  invisible(TRUE)
}

# T156: one event = its Actividad log entry and its history rows, written
# together, same action, author and moment. Called right after the write
# (the log reads that write's change). A log failure only leaves a message;
# the history keeps its own (.req_historial). Returns the history ids.
.req_evento <- function(cid, accion, por, ids, detalle = NA_character_, home = NULL,
                        historial = NULL, detalle_historial = detalle,
                        extra = NULL, desc = NULL, forzar = FALSE) {
  tryCatch(.req_log(cid, accion, por, ids, detalle, home, extra = extra, desc = desc, forzar = forzar),
           error = function(e) message("[requisiciones] log fall\u00f3 (", accion, "): ", conditionMessage(e)))
  .req_ultimo$cambio <- NULL
  if (is.null(historial) || !length(ids)) return(invisible(character(0)))
  .req_historial(cid, ids, historial, por, detalle_historial)
}

.req_txt <- function(x) {
  x <- if (is.null(x) || !length(x)) NA_character_ else as.character(x[[1]])
  if (is.na(x)) return(NA_character_)
  x <- trimws(gsub("[\u0001-\u0008\u000B\u000C\u000E-\u001F\u007F]", "", x))
  if (!nzchar(x)) NA_character_ else x
}

# Optional amount: NA, or a finite number >= 0.
.req_monto <- function(x, clave) {
  if (is.null(x) || !length(x) || (length(x) == 1L && (is.na(x) || identical(trimws(as.character(x)), ""))))
    return(NA_real_)
  v <- suppressWarnings(as.numeric(x[[1]]))
  if (is.na(v) || !is.finite(v) || v < 0) .req_error(clave)
  v
}

.req_prioridad <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[[1]]) || identical(trimws(as.character(x[[1]])), ""))
    return(NA_integer_)
  v <- suppressWarnings(as.numeric(x[[1]]))
  if (is.na(v) || v != round(v) || v < 1 || v > 10) .req_error("requisiciones.error.prioridad")
  as.integer(v)
}

.req_moneda <- function(x) {
  m <- toupper(.req_txt(x) %||% NA_character_)
  if (is.na(m)) return(NA_character_)
  if (!grepl("^[A-Z]{3}$", m)) .req_error("requisiciones.error.moneda")
  m
}

# Validated fields of a requisition. `parcial` = an edit: only the fields
# present in `datos` are checked and returned.
.REQ_EDITABLES <- c("titulo", "empresa", "proveedor", "monto", "moneda", "notas", "prioridad", "carpeta_id")

.req_validar <- function(datos, parcial = FALSE) {
  datos <- as.list(datos)
  campos <- if (parcial) intersect(names(datos), .REQ_EDITABLES) else .REQ_EDITABLES
  out <- list()
  for (k in campos) {
    v <- datos[[k]]
    out[[k]] <- switch(k,
      titulo = {
        t <- .req_txt(v)
        if (is.na(t) || nchar(t) > REQ_MAX_TITULO) .req_error("requisiciones.error.titulo", max = REQ_MAX_TITULO)
        t
      },
      empresa = {
        t <- .req_txt(v)
        if (is.na(t) || nchar(t) > 100L) .req_error("requisiciones.error.empresa")
        t
      },
      proveedor = {
        t <- .req_txt(v)
        if (!is.na(t) && nchar(t) > REQ_MAX_TITULO) .req_error("requisiciones.error.proveedor", max = REQ_MAX_TITULO)
        t
      },
      monto     = .req_monto(v, "requisiciones.error.monto"),
      moneda    = .req_moneda(v),
      notas     = {
        t <- if (is.null(v) || !length(v) || is.na(v[[1]])) NA_character_ else as.character(v[[1]])
        if (!is.na(t)) { t <- gsub("[\u0001-\u0008\u000B\u000C\u000E-\u001F\u007F]", "", t); if (!nzchar(trimws(t))) t <- NA_character_ }
        if (!is.na(t) && nchar(t) > REQ_MAX_NOTAS) .req_error("requisiciones.error.notas", max = REQ_MAX_NOTAS)
        t
      },
      prioridad  = .req_prioridad(v),
      carpeta_id = .req_txt(v))
  }
  # An amount needs its currency (a currency alone is harmless).
  if ("monto" %in% names(out) && !is.na(out$monto) &&
      is.na(out$moneda %||% datos$moneda_actual %||% NA_character_))
    .req_error("requisiciones.error.moneda")
  out
}

.req_fila <- function(df, id) {
  i <- which(df$id == id)
  if (!length(i)) .req_error("requisiciones.error.no_existe")
  i[1]
}

# ── Empresa contra carpeta (T61, Luis) ───────────────────────────────────────
# A requisition's company is one of its folder's (General, carpeta_id NA, has
# every company). Compared by company id (empresa_id_de(),
# R/empresas_identidad.R), never by text. With no company in the catalog
# there is nothing to compare against: only the folder is checked, as before.

# The client's company catalog, strict.
.req_empresas <- function(cid) leer_tabla_para_escribir(S3_KEYS$empresas, cid, .schema_empresas)

.req_catalogo_vacio <- function(empresas) !any(!(empresas$deleted %in% TRUE) & !is.na(empresas$id))

# TRUE where company `emp_id` is one of folder `carpeta_id`'s (on a tree).
.req_empresa_cabe <- function(emp_id, carpeta_id, arbol, empresas) {
  vapply(seq_along(emp_id), function(k) {
    if (is.na(carpeta_id[k])) return(TRUE)
    j <- match(carpeta_id[k], arbol$id)
    if (is.na(j)) return(TRUE)            # its folder is gone: shown in General
    e <- .req_carpeta_empresas(arbol$empresas[j], existentes = empresas$id)
    is.null(e) || emp_id[k] %in% e
  }, logical(1))
}

# The folder must be live and the company one of its own. `carpetas` is the
# folder table as just read. Returns the text to store: the company's current
# initials (one format, whatever the text was), or the text itself with an
# empty catalog.
.req_empresa_en_carpeta <- function(texto, carpeta_id, carpetas, empresas) {
  a <- requisiciones_carpetas_arbol(carpetas)
  if (!is.na(carpeta_id) && !any(a$id == carpeta_id & !a$en_papelera)) .req_error("requisiciones.error.carpeta")
  if (.req_catalogo_vacio(empresas)) return(texto)
  id <- empresa_id_de(texto, empresas)
  if (is.na(id)) .req_error("requisiciones.error.empresa_no_reconocida")
  if (!.req_empresa_cabe(id, carpeta_id, a, empresas)) .req_error("requisiciones.error.empresa_fuera_carpeta")
  empresas$initials[match(id, empresas$id)]
}

# Liabilities, strict: a deleted one's provisional provisions are "borrada" (T18).
.req_liabs <- function(cid) leer_tabla_para_escribir(S3_KEYS$pasivos_liabilities, cid, .schema_pasivos_liability)

# Stage of the provision(s) behind requisitions, from strict reads.
.req_etapa_provision <- function(cid, provision_id) {
  provision_id <- as.character(provision_id)
  if (!length(provision_id) || all(is.na(provision_id))) return(rep(NA_character_, length(provision_id)))
  provs <- leer_tabla_para_escribir(S3_KEYS$pasivos_provisions, cid, .schema_pasivos_provision)
  conf  <- leer_tabla_para_escribir(S3_KEYS$bancos_confirmados, cid, .schema_bancos_confirmados)
  etapa_de_provision_en(provs, conf, provision_id, liabs = .req_liabs(cid))
}

# A requisition that can still be changed: exists, not paid, not in the trash.
.req_editable <- function(cid, id, permitir_papelera = FALSE) {
  reqs <- .req_leer("requisiciones", cid)
  fila <- reqs[.req_fila(reqs, id), , drop = FALSE]
  if (!is.na(fila$provision_id) && identical(.req_etapa_provision(cid, fila$provision_id), "pagada"))
    .req_error("requisiciones.error.pagada")
  if (!permitir_papelera && !is.na(fila$papelera_en)) .req_error("requisiciones.error.en_papelera")
  fila
}

# History rows. Written after the action itself succeeded; a failure here is
# logged, never turned into a failure of the action the user already saved.
.req_historial <- function(cid, requisicion_ids, accion, por, detalle = NA_character_) {
  if (!length(requisicion_ids)) return(invisible(FALSE))
  ahora <- .req_ahora()
  # The ids it wrote (T62: an event's id, and its aviso's clave, is built
  # from them); character(0) when the history could not be saved.
  ids <- vapply(seq_along(requisicion_ids), function(i) uuid::UUIDgenerate(), character(1))
  ok <- tryCatch({
    .req_modificar("historial", cid, function(df) dplyr::bind_rows(df, tibble::tibble(
      id = ids,
      requisicion_id = as.character(requisicion_ids), accion = accion,
      detalle = as.character(detalle), por = por %||% NA_character_, en = ahora)))
    TRUE
  }, error = function(e) {
    message("[requisiciones] historial no se guardó (", accion, "): ", conditionMessage(e)); FALSE })
  .req_ultimo$cambio <- NULL   # T156: a history write is never the next log's change
  invisible(if (ok) ids else character(0))
}

# Next folio for `anio` on the fresh table: REQ-AAAA-0001, -0002, ...
.req_siguiente_folio <- function(folios, anio) {
  pref <- paste0("REQ-", anio, "-")
  nums <- suppressWarnings(as.integer(sub(pref, "", folios[startsWith(folios %||% character(), pref)], fixed = TRUE)))
  sprintf("%s%04d", pref, max(c(0L, nums), na.rm = TRUE) + 1L)
}

# ── Requisiciones ────────────────────────────────────────────────────────────

# datos: list(titulo, empresa, proveedor, monto, moneda, notas, prioridad,
#             carpeta_id, provision_id). Returns list(id, folio).
# provision_id is for "Agregar evidencia a una provisión": the requisition is
# born linked; refused if another requisition already has that provision.
requisicion_crear <- function(client_id, datos, por, home = NULL) {
  cid <- .req_cid(client_id)
  v <- .req_validar(datos)
  provision_id <- .req_txt(datos$provision_id)
  if (!is.na(provision_id)) .req_provision_libre(cid, provision_id)
  empresas <- .req_empresas(cid)
  id <- uuid::UUIDgenerate(); ahora <- .req_ahora(); folio <- NA_character_
  .req_modificar("requisiciones", cid, function(df) {
    if (!is.na(provision_id) && any(df$provision_id %in% provision_id))
      .req_error("requisiciones.error.provision_ocupada")
    # T61: live folder and one of its companies, on the folder table as read now.
    v$empresa <<- .req_empresa_en_carpeta(v$empresa, v$carpeta_id, .req_leer("carpetas", cid), empresas)
    folio <<- .req_siguiente_folio(df$folio, format(ahora, "%Y", tz = .REQ_TZ))
    dplyr::bind_rows(df, tibble::tibble(
      id = id, folio = folio, titulo = v$titulo, empresa = v$empresa, proveedor = v$proveedor,
      monto = v$monto, moneda = v$moneda, notas = v$notas, prioridad = v$prioridad,
      carpeta_id = v$carpeta_id, creado_por = por, creado = ahora,
      actualizado_por = por, actualizado = ahora,
      provision_id = provision_id,
      ligada_por = if (is.na(provision_id)) NA_character_ else por,
      ligada_en = if (is.na(provision_id)) as.POSIXct(NA, tz = "UTC") else ahora))
  })
  # T165 §2: one that needs an approval leaves its por_aprobar row in the
  # Notificaciones queue (the job emails the approvers after NOTIF_ESPERA_MIN
  # if it still waits). Between the write and its log, like the tags' queue in
  # requisiciones_etiquetar (T72: the action logs after it writes). One read
  # of the switch, shared with the T138 notice. Never fails the creation.
  cfg <- tryCatch(.req_config(cid), error = function(e) NULL)
  nace <- tibble::tibble(creado = ahora, ligada_en = if (is.na(provision_id)) as.POSIXct(NA, tz = "UTC") else ahora)
  if (isTRUE(tryCatch(.req_aprobacion_requerida(nace, cfg), error = function(e) FALSE)))
    tryCatch(.s3_modificar(NOTIF_PENDIENTES_KEY, cid, .schema_notif_pendientes, function(df)
               notif_cola_agregar_aprob(df, id, "por_aprobar", "alta", por, ahora)),
             error = function(e) message("[requisiciones] el correo de por aprobar no entró a la cola de Notificaciones"))
  h <- .req_evento(cid, "crear_requisicion", por, id, folio, home, historial = "creada")
  # T156: born linked = its link is an event of its own, in the log too.
  if (!is.na(provision_id))
    .req_evento(cid, "ligar_provision", por, id, provision_id, home, historial = "ligada",
                extra = list(provision_id = provision_id, al_crear = TRUE), forzar = TRUE)
  # After the write is in S3 (T62); a notice failing never fails the action.
  .req_publicar_evento(cid, id, h, "creada", por)
  .req_avisar_por_aprobar(cid, id, por, cfg)   # T138: to the approvers, when it needs one (never throws)
  tryCatch(avisos_actividad(cid, "crear_requisicion", por,
                            list(cuerpo = paste(folio, v$titulo, sep = " \u00b7 "), enlace = paste0("REQ:", id))),   # MÓVIL F3: opens this one
           error = function(e) message("[requisiciones] aviso de equipo (crear) no se publicó"))
  list(id = id, folio = folio)
}

# cambios: any of titulo, empresa, proveedor, monto, moneda, notas, prioridad,
# carpeta_id. Other names are ignored. Paid or trashed requisitions refuse.
requisicion_editar <- function(client_id, id, cambios, por, home = NULL) {
  cid <- .req_cid(client_id)
  actual <- .req_editable(cid, id)
  # T138: its approval stage, strictly (NA = it needs none). Rejected = closed (P5).
  ap <- requisiciones_aprobacion_en(actual, .req_leer("aprobaciones", cid), .req_config(cid))[1]
  if (ap %in% "rechazada") .req_error("requisiciones.error.rechazada")
  cambios <- as.list(cambios)
  if (!is.null(cambios$monto) && is.null(cambios$moneda)) cambios$moneda_actual <- actual$moneda
  v <- .req_validar(cambios, parcial = TRUE)
  if (!length(v)) return(invisible(FALSE))
  # T138 P2: an approved one (without a live provision) whose amount,
  # currency, supplier or company changes goes back to por_aprobar. Written
  # BEFORE the edit: if the edit then fails it is only waiting for an
  # approval again (fail closed), never approved with other data.
  if (ap %in% "aprobada") {
    difieren <- Filter(function(k) {
      a <- actual[[k]][1]; b <- v[[k]]
      !(identical(a, b) || (length(b) == 1L && is.na(a) && is.na(b)))
    }, intersect(names(v), REQ_CAMPOS_APROBADOS))
    sin_prov <- is.na(actual$provision_id) ||
      .req_etapa_provision(cid, actual$provision_id) %in% c(NA_character_, "borrada")
    if (length(difieren) && sin_prov)
      tryCatch(.req_decidir(cid, id, "reenviada", por, home = home, sistema = TRUE,
                            motivo = paste0("cambio:", paste(difieren, collapse = ","))),
               req_error = function(e) if (!identical(e$clave, "requisiciones.error.ya_decidida")) stop(e))
  }
  # T61: changing the company or the folder checks the pair; editing anything
  # else never forces a requisition already outside its folder to change.
  revisa <- any(c("empresa", "carpeta_id") %in% names(v))
  empresas <- if (revisa) .req_empresas(cid)
  ahora <- .req_ahora(); cambiados <- character()
  .req_modificar("requisiciones", cid, function(df) {
    cambiados <<- character()   # AWS1: cambio() may run again after a 412; only the run that was written counts
    i <- .req_fila(df, id)
    # Moving it to General without touching its company is always allowed:
    # General is the safe place, also for a company not recognized
    # (Coordinador, 2026-11-19). Its folder is still checked on the fresh table.
    a_general <- "carpeta_id" %in% names(v) && is.na(v$carpeta_id) && !("empresa" %in% names(v))
    if (revisa && !a_general) {
      emp <- .req_empresa_en_carpeta(v$empresa %||% df$empresa[i],
                                     if ("carpeta_id" %in% names(v)) v$carpeta_id else df$carpeta_id[i],
                                     .req_leer("carpetas", cid), empresas)
      if ("empresa" %in% names(v)) v$empresa <- emp
    }
    for (k in names(v)) {
      antes <- df[[k]][i]
      if (!identical(antes, v[[k]]) && !(is.na(antes) && is.na(v[[k]]))) {
        df[[k]][i] <- v[[k]]; cambiados <<- c(cambiados, k)
      }
    }
    if (length(cambiados)) { df$actualizado_por[i] <- por; df$actualizado[i] <- ahora }
    df
  })
  if (length(cambiados))
    .req_evento(cid, "editar_requisicion", por, id, paste(cambiados, collapse = ","), home, historial = "editada")
  invisible(length(cambiados) > 0L)
}

# "Mover a carpeta…" on several rows; carpeta_id NA = no folder.
requisiciones_mover <- function(client_id, ids, carpeta_id, por, home = NULL) {
  cid <- .req_cid(client_id)
  carpeta_id <- .req_txt(carpeta_id)
  empresas <- .req_empresas(cid)
  ahora <- .req_ahora(); movidas <- character()
  .req_modificar("requisiciones", cid, function(df) {
    # %in% matches NA with NA, so this also covers "no folder".
    i <- which(df$id %in% ids & is.na(df$papelera_en) & !(df$carpeta_id %in% carpeta_id))
    # T61: every one must be of a company of the destination; if any is not,
    # none moves (the message says how many to correct first).
    a <- requisiciones_carpetas_arbol(.req_leer("carpetas", cid))
    if (!is.na(carpeta_id) && !any(a$id == carpeta_id & !a$en_papelera)) .req_error("requisiciones.error.carpeta")
    # General takes every requisition, a company not recognized included.
    if (length(i) && !is.na(carpeta_id) && !.req_catalogo_vacio(empresas)) {
      eid <- empresa_id_de(df$empresa[i], empresas)
      ok <- !is.na(eid) & .req_empresa_cabe(eid, rep(carpeta_id, length(i)), a, empresas)
      if (any(!ok)) .req_error("requisiciones.error.empresa_fuera_mover", n = sum(!ok))
    }
    df$carpeta_id[i] <- carpeta_id; df$actualizado_por[i] <- por; df$actualizado[i] <- ahora
    movidas <<- df$id[i]
    df
  })
  .req_evento(cid, "mover_requisiciones", por, movidas, carpeta_id, home, historial = "movida")
  invisible(movidas)
}

# Which of `filas` (requisition rows) this user may send to the trash:
# their own with can_trash_own_requisiciones, others' with
# can_trash_others_requisiciones. The screen still asks puede_o_avisa().
requisiciones_puede_papelera <- function(usuario, filas) {
  if (is.null(usuario) || !nrow(filas)) return(logical(nrow(filas)))
  propia <- tolower(filas$creado_por %||% "") == tolower(usuario$user %||% "")
  ifelse(propia, puede(usuario, "can_trash_own_requisiciones"),
                 puede(usuario, "can_trash_others_requisiciones"))
}

# Trash is a mark: the row, its evidence and comments stay.
requisiciones_papelera <- function(client_id, ids, por, home = NULL) {
  cid <- .req_cid(client_id); ahora <- .req_ahora(); hechas <- character()
  .req_modificar("requisiciones", cid, function(df) {
    i <- which(df$id %in% ids & is.na(df$papelera_en))
    df$papelera_por[i] <- por; df$papelera_en[i] <- ahora
    hechas <<- df$id[i]
    df
  })
  h <- .req_evento(cid, "papelera_requisiciones", por, hechas, home = home, historial = "papelera")
  .req_publicar_evento(cid, hechas, h, "papelera", por)   # after the write (T62)
  invisible(hechas)
}

requisiciones_restaurar <- function(client_id, ids, por, home = NULL) {
  cid <- .req_cid(client_id); hechas <- character()
  .req_modificar("requisiciones", cid, function(df) {
    i <- which(df$id %in% ids & !is.na(df$papelera_en))
    df$papelera_por[i] <- NA_character_; df$papelera_en[i] <- as.POSIXct(NA, tz = "UTC")
    hechas <<- df$id[i]
    df
  })
  h <- .req_evento(cid, "restaurar_requisiciones", por, hechas, home = home, historial = "restaurada")
  .req_publicar_evento(cid, hechas, h, "restaurada", por)   # after the write (T62)
  invisible(hechas)
}

# A provision may hold at most one requisition, and must exist and be alive.
.req_provision_libre <- function(cid, provision_id) {
  etapa <- .req_etapa_provision(cid, provision_id)
  if (is.na(etapa) || etapa == "borrada") .req_error("requisiciones.error.provision_no_existe")
  reqs <- .req_leer("requisiciones", cid)
  if (any(reqs$provision_id %in% provision_id)) .req_error("requisiciones.error.provision_ocupada")
  invisible(etapa)
}

# After "Crear provisión" saves: link the new provision. Refused if the
# requisition already has a live provision or another requisition holds it.
requisicion_ligar_provision <- function(client_id, id, provision_id, por, home = NULL) {
  cid <- .req_cid(client_id)
  provision_id <- .req_txt(provision_id)
  if (is.na(provision_id)) .req_error("requisiciones.error.provision_no_existe")
  actual <- .req_editable(cid, id)
  if (!is.na(actual$provision_id) &&
      !(.req_etapa_provision(cid, actual$provision_id) %in% c(NA_character_, "borrada")))
    .req_error("requisiciones.error.ya_ligada")
  .req_exigir_aprobada(cid, actual)   # T138: only an approved one (or one that needs no approval)
  .req_provision_libre(cid, provision_id)
  ahora <- .req_ahora()
  .req_modificar("requisiciones", cid, function(df) {
    i <- .req_fila(df, id)
    if (any(df$provision_id[-i] %in% provision_id)) .req_error("requisiciones.error.provision_ocupada")
    if (!identical(df$provision_id[i], actual$provision_id) && !(is.na(df$provision_id[i]) && is.na(actual$provision_id)))
      .req_error("requisiciones.error.ya_ligada")
    df$provision_id[i] <- provision_id; df$ligada_por[i] <- por; df$ligada_en[i] <- ahora
    df$actualizado_por[i] <- por; df$actualizado[i] <- ahora
    df
  })
  .req_evento(cid, "ligar_provision", por, id, provision_id, home, historial = "ligada",
              extra = list(provision_id = provision_id))
  invisible(TRUE)
}

# ── Aprobación (T138) ────────────────────────────────────────────────────────

# Refuses unless the requisition may get a provision: approved, or needing
# none (and not rejected, P5). Strict reads of the decisions and the switch,
# right before the caller writes; a failed read stop()s (the door stays shut).
.req_exigir_aprobada <- function(cid, fila) {
  ap <- requisiciones_aprobacion_en(fila, .req_leer("aprobaciones", cid), .req_config(cid))[1]
  if (!is.na(ap) && ap != "aprobada")
    .req_error("requisiciones.error.no_aprobada", etapa = requisiciones_etapa_nombre(ap))
  invisible(TRUE)
}

.REQ_DECISION_LOG <- c(aprobada = "aprobar_requisicion", devuelta = "devolver_requisicion",
                       rechazada = "rechazar_requisicion", reenviada = "reenviar_requisicion")

# One decision on one requisition, checked on the server:
#   - only on a requisition that needs an approval, alive, not paid, and
#     without a live provision;
#   - nobody approves, returns or rejects their own (separation of duties);
#     only its creator sends a returned one again;
#   - devuelta and rechazada carry a comment;
#   - on the decisions as S3 holds them NOW (inside modificar_tabla): two
#     approvers at once -> the first one wins, the second gets "ya_decidida"
#     and nothing is written.
# `sistema` = TRUE only for P2's automatic "reenviada" (an edit of an
# approved one), from aprobada instead of devuelta.
.req_decidir <- function(client_id, id, decision, por, comentario = NULL, home = NULL,
                         motivo = NA_character_, sistema = FALSE) {
  cid <- .req_cid(client_id)
  if (length(decision) != 1L || !decision %in% names(REQ_DECISIONES))
    stop("[requisiciones] decisión desconocida", call. = FALSE)
  quien <- .req_txt(por)
  if (is.na(quien)) .req_error("requisiciones.error.sin_usuario")
  com <- .req_txt(comentario)
  if (!is.na(com) && nchar(com) > REQ_MAX_COMENTARIO) .req_error("requisiciones.error.comentario", max = REQ_MAX_COMENTARIO)
  if (decision %in% c("devuelta", "rechazada") && is.na(com)) .req_error("requisiciones.error.comentario_obligatorio")
  fila <- .req_editable(cid, id)
  if (!is.na(fila$provision_id) &&
      !(.req_etapa_provision(cid, fila$provision_id) %in% c(NA_character_, "borrada")))
    .req_error("requisiciones.error.decision_con_provision")
  if (!isTRUE(.req_aprobacion_requerida(fila, .req_config(cid)))) .req_error("requisiciones.error.no_requiere")
  yo <- tolower(quien); suyo <- tolower(trimws(fila$creado_por %||% ""))
  if (decision != "reenviada" && identical(yo, suyo)) .req_error("requisiciones.error.propia")
  if (decision == "reenviada" && !isTRUE(sistema) && !identical(yo, suyo))
    .req_error("requisiciones.error.reenviar_solo_solicitante")
  desde <- if (decision != "reenviada") "por_aprobar" else if (isTRUE(sistema)) "aprobada" else "devuelta"
  aid <- uuid::UUIDgenerate(); ahora <- .req_ahora(); req_id <- as.character(id)
  .req_modificar("aprobaciones", cid, function(df) {
    i <- .req_ultima_decision_i(df, id)
    actual <- if (is.na(i)) "por_aprobar" else unname(REQ_DECISIONES[df$decision[i]])
    if (!identical(actual, desde))
      .req_error("requisiciones.error.ya_decidida", etapa = requisiciones_etapa_nombre(actual))
    # tibble() sees its own earlier columns: `id` there would be aid, so the
    # requisition's id goes in under another name.
    dplyr::bind_rows(df, tibble::tibble(
      id = aid, requisicion_id = req_id, decision = decision, comentario = com,
      motivo = as.character(motivo), por = quien, en = ahora))
  })
  # T165 §2: the step's row in the Notificaciones queue -- sent again: one more
  # por_aprobar round to the approvers; a decision: to its requester (the job
  # emails it after NOTIF_ESPERA_MIN if it still applies). Between the write
  # and its log, like the tags' queue (T72). Never fails the decision.
  tryCatch(.s3_modificar(NOTIF_PENDIENTES_KEY, cid, .schema_notif_pendientes, function(df)
             notif_cola_agregar_aprob(df, req_id, if (decision == "reenviada") "por_aprobar" else "decision", aid, quien, ahora)),
           error = function(e) message("[requisiciones] el correo de la decisión no entró a la cola de Notificaciones"))
  # T156: who decided (the entry's user), the stage before and after, the comment.
  hacia <- unname(REQ_DECISIONES[[decision]])
  .req_evento(cid, .REQ_DECISION_LOG[[decision]], quien, id, fila$folio, home,
              historial = decision, detalle_historial = if (is.na(com)) as.character(motivo) else com,
              extra = list(decision = decision, etapa_antes = desde, etapa_despues = hacia,
                           comentario = com, motivo = as.character(motivo), sistema = isTRUE(sistema)),
              desc = list(antes = requisiciones_etapa_nombre(desde), despues = requisiciones_etapa_nombre(hacia)))
  .req_publicar_decision(cid, fila, aid, decision, quien, com)   # after the write; never throws
  invisible(list(id = aid, decision = decision))
}

# T156: someone without the permission tried to decide (the screen hides
# the buttons; a forced input reaches the server). The module refuses it
# (puede_o_avisa) and leaves this trace; nothing else is written. Never throws.
requisicion_intento_rechazado <- function(client_id, id, decision, por, permiso, home = NULL) {
  tryCatch({
    cid <- .req_cid(client_id)
    id <- .req_txt(id)
    .req_ultimo$cambio <- NULL
    verbo <- tryCatch(tr(paste0("requisiciones.log.verbo.", decision)), error = function(e) decision)
    .req_log(cid, "intento_rechazado_requisicion", .req_txt(por), if (is.na(id)) character() else id,
             decision, home, forzar = TRUE,
             extra = list(decision = decision, permiso = permiso, resultado = "rechazado"),
             desc = list(accion = verbo))
  }, error = function(e) message("[requisiciones] intento rechazado sin log: ", conditionMessage(e)))
  invisible(FALSE)
}

# T156b: the per-session cap on refused attempts. `estado` is an environment
# owned by the caller's session (vistos = "id|decision" already logged,
# tope_escrito). Returns "escribir" (a new pair under the cap: log it),
# "repetido" (this pair is already logged), "tope" (the first new pair past
# the cap: log the one cap line) or "omitir" (past the cap: log nothing).
# T168: the counting is intento_tope() (R/permisos.R, shared with Usuarios);
# this only keeps Requisiciones' key (an absent id is "", only its first
# element counts) and its option.
requisicion_intento_tope <- function(estado, id, decision,
                                     n_max = getOption("hopdesk.req_intentos_tope", 20L)) {
  id <- if (length(id) && !is.na(id[1])) as.character(id[1]) else ""
  intento_tope(estado, c(id, decision), n_max)
}

# T156b: the one line when a session reaches the cap: the next refused
# attempts of this session are not logged. Never throws.
requisicion_intentos_tope_alcanzado <- function(client_id, por, n, home = NULL) {
  tryCatch({
    cid <- .req_cid(client_id)
    .req_ultimo$cambio <- NULL
    .req_log(cid, "intentos_tope_requisicion", .req_txt(por), character(), NA_character_, home, forzar = TRUE,
             extra = list(tope = as.integer(n), resultado = "tope"),
             desc = list(tope = as.character(n)))
  }, error = function(e) message("[requisiciones] tope de intentos sin log: ", conditionMessage(e)))
  invisible(FALSE)
}

requisicion_aprobar <- function(client_id, id, por, comentario = NULL, home = NULL)
  .req_decidir(client_id, id, "aprobada", por, comentario, home)
requisicion_devolver <- function(client_id, id, por, comentario, home = NULL)
  .req_decidir(client_id, id, "devuelta", por, comentario, home)
requisicion_rechazar <- function(client_id, id, por, comentario, home = NULL)
  .req_decidir(client_id, id, "rechazada", por, comentario, home)
requisicion_reenviar <- function(client_id, id, por, comentario = NULL, home = NULL)
  .req_decidir(client_id, id, "reenviada", por, comentario, home)

# A requisition's decisions, oldest first (the detail shows them).
requisicion_aprobaciones <- function(client_id, requisicion_id) {
  df <- .req_leer("aprobaciones", .req_cid(client_id))
  df <- df[df$requisicion_id %in% requisicion_id, , drop = FALSE]
  df[order(as.numeric(df$en), method = "radix"), , drop = FALSE]
}

# Who is told about approvals: live client users who may see requisitions
# (their own overrides and the client's settings), optionally only those
# who may approve, or only `quienes`; never `autor`. Pure. Not by their
# req_avisos preference: a request for approval is a task, a decision is
# the requester's answer (T138 P4).
req_aprobacion_destinatarios <- function(usuarios, config, autor = NULL, aprobadores = FALSE, quienes = NULL) {
  if (!is.data.frame(usuarios) || !nrow(usuarios)) return(character())
  col <- function(n, def) if (n %in% names(usuarios)) usuarios[[n]] else rep(def, nrow(usuarios))
  user <- tolower(trimws(as.character(col("username", NA_character_))))
  tier <- as.character(col("tier", NA_character_))
  perm <- as.character(col("permisos", "{}"))
  vivo <- !(col("deleted", FALSE) %in% TRUE) & !(col("activo", TRUE) %in% FALSE) &
    tier %in% niveles_cliente() & !is.na(user) & nzchar(user)
  if (!is.null(quienes)) vivo <- vivo & user %in% tolower(trimws(quienes))
  autor <- tolower(trimws(autor %||% ""))
  out <- character()
  for (i in which(vivo)) {
    if (identical(user[i], autor)) next
    u <- list(user = user[i], tier = tier[i],
              permisos = permisos_resueltos(tier[i], if (is.na(perm[i])) "{}" else perm[i], config))
    if (!puede(u, "can_view_requisiciones")) next
    if (isTRUE(aprobadores) && !puede(u, "can_approve_requisiciones")) next
    out <- c(out, user[i])
  }
  unique(out)
}

# T165 §4: who may approve in client `cid`, for the settings' switch -- the
# same rule as the approval notices (req_aprobacion_destinatarios). A named
# character: username = shown name. NULL = could not read (never "nobody":
# a failed read is not an empty table).
req_aprobadores <- function(cid) {
  lee <- tryCatch(list(u = .s3_leer_para_escribir(S3_KEYS$usuarios, cid),
                       c = .s3_leer_para_escribir(S3_KEYS$tiers_config, cid)), error = function(e) NULL)
  if (is.null(lee) || (!is.null(lee$u) && !is.data.frame(lee$u))) return(NULL)
  .req_aprobadores_de(lee$u, if (is.list(lee$c)) lee$c else NULL)
}
.req_aprobadores_de <- function(usuarios, config) {
  ids <- req_aprobacion_destinatarios(usuarios, config, aprobadores = TRUE)
  if (!length(ids)) return(stats::setNames(character(), character()))
  user <- tolower(trimws(as.character(usuarios$username)))
  nom  <- if ("display_name" %in% names(usuarios)) trimws(as.character(usuarios$display_name)) else rep(NA_character_, nrow(usuarios))
  vis  <- vapply(ids, function(u) { x <- nom[match(u, user)]; if (is.na(x) || !nzchar(x)) u else x }, character(1))
  stats::setNames(unname(vis), ids)
}
# What the switch may do with them: 0 approvers -> it cannot be turned ON
# (everything would wait for nobody); one that is on already can always be
# kept or turned off. NULL (unread) never blocks: it is what it was before.
.req_aprobacion_bloqueada <- function(aprobadores, encendida_antes, encender) {
  isTRUE(encender) && !isTRUE(encendida_antes) && !is.null(aprobadores) && !length(aprobadores)
}

# T165 §5: what waits for an approval right now (por aprobar or devuelta, not
# in the trash), to confirm turning approvals off: list(n, montos = the sum
# per currency, those with an amount). NULL = could not read (never "none").
req_aprobacion_pendientes <- function(cid)
  tryCatch(.req_aprobacion_pendientes_de(.req_leer("requisiciones", cid), .req_leer("aprobaciones", cid), .req_config(cid)),
           error = function(e) NULL)
.req_aprobacion_pendientes_de <- function(reqs, aprob, cfg) {
  if (!NROW(reqs)) return(list(n = 0L, montos = numeric()))
  et <- requisiciones_aprobacion_en(reqs, aprob, cfg)
  p <- reqs[et %in% c("por_aprobar", "devuelta") & is.na(reqs$papelera_en), , drop = FALSE]
  m <- p[!is.na(p$monto) & !is.na(p$moneda) & nzchar(p$moneda), , drop = FALSE]
  list(n = nrow(p), montos = if (nrow(m)) vapply(split(m$monto, m$moneda), sum, numeric(1)) else numeric())
}

.req_corto <- function(x) if (is.na(x)) NA_character_ else if (nchar(x) > 140L) paste0(substr(x, 1L, 140L), "\u2026") else x

# T138: "{usuario} pide aprobar {folio}" to the approvers, when the new
# requisition needs an approval. Its clave depends only on the requisition
# (created once), not on a history row that may have failed. Never throws.
# `cfg`: the switch as requisicion_crear read it (T165 §2: one read for the
# queue and this notice; NULL = unreadable = no notice).
.req_avisar_por_aprobar <- function(cid, id, por, cfg) {
  tryCatch({
    ctx <- .req_avisos_contexto(cid)
    fila <- ctx$reqs[ctx$reqs$id %in% id, , drop = FALSE]
    if (nrow(fila) && isTRUE(.req_aprobacion_requerida(fila[1, ], cfg))) {
      dest <- req_aprobacion_destinatarios(ctx$usuarios, ctx$config, autor = por, aprobadores = TRUE)
      .req_avisar(cid, ctx, id, por, paste("requisiciones", id, "por_aprobar", sep = "|"), "por_aprobar", dest = dest)
    }
    TRUE
  }, error = function(e) { message("[requisiciones] aviso de por aprobar no se publicó"); FALSE })
}

# A decision's notice. Its clave is the decision's event id
# (requisiciones_eventos_en(): "aprobaciones|<id>|<stage>"). Sent again ->
# to the approvers; a decision -> to the requester, with the comment.
# Never throws: the decision is already saved.
.req_publicar_decision <- function(cid, fila, aprob_id, decision, por, comentario) {
  etapa <- unname(REQ_DECISIONES[decision])
  clave <- paste("aprobaciones", aprob_id, etapa, sep = "|")
  tryCatch({
    ctx <- .req_avisos_contexto(cid)
    if (identical(decision, "reenviada")) {
      dest <- req_aprobacion_destinatarios(ctx$usuarios, ctx$config, autor = por, aprobadores = TRUE)
      .req_avisar(cid, ctx, fila$id, por, clave, "por_aprobar", dest = dest)
    } else {
      dest <- req_aprobacion_destinatarios(ctx$usuarios, ctx$config, autor = por, quienes = fila$creado_por)
      .req_avisar(cid, ctx, fila$id, por, clave, decision, dest = dest, cuerpo = .req_corto(comentario))
    }
    TRUE
  }, error = function(e) { message("[requisiciones] aviso de ", decision, " no se publicó"); FALSE })
}

# ── Etiquetas (T138 F2) ──────────────────────────────────────────────────────

# Each requisition's current tag row (index in `etq`), NA without one: the
# newest `en`, a tie keeps the file's order. Pure.
.req_etiqueta_vigente_i <- function(etq, ids) {
  out <- rep(NA_integer_, length(ids))
  if (!is.data.frame(etq) || !nrow(etq) || !length(ids)) return(out)
  ok <- which(!is.na(etq$requisicion_id))
  if (!length(ok)) return(out)
  o <- ok[order(etq$requisicion_id[ok], as.numeric(etq$en[ok]), ok, method = "radix")]
  ult <- o[!duplicated(etq$requisicion_id[o], fromLast = TRUE)]
  ult[match(ids, etq$requisicion_id[ult])]
}

# Each requisition's current tag (REQ_ETIQUETAS), NA without one. Pure.
requisiciones_etiqueta_en <- function(reqs, etq = NULL) {
  n <- NROW(reqs)
  if (!n || is.null(etq)) return(rep(NA_character_, n))
  i <- .req_etiqueta_vigente_i(etq, reqs$id)
  out <- if (is.data.frame(etq) && nrow(etq)) etq$etiqueta[i] else rep(NA_character_, n)
  out[!out %in% REQ_ETIQUETAS] <- NA_character_
  out
}

# Puts `etiqueta` (REQ_ETIQUETAS; NA = takes it off) on the requisitions
# `ids`, with can_edit_requisiciones checked by the caller. Never on a paid
# one or one in the trash; a rejected one may only lose its tag. A row is
# written only where the tag changes (same tag again = nothing). Strict
# reads; the write rebases on S3 as it is now. Returns list(hechas, filas =
# the new rows' ids, omitidas). Then: one T72 entry, history, and (when a
# tag is put) a Panorama notice to everyone who sees requisitions but the
# author (T138 P-F2b).
requisiciones_etiquetar <- function(client_id, ids, etiqueta, por, home = NULL) {
  cid <- .req_cid(client_id)
  etiqueta <- if (is.null(etiqueta) || !length(etiqueta) || is.na(etiqueta[[1]])) NA_character_ else as.character(etiqueta[[1]])
  if (!is.na(etiqueta) && !etiqueta %in% REQ_ETIQUETAS) .req_error("requisiciones.error.etiqueta")
  ids <- unique(as.character(ids))
  reqs <- .req_leer("requisiciones", cid)
  r <- reqs[reqs$id %in% ids & is.na(reqs$papelera_en), , drop = FALSE]
  if (nrow(r) && any(!is.na(r$provision_id))) {
    con <- !is.na(r$provision_id)
    pagada <- rep(FALSE, nrow(r))
    pagada[con] <- .req_etapa_provision(cid, r$provision_id[con]) %in% "pagada"
    r <- r[!pagada, , drop = FALSE]
  }
  if (nrow(r) && !is.na(etiqueta)) {   # a rejected one only loses its tag (P5)
    ap <- requisiciones_aprobacion_en(r, .req_leer("aprobaciones", cid), .req_config(cid))
    r <- r[!(ap %in% "rechazada"), , drop = FALSE]
  }
  if (!nrow(r)) return(invisible(list(hechas = character(), filas = character(), omitidas = ids)))
  ahora <- .req_ahora(); hechas <- character(); filas <- character()
  .req_modificar("etiquetas", cid, function(df) {
    vig <- requisiciones_etiqueta_en(r, df)
    igual <- (is.na(vig) & is.na(etiqueta)) | (!is.na(vig) & !is.na(etiqueta) & vig %in% etiqueta)
    cambia <- !igual
    hechas <<- r$id[cambia]
    if (!length(hechas)) return(df)
    filas <<- vapply(hechas, function(x) uuid::UUIDgenerate(), character(1), USE.NAMES = FALSE)
    dplyr::bind_rows(df, tibble::tibble(id = filas, requisicion_id = hechas, etiqueta = etiqueta,
                                        por = por, en = ahora))
  })
  # T138 F3: each tag put waits in the Notificaciones queue (R/
  # notificaciones.R); the job emails it after NOTIF_ESPERA_MIN if the tag is
  # still the same. A queue that cannot be written leaves the tag put.
  if (length(hechas) && !is.na(etiqueta))
    tryCatch(.s3_modificar(NOTIF_PENDIENTES_KEY, cid, .schema_notif_pendientes, function(df)
               notif_cola_agregar(df, hechas, filas, etiqueta, por, ahora)),
             error = function(e) message("[requisiciones] la etiqueta no entró a la cola de Notificaciones"))
  # The activity line says the letter people see (A / B / C), never the code.
  # Like requisiciones_mover: .req_log writes nothing when nothing changed.
  letra <- if (is.na(etiqueta)) tr("requisiciones.log.sin_etiqueta")
           else tryCatch(tr(HD_ETIQUETAS[[etiqueta]]$texto), error = function(e) etiqueta)
  # T156: removing a tag is its own action (it used to read as putting one).
  .req_evento(cid, if (is.na(etiqueta)) "quitar_etiqueta_requisiciones" else "etiquetar_requisiciones",
              por, hechas, letra, home,
              historial = if (is.na(etiqueta)) "etiqueta_quitada" else "etiquetada",
              detalle_historial = if (is.na(etiqueta)) NA_character_ else etiqueta,
              extra = list(etiqueta = etiqueta))
  if (length(hechas) && !is.na(etiqueta)) .req_avisar_etiqueta(cid, hechas, filas, etiqueta, por)
  invisible(list(hechas = hechas, filas = filas, omitidas = setdiff(ids, hechas)))
}

# "{usuario} puso la etiqueta A a {folio}" to every live client user who sees
# requisitions, but the author. Clave "etiquetas|<row id>|<tag>": one per tag
# put, never repeated. Never throws: the tag is already saved.
.req_avisar_etiqueta <- function(cid, rids, filas, etiqueta, por) {
  tryCatch({
    ctx <- .req_avisos_contexto(cid)
    dest <- req_aprobacion_destinatarios(ctx$usuarios, ctx$config, autor = por)
    for (k in seq_along(rids))
      .req_avisar(cid, ctx, rids[k], por, paste("etiquetas", filas[k], etiqueta, sep = "|"),
                  paste0("etiqueta_", etiqueta), dest = dest)
    TRUE
  }, error = function(e) { message("[requisiciones] aviso de etiqueta no se publicó"); FALSE })
}

# ── Carpetas ─────────────────────────────────────────────────────────────────
# T61: folders inside folders, up to REQ_CARPETA_MAX_NIVEL levels, each tied
# to companies. One flat table: `id` is the only key, `padre_id` the parent
# (NA = top level), `empresas` a JSON array of company ids (NA = every
# company, also those added later). Never paths or visible names as keys:
# renaming or moving changes one cell and nothing inside it. Files written
# before T61 have neither column; .normalize() reads them as NA (top level,
# every company) and nothing is migrated.
# "General" is virtual: a requisition with carpeta_id NA. It has every
# company, is never hidden and is never written to S3 (no sentinel row).
# Reading never trusts the tree: a cycle, a parent that does not exist or a
# branch deeper than the limit (a race, a hand edit, old data) is read with
# that folder at the top level -- every walk ends and no folder disappears.

REQ_CARPETA_MAX_NIVEL <- 5L

# empresas cell -> company ids, or NULL = every company. Empty, unreadable or
# broken JSON = every company; so is a list none of whose ids is still in
# `existentes` (when given), so that a folder never becomes invisible for good.
.req_carpeta_empresas <- function(x, existentes = NULL) {
  x <- if (is.null(x) || !length(x)) NA_character_ else as.character(x[[1]])
  if (is.na(x) || !nzchar(trimws(x))) return(NULL)
  ids <- tryCatch(jsonlite::fromJSON(x), error = function(e) NULL)
  ids <- if (is.character(ids)) unique(ids[!is.na(ids) & nzchar(ids)]) else character()
  if (!length(ids)) return(NULL)
  if (!is.null(existentes) && !any(ids %in% existentes)) return(NULL)
  ids
}

# The tree as it is read, from the whole table (trashed rows too). Adds:
#   padre_ef     the parent actually used (NA = top level)
#   nivel        1 = top level
#   ruta         "A › B › C"
#   en_papelera  this folder or one of its ancestors is in the trash
# Rows in tree order: each parent before its children, siblings in creation
# order. Pure; every loop is bounded by the number of rows.
requisiciones_carpetas_arbol <- function(carpetas) {
  n <- nrow(carpetas); ids <- carpetas$id
  if (!n) {
    carpetas$padre_ef <- character(); carpetas$nivel <- integer()
    carpetas$ruta <- character(); carpetas$en_papelera <- logical()
    return(carpetas)
  }
  creado <- as.numeric(carpetas$creado)
  padre <- as.character(carpetas$padre_id)
  padre[!(padre %in% ids) | (!is.na(padre) & padre == ids)] <- NA_character_   # orphan or itself
  arriba <- function(i) match(padre[i], ids)       # NA at the top
  # Cycles: the member created first goes to the top. Each pass removes one
  # link, so there are at most n passes.
  for (pasada in seq_len(n)) {
    roto <- FALSE
    for (i in seq_len(n)) {
      visto <- integer(); j <- i
      while (!is.na(j) && !(j %in% visto)) { visto <- c(visto, j); j <- arriba(j) }
      if (!is.na(j)) {
        ciclo <- visto[match(j, visto):length(visto)]
        padre[ciclo[order(creado[ciclo], ids[ciclo])[1]]] <- NA_character_
        roto <- TRUE; break
      }
    }
    if (!roto) break
  }
  nivel_de <- function() vapply(seq_len(n), function(i) {
    k <- 1L; j <- arriba(i)
    while (!is.na(j) && k <= n) { k <- k + 1L; j <- arriba(j) }
    k
  }, integer(1))
  # Too deep: the first folder past the limit goes to the top, with its branch.
  for (pasada in seq_len(n)) {
    nv <- nivel_de(); malo <- which(nv == REQ_CARPETA_MAX_NIVEL + 1L)
    if (!length(malo)) break
    padre[malo] <- NA_character_
  }
  nv <- nivel_de()
  papelera <- !is.na(carpetas$papelera_en)
  ruta <- character(n); en_pap <- logical(n)
  for (i in seq_len(n)) {
    cad <- i; j <- arriba(i)
    while (!is.na(j)) { cad <- c(j, cad); j <- arriba(j) }
    ruta[i] <- paste(carpetas$nombre[cad], collapse = " › ")
    en_pap[i] <- any(papelera[cad])
  }
  orden <- integer()
  visita <- function(p) {
    h <- which(if (is.na(p)) is.na(padre) else padre %in% ids[p])
    for (k in h[order(creado[h], ids[h])]) if (!(k %in% orden)) { orden <<- c(orden, k); visita(k) }
  }
  visita(NA_integer_)
  orden <- c(orden, setdiff(seq_len(n), orden))   # never needed; never lose a row
  carpetas$padre_ef <- padre; carpetas$nivel <- nv; carpetas$ruta <- ruta; carpetas$en_papelera <- en_pap
  carpetas[orden, , drop = FALSE]
}

# Ids of `id` and everything under it (on a tree from requisiciones_carpetas_arbol()).
.req_carpeta_subarbol <- function(arbol, id) {
  dentro <- id
  repeat {
    nuevos <- setdiff(arbol$id[arbol$padre_ef %in% dentro], dentro)
    if (!length(nuevos)) break
    dentro <- c(dentro, nuevos)
  }
  dentro
}

# Which folders show with the company bubbles: TRUE where the folder is for
# every company or shares one with `activas` (company ids), and its parent
# shows. activas NULL = no filter. `existentes` = every company id in the
# catalog (see .req_carpeta_empresas()). On a tree in tree order.
requisiciones_carpetas_visibles <- function(arbol, activas, existentes = NULL) {
  n <- nrow(arbol)
  if (is.null(activas)) return(rep(TRUE, n))
  vis <- vapply(seq_len(n), function(i) {
    e <- .req_carpeta_empresas(arbol$empresas[i], existentes)
    is.null(e) || any(e %in% activas)
  }, logical(1))
  for (i in seq_len(n)) {
    j <- match(arbol$padre_ef[i], arbol$id)
    if (!is.na(j)) vis[i] <- vis[i] && vis[j]
  }
  vis
}

.req_carpeta_validar <- function(datos, parcial = FALSE) {
  datos <- as.list(datos); out <- list()
  if (!parcial || "nombre" %in% names(datos)) {
    n <- .req_txt(datos$nombre)
    if (is.na(n) || nchar(n) > 60L) .req_error("requisiciones.error.carpeta_nombre")
    out$nombre <- n
  }
  if (!parcial || "color" %in% names(datos)) {
    col <- .req_txt(datos$color) %||% NA_character_
    if (is.na(col)) col <- REQ_COLOR_DEFECTO
    if (!grepl("^#[0-9A-Fa-f]{6}$", col)) .req_error("requisiciones.error.color")
    out$color <- tolower(col)
  }
  if (!parcial || "presupuesto" %in% names(datos))
    out$presupuesto <- .req_monto(datos$presupuesto, "requisiciones.error.presupuesto")
  if (!parcial || "moneda" %in% names(datos)) out$moneda <- .req_moneda(datos$moneda)
  if (!is.null(out$presupuesto) && !is.na(out$presupuesto) && is.na(out$moneda %||% datos$moneda_actual %||% NA))
    .req_error("requisiciones.error.moneda")
  # empresas: NA / absent = every company; otherwise at least one id.
  if (!parcial || "empresas" %in% names(datos)) {
    e <- datos$empresas
    out$empresas <- if (is.null(e) || (length(e) == 1L && is.na(e))) NA_character_ else {
      e <- unique(as.character(e)); e <- e[!is.na(e) & nzchar(e)]
      if (!length(e)) .req_error("requisiciones.error.carpeta_empresas")
      as.character(jsonlite::toJSON(sort(e)))
    }
  }
  out
}

# Same name (case aside) among the live folders with the same parent.
.req_carpeta_repetida <- function(arbol, nombre, padre, salvo = NA_character_) {
  any(!arbol$en_papelera & arbol$padre_ef %in% padre & tolower(arbol$nombre) == tolower(nombre) &
        !(arbol$id %in% salvo))
}

# A folder can go under `padre` (NA = top level): it exists and is live, it
# is not `mueve` nor under it, and the branch fits in REQ_CARPETA_MAX_NIVEL.
.req_carpeta_destino <- function(arbol, padre, mueve = NULL) {
  nivel_padre <- 0L
  if (!is.na(padre)) {
    j <- match(padre, arbol$id)
    if (is.na(j) || arbol$en_papelera[j]) .req_error("requisiciones.error.carpeta_padre")
    nivel_padre <- arbol$nivel[j]
  }
  alto <- 1L
  if (!is.null(mueve)) {
    sub <- .req_carpeta_subarbol(arbol, mueve)
    if (!is.na(padre) && padre %in% sub) .req_error("requisiciones.error.carpeta_ciclo")
    alto <- max(arbol$nivel[arbol$id %in% sub]) - arbol$nivel[match(mueve, arbol$id)] + 1L
  }
  if (nivel_padre + alto > REQ_CARPETA_MAX_NIVEL)
    .req_error("requisiciones.error.carpeta_nivel", max = REQ_CARPETA_MAX_NIVEL)
  invisible(TRUE)
}

# datos: list(nombre, color, presupuesto, moneda, empresas, padre_id).
# Returns the id. Every check runs on the freshly read table.
requisiciones_carpeta_crear <- function(client_id, datos, por, home = NULL) {
  cid <- .req_cid(client_id)
  datos <- as.list(datos)
  v <- .req_carpeta_validar(datos)
  padre <- .req_txt(datos$padre_id)
  id <- uuid::UUIDgenerate(); ahora <- .req_ahora()
  .req_modificar("carpetas", cid, function(df) {
    a <- requisiciones_carpetas_arbol(df)
    .req_carpeta_destino(a, padre)
    if (.req_carpeta_repetida(a, v$nombre, padre)) .req_error("requisiciones.error.carpeta_repetida")
    dplyr::bind_rows(df, tibble::tibble(
      id = id, padre_id = padre, empresas = v$empresas,
      nombre = v$nombre, color = v$color, presupuesto = v$presupuesto, moneda = v$moneda,
      creado_por = por, creado = ahora, movido_por = NA_character_, movido = as.POSIXct(NA, tz = "UTC"),
      papelera_por = NA_character_, papelera_en = as.POSIXct(NA, tz = "UTC")))
  })
  .req_log(cid, "crear_carpeta", por, id, v$nombre, home)
  id
}

# cambios: any of nombre, color, presupuesto, moneda, empresas, padre_id
# (padre_id present = move it there; NA = top level). Moving touches no
# requisition: what is inside goes along.
requisiciones_carpeta_editar <- function(client_id, id, cambios, por, home = NULL) {
  cid <- .req_cid(client_id)
  cambios <- as.list(cambios)
  mueve <- "padre_id" %in% names(cambios)
  padre <- if (mueve) .req_txt(cambios$padre_id) else NULL
  ahora <- .req_ahora()
  .req_modificar("carpetas", cid, function(df) {
    i <- .req_fila(df, id)
    a <- requisiciones_carpetas_arbol(df)
    if (!is.null(cambios$presupuesto) && is.null(cambios$moneda)) cambios$moneda_actual <- df$moneda[i]
    v <- .req_carpeta_validar(cambios, parcial = TRUE)
    padre_antes <- a$padre_ef[match(id, a$id)]
    se_mueve <- mueve && !identical(padre, padre_antes)
    if (se_mueve) .req_carpeta_destino(a, padre, mueve = id)
    nombre <- v$nombre %||% df$nombre[i]
    if ((!is.null(v$nombre) || se_mueve) &&
        .req_carpeta_repetida(a, nombre, if (se_mueve) padre else padre_antes, salvo = id))
      .req_error("requisiciones.error.carpeta_repetida")
    for (k in names(v)) df[[k]][i] <- v[[k]]
    if (se_mueve) { df$padre_id[i] <- padre; df$movido_por[i] <- por; df$movido[i] <- ahora }
    df
  })
  .req_log(cid, "editar_carpeta", por, id, paste(names(cambios), collapse = ","), home)
  invisible(TRUE)
}

# A folder holding live requisitions -- in it or anywhere under it -- cannot
# go to the trash (Luis, 2026-11-04): they must be moved or trashed first.
# Trashed and paid ones do not count. Only this folder is marked; what is
# under it is hidden with it and comes back with it.
requisiciones_carpeta_papelera <- function(client_id, id, por, home = NULL) {
  cid <- .req_cid(client_id)
  reqs <- .req_leer("requisiciones", cid)
  vivas <- reqs[!is.na(reqs$carpeta_id) & is.na(reqs$papelera_en), , drop = FALSE]
  if (nrow(vivas)) vivas <- vivas[!(.req_etapa_provision(cid, vivas$provision_id) %in% "pagada"), , drop = FALSE]
  ahora <- .req_ahora()
  .req_modificar("carpetas", cid, function(df) {
    i <- .req_fila(df, id)
    n <- sum(vivas$carpeta_id %in% .req_carpeta_subarbol(requisiciones_carpetas_arbol(df), id))
    if (n) .req_error("requisiciones.error.carpeta_con_requisiciones", n = n)
    if (is.na(df$papelera_en[i])) { df$papelera_por[i] <- por; df$papelera_en[i] <- ahora }
    df
  })
  .req_log(cid, "papelera_carpeta", por, id, home = home)
  invisible(TRUE)
}

# Back with everything under it. If its parent is still in the trash it goes
# under the nearest live ancestor (or to the top), in the same write.
requisiciones_carpeta_restaurar <- function(client_id, id, por, home = NULL) {
  cid <- .req_cid(client_id)
  ahora <- .req_ahora()
  .req_modificar("carpetas", cid, function(df) {
    i <- .req_fila(df, id)
    a <- requisiciones_carpetas_arbol(df)
    antes <- a$padre_ef[match(id, a$id)]; p <- antes
    while (!is.na(p) && a$en_papelera[match(p, a$id)]) p <- a$padre_ef[match(p, a$id)]
    if (.req_carpeta_repetida(a, df$nombre[i], p, salvo = id)) .req_error("requisiciones.error.carpeta_repetida")
    df$papelera_por[i] <- NA_character_; df$papelera_en[i] <- as.POSIXct(NA, tz = "UTC")
    if (!identical(p, antes)) { df$padre_id[i] <- p; df$movido_por[i] <- por; df$movido[i] <- ahora }
    df
  })
  .req_log(cid, "restaurar_carpeta", por, id, home = home)
  invisible(TRUE)
}

# What consumes a folder's budget (T164, finance rule): every firm commitment
# and every payment already made -- approved, open (no approval asked),
# provisioned, payable, scheduled and paid. Paid ones keep consuming (paying
# never frees budget); rejected and trashed ones never count. Those waiting
# for approval (por_aprobar, devuelta) are not a commitment yet: they are
# summed apart, en_aprobacion, and never subtracted.
REQ_ETAPAS_PRESUPUESTO   <- c("aprobada", "sin_provision", "provisionada", "por_pagar", "en_agenda", "pagada")
REQ_ETAPAS_EN_APROBACION <- c("por_aprobar", "devuelta")

# Live folders, in tree order, with what each holds counting everything
# under it, whatever the screen filters: n_requisiciones (live, unpaid ones),
# comprometido (REQ_ETAPAS_PRESUPUESTO) and en_aprobacion
# (REQ_ETAPAS_EN_APROBACION), both the shown amounts in the folder's own
# currency -- never two currencies summed -- and n_otra_moneda (those of
# either kind with an amount in another currency: not summed, not hidden
# either; the panel says so).
requisiciones_carpetas_resumen <- function(carpetas, vista) {
  a <- requisiciones_carpetas_arbol(carpetas)
  cs <- a[!a$en_papelera, , drop = FALSE]
  vivas <- !(vista$etapa %in% c("pagada", "papelera"))
  cuenta <- vista$etapa %in% c(REQ_ETAPAS_PRESUPUESTO, REQ_ETAPAS_EN_APROBACION)
  n <- nrow(cs)
  cs$n_requisiciones <- integer(n); cs$comprometido <- numeric(n)
  cs$en_aprobacion <- numeric(n); cs$n_otra_moneda <- integer(n)
  for (i in seq_len(n)) {
    en <- vista$carpeta_id %in% .req_carpeta_subarbol(cs, cs$id[i])
    cs$n_requisiciones[i] <- sum(en & vivas)
    x <- vista[en & cuenta, , drop = FALSE]
    misma <- x$moneda_mostrada %in% cs$moneda[i]
    cs$comprometido[i]  <- sum(x$monto_mostrado[misma & x$etapa %in% REQ_ETAPAS_PRESUPUESTO], na.rm = TRUE)
    cs$en_aprobacion[i] <- sum(x$monto_mostrado[misma & x$etapa %in% REQ_ETAPAS_EN_APROBACION], na.rm = TRUE)
    # Only a folder with a budget has a currency of its own to compare with.
    con_presupuesto <- !is.na(cs$moneda[i]) && !is.na(cs$presupuesto[i]) && cs$presupuesto[i] > 0
    cs$n_otra_moneda[i] <- if (con_presupuesto) sum(!misma & !is.na(x$monto_mostrado)) else 0L
  }
  cs
}

# Folders, strict read, in tree order (requisiciones_carpetas_arbol()):
# live only, unless incluir_papelera.
requisiciones_carpetas <- function(client_id, incluir_papelera = FALSE) {
  a <- requisiciones_carpetas_arbol(.req_leer("carpetas", .req_cid(client_id)))
  a[incluir_papelera | !a$en_papelera, , drop = FALSE]
}

# ── Avisos de eventos (T62) ──────────────────────────────────────────────────
# A requisition's important events reach, as avisos personales, the people
# who chose them (Panorama › Lo que ha pasado › Requisiciones; "Mis avisos"
# saves each user's req_avisos preference, req_avisos_pref() in
# R/panorama_datos.R). Published right after the event's history row is in
# S3; a failure only leaves a message() and never fails the action.

# The stage each history action leads to (CM35): requisiciones_eventos_en()
# and req_evento_clave() read it here, so an aviso's clave and its event's id
# can never drift apart.
REQ_HISTORIAL_ETAPA <- c(creada = "sin_provision", ligada = "provisionada", papelera = "papelera",
                         restaurada = "restaurada")

# An event's aviso clave: the event's own id in CM35's requisiciones_eventos_en()
# ("requisiciones|<history id>|<stage>"), built only here from the history row
# and its action. avisos_personales() appends "|<user>" (one per person).
req_evento_clave <- function(historial_id, accion)
  paste("requisiciones", historial_id, unname(REQ_HISTORIAL_ETAPA[accion]), sep = "|")

# Who receives an event's aviso. Pure; the caller reads the files strictly.
#   usuarios     usuarios.rds as stored (username, tier, permisos, account_code,
#                deleted, activo); config the client's tier settings; prefs
#                preferencias.rds (usuario, datos JSON)
#   interesados  usernames who are part of the requisition (created,
#                commented or acted on it)
#   autor        who did it: never notified of their own action
#   de_quien     usernames the requisition belongs to (creator and author),
#                for "mias_y" (people chosen by account_code)
# Only live client users who may see requisitions (puede(), with their own
# overrides and the client's settings), by their own req_avisos mode.
req_avisos_destinatarios <- function(usuarios, config, prefs, interesados, autor, de_quien) {
  if (!is.data.frame(usuarios) || !nrow(usuarios)) return(character())
  col <- function(n, def) if (n %in% names(usuarios)) usuarios[[n]] else rep(def, nrow(usuarios))
  user <- tolower(trimws(as.character(col("username", NA_character_))))
  tier <- as.character(col("tier", NA_character_))
  perm <- as.character(col("permisos", "{}"))
  code <- as.character(col("account_code", NA_character_))
  vivo <- !(col("deleted", FALSE) %in% TRUE) & !(col("activo", TRUE) %in% FALSE) &
    tier %in% niveles_cliente() & !is.na(user) & nzchar(user)
  interesados <- tolower(trimws(interesados)); autor <- tolower(trimws(autor %||% ""))
  codigos_de <- code[user %in% tolower(trimws(de_quien)) & !is.na(code)]
  datos_de <- function(u) {
    if (!is.data.frame(prefs) || !nrow(prefs)) return(NULL)
    i <- which(tolower(prefs$usuario) == u)
    if (!length(i)) return(NULL)
    tryCatch(jsonlite::fromJSON(prefs$datos[i[1]], simplifyVector = TRUE), error = function(e) NULL)
  }
  out <- character()
  for (i in which(vivo)) {
    if (identical(user[i], autor)) next
    u <- list(user = user[i], tier = tier[i],
              permisos = permisos_resueltos(tier[i], if (is.na(perm[i])) "{}" else perm[i], config))
    if (!puede(u, "can_view_requisiciones")) next
    datos <- datos_de(user[i])
    # T68: a saved "De quién recibo avisos" decides ("lo mío" + the req
    # column); without one, the T62 mode exactly as before (read only).
    if (is.list(datos) && is.list(datos$avisos_de)) {
      # Read here, not with avisos_de_normalizar() (R/panorama_datos.R), so
      # every loader of this file keeps working on its own: "lo mio" TRUE
      # unless saved FALSE; the req channel "nadie" with no one unless saved
      # (the same defaults as avisos_de_normalizar()).
      ad <- datos$avisos_de
      mio <- if (is.null(ad$mio)) TRUE else isTRUE(as.logical(unlist(ad$mio))[1])
      k <- if (is.list(ad$canales) && is.list(ad$canales$req)) ad$canales$req else list()
      base <- as.character(unlist(k$base))[1]
      if (length(base) != 1L || is.na(base) || !base %in% c("todos", "nadie")) base <- "nadie"
      cambia <- unique(trimws(as.character(unlist(k$cambia))))
      cambia <- cambia[!is.na(cambia) & nzchar(cambia)]
      # Base "todos" and an author without account_code (codigos_de empty):
      # everyone gets it, as T62's "todas" did.
      de_otros <- if (identical(base, "todos")) !length(codigos_de) || any(!codigos_de %in% cambia)
                  else any(codigos_de %in% cambia)
      if ((mio && user[i] %in% interesados) || isTRUE(de_otros)) out <- c(out, user[i])
      next
    }
    pf <- req_avisos_pref(datos$req_avisos)
    recibe <- switch(pf$modo,
      ninguna = FALSE,
      mias    = user[i] %in% interesados,
      mias_y  = user[i] %in% interesados || any(codigos_de %in% pf$personas),
      todas   = TRUE,
      FALSE)
    if (isTRUE(recibe)) out <- c(out, user[i])
  }
  unique(out)
}

# What every notice needs, read strictly once: usuarios, tier settings,
# preferences and the requisitions' own tables. Any of them unreadable stop()s:
# the caller publishes nothing (never "everyone").
.req_avisos_contexto <- function(cid) {
  usuarios <- .s3_leer_para_escribir(S3_KEYS$usuarios, cid)
  if (!is.null(usuarios) && !is.data.frame(usuarios)) stop("usuarios is not a table", call. = FALSE)
  config <- .s3_leer_para_escribir(S3_KEYS$tiers_config, cid)
  prefs  <- .s3_leer_para_escribir(.PREFERENCIAS_KEY, cid)
  list(usuarios = usuarios, config = if (is.list(config)) config else NULL,
       prefs = if (is.data.frame(prefs)) prefs else NULL,
       reqs = .req_leer("requisiciones", cid), hist = .req_leer("historial", cid),
       coms = .req_leer("comentarios", cid))
}

# One event of one requisition to whoever chose it (req_avisos_destinatarios()),
# as avisos personales that never repeat (repetir = FALSE). `autor`: who did it
# (NA: not recorded -- nobody is left out for it); `clave`: the event's id.
# `dest` (T138): the recipients when the caller already chose them (approvals
# are not by preference); `cuerpo`: the body when it is not the company.
.req_avisar <- function(cid, ctx, rid, autor, clave, evento, dest = NULL, cuerpo = NULL) {
  fila <- ctx$reqs[ctx$reqs$id %in% rid, , drop = FALSE]
  if (!nrow(fila)) return(invisible(FALSE))
  fila <- fila[1, ]
  autor <- if (length(autor) && !is.na(autor[1])) autor[1] else ""
  if (is.null(dest)) {
    interesados <- unique(stats::na.omit(c(fila$creado_por, ctx$coms$autor[ctx$coms$requisicion_id %in% rid],
                                           ctx$hist$por[ctx$hist$requisicion_id %in% rid])))
    dest <- req_avisos_destinatarios(ctx$usuarios, ctx$config, ctx$prefs, interesados, autor,
                                     setdiff(stats::na.omit(c(fila$creado_por, autor)), ""))
  }
  if (!length(dest)) return(invisible(FALSE))
  if (is.null(cuerpo) || is.na(cuerpo)) cuerpo <- fila$empresa %||% ""
  avisos_personales(cid, dest, list(
    titulo = tr(paste0("requisiciones.aviso.", evento), usuario = if (nzchar(autor)) autor else "\u2014",
                folio = fila$folio %||% "", titulo = fila$titulo %||% ""),
    cuerpo = cuerpo, severidad = "info",
    clave = clave, enlace = paste0("REQ:", fila$id), autor = autor, repetir = FALSE))   # MÓVIL F3: opens this one (Panorama, REQ:<id>)
  invisible(TRUE)
}

# Publishes one event per requisition (`historial_ids`, from .req_historial(),
# in the same order). A notice failing leaves a message without the client's
# data and the action still returns what it always did. `accion`: the history
# action (creada | papelera | restaurada); its notice says creada / cancelada /
# restaurada.
.req_publicar_evento <- function(cid, requisicion_ids, historial_ids, accion, por) {
  evento <- c(creada = "creada", papelera = "cancelada", restaurada = "restaurada")[[accion]]
  if (!length(historial_ids) || length(historial_ids) != length(requisicion_ids)) return(invisible(FALSE))
  ok <- tryCatch({
    ctx <- .req_avisos_contexto(cid)
    for (k in seq_along(requisicion_ids))
      .req_avisar(cid, ctx, requisicion_ids[k], por, req_evento_clave(historial_ids[k], accion), evento)
    TRUE
  }, error = function(e) { message("[requisiciones] aviso de ", evento, " no se publicó"); FALSE })
  invisible(ok)
}

# Pagada and pago anulado (with CM35's events): `confirmacion_ids`, the
# confirmations (bancos_confirmados) this session's user just made or
# annulled. Their events come from requisiciones_eventos() (strict reads) and
# each aviso's clave is that event's own id; only confirmations of a
# provision tied to a requisition produce one. Never throws.
req_publicar_pagos <- function(client_id, confirmacion_ids, por) {
  if (!length(confirmacion_ids)) return(invisible(FALSE))
  ok <- tryCatch({
    cid <- .req_cid(client_id)
    ev <- requisiciones_eventos(cid, usuario = por)
    ev <- ev[ev$fuente %in% "bancos" & ev$ref_id %in% confirmacion_ids &
               ev$detalle %in% c("confirmada", "anulada"), , drop = FALSE]
    if (nrow(ev)) {
      ctx <- .req_avisos_contexto(cid)
      for (i in seq_len(nrow(ev)))
        .req_avisar(cid, ctx, ev$requisicion_id[i], ev$por[i], ev$id[i],
                    if (identical(ev$detalle[i], "anulada")) "anulada" else "pagada")
    }
    TRUE
  }, error = function(e) { message("[requisiciones] aviso de pago no se publicó"); FALSE })
  invisible(ok)
}

# ── Comentarios ──────────────────────────────────────────────────────────────

# Saves the comment, marks it read for its author, and notifies in Panorama
# (avisos_personales(): the requisition's creator and everyone who commented
# before, never the author). Returns list(id, aviso_ok): the comment is saved
# even if the notice fails.
requisicion_comentar <- function(client_id, requisicion_id, texto, por, home = NULL) {
  cid <- .req_cid(client_id)
  t <- if (is.null(texto) || !length(texto) || is.na(texto[[1]])) "" else as.character(texto[[1]])
  t <- trimws(gsub("[\u0001-\u0008\u000B\u000C\u000E-\u001F\u007F]", "", t))
  if (!nzchar(t) || nchar(t) > REQ_MAX_COMENTARIO) .req_error("requisiciones.error.comentario", max = REQ_MAX_COMENTARIO)
  fila <- .req_editable(cid, requisicion_id)
  id <- uuid::UUIDgenerate(); ahora <- .req_ahora(); previos <- character()
  .req_modificar("comentarios", cid, function(df) {
    previos <<- df$autor[df$requisicion_id %in% requisicion_id]
    dplyr::bind_rows(df, tibble::tibble(id = id, requisicion_id = requisicion_id,
                                        autor = por, creado = ahora, texto = t))
  })
  .req_evento(cid, "comentar_requisicion", por, requisicion_id, id, home, historial = "comentario")
  tryCatch(requisiciones_marcar_leido(cid, requisicion_id, por, hasta = ahora),
           error = function(e) message("[requisiciones] marca de leído falló: ", conditionMessage(e)))
  destino <- unique(stats::na.omit(c(fila$creado_por, previos)))
  aviso_ok <- tryCatch({
    avisos_personales(cid, destino, list(
      titulo = tr("requisiciones.aviso.comentario", folio = fila$folio),
      cuerpo = if (nchar(t) > 140L) paste0(substr(t, 1L, 140L), "…") else t,
      severidad = "info", clave = paste0("req:", requisicion_id),
      enlace = paste0("REQ:", requisicion_id), autor = por))   # MÓVIL F3: opens this one (Panorama, REQ:<id>; before, only the tab, T62)
    TRUE
  }, error = function(e) { message("[requisiciones] aviso de comentario falló: ", conditionMessage(e)); FALSE })
  list(id = id, aviso_ok = aviso_ok)
}

requisicion_comentarios <- function(client_id, requisicion_id) {
  df <- .req_leer("comentarios", .req_cid(client_id))
  df <- df[df$requisicion_id %in% requisicion_id, , drop = FALSE]
  df[order(df$creado), , drop = FALSE]
}

requisiciones_marcar_leido <- function(client_id, requisicion_id, usuario, hasta = .req_ahora()) {
  cid <- .req_cid(client_id)
  u <- tolower(usuario %||% "")
  if (!nzchar(u)) stop("[requisiciones] usuario es obligatorio", call. = FALSE)
  llave <- paste0(u, "|", requisicion_id)
  .req_modificar("leidos", cid, function(df) {
    i <- which(df$id == llave)
    if (length(i)) {
      if (is.na(df$leido_hasta[i[1]]) || df$leido_hasta[i[1]] < hasta) df$leido_hasta[i[1]] <- hasta
      df
    } else dplyr::bind_rows(df, tibble::tibble(id = llave, usuario = u,
                                               requisicion_id = requisicion_id, leido_hasta = hasta))
  })
  invisible(TRUE)
}

# ── Evidencia ────────────────────────────────────────────────────────────────

.req_evid_vivas <- function(df, requisicion_id, tipo)
  sum(df$requisicion_id %in% requisicion_id & df$tipo %in% tipo & is.na(df$papelera_en))

# preparado: the result of adjunto_preparar() (R/adjuntos_s3.R). The bytes go
# to S3 first under a server-made key; the row is added only once they are
# there. Returns the evidence id.
evidencia_adjuntar <- function(client_id, requisicion_id, preparado, por, home = NULL) {
  cid <- .req_cid(client_id)
  .req_editable(cid, requisicion_id)
  if (.req_evid_vivas(.req_leer("evidencia", cid), requisicion_id, "adjunto") >= ADJ_MAX_POR_REQ)
    .req_error("requisiciones.evidencia.error_limite_adjuntos", n = ADJ_MAX_POR_REQ)
  id <- uuid::UUIDgenerate()
  llave <- .adj_llave(cid, requisicion_id, id, preparado$ext)
  .adj_s3_poner(preparado$bytes, llave, preparado$mime)
  ahora <- .req_ahora()
  .req_modificar("evidencia", cid, function(df) {
    if (.req_evid_vivas(df, requisicion_id, "adjunto") >= ADJ_MAX_POR_REQ)
      .req_error("requisiciones.evidencia.error_limite_adjuntos", n = ADJ_MAX_POR_REQ)
    dplyr::bind_rows(df, tibble::tibble(
      id = id, requisicion_id = requisicion_id, tipo = "adjunto", nombre = preparado$nombre,
      ext = preparado$ext, mime = preparado$mime, es_imagen = isTRUE(preparado$es_imagen),
      tamano = as.numeric(preparado$tamano), ancho = as.integer(preparado$ancho),
      alto = as.integer(preparado$alto), llave = llave, creado_por = por, creado = ahora))
  })
  .req_evento(cid, "adjuntar_evidencia", por, requisicion_id, id, home, historial = "evidencia",
              extra = list(nombre = as.character(preparado$nombre %||% NA_character_)),
              desc = list(nombre = as.character(preparado$nombre %||% "")))
  id
}

# preparada: the result of tabla_pegada_preparar(), after the preview.
# encabezado: what the user left on the "first row is header" switch.
evidencia_tabla_agregar <- function(client_id, requisicion_id, preparada, titulo, encabezado, por, home = NULL) {
  cid <- .req_cid(client_id)
  .req_editable(cid, requisicion_id)
  t <- .req_txt(titulo)
  if (!is.na(t) && nchar(t) > REQ_MAX_TITULO) t <- substr(t, 1L, REQ_MAX_TITULO)
  if (.req_evid_vivas(.req_leer("evidencia", cid), requisicion_id, "tabla") >= TABLA_MAX_POR_REQ)
    .req_error("requisiciones.evidencia.error_limite_tablas", n = TABLA_MAX_POR_REQ)
  celdas <- preparada$celdas
  if (!is.matrix(celdas) || nrow(celdas) > TABLA_MAX_FILAS || ncol(celdas) > TABLA_MAX_COLS)
    .req_error("requisiciones.tabla.error_vacia")
  id <- uuid::UUIDgenerate()
  llave <- .adj_llave(cid, requisicion_id, id, "json")
  # No auto_unbox: a one-column row must stay an array.
  cuerpo <- jsonlite::toJSON(list(celdas = lapply(seq_len(nrow(celdas)), function(r) unname(celdas[r, ])),
                                  encabezado = isTRUE(encabezado)), auto_unbox = FALSE)
  .adj_s3_poner(charToRaw(enc2utf8(as.character(cuerpo))), llave, "application/json")
  ahora <- .req_ahora()
  .req_modificar("evidencia", cid, function(df) {
    if (.req_evid_vivas(df, requisicion_id, "tabla") >= TABLA_MAX_POR_REQ)
      .req_error("requisiciones.evidencia.error_limite_tablas", n = TABLA_MAX_POR_REQ)
    dplyr::bind_rows(df, tibble::tibble(
      id = id, requisicion_id = requisicion_id, tipo = "tabla", titulo = t, ext = "json",
      mime = "application/json", es_imagen = FALSE, tamano = as.numeric(nchar(cuerpo, type = "bytes")),
      llave = llave, filas = as.integer(nrow(celdas)), columnas = as.integer(ncol(celdas)),
      filas_pegadas = as.integer(preparada$filas_pegadas), columnas_pegadas = as.integer(preparada$columnas_pegadas),
      encabezado = isTRUE(encabezado), creado_por = por, creado = ahora))
  })
  .req_evento(cid, "agregar_tabla_evidencia", por, requisicion_id, id, home, historial = "evidencia")
  id
}

# Evidence of a requisition (live only unless incluir_papelera).
requisicion_evidencia <- function(client_id, requisicion_id, incluir_papelera = FALSE) {
  df <- .req_leer("evidencia", .req_cid(client_id))
  df <- df[df$requisicion_id %in% requisicion_id & (incluir_papelera | is.na(df$papelera_en)), , drop = FALSE]
  df[order(df$creado), , drop = FALSE]
}

# Removing evidence sends it to the trash; the S3 object stays.
evidencia_papelera <- function(client_id, evid_id, por, home = NULL) {
  cid <- .req_cid(client_id)
  ev <- .req_leer("evidencia", cid)
  fila <- ev[.req_fila(ev, evid_id), , drop = FALSE]
  .req_editable(cid, fila$requisicion_id)
  .req_modificar("evidencia", cid, function(df) {
    i <- .req_fila(df, evid_id)
    if (is.na(df$papelera_en[i])) { df$papelera_por[i] <- por; df$papelera_en[i] <- .req_ahora() }
    df
  })
  .req_evento(cid, "papelera_evidencia", por, fila$requisicion_id, evid_id, home, historial = "evidencia_papelera")
  invisible(TRUE)
}

evidencia_restaurar <- function(client_id, evid_id, por, home = NULL) {
  cid <- .req_cid(client_id)
  ev <- .req_leer("evidencia", cid)
  fila <- ev[.req_fila(ev, evid_id), , drop = FALSE]
  .req_editable(cid, fila$requisicion_id)
  .req_modificar("evidencia", cid, function(df) {
    i <- .req_fila(df, evid_id)
    if (is.na(df$papelera_en[i])) return(df)
    tope <- if (df$tipo[i] == "tabla") TABLA_MAX_POR_REQ else ADJ_MAX_POR_REQ
    if (.req_evid_vivas(df, df$requisicion_id[i], df$tipo[i]) >= tope)
      .req_error(if (df$tipo[i] == "tabla") "requisiciones.evidencia.error_limite_tablas"
                 else "requisiciones.evidencia.error_limite_adjuntos", n = tope)
    df$papelera_por[i] <- NA_character_; df$papelera_en[i] <- as.POSIXct(NA, tz = "UTC")
    df
  })
  .req_evento(cid, "restaurar_evidencia", por, fila$requisicion_id, evid_id, home, historial = "evidencia_restaurada")
  invisible(TRUE)
}

# Bytes of an attachment, for display (images, already re-encoded) or
# download (PDF, XLSX). The key is the one stored, built by the server, and
# must sit under this client's prefix.
evidencia_bytes <- function(client_id, evid_id) {
  cid <- .req_cid(client_id)
  ev <- .req_leer("evidencia", cid)
  fila <- ev[.req_fila(ev, evid_id), , drop = FALSE]
  if (!startsWith(fila$llave, paste0(cid, "/adjuntos/"))) stop("[requisiciones] llave ajena", call. = FALSE)
  list(bytes = .adj_s3_traer(fila$llave), mime = fila$mime, nombre = fila$nombre, ext = fila$ext)
}

# A stored pasted table: list(celdas = character matrix, encabezado).
evidencia_tabla <- function(client_id, evid_id) {
  b <- evidencia_bytes(client_id, evid_id)
  x <- jsonlite::fromJSON(rawToChar(b$bytes), simplifyVector = FALSE)
  filas <- lapply(x$celdas, function(r) vapply(r, function(v) if (is.null(v)) "" else as.character(v), character(1)))
  nc <- max(c(0L, lengths(filas)))
  celdas <- matrix("", nrow = length(filas), ncol = nc)
  for (r in seq_along(filas)) celdas[r, seq_along(filas[[r]])] <- filas[[r]]
  Encoding(celdas) <- "UTF-8"
  list(celdas = celdas, encabezado = isTRUE(unlist(x$encabezado)[1]))
}

# A requisition's history (T72, the Coordinador's call): its own table,
# requisiciones_historial.rds (still written: CM35/T62 ids come from it), and
# the Actividad log (app_audit, module "requisiciones"), joined without
# duplicates -- an entry of the log the table already has (same requisition,
# action and author, within 2 minutes) is left out. So a history row whose
# write failed (.req_historial() only logs that) still shows. `log`: the
# read app_audit (read_audit_log()) when the caller has it.
.REQ_ACCION_DE_LOG <- c(
  crear_requisicion = "creada", editar_requisicion = "editada", mover_requisiciones = "movida",
  papelera_requisiciones = "papelera", restaurar_requisiciones = "restaurada", ligar_provision = "ligada",
  comentar_requisicion = "comentario", adjuntar_evidencia = "evidencia", agregar_tabla_evidencia = "evidencia",
  papelera_evidencia = "evidencia_papelera", restaurar_evidencia = "evidencia_restaurada",
  aprobar_requisicion = "aprobada", devolver_requisicion = "devuelta",          # T138
  etiquetar_requisiciones = "etiquetada",                                       # T138 F2
  quitar_etiqueta_requisiciones = "etiqueta_quitada",                           # T156
  rechazar_requisicion = "rechazada", reenviar_requisicion = "reenviada")

.req_historial_de_log <- function(lg, requisicion_id, hist) {
  vacio <- .schema_req_historial()
  if (!is.data.frame(lg) || !nrow(lg) || !all(c("module", "action", "target_id") %in% names(lg))) return(vacio)
  lg <- lg[!is.na(lg$module) & lg$module == "requisiciones" & lg$action %in% names(.REQ_ACCION_DE_LOG), , drop = FALSE]
  if (!nrow(lg)) return(vacio)
  filas <- list()
  for (i in seq_len(nrow(lg))) {
    ids <- intersect(strsplit(as.character(lg$target_id[i] %||% ""), ",", fixed = TRUE)[[1]], requisicion_id)
    if (!length(ids)) next
    det <- tryCatch(jsonlite::fromJSON(lg$metadata[i])$detalle, error = function(e) NULL)
    det <- if (is.null(det) || !length(det) || is.na(det[[1]])) NA_character_ else as.character(det[[1]])
    filas[[length(filas) + 1L]] <- tibble::tibble(
      id = paste0("log:", lg$id[i], ":", ids), requisicion_id = ids,
      accion = unname(.REQ_ACCION_DE_LOG[lg$action[i]]), detalle = det,
      por = as.character(lg$user[i]), en = as.POSIXct(lg$ts[i], tz = "UTC"))
  }
  if (!length(filas)) return(vacio)
  d <- dplyr::bind_rows(filas)
  ya <- vapply(seq_len(nrow(d)), function(k) any(
    hist$requisicion_id == d$requisicion_id[k] & hist$accion == d$accion[k] & hist$por %in% d$por[k] &
      abs(as.numeric(difftime(hist$en, d$en[k], units = "secs"))) <= 120, na.rm = TRUE), logical(1))
  d[!ya, , drop = FALSE]
}

requisicion_historial <- function(client_id, requisicion_id, log = NULL) {
  cid <- .req_cid(client_id)
  df <- .req_leer("historial", cid)
  df <- df[df$requisicion_id %in% requisicion_id, , drop = FALSE]
  lg <- log %||% tryCatch(read_audit_log(cid), error = function(e) {
    message("[requisiciones] historial: el log de actividad no se pudo leer: ", conditionMessage(e)); NULL })
  df <- dplyr::bind_rows(df, .req_historial_de_log(lg, requisicion_id, df))
  df[order(df$en), , drop = FALSE]
}

# ── Stage, amount and counts: deduced on read ────────────────────────────────

# Pure core. Every input is a normalized table; `usuario` (a username) adds
# the unread-comment count. One row per requisition with:
#   etapa, provision_perdida (it had a provision that no longer exists),
#   monto_mostrado / moneda_mostrada / monto_fuente: the firmest figure, never
#     two summed -- confirmed payment -> item -> provision -> estimate,
#   fecha_provision, dias_sin_provision, carpeta_nombre / carpeta_ruta /
#     carpeta_color,
#   empresa_id, empresa_aviso (T61, with `empresas`, the catalog): NA, or
#     "no_reconocida" (the text names no company) / "fuera_carpeta" (a
#     company that is not one of its folder's). Only marked, never rewritten.
#   n_adjuntos, n_imagenes, n_tablas, primera_imagen_id,
#   n_comentarios, comentarios_sin_leer,
#   confirmacion_id: the live confirmation of a paid one (CM35).
# `agenda` (CM35): the Agenda's rows (normalized pagar_hoy); a pending row
# carrying the provision_id makes an item "en_agenda" instead of "por_pagar".
# NULL (e.g. sync off, per-user agendas) -> every item reads por_pagar.
# Each requisition's stage (REQ_ETAPAS) -- the one rule, used by the list
# (requisiciones_vista_en()) and by Panorama's Pendiente
# (requisiciones_pendientes_de(), T95b2). Pure. Returns list(etapa, ep):
# ep is the provision's own stage (etapa_de_provision_en()), NA without one.
# T138: `aprob` (requisiciones_aprobaciones) and `cfg` (the switch, group_config
# or .req_config_de()) put the approval stages where sin_provision was; NULL
# for both = exactly as before. Also returns `aprobacion` (NA = none needed).
requisiciones_etapas_en <- function(reqs, provs, conf, agenda = NULL, liabs = NULL, aprob = NULL, cfg = NULL) {
  n <- nrow(reqs)
  pid <- reqs$provision_id
  ep <- rep(NA_character_, n)
  con <- !is.na(pid)
  if (any(con)) ep[con] <- etapa_de_provision_en(provs, conf, pid[con], liabs = liabs)
  # The provision's "en_pago" (an item) splits by the live Agenda (CM35).
  en_ag <- .req_provisiones_en_agenda(agenda)
  ep_req <- ifelse(ep %in% "en_pago", ifelse(pid %in% en_ag, "en_agenda", "por_pagar"), ep)
  # Without decisions nor switch, nothing new is called: a fixture that loads
  # only some of this file's functions keeps working (T138 R3).
  apr <- if (is.null(aprob) && is.null(cfg)) rep(NA_character_, n) else requisiciones_aprobacion_en(reqs, aprob, cfg)
  etapa <- ifelse(ep %in% "pagada", "pagada",
           ifelse(!is.na(reqs$papelera_en), "papelera",
           ifelse(ep_req %in% c("provisionada", "por_pagar", "en_agenda"), ep_req,
           ifelse(!is.na(apr), apr, "sin_provision"))))
  # T165 §1: with the switch on, an open one that needs no approval (created
  # before it was turned on) reads "Aprobada" -- the design's "count as
  # approved" -- and `auto` says it was approved automatically (the detail
  # explains it). Deduced only for the screen: aprobacion stays NA, so the
  # server's rules (edits, decisions, provisions) do not change.
  auto <- rep(FALSE, n)
  if (!is.null(cfg) && isTRUE(.req_config_de(cfg)$activo)) auto <- is.na(apr) & etapa %in% "sin_provision"
  etapa[auto] <- "aprobada"
  list(etapa = unname(etapa), ep = unname(ep), aprobacion = unname(apr), auto = unname(auto))
}

# T95b2: the requisitions waiting for THIS user, for Panorama's Pendiente.
# There is no approval flow nor an assignee (CM35: the approvals door is not
# built), so "waiting for me" is the next action of the stage when the user
# may do it. Only "sin_provision" (Abierta: someone must create or link its
# provision -- can_edit_provisiones, the same check the screen does): the
# later stages already live in Pasivos and the Agenda, with their own lists.
# Pure: the caller passes what the session already holds (provisions,
# confirmations, Agenda, liabilities) and requisiciones.rds; nothing is read.
# Oldest first, then the highest prioridad.
# T138 (with `aprob` and `cfg`): an approved one waits for whoever creates
# provisions too; por_aprobar for whoever may approve (never their own); a
# returned one for its requester.
requisiciones_pendientes_de <- function(reqs, provs, conf, usuario, agenda = NULL, liabs = NULL,
                                        aprob = NULL, cfg = NULL) {
  vacio <- if (is.data.frame(reqs)) reqs[0, , drop = FALSE] else .schema_requisiciones()
  if (!is.data.frame(reqs) || !nrow(reqs) || is.null(usuario)) return(vacio)
  if (!puede(usuario, "can_view_requisiciones")) return(vacio)
  e <- requisiciones_etapas_en(reqs, provs, conf, agenda = agenda, liabs = liabs, aprob = aprob, cfg = cfg)
  suya <- tolower(trimws(reqs$creado_por)) %in% tolower(trimws(usuario$user %||% ""))
  k <- (puede(usuario, "can_edit_provisiones") & e$etapa %in% c("sin_provision", "aprobada")) |
       (puede(usuario, "can_approve_requisiciones") & e$etapa %in% "por_aprobar" & !suya) |
       (e$etapa %in% "devuelta" & suya)
  out <- reqs[k, , drop = FALSE]
  if (!nrow(out)) return(out)
  out$etapa <- e$etapa[k]
  out[order(out$creado, -dplyr::coalesce(as.integer(out$prioridad), 0L), na.last = TRUE), , drop = FALSE]
}

requisiciones_vista_en <- function(reqs, provs, conf, manual, carpetas, evid, coms,
                                   leidos = NULL, usuario = NULL, hoy = .req_hoy(), liabs = NULL,
                                   empresas = NULL, agenda = NULL, aprob = NULL, cfg = NULL, etq = NULL) {
  n <- nrow(reqs)
  pid <- reqs$provision_id
  con <- !is.na(pid)
  et <- requisiciones_etapas_en(reqs, provs, conf, agenda = agenda, liabs = liabs, aprob = aprob, cfg = cfg)
  ep <- et$ep; etapa <- et$etapa
  reqs$etapa <- etapa
  # T138: the approval stage (NA = none needed) and its last decision.
  reqs$aprobacion <- et$aprobacion
  reqs$aprobacion_auto <- et$auto %||% rep(FALSE, n)   # T165 §1
  ia <- if (is.null(aprob)) rep(NA_integer_, n) else .req_ultima_decision_i(aprob, reqs$id)
  de_a <- function(col, vacio) if (is.data.frame(aprob) && nrow(aprob)) aprob[[col]][ia] else rep(vacio, n)
  reqs$aprob_decision   <- de_a("decision", NA_character_)
  reqs$aprob_por        <- de_a("por", NA_character_)
  reqs$aprob_en         <- de_a("en", as.POSIXct(NA, tz = "UTC"))
  reqs$aprob_comentario <- de_a("comentario", NA_character_)
  reqs$aprob_motivo     <- de_a("motivo", NA_character_)
  reqs$etiqueta <- if (is.null(etq)) rep(NA_character_, n) else requisiciones_etiqueta_en(reqs, etq)   # T138 F2
  reqs$provision_perdida <- con & !(ep %in% c("provisionada", "en_pago", "pagada"))
  reqs$confirmacion_id <- .req_confirmacion_viva(conf, pid, etapa == "pagada")

  # Firmest amount.
  monto <- reqs$monto; moneda <- reqs$moneda; fuente <- ifelse(is.na(monto), NA_character_, "estimado")
  ip <- match(pid, provs$id)
  m_prov <- dplyr::coalesce(provs$amount_pago_override[ip], provs$amount_pago[ip])
  usa <- con & !is.na(ip) & !is.na(m_prov) & !(ep %in% c(NA_character_, "borrada"))
  monto[usa] <- m_prov[usa]; moneda[usa] <- provs$moneda_pago[ip][usa]; fuente[usa] <- "provision"
  if (nrow(manual) && "provision_id" %in% names(manual)) {
    im <- match(pid, manual$provision_id)
    usa <- con & !is.na(im) & !is.na(manual$Importe[im]) & !(ep %in% c(NA_character_, "borrada"))
    monto[usa] <- manual$Importe[im][usa]; moneda[usa] <- manual$Moneda[im][usa]; fuente[usa] <- "item"
  }
  vivas <- confirmaciones_vigentes(conf)
  if (!is.null(vivas) && nrow(vivas)) {
    vivas <- vivas[!is.na(vivas$provision_id), , drop = FALSE]
    vivas <- vivas[order(vivas$confirmado_at, decreasing = TRUE), , drop = FALSE]
    ic <- match(pid, vivas$provision_id)
    usa <- con & !is.na(ic) & !is.na(vivas$importe[ic])
    monto[usa] <- vivas$importe[ic][usa]; moneda[usa] <- vivas$moneda[ic][usa]; fuente[usa] <- "pago"
  }
  reqs$monto_mostrado <- monto; reqs$moneda_mostrada <- moneda; reqs$monto_fuente <- fuente

  f_prov <- dplyr::coalesce(provs$fecha_efectiva_override[ip], provs$fecha_efectiva[ip], provs$fecha_calculada[ip])
  f_prov[!(etapa %in% c("provisionada", "por_pagar", "en_agenda", "pagada"))] <- as.Date(NA)
  reqs$fecha_provision <- f_prov
  creado_dia <- as.Date(format(reqs$creado, tz = .REQ_TZ))
  reqs$dias_sin_provision <- ifelse(etapa %in% c("sin_provision", "por_aprobar", "devuelta", "aprobada"),
                                    as.integer(hoy - creado_dia), NA_integer_)

  ca <- requisiciones_carpetas_arbol(carpetas); cv <- ca[!ca$en_papelera, , drop = FALSE]
  icar <- match(reqs$carpeta_id, cv$id)
  reqs$carpeta_nombre <- cv$nombre[icar]
  reqs$carpeta_ruta   <- cv$ruta[icar]
  reqs$carpeta_color  <- cv$color[icar]
  reqs$empresa_id <- NA_character_; reqs$empresa_aviso <- NA_character_
  if (!is.null(empresas) && !.req_catalogo_vacio(empresas) && n) {
    reqs$empresa_id <- empresa_id_de(reqs$empresa, empresas)
    cabe <- .req_empresa_cabe(reqs$empresa_id, ifelse(is.na(icar), NA_character_, reqs$carpeta_id), ca, empresas)
    reqs$empresa_aviso <- ifelse(is.na(reqs$empresa_id), "no_reconocida", ifelse(cabe, NA_character_, "fuera_carpeta"))
  }

  ev <- evid[is.na(evid$papelera_en), , drop = FALSE]
  ev <- ev[order(ev$creado), , drop = FALSE]
  cuenta <- function(filtro) as.integer(vapply(reqs$id, function(k) sum(ev$requisicion_id == k & filtro), numeric(1)))
  reqs$n_adjuntos <- cuenta(ev$tipo %in% "adjunto")
  reqs$n_imagenes <- cuenta(ev$tipo %in% "adjunto" & ev$es_imagen %in% TRUE)
  reqs$n_tablas   <- cuenta(ev$tipo %in% "tabla")
  img <- ev[ev$tipo %in% "adjunto" & ev$es_imagen %in% TRUE, , drop = FALSE]
  reqs$primera_imagen_id <- img$id[match(reqs$id, img$requisicion_id)]

  reqs$n_comentarios <- as.integer(vapply(reqs$id, function(k) sum(coms$requisicion_id == k), numeric(1)))
  reqs$comentarios_sin_leer <- 0L
  if (!is.null(usuario) && nzchar(usuario %||% "")) {
    u <- tolower(usuario)
    lh <- if (is.null(leidos)) .req_t0() else leidos$leido_hasta[match(paste0(u, "|", reqs$id), leidos$id)]
    if (!length(lh)) lh <- rep(as.POSIXct(NA, tz = "UTC"), n)
    reqs$comentarios_sin_leer <- as.integer(vapply(seq_len(n), function(i) {
      k <- coms$requisicion_id == reqs$id[i] & tolower(coms$autor) != u
      if (!is.na(lh[i])) k <- k & coms$creado > lh[i]
      sum(k)
    }, numeric(1)))
  }
  reqs
}

# Everything the list needs, from strict reads (a table that cannot be read
# stop()s; the screen says so instead of showing an empty list). Paid
# requisitions are listed by default since CM35 (incluir_pagadas = FALSE
# hides them). One more strict read than before: the Agenda (en_agenda) --
# one per view, never one per requisition.
requisiciones_vista <- function(client_id, usuario = NULL, incluir_pagadas = TRUE) {
  cid <- .req_cid(client_id)
  cfg <- .req_config(cid)
  v <- requisiciones_vista_en(
    reqs     = .req_leer("requisiciones", cid),
    provs    = leer_tabla_para_escribir(S3_KEYS$pasivos_provisions, cid, .schema_pasivos_provision),
    conf     = leer_tabla_para_escribir(S3_KEYS$bancos_confirmados, cid, .schema_bancos_confirmados),
    manual   = leer_tabla_para_escribir(S3_KEYS$manual, cid, .schema_manual),
    carpetas = .req_leer("carpetas", cid),
    evid     = .req_leer("evidencia", cid),
    coms     = .req_leer("comentarios", cid),
    leidos   = if (is.null(usuario)) NULL else .req_leer("leidos", cid),
    liabs    = .req_liabs(cid),
    usuario  = usuario,
    empresas = .req_empresas(cid),
    agenda   = .req_agenda(cid, usuario),
    aprob    = .req_leer("aprobaciones", cid),   # T138
    cfg      = cfg,
    etq      = .req_leer("etiquetas", cid))      # T138 F2
  if (!incluir_pagadas) v <- v[v$etapa != "pagada", , drop = FALSE]
  attr(v, "aprobacion_activa") <- isTRUE(cfg$activo)   # T164: the budget band says which rule applies
  v
}

# ── Events (CM35; Panorama shows them, T62) ──────────────────────────────────
# Deduced, never stored: from tables that only grow (requisiciones_historial,
# pasivos_audit, bancos_confirmados) plus the live Agenda. Nothing to lose to
# concurrent writes, nothing written on the money paths. One row per event:
#   id             stable: <fuente>|<source row id>|<a or tipo> (T62 can
#                  remember which ones it already notified)
#   requisicion_id, folio, titulo, empresa
#   en             POSIXct UTC (shown in the browser's zone, CM27)
#   por            the login user, or NA = not recorded (never guessed)
#   tipo           estatus | edicion | comentario | evidencia
#   de, a          stages (estatus only; `de` NA on the first)
#   fuente, ref_id requisiciones | pasivos | bancos | agenda, and the id of
#                  the record it comes from (a provision, a confirmation...)
#   detalle        short raw detail (translate when showing, not here)
# Status sources:
#   creada -> sin_provision; ligada -> provisionada (ref_id = provision);
#   provision.converted_to_item -> en_agenda when it was sent to the Agenda
#   (pagar_hoy_id), else por_pagar; provision.deleted / cancelled ->
#   sin_provision; provision.revived -> provisionada; a confirmation ->
#   pagada (confirmado_por), its undo -> por_pagar (eliminado_por); a live
#   pending Agenda row -> en_agenda (staged_by); papelera / restaurada.
# Not used: provision.item_confirmed (written by an observer of whichever
# session has Pasivos open, with that session's user -- not who paid) and
# provision.item_reversed (the confirmation's own undo already says it).
# An event that would not change the stage is dropped, so the last event of
# a requisition always lands on the stage requisiciones_vista_en() shows.
# T138: `aprob` adds each decision as a status event (fuente "aprobaciones",
# id "aprobaciones|<decision id>|<stage>", the clave of its notice). With
# `cfg`, a requisition that needs an approval starts at por_aprobar and
# losing its provision leaves it aprobada; the ids of the events stay the
# same (an aviso's clave never changes).
requisiciones_eventos_en <- function(reqs, historial, audit, conf, agenda = NULL, aprob = NULL, cfg = NULL) {
  vacio <- tibble::tibble(id = character(), requisicion_id = character(), folio = character(),
                          titulo = character(), empresa = character(), en = .req_t0(),
                          por = character(), tipo = character(), de = character(), a = character(),
                          fuente = character(), ref_id = character(), detalle = character())
  if (!nrow(reqs)) return(vacio)
  # tipo and a may come scalar (one stage for the whole batch) or per row: both
  # are recycled to the batch first. ifelse() on a scalar tipo returned ONE
  # value, and every id of the batch took the first row's stage (Ejecutor 3).
  fila <- function(rid, en, por, tipo, a, fuente, ref_id, src_id, detalle = NA_character_) {
    n <- length(src_id); tipo <- rep_len(as.character(tipo), n); a <- rep_len(as.character(a), n)
    tibble::tibble(id = paste(fuente, src_id, ifelse(tipo == "estatus", a, tipo), sep = "|"),
                   requisicion_id = as.character(rid), en = as.POSIXct(en, tz = "UTC"),
                   por = as.character(por), tipo = tipo, a = as.character(a),
                   fuente = fuente, ref_id = as.character(ref_id), detalle = as.character(detalle))
  }
  h <- historial[historial$requisicion_id %in% reqs$id, , drop = FALSE]
  partes <- list()

  # 1. The requisition's own history.
  mapa_h <- REQ_HISTORIAL_ETAPA   # one place for the stage (T62: the avisos' clave reads it too)
  tipo_h <- c(editada = "edicion", movida = "edicion", comentario = "comentario",
              etiquetada = "edicion", etiqueta_quitada = "edicion",   # T138 F2
              evidencia = "evidencia", evidencia_papelera = "evidencia",
              evidencia_restaurada = "evidencia")
  es_est <- h$accion %in% names(mapa_h)
  if (any(es_est)) {
    x <- h[es_est, , drop = FALSE]
    partes$h_est <- fila(x$requisicion_id, x$en, x$por, "estatus", unname(mapa_h[x$accion]),
                         "requisiciones", ifelse(x$accion == "ligada", x$detalle, x$requisicion_id),
                         x$id, x$accion)
  }
  req_ap <- if (is.null(cfg)) character() else reqs$id[.req_aprobacion_requerida(reqs, cfg)]   # T138
  if (!is.null(partes$h_est) && length(req_ap)) {
    k <- partes$h_est$detalle %in% "creada" & partes$h_est$requisicion_id %in% req_ap
    partes$h_est$a[k] <- "por_aprobar"
  }
  if (is.data.frame(aprob) && nrow(aprob)) {
    x <- aprob[aprob$requisicion_id %in% reqs$id & aprob$decision %in% names(REQ_DECISIONES), , drop = FALSE]
    if (nrow(x))
      partes$aprob <- fila(x$requisicion_id, x$en, x$por, "estatus", unname(REQ_DECISIONES[x$decision]),
                           "aprobaciones", x$id, x$id, x$decision)
  }
  es_otro <- h$accion %in% names(tipo_h)
  if (any(es_otro)) {
    x <- h[es_otro, , drop = FALSE]
    partes$h_otro <- fila(x$requisicion_id, x$en, x$por, unname(tipo_h[x$accion]), NA_character_,
                          "requisiciones", x$requisicion_id, x$id, x$accion)
  }

  # Every provision a requisition has had: its current one and every "ligada".
  ligas <- unique(rbind(
    data.frame(rid = reqs$id, pid = reqs$provision_id, stringsAsFactors = FALSE),
    data.frame(rid = h$requisicion_id[h$accion %in% "ligada"],
               pid = h$detalle[h$accion %in% "ligada"], stringsAsFactors = FALSE)))
  ligas <- ligas[!is.na(ligas$pid) & nzchar(ligas$pid), , drop = FALSE]
  rid_de <- function(pids) ligas$rid[match(pids, ligas$pid)]

  # 2. Pasivos' audit of those provisions.
  if (nrow(ligas) && is.data.frame(audit) && nrow(audit)) {
    au <- audit[audit$target_id %in% ligas$pid & audit$action_type %in%
                  c("provision.converted_to_item", "provision.deleted", "provision.cancelled",
                    "provision.revived"), , drop = FALSE]
    if (nrow(au)) {
      a_ <- ifelse(au$action_type %in% c("provision.deleted", "provision.cancelled"), "sin_provision",
            ifelse(au$action_type %in% "provision.revived", "provisionada",
            ifelse(.req_audit_a_agenda(au$payload_after), "en_agenda", "por_pagar")))
      partes$audit <- fila(rid_de(au$target_id), au$ts, au$user, "estatus", a_, "pasivos",
                           au$target_id, au$id, sub("^provision\\.", "", au$action_type))
      k <- partes$audit$a %in% "sin_provision" & partes$audit$requisicion_id %in% req_ap   # T138
      partes$audit$a[k] <- "aprobada"
    }
  }

  # 3. Confirmations (not the "recovered" rows: the original's undo says it).
  if (nrow(ligas) && is.data.frame(conf) && nrow(conf)) {
    cf <- conf[conf$provision_id %in% ligas$pid & !(conf$action %in% "recovered"), , drop = FALSE]
    if (nrow(cf)) {
      partes$pago <- fila(rid_de(cf$provision_id), cf$confirmado_at, cf$confirmado_por, "estatus",
                          "pagada", "bancos", cf$confirmacion_id, cf$confirmacion_id, "confirmada")
      un <- cf[cf$eliminado %in% TRUE & !is.na(cf$eliminado_at), , drop = FALSE]
      if (nrow(un))
        partes$anulado <- fila(rid_de(un$provision_id), un$eliminado_at, un$eliminado_por, "estatus",
                               "por_pagar", "bancos", un$confirmacion_id,
                               paste0(un$confirmacion_id, "-anulada"), "anulada")
    }
  }

  # 4. The live Agenda: a pending row sent from anywhere (the Calendario too).
  pend <- agenda_pendientes(agenda)   # the Agenda's own "pending" (T60)
  if (nrow(ligas) && is.data.frame(pend) && nrow(pend) && "provision_id" %in% names(pend)) {
    ag <- pend[pend$provision_id %in% ligas$pid, , drop = FALSE]
    if (nrow(ag))
      partes$agenda <- fila(rid_de(ag$provision_id), ag$staged_at, ag$staged_by, "estatus",
                            "en_agenda", "agenda", ag$id, ag$id, "agenda")
  }

  ev <- dplyr::bind_rows(partes)
  if (!nrow(ev)) return(vacio)
  ev$por[!is.na(ev$por) & tolower(trimws(ev$por)) %in% c("", "anon", "unknown", "user", "system")] <- NA_character_
  # radix: byte order, not the locale's collation (Windows' is slow on text).
  ev <- ev[order(ev$requisicion_id, ev$en, ev$id, method = "radix"), , drop = FALSE]

  # The stage walk: from -> to, dropping what changes nothing; "restaurada"
  # goes back to the stage before the trash.
  # Indices grouped once (split), plain vectors in the loop: linear in the
  # number of status events, never requisitions x events.
  es <- which(ev$tipo == "estatus")
  a_v <- ev$a; de_v <- rep(NA_character_, nrow(ev)); quedan <- rep(TRUE, nrow(ev))
  for (k in split(es, ev$requisicion_id[es])) {
    actual <- NA_character_; antes_papelera <- NA_character_
    for (j in k) {
      a_j <- a_v[j]
      if (a_j == "restaurada") a_j <- if (is.na(antes_papelera)) "sin_provision" else antes_papelera
      if (a_j == "papelera") antes_papelera <- actual
      if (!is.na(actual) && a_j == actual) { quedan[j] <- FALSE; next }
      de_v[j] <- actual; a_v[j] <- a_j; actual <- a_j
    }
  }
  ev$a <- a_v; ev$de <- de_v
  ev <- ev[quedan, , drop = FALSE]

  i <- match(ev$requisicion_id, reqs$id)
  ev$folio <- reqs$folio[i]; ev$titulo <- reqs$titulo[i]; ev$empresa <- reqs$empresa[i]
  ev[, names(vacio)]
}

# provision.converted_to_item payloads: was it sent to the Agenda too?
# Vectorized, no JSON parse per row: pasivos_log_audit() serializes with
# jsonlite (auto_unbox, na = "string"), so a sent item reads
# "pagar_hoy_id":"<id>" and one not sent reads null or "NA".
.req_audit_a_agenda <- function(payload) {
  p <- as.character(payload); p[is.na(p)] <- ""
  m <- regmatches(p, regexpr('"pagar_hoy_id"\\s*:\\s*"[^"]*"', p))
  v <- rep(NA_character_, length(p))
  v[grepl('"pagar_hoy_id"\\s*:\\s*"', p)] <- sub('^.*:\\s*"([^"]*)"$', "\\1", m)
  !is.na(v) & nzchar(v) & v != "NA"
}

# Strict reads of every source: if one cannot be read this stop()s, so a
# timeline is never shown incomplete as if it were complete (the caller says
# so). `desde`: only events on or after it (the walk still sees the whole
# history, so `de` is right).
requisiciones_eventos <- function(client_id, desde = NULL, usuario = NULL) {
  cid <- .req_cid(client_id)
  ev <- requisiciones_eventos_en(
    reqs      = .req_leer("requisiciones", cid),
    historial = .req_leer("historial", cid),
    audit     = leer_tabla_para_escribir(S3_KEYS$pasivos_audit, cid, .schema_pasivos_audit),
    conf      = leer_tabla_para_escribir(S3_KEYS$bancos_confirmados, cid, .schema_bancos_confirmados),
    agenda    = .req_agenda(cid, usuario),
    aprob     = .req_leer("aprobaciones", cid),   # T138
    cfg       = .req_config(cid))
  if (!is.null(desde)) ev <- ev[!is.na(ev$en) & ev$en >= as.POSIXct(desde, tz = "UTC"), , drop = FALSE]
  ev
}

# ── CM35 helpers: the Agenda, the live confirmation ──────────────────────────

# The Agenda as S3 holds it, strictly: the shared file when sync is on, else
# this user's (safe_load_pagar_hoy() decides, and stop()s on a failed read).
.req_agenda <- function(cid, usuario = NULL) safe_load_pagar_hoy(username = usuario, client_id = cid)

# provision_ids with a pending Agenda row. "Pending" is the Agenda's own
# criterion, agenda_pendientes() (R/agenda_filas.R, T60): what the Agenda and
# Panorama show is exactly what makes a requisition "en_agenda".
.req_provisiones_en_agenda <- function(agenda) {
  pend <- agenda_pendientes(agenda)
  if (is.null(pend) || !nrow(pend) || !"provision_id" %in% names(pend)) return(character())
  unique(pend$provision_id[!is.na(pend$provision_id)])
}

# The newest live confirmation carrying each provision_id (only where `cual`).
.req_confirmacion_viva <- function(conf, provision_id, cual = rep(TRUE, length(provision_id))) {
  out <- rep(NA_character_, length(provision_id))
  vivas <- confirmaciones_vigentes(conf)
  if (is.null(vivas) || !nrow(vivas) || !any(cual)) return(out)
  vivas <- vivas[!is.na(vivas$provision_id), , drop = FALSE]
  vivas <- vivas[order(vivas$confirmado_at, decreasing = TRUE), , drop = FALSE]
  i <- match(provision_id, vivas$provision_id)
  out[cual] <- vivas$confirmacion_id[i][cual]
  out
}

# For Calendario, Pasivos and the confirmation history: the requisition(s)
# behind these provisions, paid and trashed ones included (read-only there).
# Vectorized; zero rows when none.
requisicion_de_provision <- function(client_id, provision_id) {
  provision_id <- as.character(provision_id)
  v <- requisiciones_vista(client_id, incluir_pagadas = TRUE)
  v[!is.na(v$provision_id) & v$provision_id %in% provision_id, , drop = FALSE]
}

# For "Agregar evidencia a una provisión": provisions with no requisition
# yet, alive (provisionada, en_pago, or pagada -- a paid one may need its
# evidence too), with the firmest date and amount the provision itself has.
# Strict reads.
provisiones_para_evidencia <- function(client_id) {
  cid <- .req_cid(client_id)
  provs <- leer_tabla_para_escribir(S3_KEYS$pasivos_provisions, cid, .schema_pasivos_provision)
  conf  <- leer_tabla_para_escribir(S3_KEYS$bancos_confirmados, cid, .schema_bancos_confirmados)
  reqs  <- .req_leer("requisiciones", cid)
  provs <- provs[!is.na(provs$id) & !(provs$id %in% reqs$provision_id), , drop = FALSE]
  provs$etapa <- etapa_de_provision_en(provs, conf, provs$id, liabs = .req_liabs(cid))
  provs <- provs[provs$etapa %in% c("provisionada", "en_pago", "pagada"), , drop = FALSE]
  tibble::tibble(
    id         = provs$id,
    fecha      = dplyr::coalesce(provs$fecha_efectiva_override, provs$fecha_efectiva, provs$fecha_calculada),
    empresa    = provs$empresa,
    parte      = provs$parte,
    referencia = dplyr::coalesce(provs$referencia, provs$documento, provs$notas),
    monto      = dplyr::coalesce(provs$amount_pago_override, provs$amount_pago),
    moneda     = provs$moneda_pago,
    etapa      = provs$etapa)
}

# One requisition per provision chosen, as if created from the tab: title
# from the provision's reference (or its counterpart), linked from birth.
# Returns the ids created; stops at the first failure (those before it stay).
requisiciones_desde_provisiones <- function(client_id, provision_ids, carpeta_id, por, home = NULL) {
  cid <- .req_cid(client_id)
  disp <- provisiones_para_evidencia(cid)
  disp <- disp[disp$id %in% provision_ids, , drop = FALSE]
  creadas <- character()
  for (i in seq_len(nrow(disp))) {
    p <- disp[i, ]
    # T61: a provision with no company cannot say whose it is.
    if (is.na(.req_txt(p$empresa))) .req_error("requisiciones.error.empresa_no_reconocida")
    titulo <- .req_txt(p$referencia) %||% NA_character_
    if (is.na(titulo)) titulo <- .req_txt(p$parte) %||% NA_character_
    if (is.na(titulo)) titulo <- p$id
    r <- requisicion_crear(cid, list(
      titulo = substr(titulo, 1L, REQ_MAX_TITULO), empresa = p$empresa, proveedor = p$parte,
      monto = p$monto, moneda = p$moneda, carpeta_id = carpeta_id, provision_id = p$id), por, home = home)
    creadas <- c(creadas, r$id)
  }
  creadas
}

# Counts for the paper clip: one row per requisition given (rows of
# requisiciones_vista() / requisicion_de_provision()).
adjuntos_resumen <- function(requisicion) {
  if (is.null(requisicion) || !nrow(requisicion))
    return(tibble::tibble(id = character(), adjuntos = integer(), imagenes = integer(),
                          tablas = integer(), total = integer(), primera_imagen_id = character()))
  tibble::tibble(
    id = requisicion$id,
    adjuntos = as.integer(requisicion$n_adjuntos %||% 0L),
    imagenes = as.integer(requisicion$n_imagenes %||% 0L),
    tablas = as.integer(requisicion$n_tablas %||% 0L),
    total = as.integer((requisicion$n_adjuntos %||% 0L) + (requisicion$n_tablas %||% 0L)),
    primera_imagen_id = as.character(requisicion$primera_imagen_id %||% NA_character_))
}

# ── Liga con Pasivos y Calendario (E3) ───────────────────────────────────────

# What the provision form starts with when "Crear provisión" is pressed on a
# requisition (a row of requisiciones_vista()). Only the requisition's own
# data; the form decides what it keeps and the person can change all of it.
# NA where the requisition has nothing.
requisicion_prefill_provision <- function(fila) {
  txt <- function(x) if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(trimws(x[1]))) NA_character_ else trimws(x[1])
  num <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) NA_real_ else as.numeric(x[1])
  folio <- txt(fila$folio); titulo <- txt(fila$titulo)
  list(
    requisicion_id = txt(fila$id),
    folio          = folio,
    empresa        = txt(fila$empresa),
    parte          = txt(fila$proveedor),
    monto          = num(fila$monto),
    moneda         = txt(fila$moneda),
    referencia     = substr(paste(stats::na.omit(c(folio, titulo)), collapse = " · "), 1L, REQ_MAX_TITULO),
    notas          = txt(fila$notas))
}

# Who may open a requisition's evidence read-only from Calendario, Pasivos or
# the confirmation history: only whoever sees Requisiciones (Luis,
# 2026-11-10). Without it the clip is not even shown.
requisiciones_puede_ver_evidencia <- function(usuario) puede(usuario, "can_view_requisiciones")

# The clip for other tabs' rows (Calendario, Pasivos, confirmation history):
# per provision with a live (not trashed) requisition, how many pieces of
# evidence it has. Cheap: two strict reads. A provision without a
# requisition has no row.
requisiciones_clip_por_provision <- function(client_id, provision_ids) {
  cid <- .req_cid(client_id)
  vacia <- tibble::tibble(provision_id = character(), requisicion_id = character(), total = integer())
  pids <- unique(stats::na.omit(as.character(provision_ids)))
  if (!length(pids)) return(vacia)
  reqs <- .req_leer("requisiciones", cid)
  reqs <- reqs[!is.na(reqs$provision_id) & reqs$provision_id %in% pids & is.na(reqs$papelera_en), , drop = FALSE]
  reqs <- reqs[!duplicated(reqs$provision_id), , drop = FALSE]
  if (!nrow(reqs)) return(vacia)
  ev <- .req_leer("evidencia", cid)
  ev <- ev[is.na(ev$papelera_en) & ev$requisicion_id %in% reqs$id, , drop = FALSE]
  tibble::tibble(provision_id = reqs$provision_id, requisicion_id = reqs$id,
                 total = as.integer(vapply(reqs$id, function(k) sum(ev$requisicion_id == k), numeric(1))))
}

# What shared$req_clip() answers: only for whoever sees Requisiciones (Luis,
# 2026-11-10), and never an error -- no client, no permission or a failed
# read is "no clip" (the other tab must keep working).
requisiciones_clip <- function(client_id, usuario, provision_ids) {
  vacia <- tibble::tibble(provision_id = character(), requisicion_id = character(), total = integer())
  if (!requisiciones_puede_ver_evidencia(usuario)) return(vacia)
  if (is.null(client_id) || !length(client_id) || is.na(client_id[1]) || !nzchar(client_id[1])) return(vacia)
  tryCatch(requisiciones_clip_por_provision(client_id[1], provision_ids), error = function(e) {
    message("[requisiciones] clip: ", conditionMessage(e))
    vacia
  })
}

# Translated stage name, for badges and chips.
requisiciones_etapa_nombre <- function(etapa)
  vapply(etapa, function(e) tr(paste0("requisiciones.etapa.", e)), character(1), USE.NAMES = FALSE)
