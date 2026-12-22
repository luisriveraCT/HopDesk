# =============================================================================
# R/panorama_datos.R
# Panorama (front B): what the screen shows, computed from data the session
# already holds. Pure functions -- no Shiny, no S3 -- so each one is tested on
# its own (tests/test_panorama_datos.R). R/panorama_module.R only draws them.
#
# Amounts are never added across currencies: every total is one row per
# currency (Moneda, total, n), MXN first.
# =============================================================================

PANORAMA_DIAS_PASIVOS <- 3L     # "Pasivos en 3 días"
PANORAMA_DESTACADOS   <- 3L     # slides in Destacados

# SAP data is stale (Panorama's neblina, the job skips the client's email)
# when its date, in the client's time zone, is before today - SAP_DIAS_VIEJO:
# calendar days, so data refreshed on a Monday is still fine all of the next
# Monday. The one rule for both (T46; SAP is refreshed about once a week).
SAP_DIAS_VIEJO <- 7L
sap_viejo <- function(ts, ahora = Sys.time(), tz = "America/Mexico_City") {
  if (is.null(ts) || !length(ts) || is.na(ts[1])) return(TRUE)   # no date: never trusted
  dia <- function(t) as.Date(format(as.POSIXct(t, tz = "UTC"), "%Y-%m-%d", tz = tz))
  dia(ts[1]) < dia(ahora) - SAP_DIAS_VIEJO
}

# ── SAP por libro (T151, T151b) ─────────────────────────────────────────────────────
# Each ledger has its own snapshot and its own date: Cuentas por pagar may be
# refreshed every day while Cobranza waits a week. One stale ledger never
# makes the whole email stale or "sin cierre"; the email names it (Luis,
# T151). Refreshing once a day or every two days is normal: most terms are
# 15 days or more, so SAP_DIAS_VIEJO stays at 7.

# Is `x` one date per ledger (named AR and AP)?
sap_es_por_libro <- function(x) !is.null(x) && !is.null(names(x)) && all(c("AR", "AP") %in% names(x))

# The SAP dates as c(AR = , AP = ). One date that is not per ledger (a
# semana.rds written before T151) stands for both ledgers.
sap_por_libro <- function(x) {
  if (is.null(x) || !length(x)) x <- as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC")
  if (sap_es_por_libro(x)) return(x[c("AR", "AP")])
  stats::setNames(rep(x[1], 2L), c("AR", "AP"))
}

# The newest date, NULL when there is none (what a single line shows).
sap_reciente <- function(x) {
  if (is.null(x) || !length(x) || all(is.na(x))) return(NULL)
  r <- max(x, na.rm = TRUE); names(r) <- NULL; r
}

# The state of each ledger, pure: the job's emails and Panorama use it
# (T151b). `guardado`: dates named by ledger, c(AR = , AP = ); unnamed dates
# count as one ledger each. list(libros, faltan, viejos, todos_viejos,
# reciente): `viejos` = stale by sap_viejo();
# `todos_viejos` = no ledger has a usable date.
sap_libros_estado <- function(guardado, ahora = Sys.time(), tz = ZONA_OMISION) {
  g <- guardado
  if (is.null(g) || !length(g)) g <- as.POSIXct(numeric(), origin = "1970-01-01", tz = "UTC")
  if (length(g) && is.null(names(g))) names(g) <- paste0("libro", seq_along(g))
  falta <- is.na(g)
  viejo <- vapply(seq_along(g), function(i) !falta[i] && isTRUE(sap_viejo(g[i], ahora, tz)), logical(1))
  list(libros = g, faltan = names(g)[falta], viejos = names(g)[viejo],
       todos_viejos = !any(!falta & !viejo), reciente = sap_reciente(g))
}

# Feed kinds (the chips): comunicado, solicitud, actividad, requisiciones
# (T62), alerta.
PANORAMA_TIPOS_FEED <- c("com", "sol", "act", "req", "ale", "obs")   # T155: obs = Observaciones (a normal publication: whoever sees the feed, the active client's)

# ── Mis avisos de requisiciones (T62) ────────────────────────────────────────
# Each user chooses whose requisitions reach them as avisos, saved in their
# preferences (prefs_guardar(), key req_avisos):
#   ninguna  no avisos: they are only seen in Requisiciones
#   mias     (default) the ones I am part of: I created, commented or acted on it
#   mias_y   mine plus those of the people I choose (by user id, account_code)
#   todas    every requisition of the client
REQ_AVISOS_MODOS <- c("ninguna", "mias", "mias_y", "todas")

# A stored preference (anything: missing, old, hand-edited) as
# list(modo, personas): an unknown mode is the default; people only count
# with mias_y, as unique non-empty ids.
req_avisos_pref <- function(x) {
  modo <- if (is.list(x)) as.character(x$modo %||% "")[1] else ""
  if (is.na(modo) || !modo %in% REQ_AVISOS_MODOS) modo <- "mias"
  personas <- if (is.list(x)) as.character(unlist(x$personas %||% character())) else character()
  personas <- unique(trimws(personas[!is.na(personas)]))
  personas <- personas[nzchar(personas)]
  list(modo = modo, personas = if (identical(modo, "mias_y")) personas else character())
}

# The people one may choose (the client's live users with a client tier, by
# id; a HopDesk staff account is never listed), as data.frame(id, nombre).
req_avisos_personas <- function(u) {
  vacio <- data.frame(id = character(), nombre = character(), stringsAsFactors = FALSE)
  if (!is.data.frame(u) || !nrow(u) || !"account_code" %in% names(u)) return(vacio)
  vivo <- !(u$deleted %in% TRUE) & !(u$activo %in% FALSE) & u$tier %in% niveles_cliente() &
    !is.na(u$account_code) & nzchar(u$account_code %||% "")
  u <- u[vivo, , drop = FALSE]
  if (!nrow(u)) return(vacio)
  nombre <- if ("display_name" %in% names(u)) u$display_name else rep(NA_character_, nrow(u))
  out <- data.frame(id = u$account_code, nombre = ifelse(is.na(nombre) | !nzchar(nombre %||% ""), u$username, nombre),
                    stringsAsFactors = FALSE)
  out[order(tolower(out$nombre)), , drop = FALSE]
}

# ── De quién recibo avisos (T68) ─────────────────────────────────────────────
# One preference per person, on the side of who RECEIVES (T68_paso0.md):
# preferencias.rds, datos$avisos_de =
#   list(v = 1, mio = TRUE/FALSE,
#        canales = list(<canal> = list(base = "todos"|"nadie", cambia = <account_codes>)))
# `cambia`: the people who go against the base ("todos menos dos" is two
# codes), so whoever joins later gets what the column says. Channels: the
# requisitions (req) and the activity kinds of ALERTAS_ACCIONES (crear,
# archivo_pago, confirmar_pago, bancos). Nothing here reads S3.
AVISOS_DE_CANALES <- c("req", "crear", "archivo_pago", "confirmar_pago", "bancos")

# The actions of an activity channel (ALERTAS_ACCIONES, read when called).
avisos_de_acciones <- function(canal) {
  if (identical(canal, "req")) return(character())
  names(Filter(function(d) identical(d$columna, canal), ALERTAS_ACCIONES))
}

avisos_de_vacio <- function(mio = TRUE) {
  list(v = 1L, mio = isTRUE(mio),
       canales = stats::setNames(lapply(AVISOS_DE_CANALES, function(c) list(base = "nadie", cambia = character())),
                                 AVISOS_DE_CANALES))
}

# Any stored value (missing, old, hand-edited) as a clean preference; with
# `codigos`, people that no longer exist drop out of `cambia`.
avisos_de_normalizar <- function(x, codigos = NULL) {
  out <- avisos_de_vacio()
  if (!is.list(x)) return(out)
  if (!is.null(x$mio)) out$mio <- isTRUE(as.logical(unlist(x$mio))[1])
  for (c in AVISOS_DE_CANALES) {
    k <- if (is.list(x$canales)) x$canales[[c]] else NULL
    if (!is.list(k)) next
    base <- as.character(unlist(k$base))[1]
    if (is.na(base) || !base %in% c("todos", "nadie")) base <- "nadie"
    cam <- unique(trimws(as.character(unlist(k$cambia))))
    cam <- cam[!is.na(cam) & nzchar(cam)]
    if (!is.null(codigos)) cam <- intersect(cam, codigos)
    out$canales[[c]] <- list(base = base, cambia = cam)
  }
  out
}

# Does this preference take channel `canal` from the author with this code?
avisos_de_recibe <- function(pref, canal, autor_code) {
  k <- pref$canales[[canal]]
  if (is.null(k)) return(FALSE)
  dentro <- length(autor_code) == 1L && !is.na(autor_code) && autor_code %in% k$cambia
  if (identical(k$base, "todos")) !dentro else dentro
}

# Without avisos_de, it is worked out when read (nothing is written until the
# person saves): "lo mío" and requisitions from req_avisos (T62); each
# activity channel from the matrix of "Alertas del equipo" (the authors
# marked in that column; codigo_de maps username -> account_code).
avisos_de_migrar <- function(req_avisos, matriz, codigo_de) {
  pf <- req_avisos_pref(req_avisos)
  out <- avisos_de_vacio(mio = !identical(pf$modo, "ninguna"))
  out$canales$req <- switch(pf$modo,
    todas  = list(base = "todos", cambia = character()),
    mias_y = list(base = "nadie", cambia = pf$personas),
    list(base = "nadie", cambia = character()))
  if (is.data.frame(matriz) && nrow(matriz) && "usuario" %in% names(matriz)) {
    for (c in setdiff(AVISOS_DE_CANALES, "req")) {
      if (!c %in% names(matriz)) next
      us <- tolower(trimws(as.character(matriz$usuario[matriz[[c]] %in% TRUE])))
      cod <- unname(codigo_de[us])
      cod <- unique(cod[!is.na(cod) & nzchar(cod)])
      out$canales[[c]] <- list(base = "nadie", cambia = cod)
    }
  }
  out
}

# A person's preference as it stands: their avisos_de, or the migration.
# `datos`: their preferencias datos (a list).
avisos_de_de <- function(datos, matriz = NULL, codigo_de = character(), codigos = NULL) {
  if (is.list(datos) && is.list(datos$avisos_de)) return(avisos_de_normalizar(datos$avisos_de, codigos))
  avisos_de_normalizar(avisos_de_migrar(if (is.list(datos)) datos$req_avisos, matriz, codigo_de), codigos)
}

# The channels a reader may have (T68 condition: permission by ACTION): an
# activity channel if they hold the permission of at least one of its
# actions; requisitions with can_view_requisiciones.
avisos_de_canales_de <- function(usuario) {
  si <- function(p) isTRUE(tryCatch(puede(usuario, p), error = function(e) FALSE))
  ok <- vapply(AVISOS_DE_CANALES, function(c) {
    if (identical(c, "req")) return(si("can_view_requisiciones"))
    any(vapply(avisos_de_acciones(c), function(a) si(ALERTAS_ACCIONES[[a]]$permiso), logical(1)))
  }, logical(1))
  AVISOS_DE_CANALES[ok]
}

# Saving: a channel the reader may not have goes back to "nadie", whatever
# came from the browser.
avisos_de_recortar <- function(pref, canales) {
  for (c in setdiff(AVISOS_DE_CANALES, canales)) pref$canales[[c]] <- list(base = "nadie", cambia = character())
  pref
}

# From the grid (t$casillas(): data.frame(id = account_code, <canal> = logical))
# to base + exceptions: whichever needs fewer exceptions, so "todos menos
# dos" is stored as two codes and a newcomer gets "todos".
avisos_de_desde_tabla <- function(tab, canales, mio) {
  pref <- avisos_de_vacio(mio)
  for (c in intersect(canales, names(tab))) {
    si <- tab[[c]] %in% TRUE
    pref$canales[[c]] <- if (length(si) && sum(si) * 2L > length(si))
      list(base = "todos", cambia = as.character(tab$id[!si]))
    else list(base = "nadie", cambia = as.character(tab$id[si]))
  }
  pref
}

# For JSON: `cambia` always an array, even of one (auto_unbox would make it
# a string).
avisos_de_para_guardar <- function(pref) {
  pref$canales <- lapply(pref$canales, function(k) list(base = k$base, cambia = I(as.character(k$cambia))))
  pref
}

# Saving the panel: the server decides the channels again (permission by
# action), never the browser -- a channel this reader may not have is
# "nadie" whatever the grid says -- and the block is replaced whole
# (prefs_reemplazar(), R/avisos.R). `estado`: data.frame(id, <canal> = logical).
# casa: HopDesk staff save in THEIR home client (Coordinador, 2026-11-20),
# avisos_de_clientes[[<client seen>]], never in the client's folder; without
# requisitions nor "lo mio" (they are not one of the client's users).
avisos_de_guardar <- function(client_id, usuario, estado, mio, casa = NULL) {
  canales <- avisos_de_canales_de(usuario)
  if (!is.null(casa)) { canales <- setdiff(canales, "req"); mio <- FALSE }
  tab <- estado[, c("id", intersect(canales, names(estado))), drop = FALSE]
  pref <- avisos_de_recortar(avisos_de_desde_tabla(tab, canales, mio), canales)
  if (is.null(casa)) prefs_reemplazar(client_id, usuario$user, "avisos_de", avisos_de_para_guardar(pref))
  else prefs_reemplazar(casa, usuario$user, "avisos_de_clientes", avisos_de_para_guardar(pref), sub = tolower(client_id))
  invisible(pref)
}

# A staff member's preference for the client they see, from their home's
# datos: the saved block, or -- never saved -- every activity their
# permission gives them (as before T68).
avisos_de_staff_de <- function(datos_casa, client_id) {
  b <- if (is.list(datos_casa) && is.list(datos_casa$avisos_de_clientes)) datos_casa$avisos_de_clientes[[tolower(client_id)]]
  if (is.list(b)) return(avisos_de_normalizar(b))
  p <- avisos_de_vacio(mio = FALSE)
  for (c in setdiff(AVISOS_DE_CANALES, "req")) p$canales[[c]] <- list(base = "todos", cambia = character())
  p
}

# The grid's rows: the people one may choose (req_avisos_personas()) with
# their tier and job title for the groups, and one logical per channel
# from the preference.
avisos_de_filas <- function(u, pref, canales, yo_code = NA_character_) {
  p <- req_avisos_personas(u)
  if (!nrow(p)) return(data.frame(id = character(), nombre = character(), nivel = character(), puesto = character(),
                                  stringsAsFactors = FALSE))
  k <- match(p$id, u$account_code)
  p$nivel  <- vapply(as.character(u$tier[k]), function(t) tryCatch(nivel_nombre(t), error = function(e) t), character(1))
  pu <- if ("puesto" %in% names(u)) as.character(u$puesto[k]) else rep(NA_character_, nrow(p))
  pu <- trimws(gsub("\\s+", " ", pu))
  p$puesto <- ifelse(is.na(pu) | !nzchar(pu), tr("panorama.avisos_de.sin_puesto"), tools::toTitleCase(tolower(pu)))
  if (!is.na(yo_code)) p$nombre[p$id == yo_code] <- paste(p$nombre[p$id == yo_code], tr("panorama.avisos_de.tu"))
  for (c in canales) p[[c]] <- vapply(p$id, function(id) avisos_de_recibe(pref, c, id), logical(1), USE.NAMES = FALSE)
  rownames(p) <- NULL
  p
}

# The feed's activity, by the reader's preference: an "act" aviso
# (clave "act|<acción>|<autor>") stays only if the reader takes its channel
# from that author. Permission already filtered it (avisos_visibles());
# the preference never opens what the permission closed. Other avisos stay.
avisos_de_filtrar_feed <- function(df, pref, codigo_de) {
  if (!is.data.frame(df) || !nrow(df) || !"clave" %in% names(df)) return(df)
  cl <- as.character(df$clave)
  m <- regmatches(cl, regexec("^act\\|([a-z_]+)\\|(.+)$", cl))
  queda <- vapply(m, function(x) {
    if (length(x) != 3L) return(TRUE)
    def <- ALERTAS_ACCIONES[[x[2]]]
    if (is.null(def)) return(TRUE)
    avisos_de_recibe(pref, def$columna, unname(codigo_de[tolower(x[3])]))
  }, logical(1))
  df[queda, , drop = FALSE]
}

# The client's live readers (usuarios.rds as stored): username, tier,
# resolved permissions and account_code; staff never.
avisos_de_lectores <- function(usuarios, config = NULL) {
  if (!is.data.frame(usuarios) || !nrow(usuarios)) return(list())
  col <- function(n, def) if (n %in% names(usuarios)) usuarios[[n]] else rep(def, nrow(usuarios))
  user <- tolower(trimws(as.character(col("username", NA_character_))))
  tier <- as.character(col("tier", NA_character_))
  perm <- as.character(col("permisos", "{}"))
  code <- as.character(col("account_code", NA_character_))
  vivo <- !(col("deleted", FALSE) %in% TRUE) & !(col("activo", TRUE) %in% FALSE) &
    tier %in% niveles_cliente() & !is.na(user) & nzchar(user)
  lapply(which(vivo), function(i) list(
    user = user[i], tier = tier[i], code = code[i],
    permisos = permisos_resueltos(tier[i], if (is.na(perm[i])) "{}" else perm[i], config)))
}

# username -> account_code, for the authors of the feed and the matrix.
avisos_de_codigos <- function(usuarios) {
  if (!is.data.frame(usuarios) || !nrow(usuarios) || !all(c("username", "account_code") %in% names(usuarios)))
    return(character())
  stats::setNames(as.character(usuarios$account_code), tolower(trimws(as.character(usuarios$username))))
}

# The gate (T68, Coordinador 2026-11-20): an "act" is published when at
# least one other live user of the client holds the permission of its
# action -- permissions only, never preferences, so nothing outside the
# client is read and what anyone (staff included) chooses always finds it
# published; the preference filters when shown (avisos_de_filtrar_feed()).
# One aviso per action, never one per reader. Pure: the caller reads
# usuarios and config strictly.
avisos_de_alguien_puede <- function(usuarios, config, accion, autor) {
  def <- ALERTAS_ACCIONES[[accion %||% ""]]
  if (is.null(def)) return(FALSE)
  autor <- tolower(trimws(autor %||% ""))
  for (l in avisos_de_lectores(usuarios, config)) {
    if (identical(l$user, autor)) next
    if (isTRUE(tryCatch(puede(l, def$permiso), error = function(e) FALSE))) return(TRUE)
  }
  FALSE
}

.pan_num <- function(x) { x <- suppressWarnings(as.numeric(x)); x[is.na(x)] <- 0; x }

# One row per currency, the client's base first, then alphabetical; a row
# without a currency is in the base (monedas fase 3, T39).
.pan_por_moneda <- function(moneda, importe, base = MONEDA_BASE_OMISION) {
  vacio <- data.frame(moneda = character(), total = numeric(), n = integer(), stringsAsFactors = FALSE)
  if (!length(moneda)) return(vacio)
  moneda <- toupper(trimws(ifelse(is.na(moneda) | !nzchar(trimws(moneda)), base, moneda)))
  t <- tapply(.pan_num(importe), moneda, sum)
  n <- tapply(rep(1L, length(moneda)), moneda, sum)
  out <- data.frame(moneda = names(t), total = as.numeric(t), n = as.integer(n[names(t)]),
                    stringsAsFactors = FALSE, row.names = NULL)
  out[order(out$moneda != base, out$moneda), , drop = FALSE]
}

# ── Hoy ──────────────────────────────────────────────────────────────────────

# Pagos de hoy: what the Agenda de Hoy holds to pay, still pending -- the twin
# of the Agenda's own "↓ Pagos" (T60): its rows through agenda_pendientes()
# (R/agenda_filas.R), ledger AP, Importe summed by currency with its sign,
# whatever the due date (it used to keep FechaVenc <= today, so an item due
# after today was in the Agenda and not here) and partial payments included.
# The Hoy card, the Clima's "N pagos" and the Cinta read this. `hoy` is kept
# for the callers; the breakdown below is what uses the day.
panorama_pagos_hoy <- function(ph, hoy = Sys.Date(), base = MONEDA_BASE_OMISION) {
  f <- agenda_pendientes(ph, "AP")
  if (is.null(f) || !nrow(f)) return(.pan_por_moneda(character(), numeric(), base))
  .pan_por_moneda(f$Moneda, .pan_num(f$Importe), base)
}

# Under the card (T60): of those same rows, the overdue ones (due before
# `hoy`, the user's day) and the ones paid ahead (due after it), each by
# currency, never added up across currencies.
panorama_pagos_desglose <- function(ph, hoy, base = MONEDA_BASE_OMISION) {
  vacio <- .pan_por_moneda(character(), numeric(), base)
  f <- agenda_pendientes(ph, "AP")
  if (is.null(f) || !nrow(f)) return(list(vencidos = vacio, anticipados = vacio))
  venc <- as.Date(f$FechaVenc)
  parte <- function(k) if (any(k)) .pan_por_moneda(f$Moneda[k], .pan_num(f$Importe[k]), base) else vacio
  list(vencidos    = parte(!is.na(venc) & venc < hoy),
       anticipados = parte(!is.na(venc) & venc > hoy))
}

# T89: the ledger's rows that still count, the way the Calendar counts them.
# df_combined_AR/AP (R/ledger_module.R) only MARK a confirmed invoice
# (confirmed = TRUE) and do not apply the intercompany filter: the Calendar
# does both afterwards (df_calendar: apply_ic_filter() with the ledger's IC
# mode, then to_calendar_data() drops confirmed). Panorama read df_combined
# raw, so "Por cobrar hoy" added confirmed (already paid) and IC invoices.
# Every Panorama figure on the ERP's invoices goes through here.
PANORAMA_CODIGO_COL <- c(AR = "Código de cliente", AP = "Código de proveedor")

panorama_filas_vigentes <- function(df, ledger, shared) {
  if (is.null(df) || !is.data.frame(df) || !nrow(df)) return(df)
  if ("confirmed" %in% names(df)) df <- df[is.na(df[["confirmed"]]) | !df[["confirmed"]], , drop = FALSE]
  if (!nrow(df)) return(df)
  # A session always has these; a test fixture without them has no IC
  # registry, which apply_ic_filter() reads as "nothing to filter by" (as the
  # Calendar would). One that is there and fails stops: never IC let in.
  modo <- tryCatch(shared$ic_mode[[ledger]](), error = function(e) "exclude")
  reg  <- if (is.function(shared$interco_v2)) shared$interco_v2() else NULL
  cmap <- if (is.function(shared$company_map)) shared$company_map() else character()
  rfcs <- unique(toupper(trimws(unname(reg$rfcs %||% character()))))
  apply_ic_filter(df, mode = modo, code_col = PANORAMA_CODIGO_COL[[ledger]],
                  ic_codes = build_ic_fullcodes(reg, ledger), ic_rfcs = rfcs[nzchar(rfcs)],
                  cmap = cmap, empresas = ic_empresas_de(shared))
}

# Cobros que vencen hoy: the Calendar's own CxC rows (df_combined_AR through
# panorama_filas_vigentes(): IC and confirmed out) whose effective date is
# today. Generic in the ledger: "Por pagar hoy" (T89) passes the AP rows.
panorama_cobros_hoy <- function(df_ar, hoy = Sys.Date(), base = MONEDA_BASE_OMISION) {
  if (is.null(df_ar) || !is.data.frame(df_ar) || !nrow(df_ar) || !"FechaEff" %in% names(df_ar))
    return(.pan_por_moneda(character(), numeric(), base))
  f <- df_ar[!is.na(df_ar$FechaEff) & as.Date(df_ar$FechaEff) == hoy, , drop = FALSE]
  monto <- if ("Saldo vencido" %in% names(f)) f[["Saldo vencido"]] else rep(0, nrow(f))
  .pan_por_moneda(f$Moneda, abs(.pan_num(monto)), base)
}

# What "Por cobrar hoy" leaves out: the same CxC rows whose effective date
# already went by with no new one (the weekly email's "No incluye … ya
# vencidos sin fecha nueva", T45/T46b). `hoy` has no default: it is the
# client's day, which the caller knows (the server's Sys.Date() is not, CM27).
panorama_cobros_atrasados <- function(df_ar, hoy, base = MONEDA_BASE_OMISION) {
  if (is.null(df_ar) || !is.data.frame(df_ar) || !nrow(df_ar) || !"FechaEff" %in% names(df_ar))
    return(.pan_por_moneda(character(), numeric(), base))
  f <- df_ar[!is.na(df_ar$FechaEff) & as.Date(df_ar$FechaEff) < hoy, , drop = FALSE]
  monto <- if ("Saldo vencido" %in% names(f)) f[["Saldo vencido"]] else rep(0, nrow(f))
  .pan_por_moneda(f$Moneda, abs(.pan_num(monto)), base)
}

# Pasivos en N días: provisions still open whose date (override first) falls
# from today to today + dias. Returns the totals plus the first date.
panorama_pasivos_pronto <- function(provs, hoy = Sys.Date(), dias = PANORAMA_DIAS_PASIVOS,
                                    base = MONEDA_BASE_OMISION) {
  vacio <- list(totales = .pan_por_moneda(character(), numeric(), base), primera = as.Date(NA))
  if (is.null(provs) || !is.data.frame(provs) || !nrow(provs)) return(vacio)
  fecha <- as.Date(provs$fecha_efectiva_override)
  fecha[is.na(fecha)] <- as.Date(provs$fecha_efectiva[is.na(fecha)])
  monto <- suppressWarnings(as.numeric(provs$amount_pago_override))
  monto[is.na(monto)] <- .pan_num(provs$amount_pago[is.na(monto)])
  abiertas <- provs$estado %in% "provisional" & !is.na(fecha) & fecha >= hoy & fecha <= hoy + dias
  if (!any(abiertas)) return(vacio)
  list(totales = .pan_por_moneda(provs$moneda_pago[abiertas], monto[abiertas], base),
       primera = min(fecha[abiertas]))
}

# ── Avisos ───────────────────────────────────────────────────────────────────

# A publicado written before `clase` existed is a comunicado.
avisos_clase <- function(df) {
  cl <- if ("clase" %in% names(df)) df$clase else rep(NA_character_, nrow(df))
  cl[is.na(cl) & df$tipo %in% "publicado"] <- "comunicado"
  cl
}

# How a publication LOOKS (Luis 2026-12-22: «la de urgencia sale como
# comunicado»): an Urgente is stored as a comunicado with severity urgente
# (panorama_publicacion()), so every place that chose its colour and tag by
# the clase alone showed it as a green Comunicado -- to everyone, its author
# too. This is the one answer for the screen: "urgente" for a person's
# publication with severity urgente, otherwise avisos_clase(). Automatic
# avisos keep theirs (an urgent system alert is an Alerta).
panorama_clase_vista <- function(df) {
  cl <- avisos_clase(df)
  if (!length(cl)) return(cl)
  sev <- if ("severidad" %in% names(df)) df$severidad else rep(NA_character_, nrow(df))
  cl[sev %in% "urgente" & df$tipo %in% c("publicado", "personal") & !is.na(cl)] <- "urgente"
  cl
}

# The id of a PERSON's publication in this row (an aviso published, or a
# solicitud's group): what opens its detail (full text and attachments). NA
# for anything else -- an automatic aviso, a mention, a note.
panorama_pub_id_persona <- function(df) {
  if (is.null(df) || !NROW(df)) return(character())
  clave <- if ("clave" %in% names(df)) df$clave else rep(NA_character_, nrow(df))
  persona <- df$tipo %in% "publicado" | (df$tipo %in% "personal" & !is.na(clave) & startsWith(clave, "sol:"))
  out <- rep(NA_character_, nrow(df))
  if (any(persona)) out[persona] <- adj_publicacion_id(df$id[persona], clave[persona])
  out
}

# Feed kind of each visible aviso:
#   solicitud (published or personal)            -> sol
#   automatic with severity atencion / urgente  -> ale (threshold alerts)
#   a requisition's event or comment (clave "requisiciones|..." or "req:...") -> req (T62)
#   automatic info, comments and mentions        -> act
#   any other published one                      -> com
panorama_tipo_feed <- function(df) {
  if (!nrow(df)) return(character())
  cl <- avisos_clase(df)
  ifelse(cl %in% "solicitud", "sol",
  ifelse(df$tipo %in% "automatico" & df$severidad %in% c("atencion", "urgente"), "ale",
  ifelse(grepl("^(requisiciones\\||req:|reqrec\\|)",df$clave %||% rep(NA_character_, nrow(df))), "req",
  ifelse(df$tipo %in% c("automatico", "personal"), "act", "com"))))
}

.pan_hechos <- function(s) {
  if (is.null(s) || is.na(s) || !nzchar(s)) return(character())
  tolower(tryCatch(as.character(unlist(jsonlite::fromJSON(s))), error = function(e) character()))
}

# The feed: visible avisos newest first, each with its kind and whether it is
# new since `ultima_visita` (POSIXct or NULL: first visit, nothing is new).
# T81: with `usuario`, what that user wrote (creado_por) is never new to them.
# T91b: for a reader of tier `nivel`, when each aviso reached them by an edit
# that added their tier (niveles_alta), else NA.
panorama_alta_lector <- function(vis, nivel = NULL) {
  out <- rep(as.POSIXct(NA, tz = "UTC"), nrow(vis))
  if (is.null(nivel) || !length(nivel) || is.na(nivel[1]) || !"niveles_alta" %in% names(vis)) return(out)
  for (k in which(!is.na(vis$niveles_alta) & nzchar(vis$niveles_alta))) {
    a <- tryCatch(jsonlite::fromJSON(vis$niveles_alta[k]), error = function(e) NULL)
    v <- a[[as.character(nivel[1])]]
    if (!is.null(v)) out[k] <- as.POSIXct(sub("Z$", "", v), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
  }
  out
}

# T91b: whether each aviso shows "editado" to this reader: edited, and the
# edit came after it reached them (a tier an edit added sees it as new, not
# as edited). The one rule for the feed, Destacados and the T95b blocks.
panorama_editado <- function(vis, nivel = NULL) {
  if (is.null(vis) || !nrow(vis) || !"editado_en" %in% names(vis)) return(rep(FALSE, NROW(vis)))
  alta <- panorama_alta_lector(vis, nivel)
  # half a second: the arrival time is stored with ms, the edit time is a double
  !is.na(vis$editado_en) & (is.na(alta) | as.numeric(vis$editado_en) - as.numeric(alta) > 0.5)
}

# Luis (2026-12-18, «nada se acumula»): live automatic avisos with the same
# clave are one item -- the newest, with the times they were raised added up
# (contador) and every id in `ids_grupo`, so discarding it takes them all.
# avisos_agregar()'s ventana_min starts a new row after its window (T72's
# sin_evento: one per client per hour, 24 a day), and each was its own item.
# Anything else, and an automatic aviso without clave, is left as it is.
panorama_agrupar_por_clave <- function(vis) {
  vis$ids_grupo <- vis$id
  if (!nrow(vis) || !"clave" %in% names(vis)) return(vis)
  cl <- vis$clave
  junta <- vis$tipo %in% "automatico" & !is.na(cl) & nzchar(cl)
  if (!any(duplicated(cl[junta]))) return(vis)
  cuando <- vis$actualizado
  cuando[is.na(cuando)] <- vis$creado[is.na(cuando)]
  veces <- suppressWarnings(as.integer(vis$contador %||% rep(1L, nrow(vis))))
  veces[is.na(veces) | veces < 1L] <- 1L
  quita <- logical(nrow(vis))
  for (k in unique(cl[junta][duplicated(cl[junta])])) {
    g <- which(junta & cl == k)
    g <- g[order(cuando[g], decreasing = TRUE, na.last = TRUE)]
    vis$contador[g[1]]  <- sum(veces[g])
    vis$ids_grupo[g[1]] <- paste(vis$id[g], collapse = ",")
    quita[g[-1]] <- TRUE
  }
  vis[!quita, , drop = FALSE]
}

# The ids a feed item stands for (its group, panorama_agrupar_por_clave()).
panorama_ids_de <- function(feed, ids) {
  if (is.null(feed) || !nrow(feed) || !length(ids)) return(character())
  g <- if ("ids_grupo" %in% names(feed)) feed$ids_grupo else feed$id
  g[is.na(g)] <- feed$id[is.na(g)]
  unique(unlist(strsplit(g[feed$id %in% ids], ",", fixed = TRUE), use.names = FALSE))
}

panorama_feed <- function(vis, ultima_visita = NULL, usuario = NULL, nivel = NULL, agrupar = TRUE) {
  if (is.null(vis) || !nrow(vis)) {
    return(data.frame(id = character(), tipo_feed = character(), nuevo = logical(), editado = logical(),
                      stringsAsFactors = FALSE))
  }
  if (isTRUE(agrupar)) vis <- panorama_agrupar_por_clave(vis)
  cuando <- vis$actualizado
  cuando[is.na(cuando)] <- vis$creado[is.na(cuando)]
  # T91b: for a tier an edit added, it arrived then (new to them, from then).
  alta <- panorama_alta_lector(vis, nivel)
  tarde <- !is.na(alta) & (is.na(cuando) | alta > cuando)
  cuando[tarde] <- alta[tarde]
  uv <- suppressWarnings(as.POSIXct(ultima_visita %||% NA, tz = "UTC"))
  out <- vis
  out$tipo_feed <- panorama_tipo_feed(vis)
  out$clase_ok  <- avisos_clase(vis)
  # An automatic aviso without its own link opens what its origin is about.
  if (!"enlace" %in% names(out)) out$enlace <- NA_character_
  sin <- is.na(out$enlace) | !nzchar(out$enlace)
  por_origen <- unname(PANORAMA_ENLACE_POR_ORIGEN[panorama_clima_origen(vis)])
  out$enlace[sin & !is.na(por_origen)] <- por_origen[sin & !is.na(por_origen)]
  # Correo del usuario (5): a requisition aviso that only names the tab opens
  # the requisition its clave is about.
  rid <- panorama_req_de_clave(out$clave)
  solo_tab <- !is.na(out$enlace) & out$enlace == "REQ" & !is.na(rid)
  out$enlace[solo_tab] <- paste0("REQ:", rid[solo_tab])
  out$cuando    <- cuando
  out$nuevo     <- !is.na(uv) & !is.na(cuando) & cuando > uv
  out$editado   <- panorama_editado(vis, nivel)   # T91b
  yo <- tolower(trimws(as.character(usuario %||% "")[1]))
  if (!is.na(yo) && nzchar(yo)) out$nuevo <- out$nuevo & !(tolower(trimws(vis$creado_por)) %in% yo)
  out[order(out$cuando, decreasing = TRUE, na.last = TRUE), , drop = FALSE]
}

# T138: who may have a requisition waiting in Panorama (requisiciones_pendientes_de()
# decides which): whoever sees requisitions and provisions, approves or creates them.
.pan_req_le_toca <- function(u) {
  !is.null(u) && puede(u, "can_view_requisiciones") &&
    (puede(u, "can_edit_provisiones") || puede(u, "can_approve_requisiciones") ||
     puede(u, "can_create_requisiciones"))
}

# ── T95b: "Lo que ha pasado" in three blocks ─────────────────────────────────
# How many seen avisos "Antes" shows at most by default (the client's
# group_config panorama_antes_max overrides it); the rest is in the history.
PANORAMA_ANTES_N <- 15L
# Nothing stays in "Antes" longer than this, whatever its window.
PANORAMA_ANTES_MAX_DIAS <- 30L
# Every how many days a requisition with no change of stage comes back to
# Panorama (group_config req_recordar_dias overrides it).
REQ_RECORDAR_DIAS_OMISION <- 30L
# What the client may choose for each (Empresas › Configuración del grupo).
REQ_RECORDAR_DIAS_RANGO <- c(1L, 365L)
PANORAMA_ANTES_MAX_RANGO <- c(1L, 60L)   # 60: what the feed draws at most

# The client's Panorama settings from its group_config (a list or NULL):
# a value missing, NA or out of its range is the default. Pure.
.pan_entero_cfg <- function(x, omision, rango) {
  v <- suppressWarnings(as.integer(x %||% NA_integer_)[1])
  if (length(v) != 1L || is.na(v) || v < rango[1] || v > rango[2]) omision else v
}
panorama_ajustes <- function(cfg) {
  list(recordar_dias = .pan_entero_cfg(cfg[["req_recordar_dias"]], REQ_RECORDAR_DIAS_OMISION, REQ_RECORDAR_DIAS_RANGO),
       antes_max     = .pan_entero_cfg(cfg[["panorama_antes_max"]], PANORAMA_ANTES_N, PANORAMA_ANTES_MAX_RANGO))
}

# A condition alert: computed on read, it goes by itself when solved; never
# discarded, always in Pendiente. The weekly-email watcher (T80b, "correo|")
# and the requisitions waiting for this user (T95b2, "reqpend|").
.pan_es_condicion <- function(f) grepl("^(correo|reqpend)[|]", f$clave %||% rep(NA_character_, nrow(f)))

# T95b2: the requisitions waiting for `usuario` (requisiciones_pendientes_de(),
# R/requisiciones_persistence.R) as avisos rows for the feed -- computed on
# read, never written to avisos.rds, so they never duplicate the requisition
# avisos that exist (those are events: creada, pagada, comentario...; these
# are a state). Clave "reqpend|<requisicion id>|<etapa>": one row per
# requisition; it leaves Pendiente by itself once the requisition moves on.
# "atencion", no expiry: requisitions carry no deadline. Pure.
# T138: each stage says what is waiting and who may do it -- por_aprobar
# (approve), devuelta (its requester corrects and sends it again), aprobada
# and sin_provision (create or link its provision). The permission is the
# one the action needs, checked again by avisos_visibles().
.REQ_PEND_PERMISO <- c(sin_provision = "can_edit_provisiones", aprobada = "can_edit_provisiones",
                       por_aprobar = "can_approve_requisiciones", devuelta = "can_view_requisiciones")
.req_pend_texto <- function(etapa, que) {
  sufijo <- if (etapa %in% c("por_aprobar", "devuelta")) paste0("_", etapa) else ""
  paste0("panorama.req_pendiente.", que, sufijo)
}
# Recordar requisiciones: the stages waiting for a provision (sin_provision,
# aprobada) are not a condition any more but a reminder, one per requisition,
# that comes back every `dias` days while its stage does not change. Clave
# "reqrec|<id>|<k>", its time base + k·dias, where base is the stage's last
# change (its last approval decision in `aprob`, else when it was created) and
# k the periods gone by: it is new once, seen it goes to "Antes", and after
# `dias` days the next k is new again. Nothing is written. por_aprobar and
# devuelta stay a condition (they ask a person to act).
.REQ_RECORDAR_ETAPAS <- c("sin_provision", "aprobada")
.pan_es_recordatorio <- function(f) grepl("^reqrec[|]", f$clave %||% rep(NA_character_, nrow(f)))
requisiciones_pendientes_avisos <- function(pend, ahora = Sys.time(), aprob = NULL,
                                            dias = REQ_RECORDAR_DIAS_OMISION) {
  vacio <- .schema_avisos()
  if (!is.data.frame(pend) || !nrow(pend)) return(vacio)
  ahora_utc <- as.POSIXct(ahora, tz = "UTC")
  dias <- .pan_entero_cfg(dias, REQ_RECORDAR_DIAS_OMISION, REQ_RECORDAR_DIAS_RANGO)
  txt <- function(x) ifelse(is.na(x), "", as.character(x))
  ia <- if (is.data.frame(aprob) && nrow(aprob)) .req_ultima_decision_i(aprob, pend$id) else rep(NA_integer_, nrow(pend))
  filas <- lapply(seq_len(nrow(pend)), function(i) {
    etapa <- pend$etapa[i] %||% "sin_provision"
    if (is.na(etapa) || !etapa %in% names(.REQ_PEND_PERMISO)) etapa <- "sin_provision"
    creado <- if ("creado" %in% names(pend) && !is.na(pend$creado[i])) as.POSIXct(pend$creado[i], tz = "UTC") else ahora_utc
    empresa <- trimws(txt(pend$empresa[i]))
    recordar <- etapa %in% .REQ_RECORDAR_ETAPAS
    if (recordar) {
      en <- if (!is.na(ia[i])) as.POSIXct(aprob$en[ia[i]], tz = "UTC") else as.POSIXct(NA, tz = "UTC")
      base <- if (!is.na(en)) en else creado
      k <- max(0L, as.integer(floor(as.numeric(difftime(ahora_utc, base, units = "days")) / dias)))
      creado <- base + k * dias * 86400
      clave <- paste("reqrec", pend$id[i], k, sep = "|")
      cuerpo <- if (k == 0L) {
        if (nzchar(empresa)) tr(.req_pend_texto(etapa, "cuerpo"), empresa = empresa)
        else tr(.req_pend_texto(etapa, "cuerpo_sin_empresa"))
      } else if (nzchar(empresa)) tr_n("panorama.req_recordar.cuerpo", k * dias, empresa = empresa)
      else tr_n("panorama.req_recordar.cuerpo_sin_empresa", k * dias)
    } else {
      clave <- paste("reqpend", pend$id[i], etapa, sep = "|")
      cuerpo <- if (nzchar(empresa)) tr(.req_pend_texto(etapa, "cuerpo"), empresa = empresa)
                else tr(.req_pend_texto(etapa, "cuerpo_sin_empresa"))   # the company is optional text
    }
    tibble::tibble(
      id = clave, tipo = "automatico", clase = NA_character_,
      titulo = tr(.req_pend_texto(etapa, "titulo"), folio = txt(pend$folio[i]), titulo = txt(pend$titulo[i])),
      cuerpo = cuerpo,
      severidad = if (recordar) "info" else "atencion", niveles = .json(c(niveles_cliente(), niveles_staff())), usuarios = NA_character_,
      permiso = unname(.REQ_PEND_PERMISO[etapa]), clave = clave, contador = 1L, enlace = panorama_req_enlace(pend$id[i]), creado_por = "sistema",
      creado = creado, actualizado = creado, vence = as.POSIXct(NA, tz = "UTC"),
      retirado = FALSE, retirado_por = NA_character_, retirado_en = as.POSIXct(NA, tz = "UTC"),
      hechos = .json(character()))
  })
  dplyr::bind_rows(vacio, dplyr::bind_rows(filas))
}

# The feed (panorama_feed()) split for `usuario`:
#   pendiente: what is theirs to do -- a solicitud for them not done (overdue
#              first), and the live condition alerts. Never discarded.
#   nuevo:     the rest that is new since their last visit, not discarded.
#   antes:     the rest already seen, not discarded, still inside its window
#              (avisos_fuera_de_vista(): what was never seen never leaves).
# `descartados_sesion`: ids taken off the view only in this session (staff
# inside a client: their view, never the client's data). Discarded ones and
# those out of their window are not drawn; the history (T95c) keeps them.
# Each block keeps the feed's columns plus `descartable` (the x).
panorama_bloques <- function(feed, usuario, ultima_visita = NULL, ahora = Sys.time(),
                             descartados_sesion = character(), antes_max = PANORAMA_ANTES_N) {
  vacio <- feed[0, , drop = FALSE]
  if (is.null(feed) || !nrow(feed)) return(list(pendiente = vacio, nuevo = vacio, antes = vacio))
  u <- tolower(trimws(usuario %||% ""))
  if (!"descartados" %in% names(feed)) feed$descartados <- NA_character_
  if (!"usuarios" %in% names(feed)) feed$usuarios <- NA_character_
  if (!"hechos" %in% names(feed)) feed$hechos <- NA_character_
  propia <- if ("propia" %in% names(feed)) feed$propia %in% TRUE else rep(FALSE, nrow(feed))
  para_mi <- feed$tipo %in% "personal" & avisos_clase(feed) %in% "solicitud" & !propia &
    vapply(feed$usuarios, function(s) u %in% .pan_hechos(s), logical(1), USE.NAMES = FALSE) &
    !vapply(feed$hechos, function(s) u %in% .pan_hechos(s), logical(1), USE.NAMES = FALSE)
  condicion <- .pan_es_condicion(feed)
  pend <- para_mi | condicion
  desc <- avisos_descartado(feed, u) | feed$id %in% descartados_sesion
  # A reminder is computed (not in avisos.rds): nothing to discard; it goes
  # by itself (its window) and comes back after its days.
  feed$descartable <- !pend & avisos_descartable(feed, u) & !.pan_es_recordatorio(feed)
  fuera <- avisos_fuera_de_vista(feed$tipo_feed, feed$cuando, ultima_visita, vence = feed$vence, ahora = ahora)
  p <- feed[pend, , drop = FALSE]
  if (nrow(p)) {
    vencida <- !is.na(p$vence) & p$vence < ahora
    p <- p[order(!vencida, !.pan_es_condicion(p), p$vence, na.last = TRUE), , drop = FALSE]
  }
  # "Antes": at most `antes_max` (the newest; the feed comes newest first),
  # and nothing older than PANORAMA_ANTES_MAX_DIAS. What is cut is in the
  # history; attr(antes, "fuera") says how many, for the link to it.
  a <- feed[!pend & !(feed$nuevo %in% TRUE) & !desc & !fuera, , drop = FALSE]
  edad <- as.numeric(difftime(ahora, as.POSIXct(a$cuando, tz = "UTC"), units = "days"))
  a <- a[is.na(edad) | edad < PANORAMA_ANTES_MAX_DIAS, , drop = FALSE]
  a <- a[order(a$cuando, decreasing = TRUE, na.last = TRUE), , drop = FALSE]
  tope <- .pan_entero_cfg(antes_max, PANORAMA_ANTES_N, PANORAMA_ANTES_MAX_RANGO)
  antes <- utils::head(a, tope)
  attr(antes, "fuera") <- max(0L, nrow(a) - tope)
  list(pendiente = p,
       nuevo = feed[!pend & feed$nuevo %in% TRUE & !desc, , drop = FALSE],
       antes = antes)
}

# Mis solicitudes: solicitudes addressed to this user (personal) that they
# have not marked done.
panorama_mis_solicitudes <- function(vis, usuario) {
  u <- tolower(usuario %||% "")
  if (is.null(vis) || !nrow(vis) || !nzchar(u)) return(vis[0, , drop = FALSE])
  # T91a: only what was asked OF this user ("Para mí"); what they asked
  # others comes back marked propia and goes to panorama_solicitudes_pedidas().
  propia <- if ("propia" %in% names(vis)) vis$propia %in% TRUE else rep(FALSE, nrow(vis))
  es <- avisos_clase(vis) %in% "solicitud" & vis$tipo %in% "personal" & !propia &
    !vapply(vis$hechos, function(h) u %in% .pan_hechos(h), logical(1))
  s <- vis[es, , drop = FALSE]
  s[order(s$vence, na.last = TRUE), , drop = FALSE]
}

# T91a "Que pedí": the solicitudes this user asked of others, one row per
# solicitud with how many recipients already marked it done
# (avisos_visibles(propios = TRUE): sol_atendidas / sol_total). Open ones
# first, then by deadline.
panorama_solicitudes_pedidas <- function(vis) {
  if (is.null(vis) || !nrow(vis) || !"propia" %in% names(vis)) return(vis[0, , drop = FALSE])
  s <- vis[vis$propia %in% TRUE & vis$tipo %in% "personal" & avisos_clase(vis) %in% "solicitud", , drop = FALSE]
  if (!nrow(s)) return(s)
  s[order(s$sol_atendidas >= s$sol_total, s$vence, na.last = TRUE), , drop = FALSE]
}

# Destacados: published comunicados, recordatorios and reconocimientos; the
# urgent ones first, then the newest.
panorama_destacados <- function(vis, n = PANORAMA_DESTACADOS) {
  if (is.null(vis) || !nrow(vis)) return(vis)
  cl <- avisos_clase(vis)
  d <- vis[vis$tipo %in% "publicado" & cl %in% c("comunicado", "recordatorio", "reconocimiento"), , drop = FALSE]
  if (!nrow(d)) return(d)
  d$clase <- avisos_clase(d)
  d <- d[order(!(d$severidad %in% "urgente"), -as.numeric(d$creado)), , drop = FALSE]
  utils::head(d, n)
}

# Tu equipo hoy: the team activity avisos of today, by who did them.
panorama_equipo_hoy <- function(vis, hoy = Sys.Date(), tz = "America/Mexico_City") {
  vacio <- list(personas = character(), acciones = 0L)
  if (is.null(vis) || !nrow(vis)) return(vacio)
  act <- vis[vis$tipo %in% "automatico" & !(vis$severidad %in% c("atencion", "urgente")) &
               !is.na(vis$actualizado) &
               as.Date(vis$actualizado, tz = tz) == hoy, , drop = FALSE]
  if (!nrow(act)) return(vacio)
  quien <- act$creado_por[!is.na(act$creado_por) & act$creado_por != "sistema"]
  list(personas = unique(quien), acciones = as.integer(sum(pmax(1L, act$contador %||% 1L), na.rm = TRUE)))
}

# ── SAP and Clima de hoy ─────────────────────────────────────────────────────

# The SAP state Panorama shows, per ledger (T151b). `libros`: the ledgers
# this user sees (nivel_ve_libro); none given = both. list(ts, viejo,
# cargado, libros, viejos):
#   ts      the newest date of those ledgers (what one line shows)
#   viejo   EVERY loaded ledger is stale: the neblina. One stale ledger never
#           puts the whole screen in neblina, the same rule as the emails (T151)
#   viejos  the stale ones by name, so the screen names them: a stale ledger
#           is never hidden (Coordinador, T151b)
#   libros  the date of each loaded ledger, c(AR = , AP = )
# Whether it came live or from the S3 snapshot does not matter, only its date
# (T46: every session started from the snapshot, so the screen was always in
# neblina).
panorama_sap_estado <- function(info, ahora = Sys.time(), tz = ZONA_OMISION,
                                libros = c("AR", "AP")) {
  if (!length(libros)) libros <- c("AR", "AP")
  ts <- Filter(Negate(is.null), lapply(stats::setNames(nm = libros), function(l) info[[l]]$ts))
  if (!length(ts)) return(list(ts = NULL, viejo = FALSE, cargado = FALSE, libros = NULL, viejos = character()))
  g <- as.POSIXct(vapply(ts, function(t) as.numeric(as.POSIXct(t[1])), numeric(1)),
                  origin = "1970-01-01", tz = "UTC")
  names(g) <- names(ts)
  e <- sap_libros_estado(g, ahora, tz)
  list(ts = e$reciente, viejo = e$todos_viejos, cargado = TRUE, libros = g, viejos = e$viejos)
}

# The SAP line of Panorama's header: "Datos de SAP al …" with the newest
# date, or "Cobranza al … · Pagos al …" when the two ledgers the user sees are
# more than a day apart (T151b, like the emails' footer).
panorama_sap_linea <- function(s, tz = ZONA_OMISION, idioma = hd_idioma(), ahora = Sys.time()) {
  if (!isTRUE(s$cargado)) return(sap_al_texto(NULL, tz, idioma = idioma))
  l <- s$libros
  if (length(l) == 2L && all(c("AR", "AP") %in% names(l)) &&
      abs(as.numeric(l[["AR"]]) - as.numeric(l[["AP"]])) > 86400)
    return(tr("panorama.sap.libros", idioma = idioma,
              ar = sap_al_texto(l[["AR"]], tz, idioma = idioma, ahora = ahora, solo_fecha = TRUE),
              ap = sap_al_texto(l[["AP"]], tz, idioma = idioma, ahora = ahora, solo_fecha = TRUE)))
  sap_al_texto(s$ts, tz, idioma = idioma, ahora = ahora)
}

# "Cobranza: datos de SAP sin actualizar desde el vie 13 de nov, 08:54" for
# each stale ledger when not all are (T151b): list(clave, params) for tr().
panorama_sap_libros_viejos <- function(s, tz = ZONA_OMISION, idioma = hd_idioma(), ahora = Sys.time()) {
  if (isTRUE(s$viejo) || !length(s$viejos)) return(list())
  lapply(s$viejos, function(l) list(clave = "panorama.sap.libro_viejo", params = list(
    libro = tr(paste0("panorama.sap.libro.", tolower(l)), idioma = idioma),
    fecha = sap_al_texto(s$libros[[l]], tz, idioma = idioma, ahora = ahora, solo_fecha = TRUE))))
}

# Clima de hoy, from what already exists:
#   neblina   SAP data is stale (the numbers may be wrong: that comes first)
#   nublado   at least one urgent aviso
#   medio     a stale ledger (T151b), an alert, a solicitud pending, or a
#             reminder ending by tomorrow
#   despejado none of that
# Returns list(clima, pendientes, urgentes, razones, causas, alertas,
# recordatorios, ahora, tz):
#   razones  list(clave, params, causa, manda) for tr(), at most 3; the one
#            that sets the clima (manda = TRUE) goes first (T158);
#   causas   list(id, n, ts) of everything that lowers the clima, in
#            precedence order: neblina > urgentes > libro_ar/libro_ap >
#            alertas > recordatorio > solicitudes. The first one is the
#            cause; panorama_clima_porque() turns them into the sentence.
# Which automatic avisos speak of Treasury and so weigh on the Clima, by the
# prefix of their clave -- the field every automatic aviso already carries
# (Luis, 2026-12-18). The name is the Clima's cause:
#   alertas        the weekly CxC threshold alerts (avisos_umbrales.R), the
#                  only ones its "vencidos de CxC" sentence speaks of;
#   requisiciones  a requisition waiting for this user's approval
#                  (requisiciones_pendientes_avisos(); avisos_visibles()
#                  already shows it only to who holds can_approve_requisiciones).
# Every other automatic aviso is the system's (T72's unlogged write, the
# activity log's rescue, repeated logins, password resets, the weekly
# email, the notifications queue): it stays in the feed as an Alerta with
# its own text, and never clouds the Clima -- not even when urgent.
PANORAMA_CLIMA_ORIGENES <- c(alertas = "^umbral:", requisiciones = "^reqpend[|][^|]*[|]por_aprobar$")

# The Clima cause each feed row stands for: a name of
# PANORAMA_CLIMA_ORIGENES, NA for any other automatic aviso, and "persona"
# for what people publish (never the system's).
panorama_clima_origen <- function(feed) {
  n <- NROW(feed)
  if (!n) return(character())
  # [[ ]], never $: a frame's $ completes a partial name (tipo -> tipo_feed).
  cl <- feed[["clave"]] %||% rep(NA_character_, n)
  cl[is.na(cl)] <- ""
  out <- rep(NA_character_, n)
  for (o in names(PANORAMA_CLIMA_ORIGENES))
    out[is.na(out) & grepl(PANORAMA_CLIMA_ORIGENES[[o]], cl)] <- o
  tipo <- feed[["tipo"]] %||% rep(NA_character_, n)
  out[!(tipo %in% "automatico")] <- "persona"
  out
}

panorama_clima <- function(feed, n_solicitudes = 0L, n_pagos_hoy = 0L, sap = list(viejo = FALSE),
                           ahora = Sys.time(), tz = ZONA_OMISION) {
  origen <- panorama_clima_origen(feed)
  # An urgent aviso clouds only if a person published it or it is Treasury's.
  urg  <- if (nrow(feed)) sum(feed$severidad %in% "urgente" & !is.na(origen)) else 0L
  # T158: an automatic urgent aviso is named once, as urgent, never again as
  # an alert (Coordinador, 2026-12-09). The level does not change: with an
  # urgent one it is already "nublado". Only the threshold alerts are alerts.
  ale  <- if (nrow(feed)) sum(feed$tipo_feed %in% "ale" & origen %in% "alertas" & !(feed$severidad %in% "urgente")) else 0L
  apr  <- if (nrow(feed)) sum(origen %in% "requisiciones" & !(feed$severidad %in% "urgente")) else 0L
  rec  <- if (nrow(feed)) sum(feed$clase_ok %in% "recordatorio" & !is.na(feed$vence) &
                                 as.numeric(difftime(feed$vence, ahora, units = "hours")) <= 36) else 0L
  n_sol <- as.integer(n_solicitudes)
  pend <- as.integer(n_solicitudes + n_pagos_hoy)
  razones <- list()
  add <- function(clave, causa = NA_character_, ...)
    razones[[length(razones) + 1L]] <<- list(clave = clave, params = list(...), causa = causa)
  # One stale ledger (not all): no neblina, but never "despejado" either --
  # at least "medio", and the first reason names it with its date (T151b,
  # Coordinador: "operación en condiciones normales" can't sit next to a
  # ledger over 7 days old).
  libro_viejo <- panorama_sap_libros_viejos(sap, tz, ahora = ahora)
  viejos <- if (length(libro_viejo)) as.character(sap$viejos) else character(0)
  clima <- if (isTRUE(sap$viejo)) "neblina" else if (urg > 0) "nublado" else
    if (length(libro_viejo) || ale > 0 || apr > 0 || n_sol > 0 || rec > 0) "medio" else "despejado"
  if (isTRUE(sap$viejo)) add("panorama.clima.razon.sap_viejo", "neblina")
  else if (length(libro_viejo)) razones[[1L]] <- c(libro_viejo[[1L]], list(causa = paste0("libro_", tolower(viejos[1L]))))
  else add("panorama.clima.razon.sap_al_dia")
  if (urg > 0) add("panorama.clima.razon.urgentes", "urgentes", n = urg) else add("panorama.clima.razon.sin_urgentes")
  if (ale > 0) add("panorama.clima.razon.alertas", "alertas", n = ale)
  else if (apr > 0) add("panorama.clima.razon.requisiciones", "requisiciones", n = apr)
  else if (rec > 0) add("panorama.clima.razon.recordatorio", "recordatorio")
  else if (n_sol > 0) add("panorama.clima.razon.solicitudes", "solicitudes", n = n_sol)
  else add("panorama.clima.razon.sin_alertas")
  # T158: the causes, in precedence order; the first one sets the clima.
  causas <- list()
  causa <- function(id, n = NULL, ts = NULL) causas[[length(causas) + 1L]] <<- list(id = id, n = n, ts = ts)
  if (isTRUE(sap$viejo)) causa("neblina", ts = sap$ts)
  if (urg > 0) causa("urgentes", n = as.integer(urg))
  for (l in viejos) causa(paste0("libro_", tolower(l)), ts = sap$libros[[l]])
  if (ale > 0) causa("alertas", n = as.integer(ale))
  if (apr > 0) causa("requisiciones", n = as.integer(apr))
  if (rec > 0) causa("recordatorio", n = as.integer(rec))
  if (n_sol > 0) causa("solicitudes", n = n_sol)
  # The reason that stands for the cause goes first, marked: the list and
  # the sentence come from this same calculation, so they can't disagree.
  manda <- if (length(causas)) causas[[1L]]$id else NA_character_
  for (k in seq_along(razones)) razones[[k]]$manda <- !is.na(manda) && identical(razones[[k]]$causa, manda)
  orden <- order(!vapply(razones, `[[`, logical(1), "manda"))   # stable: the rest keep their order
  list(clima = clima, pendientes = pend, urgentes = as.integer(urg),
       razones = utils::head(razones[orden], 3), causas = causas,
       alertas = as.integer(ale), requisiciones = as.integer(apr), recordatorios = as.integer(rec), ahora = ahora, tz = tz)
}

# T158: why the Clima is what it is, in whole sentences, one dictionary
# template each (never pieces of a sentence glued by code): the cause with
# its number; "Además, ..." / "También ..." for the other causes; what is
# fine, only when it is true; and what to do about the cause. `cl`: what
# panorama_clima() returned. Returns the sentences (character); the screen
# joins them with a space.
PAN_PORQUE <- "panorama.clima.porque."
panorama_clima_porque <- function(cl, idioma = hd_idioma()) {
  secc <- list(feed = tr("panorama.feed.titulo", idioma = idioma),
               alertas = tr("panorama.feed.chip.ale", idioma = idioma),
               solicitudes = tr("panorama.solicitudes.titulo", idioma = idioma))
  frase <- function(clave, c = list()) {
    p <- secc
    if (length(c$ts) && !is.na(c$ts[1]))
      p$fecha <- sap_al_texto(c$ts, cl$tz %||% ZONA_OMISION, idioma = idioma,
                              ahora = cl$ahora %||% Sys.time(), solo_fecha = TRUE)
    if (is.null(c$n)) do.call(tr, c(list(paste0(PAN_PORQUE, clave)), p, list(idioma = idioma)))
    else do.call(tr_n, c(list(paste0(PAN_PORQUE, clave), c$n), p, list(idioma = idioma)))
  }
  cs <- cl$causas
  if (!length(cs)) return(c(frase("causa.despejado"), frase("accion.despejado")))
  p1 <- cs[[1L]]
  sin_fecha <- identical(p1$id, "neblina") && !(length(p1$ts) && !is.na(p1$ts[1]))
  out <- frase(paste0("causa.", if (sin_fecha) "neblina_sin_fecha" else p1$id), p1)
  for (k in seq_along(cs)[-1L])
    out <- c(out, frase(paste0(if (k == 2L) "ademas." else "tambien.", cs[[k]]$id), cs[[k]]))
  # What is fine, only when it is true: never "SAP está al día" with a stale
  # ledger, never "no hay urgentes" with one open; nothing under neblina.
  ids <- vapply(cs, `[[`, "", "id")
  if (!identical(p1$id, "neblina")) {
    sap_ok <- !any(startsWith(ids, "libro_"))
    urg_ok <- !("urgentes" %in% ids)
    ctx <- if (sap_ok && urg_ok) "sap_y_urgentes" else if (sap_ok) "sap" else if (urg_ok) "urgentes" else NULL
    if (!is.null(ctx)) out <- c(out, frase(paste0("contexto.", ctx)))
  }
  c(out, frase(paste0("accion.", p1$id), p1))
}

# ── Formatting ───────────────────────────────────────────────────────────────

# "MIÉRCOLES 12 DE NOVIEMBRE": weekday and month from the dictionary.
panorama_fecha_larga <- function(fecha = Sys.Date(), idioma = hd_idioma()) {
  fecha <- as.Date(fecha)
  dia <- as.integer(format(fecha, "%u"))   # 1 = Monday
  tr("panorama.fecha_larga", idioma = idioma,
     dia_semana = tr(paste0("panorama.dia.", dia), idioma = idioma),
     dia = as.character(as.integer(format(fecha, "%d"))),
     mes = tr(paste0("tablas.periodo.mes_largo.", as.integer(format(fecha, "%m"))), idioma = idioma))
}

panorama_saludo <- function(hora) {
  hora <- as.integer(hora)
  if (hora < 12L) "panorama.saludo.dias" else if (hora < 19L) "panorama.saludo.tardes" else "panorama.saludo.noches"
}

# "hace 25 min", "hace 2 h", "Ayer", or the short date.
panorama_cuando <- function(t, ahora = Sys.time(), tz = "America/Mexico_City") {
  if (is.null(t) || is.na(t)) return("")
  min <- as.numeric(difftime(ahora, t, units = "mins"))
  if (min < 1) return(tr("panorama.cuando.ahora"))
  if (min < 60) return(tr("panorama.cuando.min", n = as.character(floor(min))))
  hoy <- as.Date(ahora, tz = tz); d <- as.Date(t, tz = tz)
  if (d == hoy) return(tr("panorama.cuando.horas", n = as.character(floor(min / 60))))
  if (d == hoy - 1) return(tr("panorama.cuando.ayer"))
  paste(as.integer(format(d, "%d")), tr(paste0("comun.mes.", as.integer(format(d, "%m")))))
}

# ── Publicar: the audience bar ───────────────────────────────────────────────
# The bar lists the client tiers highest first (niveles_cliente()). Its state
# is a range [desde, hasta] (positions in that list) plus the tiers skipped
# inside it. Plan "Audiencia por niveles" (Luis, 2026-10-28): no limit on
# skipped tiers, no Desde/Hasta sliders.
#   - a tier outside the range widens it up to that tier;
#   - an end of the range trims it by one (a range never goes empty);
#   - a tier inside toggles skipped.
# An end is never a skipped tier: trimming walks past skipped ones.

audiencia_estado <- function(sel, todos) {
  i <- which(todos %in% sel)
  if (!length(i)) return(list(desde = 1L, hasta = length(todos), omitidos = integer()))
  rango <- seq.int(min(i), max(i))
  list(desde = min(i), hasta = max(i), omitidos = setdiff(rango, i))
}

audiencia_click <- function(e, i) {
  i <- as.integer(i)
  if (is.na(i) || i < 1L) return(e)
  if (i < e$desde) e$desde <- i
  else if (i > e$hasta) e$hasta <- i
  else if (e$desde == e$hasta) return(e)                  # the only one: stays
  else if (i == e$desde) { e$desde <- i + 1L; while (e$desde %in% e$omitidos) e$desde <- e$desde + 1L }
  else if (i == e$hasta) { e$hasta <- i - 1L; while (e$hasta %in% e$omitidos) e$hasta <- e$hasta - 1L }
  else e$omitidos <- if (i %in% e$omitidos) setdiff(e$omitidos, i) else sort(c(e$omitidos, i))
  e$omitidos <- e$omitidos[e$omitidos > e$desde & e$omitidos < e$hasta]
  e
}

audiencia_seleccion <- function(e, todos) {
  i <- setdiff(seq.int(e$desde, e$hasta), e$omitidos)
  todos[i[i >= 1L & i <= length(todos)]]
}

# "Admin a Compras, sin Finanzas" -- names from the registry, words from the
# dictionary.
audiencia_resumen <- function(e, todos, idioma = hd_idioma()) {
  nom <- function(i) nivel_nombre(todos[i])
  rango <- if (e$desde == e$hasta) nom(e$desde) else
    tr("panorama.publicar.rango", idioma = idioma, desde = nom(e$desde), hasta = nom(e$hasta))
  if (!length(e$omitidos)) return(rango)
  tr("panorama.publicar.rango_sin", idioma = idioma, rango = rango,
     omitidos = paste(vapply(e$omitidos, nom, character(1)),
                      collapse = paste0(" ", tr("panorama.publicar.ni", idioma = idioma), " ")))
}

# ── Publicar: what gets written ──────────────────────────────────────────────
PANORAMA_TITULO_MAX  <- 80L
PANORAMA_MENSAJE_MAX <- 500L
# The kinds the form offers. "urgente" is a comunicado with severity urgente
# (Design's fourth card); the others are AVISOS_CLASES.
PANORAMA_TIPOS_PUBLICAR <- c("comunicado", "recordatorio", "solicitud", "reconocimiento", "urgente")
# Tabs a Destacado's button may open.
PANORAMA_ENLACES <- c("PH", "BNC", "PSV", "CAL", "VEN", "REQ")

# T81: a public note's aviso link (notes_handlers.R): NOTA:<year>-<month> (two digits). The only link of
# Panorama that is not a tab. Here, not in notes_handlers.R: Panorama reads it
# too, and its fixtures load this file.
notas_enlace <- function(year, month) sprintf("NOTA:%04d-%02d", as.integer(year), as.integer(month))

# The first day of the month an aviso link points to, or NULL if it is not one.
notas_enlace_mes <- function(enlace) {
  if (!is.character(enlace) || length(enlace) != 1L || is.na(enlace)) return(NULL)
  m <- regmatches(enlace, regexec("^NOTA:([0-9]{4})-([0-9]{2})$", enlace))[[1]]
  if (length(m) != 3L) return(NULL)
  mes <- as.integer(m[3])
  if (mes < 1L || mes > 12L) return(NULL)
  as.Date(sprintf("%s-%02d-01", m[2], mes))
}

# Luis (2026-12-18): a link takes its reader to the exact place, not only to
# the tab. A destino is a tab value plus the view inside it; for now the
# Calendar's ledger (its Cobros / Pagos pill, input cal_ledger_toggle in
# app.R, which a tier with a fixed Calendar ignores). The id is what a card
# or an aviso carries as its enlace; its label is panorama.destino.<id in
# lower case>, in the dictionary.
PANORAMA_DESTINOS <- list(
  CAL_AR = list(tab = "CAL", ledger = "AR"),
  CAL_AP = list(tab = "CAL", ledger = "AP"),
  # Correo del usuario (3): «Mi correo» (R/mi_correo.R), opened where the
  # reader is -- no tab change (tab NA); `abrir` is the input that opens it.
  MI_CUENTA = list(tab = NA_character_, ledger = NULL, abrir = "mic-abrir"))

# The destino of an enlace: list(tab, ledger = NULL, abrir = NULL). A plain
# tab value is its own tab.
panorama_destino <- function(enlace) {
  d <- PANORAMA_DESTINOS[[enlace]]
  if (!is.null(d)) return(d)
  list(tab = enlace, ledger = NULL)
}

# What an automatic aviso without its own enlace opens, by its Clima origin
# (panorama_clima_origen()): a threshold alert is about the CxC overdue, so
# it opens Vencidos; a requisition waiting, Requisiciones.
PANORAMA_ENLACE_POR_ORIGEN <- c(alertas = "VEN", requisiciones = "REQ")

# Correo del usuario (5): one requisition, REQ:<id> (its id: a lower-case
# UUID). Panorama opens it through the Requisiciones bridge
# (shared$req_abrir_detalle(), app.R), which changes tab itself.
PANORAMA_REQ_ID_RE <- "[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}"

# The requisition id of an enlace REQ:<id>, or NULL if it is not one.
panorama_req_id <- function(enlace) {
  if (!is.character(enlace) || length(enlace) != 1L || is.na(enlace)) return(NULL)
  m <- regmatches(enlace, regexec(paste0("^REQ:(", PANORAMA_REQ_ID_RE, ")$"), enlace))[[1]]
  if (length(m) != 2L) NULL else m[2]
}

# The enlace of requisition `id`: REQ:<id>, or the tab REQ when the id is not
# one (vectorised).
panorama_req_enlace <- function(id) {
  id <- as.character(id)
  ok <- !is.na(id) & grepl(paste0("^", PANORAMA_REQ_ID_RE, "$"), id)
  ifelse(ok, paste0("REQ:", id), "REQ")
}

# The requisition an automatic aviso is about, from its clave (vectorised;
# NA if none): reqpend|<id>|<etapa> (requisiciones_pendientes_avisos()),
# requisiciones|<id>|<evento> (.req_avisar) and req:<id> (a comment).
panorama_req_de_clave <- function(clave) {
  clave <- as.character(clave)
  a <- regmatches(clave, regexec(paste0("^(?:reqpend|requisiciones)[|](", PANORAMA_REQ_ID_RE, ")[|]"), clave, perl = TRUE))
  b <- regmatches(clave, regexec(paste0("^req:(", PANORAMA_REQ_ID_RE, ")$"), clave, perl = TRUE))
  vapply(seq_along(clave), function(i)
    if (length(a[[i]]) == 2L) a[[i]][2] else if (length(b[[i]]) == 2L) b[[i]][2] else NA_character_,
    character(1))
}

# Where an aviso may send its reader: a tab value, a destino of
# PANORAMA_DESTINOS, a public note's month (T81, NOTA:<year>-<month>,
# notas_enlace()) or one requisition (REQ:<id>). Anything else is no link.
panorama_enlace_ok <- function(enlace) {
  is.character(enlace) && length(enlace) == 1L && !is.na(enlace) &&
    (grepl("^[A-Z]{2,6}$", enlace) || enlace %in% names(PANORAMA_DESTINOS) ||
       grepl("^NOTA:[0-9]{4}-(0[1-9]|1[0-2])$", enlace) || !is.null(panorama_req_id(enlace)))
}

# Correo del usuario (3): the notice of an account with no e-mail, computed
# on read for that user only (like the weekly-email watcher, clave
# "correo|...": a condition, always in Pendiente, never discarded). It shows
# while the account was read and has no valid e-mail, and the user could
# receive something by e-mail (the weekly e-mail or Notificaciones) or
# already has e-mails waiting; it opens «Mi correo» (MI_CUENTA) and leaves
# by itself once they register one. `usuario`: the session's user (user,
# tier, permisos); `estado`: shared$mi_correo() (correo, leido);
# `pendientes`: e-mails waiting (correos_pendientes_cuantos()), NA = unknown.
panorama_correo_aviso <- function(usuario, estado, pendientes = NA_integer_, ahora = Sys.time()) {
  vacio <- .schema_avisos()
  if (is.null(usuario) || is.null(estado) || !isTRUE(estado$leido) || !is.na(estado$correo %||% NA)) return(vacio)
  n <- suppressWarnings(as.integer(pendientes))[1]
  recibe <- puede(usuario, "can_receive_weekly_email") || puede(usuario, "can_receive_notifications")
  if (!recibe && !(isTRUE(n > 0L))) return(vacio)
  u <- tolower(trimws(usuario$user %||% ""))
  if (!nzchar(u)) return(vacio)
  ahora <- as.POSIXct(ahora, tz = "UTC")
  clave <- paste("correo", "registrar", u, sep = "|")
  dplyr::bind_rows(vacio, tibble::tibble(
    id = clave, tipo = "automatico", clase = NA_character_,
    titulo = if (isTRUE(n > 0L)) tr_n("panorama.correo_registrar.titulo_n", n) else tr("panorama.correo_registrar.titulo"),
    cuerpo = tr("panorama.correo_registrar.cuerpo"), severidad = "atencion",
    niveles = .json(c(niveles_cliente(), niveles_staff())), usuarios = NA_character_,
    permiso = NA_character_, clave = clave, contador = 1L, enlace = "MI_CUENTA", creado_por = "sistema",
    creado = ahora, actualizado = ahora, vence = as.POSIXct(NA, tz = "UTC"),
    retirado = FALSE, retirado_por = NA_character_, retirado_en = as.POSIXct(NA, tz = "UTC"),
    hechos = .json(character())))
}

# Checks the form and returns list(ok = TRUE, aviso = <for avisos_agregar or
# avisos_personales>, responsables) or list(ok = FALSE, error = <dictionary
# key>). `vivos`: usernames who may be given a solicitud; `niveles`: the
# tiers the bar chose; `vence`: Date (end of that day in `tz`) or NA.
panorama_publicacion <- function(tipo, titulo, mensaje, niveles, responsables = character(),
                                 vence = NA, enlace = "", vivos = character(),
                                 tz = "America/Mexico_City", ahora = Sys.time()) {
  mal <- function(clave) list(ok = FALSE, error = clave)
  if (!isTRUE(tipo %in% PANORAMA_TIPOS_PUBLICAR)) return(mal("panorama.publicar.error.tipo"))
  titulo  <- trimws(titulo %||% ""); mensaje <- trimws(mensaje %||% "")
  if (!nzchar(titulo)) return(mal("panorama.publicar.error.titulo"))
  if (nchar(titulo) > PANORAMA_TITULO_MAX) return(mal("panorama.publicar.error.titulo_largo"))
  if (nchar(mensaje) > PANORAMA_MENSAJE_MAX) return(mal("panorama.publicar.error.mensaje_largo"))
  enlace <- if (isTRUE(enlace %in% PANORAMA_ENLACES)) enlace else NA_character_
  fin <- if (length(vence) && !is.na(vence))
    as.POSIXct(paste(as.Date(vence), "23:59:59"), tz = tz) else as.POSIXct(NA)
  if (!is.na(fin) && fin <= ahora) return(mal("panorama.publicar.error.fecha_pasada"))
  if (tipo %in% c("recordatorio", "solicitud") && is.na(fin)) return(mal("panorama.publicar.error.fecha"))
  base <- list(titulo = titulo, cuerpo = mensaje, enlace = enlace,
               vence = if (is.na(fin)) NA else format(fin, tz = "UTC", usetz = TRUE),
               severidad = if (tipo == "urgente") "urgente" else "info",
               clase = if (tipo == "urgente") "comunicado" else tipo)
  if (tipo == "solicitud") {
    resp <- intersect(unique(tolower(responsables %||% character())), tolower(vivos))
    if (!length(resp)) return(mal("panorama.publicar.error.responsables"))
    return(list(ok = TRUE, aviso = c(base, list(tipo = "personal")), responsables = resp))
  }
  niveles <- intersect(niveles %||% character(), niveles_cliente())
  if (!length(niveles)) return(mal("panorama.publicar.error.niveles"))
  list(ok = TRUE, aviso = c(base, list(tipo = "publicado", niveles = niveles)), responsables = character())
}

# The Publicadas list: one row per publication. A solicitud is one aviso per
# person, grouped by its clave ("sol:<id>|<user>") into one row.
panorama_publicadas <- function(df, ahora = Sys.time()) {
  vacia <- data.frame(id = character(), tipo = character(), titulo = character(), para = character(),
                      por = character(), creado = as.POSIXct(character()), vence = as.POSIXct(character()),
                      ids = character(), editado_en = as.POSIXct(character()), stringsAsFactors = FALSE)
  if (is.null(df) || !nrow(df)) return(vacia)
  ed <- function(x) if (is.null(x)) as.POSIXct(NA, tz = "UTC") else x   # T91b (rows from before it: NA)
  vig <- !is.na(df$id) & !(df$retirado %in% TRUE) & (is.na(df$vence) | df$vence > ahora)
  cl <- avisos_clase(df)
  pub <- df[vig & df$tipo %in% "publicado", , drop = FALSE]
  sol <- df[vig & df$tipo %in% "personal" & cl %in% "solicitud" &
              grepl("^sol:", df$clave %||% ""), , drop = FALSE]
  # T91b: public notes (T81) are their author's publications too; they are
  # edited and deleted in Notas del mes, so here they are only listed.
  nota <- df[vig & df$tipo %in% "automatico" & grepl("^nota[|]", df$clave %||% "") &
               !(df$creado_por %in% c(NA, "", "sistema")), , drop = FALSE]
  filas <- list()
  if (nrow(pub)) filas[[1]] <- data.frame(
    id = pub$id,
    tipo = ifelse(pub$severidad %in% "urgente", "urgente", avisos_clase(pub)),
    titulo = pub$titulo,
    para = vapply(pub$niveles, function(s) paste(vapply(.pan_hechos_raw(s), nivel_nombre, character(1)),
                                                 collapse = ", "), character(1)),
    por = pub$creado_por, creado = pub$creado, vence = pub$vence, ids = pub$id,
    editado_en = ed(pub$editado_en), stringsAsFactors = FALSE)
  if (nrow(sol)) {
    grupo <- sub("[|].*$", "", sol$clave)
    filas[[length(filas) + 1L]] <- do.call(rbind, lapply(split(seq_len(nrow(sol)), grupo), function(k) {
      s <- sol[k, , drop = FALSE]
      data.frame(id = sub("[|].*$", "", s$clave[1]), tipo = "solicitud", titulo = s$titulo[1],
                 para = paste(sort(unique(unlist(lapply(s$usuarios, .pan_hechos_raw)))), collapse = ", "),
                 por = s$creado_por[1], creado = min(s$creado), vence = s$vence[1],
                 ids = paste(s$id, collapse = ","), editado_en = ed(s$editado_en[1]), stringsAsFactors = FALSE)
    }))
  }
  if (nrow(nota)) filas[[length(filas) + 1L]] <- data.frame(
    id = nota$id, tipo = "nota", titulo = nota$titulo,
    para = vapply(nota$niveles, function(s) paste(vapply(.pan_hechos_raw(s), nivel_nombre, character(1)),
                                                  collapse = ", "), character(1)),
    por = nota$creado_por, creado = nota$creado, vence = nota$vence, ids = nota$id,
    editado_en = ed(nota$editado_en), stringsAsFactors = FALSE)
  if (!length(filas)) return(vacia)
  out <- do.call(rbind, filas)
  out[order(out$creado, decreasing = TRUE), , drop = FALSE]
}

.pan_hechos_raw <- function(s) {
  if (is.null(s) || is.na(s) || !nzchar(s)) return(character())
  tryCatch(as.character(unlist(jsonlite::fromJSON(s))), error = function(e) character())
}

# ── T95c: "Todo el historial" ────────────────────────────────────────────────
# One state per row, "for me", in this order of precedence: withdrawn (only
# its author or a moderator gets the row at all), discarded (stored, or in
# this session for staff inside a client), done, expired, new, seen.
PANORAMA_HIST_ESTADOS <- c("retirado", "descartado", "hecho", "vencido", "nuevo", "visto")

# The history table's rows from avisos_visibles(historial = TRUE, propios =
# TRUE). `dia`: the day in the reader's zone, for the month navigation;
# `.acciones`: "reactivar" (Volver a mostrar) only on discarded rows -- the
# server checks the ids again when it arrives.
panorama_historial <- function(vis, usuario, ultima_visita = NULL, descartados_sesion = character(),
                               nivel = NULL, ahora = Sys.time(), tz = "UTC") {
  vacia <- data.frame(id = character(), cuando = as.POSIXct(character(), tz = "UTC"), dia = as.Date(character()),
                      tipo = character(), titulo = character(), de = character(), para = character(),
                      estado = character(), detalle = character(), veces = integer(), .acciones = character(),
                      stringsAsFactors = FALSE, check.names = FALSE)
  if (is.null(vis) || !nrow(vis)) return(vacia)
  u <- tolower(trimws(usuario %||% ""))
  f <- panorama_feed(vis, ultima_visita, usuario = u, nivel = nivel, agrupar = FALSE)   # the history shows each one
  n <- nrow(f)
  col <- function(k, v = NA) if (k %in% names(f)) f[[k]] else rep(v, n)
  textos <- function(x, fn) vapply(x, fn, character(1), USE.NAMES = FALSE)
  retirado <- col("retirado") %in% TRUE
  desc <- avisos_descartado(f, u) | f$id %in% descartados_sesion
  hecho <- f$tipo %in% "personal" &
    vapply(col("hechos", NA_character_), function(s) u %in% .pan_hechos(s), logical(1), USE.NAMES = FALSE)
  vence <- as.POSIXct(col("vence"), tz = "UTC")
  vencido <- !is.na(vence) & vence <= ahora
  estado <- ifelse(retirado, "retirado", ifelse(desc, "descartado", ifelse(hecho, "hecho",
            ifelse(vencido, "vencido", ifelse(f$nuevo %in% TRUE, "nuevo", "visto")))))
  propia <- col("propia") %in% TRUE
  para <- ifelse(f$tipo %in% "personal",
                 ifelse(propia, textos(col("usuarios", NA_character_), function(s) paste(.pan_hechos_raw(s), collapse = ", ")),
                        tr("panorama.historial.para_ti")),
                 textos(col("niveles", NA_character_), function(s)
                   paste(vapply(.pan_hechos_raw(s), nivel_nombre, character(1)), collapse = ", ")))
  por <- trimws(as.character(col("creado_por", NA_character_)))
  de <- ifelse(is.na(por) | !nzchar(por) | por %in% "sistema", tr("panorama.historial.sistema"), por)
  ret_por <- as.character(col("retirado_por", NA_character_))
  ret_en <- as.POSIXct(col("retirado_en"), tz = "UTC")
  detalle <- vapply(seq_len(n), function(i) {
    if (retirado[i])
      return(tr("panorama.historial.retirado_por", quien = if (is.na(ret_por[i])) "?" else ret_por[i],
                cuando = panorama_cuando(ret_en[i], ahora = ahora, tz = tz)))
    if (propia[i] && !is.na(col("sol_total")[i]))
      return(tr("panorama.solicitudes.atendida", n = as.character(col("sol_atendidas")[i]),
                total = as.character(col("sol_total")[i])))
    ""
  }, character(1))
  veces <- suppressWarnings(as.integer(col("contador", 1L))); veces[is.na(veces)] <- 1L
  out <- data.frame(id = f$id, cuando = f$cuando, dia = as.Date(f$cuando, tz = tz), tipo = f$tipo_feed,
                    titulo = f$titulo, de = de, para = para, estado = estado, detalle = detalle, veces = veces,
                    .acciones = ifelse(estado == "descartado", "reactivar", ""),
                    stringsAsFactors = FALSE, check.names = FALSE)
  out[order(out$cuando, decreasing = TRUE, na.last = TRUE), , drop = FALSE]
}

# ── Publicaciones con imágenes y tablas (Luis 2026-12-22) ─────────────────────
# A publication's documents live in the attachments layer (T106) under the
# entity "publicacion" (R/adjuntos_registro.R): its id is the aviso's, or a
# solicitud's group uuid (adj_publicacion_id()). Panorama shows them only for
# the avisos the session sees (avisos_visibles()): the first image in its
# Destacado, an icon with the count in the feed, all of them in the detail.

PANORAMA_PUB_IMG_EXT <- c("png", "jpg")   # what the layer stores an image as (WEBP is re-encoded)
PANORAMA_PUB_CACHE   <- 12L                # image bytes kept per session (documents never change)

# To SHOW (like load_revisiones()): the client's attachments table, the normal
# read (preload and caches included). list(ok = TRUE, tabla) or
# list(ok = FALSE, error): never an empty table for a read that failed. No
# file yet = ok with no rows.
panorama_pub_docs_leer <- function(client_id) {
  if (is.null(client_id) || !nzchar(client_id)) return(list(ok = FALSE, error = "sin client_id"))
  tryCatch({
    x <- .s3_read_with(ADJDOC_KEY, client_id = client_id)
    if (is.null(x) && !identical(.s3_existe(ADJDOC_KEY, client_id), FALSE))
      stop("[S3] could not read ", ADJDOC_KEY, call. = FALSE)
    list(ok = TRUE, tabla = .normalize(x, .schema_adjuntos_documentos))
  }, error = function(e) list(ok = FALSE, error = conditionMessage(e)))
}

# Do these avisos include publications (the only ones that can carry documents)?
panorama_pub_hay <- function(avisos) {
  if (is.null(avisos) || !nrow(avisos)) return(FALSE)
  clave <- if ("clave" %in% names(avisos)) avisos$clave else rep(NA_character_, nrow(avisos))
  any(avisos$tipo %in% "publicado" | (!is.na(clave) & startsWith(clave, "sol:")))
}

# The live documents of the publications among `avisos` (rows with id and
# clave), oldest first, with `pub_id` (= entidad_id). `tabla`: the attachments
# table (panorama_pub_docs_leer()$tabla).
panorama_pub_docs <- function(tabla, avisos) {
  vacia <- .normalize(NULL, .schema_adjuntos_documentos)
  if (is.null(tabla) || !nrow(tabla) || is.null(avisos) || !nrow(avisos)) return(vacia)
  clave <- if ("clave" %in% names(avisos)) avisos$clave else rep(NA_character_, nrow(avisos))
  ids <- unique(stats::na.omit(adj_publicacion_id(avisos$id, clave)))
  t <- tabla[tabla$entidad %in% "publicacion" & tabla$entidad_id %in% ids & is.na(tabla$papelera_en), , drop = FALSE]
  t[order(t$creado), , drop = FALSE]
}

# Which of these documents are images the page can show.
panorama_pub_es_imagen <- function(docs) docs$clase %in% "archivo" & docs$ext %in% PANORAMA_PUB_IMG_EXT

# The image URLs of a session. Each document gets ONE URL for the session
# (registered once: the page keeps it across refreshes and the browser its
# copy), named by a random token -- the document's id never appears in it, and
# the session's own token is in the path too: it cannot be guessed. At every
# request the server checks again that the document belongs to the client
# the session is on now (cliente_actual()) and to a publication it sees now
# (permitidos(): the doc ids of panorama_pub_docs() for its visible avisos):
# a staff jump to another client, or a publication taken down, ends it (404).
#   registrar(nombre, datos, filtro): session$registerDataObj (tests pass theirs)
#   leer(client_id, doc_id): documento_bytes() (almacen_leer() refuses another
#     client's key)
# Returns list(url(client_id, doc_id), filtro).
panorama_pub_imagenes <- function(registrar, cliente_actual, permitidos, leer = documento_bytes) {
  urls <- new.env(parent = emptyenv())
  bytes <- new.env(parent = emptyenv()); orden <- character()
  no <- function() shiny::httpResponse(404L, "text/plain", "", headers = list("Cache-Control" = "no-store"))
  filtro <- function(datos, req) {
    if (is.null(datos) || is.null(datos$cid) || is.null(datos$doc_id)) return(no())
    c <- tryCatch(cliente_actual(), error = function(e) NULL)
    if (!identical(tolower(c %||% ""), tolower(datos$cid))) return(no())
    if (!isTRUE(datos$doc_id %in% tryCatch(permitidos(), error = function(e) character()))) return(no())
    k <- paste(datos$cid, datos$doc_id)
    d <- get0(k, envir = bytes, inherits = FALSE)
    if (is.null(d)) {
      b <- tryCatch(leer(datos$cid, datos$doc_id), error = function(e) {
        message("[panorama] imagen de publicación no leída: ", conditionMessage(e)); NULL })
      mime <- if (is.null(b)) NULL else .visor_mime(b$bytes, "imagen")
      if (is.null(mime)) return(no())
      d <- list(bytes = b$bytes, mime = mime)
      assign(k, d, envir = bytes); orden <<- c(setdiff(orden, k), k)
      while (length(orden) > PANORAMA_PUB_CACHE) { rm(list = orden[1], envir = bytes); orden <<- orden[-1] }
    }
    shiny::httpResponse(200L, d$mime, d$bytes, headers = list(
      "X-Content-Type-Options" = "nosniff",
      "Cache-Control" = "private, max-age=86400",   # the URL is this session's, the document never changes
      "Referrer-Policy" = "no-referrer"))
  }
  url <- function(client_id, doc_id) {
    k <- paste(client_id, doc_id)
    u <- get0(k, envir = urls, inherits = FALSE)
    if (is.null(u)) {
      nombre <- paste0("pubimg_", paste(sprintf("%02x", as.integer(openssl::rand_bytes(16))), collapse = ""))
      u <- registrar(nombre, list(cid = client_id, doc_id = doc_id), filtro)
      assign(k, u, envir = urls)
    }
    u
  }
  list(url = url, filtro = filtro)
}
