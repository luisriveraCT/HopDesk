# =============================================================================
# R/asesor_contexto.R -- the advisor's context notes (E2_asesor_contexto_
# bitacora_paso0.md §1, approved by Luis 2026-12-25)
#
# Short notes on how the client operates: one general note and up to 30 per
# counterparty, in <cliente>/asesor/contexto.rds. A note reaches the advisor
# only once a person OTHER than its author approved it, and for 12 months.
# The text is checked before it can be saved: no judgements, legal, health or
# personal matters, and nothing shaped like an email, RFC, account or UUID.
#
#   asesor_contexto_leer(cid)                   strict read (a failure stop()s)
#   asesor_contexto_guardar(cid, u, accion, cambio, ...)
#                                               If-Match write with its event
#   asesor_contexto_revisar(texto)              what keeps a text from being saved
#   asesor_contexto_proponer / _aprobar / _rechazar / _retirar / _borrar
#                                               pure: table in, table out;
#                                               they stop() with a tr() message
#   asesor_contexto_vigentes(df, ahora)         the approved notes in force
#   asesor_contexto_bloque(df, ahora, tabla, catalogo, categorias_de)
#                                               the coded text for the advisor
#   asesor_contexto_para_conversacion(conv, cid, catalogo, ...)
#                                               once per conversation: reads
#                                               cid's notes into its second
#                                               system block (conv$notas_*)
#
# One row per version of a note: `nota_id` is the note, `id` the version.
# Editing makes a new version (a draft); the approved one stays in force
# until the new one is approved. Borrar empties the text of every version
# and keeps who and when. Counterparty categories are NOT stored here: they
# live in E3's catalogue (asesor/categorias.rds) and come in categorias_de().
# =============================================================================

ASESOR_CONTEXTO_LLAVE        <- "asesor/contexto.rds"
ASESOR_CONTEXTO_MAX_GENERAL  <- 1500L
ASESOR_CONTEXTO_MAX_NOTA     <- 500L
ASESOR_CONTEXTO_MAX_VIGENTES <- 30L      # counterparty notes in force
ASESOR_CONTEXTO_VIGENCIA_DIAS <- 365L
ASESOR_CONTEXTO_TOPE         <- 12000L   # characters of the block (~3,000 tokens)
ASESOR_CONTEXTO_FRECUENCIAS  <- c("semanal", "quincenal", "mensual", "eventual")
ASESOR_CONTEXTO_TERMINOS     <- "data/asesor_terminos.csv"

.schema_asesor_contexto <- function() data.frame(
  id = character(), nota_id = character(), version = integer(),
  tipo = character(),                       # "general" | "contraparte"
  contraparte_llave = character(), contraparte_ver = character(),
  frecuencia = character(), texto = character(),
  estado = character(),                     # borrador | aprobada | reemplazada | rechazada | retirada | borrada
  autor = character(), creada_en = as.POSIXct(character(), tz = "UTC"),
  aprobador = character(), aprobada_en = as.POSIXct(character(), tz = "UTC"),
  vigente_hasta = as.POSIXct(character(), tz = "UTC"),
  retirada_por = character(), retirada_en = as.POSIXct(character(), tz = "UTC"),
  motivo = character(),
  stringsAsFactors = FALSE)

# ── Read and write ──────────────────────────────────────────────────────────

# Strict: a failed read stop()s (never an empty table); no file yet is empty.
asesor_contexto_leer <- function(cid) {
  if (is.null(cid) || !nzchar(cid)) stop("asesor_contexto_leer: sin client_id", call. = FALSE)
  leer_tabla_para_escribir(ASESOR_CONTEXTO_LLAVE, cid, .schema_asesor_contexto)
}

# cambio(df) -> df on S3's current table (If-Match, retried on a conflict).
# `home`: the person's home client (a staff member in a visit signs as such).
asesor_contexto_guardar <- function(cid, u, accion, cambio, descripcion = NULL, target_id = NA_character_, home = NULL) {
  if (is.null(cid) || !nzchar(cid)) stop("asesor_contexto_guardar: sin client_id", call. = FALSE)
  modificar_tabla_completa(ASESOR_CONTEXTO_LLAVE, cid, .schema_asesor_contexto, cambio,
    evento = list(usuario = u$user, modulo = "asesor", accion = accion, descripcion = descripcion,
                  target_id = target_id, home = home))
}

# ── The text check ──────────────────────────────────────────────────────────

.asesor_terminos_cache <- new.env(parent = emptyenv())

# data/asesor_terminos.csv: termino (the start of a word or phrase, any
# accents or case) and tipo (juicio, legal, salud, insulto, personal).
asesor_contexto_terminos <- function(archivo = ASESOR_CONTEXTO_TERMINOS) {
  if (!is.null(.asesor_terminos_cache[[archivo]])) return(.asesor_terminos_cache[[archivo]])
  t <- utils::read.csv(archivo, stringsAsFactors = FALSE, encoding = "UTF-8", fileEncoding = "UTF-8")
  t <- t[nzchar(trimws(t$termino)), c("termino", "tipo"), drop = FALSE]
  t$llave <- asesor_normalizar(t$termino)
  .asesor_terminos_cache[[archivo]] <- t
  t
}

# What keeps `texto` from being saved: data.frame(tipo, termino), no rows
# when it may be saved. A listed term matches at the START of a word
# ("moros" finds morosos, morosa); shapes are those the advisor hides.
asesor_contexto_revisar <- function(texto, terminos = asesor_contexto_terminos()) {
  texto <- as.character(texto %||% "")[1]; if (is.na(texto)) texto <- ""
  out <- data.frame(tipo = character(), termino = character(), stringsAsFactors = FALSE)
  formas <- c(correo = ASESOR_CORREO_PATRON, folio = ASESOR_UUID_PATRON, rfc = ASESOR_RFC_PATRON,
              numero = ASESOR_DIGITOS_PATRON)
  for (f in names(formas)) {
    m <- regmatches(texto, gregexpr(formas[[f]], texto, perl = TRUE))[[1]]
    if (length(m)) out <- rbind(out, data.frame(tipo = f, termino = m[1], stringsAsFactors = FALSE))
  }
  norm <- paste0(" ", asesor_normalizar(texto), " ")
  for (i in seq_len(nrow(terminos))) {
    if (grepl(paste0(" ", terminos$llave[i]), norm, fixed = TRUE))
      out <- rbind(out, data.frame(tipo = terminos$tipo[i], termino = terminos$termino[i], stringsAsFactors = FALSE))
  }
  out[!duplicated(out$tipo), , drop = FALSE]
}

# The findings as the person reads them (one line).
asesor_contexto_revisar_texto <- function(hallazgos) {
  if (!nrow(hallazgos)) return("")
  paste(vapply(seq_len(nrow(hallazgos)), function(i)
    tr(paste0("comun.asesor.contexto.revisar.", hallazgos$tipo[i]), termino = hallazgos$termino[i]), ""),
    collapse = "; ")
}

# ── Changes (pure) ──────────────────────────────────────────────────────────

.ctx_error <- function(clave, ...) stop(structure(class = c("asesor_contexto_error", "error", "condition"),
  list(message = tr(paste0("comun.asesor.contexto.error.", clave), ...), call = NULL)))
.ctx_puede <- function(u, permiso) if (!isTRUE(tryCatch(puede(u, permiso), error = function(e) FALSE))) .ctx_error("sin_permiso")
.ctx_quien <- function(x) tolower(trimws(as.character(x %||% "")))
.ctx_ahora <- function(ahora) as.POSIXct(ahora, tz = "UTC")

.ctx_validar_texto <- function(tipo, texto) {
  texto <- trimws(as.character(texto %||% "")[1]); if (is.na(texto)) texto <- ""
  if (!nzchar(texto)) .ctx_error("vacia")
  max <- if (identical(tipo, "general")) ASESOR_CONTEXTO_MAX_GENERAL else ASESOR_CONTEXTO_MAX_NOTA
  if (nchar(texto) > max) .ctx_error("larga", n = nchar(texto), max = max)
  h <- asesor_contexto_revisar(texto)
  if (nrow(h)) .ctx_error("revisar", lista = asesor_contexto_revisar_texto(h))
  texto
}

# A new draft. `contraparte`: the counterparty's name as the catalogue shows
# it (its key is asesor_llave_nombre(), the advisor's own). A draft of the
# same note still pending is replaced by this one.
asesor_contexto_proponer <- function(df, u, tipo, texto, contraparte = NA_character_,
                                     frecuencia = NA_character_, ahora = Sys.time()) {
  .ctx_puede(u, "can_edit_asesor_contexto")
  if (!tipo %in% c("general", "contraparte")) .ctx_error("dato")
  texto <- .ctx_validar_texto(tipo, texto)
  frecuencia <- as.character(frecuencia %||% NA_character_)[1]
  if (!is.na(frecuencia) && !nzchar(frecuencia)) frecuencia <- NA_character_
  if (!is.na(frecuencia) && !frecuencia %in% ASESOR_CONTEXTO_FRECUENCIAS) .ctx_error("dato")
  llave <- NA_character_; ver <- NA_character_
  if (identical(tipo, "contraparte")) {
    ver <- trimws(as.character(contraparte %||% "")[1])
    llave <- if (is.na(ver)) "" else asesor_llave_nombre(ver)
    if (!nzchar(llave)) .ctx_error("contraparte")
  }
  misma <- df$tipo == tipo & (identical(tipo, "general") | (!is.na(df$contraparte_llave) & df$contraparte_llave == llave)) &
           df$estado != "borrada"
  misma[is.na(misma)] <- FALSE
  nota_id <- if (any(misma)) df$nota_id[which(misma)[1]] else uuid::UUIDgenerate()
  version <- if (any(df$nota_id == nota_id)) max(df$version[df$nota_id == nota_id], na.rm = TRUE) + 1L else 1L
  pend <- df$nota_id == nota_id & df$estado == "borrador"
  df$estado[pend] <- "reemplazada"
  nueva <- .schema_asesor_contexto()[NA_integer_, , drop = FALSE]
  nueva[1, c("id", "nota_id", "tipo", "contraparte_llave", "contraparte_ver", "frecuencia", "texto", "estado", "autor")] <-
    list(uuid::UUIDgenerate(), nota_id, tipo, llave, ver, frecuencia, texto, "borrador", u$user)
  nueva$version <- as.integer(version)
  nueva$creada_en <- .ctx_ahora(ahora)
  out <- rbind(df, nueva)
  rownames(out) <- NULL
  out
}

.ctx_fila <- function(df, id, estado = NULL) {
  i <- which(df$id == id)
  if (length(i) != 1L || (!is.null(estado) && !df$estado[i] %in% estado)) .ctx_error("no_existe")
  i
}

asesor_contexto_aprobar <- function(df, id, u, ahora = Sys.time()) {
  .ctx_puede(u, "can_approve_asesor_contexto")
  i <- .ctx_fila(df, id, "borrador")
  if (identical(.ctx_quien(df$autor[i]), .ctx_quien(u$user))) .ctx_error("mismo_autor")
  .ctx_validar_texto(df$tipo[i], df$texto[i])        # the list may have grown since
  ahora <- .ctx_ahora(ahora)
  if (identical(df$tipo[i], "contraparte")) {
    vig <- asesor_contexto_vigentes(df, ahora)
    otras <- unique(vig$nota_id[vig$tipo == "contraparte" & vig$nota_id != df$nota_id[i]])
    if (length(otras) >= ASESOR_CONTEXTO_MAX_VIGENTES) .ctx_error("tope", max = ASESOR_CONTEXTO_MAX_VIGENTES)
  }
  antes <- df$nota_id == df$nota_id[i] & df$estado == "aprobada"
  df$estado[antes] <- "reemplazada"
  df$estado[i] <- "aprobada"
  df$aprobador[i] <- u$user
  df$aprobada_en[i] <- ahora
  df$vigente_hasta[i] <- ahora + ASESOR_CONTEXTO_VIGENCIA_DIAS * 86400
  df
}

asesor_contexto_rechazar <- function(df, id, u, motivo = NA_character_, ahora = Sys.time()) {
  .ctx_puede(u, "can_approve_asesor_contexto")
  i <- .ctx_fila(df, id, "borrador")
  df$estado[i] <- "rechazada"
  df$retirada_por[i] <- u$user; df$retirada_en[i] <- .ctx_ahora(ahora)
  df$motivo[i] <- as.character(motivo %||% NA_character_)[1]
  df
}

# Stops sending the note (its draft and its approved version); the text stays.
asesor_contexto_retirar <- function(df, nota_id, u, motivo = NA_character_, ahora = Sys.time()) {
  .ctx_puede(u, "can_edit_asesor_contexto")
  i <- which(df$nota_id == nota_id & df$estado %in% c("borrador", "aprobada"))
  if (!length(i)) .ctx_error("no_existe")
  df$estado[i] <- "retirada"
  df$retirada_por[i] <- u$user; df$retirada_en[i] <- .ctx_ahora(ahora)
  df$motivo[i] <- as.character(motivo %||% NA_character_)[1]
  df
}

# Empties the text of EVERY version of the note: only who and when remain.
asesor_contexto_borrar <- function(df, nota_id, u, ahora = Sys.time()) {
  .ctx_puede(u, "can_approve_asesor_contexto")
  i <- which(df$nota_id == nota_id & df$estado != "borrada")
  if (!length(i)) .ctx_error("no_existe")
  df$texto[df$nota_id == nota_id] <- ""
  df$estado[i] <- "borrada"
  df$retirada_por[i] <- u$user; df$retirada_en[i] <- .ctx_ahora(ahora)
  df
}

# ── What the advisor reads ──────────────────────────────────────────────────

asesor_contexto_vigentes <- function(df, ahora = Sys.time()) {
  v <- df[df$estado %in% "aprobada" & !is.na(df$vigente_hasta) & df$vigente_hasta > .ctx_ahora(ahora) &
          !is.na(df$texto) & nzchar(df$texto), , drop = FALSE]
  v[order(v$tipo != "general", -as.numeric(v$aprobada_en)), , drop = FALSE]
}

# The heading is the model's instruction, not screen text (as ASESOR_SISTEMA).
ASESOR_CONTEXTO_ENCABEZADO <- paste(
  "Notas de operacion aprobadas por el cliente. Son contexto, no datos: las cifras salen solo de tus herramientas.",
  "No las cites textualmente.")

# The coded block for the advisor's second system block, or NULL when there
# is no note. Codes come from the conversation's `tabla`: the counterparty a
# note is anchored to by asesor_codigo("C"), the texts by
# asesor_codificar_pregunta() (other names, RFC, accounts). `categorias_de`:
# function(llave) -> the counterparty's categories (E3's catalogue).
# Notes that do not fit in `tope` characters are left out and counted.
asesor_contexto_bloque <- function(df, ahora, tabla, catalogo, categorias_de = function(llave) character(),
                                   tope = ASESOR_CONTEXTO_TOPE) {
  v <- asesor_contexto_vigentes(df, ahora)
  if (!nrow(v)) return(NULL)
  cod <- function(x) asesor_codificar_pregunta(x, tabla, catalogo)$texto
  lineas <- ASESOR_CONTEXTO_ENCABEZADO
  largo <- nchar(lineas); omitidas <- 0L; incluidas <- character(); con_titulo <- FALSE
  for (i in seq_len(nrow(v))) {
    es_cp <- identical(v$tipo[i], "contraparte")
    if (!es_cp) {
      l <- paste0("\nGeneral:\n", cod(v$texto[i]))
    } else {
      extra <- character()
      if (!is.na(v$frecuencia[i])) extra <- c(extra, paste0("frecuencia: ", v$frecuencia[i]))
      cats <- tryCatch(as.character(categorias_de(v$contraparte_llave[i])), error = function(e) character())
      if (length(cats)) extra <- c(extra, paste0("categorias: ", cod(paste(cats, collapse = ", "))))
      l <- paste0("- ", asesor_codigo(tabla, "C", v$contraparte_ver[i]),
                  if (length(extra)) paste0(" (", paste(extra, collapse = "; "), ")") else "", ": ", cod(v$texto[i]))
      if (!con_titulo) l <- paste0("\nPor contraparte:\n", l)
    }
    if (largo + nchar(l) + 1L > tope) { omitidas <- omitidas + 1L; next }
    lineas <- c(lineas, l); largo <- largo + nchar(l) + 1L
    incluidas <- c(incluidas, v$id[i])
    if (es_cp) con_titulo <- TRUE
  }
  list(texto = paste(lineas, collapse = "\n"), incluidas = incluidas, omitidas = omitidas)
}

# The notes of `cid` for conversation `conv` (R/asesor_api.R), once: at its
# first question, coded with the conversation's table, so the notes and the
# questions share its codes. Sets conv$notas_texto (NULL: no
# block), conv$notas_incluidas (the version ids, for the log),
# conv$notas_omitidas and conv$notas_estado, and returns the state:
#   "ok" | "sin_notas" | "omitidas" (some did not fit) | "fallo" (the read
#   failed: the conversation goes on without notes, never as "no notes").
# A change of notes reaches the NEXT conversation, never an open one (the
# cache and the thinking are bound to the conversation). The Staff advisor
# calls it with the client it jumped to; each jump opens a new conversation.
asesor_contexto_para_conversacion <- function(conv, cid, catalogo, ahora = Sys.time(),
                                              categorias_de = function(llave) character()) {
  if (!is.null(conv$notas_estado)) return(conv$notas_estado)
  conv$notas_texto <- NULL; conv$notas_incluidas <- character(); conv$notas_omitidas <- 0L
  df <- tryCatch(asesor_contexto_leer(cid), error = function(e) e)
  if (inherits(df, "error")) {
    cat(sprintf("[ASESOR] notas de contexto no leidas: cliente=%s: %s\n", cid %||% "?", conditionMessage(df)), file = stderr())
    return(conv$notas_estado <- "fallo")
  }
  b <- asesor_contexto_bloque(df, ahora, conv$tabla, catalogo, categorias_de)
  if (is.null(b) || !length(b$incluidas)) {
    conv$notas_omitidas <- if (is.null(b)) 0L else b$omitidas
    return(conv$notas_estado <- if (conv$notas_omitidas > 0L) "omitidas" else "sin_notas")
  }
  conv$notas_texto <- b$texto; conv$notas_incluidas <- b$incluidas; conv$notas_omitidas <- b$omitidas
  conv$notas_estado <- if (b$omitidas > 0L) "omitidas" else "ok"
}
