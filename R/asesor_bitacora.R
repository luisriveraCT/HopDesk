# =============================================================================
# R/asesor_bitacora.R -- the advisor's conversation log (E2_asesor_contexto_
# bitacora_paso0.md §2, approved by Luis 2026-12-25 with his changes)
#
# Every question the advisor finishes (well or not) leaves one row, in the
# client's own folder:
#   <cliente>/asesor/conversaciones/AAAA-MM/<conversacion>.rds  one row per
#       question: what the person wrote and read (real names), the coded
#       copy that went to the API (messages, tool inputs and results), and
#       tokens, cost, model, request ids, duration
#   <cliente>/asesor/conversaciones/AAAA-MM/indice.rds  one row per
#       question, no text: who, when, result, tools, cost (the reader's list)
# The month is the conversation's first one (UTC): a conversation never
# splits. Not kept: thinking blocks, the key, the code table as such.
#
# Writes: strict read and If-Match (modificar_tabla_completa), with their
# event as an action of class S whose home is hd-admin: the client's log
# shows nothing of it (Luis, 2026-12-25 PM: only «empezó»/«terminó»). The
# change log copies no text of these tables (R/persistence.R, .t72_diferencia).
# Only R/asesor_module.R writes here, after the answer is on screen.
# =============================================================================

ASESOR_BITACORA_CARPETA <- "asesor/conversaciones"

asesor_bitacora_mes <- function(ahora = Sys.time()) format(ahora, "%Y-%m", tz = "UTC")
asesor_bitacora_llave <- function(mes, conv_id) sprintf("%s/%s/%s.rds", ASESOR_BITACORA_CARPETA, mes, conv_id)
asesor_bitacora_indice_llave <- function(mes) sprintf("%s/%s/indice.rds", ASESOR_BITACORA_CARPETA, mes)

.schema_asesor_bitacora <- function() data.frame(
  id = character(), conv_id = character(), n = integer(),
  usuario = character(), casa = character(),
  perfil = character(),              # "cliente" or "staff" (the Staff advisor saves in hd-admin)
  cliente_salto = character(),       # the Staff advisor's jump target, "" without one
  inicio = as.POSIXct(character(), tz = "UTC"), fin = as.POSIXct(character(), tz = "UTC"),
  resultado = character(),
  pregunta = character(),            # what the person wrote
  respuesta = character(),           # what the person read (translated), or the notice
  pregunta_codificada = character(), # what left HopDesk as the question
  api_json = character(),            # the coded API copy of this question (JSON)
  herramientas = character(), rondas = integer(), llamadas = integer(),
  tokens_entrada = numeric(), tokens_cache_escritura = numeric(), tokens_cache_lectura = numeric(),
  tokens_salida = numeric(), usd = numeric(), modelo = character(), respaldo = logical(),
  request_ids = character(), duracion_s = numeric(), notas = character(),
  stringsAsFactors = FALSE)

.schema_asesor_bitacora_indice <- function() data.frame(
  id = character(), conv_id = character(), n = integer(), usuario = character(),
  perfil = character(), cliente_salto = character(),
  fin = as.POSIXct(character(), tz = "UTC"), resultado = character(), herramientas = character(),
  usd = numeric(), stringsAsFactors = FALSE)

# The coded API copy of the question in progress (before any revert: a
# question that fails is taken out of the conversation, not out of the log).
asesor_bitacora_api <- function(conv) {
  q <- conv$pregunta
  if (is.null(q)) return(list())
  n <- length(conv$mensajes)
  if (n <= q$desde) list() else conv$mensajes[seq.int(q$desde + 1L, n)]
}

# The row of the question that just ended. `conv`: the conversation AFTER
# its screen copy was updated (the person's question and the answer or the
# notice are its last entries); `api`: asesor_bitacora_api() taken before.
# perfil/cliente_salto: the Staff advisor passes "staff" and the client it
# jumped to ("" without a jump), and saves with cid = "hd-admin".
asesor_bitacora_fila <- function(conv, resultado, api, usuario, casa, ahora = Sys.time(),
                                 perfil = "cliente", cliente_salto = "") {
  q <- conv$pregunta
  if (is.null(conv$bitacora_id)) {
    conv$bitacora_id <- uuid::UUIDgenerate()
    conv$bitacora_mes <- asesor_bitacora_mes(q$t0 %||% ahora)
    conv$bitacora_n <- 0L
  }
  conv$bitacora_n <- conv$bitacora_n + 1L
  pant <- conv$pantalla
  roles <- vapply(pant, function(p) as.character(p$rol %||% ""), "")
  i_preg <- utils::tail(which(roles == "usuario"), 1L)
  despues <- if (length(i_preg)) pant[seq_along(pant) > i_preg] else list()
  respuesta <- paste(vapply(despues, function(p) as.character(p$texto %||% ""), ""), collapse = "\n\n")
  primero <- if (length(api)) api[[1]] else NULL
  preg_cod <- if (!is.null(primero) && identical(primero$role, "user"))
    paste(vapply(Filter(function(b) identical(b$type, "text"), primero$content), function(b) as.character(b$text %||% ""), ""),
          collapse = "\n") else NA_character_
  num <- function(x) as.numeric(x %||% 0)
  data.frame(
    id = paste0(conv$bitacora_id, "-", conv$bitacora_n), conv_id = conv$bitacora_id, n = conv$bitacora_n,
    usuario = as.character(usuario %||% NA_character_), casa = as.character(casa %||% NA_character_),
    perfil = as.character(perfil), cliente_salto = as.character(cliente_salto %||% ""),
    inicio = as.POSIXct(q$t0 %||% ahora, tz = "UTC"), fin = as.POSIXct(ahora, tz = "UTC"),
    resultado = as.character(resultado),
    pregunta = if (length(i_preg)) as.character(pant[[i_preg]]$texto %||% "") else NA_character_,
    respuesta = respuesta, pregunta_codificada = preg_cod,
    api_json = as.character(jsonlite::toJSON(api, auto_unbox = TRUE, null = "null", na = "null", digits = NA)),
    herramientas = paste(q$herramientas %||% character(), collapse = ","),
    rondas = as.integer(q$rondas %||% 0L), llamadas = as.integer(q$llamadas %||% 0L),
    tokens_entrada = num(q$uso$entrada), tokens_cache_escritura = num(q$uso$cache_escritura),
    tokens_cache_lectura = num(q$uso$lectura), tokens_salida = num(q$uso$salida),
    usd = round(num(q$usd), 6), modelo = as.character(q$modelo %||% NA_character_), respaldo = isTRUE(q$respaldo),
    request_ids = paste(q$request_ids %||% character(), collapse = ","),
    duracion_s = if (is.null(q$t0)) 0 else round(as.numeric(difftime(ahora, q$t0, units = "secs")), 1),
    notas = paste(conv$notas_incluidas %||% character(), collapse = ","),
    stringsAsFactors = FALSE)
}

# Saves the row in its conversation and its line in the month's index. The
# event is the advisor's (class S, home hd-admin): nothing reaches the
# client's log. A failed read or write stop()s (the caller says so).
asesor_bitacora_guardar <- function(cid, fila, mes) {
  if (is.null(cid) || !nzchar(cid)) stop("asesor_bitacora_guardar: sin client_id", call. = FALSE)
  ev <- list(usuario = fila$usuario, modulo = "asesor", accion = "asesor_bitacora_guardar",
             target_id = fila$id, home = .T87_CASA_STAFF)
  modificar_tabla_completa(asesor_bitacora_llave(mes, fila$conv_id), cid, .schema_asesor_bitacora,
    function(df) rbind(df[df$id != fila$id, , drop = FALSE], fila), evento = ev)
  idx <- fila[, names(.schema_asesor_bitacora_indice()), drop = FALSE]
  modificar_tabla_completa(asesor_bitacora_indice_llave(mes), cid, .schema_asesor_bitacora_indice,
    function(df) rbind(df[df$id != idx$id, , drop = FALSE], idx),
    evento = evento_parte_de("asesor_bitacora_guardar", modulo = "asesor", usuario = fila$usuario, home = .T87_CASA_STAFF))
  invisible(TRUE)
}

# ── Reading (the viewer, R/asesor_bitacora_visor.R) ─────────────────────────

# The months a viewer offers, newest first: this one (UTC) and the 11 before
# it, the 12 months the log is kept.
asesor_bitacora_meses <- function(ahora = Sys.time(), n = 12L) {
  p <- as.POSIXlt(ahora, tz = "UTC")
  k <- ((p$year + 1900L) * 12L + p$mon) - seq_len(n) + 1L
  sprintf("%04d-%02d", k %/% 12L, k %% 12L + 1L)
}

# A month or a conversation id that came from the browser is checked before
# it becomes part of a key: nothing but AAAA-MM and a UUID.
.asesor_bitacora_valida <- function(mes, conv_id = NULL) {
  ok <- is.character(mes) && length(mes) == 1L && !is.na(mes) && grepl("^[0-9]{4}-(0[1-9]|1[0-2])$", mes) &&
    (is.null(conv_id) || (is.character(conv_id) && length(conv_id) == 1L && !is.na(conv_id) &&
                          grepl("^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$", conv_id)))
  if (!ok) stop("asesor_bitacora: mes o conversacion no validos", call. = FALSE)
  invisible(TRUE)
}

# The month's index, newest first. Strict: a failed read stop()s (never an
# empty month); a month with no question yet is an empty index.
asesor_bitacora_indice_leer <- function(cid, mes) {
  if (is.null(cid) || !nzchar(cid)) stop("asesor_bitacora_indice_leer: sin client_id", call. = FALSE)
  .asesor_bitacora_valida(mes)
  d <- leer_tabla_para_escribir(asesor_bitacora_indice_llave(mes), cid, .schema_asesor_bitacora_indice)
  d <- d[order(d$fin, decreasing = TRUE), , drop = FALSE]
  rownames(d) <- NULL
  d
}

# One conversation, its questions in order. Strict, as the index.
asesor_bitacora_conversacion_leer <- function(cid, mes, conv_id) {
  if (is.null(cid) || !nzchar(cid)) stop("asesor_bitacora_conversacion_leer: sin client_id", call. = FALSE)
  .asesor_bitacora_valida(mes, conv_id)
  d <- leer_tabla_para_escribir(asesor_bitacora_llave(mes, conv_id), cid, .schema_asesor_bitacora)
  d <- d[order(d$n), , drop = FALSE]
  rownames(d) <- NULL
  d
}
