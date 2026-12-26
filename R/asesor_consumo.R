# =============================================================================
# R/asesor_consumo.R -- the advisor's own spending brake (ASESOR_IA_paso1 §4)
#
# hd-admin/asesor/consumo.rds counts tokens and an estimate in USD, one row per
# (UTC month, client's day, client, user). The cap is the account's: the
# month's total over every client. Written after EACH call with
# modificar_hd_admin() (strict read, change, If-Match write; someone else's
# write in between is read again and retried), so two sessions at once keep
# both sums.
#
# Before each call the brake reads the month (a failed read turns the advisor
# off: never 0) and adds the call's worst case -- the whole body uncached plus
# max_tokens of output, at the highest rate any model that may answer
# charges. Over ASESOR_APAGADO_USD (90 % of the cap) the call is not made.
# =============================================================================

ASESOR_TOPE_USD    <- 150
ASESOR_APAGADO_USD <- 135
ASESOR_CONSUMO_LLAVE <- "asesor/consumo.rds"

# USD per million tokens, from platform.claude.com/docs/en/about-claude/pricing
# on 2026-12-24. The fallback models are listed so a fallback is charged at
# its own (higher) price; anything not listed is charged at the highest row.
ASESOR_TARIFAS <- data.frame(
  modelo   = c("claude-opus-5-5", "claude-opus-5", "claude-opus-4-8"),
  entrada  = c(4, 5, 5),
  cache_5m = c(5, 6.25, 6.25),
  cache_1h = c(8, 10, 10),
  lectura  = c(0.20, 0.50, 0.50),
  salida   = c(20, 25, 25),
  stringsAsFactors = FALSE)

.asesor_tarifa_alta <- function() lapply(ASESOR_TARIFAS[, -1], max)

.schema_asesor_consumo <- function() data.frame(
  mes = character(), dia = character(), client_id = character(), user = character(),
  preguntas = integer(), llamadas = integer(),
  tokens_entrada = numeric(), tokens_cache_escritura = numeric(), tokens_cache_lectura = numeric(),
  tokens_salida = numeric(), usd = numeric(), actualizado = character(),
  stringsAsFactors = FALSE)

asesor_mes_utc <- function(ahora = Sys.time()) format(ahora, "%Y-%m", tz = "UTC")

# The two advisors' profiles: the key's variable NAME, the cap, the brake and
# the spending table (reportes/VEL_asesor_staff_paso0.md §2). A function, so
# the staff constants (R/asesor_staff_*.R) may load after this file.
asesor_perfil <- function(nombre = "cliente") switch(nombre,
  cliente = list(nombre = "cliente", var_llave = "ANTHROPIC_API_KEY", tope_usd = ASESOR_TOPE_USD,
                 apagado_usd = ASESOR_APAGADO_USD, consumo = ASESOR_CONSUMO_LLAVE),
  staff   = list(nombre = "staff", var_llave = ASESOR_STAFF_VAR_LLAVE, tope_usd = ASESOR_STAFF_TOPE_USD,
                 apagado_usd = ASESOR_STAFF_APAGADO_USD, consumo = ASESOR_STAFF_CONSUMO_LLAVE),
  stop("asesor_perfil: perfil desconocido", call. = FALSE))

# The four token counts of a response's usage (0 when absent).
asesor_uso <- function(resp) {
  u <- resp$usage %||% list()
  n <- function(x) { v <- suppressWarnings(as.numeric(x %||% 0)); if (!length(v) || is.na(v[1])) 0 else v[1] }
  list(entrada = n(u$input_tokens), cache_escritura = n(u$cache_creation_input_tokens),
       cache_1h = n(u$cache_creation$ephemeral_1h_input_tokens), lectura = n(u$cache_read_input_tokens),
       salida = n(u$output_tokens))
}

# Did a fallback model answer? (§1.3) Another model, or a fallback block.
asesor_hubo_respaldo <- function(resp) {
  tipos <- vapply(resp$content %||% list(), function(b) as.character(b$type %||% ""), "")
  !identical(as.character(resp$model %||% ""), ASESOR_MODELO) || "fallback" %in% tipos
}

# USD of one response: its model's row; with a fallback, or a model not in the
# table, the highest rate.
asesor_costo_usd <- function(resp) {
  u <- asesor_uso(resp)
  t <- if (asesor_hubo_respaldo(resp)) .asesor_tarifa_alta()
       else as.list(ASESOR_TARIFAS[ASESOR_TARIFAS$modelo == ASESOR_MODELO, -1])
  c5 <- max(u$cache_escritura - u$cache_1h, 0)
  (u$entrada * t$entrada + c5 * t$cache_5m + u$cache_1h * t$cache_1h + u$lectura * t$lectura +
     u$salida * t$salida) / 1e6
}

# The worst case of sending `cuerpo_json`: every character a token over 3
# (on purpose more than the real ~3.5), all uncached, plus max_tokens of
# output, at the highest rate.
asesor_peor_caso <- function(cuerpo_json, max_tokens = ASESOR_MAX_TOKENS) {
  t <- .asesor_tarifa_alta()
  (nchar(cuerpo_json, type = "chars") / 3 * t$entrada + max_tokens * t$salida) / 1e6
}

# The month's table, strict: a failed read stop()s.
asesor_consumo_leer <- function(perfil = asesor_perfil("cliente")) leer_hd_admin(perfil$consumo, .schema_asesor_consumo)

asesor_usd_mes <- function(df, mes = asesor_mes_utc()) {
  if (!is.data.frame(df) || !nrow(df)) return(0)
  sum(.ase_num(df$usd[df$mes %in% mes]))
}

asesor_preguntas_dia <- function(df, cid, user, dia) {
  if (!is.data.frame(df) || !nrow(df)) return(0L)
  as.integer(sum(.ase_num(df$preguntas[df$dia %in% dia & df$client_id %in% cid & df$user %in% user])))
}

# May a call of `peor` USD be made now? list(ok, motivo = "lectura" | "tope",
# usd = the month so far, df = the table read).
asesor_freno <- function(peor, ahora = Sys.time(), perfil = asesor_perfil("cliente")) {
  df <- tryCatch(asesor_consumo_leer(perfil), error = function(e) e)
  if (inherits(df, "error")) {
    cat("[ASESOR] consumo ilegible: el asesor se apaga en esta sesion\n", file = stderr())
    return(list(ok = FALSE, motivo = "lectura", usd = NA_real_, df = NULL))
  }
  usd <- asesor_usd_mes(df, asesor_mes_utc(ahora))
  if (usd + peor > perfil$apagado_usd) return(list(ok = FALSE, motivo = "tope", usd = usd, df = df))
  list(ok = TRUE, motivo = NULL, usd = usd, df = df)
}

# Adds one call (and, with pregunta = TRUE, one question) to the row of
# (month, day, client, user). TRUE when written; FALSE (one line in stderr,
# figures only) when not -- the caller turns the advisor off then. The write
# carries a system event (T72): one staff-only row in hd-admin's log.
asesor_consumo_sumar <- function(cid, user, dia, uso, usd, pregunta = FALSE, llamada = TRUE, ahora = Sys.time(),
                                 perfil = asesor_perfil("cliente")) {
  mes <- asesor_mes_utc(ahora)
  ok <- tryCatch({
    ev <- evento_sistema("asesor", "asesor_consumo", tr("comun.asesor.log.consumo", cliente = cid))
    modificar_hd_admin(perfil$consumo, .schema_asesor_consumo, evento = ev, function(df) {
      df <- as.data.frame(df, stringsAsFactors = FALSE)
      k <- which(df$mes %in% mes & df$dia %in% dia & df$client_id %in% cid & df$user %in% user)
      if (!length(k)) {
        fila <- .schema_asesor_consumo()[NA_integer_, , drop = FALSE]
        fila$mes <- mes; fila$dia <- dia; fila$client_id <- cid; fila$user <- user
        fila[, c("preguntas", "llamadas")] <- 0L
        fila[, c("tokens_entrada", "tokens_cache_escritura", "tokens_cache_lectura", "tokens_salida", "usd")] <- 0
        df <- rbind(df[, names(fila), drop = FALSE], fila)
        k <- nrow(df)
      }
      k <- k[1]
      df$preguntas[k] <- .ase_num(df$preguntas[k]) + as.integer(isTRUE(pregunta))
      df$llamadas[k]  <- .ase_num(df$llamadas[k]) + as.integer(isTRUE(llamada))
      df$tokens_entrada[k]         <- .ase_num(df$tokens_entrada[k]) + (uso$entrada %||% 0)
      df$tokens_cache_escritura[k] <- .ase_num(df$tokens_cache_escritura[k]) + (uso$cache_escritura %||% 0)
      df$tokens_cache_lectura[k]   <- .ase_num(df$tokens_cache_lectura[k]) + (uso$lectura %||% 0)
      df$tokens_salida[k]          <- .ase_num(df$tokens_salida[k]) + (uso$salida %||% 0)
      df$usd[k]                    <- .ase_num(df$usd[k]) + usd
      df$actualizado[k]            <- format(ahora, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      df
    })
    TRUE
  }, error = function(e) FALSE)
  if (!ok) cat(sprintf("[ASESOR_CONSUMO_NO_ESCRITO] cliente=%s mes=%s usd=%.4f\n", cid, mes, usd), file = stderr())
  ok
}
