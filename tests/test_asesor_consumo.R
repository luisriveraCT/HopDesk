# =============================================================================
# tests/test_asesor_consumo.R -- the advisor's spending brake
# (R/asesor_consumo.R, ASESOR_IA_paso1 §4). In-memory S3.
#   1  cost of one response: the model's row; a fallback (another model or a
#      fallback block) at the highest rate; 5m and 1h cache writes apart
#   2  the worst case grows with the body and uses the highest rate
#   3  adding: one row per (UTC month, day, client, user); sums; a question
#      only when told; the file lives in hd-admin
#   4  another session writing in between keeps both sums (If-Match)
#   5  a failed write is FALSE with a stderr line of figures only
#   6  the brake: a failed read turns it off (never 0); over 135 USD with the
#      worst case it stops; the month is UTC; other months do not count
#   7  the day's questions per user (the daily limit)
# Run from project root:  Rscript tests/test_asesor_consumo.R
# =============================================================================
cat("=== test_asesor_consumo ===\n\n")
source("tests/helpers/asesor_base.R")
FULL <- .s3_key(ASESOR_CONSUMO_LLAVE, client_id = .HD_ADMIN_CID)
lee <- function() get0(FULL, envir = .mem, inherits = FALSE)
J <- function(r) jsonlite::fromJSON(r$cuerpo, simplifyVector = FALSE)
T0 <- as.POSIXct("2026-12-24 18:00", tz = "UTC")

cat("== 1. Costo ==\n")
r <- J(resp_texto("hola", usage = USO(entrada = 1e6, salida = 1e6)))
ok("1.1 opus-5-5: 4 entrada + 20 salida por millon", abs(asesor_costo_usd(r) - 24) < 1e-9)
r <- J(resp_texto("hola", usage = USO(entrada = 0, salida = 0, escritura = 1e6, h1 = 4e5, lectura = 1e6)))
ok("1.2 cache: 5m a 5, 1h a 8, lectura a 0.20", abs(asesor_costo_usd(r) - (0.6 * 5 + 0.4 * 8 + 0.2)) < 1e-9)
r <- J(resp_texto("hola", model = "claude-opus-4-8", usage = USO(entrada = 1e6, salida = 1e6)))
ok("1.3 respuesta de un modelo de respaldo: tarifa mas alta (5 + 25)", asesor_hubo_respaldo(r) && abs(asesor_costo_usd(r) - 30) < 1e-9)
r <- J(respuesta(list(list(type = "fallback", model = "claude-opus-5"), bloque_texto("x")), "end_turn",
                 usage = USO(entrada = 1e6, salida = 0)))
ok("1.4 bloque fallback con el mismo modelo: tambien tarifa alta", asesor_hubo_respaldo(r) && abs(asesor_costo_usd(r) - 5) < 1e-9)
r <- J(resp_texto("x", model = "claude-modelo-nuevo", usage = USO(entrada = 1e6, salida = 0)))
ok("1.5 modelo que no esta en la tabla: tarifa alta", abs(asesor_costo_usd(r) - 5) < 1e-9)
ok("1.6 uso sin campos: ceros", identical(unname(unlist(asesor_uso(list()))), rep(0, 5)))

cat("\n== 2. Peor caso ==\n")
p1 <- asesor_peor_caso(strrep("x", 3000)); p2 <- asesor_peor_caso(strrep("x", 30000))
ok("2.1 crece con el cuerpo, a la tarifa mas alta", abs(p1 - (1000 * 5 + 16000 * 25) / 1e6) < 1e-12 && p2 > p1)

cat("\n== 3. Sumar ==\n")
s3_memoria_reset()
u1 <- list(entrada = 1000, cache_escritura = 500, lectura = 0, salida = 200)
ok("3.1 primera llamada crea la fila", q(asesor_consumo_sumar("networks", "ana", "2026-12-24", u1, 0.01, pregunta = TRUE, ahora = T0)) &&
     nrow(lee()) == 1L && identical(FULL, "hd-admin/asesor/consumo.rds"))
q(asesor_consumo_sumar("networks", "ana", "2026-12-24", u1, 0.02, pregunta = FALSE, ahora = T0))
d <- lee()
ok("3.2 la segunda llamada de la misma pregunta suma en la misma fila", nrow(d) == 1L && d$preguntas == 1 && d$llamadas == 2 &&
     d$tokens_entrada == 2000 && d$tokens_cache_escritura == 1000 && d$tokens_salida == 400 && abs(d$usd - 0.03) < 1e-12)
q(asesor_consumo_sumar("networks", "beto", "2026-12-24", u1, 0.5, pregunta = TRUE, ahora = T0))
q(asesor_consumo_sumar("otro-cliente", "ana", "2026-12-25", u1, 1, pregunta = TRUE, ahora = T0))
ok("3.3 otro usuario, otro cliente, otro dia: filas aparte", nrow(lee()) == 3L)
ok("3.4 el mes es UTC", all(lee()$mes == "2026-12") &&
     identical(asesor_mes_utc(as.POSIXct("2026-12-31 19:30", tz = "America/Mexico_City")), "2027-01"))

cat("\n== 4. Otra sesion escribe en medio ==\n")
s3_memoria_reset()
q(asesor_consumo_sumar("networks", "ana", "2026-12-24", u1, 1, pregunta = TRUE, ahora = T0))
otro_hecho <- FALSE
.mem_antes_de_escribir <- function(object) if (identical(object, FULL) && !otro_hecho) {
  otro_hecho <<- TRUE
  d <- lee(); d$usd <- d$usd + 2; d$llamadas <- d$llamadas + 1L
  s3_memoria_escribir_otro(object, d)
}
ok("4.1 escribe", q(asesor_consumo_sumar("networks", "ana", "2026-12-24", u1, 4, ahora = T0)))
.mem_antes_de_escribir <- NULL
ok("4.2 las dos sumas quedan (1 + 2 del otro + 4)", otro_hecho && abs(lee()$usd - 7) < 1e-12 && lee()$llamadas == 3)

cat("\n== 5. Escritura fallida ==\n")
s3_memoria_reset()
.mem_falla_escritura <- FULL
err <- utils::capture.output(r5 <- q(asesor_consumo_sumar("networks", "ana", "2026-12-24", u1, 0.1234, ahora = T0)), type = "message")
ok("5.1 devuelve FALSE y no queda nada", identical(r5, FALSE) && is.null(lee()))
ok("5.2 una linea en stderr, solo cifras", any(grepl("[ASESOR_CONSUMO_NO_ESCRITO] cliente=networks mes=2026-12 usd=0.1234", err, fixed = TRUE)) &&
     !any(grepl("ana", err)))
.mem_falla_escritura <- character()

cat("\n== 6. El freno ==\n")
s3_memoria_reset()
f <- asesor_freno(0.4, ahora = T0)
ok("6.1 sin archivo: 0 gastado, se puede", isTRUE(f$ok) && identical(f$usd, 0))
q(asesor_consumo_sumar("networks", "ana", "2026-12-24", u1, 5, ahora = T0))
.mem_falla <- FULL
err <- utils::capture.output(f <- asesor_freno(0.4, ahora = T0), type = "message")
ok("6.2 lectura fallida: se apaga (nunca 0)", !f$ok && identical(f$motivo, "lectura") && is.na(f$usd) &&
     any(grepl("[ASESOR] consumo ilegible", err, fixed = TRUE)))
.mem_falla <- character(); .mem_falla_cabeza <- FULL
f <- q(asesor_freno(0.4, ahora = T0))
ok("6.2b falla el HEAD: o se apaga o lee lo gastado; nunca 0",
   (!f$ok && identical(f$motivo, "lectura")) || (isTRUE(f$ok) && abs(f$usd - 5) < 1e-9))
.mem_falla_cabeza <- character()
s3_memoria_reset()
q(asesor_consumo_sumar("networks", "ana", "2026-12-24", u1, 134.5, ahora = T0))
q(asesor_consumo_sumar("otro-cliente", "x", "2026-11-30", u1, 999, ahora = as.POSIXct("2026-11-30 12:00", tz = "UTC")))
ok("6.3 134.5 + 0.4 cabe en 135; otro mes no cuenta", isTRUE(asesor_freno(0.4, ahora = T0)$ok) &&
     abs(asesor_freno(0.4, ahora = T0)$usd - 134.5) < 1e-9)
f <- asesor_freno(0.6, ahora = T0)
ok("6.4 134.5 + 0.6 pasa de 135: no se llama", !f$ok && identical(f$motivo, "tope"))
ok("6.5 el tope es de toda la cuenta, de cualquier cliente", {
  q(asesor_consumo_sumar("otro-cliente", "z", "2026-12-24", u1, 0.3, ahora = T0)); !asesor_freno(0.4, ahora = T0)$ok
})
ok("6.6 el apagado es 90 % del tope", ASESOR_APAGADO_USD == 0.9 * ASESOR_TOPE_USD)

cat("\n== 7. Preguntas del dia ==\n")
s3_memoria_reset()
for (i in 1:3) q(asesor_consumo_sumar("networks", "ana", "2026-12-24", u1, 0.01, pregunta = TRUE, ahora = T0))
q(asesor_consumo_sumar("networks", "ana", "2026-12-24", u1, 0.01, pregunta = FALSE, ahora = T0))
q(asesor_consumo_sumar("networks", "ana", "2026-12-23", u1, 0.01, pregunta = TRUE, ahora = T0))
d <- lee()
ok("7.1 cuenta preguntas (no llamadas) de ese usuario, cliente y dia",
   asesor_preguntas_dia(d, "networks", "ana", "2026-12-24") == 3L && asesor_preguntas_dia(d, "networks", "beto", "2026-12-24") == 0L &&
     asesor_preguntas_dia(NULL, "networks", "ana", "2026-12-24") == 0L)

terminar_prueba("test_asesor_consumo")
