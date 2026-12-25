# =============================================================================
# tests/test_asesor_staff_perfil.R -- the two advisors' profiles
# (asesor_perfil() in R/asesor_consumo.R, reportes/VEL_asesor_staff_paso0.md §2)
#   1  the client profile is exactly the constants of before; the staff one
#      has its own key variable, cap (50), brake (45) and spending table
#   2  the brake reads the profile's table: the staff advisor stops at 45
#      USD while the client one goes on, and the other way round; a failed
#      read of its own table turns only that one off
#   3  the spending is added to the profile's table only
#   4  the child sends the profile's key: the client's, the staff's, and no
#      key at all for any other name (fake values only)
# Run from project root:  Rscript tests/test_asesor_staff_perfil.R
# =============================================================================
cat("=== test_asesor_staff_perfil ===\n\n")
source("tests/helpers/asesor_base.R")
AHORA <- as.POSIXct("2026-12-23 18:00:00", tz = "UTC")
HD <- function(k) paste0("hd-admin/", k)
CLI <- asesor_perfil("cliente"); STF <- asesor_perfil("staff")
fila_consumo <- function(cid, usd) data.frame(mes = "2026-12", dia = "2026-12-20", client_id = cid, user = "u", preguntas = 1L,
  llamadas = 1L, tokens_entrada = 0, tokens_cache_escritura = 0, tokens_cache_lectura = 0, tokens_salida = 0, usd = usd,
  actualizado = "", stringsAsFactors = FALSE)

cat("== 1. Perfiles ==\n")
ok("1.1 cliente: la llave, el tope, el freno y la tabla de siempre",
   identical(CLI$var_llave, "ANTHROPIC_API_KEY") && identical(CLI$tope_usd, ASESOR_TOPE_USD) &&
     identical(CLI$apagado_usd, ASESOR_APAGADO_USD) && identical(CLI$consumo, ASESOR_CONSUMO_LLAVE))
ok("1.2 staff: su propia llave, 50 de tope, 45 de freno y su tabla",
   identical(STF$var_llave, "ANTHROPIC_API_KEY_STAFF") && STF$tope_usd == 50 && STF$apagado_usd == 45 &&
     identical(STF$consumo, "asesor_staff/consumo.rds"))
ok("1.3 el freno es el 90 % del tope en los dos", isTRUE(all.equal(STF$apagado_usd / STF$tope_usd, 0.9)) &&
     isTRUE(all.equal(CLI$apagado_usd / CLI$tope_usd, 0.9)))
ok("1.4 un perfil desconocido se detiene", inherits(tryCatch(asesor_perfil("otro"), error = function(e) e), "error"))
ok("1.5 sin argumento: el del cliente", identical(asesor_perfil(), CLI))

cat("\n== 2. Freno por perfil ==\n")
s3_memoria_reset()
assign(HD(STF$consumo), fila_consumo("hd-admin", 44.9), envir = .mem)
assign(HD(CLI$consumo), fila_consumo("norteficticio", 10), envir = .mem)
fs <- asesor_freno(0.2, AHORA, perfil = STF); fc <- asesor_freno(0.2, AHORA)
ok("2.1 staff en 44.9 + 0.2 pasa de 45: no llama (tope)", !fs$ok && identical(fs$motivo, "tope") && isTRUE(all.equal(fs$usd, 44.9)))
ok("2.2 el del cliente, con su tabla en 10, sigue", isTRUE(fc$ok) && isTRUE(all.equal(fc$usd, 10)))
assign(HD(CLI$consumo), fila_consumo("norteficticio", 134.9), envir = .mem)
assign(HD(STF$consumo), fila_consumo("hd-admin", 1), envir = .mem)
ok("2.3 al reves: el cliente se frena y el de staff sigue",
   !asesor_freno(0.2, AHORA)$ok && isTRUE(asesor_freno(0.2, AHORA, perfil = STF)$ok))
assign(HD(CLI$consumo), fila_consumo("norteficticio", 10), envir = .mem)
assign(".mem_falla", c(.mem_falla, HD(STF$consumo)), envir = globalenv())
fl <- q(asesor_freno(0.2, AHORA, perfil = STF))
ok("2.4 su tabla ilegible apaga solo al de staff", !fl$ok && identical(fl$motivo, "lectura") && isTRUE(asesor_freno(0.2, AHORA)$ok))
assign(".mem_falla", setdiff(.mem_falla, HD(STF$consumo)), envir = globalenv())
s3_memoria_reset()
ok("2.5 sin tabla de staff todavia: 0 USD, llama", { f <- asesor_freno(0.5, AHORA, perfil = STF); isTRUE(f$ok) && f$usd == 0 })

cat("\n== 3. Suma por perfil ==\n")
s3_memoria_reset()
uso <- list(entrada = 100, cache_escritura = 0, lectura = 0, salida = 50)
ok("3.1 la suma de staff se escribe", isTRUE(q(asesor_consumo_sumar("hd-admin", "mouse", "2026-12-23", uso, 0.07, pregunta = TRUE,
                                                                     ahora = AHORA, perfil = STF))))
st <- get(HD(STF$consumo), envir = .mem)
ok("3.2 en la tabla de staff, con su pregunta y su costo", nrow(st) == 1L && st$preguntas == 1L && isTRUE(all.equal(st$usd, 0.07)))
ok("3.3 la tabla del cliente no se toco", !exists(HD(CLI$consumo), envir = .mem, inherits = FALSE))
q(asesor_consumo_sumar("norteficticio", "ana", "2026-12-23", uso, 0.03, ahora = AHORA))
ok("3.4 la del cliente va a la suya y la de staff sigue igual",
   exists(HD(CLI$consumo), envir = .mem, inherits = FALSE) && isTRUE(all.equal(get(HD(STF$consumo), envir = .mem)$usd, 0.07)))

cat("\n== 4. La llave que manda el hijo ==\n")
Sys.setenv(ANTHROPIC_API_KEY_STAFF = "sk-ant-STAFF-PRUEBA-NO-REAL")
llave_de <- function(v) {
  rq <- .asesor_hijo('{"model":"x"}', ASESOR_URL, ASESOR_VERSION_API, ASESOR_BETA, 5, solo_peticion = TRUE, var_llave = v)
  httr2:::headers_flatten(rq$headers, redact = FALSE)[["x-api-key"]]
}
ok("4.1 por omision, la del cliente", identical(llave_de("ANTHROPIC_API_KEY"), ASESOR_LLAVE_FALSA) &&
     identical(httr2:::headers_flatten(.asesor_hijo("{}", ASESOR_URL, ASESOR_VERSION_API, ASESOR_BETA, 5, solo_peticion = TRUE)$headers,
                                       redact = FALSE)[["x-api-key"]], ASESOR_LLAVE_FALSA))
ok("4.2 con el perfil de staff, la de staff", identical(llave_de(STF$var_llave), "sk-ant-STAFF-PRUEBA-NO-REAL"))
ok("4.3 cualquier otro nombre no manda llave", identical(llave_de("PATH"), "") && identical(llave_de("AWS_SECRET_ACCESS_KEY"), ""))
Sys.unsetenv("ANTHROPIC_API_KEY_STAFF")
ok("4.4 sin la llave de staff no se usa la del cliente en su lugar", identical(llave_de(STF$var_llave), ""))
imp <- utils::capture.output(print(.asesor_hijo("{}", ASESOR_URL, ASESOR_VERSION_API, ASESOR_BETA, 5, solo_peticion = TRUE, var_llave = STF$var_llave)))
ok("4.5 imprimir la peticion de staff no muestra la llave", !any(grepl("STAFF-PRUEBA", imp, fixed = TRUE)))
pedir_real <- local({
  for (e in parse("R/asesor_api.R", encoding = "UTF-8"))
    if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name(".asesor_pedir"))) return(paste(deparse(e[[3]]), collapse = "\n"))
  "" })
ok("4.6 .asesor_pedir le pasa al hijo el nombre de la variable, nunca su valor",
   grepl("var_llave = var_llave", pedir_real, fixed = TRUE) && !grepl("Sys.getenv", pedir_real, fixed = TRUE))

terminar_prueba("test_asesor_staff_perfil")
