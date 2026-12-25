# =============================================================================
# tests/test_asesor_contexto_asesor.R -- the advisor reads the client's notes
# (E2_asesor_contexto_bitacora_paso0.md §1.5; paso 1, part 1c).
# In-memory S3, simulated API, fake key, synthetic data.
#   1  the system prompt: ASESOR_SISTEMA alone and unchanged without notes;
#      the notes as a second block with its own cache point
#   2  loading, once per conversation: the coded block (no real name), the
#      ids included; a failed read is "fallo" (never "no notes"); none is
#      "sin_notas"; notes that do not fit are "omitidas"
#   3  end to end: the request carries the notes coded with the same codes
#      as the question; the log row names the notes; a change of notes
#      does not reach the open conversation, only the next one
#   4  a failed read: one line in the panel, the question is still answered
# Run from project root:  Rscript tests/test_asesor_contexto_asesor.R
# =============================================================================
cat("=== test_asesor_contexto_asesor ===\n\n")
source("tests/helpers/asesor_base.R")
DEV <- "antiguedad-rds-dev"
Sys.setenv(S3_BUCKET = DEV)
assign("log_action", function(...) invisible(NULL), envir = globalenv())

ANA  <- usuario_de("finance", user = "ana")
BETO <- usuario_de("admin", user = "beto")
VACIA <- .schema_asesor_contexto()
CAT <- list(contrapartes = CONTRAPARTES, empresas = data.frame(nombre = character(), iniciales = character(), rfc = character()))
LLAVE <- .s3_key(ASESOR_CONTEXTO_LLAVE, client_id = "networks")
aprobada <- function(df, ...) { d <- asesor_contexto_proponer(df, ANA, ...); asesor_contexto_aprobar(d, d$id[nrow(d)], BETO) }
NOTAS <- aprobada(VACIA, "general", "Pagamos a proveedores los martes.")
NOTAS <- aprobada(NOTAS, "contraparte", "Factura el diesel cada semana.", contraparte = CONTRAPARTES$nombre[1], frecuencia = "semanal")
guarda_notas <- function(df) .mem_escribir(LLAVE, df)

cat("== 1. El system ==\n")
conv <- asesor_conversacion_nueva(c("cartera_vencida"))
b1 <- asesor_sistema_bloques(conv)
ok("1.1 sin notas: un bloque, ASESOR_SISTEMA tal cual, con su punto de cache",
   length(b1) == 1L && identical(b1[[1]]$text, ASESOR_SISTEMA) && identical(b1[[1]]$cache_control$type, "ephemeral") &&
   identical(asesor_cuerpo(conv)$system, b1))
conv$notas_texto <- "Notas X"
b2 <- asesor_sistema_bloques(conv)
ok("1.2 con notas: el segundo bloque, con su propio punto de cache; el primero no cambia",
   length(b2) == 2L && identical(b2[[1]], b1[[1]]) && identical(b2[[2]]$text, "Notas X") &&
   identical(b2[[2]]$cache_control$type, "ephemeral") && identical(asesor_cuerpo(conv)$system, b2))
ok("1.3 texto vacio o NA: sin segundo bloque", {
  conv$notas_texto <- ""; a <- length(asesor_sistema_bloques(conv)); conv$notas_texto <- NA_character_
  a == 1L && length(asesor_sistema_bloques(conv)) == 1L })

cat("\n== 2. Cargar las notas ==\n")
s3_memoria_reset(); guarda_notas(NOTAS)
conv <- asesor_conversacion_nueva(c("cartera_vencida"))
e <- asesor_contexto_para_conversacion(conv, "networks", CAT)
ok("2.1 ok: el bloque lleva el encabezado y las dos notas, la contraparte con su codigo y sin su nombre",
   identical(e, "ok") && grepl(ASESOR_CONTEXTO_ENCABEZADO, conv$notas_texto, fixed = TRUE) &&
   grepl("martes", conv$notas_texto) && grepl("C0001 (frecuencia: semanal)", conv$notas_texto, fixed = TRUE) &&
   !grepl(CONTRAPARTES$nombre[1], conv$notas_texto, fixed = TRUE) && !length(datos_reales_en(conv$notas_texto)))
ok("2.2 los ids incluidos y la tabla de la conversacion con el codigo",
   setequal(conv$notas_incluidas, NOTAS$id[NOTAS$estado == "aprobada"]) && conv$notas_omitidas == 0L &&
   identical(asesor_codigo(conv$tabla, "C", CONTRAPARTES$nombre[1]), "C0001"))
assign(".mem_falla", LLAVE, envir = globalenv())
ok("2.3 una sola vez por conversacion: la segunda llamada no vuelve a leer",
   identical(asesor_contexto_para_conversacion(conv, "networks", CAT), "ok") && grepl("martes", conv$notas_texto))
conv2 <- asesor_conversacion_nueva(c("cartera_vencida"))
err <- utils::capture.output(e2 <- asesor_contexto_para_conversacion(conv2, "networks", CAT), type = "message")
ok("2.4 lectura fallida: «fallo», sin bloque, una linea en stderr (nunca «no hay notas»)",
   identical(e2, "fallo") && is.null(conv2$notas_texto) && !length(conv2$notas_incluidas) &&
   any(grepl("[ASESOR] notas de contexto no leidas: cliente=networks", err, fixed = TRUE)))
assign(".mem_falla", character(), envir = globalenv())
s3_memoria_reset()
conv3 <- asesor_conversacion_nueva(c("cartera_vencida"))
ok("2.5 sin tabla todavia: «sin_notas», sin bloque", identical(asesor_contexto_para_conversacion(conv3, "networks", CAT), "sin_notas") &&
   is.null(conv3$notas_texto) && length(asesor_sistema_bloques(conv3)) == 1L)
muchas <- VACIA
for (i in 1:26) muchas <- aprobada(muchas, "contraparte", paste(rep(sprintf("Nota %d de operacion semanal.", i), 16), collapse = " "),
                                   contraparte = sprintf("Proveedor Inventado %02d", i))
guarda_notas(muchas)
conv4 <- asesor_conversacion_nueva(c("cartera_vencida"))
ok("2.6 las que no caben: «omitidas», con su cuenta, y el bloque con las que si",
   identical(asesor_contexto_para_conversacion(conv4, "networks", CAT), "omitidas") && conv4$notas_omitidas > 0L &&
   length(conv4$notas_incluidas) + conv4$notas_omitidas == 26L && nchar(conv4$notas_texto) <= ASESOR_CONTEXTO_TOPE)

cat("\n== 3. De punta a punta ==\n")
uf <- usuario_de("finance")
r_ <- function(x) shiny::reactive(x)
shared_de <- function(u = uf, cid = "networks") list(
  usuario = r_(u), effective_client_id = r_(cid), home_client_id = r_(cid), tier_efectivo = r_(u$tier),
  moneda_base_cliente = r_(list(moneda = "MXN")), company_map = r_(CMAP), empresas_db = r_(EMPRESAS),
  df_combined_AR = r_(DF_AR), df_combined_AP = r_(DF_AP), pagar_hoy_db = r_(AGENDA),
  pasivos_provisions_db = r_(PROVISIONES), pasivos_liabilities_db = r_(PASIVOS),
  ctas_cuentas = r_(NULL), bancos_movimientos = r_(NULL),
  ic_mode = list(AR = r_("exclude"), AP = r_("exclude")), interco_v2 = r_(NULL))
correr_modulo <- function(expr, shared = shared_de()) {
  args <- list(shared = shared, ir_a = function(tab) NULL, tz = shiny::reactive("America/Mexico_City"))
  eval(bquote(later::with_temp_loop(shiny::testServer(asesorServer, args = args, { session$flushReact(); .(substitute(expr)) }))))
}
espera <- function() for (i in 1:20) { later::run_now(0.1); if (later::loop_empty()) break }
system_de <- function(j) jsonlite::fromJSON(j, simplifyVector = FALSE)$system
s3_memoria_reset(); api_reiniciar(); guarda_notas(NOTAS)
correr_modulo({
  API$cola <- list(resp_texto("C0001 debe 5."))
  session$setInputs(enviar_txt = list(texto = paste("¿Cuánto le debo a", CONTRAPARTES$nombre[1], "?"), n = 1))
  espera()
  s1 <- system_de(API$cuerpos[1])
  ok("3.1 la peticion lleva las notas en el segundo bloque del system, sin datos reales",
     length(s1) == 2L && identical(s1[[1]]$text, ASESOR_SISTEMA) && grepl("martes", s1[[2]]$text) &&
     !length(datos_reales_en(API$cuerpos[1])))
  ok("3.2 la nota y la pregunta comparten el codigo de la contraparte",
     grepl("C0001 (frecuencia", s1[[2]]$text, fixed = TRUE) && grepl("le debo a C0001", API$cuerpos[1], fixed = TRUE))
  conv <- session$returned$conversacion()
  ok("3.3 sin aviso en el panel cuando todo cargo", !any(vapply(conv$pantalla, function(p) identical(p$rol, "aviso"), TRUE)))
  d <- get(grep("/asesor/conversaciones/.*[0-9a-f]{8}-[0-9a-f-]+\\.rds$", ls(.mem), value = TRUE)[1], envir = .mem)
  ok("3.4 la bitacora nombra las notas que llevo la pregunta",
     setequal(strsplit(d$notas[1], ",")[[1]], NOTAS$id[NOTAS$estado == "aprobada"]))
  # a change of notes mid-conversation: the open one keeps its block
  guarda_notas(aprobada(NOTAS, "contraparte", "Nota nueva del jueves.", contraparte = CONTRAPARTES$nombre[2]))
  API$cola <- list(resp_texto("Listo."))
  session$setInputs(enviar_txt = list(texto = "¿Y hoy?", n = 2))
  espera()
  ok("3.5 una nota nueva no cambia la conversacion abierta (mismo system, byte a byte)",
     identical(system_de(API$cuerpos[2]), s1))
  session$setInputs(nueva = 1)
  API$cola <- list(resp_texto("Listo."))
  session$setInputs(enviar_txt = list(texto = "¿Y mañana?", n = 3))
  espera()
  ok("3.6 la conversacion siguiente si la lleva", grepl("jueves", system_de(API$cuerpos[length(API$cuerpos)])[[2]]$text))
})
s3_memoria_reset(); api_reiniciar(); guarda_notas(NOTAS)
correr_modulo({
  # the question names no counterparty: C0001 exists only because of the note
  API$cola <- list(resp_texto("C0001 factura cada semana."))
  session$setInputs(enviar_txt = list(texto = "¿Qué pago hoy?", n = 1))
  espera()
  conv <- session$returned$conversacion()
  ok("3.7 un codigo que solo viene de una nota se ve en pantalla con su nombre real",
     grepl(CONTRAPARTES$nombre[1], conv$pantalla[[length(conv$pantalla)]]$texto, fixed = TRUE) &&
     !grepl("C0001", conv$pantalla[[length(conv$pantalla)]]$texto, fixed = TRUE))
})

cat("\n== 4. Lectura fallida en el panel ==\n")
s3_memoria_reset(); api_reiniciar(); guarda_notas(NOTAS)
assign(".mem_falla", LLAVE, envir = globalenv())
correr_modulo({
  API$cola <- list(resp_texto("Sin pagos hoy."))
  session$setInputs(enviar_txt = list(texto = "¿Qué pago hoy?", n = 1))
  espera()
  conv <- session$returned$conversacion()
  av <- Filter(function(p) identical(p$rol, "aviso"), conv$pantalla)
  ok("4.1 una linea en el panel, y la pregunta se contesta sin notas",
     length(av) == 1L && identical(av[[1]]$texto, tr("comun.asesor.notas.fallo")) &&
     identical(conv$pantalla[[length(conv$pantalla)]]$texto, "Sin pagos hoy.") &&
     length(system_de(API$cuerpos[1])) == 1L)
})
assign(".mem_falla", character(), envir = globalenv())
s3_memoria_reset(); api_reiniciar(); guarda_notas(muchas)
correr_modulo({
  API$cola <- list(resp_texto("Listo."))
  session$setInputs(enviar_txt = list(texto = "¿Qué pago hoy?", n = 1))
  espera()
  conv <- session$returned$conversacion()
  av <- Filter(function(p) identical(p$rol, "aviso"), conv$pantalla)
  ok("4.2 notas que no cupieron: el panel dice cuantas, y el resto si va",
     length(av) == 1L && identical(av[[1]]$texto, tr("comun.asesor.notas.omitidas", n = conv$notas_omitidas)) &&
     conv$notas_omitidas > 0L && grepl(as.character(conv$notas_omitidas), av[[1]]$texto, fixed = TRUE) &&
     length(system_de(API$cuerpos[1])) == 2L)
})

terminar_prueba("test_asesor_contexto_asesor")
