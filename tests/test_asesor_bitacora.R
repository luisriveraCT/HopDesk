# =============================================================================
# tests/test_asesor_bitacora.R -- the advisor's conversation log
# (R/asesor_bitacora.R and its hook in R/asesor_module.R; E2 paso 0 §2).
# In-memory S3, simulated API, fake key, synthetic data.
#   1  pure: the row of a question (what the person wrote and read, the
#      coded question, the API copy, tokens and cost); the month is the
#      conversation's first (UTC), never split
#   2  end to end: after the answer is on screen, the conversation's object
#      and the month's index are in the CLIENT's folder; the coded copy has
#      no real data; the index carries no text; a second question is row 2
#   3  a refused question: the conversation takes it back, the log keeps it
#      with what went out
#   4  the writes' event is class S with home hd-admin (nothing for the
#      client) and copies no text to the change log
#   5  a failed save: the answer is still there; a stderr line and a
#      class-S row in hd-admin; the next question saves again
# Run from project root:  Rscript tests/test_asesor_bitacora.R
# =============================================================================
cat("=== test_asesor_bitacora ===\n\n")
source("tests/helpers/asesor_base.R")
DEV <- "antiguedad-rds-dev"
Sys.setenv(S3_BUCKET = DEV)
LOG <- list()
assign("log_action", function(user, module, action, description, ..., metadata = NULL, client_id = NULL, viewer_home_client_id = NULL)
  LOG[[length(LOG) + 1L]] <<- list(user = user, action = action, metadata = metadata, client_id = client_id, casa = viewer_home_client_id),
  envir = globalenv())
EVENTOS <- list()
.w_orig <- .s3_write
assign(".s3_write", function(...) { a <- list(...); EVENTOS[[length(EVENTOS) + 1L]] <<- a$evento; .w_orig(...) }, envir = globalenv())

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
guardar_pendiente <- function() for (i in 1:20) { later::run_now(0.1); if (!later::loop_empty()) next; break }
objetos <- function(patron) grep(patron, ls(.mem, all.names = TRUE), value = TRUE)

cat("== 1. La fila (pura) ==\n")
conv <- asesor_conversacion_nueva(c("cartera_vencida"))
conv$pantalla <- list(list(rol = "usuario", texto = "Pregunta real", tabs = NULL))
asesor_abrir_pregunta(conv, "Pregunta C0001", as.Date("2026-12-31"))
conv$pregunta$t0 <- as.POSIXct("2026-12-31 23:59:00", tz = "UTC")
conv$pregunta$uso$entrada <- 1000; conv$pregunta$usd <- 0.0123; conv$pregunta$request_ids <- c("req_a", "req_b")
conv$mensajes[[length(conv$mensajes) + 1L]] <- list(role = "assistant", content = list(bloque_texto("C0001 debe 5.")))
api <- asesor_bitacora_api(conv)
conv$pantalla[[2]] <- list(rol = "asesor", texto = "Real debe 5.", tabs = NULL)
f <- asesor_bitacora_fila(conv, "ok", api, "ana", "networks", ahora = as.POSIXct("2027-01-01 00:00:30", tz = "UTC"))
ok("1.1 lo que escribio y leyo la persona, la pregunta codificada y la copia de la API",
   f$pregunta == "Pregunta real" && f$respuesta == "Real debe 5." && grepl("Pregunta C0001", f$pregunta_codificada) &&
   length(api) == 2L && grepl("C0001 debe 5.", f$api_json, fixed = TRUE))
ok("1.2 tokens, costo, request_ids y duracion", f$tokens_entrada == 1000 && f$usd == 0.0123 && f$request_ids == "req_a,req_b" &&
   f$duracion_s == 90 && f$n == 1L && f$usuario == "ana" && f$casa == "networks")
ok("1.3 el mes es el del inicio de la conversacion (UTC), aunque termine en el siguiente", identical(conv$bitacora_mes, "2026-12"))
f2 <- asesor_bitacora_fila(conv, "ok", api, "ana", "networks")
ok("1.4 la segunda pregunta: misma conversacion, n = 2", f2$conv_id == f$conv_id && f2$n == 2L && f2$id != f$id)
ok("1.5 por omision perfil cliente sin salto; el de Staff lleva su perfil y el cliente del salto",
   f$perfil == "cliente" && f$cliente_salto == "" && {
     g <- asesor_bitacora_fila(conv, "ok", api, "mouse", "hd-admin", perfil = "staff", cliente_salto = "networks")
     g$perfil == "staff" && g$cliente_salto == "networks" })
ok("1.6 sin pregunta en curso: copia vacia", { conv$pregunta <- NULL; !length(asesor_bitacora_api(conv)) })

cat("\n== 2. De punta a punta ==\n")
s3_memoria_reset(); api_reiniciar(); LOG <- list(); EVENTOS <- list()
correr_modulo({
  API$cola <- list(resp_tools(bloque_tool("m1", "cartera_vencida", list(contraparte = ""))),
                   resp_texto("C0001 debe **210,000 MXN** vencidos."))
  pregunta_txt <- paste("¿Cuánto me debe", CONTRAPARTES$nombre[5], "?")
  session$setInputs(enviar_txt = list(texto = pregunta_txt, n = 1))
  conv <- session$returned$conversacion()
  ok("2.1 la pregunta y la respuesta en pantalla", length(conv$pantalla) == 2L)
  guardar_pendiente()
  k <- objetos("^networks/asesor/conversaciones/[0-9]{4}-[0-9]{2}/[0-9a-f-]{36}\\.rds$")
  ki <- objetos("^networks/asesor/conversaciones/[0-9]{4}-[0-9]{2}/indice\\.rds$")
  ok("2.2 la conversacion y el indice, en la carpeta del cliente", length(k) == 1L && length(ki) == 1L)
  d <- get(k, envir = .mem); ix <- get(ki, envir = .mem)
  ok("2.3 una fila: lo que escribio y lo que leyo (nombres reales)",
     nrow(d) == 1L && d$pregunta == pregunta_txt && grepl(CONTRAPARTES$nombre[5], d$respuesta, fixed = TRUE) && d$resultado == "ok")
  ok("2.4 la copia codificada no trae ningun dato real; si trae la herramienta y su resultado",
     !length(datos_reales_en(c(d$api_json, d$pregunta_codificada))) &&
     grepl("tool_use", d$api_json, fixed = TRUE) && grepl("tool_result", d$api_json, fixed = TRUE) &&
     d$herramientas == "cartera_vencida" && d$llamadas == 2L && d$usd > 0 && nzchar(d$request_ids))
  ok("2.5 el indice no lleva texto de la conversacion",
     nrow(ix) == 1L && !any(c("pregunta", "respuesta", "api_json", "pregunta_codificada") %in% names(ix)) &&
     ix$id == d$id && ix$usuario == "ana" && ix$perfil == "cliente" && ix$cliente_salto == "")
  API$cola <- list(resp_texto("Sin pagos hoy."))
  session$setInputs(enviar_txt = list(texto = "¿Qué pago hoy?", n = 2))
  guardar_pendiente()
  d <- get(k, envir = .mem); ix <- get(ki, envir = .mem)
  ok("2.6 la segunda pregunta: misma conversacion, fila 2; indice con 2", nrow(d) == 2L && identical(sort(d$n), 1:2) && nrow(ix) == 2L)
})

cat("\n== 3. Una pregunta rechazada ==\n")
s3_memoria_reset(); api_reiniciar(); LOG <- list(); EVENTOS <- list()
correr_modulo({
  API$cola <- list(respuesta(list(bloque_texto("No.")), "refusal"))
  session$setInputs(enviar_txt = list(texto = "Algo que no", n = 1))
  conv <- session$returned$conversacion()
  guardar_pendiente()
  d <- get(objetos("/[0-9a-f-]{36}\\.rds$")[1], envir = .mem)
  ok("3.1 la conversacion la saca; la bitacora la guarda con lo que salio",
     !length(conv$mensajes) && nrow(d) == 1L && d$resultado == "rechazo" && grepl("Algo que no", d$pregunta_codificada, fixed = TRUE) &&
     nzchar(d$respuesta))
})

cat("\n== 4. Registro ==\n")
ev <- Filter(function(e) identical(e$accion, "asesor_bitacora_guardar") || identical(e$.parte_de, "asesor_bitacora_guardar"), EVENTOS)
ok("4.1 cada escritura lleva su evento con casa hd-admin", length(ev) == 2L &&
   all(vapply(ev, function(e) identical(e$home, .T87_CASA_STAFF), TRUE)))
ok("4.2 la accion es de clase S (nada al registro del cliente)", identical(ACCIONES_STAFF$asesor_bitacora_guardar$clase, "S"))
lg <- Filter(function(l) l$action %in% c("asesor_bitacora_guardar", "asesor_bitacora_guardar/parte"), LOG)
ok("4.3 sus filas del registro: casa hd-admin, sin diferencia ni texto de la conversacion",
   length(lg) == 2L && all(vapply(lg, function(l) identical(l$casa, .T87_CASA_STAFF) && is.null(l$metadata$diferencia) &&
     !grepl("Algo que no", paste(unlist(l$metadata), collapse = " "), fixed = TRUE), TRUE)))

cat("\n== 5. Si guardar falla ==\n")
s3_memoria_reset(); api_reiniciar(); LOG <- list()
err <- character()
correr_modulo({
  # the index is the second write: the conversation's object is saved, the index fails
  ki <- .s3_key(asesor_bitacora_indice_llave(asesor_bitacora_mes()), client_id = "networks")
  assign(".mem_falla_escritura", ki, envir = globalenv())
  API$cola <- list(resp_texto("Respuesta uno."))
  # the mock session's flush runs the later loop: on a slow run the save
  # fires inside setInputs, so the capture takes both
  err <<- utils::capture.output({ session$setInputs(enviar_txt = list(texto = "Uno", n = 1)); guardar_pendiente() }, type = "message")
  mes <- session$returned$conversacion()$bitacora_mes; id <- session$returned$conversacion()$bitacora_id
  conv <- session$returned$conversacion()
  ok("5.1 la respuesta sigue en pantalla", identical(conv$pantalla[[2]]$texto, "Respuesta uno."))
  fl <- Filter(function(l) identical(l$action, "asesor_bitacora_guardar_fallido"), LOG)
  ok("5.2 una linea en stderr y una fila de clase S en hd-admin",
     any(grepl("[ASESOR] bitacora no guardada", err, fixed = TRUE)) && length(fl) == 1L && identical(fl[[1]]$casa, .T87_CASA_STAFF) &&
     identical(fl[[1]]$client_id, "networks"))
  assign(".mem_falla_escritura", character(), envir = globalenv())
  API$cola <- list(resp_texto("Respuesta dos."))
  session$setInputs(enviar_txt = list(texto = "Dos", n = 2))
  guardar_pendiente()
  d <- get(.s3_key(asesor_bitacora_llave(mes, id), client_id = "networks"), envir = .mem)
  ok("5.3 la siguiente pregunta se guarda, con su linea en el indice",
     is.data.frame(d) && 2L %in% d$n && 2L %in% get(ki, envir = .mem)$n)
})

assign(".s3_write", .w_orig, envir = globalenv())
terminar_prueba("test_asesor_bitacora")
