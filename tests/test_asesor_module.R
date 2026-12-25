# =============================================================================
# tests/test_asesor_module.R -- the advisor's panel and its lock
# (R/asesor_module.R, ASESOR_IA_paso1 §6, §7.1). In-memory S3, simulated
# API, fake key, synthetic data; log_action() is captured, not written.
#   1  the pilot lock: dev or prod bucket, pilot client, key present, can_use_asesor
#      and at least one tool -- each one missing turns it off
#   2  off (a bucket outside the pilot): no button, no panel, and a forged «enviar» never
#      reaches .asesor_pedir
#   3  a question end to end: coded out, translated back, «Ver en» links of
#      the tools used, the consumption row written, one log line with
#      figures and never the question's text
#   4  refusal: a notice, the API copy taken back
#   5  the month's cap, the daily limit, a failed consumption read and
#      write, the conversation's maximum: no call (or no tool) and the
#      right state
#   6  Cancelar while waiting kills the child; «ir» only to a tool's tab
#   7  the starting questions send their text
#   8  the panel's screen (Luis, 2026-12-25): a plain protection line and
#      never the coded question; the counterparty picker carries its
#      choices and a label; «Nueva conversación» is a button; the shared
#      side panel (Ocultar, Cerrar) opened from the menu; the small Enviar that sends through
#      hdAsesor.enviar() with the "thinking" template ready; an empty send
#      calls nothing and redraws the footer
#   9  the client's log (Luis, 2026-12-25 PM): each question's row only in
#      hd-admin (class S); the client sees asesor_sesion_inicio at the
#      session's first question and asesor_sesion_fin when it ends (class C)
# Run from project root:  Rscript tests/test_asesor_module.R
# =============================================================================
cat("=== test_asesor_module ===\n\n")
source("tests/helpers/asesor_base.R")
DEV <- "antiguedad-rds-dev"
Sys.setenv(S3_BUCKET = DEV)   # the in-memory S3 answers; nothing reaches a bucket
FULL <- .s3_key(ASESOR_CONSUMO_LLAVE, client_id = .HD_ADMIN_CID)
lee <- function() get0(FULL, envir = .mem, inherits = FALSE)
LOG <- list()
log_action_real <- log_action
log_action <- function(user, module, action, description, ..., metadata = NULL, client_id = NULL, viewer_home_client_id = NULL)
  LOG[[length(LOG) + 1L]] <<- list(user = user, module = module, action = action, description = description,
                                   metadata = metadata, client_id = client_id, casa = viewer_home_client_id)
assign("log_action", log_action, envir = globalenv())
# The question's own row (its log; the conversation's bitacora save adds
# rows of its own after it).
ultima_pregunta <- function() { p <- Filter(function(l) identical(l$action, "asesor_pregunta"), LOG); if (length(p)) p[[length(p)]] else list() }

cat("== 1. Candado del piloto ==\n")
# can_use_asesor comes with finance, admin and dev (Luis, 2026-12-25 PM).
uf <- usuario_de("finance")
A <- function(u = uf, cid = "networks", bucket = DEV, llave = TRUE) asesor_activo(u, cid, bucket = bucket, con_llave = llave)
ok("1.1 las cuatro condiciones: activo", isTRUE(A()))
ok("1.2 bucket de prod (Luis, 12-25 tarde): encendido solo para networks; otro bucket o ninguno, apagado",
   isTRUE(A(bucket = "antiguedad-rds")) && !A(cid = "otro-cliente", bucket = "antiguedad-rds") &&
     setequal(ASESOR_PILOTO$buckets, c("antiguedad-rds-dev", "antiguedad-rds")) && identical(ASESOR_PILOTO$clientes, "networks") &&
     !A(bucket = "otro-bucket") && !A(bucket = NA_character_) && !A(bucket = "") && !A(bucket = NULL) &&
     !A(bucket = c("antiguedad-rds", "antiguedad-rds-dev")))
ok("1.3 otro cliente: apagado", !A(cid = "otro-cliente") && !A(cid = NULL) && !A(cid = c("networks", "x")))
ok("1.4 sin llave: apagado", !A(llave = FALSE))
ok("1.5 sin permiso: apagado (analysis, finance con su permiso apagado, sin usuario)",
   !A(u = usuario_de("analysis")) && !A(u = usuario_de("finance", quita = "can_use_asesor")) && !A(u = NULL))
ok("1.6 permiso suelto en un nivel con pestana de herramienta: activo", isTRUE(A(u = usuario_de("compras", extra = "can_use_asesor"))))
ok("1.7 por omision lee la llave solo con nzchar y el bucket con .s3_bucket()",
   isTRUE(asesor_activo(uf, "networks")) &&
     { Sys.setenv(ANTHROPIC_API_KEY = ""); r <- asesor_activo(uf, "networks"); Sys.setenv(ANTHROPIC_API_KEY = ASESOR_LLAVE_FALSA); !r })

# ── A session's `shared` ────────────────────────────────────────────────────
r_ <- function(x) shiny::reactive(x)
shared_de <- function(u = uf, cid = "networks") list(
  usuario = r_(u), effective_client_id = r_(cid), home_client_id = r_(cid), tier_efectivo = r_(u$tier),
  moneda_base_cliente = r_(list(moneda = "MXN")), company_map = r_(CMAP), empresas_db = r_(EMPRESAS),
  df_combined_AR = r_(DF_AR), df_combined_AP = r_(DF_AP), pagar_hoy_db = r_(AGENDA),
  pasivos_provisions_db = r_(PROVISIONES), pasivos_liabilities_db = r_(PASIVOS),
  ctas_cuentas = r_(NULL), bancos_movimientos = r_(NULL),
  ic_mode = list(AR = r_("exclude"), AP = r_("exclude")), interco_v2 = r_(NULL))
IRA <- character()
correr_modulo <- function(expr, shared = shared_de()) {
  IRA <<- character()
  args <- list(shared = shared, ir_a = function(tab) IRA <<- c(IRA, tab), tz = shiny::reactive("America/Mexico_City"))
  # A temporary later loop: loading R/global.R leaves a callback pending in the
  # global loop, and reading an output (MockShinySession$getOutput) waits on it.
  # The first flush is the session's start: observers with ignoreInit settle
  # before the first click, as in the app.
  eval(bquote(later::with_temp_loop(shiny::testServer(asesorServer, args = args, { session$flushReact(); .(substitute(expr)) }))))
}
html <- function(x) paste(unlist(x), collapse = "")
# onclick attributes come with their quotes escaped
sin_escape <- function(x) gsub("&#39;", "'", gsub("&quot;", "\"", html(x), fixed = TRUE), fixed = TRUE)

cat("\n== 2. Apagado ==\n")
s3_memoria_reset(); api_reiniciar(); LOG <- list()
Sys.setenv(S3_BUCKET = "otro-bucket")
correr_modulo({
  ok("2.1 un bucket fuera del piloto: sin boton ni panel", is.null(output$boton$html) || !nzchar(html(output$boton$html)))
  ok("2.2 sin panel", is.null(output$panel$html) || !nzchar(html(output$panel$html)))
  session$setInputs(enviar_txt = list(texto = "¿Cuánto tengo en bancos?", n = 1))
  ok("2.3 un «enviar» forjado no llama a la API", API$llamadas == 0L)
})
Sys.setenv(S3_BUCKET = DEV)
correr_modulo({
  ok("2.4 sin permiso tampoco hay boton", is.null(output$boton$html) || !nzchar(html(output$boton$html)))
  session$setInputs(enviar_txt = list(texto = "x", n = 1))
  ok("2.5 ni llamada; queda en el log como sin_permiso", API$llamadas == 0L &&
       identical(ultima_pregunta()$metadata$resultado, "sin_permiso"))
}, shared = shared_de(u = usuario_de("analysis")))

cat("\n== 3. Una pregunta de punta a punta ==\n")
s3_memoria_reset(); api_reiniciar(); LOG <- list()
correr_modulo({
  ok("3.1 boton y panel dibujados", grepl(tr("comun.asesor.boton"), html(output$boton$html), fixed = TRUE) &&
       grepl("hd-asesor-msjs", html(output$panel$html), fixed = TRUE))
  API$cola <- list(resp_tools(bloque_tool("m1", "cartera_vencida", list(contraparte = ""))),
                   resp_texto("C0001 debe **210,000 MXN** vencidos."))
  pregunta_txt <- paste("¿Cuánto me debe", CONTRAPARTES$nombre[5], "?")
  session$setInputs(enviar_txt = list(texto = pregunta_txt, n = 1))
  conv <- session$returned$conversacion()
  ok("3.2 dos llamadas, ningun dato real en los cuerpos", API$llamadas == 2L && !length(datos_reales_en(API$cuerpos)),
     paste(datos_reales_en(API$cuerpos), collapse = ","))
  pant <- conv$pantalla
  ok("3.3 en pantalla: la pregunta tal cual y la respuesta traducida",
     length(pant) == 2L && identical(pant[[1]]$texto, pregunta_txt) && identical(pant[[2]]$rol, "asesor") &&
       grepl(CONTRAPARTES$nombre[5], pant[[2]]$texto, fixed = TRUE) && !grepl("C0001", pant[[2]]$texto))
  ok("3.4 «Ver en» de la herramienta usada", identical(pant[[2]]$tabs, "VEN") &&
       grepl(tr("comun.asesor.ver_en", pantalla = tr("comun.app.pestana.vencidos")), html(output$mensajes$html), fixed = TRUE))
  d <- lee()
  ok("3.5 consumo: una fila con 1 pregunta y 2 llamadas", is.data.frame(d) && nrow(d) == 1L && d$preguntas == 1 && d$llamadas == 2 &&
       identical(d$client_id, "networks") && identical(d$user, "ana") && d$usd > 0)
  lg <- Filter(function(l) identical(l$action, "asesor_pregunta"), LOG)
  m <- lg[[1]]$metadata
  ok("3.6 una linea de log con cifras: herramientas, rondas, llamadas, tokens, usd, resultado, modelo, request_id",
     length(lg) == 1L && identical(lg[[1]]$module, "asesor") && identical(m$resultado, "ok") && identical(m$herramientas, "cartera_vencida") &&
       m$rondas == 1L && m$llamadas == 2L && m$usd > 0 && identical(m$modelo_servido, ASESOR_MODELO) && identical(m$respaldo, FALSE) &&
       grepl("req_prueba", m$request_id) && identical(lg[[1]]$client_id, "networks"))
  ok("3.7 el log nunca lleva la pregunta ni datos reales", !length(datos_reales_en(asesor_json(lg))) &&
       !grepl("debe", asesor_json(lg), fixed = TRUE))
  ok("3.8 el estado vuelve a listo con el boton Enviar", identical(session$returned$estado(), "listo") &&
       grepl(tr("comun.asesor.enviar"), html(output$pie_estado$html), fixed = TRUE))
})

cat("\n== 4. Rechazo ==\n")
s3_memoria_reset(); api_reiniciar(); LOG <- list()
correr_modulo({
  API$cola <- list(resp_texto("Hola"), respuesta(list(bloque_texto("no")), "refusal"))
  session$setInputs(enviar_txt = list(texto = "primera", n = 1))
  conv <- session$returned$conversacion(); antes <- asesor_json(conv$mensajes)
  session$setInputs(enviar_txt = list(texto = "segunda", n = 2))
  ok("4.1 aviso de rechazo y la copia de la API sin la pregunta", identical(asesor_json(conv$mensajes), antes) &&
       identical(conv$pantalla[[length(conv$pantalla)]]$texto, tr("comun.asesor.estado.rechazo")) && conv$preguntas == 1L)
  ok("4.2 log con resultado rechazo y el consumo contado", identical(ultima_pregunta()$metadata$resultado, "rechazo") && lee()$llamadas == 2)
})

cat("\n== 5. Frenos y limites ==\n")
mes <- asesor_mes_utc(); dia <- format(hoy_en("America/Mexico_City"))
semilla <- function(usd = 0, preguntas = 0L, user = "ana") {
  s3_memoria_reset()
  q(asesor_consumo_sumar("networks", user, dia, list(entrada = 0, cache_escritura = 0, lectura = 0, salida = 0), usd))
  if (preguntas) { d <- lee(); d$preguntas <- preguntas; s3_memoria_escribir_otro(FULL, d) }
}
semilla(usd = 134.9); api_reiniciar(); LOG <- list()
correr_modulo({
  session$setInputs(enviar_txt = list(texto = "¿Cuánto tengo en bancos?", n = 1))
  ok("5.1 tope del mes: no llama, estado tope y su aviso", API$llamadas == 0L && identical(session$returned$estado(), "tope") &&
       grepl(substr(tr("comun.asesor.estado.tope"), 1, 30), html(output$pie_estado$html), fixed = TRUE))
  ok("5.2 el cliente no ve cifras del gasto", !grepl("USD", html(output$pie_estado$html), fixed = TRUE))
  ok("5.3 log con resultado tope", identical(ultima_pregunta()$metadata$resultado, "tope"))
})
correr_modulo({
  session$setInputs(enviar_txt = list(texto = "x", n = 1))
  ok("5.4 el staff ve el gasto y el tope", grepl("134.90 USD", html(output$pie_estado$html), fixed = TRUE))
}, shared = shared_de(u = usuario_de("finance", is_staff = TRUE)))
semilla(preguntas = ASESOR_MAX_PREGUNTAS_DIA); api_reiniciar()
correr_modulo({
  session$setInputs(enviar_txt = list(texto = "x", n = 1))
  ok("5.5 limite diario: no llama, estado limite_diario", API$llamadas == 0L && identical(session$returned$estado(), "limite_diario"))
  session$setInputs(nueva = 1)
  ok("5.6 una conversacion nueva no quita el limite", identical(session$returned$estado(), "limite_diario"))
})
semilla(preguntas = ASESOR_MAX_PREGUNTAS_DIA, user = "beto"); api_reiniciar(list(resp_texto("ok")))
correr_modulo({
  session$setInputs(enviar_txt = list(texto = "x", n = 1))
  ok("5.7 el limite es por usuario: otro usuario si pregunta", API$llamadas == 1L && identical(session$returned$estado(), "listo"))
})
s3_memoria_reset(); q(asesor_consumo_sumar("networks", "ana", dia, list(entrada = 0, cache_escritura = 0, lectura = 0, salida = 0), 1))
.mem_falla <- FULL; api_reiniciar()
correr_modulo({
  q(session$setInputs(enviar_txt = list(texto = "x", n = 1)))
  ok("5.8 consumo ilegible: no llama, no disponible", API$llamadas == 0L && identical(session$returned$estado(), "no_disponible"))
})
.mem_falla <- character()
s3_memoria_reset(); .mem_falla_escritura <- FULL
api_reiniciar(list(resp_tools(bloque_tool("w1", "saldos_bancos"))))
corridas <- 0L; orig <- ASESOR_FUNCIONES$saldos_bancos
ASESOR_FUNCIONES$saldos_bancos <- function(...) { corridas <<- corridas + 1L; orig(...) }
correr_modulo({
  q(session$setInputs(enviar_txt = list(texto = "x", n = 1)))
  ok("5.9 consumo que no se escribe: se apaga y ninguna herramienta corre",
     identical(session$returned$estado(), "no_disponible") && corridas == 0L && API$llamadas == 1L)
})
ASESOR_FUNCIONES$saldos_bancos <- orig; .mem_falla_escritura <- character()
s3_memoria_reset(); api_reiniciar()
correr_modulo({
  session$returned$conversacion  # opens the panel's conversation
  output$panel
  conv <- session$returned$conversacion(); conv$preguntas <- ASESOR_MAX_PREGUNTAS_CONV
  session$setInputs(enviar_txt = list(texto = "x", n = 1))
  ok("5.10 maximo de la conversacion: no llama", API$llamadas == 0L && identical(session$returned$estado(), "listo"))
})

cat("\n== 6. Cancelar e ir ==\n")
s3_memoria_reset(); api_reiniciar(); LOG <- list()
muerto <- FALSE
pedir_vivo <- function(cuerpo_json) { API$llamadas <- API$llamadas + 1L
  list(job = list(is_alive = function() TRUE, kill = function() muerto <<- TRUE), t0 = Sys.time()) }
pedir_orig <- get(".asesor_pedir", envir = globalenv()); assign(".asesor_pedir", pedir_vivo, envir = globalenv())
correr_modulo({
  session$setInputs(enviar_txt = list(texto = "x", n = 1))
  ok("6.1 esperando: «Pensando…» y Cancelar", identical(session$returned$estado(), "esperando") &&
       grepl(tr("comun.asesor.cancelar"), html(output$pie_estado$html), fixed = TRUE))
  session$setInputs(cancelar = 1)
  conv <- session$returned$conversacion()
  ok("6.2 Cancelar mata el hijo, avisa y vuelve a listo", muerto && identical(session$returned$estado(), "listo") &&
       identical(conv$pantalla[[length(conv$pantalla)]]$texto, tr("comun.asesor.estado.cancelada")) && !length(conv$mensajes))
  ok("6.3 log con resultado cancelada", identical(ultima_pregunta()$metadata$resultado, "cancelada"))
})
assign(".asesor_pedir", pedir_orig, envir = globalenv())
correr_modulo({
  session$setInputs(ir = "BNC"); session$setInputs(ir = "RPT"); session$setInputs(ir = "TIERS")
  ok("6.4 «ir» solo a la pestana de una herramienta", identical(IRA, "BNC"))
})

cat("\n== 7. Preguntas de arranque ==\n")
s3_memoria_reset(); api_reiniciar(list(resp_texto("ok")))
correr_modulo({
  output$panel
  ok("7.1 las 7 preguntas de arranque como botones", all(vapply(TODAS <- ASESOR_HERRAMIENTAS$id, function(h)
    grepl(tr(paste0("comun.asesor.arranque.", h)), html(output$mensajes$html), fixed = TRUE), logical(1))))
  session$setInputs(arranque = "saldos_bancos")
  conv <- session$returned$conversacion()
  ok("7.2 un boton envia su pregunta", API$llamadas == 1L && identical(conv$pantalla[[1]]$texto, tr("comun.asesor.arranque.saldos_bancos")))
  session$setInputs(arranque = "borrar_todo")
  ok("7.3 un id inventado no envia nada", API$llamadas == 1L)
})

cat("\n== 8. Pantalla del panel ==\n")
s3_memoria_reset(); api_reiniciar(); LOG <- list()
correr_modulo({
  panel <- sin_escape(output$panel$html)
  ok("8.1 una linea simple de proteccion, sin la pregunta codificada",
     grepl(tr("comun.asesor.proteccion"), panel, fixed = TRUE) && !grepl("previa", panel, fixed = TRUE))
  session$setInputs(pregunta = paste("¿Cuánto me debe", CONTRAPARTES$nombre[5], "?"))
  ok("8.2 escribir una contraparte no muestra su codigo en ninguna salida",
     !grepl("C0001", paste(html(output$panel$html), html(output$pie_estado$html), html(output$mensajes$html)), fixed = TRUE))
  sel <- html(output$selector$html)
  ok("8.3 el selector trae sus opciones y una etiqueta que dice para que sirve",
     grepl(CONTRAPARTES$nombre[5], sel, fixed = TRUE) && grepl(tr("comun.asesor.contraparte_etiqueta"), sel, fixed = TRUE) &&
       grepl(tr("comun.asesor.contraparte_placeholder"), sel, fixed = TRUE))
  ui <- gsub("&#39;", "'", as.character(asesorPanelUI("proxy1")), fixed = TRUE)
  ok("8.4 «Nueva conversación» es un boton con colores del tema, no un enlace",
     grepl('id="proxy1-nueva"[^>]*class="[^"]*btn btn-outline-secondary', ui) ||
       grepl('class="[^"]*btn btn-outline-secondary[^"]*"[^>]*id="proxy1-nueva"', ui))
  ok("8.5 el panel lateral compartido: a la derecha, cerrado al entrar, con Ocultar y Cerrar",
     grepl('id="proxy1-caja" class="hd-panel hd-panel-der" data-estado="cerrado"', ui, fixed = TRUE) &&
       grepl("hdPanel.ocultar('proxy1-caja')", ui, fixed = TRUE) && grepl("hdPanel.cerrar('proxy1-caja')", ui, fixed = TRUE) &&
       grepl(tr("comun.panel.ocultar"), ui, fixed = TRUE))
  ok("8.5b la entrada del menu abre el panel (no hay boton flotante propio)",
     grepl("hdPanel.abrir('proxy1-caja')", sin_escape(output$boton$html), fixed = TRUE) &&
       grepl(tr("comun.asesor.boton"), html(output$boton$html), fixed = TRUE) &&
       !grepl("output\\$mini", paste(deparse(asesorServer), collapse = "")))
  pie <- sin_escape(output$pie_estado$html)
  ok("8.6 Enviar chico, envia por hdAsesor.enviar, con la ayuda de Enter",
     grepl("hd-asesor-enviar", pie, fixed = TRUE) && grepl("hdAsesor.enviar('proxy1-')", pie, fixed = TRUE) &&
       grepl(tr("comun.asesor.ayuda_enter"), pie, fixed = TRUE) && grepl('data-hd-espera="auto"', pie, fixed = TRUE))
  ok("8.7 la plantilla de «pensando» ya esta en el panel, lista para el navegador",
     grepl('id="proxy1-pensando_plantilla"', panel, fixed = TRUE) && grepl(tr("comun.asesor.pensando"), panel, fixed = TRUE))
  v0 <- html(output$pie_estado$html)
  session$setInputs(enviar_txt = list(texto = "   ", n = 1))
  ok("8.8 un envio vacio no llama y el pie se vuelve a dibujar (quita el «pensando» del navegador)",
     API$llamadas == 0L && identical(session$returned$estado(), "listo") &&
       grepl(tr("comun.asesor.enviar"), html(output$pie_estado$html), fixed = TRUE))
})

cat("\n== 9. Registro del cliente ==\n")
acciones <- function(a) Filter(function(l) identical(l$action, a), LOG)
s3_memoria_reset(); api_reiniciar(); LOG <- list()
correr_modulo({
  ok("9.0 abrir el panel sin preguntar no deja nada", !length(LOG))
  API$cola <- list(resp_texto("Uno."), resp_texto("Dos."))
  session$setInputs(enviar_txt = list(texto = "¿Cuánto tengo en bancos?", n = 1))
  session$setInputs(enviar_txt = list(texto = "¿Y ayer?", n = 2))
  pr <- acciones("asesor_pregunta"); ini <- acciones("asesor_sesion_inicio")
  ok("9.1 cada pregunta va solo a hd-admin: casa hd-admin, cliente networks, clase S",
     length(pr) == 2L && all(vapply(pr, function(l) identical(l$casa, .T87_CASA_STAFF) && identical(l$client_id, "networks"), NA)) &&
       identical(t87_clase_accion("asesor_pregunta"), "S"))
  ok("9.2 la primera pregunta de la sesion deja un «empezó» (clase C, casa del usuario, sin metadatos); la segunda no",
     length(ini) == 1L && identical(ini[[1]]$client_id, "networks") && identical(ini[[1]]$casa, "networks") &&
       is.null(ini[[1]]$metadata) && identical(ini[[1]]$description, tr("comun.asesor.log.sesion_inicio")) &&
       identical(t87_clase_accion("asesor_sesion_inicio"), "C") &&
       which(vapply(LOG, function(l) l$action, "") == "asesor_sesion_inicio") < which(vapply(LOG, function(l) l$action, "") == "asesor_pregunta")[1])
  ok("9.3 mientras sigue la sesion no hay «terminó»", !length(acciones("asesor_sesion_fin")))
})
fin <- acciones("asesor_sesion_fin")
ok("9.4 al terminar la sesion, un «terminó» (clase C) para el mismo cliente y usuario",
   length(fin) == 1L && identical(fin[[1]]$client_id, "networks") && identical(fin[[1]]$casa, "networks") &&
     identical(fin[[1]]$user, "ana") && identical(fin[[1]]$description, tr("comun.asesor.log.sesion_fin")) &&
     identical(t87_clase_accion("asesor_sesion_fin"), "C"))
LOG <- list()
correr_modulo({ invisible(output$panel) })
ok("9.5 una sesion sin preguntas no deja «empezó» ni «terminó»", !length(LOG))
LOG <- list()
correr_modulo({
  session$setInputs(enviar_txt = list(texto = "x", n = 1))
}, shared = shared_de(u = usuario_de("analysis")))
ok("9.6 un «enviar» sin permiso: su fila va a hd-admin y no abre sesion",
   length(LOG) == 1L && identical(LOG[[1]]$action, "asesor_pregunta") && identical(LOG[[1]]$casa, .T87_CASA_STAFF))
# The real log_action, its write queue captured: hd-admin keeps the question,
# the client's folder gets nothing; «empezó» lands in the client's folder.
COLA <- list()
cola_real <- .audit_queue
assign(".audit_queue", function(cid, fila) COLA[[length(COLA) + 1L]] <<- list(cid = cid, accion = fila$action), envir = globalenv())
r <- tryCatch({
  log_action_real("ana", "asesor", "asesor_pregunta", "x", client_id = "networks", viewer_home_client_id = .T87_CASA_STAFF)
  log_action_real("ana", "asesor", "asesor_sesion_inicio", "x", client_id = "networks", viewer_home_client_id = "networks")
  TRUE
}, error = function(e) conditionMessage(e))
assign(".audit_queue", cola_real, envir = globalenv())
ok("9.7 log_action real: la pregunta solo a hd-admin; el «empezó» solo a la carpeta del cliente",
   isTRUE(r) && length(COLA) == 2L && identical(COLA[[1]]$cid, .T87_CASA_STAFF) && identical(COLA[[1]]$accion, "asesor_pregunta") &&
     identical(COLA[[2]]$cid, "networks") && identical(COLA[[2]]$accion, "asesor_sesion_inicio"), paste(unlist(COLA), collapse = " "))

terminar_prueba("test_asesor_module")
