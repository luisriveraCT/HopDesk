# =============================================================================
# tests/test_asesor_bitacora_temporal.R -- «Bitácora del asesor» under a
# temporary access (R/asesor_bitacora_visor.R over R/asesor_accesos.R; E2
# paso 0 §2.4 and §3; paso 1, part 3c). In-memory S3, synthetic data.
#   1  the catalog and the browser: the new actions are class S; the print
#      stylesheet hides the content under a temporary access; the script
#      tells print attempts and the capture key
#   2  the notice: nothing before «Entendido», which is logged; then only
#      the clients with a live access, never «HopDesk (interno)»
#   3  reading under the access: index and conversation read again, each
#      counted in the access's row; a forged client reads nothing
#   4  copies: one row per conversation and minute, counted; print attempts
#      (blocked and counted) and the capture key, logged
#   5  the access ends: revoked (seen at the next read) or expired (seen by
#      the minute check): the screen closes and the summary goes, once
#   6  a failed check: said on screen, nothing read, nothing logged as read
#   7  with the key: print attempts logged, not blocked, nothing counted
#   8  the tab in Usuarios (tiersServer's observers): shown with the key or
#      a live access, hidden otherwise; the accesses are read when Usuarios
#      is shown, never before
# Run from project root:  Rscript tests/test_asesor_bitacora_temporal.R
# =============================================================================
cat("=== test_asesor_bitacora_temporal ===\n\n")
source("tests/helpers/asesor_base.R")
Sys.setenv(S3_BUCKET = "antiguedad-rds-dev")
LOG <- list()
assign("log_action", function(user, module, action, description, ..., target_id = NA, metadata = NULL, client_id = NULL,
                              viewer_home_client_id = NULL)
  LOG[[length(LOG) + 1L]] <<- list(user = user, module = module, action = action, description = description,
                                   target_id = target_id, metadata = metadata, client_id = client_id, casa = viewer_home_client_id),
  envir = globalenv())
acciones <- function(a) Filter(function(l) identical(l$action, a), LOG)
html <- function(x) paste(unlist(x), collapse = "")
ACC_KEY <- .s3_key(ASESOR_ACCESOS_LLAVE, client_id = .HD_ADMIN_CID)
MES <- asesor_bitacora_meses()[1]

guardar_pregunta <- function(cid, conv, texto, respuesta, usuario = "ana") {
  conv$pantalla <- c(conv$pantalla, list(list(rol = "usuario", texto = texto, tabs = NULL)))
  asesor_abrir_pregunta(conv, paste("codificada:", texto), Sys.Date())
  conv$pregunta$uso$entrada <- 100; conv$pregunta$usd <- 0.01
  conv$mensajes[[length(conv$mensajes) + 1L]] <- list(role = "assistant", content = list(bloque_texto("C0001 respuesta")))
  api <- asesor_bitacora_api(conv)
  conv$pantalla <- c(conv$pantalla, list(list(rol = "asesor", texto = respuesta, tabs = NULL)))
  f <- asesor_bitacora_fila(conv, "ok", api, usuario, cid)
  asesor_bitacora_guardar(cid, f, conv$bitacora_mes)
  f
}
# Two conversations of networks, one of otro and one of hd-admin; beto holds
# an 8 h access to networks.
sembrar <- function(horas = 8L) {
  s3_memoria_reset()
  A <- asesor_conversacion_nueva("cartera_vencida")
  a1 <- guardar_pregunta("networks", A, "Pregunta de A", "Respuesta de A")
  b1 <- guardar_pregunta("networks", asesor_conversacion_nueva("cartera_vencida"), "Pregunta de B", "Respuesta de B")
  o1 <- guardar_pregunta("otro", asesor_conversacion_nueva("cartera_vencida"), "Pregunta de otro", "Respuesta de otro")
  guardar_pregunta(.T87_CASA_STAFF, asesor_conversacion_nueva("cartera_vencida"), "Pregunta del Staff", "Respuesta del Staff")
  id <- asesor_acceso_dar("beto", "networks", horas, "mouse")
  list(a1 = a1, b1 = b1, o1 = o1, acceso = id)
}
fila_acceso <- function(id) { a <- asesor_accesos_leer(); a[a$id == id, , drop = FALSE] }
notifs <- function() tryCatch(leer_hd_admin("notifications.rds", .schema_notifications), error = function(e) NULL)

RELOJ <- Sys.time()
RESUMENES <- 0L
correr <- function(expr, puede = FALSE, quien = "beto", ...) {
  args <- c(list(puede_leer = function() PUEDE(), quien = shiny::reactive(quien),
                 clientes = shiny::reactive(c(Networks = "networks", Otro = "otro")), activo = function() ACTIVO(),
                 accesos = asesor_accesos_leer, ahora = function() RELOJ,
                 resumir = function() { RESUMENES <<- RESUMENES + 1L; asesor_accesos_resumir(ahora = RELOJ) },
                 nombre_cliente = function(cid) c(networks = "Networks SA")[cid]), list(...))
  eval(bquote(later::with_temp_loop(shiny::testServer(asesor_bitacora_visor_server, args = args, {
    PUEDE <<- shiny::reactiveVal(.(puede)); ACTIVO <<- shiny::reactiveVal(TRUE)
    session$flushReact(); .(substitute(expr)) }))))
}
PUEDE <- NULL; ACTIVO <- NULL

cat("== 1. Catalogo y navegador ==\n")
ok("1.1 entendido, intento de imprimir y captura posible son de clase S",
   all(vapply(c("asesor_bitacora_entendido", "asesor_bitacora_imprimir_intento", "asesor_bitacora_captura_posible"),
              function(a) identical(ACCIONES_STAFF[[a]]$clase, "S"), TRUE)))
css <- paste(readLines("www/asesor_bitacora.css", encoding = "UTF-8", warn = FALSE), collapse = "\n")
ok("1.2 al imprimir con acceso temporal el contenido desaparece y queda el aviso",
   grepl("@media print", css, fixed = TRUE) &&
   grepl(".abv-sin-imprimir > :not(.abv-aviso-impresion) { display: none !important; }", css, fixed = TRUE) &&
   grepl(".abv-aviso-impresion { display: none; }", css, fixed = TRUE))
js <- paste(readLines("www/asesor_bitacora.js", encoding = "UTF-8", warn = FALSE), collapse = "\n")
ok("1.3 el script avisa de Ctrl+P, de la impresion del navegador y de la tecla de captura",
   grepl("'beforeprint'", js, fixed = TRUE) && grepl("data-imprimir", js, fixed = TRUE) &&
   grepl("'PrintScreen'", js, fixed = TRUE) && grepl("data-captura", js, fixed = TRUE) &&
   grepl("asesor_bitacora.js?v=2", html(asesor_bitacora_visor_ui("x")), fixed = TRUE))

cat("\n== 2. El aviso ==\n")
S <- sembrar(); LOG <- list()
correr({
  h <- html(output$cuerpo$html)
  ok("2.1 con un acceso vivo: primero el aviso y su boton, nada mas",
     grepl(tr("niveles.asesor_bitacora.aviso_temporal"), h, fixed = TRUE) && grepl(session$ns("entendido"), h, fixed = TRUE) &&
     !grepl(session$ns("cliente"), h, fixed = TRUE) && identical(session$returned$modo(), "aviso"))
  session$setInputs(cliente = "networks", mes = MES)
  ok("2.2 antes de «Entendido» un cliente del navegador no lee nada ni registra entrada",
     is.null(session$returned$indice()) && !length(acciones("asesor_bitacora_entrar")))
  session$setInputs(entendido = 1)
  e <- acciones("asesor_bitacora_entendido")
  ok("2.3 «Entendido» queda registrado: clase S en hd-admin, el cliente y el acceso, sin contar",
     length(e) == 1L && e[[1]]$client_id == "networks" && identical(e[[1]]$casa, .T87_CASA_STAFF) &&
     e[[1]]$user == "beto" && !length(acciones("asesor_acceso_contar")))
  h <- html(output$cuerpo$html)
  ok("2.4 despues: solo el cliente del acceso, con su nombre; ni otro ni «HopDesk (interno)»",
     grepl("Networks SA", h, fixed = TRUE) && !grepl('value="otro"', h, fixed = TRUE) &&
     !grepl(tr("niveles.asesor_bitacora.cliente_interno"), h, fixed = TRUE) && identical(session$returned$modo(), "temporal"))
  ok("2.5 la zona no se imprime: su clase y el aviso de impresion",
     grepl("abv-sin-imprimir", h, fixed = TRUE) && grepl(tr("niveles.asesor_bitacora.impresion_bloqueada"), h, fixed = TRUE) &&
     grepl(session$ns("imprimir"), h, fixed = TRUE) && grepl(session$ns("captura"), h, fixed = TRUE))
})
S <- sembrar(); LOG <- list()
correr({
  ok("2.6 sin acceso y sin la llave: la linea del permiso, nada leido",
     grepl(tr("niveles.asesor_bitacora.requiere_permiso"), html(output$cuerpo$html), fixed = TRUE) &&
     identical(session$returned$modo(), "nada"))
}, quien = "carla")

cat("\n== 3. Leer con el acceso ==\n")
S <- sembrar(); LOG <- list()
correr({
  session$setInputs(entendido = 1)
  session$setInputs(cliente = "networks", mes = MES)
  ix <- session$returned$indice()
  ent <- acciones("asesor_bitacora_entrar")
  ok("3.1 el indice del cliente del acceso; la entrada lleva su casa y su cliente",
     is.data.frame(ix) && nrow(ix) == 2L && length(ent) == 1L && ent[[1]]$client_id == "networks")
  session$setInputs(`indice_t-sel` = S$a1$id)
  a <- session$returned$abierta()
  ab <- acciones("asesor_bitacora_abrir"); ct <- acciones("asesor_acceso_contar")
  ok("3.2 abrir una conversacion: se registra y cuenta en la fila del acceso (evento propio)",
     is.list(a) && identical(a$acceso, S$acceso) && length(ab) == 1L && fila_acceso(S$acceso)$abiertas == 1L &&
     length(ct) == 1L && identical(ct[[1]]$target_id, S$acceso) && identical(ct[[1]]$metadata$campo, "abiertas"))
  session$setInputs(cliente = "otro")
  ok("3.3 un cliente sin acceso, aunque lo mande el navegador, no lee nada", is.null(session$returned$indice()))
  session$setInputs(cliente = .T87_CASA_STAFF)
  ok("3.4 «HopDesk (interno)» tampoco", is.null(session$returned$indice()))
})

cat("\n== 4. Copias, impresion y captura ==\n")
S <- sembrar(); LOG <- list(); RELOJ <- Sys.time()
correr({
  session$setInputs(entendido = 1)
  session$setInputs(cliente = "networks", mes = MES)
  session$setInputs(`indice_t-sel` = S$a1$id)
  session$setInputs(copia = list(caracteres = 10, n = 1, t = 1))
  session$setInputs(copia = list(caracteres = 15, n = 1, t = 2))
  ok("4.1 las copias del minuto esperan: ninguna fila todavia", !length(acciones("asesor_bitacora_copiar")))
  RELOJ <<- RELOJ + 61; session$elapse(61000)
  cp <- acciones("asesor_bitacora_copiar")
  ok("4.2 al minuto: una fila por conversacion, cuantas copias y cuantos caracteres, sin texto",
     length(cp) == 1L && identical(cp[[1]]$target_id, S$a1$conv_id) && identical(as.integer(cp[[1]]$metadata$copias), 2L) &&
     identical(as.integer(cp[[1]]$metadata$caracteres), 25L) && identical(as.integer(cp[[1]]$metadata$preguntas), 1L) &&
     !grepl("Pregunta", paste(unlist(cp[[1]]), collapse = " ")))
  ok("4.3 y cuenta 2 copias en la fila del acceso", fila_acceso(S$acceso)$copias == 2L)
  session$setInputs(copia = list(caracteres = 3, n = 1, t = 3))
  session$setInputs(imprimir = list(via = "teclado", t = 4))
  im <- acciones("asesor_bitacora_imprimir_intento")
  ok("4.4 un intento de imprimir: registrado como bloqueado, contado",
     length(im) == 1L && isTRUE(im[[1]]$metadata$bloqueada) && identical(im[[1]]$metadata$via, "teclado") &&
     identical(im[[1]]$target_id, S$a1$conv_id) && fila_acceso(S$acceso)$impresiones == 1L)
  session$setInputs(imprimir = list(via = "<script>", t = 5))
  ok("4.5 una via que no es de la lista queda vacia", is.na(acciones("asesor_bitacora_imprimir_intento")[[2]]$metadata$via))
  antes <- length(acciones("asesor_acceso_contar"))
  session$setInputs(captura = list(t = 6))
  cap <- acciones("asesor_bitacora_captura_posible")
  ok("4.6 la tecla de captura: registrada como posible, sin contar",
     length(cap) == 1L && cap[[1]]$client_id == "networks" && length(acciones("asesor_acceso_contar")) == antes)
})
cp <- acciones("asesor_bitacora_copiar")
ok("4.7 al terminar la sesion se escriben las copias pendientes", length(cp) == 2L && identical(as.integer(cp[[2]]$metadata$copias), 1L) &&
   fila_acceso(S$acceso)$copias == 3L)

cat("\n== 5. El acceso termina ==\n")
S <- sembrar(); LOG <- list(); RELOJ <- Sys.time(); RESUMENES <- 0L
correr({
  session$setInputs(entendido = 1)
  session$setInputs(cliente = "networks", mes = MES)
  session$setInputs(`indice_t-sel` = S$a1$id)
  asesor_acceso_revocar(S$acceso, "mouse")
  session$setInputs(`indice_t-sel` = S$b1$id)
  ok("5.1 revocado: la siguiente conversacion no se abre y la pantalla dice que termino",
     is.null(session$returned$abierta()) && length(acciones("asesor_bitacora_abrir")) == 1L &&
     identical(session$returned$modo(), "nada") &&
     grepl(tr("niveles.asesor_bitacora.acceso_terminado"), html(output$cuerpo$html), fixed = TRUE))
  n <- notifs()
  ok("5.2 y manda el resumen una sola vez", RESUMENES == 1L && sum(n$type == "asesor_acceso_fin") == 1L &&
     isTRUE(fila_acceso(S$acceso)$resumen_enviado))
  ok("5.3 la visita se cierra", length(acciones("asesor_bitacora_salir")) == 1L)
})
S <- sembrar(horas = 1L); LOG <- list(); RELOJ <- Sys.time(); RESUMENES <- 0L
correr({
  session$setInputs(entendido = 1)
  session$setInputs(cliente = "networks", mes = MES)
  RELOJ <<- RELOJ + 30 * 60; session$elapse(61000)
  ok("5.4 a media hora sigue abierto (la revision del minuto lo confirma)", identical(session$returned$modo(), "temporal"))
  RELOJ <<- RELOJ + 31 * 60; session$elapse(61000)
  ok("5.5 vencido: la revision lo nota sola, cierra la pantalla y manda el resumen",
     identical(session$returned$modo(), "nada") && RESUMENES == 1L && sum(notifs()$type == "asesor_acceso_fin") == 1L)
})

cat("\n== 6. Comprobacion fallida ==\n")
S <- sembrar(); LOG <- list()
correr({
  session$setInputs(entendido = 1)
  session$setInputs(cliente = "networks", mes = MES)
  assign(".mem_falla", ACC_KEY, envir = globalenv())
  session$setInputs(`indice_t-sel` = S$a1$id)
  ok("6.1 la conversacion no se abre: «No se pudo comprobar tu acceso», sin registro de apertura",
     identical(session$returned$abierta(), "sin_comprobar") && !length(acciones("asesor_bitacora_abrir")) &&
     grepl(tr("niveles.asesor_bitacora.acceso_no_comprobado"), html(output$conversacion$html), fixed = TRUE))
  session$setInputs(mes = asesor_bitacora_meses()[2])
  ok("6.2 el indice tampoco se lee: lo dice", identical(session$returned$indice(), "sin_comprobar") &&
     grepl(tr("niveles.asesor_bitacora.acceso_no_comprobado"), html(output$estado$html), fixed = TRUE))
  assign(".mem_falla", character(), envir = globalenv())
})
S <- sembrar(); LOG <- list()
assign(".mem_falla", ACC_KEY, envir = globalenv())
correr({
  ok("6.3 si la primera comprobacion falla, la pantalla lo dice y no muestra nada",
     identical(session$returned$modo(), "fallo") &&
     grepl(tr("niveles.asesor_bitacora.acceso_no_comprobado"), html(output$cuerpo$html), fixed = TRUE))
})
assign(".mem_falla", character(), envir = globalenv())

cat("\n== 7. Con la llave ==\n")
S <- sembrar(); LOG <- list()
correr({
  h <- html(output$cuerpo$html)
  ok("7.1 sin aviso previo, la zona se imprime (con la marca de agua)", identical(session$returned$modo(), "permiso") &&
     !grepl("abv-sin-imprimir", h, fixed = TRUE) && grepl(session$ns("imprimir"), h, fixed = TRUE))
  session$setInputs(cliente = "networks", mes = MES)
  session$setInputs(imprimir = list(via = "navegador", t = 1))
  im <- acciones("asesor_bitacora_imprimir_intento")
  ok("7.2 el intento se registra, no bloqueado, y no cuenta en ningun acceso",
     length(im) == 1L && identical(im[[1]]$metadata$bloqueada, FALSE) && !length(acciones("asesor_acceso_contar")) &&
     fila_acceso(S$acceso)$impresiones == 0L)
}, puede = TRUE, quien = "mouse")

cat("\n== 8. La pestania en Usuarios ==\n")
piezas <- list()
buscar <- function(x) {
  if (!is.call(x)) return(invisible())
  if (identical(x[[1]], as.name("<-")) && is.name(x[[2]]) && as.character(x[[2]]) == "puede_leer_bitacora") {
    piezas[[length(piezas) + 1L]] <<- x; return(invisible()) }
  if (identical(x[[1]], quote(shiny::observe)) &&
      grepl("asesor_visor$", paste(deparse(x, width.cutoff = 500L), collapse = " "), fixed = TRUE)) {
    piezas[[length(piezas) + 1L]] <<- x; return(invisible()) }
  for (k in seq_along(as.list(x))) if (is.call(x[[k]])) buscar(x[[k]])
}
buscar(body(tiersServer))
ok("8.0 tiersServer tiene el permiso y los dos observadores de la pestania", length(piezas) == 3L)
piezas <- lapply(piezas, function(x) {
  t <- paste(deparse(x, width.cutoff = 500L), collapse = "\n")
  t <- gsub("session$clientData[[paste0(\"output_\", ns(\"main_tabs_ui\"), \"_hidden\")]]", "OCULTO()", t, fixed = TRUE)
  t <- gsub("bslib::nav_show(", "NAV(\"mostrar\", ", t, fixed = TRUE)
  t <- gsub("bslib::nav_hide(", "NAV(\"ocultar\", ", t, fixed = TRUE)
  parse(text = t)[[1]]
})
pestania <- function(perms, vivos_ini, pasos) {
  NAVS <<- character(); LECTURAS <<- 0L
  later::with_temp_loop(suppressMessages(shiny::testServer(function(input, output, session) {
    current_tier <- shiny::reactive(nivel_tope()); staff_perms <- shiny::reactive(perms)
    viewer_is_staff <- shiny::reactive(TRUE); built_tabs_ui <- shiny::reactiveVal("barra")
    OCULTO <<- shiny::reactiveVal(TRUE); VIVOS <<- shiny::reactiveVal(character())
    ns <- session$ns
    asesor_visor <- list(vivos = VIVOS, comprobar = function() { LECTURAS <<- LECTURAS + 1L; VIVOS(vivos_ini) })
    NAV <- function(que, id, target) NAVS <<- c(NAVS, paste(que, id, target))
    for (x in piezas) eval(x)
    session$flushReact()
    pasos(session)
  }, {})))
}
pestania(list(), "networks", function(s) {
  ok("8.1 al arrancar nada se lee ni se decide", LECTURAS == 0L && !length(NAVS))
  OCULTO(FALSE); s$flushReact()
  ok("8.2 al abrir Usuarios se leen los accesos una vez", LECTURAS == 1L)
  s$setInputs(main_tab = "users")
  ok("8.3 con un acceso vivo la pestania se muestra", identical(NAVS[length(NAVS)], "mostrar main_tab asesor_bitacora"))
  VIVOS(character()); s$flushReact()
  ok("8.4 cuando el acceso termina se oculta", identical(NAVS[length(NAVS)], "ocultar main_tab asesor_bitacora"))
  OCULTO(TRUE); s$flushReact(); OCULTO(FALSE); s$flushReact()
  ok("8.5 volver a Usuarios lee otra vez (un acceso nuevo aparece sin recargar)", LECTURAS == 2L &&
     identical(NAVS[length(NAVS)], "mostrar main_tab asesor_bitacora"))
})
pestania(list(), character(), function(s) {
  OCULTO(FALSE); s$flushReact(); s$setInputs(main_tab = "users")
  ok("8.6 sin llave ni acceso: oculta", identical(NAVS[length(NAVS)], "ocultar main_tab asesor_bitacora"))
})
pestania(list(can_read_asesor_bitacora = TRUE), character(), function(s) {
  OCULTO(FALSE); s$flushReact(); s$setInputs(main_tab = "users")
  ok("8.7 con la llave: se muestra sin leer los accesos", LECTURAS == 0L &&
     identical(NAVS[length(NAVS)], "mostrar main_tab asesor_bitacora"))
})

terminar_prueba("test_asesor_bitacora_temporal")
