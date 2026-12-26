# =============================================================================
# tests/test_asesor_bitacora_visor.R -- «Bitácora del asesor», the screen
# that reads the advisor's log (R/asesor_bitacora_visor.R; E2 paso 0 §2.3,
# paso 1, part 2b). In-memory S3, synthetic data.
#   1  pure: the 12 months offered; a month or id from the browser is
#      checked before it becomes a key; strict readers (a missing month is
#      empty, a failed read stop()s)
#   2  who reads: the new key is internal and only the top tier has it at
#      the start; the tab is staff only; the index has no export and no copy
#   3  the screen: without the key nothing is read; with it, the clients
#      and «HopDesk (interno)»; the index carries no text; a row opens ITS
#      conversation only, escaped; forged client or month read nothing
#   4  the log: entering, leaving (with its seconds) and each conversation
#      opened, class S with home hd-admin; losing the key closes the visit
#   5  failed reads: said on screen, never an empty month
#   6  part 2b-2: the watermark (account and client from the server, time
#      from the browser) and the signature on copied text; each copy is
#      logged (class S) with its size, never its text, against the
#      conversation the server has open (copias_cada = 0 here: one row per
#      copy; the rows per minute are in test_asesor_bitacora_temporal.R)
# Run from project root:  Rscript tests/test_asesor_bitacora_visor.R
# =============================================================================
cat("=== test_asesor_bitacora_visor ===\n\n")
source("tests/helpers/asesor_base.R")
Sys.setenv(S3_BUCKET = "antiguedad-rds-dev")
LOG <- list()
assign("log_action", function(user, module, action, description, ..., target_id = NA, metadata = NULL, client_id = NULL,
                              viewer_home_client_id = NULL)
  LOG[[length(LOG) + 1L]] <<- list(user = user, module = module, action = action, description = description,
                                   target_id = target_id, metadata = metadata, client_id = client_id, casa = viewer_home_client_id),
  envir = globalenv())
acciones <- function(a) Filter(function(l) identical(l$action, a), LOG)

MES <- asesor_bitacora_meses()[1]
# One saved question of conversation `conv` (its row as the advisor builds it).
pregunta <- function(cid, conv, texto, respuesta, usuario = "ana", modelo = "C0001 respuesta") {
  conv$pantalla <- c(conv$pantalla, list(list(rol = "usuario", texto = texto, tabs = NULL)))
  asesor_abrir_pregunta(conv, paste("codificada:", texto), Sys.Date())
  conv$pregunta$uso$entrada <- 100; conv$pregunta$usd <- 0.01
  conv$mensajes[[length(conv$mensajes) + 1L]] <- list(role = "assistant", content = list(bloque_texto(modelo)))
  api <- asesor_bitacora_api(conv)
  conv$pantalla <- c(conv$pantalla, list(list(rol = "asesor", texto = respuesta, tabs = NULL)))
  f <- asesor_bitacora_fila(conv, "ok", api, usuario, cid)
  asesor_bitacora_guardar(cid, f, conv$bitacora_mes)
  conv$pregunta <- NULL
  f
}
sembrar <- function() {
  s3_memoria_reset()
  A <- asesor_conversacion_nueva("cartera_vencida"); B <- asesor_conversacion_nueva("cartera_vencida")
  fa1 <- pregunta("networks", A, "Pregunta uno de A", "Respuesta uno de A", modelo = "C0001 respuesta <img src=x onerror=alert(2)>")
  fa2 <- pregunta("networks", A, "Pregunta dos de A <script>alert(1)</script>", "Respuesta dos de A")
  fb1 <- pregunta("networks", B, "Pregunta de B", "Respuesta de B", usuario = "beto")
  fh  <- pregunta(.T87_CASA_STAFF, asesor_conversacion_nueva("cartera_vencida"), "Pregunta del Staff", "Respuesta del Staff", usuario = "mouse")
  list(a1 = fa1, a2 = fa2, b1 = fb1, h = fh)
}

cat("== 1. Puras ==\n")
m <- asesor_bitacora_meses(as.POSIXct("2027-01-15 12:00:00", tz = "UTC"))
ok("1.1 los 12 meses, del actual hacia atras, cruzando el anio", length(m) == 12L && m[1] == "2027-01" && m[2] == "2026-12" &&
   m[12] == "2026-02" && identical(asesor_bitacora_meses()[1], format(Sys.time(), "%Y-%m", tz = "UTC")))
mal <- function(expr) inherits(tryCatch(expr, error = function(e) e), "error")
ok("1.2 un mes o un id que no tiene forma no se vuelve llave",
   mal(asesor_bitacora_indice_leer("networks", "../x")) && mal(asesor_bitacora_indice_leer("networks", "2026-13")) &&
   mal(asesor_bitacora_conversacion_leer("networks", MES, "../../usuarios")) &&
   mal(asesor_bitacora_conversacion_leer("networks", MES, NA_character_)) && mal(asesor_bitacora_indice_leer("", MES)))
s3_memoria_reset()
ok("1.3 un mes sin preguntas es un indice vacio", { d <- asesor_bitacora_indice_leer("networks", MES); is.data.frame(d) && !nrow(d) })
S <- sembrar()
d <- asesor_bitacora_indice_leer("networks", MES)
ok("1.4 el indice: una fila por pregunta, la mas reciente primero", nrow(d) == 3L && !is.unsorted(rev(as.numeric(d$fin))))
cv <- asesor_bitacora_conversacion_leer("networks", MES, S$a1$conv_id)
ok("1.5 la conversacion, en orden", nrow(cv) == 2L && identical(cv$n, 1:2) && cv$pregunta[1] == "Pregunta uno de A")
assign(".mem_falla", .s3_key(asesor_bitacora_indice_llave(MES), client_id = "networks"), envir = globalenv())
ok("1.6 lectura fallida: error, nunca un mes vacio", mal(asesor_bitacora_indice_leer("networks", MES)))
assign(".mem_falla", character(), envir = globalenv())

cat("\n== 2. Quien lee ==\n")
ok("2.1 permiso interno; de inicio solo el nivel principal",
   isTRUE(PERMISOS$can_read_asesor_bitacora$interno) && isTRUE(puede(usuario_de("principal"), "can_read_asesor_bitacora")) &&
   !any(vapply(c("hopdesk", "admin", "dev", "finance"), function(t) isTRUE(puede(usuario_de(t), "can_read_asesor_bitacora")), TRUE)))
ok("2.2 la pestania es solo de Staff", "asesor_bitacora" %in% tiers_visible_tab_keys(TRUE) && !"asesor_bitacora" %in% tiers_visible_tab_keys(FALSE))
pz <- hd_piezas_de("asesor_bitacora_indice", "sel_fila")
ok("2.3 el indice sin Excel ni copiar celda", !any(c("excel", "copiar_celda", "copiar_tsv") %in% pz) && "sel_fila" %in% pz)
ok("2.4 la tabla solo viaja a quien tiene el permiso",
   isTRUE(nivel_tabla_permitida_usuario(usuario_de("principal"), "asesor_bitacora_indice")) &&
   !isTRUE(nivel_tabla_permitida_usuario(usuario_de("hopdesk"), "asesor_bitacora_indice")))
ok("2.5 sus acciones son de clase S", all(vapply(c("asesor_bitacora_entrar", "asesor_bitacora_salir", "asesor_bitacora_abrir"),
   function(a) identical(ACCIONES_STAFF[[a]]$clase, "S"), TRUE)))

cat("\n== 3. La pantalla ==\n")
PUEDE <- NULL; ACTIVO <- NULL
correr <- function(expr, puede = TRUE, ...) {
  args <- c(list(puede_leer = function() PUEDE(), quien = shiny::reactive("mouse"),
                 clientes = shiny::reactive(c(Networks = "networks", Otro = "otro")), activo = function() ACTIVO()),
            list(...))
  eval(bquote(later::with_temp_loop(shiny::testServer(asesor_bitacora_visor_server, args = args, {
    PUEDE <<- shiny::reactiveVal(.(puede)); ACTIVO <<- shiny::reactiveVal(TRUE)
    session$flushReact(); .(substitute(expr)) }))))
}
html <- function(x) paste(unlist(x), collapse = "")
LOG <- list()
correr({
  ok("3.1 sin el permiso: la linea que lo pide y nada leido",
     grepl(tr("niveles.asesor_bitacora.requiere_permiso"), html(output$cuerpo$html), fixed = TRUE))
  session$setInputs(cliente = "networks", mes = MES)
  ok("3.2 un cliente forjado sin permiso no lee nada", is.null(session$returned$indice()) && !length(LOG))
}, puede = FALSE)
LOG <- list()
correr({
  h <- html(output$cuerpo$html)
  ok("3.3 con el permiso: los clientes y «HopDesk (interno)», y los 12 meses",
     grepl("networks", h) && grepl(tr("niveles.asesor_bitacora.cliente_interno"), h, fixed = TRUE) && grepl(MES, h))
  session$setInputs(cliente = "networks", mes = MES)
  ix <- session$returned$indice()
  ok("3.4 el indice del mes, sin texto de las conversaciones",
     is.data.frame(ix) && nrow(ix) == 3L && !any(c("pregunta", "respuesta", "api_json") %in% names(ix)))
  session$setInputs(`indice_t-sel` = S$a1$id)
  a <- session$returned$abierta()
  hc <- html(output$conversacion$html)
  ok("3.5 una fila abre SU conversacion, con sus dos preguntas",
     is.list(a) && nrow(a$d) == 2L && grepl("Respuesta uno de A", hc, fixed = TRUE) && grepl("Respuesta dos de A", hc, fixed = TRUE))
  ok("3.6 solo esa conversacion llega al navegador", !grepl("de B", hc, fixed = TRUE) && !grepl("del Staff", hc, fixed = TRUE))
  ok("3.7 la copia codificada en su pestania", grepl("codificada: Pregunta uno de A", hc, fixed = TRUE) &&
     grepl(tr("niveles.asesor_bitacora.vista_codificada"), hc, fixed = TRUE) && grepl("C0001 respuesta", hc, fixed = TRUE))
  ok("3.8 todo el texto va escapado, tambien la copia de la API",
     !grepl("<script>", hc, fixed = TRUE) && !grepl("<img", hc, fixed = TRUE) && grepl("&lt;script&gt;", hc, fixed = TRUE) &&
     grepl("&lt;img", hc, fixed = TRUE))
  session$setInputs(cliente = .T87_CASA_STAFF)
  ok("3.9 «HopDesk (interno)» lee la carpeta de hd-admin; cambiar de cliente cierra la conversacion",
     nrow(session$returned$indice()) == 1L && is.null(session$returned$abierta()))
  session$setInputs(cliente = "cliente-forjado")
  ok("3.10 un cliente que no esta en la lista no lee nada", is.null(session$returned$indice()))
  session$setInputs(cliente = "networks", mes = "../2026-12")
  ok("3.11 un mes forjado no lee nada", is.null(session$returned$indice()))
})

cat("\n== 4. El registro ==\n")
ent <- acciones("asesor_bitacora_entrar"); sal <- acciones("asesor_bitacora_salir"); abr <- acciones("asesor_bitacora_abrir")
ok("4.1 entrar y abrir: casa hd-admin, el cliente de la fila, sin texto",
   length(ent) >= 1L && ent[[1]]$client_id == "networks" && length(abr) == 1L && abr[[1]]$target_id == S$a1$conv_id &&
   all(vapply(c(ent, abr), function(l) identical(l$casa, .T87_CASA_STAFF) && identical(l$module, "asesor_bitacora"), TRUE)) &&
   !grepl("Pregunta", paste(unlist(abr[[1]]), collapse = " ")))
ok("4.2 cada cambio de cliente cierra una visita y abre otra (salir con sus segundos)",
   length(sal) >= 1L && sal[[1]]$client_id == "networks" && is.numeric(sal[[1]]$metadata$duracion_s) &&
   any(vapply(ent, function(l) identical(l$client_id, .T87_CASA_STAFF), TRUE)))
ok("4.3 al terminar la sesion se cierra la visita abierta: cada entrada tiene su salida", length(sal) == length(ent))
LOG <- list()
correr({
  session$setInputs(cliente = "networks", mes = MES)
  ACTIVO(FALSE); session$flushReact()
  ok("4.4 dejar la pestania registra la salida", length(acciones("asesor_bitacora_salir")) == 1L)
  ACTIVO(TRUE); session$flushReact()
  ok("4.5 volver registra otra entrada", length(acciones("asesor_bitacora_entrar")) == 2L)
  session$setInputs(`indice_t-sel` = S$a1$id)
  abiertas <- length(acciones("asesor_bitacora_abrir"))
  PUEDE(FALSE); session$flushReact()
  ok("4.6 sin el permiso a media sesion: la conversacion abierta deja de verse",
     abiertas == 1L && !nzchar(html(output$conversacion$html)))
  session$setInputs(`indice_t-sel` = S$b1$id)
  ok("4.6b sin el permiso a media sesion: cierra la visita y no abre otra",
     length(acciones("asesor_bitacora_salir")) == 2L && length(acciones("asesor_bitacora_abrir")) == 1L &&
     grepl(tr("niveles.asesor_bitacora.requiere_permiso"), html(output$cuerpo$html), fixed = TRUE))
})

# The key lost with nothing reactive to say so (a permission that changed on
# the server): the next read asks again.
LOG <- list(); LLAVE_VIVA <- TRUE
later::with_temp_loop(shiny::testServer(asesor_bitacora_visor_server, args = list(
  puede_leer = function() LLAVE_VIVA, quien = shiny::reactive("mouse"),
  clientes = shiny::reactive(c(Networks = "networks")), activo = shiny::reactive(TRUE)), {
  session$flushReact()
  session$setInputs(cliente = "networks", mes = MES)
  LLAVE_VIVA <<- FALSE
  session$setInputs(`indice_t-sel` = S$a1$id)
  ok("4.7 sin el permiso en el servidor, aunque nada lo avise: elegir una fila no abre nada",
     is.null(session$returned$abierta()) && !length(acciones("asesor_bitacora_abrir")))
}))

cat("\n== 5. Lecturas fallidas ==\n")
LOG <- list()
correr({
  assign(".mem_falla", .s3_key(asesor_bitacora_indice_llave(MES), client_id = "networks"), envir = globalenv())
  session$setInputs(cliente = "networks", mes = MES)
  ok("5.1 el indice no se pudo leer: lo dice, nunca un mes vacio",
     identical(session$returned$indice(), "fallo") && grepl(tr("niveles.asesor_bitacora.lectura_fallida"), html(output$estado$html), fixed = TRUE))
  assign(".mem_falla", .s3_key(asesor_bitacora_llave(MES, S$b1$conv_id), client_id = "networks"), envir = globalenv())
  session$setInputs(mes = asesor_bitacora_meses()[2]); session$setInputs(mes = MES)
  session$setInputs(`indice_t-sel` = S$b1$id)
  ok("5.2 la conversacion no se pudo leer: lo dice y no registra una apertura",
     grepl(tr("niveles.asesor_bitacora.conversacion_fallida"), html(output$conversacion$html), fixed = TRUE) &&
     !length(acciones("asesor_bitacora_abrir")))
  assign(".mem_falla", character(), envir = globalenv())
})

cat("\n== 6. Marca de agua y firma en lo copiado ==\n")
ok("6.1 copiar es de clase S", identical(ACCIONES_STAFF$asesor_bitacora_copiar$clase, "S"))
ui <- html(asesor_bitacora_visor_ui("abv"))
ok("6.2 la pantalla trae su hoja de estilos y su script", grepl("asesor_bitacora.js", ui, fixed = TRUE) &&
   grepl("asesor_bitacora.css", ui, fixed = TRUE))
copias <- function() acciones("asesor_bitacora_copiar")
LOG <- list()
correr({
  session$setInputs(cliente = "networks", mes = MES)
  h <- html(output$cuerpo$html); mk <- html(output$marca$html)
  ok("6.3 la zona lleva la firma con la cuenta y el hueco de la fecha, y a donde avisar",
     grepl("abv-zona", h, fixed = TRUE) && grepl("data-firma", h, fixed = TRUE) &&
     grepl(tr("niveles.asesor_bitacora.firma_copia", cuenta = "mouse"), h, fixed = TRUE) && grepl("{fecha}", h, fixed = TRUE) &&
     grepl(session$ns("copia"), h, fixed = TRUE))
  ok("6.4 la marca de agua: cuenta y cliente, sin clics y fuera del lector de pantalla",
     grepl("abv-marca", mk, fixed = TRUE) && grepl("mouse · Networks", mk, fixed = TRUE) && grepl("aria-hidden", mk, fixed = TRUE))
  session$setInputs(copia = list(caracteres = 12, n = NULL, t = 1))
  cp <- copias()
  ok("6.5 copiar sin conversacion abierta: se registra con su cliente y sin conversacion",
     length(cp) == 1L && cp[[1]]$client_id == "networks" && is.na(cp[[1]]$target_id) &&
     identical(cp[[1]]$casa, .T87_CASA_STAFF) && identical(as.integer(cp[[1]]$metadata$caracteres), 12L))
  session$setInputs(`indice_t-sel` = S$a1$id)
  ok("6.6 cada pregunta dice su numero", grepl('data-n="2"', html(output$conversacion$html), fixed = TRUE))
  session$setInputs(copia = list(caracteres = 40, n = 2, conv = S$b1$conv_id, t = 2))
  cp <- copias()
  ok("6.7 copiar de una conversacion: la del servidor (no la que diga el navegador), la pregunta y cuantos caracteres, sin el texto",
     length(cp) == 2L && identical(cp[[2]]$target_id, S$a1$conv_id) && identical(as.integer(cp[[2]]$metadata$preguntas), 2L) &&
     identical(as.integer(cp[[2]]$metadata$caracteres), 40L) && identical(cp[[2]]$metadata$mes, MES) &&
     !grepl("Pregunta", paste(unlist(cp[[2]]), collapse = " ")))
  session$setInputs(copia = list(caracteres = 5, n = 99, t = 3))
  ok("6.8 una pregunta que no es de la conversacion no se registra como suya",
     length(copias()) == 3L && is.na(copias()[[3]]$metadata$preguntas))
  session$setInputs(copia = list(caracteres = "x", n = 1, t = 4)); session$setInputs(copia = list(caracteres = 0, t = 5))
  session$setInputs(copia = list(caracteres = c(3, 4), t = 6))
  ok("6.9 una copia sin caracteres validos no se registra", length(copias()) == 3L)
  session$setInputs(cliente = .T87_CASA_STAFF)
  ok("6.10 la marca de agua sigue al cliente elegido",
     grepl(paste("mouse ·", tr("niveles.asesor_bitacora.cliente_interno")), html(output$marca$html), fixed = TRUE))
  PUEDE(FALSE); session$flushReact()
  session$setInputs(copia = list(caracteres = 9, t = 7))
  ok("6.11 sin el permiso no se registra nada ni queda marca", length(copias()) == 3L && !nzchar(html(output$marca$html)))
}, copias_cada = 0)

# The key lost with nothing reactive to say so, a conversation open: the copy
# asks again (otherwise it would be logged against the open conversation).
LOG <- list(); LLAVE_VIVA <- TRUE
later::with_temp_loop(shiny::testServer(asesor_bitacora_visor_server, args = list(
  puede_leer = function() LLAVE_VIVA, quien = shiny::reactive("mouse"),
  clientes = shiny::reactive(c(Networks = "networks")), activo = shiny::reactive(TRUE), copias_cada = 0), {
  session$flushReact()
  session$setInputs(cliente = "networks", mes = MES)
  session$setInputs(`indice_t-sel` = S$a1$id)
  LLAVE_VIVA <<- FALSE
  session$setInputs(copia = list(caracteres = 9, n = 1, t = 8))
  ok("6.12 sin el permiso en el servidor, con una conversacion abierta: copiar no se registra",
     is.list(session$returned$abierta()) && !length(copias()))
}))

terminar_prueba("test_asesor_bitacora_visor")
