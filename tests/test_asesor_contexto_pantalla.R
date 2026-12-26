# =============================================================================
# tests/test_asesor_contexto_pantalla.R -- Ajustes › «Asesor: notas de
# contexto» (R/settings/settings_asesor_contexto.R, part 1b). In-memory S3.
#   1  the hub's button and the table only with can_edit_asesor_contexto
#      (HD_ARCHIVOS_PERMISO)
#   2  the rows: replaced versions out, an expired approved one reads
#      «vencida», the general note first
#   3  the observer (testServer): a draft is saved for the visited client
#      with its event; a flagged text writes nothing; the author cannot
#      approve; another person approves; reject, withdraw and delete ask
#      first and need their permission; an input sent by hand without
#      permission writes nothing
# Run from project root:  Rscript tests/test_asesor_contexto_pantalla.R
# =============================================================================
cat("=== test_asesor_contexto_pantalla ===\n\n")
source("tests/helpers/asesor_base.R")
suppressMessages(sys.source("R/settings/settings_asesor_contexto.R", envir = globalenv()))
showNotification <- function(...) invisible("id")
assign("asesor_catalogo", function(ctx) list(contrapartes = CONTRAPARTES,
       empresas = data.frame(nombre = character(), iniciales = character(), rfc = character())), envir = globalenv())

ANA  <- usuario_de("finance", user = "ana")
BETO <- usuario_de("admin", user = "beto")
CARLA <- usuario_de("compras", user = "carla")
CID <- "cliente-prueba"
T0 <- as.POSIXct("2026-12-25 18:00", tz = "UTC")

cat("== 1. Boton y tabla ==\n")
ok("1.1 sin permisos: el boton no existe", is.null(asesor_contexto_boton_hub(CARLA)))
ok("1.2 con escribir (finance): el boton existe; solo con aprobar, no",
   grepl("stg_btn_asesor_contexto", as.character(asesor_contexto_boton_hub(ANA)), fixed = TRUE) &&
   is.null(asesor_contexto_boton_hub(usuario_de("analysis", extra = "can_approve_asesor_contexto"))))
ok("1.3 la tabla viaja con el permiso de escribir y no sin el",
   nivel_tabla_permitida_usuario(ANA, "asesor_contexto") &&
   !nivel_tabla_permitida_usuario(usuario_de("analysis"), "asesor_contexto") &&
   !nivel_tabla_permitida_usuario(usuario_de("admin", quita = "can_edit_asesor_contexto"), "asesor_contexto"))

cat("\n== 2. Filas ==\n")
d <- asesor_contexto_proponer(.schema_asesor_contexto(), ANA, "contraparte", "Factura cada semana.", contraparte = CP$nombre[1], ahora = T0)
d <- asesor_contexto_aprobar(d, d$id[1], BETO, ahora = T0)
d <- asesor_contexto_proponer(d, ANA, "contraparte", "Factura cada semana; se provisiona el lunes.", contraparte = CP$nombre[1], ahora = T0)
d <- asesor_contexto_proponer(d, ANA, "general", "Se paga martes y jueves.", ahora = T0)
f <- asesor_contexto_filas(d, T0)
ok("2.1 la aprobada y su borrador se ven; la general primero", nrow(f) == 3L && f$tipo[1] == "general" &&
   setequal(f$estado_vista[f$tipo == "contraparte"], c("aprobada", "borrador")))
f2 <- asesor_contexto_filas(d, T0 + 400 * 86400)
ok("2.2 aprobada pasados 12 meses: «vencida»", "vencida" %in% f2$estado_vista)
d2 <- asesor_contexto_aprobar(d, d$id[2], BETO, ahora = T0)
ok("2.3 la version reemplazada no se ve", nrow(asesor_contexto_filas(d2, T0)) == 2L)

cat("\n== 3. La pantalla ==\n")
FULL <- .s3_key(ASESOR_CONTEXTO_LLAVE, client_id = CID)
tabla_s3 <- function() get0(FULL, envir = .mem, inherits = FALSE)
EVENTOS <- list()
.w_orig <- .s3_write
.s3_write <- function(...) { a <- list(...); EVENTOS[[length(EVENTOS) + 1L]] <<- a$evento; .w_orig(...) }
correr <- function(u, pasos) {
  usuario <- reactiveVal(u)
  shared <- list(usuario = usuario, effective_client_id = function() CID, home_client_id = function() "hd-admin")
  later::with_temp_loop(
    testServer(function(input, output, session) settings_asesor_contexto_observer(input, output, session, shared), {
      session$flushReact()
      pasos(session, usuario)
    }))
}
abrir <- function(s) s$setInputs(stg_btn_asesor_contexto = 1)
elegir <- function(s, id) s$setInputs(`asesor_contexto_t-sel` = id)

q(correr(ANA, function(s, u) {
  abrir(s)
  s$setInputs(actx_nueva = 1)
  s$setInputs(actx_tipo = "contraparte", actx_contraparte = CP$nombre[2], actx_frecuencia = "mensual",
              actx_texto = "Es un mal pagador")
  s$setInputs(actx_guardar = 1)
}))
ok("3.1 texto marcado: no se escribe nada", is.null(tabla_s3()))
q(correr(ANA, function(s, u) {
  abrir(s)
  s$setInputs(actx_nueva = 1)
  s$setInputs(actx_tipo = "contraparte", actx_contraparte = CP$nombre[2], actx_frecuencia = "mensual",
              actx_texto = "Factura el dia 5 de cada mes.")
  s$setInputs(actx_guardar = 1)
}))
x <- tabla_s3()
ok("3.2 borrador guardado en la carpeta del cliente visitado, con su evento (home incluido)",
   is.data.frame(x) && nrow(x) == 1L && x$estado == "borrador" && x$autor == "ana" && x$frecuencia == "mensual" &&
   identical(EVENTOS[[length(EVENTOS)]]$accion, "asesor_contexto_proponer") && identical(EVENTOS[[length(EVENTOS)]]$home, "hd-admin"))
ID1 <- x$id[1]
q(correr(usuario_de("admin", user = "ana"), function(s, u) { abrir(s); elegir(s, ID1); s$setInputs(actx_aprobar = 1) }))
ok("3.3 la autora no aprueba su nota, aunque tenga el permiso", tabla_s3()$estado == "borrador")
q(correr(ANA, function(s, u) { abrir(s); elegir(s, ID1); s$setInputs(actx_aprobar = 1) }))
ok("3.4 sin permiso de aprobar, un clic enviado a mano no escribe", tabla_s3()$estado == "borrador")
q(correr(BETO, function(s, u) { abrir(s); elegir(s, ID1); s$setInputs(actx_aprobar = 1) }))
ok("3.5 otra persona aprueba", tabla_s3()$estado == "aprobada" && tabla_s3()$aprobador == "beto")
q(correr(ANA, function(s, u) { abrir(s); elegir(s, ID1); s$setInputs(actx_retirar = 1) }))
ok("3.6 retirar pide confirmar antes: sin confirmar no cambia", tabla_s3()$estado == "aprobada")
q(correr(ANA, function(s, u) {
  abrir(s); elegir(s, ID1); s$setInputs(actx_retirar = 1); s$setInputs(actx_motivo = "Ya no aplica"); s$setInputs(actx_confirmar_si = 1)
}))
ok("3.7 retirar confirmado: retirada con motivo", tabla_s3()$estado == "retirada" && tabla_s3()$motivo == "Ya no aplica")
q(correr(ANA, function(s, u) { abrir(s); elegir(s, ID1); s$setInputs(actx_borrar = 1); s$setInputs(actx_confirmar_si = 1) }))
ok("3.8 borrar sin permiso de aprobar: no pasa", nzchar(tabla_s3()$texto))
q(correr(BETO, function(s, u) {
  abrir(s); elegir(s, ID1); s$setInputs(actx_borrar = 1); s$setInputs(actx_confirmar_no = 1); s$setInputs(actx_confirmar_si = 1)
}))
ok("3.9 «Cancelar» cierra la confirmacion: el clic siguiente no borra", nzchar(tabla_s3()$texto))
q(correr(BETO, function(s, u) { abrir(s); elegir(s, ID1); s$setInputs(actx_borrar = 1); s$setInputs(actx_confirmar_si = 1) }))
ok("3.10 borrar confirmado por quien aprueba: texto vacio", identical(tabla_s3()$texto, "") && tabla_s3()$estado == "borrada")
n_antes <- length(EVENTOS)
q(correr(CARLA, function(s, u) {
  abrir(s); s$setInputs(actx_nueva = 1)
  s$setInputs(actx_tipo = "general", actx_texto = "Se paga los martes."); s$setInputs(actx_guardar = 1)
}))
ok("3.11 sin ningun permiso: nada se escribe", length(EVENTOS) == n_antes && nrow(tabla_s3()) == 1L)
.s3_write <- .w_orig

terminar_prueba("test_asesor_contexto_pantalla")
