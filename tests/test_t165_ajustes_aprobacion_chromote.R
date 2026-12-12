# =============================================================================
# tests/test_t165_ajustes_aprobacion_chromote.R
# T165 §4 and §5 in a real headless Chrome at Luis's screen (1293 x 632 CSS
# px), over tests/helpers/ajustes_aprobacion_fixture_app.R (the real Empresas
# module and its «Configuración del Grupo» card, in-memory S3):
#   §4  the card says who may approve: nobody -> a warning and the box cannot
#       be ticked; one -> a warning with the name; two -> who they are.
#   §5  approvals on with 4 waiting: unticking and Guardar asks first (how
#       many, how much, what stays), S3 does not change until «Apagar»;
#       Cancelar leaves it on; «Apagar» turns it off and Actividad says
#       "con 4 pendientes". The dialog fits the screen.
# Chromote needs the machine's turn (shared rule 28).
# Run from project root:  Rscript tests/test_t165_ajustes_aprobacion_chromote.R
# =============================================================================
cat("=== test_t165_ajustes_aprobacion_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
capturas <- Sys.getenv("REQ_CAPTURAS", "")
PUERTO <- 38988L
app <- NULL; b <- NULL
cerrar_todo <- function() { try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app); b <<- NULL; app <<- NULL }
on.exit(cerrar_todo(), add = TRUE)
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
espera <- function(cond, timeout_s = 15)
  poll_until(function() isTRUE(tryCatch(cond(), error = function(e) FALSE)), timeout_s = timeout_s, interval_s = 0.2)
foto <- function(nombre) if (nzchar(capturas)) {
  dir.create(capturas, showWarnings = FALSE, recursive = TRUE)
  invisible(b$screenshot(file.path(capturas, nombre), show = FALSE))
}
sin_scroll_h <- function() ev("document.documentElement.scrollWidth <= document.documentElement.clientWidth + 1 && document.body.scrollWidth <= document.body.clientWidth + 1")
modal_abierto <- function() isTRUE(ev("!!document.querySelector('.modal.show')"))
tarjeta <- function() ev("(document.getElementById('emp-group_config_section')||{innerText:''}).innerText")
casilla <- function() ev("(function(){ var c = document.getElementById('emp-req_aprobacion_input'); return c ? {checked: c.checked, disabled: c.disabled} : null; })()")
s3 <- function() ev("document.getElementById('s3').innerText")
registro <- function() ev("document.getElementById('registro').innerText")
clic <- function(id) ev(sprintf("(function(){ var x = document.getElementById('%s'); if (!x) return 0; x.click(); return 1; })()", id))

# One app per case (AJ_* in tests/helpers/ajustes_aprobacion_fixture_app.R), until the card shows the box.
abrir_app <- function(env) {
  cerrar_todo()
  app <<- tryCatch(start_bg_app(sprintf('Sys.setenv(%s); setwd("%s"); source("tests/helpers/ajustes_aprobacion_fixture_app.R")$value',
                                        env, repo), PUERTO, timeout_s = 120), error = function(e) { message(conditionMessage(e)); NULL })
  if (is.null(app)) return(FALSE)
  b <<- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PUERTO), wait_ = TRUE))
  espera(function() !is.null(casilla()) && grepl("req_aprobacion=", s3(), fixed = TRUE), 90)
}

# ── §4 ───────────────────────────────────────────────────────────────────────
ok("0 nadie aprueba: la app arranca con la tarjeta de configuración", abrir_app('AJ_APROBADORES = "0"'))
ok("1 nadie aprueba: la tarjeta avisa y la casilla no se puede marcar", local({
  t <- tarjeta(); c <- casilla()
  grepl("Nadie puede aprobar todavía", t, fixed = TRUE) && isTRUE(c$disabled) && !isTRUE(c$checked)
}))
ev("(document.getElementById('emp-req_aprobacion_input')||document.body).scrollIntoView({block: 'center'})")
Sys.sleep(0.3); foto("t165_ajustes_nadie.png")
ok("2 nadie aprueba, 1293 x 632: sin scroll horizontal", sin_scroll_h())

ok("3 una persona aprueba: la tarjeta lo avisa con su nombre y la casilla sí se marca", abrir_app('AJ_APROBADORES = "1"') && local({
  t <- tarjeta(); c <- casilla()
  grepl("Solo Ana Jefa puede aprobar", t, fixed = TRUE) && !isTRUE(c$disabled)
}))

# ── §5 ───────────────────────────────────────────────────────────────────────
ok("4 dos aprueban y está encendida con 4 esperando: la tarjeta dice quiénes", abrir_app('AJ_APROBADORES = "2", AJ_ENCENDIDA = "1", AJ_PENDIENTES = "1"') && local({
  t <- tarjeta(); c <- casilla()
  grepl("Pueden aprobar 2 personas", t, fixed = TRUE) && grepl("Ana Jefa", t, fixed = TRUE) && grepl("dani", t, fixed = TRUE) &&
    isTRUE(c$checked) && !isTRUE(c$disabled) && grepl("req_aprobacion=TRUE", s3(), fixed = TRUE)
}))
ok("5 desmarcar y Guardar pide confirmar: cuántas, cuánto y qué pasa; S3 sigue encendida", local({
  clic("emp-req_aprobacion_input"); espera(function() identical(casilla()$checked, FALSE), 5)
  clic("emp-btn_save_group_config")
  espera(modal_abierto, 15) && local({
    x <- ev("document.querySelector('.modal.show').innerText")
    grepl("¿Apagar la aprobación de requisiciones?", x, fixed = TRUE) && grepl("4 requisiciones esperan aprobación", x, fixed = TRUE) &&
      grepl("MXN", x, fixed = TRUE) && grepl("USD", x, fixed = TRUE) && grepl("Las decisiones ya tomadas se conservan", x, fixed = TRUE)
  }) && grepl("req_aprobacion=TRUE", s3(), fixed = TRUE) && !grepl("guardar_config_grupo", registro(), fixed = TRUE)
}))
Sys.sleep(0.4); foto("t165_ajustes_apagar.png")
ok("6 la confirmación cabe en 1293 x 632: sus botones se ven sin desplazar y sin scroll horizontal", local({
  abajo <- ev("(function(){ var f = document.querySelector('.modal.show .modal-footer'); return f ? f.getBoundingClientRect().bottom : 9999; })()")
  isTRUE(abajo <= 632) && isTRUE(ev("!!document.getElementById('emp-req_apagar_confirmar')")) && sin_scroll_h()
}))
ok("7 Cancelar cierra sin apagar: S3 sigue encendida y Actividad no registra nada", local({
  ev("(function(){ var c = Array.from(document.querySelectorAll('.modal.show .modal-footer button')).find(function(x){ return x.id !== 'emp-req_apagar_confirmar'; }); if (c) c.click(); })()")
  espera(function() !modal_abierto(), 10) && { Sys.sleep(1); TRUE } &&
    grepl("req_aprobacion=TRUE", s3(), fixed = TRUE) && !grepl("guardar_config_grupo", registro(), fixed = TRUE)
}))
ok("8 Guardar otra vez vuelve a preguntar; «Apagar» la apaga y Actividad dice «con 4 pendientes»", local({
  clic("emp-btn_save_group_config")
  espera(modal_abierto, 15) && { clic("emp-req_apagar_confirmar"); TRUE } &&
    espera(function() !modal_abierto() && grepl("req_aprobacion=FALSE", s3(), fixed = TRUE), 15) &&
    espera(function() grepl("con 4 pendientes", registro(), fixed = TRUE), 10) &&
    grepl("periodos=1", s3(), fixed = TRUE)   # the period it was on (since 2026-12-01) is closed now
}))
ok("9 1293 x 632 después de apagar: sin scroll horizontal", sin_scroll_h())
cerrar_todo()

cat(sprintf("
=== results: %d passed, %d failed ===
", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
