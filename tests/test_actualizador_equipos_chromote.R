# =============================================================================
# tests/test_actualizador_equipos_chromote.R
# Actualizador FASE 2, in the browser: the «Actualizador local» card of
# Usuarios with its table of activated machines (hd_table
# "equipos_actualizador") and «Revocar». A small app with the card alone, an
# in-memory store (R/actualizador.R's almacen) and stand-ins for puede() and
# log_action(): no S3, no login, aws.s3 never patched.
#   E1  the two machines show, with Modo («Servidor (VPS)» from the last
#       report, «—» without one) and Estado
#   E2  the already revoked machine has no ⊘; the active one has it
#   E3  ⊘ asks in the table's bar; Confirmar revokes that machine only
#       (revocados.json in the store) and writes one Actividad line
#   E4  after revoking, the row says «Revocado» and its ⊘ is gone
#   E5  a user without can_download_updater: no card, no table
# Run from the repo root:  Rscript tests/test_actualizador_equipos_chromote.R
# =============================================================================
cat("=== test_actualizador_equipos_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
CAPTURAS <- Sys.getenv("ACT_CAPTURAS", "")
app <- NULL; b <- NULL
on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)

APP <- function(dev) sprintf('
setwd(%s)
suppressPackageStartupMessages(library(shiny))
`%%||%%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
for (f in c("R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/monedas.R", "R/hd_columnas.R", "R/hd_table.R",
            "R/ui_components.R", "R/erp_connector_registry.R", "R/actualizador.R")) suppressMessages(source(f))
assign(".i18n_dir", file.path(getwd(), "www", "i18n"), envir = globalenv())
# The app code runs in its own environment; R/actualizador.R looks these up in the global one.
assign("puede", function(u, clave) identical(clave, "can_download_updater") && isTRUE(u$dev), envir = globalenv())
assign("LOGS", character(), envir = globalenv())
assign("log_action", function(user, module, action, description, target_id = NULL, ...)
  assign("LOGS", c(get("LOGS", envir = globalenv()), paste(action, target_id)), envir = globalenv()), envir = globalenv())
m <- new.env(parent = emptyenv())
hay <- function(k) exists(k, envir = m, inherits = FALSE)
al <- list(get = function(k) if (hay(k)) get(k, envir = m) else NULL,
           put = function(k, t) { assign(k, t, envir = m); invisible(TRUE) },
           existe = function(k) hay(k),
           leer = function(k) if (hay(k)) list(estado = TRUE, texto = get(k, envir = m), etag = "v") else list(estado = FALSE, texto = NULL, etag = NA_character_),
           put_si = function(k, t, etag) { assign(k, t, envir = m); invisible(TRUE) },
           listar = function(p, despues_de = NULL) { k <- sort(ls(m, all.names = TRUE)); k[startsWith(k, p)] })
eq <- function(id, usuario, nombre) al$put(sprintf("networks/erp_entrante/_equipos/%%s.json", id), .act_json(list(
  id_equipo = id, usuario = usuario, alta = "2026-12-22T18:00:00Z", huella = list(nombre_equipo = nombre, usuario_windows = "hopdesk-actualizador"))))
eq("eq_00000000000000a1", "ana", "VPS-CLIENTE"); eq("eq_00000000000000b2", "beto", "LAPTOP-BETO")
al$put("networks/erp_entrante/eq_00000000000000a1/20261223T100000Z_aaaaaa_reporte.json", .act_json(list(modo_tarea = "servidor")))
al$put("networks/actualizador/revocados.json", .act_json(list(equipos = I("eq_00000000000000b2"), usuarios = I(character(0)))))
ui <- fluidPage(hd_table_deps(), actualizador_ui("act"), pre(id = "eco", textOutput("eco_txt")))
server <- function(input, output, session) {
  u <- list(user = "dev", dev = %s)
  actualizador_server("act", shared = list(usuario = reactive(u), home_client_id = function() "networks"),
                      client_id = reactive("networks"), almacen = al)
  output$eco_txt <- renderText({ invalidateLater(500)
    jsonlite::toJSON(list(rev = I(actualizador_revocados("networks", al)$equipos), logs = I(get("LOGS", envir = globalenv()))), auto_unbox = TRUE) })
}
shinyApp(ui, server)
', deparse(repo), if (dev) "TRUE" else "FALSE")

abrir <- function(dev) {
  try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app)
  PORT <- httpuv::randomPort()
  app <<- start_bg_app(APP(dev), PORT, timeout_s = 90)
  b <<- new_chromote_session()
  b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE)
  b$Page$navigate(sprintf("http://127.0.0.1:%d/", PORT)); b$Page$loadEventFired(wait_ = TRUE)
}
ev <- function(js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
espera <- function(f, s = 20) poll_until(function() isTRUE(tryCatch(f(), error = function(e) FALSE)), timeout_s = s)
raton <- function(tipo, p, botones = 0L)
  b$Input$dispatchMouseEvent(type = tipo, x = p[[1]], y = p[[2]], button = if (tipo == "mouseMoved" && !botones) "none" else "left",
                             buttons = botones, clickCount = 1L)
clic <- function(js_el) {
  p <- ev(sprintf("(function(){ var e = %s; e.scrollIntoView({block:'center', behavior:'instant'});
    var r = e.getBoundingClientRect(); return [r.left + r.width/2, r.top + r.height/2]; })()", js_el))
  raton("mouseMoved", p); raton("mousePressed", p, 1L); raton("mouseReleased", p); Sys.sleep(0.4)
}
TABLA <- "act-equipos-hdt"
vis <- function() unlist(ev(sprintf("(HDT.estado('%s') || {}).visibles", TABLA)))
boton <- function(fila) sprintf("HDT.fila('%s', '%s').querySelector('button[data-accion=\"revocar\"]')", TABLA, fila)
tiene_boton <- function(fila) isTRUE(ev(sprintf("!!(HDT.fila('%s', '%s') && %s)", TABLA, fila, boton(fila))))
texto_fila <- function(fila) ev(sprintf("(HDT.fila('%s', '%s') || {}).textContent || ''", TABLA, fila))
eco <- function() { t <- trimws(ev("(document.getElementById('eco_txt') || {}).textContent || ''"))
  if (nzchar(t)) jsonlite::fromJSON(t) else list() }
captura <- function(n) if (nzchar(CAPTURAS)) { dir.create(CAPTURAS, showWarnings = FALSE, recursive = TRUE); b$screenshot(file.path(CAPTURAS, n), show = FALSE) }
A1 <- "eq_00000000000000a1"; B2 <- "eq_00000000000000b2"

ok("la app de prueba arranca (usuario con can_download_updater)", { abrir(TRUE); TRUE })
ok("E1 la tabla muestra los 2 equipos", espera(function() setequal(vis(), c(A1, B2)), 60))
ok("E1 Modo: «Servidor (VPS)» del último reporte; «—» sin reporte; Estado activo / revocado",
   grepl("Servidor (VPS)", texto_fila(A1), fixed = TRUE) && grepl("Activo", texto_fila(A1), fixed = TRUE) &&
   grepl("—", texto_fila(B2), fixed = TRUE) && grepl("Revocado", texto_fila(B2), fixed = TRUE))
ok("E2 el equipo ya revocado no tiene ⊘; el activo sí", tiene_boton(A1) && !tiene_boton(B2))
captura("E1_equipos.png")
clic(boton(A1))
ok("E3 ⊘ pide confirmar en la barra de la tabla, y todavía no revoca",
   espera(function() isTRUE(ev(sprintf("!!document.querySelector('#%s .hdt-confirmar-si')", TABLA)))) &&
   !(A1 %in% eco()$rev))
captura("E3_confirmar.png")
clic(sprintf("document.querySelector('#%s .hdt-confirmar-si')", TABLA))
ok("E3 Confirmar revoca solo ese equipo y deja una línea de Actividad",
   espera(function() setequal(eco()$rev, c(B2, A1))) && identical(eco()$logs, paste("revocar", A1)))
ok("E4 la fila dice «Revocado» y ya no tiene ⊘",
   espera(function() grepl("Revocado", texto_fila(A1), fixed = TRUE) && !tiene_boton(A1)))
captura("E4_revocado.png")

ok("la app de prueba arranca (usuario SIN can_download_updater)", { abrir(FALSE); TRUE })
Sys.sleep(3)
ok("E5 sin el permiso: ni la tarjeta ni la tabla",
   !isTRUE(ev(sprintf("!!document.getElementById('%s')", TABLA))) && !isTRUE(ev("!!document.querySelector('#act-descargar')")))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail) 1L else 0L)
