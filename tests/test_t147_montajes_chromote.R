# =============================================================================
# tests/test_t147_montajes_chromote.R
# T147: the controls of Proveedores that write (＋ Nuevo proveedor, the
# Importar Excel tab, the bar's Inactivar selección) are born hidden and only
# the server, with can_manage_proveedores, shows them. In a real headless
# Chrome at 1293x632, against tests/helpers/proveedores_fixture_app.R, for
# each way the UI can reach the page:
#   estático  the UI in the page from the start (before Shiny connects: the
#             case the fixture always had, where ui_pintada was never sent);
#   render    the UI from renderUI once connected, as Ajustes draws it;
#   bloqueo   ui_pintada never reaches the server (the server never answers).
# Without the permission nothing that writes shows in any of them; with it,
# everything shows when the server answers, and nothing when it can't (it
# fails closed, visibly).
#
# Run from project root:  Rscript tests/test_t147_montajes_chromote.R
# =============================================================================
cat("=== test_t147_montajes_chromote ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
PORT <- 38147L
CAT <- "prov_mod-catalogo-hdt"

caso <- function(nombre, permiso, montaje, bloqueo, espera_visible) {
  env <- sprintf('Sys.setenv(PROV_SIN_PERMISO = "%s", PROV_MONTAJE = "%s", PROV_BLOQUEAR_PINTADA = "%s"); setwd("%s"); source("tests/helpers/proveedores_fixture_app.R")$value',
                 if (permiso) "" else "1", montaje, if (bloqueo) "1" else "", repo)
  app <- tryCatch(start_bg_app(env, PORT, timeout_s = 90), error = function(e) { message(conditionMessage(e)); NULL })
  b <- NULL
  on.exit({ try(if (!is.null(b)) b$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)
  if (is.null(app)) { ok(paste(nombre, "· app started"), FALSE); return(invisible()) }
  b <- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  ev <- function(js) {
    r <- b$Runtime$evaluate(js, returnByValue = TRUE)
    if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
    r$result$value
  }
  visible <- function(js_el) isTRUE(ev(sprintf("(function(){ var e = %s; return !!e && e.offsetParent !== null && getComputedStyle(e).display !== 'none'; })()", js_el)))
  invisible(b$Page$navigate(sprintf("http://127.0.0.1:%d", PORT), wait_ = TRUE))
  carga <- poll_until(function() isTRUE(tryCatch(length(unlist(ev(sprintf("HDT.estado('%s').visibles", CAT)))) == 4L,
                                                  error = function(e) FALSE)), timeout_s = 60)
  ok(paste(nombre, "· the catalog loads (4 rows)"), carga)
  # Select a row (the bar shows on a selection), then give the server time to answer.
  invisible(ev(sprintf("HDT.fila('%s', 'p-acme').children[0].click(); 0", CAT)))
  Sys.sleep(2)
  vis <- c(nuevo    = visible("document.getElementById('prov_mod-cat_new')"),
           importar = visible("document.querySelector(\"#prov_mod-prov_tabs a[data-value='importar']\")"),
           barra    = visible(sprintf("document.querySelector('#%s .hdt-acciones')", CAT)))
  lectura <- visible("document.querySelector(\"#prov_mod-prov_tabs a[data-value='inactivos']\")") &&
    visible(sprintf("document.querySelector('#%s .hdt-excel')", CAT))
  cat(sprintf("  %s: nuevo=%s importar=%s barra=%s\n", nombre, vis[["nuevo"]], vis[["importar"]], vis[["barra"]]))
  ok(sprintf("%s · ＋ Nuevo proveedor, Importar Excel and Inactivar selección %s", nombre,
             if (espera_visible) "show" else "stay hidden"),
     if (espera_visible) all(vis) else !any(vis))
  ok(paste(nombre, "· reading stays: Inactivos and the Excel export"), lectura)
  invisible()
}

caso("sin permiso · estático", permiso = FALSE, montaje = "", bloqueo = FALSE, espera_visible = FALSE)
caso("sin permiso · render",   permiso = FALSE, montaje = "render", bloqueo = FALSE, espera_visible = FALSE)
caso("sin permiso · bloqueo",  permiso = FALSE, montaje = "", bloqueo = TRUE, espera_visible = FALSE)
caso("con permiso · estático", permiso = TRUE,  montaje = "", bloqueo = FALSE, espera_visible = TRUE)
caso("con permiso · render",   permiso = TRUE,  montaje = "render", bloqueo = FALSE, espera_visible = TRUE)
caso("con permiso · bloqueo (falla cerrado, a la vista)", permiso = TRUE, montaje = "", bloqueo = TRUE, espera_visible = FALSE)

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
quit(status = if (.fail) 1L else 0L)
