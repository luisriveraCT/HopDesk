# =============================================================================
# tests/test_reporte_menu_unico.R  (D2, PROPUESTA_espacio_y_finura.md, Prioridad 4.4)
# One ☰ in the whole app. The Reporte used to hide the band and draw its own
# round ☰ floating at the bottom right; now it keeps the band (with the ☰, and
# on a phone the ⋯ of www/hd_barra_movil.js) and its actions are a strip under
# the band, where the other tabs have their control bar. Static checks:
#   - no floating button left (no fab_* id, no .rpt-fab-* class);
#   - app.R no longer hides nav.navbar on RPT, nor shows a fab;
#   - the strip: every button labelled from the dictionary (title + aria-label),
#     the same actions as before (back, zoom -/+, full screen, settings);
#   - the report's page (.build_report_html) is not touched: what prints and
#     what the PDF holds is that page, so they stay as they were;
#   - colours by role only (no hex, no palette names) in the new CSS.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_reporte_menu_unico.R
# =============================================================================
cat("=== test_reporte_menu_unico ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
leer <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
mod <- leer("R/reporte_module.R")
app <- leer("app.R")

suppressPackageStartupMessages({ library(shiny); library(htmltools) })
source("R/i18n.R")
es <- jsonlite::fromJSON("www/i18n/es.json")
ui_txt <- regmatches(mod, regexpr("(?s)reporteUI <- function\\(id\\).*?\n}\n", mod, perl = TRUE))
ok("reporteUI is found", length(ui_txt) == 1L)
env <- new.env(); sys.source("R/zona.R", envir = env); sys.source("R/reporte_module.R", envir = env)
html <- as.character(env$reporteUI("rpt"))

ok("no floating button is left (no fab_* id, no .rpt-fab-*)",
   !grepl("fab_(root|main|back|zoom|fullscreen|settings|lines|x)\\b", mod) && !grepl("rpt-fab-", mod) &&
     !grepl("rpt-fab_root", html))
ok("app.R no longer hides the band on the Reporte, nor shows a fab",
   !grepl("navbar\\.style\\.display\\s*=\\s*\\(val === 'RPT'\\)", app) && !grepl("fab_root", app) &&
     grepl("rptWrap\\.style\\.display = \\(val === 'RPT'\\) \\? 'block' : 'none'", app, fixed = FALSE))

acciones <- c(act_volver = "tablas.reporte.ui.volver", act_alejar = "tablas.reporte.ui.alejar",
              act_acercar = "tablas.reporte.ui.acercar", act_completa = "tablas.reporte.ui.pantalla_completa",
              act_config = "tablas.reporte.ui.configuracion")
for (id in names(acciones)) {
  clave <- acciones[[id]]
  pat <- sprintf('<button[^>]*id="rpt-%s"[^>]*>', id)
  b <- regmatches(html, regexpr(pat, html, perl = TRUE))
  ok(sprintf("the strip has %s, labelled «%s» (title and aria-label from %s)", id, es[[clave]], clave),
     length(b) == 1L && grepl(sprintf('title="%s"', es[[clave]]), b, fixed = TRUE) &&
       grepl(sprintf('aria-label="%s"', es[[clave]]), b, fixed = TRUE) && grepl('type="button"', b, fixed = TRUE))
}
ok("the strip is a toolbar named from the dictionary, inside the report's wrapper, above the viewer",
   grepl(sprintf('id="rpt-rpt_barra" class="rpt-barra" role="toolbar" aria-label="%s"', es[["tablas.reporte.ui.acciones"]]), html, fixed = TRUE) &&
     regexpr("rpt-rpt_main_wrap", html) < regexpr("rpt-rpt_barra", html) &&
     regexpr("rpt-rpt_barra", html) < regexpr("rpt-report_viewer", html))
ok("the wrapper starts under the band (--hd-barra-alto), the settings panel too",
   grepl(".rpt-wrap { top:var(--hd-barra-alto) !important; }", mod, fixed = TRUE) &&
     grepl("top:var(--hd-barra-alto);right:-340px", mod, fixed = TRUE))
ok("the viewer fills what is left (no 100vh: it would run under the bottom edge)",
   !grepl("height:100vh", regmatches(mod, regexpr("(?s)output\\$report_viewer <- renderUI.*?\n    \\}\\)", mod, perl = TRUE))))
ok("the JS answers the strip's ids, and nothing toggles a fab any more",
   all(vapply(names(acciones), function(id) grepl(sprintf('NS + "%s"', id), mod, fixed = TRUE), logical(1))) &&
     !grepl("toggleFab|closeFab|fabOpen", mod))

ok("printed from the browser (Imprimir) on the Reporte: the band, the strip and the settings panel stay off the page, the report from the top",
   grepl("@media print {", mod, fixed = TRUE) &&
     grepl("body:has(.rpt-wrap[style*='display: block']) nav.navbar,", mod, fixed = TRUE) &&
     grepl(".rpt-barra, .rpt-settings-panel { display:none !important; }", mod, fixed = TRUE) &&
     grepl(".rpt-wrap { top:0 !important; }", mod, fixed = TRUE))
# The report's page untouched (what prints, what the PDF holds). Checked on
# THIS change's own diff (its commits, 2fa656dd^..3c34d5f8), not against a
# base: the Reporte keeps changing in other branches (the theme's background,
# the seal, the icons...), and those are not this change's to judge. Every
# hunk it made in R/reporte_module.R is inside reporteUI, or is the dead
# fab_back_click observer it took out, or the viewer's height (100vh -> 100%).
MIO_DESDE <- Sys.getenv("RPT_MIO_DESDE", "2fa656dd^"); MIO_HASTA <- Sys.getenv("RPT_MIO_HASTA", "3c34d5f8")
hay <- function(ref) identical(suppressWarnings(system2("git", c("rev-parse", "--verify", "-q", paste0(ref, "^{commit}")), stdout = FALSE, stderr = FALSE)), 0L)
if (!hay(MIO_DESDE) || !hay(MIO_HASTA)) {
  cat(sprintf(" SKIP: the change's commits (%s..%s) are not in this history; the report-page check needs them.\n", MIO_DESDE, MIO_HASTA))
} else {
  df <- tempfile(fileext = ".diff")
  system2("git", c("-c", "core.quotepath=off", "diff", "-U0", MIO_DESDE, MIO_HASTA, "--", "R/reporte_module.R"), stdout = df)
  d <- readLines(df, warn = FALSE, encoding = "UTF-8")
  ant_f <- tempfile(fileext = ".R"); system2("git", c("show", sprintf("%s:R/reporte_module.R", MIO_DESDE)), stdout = ant_f)
  ant <- readLines(ant_f, warn = FALSE, encoding = "UTF-8")
  ui_ini <- grep("^reporteUI <- function\\(id\\)", ant)[1]; ui_fin <- grep("^# Helper: first day of current month", ant)[1] - 1L
  cab <- grep("^@@ ", d)
  fuera <- character()
  for (k in seq_along(cab)) {
    a <- as.integer(sub("^@@ -([0-9]+).*$", "\\1", d[cab[k]]))
    cuerpo <- d[seq.int(cab[k] + 1L, if (k < length(cab)) cab[k + 1L] - 1L else length(d))]
    cuerpo <- cuerpo[grepl("^[-+]", cuerpo)]
    if (a >= ui_ini && a <= ui_fin) next
    permitido <- grepl("fab_back_click|FAB back button|shiny::updateNavbarPage\\(|session = shiny::getDefaultReactiveDomain\\(\\),|inputId = \"nav\", selected = \"BNC\"|^[-+]\\s*\\)$|^[-+]\\s*\\}, ignoreInit = TRUE\\)$|^[-+]\\s*$|height:100(vh|%);", cuerpo)
    if (!all(permitido)) fuera <- c(fuera, d[cab[k]])
  }
  ok(sprintf("this change (%s..%s) touched the module only inside reporteUI, the dead fab_back_click observer and the viewer's height (%d hunks; outside that: %s): the report's page, its print and its PDF are untouched",
             MIO_DESDE, MIO_HASTA, length(cab), if (length(fuera)) paste(fuera, collapse = " ") else "none"),
     length(cab) > 5L && !is.na(ui_ini) && !is.na(ui_fin) && !length(fuera))
}

# Colours by role only.
css <- regmatches(ui_txt, regexpr('(?s)tags\\$style\\(HTML\\(".*?"\\)\\)', ui_txt, perl = TRUE))
temas <- leer("www/hd_temas.css")
paleta_blk <- regmatches(temas, regexpr("(?s):root\\s*\\{[^}]*", temas, perl = TRUE))
paleta <- unique(regmatches(paleta_blk, gregexpr("--hd-[a-z0-9-]+(?=\\s*:)", paleta_blk, perl = TRUE))[[1]])
usadas <- unique(regmatches(css, gregexpr("--hd-[a-z0-9-]+", css))[[1]])
ok(sprintf("the strip's CSS: no hex, no palette name (%d palette names known)", length(paleta)),
   length(css) == 1L && !grepl("#[0-9a-fA-F]{3,8}\\b", css) && !any(usadas %in% setdiff(paleta, "--hd-barra-alto")))
definidas <- unique(regmatches(paste(temas, leer("R/ui_components.R"), leer("www/hd_clasico_legado.css")),
                               gregexpr("--hd-[a-z0-9-]+(?=\\s*:)", paste(temas, leer("R/ui_components.R"), leer("www/hd_clasico_legado.css")), perl = TRUE))[[1]])
ok(sprintf("every var the strip uses is defined (%s)", paste(setdiff(usadas, definidas), collapse = ", ")),
   all(usadas %in% definidas))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
