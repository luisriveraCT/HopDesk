# =============================================================================
# tests/helpers/t145_fixture_app.R
# The page-wide scripts of the app (app_styles() + app_scripts(): the ☰
# menu, the Grupo dropdown, the snapshot tooltip and the calendar pickers'
# outside click) on a small navbar page with one of each target, and no
# server work. For tests/test_t145_hdcerca_chromote.R.
#
# T145_RAIZ: the checkout whose R/ui_components.R to use (default: this one),
# for the counter-test on a checkout without hdCerca().
# =============================================================================
library(shiny)
raiz <- normalizePath(Sys.getenv("T145_RAIZ", "."), winslash = "/")
assign("%||%", function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x,
       envir = globalenv())
.i18n_dir <- file.path(raiz, "www", "i18n")
source(file.path(raiz, "R/i18n.R"))
for (e in parse(file.path(raiz, "R/ui_components.R"), keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]]) %in% c("app_styles", "app_scripts", "barra_menu_ui", "hd_cerca_ui"))
    eval(e, globalenv())

ui <- bslib::page_navbar(
  title = "HopDesk", id = "nav",
  header = tagList(shinyjs::useShinyjs(), app_styles(), app_scripts()),
  bslib::nav_panel("Uno", value = "UNO",
    div(class = "p-3",
      tags$span(id = "texto-suelto", "Texto suelto para un nodo de texto"),
      tags$span(class = "emp-tooltip-wrap", id = "tip-wrap", "NTS",
                tags$span(class = "emp-tooltip", "Networks Trucking")),
      tags$span(class = "cal-period-label", id = "cal-label", "Noviembre"))),
  bslib::nav_panel("Dos", value = "DOS", div(class = "p-3", "Segunda")),
  bslib::nav_menu("Grupo", value = "GRUPO",
    bslib::nav_panel("Tres", value = "TRES", div(class = "p-3", "Tercera")))
)
shinyApp(ui, function(input, output, session) invisible(NULL))
