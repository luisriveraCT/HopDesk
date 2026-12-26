# =============================================================================
# tests/helpers/asesor_staff_fixture_app.R
# The Staff advisor's bubble (the real asesorStaffUI/asesorStaffServer of
# R/asesor_staff_module.R and the shared side panel) over a fake session,
# without S3 and without the network: in-memory S3, a fake Staff key
# (sk-ant-STAFF-PRUEBA-NO-REAL), the dev bucket's name. Nothing is ever
# sent: the test only opens, hides and moves.
#   - two tabs («uno», «dos») to switch between;
#   - #saltar / #volver set and clear the jump (shared$jump_client_id);
#   - a second, closable panel «otro» (hidden at start: its own bubble), so
#     the Staff bubble can be seen going first;
#   - ?cliente=1: the same page for a CLIENT user (no staff): the Staff
#     advisor must not reach the browser at all.
# =============================================================================
library(shiny)
source("tests/helpers/s3_memoria.R")
source("tests/helpers/aislar_global.R")
Sys.unsetenv("HOPDESK_PRODUCTION")
source("tests/helpers/cargar_r.R")
suppressWarnings(suppressMessages(cargar_r(".", renv = globalenv())))
assign(".i18n_dir", file.path(getwd(), "www", "i18n"), envir = globalenv())
Sys.setenv(S3_BUCKET = "antiguedad-rds-dev", ANTHROPIC_API_KEY_STAFF = "sk-ant-STAFF-PRUEBA-NO-REAL")

usuario_falso <- function(user, is_staff) list(user = user, name = user, tier = nivel_tope(), tier_real = nivel_tope(),
                                               is_staff = is_staff, permisos = as.list(permisos_resueltos(nivel_tope())))

ui <- bslib::page_fluid(
  theme = bslib::bs_theme(version = 5),
  panel_lateral_base(),
  shiny::tabsetPanel(id = "tabs",
    shiny::tabPanel("Uno", value = "uno", shiny::p(id = "contenido_uno", "Pestaña uno")),
    shiny::tabPanel("Dos", value = "dos", shiny::p(id = "contenido_dos", "Pestaña dos"))),
  shiny::actionButton("saltar", "Saltar"), shiny::actionButton("volver", "Volver"),
  shiny::tags$button(id = "abrir_otro", type = "button", class = "btn btn-secondary", onclick = panel_lateral_abrir_js("otro"), "Otro"),
  panel_lateral("otro", "der", "Otro", "sticky-note", shiny::p("Otro panel")),
  asesorStaffUI("ase_staff"))

server <- function(input, output, session) {
  q <- shiny::isolate(shiny::parseQueryString(session$clientData$url_search))
  u <- if (identical(q$cliente, "1")) usuario_falso("cli", FALSE) else usuario_falso("mouse", TRUE)
  salto <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$saltar, salto("networks"))
  shiny::observeEvent(input$volver, salto(NULL))
  shared <- list(usuario = shiny::reactive(u), jump_client_id = salto, home_client_id = shiny::reactive("hd-staff"),
                 effective_client_id = shiny::reactive(salto() %||% "hd-staff"))
  asesorStaffServer("ase_staff", shared, tz = shiny::reactive("America/Mexico_City"))
}

shinyApp(ui, server)
