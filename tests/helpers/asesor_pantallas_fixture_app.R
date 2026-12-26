# =============================================================================
# tests/helpers/asesor_pantallas_fixture_app.R
# The advisor's two screens with their real code, over the in-memory S3 of
# tests/helpers/s3_memoria.R (only in this app's own R process) and the
# synthetic data of tests/helpers/asesor_base.R (client "networks"):
#   FX_PANTALLA = notas  Ajustes › «Asesor: notas»: the hub's button and
#                        #settings_panel, as the gear opens them. #quien
#                        switches the user: ana (Finanzas: writes notes) or
#                        beto (Admin: approves them).
#   FX_PANTALLA = visor  Usuarios › «Bitácora del asesor», seeded with two
#                        conversations of "networks" (A: two questions, one
#                        with markup in it; B: one) and one of hd-admin.
#                        Each copy is logged at once (copias_cada = 0).
#   FX_PANTALLA = temporal  the same screen and log for beto, without the
#                        key, under an 8 h temporary access to "networks"
#                        (part 3c).
# Every log row's action is listed in #registro. FX_RAIZ: the checkout whose
# R/ and www/ to use (default: this one).
# =============================================================================
raiz <- normalizePath(Sys.getenv("FX_RAIZ", "."), winslash = "/")
setwd(raiz)
source("tests/helpers/asesor_base.R")
suppressMessages(sys.source("R/settings/settings_asesor_contexto.R", envir = globalenv()))
# The app reads data/ from its own folder; the harness runs the server from
# a temporary one (shinyAppFile): the terms are read now, from the repo.
invisible(asesor_contexto_terminos())
Sys.setenv(S3_BUCKET = "antiguedad-rds-dev")
PANTALLA <- Sys.getenv("FX_PANTALLA", "notas")

registro <- shiny::reactiveVal(character())
assign("log_action", function(user, module, action, ...) {
  shiny::isolate(registro(c(registro(), action))); invisible(NULL) }, envir = globalenv())

USUARIOS <- list(ana = usuario_de("finance", user = "ana"), beto = usuario_de("admin", user = "beto"))
r_ <- function(x) shiny::reactive(x)

# The seeded log (FX_PANTALLA = visor).
if (PANTALLA %in% c("visor", "temporal")) local({
  pregunta <- function(cid, conv, texto, respuesta, modelo, usuario = "ana") {
    conv$pantalla <- c(conv$pantalla, list(list(rol = "usuario", texto = texto, tabs = NULL)))
    asesor_abrir_pregunta(conv, paste("codificada:", texto), Sys.Date())
    conv$pregunta$usd <- 0.0123
    conv$mensajes[[length(conv$mensajes) + 1L]] <- list(role = "assistant", content = list(list(type = "text", text = modelo)))
    api <- asesor_bitacora_api(conv)
    conv$pantalla <- c(conv$pantalla, list(list(rol = "asesor", texto = respuesta, tabs = NULL)))
    asesor_bitacora_guardar(cid, asesor_bitacora_fila(conv, "ok", api, usuario, cid), conv$bitacora_mes)
    conv$pregunta <- NULL
  }
  A <- asesor_conversacion_nueva("cartera_vencida"); B <- asesor_conversacion_nueva("cartera_vencida")
  pregunta("networks", A, "Pregunta uno de A", "Respuesta uno de A", "C0001 debe <img src=x onerror=\"window.__xss=1\">")
  pregunta("networks", A, "Pregunta dos de A <script>window.__xss=2</script>", "Respuesta dos de A", "Listo.")
  pregunta("networks", B, "Pregunta de B", "Respuesta de B", "Listo.", usuario = "beto")
  pregunta(.T87_CASA_STAFF, asesor_conversacion_nueva("cartera_vencida"), "Pregunta del Staff", "Respuesta del Staff", "Listo.",
           usuario = "mouse")
  if (identical(PANTALLA, "temporal")) asesor_acceso_dar("beto", "networks", 8L, "mouse")
})

ui <- bslib::page_fluid(
  theme = bslib::bs_theme(version = 5, bootswatch = "flatly", primary = "#0A58CA"),
  shinyjs::useShinyjs(), app_styles(),
  if (identical(PANTALLA, "notas")) shiny::tagList(
    shiny::radioButtons("quien", NULL, choices = c("ana", "beto"), inline = TRUE),
    shiny::div(style = "max-width: 900px;", shiny::uiOutput("boton"), shiny::uiOutput("settings_panel")))
  else asesor_bitacora_visor_ui("abv"),
  shiny::tags$pre(id = "registro", style = "display:none", shiny::textOutput("registro_txt", inline = TRUE)))

server <- function(input, output, session) {
  output$registro_txt <- shiny::renderText(paste(registro(), collapse = "\n"))
  shiny::outputOptions(output, "registro_txt", suspendWhenHidden = FALSE)
  if (identical(PANTALLA, "notas")) {
    usuario <- shiny::reactive(USUARIOS[[input$quien %||% "ana"]] %||% USUARIOS$ana)
    shared <- list(
      usuario = usuario, effective_client_id = r_("networks"), home_client_id = r_("networks"),
      tier_efectivo = shiny::reactive(usuario()$tier), moneda_base_cliente = r_(list(moneda = "MXN")),
      company_map = r_(CMAP), empresas_db = r_(EMPRESAS), df_combined_AR = r_(DF_AR), df_combined_AP = r_(DF_AP),
      pagar_hoy_db = r_(AGENDA), pasivos_provisions_db = r_(PROVISIONES), pasivos_liabilities_db = r_(PASIVOS),
      ctas_cuentas = r_(NULL), bancos_movimientos = r_(NULL),
      ic_mode = list(AR = r_("exclude"), AP = r_("exclude")), interco_v2 = r_(NULL))
    output$boton <- shiny::renderUI(asesor_contexto_boton_hub(usuario()))
    settings_asesor_contexto_observer(input, output, session, shared)
  } else if (identical(PANTALLA, "temporal")) {
    asesor_bitacora_visor_server("abv", puede_leer = r_(FALSE), quien = r_("beto"),
                                 clientes = r_(c(Networks = "networks")), activo = r_(TRUE),
                                 accesos = asesor_accesos_leer, nombre_cliente = function(cid) "Networks", copias_cada = 0)
  } else {
    asesor_bitacora_visor_server("abv", puede_leer = r_(TRUE), quien = r_("mouse"),
                                 clientes = r_(c(Networks = "networks")), activo = r_(TRUE), copias_cada = 0)
  }
}

app <- shiny::shinyApp(ui, server)
local({
  repo_www <- shiny:::staticHandler(file.path(raiz, "www"))
  propio   <- app$httpHandler
  app$httpHandler <<- function(req) repo_www(req) %||% propio(req)
})
app
