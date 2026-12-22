# =============================================================================
# tests/helpers/pan_ajustes_fixture_app.R
# The real Empresas module («Configuración del grupo») over the in-memory S3
# (tests/helpers/s3_memoria.R; aws.s3 is never patched), client "acme", as
# "luis" with every permission, plus Panorama's settings (R/panorama_datos.R:
# only its constants and panorama_ajustes()). #s3 says what S3 holds now for
# req_recordar_dias and panorama_antes_max. PA_RECORDAR / PA_ANTES seed them.
# For tests/test_pan_recordar_chromote.R.
# =============================================================================
library(shiny)
source("tests/helpers/s3_memoria.R")
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
suppressPackageStartupMessages({ library(dplyr); library(shinyjs) })
for (f in c("R/tier_registry.R", "R/permisos.R", "R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/monedas.R",
            "R/hd_columnas.R", "R/hd_table.R", "R/mercado.R", "R/pasivos_engine.R", "R/tema_registro.R", "R/zona.R",
            "R/requisiciones_persistence.R", "R/empresas_module.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
for (e in parse("R/panorama_datos.R", "R/adjuntos_registro.R", "R/adjuntos_almacen.R", keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(e) && as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]]) &&
      grepl("^(PANORAMA_ANTES_|REQ_RECORDAR_|\\.pan_entero_cfg$|panorama_ajustes$)", as.character(e[[2]])))
    eval(e, envir = globalenv())
for (e in parse("R/ui_components.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&   # app_styles, and the numeric input the
      grepl("^(app_styles|HD_NUMERO_[A-Z_]+|hd_numero_input|hd_numero_deps|hd_numero_texto|\\.hd_numero_decimales)$", as.character(e[[2]])))   # module uses since c9ee8bfb
    eval(e, envir = globalenv())
.i18n_dir <- file.path(getwd(), "www", "i18n")

CID <- "acme"
KU <- paste0(CID, "/", S3_KEYS$usuarios); KG <- paste0(CID, "/", S3_KEYS$group_config)
config0 <- list(group_name = "Grupo Acme", moneda_base = "MXN")
if (nzchar(Sys.getenv("PA_RECORDAR"))) config0$req_recordar_dias <- as.integer(Sys.getenv("PA_RECORDAR"))
if (nzchar(Sys.getenv("PA_ANTES"))) config0$panorama_antes_max <- as.integer(Sys.getenv("PA_ANTES"))
assign(KU, data.frame(username = "luis", display_name = "Luis", tier = niveles_cliente()[1], permisos = "{}",
                      deleted = FALSE, stringsAsFactors = FALSE), envir = .mem)
assign(KG, config0, envir = .mem)

bump_sync_version <- function(...) invisible(NULL)
erp_access_allowed <- function(...) TRUE
sap_creds_source <- function(...) NULL
load_erp_connections <- function(...) .schema_erp_connections()
log_action <- function(...) invisible(NULL)
YO <- list(user = "luis", tier = "x", permisos = stats::setNames(rep(TRUE, length(permisos_claves())), permisos_claves()))

ui <- bslib::page_fluid(
  theme = bslib::bs_theme(version = 5, bootswatch = "flatly", primary = "#0A58CA"),
  shinyjs::useShinyjs(), app_styles(),
  empresasUI("emp"),
  tags$pre(id = "s3", style = "font-size:.7rem;", textOutput("s3", inline = TRUE)))

server <- function(input, output, session) {
  gc_rv <- reactiveVal(.group_config_completar(config0))
  shared <- list(
    empresas_db = reactiveVal(.schema_empresas()), company_map = reactive(character()),
    effective_client_id = function() CID, home_client_id = function() CID,
    current_user = function() "luis", usuario = function() YO,
    current_user_info = reactive(list(tier = "x", is_staff = FALSE)),
    jump_client_id = function() NULL, visible_initials = function() NULL,
    group_config = gc_rv, sap_data = reactiveVal(NULL),
    moneda_base_cliente = reactive(moneda_base_resolver(gc_rv()$moneda_base)))
  empresasServer("emp", shared)
  output$s3 <- renderText({
    invalidateLater(300)
    g <- get0(KG, envir = .mem)
    sprintf("recordar=%s antes=%s escrituras=%d", format(g[["req_recordar_dias"]] %||% "NULL"),
            format(g[["panorama_antes_max"]] %||% "NULL"), .mem_escrituras)
  })
}

app <- shinyApp(ui, server)
local({
  repo_www <- shiny:::staticHandler(file.path(getwd(), "www"))
  propio   <- app$httpHandler
  app$httpHandler <<- function(req) repo_www(req) %||% propio(req)
})
app
