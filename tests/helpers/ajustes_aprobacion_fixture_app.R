# =============================================================================
# tests/helpers/ajustes_aprobacion_fixture_app.R
# T165 §4/§5 in Chrome: the real Empresas module (R/empresas_module.R) and its
# «Configuración del Grupo» card, over an in-memory S3 (tests/helpers/
# s3_memoria.R; aws.s3 is never patched), client "acme", as "luis" with every
# permission (the real puede()).
#   AJ_APROBADORES = 0 | 1 | 2  who may approve requisitions (tiers from the
#                               registry; 1 = "Ana Jefa"); default 2
#   AJ_ENCENDIDA   = 1          approvals on since 2026-12-01 (default: off)
#   AJ_PENDIENTES  = 1          4 waiting (2 por aprobar + 1 devuelta in MXN
#                               and USD, 1 without amount) and 4 that don't
# #s3 says what S3 holds now and #registro lists each Actividad line
# ("<action>: <description>"), so the test reads the outcome without S3.
# Run by tests/test_t165_ajustes_aprobacion_chromote.R.
# =============================================================================
library(shiny)
source("tests/helpers/s3_memoria.R")
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
suppressPackageStartupMessages({ library(dplyr); library(shinyjs) })
for (f in c("R/tier_registry.R", "R/permisos.R", "R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/monedas.R",
            "R/hd_columnas.R", "R/hd_table.R", "R/mercado.R", "R/pasivos_engine.R", "R/tema_registro.R", "R/zona.R",
            "R/requisiciones_persistence.R", "R/empresas_module.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
# Only app_styles() from R/ui_components.R, as tests/helpers/empresas_fixture_app.R does.
for (e in parse("R/ui_components.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("app_styles"))) eval(e, envir = globalenv())
.i18n_dir <- file.path(getwd(), "www", "i18n")

CID <- "acme"
KU <- paste0(CID, "/", S3_KEYS$usuarios); KG <- paste0(CID, "/", S3_KEYS$group_config)
KR <- paste0(CID, "/", REQ_KEYS$requisiciones); KA <- paste0(CID, "/", REQ_KEYS$aprobaciones)
DESDE <- as.POSIXct("2026-12-01 12:00:00", tz = "UTC")

# Users: a client tier that approves and one that only sees requisitions.
aprueba <- function(t) isTRUE(permisos_resueltos(t)[["can_approve_requisiciones"]])
ve      <- function(t) isTRUE(permisos_resueltos(t)[["can_view_requisiciones"]])
T_SI <- Filter(aprueba, niveles_cliente())[1]
T_NO <- Filter(function(t) ve(t) && !aprueba(t), niveles_cliente())[1]
usuario <- function(u, t, n = NA_character_, p = "{}")
  data.frame(username = u, display_name = n, tier = t, permisos = p, deleted = FALSE, stringsAsFactors = FALSE)
n_aprob <- Sys.getenv("AJ_APROBADORES", "2")
usuarios0 <- switch(n_aprob,
  "0" = usuario("dani", T_NO),
  "1" = rbind(usuario("dani", T_NO), usuario("jefe", T_SI, "Ana Jefa")),
  rbind(usuario("dani", T_NO, p = '{"can_approve_requisiciones":true}'), usuario("jefe", T_SI, "Ana Jefa")))

config0 <- list(group_name = "Grupo Acme", moneda_base = "MXN")
if (identical(Sys.getenv("AJ_ENCENDIDA"), "1")) config0 <- c(config0, list(req_aprobacion = TRUE, req_aprobacion_desde = DESDE))

una_req <- function(id, titulo, dias, monto = NA_real_, moneda = NA_character_, papelera = FALSE)
  tibble::tibble(id = id, folio = id, titulo = titulo, creado_por = "dani", creado = DESDE + dias * 86400,
                 monto = monto, moneda = moneda, papelera_en = if (papelera) DESDE + 9 * 86400 else as.POSIXct(NA, tz = "UTC"))
if (identical(Sys.getenv("AJ_PENDIENTES"), "1")) {
  assign(KR, .normalize(dplyr::bind_rows(
    una_req("r1", "Cemento", 1, 1000, "MXN"),            # por aprobar
    una_req("r2", "Varilla", 2, 2000, "MXN"),            # devuelta
    una_req("r3", "Grúa", 3, 5000, "MXN"),               # rechazada
    una_req("r4", "Pintura", 4, 7000, "MXN", TRUE),      # in the trash
    una_req("r5", "Extintores", -3, 9000, "MXN"),        # before the switch
    una_req("r6", "Licencia", 5, 50, "USD"),             # por aprobar, USD
    una_req("r7", "Uniformes", 6),                       # por aprobar, no amount
    una_req("r8", "Laptop", 7, 300, "MXN")), .schema_requisiciones), envir = .mem)   # aprobada
  assign(KA, .normalize(tibble::tibble(id = c("a2", "a3", "a8"), requisicion_id = c("r2", "r3", "r8"),
    decision = c("devuelta", "rechazada", "aprobada"), comentario = c("falta", "no", NA), por = "jefe",
    en = DESDE + 8 * 86400), .schema_req_aprobaciones), envir = .mem)
}
assign(KU, usuarios0, envir = .mem)
assign(KG, config0, envir = .mem)

# What the module reaches outside itself.
bump_sync_version <- function(...) invisible(NULL)
erp_access_allowed <- function(...) TRUE
sap_creds_source <- function(...) NULL
load_erp_connections <- function(...) .schema_erp_connections()
registro <- reactiveVal(character())
log_action <- function(..., action = NULL, description = NULL) {
  registro(c(isolate(registro()), paste0(action %||% "?", ": ", description %||% "")))
  invisible(NULL)
}
YO <- list(user = "luis", tier = "x", permisos = stats::setNames(rep(TRUE, length(permisos_claves())), permisos_claves()))

ui <- bslib::page_fluid(
  theme = bslib::bs_theme(version = 5, bootswatch = "flatly", primary = "#0A58CA"),
  shinyjs::useShinyjs(), app_styles(),
  empresasUI("emp"),
  tags$pre(style = "font-size:.7rem;", textOutput("s3", inline = TRUE)),
  tags$pre(style = "font-size:.7rem; white-space:pre-wrap;", textOutput("registro", inline = TRUE))
)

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
    sprintf("req_aprobacion=%s periodos=%d", isTRUE(g[["req_aprobacion"]]), NROW(g[["req_aprobacion_periodos"]]))
  })
  output$registro <- renderText(paste(registro(), collapse = "\n"))
}

app <- shinyApp(ui, server)
local({
  repo_www <- shiny:::staticHandler(file.path(getwd(), "www"))
  propio   <- app$httpHandler
  app$httpHandler <<- function(req) repo_www(req) %||% propio(req)
})
app
