# =============================================================================
# tests/helpers/perf20_pestanas_fixture_app.R
# PERF20 A in a real browser. Pasivos · Tabla (the real module) sits in the
# second tab of a tabsetPanel, as in the app, with hdt.esperar_vista (T102);
# the first tab is another one. Everything else comes from
# tests/helpers/pasivos_tabla_fixture_app.R (its sources, D, its stubs; never
# S3).
# #perf20, outside the tabs, says how many times the long table was built
# (pasivos_table_build_long, every call: in the browser a hidden output is
# suspended), how many times req_clip was asked and with which ids, and the
# orphan provision ids D has.
# Inputs the test sends: perf20_cambiar (an amount + 1: a plain refresh with
# the same orphans) and perf20_version (req_version + 1).
# PERF20_MUTANTE = observe: the module with the eager observe it had before
# PERF20 A (shiny::observe(clips())), to see this test catch it.
# =============================================================================
source("tests/helpers/pasivos_tabla_fixture_app.R")
options(hdt.esperar_vista = TRUE)   # as app.R:47 (T102); read when the UI is built
if (identical(Sys.getenv("PERF20_MUTANTE"), "observe")) local({
  src <- readLines("R/pasivos_table_module.R", encoding = "UTF-8")
  k <- grep("^\\s*filas_tabla <- shiny::reactive\\(\\{", src)
  stopifnot(length(k) == 1L)
  src <- append(src, "    shiny::observe(clips())", after = k - 1L)
  eval(parse(text = src, encoding = "UTF-8"), envir = globalenv())
})

G <- new.env()
G$builds <- 0L; G$clips <- 0L; G$clip_ids <- character()
.build_real <- pasivos_table_build_long
pasivos_table_build_long <- function(...) { G$builds <- G$builds + 1L; .build_real(...) }
huerfanas <- sort(D$provisions$id[is.na(D$provisions$liability_id) & D$provisions$estado %in% "provisional"])
con_clip <- function(ids) data.frame(provision_id = intersect(ids, "p0"), total = rep(3L, length(intersect(ids, "p0"))))

ui <- fluidPage(
  theme = bslib::bs_theme(version = 5, bootswatch = "flatly"),
  shinyjs::useShinyjs(),
  tema_head(),
  verbatimTextOutput("perf20"),
  tabsetPanel(id = "pestanas",
    tabPanel("Otra", value = "otra", p("Otra pestaña")),
    tabPanel("Pasivos", value = "pasivos", pasivos_table_module_ui("pt")))
)
server <- function(input, output, session) {
  provs <- reactiveVal(D$provisions)
  version <- reactiveVal(0L)
  shared <- list(
    pasivos_provisions_db = provs, pasivos_liabilities_db = reactiveVal(D$liabilities),
    manual_inv = reactiveVal(D$manual_inv), bancos_confirmados = reactiveVal(D$bancos_confirmados),
    visible_initials = reactiveVal(D$visibles), empresa_sel = reactiveVal(D$visibles),
    proveedores_db = reactiveVal(NULL), current_user = reactiveVal("tester"), effective_client_id = function() "prueba",
    suppress_ledger_prov_refresh = reactiveVal(FALSE),
    moneda_base_cliente = reactive(moneda_base_resolver(NA_character_)),
    req_version = version,
    req_clip = function(ids) { G$clips <- G$clips + 1L; G$clip_ids <- sort(ids); con_clip(ids) },
    req_abrir_evidencia = function(pid) invisible(NULL))
  pasivos_table_module_server("pt", shared)
  observeEvent(input$perf20_cambiar, {
    p <- provs(); k <- which(!is.na(p$liability_id))[1]
    p$amount_pago[k] <- p$amount_pago[k] + 1
    provs(p)
  })
  observeEvent(input$perf20_version, version(version() + 1L))
  output$perf20 <- renderText({
    invalidateLater(200)
    as.character(jsonlite::toJSON(list(builds = G$builds, clips = G$clips, ids = I(G$clip_ids), huerfanas = I(huerfanas)),
                                  auto_unbox = TRUE))
  })
}
app <- shinyApp(ui, server)
local({
  repo_www <- shiny:::staticHandler(file.path(getwd(), "www"))
  propio   <- app$httpHandler
  app$httpHandler <<- function(req) repo_www(req) %||% propio(req)
})
app
