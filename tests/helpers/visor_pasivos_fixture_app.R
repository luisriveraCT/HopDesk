# =============================================================================
# tests/helpers/visor_pasivos_fixture_app.R  (T153)
# Pasivos' "Documentos" section (R/adjuntos_pasivo_ui.R) with the document
# viewer (R/visor_documentos.R), in an "xl" modal like the wizard's, over the
# in-memory S3 (tests/helpers/s3_memoria.R: aws.s3 swapped in THIS process
# only and restored when it exits). One liability with three documents,
# invented: a PDF, an XLSX and a DOCX whose text carries HTML.
#   VISOR_DOCS  folder with the three files (contrato.pdf, presupuesto.xlsx,
#               carta.docx); written by the test.
# A button "#abrir" opens the modal.
# =============================================================================
library(shiny)
`%||%` <- function(a, b) if (is.null(a)) b else a
source("tests/helpers/s3_memoria.R")
source("tests/helpers/server_usuarios_archivos.R")
cargar_server_usuarios()
for (f in c("R/monedas.R", "R/zona.R", "R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R", "R/hd_table.R",
            "R/adjuntos_s3.R", "R/adjuntos_registro.R", "R/adjuntos_almacen.R", "R/adjuntos_documentos.R", "R/adjuntos_cfdi.R",
            "R/visor_documentos.R", "R/adjuntos_pasivo_ui.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
local({
  for (e in parse("R/requisiciones_module.R", keep.source = FALSE))
    if (is.call(e) && identical(as.character(e[[1]]), "<-") && identical(as.character(e[[2]]), ".reqm_pegada")) eval(e, envir = globalenv())
})
s3_memoria_reinstalar()
assign(".i18n_dir", file.path(getwd(), "www", "i18n"), envir = globalenv())

CID <- "demo"; P1 <- "11111111-aaaa-bbbb-cccc-000000000001"
existe_prueba <- function(client_id, id) id %in% P1
ADJ_ENTIDADES$pasivo$existe <- "existe_prueba"
ve_psv <- function(t) isTRUE(nivel_reactivo_permitido(t, "pasivos_liabilities_db"))
NIVEL  <- Filter(function(t) ve_psv(t) && isTRUE(permisos_resueltos(t, NULL)[["can_manage_pasivos"]]), niveles_cliente())[1]
shared <- list(usuario = function() list(tier = NIVEL, permisos = permisos_resueltos(NIVEL, NULL), user = "operador.ficticio"),
               effective_client_id = function() CID, current_user = function() "operador.ficticio",
               home_client_id = function() CID)
dir_docs <- Sys.getenv("VISOR_DOCS")
if (!nzchar(dir_docs)) {   # run alone (test_fixtures_completas): make the three files here
  dir_docs <- tempfile("visor_docs_"); dir.create(dir_docs)
  grDevices::pdf(file.path(dir_docs, "contrato.pdf")); graphics::plot.new(); graphics::text(0.5, 0.5, "Contrato de prueba")
  invisible(grDevices::dev.off())
  openxlsx::write.xlsx(data.frame(Concepto = c("Cemento", "Varilla"), Monto = c(1234.5, 98.25)), file.path(dir_docs, "presupuesto.xlsx"))
  print(officer::body_add_par(officer::read_docx(), "Carta de prueba"), target = file.path(dir_docs, "carta.docx"))
}
for (n in c("contrato.pdf", "presupuesto.xlsx", "carta.docx")) suppressMessages(
  documento_adjuntar(CID, "pasivo", P1, adjdoc_preparar(file.path(dir_docs, n), n, "archivo"), "otro", "operador.ficticio", home = CID))

ui <- bslib::page_fluid(
  theme = bslib::bs_theme(version = 5, bootswatch = "flatly", primary = "#0A58CA"),
  htmltools::tags$head(htmltools::tags$link(rel = "stylesheet", href = "hd_marca.css?v=1")),
  hd_table_deps(),
  shiny::actionButton("abrir", "Abrir pasivo"))
server <- function(input, output, session) {
  setup_adjuntos_pasivo(input, output, session, shared, entidad_id = shiny::reactive(P1))
  shiny::observeEvent(input$abrir, shiny::showModal(shiny::modalDialog(title = "Pasivo de prueba", size = "xl",
    easyClose = FALSE, footer = shiny::modalButton("Cerrar"), adjuntos_pasivo_ui())))
}
shinyApp(ui, server)
