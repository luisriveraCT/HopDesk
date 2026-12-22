# =============================================================================
# tests/helpers/publicar_imagenes_fixture_app.R
# Publicar con imágenes y tablas (Luis 2026-12-22): the real Panorama
# (panoramaUI / panoramaServer, Publicar included) over the in-memory S3
# (tests/helpers/s3_memoria.R): real avisos and the real attachments layer,
# so publishing, attaching and showing go end to end with no network.
# Seeded with invented data: a comunicado with an image, one with a pasted
# table, and one with nothing.
# =============================================================================
library(shiny)
raiz <- normalizePath(".", winslash = "/")
source(file.path(raiz, "tests/helpers/s3_memoria.R"))
assign("%||%", function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x,
       envir = globalenv())
Sys.setenv(CLIENT_ID = "dev")
for (f in c("R/i18n.R", "R/monedas.R", "R/ui_components.R", "R/tier_registry.R", "R/permisos.R", "R/avisos.R",
            "R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R", "R/hd_table.R", "R/avisos_alertas_module.R",
            "R/avisos_correo_vigia.R", "R/agenda_filas.R", "R/panorama_datos.R", "R/panorama_publicar_module.R",
            "R/panorama_historial_module.R", "R/adjuntos_s3.R", "R/adjuntos_registro.R", "R/adjuntos_almacen.R",
            "R/adjuntos_documentos.R", "R/adjuntos_cfdi.R", "R/visor_documentos.R", "R/panorama_module.R",
            "R/requisiciones_persistence.R"))
  suppressMessages(sys.source(file.path(raiz, f), envir = globalenv()))
source(file.path(raiz, "tests/helpers/ic_filtro_piezas.R"))
for (e in parse(file.path(raiz, "R/requisiciones_module.R"), encoding = "UTF-8"))   # Requisiciones' pasted-table columns
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(as.character(e[[2]]), ".reqm_pegada")) eval(e, globalenv())
assign(".i18n_dir", file.path(raiz, "www", "i18n"), envir = globalenv())

CID <- "dev"; TOP <- niveles_cliente()[1]
USUARIOS <- data.frame(username = c("luis", "ana"), account_code = c("U0001", "U0002"),
                       display_name = c("Luis", "Ana Ruiz"), tier = TOP, deleted = FALSE, activo = TRUE,
                       stringsAsFactors = FALSE)
assign("auth_load_usuarios", function(...) USUARIOS, envir = globalenv())
assign("alertas_leer", function(client_id) .schema_avisos_alertas(), envir = globalenv())
assign("log_action", function(...) invisible(NULL), envir = globalenv())

# The seed (invented): an image with words on it, and a pasted table.
local({
  img <- magick::image_blank(900, 360, "#1F3A5F")
  img <- magick::image_annotate(img, "Inventario anual", size = 64, color = "white", gravity = "northwest", location = "+48+70")
  img <- magick::image_annotate(img, "Sábado 26 de diciembre · bodega central", size = 34, color = "#E8C468",
                                gravity = "northwest", location = "+48+170")
  f <- tempfile(fileext = ".png"); magick::image_write(img, f, format = "png")
  pub <- function(titulo, cuerpo) suppressMessages(avisos_agregar(CID, list(tipo = "publicado", clase = "comunicado",
    titulo = titulo, cuerpo = cuerpo, niveles = niveles_cliente()), por = "ana"))
  p1 <- pub("Inventario anual el sábado", "Todos los equipos cuentan su área. Revisen la imagen con el horario.")
  suppressMessages(documento_adjuntar(CID, "publicacion", p1, adjdoc_preparar(f, "inventario.png", "archivo"), "otro", "ana"))
  p2 <- pub("Saldos por banco al cierre", "La tabla está en el detalle.")
  suppressMessages(documento_tabla_agregar(CID, "publicacion", p2,
    tabla_pegada_preparar("Banco\tSaldo\tMoneda\nBanco Uno\t1,250,000.00\tMXN\nBanco Dos\t84,300.50\tUSD\nBanco Tres\t310,000.00\tMXN"),
    "Saldos al cierre", TRUE, "otro", "ana"))
  pub("Cierre de mes el viernes", "Sin adjuntos.")
})

usuario_fix <- list(user = "luis", tier = TOP,
                    permisos = permisos_resueltos(TOP, '{"can_publish_panorama": true, "can_view_requisiciones": true}'))
ui <- fluidPage(
  theme = bslib::bs_theme(version = 5),
  shinyjs::useShinyjs(),
  tags$head(tags$script(src = "i18n.js"), tags$script(src = "panorama.js"),
    tags$link(rel = "stylesheet", type = "text/css", href = "hd_marca.css"),
    tags$link(rel = "stylesheet", type = "text/css", href = "panorama.css")),
  div(class = "tab-content", div(class = "tab-pane active",
    div(class = "overflow-auto", style = "height: 100vh;", panoramaUI("pan")))))
server <- function(input, output, session) {
  shared <- list(effective_client_id = function() CID, home_client_id = function() CID,
                 usuario = reactiveVal(usuario_fix), current_user = function() "luis",
                 current_user_info = function() list(user = "luis", is_staff = FALSE),
                 tier_efectivo = function() TOP, moneda_base_cliente = function() list(moneda = "MXN"),
                 pagar_hoy_db = reactiveVal(NULL), df_combined_AR = function() NULL,
                 pasivos_provisions_db = reactiveVal(NULL), sap_snapshot_info = function() NULL, fx_fix = function() NULL)
  panoramaServer("pan", shared)
}
app <- shinyApp(ui, server)
local({
  repo_www <- shiny:::staticHandler(file.path(raiz, "www"))
  propio   <- app$httpHandler
  app$httpHandler <<- function(req) repo_www(req) %||% propio(req)
})
app
