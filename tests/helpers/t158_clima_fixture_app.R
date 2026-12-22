# =============================================================================
# tests/helpers/t158_clima_fixture_app.R
# T158: Panorama alone, with the Clima in a chosen state, for Chrome
# (tests/test_t158_clima_porque_chromote.R). Builds on the T60 fixture's data
# and stubs (tests/helpers/agenda_fixture_app.R); nothing reads or writes S3.
# Loads the real Panorama assets the app loads (hd_marca.css, panorama.css,
# panorama.js).
#   T158_CASO   "alertas" (Luis's capture: 6 CxC alerts, "medio") or
#               "urgente" (1 urgent notice + 3 alerts, "nublado")
#   T158_NIVEL  "cliente" (niveles_cliente()[1]) or "staff" (niveles_staff()[1])
# =============================================================================
raiz <- normalizePath(".", winslash = "/")
invisible(source(file.path(raiz, "tests/helpers/agenda_fixture_app.R"), local = FALSE))
for (f in c("R/tier_registry.R", "R/permisos.R", "R/avisos.R", "R/avisos_alertas_module.R", "R/avisos_correo_vigia.R",
            "R/panorama_datos.R", "R/adjuntos_registro.R", "R/adjuntos_almacen.R", "R/panorama_publicar_module.R", "R/panorama_historial_module.R", "R/panorama_module.R",
            "R/requisiciones_persistence.R"))   # T95b2: Pendiente asks it which requisitions wait for the user
  suppressMessages(sys.source(file.path(raiz, f), envir = globalenv()))
source(file.path(raiz, "tests/helpers/ic_filtro_piezas.R"))
cargar("R/ui_components.R", "sap_al_texto")   # the SAP line of the header and strip (the T60 base loads ui_components.R by pieces)
for (n in names(stubs)) assign(n, stubs[[n]], envir = globalenv())

caso <- Sys.getenv("T158_CASO", "alertas")
staff <- identical(Sys.getenv("T158_NIVEL", "cliente"), "staff")
ahora_fix <- Sys.time()
aviso_fix <- function(id, severidad, tipo = "automatico", titulo = "Cambio fuera de lo habitual en vencidos de CxC")
  tibble::tibble(id = id, tipo = tipo, clase = NA_character_, titulo = titulo, cuerpo = "", severidad = severidad,
                 niveles = "[]", usuarios = "[]", permiso = NA_character_,
                 # a CxC threshold alert (umbral:): since 7cf8870a only these are the Clima's «alertas»
                 clave = if (identical(tipo, "automatico")) paste0("umbral:cxc_vencidos:sube:NTS:MXN:", id) else NA_character_, contador = 1L,
                 enlace = NA_character_, creado_por = "sistema", creado = ahora_fix - 3600, actualizado = ahora_fix - 3600,
                 vence = as.POSIXct(NA, tz = "UTC"), retirado = FALSE, retirado_por = NA_character_,
                 retirado_en = as.POSIXct(NA, tz = "UTC"), hechos = "[]")
AVISOS_FIX <- if (identical(caso, "urgente"))
  dplyr::bind_rows(aviso_fix("u1", "urgente", tipo = "publicado", titulo = "Pago retenido por el banco"),
                   lapply(1:3, function(i) aviso_fix(paste0("a", i), "atencion"))) else
  dplyr::bind_rows(lapply(1:6, function(i) aviso_fix(paste0("a", i), "atencion")))
# The client's avisos; the computed ones (vigías, requisitions: df =) none.
assign("avisos_visibles", function(client_id, usuario, df = NULL, ...) if (is.null(df)) AVISOS_FIX else NULL,
       envir = globalenv())
# The last visit two days ago: the avisos (an hour old) are new, so they count
# in the Clima (T95b: what was seen before does not).
assign("prefs_leer", function(...) list(ultima_visita = format(ahora_fix - 2 * 86400, tz = "UTC", usetz = TRUE)),
       envir = globalenv())
assign("prefs_guardar", function(...) invisible(NULL), envir = globalenv())
assign("auth_load_usuarios", function(...) data.frame(username = character(), tier = character(),
  deleted = logical(), activo = logical(), stringsAsFactors = FALSE), envir = globalenv())
assign("alertas_leer", function(client_id) .schema_avisos_alertas(), envir = globalenv())
# T95b2: Pendiente reads requisiciones.rds (leer_tabla_para_escribir()): no S3 here, no requisitions.
assign("leer_tabla_para_escribir", function(key, client_id, schema) schema(), envir = globalenv())

nivel_fix <- if (staff) niveles_staff()[1] else niveles_cliente()[1]
usuario_fix <- list(user = "luis", tier = nivel_fix, permisos = permisos_resueltos(nivel_fix))
SAP_FIX <- list(AR = list(ts = ahora_fix - 1800, is_live = FALSE), AP = list(ts = ahora_fix - 1800, is_live = FALSE))
ui <- bslib::page_navbar(
  id = "nav", title = "T158",
  theme = bslib::bs_theme(version = 5, bootswatch = "flatly", primary = "#0A58CA"),
  header = tagList(shinyjs::useShinyjs(), app_styles(), tags$head(tags$script(src = "i18n.js"),
    tags$link(rel = "stylesheet", type = "text/css", href = "hd_marca.css?v=1"),
    tags$link(rel = "stylesheet", type = "text/css", href = "panorama.css?v=t158"),
    tags$script(src = "panorama.js?v=t158"))),
  bslib::nav_panel("Panorama", value = "PAN", panoramaUI("pan")))

server <- function(input, output, session) {
  session$userData$anota <- function(...) invisible(NULL)
  shared <- list(
    company_map = reactiveVal(c(NTS = EMP, OTR = OTR)), proveedores_db = reactiveVal(catalogo),
    parte_alias_map_db = reactiveVal(NULL), pagar_hoy_db = AGENDA,
    sap_data = reactiveVal(NULL), sap_ov_db = reactiveVal(NULL), manual_inv = reactiveVal(NULL),
    bancos_confirmados = reactiveVal(tibble::tibble()), abonos_db = reactiveVal(NULL),
    effective_client_id = function() "dev", current_user = function() "luis", home_client_id = function() "dev",
    usuario = reactiveVal(usuario_fix), current_user_info = function() list(user = "luis", is_staff = staff),
    tier_efectivo = function() usuario_fix$tier, moneda_base_cliente = function() list(moneda = "MXN"),
    df_combined_AR = function() NULL, pasivos_provisions_db = reactiveVal(NULL),
    sap_snapshot_info = function() SAP_FIX, fx_fix = function() NULL)
  panoramaServer("pan", shared, activa = reactive(TRUE))
}

app <- shinyApp(ui, server)
local({
  repo_www <- shiny:::staticHandler(file.path(raiz, "www"))
  propio   <- app$httpHandler
  app$httpHandler <<- function(req) repo_www(req) %||% propio(req)
})
app
