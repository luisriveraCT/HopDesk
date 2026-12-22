# =============================================================================
# tests/helpers/t194_observador_pagos.R
# For tests/test_t194_cola_conflicto.R (part B), in its own R process: the
# real panoramaServer and requisitions code (the fixture of
# tests/test_t135_pagos_reintento.R) on a fake S3 of its own. beto's session
# is fed two tables of bancos_confirmados -- the retry, then what the queue's
# replay left -- and observador_pagadas() counts the «pagada» notices ana
# (who asked for the requisition) has after each.
# Each table's confirmado_at are moved by the same amount so that what was
# confirmed after `desde` falls after the session started (the observer only
# publishes this session's confirmations), keeping their order.
# =============================================================================
invisible(source("tests/helpers/vencidos_fixture_app.R", local = FALSE))
.i18n_dir <- file.path(getwd(), "www", "i18n")
for (f in c("R/tier_registry.R", "R/permisos.R", "R/agenda_filas.R", "R/ui_components.R", "R/avisos.R",
            "R/avisos_alertas_module.R", "R/panorama_datos.R", "R/adjuntos_registro.R", "R/adjuntos_almacen.R", "R/panorama_publicar_module.R", "R/panorama_module.R",
            "R/pasivos_schemas.R", "R/adjuntos_s3.R", "R/empresas_identidad.R", "R/requisiciones_persistence.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
source("tests/helpers/ic_filtro_piezas.R")
.tomar <- function(archivo, nombres) {
  for (e in parse(archivo, keep.source = FALSE))
    if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]])[1] %in% nombres) eval(e, globalenv())
}
.tomar("R/global.R", "S3_KEYS")
.tomar("R/data_pipeline.R", "to_calendar_data")
.tomar("R/persistence.R", c(".normalize", "modificar_tabla", "rebase_por_id", "confirmaciones_vigentes", ".schema_manual", ".schema_empresas"))
.tomar("R/bancos_persistence.R", ".schema_bancos_confirmados")
.tomar("R/pasivos_persistence.R", c("etapa_de_provision_en", "PROVISION_PAGADA"))

.mem <- new.env()
.k <- function(key, client_id) paste0(tolower(client_id), "/", key)
.s3_key <- function(key, client_id = NULL) .k(key, client_id)
.s3_read_with <- function(key, client_id = NULL) .mem[[.k(key, client_id)]]
.s3_existe <- function(key, client_id) exists(.k(key, client_id), envir = .mem, inherits = FALSE)
.s3_leer_para_escribir <- function(key, client_id) .mem[[.k(key, client_id)]]
leer_tabla_para_escribir <- function(key, client_id, schema) .normalize(.s3_leer_para_escribir(key, client_id), schema)
.s3_write <- function(obj, key, client_id = NULL, ..., evento = NULL) assign(.k(key, client_id), obj, envir = .mem)
correo_vigia_avisos <- function(...) NULL
log_action <- function(...) invisible(NULL)
safe_load_pagar_hoy <- function(...) NULL
CID <- "cli"
TOP <- niveles_cliente()[1]

observador_pagadas <- function(tablas, desde) {
  usuario <- function(user, code) data.frame(username = user, account_code = code, tier = TOP, deleted = FALSE, activo = TRUE,
                                             permisos = '{"can_view_requisiciones": true}', stringsAsFactors = FALSE)
  assign(.k(S3_KEYS$usuarios, CID), rbind(usuario("ana", "U0001"), usuario("beto", "U0002")), envir = .mem)
  assign(.k(S3_KEYS$pasivos_provisions, CID),
         tibble::tibble(id = "P1", estado = "provisional", amount_pago = 2000, empresa = "NCS", parte = "AMAZON",
                        moneda_pago = "MXN", fecha_efectiva = Sys.Date() + 3), envir = .mem)
  requisicion_crear(CID, list(titulo = "Cable para la bodega", empresa = "NCS", proveedor = "Amazon",
                              monto = 2000, moneda = "MXN", notas = "", provision_id = "P1"), "ana")
  rm(list = intersect(ls(.mem), .k(.AVISOS_KEY, CID)), envir = .mem)   # only the payment's notices count
  pagadas_de <- function(user) {
    a <- .normalizar(.mem[[.k(.AVISOS_KEY, CID)]], .schema_avisos)
    a <- a[vapply(a$usuarios, function(u) user %in% .de_json(u), logical(1)), , drop = FALSE]
    sum(grepl("^bancos\\|", a$clave))
  }
  sh <- list(
    interco_v2 = function() list(ar_prefix = "C", ap_prefix = "P", companies = list()),
    company_map = function() CMAP, ic_mode = list(AR = function() "exclude", AP = function() "exclude"),
    df_combined_AR = function() NULL, df_combined_AP = function() NULL, pagar_hoy_db = function() NULL,
    pasivos_provisions_db = function() NULL, sap_snapshot_info = function() list(),
    effective_client_id = function() CID, home_client_id = function() CID,
    usuario = function() list(user = "beto", tier = TOP, permisos = permisos_resueltos(TOP)),
    current_user_info = function() list(user = "beto", name = "beto", is_staff = FALSE),
    tier_efectivo = function() TOP, fx_fix = function() NULL, moneda_base_cliente = function() list(moneda = "MXN"),
    bancos_confirmados = shiny::reactiveVal(NULL))
  r <- list()
  suppressWarnings(suppressMessages(shiny::testServer(panoramaServer,
    args = list(shared = sh, activa = shiny::reactive(FALSE), tz = shiny::reactive("UTC")), {
      session$flushReact()
      corrimiento <- difftime(Sys.time(), desde, units = "secs") + 1
      mover <- function(t) { t$confirmado_at <- t$confirmado_at + corrimiento; t }
      llega <- function(t) {   # what reaches the session: S3 holds it and the bus reloads it
        assign(.k(S3_KEYS$bancos_confirmados, CID), t, envir = .mem)
        sh$bancos_confirmados(t); session$flushReact()
      }
      llega(mover(tablas$reintento)); r$tras_reintento <<- pagadas_de("ana")
      llega(mover(tablas$final));     r$tras_reproduccion <<- pagadas_de("ana")
    })))
  r
}
