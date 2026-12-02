# =============================================================================
# tests/test_t135_pagos_reintento.R
# T135 (PENDIENTES T62 (a)): Panorama's observer publishes «pagada» / «pago
# anulado» of a requisition (req_publicar_pagos()). A publication that failed
# (a read that failed) used to be marked done anyway, and the notice was lost
# for good. Now the key is marked only when it worked; a failure is tried
# again on the next cycle (PANORAMA_REFRESCO_MS), and nothing is duplicated
# (the event's own id as clave, repetir = FALSE).
# The real panoramaServer and the real requisitions code, on an in-memory S3
# local to this test (aws.s3 is never patched).
# Run from project root:  Rscript --vanilla tests/test_t135_pagos_reintento.R
# =============================================================================
cat("=== test_t135_pagos_reintento ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
invisible(source("tests/helpers/vencidos_fixture_app.R", local = FALSE))
.i18n_dir <- file.path(getwd(), "www", "i18n")
for (f in c("R/tier_registry.R", "R/permisos.R", "R/agenda_filas.R", "R/ui_components.R", "R/avisos.R",
            "R/avisos_alertas_module.R", "R/panorama_datos.R", "R/panorama_publicar_module.R", "R/panorama_module.R",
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

# ── In-memory S3: a key in .no_leer fails its read (strict: an error) ───────
.mem <- new.env(); .no_leer <- character()
.k <- function(key, client_id) paste0(tolower(client_id), "/", key)
.s3_key <- function(key, client_id = NULL) .k(key, client_id)
.s3_read_with <- function(key, client_id = NULL) if (key %in% .no_leer) NULL else .mem[[.k(key, client_id)]]
.s3_existe <- function(key, client_id) if (key %in% .no_leer) NA else exists(.k(key, client_id), envir = .mem, inherits = FALSE)
.s3_leer_para_escribir <- function(key, client_id) {
  if (key %in% .no_leer) stop("simulated S3 read failure: ", key)
  .mem[[.k(key, client_id)]]
}
leer_tabla_para_escribir <- function(key, client_id, schema) .normalize(.s3_leer_para_escribir(key, client_id), schema)
.s3_write <- function(obj, key, client_id = NULL, ..., evento = NULL) assign(.k(key, client_id), obj, envir = .mem)
correo_vigia_avisos <- function(...) NULL
log_action <- function(...) invisible(NULL)
safe_load_pagar_hoy <- function(...) NULL      # requisiciones_eventos() reads the Agenda: none here
CID <- "cli"
TOP <- niveles_cliente()[1]

LLAMADAS <- 0L
.publicar_real <- req_publicar_pagos
req_publicar_pagos <- function(...) { LLAMADAS <<- LLAMADAS + 1L; .publicar_real(...) }

sembrar <- function() {
  rm(list = ls(.mem), envir = .mem); .no_leer <<- character(); LLAMADAS <<- 0L
  usuario <- function(user, code) data.frame(username = user, account_code = code, tier = TOP, deleted = FALSE, activo = TRUE,
                                             permisos = '{"can_view_requisiciones": true}', stringsAsFactors = FALSE)
  assign(.k(S3_KEYS$usuarios, CID), rbind(usuario("ana", "U0001"), usuario("beto", "U0002")), envir = .mem)
  assign(.k(S3_KEYS$pasivos_provisions, CID),
         tibble::tibble(id = "P1", estado = "provisional", amount_pago = 2000, empresa = "NCS", parte = "AMAZON",
                        moneda_pago = "MXN", fecha_efectiva = Sys.Date() + 3), envir = .mem)
  r <- requisicion_crear(CID, list(titulo = "Cable para la bodega", empresa = "NCS", proveedor = "Amazon",
                                   monto = 2000, moneda = "MXN", notas = "", provision_id = "P1"), "ana")
  rm(list = intersect(ls(.mem), .k(.AVISOS_KEY, CID)), envir = .mem)   # only the payment's notices count below
  r
}
confirmacion <- function(por = "beto") tibble::tibble(
  confirmacion_id = "C1", provision_id = "P1", importe = 2000, moneda = "MXN", action = "confirmed",
  confirmado_at = Sys.time() + 1, confirmado_por = por, eliminado = FALSE, eliminado_por = NA_character_,
  eliminado_at = as.POSIXct(NA, tz = "UTC"))
pagadas_de <- function(user) {
  a <- .normalizar(.mem[[.k(.AVISOS_KEY, CID)]], .schema_avisos)
  a <- a[vapply(a$usuarios, function(u) user %in% .de_json(u), logical(1)), , drop = FALSE]
  sum(grepl("^bancos\\|C1\\|", a$clave))
}
shared_de <- function(u) list(
  interco_v2 = function() list(ar_prefix = "C", ap_prefix = "P", companies = list()),
  company_map = function() CMAP, ic_mode = list(AR = function() "exclude", AP = function() "exclude"),
  df_combined_AR = function() NULL, df_combined_AP = function() NULL, pagar_hoy_db = function() NULL,
  pasivos_provisions_db = function() NULL, sap_snapshot_info = function() list(),
  effective_client_id = function() CID, home_client_id = function() CID,
  usuario = function() list(user = u, tier = TOP, permisos = permisos_resueltos(TOP)),
  current_user_info = function() list(user = u, name = u, is_staff = FALSE),
  tier_efectivo = function() TOP, fx_fix = function() NULL, moneda_base_cliente = function() list(moneda = "MXN"),
  bancos_confirmados = shiny::reactiveVal(NULL))

sembrar()
r <- list()
sh <- shared_de("beto")
suppressWarnings(suppressMessages(shiny::testServer(panoramaServer,
  args = list(shared = sh, activa = shiny::reactive(FALSE), tz = shiny::reactive("UTC")), {
    session$flushReact()
    # beto confirms the payment while a read the publication needs fails.
    cf <- confirmacion()
    assign(.k(S3_KEYS$bancos_confirmados, CID), cf, envir = .mem)
    .no_leer <<- .PREFERENCIAS_KEY
    sh$bancos_confirmados(cf); session$flushReact()
    r$tras_falla <<- pagadas_de("ana"); r$llamadas_falla <<- LLAMADAS
    # The read works again: the next cycle publishes it.
    .no_leer <<- character()
    session$elapse(PANORAMA_REFRESCO_MS + 1000)
    r$tras_reintento <<- pagadas_de("ana"); r$llamadas_reintento <<- LLAMADAS
    # More cycles and the same confirmations again: nothing more.
    session$elapse(PANORAMA_REFRESCO_MS * 3)
    sh$bancos_confirmados(dplyr::bind_rows(cf, cf[0, ])); session$flushReact()
    r$al_final <<- pagadas_de("ana"); r$llamadas_final <<- LLAMADAS
  })))

ok("1 the first publication fails (unreadable preferences): no notice yet",
   identical(r$tras_falla, 0L) && r$llamadas_falla >= 1L)
ok("2 the next cycle tries again and ana (who asked for it) gets «pagada»",
   identical(r$tras_reintento, 1L) && r$llamadas_reintento > r$llamadas_falla)
ok("3 once it worked: no duplicate and no more attempts (the key is done)",
   identical(r$al_final, 1L) && r$llamadas_final == r$llamadas_reintento)
ok("4 the author (beto) never gets it", identical(pagadas_de("beto"), 0L))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
