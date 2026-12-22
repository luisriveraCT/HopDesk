# =============================================================================
# tests/test_pan_ajustes_empresas.R
# Panorama's two client settings in Empresas › Configuración del grupo:
# req_recordar_dias (every how many days a requisition to provision comes
# back) and panorama_antes_max (how many seen items «Antes» holds). Through
# the real Guardar of empresasServer (testServer) over the in-memory S3:
#   1  a value is saved as an integer; empty = NA (the default)
#   2  out of range, not whole or a fraction: refused, nothing written
#   3  the card draws both inputs with the client's value, labels from the
#      dictionary
#   4  what Panorama reads back (panorama_ajustes()) is what was saved
# Needs feat/f-grupo-recordar (the schema). Must FAIL without this change.
# Run from project root:  Rscript --vanilla tests/test_pan_ajustes_empresas.R
# =============================================================================
cat("=== test_pan_ajustes_empresas ===\n\n")
source("tests/helpers/s3_memoria.R")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
CID <- "acme"
KEY <- paste0(CID, "/", S3_KEYS$group_config)
poner <- function(x) assign(KEY, x, envir = .mem)
leer  <- function() get(KEY, envir = .mem)

suppressPackageStartupMessages(library(shiny))
for (f in c("R/tier_registry.R", "R/permisos.R", "R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/monedas.R",
            "R/hd_columnas.R", "R/hd_table.R", "R/mercado.R", "R/pasivos_engine.R", "R/tema_registro.R", "R/zona.R",
            "R/requisiciones_persistence.R", "R/empresas_module.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
# Panorama's settings (R/panorama_datos.R) without the rest of Panorama.
for (e in parse("R/panorama_datos.R", keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(e) && as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]]) &&
      grepl("^(PANORAMA_ANTES_|REQ_RECORDAR_|\\.pan_entero_cfg$|panorama_ajustes$)", as.character(e[[2]])))
    eval(e, envir = globalenv())
# hd_numero_input() (R/ui_components.R) without the rest of the app's UI.
for (e in parse("R/ui_components.R", keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(e) && as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]]) &&
      grepl("^(\\.?hd_numero|HD_NUMERO)", as.character(e[[2]])))
    eval(e, envir = globalenv())
.i18n_dir <- file.path(getwd(), "www", "i18n")
puede <- function(usuario, permiso, ...) TRUE
bump_sync_version <- function(...) invisible(NULL)
erp_access_allowed <- function(...) TRUE
sap_creds_source <- function(...) NULL
load_erp_connections <- function(...) .schema_erp_connections()
req_aprobadores <- function(...) c(beto = "Beto", carla = "Carla")
log_action <- function(...) invisible(NULL)

sesion <- function(copia, inputs, html = FALSE) {
  res <- NULL
  gc_rv <- reactiveVal(copia)
  shared <- list(
    empresas_db = reactiveVal(.schema_empresas()), company_map = reactive(character()),
    effective_client_id = function() CID, home_client_id = function() CID,
    current_user = function() "luis", usuario = function() "luis",
    current_user_info = reactive(list(tier = "dev", is_staff = FALSE)),
    jump_client_id = function() NULL, visible_initials = function() NULL,
    group_config = gc_rv, sap_data = reactiveVal(NULL),
    moneda_base_cliente = reactive(moneda_base_resolver(gc_rv()$moneda_base)))
  testServer(empresasServer, args = list(shared = shared), {
    if (html) res <<- tryCatch(as.character(output$group_config_section$html), error = function(e) "")
    else {
      do.call(session$setInputs, inputs)
      session$setInputs(btn_save_group_config = 1)
      res <<- gc_rv()
    }
  })
  res
}
semilla <- list(group_name = "Grupo Acme", moneda_base = "MXN")
guardar <- function(inputs) {
  base <- .group_config_completar(leer())
  invisible(suppressMessages(suppressWarnings(tryCatch(sesion(base, c(list(group_name_input = "Grupo Acme", moneda_base_input = "MXN"), inputs)),
                                             error = function(e) { message("  ERROR: ", conditionMessage(e)); NULL }))))
}

cat("== 1. guardar ==\n")
s3_memoria_reset(); poner(semilla)
guardar(list(req_recordar_dias_input = 15, panorama_antes_max_input = 8))
g <- leer()
ok("1a los dos valores, enteros", identical(g$req_recordar_dias, 15L) && identical(g$panorama_antes_max, 8L))
guardar(list(req_recordar_dias_input = NA, panorama_antes_max_input = 8))
ok("1b vacío = NA (la omisión); el otro no cambia", identical(leer()$req_recordar_dias, NA_integer_) &&
     identical(leer()$panorama_antes_max, 8L))

cat("== 2. rechazos ==\n")
antes <- leer(); n0 <- .mem_escrituras
for (x in list(0, 366, 2.5, -3)) guardar(list(req_recordar_dias_input = x))
for (x in list(0, 61, 7.5)) guardar(list(panorama_antes_max_input = x))
ok("2a fuera de rango o con decimales: nada se escribe", .mem_escrituras == n0 && identical(leer(), antes))

cat("== 3. la tarjeta ==\n")
poner(modifyList(semilla, list(req_recordar_dias = 21L, panorama_antes_max = 9L)))
h <- suppressMessages(suppressWarnings(sesion(.group_config_completar(leer()), NULL, html = TRUE)))
# hd_numero_input(formato = "entero"), never a <input type="number"> (test_sin_numeric_input).
ok("3a los dos campos, con el valor del cliente", grepl('req_recordar_dias_input" type="text" class="form-control hd-numero"', h, fixed = TRUE) &&
     grepl('panorama_antes_max_input" type="text" class="form-control hd-numero"', h, fixed = TRUE) && grepl('value="21"', h, fixed = TRUE) &&
     grepl('value="9"', h, fixed = TRUE))
h0 <- local({ f <- get0("panorama_ajustes", envir = globalenv())
  if (!is.null(f)) { rm("panorama_ajustes", envir = globalenv()); on.exit(assign("panorama_ajustes", f, envir = globalenv())) }
  suppressMessages(suppressWarnings(sesion(.group_config_completar(leer()), NULL, html = TRUE))) })
ok("3c sin los ajustes de Panorama cargados, la tarjeta se dibuja igual (sin ellos)",
   grepl("group_name_input", h0, fixed = TRUE) && !grepl("req_recordar_dias_input", h0, fixed = TRUE))
ok("3b las etiquetas del diccionario", grepl(tr("panorama.ajustes.recordar"), h, fixed = TRUE) &&
     grepl(htmltools::htmlEscape(tr("panorama.ajustes.antes")), h, fixed = TRUE))

cat("== 4. lo que lee Panorama ==\n")
ok("4a panorama_ajustes() lee lo guardado", identical(panorama_ajustes(leer()), list(recordar_dias = 21L, antes_max = 9L)))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
