# =============================================================================
# tests/test_t67_sin_networks.R
# TEMA 6-7 (c): no client sees another client's names.
# Grupo › Empresas started a client with no group config at «Networks Group»
# as ITS name (R/empresas_module.R), and the first save kept it; the forms'
# examples named Networks' companies. Now:
#   A  no string in R/ or app.R names Networks (comments are not strings);
#   B  no file in www/ (js, css, html, i18n) does either;
#   C  the real form (testServer of empresasServer): with no config the name
#      starts empty with a generic example, and saving it empty writes
#      nothing; a client with a name sees its own;
#   D  the examples are tr() keys, in es and en.
# In-memory S3 (tests/helpers/s3_memoria.R), aws.s3 never patched.
# Run from project root:  Rscript tests/test_t67_sin_networks.R
# =============================================================================
cat("=== test_t67_sin_networks ===\n\n")
source("tests/helpers/s3_memoria.R")
suppressPackageStartupMessages(library(shiny))
suppressMessages(source("R/tema_registro.R", encoding = "UTF-8"))

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
PROHIBIDO <- "Networks|Crossdock|NCS[0-9]"

# ── A: R strings ─────────────────────────────────────────────────────────────
archivos_r <- c(list.files("R", pattern = "\\.R$", recursive = TRUE, full.names = TRUE), "app.R")
hallazgos <- unlist(lapply(archivos_r, function(f) {
  pd <- utils::getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8"))
  s  <- pd[pd$token == "STR_CONST" & grepl(PROHIBIDO, pd$text), , drop = FALSE]
  if (nrow(s)) sprintf("%s:%d %s", f, s$line1, s$text) else character()
}))
if (length(hallazgos)) cat(paste0("   ", hallazgos, "\n"), sep = "")
ok("A: no string in R/ or app.R names Networks", !length(hallazgos))

# ── B: www ───────────────────────────────────────────────────────────────────
archivos_www <- list.files("www", pattern = "\\.(js|css|html|json)$", recursive = TRUE, full.names = TRUE)
en_www <- unlist(lapply(archivos_www, function(f) {
  l <- readLines(f, warn = FALSE, encoding = "UTF-8")
  i <- grep(PROHIBIDO, l)
  if (length(i)) sprintf("%s:%d", f, i) else character()
}))
if (length(en_www)) cat(paste0("   ", en_www, "\n"), sep = "")
ok("B: no file in www/ names Networks", !length(en_www))

# ── C: the real form ─────────────────────────────────────────────────────────
for (f in c("R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/monedas.R", "R/hd_columnas.R", "R/hd_table.R",
            "R/pasivos_engine.R", "R/mercado.R", "R/empresas_module.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
.i18n_dir <- file.path(getwd(), "www", "i18n")
puede <- function(usuario, permiso, ...) TRUE
bump_sync_version <- function(...) invisible(NULL)
erp_access_allowed <- function(...) TRUE
sap_creds_source <- function(...) NULL
load_erp_connections <- function(...) .schema_erp_connections()
log_action <- function(...) invisible(NULL)
CID <- "acme"
llave <- function() paste0(CID, "/", S3_KEYS$group_config)

formulario <- function(config, nombre = NULL) {
  gc_rv <- reactiveVal(config); html <- NULL
  shared <- list(
    empresas_db = reactiveVal(.schema_empresas()), company_map = reactive(character()),
    effective_client_id = function() CID, home_client_id = function() CID,
    current_user = function() "ana", usuario = function() list(user = "ana", tier = "dev"),
    current_user_info = reactive(list(tier = "dev", is_staff = FALSE)),
    jump_client_id = function() NULL, visible_initials = function() NULL,
    group_config = gc_rv, sap_data = reactiveVal(NULL),
    moneda_base_cliente = reactive(moneda_base_resolver(gc_rv()$moneda_base)))
  suppressMessages(suppressWarnings(testServer(empresasServer, args = list(shared = shared), {
    html <<- tryCatch(as.character(output$group_config_section$html), error = function(e) "")
    if (!is.null(nombre)) {
      session$setInputs(group_name_input = nombre)
      session$setInputs(btn_save_group_config = 1)
    }
  })))
  html
}
campo <- function(html) regmatches(html, regexpr('<input[^>]*id="[^"]*group_name_input"[^>]*>', html))

s3_memoria_reset(); n0 <- .mem_escrituras
h <- formulario(NULL, nombre = "")
inp <- campo(h)
ok("C1: no config yet: the name starts empty, never «Networks Group»",
   length(inp) == 1L && grepl('value=""', inp, fixed = TRUE) && !grepl("Networks", h))
ok("C2: with a generic example as placeholder",
   grepl(sprintf('placeholder="%s"', tr("tablas.empresas.ej.grupo")), inp, fixed = TRUE))
ok("C3: saving it empty writes nothing (the save refuses an empty name)",
   .mem_escrituras == n0 && !exists(llave(), envir = .mem))
h <- formulario(list(group_name = "Grupo Acme", logo_raw = NULL, logo_ext = "png"))
ok("C4: a client with a name sees its own", grepl('value="Grupo Acme"', campo(h), fixed = TRUE))
h <- formulario(list(group_name = NA_character_, logo_raw = NULL, logo_ext = "png"))
ok("C5: a config whose name is NA starts empty too", grepl('value=""', campo(h), fixed = TRUE))

# ── D: the examples ──────────────────────────────────────────────────────────
lineas <- readLines("R/empresas_module.R", warn = FALSE, encoding = "UTF-8")
src <- paste(lineas, collapse = "\n")
# Line by line: one string with a multibyte character shifts gregexpr's offsets.
llaves <- unique(unlist(regmatches(lineas, gregexpr("tablas[.]empresas[.]ej[.][a-z_]+", lineas, perl = TRUE))))
es <- jsonlite::fromJSON("www/i18n/es.json"); en <- jsonlite::fromJSON("www/i18n/en.json")
ok("D: the 6 examples are tr() keys with es and en text, none naming a company that exists",
   length(llaves) == 6L && all(llaves %in% names(es)) && all(llaves %in% names(en)) &&
     !any(grepl(PROHIBIDO, c(unlist(es[llaves]), unlist(en[llaves])))) &&
     !grepl('placeholder = "Ej', src, fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail) 1L else 0L)
