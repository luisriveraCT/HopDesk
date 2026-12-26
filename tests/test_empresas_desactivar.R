# =============================================================================
# tests/test_empresas_desactivar.R
# Empresas: «Desactivar» set deleted = TRUE too, so the company left the list
# and nothing on screen could bring it back. Now it only sets activa = FALSE:
#   1  the company stays in the list as inactive, deleted stays FALSE, and
#      the company map (what Calendario, Agenda... read) leaves it out, as it
#      already did for any inactive company;
#   2  editing it with "Activa" on brings it back, map included;
#   3  ⊘ shows only on an active company;
#   4  without can_manage_empresas, saving or a row action says so (an error
#      notice) and writes nothing -- it used to stop without a word.
# The real empresasServer (testServer) over the in-memory S3.
# Against master, 1 and 3 fail, and 4 has no notice.
# Run from project root:  Rscript tests/test_empresas_desactivar.R
# =============================================================================
cat("=== test_empresas_desactivar ===\n\n")
source("tests/helpers/s3_memoria.R")
suppressPackageStartupMessages({ library(shiny) })
for (f in c("R/i18n.R", "R/tier_registry.R", "R/permisos.R", "R/hd_registro.R", "R/hd_piezas.R", "R/monedas.R",
            "R/hd_columnas.R", "R/hd_table.R", "R/empresas_module.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
.i18n_dir <- file.path(getwd(), "www", "i18n")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

PUEDE <- TRUE
puede <- function(usuario, permiso, ...) PUEDE
bump_sync_version <- function(...) invisible(NULL)
erp_access_allowed <- function(...) TRUE
sap_creds_source <- function(...) NULL
load_erp_connections <- function(...) .schema_erp_connections()
rename_empresa_initials <- function(...) invisible(character())
LOGS <- character(); AVISOS <- character()
log_action <- function(..., action = NULL) { LOGS <<- c(LOGS, action %||% "?"); invisible(NULL) }
showNotification <- function(ui, ..., type = "default") { AVISOS <<- c(AVISOS, type); invisible(NULL) }

emp <- function(id, ini, rfc) .normalize(tibble::tibble(
  id = id, account_code = sprintf("E%04d", seq_along(id)), initials = ini, razon_social = paste(ini, "SA"),
  nombre_corto = ini, nombres_alt = "[]", rfc = rfc, activa = TRUE, deleted = FALSE,
  created_at = "2026-01-01", updated_at = "2026-01-01"), .schema_empresas)
k <- function(cid) paste0(cid, "/", S3_KEYS$empresas)
leer <- function(cid) get(k(cid), envir = .mem)
sembrar <- function() {
  s3_memoria_reset(); LOGS <<- character(); AVISOS <<- character(); PUEDE <<- TRUE
  assign(k("a"), emp(c("a1", "a2"), c("AA", "AB"), c("AAA010101AA1", "AAB010101AA2")), envir = .mem)
}
nuevo_shared <- function(cid0) {
  db <- reactiveVal(leer(cid0))
  list(
    empresas_db = db, company_map = reactive(.company_map_from_empresas(db())),
    effective_client_id = function() cid0, home_client_id = function() cid0,
    current_user = function() "ana", usuario = function() list(user = "ana", tier = "dev"),
    current_user_info = reactive(list(tier = "dev", is_staff = FALSE)),
    jump_client_id = function() NULL, visible_initials = function() NULL,
    group_config = reactiveVal(NULL), sap_data = reactiveVal(NULL))
}
editar_activa <- function(session, activa) {
  session$setInputs(edit_initials = "AA", edit_razon_social = "AA SA", edit_nombre_corto = "AA",
                    edit_rfc = "AAA010101AA1", edit_activa = activa, edit_nombres_alt = "")
  session$setInputs(btn_save_edit = as.numeric(Sys.time()))
}

# ── 1-3. Deactivate, still listed, reactivate ────────────────────────────────
sembrar()
s <- nuevo_shared("a")
vista <- NULL; acciones <- NULL; mapa_off <- NULL; mapa_on <- NULL; tras <- NULL
testServer(empresasServer, args = list(shared = s), {
  .desactivar_empresa("a1")
  vista    <<- empresas_rv()$initials
  t        <- empresas_tabla()
  acciones <<- setNames(t$.acciones, t$initials)
  mapa_off <<- names(s$company_map())
  tras     <<- leer("a")
  selected_id("a1")
  editar_activa(session, TRUE)
  mapa_on  <<- names(s$company_map())
})
fila <- tras[tras$id == "a1", ]
ok("1a «Desactivar» sets activa = FALSE and leaves deleted FALSE",
   identical(fila$activa, FALSE) && !isTRUE(fila$deleted))
ok("1b the company stays in the Empresas list", setequal(vista, c("AA", "AB")))
ok("1c the company map leaves it out (as any inactive company)", setequal(mapa_off, "AB"))
ok("2a editing it with «Activa» on brings it back (saved activa = TRUE)",
   isTRUE(leer("a")$activa[leer("a")$id == "a1"]))
ok("2b ... and the company map has it again", setequal(mapa_on, c("AA", "AB")))
ok("3a ⊘ (desactivar) is not offered on the inactive company",
   !is.null(acciones) && !grepl("desactivar", acciones[["AA"]], fixed = TRUE))
ok("3b ... and is offered on an active one", grepl("desactivar", acciones[["AB"]], fixed = TRUE))

# ── 4. Without the permission: a notice, nothing written ─────────────────────
sembrar()
s <- nuevo_shared("a"); n0 <- .mem_escrituras
NEGADOS <- 0L
permiso_denegado_texto <- function(u, permiso) { NEGADOS <<- NEGADOS + 1L; "sin permiso" }   # puede_o_avisa()'s notice
testServer(empresasServer, args = list(shared = s), {
  PUEDE <<- FALSE
  session$setInputs(new_initials = "AX", new_razon_social = "AX SA", new_nombre_corto = "",
                    new_rfc = "AAX010101AA3", new_nombres_alt = "", new_activa = TRUE)
  session$setInputs(btn_save_new_empresa = 1)
  selected_id("a1")
  editar_activa(session, FALSE)
})
ok("4a nothing is written without can_manage_empresas", .mem_escrituras == n0)
ok("4b each attempt says so (puede_o_avisa's notice, twice), no log", NEGADOS == 2L && !length(LOGS))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
