# =============================================================================
# tests/test_t165_apagar.R
# T165 §5. Turning approvals off made «Por aprobar» and «Devuelta» open with
# no warning. Now:
#   A  .req_aprobacion_pendientes_de(): what waits (por aprobar + devuelta,
#      not the trash, not decided, not from before the switch), and its sum
#      per currency; req_aprobacion_pendientes(): a failed read is NULL;
#   B  the real Guardar of empresasServer (testServer): off with pending ->
#      nothing written until «Apagar» is confirmed, then it goes off and the
#      Actividad line says how many were pending; off with none -> saves at
#      once; the confirmation counts only for its own save.
# Run from project root:  Rscript tests/test_t165_apagar.R
# =============================================================================
cat("=== test_t165_apagar ===\n\n")
source("tests/helpers/s3_memoria.R")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
suppressPackageStartupMessages(library(shiny))
for (f in c("R/tier_registry.R", "R/permisos.R", "R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/monedas.R",
            "R/hd_columnas.R", "R/hd_table.R", "R/mercado.R", "R/pasivos_engine.R", "R/tema_registro.R", "R/zona.R",
            "R/requisiciones_persistence.R", "R/empresas_module.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
.i18n_dir <- file.path(getwd(), "www", "i18n")

CID <- "acme"
KG <- paste0(CID, "/", S3_KEYS$group_config)
KR <- paste0(CID, "/", REQ_KEYS$requisiciones); KA <- paste0(CID, "/", REQ_KEYS$aprobaciones)
DESDE <- as.POSIXct("2026-12-01 12:00:00", tz = "UTC")
encendida <- list(group_name = "Grupo Acme", moneda_base = "MXN", req_aprobacion = TRUE, req_aprobacion_desde = DESDE)
una_req <- function(id, dias, monto = NA_real_, moneda = NA_character_, papelera = FALSE)
  tibble::tibble(id = id, folio = id, titulo = id, creado_por = "dani", creado = DESDE + dias * 86400,
                 monto = monto, moneda = moneda, papelera_en = if (papelera) DESDE + 9 * 86400 else as.POSIXct(NA, tz = "UTC"))
REQS <- .normalize(dplyr::bind_rows(
  una_req("r1", 1, 1000, "MXN"),                     # por aprobar
  una_req("r2", 2, 2000, "MXN"),                     # devuelta
  una_req("r3", 3, 5000, "MXN"),                     # rechazada
  una_req("r4", 4, 7000, "MXN", papelera = TRUE),    # in the trash
  una_req("r5", -3, 9000, "MXN"),                    # from before the switch (approved by itself)
  una_req("r6", 5, 50, "USD"),                       # por aprobar, other currency
  una_req("r7", 6),                                  # por aprobar, no amount
  una_req("r8", 7, 300, "MXN")), .schema_requisiciones)   # aprobada
APROB <- .normalize(tibble::tibble(id = c("a2", "a3", "a8"), requisicion_id = c("r2", "r3", "r8"),
  decision = c("devuelta", "rechazada", "aprobada"), comentario = c("falta", "no", NA), por = "jefe",
  en = DESDE + 8 * 86400), .schema_req_aprobaciones)

# ── A. What waits ────────────────────────────────────────────────────────────
p <- .req_aprobacion_pendientes_de(REQS, APROB, .req_config_de(encendida))
ok("A1 esperan 4: por aprobar y devuelta, sin la papelera, la rechazada, la aprobada ni la de antes",
   identical(p$n, 4L))
ok("A2 la suma por moneda, de las que tienen monto: 3,000 MXN y 50 USD",
   isTRUE(all.equal(p$montos[["MXN"]], 3000)) && isTRUE(all.equal(p$montos[["USD"]], 50)) && length(p$montos) == 2L)
ok("A3 sin requisiciones: 0", identical(.req_aprobacion_pendientes_de(REQS[0, ], APROB, .req_config_de(encendida))$n, 0L))
s3_memoria_reset(); assign(KR, REQS, envir = .mem); assign(KA, APROB, envir = .mem); assign(KG, encendida, envir = .mem)
ok("A4 req_aprobacion_pendientes() lee el cliente", identical(req_aprobacion_pendientes(CID)$n, 4L))
.mem_falla <- KR
ok("A5 una lectura fallida es NULL (no se sabe), nunca «ninguna»", is.null(req_aprobacion_pendientes(CID)))
.mem_falla <- character()

# ── B. The real Guardar ──────────────────────────────────────────────────────
bump_sync_version <- function(...) invisible(NULL)
erp_access_allowed <- function(...) TRUE
sap_creds_source <- function(...) NULL
load_erp_connections <- function(...) .schema_erp_connections()
LOGS <- list()
log_action <- function(..., action = NULL, description = NULL) { LOGS[[length(LOGS) + 1L]] <<- list(a = action %||% "?", d = description %||% ""); invisible(NULL) }
guardados <- function() Filter(function(l) identical(l$a, "guardar_config_grupo"), LOGS)
YO <- list(user = "luis", tier = "x", permisos = stats::setNames(rep(TRUE, length(permisos_claves())), permisos_claves()))
# One session over S3 with `reqs`: the form says "off", then Guardar, then (optionally) «Apagar».
correr <- function(reqs, confirmar = FALSE, otra_vez = FALSE) {
  s3_memoria_reset(); assign(KR, reqs, envir = .mem); assign(KA, APROB, envir = .mem); assign(KG, encendida, envir = .mem)
  LOGS <<- list(); paso <- list()
  gc_rv <- reactiveVal(.group_config_completar(encendida))
  shared <- list(
    empresas_db = reactiveVal(.schema_empresas()), company_map = reactive(character()),
    effective_client_id = function() CID, home_client_id = function() CID,
    current_user = function() "luis", usuario = function() YO,
    current_user_info = reactive(list(tier = "x", is_staff = FALSE)),
    jump_client_id = function() NULL, visible_initials = function() NULL,
    group_config = gc_rv, sap_data = reactiveVal(NULL),
    moneda_base_cliente = reactive(moneda_base_resolver(gc_rv()$moneda_base)))
  testServer(empresasServer, args = list(shared = shared), {
    session$setInputs(group_name_input = "Grupo Acme", moneda_base_input = "MXN", req_aprobacion_input = FALSE)
    session$setInputs(btn_save_group_config = 1)
    paso$antes <<- get(KG, envir = .mem)$req_aprobacion
    if (confirmar) session$setInputs(req_apagar_confirmar = 1)
    if (otra_vez) {   # after a confirmed save: switched back on elsewhere, a new Guardar must ask again
      assign(KG, encendida, envir = .mem); gc_rv(.group_config_completar(encendida)); LOGS <<- list()
      session$setInputs(btn_save_group_config = 2)
      paso$otra <<- get(KG, envir = .mem)$req_aprobacion
    }
  })
  c(paso, list(despues = get(KG, envir = .mem)$req_aprobacion))
}

b1 <- tryCatch(correr(REQS), error = function(e) { message("  ERROR: ", conditionMessage(e)); list() })
ok("B1 apagar con 4 pendientes: no se guarda nada hasta confirmar", isTRUE(b1$antes) && isTRUE(b1$despues) && !length(guardados()))
b2 <- tryCatch(correr(REQS, confirmar = TRUE), error = function(e) { message("  ERROR: ", conditionMessage(e)); list() })
ok("B2 al confirmar «Apagar» se apaga", isTRUE(b2$antes) && identical(b2$despues, FALSE))
ok("B3 y en Actividad queda «apagó la aprobación de requisiciones con 4 pendientes»",
   length(guardados()) == 1L && grepl("apagó la aprobación de requisiciones con 4 pendientes", guardados()[[1]]$d, fixed = TRUE))
b4 <- tryCatch(correr(REQS[REQS$id %in% c("r3", "r5", "r8"), ]), error = function(e) { message("  ERROR: ", conditionMessage(e)); list() })
ok("B4 sin pendientes se apaga al guardar, sin preguntar (y Actividad dice 0)", identical(b4$antes, FALSE) &&
     length(guardados()) == 1L && grepl("con 0 pendientes", guardados()[[1]]$d, fixed = TRUE))
b5 <- tryCatch(correr(REQS, confirmar = TRUE, otra_vez = TRUE), error = function(e) { message("  ERROR: ", conditionMessage(e)); list() })
ok("B5 la confirmación vale solo para su guardado: el siguiente vuelve a preguntar", isTRUE(b5$otra) && !length(guardados()))
ok("B6 el texto de la confirmación cuenta y suma (es)", grepl("4 requisiciones esperan aprobación", as.character(.emp_confirmar_apagado(NS("x"), p)), fixed = TRUE))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
