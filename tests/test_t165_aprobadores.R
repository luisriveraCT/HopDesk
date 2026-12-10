# =============================================================================
# tests/test_t165_aprobadores.R
# T165 §4. Ajustes said nothing about who can approve, and approvals could
# be turned on with nobody able to: every requisition then waits for nobody.
# Now:
#   A  req_aprobadores(): who may approve (the approval notices' rule, by
#      shown name); a failed read is NULL, never "nobody";
#   B  .req_aprobacion_bloqueada(): only turning it ON with 0 is refused;
#      one already on is kept or turned off; an unread list never blocks;
#   C  the real Ajustes card and Guardar of empresasServer (testServer) with
#      0, 1 and 2 approvers: the line next to the box, the disabled box with
#      0, and the save that refuses 0 and lets 1 through.
# Run from project root:  Rscript tests/test_t165_aprobadores.R
# =============================================================================
cat("=== test_t165_aprobadores ===\n\n")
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
            "R/hd_columnas.R", "R/hd_table.R", "R/mercado.R", "R/pasivos_engine.R", "R/tema_registro.R", "R/zona.R", "R/requisiciones_persistence.R", "R/empresas_module.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
.i18n_dir <- file.path(getwd(), "www", "i18n")

CID <- "acme"
KU <- paste0(CID, "/", S3_KEYS$usuarios); KG <- paste0(CID, "/", S3_KEYS$group_config)
# A client tier that approves and one that sees requisitions but does not (from the registry).
aprueba <- function(t) isTRUE(permisos_resueltos(t)[["can_approve_requisiciones"]])
ve      <- function(t) isTRUE(permisos_resueltos(t)[["can_view_requisiciones"]])
T_SI <- Filter(aprueba, niveles_cliente())[1]
T_NO <- Filter(function(t) ve(t) && !aprueba(t), niveles_cliente())[1]
usuarios <- function(...) {
  f <- list(...)
  data.frame(username = vapply(f, `[[`, "", "u"), display_name = vapply(f, function(x) x$n %||% NA_character_, ""),
             tier = vapply(f, `[[`, "", "t"), permisos = vapply(f, function(x) x$p %||% "{}", ""),
             deleted = vapply(f, function(x) isTRUE(x$borrado), NA), stringsAsFactors = FALSE)
}
ninguno <- usuarios(list(u = "dani", t = T_NO), list(u = "ana", t = T_SI, borrado = TRUE))
uno     <- usuarios(list(u = "dani", t = T_NO), list(u = "jefe", n = "Ana Jefa", t = T_SI))
dos     <- usuarios(list(u = "dani", t = T_NO, p = '{"can_approve_requisiciones":true}'), list(u = "jefe", n = "Ana Jefa", t = T_SI))

# ── A. Who may approve ───────────────────────────────────────────────────────
ok("A0 el registro tiene un nivel de cliente que aprueba y uno que solo ve", length(T_SI) == 1L && length(T_NO) == 1L)
ok("A1 nadie: el de nivel sin permiso no cuenta, el borrado tampoco", identical(length(.req_aprobadores_de(ninguno, NULL)), 0L))
ok("A2 uno: por su nombre visible, con su usuario como llave",
   identical(.req_aprobadores_de(uno, NULL), c(jefe = "Ana Jefa")))
ok("A3 un permiso propio cuenta (dani con «Aprobar» encendido); sin nombre visible sale el usuario",
   setequal(names(.req_aprobadores_de(dos, NULL)), c("dani", "jefe")) && "dani" %in% .req_aprobadores_de(dos, NULL))
s3_memoria_reset(); assign(KU, uno, envir = .mem)
ok("A4 req_aprobadores() lee los usuarios del cliente", identical(req_aprobadores(CID), c(jefe = "Ana Jefa")))
.mem_falla <- KU
ok("A5 una lectura fallida es NULL (no se sabe), nunca «nadie»", is.null(req_aprobadores(CID)))
.mem_falla <- character()

# ── B. What the switch may do ────────────────────────────────────────────────
vacio <- character()
ok("B1 encender con 0 se bloquea", .req_aprobacion_bloqueada(vacio, FALSE, TRUE))
ok("B2 con 1 no se bloquea", !.req_aprobacion_bloqueada(c(jefe = "Ana"), FALSE, TRUE))
ok("B3 ya encendida con 0: se puede dejar así o apagar", !.req_aprobacion_bloqueada(vacio, TRUE, TRUE) &&
     !.req_aprobacion_bloqueada(vacio, TRUE, FALSE))
ok("B4 sin lectura (NULL) nunca bloquea", !.req_aprobacion_bloqueada(NULL, FALSE, TRUE))
ok("B5 apagada y sin tocarla, no hay nada que bloquear", !.req_aprobacion_bloqueada(vacio, FALSE, FALSE))

# ── C. The real card and Guardar ─────────────────────────────────────────────
bump_sync_version <- function(...) invisible(NULL)
erp_access_allowed <- function(...) TRUE
sap_creds_source <- function(...) NULL
load_erp_connections <- function(...) .schema_erp_connections()
LOGS <- character()
log_action <- function(..., action = NULL) { LOGS <<- c(LOGS, action %||% "?"); invisible(NULL) }
YO <- list(user = "luis", tier = "x", permisos = stats::setNames(rep(TRUE, length(permisos_claves())), permisos_claves()))
semilla <- list(group_name = "Grupo Acme", moneda_base = "MXN")
# One session: its copy, its users; `inputs` then (optionally) Guardar. Returns the card's HTML and S3's config.
correr <- function(us, copia = semilla, inputs = NULL, guardar = FALSE) {
  s3_memoria_reset(); assign(KU, us, envir = .mem); assign(KG, copia, envir = .mem); LOGS <<- character()
  gc_rv <- reactiveVal(.group_config_completar(copia)); html <- NULL
  shared <- list(
    empresas_db = reactiveVal(.schema_empresas()), company_map = reactive(character()),
    effective_client_id = function() CID, home_client_id = function() CID,
    current_user = function() "luis", usuario = function() YO,
    current_user_info = reactive(list(tier = "x", is_staff = FALSE)),
    jump_client_id = function() NULL, visible_initials = function() NULL,
    group_config = gc_rv, sap_data = reactiveVal(NULL),
    moneda_base_cliente = reactive(moneda_base_resolver(gc_rv()$moneda_base)))
  testServer(empresasServer, args = list(shared = shared), {
    html <<- paste(as.character(output$group_config_section$html), collapse = "")
    if (length(inputs)) do.call(session$setInputs, inputs)
    if (guardar) session$setInputs(btn_save_group_config = 1)
  })
  list(html = html, cfg = get(KG, envir = .mem))
}
casilla_deshabilitada <- function(h) grepl('id="[^"]*req_aprobacion_input"[^>]*disabled|disabled[^>]*id="[^"]*req_aprobacion_input"', h)
texto <- function(clave, ...) as.character(htmltools::htmlEscape(tr(clave, ...)))

r0 <- tryCatch(correr(ninguno), error = function(e) { message("  ERROR: ", conditionMessage(e)); list() })
ok("C0 con 0: la tarjeta dice que nadie puede aprobar y la casilla está deshabilitada",
   grepl(texto("requisiciones.aprobacion.ajuste.aprobadores.cero"), r0$html, fixed = TRUE) && casilla_deshabilitada(r0$html))
r1 <- tryCatch(correr(uno), error = function(e) { message("  ERROR: ", conditionMessage(e)); list() })
ok("C1 con 1: avisa que solo «Ana Jefa» aprueba, y la casilla se puede usar",
   grepl(texto("requisiciones.aprobacion.ajuste.aprobadores.uno", nombre = "Ana Jefa"), r1$html, fixed = TRUE) && !casilla_deshabilitada(r1$html))
r2 <- tryCatch(correr(dos), error = function(e) { message("  ERROR: ", conditionMessage(e)); list() })
ok("C2 con 2: «Pueden aprobar 2 personas» con los nombres, sin aviso",
   grepl(texto("requisiciones.aprobacion.ajuste.aprobadores.otros", n = 2, nombres = paste(.req_aprobadores_de(dos, NULL), collapse = ", ")), r2$html, fixed = TRUE) &&
     !grepl("alert-warning py-2 small", r2$html, fixed = TRUE))

g0 <- tryCatch(correr(ninguno, inputs = list(group_name_input = "Grupo Acme", moneda_base_input = "MXN", req_aprobacion_input = TRUE), guardar = TRUE),
               error = function(e) { message("  ERROR: ", conditionMessage(e)); list(cfg = list(req_aprobacion = NA)) })
ok("C3 Guardar con 0 y la casilla marcada (navegador alterado): no se enciende ni se escribe",
   !isTRUE(g0$cfg$req_aprobacion) && !("guardar_config_grupo" %in% LOGS))
g1 <- tryCatch(correr(uno, inputs = list(group_name_input = "Grupo Acme", moneda_base_input = "MXN", req_aprobacion_input = TRUE), guardar = TRUE),
               error = function(e) { message("  ERROR: ", conditionMessage(e)); list(cfg = list()) })
ok("C4 Guardar con 1: se enciende", isTRUE(g1$cfg$req_aprobacion))
encendida <- c(semilla, list(req_aprobacion = TRUE, req_aprobacion_desde = as.POSIXct("2026-12-01", tz = "UTC")))
g2 <- tryCatch(correr(ninguno, copia = encendida, inputs = list(group_name_input = "Grupo Acme", moneda_base_input = "MXN", req_aprobacion_input = FALSE), guardar = TRUE),
               error = function(e) { message("  ERROR: ", conditionMessage(e)); list(cfg = list(req_aprobacion = TRUE)) })
ok("C5 ya encendida y con 0: apagarla sí se guarda", identical(g2$cfg$req_aprobacion, FALSE))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
