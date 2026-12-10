# =============================================================================
# tests/test_t165_periodos.R
# T165 §3. «desde» was set once and never moved: a requisition created while
# approvals were OFF asked for one when they were turned back on (seen in the
# T164 walkthrough). Now group_config keeps req_aprobacion_periodos
# (inicio/fin, fin NA = still on), recalculated on S3's fresh copy inside
# modificar_group_config(), outside .GROUP_CONFIG_UNIDADES (the Integrador's
# rule: the transition against FRESCO, after the rebase):
#   1  deduced with no field (no migration): on = open since desde; off with
#      a date = [desde, desde]; never on = none; on with no date = always;
#   2  on, off, on again: two periods, desde unmoved;
#   3  what needs approval: inside a period only -- the one created in the
#      gap does not; the ones from before the first one neither;
#   4  two sessions turning it on almost at once open ONE period; a save
#      that does not touch the switch leaves the field as S3 has it;
#   5  prod's case (on, no field) and dev's (off with a date, no field).
# Run from the repo root: Rscript tests/test_t165_periodos.R
# =============================================================================
cat("=== test_t165_periodos ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(a, b) if (is.null(a)) b else a
.tomar <- function(archivo, nombres) {
  for (e in parse(archivo, keep.source = FALSE, encoding = "UTF-8"))
    if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]])[1] %in% nombres)
      eval(e, globalenv())
}
.tomar("R/global.R", "S3_KEYS")
.tomar("R/persistence.R", c(".schema_group_config", ".group_config_completar", ".GROUP_CONFIG_UNIDADES",
                            ".group_config_rebase", "modificar_group_config", ".group_config_diferencia",
                            ".group_config_fecha_aprobacion", ".s3_leer_para_escribir"))
.tomar("R/requisiciones_persistence.R", c(".req_config_de", ".req_periodos_leer", ".REQ_SIEMPRE",
                                          ".req_periodos_actualizar", ".req_aprobacion_requerida"))

.mem <- new.env()
.s3_key <- function(key, client_id = NULL) paste0(client_id, "/", key)
.s3_read_with <- function(key, client_id = NULL) .mem[[paste0(client_id, "/", key)]]
.s3_existe <- function(key, client_id) !is.null(.mem[[paste0(client_id, "/", key)]])
.s3_preload_cache <- new.env(); .s3_missing_cache <- new.env()
.s3_write <- function(obj, key, client_id = NULL, evento = NULL, ...) assign(paste0(client_id, "/", key), obj, envir = .mem)
CID <- "cli"; KG <- paste0(CID, "/", S3_KEYS$group_config)
actual <- function() .group_config_completar(.mem[[KG]])
# A save exactly as the Ajustes card does it (R/empresas_module.R).
guardar <- function(cambiar, base, ahora) {
  cfg <- cambiar(base)
  modificar_group_config(function(fresco)
    .req_periodos_actualizar(.group_config_fecha_aprobacion(.group_config_rebase(cfg, base, fresco), fresco, ahora), fresco, ahora),
    client_id = CID)
}
on  <- function(c) { c$req_aprobacion <- TRUE; c }
off <- function(c) { c$req_aprobacion <- FALSE; c }
T1 <- as.POSIXct("2026-12-01 15:00:00", tz = "UTC"); T2 <- T1 + 86400; T3 <- T2 + 86400
H <- 1800   # half an hour
periodos <- function() .req_config_de(actual())$periodos
necesita <- function(creados) .req_aprobacion_requerida(data.frame(creado = creados, ligada_en = as.POSIXct(NA, tz = "UTC")), actual())

# ── 1. Deduced, no field ─────────────────────────────────────────────────────
d_on  <- .req_config_de(list(req_aprobacion = TRUE,  req_aprobacion_desde = T1))$periodos
d_off <- .req_config_de(list(req_aprobacion = FALSE, req_aprobacion_desde = T1))$periodos
ok("1a encendida con fecha y sin el campo: un periodo abierto desde esa fecha",
   nrow(d_on) == 1L && identical(d_on$inicio, T1) && is.na(d_on$fin))
ok("1b apagada con fecha: [desde, desde], vacío", nrow(d_off) == 1L && identical(d_off$inicio, T1) && identical(d_off$fin, T1))
ok("1c nunca encendida: ninguno", nrow(.req_config_de(list(group_name = "x"))$periodos) == 0L && nrow(.req_config_de(NULL)$periodos) == 0L)
ok("1d encendida sin fecha legible: abierto desde siempre (falla cerrada)",
   isTRUE(.req_aprobacion_requerida(data.frame(creado = T1, ligada_en = as.POSIXct(NA, tz = "UTC")), list(req_aprobacion = TRUE))))
ok("1e una config ya resuelta (activo/desde) también trae periodos", nrow(.req_config_de(list(activo = TRUE, desde = T1))$periodos) == 1L)

# ── 2. On, off, on ───────────────────────────────────────────────────────────
guardar(on, actual(), T1)
ok("2a encender abre un periodo en ese momento (y fija desde)", nrow(periodos()) == 1L &&
     identical(periodos()$inicio, T1) && is.na(periodos()$fin) && identical(actual()$req_aprobacion_desde, T1))
guardar(off, actual(), T2)
ok("2b apagar lo cierra", nrow(periodos()) == 1L && identical(periodos()$fin, T2))
guardar(on, actual(), T3)
ok("2c reencender abre otro; desde no se mueve", nrow(periodos()) == 2L && identical(periodos()$inicio[2], T3) &&
     is.na(periodos()$fin[2]) && identical(actual()$req_aprobacion_desde, T1))

# ── 3. What needs an approval ────────────────────────────────────────────────
n <- necesita(c(T1 - H, T1 + H, T2 + H, T3 + H))
ok("3a antes del primero no; dentro del primero sí; en el hueco NO; dentro del segundo sí",
   identical(n, c(FALSE, TRUE, FALSE, TRUE)))
ok("3b el borde: lo creado justo al apagar ya no; justo al encender sí", identical(necesita(c(T2, T3)), c(FALSE, TRUE)))
guardar(off, actual(), T3 + 2 * H)
ok("3c apagada, nada pide aprobación", !any(necesita(c(T1 + H, T3 + H))))

# ── 4. Two sessions, and saves that do not touch the switch ─────────────────
rm(list = ls(.mem), envir = .mem)
base_A <- actual(); base_B <- actual()
guardar(on, base_A, T1)                      # A turns it on
guardar(on, base_B, T1 + 60)                 # B, from the same stale copy, a minute later
ok("4a dos sesiones que encienden casi a la vez abren UN periodo (la segunda lo ve abierto en S3)",
   nrow(periodos()) == 1L && identical(periodos()$inicio, T1))
guardar(function(c) { c$group_name <- "Otro"; c }, base_A, T2)   # stale copy, only the name
ok("4b un guardado que solo cambia el nombre deja los periodos como en S3", nrow(periodos()) == 1L && is.na(periodos()$fin))
base_C <- actual(); guardar(off, actual(), T2); guardar(on, actual(), T3)
guardar(function(c) { c$moneda_base <- "USD"; c }, base_C, T3 + H)
ok("4c una sesión vieja que guarda otra cosa no borra el periodo que otra cerró y abrió", nrow(periodos()) == 2L)

# ── 5. The files that exist today ────────────────────────────────────────────
assign(KG, list(group_name = "Networks", req_aprobacion = TRUE, req_aprobacion_desde = T1), envir = .mem)   # prod
ok("5a prod (encendida, sin el campo): lo de después pide aprobación, lo de antes no",
   identical(necesita(c(T1 - H, T1 + H)), c(FALSE, TRUE)))
guardar(function(c) { c$group_name <- "Networks SA"; c }, actual(), T2)
ok("5b un guardado sin tocar el interruptor no escribe el campo (sigue deducido)", is.null(.mem[[KG]]$req_aprobacion_periodos))
guardar(off, actual(), T2)
ok("5c apagarla escribe el periodo deducido, ya cerrado", nrow(periodos()) == 1L && identical(periodos()$inicio, T1) && identical(periodos()$fin, T2))
assign(KG, list(group_name = "Dev", req_aprobacion = FALSE, req_aprobacion_desde = T1), envir = .mem)        # dev
guardar(on, actual(), T3)
ok("5d dev (apagada con fecha): al encender, lo creado entre la fecha y hoy NO pide aprobación",
   identical(necesita(c(T1 + H, T2, T3 + H)), c(FALSE, FALSE, TRUE)) && identical(actual()$req_aprobacion_desde, T1))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
