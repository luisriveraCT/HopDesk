# T138 F1: the client's approvals switch (group_config, R/persistence.R).
#   - req_aprobacion + req_aprobacion_desde are one rebase unit (CM36): one
#     session's switch never mixes with another's date, and another session's
#     other fields (currency, name) survive;
#   - the date is set the first time it goes on and never moves: off and on
#     again keeps it, and another session's earlier date stays;
#   - the save logs both fields (T72 diferencia);
#   - the screen's card and its save are behind can_manage_group_branding.
# Counter-test: on 4b5004ab the schema has no req_aprobacion and
# .group_config_fecha_aprobacion() does not exist.
# Run from the repo root: Rscript tests/test_t138_interruptor.R
cat("=== test_t138_interruptor ===\n\n")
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
.tomar("R/requisiciones_persistence.R", c(".req_config_de", ".req_periodos_leer", ".REQ_SIEMPRE"))   # T165 §3: with its periods

.mem <- new.env(); EVENTOS <- list()
.s3_key <- function(key, client_id = NULL) paste0(client_id, "/", key)
.s3_read_with <- function(key, client_id = NULL) .mem[[paste0(client_id, "/", key)]]
.s3_existe <- function(key, client_id) !is.null(.mem[[paste0(client_id, "/", key)]])
.s3_preload_cache <- new.env(); .s3_missing_cache <- new.env()
.s3_write <- function(obj, key, client_id = NULL, evento = NULL, ...) {
  EVENTOS[[length(EVENTOS) + 1L]] <<- evento
  assign(paste0(client_id, "/", key), obj, envir = .mem)
}
CID <- "cli"
actual <- function() .group_config_completar(.mem[[paste0(CID, "/", S3_KEYS$group_config)]])
# A save as the Ajustes card does it: rebase over S3's current copy, then the date.
guardar <- function(cambiar, base, ahora) {
  cfg <- cambiar(base)
  modificar_group_config(function(fresco) .group_config_fecha_aprobacion(.group_config_rebase(cfg, base, fresco), fresco, ahora),
                         client_id = CID, evento = list(accion = "guardar_config_grupo"))
}
T1 <- as.POSIXct("2026-12-01 15:00:00", tz = "UTC"); T2 <- T1 + 3600; T3 <- T1 + 7200

ok("1 el esquema trae el interruptor apagado (NA) y sin fecha; es una sola unidad de rebase",
   is.na(.schema_group_config()$req_aprobacion) && is.na(.schema_group_config()$req_aprobacion_desde) &&
     any(vapply(.GROUP_CONFIG_UNIDADES, function(u) setequal(u, c("req_aprobacion", "req_aprobacion_desde")), logical(1))))
ok("1b un archivo viejo sin esos campos se lee apagado", !isTRUE(.req_config_de(.group_config_completar(list(group_name = "x")))$activo))

base0 <- actual()
guardar(function(c) { c$req_aprobacion <- TRUE; c }, base0, T1)
ok("2 encenderlo fija la fecha en ese momento", isTRUE(actual()$req_aprobacion) && identical(actual()$req_aprobacion_desde, T1) &&
     isTRUE(.req_config_de(actual())$activo) && identical(.req_config_de(actual())$desde, T1))
guardar(function(c) { c$req_aprobacion <- FALSE; c }, actual(), T2)
ok("3 apagarlo conserva la fecha", identical(actual()$req_aprobacion, FALSE) && identical(actual()$req_aprobacion_desde, T1))
guardar(function(c) { c$req_aprobacion <- TRUE; c }, actual(), T3)
ok("4 volver a encenderlo no mueve la fecha (lo creado mientras estuvo apagado pide aprobación)",
   isTRUE(actual()$req_aprobacion) && identical(actual()$req_aprobacion_desde, T1))

# Two sessions: A opened the card before B turned approvals on.
rm(list = ls(.mem), envir = .mem)
base_A <- actual(); base_B <- actual()
guardar(function(c) { c$req_aprobacion <- TRUE; c }, base_B, T1)               # B turns it on at T1
guardar(function(c) { c$moneda_base <- "USD"; c }, base_A, T2)                 # A only changes the currency
ok("5 la sesión que solo cambia la moneda no apaga lo que encendió otra (unidad CM36)",
   isTRUE(actual()$req_aprobacion) && identical(actual()$req_aprobacion_desde, T1) && identical(actual()$moneda_base, "USD"))
base_C <- base_A                                                               # C, also stale, turns it on at T3
guardar(function(c) { c$req_aprobacion <- TRUE; c }, base_C, T3)
ok("6 otra sesión que también lo enciende conserva la fecha más vieja de S3", identical(actual()$req_aprobacion_desde, T1))

rm(list = ls(.mem), envir = .mem); EVENTOS <- list()
guardar(function(c) { c$req_aprobacion <- TRUE; c }, actual(), T1)
d <- EVENTOS[[1]]$.diferencia
ok("7 el registro T72 dice qué cambió, campo por campo", !is.null(d$req_aprobacion) && isTRUE(d$req_aprobacion$despues) &&
     !is.null(d$req_aprobacion_desde))
guardar(function(c) { c$group_name <- "Otro"; c }, actual(), T2)
ok("7b un guardado que no toca el interruptor no lo menciona", is.null(EVENTOS[[2]]$.diferencia$req_aprobacion))

# The screen: the card is drawn only with can_manage_group_branding, and the save checks it again.
src <- paste(readLines("R/empresas_module.R", encoding = "UTF-8"), collapse = "\n")
ini_card <- regexpr("output$group_config_section <- renderUI({", src, fixed = TRUE)
# T165 §5: the save is guardar_config_grupo(), run by Guardar and by the switch-off confirmation.
ini_save <- regexpr("guardar_config_grupo <- function() {", src, fixed = TRUE)
casilla <- regexpr("req_aprobacion_input", src, fixed = TRUE)
permiso_card <- regexpr("can_manage_group_branding", substring(src, ini_card), fixed = TRUE)
permiso_save <- regexpr("can_manage_group_branding", substring(src, ini_save), fixed = TRUE)
ok("8 la casilla vive en la tarjeta que pide can_manage_group_branding, y el guardado lo revisa antes de todo",
   ini_card > 0 && casilla > ini_card && permiso_card > 0 && permiso_card < (casilla - ini_card) &&
     permiso_save > 0 && permiso_save < 200)

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
