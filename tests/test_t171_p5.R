# =============================================================================
# tests/test_t171_p5.R
# T171 P5 (2026-12-12): what the opening writes after a read that failed.
# A failed read used to load as an empty table (or list()), and four writers
# took that for "S3 has nothing":
#   H1  forecasting_seed_if_empty() -- the metrics catalog (per client) and the
#       methods catalog (deployment): a failed read wrote the seed over the
#       catalog. Now an empty read is checked again with a strict read; a
#       failed one writes nothing, is logged, skips the client's seeding and
#       leaves .fcs_sembrado unmarked (the next session retries).
#       A catalog left with 0 rows on purpose IS seeded again: S3 really has
#       it empty, and "empty" is what the seed is for (Luis knows).
#   H2  the opening balances (Agenda, per user): a list, which the net never
#       checks. The session's copy from a failed read was list(), and the next
#       edit saved that one cell over all of the user's balances. Now
#       modificar_saldos_apertura_user() changes the cell on a strict re-read.
#   H3  fcs_fetch_and_store(): a failed read of the observations saved only
#       the fetched rows over the whole history. Now
#       modificar_forecasting_series_observations().
#   P   the start-up preload (R/global.R) cached a failed read as NULL for the
#       life of the process. Now only a read that worked is cached.
#   H4  the saves with no caller are marked for deletion (comments only).
# Two kinds of failure: one that lasts (.mem_falla: every read fails) and a
# passing one (.mem_falla_veces: the 3 tries of one read fail, the next read
# answers) -- the second is the one the old code wrote over data with: the
# net's own count read had already recovered.
# Over S3 in memory (tests/helpers/s3_memoria.R), never dev nor prod.
# Run from the repo root: Rscript --vanilla tests/test_t171_p5.R
# =============================================================================
cat("=== test_t171_p5 ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/s3_memoria.R")
suppressMessages({
  source("R/i18n.R"); source("R/sync_bus.R")
  source("R/forecasting_schemas.R"); source("R/forecasting_persistence.R")
})
for (f in c("R/catalogo_mercado.R", "R/forecasting_metric_registry.R", "R/forecasting_sources.R")) suppressMessages(sys.source(f, envir = globalenv()))

CID <- "networks"
full <- function(k, cid = CID) .s3_key(k, client_id = cid)
KM   <- full(S3_KEYS$forecasting_metrics)
KS   <- full(S3_KEYS$forecasting_subscriptions)
KMET <- .s3_key(S3_KEYS$forecasting_methods, client_id = NULL)
KOBS <- full(S3_KEYS$forecasting_series_observations)

# What the code under test said (message()) and which keys it wrote.
dichos <- character()
correr <- function(expr) {
  dichos <<- character()
  r <- tryCatch(withCallingHandlers(
    { invisible(utils::capture.output(v <- expr)); v },
    message = function(m) { dichos <<- c(dichos, conditionMessage(m)); invokeRestart("muffleMessage") },
    warning = function(w) invokeRestart("muffleWarning")),
    error = function(e) e)
  invisible(r)
}
escritas <- character()
.mem_escribir_orig <- .mem_escribir
.mem_escribir <- function(object, valor) { escritas <<- c(escritas, object); .mem_escribir_orig(object, valor) }
en_s3 <- function(k) get0(k, envir = .mem, inherits = FALSE)
# A restart: nothing the process had read or cached survives; S3 stays.
reinicio <- function() {
  for (env in Filter(Negate(is.null), list(get0(".s3_preload_cache"), get0(".s3_missing_cache"), get0(".s3_filas"))))
    rm(list = ls(env, all.names = TRUE), envir = env)
  s3_memoria_olvidar_etags()
  .fcs_sembrado_olvidar()
  .GlobalEnv$.sync_versions <- list()
  .mem_falla <<- character(); .mem_falla_veces <<- integer()
  escritas <<- character()
}
fallo_pasajero <- function(k) .mem_falla_veces <<- stats::setNames(3L, k)   # the 3 tries of ONE read

# The catalogs as a client has them: the seed, one cell edited by the user.
semilla_m   <- .seed_forecasting_metrics()
semilla_met <- .seed_forecasting_methods()
EDITADA <- "Editada por Ana (T171)"
catalogo_cliente <- function() {
  s3_memoria_reset(); reinicio()
  m <- semilla_m; m$label[1] <- EDITADA
  correr(save_forecasting_metrics(m, client_id = CID))
  met <- semilla_met; met$label[1] <- EDITADA
  correr(save_forecasting_methods(met))
  correr(forecasting_seed_if_empty(client_id = CID))   # subscriptions, sources
  reinicio()
}
etiqueta_m   <- function() as.character(en_s3(KM)$label[1])
etiqueta_met <- function() as.character(en_s3(KMET)$label[1])

# ── H1 · the metrics catalog ─────────────────────────────────────────────────
catalogo_cliente()
subs_antes <- en_s3(KS)
ok("H1 base: el cliente tiene su catálogo (con su celda editada) y sus suscripciones",
   identical(etiqueta_m(), EDITADA) && identical(etiqueta_met(), EDITADA) && NROW(subs_antes) > 0L)

# H1a: the read fails and keeps failing.
.mem_falla <- KM
r <- correr(forecasting_seed_if_empty(client_id = CID))
ok("H1a lectura que sigue fallando: no escribe el catálogo de métricas",
   !KM %in% escritas && identical(etiqueta_m(), EDITADA) && nrow(en_s3(KM)) == nrow(semilla_m))
ok("H1a ... ni las suscripciones (la siembra de ese cliente se salta)",
   !KS %in% escritas && identical(en_s3(KS), subs_antes))
ok("H1a ... no truena: lo deja en la bitácora con una línea",
   !inherits(r, "error") && any(grepl("T171: no se pudo leer el catálogo de métricas de networks", dichos, fixed = TRUE)))
ok("H1a ... y no marca al cliente como sembrado: la siguiente sesión lo vuelve a intentar",
   is.null(.fcs_sembrado[[CID]]))
.mem_falla <- character()
correr(forecasting_seed_if_empty(client_id = CID))
ok("H1a ... la siguiente sesión, ya con lectura, lo marca sin escribir nada",
   !is.null(.fcs_sembrado[[CID]]) && !KM %in% escritas && identical(etiqueta_m(), EDITADA))

# H1b: a passing failure -- the start-up read fails, S3 answers again right
# after (the case the old code wrote the seed over the catalog in).
reinicio(); fallo_pasajero(KM)
r <- correr(forecasting_seed_if_empty(client_id = CID))
ok("H1b lectura fallida pasajera: la relectura estricta ve el catálogo y no siembra encima",
   !inherits(r, "error") && !KM %in% escritas && identical(etiqueta_m(), EDITADA))

# H1c: rows on S3 -> left alone.
reinicio()
correr(forecasting_seed_if_empty(client_id = CID))
ok("H1c catálogo con filas: no lo toca", !KM %in% escritas && identical(etiqueta_m(), EDITADA))

# H1d: no file at all (a new client) -> seeded.
s3_memoria_reset(); reinicio()
correr(forecasting_seed_if_empty(client_id = CID))
ok("H1d sin archivo (cliente nuevo): siembra el catálogo y las suscripciones",
   nrow(en_s3(KM) %||% data.frame()) == nrow(semilla_m) && NROW(en_s3(KS)) > 0L && !is.null(.fcs_sembrado[[CID]]))

# H1e: a catalog left with 0 rows on purpose. S3 has it empty for real, so it
# is seeded again at the next restart -- today's behaviour, kept on purpose
# and written in the report for Luis.
catalogo_cliente()
s3_memoria_escribir_otro(KM, .schema_forecasting_metrics()); reinicio()
correr(forecasting_seed_if_empty(client_id = CID))
ok("H1e archivo con 0 filas a propósito: se vuelve a sembrar al reiniciar (así se queda)",
   KM %in% escritas && nrow(en_s3(KM)) == nrow(semilla_m) && !identical(etiqueta_m(), EDITADA))

# ── H1 · the methods catalog (deployment) ────────────────────────────────────
catalogo_cliente(); .mem_falla <- KMET
r <- correr(forecasting_seed_if_empty(client_id = CID))
ok("H1f métodos con lectura que sigue fallando: no los escribe, lo registra y no marca el despliegue",
   !inherits(r, "error") && !KMET %in% escritas && identical(etiqueta_met(), EDITADA) &&
   any(grepl("T171: no se pudo leer el catálogo de métodos", dichos, fixed = TRUE)) &&
   !isTRUE(.fcs_sembrado[[".despliegue"]]))
reinicio(); fallo_pasajero(KMET)
correr(forecasting_seed_if_empty(client_id = CID))
ok("H1g métodos con lectura fallida pasajera: no siembra encima",
   !KMET %in% escritas && identical(etiqueta_met(), EDITADA))
s3_memoria_escribir_otro(KMET, .schema_forecasting_methods()); reinicio()
correr(forecasting_seed_if_empty(client_id = CID))
ok("H1h métodos con 0 filas: se vuelven a sembrar",
   KMET %in% escritas && nrow(en_s3(KMET)) == nrow(semilla_met))

# ── H2 · the opening balances (a list: the net never checks it) ──────────────
USR <- "ana"
KSA <- full(s3_key_saldos_apertura_user(USR))
SA0 <- list(NCS = list(MXN = 100, USD = 7), NTS = list(MXN = 250))
saldos <- function() { s3_memoria_reset(); reinicio(); s3_memoria_escribir_otro(KSA, SA0); escritas <<- character() }
pon <- function(emp, mon, valor) function(sa) { sa[[emp]][[mon]] <- valor; sa }

saldos(); .mem_falla <- KSA
r <- correr(modificar_saldos_apertura_user(USR, CID, pon("NCS", "MXN", 999)))
.mem_falla <- character()
ok("H2a lectura que sigue fallando: no escribe y el error llega al llamador (la pantalla avisa)",
   inherits(r, "error") && !KSA %in% escritas && identical(en_s3(KSA), SA0))

# H2b: the session loaded its copy while S3 failed (list()); the edit comes
# later, with S3 answering -- the old handler saved list() + the cell.
saldos(); fallo_pasajero(KSA)
copia_sesion <- suppressMessages(load_saldos_apertura_user(USR, client_id = CID))
r <- correr(modificar_saldos_apertura_user(USR, CID, pon("NCS", "MXN", 999)))
esperado <- SA0; esperado$NCS$MXN <- 999
ok("H2b copia de la sesión vacía por una lectura fallida: la edición cambia solo esa celda y conserva los demás saldos",
   identical(copia_sesion, list()) && !inherits(r, "error") && identical(en_s3(KSA), esperado) && identical(r, esperado))

saldos()
r <- correr(modificar_saldos_apertura_user(USR, CID, pon("NCS", "MXN", 100)))
ok("H2c sin cambio: no escribe", !KSA %in% escritas && identical(r, SA0))

s3_memoria_reset(); reinicio()
r <- correr(modificar_saldos_apertura_user(USR, CID, pon("NCS", "USD", 5)))
ok("H2d sin archivo todavía: guarda la lista con esa celda", identical(en_s3(KSA), list(NCS = list(USD = 5))))

saldos(); .mem_falla_escritura <- KSA
r <- correr(modificar_saldos_apertura_user(USR, CID, pon("NTS", "MXN", 1)))
.mem_falla_escritura <- character()
ok("H2e la escritura falla: el error llega al llamador (antes save_* daba FALSE)",
   inherits(r, "error") && identical(en_s3(KSA), SA0))
saldos(); .mem_falla_escritura <- KSA
r <- correr(save_saldos_apertura_user(SA0, USR, client_id = CID))
.mem_falla_escritura <- character()
ok("H2f save_saldos_apertura_user() sin estricto sigue dando FALSE (test_agenda_persistence)", identical(r, FALSE))

# The Agenda's two handlers save only through modificar_saldos_apertura_user(),
# and their cambio() never reads the session's copy (saldos_apertura()).
pd <- utils::getParseData(parse("R/pagar_hoy_module.R", keep.source = TRUE))
llamadas <- function(nombre) {
  nombre_expr <- pd$parent[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text == nombre]
  lapply(pd$parent[match(nombre_expr, pd$id)], function(i) str2lang(utils::getParseText(pd, i)))
}
mods <- llamadas("modificar_saldos_apertura_user")
ok("H2g la Agenda guarda los saldos solo con modificar_saldos_apertura_user() (2 lugares, 0 save_*)",
   length(mods) == 2L && length(llamadas("save_saldos_apertura_user")) == 0L)
ok("H2g ... y su cambio() parte de lo que S3 tiene, nunca de saldos_apertura() de la sesión",
   length(mods) == 2L && all(vapply(mods, function(m) {
     f <- m[[4L]]
     is.call(f) && identical(f[[1]], as.name("function")) && !"saldos_apertura" %in% all.names(f)
   }, logical(1))))

# ── H3 · the observations ────────────────────────────────────────────────────
t_obs <- as.POSIXct("2026-12-01 09:00:00", tz = "UTC")
obs <- function(fechas, valor, fuente = "banxico")
  .normalize(tibble::tibble(metric_id = "usd_mxn_fix", fecha = as.Date(fechas), value = valor, source_id = fuente,
                            observation_type = "official", fetched_at = t_obs, fetched_by = "system",
                            notes = NA_character_), .schema_forecasting_series_observations)
HIST <- obs(c("2026-11-25", "2026-11-26", "2026-11-27"), 17)
NUEVAS <- obs(c("2026-11-27", "2026-11-28"), 18)
fcs_fetch_metric <- function(...) NUEVAS
historia <- function() { s3_memoria_reset(); reinicio(); s3_memoria_escribir_otro(KOBS, HIST); escritas <<- character() }
traer <- function() correr(fcs_fetch_and_store("usd_mxn_fix", as.Date("2026-11-27"), as.Date("2026-11-28"), client_id = CID))

historia(); .mem_falla <- KOBS
r <- traer(); .mem_falla <- character()
ok("H3a lectura que sigue fallando: no escribe; el error llega a quien actualiza",
   inherits(r, "error") && !KOBS %in% escritas && identical(en_s3(KOBS), HIST))
historia(); fallo_pasajero(KOBS)
r <- traer()
ok("H3b lectura fallida pasajera: no guarda solo lo nuevo encima de la historia",
   !KOBS %in% escritas && identical(en_s3(KOBS), HIST))
historia()
r <- traer()
x <- en_s3(KOBS)
ok("H3c lectura buena: agrega sin repetir (4 fechas; la del 27 queda con el valor nuevo)",
   !inherits(r, "error") && identical(r, 2L) && nrow(x) == 4L &&
   identical(sort(as.character(x$fecha)), c("2026-11-25", "2026-11-26", "2026-11-27", "2026-11-28")) &&
   identical(as.numeric(x$value[as.character(x$fecha) == "2026-11-27"]), 18))
s3_memoria_reset(); reinicio()
r <- traer()
ok("H3d sin historia todavía: guarda lo traído", nrow(en_s3(KOBS) %||% data.frame()) == 2L)
historia()
r <- correr(modificar_forecasting_series_observations(CID, function(e) e))
ok("H3e sin cambio: no escribe", !KOBS %in% escritas)

# ── P · the start-up preload (R/global.R) ───────────────────────────────────
# Its block runs as it is in global.R, over the in-memory S3: one key that
# reads, one whose read fails, one that does not exist.
g <- parse("R/global.R", keep.source = FALSE)
bloque <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("if")) &&
                   identical(deparse(e[[2]])[1], '!exists(".s3_preload_done", envir = globalenv())'), as.list(g))
crit <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")) &&
                 identical(as.character(e[[2]]), "S3_KEYS_CRITICAL"), as.list(g))
ok("P base: el bloque de la precarga y S3_KEYS_CRITICAL están en global.R", length(bloque) == 1L && length(crit) == 1L)
if (length(bloque) == 1L && length(crit) == 1L) {
  s3_memoria_reset()
  env <- new.env(parent = globalenv())
  eval(crit[[1]], env)
  pre <- function(k) paste0(tolower(Sys.getenv("CLIENT_ID")), "/", k)
  s3_memoria_escribir_otro(pre(env$S3_KEYS_CRITICAL$empresas), data.frame(id = "e1"))
  s3_memoria_escribir_otro(pre(env$S3_KEYS_CRITICAL$sap_snap_ar), list(data = data.frame(x = 1)))
  .mem_falla <- pre(env$S3_KEYS_CRITICAL$sap_snap_ar)   # sap_snap_ap: no file
  env$.s3_preload_cache <- new.env(parent = emptyenv())
  invisible(utils::capture.output(suppressMessages(eval(bloque[[1]], env))))
  .mem_falla <- character()
  guardadas <- ls(env$.s3_preload_cache)
  ok("P la precarga guarda la lectura buena",
     identical(env$.s3_preload_cache[[env$S3_KEYS_CRITICAL$empresas]], data.frame(id = "e1")))
  ok("P ... y no guarda la que falló (antes: NULL para toda la vida del proceso)",
     !env$S3_KEYS_CRITICAL$sap_snap_ar %in% guardadas)
  ok("P ... ni la que no existe (la lectura de después la confirma con su 404)",
     !env$S3_KEYS_CRITICAL$sap_snap_ap %in% guardadas)
}

# ── H4 · saves with no caller, marked for deletion ───────────────────────────
pers <- readLines("R/persistence.R", warn = FALSE)
marcada <- function(fn) {
  i <- grep(paste0("^", fn, " <- function"), pers)
  length(i) == 1L && any(grepl("T171 H4 · PARA BORRAR", pers[max(1L, i - 6L):(i - 1L)], fixed = TRUE))
}
codigo_app <- unlist(lapply(c("app.R", list.files("R", "\\.R$", full.names = TRUE)), function(f) {
  l <- readLines(f, warn = FALSE); l[!grepl("^\\s*#", l)]
}))
for (fn in c("save_policy_moves", "save_holiday_overrides", "save_conciliacion")) {
  usos <- sum(grepl(paste0("\\b", fn, "\\("), codigo_app))
  ok(sprintf("H4 %s: marcada para borrar y sin llamadores (solo su definición)", fn),
     marcada(fn) && usos == 0L)
}

s3_memoria_restaurar()
cat(sprintf("\n%d PASS / %d FAIL\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
