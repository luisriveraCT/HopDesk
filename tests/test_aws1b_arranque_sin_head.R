# =============================================================================
# tests/test_aws1b_arranque_sin_head.R
# AWS1b (2026-12-09): the HEAD that takes an object's ETag (AWS1) is paid
# only by a read that WRITES -- inside a write operation (.s3_con_reintento,
# s3_en_escritura, s3_op_abrir). A2's strict reader (.s3_leer_para_escribir)
# is also what every screen SHOWS from: with AWS1 a networks sign-in paid 31
# HEAD in 111 reads (~7 s; T15 of d3e1be22, 2026-12-09), 17 of them for
# tables it only showed.
#   G1 the rule: a read outside an operation pays no HEAD; inside, one; the
#      operation closes (no id left behind) after every writer, also after a
#      retry
#   G2 the T15's show-only keys, read the way the app reads them: 0 HEAD
#   G3 every writer that now opens an operation is protected for real: a
#      writer in between ITS read (the GET) and its PUT gives a conflict or a
#      rebase that keeps both, never a blind write (a HEAD taken right before
#      the PUT -- "(c)", a false protection -- would match the other's write)
#   G4 the writers left as before AWS1 ("(b)") write without a condition and
#      say so in the log
# Counter-proof: with the HEAD back in every read (the operation check out of
# .s3_leer_para_escribir) G1 and G2 fail.
# Over S3 in memory (tests/helpers/s3_memoria.R), never dev nor prod.
# Run from the repo root: Rscript --vanilla tests/test_aws1b_arranque_sin_head.R
# =============================================================================
cat("=== test_aws1b_arranque_sin_head ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/s3_memoria.R")
suppressMessages({
  source("R/i18n.R"); source("R/sync_bus.R")
  source("R/pasivos_schemas.R"); source("R/pasivos_persistence.R")
  source("R/bancos_persistence.R")
  source("R/forecasting_schemas.R"); source("R/forecasting_persistence.R")
  source("R/avisos.R"); source("R/erp_connector_registry.R")   # SAP_B1_ERP_TYPE (.pagar_hoy_vivo)
})
CID <- "networks"; HD <- .HD_ADMIN_CID
cabezas <- function() sum(unlist(s3_memoria_cabezas()) %||% 0L)
op_abierta <- function() !is.null(.s3_escritura_op$id)
silencio <- function(expr) suppressMessages(suppressWarnings(expr))
colas <- 0L; .queue_stage_entry <- function(...) { colas <<- colas + 1L; TRUE }
full <- function(k, cid = CID) .s3_key(k, client_id = cid)
df_ids <- function(ids) data.frame(id = ids, v = ids, stringsAsFactors = FALSE)

# ── G1 · the rule ─────────────────────────────────────────────────────────────
s3_memoria_reset(); s3_memoria_escribir_otro(full("g1.rds"), df_ids("base"))
invisible(utils::capture.output(silencio(.s3_leer_para_escribir("g1.rds", CID))))
ok("G1 una lectura fuera de una operación no paga HEAD", cabezas() == 0L)
invisible(utils::capture.output(silencio(s3_en_escritura(function() .s3_leer_para_escribir("g1.rds", CID)))))
ok("G1 dentro de una operación sí (1 HEAD)", cabezas() == 1L)
ok("G1 la operación se cierra al salir", !op_abierta())
r <- tryCatch(s3_en_escritura(function() stop("falla adentro")), error = function(e) e)
ok("G1 ... también si adentro hay un error", inherits(r, "error") && !op_abierta())

# ── G2 · the T15's show-only keys (networks sign-in, d3e1be22) ──────────────
# Seeded so every read finds its file (a missing one would add existence HEADs
# that master pays too). Read through the same doors the app's loaders use.
s3_memoria_reset()
for (k in c("agenda_sync_config.rds", "pagar_hoy_sync.rds", "requisiciones.rds", "avisos/corridas.rds",
            "avisos_alertas.rds", "pasivos_liabilities.rds", "pasivos_provisions.rds"))
  s3_memoria_escribir_otro(full(k), df_ids("x"))
for (k in c("fx/banxico_divisas.rds", "fx/banxico_fix.rds", "mercado/bce.rds", "mercado/tasas.rds"))
  s3_memoria_escribir_otro(full(k, HD), df_ids("x"))
esq <- function() data.frame(id = character(), v = character(), stringsAsFactors = FALSE)
leidas <- 0L
# counts the reads that worked (a NULL answer -- "no agenda sync" -- is a read too)
lee <- function(expr) { bien <- TRUE
  utils::capture.output(tryCatch(silencio(expr), error = function(e) { bien <<- FALSE; message("  lectura: ", conditionMessage(e)) }))
  if (bien) leidas <<- leidas + 1L; invisible(bien) }
lee(leer_agenda_sync_config_estricta(CID)); lee(agenda_sync_activa(CID))
lee(.pagar_hoy_vivo(TRUE, "ana", CID))
for (k in c("requisiciones.rds", "avisos/corridas.rds", "avisos_alertas.rds", "pasivos_provisions.rds"))
  lee(leer_tabla_para_escribir(k, CID, esq))
lee(.s3_leer_para_escribir("pasivos_liabilities.rds", CID))
for (k in c("fx/banxico_divisas.rds", "fx/banxico_fix.rds", "mercado/bce.rds", "mercado/tasas.rds"))
  lee(leer_hd_admin(k, esq))
ok(sprintf("G2 las 12 lecturas de mostrar de la T15 se hicieron (no es una prueba vacía): %d", leidas), leidas == 12L)
ok(sprintf("G2 HEAD en lecturas que no escriben = 0 (con AWS1: uno por lectura; aquí %d)", cabezas()), cabezas() == 0L)
ok("G2 ninguna lectura dejó una operación abierta", !op_abierta())

# ── G3 · every writer with an operation is protected for real ────────────────
# After the writer's own GET of the key, someone else writes. A writer that
# read inside its operation (HEAD before that GET) gets the 412: a conflict
# for the caller, or a re-read that keeps both. A false protection -- a HEAD
# right before the PUT -- would match the other's write and wipe it.
despues_del_get <- function(llave, accion) {
  orig <- .mem_leer; hecho <- FALSE
  .mem_leer <<- function(object) { x <- orig(object); if (!hecho && identical(object, llave)) { hecho <<- TRUE; accion() }; x }
  function() .mem_leer <<- orig
}
protegido <- function(nombre, llave, sembrar, escribir, quedan_las_dos) {
  s3_memoria_reset(); sembrar()
  h0 <- cabezas()
  quitar <- despues_del_get(llave, function() s3_memoria_escribir_otro(llave, otro(get0(llave, envir = .mem, inherits = FALSE))))
  r <- tryCatch(silencio(escribir()), error = function(e) e)
  quitar()
  ahora <- get0(llave, envir = .mem, inherits = FALSE)
  bien <- if (inherits(r, "error")) inherits(r, "s3_conflicto") && isTRUE(quedan_las_dos(ahora, solo_otro = TRUE))
          else isTRUE(quedan_las_dos(ahora, solo_otro = FALSE))
  ok(sprintf("G3 %s: con otro escritor entre su GET y su PUT, %s", nombre,
             if (inherits(r, "error")) "conflicto y lo del otro intacto" else "relee y quedan los dos"),
     bien && cabezas() > h0 && !op_abierta() && identical(colas, 0L))
}
# rows: the other adds "del_otro"; A adds "de_A"
otro <- function(x) if (is.data.frame(x)) { x[nrow(x) + 1L, "id"] <- "del_otro"; x } else { x$del_otro <- TRUE; x }
filas_ok <- function(x, solo_otro) is.data.frame(x) && "del_otro" %in% x$id && (solo_otro || "de_A" %in% x$id)
con_fila <- function(schema, id) { s <- schema(); s[1L, "id"] <- id; s }

k <- full(S3_KEYS$bancos_confirmados)
protegido("modificar_bancos_confirmados", k, function() s3_memoria_escribir_otro(k, con_fila(.schema_bancos_confirmados, "base")),
          function() modificar_bancos_confirmados(CID, function(df) { df[nrow(df) + 1L, "id"] <- "de_A"; df$eliminado <- df$eliminado %in% TRUE; df }),
          filas_ok)
k <- full(S3_KEYS$pasivos_estimates)
protegido("modificar_pasivos_estimates", k, function() s3_memoria_escribir_otro(k, con_fila(.schema_pasivos_estimates, "base")),
          function() modificar_pasivos_estimates(CID, function(df) { df[nrow(df) + 1L, "id"] <- "de_A"; df }), filas_ok)
k <- full(S3_KEYS$forecasting_metrics)
protegido("modificar_forecasting_metrics", k, function() s3_memoria_escribir_otro(k, con_fila(.schema_forecasting_metrics, "base")),
          function() modificar_forecasting_metrics(CID, function(df) { df[nrow(df) + 1L, "id"] <- "de_A"; df }), filas_ok)
k <- full(S3_KEYS$forecasting_subscriptions)
protegido("modificar_forecasting_subscriptions", k, function() s3_memoria_escribir_otro(k, con_fila(.schema_forecasting_subscriptions, "base")),
          function() modificar_forecasting_subscriptions(CID, function(df) { df[nrow(df) + 1L, "id"] <- "de_A"; df }), filas_ok)
k <- .s3_key(S3_KEYS$forecasting_sources, NULL)
protegido("modificar_forecasting_sources", k, function() s3_memoria_escribir_otro(k, con_fila(.schema_forecasting_sources, "base")),
          function() modificar_forecasting_sources(function(df) { df[nrow(df) + 1L, "id"] <- "de_A"; df }), filas_ok)
k <- full(S3_KEYS$group_config)
protegido("modificar_group_config", k, function() s3_memoria_escribir_otro(k, list(nombre = "Networks")),
          function() modificar_group_config(function(g) { g$de_A <- TRUE; g }, CID),
          function(x, solo_otro) is.list(x) && isTRUE(x$del_otro) && (solo_otro || isTRUE(x$de_A)))
k <- full(.AVISOS_KEY)
protegido(".s3_modificar (avisos)", k, function() s3_memoria_escribir_otro(k, con_fila(.schema_avisos, "base")),
          function() .s3_modificar(.AVISOS_KEY, CID, .schema_avisos, function(df) { df[nrow(df) + 1L, "id"] <- "de_A"; df }), filas_ok)
protegido("modificar_avisos_vista", k, function() s3_memoria_escribir_otro(k, con_fila(.schema_avisos, "base")),
          function() modificar_avisos_vista(CID, function(df) { df[nrow(df) + 1L, "id"] <- "de_A"; df }, evento = NULL), filas_ok)
k <- full(S3_KEYS$sync_versions)
.SYNC_REGISTRY <- list(tabla_a = list(s3_key = "a.rds"), del_otro = list(s3_key = "b.rds"))
protegido("bump_sync_version (el sello)", k, function() { .GlobalEnv$.sync_versiones <- list(); s3_memoria_escribir_otro(k, list(base = 1L)) },
          function() bump_sync_version("tabla_a", client_id = CID),
          function(x, solo_otro) is.list(x) && isTRUE(x$del_otro >= 1L) && (solo_otro || isTRUE(x$tabla_a >= 1L)))   # the stamp keeps integers
k <- full(S3_KEYS$interco_v2)
reg0 <- list(companies = list(NCS = list(ar = "C1", ap = "P1")))
protegido("save_interco_v2 con base (relee y rebasa)", k, function() s3_memoria_escribir_otro(k, reg0),
          function() save_interco_v2(list(companies = c(reg0$companies, list(NTS = list(ar = "C2", ap = "P2")))), CID, base = reg0),
          function(x, solo_otro) is.list(x) && isTRUE(x$del_otro) && (solo_otro || "NTS" %in% names(x$companies)))
k <- full(S3_KEYS$erp_connections)
erp_fila <- function(id) { s <- .schema_erp_connections(); s[1L, "id"] <- id; s$client_id <- CID; s$company_initials <- "NCS"; s$deleted <- FALSE; s }
otro_erp <- function(x) { y <- erp_fila("del_otro"); dplyr::bind_rows(x, y) }
protegido("save_erp_connections con base (relee y rebasa)", k,
          function() { s3_memoria_escribir_otro(full(S3_KEYS$empresas), data.frame(id = "e1", initials = "NCS", stringsAsFactors = FALSE))
                       s3_memoria_escribir_otro(k, erp_fila("base")); otro <<- otro_erp },
          function() save_erp_connections(dplyr::bind_rows(erp_fila("base"), erp_fila("de_A")), CID, base = erp_fila("base")),
          filas_ok)

# ── G5 · «revisar sin HEAD, operar solo si cambia» (start-up seeds) ─────────
# The forecasting seed (forecasting_seed_if_empty, once per process and
# client at sign-in) and Banxico's FIX almost always find nothing to write: a
# plain read first, and the operation (HEAD + re-read + write) only if
# something is missing.
for (f in c("R/catalogo_mercado.R", "R/forecasting_metric_registry.R", "R/forecasting_sources.R")) suppressMessages(sys.source(f, envir = globalenv()))
olvidar <- function() if (exists(".fcs_sembrado_olvidar", mode = "function")) .fcs_sembrado_olvidar()
s3_memoria_reset(); olvidar(); .GlobalEnv$.sync_versiones <- list()
silencio(forecasting_seed_if_empty(client_id = CID))
h_primera <- cabezas()
ok(sprintf("G5 la siembra de un cliente vacío escribe, con su HEAD (%d)", h_primera),
   h_primera >= 1L && !is.null(get0(full(S3_KEYS$forecasting_metrics), envir = .mem)))
olvidar(); h0 <- cabezas(); w0 <- .mem_escrituras
silencio(forecasting_seed_if_empty(client_id = CID))
ok(sprintf("G5 la siembra de otra sesión, sin nada que sembrar: 0 HEAD y 0 escrituras (HEAD %d, escrituras %d)",
           cabezas() - h0, .mem_escrituras - w0), cabezas() == h0 && .mem_escrituras == w0)
ok("G5 ... y no deja una operación abierta", !op_abierta())

FIX <- full("fx/banxico_fix.rds", HD)
s3_memoria_reset(); s3_memoria_escribir_otro(FIX, df_ids("2026-12-08")); w0 <- .mem_escrituras
agrega_fecha <- function(nueva) function(df) if (nueva %in% df$id) df else rbind(df, df_ids(nueva))
silencio(modificar_hd_admin("fx/banxico_fix.rds", esq, agrega_fecha("2026-12-08"), revisar = TRUE))
ok("G5 el FIX sin fechas nuevas: 0 HEAD y 0 escrituras", cabezas() == 0L && .mem_escrituras == w0)
# A new date: the operation, and its protection -- someone writes after the
# operation's GET (the 2nd; the 1st is the plain check).
s3_memoria_reset(); s3_memoria_escribir_otro(FIX, df_ids("2026-12-08"))
orig_leer <- .mem_leer; n_get <- 0L
.mem_leer <- function(object) { x <- orig_leer(object)
  if (identical(object, FIX)) { n_get <<- n_get + 1L; if (n_get == 2L) s3_memoria_escribir_otro(FIX, rbind(x, df_ids("del_otro"))) }
  x }
r <- tryCatch(silencio(modificar_hd_admin("fx/banxico_fix.rds", esq, agrega_fecha("2026-12-09"), revisar = TRUE)), error = function(e) e)
.mem_leer <- orig_leer
quedan <- get0(FIX, envir = .mem)$id
ok(sprintf("G5 el FIX con una fecha nueva: abre la operación (HEAD %d) y con otro escritor en medio no lo pisa", cabezas()),
   cabezas() >= 1L && "del_otro" %in% quedan && (inherits(r, "s3_conflicto") || "2026-12-09" %in% quedan) && !op_abierta())

# Banxico's other currencies (.fx_divisas_bajar), the real function with
# Banxico answered here: the last 14 days almost always are in the cache.
suppressMessages(sys.source("R/fx_banxico.R", envir = globalenv()))
tok0 <- Sys.getenv("BANXICO_TOKEN", NA); Sys.setenv(BANXICO_TOKEN = "prueba")
fetch0 <- get0("fcs_fetch_banxico", envir = globalenv())
fechas_banxico <- c("2026-12-07", "2026-12-08")
fcs_fetch_banxico <- function(metric, desde, hasta)
  list(status = "ok", rows = data.frame(fecha = fechas_banxico, value = 18 + seq_along(fechas_banxico) / 10,
                                         stringsAsFactors = FALSE))
AHORA <- as.POSIXct("2026-12-09 19:00:00", tz = "UTC")
DIV <- full(FX_DIVISAS_LLAVE, HD)
cache_div <- function(fechas) do.call(rbind, lapply(names(FX_DIVISAS_SERIES), function(m)
  data.frame(fecha = as.Date(fechas), moneda = m, serie = FX_DIVISAS_SERIES[[m]], valor = 18.5,
             obtenido_en = "2026-12-08T19:00:00Z", stringsAsFactors = FALSE)))
s3_memoria_reset(); s3_memoria_escribir_otro(DIV, cache_div(fechas_banxico)); w0 <- .mem_escrituras
r <- silencio(.fx_divisas_bajar(AHORA))
ok(sprintf("G5 las divisas sin filas nuevas: 0 HEAD y 0 escrituras (HEAD %d, escrituras %d)", cabezas(), .mem_escrituras - w0),
   cabezas() == 0L && .mem_escrituras == w0 && nrow(r) == 2L * length(FX_DIVISAS_SERIES) && !op_abierta())
# A new day from Banxico: the operation, and someone writing after its GET
# (the 2nd; the 1st is the plain check) is kept.
fechas_banxico <- c("2026-12-08", "2026-12-09")
s3_memoria_reset(); s3_memoria_escribir_otro(DIV, cache_div("2026-12-08"))
otro_div <- cache_div("2026-12-04")[1, , drop = FALSE]
orig_leer <- .mem_leer; n_get <- 0L
.mem_leer <- function(object) { x <- orig_leer(object)
  if (identical(object, DIV)) { n_get <<- n_get + 1L; if (n_get == 2L) s3_memoria_escribir_otro(DIV, rbind(x, otro_div)) }
  x }
r <- tryCatch(silencio(.fx_divisas_bajar(AHORA)), error = function(e) e)
.mem_leer <- orig_leer
quedan <- get0(DIV, envir = .mem)
ok(sprintf("G5 las divisas con un día nuevo: abre la operación (HEAD %d) y con otro escritor en medio no lo pisa", cabezas()),
   cabezas() >= 1L && any(as.Date(quedan$fecha) == as.Date("2026-12-04")) &&
     !is.null(r) && sum(as.Date(quedan$fecha) == as.Date("2026-12-09")) == length(FX_DIVISAS_SERIES) && !op_abierta())
if (is.null(fetch0)) rm(fcs_fetch_banxico) else fcs_fetch_banxico <- fetch0
if (is.na(tok0)) Sys.unsetenv("BANXICO_TOKEN") else Sys.setenv(BANXICO_TOKEN = tok0)

# ── G6 · PERF11a: the market caches' refresh (.mercado_agregar) ──────────────
# What the market child brought, written into hd-admin's four caches by
# .mercado_guardar(): almost always rows the caches already have. A plain read
# per key, then nothing -- no operation, no HEAD, no write. A new row: the
# operation, and someone writing after its GET is kept.
suppressMessages(sys.source("R/mercado_datos.R", envir = globalenv()))
BCE <- full(MERCADO_BCE_LLAVE, HD); TASAS <- full(MERCADO_TASAS_LLAVE, HD)
fila_bce <- function(f, m = "USD") data.frame(fecha = as.Date(f), moneda = m, valor = 1.05,
                                              obtenido_en = "2026-12-08T19:00:00Z", stringsAsFactors = FALSE)
fila_tasa <- function(f) data.frame(fecha = as.Date(f), metric_id = "sofr", valor = 4.3, fuente = "nyfed",
                                    obtenido_en = "2026-12-08T19:00:00Z", stringsAsFactors = FALSE)
fila_fix <- data.frame(fecha = as.Date("2026-12-08"), valor = 18.2, serie = "SF43718",
                       obtenido_en = "2026-12-08T19:00:00Z", stringsAsFactors = FALSE)
fila_fix <- fila_fix[, names(.schema_fx_fix()), drop = FALSE]
div_ya <- cache_div("2026-12-08")
s3_memoria_reset()
s3_memoria_escribir_otro(full(FX_FIX_LLAVE, HD), fila_fix); s3_memoria_escribir_otro(DIV, div_ya)
s3_memoria_escribir_otro(BCE, fila_bce("2026-12-08")); s3_memoria_escribir_otro(TASAS, fila_tasa("2026-12-08"))
w0 <- .mem_escrituras
r <- silencio(.mercado_guardar(list(fix = fila_fix, divisas = div_ya, bce = fila_bce("2026-12-08"),
                                    tasas = fila_tasa("2026-12-08"))))
ok(sprintf("G6 el refresco de mercado sin filas nuevas: 0 HEAD y 0 escrituras en las 4 llaves (HEAD %d, escrituras %d)",
           cabezas(), .mem_escrituras - w0),
   identical(r, "ok") && cabezas() == 0L && .mem_escrituras == w0 && !op_abierta())
# A new day for the ECB: the operation, and the other writer after its GET (the
# 2nd; the 1st is the plain check) is kept.
s3_memoria_reset(); s3_memoria_escribir_otro(BCE, fila_bce("2026-12-08"))
orig_leer <- .mem_leer; n_get <- 0L
.mem_leer <- function(object) { x <- orig_leer(object)
  if (identical(object, BCE)) { n_get <<- n_get + 1L; if (n_get == 2L) s3_memoria_escribir_otro(BCE, rbind(x, fila_bce("2026-12-04", "JPY"))) }
  x }
r <- tryCatch(silencio(.mercado_agregar(MERCADO_BCE_LLAVE, .schema_mercado_bce, fila_bce("2026-12-09"), "moneda", "BCE")),
              error = function(e) e)
.mem_leer <- orig_leer
quedan <- get0(BCE, envir = .mem)
ok(sprintf("G6 el BCE con un día nuevo: abre la operación (HEAD %d), lo guarda y no pisa al otro escritor", cabezas()),
   isTRUE(r) && cabezas() >= 1L && "JPY" %in% quedan$moneda && any(as.Date(quedan$fecha) == as.Date("2026-12-09")) &&
     !op_abierta())

# ── G4 · the writers left as before AWS1 ─────────────────────────────────────
# Not "protected" by a HEAD right before the PUT (that would be (c)): no
# condition, and the log says so -- the honest (b).
s3_memoria_reset(); s3_memoria_escribir_otro(full(S3_KEYS$interco_v2), reg0)
avisos <- character()
withCallingHandlers(save_interco_v2(list(companies = list(NTS = list(ar = "C2", ap = "P2"))), CID),
                    message = function(m) { avisos <<- c(avisos, conditionMessage(m)); invokeRestart("muffleMessage") })
ok("G4 save_interco_v2 sin base: escribe sin condición, sin HEAD, y lo dice en el log",
   cabezas() == 0L && any(grepl("[AWS1] write without a read before it", avisos, fixed = TRUE)) &&
     "NTS" %in% names(get0(full(S3_KEYS$interco_v2), envir = .mem)$companies))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
