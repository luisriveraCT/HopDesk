# =============================================================================
# tests/test_perf11_arnes_vacio.R
# PERF11 (2026-12-10): tests/helpers/arranque_app.R's ARR_MODO = "vacio" is
# empty for the GET AND for the HEAD of a tenant's data. With only the GET
# patched, the HEAD went to the real dev file: a strict read saw "no such
# file" and "it exists" at once and refused -- the T15 never met an empty
# tenant's first run (the shared Agenda's migration, CM34a).
#   1. in vacio, a tenant's key: GET is NoSuchKey, and the app's own HEAD
#      check (s3_objeto_existe, over object_exists or head_object) reads it
#      as a 404 (FALSE)
#   2. what signing in needs (hd-admin/*, usuarios, tiers_config) and the
#      normal mode still go to the real reader
#   3. counter-proof: the old wrapper (GET only) leaves the HEAD saying the
#      file exists -- what this test exists to catch
#   4. the T15 accepts the empty tenant's first-run writes (the shared
#      Agenda: pagar_hoy_sync, agenda_sync_config) ONLY in vacio
#      (ACEPTADAS_T15_VACIO): the normal mode's list still names them, and
#      the vacio list names nothing else (mutant: a write nobody foresaw)
# The harness's reader is taken alone (the file starts the whole app); the
# "real" aws.s3 functions are stand-ins: nothing reaches S3.
# Run from project root:  Rscript tests/test_perf11_arnes_vacio.R
# =============================================================================
cat("=== test_perf11_arnes_vacio ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
suppressMessages(source("R/persistence.R"))   # s3_objeto_existe(), .s3_cabeza_etag()

ARR <- "tests/helpers/arranque_app.R"
ex <- parse(ARR, keep.source = FALSE, encoding = "UTF-8")
# The harness's reader alone, over stand-ins for aws.s3's real functions:
# every object "exists" on the stand-in dev bucket.
arnes <- function(modo, exprs = ex) {
  h <- new.env()
  h$`%||%` <- `%||%`; h$DEV <- "antiguedad-rds-dev"; h$modo <- modo
  for (e in exprs) if (is.call(e) && identical(as.character(e[[1]]), "<-") &&
                       as.character(e[[2]]) %in% c(".arr_leer", ".arr_cubeta_dev")) eval(e, envir = h)
  stopifnot(is.function(h$.arr_leer))
  h$real_ns <- list(
    s3readRDS     = function(object, bucket = NULL, ...) data.frame(id = "real"),
    head_object   = function(object, bucket = NULL, ...) structure(TRUE, etag = '"e1"'),
    object_exists = function(object, bucket = NULL, ...) TRUE)
  # .arr_leer takes `real` from aws.s3's namespace: point it at the stand-ins.
  environment(h$.arr_leer) <- h
  h$get <- function(x, envir = NULL, ...) h$real_ns[[x]]
  h$asNamespace <- function(...) NULL
  h
}
# GET through the harness's reader of `h` (one call, not f(...)(...): test_aislar_global_guardian reads calls by name)
leer_get <- function(h, ...) { g <- h$.arr_leer("s3readRDS"); g(...) }
DEV <- "antiguedad-rds-dev"
CLIENTE <- "networks/agenda_sync_config.rds"

# ── 1 · vacio: empty for the GET and for the HEAD ────────────────────────────
v <- arnes("vacio")
get_v <- tryCatch(leer_get(v, CLIENTE, bucket = DEV), error = function(e) e)
ok("1 vacío: el GET de un dato del cliente es NoSuchKey",
   inherits(get_v, "error") && grepl("NoSuchKey", conditionMessage(get_v)))
ok("1 vacío: s3_objeto_existe() lee el HEAD (object_exists) como 404: FALSE",
   identical(s3_objeto_existe(CLIENTE, DEV, cabeza = v$.arr_leer("object_exists")), FALSE))
ok("1 vacío: s3_objeto_existe() con head_object también: FALSE",
   identical(s3_objeto_existe(CLIENTE, DEV, cabeza = v$.arr_leer("head_object")), FALSE))

# ── 2 · what signing in needs, and the normal mode, read for real ────────────
ok("2 vacío: hd-admin/* sigue yendo al lector real (GET y HEAD)",
   identical(leer_get(v, "hd-admin/client_registry.rds", bucket = DEV)$id, "real") &&
   isTRUE(s3_objeto_existe("hd-admin/client_registry.rds", DEV, cabeza = v$.arr_leer("object_exists"))))
ok("2 vacío: usuarios.rds y tiers_config.rds del cliente, también",
   identical(leer_get(v, "networks/usuarios.rds", bucket = DEV)$id, "real") &&
   isTRUE(s3_objeto_existe("networks/tiers_config.rds", DEV, cabeza = v$.arr_leer("object_exists"))))
n <- arnes("normal")
ok("2 normal: el dato del cliente se lee y existe",
   identical(leer_get(n, CLIENTE, bucket = DEV)$id, "real") &&
   isTRUE(s3_objeto_existe(CLIENTE, DEV, cabeza = n$.arr_leer("object_exists"))))

# ── 3 · counter-proof: the GET-only wrapper says the file exists ─────────────
txt <- paste(readLines(ARR, encoding = "UTF-8"), collapse = "\n")
viejo <- sub('nombre %in% c("s3readRDS", "head_object", "object_exists")', 'nombre %in% c("s3readRDS")',
             txt, fixed = TRUE)
ok("3 contraprueba: la forma de antes (solo el GET) es distinta del arnés", !identical(viejo, txt))
v_viejo <- arnes("vacio", parse(text = viejo, keep.source = FALSE))
ok("3 contraprueba: con solo el GET parchado, el HEAD dice que existe (GET 404 + HEAD sí)",
   isTRUE(s3_objeto_existe(CLIENTE, DEV, cabeza = v_viejo$.arr_leer("object_exists"))))

# ── 4 · the T15 accepts the first-run writes only in vacio ───────────────────
T15 <- "tests/test_arranque_app_chromote.R"
t <- new.env()
for (e in parse(T15, keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(e) && identical(as.character(e[[1]]), "<-") &&
      as.character(e[[2]]) %in% c("ACEPTADAS_T15", "ACEPTADAS_T15_VACIO", "t15_no_aceptadas")) eval(e, envir = t)
linea <- function(k) sprintf("[ARRANQUE] escritura omitida s3saveRDS %s", k)
agenda <- c("networks/pagar_hoy_sync.rds", "networks/agenda_sync_config.rds")
ok("4 vacío: la primera vez de la Agenda está aceptada, con su motivo",
   length(t$ACEPTADAS_T15_VACIO) == 1L && all(nzchar(trimws(t$ACEPTADAS_T15_VACIO))) &&
   identical(t$t15_no_aceptadas(linea(agenda), aceptadas = t$ACEPTADAS_T15_VACIO), character(0)))
ok("4 normal: la lista de siempre NO la acepta (en modo normal la T15 sigue fallando si aparece)",
   identical(unname(t$t15_no_aceptadas(linea(agenda))), agenda))
ok("4 mutante: la lista de vacío no acepta otra escritura (bancos_movimientos, otra llave de la Agenda)",
   identical(unname(t$t15_no_aceptadas(linea(c("networks/bancos_movimientos.rds", "networks/pagar_hoy.rds")),
                                       aceptadas = t$ACEPTADAS_T15_VACIO)),
             c("networks/bancos_movimientos.rds", "networks/pagar_hoy.rds")))
txt15 <- paste(readLines(T15, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ok("4 la T15 usa la lista de vacío solo con modo == \"vacio\"",
   grepl('if (identical(modo, "vacio"))   # the empty tenant', txt15, fixed = TRUE) &&
   grepl("aceptadas = ACEPTADAS_T15_VACIO", txt15, fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
