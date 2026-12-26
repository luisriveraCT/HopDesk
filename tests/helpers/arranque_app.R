# =============================================================================
# tests/helpers/arranque_app.R
# The REAL app (app.R, not a fixture) for tests/test_arranque_app_chromote.R,
# in its own Rscript (start_bg_app), against the DEV bucket -- and writing
# nothing to S3, reading nothing from production.
#
#  - Writes: in THIS process only, aws.s3's write functions are replaced by
#    no-ops that log "[ARRANQUE] escritura omitida <fn> <key>". The process
#    ends with the test; nothing else ever runs in it (LEEME rule 5).
#    ARR_ESCRITURA = "403": they fail as an IAM deny would instead (below).
#  - Reads: real, from antiguedad-rds-dev only (named; every other bucket
#    answers NoSuchKey). app.R's local start copies the user accounts from
#    prod into dev ([DEV SYNC], R/global.R); here that copy can't write
#    anyway, so it is told prod has nothing and skips.
#  - ARR_MODO = "vacio": every read of a tenant's data answers "NoSuchKey"
#    except what signing in needs (hd-admin/*, <client>/usuarios.rds,
#    <client>/tiers_config.rds) -- the cold start with empty catalogs, the
#    2026-11-03 "Cargando… 14%" incident. Its HEAD (head_object,
#    object_exists) answers 404 the same way: with a real HEAD the GET said
#    "no such file" and the HEAD "it exists", and a strict read refused
#    (PERF11, 2026-12-10) -- a tenant that is empty for one is empty for both.
#  - The single-instance lock (R/global.R) is keyed on client and bucket
#    under %LOCALAPPDATA%\HopDesk; a dev app already running holds it. This
#    process takes its own LOCALAPPDATA (a temp folder): it can't overwrite
#    anything, so the lock's reason doesn't apply.
#
# ARR_RAIZ: the checkout whose app.R to run (default: this one), with this
# checkout's environment.
# =============================================================================
raiz <- normalizePath(Sys.getenv("ARR_RAIZ", "."), winslash = "/")
# T173: no real key reaches the real app (tests/helpers/sin_llaves_reales.R).
# The helper sits next to this file (or under the working directory).
.arr_llaves <- new.env()
local({
  propio <- NULL
  for (i in rev(seq_len(sys.nframe()))) if (!is.null(propio <- sys.frame(i)$ofile)) break
  cands <- c(if (is.character(propio)) file.path(dirname(propio), "sin_llaves_reales.R"),
             "tests/helpers/sin_llaves_reales.R")
  cands <- cands[file.exists(cands)]
  if (!length(cands)) stop("[T173] arranque_app.R needs tests/helpers/sin_llaves_reales.R next to it")
  sys.source(cands[1], envir = .arr_llaves)
})
# Another checkout has no .Renviron files (git ignores them): take this one's,
# already resolved to dev, instead of copying secrets there. global.R then
# finds no .Renviron.local and leaves the environment as is. T173: only the
# allow list of those files stays (this .Renviron is production's, whole), and
# HOPDESK_SECRETS_KEY is a test key.
if (!identical(raiz, normalizePath(".", winslash = "/"))) {
  # A folder with its own .Renviron (the deploy folder) would have global.R
  # load production's environment over this one: run a worktree of its
  # commit instead (git worktree add --detach <dir> <commit>).
  if (file.exists(file.path(raiz, ".Renviron")))
    stop("[ARRANQUE] ", raiz, " has its own .Renviron (production?): run a worktree of its commit instead")
  .arr_llaves$hd_entorno_permitido(c(".Renviron", ".Renviron.local"))
}
# T173: checked after the files above are read, by hashes only; and no child
# of this process (the Excel worker, callr) reads a user .Renviron.
.arr_llaves$hd_sin_llaves_reales(donde = "arranque_app.R")
.arr_llaves$hd_hijos_sin_renviron_usuario()
setwd(raiz)
Sys.setenv(LOCALAPPDATA = normalizePath(file.path(tempdir(), "arranque_lock"), winslash = "\\", mustWork = FALSE))
dir.create(Sys.getenv("LOCALAPPDATA"), showWarnings = FALSE, recursive = TRUE)
Sys.unsetenv("HOPDESK_PRODUCTION")
# Not a real start: global.R skips the prod->dev account copy (CM24).
Sys.setenv(HOPDESK_SIN_COPIA_DEV = "1")
modo <- Sys.getenv("ARR_MODO", "normal")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

loadNamespace("aws.s3")
# ARR_ESCRITURA = "403" (VEL, the 11-15 Dec write lock): every write fails the
# way aws.s3 fails when IAM denies it -- httr::stop_for_status()'s condition,
# classes http_403/http_400/http_error, "Forbidden (HTTP 403)." -- instead of
# being skipped, and logs "[ARRANQUE] escritura negada <fn> <key>". Does a
# session survive a bucket it cannot write to, and does every failure show?
# T160: every line of the harness goes to stderr with cat(), never message():
# a write the app wraps in suppressMessages() (bump_sync_version's
# sync_versions.rds, the bus seal) hid the "omitida" line too, and the tests
# that demand ZERO voided writes (test_t136 V4, the T15) could pass blind.
escritura_403 <- identical(Sys.getenv("ARR_ESCRITURA"), "403")
.arr_linea <- function(...) cat(sprintf(...), "\n", sep = "", file = stderr())
.arr_omitida <- function(nombre) {
  force(nombre)
  function(...) {
    a <- list(...)
    llave <- a$object %||% if (length(a) >= 2L) a[[2]] else "?"
    llave <- if (is.character(llave)) llave[1] else "?"
    if (escritura_403) {
      .arr_linea("[ARRANQUE] escritura negada %s %s", nombre, llave)
      stop(structure(class = c("http_403", "http_400", "http_error", "error", "condition"),
                     list(message = "Forbidden (HTTP 403).", call = NULL)))
    }
    .arr_linea("[ARRANQUE] escritura omitida %s %s", nombre, llave)
    invisible(TRUE)
  }
}
# ARR_ESCRIBIBLE = "<client>" (Calendario e2e, INTEGRADOR 2026-12-21): the
# writes to THAT client's folder in the DEV bucket go through for real, so a
# test can read back what an action saved (tests/test_calendario_operaciones_chromote.R,
# which backs those files up first and restores them after). Every other
# write -- another client, hd-admin, any other bucket, no bucket named -- is
# voided (or denied) as always, and logged. Unset: exactly as before.
# ARR_ESCRIBIBLE_HD = "<key>" (multifirma rama 5, its Chrome test: the HopDesk
# intervention lives in hd-admin/multifirma_intervenciones.rds): ONE hd-admin
# key from a closed list, dev bucket only; any other value, or any bucket but
# dev (production included), stops the start. The test that uses it backs the
# key up and restores it (or deletes it) in on.exit.
# tests/test_arranque_escribible.R takes these four definitions from this file.
ARR_BUCKET_DEV <- "antiguedad-rds-dev"
ARR_HD_PERMITIDAS <- c("multifirma_intervenciones.rds")

# Stops on a value the harness must not accept. Returns TRUE otherwise.
.arr_validar_escribible <- function(escribible, escribible_hd, bucket) {
  if (nzchar(escribible) && (grepl("/", escribible, fixed = TRUE) || identical(escribible, "hd-admin")))
    stop("[ARRANQUE] ARR_ESCRIBIBLE must be one client's folder name, not hd-admin: ", escribible, call. = FALSE)
  if (nzchar(escribible_hd)) {
    if (!escribible_hd %in% ARR_HD_PERMITIDAS)
      stop("[ARRANQUE] ARR_ESCRIBIBLE_HD admits only ", paste(ARR_HD_PERMITIDAS, collapse = ", "), ", not: ", escribible_hd, call. = FALSE)
    if (!identical(bucket, ARR_BUCKET_DEV))
      stop("[ARRANQUE] ARR_ESCRIBIBLE_HD needs the dev bucket (S3_BUCKET = ", ARR_BUCKET_DEV, "), not: ", bucket, call. = FALSE)
  }
  TRUE
}

# TRUE when a write to `llave` in `cubeta` goes through for real.
.arr_llave_real <- function(llave, cubeta, escribible, escribible_hd) {
  if (!identical(as.character(cubeta)[1], ARR_BUCKET_DEV) || !is.character(llave) || length(llave) != 1L) return(FALSE)
  (nzchar(escribible) && startsWith(llave, paste0(escribible, "/"))) ||
    (nzchar(escribible_hd) && escribible_hd %in% ARR_HD_PERMITIDAS && identical(llave, paste0("hd-admin/", escribible_hd)))
}
escribible <- Sys.getenv("ARR_ESCRIBIBLE")
escribible_hd <- Sys.getenv("ARR_ESCRIBIBLE_HD")
.arr_validar_escribible(escribible, escribible_hd, Sys.getenv("S3_BUCKET"))
.arr_reales <- list()
.arr_escritura <- function(nombre) {
  omitida <- .arr_omitida(nombre); force(nombre)
  if (!nzchar(escribible) && !nzchar(escribible_hd)) return(omitida)
  real <- .arr_reales[[nombre]]
  function(...) {
    a <- list(...)
    llave <- a$object %||% if (length(a) >= 2L) a[[2]] else "?"
    llave <- if (is.character(llave)) llave[1] else "?"
    cubeta <- a$bucket
    if (.arr_llave_real(llave, cubeta, escribible, escribible_hd)) {
      .arr_linea("[ARRANQUE] escritura real (ARR_ESCRIBIBLE) %s %s", nombre, llave)
      return(real(...))
    }
    omitida(...)
  }
}
for (f in c("s3saveRDS", "put_object", "s3write_using", "s3save", "delete_object", "copy_object", "put_bucket"))
  if (exists(f, envir = asNamespace("aws.s3"), inherits = FALSE)) {
    .arr_reales[[f]] <- get(f, envir = asNamespace("aws.s3"))
    utils::assignInNamespace(f, .arr_escritura(f), "aws.s3")
  }

# Reads: only the dev bucket, by name. (Production's bucket name has no
# "prod" in it, so a pattern on the name protects nothing.) Anything else,
# the [DEV SYNC] copy included, answers NoSuchKey.
DEV <- "antiguedad-rds-dev"
.arr_cubeta_dev <- function(bucket, object) {
  if (!is.null(bucket) && !missing(bucket)) return(identical(as.character(bucket)[1], DEV))
  grepl(paste0("^s3://", DEV, "/"), as.character(object %||% "")[1])
}
# T91b: the 3 test publications (every client tier reads them).
.arr_avisos_prueba <- function(real_df, autor) {
  ahora <- as.POSIXct(Sys.time(), tz = "UTC")
  todos <- get("niveles_cliente", envir = globalenv())()   # the app is loaded when avisos are read
  niv <- as.character(jsonlite::toJSON(todos))
  alta <- as.character(jsonlite::toJSON(stats::setNames(as.list(rep(format(ahora - 1800, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"), length(todos))), todos), auto_unbox = TRUE))
  fila <- function(id, titulo, creado, editado_en = as.POSIXct(NA, tz = "UTC"), niveles_alta = NA_character_) data.frame(
    id = id, tipo = "publicado", clase = "comunicado", titulo = titulo, cuerpo = "Prueba de T91b (solo lectura)",
    severidad = "info", niveles = niv, usuarios = "[]", permiso = NA_character_, clave = NA_character_, contador = 1L,
    enlace = NA_character_, creado_por = autor, creado = creado, actualizado = creado,
    vence = ahora + 7 * 86400, retirado = FALSE, retirado_por = NA_character_, retirado_en = as.POSIXct(NA, tz = "UTC"),
    hechos = "[]", descartados = NA_character_, editado_en = editado_en,
    editado_por = if (is.na(editado_en)) NA_character_ else autor, niveles_alta = niveles_alta, stringsAsFactors = FALSE)
  prueba <- rbind(
    fila("t91b-editar", "Prueba T91b: para editar", ahora - 86400),
    fila("t91b-editada", "Prueba T91b: ya editada", ahora - 86400, editado_en = ahora - 3600),
    fila("t91b-ampliada", "Prueba T91b: nivel agregado", ahora - 86400, editado_en = ahora - 1800, niveles_alta = alta))
  if (is.data.frame(real_df) && nrow(real_df)) dplyr::bind_rows(real_df, prueba) else prueba
}

# T120: the one test policy a forced catalog reads as (business days, forward).
.arr_catalogo_prueba <- function() tibble::tibble(
  id = "t120-prueba-habiles", name = "Prueba T120: días hábiles", type = "weekdays",
  params = list(list(days = 1:5)), roll_direction = "forward", created_by = "arranque",
  created_at = Sys.time(), updated_at = Sys.time())
# T136: invented bank movements and liabilities in several currencies, for
# the client of ARR_FORZAR_DATOS_MONEDAS (dev's networks has accounts but no
# movements and no liabilities). Everything is made up -- parties, concepts,
# amounts, folios -- except the client's accounts, taken by their internal
# id and company only (never a bank account number). The liabilities have no
# rule (recurrence_type NA), so Pasivos' daily refresh has nothing to add and
# writes nothing (tests/test_t136_datos_monedas_arranque.R).
.arr_datos_monedas <- function(cuentas, hoy = Sys.Date()) {
  hoy <- as.Date(hoy)
  vacio <- list(bancos_movimientos = NULL, pasivos_liabilities = NULL, pasivos_provisions = NULL)
  if (!is.data.frame(cuentas) || !nrow(cuentas) || !all(c("id", "Moneda") %in% names(cuentas))) return(vacio)
  if ("activa" %in% names(cuentas)) cuentas <- cuentas[!(cuentas$activa %in% FALSE), , drop = FALSE]
  elegidas <- do.call(rbind, lapply(split(cuentas, cuentas$Moneda), utils::head, 2L))
  emp <- if ("Empresa" %in% names(cuentas)) as.character(stats::na.omit(cuentas$Empresa))[1] else NA_character_
  d0 <- as.Date(format(hoy, "%Y-%m-01"))
  dias <- pmin(hoy, d0 + c(0L, 4L, 9L))
  partes <- c("Proveedor de Prueba Uno", "Cliente de Prueba Dos", "Servicio de Prueba Tres")
  movs <- do.call(rbind, lapply(seq_len(nrow(elegidas)), function(i) {
    k <- (i - 1L) * 3L + 1:3
    data.frame(id = sprintf("t136-mov-%02d", k), cuenta_id = as.character(elegidas$id[i]), fecha = dias,
               hora = "10:00:00", recibo = sprintf("T136-%04d", k), descripcion_raw = paste("PRUEBA T136", k),
               tipo = c("spei_out", "spei_in", "comision"), parte = partes, rfc = NA_character_,
               referencia = sprintf("T136-REF-%02d", k), clave_rastreo = NA_character_,
               concepto = c("Pago de prueba", "Cobro de prueba", "Comisión de prueba"),
               cargo = c(1250 * i, 0, 35), abono = c(0, 4800 * i, 0), saldo_banco = NA_real_, conciliado = FALSE,
               doc_vinculado = NA_character_, agenda_id = NA_character_,
               importado_at = as.POSIXct(paste(d0, "09:00:00"), tz = "UTC"), fuente = "manual", eliminado = FALSE,
               eliminado_por = NA_character_, eliminado_at = as.POSIXct(NA, tz = "UTC"),
               notas = "Dato inventado (T136, solo lectura)", stringsAsFactors = FALSE)
  }))
  monedas <- c("MXN", "USD", "EUR")
  liabs <- data.frame(id = sprintf("t136-pasivo-%d", 1:3), categoria = "regular",
                      subcategoria = c("renta", "servicios", "software"),
                      nombre = c("Prueba T136 · Renta", "Prueba T136 · Servicio", "Prueba T136 · Licencias"),
                      empresa = emp, parte = c("Arrendadora de Prueba", "Servicios de Prueba", "Software de Prueba"),
                      moneda_pago = monedas, cotizado_en = NA_character_, recurrence_type = NA_character_,
                      amount_default = c(18000, 950, 400), estado = "active", notas = "Dato inventado (T136, solo lectura)",
                      created_by = "arranque", stringsAsFactors = FALSE)
  provs <- do.call(rbind, lapply(1:3, function(i) data.frame(
    id = sprintf("t136-prov-%d%d", i, 1:3), liability_id = liabs$id[i], origin = "manual", occurrence_index = NA_integer_,
    estado = "provisional", fecha_calculada = hoy + c(3L, 12L, 26L), fecha_efectiva = hoy + c(3L, 12L, 26L),
    empresa = emp, parte = liabs$parte[i], moneda_pago = monedas[i], cotizado_en = NA_character_,
    amount_pago = liabs$amount_default[i] * c(1, 1.02, 1.05), documento = sprintf("T136-DOC-%d%d", i, 1:3),
    referencia = sprintf("T136-%d%d", i, 1:3), reverted_count = 0L, generated_by = "arranque",
    stringsAsFactors = FALSE)))
  list(bancos_movimientos = movs, pasivos_liabilities = liabs, pasivos_provisions = provs)
}
.arr_leer <- function(nombre) {   # functions shaped (object, bucket, ...)
  real <- get(nombre, envir = asNamespace("aws.s3")); force(nombre)
  function(object, bucket = NULL, ...) {
    if (!.arr_cubeta_dev(bucket, object))
      stop("NoSuchKey (prueba de arranque: solo se lee ", DEV, "): ", object)
    if (identical(modo, "vacio") && nombre %in% c("s3readRDS", "head_object", "object_exists")) {
      permitida <- grepl("^hd-admin/", object) || grepl("/(usuarios|tiers_config)[.]rds$", object)
      if (!permitida && identical(nombre, "s3readRDS")) stop("NoSuchKey (ARR_MODO = vacio): ", object)
      if (!permitida) {   # what aws.s3 does on a 404 HEAD: FALSE, and says so
        message("Client error: (404) Not Found (ARR_MODO = vacio): ", object)
        return(FALSE)
      }
    }
    # ARR_FORZAR_DATOS_MONEDAS (T136): in THIS process only, that client's
    # bank movements and liabilities read as .arr_datos_monedas()'s invented
    # rows (MXN, USD, EUR), so Bancos, Pasivos and their currency colours can
    # be seen with rows. In memory only; writes stay voided, and logged.
    cli_dm <- Sys.getenv("ARR_FORZAR_DATOS_MONEDAS")
    if (nzchar(cli_dm) && grepl(paste0("(^|/)", cli_dm, "/(bancos_movimientos|pasivos_liabilities|pasivos_provisions)[.]rds$"), object)) {
      if (nombre %in% c("object_exists", "head_object")) return(TRUE)
      if (identical(nombre, "s3readRDS")) {
        obj_cu <- sub("[a-z_]+[.]rds$", "ctas_cuentas.rds", object)
        cu <- tryCatch(if (is.null(bucket)) real(object = obj_cu, ...) else real(object = obj_cu, bucket = bucket, ...),
                       error = function(e) NULL)
        tabla <- sub("^.*/([a-z_]+)[.]rds$", "\\1", object)
        d <- .arr_datos_monedas(cu)[[tabla]]
        # cat() to stderr, not message(): the app reads inside suppressMessages()
        # (.s3_read_raw_with_retry), which would hide this line from the log.
        cat("[ARRANQUE] datos de monedas T136 forzados: ", if (is.data.frame(d)) nrow(d) else 0L, " filas en ", object,
            "\n", sep = "", file = stderr())
        return(d)
      }
    }
    # ARR_FORZAR_TEMA + ARR_FORZAR_TEMA_CLIENTE (TEMA 5a): in THIS process only,
    # that client's group_config.rds reads with that theme (a missing file
    # reads as just the theme), so a client in Marca can be tried without
    # writing it to dev. Nothing is written.
    tema_f <- Sys.getenv("ARR_FORZAR_TEMA"); cli_f <- Sys.getenv("ARR_FORZAR_TEMA_CLIENTE")
    if (identical(nombre, "s3readRDS") && nzchar(tema_f) && nzchar(cli_f) &&
        grepl(paste0("(^|/)", cli_f, "/group_config[.]rds$"), object)) {
      r <- tryCatch(if (is.null(bucket)) real(object = object, ...) else real(object = object, bucket = bucket, ...),
                    error = function(e) list())
      if (!is.list(r)) r <- list()
      r$tema <- tema_f
      cat("[ARRANQUE] tema forzado a ", tema_f, " para ", object, "\n", sep = "", file = stderr())
      return(r)
    }
    # ARR_FORZAR_AVISOS_CLIENTE + ARR_FORZAR_AVISOS_AUTOR (T91b): in THIS
    # process only, that client's avisos read with 3 test publications by
    # that user (writes are void here, so what the screen publishes is gone
    # on the next read): one to edit, one already edited, one whose tiers an
    # edit added (new for them, not "edited"). Nothing is written.
    cli_av <- Sys.getenv("ARR_FORZAR_AVISOS_CLIENTE"); autor_av <- Sys.getenv("ARR_FORZAR_AVISOS_AUTOR")
    if (nzchar(cli_av) && nzchar(autor_av) && grepl(paste0("(^|/)", cli_av, "/avisos/avisos[.]rds$"), object)) {
      if (nombre %in% c("object_exists", "head_object")) return(TRUE)
      if (identical(nombre, "s3readRDS")) {
        ra <- tryCatch(if (is.null(bucket)) real(object = object, ...) else real(object = object, bucket = bucket, ...),
                       error = function(e) NULL)
        cat("[ARRANQUE] avisos de prueba T91b forzados para ", object, "\n", sep = "", file = stderr())
        return(.arr_avisos_prueba(ra, tolower(autor_av)))
      }
    }
    # ARR_FORZAR_REQ_CLIENTE (T95b2): in THIS process only, that client's
    # requisiciones.rds reads with one more test requisition without a
    # provision ("Prueba T95b2"), so Panorama's Pendiente can be seen without
    # writing to dev. Nothing is written.
    cli_rq <- Sys.getenv("ARR_FORZAR_REQ_CLIENTE")
    if (nzchar(cli_rq) && grepl(paste0("(^|/)", cli_rq, "/requisiciones[.]rds$"), object)) {
      if (nombre %in% c("object_exists", "head_object")) return(TRUE)
      if (identical(nombre, "s3readRDS")) {
        rq <- tryCatch(if (is.null(bucket)) real(object = object, ...) else real(object = object, bucket = bucket, ...),
                       error = function(e) NULL)
        t0 <- as.POSIXct(NA, tz = "UTC")
        prueba <- data.frame(id = "t95b2-prueba", folio = "REQ-PRUEBA-T95B2", titulo = "Prueba T95b2: sin provisión",
                             empresa = NA_character_, proveedor = NA_character_, monto = 100, moneda = "MXN",
                             notas = NA_character_, prioridad = NA_integer_, carpeta_id = NA_character_,
                             creado_por = "arranque", creado = as.POSIXct(Sys.time(), tz = "UTC"),
                             actualizado_por = NA_character_, actualizado = t0, provision_id = NA_character_,
                             ligada_por = NA_character_, ligada_en = t0, papelera_por = NA_character_, papelera_en = t0,
                             stringsAsFactors = FALSE)
        cat("[ARRANQUE] requisición de prueba T95b2 forzada para ", object, "\n", sep = "", file = stderr())
        return(if (is.data.frame(rq) && nrow(rq)) dplyr::bind_rows(rq, prueba) else prueba)
      }
    }
    # ARR_FORZAR_POLITICA_CLIENTE (T120), the catalog: an empty or missing
    # policy catalog of that client reads as one test policy (dev's has none).
    cli_pc <- Sys.getenv("ARR_FORZAR_POLITICA_CLIENTE")
    if (nombre %in% c("object_exists", "head_object") && nzchar(cli_pc) &&
        grepl(paste0("(^|/)", cli_pc, "/(policy_catalog|pasivos_liabilities)[.]rds$"), object))
      return(TRUE)   # the forced catalog / liabilities exist (they read as the test ones)
    # ...and with no liability at all, the liabilities read as one test
    # liability that uses the test policy (dev's networks has none).
    if (identical(nombre, "s3readRDS") && nzchar(cli_pc) &&
        grepl(paste0("(^|/)", cli_pc, "/pasivos_liabilities[.]rds$"), object)) {
      rl <- tryCatch(if (is.null(bucket)) real(object = object, ...) else real(object = object, bucket = bucket, ...),
                     error = function(e) NULL)
      if (!is.data.frame(rl) || !nrow(rl) || !any(!(rl$estado %in% "deleted"))) {
        cat("[ARRANQUE] pasivo de prueba forzado (sin pasivos en ", object, ") · con=t120-pasivo-prueba · sin= · politica=t120-prueba-habiles", "\n", sep = "", file = stderr())
        return(data.frame(id = "t120-pasivo-prueba", nombre = "Pasivo de prueba T120", categoria = "regular",
                          empresa = NA_character_, estado = "active", policy_ids = "t120-prueba-habiles",
                          stringsAsFactors = FALSE))
      }
    }
    if (identical(nombre, "s3readRDS") && nzchar(cli_pc) &&
        grepl(paste0("(^|/)", cli_pc, "/policy_catalog[.]rds$"), object)) {
      r <- tryCatch(if (is.null(bucket)) real(object = object, ...) else real(object = object, bucket = bucket, ...),
                    error = function(e) NULL)
      if (!is.data.frame(r) || !nrow(r)) {
        r <- .arr_catalogo_prueba()
        cat("[ARRANQUE] catálogo de políticas forzado (1 política de prueba) para ", object, "\n", sep = "", file = stderr())
      }
      return(r)
    }
    r <- if (is.null(bucket)) real(object = object, ...) else real(object = object, bucket = bucket, ...)
    # ARR_FORZAR_SAP_DIAS (T151b), e.g. "AR=0,AP=10": in THIS process only,
    # each named ledger's SAP snapshot reads as saved that many days ago (one
    # hour before now on that day), so Panorama's per-ledger rule can be seen
    # with one stale ledger and the other fresh. Nothing is written.
    sap_dias <- Sys.getenv("ARR_FORZAR_SAP_DIAS")
    if (identical(nombre, "s3readRDS") && nzchar(sap_dias) && is.list(r) &&
        grepl("/sap_snapshot_(AR|AP)[.]rds$", object)) {
      libro <- sub("^.*/sap_snapshot_(AR|AP)[.]rds$", "\\1", object)
      pares <- strsplit(strsplit(sap_dias, ",", fixed = TRUE)[[1]], "=", fixed = TRUE)
      dias <- stats::setNames(as.numeric(vapply(pares, `[`, "", 2L)), trimws(vapply(pares, `[`, "", 1L)))
      if (!is.na(dias[libro])) {
        r$saved_at <- Sys.time() - dias[[libro]] * 86400 - 3600
        cat("[ARRANQUE] fecha de SAP forzada: ", libro, " hace ", dias[[libro]], " días (", object, ")\n", sep = "", file = stderr())
      }
    }
    # ARR_FORZAR_NIVEL + ARR_FORZAR_USUARIO (T69): in THIS process only, that
    # account reads as that tier (e.g. the client test user as "compras"),
    # so a tier with no dev account can be tried. Nothing is written.
    nivel <- Sys.getenv("ARR_FORZAR_NIVEL"); quien <- tolower(trimws(Sys.getenv("ARR_FORZAR_USUARIO")))
    if (identical(nombre, "s3readRDS") && nzchar(nivel) && nzchar(quien) && grepl("/usuarios[.]rds$", object) &&
        is.data.frame(r) && all(c("username", "tier") %in% names(r))) {
      i <- tolower(trimws(r$username)) == quien
      if (any(i)) { r$tier[i] <- nivel; cat("[ARRANQUE] nivel forzado a ", nivel, " para 1 cuenta de ", object, "\n", sep = "", file = stderr()) }
    }
    # ARR_FORZAR_POLITICA_CLIENTE (T120): in THIS process only, that client's
    # first active liability reads with the first policy of its catalog, so
    # "a policy in use cannot be deleted" can be seen without writing to dev
    # (no dev liability has a policy yet). Nothing is written.
    cli_p <- Sys.getenv("ARR_FORZAR_POLITICA_CLIENTE")
    if (identical(nombre, "s3readRDS") && nzchar(cli_p) &&
        grepl(paste0("(^|/)", cli_p, "/pasivos_liabilities[.]rds$"), object) && is.data.frame(r) && nrow(r)) {
      cat_obj <- sub("pasivos_liabilities[.]rds$", "policy_catalog.rds", object)
      cat_r <- tryCatch(if (is.null(bucket)) real(object = cat_obj, ...) else real(object = cat_obj, bucket = bucket, ...),
                        error = function(e) NULL)
      if (!is.data.frame(cat_r) || !nrow(cat_r)) cat_r <- .arr_catalogo_prueba()
      i <- which(!(r$estado %in% "deleted"))[1]
      if (is.data.frame(cat_r) && nrow(cat_r) && !is.na(i)) {
        if (!"policy_ids" %in% names(r)) r$policy_ids <- NA_character_
        r$policy_ids[i] <- as.character(cat_r$id[1])
        otro <- which(!(r$estado %in% "deleted"))[2]
        cat("[ARRANQUE] política forzada en 1 pasivo de ", object, " · con=", r$id[i],
            " · sin=", if (!is.na(otro)) r$id[otro] else "", " · politica=", cat_r$id[1], "
", sep = "", file = stderr())
      }
    }
    r
  }
}
for (f in c("s3readRDS", "get_object", "head_object", "object_exists", "save_object", "s3load"))
  if (exists(f, envir = asNamespace("aws.s3"), inherits = FALSE))
    utils::assignInNamespace(f, .arr_leer(f), "aws.s3")
.arr_listar <- function(nombre) {   # functions shaped (bucket, ...)
  real <- get(nombre, envir = asNamespace("aws.s3")); force(nombre)
  function(bucket, ...) {
    if (!identical(as.character(bucket)[1], DEV)) stop("NoSuchBucket (prueba de arranque: solo ", DEV, ")")
    real(bucket = bucket, ...)
  }
}
for (f in c("get_bucket", "get_bucket_df", "bucket_exists"))
  if (exists(f, envir = asNamespace("aws.s3"), inherits = FALSE))
    utils::assignInNamespace(f, .arr_listar(f), "aws.s3")
.arr_using_real <- get("s3read_using", envir = asNamespace("aws.s3"))
utils::assignInNamespace("s3read_using", function(FUN, ..., object, bucket = NULL, opts = NULL) {
  if (!.arr_cubeta_dev(bucket, object))
    stop("NoSuchKey (prueba de arranque: solo se lee ", DEV, "): ", object)
  .arr_using_real(FUN, ..., object = object, bucket = bucket, opts = opts)
}, "aws.s3")
# PERF2: the app's S3 batch (R/s3_lote.R) would read with curl, round this net.
# It reads through the patched s3readRDS above instead, key by key, so dev-only
# and the modes (vacio, forced theme/tier/policy) still hold. ARR_LOTE_REAL=1
# (measuring only, plain normal mode): the real curl batch, any bucket but dev
# answering "missing" without a request.
if (identical(Sys.getenv("ARR_LOTE_REAL"), "1") && identical(modo, "normal") &&
    !nzchar(paste0(Sys.getenv("ARR_FORZAR_TEMA"), Sys.getenv("ARR_FORZAR_NIVEL"), Sys.getenv("ARR_FORZAR_POLITICA_CLIENTE")))) {
  options(hopdesk.s3_lote_cubeta_permitida = DEV, hopdesk.s3_lote_lector = NULL)
} else options(hopdesk.s3_lote_lector = function(llave, bucket) aws.s3::s3readRDS(object = llave, bucket = bucket))

# ARR_TRACE (T69b): Shiny writes every message it sends ("send") to this
# process's log, to tell "never written" from "lost on the way".
if (nzchar(Sys.getenv("ARR_TRACE"))) options(shiny.trace = Sys.getenv("ARR_TRACE"))
# ARR_TRAZA_SETWD (T74 F1): every setwd() in THIS process goes to the log
# with the directory, the one it leaves and the callers, to find what leaves
# the session's working directory in the R temp folder.
# T181: cat() to stderr, not message(): a setwd() inside suppressMessages()
# (the app's own, or a package's) would hide its line, and this tracer is
# here precisely to see every setwd().
if (nzchar(Sys.getenv("ARR_TRAZA_SETWD")))
  trace("setwd", where = baseenv(), print = FALSE, tracer = quote(cat(
    "[SETWD] ", getwd(), " -> ", dir, " | ",
    paste(utils::head(rev(vapply(sys.calls(), function(cl) paste(deparse(cl[[1]], nlines = 1L), collapse = ""), "")), 9)[-(1:3)],
          collapse = " < "), "\n", sep = "", file = stderr())))
# HOTFIX2 (2026-12-22): app.R runs the way shinyapps runs it -- in its OWN
# environment, a child of shiny's sharedEnv, itself a child of globalenv
# (shiny::shinyAppDir: sourceUTF8(app.R, envir = new.env(parent = sharedEnv))).
# R/ still loads into globalenv (app.R's source() calls). Run in globalenv, as
# before, a name app.R defines only at its top level was visible to R/'s
# functions here and not in prod: HD_PESTANAS_FINANCIERAS killed every prod
# session after sign-in through three batches. test_simbolos_solo_app.R is the
# static guard of the same thing.
.arr_compartido <- new.env(parent = globalenv())
app <- source(file.path(raiz, "app.R"), local = new.env(parent = .arr_compartido))$value
cubeta <- tryCatch(.s3_bucket(), error = function(e) Sys.getenv("S3_BUCKET"))
if (!identical(cubeta, "antiguedad-rds-dev"))
  stop("[ARRANQUE] the app is not on the dev bucket (", cubeta, "): refusing to start")
# T173: app.R just ran R/global.R, which reads the .Renviron files of the
# app's folder (a .Renviron copied there -- production's, whole -- would load
# the real master key, SAP and every token AFTER the check above). Checked
# again now, before any session starts.
.arr_llaves$hd_sin_llaves_reales(donde = "arranque_app.R, después de global.R")
rm(.arr_llaves)
# PENDIENTES 164: the market caches (hd-admin/mercado/*, hd-admin/fx/*) are
# read from dev as they are, never fetched. mercado_datos_refrescar() sent a
# child to the ECB and the New York Fed on every client sign-in (62-98 s,
# some ECB currencies failing every time, 2026-12-17); what it brought could
# never be saved here (writes are voided) and the screen read dev's caches
# anyway: network, CPU and two voided writes for nothing. Banxico and FRED
# were already out (no token since T173; fx_fix()/fx_divisas() fetch nothing
# without it). Replaced after app.R, which defines it; the Refrescar button
# gets the same. ARR_MERCADO_RED = "1": the real fetch, to watch the child.
if (!identical(Sys.getenv("ARR_MERCADO_RED"), "1"))
  assign("mercado_datos_refrescar", local({
    dicho <- FALSE
    function(...) {
      if (!dicho) { .arr_linea("[ARRANQUE] mercado: sin bajar (las cachés se leen de dev)"); dicho <<- TRUE }
      "espera"
    }
  }), envir = globalenv())
message(sprintf("[ARRANQUE] app.R from %s, bucket %s, modo %s", raiz, cubeta, modo))
app
