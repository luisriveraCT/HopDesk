# =============================================================================
# scripts/demo_colibri.R
# DEMO «Grupo Colibrí» (client_id "grupo-colibri"): writes the synthetic client of
# scripts/demo_colibri_datos.R with the app's own writers -- strict read and
# If-Match (modificar_tabla_completa, modificar_pasivos_liabilities, the
# Pasivos refresh), each write with its Actividad event -- never with a bare
# s3saveRDS. Paso 0: hopdesk_coord/tablas/tareas/DEMO_colibri_paso0.md.
#
# Usage, from the repo root:
#   Rscript --vanilla scripts/demo_colibri.R <.Renviron> <modo> [hoy=today] [semilla=1]
#   modo:
#     identidad   registry row, the client folder, its group, the 5 companies and
#                 one user per invitable client level (colibri_<level>). Needs
#                 DEMO_CLAVE (the users' password; never printed). Re-running
#                 only adds what is missing. Dev only in practice: in prod the
#                 client comes from a request Luis approves, and that approval
#                 refuses a client that is already in the registry.
#     empresas    only the group and the 5 companies, into a client that is
#                 ALREADY in the registry and active (approved from the app);
#                 never the registry, the folder or users. The prod path.
#     datos     the ERP snapshot (AR/AP), suppliers, bank catalog, accounts and
#                 6 months of movements, the liabilities and their provisions.
#                 Refuses a table that already has rows: run reiniciar first.
#     reiniciar   deletes ONLY the data tables `datos` writes (never users,
#                 companies, the registry or Actividad), then nothing else.
#     refrescar   reiniciar + datos (with a new `hoy`): the demo never ages.
#   DEMO_SECO=1: dry run. Only READS (strictly) and prints what each mode would
#     write or delete, with counts; no writer is called, nothing is queued for
#     Actividad. Run it first, in prod always.
#   A bucket that is not antiguedad-rds-dev needs DEMO_PROD=1.
#   Only the client ids in DC_DEMOS may be touched.
# Prints counts only (no secret, no name of a person).
# =============================================================================
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) stop("uso: demo_colibri.R <.Renviron> <identidad|empresas|datos|reiniciar|refrescar> [hoy] [semilla]")
RENV <- args[1]; MODO <- args[2]
HOY <- if (length(args) >= 3 && nzchar(args[3])) as.Date(args[3]) else Sys.Date()
SEMILLA <- if (length(args) >= 4) as.integer(args[4]) else 1L
if (!MODO %in% c("identidad", "empresas", "datos", "reiniciar", "refrescar")) stop("modo desconocido")
SECO <- identical(Sys.getenv("DEMO_SECO"), "1")
if (!file.exists(RENV)) stop("no existe el archivo de entorno")
if (!file.exists("R/persistence.R")) stop("corre desde la raíz del repo")

DC_DEMOS <- c("grupo-colibri")   # the only client ids this script may write or delete
Sys.unsetenv(c("AWS_ACCESS_KEY_ID", "AWS_SECRET_ACCESS_KEY", "AWS_DEFAULT_REGION", "S3_BUCKET", "HOPDESK_PRODUCTION"))
readRenviron(RENV)
B <- Sys.getenv("S3_BUCKET")
ES_DEV <- identical(B, "antiguedad-rds-dev")
if (!ES_DEV && !identical(Sys.getenv("DEMO_PROD"), "1")) stop("el bucket no es el de dev y DEMO_PROD no es 1: me detengo")
if (MODO == "identidad" && !SECO && nchar(Sys.getenv("DEMO_CLAVE")) < 8) stop("falta DEMO_CLAVE (8+ caracteres, con dígito y símbolo)")

source("scripts/demo_colibri_datos.R")
CID <- DC_CLIENTE
if (!CID %in% DC_DEMOS) stop("cliente fuera de la lista blanca de demos")
Sys.setenv(CLIENT_ID = CID)
cat("bucket:", if (ES_DEV) "DESARROLLO" else "PRODUCCIÓN", "· cliente:", CID, "· modo:", MODO,
    "· hoy:", format(HOY), "· semilla:", SEMILLA, if (SECO) "· EN SECO: no escribe nada", "\n")

suppressPackageStartupMessages({ library(dplyr); library(tibble); library(aws.s3); library(shiny); library(lubridate) })
for (e in parse("R/global.R"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]])[1] %in% c("S3_KEYS", "S3_KEYS_CRITICAL"))
    eval(e, globalenv())
suppressMessages({
  for (f in c("R/monedas.R", "R/zona.R", "R/i18n.R", "R/tier_registry.R", "R/persistence.R",
              "R/bancos_persistence.R", "R/settings/settings_helpers.R", "R/app_audit.R", "R/auth.R",
              "R/usuarios_cuentas.R", "R/pasivos_schemas.R", "R/pasivos_persistence.R",
              "R/pasivos_capabilities.R", "R/pasivos_audit.R", "R/forecasting_resolve.R", "R/policy_engine.R",
              "R/pasivos_engine.R", "R/pasivos_wizard_validate.R", "R/pasivos_wizard_module.R"))
    source(f)
})
if (!identical(.s3_bucket(), B)) stop("el bucket que usa la app no es el del archivo de entorno")
EV <- function(accion, desc) evento_sistema("demo_colibri", accion, desc)

# A table the demo writes whole: refused when it already has rows.
.dc_tabla <- function(key, schema_fn, df, desc) {
  modificar_tabla_completa(key, CID, schema_fn, function(fresco) {
    if (is.data.frame(fresco) && nrow(fresco)) stop(sprintf("%s ya tiene %d filas: corre reiniciar antes", key, nrow(fresco)))
    tibble::as_tibble(df)
  }, evento = EV("generar", desc))
  cat(sprintf("  %-28s %6d filas\n", key, nrow(df)))
}

# ── grupo y empresas (identidad and empresas) ────────────────────────────────
# Adds only what is missing: re-running changes nothing.
dc_grupo_empresas <- function() {
  ahora <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  modificar_tabla_completa(S3_KEYS$grupos, CID, .schema_grupos, function(g) {
    if ("dc-grupo-colibri" %in% g$id) return(g)
    dplyr::bind_rows(g, tibble::tibble(id = "dc-grupo-colibri", name = "Grupo Colibrí", client_id = CID,
                                       created_at = ahora, updated_at = ahora))
  }, evento = EV("identidad", "Grupo del demo"))
  emp <- dc_empresas()
  modificar_tabla_completa(S3_KEYS$empresas, CID, .schema_empresas, function(e) {
    falta <- emp[!emp$id %in% e$id, , drop = FALSE]
    if (!nrow(falta)) return(e)
    dplyr::bind_rows(e, tibble::as_tibble(falta))
  }, evento = EV("identidad", "Empresas del demo"))
  cat("  grupo: 1 · empresas:", nrow(emp), "\n")
}

# The client must already be in the registry and active (approved from the
# app). Strict read: a failed read stops, it is never "not there".
dc_cliente_aprobado <- function() {
  reg <- leer_hd_admin("client_registry.rds", .schema_client_registry)
  fila <- reg[reg$client_id == CID, , drop = FALSE]
  if (nrow(fila) != 1L) stop(sprintf("%s no está en el registro: Luis aprueba primero la solicitud desde la app", CID))
  if (!identical(as.character(fila$status), "active")) stop(sprintf("%s está en el registro con estado '%s', no 'active'", CID, fila$status))
  cat("  registro: aprobado y activo\n")
  invisible(TRUE)
}

# ── en seco (DEMO_SECO=1): only strict reads, then what each mode would do ──
# Rows of what a key holds: a table, a snapshot (list with $data), or else its length.
.dc_cuenta_filas <- function(v) {
  if (is.data.frame(v)) return(nrow(v))
  if (is.list(v) && is.data.frame(v$data)) return(nrow(v$data))
  length(v)
}
.dc_filas <- function(key, schema_fn) {
  v <- leer_tabla_para_escribir(key, CID, schema_fn)
  if (is.data.frame(v)) nrow(v) else 0L
}
.dc_seco_linea <- function(que, escribiria, hay) {
  cat(sprintf("  %-28s escribiría %6d · hay %6d%s\n", que, escribiria, hay,
              if (hay > 0L && MODO != "refrescar") "  -> SE NEGARÍA (corre reiniciar antes)" else ""))
}
dc_seco <- function() {
  if (MODO %in% c("identidad", "empresas")) {
    reg <- leer_hd_admin("client_registry.rds", .schema_client_registry)
    fila <- reg[reg$client_id == CID, , drop = FALSE]
    estado <- if (nrow(fila)) as.character(fila$status[1]) else "no está"
    cat("  registro:", estado, "\n")
    if (MODO == "empresas" && !identical(estado, "active"))
      cat("  -> empresas SE NEGARÍA: el cliente no está aprobado y activo\n")
    if (MODO == "identidad" && nrow(fila))
      cat("  identidad: no tocaría el registro (ya está)\n")
    g <- leer_tabla_para_escribir(S3_KEYS$grupos, CID, .schema_grupos)
    e <- leer_tabla_para_escribir(S3_KEYS$empresas, CID, .schema_empresas)
    emp <- dc_empresas()
    cat(sprintf("  grupos.rds                   hay %d · agregaría %d\n", nrow(g), as.integer(!"dc-grupo-colibri" %in% g$id)))
    cat(sprintf("  empresas.rds                 hay %d · agregaría %d de %d\n", nrow(e), sum(!emp$id %in% e$id), nrow(emp)))
    if (MODO == "identidad") {
      u <- NULL
      invisible(utils::capture.output(u <- auth_load_usuarios(client_id = CID), type = "output"))
      nuevos <- setdiff(paste0("colibri_", niveles_invitables()), u$username)
      cat(sprintf("  usuarios.rds                 hay %d · agregaría %d\n", nrow(u), length(nuevos)))
    }
  }
  if (MODO %in% c("reiniciar", "refrescar")) {
    # One line per key that is there, with its rows: what the demo's users
    # did is lost with it (fila 425). Strict: a key not checked or not read stops.
    llaves <- dc_llaves_de(MODO)
    n <- 0L; total <- 0L
    for (k in llaves) {
      existe <- NA
      invisible(utils::capture.output(existe <- s3_objeto_existe(paste0(CID, "/", k), B)))
      if (is.na(existe)) stop("no se pudo comprobar una llave del demo; me detengo")
      if (!existe) next
      v <- NULL
      invisible(utils::capture.output(v <- .s3_leer_para_escribir(k, CID)))
      f <- .dc_cuenta_filas(v)
      n <- n + 1L; total <- total + f
      cat(sprintf("  borraría %-30s %6d filas\n", k, f))
    }
    cat("  reiniciar: borraría", n, "de", length(llaves), "llaves de la lista blanca,", total, "filas en total\n")
  }
  if (MODO %in% c("datos", "refrescar")) {
    x <- dc_cliente(HOY, SEMILLA)
    for (ledger in c("AR", "AP")) {
      actual <- tryCatch(load_sap_snapshot(ledger, client_id = CID)$data, error = function(e) NULL)
      .dc_seco_linea(paste0("sap_snapshot_", ledger), nrow(x$facturas[[ledger]]),
                     if (is.data.frame(actual)) nrow(actual) else 0L)
    }
    .dc_seco_linea(S3_KEYS$proveedores, nrow(x$proveedores), .dc_filas(S3_KEYS$proveedores, .schema_proveedores))
    .dc_seco_linea(S3_KEYS$ctas_bancos, nrow(x$bancos$ctas_bancos), .dc_filas(S3_KEYS$ctas_bancos, .schema_ctas_bancos))
    .dc_seco_linea(S3_KEYS$ctas_cuentas, nrow(x$bancos$ctas_cuentas), .dc_filas(S3_KEYS$ctas_cuentas, .schema_ctas_cuentas))
    .dc_seco_linea(S3_KEYS$bancos_cuentas, nrow(x$bancos$bancos_cuentas), .dc_filas(S3_KEYS$bancos_cuentas, .schema_bancos_cuentas))
    .dc_seco_linea(S3_KEYS$bancos_movimientos, nrow(x$bancos$movimientos),
                   .dc_filas(S3_KEYS$bancos_movimientos, .schema_bancos_movimientos))
    p <- dc_pasivos_y_provisiones(x)
    .dc_seco_linea(S3_KEYS$pasivos_liabilities, nrow(p$liabs),
                   .dc_filas(S3_KEYS$pasivos_liabilities, .schema_pasivos_liability))
    .dc_seco_linea(S3_KEYS$pasivos_provisions, nrow(p$provs),
                   .dc_filas(S3_KEYS$pasivos_provisions, .schema_pasivos_provision))
    if (MODO == "refrescar") cat("  (refrescar: los «hay» de arriba son de antes del reinicio)\n")
  }
  cat("  en seco: nada escrito, nada borrado\n")
}

# ── identidad ─────────────────────────────────────────────────────────────────
dc_identidad <- function() {
  ahora <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  nuevo_cliente <- FALSE
  modificar_client_registry(function(r) {
    if (CID %in% r$client_id) return(r)
    nuevo_cliente <<- TRUE
    rbind(r[, names(.schema_client_registry()), drop = FALSE] |> as.data.frame(),
          data.frame(client_id = CID, display_name = "Grupo Colibrí", max_users = 10L, current_users = 0L,
                     contact_email = NA_character_, status = "active", created_at = ahora,
                     created_by = "sistema:demo_colibri", stringsAsFactors = FALSE))
  })
  cat("  registro:", if (nuevo_cliente) "alta" else "ya estaba", "\n")
  r <- tryCatch(initialize_client_folder(CID, created_by = "sistema:demo_colibri"), error = function(e) e)
  cat("  carpeta:", if (inherits(r, "error")) paste("sin cambios (", class(r)[1], ")") else "sembrada", "\n")
  dc_grupo_empresas()
  # Accounts only through guardar_cuenta_nueva() -> auth_save_usuarios() (the
  # user-name index rule). initialize_client_folder() no longer seeds an empty
  # users file (TANDA110), so the first account goes in as "no file yet".
  clave <- Sys.getenv("DEMO_CLAVE")
  for (nivel in niveles_invitables()) {
    usuarios <- NULL   # aws.s3 PRINTS a 404 in full: never on screen
    invisible(utils::capture.output(usuarios <- auth_load_usuarios(client_id = CID), type = "output"))
    nombre <- paste0("colibri_", nivel)
    if (nombre %in% usuarios$username) { cat("  usuario", nombre, ": ya estaba\n"); next }
    codigo <- if (nrow(usuarios) && "account_code" %in% names(usuarios)) {
      n <- suppressWarnings(as.integer(sub("^U0*", "", usuarios$account_code[grepl("^U\\d+$", usuarios$account_code)])))
      sprintf("U%04d", max(c(0L, n), na.rm = TRUE) + 1L)
    } else "U0001"
    fila <- data.frame(id = uuid::UUIDgenerate(), account_code = codigo, username = nombre,
                       password_hash = hash_password(clave), display_name = paste("Demo", nivel_nombre(nivel)),
                       tier = nivel, client_id = CID, permisos = "{}", activo = TRUE,
                       created_at = as.character(Sys.time()), last_login = NA_character_, deleted = FALSE,
                       deleted_at = NA_character_, puesto = "Demo",
                       password_changed_at = ahora, stringsAsFactors = FALSE)
    invisible(utils::capture.output(
      guardar_cuenta_nueva(usuarios, fila, CID, evento = EV("identidad", paste("Usuario de demo", nombre))),
      type = "output"))
    cat("  usuario", nombre, ": creado\n")
  }
}

# ── datos ─────────────────────────────────────────────────────────────────────
# Liabilities: built by the wizard's own builder (written by the one path).
# Provisions: as the wizard's save of a new liability does it
# (.pasivos_wizard_save, R/pasivos_wizard_module.R): pasivos_generate_provisions()
# from today. Fixed rates and no policies, so nothing depends on the market or
# the policy catalog. Pure: the dry run counts with it too.
dc_pasivos_y_provisiones <- function(x) {
  liabs <- do.call(dplyr::bind_rows, lapply(x$pasivos, function(d) {
    l <- pasivos_wizard_draft_to_liability(d, mode = "create", user = "sistema:demo_colibri")
    l$id <- paste0("dc-pas-", tolower(gsub("[^A-Za-z]", "", d$nombre)))
    l
  }))
  provs <- do.call(dplyr::bind_rows, lapply(seq_len(nrow(liabs)), function(i)
    pasivos_generate_provisions(liability = liabs[i, , drop = FALSE], window_start = HOY, client_id = CID,
                                window_end = NULL, policies_for_liability = list())))
  list(liabs = liabs, provs = provs)
}

dc_datos <- function() {
  x <- dc_cliente(HOY, SEMILLA)
  for (ledger in c("AR", "AP")) {
    actual <- tryCatch(load_sap_snapshot(ledger, client_id = CID)$data, error = function(e) NULL)
    if (is.data.frame(actual) && nrow(actual)) stop(sprintf("el snapshot %s ya tiene filas: corre reiniciar antes", ledger))
    save_sap_snapshot(x$facturas[[ledger]], ledger, client_id = CID)
    cat(sprintf("  %-28s %6d filas\n", paste0("sap_snapshot_", ledger), nrow(x$facturas[[ledger]])))
  }
  .dc_tabla(S3_KEYS$proveedores,        .schema_proveedores,        x$proveedores,           "Proveedores del demo")
  .dc_tabla(S3_KEYS$ctas_bancos,        .schema_ctas_bancos,        x$bancos$ctas_bancos,    "Bancos del demo")
  .dc_tabla(S3_KEYS$ctas_cuentas,       .schema_ctas_cuentas,       x$bancos$ctas_cuentas,   "Cuentas pagadoras del demo")
  .dc_tabla(S3_KEYS$bancos_cuentas,     .schema_bancos_cuentas,     x$bancos$bancos_cuentas, "Cuentas bancarias del demo")
  .dc_tabla(S3_KEYS$bancos_movimientos, .schema_bancos_movimientos, x$bancos$movimientos,    "Movimientos bancarios del demo")
  p <- dc_pasivos_y_provisiones(x)
  liabs <- p$liabs
  modificar_pasivos_liabilities(CID, function(f) {
    if (nrow(f)) stop(sprintf("pasivos_liabilities ya tiene %d filas: corre reiniciar antes", nrow(f)))
    liabs
  })
  cat(sprintf("  %-28s %6d filas\n", "pasivos_liabilities", nrow(liabs)))
  existentes <- leer_tabla_para_escribir(S3_KEYS$pasivos_provisions, CID, .schema_pasivos_provision)
  if (is.data.frame(existentes) && nrow(existentes)) stop("pasivos_provisions ya tiene filas: corre reiniciar antes")
  provs <- p$provs
  save_pasivos_provisions(provs, client_id = CID, base = existentes)
  cat(sprintf("  %-28s %6d filas\n", "pasivos_provisions", nrow(provs)))
  # Their history line, as the wizard leaves it (Pasivos audit + Actividad).
  pasivos_log_audit_lote(lapply(seq_len(nrow(liabs)), function(i) list(
    action_type = "liability.created", user = "sistema:demo_colibri", empresa = liabs$empresa[i],
    target_kind = "liability", target_id = liabs$id[i], after = list(nombre = liabs$nombre[i]),
    notes = "Demo Colibrí")), client_id = CID)
}

# ── reiniciar ─────────────────────────────────────────────────────────────────
# The data keys `datos` writes, plus what the app derives from them while
# the demo is used (moves, agenda, confirmations, reviews...). Never users,
# companies, groups, the registry, Actividad or anything outside colibri/.
DC_LLAVES_DATOS <- c("sap_snapshot_AR.rds", "sap_snapshot_AP.rds", "sap_snapshot_AR_prev1.rds",
  "sap_snapshot_AR_prev2.rds", "sap_snapshot_AP_prev1.rds", "sap_snapshot_AP_prev2.rds",
  S3_KEYS$proveedores, S3_KEYS$proveedores_inactivos, S3_KEYS$ctas_bancos, S3_KEYS$ctas_cuentas,
  S3_KEYS$bancos_cuentas, S3_KEYS$bancos_movimientos, S3_KEYS$bancos_confirmados, S3_KEYS$bancos_papelera,
  S3_KEYS$pasivos_liabilities, S3_KEYS$pasivos_provisions, S3_KEYS$pasivos_modifiers,
  S3_KEYS$pasivos_card_expenses, S3_KEYS$pasivos_audit, S3_KEYS$pasivos_proveedores,
  S3_KEYS$moves, S3_KEYS$notes, S3_KEYS$tags, S3_KEYS$manual, S3_KEYS$pagar_hoy, S3_KEYS$pagar_hoy_sync,
  S3_KEYS$conciliacion, S3_KEYS$abonos, S3_KEYS$papelera, S3_KEYS$policy_moves, S3_KEYS$sap_overrides,
  S3_KEYS$pagos_generados, S3_KEYS$respuestas_banco, S3_KEYS$revisiones,
  "requisiciones.rds", "requisiciones_carpetas.rds", "requisiciones_comentarios.rds",
  "requisiciones_leidos.rds", "requisiciones_evidencia.rds")
# The demo's weekly-email history (scripts/avisos_job.R; fila 425,
# tareas/DEMO_colibri_refresco_paso0.md): after a refresh the % vencido jumps,
# and the next Monday email would compare against the old dates (a false
# umbral aviso or logro). Only refrescar deletes these, never reiniciar
# alone. Not here: avisos/avisos.rds (what people published) and
# avisos/correos_enviados.rds (never resend). Kept apart so F2 still guards
# DC_LLAVES_DATOS (no "/" there).
DC_LLAVES_AVISOS <- c("avisos/metricas.rds", "avisos/semana.rds", "avisos/semana_historial.rds",
                      "avisos/semana_partidas.rds")
# What a mode deletes.
dc_llaves_de <- function(modo) unique(if (modo == "refrescar") c(DC_LLAVES_DATOS, DC_LLAVES_AVISOS) else DC_LLAVES_DATOS)

dc_reiniciar <- function(llaves = DC_LLAVES_DATOS) {
  if (!CID %in% DC_DEMOS) stop("cliente fuera de la lista blanca")
  # Strict, and all before any delete: a key that cannot be checked is not
  # "not there" (it could be the users' moves with the old dates). One NA
  # stops the run with nothing deleted.
  objetos <- character()
  for (k in unique(llaves)) {
    obj <- paste0(CID, "/", k)
    if (!startsWith(obj, paste0(CID, "/")) || grepl("\\.\\.|^/", k)) stop("llave fuera del prefijo del demo")
    existe <- NA
    invisible(utils::capture.output(existe <- s3_objeto_existe(obj, B)))
    if (is.na(existe)) stop("no se pudo comprobar una llave del demo; me detengo sin borrar nada")
    if (existe) objetos <- c(objetos, obj)
  }
  borradas <- 0L
  for (obj in objetos) {
    ok <- FALSE
    invisible(utils::capture.output(ok <- isTRUE(tryCatch(suppressMessages(
      aws.s3::delete_object(object = obj, bucket = B)), error = function(e) FALSE))))
    if (!ok) stop("no se pudo borrar una llave del demo; me detengo")
    borradas <- borradas + 1L
  }
  tryCatch(log_action(user = "sistema:demo_colibri", module = "demo_colibri", action = "reiniciar",
                      description = sprintf("Demo reiniciado: %d tablas de datos borradas", borradas),
                      client_id = CID, viewer_home_client_id = CID),
           error = function(e) message("[demo] Actividad no registrada: ", conditionMessage(e)))
  cat("  tablas de datos borradas:", borradas, "\n")
}

if (SECO) {
  dc_seco()
} else {
  if (MODO == "identidad") dc_identidad()
  if (MODO == "empresas") { dc_cliente_aprobado(); dc_grupo_empresas() }
  if (MODO %in% c("reiniciar", "refrescar")) dc_reiniciar(dc_llaves_de(MODO))
  if (MODO %in% c("datos", "refrescar")) dc_datos()
  invisible(.audit_flush_ahora())   # log_action() only queues; a script exits before the later() flush
}
cat("fin\n")
