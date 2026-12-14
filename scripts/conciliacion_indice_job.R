# =============================================================================
# scripts/conciliacion_indice_job.R -- the daily check of the user-name index
# (T166b, tareas/T166b_paso0.md §3)
#
#   Rscript --vanilla scripts/conciliacion_indice_job.R      (from the repo root)
#
# Environment (the last step of .github/workflows/notificaciones.yml sets it,
# T176): S3_BUCKET, AWS_REGION and the role's credentials; CONC_FECHA, optional
# AAAA-MM-DD, the day to run as (tests, re-runs).
#
# On the shared deployment the sign-in is routed by hd-admin/username_index.rds
# (R/auth.R, auth_entrada()): a live account missing from the index gets
# "wrong user or password" and its owner thinks the password is wrong. Every
# path of the app keeps the index in the same call (auth_save_usuarios());
# this job is the net for what happens outside them. Once a day it reads the
# registry, the index and the usuarios.rds of hd-admin and of every active
# client, the way the sign-in takes them (hd-admin: every row; a client: no
# staff tiers; a deleted row is not live, a deactivated one still is), and
# counts:
#   fuera       live accounts with no active index row for their folder;
#   sin_cuenta  active index rows whose folder (read whole) has no account
#               keeping that name: live, or deleted by a limit change
#               (desactivada_por_limite, whose name stays reserved on
#               purpose). A row of a folder that is not active is not
#               counted: a suspended client's names stay taken on purpose.
# Anything found, or any folder that could not be read, leaves ONE aviso to
# hd-admin's staff (clave indice_incompleto|<fecha>, repetir = FALSE), with
# the names and folders. A read that failed is "incompleto", never "0
# missing". Writes only hd-admin/avisos/avisos.rds (the role allows only
# */avisos/*).
#
# THE LOG IS PUBLIC (a public repo's Actions log). It prints only
# "evento=<count>" lines from CONC_EVENTOS: never a client, a user name, an
# email or an error message. Everything else is silenced.
# tests/test_t166b_conciliacion.R fails if this file prints anything else.
# Exit status 1 when the check is incomplete or the aviso could not be written.
# =============================================================================

CONC_ARCHIVOS <- c("R/i18n.R", "R/tier_registry.R", "R/permisos.R", "R/persistence.R", "R/avisos.R")

# The only things the log may count.
CONC_EVENTOS <- c("clientes", "carpetas_leidas", "carpetas_fallidas", "cuentas_vivas", "indice_activas",
                  "fuera", "sin_cuenta", "incompleto", "aviso_escrito", "aviso_fallido")

.conc <- new.env(parent = emptyenv())
conc_reiniciar <- function() .conc$cuenta <- stats::setNames(integer(length(CONC_EVENTOS)), CONC_EVENTOS)
conc_contar <- function(evento, n = 1L) {
  if (!evento %in% CONC_EVENTOS) stop("evento de log desconocido", call. = FALSE)
  .conc$cuenta[[evento]] <- .conc$cuenta[[evento]] + as.integer(n)
  invisible(NULL)
}
conc_log <- function() sprintf("%s=%d", names(.conc$cuenta), as.integer(.conc$cuenta))

# Only pure files plus the S3 key lists (R/global.R is not sourced: it takes
# a lock, syncs users and starts the app's state).
conc_cargar <- function() {
  suppressPackageStartupMessages({
    for (p in c("dplyr", "tibble", "jsonlite", "aws.s3", "httr", "uuid")) library(p, character.only = TRUE)
  })
  assign("%||%", function(a, b) if (is.null(a)) b else a, envir = globalenv())
  for (e in parse("R/global.R", keep.source = FALSE))
    if (is.call(e) && identical(e[[1]], as.name("<-")) &&
        as.character(e[[2]])[1] %in% c("S3_KEYS", "S3_KEYS_CRITICAL"))
      eval(e, globalenv())
  for (f in CONC_ARCHIVOS) sys.source(f, envir = globalenv())
  invisible(TRUE)
}

.CONC_HD_ADMIN <- "hd-admin"
.conc_norm <- function(x) tolower(trimws(as.character(x)))

# The live accounts of one folder as the sign-in takes them. With
# conserva = TRUE, the accounts whose name stays reserved: the live ones plus
# those a limit change deleted (desactivada_por_limite, T166b), whose index
# row is kept on purpose.
conc_vivas <- function(cid, df, conserva = FALSE) {
  if (!is.data.frame(df) || !nrow(df) || !"username" %in% names(df)) return(character())
  marca   <- function(col) if (col %in% names(df)) df[[col]] %in% TRUE else rep(FALSE, nrow(df))
  borrado <- marca("deleted") & !(conserva & marca("desactivada_por_limite"))
  staff   <- if (cid != .CONC_HD_ADMIN && "tier" %in% names(df)) df$tier %in% niveles_staff() else rep(FALSE, nrow(df))
  u <- .conc_norm(df$username[!borrado & !staff])
  unique(u[!is.na(u) & nzchar(u)])
}

# The check itself. stop()s only when the registry or the index cannot be
# read (nothing to compare against). list(fuera, sin_cuenta: data.frames of
# usuario/carpeta; fallidas: folders not read; carpetas, vivas, activas: counts).
conc_revisar <- function() {
  reg <- .s3_leer_para_escribir("client_registry.rds", .CONC_HD_ADMIN)
  if (!is.data.frame(reg) || !nrow(reg)) stop("client registry unreadable or empty", call. = FALSE)
  idx <- leer_hd_admin("username_index.rds", .schema_username_index)
  clientes <- .conc_norm(reg$client_id[reg$status %in% "active"])
  clientes <- sort(unique(clientes[!is.na(clientes) & nzchar(clientes) & clientes != .CONC_HD_ADMIN]))
  carpetas <- c(.CONC_HD_ADMIN, clientes)

  vivas <- list(); reservadas <- list(); fallidas <- character()
  for (cid in carpetas) {
    df <- tryCatch(.s3_leer_para_escribir(S3_KEYS$usuarios, cid), error = function(e) e)
    if (inherits(df, "error")) { fallidas <- c(fallidas, cid); next }
    vivas[[cid]]      <- conc_vivas(cid, df)
    reservadas[[cid]] <- conc_vivas(cid, df, conserva = TRUE)
  }
  par <- function(u, c) data.frame(usuario = as.character(u), carpeta = as.character(c), stringsAsFactors = FALSE)
  juntar <- function(l) do.call(rbind, c(list(par(character(), character())),
                                         lapply(names(l), function(cid) par(l[[cid]], rep(cid, length(l[[cid]]))))))
  cuentas <- juntar(vivas); con_reserva <- juntar(reservadas)
  act <- idx$active %in% TRUE
  activas <- par(.conc_norm(idx$username[act]), .conc_norm(idx$home_folder[act]))
  llave <- function(d) paste(d$usuario, d$carpeta, sep = "\r")
  # fuera: a live account the sign-in cannot route. sin_cuenta: an active
  # row with no account keeping that name (live or deleted by a limit change).
  fuera      <- cuentas[!llave(cuentas) %in% llave(activas), , drop = FALSE]
  revisables <- activas$carpeta %in% names(vivas)   # folders active AND read whole
  sin_cuenta <- activas[revisables & !llave(activas) %in% llave(con_reserva), , drop = FALSE]
  list(fuera = fuera, sin_cuenta = sin_cuenta, fallidas = fallidas,
       carpetas = length(carpetas), vivas = nrow(cuentas), activas = nrow(activas))
}

# The aviso's lines: "usuario (carpeta)", at most 50, then how many more.
.conc_lista <- function(d) {
  if (!nrow(d)) return("-")
  x <- sprintf("%s (%s)", d$usuario, d$carpeta)
  if (length(x) > 50L) x <- c(x[1:50], sprintf("+%d", length(x) - 50L))
  paste(x, collapse = ", ")
}

conc_aviso <- function(r, fecha) list(
  tipo = "automatico", severidad = "atencion", niveles = niveles_staff(),
  titulo = tr("cuentas.aviso_indice.titulo", fecha = fecha),
  cuerpo = paste(c(
    tr("cuentas.aviso_indice.cuerpo", fuera = nrow(r$fuera), sin_cuenta = nrow(r$sin_cuenta)),
    if (nrow(r$fuera)) tr("cuentas.aviso_indice.fuera", lista = .conc_lista(r$fuera)),
    if (nrow(r$sin_cuenta)) tr("cuentas.aviso_indice.sin_cuenta", lista = .conc_lista(r$sin_cuenta)),
    if (length(r$fallidas)) tr("cuentas.aviso_indice.incompleto", n = length(r$fallidas),
                               carpetas = paste(r$fallidas, collapse = ", "))), collapse = " "),
  clave = paste0("indice_incompleto|", fecha), repetir = FALSE)

# Runs the check silently and returns the log lines. stop()s only when it
# cannot start (registry or index unreadable).
conc_correr <- function(hoy = NULL, ahora = Sys.time()) {
  fecha <- as.character(as.Date(hoy %||% (if (nzchar(Sys.getenv("CONC_FECHA"))) Sys.getenv("CONC_FECHA")
                                          else format(ahora, tz = "America/Mexico_City", "%Y-%m-%d"))))
  conc_reiniciar()
  callar <- function(expr) withCallingHandlers(expr,
    message = function(m) invokeRestart("muffleMessage"),
    warning = function(w) invokeRestart("muffleWarning"))
  utils::capture.output(callar({
    r <- conc_revisar()
    conc_contar("clientes", r$carpetas - 1L)
    conc_contar("carpetas_leidas", r$carpetas - length(r$fallidas))
    conc_contar("carpetas_fallidas", length(r$fallidas))
    conc_contar("cuentas_vivas", r$vivas)
    conc_contar("indice_activas", r$activas)
    conc_contar("fuera", nrow(r$fuera))
    conc_contar("sin_cuenta", nrow(r$sin_cuenta))
    if (length(r$fallidas)) conc_contar("incompleto")
    if (nrow(r$fuera) || nrow(r$sin_cuenta) || length(r$fallidas)) {
      ok <- tryCatch({ avisos_agregar(.CONC_HD_ADMIN, conc_aviso(r, fecha), por = "sistema"); TRUE },
                     error = function(e) FALSE)
      conc_contar(if (ok) "aviso_escrito" else "aviso_fallido")
    }
  }), type = "output")
  conc_log()
}

# Loading is inside the same guard: a failed library() or sys.source() would
# otherwise print its error (and a package's startup warnings) to the log.
if (sys.nframe() == 0L) {
  lineas <- tryCatch(suppressWarnings(suppressMessages({ conc_cargar(); conc_correr() })),
                     error = function(e) { cat("job_no_arranco=1\n"); quit(status = 1L) })
  cat(lineas, sep = "\n")
  if (.conc$cuenta[["incompleto"]] > 0L || .conc$cuenta[["aviso_fallido"]] > 0L) quit(status = 1L)
}
