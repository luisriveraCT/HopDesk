# =============================================================================
# R/avisos_archivo.R
# Frente D: the archive of avisos (T95d, 2026-11-30). The live file
# <cliente>/avisos/avisos.rds keeps AVISOS_VIVO_MESES (13) months: an aviso
# leaves it once its END has been over 13 months ago -- its `vence`, or, with
# none, `retirado_en` if it was withdrawn; a live publication with neither
# never leaves (it is still current). Discarding is per user (T95a) and
# decides nothing here. It goes to <cliente>/avisos/historial/<año>.rds, the
# year of its end in Mexico time, where "Todo el historial" (T95c) reads it
# when the reader goes back past the live window (avisos_historial_anios()).
# Before T95d the rule was 30 days to avisos/archivo/AAAA-MM.rds, which the
# history never read; none of those files existed in prod (T122's check).
#
# Order, so nothing is lost and nothing is duplicated:
#   1. add them to the year's file (strict read, only ids not there yet);
#   2. read the year's file back (strict): only ids found there count;
#   3. remove exactly those from avisos.rds, on S3's current copy, and only
#      if they still pass the rule by then (one renewed meanwhile stays).
# A failure at 1 or 2 stops before 3: avisos.rds keeps everything.
# Step 3 shrinks avisos.rds on purpose, so it passes permitir_reduccion.
#
# Only once the new key exists (R/avisos.R, D llave): the old key is never
# written. Never prints (the job's log is public).
# =============================================================================

AVISOS_VIVO_MESES <- 13L

.avisos_historial_key <- function(anio) paste0("avisos/historial/", anio, ".rds")

# The end of each row: vence; with none, retirado_en of a withdrawn one; NA
# for a live row with neither (never archived).
.avisos_fin <- function(d) {
  fin <- as.POSIXct(d$vence, tz = "UTC")
  ret <- is.na(fin) & d$retirado %in% TRUE
  fin[ret] <- as.POSIXct(d$retirado_en[ret], tz = "UTC")
  fin
}

# The start of the live window: the same day AVISOS_VIVO_MESES months
# before `ahora` in Mexico time (the month's last day when that day does not
# exist: 31 Mar -> 28/29 Feb), at 00:00 there.
.avisos_limite <- function(ahora, meses = AVISOS_VIVO_MESES) {
  hoy <- as.Date(format(as.POSIXct(ahora, tz = "UTC"), "%Y-%m-%d", tz = UMBRAL_TZ))
  y <- as.integer(format(hoy, "%Y")); m <- as.integer(format(hoy, "%m")) - meses
  y <- y + (m - 1L) %/% 12L; m <- (m - 1L) %% 12L + 1L
  primero <- as.Date(sprintf("%04d-%02d-01", y, m))
  ultimo  <- seq(primero, by = "1 month", length.out = 2L)[2L] - 1L
  dia <- min(as.integer(format(hoy, "%d")), as.integer(format(ultimo, "%d")))
  as.POSIXct(format(primero + (dia - 1L)), tz = UMBRAL_TZ)
}

# list(archivados = <int>, motivo = NA | "sin_llave_nueva").
# simular = TRUE (the job's test mode, T122): how many would be archived,
# writing nothing.
avisos_archivar <- function(client_id, ahora = Sys.time(), simular = FALSE) {
  cid <- .avisos_cid(client_id)
  if (!identical(.s3_existe(.AVISOS_KEY, cid), TRUE))
    return(list(archivados = 0L, motivo = "sin_llave_nueva"))
  limite <- .avisos_limite(ahora)
  sale   <- function(d) { fin <- .avisos_fin(d); !is.na(fin) & fin < limite }
  df <- .normalizar(.s3_leer_para_escribir(.AVISOS_KEY, cid), .schema_avisos)
  viejos <- df[sale(df), , drop = FALSE]
  if (!nrow(viejos)) return(list(archivados = 0L, motivo = NA_character_))
  if (isTRUE(simular)) return(list(archivados = nrow(viejos), motivo = NA_character_))
  anio <- format(.avisos_fin(viejos), "%Y", tz = UMBRAL_TZ)
  hechos <- character()
  for (a in sort(unique(anio))) {
    filas <- viejos[anio == a, , drop = FALSE]
    key <- .avisos_historial_key(a)
    modificar_tabla(key, cid, .schema_avisos, function(x) dplyr::bind_rows(x, filas[!filas$id %in% x$id, , drop = FALSE]))
    leido <- .normalizar(.s3_leer_para_escribir(key, cid), .schema_avisos)
    hechos <- c(hechos, intersect(filas$id, leido$id))
  }
  if (!length(hechos)) return(list(archivados = 0L, motivo = NA_character_))
  quitados <- 0L
  modificar_tabla(.AVISOS_KEY, cid, .schema_avisos, function(d) {
    fuera <- d$id %in% hechos & sale(d)
    quitados <<- sum(fuera)
    d[!fuera, , drop = FALSE]
  }, permitir_reduccion = TRUE)
  list(archivados = as.integer(quitados), motivo = NA_character_)
}

# The years archived for a client (from the keys under avisos/historial/),
# newest first. A failed listing stop()s: never "no years".
avisos_historial_anios_lista <- function(client_id) {
  cid <- .avisos_cid(client_id)
  pref <- .s3_key("avisos/historial/", cid)
  b <- aws.s3::get_bucket(bucket = .s3_bucket(), prefix = pref, max = Inf)
  k <- vapply(b, function(o) o$Key, character(1), USE.NAMES = FALSE)
  anios <- sub("^.*/([0-9]{4})[.]rds$", "\\1", k[grepl("/[0-9]{4}[.]rds$", k)])
  sort(unique(anios), decreasing = TRUE)
}

# The archived rows of the given years (all archived years when NULL), read
# strictly: a year that cannot be read stop()s -- the history shows its
# "could not load" notice, never fewer rows than there are.
avisos_historial_anios <- function(client_id, anios = NULL) {
  cid <- .avisos_cid(client_id)
  if (is.null(anios)) anios <- avisos_historial_anios_lista(cid)
  partes <- lapply(anios, function(a) .normalizar(.s3_leer_para_escribir(.avisos_historial_key(a), cid), .schema_avisos))
  .normalizar(dplyr::bind_rows(.schema_avisos(), partes), .schema_avisos)
}
