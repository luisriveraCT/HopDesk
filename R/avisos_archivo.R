# =============================================================================
# R/avisos_archivo.R
# Frente D: the archive of avisos (T95d, 2026-11-30). The live file
# <cliente>/avisos/avisos.rds keeps AVISOS_VIVO_MESES (13) months: an aviso
# leaves it once its END has been over 13 months ago -- its `vence`, or, with
# none, `retirado_en` if it was withdrawn; a live publication with neither
# never leaves (it is still current). Discarding is per user (T95a) and
# decides nothing here. It goes to <cliente>/avisos/historial/<año>.rds, the
# year of its end in Mexico time, where "Todo el historial" (T95c) reads it
# when the reader goes back past the live window. The window, the keys and
# the readers live in R/avisos.R: the app loads that file, not this one.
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

# The end of each row: vence; with none, retirado_en of a withdrawn one; NA
# for a live row with neither (never archived).
.avisos_fin <- function(d) {
  fin <- as.POSIXct(d$vence, tz = "UTC")
  ret <- is.na(fin) & d$retirado %in% TRUE
  fin[ret] <- as.POSIXct(d$retirado_en[ret], tz = "UTC")
  fin
}

# list(archivados = <int>, motivo = NA | "sin_llave_nueva").
# simular = TRUE (the job's test mode, T122): how many would be archived,
# writing nothing.
avisos_archivar <- function(client_id, ahora = Sys.time(), simular = FALSE) {
  cid <- .avisos_cid(client_id)
  if (!identical(.s3_existe(.AVISOS_KEY, cid), TRUE))
    return(list(archivados = 0L, motivo = "sin_llave_nueva"))
  limite <- .avisos_limite(ahora, zona = UMBRAL_TZ)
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
