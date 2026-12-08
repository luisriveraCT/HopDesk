# =============================================================================
# R/escalera_vencimientos.R -- T154: the maturity ladder by counterparty.
#
# One row per customer (CxC) or supplier (CxP) of each currency, its open,
# unconfirmed balance spread over:
#   - overdue, by days since the due date: 1-30, 31-60, 61-90, +90 (every day
#     falls in exactly one: 0 is not overdue);
#   - coming due: this week (today to Sunday; today = day 0 lives here) and
#     the next three Monday-Sunday weeks; then the rest of the month the 4th
#     week ends in, if any, and the following months up to three columns of
#     months; then "Después", so a row always adds up to the open balance;
#   - "Sin fecha", only when some invoice has none.
# The date is the invoice's FechaEff, the one the Calendar and Vencidos use
# (what was moved in HopDesk wins over the ERP's), never worked out again.
# Currencies are never added: each one is its own block (the table's
# sections), the base first. A "Neto (CxC - CxP)" summary row per currency
# when the user sees both ledgers.
#
# Pure functions only; the screen is in R/vencidos_module.R ("Escalera").
# =============================================================================

# Overdue buckets: days since FechaEff, both ends included.
ESCALERA_VENCIDO <- data.frame(clave = c("v1", "v2", "v3", "v4"),
                               min = c(1, 31, 61, 91), max = c(30, 60, 90, Inf),
                               stringsAsFactors = FALSE)
ESCALERA_SEMANAS <- 4L
ESCALERA_MESES   <- 3L

# "7–13 dic", "28 dic–3 ene": a date range as the column title.
.escalera_mes <- function(d) tr(paste0("comun.mes.", as.integer(format(d, "%m"))))
.escalera_rango <- function(desde, hasta) {
  d1 <- as.integer(format(desde, "%d")); d2 <- as.integer(format(hasta, "%d"))
  izq <- if (format(desde, "%Y-%m") == format(hasta, "%Y-%m")) as.character(d1)
         else paste(d1, .escalera_mes(desde))
  tr("tablas.escalera.col.semana", desde = izq, hasta = paste(d2, .escalera_mes(hasta)))
}

# The columns for `hoy`: data.frame(clave, tipo, desde, hasta, titulo). tipo:
# vencido | semana | mes | despues | sin_fecha. desde/hasta are dates, both
# included; NA = open on that side (v4 has no start, despues no end;
# sin_fecha has neither and takes only invoices without a date).
escalera_columnas <- function(hoy) {
  hoy <- as.Date(hoy)
  if (length(hoy) != 1L || is.na(hoy)) stop("escalera_columnas: `hoy` must be one date", call. = FALSE)
  na_d <- as.Date(NA)
  ven <- data.frame(clave = ESCALERA_VENCIDO$clave, tipo = "vencido",
                    desde = hoy - ESCALERA_VENCIDO$max, hasta = hoy - ESCALERA_VENCIDO$min,
                    titulo = vapply(ESCALERA_VENCIDO$clave, function(k) tr(paste0("tablas.escalera.col.", k)),
                                    character(1), USE.NAMES = FALSE), stringsAsFactors = FALSE)
  ven$desde[is.infinite(ESCALERA_VENCIDO$max)] <- na_d
  # Weeks: Monday to Sunday; the first one starts today.
  domingo <- hoy + (7L - as.integer(format(hoy, "%u")))
  s_fin <- domingo + 7L * (seq_len(ESCALERA_SEMANAS) - 1L)
  s_ini <- c(hoy, s_fin[-ESCALERA_SEMANAS] + 1L)
  sem <- data.frame(clave = paste0("s", seq_len(ESCALERA_SEMANAS) - 1L), tipo = "semana",
                    desde = s_ini, hasta = s_fin,
                    titulo = vapply(seq_len(ESCALERA_SEMANAS), function(i) .escalera_rango(s_ini[i], s_fin[i]), ""),
                    stringsAsFactors = FALSE)
  # Months: the rest of the month the last week ends in (if any is left),
  # then whole months, ESCALERA_MESES columns in all.
  ult <- s_fin[ESCALERA_SEMANAS]
  primero <- function(d, k = 0L) seq(as.Date(format(d, "%Y-%m-01")), by = "1 month", length.out = k + 1L)[k + 1L]
  sig <- primero(ult, 1L)
  resto <- ult < sig - 1L
  m_ini <- if (resto) c(ult + 1L, vapply(seq_len(ESCALERA_MESES - 1L) - 1L, function(k) as.numeric(primero(sig, k)), 0))
           else vapply(seq_len(ESCALERA_MESES) - 1L, function(k) as.numeric(primero(sig, k)), 0)
  m_ini <- as.Date(m_ini, origin = "1970-01-01")
  m_fin <- as.Date(vapply(m_ini, function(d) as.numeric(primero(as.Date(d, origin = "1970-01-01"), 1L) - 1L), 0),
                   origin = "1970-01-01")
  m_tit <- vapply(seq_along(m_ini), function(i)
    if (resto && i == 1L) tr("tablas.escalera.col.mes_resto", mes = .escalera_mes(m_ini[i])) else .escalera_mes(m_ini[i]), "")
  mes <- data.frame(clave = paste0("m", seq_along(m_ini)), tipo = "mes", desde = m_ini, hasta = m_fin,
                    titulo = m_tit, stringsAsFactors = FALSE)
  fin <- data.frame(clave = c("despues", "sin_fecha"), tipo = c("despues", "sin_fecha"),
                    desde = c(m_fin[length(m_fin)] + 1L, na_d), hasta = c(na_d, na_d),
                    titulo = c(tr("tablas.escalera.col.despues"), tr("tablas.escalera.col.sin_fecha")),
                    stringsAsFactors = FALSE)
  # Overdue from oldest (+90) to newest, as people read a ledger's aging.
  rbind(ven[rev(seq_len(nrow(ven))), , drop = FALSE], sem, mes, fin)
}

# The column each date falls in (a clave of `columnas`); NA date = sin_fecha.
escalera_columna_de <- function(fecha, columnas) {
  fecha <- as.Date(fecha)
  out <- rep("sin_fecha", length(fecha))
  con <- columnas[columnas$tipo != "sin_fecha", , drop = FALSE]
  for (i in which(!is.na(fecha))) {
    k <- which((is.na(con$desde) | fecha[i] >= con$desde) & (is.na(con$hasta) | fecha[i] <= con$hasta))
    # The columns cover every day exactly once; more or none is a bug here.
    if (length(k) != 1L) stop(sprintf("escalera: %s falls in %d columns", format(fecha[i]), length(k)), call. = FALSE)
    out[i] <- con$clave[k]
  }
  out
}

# The invoices of one IC block. `df` has .fid (an invoice id) and Ledger;
# `terceros` the .fid of the third-party ones (apply_ic_filter(mode =
# "exclude"), ledger by ledger). Grupo is what is NOT third-party: asking
# apply_ic_filter for IC only gives everything back when the client has no
# IC registry (T154 paso 0), and the group would count every invoice twice.
escalera_bloque <- function(df, terceros, bloque = c("terceros", "grupo", "total")) {
  bloque <- match.arg(bloque)
  if (!is.data.frame(df) || !nrow(df)) return(df)
  switch(bloque,
    terceros = df[df$.fid %in% terceros, , drop = FALSE],
    grupo    = df[!df$.fid %in% terceros, , drop = FALSE],
    total    = df)
}

# The block follows the global IC filter (one control, Coordinador T154):
# Sin IC -> Terceros, Con IC -> Total, Solo IC -> Grupo. Anything else (no
# filter yet) is Terceros, the filter's own default.
escalera_bloque_de_ic <- function(modo) {
  if (is.null(modo) || !length(modo) || is.na(modo[1])) return("terceros")
  switch(as.character(modo[1]), include = "total", only = "grupo", "terceros")
}

# The table: list(datos, columnas). `df`: open, unconfirmed invoices with
# Ledger (AR/AP), Parte, Moneda, Importe and FechaEff. `libros`: the ledgers
# the user sees; the Neto row only with both. Ids:
#   "<moneda>|<ledger>|<parte>" a counterparty, its cells "<id>||<clave>"
#   (empty when the cell is 0: nothing to open), "neto|<moneda>" the summary.
escalera_tabla <- function(df, hoy, libros = c("AR", "AP")) {
  cols <- escalera_columnas(hoy)
  claves <- cols$clave
  vacia <- function(cl) {
    d <- data.frame(id = character(), Contraparte = character(), Moneda = character(), Tipo = character(),
                    stringsAsFactors = FALSE)
    for (k in cl) { d[[k]] <- numeric(); d[[paste0(k, ".id")]] <- character() }
    d$Total <- numeric(); d$.resumen <- character()
    d
  }
  libros <- intersect(c("AR", "AP"), libros)
  if (is.data.frame(df) && nrow(df)) df <- df[df$Ledger %in% libros, , drop = FALSE]
  if (!is.data.frame(df) || !nrow(df) || !length(libros))
    return(list(datos = vacia(setdiff(claves, "sin_fecha")), columnas = cols[cols$clave != "sin_fecha", , drop = FALSE]))
  df$.col <- escalera_columna_de(df$FechaEff, cols)
  if (!any(df$.col == "sin_fecha")) { cols <- cols[cols$clave != "sin_fecha", , drop = FALSE]; claves <- cols$clave }
  imp <- suppressWarnings(as.numeric(df$Importe)); imp[is.na(imp)] <- 0
  parte <- as.character(df$Parte); parte[is.na(parte) | !nzchar(trimws(parte))] <- tr("tablas.escalera.sin_contraparte")
  moneda <- toupper(trimws(as.character(df$Moneda)))
  llave <- paste(moneda, df$Ledger, parte, sep = "|")
  filas <- list()
  for (mo in sort(unique(moneda))) {
    for (l in libros) {
      k <- moneda == mo & df$Ledger == l
      if (!any(k)) next
      ids <- unique(llave[k])
      m <- vapply(claves, function(c) vapply(ids, function(i) sum(imp[k & llave == i & df$.col == c]), 0), numeric(length(ids)))
      if (!is.matrix(m)) m <- matrix(m, nrow = length(ids), dimnames = list(NULL, claves))
      d <- data.frame(id = ids, Contraparte = sub("^[^|]*\\|[^|]*\\|", "", ids), Moneda = mo,
                      Tipo = tr(paste0("tablas.escalera.libro.", tolower(l))), stringsAsFactors = FALSE)
      for (j in seq_along(claves)) {
        d[[claves[j]]] <- unname(m[, j])
        d[[paste0(claves[j], ".id")]] <- ifelse(m[, j] != 0, paste(ids, claves[j], sep = "||"), "")
      }
      d$Total <- rowSums(m); d$.resumen <- ""
      filas[[length(filas) + 1L]] <- d[order(-d$Total, d$Contraparte), , drop = FALSE]
    }
    if (all(c("AR", "AP") %in% libros)) {
      s <- function(l) vapply(claves, function(c) sum(imp[moneda == mo & df$Ledger == l & df$.col == c]), 0)
      ar <- s("AR"); ap <- s("AP")
      v <- ar - ap
      # A column where neither ledger has an amount stays blank, like the
      # rows above it (a summary row's 0 reads "0"; NA reads nothing).
      v[ar == 0 & ap == 0] <- NA_real_
      d <- data.frame(id = paste0("neto|", mo), Contraparte = tr("tablas.escalera.neto"), Moneda = mo, Tipo = "",
                      stringsAsFactors = FALSE)
      for (j in seq_along(claves)) { d[[claves[j]]] <- unname(v[j]); d[[paste0(claves[j], ".id")]] <- "" }
      d$Total <- if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE); d$.resumen <- "neto"
      filas[[length(filas) + 1L]] <- d
    }
  }
  list(datos = do.call(rbind, filas), columnas = cols)
}

# The invoices behind a cell id "<moneda>|<ledger>|<parte>||<clave>", from
# the same rows escalera_tabla() counted (`df` with .col and .llave, as
# escalera_marcar() leaves it).
escalera_marcar <- function(df, hoy) {
  if (!is.data.frame(df) || !nrow(df)) return(df)
  df$.col <- escalera_columna_de(df$FechaEff, escalera_columnas(hoy))
  parte <- as.character(df$Parte); parte[is.na(parte) | !nzchar(trimws(parte))] <- tr("tablas.escalera.sin_contraparte")
  df$.llave <- paste(toupper(trimws(as.character(df$Moneda))), df$Ledger, parte, sep = "|")
  df
}
escalera_facturas_celda <- function(df, celda) {
  p <- strsplit(as.character(celda %||% ""), "||", fixed = TRUE)[[1]]
  if (length(p) != 2L || !is.data.frame(df) || !nrow(df)) return(df[0, , drop = FALSE])
  df[df$.llave == p[1] & df$.col == p[2], , drop = FALSE]
}

# The footer's cut-off line: "datos de SAP al <fecha> (CxC) · <fecha> (CxP)",
# from shared$sap_snapshot_info() (list(AR = list(ts), AP = ...)), only the
# ledgers shown; NULL when none is loaded yet.
escalera_corte <- function(info, libros, zona = "America/Mexico_City") {
  partes <- unlist(lapply(intersect(c("AR", "AP"), libros), function(l) {
    ts <- info[[l]]$ts
    if (is.null(ts) || !length(ts) || is.na(ts[1])) return(NULL)
    tr("tablas.escalera.pie.corte_libro", fecha = format(as.POSIXct(ts[1]), "%d/%m/%Y %H:%M", tz = zona),
       zona = zona, libro = tr(paste0("tablas.escalera.libro.", tolower(l))))
  }))
  if (!length(partes)) return(NULL)
  tr("tablas.escalera.pie.corte", cortes = paste(partes, collapse = " · "))
}
