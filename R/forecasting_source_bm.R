# =============================================================================
# R/forecasting_source_bm.R -- the World Bank's commodity prices ("Pink
# Sheet"): monthly, in nominal U.S. dollars, from 1960. Licence: the World
# Bank's datasets are CC BY 4.0, commercial use allowed with attribution
# ("The World Bank: Commodity Price Data (The Pink Sheet)").
#
# There is no API for it: the World Bank publishes one Excel file a month,
# CMO-Historical-Data-Monthly.xlsx, at a URL that changes every year. The
# adapter reads the commodity-markets page, takes that file's link (only one
# served by thedocs.worldbank.org), downloads it once and keeps it for the
# rest of the run (FCS_BM_VIGENCIA): a run that loads several series asks
# the World Bank twice in all, not twice per series.
#
# A series is the exact column name of the "Monthly Prices" sheet (the
# catalog's codigo, R/catalogo_mercado.R): "Gold", "Copper", "Iron ore, cfr
# spot". Each month is dated its first day. ".." (no figure) is skipped.
# =============================================================================

FCS_BM_PAGINA   <- "https://www.worldbank.org/en/research/commodity-markets"
FCS_BM_ARCHIVO  <- "CMO-Historical-Data-Monthly.xlsx"
FCS_BM_HOJA     <- "Monthly Prices"
FCS_BM_VIGENCIA <- 3600   # seconds a downloaded file serves every series of a run
.fcs_bm_memoria <- new.env(parent = emptyenv())

# The monthly file's link in the page's HTML, or NULL. Only an https link to
# thedocs.worldbank.org: a page that changed never sends the request anywhere else.
.fcs_bm_enlace <- function(html) {
  patron <- sprintf("https://thedocs\\.worldbank\\.org/[A-Za-z0-9/._-]*/%s", gsub(".", "\\.", FCS_BM_ARCHIVO, fixed = TRUE))
  m <- regmatches(html, regexpr(patron, html))
  if (length(m) && nzchar(m)) m else NULL
}

# The "Monthly Prices" sheet of a downloaded file, long:
# data.frame(fecha, nombre, valor), or NULL when the sheet is not as
# expected. The months are the rows whose first cell is "<year>M<month>";
# the names are two rows above the first month, the units one row above
# (each in parentheses: "($/troy oz)").
.fcs_bm_leer <- function(ruta) {
  x <- tryCatch(suppressMessages(readxl::read_excel(ruta, sheet = FCS_BM_HOJA, col_names = FALSE,
                                                    col_types = "text", .name_repair = "minimal")),
                error = function(e) NULL)
  if (is.null(x) || nrow(x) < 3L || ncol(x) < 2L) return(NULL)
  primera <- as.character(x[[1]])
  meses <- which(grepl("^[0-9]{4}M[0-9]{2}$", primera))
  if (!length(meses) || meses[1] < 3L) return(NULL)
  nombres  <- trimws(as.character(unlist(x[meses[1] - 2L, -1])))
  unidades <- trimws(as.character(unlist(x[meses[1] - 1L, -1])))
  if (mean(grepl("^\\(", unidades[!is.na(unidades)])) < 0.9) return(NULL)
  fechas <- as.Date(sprintf("%s-%s-01", substr(primera[meses], 1, 4), substr(primera[meses], 6, 7)))
  cols <- which(!is.na(nombres) & nzchar(nombres))
  partes <- lapply(cols, function(j) {
    v <- suppressWarnings(as.numeric(as.character(x[[j + 1L]][meses])))
    data.frame(fecha = fechas, nombre = nombres[j], valor = v, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, partes)
  out[!is.na(out$fecha) & is.finite(out$valor), , drop = FALSE]
}

# Downloads the page and the file: list(status, ruta, error_msg). Its own
# function so the tests replace it.
.fcs_bm_bajar <- function() {
  pag <- tryCatch(httr::GET(FCS_BM_PAGINA, httr::timeout(20)), error = function(e) NULL)
  if (is.null(pag)) return(list(status = "timeout", ruta = NULL, error_msg = "no response from the World Bank"))
  if (httr::status_code(pag) != 200L)
    return(list(status = "http_error", ruta = NULL, error_msg = sprintf("HTTP %d", httr::status_code(pag))))
  enlace <- .fcs_bm_enlace(httr::content(pag, as = "text", encoding = "UTF-8"))
  if (is.null(enlace)) return(list(status = "parse_error", ruta = NULL, error_msg = "no link to the monthly file"))
  ruta <- tempfile(fileext = ".xlsx")
  arch <- tryCatch(httr::GET(enlace, httr::timeout(60), httr::write_disk(ruta, overwrite = TRUE)), error = function(e) NULL)
  if (is.null(arch)) return(list(status = "timeout", ruta = NULL, error_msg = "no response from the World Bank"))
  if (httr::status_code(arch) != 200L)
    return(list(status = "http_error", ruta = NULL, error_msg = sprintf("HTTP %d", httr::status_code(arch))))
  list(status = "ok", ruta = ruta, error_msg = NULL)
}

# The whole sheet, from this run's copy while it is fresh:
# list(status, tabla, error_msg). A failure is never kept.
.fcs_bm_tabla <- function(ahora = Sys.time()) {
  m <- .fcs_bm_memoria$tabla
  if (!is.null(m) && as.numeric(difftime(ahora, .fcs_bm_memoria$en, units = "secs")) < FCS_BM_VIGENCIA)
    return(list(status = "ok", tabla = m, error_msg = NULL))
  b <- .fcs_bm_bajar()
  if (!identical(b$status, "ok")) return(list(status = b$status, tabla = NULL, error_msg = b$error_msg))
  on.exit(unlink(b$ruta), add = TRUE)
  t <- .fcs_bm_leer(b$ruta)
  if (is.null(t) || !nrow(t)) return(list(status = "parse_error", tabla = NULL, error_msg = "unexpected sheet"))
  .fcs_bm_memoria$tabla <- t; .fcs_bm_memoria$en <- ahora
  list(status = "ok", tabla = t, error_msg = NULL)
}

fcs_fetch_bm <- function(metric, date_from, date_to) {
  p <- metric$fetch_params[[1]] %||% list()
  serie <- as.character(p$serie %||% "")[1]
  if (is.na(serie) || !nzchar(serie))
    return(list(status = "parse_error", rows = NULL, error_msg = "missing serie in fetch_params"))
  t <- .fcs_bm_tabla()
  if (!identical(t$status, "ok")) return(list(status = t$status, rows = NULL, error_msg = t$error_msg))
  d <- t$tabla[t$tabla$nombre == serie, , drop = FALSE]
  if (!nrow(d)) return(list(status = "parse_error", rows = NULL, error_msg = "series not in the monthly file"))
  d <- d[d$fecha >= as.Date(date_from) & d$fecha <= as.Date(date_to), , drop = FALSE]
  if (!nrow(d)) return(list(status = "no_data", rows = NULL, error_msg = NULL))
  rows <- tibble::tibble(
    metric_id        = as.character(metric$metric_id %||% NA_character_),
    fecha            = d$fecha,
    value            = d$valor,
    source_id        = "bm",
    observation_type = "official",
    fetched_at       = Sys.time(),
    fetched_by       = "system",
    notes            = NA_character_)
  list(status = "ok", rows = rows[order(rows$fecha), , drop = FALSE], error_msg = NULL)
}
