# =============================================================================
# tests/helpers/montos_esperados.R
# T170 (2026-12-12): the amounts and texts a browser test expects, built the
# way the app builds them, never typed by hand.
#
# Six chromote tests (hd_edicion_celda, hd_flujo_piezas, hd_opcion_ayuda,
# dia_hd, interco_hd, sincro_hd) expected "$450.00" since before T55
# (f7bba3ad, 2026-11-18), which took the "$" out of every amount: the engine
# writes amounts as monto_moneda() does (R/monedas.R), and hdtable.js's
# dinero() copies it. The battery runs no Chrome, so they stayed red for
# weeks until the chromote sweep (T169) caught them.
#
# Source it from the repo root, as the tests do (cwd = the checkout):
#   source("tests/helpers/montos_esperados.R")
# =============================================================================

.montos_esperados <- new.env()
sys.source("R/monedas.R", envir = .montos_esperados)

# The figure alone, as a cell or a column already naming its currency shows it:
# monto_celda(450) is "450.00".
monto_celda <- function(x, moneda = "MXN") {
  .montos_esperados$monto_moneda(x, moneda, codigo = FALSE)
}

# The figure with its code, as a total or a notice shows it:
# monto_con_codigo(0) is "0.00 MXN".
monto_con_codigo <- function(x, moneda = "MXN") {
  .montos_esperados$monto_moneda(x, moneda)
}

# Whether `texto` shows the figure `cifra` starting there, not as the tail of
# a bigger one: "450.00" is in "Total 450.00 MXN", not in "1,450.00". The old
# "$450.00" anchored it the same way. Nor right after a "$": T55 took the sign
# away, and a "$" back in front ("$450.00") must fail, not pass (the M_T55R
# mutant of the T170 confirmation survived in sincro and interco before).
tiene_cifra <- function(texto, cifra) {
  if (is.null(texto) || !length(texto)) return(FALSE)
  patron <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", cifra)
  isTRUE(grepl(paste0("(?<![0-9.,$])", patron), paste(texto, collapse = " "), perl = TRUE))
}

# JS that reads a row's cells joined by " | " (`fila_js` is the row, e.g.
# "HDT.fila('t', 'a1')"); "" when the row is not there. A row's textContent
# glues its cells ("P-1" then "0.00" reads "P-10.00"), so a figure could not
# be told apart from the cell before it.
js_celdas <- function(fila_js) {
  sprintf("(function(){ var tr = %s; return tr ? Array.prototype.map.call(tr.children, function (td) { return td.textContent; }).join(' | ') : ''; })()", fila_js)
}

# A Spanish dictionary text with its {marks} filled in:
# texto_es("tablas.edicion.mayor", max = monto_con_codigo(1000)).
texto_es <- function(clave, ...) {
  if (is.null(.montos_esperados$es)) {
    .montos_esperados$es <- jsonlite::fromJSON("www/i18n/es.json")
  }
  s <- .montos_esperados$es[[clave]]
  if (is.null(s)) stop("texto_es: the dictionary has no key ", clave)
  marcas <- list(...)
  for (m in names(marcas)) s <- gsub(paste0("{", m, "}"), marcas[[m]], s, fixed = TRUE)
  s
}

# The engine's compact amount, by R's twin of hdtable.js's compacto()
# (.hd_dinero_compacto() in R/hd_columnas.R, with the Spanish dictionary):
# monto_compacto(5.3e6) is "5.3M", monto_compacto(2500) is "3K". A column's
# cero = "vacio" (an empty cell for 0) is the column's rule, not this one's.
monto_compacto <- function(x) {
  if (!exists(".hd_dinero_compacto", envir = .montos_esperados, inherits = FALSE)) {
    assign("tr", function(clave, ...) texto_es(clave), envir = .montos_esperados)
    sys.source("R/hd_columnas.R", envir = .montos_esperados)
  }
  .montos_esperados$.hd_dinero_compacto(x)
}
