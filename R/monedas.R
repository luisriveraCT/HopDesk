# =============================================================================
# R/monedas.R
# The one place that knows currencies (Luis, 2026-11-16: "cero hardcoding";
# monedas fase 1, requisiciones/flujo_monedas_paso1.md).
#
#   - The catalog is ISO 4217 (list 1, legal tender only), versioned in
#     data/monedas_iso4217.csv. Nothing else in the app should spell a
#     currency code: tests/test_monedas_guardian.R counts what is left and
#     never lets the count grow (it fails at zero's ratchet, phase 3).
#   - The client's base (presentation) currency lives in its group config
#     (Ajustes generales, can_manage_group_branding). Until someone sets
#     it, MONEDA_BASE_OMISION (Luis), and Ajustes says so.
#   - The other currencies come from the data, base first.
#
# Pure functions: the setting is saved with the rest of the group config
# (R/empresas_module.R, "Guardar configuración").
# =============================================================================

MONEDAS_VERSION <- "2026-11-16b"
.MONEDAS_ARCHIVO <- "data/monedas_iso4217.csv"

.monedas_leer <- function(ruta = .MONEDAS_ARCHIVO) {
  df <- utils::read.csv(ruta, comment.char = "#", colClasses = "character",
                        encoding = "UTF-8", fileEncoding = "UTF-8", stringsAsFactors = FALSE)
  df$decimales <- as.integer(df$decimales)
  df
}
.MONEDAS <- .monedas_leer()

# Every ISO code in the catalog, alphabetical.
monedas_catalogo <- function() .MONEDAS$codigo

# TRUE for each element that is a catalog code (exactly, upper case).
moneda_valida <- function(x) {
  x <- as.character(x)
  !is.na(x) & x %in% .MONEDAS$codigo
}

# Minor units of each code (NA for one outside the catalog).
moneda_decimales <- function(x) .MONEDAS$decimales[match(as.character(x), .MONEDAS$codigo)]

# The currency's name in `idioma` ("es" | "en"); the code itself when it is
# not in the catalog, so a strange value is shown, never hidden.
moneda_nombre <- function(x, idioma = "es") {
  col <- if (identical(idioma, "en")) "nombre_en" else "nombre_es"
  n <- .MONEDAS[[col]][match(as.character(x), .MONEDAS$codigo)]
  ifelse(is.na(n), as.character(x), n)
}

# Choices for a selector: "MXN — Peso mexicano" = "MXN". `primero` go on
# top in that order (the base, then the data's), the rest alphabetical.
# `etiqueta`: "nombre" (the default, the code and the currency's name) or
# "codigo" (only the code, "USD" = "USD") for a narrow selector -- the same
# values in the same order either way (T48, integrador's OK).
monedas_opciones <- function(primero = character(), idioma = "es", etiqueta = c("nombre", "codigo")) {
  etiqueta <- match.arg(etiqueta)
  primero <- unique(primero[moneda_valida(primero)])
  cods <- c(primero, setdiff(.MONEDAS$codigo, primero))
  stats::setNames(cods, if (etiqueta == "codigo") cods else paste0(cods, " — ", moneda_nombre(cods, idioma)))
}

# ── Monedas en los datos ─────────────────────────────────────────────────────
# Currencies that appear in `monedas` (one per document row), ordered by how
# many documents use each, ties alphabetical. Upper-cased and trimmed; empty
# and NA dropped. Codes outside the catalog are kept (data is data), last.
.monedas_por_documentos <- function(monedas) {
  m <- toupper(trimws(as.character(monedas)))
  m <- m[!is.na(m) & nzchar(m)]
  if (!length(m)) return(character())
  t <- table(m)
  cods <- names(t)
  o <- order(!moneda_valida(cods), -as.integer(t), cods)
  cods[o]
}

# The base first, then the data's currencies by number of documents.
monedas_en_datos <- function(monedas, base = NA_character_) {
  d <- .monedas_por_documentos(monedas)
  if (!is.na(base) && moneda_valida(base)) c(base, setdiff(d, base)) else d
}

# ── El color de una moneda (T136) ────────────────────────────────────────────
# One rule for every screen and document: a currency's colour is its PLACE in
# the client's order, never its code (cero hardcoding, T33/T39): the base is
# moneda-1, then moneda-2 and moneda-3, any other moneda-otra -- theme roles
# (R/tema_registro.R). It replaced three rules: by code in Bancos and the
# Calendario (.CURRENCY_COLORS), by place with fixed hex in Pasivos, by place
# with other roles in the Reporte. The code is always written beside the
# colour: the colour is never the only way to tell two currencies apart.
#
# The client's order: the base, then the SAP data's currencies by number of
# documents (monedas_en_datos()); `extra` (a currency only in Pasivos or
# Bancos) after them, alphabetical. Every screen computes it from the same
# shared$sap_data() and base, so USD is the same colour everywhere.
monedas_orden_colores <- function(monedas_sap = character(), base = NA_character_, extra = character()) {
  o <- monedas_en_datos(monedas_sap, base)
  x <- toupper(trimws(as.character(extra)))
  c(o, sort(unique(setdiff(x[!is.na(x) & nzchar(x)], o))))
}
# The role of `moneda` (one) in `orden`: "moneda-1".."moneda-3" or "moneda-otra".
moneda_rol <- function(moneda, orden) {
  k <- match(toupper(trimws(as.character(moneda %||% NA_character_)))[1], orden)
  if (is.na(k) || k > 3L) "moneda-otra" else paste0("moneda-", k)
}
# Its colour where it is used: on a screen, var(--hd-moneda-k) (and a tint,
# `pct` % of it over transparent, by color-mix); in a document (doc = TRUE),
# the {{moneda-k}} / {{moneda-k@pct}} mark tema_pintar() paints.
moneda_color <- function(moneda, orden, pct = NULL, doc = FALSE) {
  rol <- moneda_rol(moneda, orden)
  if (isTRUE(doc)) return(if (is.null(pct)) paste0("{{", rol, "}}") else sprintf("{{%s@%d}}", rol, as.integer(pct)))
  v <- sprintf("var(--hd-%s)", rol)
  if (is.null(pct)) v else sprintf("color-mix(in srgb, %s %d%%, transparent)", v, as.integer(pct))
}
# The session's order: the one place that reads it (Bancos, the Calendario,
# Pasivos and the Reporte call it). `shared` gives sap_data() and
# moneda_base_cliente(); `extra` is the screen's own currencies. Each one that
# cannot be read (an old shared, a fixture) is left out on its own; at worst
# the order is the extra ones alone -- never NULL.
monedas_orden_sesion <- function(shared, extra = character()) {
  sap  <- tryCatch(monedas_de_sap(shared$sap_data()), error = function(e) character())
  base <- tryCatch(shared$moneda_base_cliente()$moneda, error = function(e) NULL) %||% NA_character_
  tryCatch(monedas_orden_colores(sap, base, extra),
           error = function(e) monedas_orden_colores(extra = extra))
}

# ── Moneda base del cliente ──────────────────────────────────────────────────
# The default base currency when a client has not chosen one. Luis,
# 2026-11-16: "es una app mexicana". The one currency code written by hand
# in the app's logic; it lives here, in the catalog's file, which
# tests/test_monedas_guardian.R does not count, for this reason.
MONEDA_BASE_OMISION <- "MXN"

# list(moneda, origen):
#   origen "ajuste"   the client chose it (group config, a catalog code);
#          "omision"  nobody chose yet (or the value is not in the catalog):
#                     MONEDA_BASE_OMISION, and Ajustes says so.
moneda_base_resolver <- function(ajuste) {
  a <- toupper(trimws(as.character(ajuste %||% NA_character_)))[1]
  if (!is.na(a) && moneda_valida(a)) return(list(moneda = a, origen = "ajuste"))
  list(moneda = MONEDA_BASE_OMISION, origen = "omision")
}

# The `Moneda` column of every open document in sap_data() (AR and AP).
monedas_de_sap <- function(sap) {
  if (!is.list(sap)) return(character())
  unlist(lapply(sap[c("AR", "AP")], function(df)
    if (is.data.frame(df) && "Moneda" %in% names(df)) as.character(df$Moneda) else character()),
    use.names = FALSE)
}

# ── Códigos heredados ────────────────────────────────────────────────────────
# Codes an ERP (or its exported files) still sends in place of a catalog code
# (monedas fase 3, cierre). Facts about the codes, so they live in the
# catalog's file:
#   MXP  ISO 4217's historic code of the Mexican peso (until 1993); some SAP
#        B1 versions still send it as their local currency.
#   MXV  UDIS (a fund code, out of the catalog). SAP keeps the document's
#        local amounts in pesos, and those are the ones read (see
#        R/sap_api.R, .parse_invoices), so the document is a peso document.
MONEDAS_ALIAS_LEGADO <- c(MXP = "MXN", MXV = "MXN")

# Upper-cased, trimmed, and each legacy code replaced by its catalog code.
# NA stays NA; any other value is kept as is (data is data).
moneda_normalizar <- function(x) {
  x <- toupper(trimws(as.character(x)))
  alias <- unname(MONEDAS_ALIAS_LEGADO[x])
  hay <- !is.na(alias)
  x[hay] <- alias[hay]
  x
}

# ── A currency written as text (one rule) ────────────────────────────────────
# How a Mexican bank writes a currency in words: its sheets and exports say
# "Pesos", "M.N.", "Moneda nacional", "Dólares", "DLLS"... A peso is MXN and a
# dólar is USD, whatever the client's base. The one list of those words (T36:
# bank accounts and the providers' Excel had one each, and they differed).
# "MXN" / "USD" for what it recognizes, NA for anything else.
moneda_palabra_banco <- function(x) {
  t <- tolower(stringi::stri_trans_general(as.character(x), "Latin-ASCII"))
  t <- trimws(gsub("[^a-z0-9]+", " ", t))
  dplyr::case_when(
    grepl("peso", t) | t %in% c("mxn", "mn", "m n", "moneda nacional")               ~ "MXN",
    grepl("d.lar", t) | t %in% c("usd", "us", "dll", "dlls", "dolar americano")      ~ "USD",
    TRUE                                                                              ~ NA_character_
  )
}

# The one reading of a currency written as text, for every screen and file
# that brings one (a bank account, the providers' Excel and catalog, a
# bank's report): a bank word (moneda_palabra_banco) is its code; else a
# code of the catalog, in any case ("usd", " EUR "), or the old peso MXP;
# else `otra`, recycled to x's length (NA by default: never guessed).
# MXV is not read as a peso here: in a SAP document its local amounts are
# pesos (MONEDAS_ALIAS_LEGADO), but written on an account, an Excel or a
# bank's report it is the UDI, worth several pesos.
moneda_de_texto <- function(x, otra = NA_character_) {
  x <- as.character(x)
  otra <- rep_len(as.character(otra), length(x))
  palabra <- moneda_palabra_banco(x)
  cod <- moneda_normalizar(x)
  cod[toupper(trimws(x)) %in% "MXV"] <- NA_character_
  out <- ifelse(moneda_valida(cod), cod, otra)
  out[!is.na(palabra)] <- palabra[!is.na(palabra)]
  as.character(out)
}

# ── The one rounding rule of the app (T134) ──────────────────────────────────
# Halves away from zero, at any number of decimals: 2.5 -> 3, -2.5 -> -3,
# 2.675 -> 2.68 -- what Excel shows, where every report is exported, and the
# commercial rounding an accountant expects; symmetric for negatives (a charge
# and its refund read the same). Totals are always computed with the exact
# values; only the text is rounded, so round-half-even buys nothing here.
#   s   = |x| * 10^d                       (one IEEE multiply)
#   s15 = s rounded to 15 significant digits, as a correctly rounded decimal
#         (sprintf("%.15g") here, toPrecision(15) in JS), read back
#   r   = floor(s15 + 0.5) / 10^d, with x's sign; -0 is 0
# The 15 digits are Excel's: 2.675 is 2.67499999999999982 as a double, its
# s is 267.49999999999997, and s15 = 267.5 rounds up, as in Excel. With
# s >= 1e15 the amount is returned as is (no digit left to round).
# www/hdtable.js redondear() is THE SAME formula, step by step:
# tests/test_t134_redondeo.R compares both over thousands of values.
monto_redondear <- function(x, d = 2L) {
  x <- suppressWarnings(as.numeric(x))
  n <- length(x)
  if (!n) return(x)
  d <- rep_len(as.integer(d), n)
  ok <- is.finite(x) & x != 0 & !is.na(d)
  if (!any(ok)) return(x)
  p <- 10^d[ok]
  s <- abs(x[ok]) * p
  r <- floor(as.numeric(sprintf("%.15g", s)) + 0.5) / p
  grande <- s >= 1e15
  r[grande] <- abs(x[ok])[grande]
  x[ok] <- ifelse(x[ok] < 0 & r > 0, -r, r)
  x
}

# "842,300.00 MXN": the number, then the code, for every currency (no "$":
# it is wrong for most of them), with the catalog's minor units (2 when the
# code is not in it) and a true minus sign ("−10,950,296.00 MXN").
# Vectorized over x and moneda; a missing moneda leaves the number without a
# code, so callers pass the client's base for rows that carry none. A missing
# amount is "—", never "0.00": in money, no figure is not zero.
# The one formatter of an amount (T46; moved here from R/ui_components.R in
# T55: the engine of tables uses it too, and everything loads this file):
#   decimales  NULL = the catalog's per currency; a number = that many for all
#              (the Calendar's cells use 0)
#   codigo     FALSE = the number alone (a table cell whose currency is in
#              its band or column)
# Formatted per group of decimals with sprintf and one regex for the
# thousands (formatC went element by element; a table sends 5,000 rows).
monto_moneda <- function(x, moneda, decimales = NULL, codigo = TRUE) {
  n <- max(length(x), length(moneda))
  if (!n) return(character())
  x <- rep_len(suppressWarnings(as.numeric(x)), n)
  moneda <- rep_len(toupper(trimws(as.character(moneda))), n)
  dec <- if (is.null(decimales)) moneda_decimales(moneda) else rep_len(as.integer(decimales), n)
  dec[is.na(dec)] <- 2L
  ok <- !is.na(x)
  r  <- x
  if (any(ok)) r[ok] <- monto_redondear(x[ok], dec[ok])   # T134: halves away from zero, as Excel
  cifra <- character(n)
  for (d in unique(dec[ok])) {
    k <- ok & dec == d
    s <- sprintf(paste0("%.", d, "f"), abs(r[k]))
    cifra[k] <- gsub(if (d > 0L) "(\\d)(?=(\\d{3})+\\.)" else "(\\d)(?=(\\d{3})+$)", "\\1,", s, perl = TRUE)
  }
  signo <- ifelse(ok & r < 0, "\u2212", "")
  cod <- if (isTRUE(codigo)) ifelse(is.na(moneda) | !nzchar(moneda), "", paste0(" ", moneda)) else rep("", n)
  ifelse(ok, paste0(signo, cifra, cod), "\u2014")
}
