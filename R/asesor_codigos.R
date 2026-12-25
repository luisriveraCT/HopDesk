# =============================================================================
# R/asesor_codigos.R -- the advisor's conversation codes (ASESOR_IA_paso1 §5)
#
# Nothing that identifies a third party leaves HopDesk: counterparties go out
# as C0001, their RFC as R0001, liabilities as P001; for the staff advisor,
# HopDesk's clients as K001 and people (user names) as U001. The table code -> real
# value lives ONLY in this session's memory, one per conversation: never in
# S3, the log or the browser (the browser gets the text already translated).
#
#   asesor_tabla_nueva()                     a new, empty table (environment)
#   asesor_codigo(tabla, tipo, clave, ver)   the code of a value (assigned on
#                                            first sight, in order)
#   asesor_valor(tabla, codigo)              what a code stands for, or NULL
#   asesor_codificar_pregunta(texto, tabla, catalogo)
#                                            the person's question as it may
#                                            leave: known RFC and names to
#                                            codes, every RFC-, account-,
#                                            email- or UUID-shaped string hidden
#   asesor_traducir(texto, tabla)            the model's text with each known
#                                            code back to its real value
# =============================================================================

ASESOR_CODIGO_FORMATO <- c(C = "C%04d", R = "R%04d", P = "P%03d", K = "K%03d", U = "U%03d")
ASESOR_CODIGO_PATRON  <- "\\b[CRPKU][0-9]{3,4}\\b"

asesor_tabla_nueva <- function() {
  e <- new.env(parent = emptyenv())
  for (t in names(ASESOR_CODIGO_FORMATO)) {
    e[[paste0("llave_", t)]] <- character()   # normalized key -> code
    e[[paste0("ver_", t)]]   <- character()   # code -> what the person reads
    e[[paste0("orig_", t)]]  <- character()   # code -> the original key (filters)
  }
  e
}

# Upper case, no accents, only letters, digits and &, single spaces.
asesor_normalizar <- function(x) {
  x <- as.character(x); x[is.na(x)] <- ""
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- toupper(x)
  x <- gsub("[^A-Z0-9&]+", " ", x)
  trimws(gsub(" +", " ", x))
}

# The code of `clave` (a counterparty's name, an RFC, a liability id, a
# client_id, a user name) of `tipo` "C", "R", "P", "K" or "U"; `ver` is what
# the person reads in its place (the
# key itself when NULL). NA or empty: NA.
asesor_codigo <- function(tabla, tipo, clave, ver = NULL) {
  clave <- as.character(clave)
  if (!length(clave)) return(character())
  ver <- if (is.null(ver)) clave else as.character(ver)
  out <- rep(NA_character_, length(clave))
  for (i in seq_along(clave)) {
    k <- switch(tipo, P = trimws(clave[i]), C = asesor_llave_nombre(clave[i]),
                K = , U = tolower(trimws(clave[i])), asesor_normalizar(clave[i]))
    if (is.na(k) || !nzchar(k)) next
    llaves <- tabla[[paste0("llave_", tipo)]]
    if (k %in% names(llaves)) { out[i] <- llaves[[k]]; next }
    cod <- sprintf(ASESOR_CODIGO_FORMATO[[tipo]], length(llaves) + 1L)
    tabla[[paste0("llave_", tipo)]] <- c(llaves, stats::setNames(cod, k))
    v <- ver[i]; if (is.na(v) || !nzchar(trimws(v))) v <- clave[i]
    tabla[[paste0("ver_", tipo)]]  <- c(tabla[[paste0("ver_", tipo)]], stats::setNames(trimws(v), cod))
    tabla[[paste0("orig_", tipo)]] <- c(tabla[[paste0("orig_", tipo)]], stats::setNames(trimws(clave[i]), cod))
    out[i] <- cod
  }
  out
}

asesor_valor <- function(tabla, codigo, campo = c("ver", "orig")) {
  campo <- match.arg(campo)
  codigo <- trimws(as.character(codigo %||% ""))
  if (length(codigo) != 1L || !grepl(paste0("^", ASESOR_CODIGO_PATRON, "$"), codigo, perl = TRUE)) return(NULL)
  m <- tabla[[paste0(campo, "_", substr(codigo, 1L, 1L))]]
  if (!codigo %in% names(m)) return(NULL)
  unname(m[[codigo]])
}

# ── What leaves: the person's question ──────────────────────────────────────

ASESOR_RFC_PATRON    <- "(?i)(?<![A-Z0-9Ñ&])[A-ZÑ&]{3,4}[0-9]{6}[A-Z0-9]{3}(?![A-Z0-9])"
ASESOR_CORREO_PATRON <- "[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}"
ASESOR_UUID_PATRON   <- "(?i)\\b[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}\\b"
ASESOR_DIGITOS_PATRON <- "[0-9](?:[ -]?[0-9]){9,}"
# Legal-form words left off a name's end before matching ("SA DE CV",
# "S. de R.L. de C.V.", "SAB", "SAPI"...), and taken along after a match.
ASESOR_RAZON_SOCIAL <- c("S", "A", "DE", "C", "V", "R", "L", "B", "P", "I", "SA", "CV", "RL", "SAB", "SC", "SAPI",
                         "SPR", "AC", "SAS", "INC", "LLC", "LTD", "CORP", "CO", "SL")

.asesor_tokens_nombre <- function(nombre) {
  t <- strsplit(asesor_normalizar(nombre), " ", fixed = TRUE)[[1]]
  t <- t[nzchar(t)]
  while (length(t) > 1L && t[length(t)] %in% ASESOR_RAZON_SOCIAL) t <- t[-length(t)]
  t
}

# A counterparty's key: normalized, without its legal form, so "SA de CV"
# and "S.A. de C.V." are one counterparty (one code, one filter).
asesor_llave_nombre <- function(x) vapply(as.character(x), function(n) paste(.asesor_tokens_nombre(n), collapse = " "),
                                          character(1), USE.NAMES = FALSE)

# Replaces every match of `patron` in `texto`, calling f(match) for each.
.asesor_reemplazar <- function(texto, patron, f) {
  m <- gregexpr(patron, texto, perl = TRUE)[[1]]
  if (m[1] == -1L) return(texto)
  piezas <- regmatches(texto, list(m))[[1]]
  regmatches(texto, list(m)) <- list(vapply(piezas, f, character(1), USE.NAMES = FALSE))
  texto
}

# `catalogo`: what this session knows, built by asesor_catalogo():
#   contrapartes  data.frame(nombre, rfc) -- the counterparties of the data
#   empresas      data.frame(nombre, iniciales, rfc) -- the client's own
# Returns list(texto, cambios): the text that may leave and how many pieces
# were coded or hidden.
asesor_codificar_pregunta <- function(texto, tabla, catalogo) {
  texto <- as.character(texto %||% "")[1]
  if (is.na(texto)) texto <- ""
  cambios <- 0L
  cont <- catalogo$contrapartes %||% data.frame(nombre = character(), rfc = character())
  emp  <- catalogo$empresas %||% data.frame(nombre = character(), iniciales = character(), rfc = character())
  rfc_cont <- toupper(trimws(as.character(cont$rfc))); rfc_emp <- toupper(trimws(as.character(emp$rfc)))
  # 1. Emails and CFDI UUIDs first (they hold letters and digits the next
  #    steps would cut in pieces).
  texto <- .asesor_reemplazar(texto, ASESOR_CORREO_PATRON, function(x) { cambios <<- cambios + 1L; tr("comun.asesor.tapado.correo") })
  texto <- .asesor_reemplazar(texto, ASESOR_UUID_PATRON, function(x) { cambios <<- cambios + 1L; tr("comun.asesor.tapado.folio") })
  # 2. RFC: a known one to its code (a company's too), any other hidden.
  texto <- .asesor_reemplazar(texto, ASESOR_RFC_PATRON, function(x) {
    cambios <<- cambios + 1L
    k <- toupper(x)
    if (k %in% c(rfc_cont, rfc_emp)) asesor_codigo(tabla, "R", k) else tr("comun.asesor.tapado.rfc")
  })
  # 3. Ten or more digits in a row (CLABE, accounts), spaces or dashes allowed.
  texto <- .asesor_reemplazar(texto, ASESOR_DIGITOS_PATRON, function(x) { cambios <<- cambios + 1L; tr("comun.asesor.tapado.numero") })
  # 4. Names, longest first, as whole words: a counterparty to its code, a
  #    company of the client to its initials.
  nombres <- rbind(
    data.frame(nombre = as.character(cont$nombre), tipo = rep("C", nrow(cont)), iniciales = rep(NA_character_, nrow(cont)),
               stringsAsFactors = FALSE),
    data.frame(nombre = as.character(emp$nombre), tipo = rep("E", nrow(emp)), iniciales = as.character(emp$iniciales),
               stringsAsFactors = FALSE))
  nombres <- nombres[!is.na(nombres$nombre) & nzchar(trimws(nombres$nombre)), , drop = FALSE]
  if (!nrow(nombres) || !nzchar(texto)) return(list(texto = texto, cambios = cambios))
  toks_nombre <- lapply(nombres$nombre, .asesor_tokens_nombre)
  largo <- vapply(toks_nombre, function(t) sum(nchar(t)), 0)
  usar <- largo >= 3
  orden <- order(-lengths(toks_nombre), -largo)
  orden <- orden[usar[orden]]
  m <- gregexpr("[\\p{L}\\p{N}&]+", texto, perl = TRUE)[[1]]
  if (m[1] == -1L) return(list(texto = texto, cambios = cambios))
  ini <- as.integer(m); fin <- ini + attr(m, "match.length") - 1L
  tok <- asesor_normalizar(regmatches(texto, list(m))[[1]])
  usado <- rep(FALSE, length(tok))
  tramos <- list()
  for (j in orden) {
    tn <- toks_nombre[[j]]; n <- length(tn)
    if (!n || n > length(tok)) next
    for (s in seq_len(length(tok) - n + 1L)) {
      r <- s:(s + n - 1L)
      if (any(usado[r]) || !identical(tok[r], tn)) next
      e <- s + n - 1L
      while (e < length(tok) && !usado[e + 1L] && tok[e + 1L] %in% ASESOR_RAZON_SOCIAL) e <- e + 1L
      usado[s:e] <- TRUE
      cod <- if (identical(nombres$tipo[j], "C")) asesor_codigo(tabla, "C", nombres$nombre[j]) else nombres$iniciales[j]
      tramos[[length(tramos) + 1L]] <- list(desde = ini[s], hasta = fin[e], por = cod)
    }
  }
  if (length(tramos)) {
    tramos <- tramos[order(-vapply(tramos, `[[`, 0, "desde"))]
    for (t in tramos) {
      texto <- paste0(substr(texto, 1L, t$desde - 1L), t$por, substr(texto, t$hasta + 1L, nchar(texto)))
      cambios <- cambios + 1L
    }
  }
  list(texto = texto, cambios = cambios)
}

# ── What comes back: the model's answer ─────────────────────────────────────

asesor_traducir <- function(texto, tabla) {
  texto <- as.character(texto %||% "")
  .asesor_reemplazar(texto, ASESOR_CODIGO_PATRON, function(x) asesor_valor(tabla, x) %||% x)
}

# The text as the browser shows it: escaped (never HTML from the model), line
# breaks and **bold** only.
asesor_texto_html <- function(texto) {
  h <- htmltools::htmlEscape(as.character(texto %||% ""))
  h <- gsub("\\*\\*([^*\n]+)\\*\\*", "<strong>\\1</strong>", h, perl = TRUE)
  htmltools::HTML(gsub("\r?\n", "<br>", h))
}
