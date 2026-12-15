# =============================================================================
# tests/test_t183_pagar_hoy_pildoras.R
# T183: the currency pills on Pagar hoy's company tabs are coloured by the
# currency's PLACE in the client's order, moneda_color() (R/monedas.R), the
# same rule as Bancos, the Calendario, Pasivos and the Reporte (T136) -- no
# longer by its code (MXN terracotta, USD navy, any other grey, fixed hex).
#   1. .ph_badge_html(), taken from the module's AST (not copied): each pill's
#      background is moneda_color(code, orden); the code is written in it.
#   2. Both callers pass monedas_orden_sesion(shared, ...): the tabs' render
#      reads it isolated (a SAP read must not rebuild the tabs), the live
#      observer does not (the pills repaint when the order changes).
#   3. Static: no class by code and no hand-written colour left in the pills'
#      CSS; the pill's text is texto-inverso (its pair with every moneda-k is
#      checked in test_temas_guardian).
#
# Run from project root:  Rscript --vanilla tests/test_t183_pagar_hoy_pildoras.R
# =============================================================================
cat("=== test_t183_pagar_hoy_pildoras ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else           { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("R/monedas.R")

MOD <- "R/pagar_hoy_module.R"
mod <- parse(MOD, keep.source = FALSE)
buscar <- function(e, pred, acc = list()) {
  if (pred(e)) acc[[length(acc) + 1L]] <- e
  if (is.call(e) || is.expression(e) || is.pairlist(e))
    for (s in as.list(e)) if (!missing(s) && !is.null(s)) acc <- buscar(s, pred, acc)
  acc
}
es_llamada <- function(e, f) is.call(e) && identical(e[[1]], as.name(f))
asig <- function(nombre) function(e) es_llamada(e, "<-") && identical(e[[2]], as.name(nombre))

# ── 1. .ph_badge_html(), the module's own ────────────────────────────────────
def <- Filter(asig(".ph_badge_html"), as.list(mod))
ok("1.0 .ph_badge_html is defined once, at the top of the module", length(def) == 1L)
eval(def[[1]], globalenv())

# The pills of one tab, as list(code = list(n, fondo)).
pildoras <- function(html) {
  m <- regmatches(html, gregexpr('<span class="ph-ctr-pill" style="background:([^;"]+);">([0-9]+) <span class="ph-ctr-cur">([^<]+)</span></span>', html))[[1]]
  setNames(lapply(m, function(p) {
    g <- regmatches(p, regexec('background:([^;"]+);">([0-9]+) <span class="ph-ctr-cur">([^<]+)<', p))[[1]]
    list(n = as.integer(g[3]), fondo = g[2])
  }), vapply(m, function(p) regmatches(p, regexec('ph-ctr-cur">([^<]+)<', p))[[1]][2], ""))
}

h <- .ph_badge_html(table(c("USD", "MXN", "USD")), c("MXN", "USD"))
p <- pildoras(h)
ok("1.1 base MXN: MXN is moneda-1 and USD moneda-2, each with its count and its code",
   identical(sort(names(p)), c("MXN", "USD")) &&
     identical(p$MXN, list(n = 1L, fondo = "var(--hd-moneda-1)")) &&
     identical(p$USD, list(n = 2L, fondo = "var(--hd-moneda-2)")))
p2 <- pildoras(.ph_badge_html(table(c("USD", "MXN", "USD")), c("USD", "MXN")))
ok("1.2 the place, not the code: a client whose order starts with USD paints USD moneda-1",
   identical(p2$USD$fondo, "var(--hd-moneda-1)") && identical(p2$MXN$fondo, "var(--hd-moneda-2)"))
p3 <- pildoras(.ph_badge_html(table(c("MXN", "USD", "EUR", "CAD", "JPY")), c("MXN", "USD", "EUR", "CAD")))
ok("1.3 the third is moneda-3; the fourth, and one outside the order, moneda-otra",
   identical(p3$EUR$fondo, "var(--hd-moneda-3)") && identical(p3$CAD$fondo, "var(--hd-moneda-otra)") &&
     identical(p3$JPY$fondo, "var(--hd-moneda-otra)"))
ok("1.3b each pill's colour is exactly moneda_color() of its code in that order",
   all(vapply(names(p3), function(k) identical(p3[[k]]$fondo, moneda_color(k, c("MXN", "USD", "EUR", "CAD"))), logical(1))))
cuenta0 <- table(factor(c("MXN", "MXN"), levels = c("MXN", "USD")))
ok("1.4 a currency with 0 pending gets no pill; nothing pending -> \"\"",
   identical(names(pildoras(.ph_badge_html(cuenta0, c("MXN", "USD")))), "MXN") &&
     identical(.ph_badge_html(integer(0), c("MXN", "USD")), ""))
ok("1.5 the code is escaped as text", grepl("&lt;b&gt;", .ph_badge_html(table("<b>"), "MXN"), fixed = TRUE) &&
     !grepl("<b>", .ph_badge_html(table("<b>"), "MXN"), fixed = TRUE))
ok("1.6 without an order (an old caller) every pill is moneda-otra, never an error",
   identical(pildoras(.ph_badge_html(table("MXN")))$MXN$fondo, "var(--hd-moneda-otra)"))

# ── 2. The callers ───────────────────────────────────────────────────────────
llamadas <- buscar(mod, function(e) es_llamada(e, ".ph_badge_html"))
ok("2.1 two callers, each passes `orden` as the second argument",
   length(llamadas) == 2L && all(vapply(llamadas, function(e) length(e) == 3L && identical(e[[3]], as.name("orden")), logical(1))))
ordenes <- buscar(mod, asig("orden"))
de_sesion <- function(e) length(buscar(e, function(x) es_llamada(x, "monedas_orden_sesion") && identical(x[[2]], as.name("shared")))) == 1L
ok("2.2 each `orden` the pills use is monedas_orden_sesion(shared, the Agenda's currencies)",
   length(Filter(de_sesion, ordenes)) == 2L)
panels <- buscar(mod, function(e) es_llamada(e, "<-") && is.call(e[[2]]) &&
                   identical(deparse(e[[2]]), "output$ph_panels_ui"))
ok("2.3 the tabs' render reads the order isolated (a SAP read must not rebuild the tabs)",
   length(panels) == 1L && {
     o <- buscar(panels[[1]], asig("orden"))
     length(o) == 1L && es_llamada(o[[1]][[3]], "isolate") && de_sesion(o[[1]])
   })
vivo <- buscar(mod, function(e) es_llamada(e, "observe") &&
                 length(buscar(e, function(x) is.call(x) && identical(deparse(x[[1]]), "session$sendCustomMessage") &&
                                 identical(x[[2]], "ph_update_badge"))) == 1L)
ok("2.4 the live observer reads the order NOT isolated (the pills repaint when it changes)",
   length(vivo) == 1L && {
     o <- buscar(vivo[[1]], asig("orden"))
     length(o) == 1L && de_sesion(o[[1]]) && !length(buscar(o[[1]], function(x) es_llamada(x, "isolate")))
   })

# ── 3. Static ────────────────────────────────────────────────────────────────
uic <- readLines("R/ui_components.R", warn = FALSE, encoding = "UTF-8")
src <- readLines(MOD, warn = FALSE, encoding = "UTF-8")
ok("3.1 no class by currency code left (ph-ctr-mxn / -usd / -other), in the CSS or the module",
   !any(grepl("ph-ctr-(mxn|usd|other)", c(uic, src))))
i <- grep("^\\s*\\.ph-ctr-", uic)
bloque <- uic[min(i):(max(i) + 6L)]
ok("3.2 the pills' CSS has no hand-written colour",
   !any(grepl("#[0-9A-Fa-f]{3,8}\\b|rgba?\\(", bloque)))
pill <- uic[grep("^\\s*\\.ph-ctr-pill \\{", uic):(grep("^\\s*\\.ph-ctr-pill \\{", uic) + 11L)]
ok("3.3 the pill's text is texto-inverso (its pair with each moneda-k is the guardian's)",
   any(grepl("^\\s*color: var\\(--hd-texto-inverso\\);", pill[seq_len(which(grepl("^\\s*\\}", pill))[1])])))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
