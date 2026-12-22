# =============================================================================
# tests/test_movil_f2_calendario.R  (MÓVIL F2 punto 4) -- no Chrome
# The Calendario on a phone (www/cal_movil.css + www/cal_movil.js):
#   1. app.R loads both files, once, with a version.
#   2. The CSS: every rule inside the phone media query (the laptop sees
#      nothing new), colours by role only (no hex, rgb(), palette names).
#   3. The JS: every entry point asks the phone media query first; its texts
#      are hdT() keys that exist in es.json and en.json; it writes no text by
#      hand; the tile's own onclick (cal_click) is what the button fires.
#   4. calendar_html() still gives what the JS reads: each tile's date in its
#      onclick, .cal-rows and .cal-total in a day with invoices, .cal-grid.
# Chrome: tests/test_movil_f2_calendario_chromote.R.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_movil_f2_calendario.R
# =============================================================================
cat("=== test_movil_f2_calendario ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
leer <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
app <- leer("app.R"); css <- leer("www/cal_movil.css"); js <- leer("www/cal_movil.js")

# ── 1. app.R ────────────────────────────────────────────────────────────────
ok("app.R loads cal_movil.css and cal_movil.js once each, with ?v=",
   lengths(regmatches(app, gregexpr('href = "cal_movil\\.css\\?v=[0-9]+"', app))) == 1L &&
     lengths(regmatches(app, gregexpr('src = "cal_movil\\.js\\?v=[0-9]+"', app))) == 1L)

# ── 2. CSS ──────────────────────────────────────────────────────────────────
sin_com <- gsub("(?s)/\\*.*?\\*/", "", css, perl = TRUE)
# Top-level blocks: only @media ones.
nivel0 <- local({
  ch <- strsplit(sin_com, "")[[1]]; prof <- 0L; fuera <- character(0); buf <- ""
  for (c in ch) {
    if (c == "{") { if (prof == 0L) { fuera <- c(fuera, trimws(buf)); buf <- "" }; prof <- prof + 1L }
    else if (c == "}") prof <- prof - 1L
    else if (prof == 0L) buf <- paste0(buf, c)
  }
  fuera
})
ok(sprintf("every CSS rule sits inside a media query (%s)", paste(nivel0, collapse = " | ")),
   length(nivel0) >= 1L && all(grepl("^@media", nivel0)))
ok("the phone's rules are under max-width: 768px; the only other block hides the list on a laptop",
   grepl("@media (max-width: 768px)", sin_com, fixed = TRUE) &&
     all(nivel0 %in% c("@media (max-width: 768px)", "@media (min-width: 769px)")))
ok("no hand-written colour: no hex, rgb(), hsl()", !grepl("#[0-9a-fA-F]{3,8}\\b|rgba?\\(|hsla?\\(", sin_com, perl = TRUE))
temas <- leer("www/hd_temas.css")
# The palette: the first :root block of hd_temas.css («Paleta: the same in every theme»).
paleta <- local({
  b <- regmatches(temas, regexpr("(?s)/\\* Paleta[^*]*\\*/\\s*:root \\{.*?\\}", temas, perl = TRUE))
  unique(regmatches(b, gregexpr("--hd-[a-z0-9-]+(?=:)", b, perl = TRUE))[[1]])
})
vars <- unique(regmatches(sin_com, gregexpr("--hd-[a-z0-9-]+", sin_com))[[1]])
ok(sprintf("colours by role, never a palette colour (%d palette names read; uses %s)", length(paleta), paste(vars, collapse = ", ")),
   length(paleta) >= 5L && length(vars) > 0L && !any(vars %in% paleta))
ok("every --hd-* it uses is defined by the themes", all(vapply(vars, function(v) grepl(paste0(v, ":"), temas, fixed = TRUE), logical(1))))
ok("the laptop's tile untouched: min-height only changes inside the phone query",
   !grepl("min-height", sub("(?s)@media \\(max-width: 768px\\).*", "", sin_com, perl = TRUE)))

# ── 3. JS ───────────────────────────────────────────────────────────────────
ok("one phone media query, 768 px, the same as hd_movil.css and hdtable.js",
   grepl("matchMedia('(max-width: 768px)')", js, fixed = TRUE))
ok("the click (capture) and the redraw ask MQ.matches first",
   grepl("if (!MQ.matches || dejarPasar) return;", js, fixed = TRUE) && grepl("function alDibujar() {\n    if (!MQ.matches) return;", js, fixed = TRUE))
claves <- unique(regmatches(js, gregexpr("window\\.hdT\\('([a-z_.]+)'\\)", js, perl = TRUE))[[1]])   # literal keys (t118)
claves <- sub("^window\\.hdT\\('(.*)'\\)$", "\\1", claves)
for (idioma in c("es", "en")) {
  d <- jsonlite::fromJSON(file.path("www/i18n", paste0(idioma, ".json")))
  ok(sprintf("its %d keys exist in %s.json (%s)", length(claves), idioma, paste(claves, collapse = ", ")),
     length(claves) == 2L && all(vapply(claves, function(k) nzchar(d[[k]] %||% ""), logical(1))))
}
sin_com_js <- gsub("(?m)//.*$", "", gsub("(?s)/\\*.*?\\*/", "", js, perl = TRUE), perl = TRUE)
ok("no text written by hand: textContent only from hdT() with a literal key, the date or a cloned tile",
   all(grepl("textContent = (tieneT\\(\\) \\? window\\.hdT\\('|tituloDe\\(|''$)", regmatches(sin_com_js, gregexpr("textContent = [^;]+", sin_com_js))[[1]])))
ok("the button fires the tile's own onclick (cal_click), letting one click through",
   grepl("dejarPasar = true; tile.click(); dejarPasar = false;", js, fixed = TRUE))
ok("sliding sideways sends month_sel, the month picker's own input (hopMPickSel), only on a phone",
   grepl("Shiny.setInputValue('month_sel', mes, { priority: 'event' });", js, fixed = TRUE) &&
     grepl("Shiny.setInputValue('month_sel', newVal, {priority: 'event'});", leer("R/ui_components.R"), fixed = TRUE) &&
     grepl("if (!MQ.matches || ev.touches.length !== 1", js, fixed = TRUE))
ok("it never writes style or display", !grepl("\\.style\\.|display\\s*=(?!=)", sin_com_js, perl = TRUE))

# ── 4. What calendar_html() gives ───────────────────────────────────────────
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(lubridate); library(stringr) })
for (f in c("R/i18n.R", "R/monedas.R", "R/zona.R")) suppressMessages(source(f))
es_funcion <- function(e) is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
  is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function"))
for (e in parse("R/global.R", keep.source = FALSE, encoding = "UTF-8")) if (es_funcion(e)) eval(e, globalenv())
dd <- data.frame(Fecha = as.Date(c("2026-11-20", "2026-11-20")), Moneda = "MXN", Parte = c("ACEROS", "TORNILLOS"),
                 Importe = c(22000, 500), stringsAsFactors = FALSE)
h <- suppressMessages(as.character(calendar_html(dd, as.Date("2026-11-01"), "MXN", title_prefix = "Pagos", ledger = "AP", input_id = "cal-cal_click")))
ok("each tile's onclick carries its date as date: 'YYYY-MM-DD' (what fechaDe() reads)",
   grepl("date: '2026-11-20'", h, fixed = TRUE) && grepl("date: '2026-11-03'", h, fixed = TRUE))
ok("a day with invoices has .cal-rows and .cal-total; the grid is .cal-grid in .cal-grid-wrapper",
   grepl('class="cal-rows"', h, fixed = TRUE) && grepl('class="cal-total"', h, fixed = TRUE) &&
     grepl('<div class="cal-grid-wrapper">', h, fixed = TRUE) && grepl('<div class="cal-grid">', h, fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
