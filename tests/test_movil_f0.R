# =============================================================================
# tests/test_movil_f0.R  (VERSIÓN MÓVIL, F0) -- no Chrome
# A phone lays every tab out at its own width (www/hd_movil.css):
#   1. the sheet exists, app.R links it, and every rule that changes a size
#      lives under max-width: 768px (the laptop is unchanged); no colours;
#      the table engine (.hdt-*, front T) is not touched here;
#   2. the control bar has the "⋯" (cb-mas) and the menu has "Notas del mes"
#      (hd-solo-movil), both with dictionary texts, in both languages;
#   3. the Agenda's date says the dictionary's month ("18 dic 2026"), not the
#      server's locale ("18 Dec 2026").
# The Chrome check at 390 px is tests/test_movil_f0_chromote.R.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_movil_f0.R
# =============================================================================
cat("=== test_movil_f0 ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
leer <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

# ── 1. The sheet ────────────────────────────────────────────────────────────
css <- if (file.exists("www/hd_movil.css")) leer("www/hd_movil.css") else ""
ok("www/hd_movil.css exists", nzchar(css))
app <- leer("app.R")
ok("app.R links hd_movil.css", grepl('href = "hd_movil.css?v=', app, fixed = TRUE))
sin_coment <- gsub("(?s)/\\*.*?\\*/", "", css, perl = TRUE)
pos_media <- regexpr("@media (max-width: 768px)", sin_coment, fixed = TRUE)
ok("one @media (max-width: 768px) block", pos_media > 0 &&
     lengths(regmatches(sin_coment, gregexpr("@media", sin_coment, fixed = TRUE))) == 1L)
fuera <- substr(sin_coment, 1L, pos_media - 1L)
reglas_fuera <- trimws(regmatches(fuera, gregexpr("[^{}]+\\{[^}]*\\}", fuera))[[1]])
ok("outside the @media: only the rule that hides the phone-only pieces",
   length(reglas_fuera) == 1L &&   # F2 adds the band's ⋯ and the filters' summary to it
     grepl("^\\.cb-mas, \\.hd-solo-movil, \\.hd-band-mas, \\.hd-resumen-filtros \\{ display: none !important; \\}$", reglas_fuera))
ok("no colour written in the sheet (theme roles only)",
   !grepl("#[0-9a-fA-F]{3,8}\\b|rgba?\\(|hsla?\\(", sin_coment))
ok("the table engine (.hdt) is not styled here (front T, F1)", !grepl("\\.hdt", sin_coment))
ok("44 px targets and 16 px text under the @media",
   grepl("min-height: 44px", sin_coment, fixed = TRUE) && grepl("font-size: 16px", sin_coment, fixed = TRUE))

# ── 2. The "⋯" and the menu entry, with dictionary texts ────────────────────
ok("the control bar has the \"⋯\" (cb-mas) with tr(\"comun.movil.mas_acciones\")",
   grepl('class = "btn btn-outline-secondary btn-sm cb-mas"', app, fixed = TRUE) &&
     grepl('tr("comun.movil.mas_acciones")', app, fixed = TRUE))
ok("the menu has \"Notas del mes\" (on every width since the side panel) that opens the left panel \"notas\"",
   grepl('tags$a(id = "abrir_notas_menu", class = "nav-link"', app, fixed = TRUE) &&
     grepl('panel_lateral_abrir_js("notas", menu = TRUE)', app, fixed = TRUE) &&
     grepl('tr("comun.movil.notas_mes")', app, fixed = TRUE))
dic <- lapply(c(es = "www/i18n/es.json", en = "www/i18n/en.json"), jsonlite::fromJSON)
for (k in c("comun.movil.mas_acciones", "comun.movil.notas_mes"))
  ok(sprintf("%s in es and en", k), all(vapply(dic, function(d) is.character(d[[k]]) && nzchar(d[[k]]), logical(1))))

# ── 3. The Agenda's date ────────────────────────────────────────────────────
options(hopdesk.sin_s3 = TRUE)   # only the UI is built: no S3
source("tests/helpers/aislar_global.R")   # own instance lock, no network: before global.R loads
source("tests/helpers/cargar_r.R")
suppressWarnings(suppressMessages(cargar_r(".", renv = globalenv())))
stopifnot("global.R se cargó con red hacia AWS" = aislar_global_sin_red())
hoy_en <- function(...) as.Date("2026-12-18")   # the day the "Dec" was seen
html <- as.character(pagarHoyUI("ph"))
fecha <- regmatches(html, regexpr("<strong>[^<]*2026</strong>", html))
cat(sprintf("      | Agenda: %s\n", if (length(fecha)) fecha else "(sin fecha)"))
ok("the Agenda says \"18 dic 2026\"", identical(fecha, "<strong>18 dic 2026</strong>"))
ok("and no English month", !grepl("<strong>[^<]*Dec[^<]*</strong>", html))
ok("the label \"Fecha:\" comes from the dictionary (tablas.agenda.fecha)",
   grepl("tr(\"tablas.agenda.fecha\")", leer("R/pagar_hoy_module.R"), fixed = TRUE) && grepl(">Fecha:</span>", html, fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
