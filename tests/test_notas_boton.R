# =============================================================================
# tests/test_notas_boton.R
# «Notas del mes» (the floating .notes-bar-btn, R/ui_components.R) shows in
# every theme, over whatever it floats on (Luis, 2026-12-21: with the ☰ menu
# open it sat on the menu's dark foot and did not show until hovered).
#   1 its face is opaque and by role: superficie, edged with borde-control;
#     no transparent background, no hex;
#   2 in every theme of the registry: its text on its face >= 4.5, the hover
#     text on the hover face >= 4.5, its edge on its face >= 3, and the face
#     stands out from the dark foot (barra-fondo) and from the page (>= 3 and
#     >= 1.05).
# Fails on 816f8e2c: the face was transparent.
# Run from project root:  Rscript tests/test_notas_boton.R
# =============================================================================
cat("=== test_notas_boton ===\n\n")
for (f in c("R/tema_registro.R", "R/tema_contraste.R")) suppressMessages(source(f, encoding = "UTF-8"))

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

txt <- paste(readLines("R/ui_components.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
regla <- function(sel) {
  m <- regmatches(txt, regexpr(paste0("\n\\s*", gsub(".", "\\.", sel, fixed = TRUE), " \\{[^}]*\\}"), txt))
  if (length(m)) m else ""
}
valor <- function(bloque, prop) {
  m <- regmatches(bloque, regexec(paste0("\n\\s*", prop, ":\\s*([^;]+);"), bloque))[[1]]
  if (length(m) == 2L) trimws(m[2]) else NA_character_
}
rol <- function(v) sub("^var\\(--hd-([a-z0-9-]+)\\)$", "\\1", v)

base  <- regla(".notes-bar-btn")
hover <- regla(".notes-bar-btn:hover")
ok("1a the button's rule exists, and its hover",
   nzchar(base) && nzchar(hover))
ok("1b an opaque face by role: background var(--hd-superficie), edge 1px solid var(--hd-borde-control)",
   identical(valor(base, "background"), "var(--hd-superficie)") &&
     identical(valor(base, "border"), "1px solid var(--hd-borde-control)"))
ok("1c no transparent face and no hex in the button's rules",
   !grepl("transparent|#[0-9A-Fa-f]{3,8}\\b", paste(base, hover)))

texto   <- rol(valor(base, "color"))
fondo_h <- rol(valor(hover, "background"))
texto_h <- rol(valor(hover, "color"))
ok(sprintf("1d its colours are roles (text %s, hover %s on %s)", texto, texto_h, fondo_h),
   all(!grepl("[()#]", c(texto, fondo_h, texto_h))))

for (t in temas_disponibles()) {
  c_ <- function(a, b) tema_contraste(tema_color(a, t), tema_color(b, t))
  ok(sprintf("2 [%s] text on the face %.2f >= 4.5; hover %.2f >= 4.5; edge %.2f >= 3; face on the dark foot %.2f >= 3; on the page %.2f >= 1.05",
             t, c_(texto, "superficie"), c_(texto_h, fondo_h), c_("borde-control", "superficie"),
             c_("superficie", "barra-fondo"), c_("superficie", "fondo")),
     c_(texto, "superficie") >= 4.5 && c_(texto_h, fondo_h) >= 4.5 && c_("borde-control", "superficie") >= 3 &&
       c_("superficie", "barra-fondo") >= 3 && c_("superficie", "fondo") >= 1.05)
}

# 3: the file must parse. A \uXXXX escape inside a string over 10,000 characters
#    (the CSS in app_styles) is a parse error in R and the app does not start.
ok("3 R/ui_components.R parses",
   !inherits(tryCatch(parse("R/ui_components.R", encoding = "UTF-8"), error = function(e) e), "error"))
# 4 The Reporte (Luis, 2026-12-21) hid the floating button on its tab. Since
# the side panel (R/panel_lateral.R) there is no floating button: Notas opens
# from the menu and the Calendar's header, so nothing is left to hide.
app_txt <- paste(readLines("app.R", encoding = "UTF-8", warn = FALSE), collapse = "\n")
ok("4 no floating button left to hide on the Reporte: neither .notes-toggle-bar nor #toggle_notes",
   !grepl("notes-toggle-bar", txt, fixed = TRUE) && !grepl("notes-toggle-bar", app_txt, fixed = TRUE) &&
     !grepl("toggle_notes", app_txt, fixed = TRUE) && grepl('value = "RPT",\\s*reporteUI\\(', app_txt))

cat(sprintf("\n%d passed, %d failed\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
