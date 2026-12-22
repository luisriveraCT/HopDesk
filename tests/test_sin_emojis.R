`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a
# =============================================================================
# tests/test_sin_emojis.R
# Luis, 2026-12-21: «siempre íconos, nunca emojis» (an Android emoji looks
# unprofessional). In the app an icon is hd_icono() (Font Awesome, the set the
# app loads, in an icono-* colour); in a mail, the icon circle of
# .email_shell() (R/email_service.R). This guardian fails when an emoji enters
# what a person sees:
#   - R: every string constant of R/**/*.R and app.R (getParseData: the value
#     with its escapes resolved, \U0001f50d included; comments do not count);
#   - JS: www/**/*.js without its comments (vendor and .min. aside);
#   - the dictionaries www/i18n/*.json (every value) and www/*.css.
# An emoji: a pictograph (U+1F000 and up), the emoji selector U+FE0F, and the
# blocks U+2600-27BF, U+231A-23FF and U+2B00-2BFF, except the typographic
# glyphs the app draws as text (✓ ✎ ✕ ☰ ★ ✦).
# Files of other fronts still carrying some are a ratchet (PENDIENTES): their
# count may only go down; when it reaches 0 the entry goes.
#   Rscript --vanilla tests/test_sin_emojis.R
# Counter-test: put "\U0001f512 x" in any R string, or "🎉" in a dictionary
# value: it fails.
# =============================================================================
cat("=== test_sin_emojis ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

TIPOGRAFICOS <- c(0x2713, 0x270E, 0x2715, 0x2630, 0x2605, 0x2726)
es_emoji <- function(cp) cp >= 0x1F000 | cp == 0xFE0F |
  (cp >= 0x2600 & cp <= 0x27BF & !cp %in% TIPOGRAFICOS) |
  (cp >= 0x231A & cp <= 0x23FF) | (cp >= 0x2B00 & cp <= 0x2BFF)
# Code points of a text, HTML entities (&#127881; / &#x1F389;) included.
puntos <- function(x) {
  x <- paste(x, collapse = "\n")
  dec <- regmatches(x, gregexpr("&#[0-9]+;", x))[[1]]
  hex <- regmatches(x, gregexpr("&#[xX][0-9A-Fa-f]+;", x))[[1]]
  c(utf8ToInt(enc2utf8(x)), as.integer(gsub("\\D", "", dec)),
    strtoi(sub("^&#[xX]([0-9A-Fa-f]+);$", "\\1", hex), 16L))
}
cuenta <- function(x) sum(es_emoji(puntos(x)))

cadenas_r <- function(f) {
  pd <- utils::getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8"))
  s <- pd$text[pd$token == "STR_CONST"]
  vapply(s, function(t) tryCatch(eval(parse(text = t, encoding = "UTF-8")), error = function(e) ""), "")
}
sin_comentarios_js <- function(l) {
  x <- paste(l, collapse = "\n")
  x <- gsub("/\\*.*?\\*/", "", x, perl = TRUE)
  escapes_js(gsub("(^|[^:\"'\\\\])//[^\n]*", "\\1", x, perl = TRUE))
}
# A JS escape is the character it writes: '\\uD83D\\uDCCE' (a surrogate pair),
# '\\u26a1' and '\\u{1F4CE}' (hdtable.js drew a clip that way, unseen).
# perl = TRUE: on Windows the default engine miscounts after a non-BMP character.
escapes_js <- function(x) {
  par <- "\\\\u([dD][89abAB][0-9a-fA-F]{2})\\\\u([dD][c-fC-F][0-9a-fA-F]{2})"
  for (m in unique(regmatches(x, gregexpr(par, x, perl = TRUE))[[1]])) {
    h <- strtoi(substr(m, 3, 6), 16L); l <- strtoi(substr(m, 9, 12), 16L)
    x <- gsub(m, intToUtf8(0x10000 + (h - 0xD800) * 1024 + (l - 0xDC00)), x, fixed = TRUE)
  }
  for (m in unique(regmatches(x, gregexpr("\\\\u\\{[0-9a-fA-F]+\\}|\\\\u[0-9a-fA-F]{4}", x, perl = TRUE))[[1]]))
    x <- gsub(m, intToUtf8(strtoi(gsub("[^0-9a-fA-F]", "", substring(m, 3)), 16L)), x, fixed = TRUE)
  x
}

r_files  <- c(list.files("R", pattern = "\\.R$", recursive = TRUE, full.names = TRUE), "app.R")
js_files <- list.files("www", pattern = "\\.js$", recursive = TRUE, full.names = TRUE)
js_files <- js_files[!grepl("vendor|\\.min\\.", js_files)]
json_files <- list.files("www/i18n", pattern = "\\.json$", full.names = TRUE)
css_files  <- list.files("www", pattern = "\\.css$", full.names = TRUE)

conteo <- c(
  vapply(r_files, function(f) cuenta(cadenas_r(f)), numeric(1)),
  vapply(js_files, function(f) cuenta(sin_comentarios_js(readLines(f, warn = FALSE, encoding = "UTF-8"))), numeric(1)),
  vapply(json_files, function(f) cuenta(unlist(jsonlite::fromJSON(f, simplifyVector = FALSE))), numeric(1)),
  vapply(css_files, function(f) cuenta(gsub("/\\*.*?\\*/", "", paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), perl = TRUE)), numeric(1)))
names(conteo) <- sub("^\\./", "", names(conteo))

# The ratchet: other fronts' files, asked in coordinacion/TEMA.md (2026-12-21).
PENDIENTES <- c(
  "R/global.R"           = 1,   # integrador: ⏳ of a staged day in the calendar
  "R/pagar_hoy_module.R" = 2,   # integrador: 🗑 Vaciar agenda, ⬇ Descargar
  "R/requisiciones_module.R" = 1)  # E: ⚠ when a picture has no source

ok("el guardián lee los archivos (R, JS, diccionarios, CSS)",
   length(r_files) > 50L && length(json_files) == 2L && length(js_files) > 3L)
ok("el guardián ve un emoji escrito con escape en JS (par sustituto, \\u26a1, \\u{...}) y no en un comentario",
   cuenta(sin_comentarios_js(c("var a = '\\uD83D\\uDCCE 3';", "var b = '\\u26a1', c = '\\u{1F50C}';",
                                "var d = '\\u2713 \\u00e9'; // '\\uD83C\\uDF89'"))) == 3)
ok("el guardián ve un emoji escrito con escape en una cadena de R",
   local({ f <- tempfile(fileext = ".R"); writeLines('x <- "\\U0001f512 Personal"; # 🎉 en comentario no cuenta', f)
     cuenta(cadenas_r(f)) == 1 }))
ok("el guardián ve un emoji escrito como entidad HTML y deja pasar ✓ ✎ ✕ ☰ ★ ✦",
   cuenta("&#127881; hola") == 1 && cuenta("✓ ✎ ✕ ☰ ★ ✦ &#10022;") == 0)

nuevos <- conteo[conteo > 0 & !names(conteo) %in% names(PENDIENTES)]
ok(sprintf("ningún emoji fuera de los pendientes%s",
           if (length(nuevos)) paste0(" — tienen: ", paste(sprintf("%s (%d)", names(nuevos), nuevos), collapse = ", ")) else ""),
   !length(nuevos))
for (f in names(PENDIENTES)) {
  n <- conteo[f] %||% 0
  ok(sprintf("pendiente %s: %d <= %d (bajar el número al quitarlos; a 0, quitar la línea)", f, n, PENDIENTES[[f]]),
     !is.na(n) && n <= PENDIENTES[[f]])
}
ok("los correos (R/email_service.R) y los diccionarios no llevan ninguno",
   conteo["R/email_service.R"] == 0 && all(conteo[sub("^\\./", "", json_files)] == 0))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
