# =============================================================================
# tests/test_emblema.R
# The emblem «A · Rosa» (Luis, 2026-12-18) in every use, its colour by role.
#   1 hd_emblema(): currentColor only, no hex; the simple one below 40 px; the
#     colour, the hub and a title as given;
#   2 the role `emblema` in every theme, readable on its bar (>= 3:1);
#   3 app.R: the sign-in mark and the navbar are hd_emblema(), the old
#     compass is gone; the icons in the app (tema_head), the sign-in page
#     (head_auth) and the pages above secure_app (.invite_page_shell);
#   4 the icons: www/favicon.svg is what the registry gives today; the PNGs
#     exist at their size, navy where the background shows, transparent in a
#     rounded corner;
#   5 the report: [[emblema]] in its three footers becomes the seal, painted in
#     the theme's dim text (no {{role}} left, no hex of its own).
# Fails on 4c04646f: hd_emblema() does not exist.
# Run from project root:  Rscript tests/test_emblema.R
# =============================================================================
cat("=== test_emblema ===\n\n")
suppressPackageStartupMessages({ library(shiny); library(htmltools) })
for (f in c("R/tema_registro.R", "R/tema_contraste.R")) suppressMessages(source(f, encoding = "UTF-8"))

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
sin_hex <- function(x) !grepl("#[0-9A-Fa-f]{3,8}\\b", x)

# ── 1 hd_emblema() ───────────────────────────────────────────────────────────
g <- hd_emblema(84); s <- hd_emblema(24)
ok("1a la Rosa completa y la simple: sin ningún hex", sin_hex(g) && sin_hex(s))
ok("1b se pinta con currentColor y el color va en style (por omisión, el rol emblema)",
   grepl("currentColor", g) && grepl('style="color:var(--hd-emblema)"', g, fixed = TRUE))
ok("1c a 84 px, la completa (bisel graduado y 4 puntas diagonales)",
   grepl("stroke-dasharray", g) && lengths(regmatches(g, gregexpr("rotate\\((45|135|225|315) 60 60\\)", g))) == 4L)
ok("1d a 24 px, la simple (sin graduación ni diagonales)",
   !grepl("stroke-dasharray", s) && !grepl("rotate(45 60 60)", s, fixed = TRUE))
ok("1e el norte es más largo que las otras puntas",
   grepl('d="M60 8 60 60', s, fixed = TRUE) && grepl('d="M60 16 60 60', s, fixed = TRUE))
ok("1f el centro de la completa es el fondo dado",
   grepl("fill:var(--hd-superficie)", hd_emblema(64, centro = "var(--hd-superficie)"), fixed = TRUE))
ok("1g decorativa por omisión; con título, una imagen con su nombre",
   grepl('aria-hidden="true"', s) && grepl('role="img" aria-label="Hop&quot;Desk"', hd_emblema(24, titulo = 'Hop"Desk'), fixed = TRUE))
ok("1h estilo extra, en el mismo atributo style",
   lengths(regmatches(x <- hd_emblema(11, estilo = "margin:0"), gregexpr("style=", x))) == 1L &&
   grepl('style="color:var(--hd-emblema);margin:0"', x, fixed = TRUE))

acc <- hd_emblema(64, color = "var(--hd-acceso-oro)", centro = "var(--hd-superficie)", clase = "hd-emblema-acceso")
ok("1i como la usa el acceso: sin hex, y todo color sale de var(--hd-*) o de currentColor",
   sin_hex(acc) && all(grepl("^(var\\(--hd-[a-z0-9-]+\\)|currentColor|none)$",
     sub("^(fill|stroke|color)[=:]\"?", "", regmatches(acc, gregexpr("(fill|stroke|color)(=\"|:)[^\";]+", acc))[[1]]))))

# ── 2 the role ───────────────────────────────────────────────────────────────
for (t in names(HD_TEMAS)) {
  tk <- tema_tokens(t)
  ok(sprintf("2 %s: emblema existe y se ve sobre la barra (>= 3:1)", t),
     grepl("^#[0-9A-Fa-f]{6}$", tk[["emblema"]] %||% "") &&
     tema_contraste(tk[["emblema"]], tk[["barra-fondo"]]) >= 3)
}
ok("2c el CSS generado trae --hd-emblema", any(grepl("--hd-emblema:", readLines("www/hd_temas.css", warn = FALSE), fixed = TRUE)))

# ── 3 app.R ──────────────────────────────────────────────────────────────────
app <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
cuerpo_de <- function(nombre) {
  ex <- parse(text = app, keep.source = FALSE)
  for (e in ex) if (is.call(e) && identical(as.character(e[[1]]), "<-") && identical(as.character(e[[2]]), nombre))
    return(paste(deparse(e[[3]]), collapse = "\n"))
  ""
}
marca <- cuerpo_de(".hopdesk_brandmark")
ok("3a la marca del acceso es hd_emblema() en el oro del acceso",
   grepl("hd_emblema(", marca, fixed = TRUE) && grepl("--hd-acceso-oro", marca, fixed = TRUE))
ok("3b el compás viejo ya no está en app.R",
   !grepl("crosshair|astrolabe|center diamond", app))
ui <- cuerpo_de("ui")
ok("3c la barra: hd_emblema() junto al nombre, y la pestaña sigue diciendo HopDesk",
   grepl("title = tagList(HTML(hd_emblema(", ui, fixed = TRUE) && grepl('window_title = "HopDesk"', ui, fixed = TRUE))
ok("3d la página de acceso lleva los íconos (head_auth)",
   grepl("head_auth = tagList(hd_iconos_head()", cuerpo_de("secured_ui"), fixed = TRUE))
ok("3e las páginas sobre secure_app llevan los íconos", grepl("hd_iconos_head()", cuerpo_de(".invite_page_shell"), fixed = TRUE))
cab <- htmltools::renderTags(tema_head())$head
ok("3f la app los lleva por tema_head(): svg, 32, 16 y apple-touch-icon",
   all(vapply(c('rel="icon" type="image/svg+xml" href="favicon.svg?v=', 'sizes="32x32" href="favicon-32.png?v=',
                'sizes="16x16" href="favicon-16.png?v=', 'rel="apple-touch-icon" sizes="180x180" href="apple-touch-icon.png?v='),
              function(p) grepl(p, cab, fixed = TRUE), logical(1))))

# ── 4 the icons ──────────────────────────────────────────────────────────────
ok("4a www/favicon.svg es el que da el registro hoy (vuelve a correr scripts/generar_iconos.R)",
   identical(readLines("www/favicon.svg", warn = FALSE), hd_icono_svg(32, TRUE, 0.25)))
pix <- function(f, x, y) { m <- png::readPNG(f); v <- m[y, x, ]; if (length(v) == 3) v <- c(v, 1); v }
hex_rgb <- function(h) strtoi(substring(sub("#", "", h), c(1, 3, 5), c(2, 4, 6)), 16L) / 255
navy <- hex_rgb(tema_tokens("marca")[["barra-fondo"]])
cerca <- function(a, b) all(abs(a - b) < 0.02)
for (p in list(list("www/favicon-32.png", 32L), list("www/favicon-16.png", 16L), list("www/apple-touch-icon.png", 180L))) {
  ok(sprintf("4b %s existe y mide %d px", p[[1]], p[[2]]),
     file.exists(p[[1]]) && identical(dim(png::readPNG(p[[1]]))[1:2], c(p[[2]], p[[2]])))
}
ok("4c favicon-32: marino junto al borde, transparente en la esquina redondeada",
   cerca(pix("www/favicon-32.png", 2, 16)[1:3], navy) && pix("www/favicon-32.png", 1, 1)[4] < 0.1)
ok("4d apple-touch-icon: cuadrado y marino hasta la esquina (iOS lo redondea)",
   cerca(pix("www/apple-touch-icon.png", 1, 1)[1:3], navy) && pix("www/apple-touch-icon.png", 1, 1)[4] > 0.99)
ok("4e el ícono tiene el oro del emblema en algún pixel",
   { m <- png::readPNG("www/apple-touch-icon.png"); oro <- hex_rgb(tema_tokens("marca")[["emblema"]])
     any(abs(m[, , 1] - oro[1]) < 0.02 & abs(m[, , 2] - oro[2]) < 0.02 & abs(m[, , 3] - oro[3]) < 0.02) })

# ── 5 the report ─────────────────────────────────────────────────────────────
rpt <- readLines("R/reporte_module.R", warn = FALSE, encoding = "UTF-8")
ok("5a el sello está en los tres pies del reporte", sum(grepl("[[emblema]]</span>", rpt, fixed = TRUE)) == 3L)
env <- new.env(); env$hd_emblema <- hd_emblema
ex <- parse(text = rpt, keep.source = FALSE)
for (e in ex) if (is.call(e) && identical(as.character(e[[1]]), "<-") &&
                  as.character(e[[2]]) %in% c(".RPT_ICONOS", ".rpt_icono", ".rpt_iconos", ".rpt_sello")) eval(e, env)
pie <- env$.rpt_iconos("<span>1 [[emblema]]</span>")
pintado <- tema_pintar(pie, "marca")
ok("5b [[emblema]] se vuelve la Rosa simple, en el rol texto-tenue",
   !grepl("[[emblema]]", pie, fixed = TRUE) && grepl("{{texto-tenue}}", pie, fixed = TRUE) && !grepl("stroke-dasharray", pie))
ok("5c pintado con el tema: el hex de texto-tenue y ningún {{rol}} suelto",
   grepl(tema_tokens("marca")[["texto-tenue"]], pintado, fixed = TRUE) && !grepl("{{", pintado, fixed = TRUE))

cat(sprintf("\n%d passed, %d failed\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
