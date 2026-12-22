# =============================================================================
# scripts/generar_navidad_svg.R
# Draws Navidad's illustrations for Panorama's header (the «Bosque y nieve»
# band Luis chose on 2026-12-21) as three static SVG files in www/navidad/:
#   esferas.svg  baubles hanging from the top at different lengths, two stars
#   pinos.svg    a tile of clean, filled pine silhouettes (repeat-x at the foot)
#   cielo.svg    a tile of small gold stars (repeat)
#   rombos.svg   the top bar's texture: a fine diamond lattice in shadow only
#                (black at low opacity, so the white text only gains contrast)
#                with a gold point where the diamonds meet
# The snow is not here: it is CSS (www/hd_temporada.css), so it can stop under
# prefers-reduced-motion. Run from the repo root:
#   Rscript --vanilla scripts/generar_navidad_svg.R
# =============================================================================

dir.create("www/navidad", showWarnings = FALSE)
f <- function(x) formatC(x, format = "f", digits = 1)

# The palette of the drawing (the theme's own roles live in R/tema_registro.R;
# these are the illustration's shades, the same as the approved sheet).
ROJO   <- c("#F26B6B", "#B4202A", "#5E0D13")
ORO    <- c("#FFF1B8", "#E2B33C", "#8A6414")
BLANCO <- c("#FFFFFF", "#EDE7DC", "#B9AE9C")
CAP    <- c("#8A6414", "#F6DA7A", "#8A6414")
HILO   <- "#E2B33C"
ESTRELLA <- "#F6CF57"
PINO   <- c("#0F2E20", "#1A4A33")

grad <- function(id, c3) sprintf(
  '<radialGradient id="%s" cx="35%%" cy="30%%" r="75%%"><stop offset="0" stop-color="%s"/><stop offset=".45" stop-color="%s"/><stop offset="1" stop-color="%s"/></radialGradient>',
  id, c3[1], c3[2], c3[3])

estrella <- function(x, y, s, color) sprintf(
  '<path fill="%s" d="M%s %s C%s %s %s %s %s %s C%s %s %s %s %s %s C%s %s %s %s %s %s C%s %s %s %s %s %sZ"/>',
  color, f(x), f(y - s),
  f(x + s * .05), f(y - s * .3), f(x + s * .3), f(y - s * .05), f(x + s), f(y),
  f(x + s * .3), f(y + s * .05), f(x + s * .05), f(y + s * .3), f(x), f(y + s),
  f(x - s * .05), f(y + s * .3), f(x - s * .3), f(y + s * .05), f(x - s), f(y),
  f(x - s * .3), f(y - s * .05), f(x - s * .05), f(y - s * .3), f(x), f(y - s))

esfera <- function(x, y, r, id, blanca = FALSE) {
  cap_h <- r * .38; cap_w <- r * .56
  c(sprintf('<line x1="%s" y1="0" x2="%s" y2="%s" stroke="%s" stroke-width="1.2" stroke-opacity=".85"/>',
            f(x), f(x), f(y - r - cap_h * .6), HILO),
    sprintf('<rect x="%s" y="%s" width="%s" height="%s" rx="2" fill="url(#cap)"/>',
            f(x - cap_w / 2), f(y - r - cap_h * .85), f(cap_w), f(cap_h)),
    sprintf('<circle cx="%s" cy="%s" r="%s" fill="url(#%s)"/>', f(x), f(y), f(r), id),
    if (!blanca) sprintf('<path d="M%s %s Q%s %s %s %s" stroke="#FFFFFF" stroke-opacity=".35" stroke-width="%s" fill="none"/>',
                         f(x - r), f(y + r * .1), f(x), f(y + r * .45), f(x + r), f(y + r * .1), f(r * .09)),
    sprintf('<ellipse cx="%s" cy="%s" rx="%s" ry="%s" fill="#FFFFFF" fill-opacity=".55" transform="rotate(-30 %s %s)"/>',
            f(x - r * .35), f(y - r * .38), f(r * .22), f(r * .13), f(x - r * .35), f(y - r * .38)))
}

# ── esferas.svg: 600 x 200; the band scales it to its own height ─────────────
cuelga <- list(c(40, 70, "oro", 15), c(110, 125, "rojo", 21), c(180, 55, "blanco", 14),
               c(250, 108, "oro", 19), c(325, 145, "rojo", 25), c(400, 80, "blanco", 16),
               c(470, 128, "oro", 22), c(540, 62, "rojo", 17))
cuerpo <- unlist(lapply(cuelga, function(e)
  esfera(as.numeric(e[1]), as.numeric(e[2]), as.numeric(e[4]), e[3], e[3] == "blanco")))
svg_esferas <- c(
  '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 600 200" width="600" height="200">',
  '<defs>', grad("rojo", ROJO), grad("oro", ORO), grad("blanco", BLANCO),
  sprintf('<linearGradient id="cap" x1="0" x2="1"><stop offset="0" stop-color="%s"/><stop offset=".5" stop-color="%s"/><stop offset="1" stop-color="%s"/></linearGradient>', CAP[1], CAP[2], CAP[3]),
  '</defs>',
  estrella(585, 30, 13, ESTRELLA), estrella(12, 150, 8, ESTRELLA),
  cuerpo, '</svg>')
writeLines(svg_esferas, "www/navidad/esferas.svg", useBytes = TRUE)

# ── pinos.svg: a 420 x 80 tile, two rows of filled silhouettes ──────────────
pino <- function(x, h, color, base = 80) {
  w <- h * .55
  sprintf('<path fill="%s" d="M%s %s L%s %s L%s %s L%s %s L%s %s L%s %s L%s %s L%s %s L%s %s L%s %s L%s %sZ"/>', color,
          f(x), f(base - h),
          f(x + w * .5), f(base - h * .55), f(x + w * .3), f(base - h * .55),
          f(x + w * .62), f(base - h * .15), f(x + w * .35), f(base - h * .15),
          f(x + w * .7), f(base), f(x - w * .7), f(base),
          f(x - w * .35), f(base - h * .15), f(x - w * .62), f(base - h * .15),
          f(x - w * .3), f(base - h * .55), f(x - w * .5), f(base - h * .55))
}
atras    <- list(c(20, 52), c(95, 62), c(170, 46), c(250, 66), c(330, 50), c(396, 56))
adelante <- list(c(55, 70), c(135, 56), c(210, 76), c(290, 60), c(370, 72))
svg_pinos <- c(
  '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 420 80" width="420" height="80">',
  vapply(atras,    function(p) pino(p[1], p[2], PINO[2]), ""),
  vapply(adelante, function(p) pino(p[1], p[2], PINO[1]), ""),
  '</svg>')
writeLines(svg_pinos, "www/navidad/pinos.svg", useBytes = TRUE)

# ── cielo.svg: a 300 x 160 tile of small gold stars ──────────────────────────
set.seed(20261224)
n <- 18
pts <- data.frame(x = runif(n, 4, 296), y = runif(n, 4, 156), r = runif(n, .5, 1.6), o = runif(n, .35, .8))
svg_cielo <- c(
  '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 300 160" width="300" height="160">',
  sprintf('<circle cx="%s" cy="%s" r="%s" fill="%s" fill-opacity="%s"/>', f(pts$x), f(pts$y), f(pts$r), ESTRELLA, formatC(pts$o, digits = 2, format = "f")),
  estrella(240, 40, 4, ESTRELLA),
  '</svg>')
writeLines(svg_cielo, "www/navidad/cielo.svg", useBytes = TRUE)
# ── rombos.svg: a 28 x 36 tile of the bar's texture ─────────────────────────
svg_rombos <- c(
  '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 28 36" width="28" height="36">',
  '<path d="M14 0 L28 18 L14 36 L0 18Z" fill="#000000" fill-opacity=".10"/>',
  '<path d="M14 0 L28 18 L14 36 L0 18Z" fill="none" stroke="#000000" stroke-opacity=".22" stroke-width=".8"/>',
  sprintf('<circle cx="%s" cy="%s" r=".9" fill="%s" fill-opacity=".55"/>', c(14, 28, 14, 0), c(0, 18, 36, 18), ESTRELLA),
  '</svg>')
writeLines(svg_rombos, "www/navidad/rombos.svg", useBytes = TRUE)
cat("Escrito: www/navidad/esferas.svg, pinos.svg, cielo.svg, rombos.svg\n")
