# =============================================================================
# tests/test_req_interruptores.R
# PENDIENTES 2026-12-21 (espacio y finura, Requisiciones, dueño E):
#   (1) «Sólo mías» and «Ocultar pagadas» no longer float in the button row:
#       requisicionesUI writes them once in .hdreq-interruptores, tied to the
#       list's hd_table container (data-hdreq-tabla = req-t-hdt), and
#       www/requisiciones_barra.js puts that same node in the filter row,
#       before the counter, after every full render; hidden until it is there.
#   (2) The last emoji of the app, the ⚠ of a picture with no source, is
#       hd_icono("triangle-exclamation", "ambar") with a title from the
#       dictionary; test_sin_emojis has no pending file left.
# The browser side: tests/test_req_interruptores_chromote.R.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_req_interruptores.R
# Counter-test: put the switches back in .hdreq-barra-der, or "⚠" back in
# the gallery: it fails.
# =============================================================================
cat("=== test_req_interruptores ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
leer <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

Sys.setenv(REQ_NIVEL = "", REQ_USUARIO = "", HD_ARRANQUE_NULL = "", REQ_FALLA_LECTURA = "", REQ_OVERRIDES = "",
           REQ_ABRIR_PROVISION = "", REQ_VACIO = "", REQ_APROBACION = "", REQ_AUTO = "")
invisible(suppressMessages(source("tests/helpers/requisiciones_fixture_app.R")$value))

# ── (1) the switches ─────────────────────────────────────────────────────────
pag <- htmltools::renderTags(requisicionesUI("req"))
ui <- xml2::read_html(paste0("<html><head>", pag$head, "</head><body>", pag$html, "</body></html>"))
nodo <- function(xp) xml2::xml_find_all(ui, xp)
caja <- nodo("//div[contains(concat(' ', @class, ' '), ' hdreq-interruptores ')]")
ok("one .hdreq-interruptores, tied to the list's hd_table container (req-t-hdt)",
   length(caja) == 1L && identical(xml2::xml_attr(caja, "data-hdreq-tabla"), "req-t-hdt") &&
     length(nodo("//div[@id='req-t-hdt']")) == 1L)
ok("both switches live in it, and only there",
   length(xml2::xml_find_all(caja, ".//input[@id='req-solo_mias']")) == 1L &&
     length(xml2::xml_find_all(caja, ".//input[@id='req-ocultar_pagadas']")) == 1L &&
     length(nodo("//input[@id='req-solo_mias' or @id='req-ocultar_pagadas']")) == 2L)
ok("the button row keeps only the Papelera (no switch floats there)",
   length(nodo("//div[contains(@class,'hdreq-barra-der')]//input")) == 0L &&
     length(nodo("//div[contains(@class,'hdreq-barra-der')]//*[@id='req-boton_papelera']")) == 1L)
ok("their labels come from the dictionary (ES)",
   grepl(tr("requisiciones.solo_mias"), as.character(caja), fixed = TRUE) &&
     grepl(tr("requisiciones.ocultar_pagadas"), as.character(caja), fixed = TRUE))
ok("the page loads www/requisiciones_barra.js once",
   length(nodo("//script[starts-with(@src,'requisiciones_barra.js')]")) == 1L)

js <- leer("www/requisiciones_barra.js")
ok("the JS puts the same node back before the counter after each render (MutationObserver on the container)",
   grepl("new MutationObserver", js, fixed = TRUE) && grepl("childList: true", js, fixed = TRUE) &&
     grepl("insertBefore(el, barra.querySelector(':scope > .hdt-contador'))", js, fixed = TRUE) &&
     !grepl("cloneNode", js, fixed = TRUE))
css <- leer("www/requisiciones.css")
ok("CSS: hidden until in the filter row; there, inline and without the 300 px of a Shiny input",
   grepl(".hdreq-interruptores { display: none; }", css, fixed = TRUE) &&
     grepl(".hdt-barra > .hdreq-interruptores { display: inline-flex;", css, fixed = TRUE) &&
     grepl(".hdreq-interruptores .shiny-input-container { width: auto;", css, fixed = TRUE))

# ── (2) the last emoji ───────────────────────────────────────────────────────
pd <- utils::getParseData(parse("R/requisiciones_module.R", keep.source = TRUE, encoding = "UTF-8"))
cadenas <- vapply(pd$text[pd$token == "STR_CONST"], function(t) eval(parse(text = t, encoding = "UTF-8")), "")
ok("no ⚠ left in any string of R/requisiciones_module.R", !any(grepl("\u26a0", cadenas, fixed = TRUE)))
mod <- leer("R/requisiciones_module.R")
ok("a picture with no source shows hd_icono('triangle-exclamation', 'ambar') with a title and a label from the dictionary",
   grepl('hd_icono("triangle-exclamation", "ambar")', mod, fixed = TRUE) &&
     grepl('title = tr("requisiciones.evidencia.sin_vista")', mod, fixed = TRUE) &&
     grepl('`aria-label` = tr("requisiciones.evidencia.sin_vista")', mod, fixed = TRUE))
es <- jsonlite::fromJSON("www/i18n/es.json"); en <- jsonlite::fromJSON("www/i18n/en.json")
ok("requisiciones.evidencia.sin_vista in ES and EN",
   identical(es[["requisiciones.evidencia.sin_vista"]], "No se pudo mostrar la imagen") &&
     identical(en[["requisiciones.evidencia.sin_vista"]], "The image could not be shown"))
ok("the icon renders as Font Awesome with the amber class",
   grepl("hd-ic-ambar", as.character(hd_icono("triangle-exclamation", "ambar")), fixed = TRUE))
emo <- leer("tests/test_sin_emojis.R")
ok("test_sin_emojis has no pending file left (the ratchet is at 0)",
   grepl("PENDIENTES <- c()", emo, fixed = TRUE) && !grepl("requisiciones_module.R\" = ", emo, fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
