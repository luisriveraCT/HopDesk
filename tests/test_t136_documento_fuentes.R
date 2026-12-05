# =============================================================================
# tests/test_t136_documento_fuentes.R
# T136 (TEMA 4b, point 1): the PDFs Chrome prints on the server write the
# app's text face, Lato, embedded from www/fonts -- never a web font. The
# financial report used to @import Inter from fonts.googleapis.com (no network
# or a slow answer: Linux's generic sans), the Flujo named 'Yoxall' (installed
# on one PC only), Actividad and Archivos de pago named Arial (not on Linux).
#   F  documento_fuentes_css(): three @font-face (400, 700, 400 italic), each a
#      real woff2 ("wOF2"); without the files, "" and silent (the avisos job loads it)
#   D  .cf_css(): the Flujo PDF's CSS carries them
#   G  guardian: the five document builders call documento_fuentes_css() and
#      name Lato; no @import / url(http...) / fonts.googleapis in R/ outside
#      the mail (R/avisos_correos.R: a mail client loads its own fonts); no
#      Inter or Arial left as a document face
# Run from the repo root: Rscript tests/test_t136_documento_fuentes.R
# =============================================================================
suppressPackageStartupMessages({ library(testthat); library(shiny); library(dplyr) })
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
for (f in c("R/i18n.R", "R/monedas.R", "R/tema_registro.R")) source(f)
assign(".i18n_dir", file.path(getwd(), "www", "i18n"), envir = globalenv())

test_that("F: three embedded Lato faces, real woff2, the same each time; no files -> fallback only", {
  css <- documento_fuentes_css()
  caras <- regmatches(css, gregexpr("@font-face\\{[^}]*\\}", css))[[1]]
  expect_length(caras, 3L)
  expect_true(all(grepl("font-family:'Lato'", caras, fixed = TRUE)))
  expect_setequal(sub(".*font-weight:([0-9]+).*", "\\1", caras), c("400", "700", "400"))
  expect_identical(sum(grepl("font-style:italic", caras, fixed = TRUE)), 1L)
  b64 <- sub(".*base64,([A-Za-z0-9+/=]+)\\).*", "\\1", caras)
  for (x in b64) expect_identical(rawToChar(jsonlite::base64_dec(x)[1:4]), "wOF2")
  expect_false(grepl("http", css, fixed = TRUE))
  expect_identical(documento_fuentes_css(), css)                     # the same text each time
  vacio <- tempfile(); dir.create(vacio)
  expect_silent(r <- documento_fuentes_css(vacio))
  expect_identical(r, "")
})

test_that("F2: the three files are the latin cuts, each under 30 KB, with their licence noted", {
  for (a in c("lato-400-latin.woff2", "lato-700-latin.woff2", "lato-400-italic-latin.woff2")) {
    p <- file.path("www", "fonts", a)
    expect_true(file.exists(p), info = a)
    expect_lt(file.size(p), 30 * 1024)
  }
  leeme <- paste(readLines("www/fonts/LEEME.md", encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_true(grepl("lato-400-latin.woff2", leeme, fixed = TRUE))
  expect_true(grepl("Lato", leeme) && grepl("Open Font License", leeme, fixed = TRUE))
})

test_that("D: the Flujo PDF's CSS carries the embedded faces and names Lato", {
  source("R/cashflow_export_module.R")
  css <- .cf_css(.cf_doc_colores())
  expect_identical(lengths(regmatches(css, gregexpr("@font-face", css, fixed = TRUE))), 3L)
  expect_true(grepl("font-family: 'Lato', system-ui, sans-serif", css, fixed = TRUE))
  expect_false(grepl("Yoxall", css, fixed = TRUE))
})

leer <- function(p) paste(readLines(p, encoding = "UTF-8", warn = FALSE), collapse = "\n")
cuerpo_de <- function(src, nombre) {
  i <- regexpr(paste0("\n", nombre, " <- function"), src, fixed = TRUE)
  if (i < 0) return(NA_character_)
  resto <- substring(src, i + 1L)
  j <- regexpr("\n[.A-Za-z_][.A-Za-z0-9_]* <- ", resto)   # the next top-level assignment
  if (j > 0) substr(resto, 1L, j) else resto
}

test_that("G: every PDF builder embeds the faces and names Lato", {
  constructores <- list(
    c("R/reporte_module.R", ".build_report_html"),
    c("R/cashflow_export_module.R", ".cf_css"),
    c("R/audit_log_viewer_module.R", "generate_audit_log_html_doc"),
    c("R/pagos_audit_viewer_module.R", ".build_pago_receipt_html"),
    c("R/pagos_audit_viewer_module.R", "generate_pagos_audit_html_doc"))
  for (cn in constructores) {
    cuerpo <- cuerpo_de(leer(cn[1]), cn[2])
    expect_false(is.na(cuerpo), info = paste(cn, collapse = " "))
    expect_true(grepl("documento_fuentes_css()", cuerpo, fixed = TRUE), info = paste(cn, collapse = " "))
  }
  for (f in c("R/reporte_module.R", "R/cashflow_export_module.R", "R/audit_log_viewer_module.R", "R/pagos_audit_viewer_module.R")) {
    src <- leer(f)
    caras <- regmatches(src, gregexpr("font-family:\\s*[^;{}]+", src))[[1]]
    caras <- caras[!grepl("fp_text|monospace|\\{fuente|var\\(", caras)]
    expect_true(all(grepl("Lato", caras)), info = paste(f, paste(caras[!grepl("Lato", caras)], collapse = " | ")))
    expect_false(grepl("\"Inter\"|Arial", src), info = f)   # Yoxall (the Word): test_t136_word_fuente.R
  }
})

test_that("D2: the Flujo PDF's flextables name Lato, never the Word's Calibri nor flextable's default Arial", {
  # Found printing the real PDF (T136 Chrome): its tables carried Calibri and
  # Arial, and Chrome filled them with whatever the machine had.
  src <- leer("R/cashflow_export_module.R")
  cuerpo <- cuerpo_de(src, "generate_cashflow_html_doc")
  expect_false(is.na(cuerpo))
  expect_false(grepl(".CF_WORD_FUENTE", cuerpo, fixed = TRUE))
  expect_true(grepl("flextable::set_flextable_defaults(font.family = .CF_PDF_FUENTE", cuerpo, fixed = TRUE))
  expect_identical(lengths(regmatches(cuerpo, gregexpr("fontname = .CF_PDF_FUENTE", cuerpo, fixed = TRUE))), 4L)
  e <- new.env(); eval(parse(text = grep("^\\.CF_PDF_FUENTE <- ", strsplit(src, "\n")[[1]], value = TRUE)), envir = e)
  expect_identical(e$.CF_PDF_FUENTE, "Lato")
})

test_that("G2: no web font or remote stylesheet in R/ outside the mail", {
  for (f in setdiff(list.files("R", pattern = "[.]R$", recursive = TRUE, full.names = TRUE), "R/avisos_correos.R")) {
    src <- leer(f)
    expect_false(grepl("fonts.googleapis|@import url\\([\"']?http|url\\([\"']?https?://[^)]*\\.(woff2?|ttf|otf|css)", src), info = f)
  }
})
