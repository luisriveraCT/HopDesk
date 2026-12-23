# =============================================================================
# tests/test_t136_word_fuente.R
# T136 (TEMA 4b, point 2): the Flujo's Word writes Calibri, from one constant
# (.CF_WORD_FUENTE). It wrote 'Yoxall', a face installed on one PC only:
# everyone else saw whatever Word put instead.
#   W  the .docx built from the Flujo fixture: every w:rFonts of
#      word/document.xml names Calibri (or nothing, inheriting it)
#   G  guardian: no "Yoxall" in R/'s code (comments may tell the story); the
#      Word's font.family / fontname always the constant
# Run from the repo root: Rscript tests/test_t136_word_fuente.R
# =============================================================================
suppressPackageStartupMessages({ library(testthat); library(shiny); library(dplyr); library(tibble) })
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
source("R/monedas.R"); source("R/i18n.R")
assign(".i18n_dir", file.path(getwd(), "www", "i18n"), envir = globalenv())
for (e in parse("R/ui_components.R", keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("montos_por_moneda"))) eval(e, globalenv())
cargar <- function(archivo, nombres) for (e in parse(archivo, keep.source = FALSE))
  if (is.call(e) && as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres)
    eval(e, envir = globalenv())
cargar("R/persistence.R", "tag_label")
source("R/zona.R")
cargar("R/data_pipeline.R", c("etiquetas_por_factura", ".etiquetas_doc_unica", ".politica_doc", ".politica_doc_unica"))
for (f in c("R/tema_registro.R", "R/catalogo_mercado.R", "R/fx_banxico.R", "R/fx_tipos.R", "R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R",
            "R/hd_table.R", "R/cashflow_export_module.R")) suppressMessages(source(f))
source("tests/helpers/flujo_datos_prueba.R")
LUNES <- as.Date("2026-11-30")
D <- flujo_datos_prueba(LUNES)
ED <- build_cashflow_export_data(D$df, D$tags, D$empresas, LUNES, LUNES + 6L, "auto", "separate", "MXN", c())

test_that("W: the Flujo's Word names only Calibri", {
  skip_if_not(requireNamespace("officer", quietly = TRUE) && requireNamespace("flextable", quietly = TRUE))
  expect_identical(.CF_WORD_FUENTE, "Calibri")
  docx <- tempfile(fileext = ".docx")
  antes <- flextable::get_flextable_defaults()[c("font.family", "hansi.family", "eastasia.family", "cs.family")]
  print(generate_cashflow_word_doc(ED, "NG", "Networks Group", "Sin IC", "prueba"), target = docx)
  # flextable's defaults are global: the Word puts them back as they were.
  expect_identical(flextable::get_flextable_defaults()[names(antes)], antes)
  dir <- tempfile(); utils::unzip(docx, exdir = dir)
  xml <- paste(readLines(file.path(dir, "word", "document.xml"), warn = FALSE, encoding = "UTF-8"), collapse = "")
  fuentes <- unique(unlist(regmatches(xml, gregexpr('w:(ascii|hAnsi|cs|eastAsia)="[^"]*"', xml))))
  fuentes <- unique(sub('.*="([^"]*)"', "\\1", fuentes))
  expect_true(length(fuentes) > 0L)
  expect_identical(fuentes, "Calibri", info = paste(fuentes, collapse = ", "))
  expect_false(grepl("Yoxall", xml, fixed = TRUE))
})

test_that("G: no Yoxall in R/'s code; the Word's faces go through the constant", {
  for (f in list.files("R", pattern = "[.]R$", recursive = TRUE, full.names = TRUE)) {
    codigo <- sub("#.*$", "", readLines(f, warn = FALSE, encoding = "UTF-8"))
    expect_false(any(grepl("Yoxall", codigo, fixed = TRUE)), info = f)
  }
  src <- readLines("R/cashflow_export_module.R", warn = FALSE, encoding = "UTF-8")
  word <- src[seq(grep("^# ── Stage 3: Word document generation", src), grep("^generate_cashflow_html_doc <- function", src))]
  literales <- grep('(font\\.family|fontname) = "', word, value = TRUE)
  expect_length(literales, 0L)
  expect_gte(sum(grepl(".CF_WORD_FUENTE", word, fixed = TRUE)), 19L)
})
