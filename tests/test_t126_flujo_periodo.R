# =============================================================================
# tests/test_t126_flujo_periodo.R
# T126: Calendario > Flujo de caja > Exportar > PDF answered HTTP 500 "Error
# al procesar los datos." on Monday 30/11 in dev. Not a date bug: the default
# week (30/11-06/12) had no row in dev's SAP snapshot (from 25/09), and
# build_cashflow_export_data()'s NULL for an empty period reached the Word
# and PDF handlers as that error. Now:
#   P   .cf_periodo_tiene_filas(): the builder's own filter (companies, dates);
#       overdue rows before the period do not count -- the export has no
#       "Dia 0" column (only the preview has it).
#   A   .cf_parar_si_periodo_vacio(): an empty period tells the user
#       ("Sin datos para el periodo seleccionado ...") and stops with the same
#       words; a period with rows passes without a word.
#   H   both handlers (Word, PDF) ask it before building; "Error al procesar
#       los datos" stays for a real failure only.
#   M   date matrix (month end, February, leap year, new year): the builder
#       gives data exactly when the check says the period has rows.
#   E   weekly labels across two months name both: "30 nov - 06 dic".
#   R   with the clock (tests/helpers/reloj_simulado.R): rows like dev's (in
#       23-29/11 only); the default week has them on 28/11, not on 30/11.
# Run from the repo root: Rscript tests/test_t126_flujo_periodo.R
# =============================================================================
suppressPackageStartupMessages({ library(testthat); library(shiny); library(dplyr); library(tibble) })
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
cargar <- function(archivo, nombres) for (e in parse(archivo, keep.source = FALSE))
  if (is.call(e) && as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres)
    eval(e, envir = globalenv())
cargar("R/persistence.R", "tag_label")
source("R/zona.R")
cargar("R/data_pipeline.R", c("etiquetas_por_factura", ".etiquetas_doc_unica", ".politica_doc", ".politica_doc_unica"))
for (f in c("R/i18n.R", "R/monedas.R", "R/catalogo_mercado.R", "R/fx_banxico.R", "R/fx_tipos.R", "R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R", "R/hd_table.R",
            "R/cashflow_export_module.R", "R/cashflow_preview_module.R")) source(f)
assign(".i18n_dir", file.path(getwd(), "www", "i18n"), envir = globalenv())
source("tests/helpers/flujo_datos_prueba.R")

LUNES <- as.Date("2026-11-30")
D <- flujo_datos_prueba(LUNES)
datos <- function(desde, hasta, d = D) build_cashflow_export_data(d$df, d$tags, d$empresas, desde, hasta)

test_that("P: the period has rows only with a selected company's row inside its dates", {
  expect_true(.cf_periodo_tiene_filas(D$df, D$empresas, LUNES, LUNES + 6L))
  # Only rows after it (lunes + 7 is "FUERA DESPUES") or before it: empty.
  expect_false(.cf_periodo_tiene_filas(D$df, D$empresas, LUNES + 8L, LUNES + 14L))
  # Overdue only (rows before the period, as "FUERA ANTES"): empty -- the
  # export has no Dia 0 column. The same row inside its own day counts.
  expect_true(.cf_periodo_tiene_filas(D$df, D$empresas, LUNES - 1L, LUNES - 1L))
  expect_false(.cf_periodo_tiene_filas(D$df[D$df$FechaEff < LUNES, ], D$empresas, LUNES, LUNES + 6L))
  # Another company's row in the week does not count.
  expect_false(.cf_periodo_tiene_filas(D$df[D$df$Empresa == "OTRA SA", ], D$empresas, LUNES, LUNES + 6L))
  expect_false(.cf_periodo_tiene_filas(NULL, D$empresas, LUNES, LUNES + 6L))
  expect_false(.cf_periodo_tiene_filas(D$df, D$empresas, LUNES + 6L, LUNES))      # reversed
  expect_false(.cf_periodo_tiene_filas(D$df, D$empresas, NA, LUNES))
})

avisos <- list()
assign("showNotification", function(ui, ..., type = "default") {
  avisos[[length(avisos) + 1L]] <<- list(texto = as.character(ui), tipo = type); invisible("id")
}, envir = globalenv())

test_that("A: an empty period warns and stops with the same words; one with rows says nothing", {
  avisos <<- list()
  expect_true(.cf_parar_si_periodo_vacio(D$df, D$empresas, LUNES, LUNES + 6L))
  expect_length(avisos, 0L)
  err <- tryCatch(.cf_parar_si_periodo_vacio(D$df, D$empresas, LUNES + 8L, LUNES + 14L), error = function(e) e)
  expect_s3_class(err, "error")
  esperado <- "Sin datos para el período seleccionado (2026-12-08 – 2026-12-14)."
  expect_identical(conditionMessage(err), esperado)
  expect_length(avisos, 1L)
  expect_identical(avisos[[1]]$texto, esperado)
  expect_identical(avisos[[1]]$tipo, "warning")
  expect_false(grepl("procesar", conditionMessage(err)))
})

test_that("H: the Word and PDF handlers check the period before building, and keep the real-error stop", {
  src <- readLines("R/cashflow_export_module.R", encoding = "UTF-8", warn = FALSE)
  for (h in c("output$btn_export_word <- downloadHandler", "output$btn_export_pdf <- downloadHandler")) {
    i <- grep(h, src, fixed = TRUE)
    expect_length(i, 1L)
    resto <- src[i:length(src)]
    chequeo  <- grep(".cf_parar_si_periodo_vacio(combined_df, emp_sel, date_from, date_to)", resto, fixed = TRUE)[1]
    construir <- grep("build_cashflow_export_data(", resto, fixed = TRUE)[1]
    error_real <- grep('stop("Error al procesar los datos.")', resto, fixed = TRUE)[1]
    expect_false(is.na(chequeo), info = h)
    expect_true(chequeo < construir, info = h)
    expect_true(construir < error_real, info = h)
  }
})

test_that("M: month end, February, leap year and new year -- data exactly when the period has rows", {
  for (l in c("2026-11-23", "2026-11-30", "2026-12-28", "2027-02-22", "2028-02-28", "2026-10-26", "2027-12-27")) {
    d <- flujo_datos_prueba(as.Date(l)); lu <- as.Date(l)
    for (r in list(c(0, 6), c(0, 13), c(0, 20), c(1, 1), c(8, 14), c(-3, -1), c(-6, 30))) {
      desde <- lu + r[1]; hasta <- lu + r[2]
      ed <- datos(desde, hasta, d)
      tiene <- .cf_periodo_tiene_filas(d$df, d$empresas, desde, hasta)
      expect_identical(!is.null(ed), tiene, info = paste(l, r[1], r[2]))
      if (!is.null(ed)) {
        n <- as.integer(hasta - desde) + 1L
        expect_identical(length(ed$bucket_labels), length(ed$all_buckets), info = paste(l, r[1], r[2]))
        expect_false(anyNA(ed$bucket_labels), info = paste(l, r[1], r[2]))
        if (n <= 14L) expect_identical(length(ed$bucket_labels), n, info = paste(l, r[1], r[2]))
      }
    }
  }
})

test_that("E: weekly labels name both months across two, one within one (es, en)", {
  sem <- as.Date(c("2026-11-23", "2026-11-30", "2026-12-28", "2027-02-22", "2028-02-28", "2028-02-21"))
  expect_identical(.bucket_labels(sem, "weekly"),
                   c("23–29 nov", "30 nov – 06 dic", "28 dic – 03 ene", "22–28 feb", "28 feb – 05 mar", "21–27 feb"))
  expect_identical(.bucket_labels(as.Date("2026-11-30"), "weekly", idioma = "en"), "30 Nov – 06 Dec")
  # Daily labels unchanged.
  expect_identical(.bucket_labels(as.Date(c("2026-11-30", "2026-12-01")), "daily"), c("L 30 nov", "M 01 dic"))
  # The preview's range button already writes it this way: the same text.
  ed <- datos(LUNES, LUNES + 20L)
  expect_identical(ed$bucket_labels[1], "30 nov – 06 dic")
})

test_that("R: dev-like rows (in 23-29/11 only) -- the default week has them on 28/11, not on 30/11", {
  hoy <- hoy_usuario(session = NULL)
  desde <- .cf_default_from(); hasta <- .cf_default_to()
  dev <- tibble::tibble(Tipo = "AR", Parte = "CLIENTE DEV", Empresa = "NETWORKS TRANS", Moneda = "MXN",
                        FechaEff = as.Date(c("2026-11-24", "2026-11-26")), `Saldo vencido` = c(10, 20),
                        source = "sap", Documento = c("D1", "D2"))
  esperado <- desde == as.Date("2026-11-23")
  expect_identical(.cf_periodo_tiene_filas(dev, "NETWORKS TRANS", desde, hasta), esperado)
  expect_identical(!is.null(build_cashflow_export_data(dev, NULL, "NETWORKS TRANS", desde, hasta)), esperado)
  cat(sprintf("  [R] hoy=%s semana=%s..%s filas=%s\n", hoy, desde, hasta, esperado))
})
