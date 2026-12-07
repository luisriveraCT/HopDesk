# =============================================================================
# tests/test_t155_revisiones.R  (T155)
# Revisiones in the Panorama: observation notes for HopDesk staff and dev.
#   D  data: add, resolve, no file yet = no rows, a failed read = a warning
#      (never an empty list), an unknown id fails without writing
#   V  who sees them: staff tiers and the TI tier; every other tier, an empty
#      or unknown one: no (fail-closed)
#   T  the card: "N abiertas", the resolved ones folded, the button only on
#      open ones, the read error as a warning
#   S  the Panorama (testServer): staff and dev get the card; a client tier
#      gets nothing and nothing is read
# Run from the project root:  Rscript tests/test_t155_revisiones.R
# =============================================================================
suppressPackageStartupMessages({ library(testthat); library(shiny); library(dplyr) })
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("tests/helpers/s3_memoria.R")   # persistence.R with an in-memory S3
Sys.setenv(CLIENT_ID = "cliente_t155")
for (f in c("R/i18n.R", "R/monedas.R", "R/ui_components.R", "R/tier_registry.R", "R/permisos.R", "R/avisos.R",
            "R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R", "R/hd_table.R", "R/avisos_alertas_module.R",
            "R/agenda_filas.R", "R/panorama_datos.R", "R/panorama_publicar_module.R", "R/panorama_module.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
assign(".i18n_dir", file.path(getwd(), "www", "i18n"), envir = globalenv())
CID <- "cliente_t155"
llave <- paste0(CID, "/", REV_KEYS$revisiones)

test_that("D: add, resolve; no file yet = ok with no rows; an unknown id fails without writing", {
  d0 <- load_revisiones(CID)
  expect_true(d0$ok); expect_equal(nrow(d0$tabla), 0L)
  a <- revisiones_agregar(CID, "NCS: ajustes grandes", "linea 1\nlinea 2", "Analítica · ER", "Contabilidad", "Coordinador (Claude)")
  b <- revisiones_agregar(CID, "Cuenta sin movimientos", "", "Bancos", "Tesorería", "Coordinador (Claude)")
  d1 <- load_revisiones(CID)
  expect_true(d1$ok); expect_equal(nrow(d1$tabla), 2L)
  expect_setequal(d1$tabla$estado, "abierta")
  revisiones_resolver(CID, b, quien = "soporte")
  d2 <- load_revisiones(CID)
  expect_equal(d2$tabla$estado[d2$tabla$id == b], "resuelta")
  expect_equal(d2$tabla$estado[d2$tabla$id == a], "abierta")
  n <- .mem_escrituras
  expect_error(revisiones_resolver(CID, "no-existe"))
  expect_equal(.mem_escrituras, n)   # nothing written
})

test_that("D: a failed read is a warning, never an empty list", {
  assign(".mem_falla", c(.mem_falla, llave), envir = globalenv())
  d <- load_revisiones(CID)
  expect_false(d$ok); expect_true(nzchar(d$error)); expect_null(d$tabla)
  html <- as.character(revisiones_tarjeta(d, ns = shiny::NS("pan")))
  expect_true(grepl(tr("panorama.revisiones.error_lectura"), html, fixed = TRUE))
  assign(".mem_falla", setdiff(.mem_falla, llave), envir = globalenv())
})

test_that("V: staff tiers and the TI tier only; anything else, empty or unknown: no", {
  for (t in niveles_todos()) expect_identical(revisiones_visible(t), is_staff_tier(t) || nivel_es_ti(t), info = t)
  expect_true(revisiones_visible(nivel_ti()))
  expect_true(all(vapply(niveles_staff(), revisiones_visible, logical(1))))
  otros <- setdiff(niveles_cliente(), nivel_ti())
  expect_true(length(otros) > 0L)
  expect_false(any(vapply(otros, revisiones_visible, logical(1))))
  for (x in list(NULL, "", NA_character_, "no-existe", character(0))) expect_false(revisiones_visible(x))
})

test_that("T: the card -- N open, the resolved ones folded, the button only on open ones", {
  d <- load_revisiones(CID)
  html <- as.character(revisiones_tarjeta(d, ns = shiny::NS("pan")))
  expect_true(grepl(tr("panorama.revisiones.titulo_n", n = "1"), html, fixed = TRUE))
  expect_true(grepl(tr("panorama.revisiones.resueltas", n = "1"), html, fixed = TRUE))
  expect_equal(lengths(regmatches(html, gregexpr("pan-rev_resolver", html, fixed = TRUE))), 1L)
  expect_true(grepl("Analítica · ER", html, fixed = TRUE) && grepl("Para Contabilidad", html, fixed = TRUE))
  # resolved ones live inside the folded block, after the open ones
  expect_true(regexpr("pan-revisiones-resueltas", html) > regexpr("NCS: ajustes grandes", html))
})

usr <- function(u, t) list(username = u, tier = t)
panel <- function(tier, staff) {
  shared <- list(
    effective_client_id = function() CID, usuario = function() usr("prueba", tier),
    current_user_info = function() list(user = "prueba", tier = tier, is_staff = staff),
    tier_efectivo = function() tier, pagar_hoy_db = function() NULL,
    pasivos_provisions_db = function() NULL, sap_snapshot_info = function() list(),
    df_combined_AR = function() NULL, fx_fix = function() NULL)
  out <- NULL
  testServer(panoramaServer, args = list(shared = shared), {
    session$flushReact()
    out <<- list(html = tryCatch(output$revisiones$html %||% "", error = function(e) ""), datos = rev_datos())
  })
  out
}

test_that("S: staff and dev get the card with the client's notes", {
  for (t in c(niveles_staff()[1], nivel_ti())) {
    r <- panel(t, is_staff_tier(t))
    expect_true(grepl("pan-revisiones", r$html, fixed = TRUE), info = t)
    expect_true(grepl("NCS: ajustes grandes", r$html, fixed = TRUE), info = t)
  }
})

test_that("S: a client tier gets no card, and nothing is read", {
  for (t in setdiff(niveles_cliente(), nivel_ti())) {
    r <- panel(t, FALSE)
    expect_false(grepl("pan-revisiones", r$html, fixed = TRUE), info = t)
    expect_null(r$datos, info = t)
  }
})
s3_memoria_restaurar()
