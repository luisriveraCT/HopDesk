# =============================================================================
# tests/test_t155_revisiones.R  (T155 + ADENDAS 1 y 2)
# Observaciones in the Panorama (data file: <cliente>/revisiones.rds): one more
# feed publication (tipo "obs"), seen by whoever sees the feed.
#   D  data: add, resolve, no file yet = no rows, a failed read = a warning
#      (never an empty list), an unknown id fails without writing
#   S  the Panorama (testServer): every tier gets the card, the "obs" chip and
#      the open notes in the feed (the resolved ones only in the card)
#   R  marking resolved follows the rule of any action on a publication: one's
#      own always, someone else's only with can_moderate_panorama
#   A  isolation: a client's user sees only its client's notes; staff, the
#      active client's
# Run from the project root:  Rscript tests/test_t155_revisiones.R
# =============================================================================
suppressPackageStartupMessages({ library(testthat); library(shiny); library(dplyr) })
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("tests/helpers/s3_memoria.R")   # persistence.R with an in-memory S3
Sys.setenv(CLIENT_ID = "cliente_a")
for (f in c("R/i18n.R", "R/monedas.R", "R/ui_components.R", "R/tier_registry.R", "R/permisos.R", "R/avisos.R",
            "R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R", "R/hd_table.R", "R/avisos_alertas_module.R",
            "R/agenda_filas.R", "R/panorama_datos.R", "R/panorama_publicar_module.R", "R/panorama_module.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
assign(".i18n_dir", file.path(getwd(), "www", "i18n"), envir = globalenv())
A <- "cliente_a"; B <- "cliente_b"
usuario <- function(tier, user = "prueba", extra = NULL) {
  p <- permisos_resueltos(tier); if (length(extra)) p[names(extra)] <- extra
  list(user = user, tier = tier, permisos = p)
}

test_that("D: add, resolve; no file yet = ok with no rows; an unknown id fails without writing", {
  d0 <- load_revisiones(A)
  expect_true(d0$ok); expect_equal(nrow(d0$tabla), 0L)
  revisiones_agregar(A, "A: ajustes grandes", "linea 1\nlinea 2", "Analítica · ER", "Contabilidad", "Coordinador (Claude)", fecha = as.Date("2026-12-06"))
  b <- revisiones_agregar(A, "A: cuenta sin movimientos", "", "Bancos", "Tesorería", "Coordinador (Claude)", fecha = as.Date("2026-12-05"))
  revisiones_agregar(B, "B: nota del otro cliente", "", "Bancos", "Tesorería", "Coordinador (Claude)", fecha = as.Date("2026-12-06"))
  d1 <- load_revisiones(A)
  expect_equal(nrow(d1$tabla), 2L); expect_setequal(d1$tabla$estado, "abierta")
  revisiones_resolver(A, b, quien = "soporte", ahora = as.POSIXct("2026-12-07 18:30:00", tz = "UTC"))
  d2 <- load_revisiones(A)
  expect_equal(d2$tabla$estado[d2$tabla$id == b], "resuelta")
  expect_equal(d2$tabla$resuelta_por[d2$tabla$id == b], "soporte")        # who closed it
  expect_equal(as.numeric(d2$tabla$resuelta_en[d2$tabla$id == b]), as.numeric(as.POSIXct("2026-12-07 18:30:00", tz = "UTC")))
  expect_true(is.na(d2$tabla$resuelta_por[d2$tabla$id != b]))             # the open one: nobody
  n <- .mem_escrituras
  expect_error(revisiones_resolver(A, "no-existe"))
  expect_equal(.mem_escrituras, n)
})

test_that("D: a failed read is a warning, never an empty list", {
  llave <- paste0(A, "/", S3_KEYS$revisiones)
  assign(".mem_falla", c(.mem_falla, llave), envir = globalenv())
  d <- load_revisiones(A)
  expect_false(d$ok); expect_true(nzchar(d$error)); expect_null(d$tabla)
  expect_true(grepl(tr("panorama.observaciones.error_lectura"), as.character(obs_tarjeta(d, ns = shiny::NS("pan"))), fixed = TRUE))
  expect_null(obs_feed_filas(d))
  assign(".mem_falla", setdiff(.mem_falla, llave), envir = globalenv())
})

C <- "cliente_c"   # its own client: blocks S/R/A count cliente_a's notes
test_that("D: showing uses the normal read; only adding/resolving read 'for writing'", {
  orig <- .s3_leer_para_escribir; n <- 0L
  assign(".s3_leer_para_escribir", function(...) { n <<- n + 1L; orig(...) }, envir = globalenv())
  on.exit(assign(".s3_leer_para_escribir", orig, envir = globalenv()), add = TRUE)
  d <- load_revisiones(C)
  expect_true(d$ok); expect_equal(n, 0L)                       # to show: never the strict writer's read
  revisiones_agregar(C, "A: tercera", "", "Bancos", "Tesorería", "Coordinador (Claude)", fecha = as.Date("2026-12-07"))
  expect_gt(n, 0L)                                              # to write: always
  expect_true(any(load_revisiones(C)$tabla$titulo == "A: tercera"))   # and what is shown is fresh
})

test_that("D: revisiones.rds is in S3_KEYS and only grows (the net refuses a shrink)", {
  expect_identical(S3_KEYS$revisiones, "revisiones.rds")
  expect_true("revisiones.rds" %in% .S3_SOLO_CRECEN())
  n <- .mem_escrituras
  expect_error(modificar_tabla(S3_KEYS$revisiones, C, .schema_revisiones, function(f) f[0, ],
                               evento = evento_sistema("revisiones", "observacion_agregar", "prueba")))
  expect_equal(.mem_escrituras, n)
})

test_that("D: who resolves is never saved blank", {
  expect_identical(.obs_quien(list(user = "  ", username = "ana")), "ana")
  expect_identical(.obs_quien(list(user = " luis ")), "luis")
  expect_identical(.obs_quien(list(user = "", username = NULL)), "")
  id <- load_revisiones(C)$tabla$id[1]
  n <- .mem_escrituras
  expect_error(revisiones_resolver(C, id, quien = "  ")); expect_error(revisiones_resolver(C, id, quien = NULL))
  expect_equal(.mem_escrituras, n)
})

panel <- function(u, cid, staff = FALSE) {
  shared <- list(
    effective_client_id = function() cid, usuario = function() u,
    current_user_info = function() list(user = u$user, tier = u$tier, is_staff = staff),
    tier_efectivo = function() u$tier, pagar_hoy_db = function() NULL,
    pasivos_provisions_db = function() NULL, sap_snapshot_info = function() list(),
    df_combined_AR = function() NULL, fx_fix = function() NULL)
  out <- NULL
  testServer(panoramaServer, args = list(shared = shared), {
    session$flushReact()
    g <- function(o) tryCatch(o$html %||% "", error = function(e) "")
    out <<- list(tarjeta = g(output$revisiones), feed = g(output$feed))
  })
  out
}

test_that("S: every tier that sees the feed gets the card, the obs chip and the open notes", {
  for (t in c(niveles_cliente(), niveles_staff()[1])) {
    r <- panel(usuario(t), A, staff = is_staff_tier(t))
    expect_true(grepl("pan-observaciones", r$tarjeta, fixed = TRUE), info = t)
    expect_true(grepl(tr("panorama.observaciones.titulo_n", n = "1"), r$tarjeta, fixed = TRUE), info = t)
    expect_true(grepl('data-tipo="obs"', r$feed, fixed = TRUE), info = t)            # the chip and the item
    expect_true(grepl(tr("panorama.feed.chip.obs"), r$feed, fixed = TRUE), info = t)
    expect_true(grepl("A: ajustes grandes", r$feed, fixed = TRUE), info = t)
    expect_false(grepl("A: cuenta sin movimientos", r$feed, fixed = TRUE), info = t)   # resolved: card only
    expect_true(grepl("A: cuenta sin movimientos", r$tarjeta, fixed = TRUE), info = t)
  }
})

test_that("R: resolve -- one's own always, someone else's only with can_moderate_panorama", {
  fila <- list(autor = "Coordinador (Claude)")
  moderan <- Filter(function(t) isTRUE(puede(usuario(t), "can_moderate_panorama")), niveles_todos())
  no_moderan <- setdiff(niveles_cliente(), moderan)
  expect_true(length(moderan) > 0L && length(no_moderan) > 0L)
  for (t in moderan) expect_true(obs_puede_resolver(usuario(t), fila), info = t)
  for (t in no_moderan) expect_false(obs_puede_resolver(usuario(t), fila), info = t)
  expect_true(obs_puede_resolver(usuario(no_moderan[1], user = "Ana"), list(autor = " ana ")))   # its own
  expect_true(obs_puede_resolver(usuario(no_moderan[1], extra = c(can_moderate_panorama = TRUE)), fila))
  # the panel shows the button only when allowed, and only for an open note
  a <- list(id = "x", titulo = "t", detalle = "", fuente = "f", para = "", autor = "c", fecha = as.Date("2026-12-06"), estado = "abierta")
  boton <- function(...) grepl("pan-obs_resolver", as.character(obs_panel(a, ns = shiny::NS("pan"), ...)), fixed = TRUE)
  expect_true(boton(puede_resolver = TRUE)); expect_false(boton(puede_resolver = FALSE))
  a$estado <- "resuelta"; expect_false(boton(puede_resolver = TRUE))
  # a resolved note says who closed it and when; an old one without the data, nothing
  html <- function(x) as.character(obs_panel(x, ns = shiny::NS("pan"), puede_resolver = FALSE, fecha_txt = function(d) "FECHA"))
  expect_false(grepl(tr("panorama.observaciones.campo.resuelta"), html(a), fixed = TRUE))
  a$resuelta_por <- "ana.ti"; a$resuelta_en <- as.POSIXct("2026-12-07 18:30:00", tz = "UTC")
  expect_true(grepl(tr("panorama.observaciones.campo.resuelta"), html(a), fixed = TRUE))
  expect_true(grepl("ana.ti \u00b7 FECHA", html(a), fixed = TRUE))
  a$estado <- "abierta"; expect_false(grepl(tr("panorama.observaciones.campo.resuelta"), html(a), fixed = TRUE))
})

test_that("A: each client reads only its own notes; staff, the active client's", {
  ra <- panel(usuario(nivel_ti()), A)
  expect_true(grepl("A: ajustes grandes", ra$tarjeta, fixed = TRUE)); expect_false(grepl("B: nota", ra$tarjeta, fixed = TRUE))
  expect_false(grepl("B: nota", ra$feed, fixed = TRUE))
  rb <- panel(usuario(niveles_staff()[1]), B, staff = TRUE)
  expect_true(grepl("B: nota del otro cliente", rb$tarjeta, fixed = TRUE)); expect_false(grepl("A: ajustes", rb$tarjeta, fixed = TRUE))
  expect_false(grepl("A: ajustes", rb$feed, fixed = TRUE))
})
s3_memoria_restaurar()
