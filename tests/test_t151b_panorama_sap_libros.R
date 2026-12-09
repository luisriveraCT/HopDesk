# T151b: Panorama judges SAP per ledger, with the emails' rule (T151).
# One stale ledger is named (header dot, strip, first reason of the Clima)
# but never puts the screen in neblina; the neblina needs every ledger the
# user sees to be stale. A stale ledger is never hidden.
# Run from the repo root: Rscript tests/test_t151b_panorama_sap_libros.R
library(testthat)
suppressPackageStartupMessages(library(shiny))
`%||%` <- function(a, b) if (is.null(a)) b else a
.i18n_dir <- file.path(getwd(), "www", "i18n")
source("R/i18n.R")
source("R/monedas.R")
source("R/ui_components.R")
source("R/tier_registry.R")
source("R/permisos.R")
source("R/avisos.R")
for (f in c("R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R", "R/hd_table.R",
            "R/avisos_alertas_module.R", "R/agenda_filas.R", "R/panorama_datos.R", "R/panorama_publicar_module.R",
            "R/panorama_module.R"))
  suppressMessages(source(f))
leer_tabla_para_escribir <- function(key, client_id, schema) .mem[[paste0(client_id, "/", key)]] %||% schema()
.mem <- new.env()
.s3_read_with <- function(key, client_id = NULL) .mem[[paste0(client_id, "/", key)]]
.s3_leer_para_escribir <- function(key, client_id) .mem[[paste0(client_id, "/", key)]]
.s3_write <- function(obj, key, client_id = NULL) assign(paste0(client_id, "/", key), obj, envir = .mem)
auth_load_usuarios <- function(client_id = NULL) data.frame(
  username = "ana", tier = nivel_ti(), deleted = FALSE, activo = TRUE, stringsAsFactors = FALSE)
usr <- function(user, tier) list(user = user, tier = tier, permisos = permisos_resueltos(tier))

MX <- "America/Mexico_City"
mx <- function(x) as.POSIXct(x, tz = MX)
AHORA <- mx("2026-11-16 10:00")
FRESCO <- mx("2026-11-16 08:54")
VIEJO <- mx("2026-11-06 08:54")      # 10 days: stale
info <- function(ar, ap) list(AR = if (!is.null(ar)) list(ts = ar, is_live = FALSE),
                              AP = if (!is.null(ap)) list(ts = ap, is_live = FALSE))
feed0 <- data.frame(severidad = character(), tipo_feed = character(), clase_ok = character(),
                    vence = as.POSIXct(character()), stringsAsFactors = FALSE)
texto <- function(r) do.call(tr, c(list(r$clave), r$params))

# ── The pure state ───────────────────────────────────────────────────────────
test_that("un libro viejo y el otro fresco: sin neblina, se nombra el viejo", {
  s <- panorama_sap_estado(info(FRESCO, VIEJO), AHORA, MX)
  expect_true(s$cargado)
  expect_false(s$viejo)
  expect_identical(s$viejos, "AP")
  expect_equal(as.numeric(s$ts), as.numeric(FRESCO))
  expect_setequal(names(s$libros), c("AR", "AP"))
})

test_that("los dos viejos: neblina", {
  s <- panorama_sap_estado(info(VIEJO, VIEJO - 86400), AHORA, MX)
  expect_true(s$viejo)
  expect_setequal(s$viejos, c("AR", "AP"))
})

test_that("solo cuentan los libros que el usuario ve", {
  # Compras sees only CxP: its one ledger stale is neblina
  expect_true(panorama_sap_estado(info(FRESCO, VIEJO), AHORA, MX, libros = "AP")$viejo)
  # ...and a stale CxC it does not see changes nothing
  s <- panorama_sap_estado(info(VIEJO, FRESCO), AHORA, MX, libros = "AP")
  expect_false(s$viejo); expect_length(s$viejos, 0L); expect_identical(names(s$libros), "AP")
  # none given = both
  expect_identical(panorama_sap_estado(info(FRESCO, VIEJO), AHORA, MX, libros = character())$viejos, "AP")
})

test_that("sin datos: cargado FALSE, nunca neblina", {
  s <- panorama_sap_estado(NULL, AHORA, MX)
  expect_false(s$cargado); expect_false(s$viejo)
  expect_false(panorama_sap_estado(info(NULL, NULL), AHORA, MX)$cargado)
  # one ledger loaded is judged alone
  expect_true(panorama_sap_estado(info(VIEJO, NULL), AHORA, MX)$viejo)
})

test_that("día 7 al día, día 8 viejo (días de calendario, SAP_DIAS_VIEJO)", {
  expect_equal(SAP_DIAS_VIEJO, 7)
  d7 <- mx("2026-11-09 08:54"); d8 <- mx("2026-11-08 08:54")
  expect_length(panorama_sap_estado(info(FRESCO, d7), AHORA, MX)$viejos, 0L)
  expect_identical(panorama_sap_estado(info(FRESCO, d8), AHORA, MX)$viejos, "AP")
})

# ── The header line ──────────────────────────────────────────────────────────
test_that("la línea de SAP da las dos fechas cuando difieren más de un día", {
  s <- panorama_sap_estado(info(FRESCO, VIEJO), AHORA, MX)
  l <- panorama_sap_linea(s, MX, idioma = "es", ahora = AHORA)
  expect_identical(l, tr("panorama.sap.libros", idioma = "es",
                         ar = sap_al_texto(FRESCO, MX, idioma = "es", ahora = AHORA, solo_fecha = TRUE),
                         ap = sap_al_texto(VIEJO, MX, idioma = "es", ahora = AHORA, solo_fecha = TRUE)))
  expect_match(l, "cobranza", fixed = TRUE); expect_match(l, "pagos", fixed = TRUE)
  expect_false(grepl("{", l, fixed = TRUE))
  expect_match(panorama_sap_linea(s, MX, idioma = "en", ahora = AHORA), "collections", fixed = TRUE)
})

test_that("una sola línea si están a menos de un día, si ve un solo libro o sin datos", {
  cerca <- panorama_sap_estado(info(FRESCO, FRESCO - 3600), AHORA, MX)
  expect_identical(panorama_sap_linea(cerca, MX, idioma = "es", ahora = AHORA),
                   sap_al_texto(FRESCO, MX, idioma = "es", ahora = AHORA))
  uno <- panorama_sap_estado(info(FRESCO, VIEJO), AHORA, MX, libros = "AP")
  expect_identical(panorama_sap_linea(uno, MX, idioma = "es", ahora = AHORA),
                   sap_al_texto(VIEJO, MX, idioma = "es", ahora = AHORA))
  expect_identical(panorama_sap_linea(panorama_sap_estado(NULL), MX, idioma = "es"),
                   tr("comun.sap.sin_datos", idioma = "es"))
})

# ── The Clima ────────────────────────────────────────────────────────────────
test_that("Clima: un libro viejo es «medio» (nunca despejado ni neblina) y la primera razón, con su nombre y fecha", {
  s <- panorama_sap_estado(info(FRESCO, VIEJO), AHORA, MX)
  cl <- panorama_clima(feed0, sap = s, ahora = AHORA, tz = MX)
  expect_identical(cl$clima, "medio")   # Coordinador: no "condiciones normales" with a ledger 7+ days old
  # an urgent notice still wins: nublado
  urg <- data.frame(severidad = "urgente", tipo_feed = "pub", clase_ok = NA_character_,
                    vence = as.POSIXct(NA), stringsAsFactors = FALSE)
  cu <- panorama_clima(urg, sap = s, ahora = AHORA, tz = MX)
  expect_identical(cu$clima, "nublado")
  # T158: the reason that sets the clima goes first -- the urgent one; the
  # stale ledger is still listed, right after it
  expect_identical(cu$razones[[1]]$clave, "panorama.clima.razon.urgentes")
  expect_true(isTRUE(cu$razones[[1]]$manda))
  expect_identical(cu$razones[[2]]$clave, "panorama.sap.libro_viejo")
  expect_identical(cl$razones[[1]]$clave, "panorama.sap.libro_viejo")
  t1 <- texto(cl$razones[[1]])
  expect_match(t1, tr("panorama.sap.libro.ap"), fixed = TRUE)
  expect_match(t1, sap_al_texto(VIEJO, MX, ahora = AHORA, solo_fecha = TRUE), fixed = TRUE)
  claves <- vapply(cl$razones, `[[`, "", "clave")
  expect_false("panorama.clima.razon.sap_al_dia" %in% claves)
  expect_false("panorama.clima.razon.sap_viejo" %in% claves)
  # CxC stale: named Cobranza
  t2 <- texto(panorama_clima(feed0, sap = panorama_sap_estado(info(VIEJO, FRESCO), AHORA, MX),
                             ahora = AHORA, tz = MX)$razones[[1]])
  expect_match(t2, tr("panorama.sap.libro.ar"), fixed = TRUE)
})

test_that("Clima: todo viejo = neblina con sap_viejo; todo fresco = sap_al_dia", {
  cl <- panorama_clima(feed0, sap = panorama_sap_estado(info(VIEJO, VIEJO), AHORA, MX), ahora = AHORA, tz = MX)
  expect_identical(cl$clima, "neblina")
  expect_identical(cl$razones[[1]]$clave, "panorama.clima.razon.sap_viejo")
  expect_length(panorama_sap_libros_viejos(panorama_sap_estado(info(VIEJO, VIEJO), AHORA, MX)), 0L)
  ok <- panorama_clima(feed0, sap = panorama_sap_estado(info(FRESCO, FRESCO), AHORA, MX), ahora = AHORA, tz = MX)
  expect_identical(ok$razones[[1]]$clave, "panorama.clima.razon.sap_al_dia")
  expect_identical(ok$clima, "despejado")
})

test_that("las claves nuevas existen en los dos idiomas y no quedan llaves sin llenar", {
  for (idi in c("es", "en")) {
    s <- panorama_sap_estado(info(FRESCO, VIEJO), AHORA, MX)
    r <- panorama_sap_libros_viejos(s, MX, idioma = idi, ahora = AHORA)[[1]]
    t <- do.call(tr, c(list(r$clave), r$params, list(idioma = idi)))
    expect_false(grepl("panorama.", t, fixed = TRUE)); expect_false(grepl("{", t, fixed = TRUE))
    t2 <- tr("panorama.sap.libro_viejo_texto", idioma = idi, n = "7")
    expect_false(grepl("panorama.", t2, fixed = TRUE)); expect_match(t2, "7", fixed = TRUE)
  }
})

# ── The module: what the screen shows ────────────────────────────────────────
pantalla <- function(sap_info, tier = nivel_ti()) {
  shared <- list(
    effective_client_id = function() "cliente_t151b", usuario = function() usr("ana", tier),
    current_user_info = function() list(user = "ana", name = "Ana", is_staff = FALSE),
    tier_efectivo = function() tier, pagar_hoy_db = function() NULL,
    pasivos_provisions_db = function() NULL, sap_snapshot_info = function() sap_info,
    df_combined_AR = function() NULL, fx_fix = function() NULL)
  out <- NULL
  testServer(panoramaServer, args = list(shared = shared), {
    session$flushReact()
    out <<- list(franja = output$sap_franja$html %||% "", enc = output$encabezado$html %||% "",
                 clima = output$clima$html %||% "", sap = sap())
  })
  out
}
ahora_real <- Sys.time()
fresco_real <- ahora_real - 3600
viejo_real <- ahora_real - 10 * 86400

test_that("módulo: un libro viejo enciende el punto y la franja con su nombre, sin neblina", {
  p <- pantalla(info(fresco_real, viejo_real))
  expect_identical(p$sap$viejos, "AP"); expect_false(p$sap$viejo)
  expect_match(p$franja, "pan-franja", fixed = TRUE)
  expect_match(p$franja, tr("panorama.sap.libro.ap"), fixed = TRUE)
  expect_false(grepl(tr("panorama.sap.viejo_titulo"), p$franja, fixed = TRUE))
  expect_match(p$franja, "refrescarSap", fixed = TRUE)
  expect_match(p$enc, "pan-punto--viejo", fixed = TRUE)
  # the header line in the user's zone, both dates (they differ by days)
  expect_match(p$enc, panorama_sap_linea(p$sap, "America/Mexico_City"), fixed = TRUE)
  expect_match(p$clima, "pan-clima--medio", fixed = TRUE)   # neither neblina nor despejado
  expect_false(grepl(tr("panorama.clima.linea.despejado"), p$clima, fixed = TRUE))
  expect_match(p$clima, tr("panorama.sap.libro.ap"), fixed = TRUE)
  expect_false(grepl("panorama.", p$franja, fixed = TRUE))
})

test_that("módulo: todo fresco no muestra franja ni punto viejo; todo viejo, la neblina de siempre", {
  ok <- pantalla(info(fresco_real, fresco_real))
  expect_false(grepl("pan-franja", ok$franja, fixed = TRUE))
  expect_false(grepl("pan-punto--viejo", ok$enc, fixed = TRUE))
  mal <- pantalla(info(viejo_real, viejo_real))
  expect_match(mal$franja, tr("panorama.sap.viejo_titulo"), fixed = TRUE)
  expect_match(mal$clima, "pan-clima--neblina", fixed = TRUE)
})

test_that("módulo: Compras (solo CxP) no ve un CxC viejo, y su CxP viejo es neblina", {
  NIV <- niveles_cliente(); COMPRAS <- NIV[length(NIV)]
  skip_if(nivel_ve_libro(COMPRAS, "AR"), "Compras ve CxC en este registro")
  p <- pantalla(info(viejo_real, fresco_real), COMPRAS)
  expect_length(p$sap$viejos, 0L)
  expect_false(grepl("pan-franja", p$franja, fixed = TRUE))
  q <- pantalla(info(fresco_real, viejo_real), COMPRAS)
  expect_true(q$sap$viejo)
  expect_match(q$clima, "pan-clima--neblina", fixed = TRUE)
})
