# =============================================================================
# tests/test_t142_formulario.R
# T142 F2: the vendor form saves the payment from one rule. The bank comes
# from the CLABE (or is 030 for a BanBajío account), tipo_cuenta is saved, the
# medio follows ppl_medio_pago(), an account another vendor (active or
# inactive) already has is never saved twice, the alias is the PPL's key (15,
# upper case) and a new alias with linked Partes needs its box. A vendor that
# only had `clabe` keeps it when edited (the form showed no_cuenta, empty,
# and saving wiped the CLABE).
#
# Run from project root:  Rscript tests/test_t142_formulario.R
# =============================================================================
suppressPackageStartupMessages(library(testthat))
source("tests/helpers/proveedores_testserver.R")

clabe <- function(d17) {
  d <- as.integer(strsplit(d17, "")[[1]])
  paste0(d17, (10L - sum((d * rep(c(3L, 7L, 1L), 6L)[1:17]) %% 10L) %% 10L) %% 10L)
}
bbva  <- clabe("01218000111111111")
bbva2 <- clabe("01218000222222222")
santa <- clabe("01418000333333333")
santa2 <- clabe("01418000555555555")   # a new vendor's (santa is SOLO CLABE SA's)
mala  <- paste0(substr(santa, 1, 17), (as.integer(substr(santa, 18, 18)) + 1L) %% 10L)
corta <- sub("^0", "", clabe("00218000444444444"))      # a CLABE that starts with 0, without it (17)
stopifnot(prov_clabe_valida(c(bbva, bbva2, santa, santa2)), !prov_clabe_valida(mala), nchar(corta) == 17L)

# ── The pure pieces ──
test_that("prov_fila_pago(): bank from the CLABE, 030 for BanBajío, the selector only for 'otra'", {
  p <- prov_fila_pago("clabe", paste0(substr(bbva, 1, 6), " ", substr(bbva, 7, 12), "-", substr(bbva, 13, 18)), "072", "MXN", "X")
  expect_identical(p[c("no_cuenta", "clabe", "banco", "banco_destino", "medio_pago", "tipo_cuenta", "status")],
                   list(no_cuenta = bbva, clabe = bbva, banco = "012", banco_destino = "012", medio_pago = "SPI",
                        tipo_cuenta = "CLABE", status = "listo"))
  expect_identical(prov_fila_pago("clabe", bbva, "", "USD", "X")$medio_pago, "SPD")
  b <- prov_fila_pago("bb", "012345678901", "", "MXN", "X")
  expect_identical(c(b$banco, b$medio_pago, b$tipo_cuenta, b$status), c("030", "BCO", "Cuenta BB", "listo"))
  t <- prov_fila_pago("otra", "4152313412341234", "002", "MXN", "X")
  expect_identical(c(t$banco, t$medio_pago, t$tipo_cuenta, t$status), c("002", "SPI", "Tarjeta de Débito", "falta_clabe"))
  expect_identical(prov_fila_pago("otra", "12345", "", "MXN", "X")$tipo_cuenta, "Otra")
  expect_identical(prov_fila_pago("clabe", mala, "", "MXN", "X")$status, "revisar_clabe")
})

test_that(".prov_cuenta_aviso(): what the line under the account says", {
  a <- function(...) { r <- .prov_cuenta_aviso(...); if (is.null(r)) NULL else c(r$tono, sub(".*\\.", "", r$clave), r$sugerida) }
  expect_null(a("clabe", "  ", "MXN"))
  expect_identical(a("clabe", bbva, "MXN"), c("ok", "clabe_ok", NA))
  expect_identical(a("clabe", mala, "MXN"), c("aviso", "dv", NA))
  expect_identical(a("clabe", corta, "MXN"), c("aviso", "faltan_cero", paste0("0", corta)))
  expect_identical(a("clabe", "0121800011", "MXN"), c("aviso", "faltan", NA))
  expect_identical(a("clabe", paste0(bbva, "1"), "MXN"), c("error", "sobran", NA))
  expect_identical(a("clabe", "01218A001111111119", "MXN"), c("error", "solo_digitos", NA))
  expect_identical(a("clabe", clabe("60318000111111111"), "MXN"), c("error", "banco_fuera", NA))
  # The text names the bank code: its datum is "codigo" (a "clave" one fell into tr()'s own key).
  fuera <- .prov_cuenta_aviso("clabe", clabe("60318000111111111"), "MXN")
  expect_match(do.call(tr, c(list(fuera$clave), fuera$datos)), "603", fixed = TRUE)
  expect_identical(a("bb", "012345678901", "MXN"), c("ok", "bb_ok", NA))
  expect_identical(a("bb", "12345678901", "MXN"), c("aviso", "bb_corta", "012345678901"))
  expect_identical(a("bb", "1234567890123", "MXN"), c("aviso", "bb_largo", NA))
  expect_identical(a("otra", "4152313412341234", "MXN"), c("info", "otra", NA))
  expect_identical(a("otra", bbva, "MXN"), c("aviso", "otra_es_clabe", NA))   # a CLABE typed as "otra"
})

test_that(".prov_tipo_inicial(): where a stored vendor opens", {
  expect_identical(.prov_tipo_inicial(bbva, "012"), "clabe")
  expect_identical(.prov_tipo_inicial("012345678901", "030"), "bb")
  expect_identical(.prov_tipo_inicial("012345678901", "BanBajío"), "bb")
  expect_identical(.prov_tipo_inicial("4152313412341234", "002"), "otra")
  expect_identical(.prov_tipo_inicial("", ""), "clabe")
  expect_identical(.prov_tipo_inicial(NA, NA), "clabe")
})

# T146 (in T147): the module passes the account, so a bank that says BAJIO
# (or 030) over another bank's CLABE is never BanBajío -- never saved, shown
# or opened as BCO / Cuenta BanBajío.
test_that("a BAJIO bank over another bank's CLABE is not BanBajío: opens as CLABE, saves SPI, says SPEI", {
  expect_identical(.prov_tipo_inicial(bbva, "BAJIO"), "clabe")
  expect_identical(.prov_tipo_inicial("012345678901", "030-BAJIO"), "bb")
  expect_identical(prov_fila_pago("otra", bbva, "030", "MXN", "X")$medio_pago, "SPI")
  expect_identical(prov_fila_pago("otra", "012345678901", "030", "MXN", "X")$medio_pago, "BCO")
  expect_identical(.prov_medio_texto("MXN", "030", bbva), tr("tablas.proveedores.form.medio.spi"))
  expect_identical(.prov_estado_pago("X", bbva, "BAJIO", "MXN"), "listo")
})

# ── Through the real proveedoresServer ──
a1 <- prov_fila("p-1", "ACEROS SA", bbva, alias = "ACEROS")
a2 <- prov_fila("p-2", "BAJIO SA", "012345678901", banco = "030", alias = "BAJIOSA")
a3 <- prov_fila("p-3", "SOLO CLABE SA", NA, clabe = santa, banco = "014", alias = "SOLOCLABE")
i1 <- prov_fila("p-9", "VIEJO SA", bbva2, activo = FALSE, alias = "VIEJO")

# Runs `pasos` against the module; returns what was saved (NULL: nothing)
# and the notifications.
correr <- function(pasos, alias_mapa = NULL) {
  rm(list = ls(.prov_guardado), envir = .prov_guardado)
  shared <- list(
    proveedores_db = reactiveVal(rbind(a1, a2, a3)), proveedores_inactivos_db = reactiveVal(i1),
    company_map = reactive(c(NTS = "Networks Trucking")), effective_client_id = function() "prueba",
    home_client_id = function() "prueba", current_user = function() "prueba", usuario = function() "prueba",
    parte_alias_map_db = reactiveVal(alias_mapa))
  avisos <- character(0)
  previo <- if (exists("showNotification", envir = globalenv(), inherits = FALSE)) get("showNotification", envir = globalenv())
  on.exit(if (is.null(previo)) rm("showNotification", envir = globalenv()) else assign("showNotification", previo, envir = globalenv()),
          add = TRUE)
  assign("showNotification", function(ui, ...) { avisos <<- c(avisos, paste(as.character(ui), collapse = " ")); invisible(NULL) },
         envir = globalenv())
  modal <- ""
  previo_m <- if (exists("showModal", envir = globalenv(), inherits = FALSE)) get("showModal", envir = globalenv())
  on.exit(if (is.null(previo_m)) rm("showModal", envir = globalenv()) else assign("showModal", previo_m, envir = globalenv()),
          add = TRUE)
  assign("showModal", function(ui, ...) { modal <<- as.character(ui); invisible(NULL) }, envir = globalenv())
  suppressMessages(shiny::testServer(proveedoresServer, args = list(shared = shared), {
    session$flushReact()
    pasos(session)
  }))
  list(activos = .prov_guardado$activos, avisos = avisos, modal = modal)
}
.nonce <- 0L
editar <- function(session, id) {
  .nonce <<- .nonce + 1L
  session$setInputs(`catalogo-accion` = list(accion = "editar", ids = list(id), nonce = .nonce))
}
nuevo <- function(tipo, cuenta, banco = "", nombre = "NUEVO SA", alias = "NUEVO", moneda = "MXN") function(session) {
  session$setInputs(cat_new = 1)
  session$setInputs(prov_nombre = nombre, prov_alias = alias, prov_rfc = "", prov_tipo_cuenta = tipo,
                    prov_no_cuenta = cuenta, prov_banco = banco, prov_moneda = moneda, prov_correo = "",
                    prov_tipo_relacion = "", prov_empresas = "NTS", prov_activo_hasta_sel = "indefinido")
  session$setInputs(prov_modal_save = 1)
}
guardado <- function(r, nombre) r$activos[r$activos$nombre == nombre, , drop = FALSE]

test_that("a new CLABE vendor: bank from the CLABE, tipo_cuenta and medio saved, state listo", {
  r <- correr(nuevo("clabe", santa2, banco = "BBVA Bancomer|012"))   # the selector's leftover is ignored
  g <- guardado(r, "NUEVO SA")
  expect_identical(c(g$banco, g$banco_destino, g$clabe, g$no_cuenta, g$tipo_cuenta, g$medio_pago, g$status),
                   c("014", "014", santa2, santa2, "CLABE", "SPI", "listo"))
})

test_that("a new BanBajío vendor saves bank 030 and BCO (the Agenda decides BanBajío by bank)", {
  g <- guardado(correr(nuevo("bb", "098765432109")), "NUEVO SA")
  expect_identical(c(g$banco, g$medio_pago, g$tipo_cuenta), c("030", "BCO", "Cuenta BB"))
})

test_that("a card is saved, as Falta CLABE, with the bank chosen", {
  g <- guardado(correr(nuevo("otra", "4152313412341234", banco = "Banamex|002")), "NUEVO SA")
  expect_identical(c(g$banco, g$tipo_cuenta, g$status), c("002", "Tarjeta de Débito", "falta_clabe"))
})

test_that("a CLABE whose check digit is off is saved, as revisar_clabe (a warning, not a block)", {
  g <- guardado(correr(nuevo("clabe", mala)), "NUEVO SA")
  expect_identical(g$status, "revisar_clabe")
})

test_that("an account another vendor has is not saved: active, inactive, BanBajío with and without its 0", {
  r <- correr(nuevo("clabe", bbva))
  expect_null(r$activos)
  expect_true(any(grepl("ACEROS SA", r$avisos)))
  r <- correr(nuevo("clabe", bbva2))
  expect_null(r$activos)
  expect_true(any(grepl("VIEJO SA", r$avisos) & grepl("Inactivos", r$avisos)))
  r <- correr(nuevo("bb", "12345678901"))                          # a2's account without its 0
  expect_null(r$activos)
  expect_true(any(grepl("BAJIO SA", r$avisos)))
})

test_that("the alias: upper case; over 15 is refused by the server", {
  g <- guardado(correr(nuevo("clabe", santa2, alias = "nuevo sa")), "NUEVO SA")
  expect_identical(g$alias, "NUEVO SA")
  r <- correr(nuevo("clabe", santa2, alias = "ABCDEFGHIJKLMNOP"))
  expect_null(r$activos)
  expect_true(any(grepl("hasta 15", r$avisos)))
  r <- correr(nuevo("clabe", santa2, nombre = strrep("N", 41)))
  expect_null(r$activos)
  expect_true(any(grepl("hasta 40", r$avisos)))
})

test_that("editing keeps its own account (not a repeat of itself), and a clabe-only vendor keeps its CLABE", {
  r <- correr(function(session) {
    editar(session, "p-1")
    # testServer does not fill the modal's fields: send what it opened with.
    session$setInputs(prov_nombre = "ACEROS SA", prov_alias = "ACEROS", prov_tipo_cuenta = "clabe",
                      prov_no_cuenta = bbva, prov_moneda = "MXN")
    session$setInputs(prov_modal_save = 1)
  })
  expect_identical(guardado(r, "ACEROS SA")$clabe, bbva)
  r <- correr(function(session) {
    editar(session, "p-3")
    session$setInputs(prov_nombre = "SOLO CLABE SA", prov_alias = "SOLOCLABE", prov_tipo_cuenta = "clabe",
                      prov_no_cuenta = santa, prov_moneda = "MXN")
    session$setInputs(prov_modal_save = 1)
  })
  # The modal opens with the CLABE in the account field (it opened empty).
  expect_true(grepl(sprintf('id="[^"]*prov_no_cuenta"[^>]*value="%s"', santa), r$modal) ||
              grepl(sprintf('value="%s"[^>]*id="[^"]*prov_no_cuenta"', santa), r$modal))
  g <- guardado(r, "SOLO CLABE SA")
  expect_identical(c(g$clabe, g$no_cuenta, g$banco), c(santa, santa, "014"))
})

test_that("a new alias with linked Partes needs the box", {
  mapa <- data.frame(parte = c("PARTE 1", "PARTE 2"), alias = c("ACEROS", "ACEROS"), stringsAsFactors = FALSE)
  paso <- function(confirmar) function(session) {
    editar(session, "p-1")
    session$setInputs(prov_nombre = "ACEROS SA", prov_alias = "ACEROS2", prov_tipo_cuenta = "clabe",
                      prov_no_cuenta = bbva, prov_moneda = "MXN")
    if (confirmar) session$setInputs(prov_alias_confirmar = TRUE)
    session$setInputs(prov_modal_save = 1)
  }
  r <- correr(paso(FALSE), alias_mapa = mapa)
  expect_null(r$activos)
  r <- correr(paso(TRUE), alias_mapa = mapa)
  expect_identical(guardado(r, "ACEROS SA")$alias, "ACEROS2")
  r <- correr(paso(FALSE))                                         # no links: no box needed
  expect_identical(guardado(r, "ACEROS SA")$alias, "ACEROS2")
})

test_that("every form key is in both dictionaries", {
  x <- readLines("R/proveedores_module.R", warn = FALSE, encoding = "UTF-8")
  literales <- unique(unlist(regmatches(x, gregexpr("tablas\\.proveedores\\.form\\.[a-z_.0-9]+[a-z0-9_]", x))))
  dinamicas <- paste0("tablas.proveedores.form.", c(
    "quien", "como_paga", "administracion", "nombre", "alias", "rfc", "cuenta", "banco", "moneda", "correo",
    "tipo_relacion", "empresas", "activo_hasta", paste0("ah.", c("indefinido", "48h", "1s", "1m", "1a", "personalizado")),
    paste0("medio.", c("spi", "spd", "bco")), paste0("cuenta_repetida_", c("activos", "inactivos")),
    paste0("cuenta.", c("otra", "otra_es_clabe", "solo_digitos", "bb_ok", "bb_corta", "bb_largo", "sobran", "faltan_cero", "faltan",
                        "banco_fuera", "dv", "clabe_ok"))))
  # A paste0() prefix ("...form.medio.", "...cuenta_repetida_") is read without its tail: it is
  # a strict prefix of a dynamic key listed above, not a key.
  literales <- literales[vapply(literales, function(l) !any(startsWith(dinamicas, l) & dinamicas != l), logical(1))]
  for (idioma in c("es", "en")) {
    dic <- names(jsonlite::fromJSON(file.path("www/i18n", paste0(idioma, ".json"))))
    expect_identical(setdiff(c(literales[!grepl("\\.$", literales)], dinamicas), dic), character(0), info = idioma)
  }
})
