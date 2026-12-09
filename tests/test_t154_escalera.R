# =============================================================================
# tests/test_t154_escalera.R
# T154: the maturity ladder by counterparty (R/escalera_vencimientos.R and
# Vencidos · Escalera in R/vencidos_module.R).
#   1. the overdue buckets take days 0, 1, 30, 31, 60, 61, 90, 91 without
#      gaps or doubles, and every day of a long range falls in exactly one
#      column, for every weekday and month end;
#   2. column titles: real months ("dic (resto)", "ene"), never "Mes 1";
#   3. what was rescheduled (FechaEff) falls in its new column;
#   4. a row adds up to the counterparty's open balance; the ladder's total
#      per currency and ledger is the open balance (never two currencies
#      added); Neto = CxC - CxP;
#   5. without CxC: no CxC rows and no Neto;
#   6. IC: Terceros + Grupo = Total, disjoint; with no IC registry the Grupo
#      block is empty (apply_ic_filter would give every invoice back);
#   7. the screen (testServer over the Vencidos fixture): Escalera, the
#      blocks, a click on a cell opens exactly its invoices, a tier that only
#      sees CxP gets no CxC and no Neto.
# Run from the repo root: Rscript tests/test_t154_escalera.R
# Counter-test: on 95dcab50 R/escalera_vencimientos.R does not exist.
# =============================================================================
library(testthat)
suppressPackageStartupMessages({ library(shiny); library(dplyr) })
Sys.setenv(VEN_RAIZ = ".", HD_ARRANQUE_NULL = "", VEN_VACIO = "", VEN_EXTRA = "", VEN_OTRA = "")
invisible(suppressMessages(source("tests/helpers/vencidos_fixture_app.R")))
source("R/tier_registry.R")

# Invoices as df_combined gives them (one ledger), for the pure functions.
inv <- function(ledger, parte, moneda, fecha, importe, ...)
  data.frame(Ledger = ledger, Parte = parte, Moneda = moneda, FechaEff = as.Date(fecha), Importe = importe,
             stringsAsFactors = FALSE, ...)

# ── 1. Buckets without gaps or doubles ──────────────────────────────────────
test_that("1. los tramos toman 0, 1, 30, 31, 60, 61, 90, 91 sin huecos ni dobles", {
  hoy <- as.Date("2026-12-07")   # a Monday
  cols <- escalera_columnas(hoy)
  dias <- c(0, 1, 30, 31, 60, 61, 90, 91)
  got <- escalera_columna_de(hoy - dias, cols)
  expect_identical(got, c("s0", "v1", "v1", "v2", "v2", "v3", "v3", "v4"))
  expect_identical(escalera_columna_de(as.Date(NA), cols), "sin_fecha")
  # Every day from 400 back to 400 ahead, for 40 different "today"s (every
  # weekday, month ends, a year end): exactly one column each (it stops
  # otherwise), the weeks Monday-Sunday, the months real ones.
  for (h in as.list(c(as.Date("2026-12-01") + 0:30, as.Date(c("2027-01-31", "2027-02-28", "2028-02-29",
                                                            "2026-11-30", "2026-12-31", "2027-03-01", "2026-09-03",
                                                            "2026-12-04", "2026-12-06"))))) {
    cols <- escalera_columnas(h)
    x <- escalera_columna_de(h + (-400:400), cols)
    expect_false(anyNA(x))
    expect_false(any(x == "sin_fecha"))
    sem <- cols[cols$tipo == "semana", ]
    expect_identical(nrow(sem), 4L)
    expect_identical(sem$desde[1], h)
    expect_true(all(format(sem$hasta, "%u") == "7"))                       # every week ends on Sunday
    expect_true(all(format(sem$desde[-1], "%u") == "1"))                   # and the next starts on Monday
    me <- cols[cols$tipo == "mes", ]
    expect_identical(nrow(me), 3L)
    expect_identical(me$desde[1], sem$hasta[4] + 1)                       # no gap after the 4th week
    expect_true(all(format(me$hasta + 1, "%d") == "01"))                   # every month column ends a month
    expect_identical(cols$desde[cols$clave == "despues"], me$hasta[3] + 1)
    expect_identical(x[401], "s0")                                         # today = this week (day 0)
  }
})

# ── 2. Titles ───────────────────────────────────────────────────────────────
test_that("2. títulos: el mes real («dic (resto)», «ene»), nunca «Mes 1»", {
  cols <- escalera_columnas(as.Date("2026-12-01"))   # 4th week ends Sun 27 Dec: 28-31 Dec left
  me <- cols$titulo[cols$tipo == "mes"]
  expect_identical(me, c(tr("tablas.escalera.col.mes_resto", mes = tr("comun.mes.12")), tr("comun.mes.1"), tr("comun.mes.2")))
  expect_false(any(grepl("Mes [0-9]", cols$titulo)))
  # 4th week ending on the month's last day: no "resto", three whole months.
  h <- as.Date("2027-01-04")   # Monday; weeks to Sun 31 Jan
  cols <- escalera_columnas(h)
  expect_identical(cols$titulo[cols$tipo == "mes"], c(tr("comun.mes.2"), tr("comun.mes.3"), tr("comun.mes.4")))
  expect_identical(cols$titulo[cols$clave == "s0"], tr("tablas.escalera.col.semana", desde = "4", hasta = paste("10", tr("comun.mes.1"))))
  expect_identical(cols$titulo[cols$clave == "v4"], tr("tablas.escalera.col.v4"))
  # Oldest overdue first, then the weeks.
  expect_identical(cols$clave[1:5], c("v4", "v3", "v2", "v1", "s0"))
})

# ── 3. Rescheduled ──────────────────────────────────────────────────────────
test_that("3. lo reprogramado en HopDesk cae en su columna nueva (FechaEff, no el vencimiento del ERP)", {
  hoy <- as.Date("2026-12-07")
  df <- inv("AP", "ACEROS", "MXN", hoy + 10, 500)
  df$FechaVenc_Original <- hoy - 45                 # the ERP says 45 days overdue
  t <- escalera_tabla(df, hoy, "AP")$datos
  expect_equal(t$s1[t$Contraparte == "ACEROS"], 500)
  expect_equal(t$v2[t$Contraparte == "ACEROS"], 0)
})

# ── 4. Sums ─────────────────────────────────────────────────────────────────
mezcla <- function(hoy) rbind(
  inv("AR", "ACME", "MXN", hoy - 5, 100), inv("AR", "ACME", "MXN", hoy + 3, 50), inv("AR", "ACME", "MXN", hoy + 300, 7),
  inv("AR", "BETA", "MXN", hoy - 95, 1000), inv("AR", "BETA", "MXN", NA, 11),
  inv("AR", "ACME", "USD", hoy + 20, 40),
  inv("AP", "ACEROS", "MXN", hoy - 1, 30), inv("AP", "ACEROS", "MXN", hoy + 60, 70),
  inv("AP", "SOFT", "USD", hoy - 31, 5))
test_that("4. la fila suma el saldo abierto; el total por moneda y libro es el saldo; Neto = CxC − CxP", {
  hoy <- as.Date("2026-12-07")
  df <- mezcla(hoy)
  r <- escalera_tabla(df, hoy, c("AR", "AP"))
  t <- r$datos; claves <- r$columnas$clave
  expect_true("sin_fecha" %in% claves)                                    # there is an undated one
  datos <- t[t$.resumen == "", ]
  # Each row: its columns add up to Total = the counterparty's open balance.
  for (i in seq_len(nrow(datos))) {
    p <- strsplit(datos$id[i], "|", fixed = TRUE)[[1]]
    saldo <- sum(df$Importe[df$Moneda == p[1] & df$Ledger == p[2] & df$Parte == p[3]])
    expect_equal(sum(unlist(datos[i, claves])), saldo, info = datos$id[i])
    expect_equal(datos$Total[i], saldo, info = datos$id[i])
  }
  # Per currency and ledger: the ladder's total is the open balance.
  for (mo in c("MXN", "USD")) for (l in c("AR", "AP")) {
    k <- datos$Moneda == mo & grepl(paste0("^", mo, "\\|", l, "\\|"), datos$id)
    expect_equal(sum(datos$Total[k]), sum(df$Importe[df$Moneda == mo & df$Ledger == l]), info = paste(mo, l))
  }
  # Neto per currency, column by column.
  n <- t[t$id == "neto|MXN", ]
  expect_identical(n$.resumen, "neto")
  for (c in claves) {
    ar <- sum(datos[[c]][datos$Moneda == "MXN" & grepl("\\|AR\\|", datos$id)])
    ap <- sum(datos[[c]][datos$Moneda == "MXN" & grepl("\\|AP\\|", datos$id)])
    # neither ledger with an amount: blank (NA), never a "0"
    expect_equal(n[[c]], if (ar == 0 && ap == 0) NA_real_ else ar - ap, info = c)
  }
  expect_true("neto|USD" %in% t$id)
  # Cells: an id only where there is something to open; none on Neto.
  expect_identical(t$v4.id[t$id == "MXN|AR|BETA"], "MXN|AR|BETA||v4")
  expect_identical(t$s0.id[t$id == "MXN|AR|BETA"], "")
  expect_true(all(unlist(n[paste0(claves, ".id")]) == ""))
  # The invoices behind a cell add up to the cell.
  m <- escalera_marcar(df, hoy)
  f <- escalera_facturas_celda(m, "MXN|AR|ACME||s0")
  expect_equal(sum(f$Importe), t$s0[t$id == "MXN|AR|ACME"])
  expect_identical(nrow(escalera_facturas_celda(m, "basura")), 0L)
  # Without an undated invoice there is no "Sin fecha" column.
  expect_false("sin_fecha" %in% escalera_tabla(df[!is.na(df$FechaEff), ], hoy)$columnas$clave)
})

test_that("5. sin CxC no hay filas de CxC ni Neto", {
  hoy <- as.Date("2026-12-07")
  t <- escalera_tabla(mezcla(hoy), hoy, "AP")$datos
  expect_false(any(grepl("\\|AR\\|", t$id)))
  expect_false(any(t$.resumen == "neto"))
  expect_true(any(grepl("\\|AP\\|", t$id)))
  # Nothing visible: an empty table with its columns.
  v <- escalera_tabla(mezcla(hoy), hoy, character())$datos
  expect_identical(nrow(v), 0L)
  expect_true(all(c("v1", "s0", "Total") %in% names(v)))
})

# ── 6. IC blocks ────────────────────────────────────────────────────────────
test_that("6. IC: Terceros + Grupo = Total, sin repetir; sin registro IC el Grupo queda vacío", {
  df <- data.frame(.fid = c("a", "b", "c", "d"), Ledger = "AP", stringsAsFactors = FALSE)
  ter <- c("a", "c")
  t <- escalera_bloque(df, ter, "terceros"); g <- escalera_bloque(df, ter, "grupo"); tot <- escalera_bloque(df, ter, "total")
  expect_setequal(c(t$.fid, g$.fid), tot$.fid)
  expect_length(intersect(t$.fid, g$.fid), 0L)
  # No registry: apply_ic_filter(exclude) gives all back -> all third
  # parties, the group empty (asking it for "only IC" would also give all).
  d <- data.frame(`Código de proveedor` = c("P1", "P2"), Parte = c("X", "Y"), Empresa = "NTS",
                  check.names = FALSE, stringsAsFactors = FALSE)
  d$.fid <- c("x", "y")
  ex <- suppressMessages(apply_ic_filter(d, mode = "exclude", code_col = "Código de proveedor",
                                         ic_codes = character(), ic_rfcs = character(), cmap = c()))
  solo <- suppressMessages(apply_ic_filter(d, mode = "only", code_col = "Código de proveedor",
                                           ic_codes = character(), ic_rfcs = character(), cmap = c()))
  expect_identical(nrow(solo), 2L)                                        # the trap
  expect_identical(nrow(escalera_bloque(d, ex$.fid, "grupo")), 0L)        # our Grupo: empty
  # The block comes from the global filter: Sin IC / Con IC / Solo IC.
  expect_identical(escalera_bloque_de_ic("exclude"), "terceros")
  expect_identical(escalera_bloque_de_ic("include"), "total")
  expect_identical(escalera_bloque_de_ic("only"), "grupo")
  expect_identical(escalera_bloque_de_ic(NULL), "terceros")
  expect_identical(escalera_bloque_de_ic(NA_character_), "terceros")
})

test_that("6c. Neto: en blanco donde ningún libro tiene monto; 0 si se cancelan", {
  hoy <- as.Date("2026-12-07")
  df <- data.frame(Ledger = c("AR", "AP", "AR", "AP"), Parte = c("C", "P", "C2", "P2"), Moneda = "MXN",
                   Importe = c(100, 40, 70, 70), FechaEff = hoy - c(10, 10, 40, 40), stringsAsFactors = FALSE)
  t <- escalera_tabla(df, hoy, c("AR", "AP"))$datos
  n <- t[t$id == "neto|MXN", ]
  expect_equal(n$v1, 60)                 # 100 - 40
  expect_equal(n$v2, 0)                  # 70 - 70: amounts on both sides, a real 0
  expect_true(is.na(n$s0) && is.na(n$v4) && is.na(n$despues))   # nothing there: blank
  expect_equal(n$Total, 60)
  # The engine paints NA blank and the summary's 0 as "0".
  col <- col_dinero("s0", "x", moneda = "Moneda", formato = "compacto", cero = "vacio")
  expect_identical(unclass(col$valores(c(NA, 5000), c("MXN", "MXN"))$mostrar)[1], "")
})

test_that("6b. el pie: corte de SAP por libro, solo los libros que se ven", {
  info <- list(AR = list(ts = as.POSIXct("2026-12-07 15:00:00", tz = "UTC")), AP = NULL)
  x <- escalera_corte(info, c("AR", "AP"), zona = "America/Mexico_City")
  expect_match(x, "07/12/2026 09:00", fixed = TRUE)
  expect_match(x, tr("tablas.escalera.libro.ar"), fixed = TRUE)
  expect_false(grepl(tr("tablas.escalera.libro.ap"), x, fixed = TRUE))
  expect_null(escalera_corte(info, "AP"))
  expect_null(escalera_corte(NULL, c("AR", "AP")))
})

# ── 7. The screen ───────────────────────────────────────────────────────────
# The global IC filter (Sin IC / Con IC / Solo IC), as app.R's input$ic_mode.
ic_global <- shiny::reactiveVal("exclude")
compartido <- function(tier = NULL) {
  de <- function(l) reactive({ d <- facturas0; d[d$Ledger == l, setdiff(names(d), "Ledger"), drop = FALSE] })
  s <- list(interco_v2 = reactive(list()), tags_db = reactive(tags0), pagar_hoy_db = reactive(agenda0),
            ic_mode = list(AR = function() ic_global(), AP = function() ic_global()),
            df_combined_AR = de("AR"), df_combined_AP = de("AP"),
            empresa_sel = reactive(c("NTS", "NCS")), company_map = reactive(CMAP),
            current_user = reactive("luis"), sap_data = reactive(crudos0), amount_col = reactive("Saldo vencido"),
            sap_snapshot_info = reactive(list(AR = list(ts = Sys.time()), AP = list(ts = Sys.time()))))
  if (!is.null(tier)) s$tier_efectivo <- reactive(tier)
  s
}
abierto <- function(l, mo) {
  d <- facturas0[facturas0$Ledger == l & facturas0$Moneda == mo & !facturas0$confirmed, ]
  sum(abs(d[["Saldo vencido"]]))
}

test_that("7a. pantalla: la escalera cuadra con el saldo abierto; IC aparte; clic abre sus facturas", {
  testServer(vencidosServer, args = list(shared = compartido(), accion_factura = function(...) NULL), {
    # The ladder has no IC selector of its own: the global filter rules it.
    expect_null(input$bloque)
    ic_global("include"); session$setInputs(vista = "escalera")
    t <- esc_tabla()$datos; datos <- t[t$.resumen == "", ]
    for (mo in c("MXN", "USD")) for (l in c("AR", "AP"))
      expect_equal(sum(datos$Total[grepl(paste0("^", mo, "\\|", l, "\\|"), datos$id)]), abierto(l, mo), info = paste(mo, l))
    expect_true(all(c("neto|MXN", "neto|USD") %in% t$id))
    # The paid one (1003) is out: ACME's MXN row is 12000 + 8000 + 400.
    expect_equal(datos$Total[datos$id == "MXN|AR|ACME LOGISTICA"], 20400)
    # The fixture's intercompany row (NETWORKS CARGO is a company of the group).
    expect_true("MXN|AP|NETWORKS CARGO" %in% datos$id)
    ic_global("exclude"); session$flushReact()
    expect_false("MXN|AP|NETWORKS CARGO" %in% esc_tabla()$datos$id)
    ic_global("only"); session$flushReact()
    g <- esc_tabla()$datos
    expect_identical(g$id[g$.resumen == ""], "MXN|AP|NETWORKS CARGO")
    # A click on ACME's this-week-or-overdue cell: its invoices, nothing else.
    ic_global("include"); session$flushReact()
    t <- esc_tabla()$datos
    k <- names(t)[endsWith(names(t), ".id")]
    celda <- unlist(t[t$id == "MXN|AR|ACME LOGISTICA", k]); celda <- celda[nzchar(celda)][1]
    session$setInputs(`escalera-accion` = list(accion = "ver_facturas", ids = list(), celda = celda, de = "celda", nonce = 1))
    f <- esc_sel()
    expect_false(is.null(f))
    expect_true(all(f$Parte == "ACME LOGISTICA" & f$Moneda == "MXN" & f$Ledger == "AR"))
    col <- strsplit(celda, "||", fixed = TRUE)[[1]][2]
    expect_equal(sum(f$Importe), t[[col]][t$id == "MXN|AR|ACME LOGISTICA"])
    # The footer says the cut-off, the age rule and the rescheduled rule.
    pie <- paste(as.character(output$escalera_pie$html), collapse = "")
    expect_match(pie, tr("tablas.escalera.pie.antiguedad"), fixed = TRUE)
    expect_match(pie, tr("tablas.escalera.pie.reprogramado"), fixed = TRUE)
  })
})

test_that("7b. pantalla: un nivel que solo ve CxP no ve CxC ni el Neto", {
  solo_ap <- Filter(function(t) nivel_ve_libro(t, "AP") && !nivel_ve_libro(t, "AR"), niveles_cliente())
  skip_if(!length(solo_ap), "ningún nivel ve solo CxP")
  testServer(vencidosServer, args = list(shared = compartido(solo_ap[[1]]), accion_factura = function(...) NULL), {
    ic_global("include"); session$setInputs(vista = "escalera")
    t <- esc_tabla()$datos
    expect_false(any(grepl("\\|AR\\|", t$id)))
    expect_false(any(t$.resumen == "neto"))
    expect_true(any(grepl("\\|AP\\|", t$id)))
  })
})
