# =============================================================================
# tests/test_t136_moneda_reporte.R
# T136 (TEMA 4b, point 6): in the Reporte PDF, everything that identifies a
# currency uses its role moneda-k by the client's order, the same as the
# app (the Coordinador, 2026-12-03):
#   T  the 2 total boxes: both the header's navy, a 4 px stripe of moneda-k
#   C  the account cards: border, sparkline and badge (with its tint)
#   G  the group columns' headers and P the Pulse's labels: tint + moneda-k
#   O  a client in USD: USD is moneda-1 in the report too
#   L  the callers pass the session's order; the downloads the client's base
# Run from project root:  Rscript tests/test_t136_moneda_reporte.R
# =============================================================================
cat("=== test_t136_moneda_reporte ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/reporte_fixture.R")
source("R/tema_contraste.R")
leer <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

ng <- reporte_ng()
bals <- data.frame(cuenta_id = ng$cuentas$id, empresa = ng$cuentas$Empresa, alias = ng$cuentas$alias,
                   banco = c("BanBajío", "BanBajío", "BBVA", "BBVA"), moneda = ng$cuentas$Moneda,
                   saldo_inicial = ng$cuentas$saldo_inicial, saldo = ng$cuentas$saldo_inicial + c(1000, 2000, 3000, 4000),
                   stringsAsFactors = FALSE)
movs <- ng$movs
desde <- lubridate::floor_date(REPORTE_HOY, "month"); hasta <- REPORTE_HOY
pintar <- function(orden, tema = "clasico", monedas = c("MXN", "USD"))
  .build_report_html(bals, movs, desde, hasta, as.POSIXct("2026-11-17 09:00:00"), monedas = monedas,
                     tema = tema, orden_colores = orden)
cl <- function(rol, t = "clasico") tolower(tema_color(rol, t))
h  <- tolower(pintar(c("MXN", "USD", "EUR")))

# ── T. Total boxes ───────────────────────────────────────────────────────────
navy <- sprintf(".tot-box.mon1,.tot-box.mon2{background:linear-gradient(135deg,%s 0%%,%s 100%%);",
                cl("leg-encabezado-0d1b3e"), cl("leg-encabezado-hover-1e4080"))
ok("T: both total boxes are the header's navy", grepl(navy, h, fixed = TRUE))
ok("T: no green box any more", !grepl(sprintf("}.tot-box.mon2{background:linear-gradient(135deg,%s", cl("leg-exito-texto-064e3b")), gsub("\\s+", "", h), fixed = TRUE))
ok("T: each box carries its currency's role (MXN moneda-1, USD moneda-2)",
   grepl('class="tot-box mon1 moneda-1"', h, fixed = TRUE) && grepl('class="tot-box mon2 moneda-2"', h, fixed = TRUE))
ok("T: the stripe is 4 px of the role's colour (Clásico: USD blue #185FA5)",
   grepl(sprintf(".tot-box.moneda-2{border-top:4px solid %s;}", cl("moneda-2")), h, fixed = TRUE) &&
     identical(cl("moneda-2"), "#185fa5"))
ok("T: the white text on the navy reads (>= 4.5 on both ends of the gradient, every theme)",
   all(vapply(names(HD_TEMAS), function(t) min(tema_contraste(tema_color("encabezado-texto", t), tema_color("leg-encabezado-0d1b3e", t)),
                                                 tema_contraste(tema_color("encabezado-texto", t), tema_color("leg-encabezado-hover-1e4080", t))) >= 4.5,
              logical(1))))

# ── C. Cards ─────────────────────────────────────────────────────────────────
usd <- regmatches(h, regexpr(sprintf('<div class="acct-card" style="border-left:4px solid %s;[\\s\\S]*?</span>\\s*</div>', cl("moneda-2")), h, perl = TRUE))
ok("C: a USD card: border moneda-2, its tinted background, its badge (tint + moneda-2)",
   length(usd) == 1L && grepl(tolower(tema_mezcla("moneda-2", 12, "clasico")), usd, fixed = TRUE) &&
     grepl(sprintf('class="acct-badge" style="background:%s;color:%s;">usd<', tolower(tema_mezcla("moneda-2", 13, "clasico")), cl("moneda-2")), usd, fixed = TRUE))
ok("C: no old per-place colour is left in the module",
   !grepl("por_lugar|moneda_colors|moneda_light|moneda_text", leer("R/reporte_module.R")))
ok("C: the cards' colours come from moneda_color(doc = TRUE) with the order",
   grepl("mon_col   <- function(m) moneda_color(m, orden_colores, doc = TRUE)", leer("R/reporte_module.R"), fixed = TRUE) &&
     grepl("badge_bg  <- mon_tinte(mono)", leer("R/reporte_module.R"), fixed = TRUE))

# ── G / P. Group columns and the Pulse's labels ─────────────────────────────
ok("G: the group columns' headers by role, with a 13 % tint",
   grepl('class="group-col-hdr group-col-moneda-1"', h, fixed = TRUE) &&
     grepl(sprintf(".group-col-moneda-2{background:%s;color:%s;}", tolower(tema_mezcla("moneda-2", 13, "clasico")), cl("moneda-2")), h, fixed = TRUE))
ok("P: the Pulse's labels by the client's order",
   grepl(sprintf(".pulse-moneda-2-label{background:%s;color:%s;}", tolower(tema_mezcla("moneda-2", 13, "clasico")), cl("moneda-2")), h, fixed = TRUE) &&
     grepl('lbl_class <- paste0("pulse-", lbl_rol, "-label")', leer("R/reporte_module.R"), fixed = TRUE) &&
     grepl(".build_pulse_pages(pulse, gen_label, orden_colores)", leer("R/reporte_module.R"), fixed = TRUE))
ok("P: the Pulse's KPIs keep their sense colours (in green, out amber)",
   grepl(sprintf(".pulse-kpi-in{background:linear-gradient(135deg,%s", cl("leg-exito-texto-064e3b")), h, fixed = TRUE))

# ── O. A client in USD ───────────────────────────────────────────────────────
hu <- tolower(pintar(c("USD", "MXN"), monedas = c("USD", "MXN")))
ok("O: a client in USD: its box is moneda-1", grepl('class="tot-box mon1 moneda-1"', hu, fixed = TRUE) &&
     grepl("tot-box mon1 moneda-1\">", hu, fixed = TRUE))
hx <- tolower(pintar(c("USD", "MXN")))
ok("O: the order is the client's, not the report's: MXN shown first is still moneda-2 in a USD client",
   grepl('class="tot-box mon1 moneda-2"', hx, fixed = TRUE) && grepl('class="tot-box mon2 moneda-1"', hx, fixed = TRUE))
ok("O: ...and so are the group columns: the first (MXN) column is moneda-2, the second (USD) moneda-1",
   identical(regmatches(hx, gregexpr('class="group-col-hdr group-col-[a-z0-9-]+"', hx))[[1]][1:2],
             c('class="group-col-hdr group-col-moneda-2"', 'class="group-col-hdr group-col-moneda-1"')))
hd <- tolower(.build_report_html(bals, movs, desde, hasta, as.POSIXct("2026-11-17 09:00:00"), monedas = c("USD", "MXN"), tema = "clasico"))
ok("O: a direct call with no order paints by the report's own order (USD shown first is moneda-1)",
   grepl('class="tot-box mon1 moneda-1"', hd, fixed = TRUE) && grepl('class="tot-box mon2 moneda-2"', hd, fixed = TRUE))
hm <- tolower(pintar(c("MXN", "USD"), tema = "marca"))
ok("O: in Marca the roles take Marca's colours", grepl(sprintf(".tot-box.moneda-2{border-top:4px solid %s;}", cl("moneda-2", "marca")), hm, fixed = TRUE))

# ── L. Callers ───────────────────────────────────────────────────────────────
src <- leer("R/reporte_module.R")
ok("L: the 3 calls pass the session's order",
   lengths(regmatches(src, gregexpr("orden_colores = (isolate\\()?monedas_orden_sesion\\(shared, bals(_sel)?\\$moneda\\)", src))) == 3L)
ok("L: the 2 downloads put the client's base first (they took MXN)",
   lengths(regmatches(src, gregexpr("monedas_en_datos(bals_sel$moneda, isolate(moneda_base()))", src, fixed = TRUE))) == 2L)

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
