# =============================================================================
# tests/test_t151_sap_por_libro.R
# T151: the weekly emails measure SAP's freshness per ledger (AR, AP).
#   - Friday closes each ledger on its own date, against Monday's date of
#     that ledger; one ledger without new data leaves only its own side
#     without a close (a note on its card), never the whole email.
#   - "Sin cierre" for everything only when no ledger has new data, with
#     the real date of the data (never "desde el lunes").
#   - A client is left out only when BOTH ledgers are stale.
#   - The footer names each ledger's date when they differ by over a day.
#   - A recipient without CxC never reads about Cobranza.
#   - Monday names a stale ledger; semana.rds keeps one date per ledger,
#     and an old semana.rds (one date) still works.
# Invented data (the T45 fixture); S3 is the in-memory store. No network.
#
# Run from project root:  Rscript tests/test_t151_sap_por_libro.R
# =============================================================================
cat("=== test_t151_sap_por_libro ===\n\n")
source("tests/helpers/s3_memoria.R")
for (e in parse("R/global.R"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(as.character(e[[2]]), "S3_KEYS_CRITICAL"))
    eval(e, globalenv())
suppressPackageStartupMessages({ library(shiny); library(tidyr); library(stringr); library(lubridate) })
source("R/i18n.R")
source("R/monedas.R")
source("R/zona.R")   # ZONA_OMISION: tz default of the SAP-per-ledger helpers (T151b)
source("R/tier_registry.R")
source("R/permisos.R")
source("R/avisos.R")
source("R/erp_connector_registry.R")
suppressMessages({
  source("R/empresas_identidad.R")
  source("R/data_pipeline.R")
  source("R/pasivos_engine.R")
  source("R/pasivos_calendar_glue.R")
  source("R/pasivos_schemas.R")
  source("R/pasivos_persistence.R")
  source("R/bancos_persistence.R")
  source("R/cashflow_export_module.R")
  source("R/catalogo_mercado.R"); source("R/fx_banxico.R")
  source("R/fx_tipos.R")
})
source("R/panorama_datos.R")
source("R/ui_components.R")
source("R/avisos_umbrales.R")
source("R/tema_registro.R")   # CORREO_COLORES comes from the theme registry (TEMA 4b)
source("R/avisos_correos.R")
source("R/avisos_datos.R")
source("R/avisos_logros.R")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
tiene <- function(h, ...) all(vapply(c(...), function(s) grepl(s, h, fixed = TRUE), logical(1)))
limpio <- function(x) !grepl("avisos\\.correo\\.|semana\\.tarjeta\\.|\\{[a-z_0-9]+\\}", x)

LUNES <- as.Date("2026-11-16"); VIERNES <- LUNES + 4L
FC <- as.Date("2026-10-30")   # every invoice's posting date
CMAP <- c(NL = "NL Transportes", NG = "NG Logística")
fin <- list(idioma = "es", ver_cxc = TRUE)
com <- list(idioma = "es", ver_cxc = FALSE)
eng <- list(idioma = "en", ver_cxc = TRUE)

fila <- function(tipo, doc, parte, monto, fecha, moneda = "MXN", source = "sap", pid = NA_character_)
  tibble::tibble(Tipo = tipo, Empresa = "NL Transportes", Documento = doc, Parte = parte, Moneda = moneda,
                 `Fecha de contabilización` = FC, Saldo_original = monto, `Saldo vencido` = monto,
                 source = source, id = NA_character_, provision_id = pid, FechaEff = as.Date(fecha),
                 FechaVenc_Original = as.Date(fecha), `Código de cliente` = NA_character_)
conf <- function(tipo, doc, parte, importe, fecha, codigo = NA_character_, moneda = "MXN", pid = NA_character_)
  tibble::tibble(confirmacion_id = paste0("c", doc), empresa = "NL Transportes", documento = doc, parte = parte,
                 codigo = codigo, importe = importe, moneda = moneda, fecha = as.Date(fecha), tipo = tipo,
                 eliminado = FALSE, action = NA_character_, fecha_factura = FC, provision_id = pid)

# ── Friday fixture: Monday's plan and Friday's state ─────────────────────────
plan <- dplyr::bind_rows(
  fila("AR", "A1", "Cliente Uno", 400, LUNES + 1),     # collected
  fila("AR", "A2", "Cliente Dos", 300, LUNES + 2),     # moved to Dec 2
  fila("AR", "A3", "Cliente Tres", 200, LUNES + 2),    # still open, date passed: atrasado
  fila("AR", "A4", "Cliente Cuatro", 150, LUNES + 3),  # amount went up to 180: cambio
  fila("AR", "A5", "Cliente Cinco", 120, LUNES + 3),   # no longer open in the ERP, not confirmed: liquidado
  fila("AR", "A7", "Cliente Siete", 200, LUNES + 2),   # balance down to 150: 50 liquidado, 150 atrasado
  fila("AR", "M1", "Cliente Manual", 90, LUNES + 2, source = "manual"),  # a HopDesk row deleted: cambio
  fila("AR", "A6", "Cliente Seis", 60, LUNES + 5),     # due on Saturday, unchanged: not late yet
  fila("AP", "P1", "Proveedor Uno", 500, LUNES + 1),   # paid (83% of what was paid)
  fila("AP", "P2", "Proveedor Dos", 100, LUNES + 2),   # paid
  fila("AP", "PROV_pv1", "Banco Uno", 50, LUNES + 3, source = "provision", pid = "pv1"),  # liability: committed, paid
  fila("AP", "PROV_pv2", "Cotización A", 70, LUNES + 3, source = "provision", pid = "pv2"),  # requisition: plan
  fila("AP", "PROV_pv3", "Manual suelta", 30, LUNES + 3, source = "provision", pid = "pv3"))  # manual: plan
semana <- list(lunes = LUNES, moneda_base = "MXN", vencidos_pct = 10, filas = plan)
hoy_df <- dplyr::bind_rows(
  fila("AR", "A2", "Cliente Dos", 300, "2026-12-02"),
  fila("AR", "A3", "Cliente Tres", 200, LUNES + 2),
  fila("AR", "A4", "Cliente Cuatro", 180, LUNES + 3),
  fila("AR", "A7", "Cliente Siete", 150, LUNES + 2),
  fila("AR", "A6", "Cliente Seis", 60, LUNES + 5),
  fila("AR", "N1", "Cliente Sig", 900, LUNES + 8),
  fila("AP", "N2", "Proveedor Sig", 700, LUNES + 9))
hoy_df$`Saldo_original`[hoy_df$Documento == "A4"] <- 150
bancos <- dplyr::bind_rows(
  conf("cobro", "A1", "Cliente Uno", 400, LUNES + 1),
  conf("pago", "P1", "Proveedor Uno", 500, LUNES + 1),
  conf("pago", "P2", "Proveedor Dos", 100, LUNES + 2),
  conf("cobro", "X9", "Cliente Nuevo", 80, LUNES + 3, codigo = "C999"),     # outside the plan
  conf("pago", "X8", "NG Logística", 1000, LUNES + 3, codigo = "P777"))     # intercompany (by name)
provs <- tibble::tibble(id = c("pv1", "pv2", "pv3"), estado = c("item_confirmed", "provisional", "provisional"),
                        liability_id = c("L1", NA, NA), origin = c("rule", "manual", "manual"))
sh <- list(company_map = function() CMAP, bancos_confirmados = function() bancos, papelera_rv = function() NULL,
           pasivos_provisions_db = function() provs,
           interco_v2 = function() list(ar_prefix = "C", ap_prefix = "P", companies = list(), rfcs = character()))
SAP <- as.POSIXct("2026-11-20 14:12:00", tz = "UTC")


# Times in UTC; Mexico City is UTC-6 in November.
S13   <- as.POSIXct("2026-11-13 18:03:00", tz = "UTC")   # viernes 13, 12:03
S18   <- as.POSIXct("2026-11-18 20:00:00", tz = "UTC")   # miércoles 18
S20AR <- as.POSIXct("2026-11-20 15:00:00", tz = "UTC")   # viernes 20, 09:00
S20AP <- as.POSIXct("2026-11-20 14:15:00", tz = "UTC")   # viernes 20, 08:15
libros <- function(ar, ap) c(AR = ar, AP = ap)
# Monday planned with both ledgers as of Friday 13 (per ledger, T151).
semana_l <- modifyList(semana, list(sap_fecha = libros(S13, S13)))
# The base: the same week before T151 (one date, Friday's), for comparison.
dv0 <- correo_datos_viernes(semana, hoy_df, sh, VIERNES, SAP, url = "https://x", req_ids = "pv2")

cat("-- el caso del viernes 4 (aquí, AR al 13 y AP al 20) --\n")
dv1 <- correo_datos_viernes(semana_l, hoy_df, sh, VIERNES, libros(S13, S20AP), url = "https://x", req_ids = "pv2")
ok("hay cierre: el de pagos; cobros queda sin cierre (solo ese libro)",
   isFALSE(dv1$sin_cierre) && identical(dv1$sin_cierre_libros, "AR") &&
     is.na(dv1$cortes[["AR"]]) && dv1$cortes[["AP"]] == VIERNES)
ok("el cierre de pagos es el mismo que con los dos libros al día (650 pagado, 3 partidas)",
   identical(dv1$pagos, dv0$pagos) && identical(dv1$atrasados_pagos, dv0$atrasados_pagos) &&
     dv1$titular$pagado == 650 && dv1$pagos_total == 3L && isTRUE(dv1$titular$hay_pagos))
ok("las filas de cobros quedan fuera del cierre: nada cobrado, atrasado ni reprogramado",
   !length(dv1$cobros) && !isTRUE(dv1$titular$hay_cobros) && !nrow(dv1$atrasados_cobros) &&
     !nrow(dv1$reprog_cobros) && dv1$cobros_total == 0L && all(dv1$partidas_fila$tipo == "AP"))
ok("el historial guarda NA (no 0) en cobros: una semana sin medir no es una semana sin atrasos", {
  h <- correo_historial_fila(dv1); is.na(h$atrasado_cobros) && is.na(h$atrasado_cobros_n) && !is.na(h$atrasado_pagos)
})
ok("Desempeño: sin línea de cobros esta semana; la de pagos sigue",
   is.null(dv1$desempeno$cobros) && !is.null(dv1$desempeno$pagos))
ok("la mediana de Desempeño salta las semanas sin cierre de ese libro (NA)", {
  hist <- tibble::tibble(lunes = LUNES - 7L * 1:3, moneda = "MXN", atrasado_cobros = c(NA, 100, 300),
                         atrasado_cobros_n = c(NA, 1L, 2L), atrasado_pagos = 0, atrasado_pagos_n = 0L, vencidos_pct = 10)
  x <- correo_desempeno(dv0, hist)$cobros
  is.na(x$semana_pasada) && x$mediana == 200
})
ok("el radar de SAP mira la fecha más reciente", dv1$datos_sap == S20AP && is.null(names(dv1$datos_sap)))
h1 <- correo_viernes_html(dv1, fin)
ok("Finanzas: el titular sale con pagos; la tarjeta de cobros dice que su SAP no se actualizó y desde cuándo",
   tiene(h1, "Se pagaron", "Cobranza: SAP sin actualizar desde el viernes 13", "<i>sin cierre de cobros esta semana</i>"))
ok("el pie lleva las dos fechas (difieren más de un día)",
   tiene(h1, "Cobranza al ", "Pagos al ", "12:03", "08:15"))
ok("nunca «desde el lunes» ni «sin cierre» de todo el correo",
   !grepl("desde el lunes", h1, fixed = TRUE) && !grepl("Los datos de SAP son del", h1, fixed = TRUE) && limpio(h1))
hc <- correo_viernes_html(dv1, com)
ok("receptor sin CxC: ni una mención de Cobranza; su pie, solo la fecha de pagos",
   !grepl("Cobranza", hc, fixed = TRUE) && !grepl("12:03", hc, fixed = TRUE) &&
     tiene(hc, "Se pagaron", "Datos de SAP al", "08:15") && limpio(hc))
he <- correo_viernes_html(dv1, eng)
ok("en inglés también, sin claves ni marcadores sueltos",
   tiene(he, "Collections: SAP not refreshed since", "Collections as of", "Payments as of") && limpio(he))

cat("\n-- ambos frescos, ambos viejos, solo pagos viejo --\n")
dv2 <- correo_datos_viernes(semana_l, hoy_df, sh, VIERNES, libros(S20AR, S20AP), url = "https://x", req_ids = "pv2")
ok("los dos libros con datos nuevos: el mismo cierre que antes de la T151", all(vapply(
  c("cobros", "pagos", "titular", "atrasados_cobros", "atrasados_pagos", "reprog_cobros", "reprog_pagos",
    "concentracion", "fuera", "planes", "pagos_conf", "pagos_total", "partidas_fila", "corte", "desempeno"),
  function(k) identical(dv2[[k]], dv0[[k]]), logical(1))) && !length(dv2$sin_cierre_libros))
h2 <- correo_viernes_html(dv2, fin)
ok("y una sola fecha en el pie (a menos de un día), sin notas de SAP",
   tiene(h2, "Datos de SAP al") && !grepl("Cobranza al|sin actualizar", h2) && limpio(h2))
dv3 <- correo_datos_viernes(semana_l, hoy_df, sh, VIERNES, libros(S13, S13), url = "https://x", req_ids = "pv2")
h3 <- correo_viernes_html(dv3, fin)
ok("ningún libro con datos nuevos: sin cierre, con la fecha real y la sugerencia de actualizar",
   isTRUE(dv3$sin_cierre) &&
     tiene(h3, "Los datos de SAP son del viernes 13", "<i>sin cierre esta semana</i>", "actualizador de SAP", "La semana que entra") &&
     !grepl("desde el lunes", h3, fixed = TRUE) && !grepl("PLAN DEL LUNES", h3, fixed = TRUE) && limpio(h3))
dv4 <- correo_datos_viernes(semana_l, hoy_df, sh, VIERNES, libros(S20AR, S13), url = "https://x", req_ids = "pv2")
h4f <- correo_viernes_html(dv4, fin); h4c <- correo_viernes_html(dv4, com)
ok("solo pagos sin datos nuevos: Finanzas ve el cierre de cobros y la nota en pagos",
   identical(dv4$sin_cierre_libros, "AP") && identical(dv4$cobros, dv0$cobros) &&
     tiene(h4f, "Se cobraron", "Pagos: SAP sin actualizar desde el viernes 13", "sin cierre de pagos esta semana") && limpio(h4f))
ok("y quien no ve CxC no tiene cierre: su titular «sin cierre» con la fecha de pagos",
   tiene(h4c, "Los datos de SAP son del viernes 13", "sin cierre esta semana") &&
     !grepl("Cobranza|Se cobraron|PLAN DEL LUNES", h4c) && limpio(h4c))

cat("\n-- cada libro con su corte --\n")
dv5 <- correo_datos_viernes(semana_l, hoy_df, sh, VIERNES, libros(S20AR, S18), url = "https://x", req_ids = "pv2")
ok("AR al viernes y AP al miércoles: cada uno con su corte",
   dv5$cortes[["AR"]] == VIERNES && dv5$cortes[["AP"]] == as.Date("2026-11-18") && !length(dv5$sin_cierre_libros))
ok("el titular dice el corte de su libro: cobros sin «Al …»; pagos (sin CxC) «Al miércoles 18»",
   !grepl("Al miércoles 18, se cobraron", correo_viernes_html(dv5, fin), fixed = TRUE) &&
     tiene(correo_viernes_html(dv5, com), "Al miércoles 18, se pagaron"))
ok("la clasificación usa el corte de cada fila: A6 (vence el sábado) sigue por vencer",
   sum(dv5$cobros$MXN$monto[dv5$cobros$MXN$clase == "por_vencer"]) == 60)
ok("un pago abierto que vence el jueves 19, con pagos al miércoles 18 y cobros al viernes: todavía no vence", {
  # P3 sigue abierto en el ERP; los cobros (primeras filas) cortan el viernes, los pagos el miércoles.
  sem3 <- semana_l; sem3$filas <- dplyr::bind_rows(plan, fila("AP", "P3", "Proveedor Tres", 300, LUNES + 3))
  hoy3 <- dplyr::bind_rows(hoy_df, fila("AP", "P3", "Proveedor Tres", 300, LUNES + 3))
  d3 <- correo_datos_viernes(sem3, hoy3, sh, VIERNES, libros(S20AR, S18), url = "https://x", req_ids = "pv2")
  p <- d3$pagos$MXN
  sum(p$monto[p$clase == "por_vencer"]) == 300 && !"Proveedor Tres" %in% d3$atrasados_pagos$contraparte
})
ok("con un corte por fila, .avisos_clasificar da lo mismo que con uno solo cuando coinciden", {
  f <- semana$filas[semana$filas$Tipo == "AR", , drop = FALSE]; h <- rep(FALSE, nrow(f))
  identical(.avisos_clasificar(f, hoy_df, h, VIERNES, LUNES), .avisos_clasificar(f, hoy_df, h, rep(VIERNES, nrow(f)), LUNES))
})

cat("\n-- semana.rds: una fecha por libro, y la de antes --\n")
ok("cada libro contra SU fecha del lunes: AP del lunes 16 sin refrescar no tiene cierre aunque sea más nuevo que el AR del lunes", {
  S16L <- as.POSIXct("2026-11-16 13:00:00", tz = "UTC")
  s <- modifyList(semana, list(sap_fecha = libros(S13, S16L)))
  d <- correo_datos_viernes(s, hoy_df, sh, VIERNES, libros(S13, S16L), url = "https://x", req_ids = "pv2")
  x <- correo_cortes(s, libros(S20AR, S16L), VIERNES)
  isTRUE(d$sin_cierre) && x$AR$ok && !x$AP$ok
})
ok("semana.rds de antes (una sola fecha): cada libro se compara contra ella", {
  x <- correo_cortes(list(sap_fecha = S13), libros(S13, S20AP), VIERNES)
  !x$AR$ok && x$AP$ok && x$AP$corte == VIERNES
})
ok("semana.rds sin fecha: cada libro, datos posteriores al lunes", {
  x <- correo_cortes(list(), libros(S13, S20AP), VIERNES); !x$AR$ok && x$AP$ok
})
ok("una sola fecha de hoy (como antes): vale para los dos libros", {
  x <- correo_cortes(list(sap_fecha = S13), SAP, VIERNES); x$AR$ok && x$AP$ok
})

cat("\n-- omitir el correo --\n")
AHORA <- as.POSIXct("2026-12-11 08:00", tz = UMBRAL_TZ)
ok("AR con más de 7 días y AP fresco: el correo NO se omite, y AR queda nombrado", {
  e <- avisos_sap_estado(libros(AHORA - 10 * 86400, AHORA - 86400), AHORA)
  isTRUE(e$ok) && identical(e$viejos, "AR") && identical(names(e$fecha), c("AR", "AP"))
})
ok("los dos con más de 7 días: omitido_sap_viejo",
   identical(avisos_sap_estado(libros(AHORA - 10 * 86400, AHORA - 9 * 86400), AHORA)$motivo, "omitido_sap_viejo"))
ok("falta un snapshot: omitido_sin_sap, como siempre",
   identical(avisos_sap_estado(libros(NA, AHORA), AHORA)$motivo, "omitido_sin_sap"))
ok("sap_libros_estado(), pura (para el Panorama, T151b)", {
  e <- sap_libros_estado(libros(AHORA - 10 * 86400, AHORA - 86400), AHORA)
  v <- sap_libros_estado(NULL, AHORA)
  identical(e$viejos, "AR") && !e$todos_viejos && e$reciente == AHORA - 86400 && !length(e$faltan) &&
    v$todos_viejos && is.null(v$reciente) &&
    identical(sap_libros_estado(libros(NA, AHORA), AHORA)$faltan, "AR")
})

cat("\n-- lunes --\n")
S06 <- as.POSIXct("2026-11-06 18:00:00", tz = "UTC")   # viernes 6: más de 7 días el lunes 16
S16 <- as.POSIXct("2026-11-16 13:00:00", tz = "UTC")
serie <- tibble::tibble(semana = umbral_semana(LUNES), lunes = LUNES, empresa = "NL", moneda = "MXN",
                        saldo_abierto = 1000, saldo_vencido = 150, facturas = 5L)
dl <- correo_datos_lunes(hoy_df, sh, LUNES, serie, NULL, libros(S06, S16), url = "https://x")
ok("el lunes nombra el libro viejo (AR) y guarda las dos fechas",
   identical(dl$sap_viejos, "AR") && identical(names(dl$sap_libros), c("AR", "AP")) && dl$datos_sap == S16)
hl <- correo_lunes_html(dl, fin); hlc <- correo_lunes_html(dl, com)
ok("Finanzas lee la nota de Cobranza y las dos fechas",
   tiene(hl, "Cobranza: SAP sin actualizar desde el viernes 6 de noviembre", "Cobranza al ", "Pagos al ") && limpio(hl))
ok("sin CxC: ninguna mención de Cobranza", !grepl("Cobranza", hlc, fixed = TRUE) && tiene(hlc, "Datos de SAP al") && limpio(hlc))
dl2 <- correo_datos_lunes(hoy_df, sh, LUNES, serie, NULL, libros(S16, S16), url = "https://x")
ok("los dos al día: sin nota", !length(dl2$sap_viejos) && !grepl("sin actualizar", correo_lunes_html(dl2, fin), fixed = TRUE))
ok("una sola fecha (como antes): sin libros ni notas, la línea de siempre", {
  d1 <- correo_datos_lunes(hoy_df, sh, LUNES, serie, NULL, S16)
  is.null(d1$sap_libros) && !length(d1$sap_viejos) && d1$datos_sap == S16
})
s3_memoria_reset()
ok("semana.rds guarda la fecha de cada libro", {
  obj <- correo_semana_guardar("acme", hoy_df, dl)
  identical(names(obj$sap_fecha), c("AR", "AP")) && obj$sap_fecha[["AR"]] == S06 && obj$sap_fecha[["AP"]] == S16
})

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0) quit(status = 1)
