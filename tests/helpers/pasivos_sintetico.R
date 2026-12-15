# =============================================================================
# tests/helpers/pasivos_sintetico.R
# PERF20. Synthetic Pasivos clients, no real data: random liabilities of every
# kind the engine generates for, their provisions as the app stores them, and
# the policies and holidays they use. Used by tests/test_perf20_pasivos_vector.R
# (hundreds of scenarios, old code against new) and by the lab measurement
# (a client of prod's size).
#
# Needs tests/helpers/pasivos_arnes.R and R/pasivos_wizard_validate.R +
# R/pasivos_wizard_module.R loaded (a financiero liability is built through
# the wizard's draft, as the app builds it).
#
#   ps_pasivo(i, hoy)          one random liability (call set.seed() first)
#   ps_politicas()             the policy pool: list(lista, festivos)
#   ps_cliente(n, hoy, seed)   list(liabs, provs, politicas): n liabilities and
#                              their stored provisions (generated some months
#                              before `hoy`, some paid / converted / edited by
#                              hand / deleted, plus orphan manual provisions)
# =============================================================================

PS_FESTIVOS <- list(MX = as.Date(c("2025-01-01", "2025-02-03", "2025-03-17", "2025-05-01", "2025-09-16",
                                   "2025-11-17", "2025-12-25", "2026-01-01", "2026-02-02", "2026-03-16",
                                   "2026-05-01", "2026-09-16", "2026-11-16", "2026-12-25", "2027-01-01",
                                   "2027-02-01", "2027-03-15", "2027-05-01", "2027-09-16", "2027-11-15",
                                   "2027-12-25", "2028-01-01", "2028-02-07", "2028-03-20", "2028-05-01")))

ps_politicas <- function() {
  lista <- list(
    list(id = "pol_hab",  type = "weekdays",      params = list(days = 1:5),          roll_direction = "forward"),
    list(id = "pol_hab_b", type = "weekdays",     params = list(days = 1:5),          roll_direction = "backward"),
    list(id = "pol_fest", type = "skip_holidays", params = list(country = "MX"),      roll_direction = "forward"),
    list(id = "pol_off",  type = "offset_days",   params = list(n = 3L, unit = "naturales"), roll_direction = "forward"),
    list(id = "pol_vie",  type = "weekdays",      params = list(days = 5L),           roll_direction = "forward"),
    list(id = "pol_qna",  type = "month_days",    params = list(days = c(15L, 30L)),  roll_direction = "forward"),
    list(id = "pol_ult",  type = "last_day",      params = list(),                    roll_direction = "backward"))
  list(lista = lista, festivos = PS_FESTIVOS)
}

.ps_uno <- function(x) x[[sample.int(length(x), 1L)]]

# The recurrence of a regular / tarjeta liability: every type, the quincenal
# fixed dates (day1/day2, 31 clamps to the month's end) and the bimestral
# included, and "custom" (fixed dates given one by one).
.ps_recurrencia <- function(hoy) {
  tipo <- .ps_uno(c("monthly_day", "monthly_day", "biweekly", "biweekly", "bimestral", "bimestral",
                    "weekly", "quarterly", "yearly", "monthly_nth_weekday", "interval_days", "custom"))
  params <- switch(tipo,
    monthly_day = list(day = .ps_uno(c(1L, 5L, 15L, 28L, 29L, 30L, 31L))),
    biweekly = .ps_uno(list(list(day1 = 15L, day2 = 31L), list(day1 = 1L, day2 = 15L), list(day1 = 10L, day2 = 25L),
                            list(day1 = 15L, day2 = 30L), list())),
    bimestral = list(anchor_month = sample.int(12L, 1L), day = .ps_uno(c(1L, 10L, 28L, 31L))),
    weekly = list(wday = sample.int(7L, 1L)),
    quarterly = list(anchor_month = sample.int(12L, 1L), day = .ps_uno(c(5L, 30L, 31L))),
    yearly = list(month = sample.int(12L, 1L), day = .ps_uno(c(1L, 29L, 31L))),
    monthly_nth_weekday = list(nth = sample.int(4L, 1L), wday = sample.int(7L, 1L)),
    interval_days = list(anchor_date = hoy - sample.int(400L, 1L), interval_days = .ps_uno(c(7L, 14L, 30L, 45L))),
    custom = list(dates = sort(unique(hoy + sample(-120:800, sample.int(12L, 1L))))))
  list(tipo = tipo, params = params)
}

.ps_impuestos <- function() .ps_uno(list(NULL, NULL,
  list(list(nombre = "IVA", tipo = "porcentual", valor = 16, base = "pago")),
  list(list(nombre = "IVA int", tipo = "porcentual", valor = 16, base = "intereses")),
  list(list(nombre = "Cuota", tipo = "fijo", valor = 25),
       list(nombre = "IVA", tipo = "porcentual", valor = 16, base = "pago"))))

ps_pasivo <- function(i, hoy) {
  id <- sprintf("L%04d", i)
  cat_ <- .ps_uno(c("regular", "regular", "regular", "tarjeta", "financiero", "financiero"))
  plantilla <- .ps_uno(c(NA_character_, NA_character_, "FAC-{YYYY}{MM}{DD}", "Pago {MM}/{YYYY}"))
  referencia <- .ps_uno(c(NA_character_, "", "Ref fija"))
  cotizado <- .ps_uno(c(NA_character_, NA_character_, NA_character_, "USD"))
  if (identical(cat_, "financiero")) {
    tasa <- .ps_uno(c("fija", "fija", "variable_tiie28"))
    d <- list(categoria = "financiero", flavor = "credito_simple", nombre = paste("Crédito", id),
              empresa = .ps_uno(c("NG", "XA")), parte = .ps_uno(c("Banco", NA_character_)), moneda_pago = "MXN",
              principal_original = .ps_uno(c(5e5, 2e6, 1e7)), tasa_tipo = tasa, tasa_actual = .ps_uno(c(8, 11.5)),
              tasa_spread = .ps_uno(c(0, 250)), plazo_meses = .ps_uno(c(12L, 24L, 36L, 60L)),
              frecuencia_pago = .ps_uno(c("mensual", "mensual", "semanal", "anual")), dia_pago = .ps_uno(c(1L, 5L, 31L)),
              fecha_inicio = hoy - sample(30:900, 1L), metodo_amortizacion = .ps_uno(c("francesa", "alemana")),
              periodo_gracia = .ps_uno(c(0L, 0L, 3L)),
              referencia_default = if (is.na(referencia)) "" else referencia,
              documento_template = if (is.na(plantilla)) "" else plantilla,
              cotizado_en = if (is.na(cotizado)) "" else cotizado)   # a loan quoted in USD, paid in MXN
    if (runif(1) < 0.4) d$cargos_iniciales <- lapply(seq_len(sample.int(3L, 1L)), function(k)
      list(fecha = as.character(hoy + sample(-60:200, 1L)), monto = round(runif(1, 100, 9000), 2),
           moneda = .ps_uno(c("MXN", "USD", "")), desc = .ps_uno(c("Comisión", "", NA_character_))))
    imp <- .ps_impuestos(); if (!is.null(imp)) d$impuestos <- imp
    l <- pasivos_wizard_draft_to_liability(d, mode = "create", user = "ps")
  } else {
    r <- .ps_recurrencia(hoy)
    l <- .schema_pasivos_liability()[1, ]
    l$categoria <- cat_; l$nombre <- paste("Pasivo", id)
    l$empresa <- .ps_uno(c("NG", "XA", "NG")); l$parte <- .ps_uno(c("Prov A", "Prov B", NA_character_))
    l$moneda_pago <- "MXN"; l$cotizado_en <- cotizado
    l$amount_default <- round(runif(1, 500, 90000), 2)
    if (!is.na(cotizado)) l$amount_default_cot <- round(runif(1, 50, 5000), 2)
    l$recurrence_type <- r$tipo; l$recurrence_params <- list(r$params)
    l$fecha_inicio <- if (runif(1) < 0.8) hoy - sample(0:1200, 1L) else as.Date(NA)
    l$fecha_vence <- if (runif(1) < 0.25) hoy + sample(30:900, 1L) else as.Date(NA)
    l$documento_template <- plantilla; l$referencia_default <- referencia
    imp <- .ps_impuestos(); if (!is.null(imp) && "impuestos" %in% names(l)) l$impuestos <- list(imp)
  }
  l$id <- id; l$estado <- .ps_uno(c("active", "active", "active", "active", "paused"))
  l
}

# The policies a liability takes (none, one, or two composed).
ps_politicas_de <- function(pp) {
  k <- .ps_uno(c(0L, 0L, 1L, 1L, 2L))
  if (!k) return(list())
  pol <- pp$lista[sample.int(length(pp$lista), k)]
  attr(pol, "festivos") <- pp$festivos
  pol
}

# A stored provisions table as the app keeps it: generated some months back
# (so today's refresh has dates to add and amounts / dates to move), then
# lived on: paid, converted, edited by hand, deleted; plus orphan manual ones.
ps_cliente <- function(n, hoy, seed = 1L) {
  set.seed(seed)
  pp <- ps_politicas()
  liabs <- dplyr::bind_rows(lapply(seq_len(n), ps_pasivo, hoy = hoy))
  pols <- lapply(seq_len(n), function(i) ps_politicas_de(pp))
  antes <- hoy - sample(20:200, 1L)
  provs <- dplyr::bind_rows(lapply(seq_len(n), function(i) {
    g <- tryCatch(pasivos_generate_provisions(liabs[i, , drop = FALSE], window_start = antes,
                                              policies_for_liability = pols[[i]], client_id = PASIVOS_CID),
                  error = function(e) NULL)
    if (is.null(g) || !nrow(g)) return(NULL)
    u <- runif(nrow(g))
    g$estado[u < 0.15] <- "converted"
    g$estado[u >= 0.15 & u < 0.20] <- "item_confirmed"
    g$estado[u >= 0.20 & u < 0.23] <- "deleted"
    mano <- u >= 0.23 & u < 0.30
    g$amount_pago_override[mano] <- round(g$amount_pago[mano] * 1.1, 2)
    fmano <- u >= 0.30 & u < 0.33
    g$fecha_efectiva_override[fmano] <- g$fecha_efectiva[fmano] + 1
    g$notas[u >= 0.33 & u < 0.36] <- "nota propia"
    if (nrow(g) > 3 && runif(1) < 0.3) g <- g[-sample.int(nrow(g), 1L), , drop = FALSE]   # a month left empty (PV-1)
    g
  }))
  huerfanas <- .schema_pasivos_provision()[rep(1L, 3L), ]
  huerfanas$id <- paste0("H", 1:3); huerfanas$liability_id <- NA_character_; huerfanas$estado <- "provisional"
  huerfanas$fecha_calculada <- huerfanas$fecha_efectiva <- hoy + c(-5, 10, 40)
  huerfanas$empresa <- "NG"; huerfanas$parte <- c("Manual", NA, "Otra"); huerfanas$moneda_pago <- "MXN"
  huerfanas$amount_pago <- c(100, 200, 300); huerfanas$origin <- "manual"
  provs <- dplyr::bind_rows(provs, huerfanas)
  list(liabs = liabs, provs = .normalize(provs, .schema_pasivos_provision), politicas = pols, pool = pp)
}
