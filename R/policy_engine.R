# =============================================================================
# R/policy_engine.R
# Payment policy algorithm functions.
# All functions are pure: no reactives, no S3 calls, no side effects.
# =============================================================================

# ── Easter algorithm (Gregorian / Western) ─────────────────────────────────────
.easter_sunday <- function(year) {
  y <- as.integer(year)
  a <- y %% 19L
  b <- y %/% 100L
  c <- y %% 100L
  d <- b %/% 4L
  e <- b %% 4L
  f <- (b + 8L) %/% 25L
  g <- (b - f + 1L) %/% 3L
  h <- (19L * a + b - d - g + 15L) %% 30L
  i <- c %/% 4L
  k <- c %% 4L
  l <- (32L + 2L * e + 2L * i - h - k) %% 7L
  m <- (a + 11L * h + 22L * l) %/% 451L
  mo  <- (h + l - 7L * m + 114L) %/% 31L
  day <- (h + l - 7L * m + 114L) %% 31L + 1L
  as.Date(sprintf("%04d-%02d-%02d", y, mo, day))
}

# ── Nth weekday in a month ─────────────────────────────────────────────────────
# wday uses lubridate week_start=1 convention (1=Mon ... 7=Sun).
# n=-1 returns the last occurrence in the month.
.nth_weekday <- function(year, month, n, wday) {
  if (n > 0L) {
    first     <- as.Date(sprintf("%04d-%02d-01", as.integer(year), as.integer(month)))
    wd1       <- lubridate::wday(first, week_start = 1L)
    days_fwd  <- (as.integer(wday) - wd1) %% 7L
    first_hit <- first + days_fwd
    first_hit + (n - 1L) * 7L
  } else {
    last  <- as.Date(lubridate::ceiling_date(
      as.Date(sprintf("%04d-%02d-01", as.integer(year), as.integer(month))), "month"
    ) - 1L)
    wdl       <- lubridate::wday(last, week_start = 1L)
    days_back <- (wdl - as.integer(wday)) %% 7L
    last - days_back
  }
}

# ── US observed holiday, the Federal Reserve's rule (T116) ───────────────────
# A holiday on Sunday is observed on Monday. One on Saturday is NOT moved to
# Friday: the Fed (and so Fedwire and the banks) opens that Friday -- unlike
# the federal government's offices. The Saturday stays (a weekend day anyway).
.us_observed <- function(date) {
  wd <- lubridate::wday(as.Date(date), week_start = 1L)
  if (wd == 7L) as.Date(date) + 1L  # Sunday -> Monday
  else as.Date(date)
}

# ── Holiday presets ────────────────────────────────────────────────────────────
# The banking-calendar holidays of one country and year by rule, each with
# its name's dictionary key (comun.mercado.inhabil.<x>; NA for FR, which is
# never a client's country -- only policies use it). T116 F2.
# Supported: "MX" (Mexico: the banks' calendar, CNBV), "US" (Federal Reserve),
# "EU" (the euro area's TARGET2 calendar), "FR" (France). Unknown: none.
# Callers use .festivos_regla() below, which keeps each answer (PERF21c).
.festivos_regla_calcular <- function(country, y) {
  y <- as.integer(y)
  f <- function(...) {
    x <- list(...)
    x <- x[!vapply(x, is.null, logical(1))]
    data.frame(fecha = as.Date(vapply(x, function(e) as.character(as.Date(e[[1]])), character(1))),
               clave = vapply(x, function(e) e[[2]], character(1)), stringsAsFactors = FALSE)
  }
  k <- function(x) paste0("comun.mercado.inhabil.", x)
  d <- function(m, dd) as.Date(sprintf("%d-%02d-%02d", y, m, dd))
  switch(country,
    MX = {
      easter <- .easter_sunday(y)
      f(list(d(1, 1),                     k("anio_nuevo")),
        list(.nth_weekday(y, 2L, 1L, 1L),  k("constitucion")),   # 1er lunes feb
        list(.nth_weekday(y, 3L, 3L, 1L),  k("juarez")),         # 3er lunes mar
        list(easter - 3L,                  k("jueves_santo")),   # CNBV
        list(easter - 2L,                  k("viernes_santo")),  # LFT + CNBV
        list(d(5, 1),                      k("trabajo")),
        list(d(9, 16),                     k("independencia")),
        # 1 oct, transmisión del Poder Ejecutivo (LFT art. 74 VII): cada seis
        # años desde 2024 (T116)
        if (y >= 2024L && (y - 2024L) %% 6L == 0L) list(d(10, 1), k("transmision_ejecutivo")),
        list(d(11, 2),                     k("muertos")),        # CNBV, T116
        list(.nth_weekday(y, 11L, 3L, 1L), k("revolucion")),     # 3er lunes nov
        list(d(12, 12),                    k("guadalupe")),      # CNBV, T116
        list(d(12, 25),                    k("navidad")))
    },
    US = f(list(.us_observed(d(1, 1)),          k("anio_nuevo")),
           list(.nth_weekday(y, 1L, 3L, 1L),    k("us_mlk")),          # 3rd Mon Jan
           list(.nth_weekday(y, 2L, 3L, 1L),    k("us_presidentes")),  # 3rd Mon Feb
           list(.nth_weekday(y, 5L, -1L, 1L),   k("us_memorial")),     # last Mon May
           list(.us_observed(d(6, 19)),         k("us_juneteenth")),
           list(.us_observed(d(7, 4)),          k("us_independencia")),
           list(.nth_weekday(y, 9L, 1L, 1L),    k("us_trabajo")),      # 1st Mon Sep
           list(.nth_weekday(y, 10L, 2L, 1L),   k("us_colon")),        # 2nd Mon Oct
           list(.us_observed(d(11, 11)),        k("us_veteranos")),
           list(.nth_weekday(y, 11L, 4L, 4L),   k("us_accion_gracias")), # 4th Thu Nov
           list(.us_observed(d(12, 25)),        k("navidad"))),
    # TARGET2 (the ECB's payment system): closed on these days only.
    EU = {
      easter <- .easter_sunday(y)
      f(list(d(1, 1),        k("anio_nuevo")),
        list(easter - 2L,    k("viernes_santo")),
        list(easter + 1L,    k("lunes_pascua")),
        list(d(5, 1),        k("trabajo")),
        list(d(12, 25),      k("navidad")),
        list(d(12, 26),      k("eu_26_dic")))
    },
    FR = {
      easter <- .easter_sunday(y)
      f(list(d(1, 1), NA_character_), list(easter + 1L, NA_character_), list(d(5, 1), NA_character_),
        list(d(5, 8), NA_character_), list(easter + 39L, NA_character_), list(easter + 50L, NA_character_),
        list(d(7, 14), NA_character_), list(d(8, 15), NA_character_), list(d(11, 1), NA_character_),
        list(d(11, 11), NA_character_), list(d(12, 25), NA_character_))
    },
    data.frame(fecha = as.Date(character()), clave = character(), stringsAsFactors = FALSE))
}

# PERF21c: the rule of one country and year, computed once per process.
# get_holidays() rebuilt it for every day .is_business_day_mx() walks back and
# for every aviso of R/avisos_inhabiles.R: ~0.8 s cold in prod (PERF21). The
# rule is pure -- no S3, no clock, no time zone (as.Date() of text,
# lubridate::wday() of a Date) -- so a year's dates never change: the memo
# never expires and needs no version, and its key has no time zone. The
# staff's official calendar and the client's overrides are applied after it,
# in get_holidays(), on every call. Kept: one country string and one year
# within .FESTIVOS_ANIOS_TOPE (a few KB each, a few hundred at most).
# Anything else -- NA, a vector, a typo year -- is computed every time, as
# before; an error is never kept. R copies on modify: a caller that changes
# the table it got never changes the memo.
.FESTIVOS_REGLA_MEMO <- new.env(parent = emptyenv())
.festivos_regla <- function(country, y) {
  anio <- suppressWarnings(as.integer(y))
  if (!is.character(country) || length(country) != 1L || is.na(country) ||
      length(anio) != 1L || is.na(anio) ||
      anio < .FESTIVOS_ANIOS_TOPE[1] || anio > .FESTIVOS_ANIOS_TOPE[2])
    return(.festivos_regla_calcular(country, y))
  llave <- paste(country, anio, sep = "\r")
  r <- .FESTIVOS_REGLA_MEMO[[llave]]
  if (is.null(r)) {
    r <- .festivos_regla_calcular(country, y)
    .FESTIVOS_REGLA_MEMO[[llave]] <- r
  }
  r
}

# Returns a sorted Date vector of banking-calendar holidays.
# Works for any year range, not just 2025–2027.
#
# T116 F2: for a year the HopDesk staff CONFIRMED as complete in the market
# calendar capture (R/mercado.R, hd-admin/mercado/inhabiles.rds), the
# official list replaces the rule's for that country and year. Read from
# memory only (mercado_inhabiles_oficiales()); nothing here touches S3, and
# without that file loaded -- tests, the job without access -- it is the rule.
# overrides: optional data.frame with cols date (Date), country (chr), action ("add"|"remove")
#            (the client's own adjustments; applied last, over both).
get_holidays <- function(country = "MX", years = NULL, overrides = NULL) {
  if (is.null(years)) {
    cur <- as.integer(format(hoy_en(), "%Y"))   # T131 B13: the client's year (CM27)
    years <- (cur - 1L):(cur + 1L)
  }
  country <- toupper(trimws(country))
  years <- as.integer(years)
  hols <- do.call(c, c(list(as.Date(character())),
                       lapply(years, function(y) .festivos_regla(country, y)$fecha)))
  result <- sort(unique(as.Date(hols)))

  if (exists("mercado_inhabiles_oficiales", mode = "function")) {
    of <- mercado_inhabiles_oficiales(country, years)
    if (length(of$anios)) {
      anio <- as.integer(format(result, "%Y"))
      result <- sort(unique(c(result[!anio %in% of$anios], of$fechas)))
    }
  }

  if (!is.null(overrides) && is.data.frame(overrides) && nrow(overrides) > 0) {
    ov <- overrides[toupper(trimws(overrides$country)) == country, , drop = FALSE]
    if (nrow(ov)) {
      adds    <- as.Date(ov$date[ov$action == "add"])
      removes <- as.Date(ov$date[ov$action == "remove"])
      result  <- sort(unique(c(setdiff(result, removes), adds)))
    }
  }

  result
}

# The years a holidays cache must cover for these dates: from the first to
# the last, one more on each side (a roll can cross into the next or the
# previous year). NA dates are skipped; a date outside .FESTIVOS_ANIOS_TOPE
# (a typo like 1900 or 9999) is skipped too, never a cache of 8000 years.
# NULL when no date is usable: get_holidays()' own default then (T116).
.FESTIVOS_ANIOS_TOPE <- c(2000L, 2100L)
.festivos_anios <- function(fechas) {
  y <- suppressWarnings(as.integer(format(as.Date(fechas), "%Y")))
  y <- y[!is.na(y) & y >= .FESTIVOS_ANIOS_TOPE[1] & y <= .FESTIVOS_ANIOS_TOPE[2]]
  if (!length(y)) return(NULL)
  seq(min(y) - 1L, max(y) + 1L)
}

# The holidays_cache compose_policies() takes: country code -> holidays,
# the staff's manual overrides (holiday_overrides.rds) applied. One entry per
# country the policies name (params$country). `overrides` is that table, never
# the cache itself (T116: Pasivos used to pass the table as the cache, and a
# country missing from the cache is looked up WITHOUT the overrides).
festivos_cache <- function(politicas, overrides = NULL, years = NULL) {
  paises <- unique(toupper(trimws(unlist(lapply(politicas, function(p) p$params$country %||% NULL)))))
  paises <- paises[!is.na(paises) & nzchar(paises)]
  stats::setNames(lapply(paises, function(ctry)
    tryCatch(get_holidays(ctry, years = years, overrides = overrides), error = function(e) as.Date(character()))),
    paises)
}

# ── Rolling helpers ─────────────────────────────────────────────────────────────

# Roll d in direction until it lands on an allowed weekday not in holidays.
# allowed_wdays: 1=Mon ... 5=Fri (lubridate week_start=1); NULL/empty = any weekday.
.roll_to_weekday <- function(d, direction = "forward",
                              allowed_wdays = NULL,
                              holidays = as.Date(character())) {
  if (is.null(allowed_wdays) || !length(allowed_wdays)) allowed_wdays <- 1L:5L
  delta <- if (identical(direction, "forward")) 1L else -1L
  for (i in seq_len(28L)) {
    wd <- lubridate::wday(d, week_start = 1L)
    if (wd %in% allowed_wdays && !d %in% holidays) return(d)
    d <- d + delta
  }
  warning("[policy_engine] .roll_to_weekday exceeded 28 iterations — check holiday data")
  d
}

# Roll d in direction until it is not in holidays (ignores weekday constraint).
.roll_past_holidays <- function(d, direction = "forward",
                                 holidays = as.Date(character())) {
  if (!length(holidays) || !d %in% holidays) return(d)
  delta <- if (identical(direction, "forward")) 1L else -1L
  for (i in seq_len(28L)) {
    if (!d %in% holidays) return(d)
    d <- d + delta
  }
  d
}

# ── Individual policy algorithm functions ──────────────────────────────────────

# Shift date by params$n calendar or business days, then roll to a valid weekday.
# params$unit: "naturales" (calendar days, default) | "habiles" (Mon–Fri only)
apply_offset_policy <- function(date, params = list(),
                                 roll_direction = "forward",
                                 holidays = as.Date(character())) {
  n    <- as.integer(if (!is.null(params$n) && length(params$n)) params$n else 0L)
  unit <- if (!is.null(params$unit) && nzchar(params$unit)) params$unit else "naturales"
  d    <- as.Date(date)

  result <- if (unit == "habiles" && n != 0L) {
    delta     <- if (n > 0L) 1L else -1L
    remaining <- abs(n)
    cur       <- d
    for (i in seq_len(abs(n) * 4L + 10L)) {
      cur <- cur + delta
      if (lubridate::wday(cur, week_start = 1L) %in% 1L:5L) {
        remaining <- remaining - 1L
        if (remaining == 0L) break
      }
    }
    cur
  } else {
    d + n
  }

  .roll_to_weekday(result, roll_direction, 1L:5L, holidays)
}

# Move to last calendar day of the month (no rolling — pure calendar boundary).
apply_last_day_policy <- function(date, params = list(),
                                   roll_direction = "forward",
                                   holidays = as.Date(character())) {
  d <- lubridate::floor_date(as.Date(date), "month")
  as.Date(lubridate::ceiling_date(d, "month") - 1L)
}

# Move to the scheduled day-of-month listed in params$days, then roll to a valid
# weekday.  Direction determines whether we look forward (next scheduled day ≥ d)
# or backward (most recent scheduled day ≤ d).
# Clamps to last day of month for short months (e.g. day 31 in Feb).
apply_month_days_policy <- function(date, params = list(),
                                     roll_direction = "forward",
                                     holidays = as.Date(character())) {
  d    <- as.Date(date)
  days <- sort(unique(as.integer(
    if (!is.null(params$days) && length(params$days)) params$days else c(15L, 30L)
  )))

  month_floor <- lubridate::floor_date(d, "month")
  month_end   <- as.Date(lubridate::ceiling_date(month_floor, "month") - 1L)
  max_day     <- lubridate::day(month_end)
  candidates  <- as.Date(paste0(
    format(month_floor, "%Y-%m-"),
    sprintf("%02d", pmin(days, max_day))
  ))

  target <- if (identical(roll_direction, "backward")) {
    past <- candidates[candidates <= d]
    if (length(past)) {
      max(past)
    } else {
      # All fixed days are ahead — go to last qualifying day in previous month
      prev_start   <- lubridate::floor_date(month_floor - 1L, "month")
      prev_end     <- as.Date(lubridate::ceiling_date(prev_start, "month") - 1L)
      prev_max_day <- lubridate::day(prev_end)
      target_day   <- max(pmin(days, prev_max_day))
      as.Date(paste0(format(prev_start, "%Y-%m-"), sprintf("%02d", target_day)))
    }
  } else {
    future <- candidates[candidates >= d]
    if (length(future)) {
      min(future)
    } else {
      # All targets already passed — go to first qualifying day in next month
      next_start   <- lubridate::ceiling_date(d, "month")
      next_end     <- as.Date(lubridate::ceiling_date(next_start, "month") - 1L)
      next_max_day <- lubridate::day(next_end)
      target_day   <- min(pmin(days, next_max_day))
      as.Date(paste0(format(as.Date(next_start), "%Y-%m-"), sprintf("%02d", target_day)))
    }
  }

  .roll_to_weekday(target, roll_direction, 1L:5L, holidays)
}

# Roll to an allowed weekday.
# params$days: integer vector of allowed wdays (1=Mon...5=Fri); NULL/empty = any weekday.
# Also skips holidays if provided (allows composing without a separate skip_holidays policy).
apply_weekday_policy <- function(date, params = list(),
                                  roll_direction = "forward",
                                  holidays = as.Date(character())) {
  allowed <- if (!is.null(params$days) && length(params$days)) {
    as.integer(params$days)
  } else {
    NULL  # .roll_to_weekday treats NULL as any weekday
  }
  .roll_to_weekday(as.Date(date), roll_direction, allowed, holidays)
}

# Roll past holidays (no weekday requirement).
# params$country is resolved to a Date vector by compose_policies.
apply_skip_holidays_policy <- function(date, params = list(),
                                        roll_direction = "forward",
                                        holidays = as.Date(character())) {
  .roll_past_holidays(as.Date(date), roll_direction, holidays)
}

# ── Composition internals ───────────────────────────────────────────────────────

.POLICY_TYPE_ORDER <- c(
  "offset_days"   = 1L,
  "last_day"      = 2L,
  "month_days"    = 2L,
  "weekdays"      = 3L,
  "skip_holidays" = 3L
)

.get_policy_holidays <- function(pol, holidays_cache) {
  # Normalized as festivos_cache() keys it (T116): "mx" or "MX " finds "MX".
  country <- toupper(trimws(as.character(pol$params$country %||% "")[1]))
  if (is.na(country) || !nzchar(country)) return(as.Date(character()))
  hc <- holidays_cache[[country]]
  if (!is.null(hc)) hc else tryCatch(get_holidays(country), error = function(e) as.Date(character()))
}

.apply_single_policy <- function(d, pol, holidays) {
  switch(pol$type,
    "offset_days"   = apply_offset_policy(d, pol$params, pol$roll_direction, holidays),
    "last_day"      = apply_last_day_policy(d, pol$params, pol$roll_direction, holidays),
    "month_days"    = apply_month_days_policy(d, pol$params, pol$roll_direction, holidays),
    "weekdays"      = apply_weekday_policy(d, pol$params, pol$roll_direction, holidays),
    "skip_holidays" = apply_skip_holidays_policy(d, pol$params, pol$roll_direction, holidays),
    d  # unknown type → pass through
  )
}

# ── Policy composition ──────────────────────────────────────────────────────────
# Apply a list of policies to a single date in spec-mandated order:
#   1. offset_days  → 2. last_day / month_days  → 3. weekdays / skip_holidays
#
# policies: list of named lists, each with: type (chr), params (list), roll_direction (chr)
# holidays_cache: named list  country_code → Date vector

compose_policies <- function(date, policies, holidays_cache = list()) {
  if (!length(policies) || is.na(date)) return(as.Date(date))

  filter_types <- c("weekdays", "skip_holidays")
  orders <- vapply(policies, function(p) {
    v <- .POLICY_TYPE_ORDER[p$type]
    if (is.na(v)) 9L else as.integer(v)
  }, integer(1))
  policies <- policies[order(orders, seq_along(policies))]

  non_filters <- Filter(function(p) !p$type %in% filter_types, policies)
  filters     <- Filter(function(p)  p$type %in% filter_types, policies)

  d <- as.Date(date)

  # Phase 1+2: offsets then transformations (single pass)
  for (pol in non_filters) {
    d <- .apply_single_policy(d, pol, .get_policy_holidays(pol, holidays_cache))
  }

  # Phase 3: filters — stability loop (Holy Week needs up to 3 passes)
  if (length(filters)) {
    for (pass in seq_len(4L)) {
      prev <- d
      for (pol in filters) {
        d <- .apply_single_policy(d, pol, .get_policy_holidays(pol, holidays_cache))
      }
      if (isTRUE(d == prev)) break
    }
  }

  d
}

# ── Application engine ──────────────────────────────────────────────────────────
# Normalise invoice columns — raw SAP data uses different column names than the
# canonical schema (e.g. "Divisa" → "Moneda", "Nº de documento" → "Documento",
# "Nombre del cliente" → "Parte").  Guards ensure we never overwrite a column
# that is already present with the correct name (keeps unit tests stable).
# Also adds fecha_factura, the invoice's posting date ("Fecha de
# contabilización"; NA when the data has none): the ERP reuses a DocNum in
# another year, so Empresa + Moneda + Documento alone is not the invoice
# (T52; the same identity agenda_filas_factura() uses).
.politica_normalizar_facturas <- function(invoices_df, ledger) {
  if (!"Parte" %in% names(invoices_df))
    invoices_df <- tryCatch(
      standardize_party(invoices_df, ledger),
      error = function(e) { invoices_df$Parte <- NA_character_; invoices_df }
    )

  if (!"Moneda" %in% names(invoices_df))
    invoices_df <- tryCatch(
      ensure_moneda(invoices_df),
      error = function(e) { invoices_df$Moneda <- MONEDA_BASE_OMISION; invoices_df }
    )

  if (!"Documento" %in% names(invoices_df))
    invoices_df <- tryCatch(
      ensure_documento(invoices_df),
      error = function(e) { invoices_df$Documento <- NA_character_; invoices_df }
    )

  if (!"Empresa" %in% names(invoices_df))
    invoices_df$Empresa <- NA_character_

  if (!"FechaVenc_Original" %in% names(invoices_df)) {
    invoices_df <- tryCatch(ensure_dates(invoices_df), error = function(e) invoices_df)
    fv_col <- intersect(c("Fecha de vencimiento", "FechaVenc"), names(invoices_df))
    invoices_df$FechaVenc_Original <- if (length(fv_col))
      tryCatch(as.Date(invoices_df[[fv_col[[1L]]]]), error = function(e) as.Date(NA))
    else
      as.Date(NA)
  }

  if (!"fecha_factura" %in% names(invoices_df)) {
    fc <- invoices_df[["Fecha de contabilización"]]
    invoices_df$fecha_factura <- if (is.null(fc)) as.Date(rep(NA_character_, nrow(invoices_df)))
                                 else .politica_fecha(fc)
  } else {
    invoices_df$fecha_factura <- .politica_fecha(invoices_df$fecha_factura)
  }
  invoices_df
}

# The open invoices of a SAP snapshot list (list(AP = , AR = )), as policy
# keys: ledger, Empresa, Moneda, Documento, fecha_factura. What the "new"
# merge needs to know whether a document is one invoice or a reused number.
politica_facturas <- function(sap) {
  una <- function(df, ledger) {
    if (!is.data.frame(df) || !nrow(df)) return(NULL)
    d <- tryCatch(.politica_normalizar_facturas(df, ledger), error = function(e) NULL)
    if (is.null(d)) return(NULL)
    tibble::tibble(ledger = ledger, Empresa = as.character(d$Empresa), Moneda = as.character(d$Moneda),
                   Documento = as.character(d$Documento), fecha_factura = d$fecha_factura)
  }
  dplyr::bind_rows(
    tibble::tibble(ledger = character(), Empresa = character(), Moneda = character(),
                   Documento = character(), fecha_factura = as.Date(character())),
    una(sap$AP, "AP"), una(sap$AR, "AR"))
}

# A posting date as Date: SAP's own parser when loaded, NA when unreadable.
.politica_fecha <- function(x) {
  if (inherits(x, "Date")) return(x)
  d <- tryCatch(
    if (exists("parse_sap_date", mode = "function")) as.Date(parse_sap_date(x)) else as.Date(x),
    error = function(e) NULL)
  if (is.null(d) || length(d) != length(x)) as.Date(rep(NA_character_, length(x))) else d
}

# Compute FechaVenc_Politica for every invoice that has a matching policy assignment.
# Returns a tibble compatible with .schema_policy_moves() (applied_by / applied_at stamped here).
#
# invoices_df        must have: Empresa, Moneda, Documento, Parte, FechaVenc_Original
#                    (and "Fecha de contabilización" or fecha_factura, kept as fecha_factura)
# partner_policies_df  schema: parte, policy_id, policy_order, ledger, ...
# policy_catalog_df    schema: id, type, params (list col), roll_direction, ...

compute_policy_moves <- function(invoices_df,
                                  partner_policies_df,
                                  policy_catalog_df,
                                  holidays_cache = list(),
                                  overrides_df   = NULL,
                                  ledger         = "AP",
                                  applied_by     = "system",
                                  applied_at     = NULL) {

  empty_out <- tibble::tibble(
    ledger             = character(),
    Empresa            = character(),
    Moneda             = character(),
    Documento          = character(),
    Parte              = character(),
    fecha_factura      = as.Date(character()),
    FechaVenc_Politica = as.Date(character()),
    policy_ids         = character(),
    applied_by         = character(),
    applied_at         = as.POSIXct(character())
  )

  if (is.null(invoices_df)      || !nrow(invoices_df)       ||
      is.null(partner_policies_df) || !nrow(partner_policies_df) ||
      is.null(policy_catalog_df) || !nrow(policy_catalog_df)) {
    return(empty_out)
  }

  if (is.null(applied_by) || !nzchar(applied_by %||% "")) applied_by <- "system"
  if (is.null(applied_at)) applied_at <- Sys.time()

  # Filter partner_policies to matching ledger ("", NA = both ledgers)
  pp <- partner_policies_df |>
    dplyr::filter(
      .data$ledger == !!ledger |
      !nzchar(.data$ledger %||% "") |
      is.na(.data$ledger)
    ) |>
    dplyr::arrange(.data$parte, .data$policy_order)

  if (!nrow(pp)) return(empty_out)

  # Build policy object lookup: id → list(type, params, roll_direction)
  pol_lookup <- setNames(
    lapply(seq_len(nrow(policy_catalog_df)), function(i) {
      list(
        type           = policy_catalog_df$type[[i]],
        params         = policy_catalog_df$params[[i]] %||% list(),
        roll_direction = policy_catalog_df$roll_direction[[i]] %||% "forward"
      )
    }),
    policy_catalog_df$id
  )

  invoices_df <- .politica_normalizar_facturas(invoices_df, ledger)

  # Pre-populate holidays_cache for all countries referenced in policies, for
  # the years of these invoices' due dates (T116: it used to be this year +-1
  # whatever the dates, so a 2028 due date skipped no holiday at all).
  calculada <- festivos_cache(pol_lookup, overrides_df,
                              years = .festivos_anios(.politica_fecha(invoices_df$FechaVenc_Original)))
  for (ctry in setdiff(names(calculada), names(holidays_cache)))
    holidays_cache[[ctry]] <- calculada[[ctry]]

  # Join invoices → partner_policies on Parte (case-insensitive + trim)
  inv_keyed <- invoices_df |>
    dplyr::select(dplyr::any_of(
      c("Empresa", "Moneda", "Documento", "fecha_factura", "Parte", "FechaVenc_Original")
    )) |>
    dplyr::mutate(.pk = tolower(trimws(.data$Parte)))

  pp_keyed <- pp |>
    dplyr::select("parte", "policy_id", "policy_order") |>
    dplyr::mutate(.pk = tolower(trimws(.data$parte)))

  # relationship = "many-to-many" is required when a partner has multiple
  # stacked policy steps (pp_keyed has N rows per partner × M invoices per
  # partner in inv_keyed).  Without this flag, dplyr 1.1.1+ throws an error.
  joined <- inv_keyed |>
    dplyr::inner_join(pp_keyed, by = ".pk", relationship = "many-to-many") |>
    dplyr::select(-dplyr::any_of(c(".pk", "parte")))

  if (!nrow(joined)) return(empty_out)

  # Collapse policies per invoice (ordered by policy_order)
  invoice_policies <- joined |>
    dplyr::arrange(.data$Empresa, .data$Moneda, .data$Documento, .data$policy_order) |>
    dplyr::group_by(.data$Empresa, .data$Moneda, .data$Documento, .data$fecha_factura,
                    .data$Parte, .data$FechaVenc_Original) |>
    dplyr::summarise(
      policy_ids      = paste(.data$policy_id, collapse = ","),
      policy_ids_list = list(.data$policy_id),
      .groups         = "drop"
    )

  # Apply composed policies per invoice (vectorised via vapply)
  computed_int <- vapply(
    seq_len(nrow(invoice_policies)),
    function(i) {
      fecha <- invoice_policies$FechaVenc_Original[[i]]
      if (is.na(fecha)) return(NA_integer_)
      ids  <- invoice_policies$policy_ids_list[[i]]
      pols <- Filter(Negate(is.null), lapply(ids, function(id) pol_lookup[[id]]))
      if (!length(pols)) return(as.integer(fecha))
      as.integer(compose_policies(fecha, pols, holidays_cache))
    },
    integer(1)
  )

  out <- invoice_policies
  out$ledger             <- ledger
  out$FechaVenc_Politica <- as.Date(computed_int, origin = "1970-01-01")
  out$applied_by         <- applied_by
  out$applied_at         <- applied_at

  out <- out[!is.na(out$FechaVenc_Politica), , drop = FALSE]

  out[, c("ledger", "Empresa", "Moneda", "Documento", "Parte", "fecha_factura",
          "FechaVenc_Politica", "policy_ids", "applied_by", "applied_at"),
      drop = FALSE]
}
