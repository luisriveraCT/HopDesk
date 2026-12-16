# =============================================================================
# tests/test_perf21c_festivos_memo.R
# PERF21c. get_holidays() rebuilt the rule of each country and year
# (.festivos_regla(), R/policy_engine.R) on every call: once per day that
# .is_business_day_mx() (R/forecasting_methods.R) walks back, once per aviso
# of R/avisos_inhabiles.R -- ~0.8 s cold in prod (PERF21). Now
# .festivos_regla() keeps each (country, year) in .FESTIVOS_REGLA_MEMO, an
# environment of the process, and the rule itself is .festivos_regla_calcular().
# The rule below is the oracle, VERBATIM from coord/tanda104 8a41d25d:
#   A. the same answers: .festivos_regla(), get_holidays() (ranges, single
#      years, overrides, the staff's official calendar, its default years)
#      and .is_business_day_mx() over every day of 2020-2030, identical();
#   B. the memo: computed once per country and year; two countries or two
#      years never mix; a caller that changes what it got never changes the
#      memo; outside a single country and a year of .FESTIVOS_ANIOS_TOPE
#      nothing is kept (as before: computed, or the same error); its keys have
#      no time zone and a memo filled at UTC+14 answers the same at UTC-6;
#   C. the callers go through the memo;
#   D. mutants (key without the country, key without the year, nothing kept,
#      no year limit, a time zone inside the rule) each fail their check.
# Run from project root:  Rscript --vanilla tests/test_perf21c_festivos_memo.R
# =============================================================================
cat("=== test_perf21c_festivos_memo ===\n\n")
`%||%` <- function(x, y) {   # R/global.R's, the one the app runs with
  if (is.null(x) || length(x) == 0L || (length(x) == 1L && (is.atomic(x) || is.list(x)) && isTRUE(is.na(x)))) y else x
}
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
# Only the named objects of a file, plus their source text for the mutants.
cargar <- function(archivo, nombres) {
  ex <- parse(archivo, keep.source = TRUE, encoding = "UTF-8")
  src <- attr(ex, "srcref"); textos <- list()
  for (i in seq_along(ex)) {
    e <- ex[[i]]
    if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres) {
      eval(e, globalenv())
      textos[[as.character(e[[2]])]] <- paste(as.character(src[[i]]), collapse = "\n")
    }
  }
  textos
}
TXT <- c(cargar("R/policy_engine.R", c(".easter_sunday", ".nth_weekday", ".us_observed", ".festivos_regla_calcular",
                                       ".FESTIVOS_REGLA_MEMO", ".festivos_regla", "get_holidays", ".FESTIVOS_ANIOS_TOPE")),
         cargar("R/forecasting_methods.R", c(".is_business_day_mx", ".prev_business_day_mx")))
ok("A0 R/policy_engine.R defines .festivos_regla_calcular(), .festivos_regla() and its memo .FESTIVOS_REGLA_MEMO",
   is.function(.festivos_regla_calcular) && is.function(.festivos_regla) && is.environment(.FESTIVOS_REGLA_MEMO) &&
     all(c(".festivos_regla_calcular", ".festivos_regla", ".FESTIVOS_REGLA_MEMO") %in% names(TXT)))
hoy_en <- function(...) as.Date("2026-12-16")   # R/zona.R's: get_holidays()' default years

# ── The oracle: coord/tanda104 8a41d25d, verbatim (only its name changes) ───
.festivos_regla_viejo <- function(country, y) {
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
# get_holidays() and the business-day walk, running on the old rule
viejo_env <- new.env(parent = globalenv())
viejo_env$.festivos_regla <- .festivos_regla_viejo
gh_viejo <- get_holidays; environment(gh_viejo) <- viejo_env
viejo_env$get_holidays <- gh_viejo
bd_viejo <- .is_business_day_mx; environment(bd_viejo) <- viejo_env
viejo_env$.is_business_day_mx <- bd_viejo
prev_viejo <- .prev_business_day_mx; environment(prev_viejo) <- viejo_env

vaciar <- function() rm(list = ls(.FESTIVOS_REGLA_MEMO, all.names = TRUE), envir = .FESTIVOS_REGLA_MEMO)
llaves <- function() sort(ls(.FESTIVOS_REGLA_MEMO, all.names = TRUE))
PAISES <- c("MX", "US", "EU", "FR", "XX", "mx", "")
ANIOS  <- 2020:2030
DIAS   <- seq(as.Date("2020-01-01"), as.Date("2030-12-31"), by = "day")
t0 <- proc.time()[["elapsed"]]
HABIL_VIEJO <- vapply(seq_along(DIAS), function(i) bd_viejo(DIAS[i]), TRUE)
t_viejo <- proc.time()[["elapsed"]] - t0

# ── The checks (each starts from an empty memo; the mutants rerun them) ─────
# A1: the rule, every country and year, cold and then from the memo
chk_regla <- function() {
  vaciar()
  frio <- all(vapply(PAISES, function(p) all(vapply(ANIOS, function(y)
    identical(.festivos_regla(p, y), .festivos_regla_viejo(p, y)), TRUE)), TRUE))
  tibio <- all(vapply(rev(PAISES), function(p) all(vapply(rev(ANIOS), function(y)
    identical(.festivos_regla(p, y), .festivos_regla_viejo(p, y)) &&
      identical(.festivos_regla(p, as.numeric(y)), .festivos_regla_viejo(p, as.numeric(y))), TRUE)), TRUE))
  frio && tibio
}
# A2: get_holidays(): ranges, single years, lower case and spaces, overrides
# (applied on every call, never kept), its default years
OV <- data.frame(date = as.Date(c("2026-07-07", "2026-12-25", "2026-03-03")), country = c("MX", "MX", "US"),
                 action = c("add", "remove", "add"), stringsAsFactors = FALSE)
chk_get_holidays <- function() {
  vaciar()
  rangos <- all(vapply(c("MX", "US", "EU", "FR", "XX", " mx "), function(p)
    identical(get_holidays(p, years = ANIOS), gh_viejo(p, years = ANIOS)) &&
      all(vapply(ANIOS, function(y) identical(get_holidays(p, years = y), gh_viejo(p, years = y)), TRUE)), TRUE))
  ov <- identical(get_holidays("MX", 2026, overrides = OV), gh_viejo("MX", 2026, overrides = OV)) &&
    identical(get_holidays("US", 2025:2027, overrides = OV), gh_viejo("US", 2025:2027, overrides = OV)) &&
    identical(get_holidays("MX", 2026), gh_viejo("MX", 2026)) &&          # the override was not kept
    as.Date("2026-07-07") %in% get_holidays("MX", 2026, overrides = OV) && !as.Date("2026-07-07") %in% get_holidays("MX", 2026)
  omision <- identical(get_holidays(), gh_viejo()) && identical(get_holidays("US"), gh_viejo("US"))
  rangos && ov && omision
}
# A3: the staff's official calendar replaces a confirmed year, on every call
chk_oficial <- function() {
  vaciar()
  antes <- identical(get_holidays("MX", 2026:2028), gh_viejo("MX", 2026:2028))   # memo filled with the rule
  assign("mercado_inhabiles_oficiales", envir = globalenv(), function(pais, anios) {
    if (identical(toupper(pais), "MX") && 2027L %in% anios) list(anios = 2027L, fechas = as.Date(c("2027-01-01", "2027-10-15")))
    else list(anios = integer(), fechas = as.Date(character())) })
  con <- get_holidays("MX", 2026:2028)
  oficial <- identical(con, gh_viejo("MX", 2026:2028)) && as.Date("2027-10-15") %in% con && !as.Date("2027-12-25") %in% con
  rm("mercado_inhabiles_oficiales", envir = globalenv())
  despues <- identical(get_holidays("MX", 2026:2028), gh_viejo("MX", 2026:2028)) &&
    !as.Date("2027-10-15") %in% get_holidays("MX", 2027)
  antes && oficial && despues
}
# A4: .is_business_day_mx() every day of 2020-2030, and the walk back
chk_habiles <- function() {
  vaciar()
  nuevo <- vapply(seq_along(DIAS), function(i) .is_business_day_mx(DIAS[i]), TRUE)
  desde <- as.Date(c("2026-01-02", "2026-04-06", "2026-11-17", "2027-01-04", "2024-10-02", "2030-12-26"))
  feriados_entre_semana <- sum(!nuevo & !format(DIAS, "%u") %in% c("6", "7"))
  identical(nuevo, HABIL_VIEJO) && feriados_entre_semana >= 80L &&
    all(vapply(seq_along(desde), function(i) all(vapply(1:5, function(n)
      identical(.prev_business_day_mx(desde[i], n), prev_viejo(desde[i], n)), TRUE)), TRUE))
}
# B1: each country and year computed once: a year of business days, 1 rule
chk_una_vez <- function() {
  vaciar()
  n <- 0L; calc0 <- .festivos_regla_calcular
  assign(".festivos_regla_calcular", function(country, y) { n <<- n + 1L; calc0(country, y) }, envir = globalenv())
  on.exit(assign(".festivos_regla_calcular", calc0, envir = globalenv()))
  d26 <- DIAS[format(DIAS, "%Y") == "2026"]
  r <- vapply(seq_along(d26), function(i) .is_business_day_mx(d26[i]), TRUE)
  una <- n == 1L && identical(llaves(), "MX\r2026") && identical(r, HABIL_VIEJO[format(DIAS, "%Y") == "2026"])
  invisible(get_holidays("MX", 2025:2027)); invisible(get_holidays("MX", 2025:2027))
  una && n == 3L && identical(llaves(), paste0("MX\r", 2025:2027))
}
# B2: two countries (or two years) never mix
chk_paises <- function() {
  vaciar()
  orden <- list(c("MX", 2026), c("US", 2026), c("EU", 2026), c("FR", 2026), c("MX", 2027), c("XX", 2026), c("US", 2027))
  todos <- all(vapply(c(orden, rev(orden)), function(o)
    identical(.festivos_regla(o[1], as.integer(o[2])), .festivos_regla_viejo(o[1], as.integer(o[2]))), TRUE))
  todos && identical(llaves(), sort(c("EU\r2026", "FR\r2026", "MX\r2026", "MX\r2027", "US\r2026", "US\r2027", "XX\r2026"))) &&
    !identical(.festivos_regla("MX", 2026), .festivos_regla("US", 2026)) &&
    identical(get_holidays("US", 2026), gh_viejo("US", 2026)) && identical(get_holidays("MX", 2026), gh_viejo("MX", 2026))
}
# B3: a caller that changes what it got never changes the memo
chk_copia <- function() {
  vaciar()
  r <- .festivos_regla("MX", 2026)
  r$fecha[1] <- as.Date("1999-01-01"); r$clave[2] <- "otra"; r <- rbind(r, r[1, ]); attr(r, "x") <- 1
  m <- .FESTIVOS_REGLA_MEMO[["MX\r2026"]]; m$fecha <- NULL
  h <- get_holidays("MX", 2026); h[1] <- as.Date("1999-01-01"); h <- c(h, as.Date("2026-08-08"))
  identical(.festivos_regla("MX", 2026), .festivos_regla_viejo("MX", 2026)) &&
    identical(get_holidays("MX", 2026), gh_viejo("MX", 2026)) && identical(llaves(), "MX\r2026")
}
# B4: outside one country string and one year of .FESTIVOS_ANIOS_TOPE: the
# same answer or the same error as before, and nothing kept
FUERA <- list(list("MX", 1999L), list("MX", 2101L), list("US", 1900), list("MX", NA), list("MX", "abc"),
              list(NA_character_, 2026L), list(c("MX", "US"), 2026L), list("MX", c(2026L, 2027L)),
              list(1, 2026L), list("MX", integer()), list("MX", NULL))
salida <- function(f, a, b) tryCatch(suppressWarnings(f(a, b)), error = function(e) paste("error:", conditionMessage(e)))
chk_fuera <- function() {
  vaciar()
  iguales <- all(vapply(FUERA, function(x) identical(salida(.festivos_regla, x[[1]], x[[2]]),
                                                     salida(.festivos_regla_viejo, x[[1]], x[[2]])), TRUE))
  iguales && !length(llaves()) &&
    identical(.festivos_regla("MX", 2000L), .festivos_regla_viejo("MX", 2000L)) &&   # the limits are kept
    identical(.festivos_regla("MX", 2100L), .festivos_regla_viejo("MX", 2100L)) &&
    identical(llaves(), c("MX\r2000", "MX\r2100"))
}
# B5: no time zone: keys without one; a memo filled at UTC+14 answers at
# UTC-6 what the old rule gives there; computed at UTC-11, the same
chk_tz <- function() {
  tz0 <- Sys.getenv("TZ", unset = NA)
  on.exit(if (is.na(tz0)) Sys.unsetenv("TZ") else Sys.setenv(TZ = tz0))
  p4 <- c("MX", "US", "EU", "FR")
  Sys.setenv(TZ = "America/Mexico_City")
  ref <- lapply(p4, function(p) gh_viejo(p, years = ANIOS))
  vaciar(); Sys.setenv(TZ = "Pacific/Kiritimati")
  kiri <- lapply(p4, function(p) get_holidays(p, years = ANIOS))
  Sys.setenv(TZ = "America/Mexico_City")
  mx <- lapply(p4, function(p) get_holidays(p, years = ANIOS))
  sin_zona <- all(grepl("^[A-Z]{2}\r[0-9]{4}$", llaves())) && length(llaves()) == length(p4) * length(ANIOS)
  vaciar(); Sys.setenv(TZ = "Pacific/Pago_Pago")
  pago <- lapply(p4, function(p) get_holidays(p, years = ANIOS))
  identical(kiri, ref) && identical(mx, ref) && identical(pago, ref) && sin_zona
}

CHECKS <- list(
  `A1 .festivos_regla(): 7 countries (unknown, lower case and "" too) x 2020-2030, cold and from the memo, identical() to the old rule` = chk_regla,
  `A2 get_holidays(): ranges, single years, " mx ", overrides (never kept) and its default years, identical()` = chk_get_holidays,
  `A3 a year the staff confirmed takes the official calendar, with the memo already full; unloaded, the rule again` = chk_oficial,
  `A4 .is_business_day_mx() on every day of 2020-2030 and .prev_business_day_mx() 1-5 days back, identical()` = chk_habiles,
  `B1 a whole year of .is_business_day_mx() computes the rule ONCE (it was once per business day); get_holidays() twice over 3 years: 3` = chk_una_vez,
  `B2 two countries and two years never mix (MX/US/EU/FR/XX, 2026/2027, both orders)` = chk_paises,
  `B3 changing the table or the dates a caller got (or a copy read from the memo) never changes the memo` = chk_copia,
  `B4 NA, vectors, a number for country, a year out of 2000-2100: same answer or same error as before, and nothing kept` = chk_fuera,
  `B5 no time zone: keys are country and year only; filled at UTC+14, read at UTC-6; computed at UTC-11: identical() to the old rule at UTC-6` = chk_tz)
for (nm in names(CHECKS)) ok(nm, CHECKS[[nm]]())

vaciar()
t0 <- proc.time()[["elapsed"]]
invisible(vapply(seq_along(DIAS), function(i) .is_business_day_mx(DIAS[i]), TRUE))
t_nuevo <- proc.time()[["elapsed"]] - t0
cat(sprintf("      | %d days of .is_business_day_mx(): %.2f s with the old rule, %.2f s with the memo (cold)\n",
            length(DIAS), t_viejo, t_nuevo))

# ── C. The callers go through the memo ──────────────────────────────────────
fuentes <- list.files("R", pattern = "\\.R$", full.names = TRUE)
lineas <- unlist(lapply(fuentes, function(f) {
  x <- readLines(f, warn = FALSE, encoding = "UTF-8"); paste0(f, ":", seq_along(x), ":", x) }))
codigo <- sub("#.*$", "", sub("^[^:]*:[0-9]+:", "", lineas))
calc <- lineas[grepl(".festivos_regla_calcular(", codigo, fixed = TRUE)]
ok("C1 only .festivos_regla() calls .festivos_regla_calcular() (R/policy_engine.R, twice)",
   length(calc) == 2L && all(startsWith(calc, "R/policy_engine.R:")) &&
     all(grepl(".festivos_regla_calcular(country, y)", calc, fixed = TRUE)))
usa <- function(f) any(grepl(".festivos_regla(", codigo[startsWith(lineas, paste0(f, ":"))], fixed = TRUE))
ok("C2 get_holidays() (policy_engine.R), avisos_inhabiles.R and mercado.R still call .festivos_regla()",
   usa("R/policy_engine.R") && usa("R/avisos_inhabiles.R") && usa("R/mercado.R") &&
     grepl(".festivos_regla(country, y)", TXT$get_holidays, fixed = TRUE))
ok("C3 the memo is an environment of the process with no parent (nothing leaks in by inheritance)",
   identical(parent.env(.FESTIVOS_REGLA_MEMO), emptyenv()))

# ── D. Mutants: each must fail its check ────────────────────────────────────
mutante <- function(nombre, de, a) {
  texto <- TXT[[nombre]]
  n <- lengths(regmatches(texto, gregexpr(de, texto, fixed = TRUE)))
  if (n != 1L) stop("mutant anchor found ", n, " times: ", de)
  eval(parse(text = sub(de, a, texto, fixed = TRUE), keep.source = FALSE)[[1]], globalenv())
}
restaurar <- function() for (nm in c(".festivos_regla_calcular", ".festivos_regla"))
  eval(parse(text = TXT[[nm]], keep.source = FALSE)[[1]], globalenv())
MUT <- list(
  `key without the country (countries mix)` =
    list(".festivos_regla", 'llave <- paste(country, anio, sep = "\\r")', "llave <- as.character(anio)", chk_paises),
  `key without the year (years mix)` =
    list(".festivos_regla", 'llave <- paste(country, anio, sep = "\\r")', "llave <- country", chk_regla),
  `nothing kept (computed every time, as before)` =
    list(".festivos_regla", ".FESTIVOS_REGLA_MEMO[[llave]] <- r", "NULL", chk_una_vez),
  `no year limit (1999 and 2101 kept)` =
    list(".festivos_regla", "anio < .FESTIVOS_ANIOS_TOPE[1] || anio > .FESTIVOS_ANIOS_TOPE[2]", "FALSE", chk_fuera),
  `a time zone inside the rule (POSIXct of the local midnight)` =
    list(".festivos_regla_calcular", 'd <- function(m, dd) as.Date(sprintf("%d-%02d-%02d", y, m, dd))',
         'd <- function(m, dd) as.Date(as.POSIXct(sprintf("%d-%02d-%02d", y, m, dd)), tz = "UTC")', chk_tz))
for (nm in names(MUT)) {
  m <- MUT[[nm]]
  cae <- tryCatch({ mutante(m[[1]], m[[2]], m[[3]]); !isTRUE(tryCatch(m[[4]](), error = function(e) FALSE)) },
                  finally = restaurar())
  ok(sprintf("D mutant caught -- %s", nm), cae)
}
ok("D after the mutants, the real code passes every check again", all(vapply(CHECKS[-4], function(f) isTRUE(f()), TRUE)))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
