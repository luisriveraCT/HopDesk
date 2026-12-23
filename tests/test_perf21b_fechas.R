# =============================================================================
# tests/test_perf21b_fechas.R
# PERF21b. .clamp_day() and .ym_date() (R/pasivos_engine.R) built each date
# reading text twice (as.Date(sprintf())) plus lubridate::days_in_month(),
# one date per call inside the recurrence and schedule loops: ~1.2 s of a
# cold Pasivos calculation in prod (reportes/PERF21_paso0.md), far more on
# Windows. They now count days with integers (H. Hinnant's days_from_civil),
# same signature, no text, no time zone. The rule is hard: identical() to
# the code they replace, kept VERBATIM below as the oracle (8a41d25d):
#   1. .ym_date(): every year 1900-2199 x month x day 1-31 (111,600 dates;
#      month ends clamped; 1900, 2000 and 2100), each scalar and in one
#      vector; years 0, 1, 999, 9999; a double year (lubridate::year())
#      and a fractional day;
#   2. .clamp_day(): the same years and months with days NA, 1, 28-31, 45;
#   3. what as.Date() could not read stops on both sides (NA day, day 0 or
#      negative, month 0 or 13, NA year, year 10000);
#   4. the same dates under TZ Asia/Tokyo and America/Mexico_City (CM27:
#      nothing goes through POSIXct);
#   5. pasivos_expand_recurrence(), every type, and pasivos_recurrencia_fechas()
#      from old starts (its x4 restart), new helpers against the oracle's;
#   6. pasivos_generate_provisions() over the synthetic liabilities
#      (tests/helpers/pasivos_sintetico.R: every category and recurrence,
#      financieros monthly / weekly / yearly with dia_pago 31), with their
#      warnings and messages.
# Mutants (scratchpad, by PERF21B_MOTOR_R: another copy of the engine) must
# each fail somewhere: no 100-year rule; m < 2; min() for pmin(); no stop();
# a date through POSIXct.
# Run from project root:  Rscript --vanilla tests/test_perf21b_fechas.R
# =============================================================================
cat("=== test_perf21b_fechas ===\n\n")
source("tests/helpers/pasivos_arnes.R")
suppressPackageStartupMessages(library(shiny))
for (f in c("R/pasivos_wizard_validate.R", "R/pasivos_wizard_module.R", "R/catalogo_mercado.R", "R/fx_banxico.R"))
  suppressMessages(source(f))
source("tests/helpers/pasivos_sintetico.R")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else { cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n"); .fail <<- .fail + 1L }
}

# The new helpers, from the engine (or a mutant's copy of it).
cargar <- function(archivo, nombres) for (e in parse(archivo, keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres)
    eval(e, envir = globalenv())
cargar(Sys.getenv("PERF21B_MOTOR_R", "R/pasivos_engine.R"), c(".dias_mes", ".clamp_day", ".ym_date"))
NUEVAS <- list(.clamp_day = .clamp_day, .ym_date = .ym_date)

# The oracle: the two functions as they were (8a41d25d), VERBATIM.
.clamp_day_viejo <- function(year, month, day) {
  max_day <- lubridate::days_in_month(as.Date(sprintf("%04d-%02d-01", year, month)))
  min(as.integer(day), as.integer(max_day))
}
.ym_date_viejo <- function(year, month, day) {
  as.Date(sprintf("%04d-%02d-%02d", year, month, .clamp_day_viejo(year, month, day)))
}
VIEJAS <- list(.clamp_day = .clamp_day_viejo, .ym_date = .ym_date_viejo)
# The engine looks them up by name in globalenv: run `expr` with one pair.
con <- function(par, expr) {
  antes <- mget(names(par), envir = globalenv())
  on.exit(for (n in names(antes)) assign(n, antes[[n]], envir = globalenv()))
  for (n in names(par)) assign(n, par[[n]], envir = globalenv())
  expr
}
para <- function(f) tryCatch({ f; "sin error" }, error = function(e) "para")
para_o <- function(x) tryCatch(x, error = function(e) structure(conditionMessage(e), class = "falla"))

# ── 1. .ym_date over 111,600 dates ─────────────────────────────────────────
g <- expand.grid(y = 1900:2199, m = 1:12, d = 1:31)
v_viejo <- lapply(seq_len(nrow(g)), function(i) .ym_date_viejo(g$y[i], g$m[i], g$d[i]))
v_nuevo <- lapply(seq_len(nrow(g)), function(i) .ym_date(g$y[i], g$m[i], g$d[i]))
dif <- which(!mapply(identical, v_viejo, v_nuevo))
ok(sprintf("1 .ym_date: the %d dates (1900-2199 x 12 x 1-31), one by one, identical (value, class, double)", nrow(g)),
   !length(dif), if (length(dif)) paste(utils::head(apply(g[dif, ], 1, paste, collapse = "-"), 5), collapse = " "))
V_VIEJO <- do.call(c, v_viejo)
ok("1 ... and in one vector call", identical(.ym_date(g$y, g$m, g$d), V_VIEJO))
ok("1 the month ends: 1900-02 has 28, 2000-02 29, 2100-02 28, 2024-02 29, 2026-04 30",
   identical(format(.ym_date(c(1900L, 2000L, 2100L, 2024L, 2026L), c(2L, 2L, 2L, 2L, 4L), 31L), "%d"), c("28", "29", "28", "29", "30")))
bordes <- list(c(0, 1, 1), c(1, 3, 1), c(999, 12, 31), c(1000, 2, 29), c(9999, 12, 31), c(1600, 2, 30))
ok("1 years 0, 1, 999, 1000, 9999 and 1600 (a 400-year leap), identical",
   all(vapply(bordes, function(b) identical(.ym_date(b[1], b[2], b[3]), .ym_date_viejo(b[1], b[2], b[3])), TRUE)))
ok("1 a double year (lubridate::year()) and a fractional day, identical",
   identical(.ym_date(lubridate::year(as.Date("2026-03-04")), 2, 30.7), .ym_date_viejo(lubridate::year(as.Date("2026-03-04")), 2, 30.7)))

# ── 2. .clamp_day ───────────────────────────────────────────────────────────
gc_ <- expand.grid(y = 1900:2199, m = 1:12, d = c(NA, 1L, 28L, 29L, 30L, 31L, 45L))
dif <- which(!vapply(seq_len(nrow(gc_)), function(i)
  identical(.clamp_day(gc_$y[i], gc_$m[i], gc_$d[i]), .clamp_day_viejo(gc_$y[i], gc_$m[i], gc_$d[i])), TRUE))
ok(sprintf("2 .clamp_day: %d cases (days NA, 1, 28-31, 45), identical", nrow(gc_)), !length(dif),
   if (length(dif)) paste(utils::head(apply(gc_[dif, ], 1, paste, collapse = "-"), 5), collapse = " "))

# ── 3. What as.Date() could not read stops on both sides ────────────────────
malos <- list(c(2026, 1, NA), c(2026, 1, 0), c(2026, 1, -1), c(2026, 0, 1), c(2026, 13, 1), c(NA, 1, 1), c(10000, 1, 1), c(-1, 1, 1))
r_v <- vapply(malos, function(b) para(.ym_date_viejo(b[1], b[2], b[3])), "")
r_n <- vapply(malos, function(b) para(.ym_date(b[1], b[2], b[3])), "")
ok("3 NA day, day 0 / -1, month 0 / 13, NA year, year 10000 / -1: the oracle stops on all of them",
   all(r_v == "para"), paste(r_v, collapse = " "))
ok("3 ... and so does the new one", all(r_n == "para"), paste(r_n, collapse = " "))

# ── 4. The time zone does not enter (CM27) ──────────────────────────────────
tz0 <- Sys.getenv("TZ", unset = NA)
g2 <- g[g$y >= 2020L & g$y <= 2031L, ]
en_zona <- function(z) { Sys.setenv(TZ = z); on.exit(if (is.na(tz0)) Sys.unsetenv("TZ") else Sys.setenv(TZ = tz0))
  list(n = .ym_date(g2$y, g2$m, g2$d), v = do.call(c, lapply(seq_len(nrow(g2)), function(i) .ym_date_viejo(g2$y[i], g2$m[i], g2$d[i])))) }
base <- V_VIEJO[g$y >= 2020L & g$y <= 2031L]
for (z in c("Asia/Tokyo", "America/Mexico_City")) {
  r <- en_zona(z)
  ok(sprintf("4 TZ %s: the same dates as without it, both sides", z), identical(r$n, base) && identical(r$v, base))
}

# ── 5. The recurrences, new helpers against the oracle's ────────────────────
desde <- as.Date(c("2024-01-31", "2024-02-29", "2025-02-28", "2026-12-15", "2027-03-01", "2100-02-01"))
reglas <- list(
  list("monthly_day", list(day = 31L)), list("monthly_day", list(day = 29L)), list("monthly_day", list(day = 1L)),
  list("monthly_nth_weekday", list(nth = 2L, wday = 3L)),
  list("biweekly", list(day1 = 15L, day2 = 31L)), list("biweekly", list(day1 = 14L, day2 = 28L)), list("biweekly", list()),
  list("interval_days", list(anchor_date = "2024-01-15", interval_days = 14L)),
  list("weekly", list(wday = 5L)),
  list("quarterly", list(anchor_month = 2L, day = 31L)), list("quarterly", list(anchor_month = 11L, day = 30L)),
  list("bimestral", list(anchor_month = 1L, day = 31L)), list("bimestral", list(anchor_month = 12L, day = 29L)),
  list("yearly", list(month = 2L, day = 29L)), list("yearly", list(month = 4L, day = 31L)),
  list("custom", list(dates = c("2027-01-10", "2025-06-30", "2026-12-20"))))
fallan <- character()
for (r in reglas) for (f in desde) for (n in c(1L, 12L, 64L)) {
  a <- con(VIEJAS, para_o(pasivos_expand_recurrence(r[[1]], r[[2]], as.Date(f, origin = "1970-01-01"), n)))
  b <- con(NUEVAS, para_o(pasivos_expand_recurrence(r[[1]], r[[2]], as.Date(f, origin = "1970-01-01"), n)))
  if (!identical(a, b)) fallan <- c(fallan, sprintf("%s %s n=%d", r[[1]], as.Date(f, origin = "1970-01-01"), n))
}
ok(sprintf("5 pasivos_expand_recurrence: %d rules x %d starts x n 1/12/64, identical", length(reglas), length(desde)),
   !length(fallan), paste(utils::head(fallan, 4), collapse = " | "))
viejos <- list(monthly_day = list(day = 31L), biweekly = list(day1 = 15L, day2 = 31L), quarterly = list(anchor_month = 1L, day = 31L),
               bimestral = list(anchor_month = 2L, day = 30L), yearly = list(month = 2L, day = 29L))
fallan <- character()
for (tipo in names(viejos)) for (ini in c("2001-01-31", "2015-03-31", "2024-02-29")) {
  l <- list(fecha_inicio = ini, recurrence_type = tipo, recurrence_params = list(viejos[[tipo]]))
  a <- con(VIEJAS, pasivos_recurrencia_fechas(l, as.Date("2027-12-31")))
  b <- con(NUEVAS, pasivos_recurrencia_fechas(l, as.Date("2027-12-31")))
  if (!identical(a, b) || !length(a)) fallan <- c(fallan, paste(tipo, ini))
}
ok("5 pasivos_recurrencia_fechas from 2001, 2015 and 2024 starts (its x4 restart), identical and not empty",
   !length(fallan), paste(fallan, collapse = " | "))

# ── 6. pasivos_generate_provisions over the synthetic liabilities ───────────
.uuid_n <- 0L
utils::assignInNamespace("UUIDgenerate", function(use.time = NA, n = 1L, output = c("string", "raw", "uid")) {
  .uuid_n <<- .uuid_n + 1L; sprintf("id%07d", .uuid_n)
}, ns = "uuid")
RELOJ <- as.POSIXct("2026-12-15 03:00:00", tz = "UTC")
Sys.time <- function() RELOJ
load_pasivos_estimates <- function(client_id = NULL) {
  f <- seq(as.Date("2025-01-01"), as.Date("2029-12-01"), by = "month")
  tibble::tibble(metric = c(rep("tiie28", length(f)), rep("fx_usd_mxn", length(f))), fecha = c(f, f),
                 value = c(9 + seq_along(f) / 100, 17 + seq_along(f) / 50),
                 source_method = "manual", is_frozen = FALSE, updated_by = "t", updated_at = RELOJ)
}
correr <- function(...) {
  .uuid_n <<- 0L; avisos <- character(); dichos <- character()
  r <- withCallingHandlers(tryCatch(pasivos_generate_provisions(...), error = function(e) structure(conditionMessage(e), class = "falla")),
    warning = function(w) { avisos <<- c(avisos, conditionMessage(w)); invokeRestart("muffleWarning") },
    message = function(m) { dichos <<- c(dichos, conditionMessage(m)); invokeRestart("muffleMessage") })
  list(r = r, avisos = avisos, dichos = dichos)
}
pp <- ps_politicas()
N_ESC <- as.integer(Sys.getenv("PERF21B_ESCENARIOS", "80"))
fallan <- character(); filas <- 0L; cats <- character(); tipos <- character()
for (s in seq_len(N_ESC)) {
  set.seed(2100L + s)
  hoy <- as.Date("2026-12-15") + sample(-400:400, 1L)
  l <- ps_pasivo(s, hoy)
  pol <- ps_politicas_de(pp)
  fin <- if (runif(1) < 0.2) hoy + sample(10:500, 1L) else NULL
  args <- list(l, window_start = hoy, window_end = fin, policies_for_liability = pol, client_id = PASIVOS_CID)
  a <- con(VIEJAS, do.call(correr, args)); b <- con(NUEVAS, do.call(correr, args))
  if (!identical(a, b)) fallan <- c(fallan, sprintf("%d (%s)", s, l$categoria))
  if (is.data.frame(b$r)) filas <- filas + nrow(b$r)
  cats <- c(cats, l$categoria); tipos <- c(tipos, if (is.null(l$recurrence_type)) NA_character_ else as.character(l$recurrence_type)[1])
}
ok(sprintf("6 pasivos_generate_provisions: %d synthetic liabilities (%d rows), identical with their warnings", N_ESC, filas),
   !length(fallan) && filas > 0L, paste(utils::head(fallan, 5), collapse = " | "))
ok("6 ... covering regular, tarjeta and financiero, and the date recurrences",
   all(c("regular", "tarjeta", "financiero") %in% cats) &&
     all(c("monthly_day", "biweekly", "bimestral", "quarterly", "yearly") %in% tipos),
   paste(sort(unique(cats)), collapse = ","))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
