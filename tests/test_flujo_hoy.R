# =============================================================================
# tests/test_flujo_hoy.R
# The Calendario's Flujo marks today (Luis, 2026-12-22, as in Pasivos): the
# column of today's period is titled «Hoy · <label>» (tablas.flujo.hoy, ES/EN)
# and goes out with destacar, so the engine draws it with a solid title in
# primario, a 2 px frame and bold amounts. By days, the column of today; by
# weeks, the one whose week holds today; none when today is outside the range.
# On the dark summary rows (FLUJO NETO, POS. ACUMULADA) the band stays dark and
# the frame takes its text colour; every text on it keeps >= 4.5 in every theme.
#
# Run from project root:  Rscript tests/test_flujo_hoy.R
# =============================================================================
cat("=== test_flujo_hoy ===\n\n")
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

source("R/i18n.R")
HTML <- htmltools::HTML
source("R/monedas.R"); source("R/hd_columnas.R"); source("R/zona.R")
cargar <- function(archivo, nombres) {
  for (e in parse(archivo, keep.source = FALSE))
    if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]]) %in% nombres)
      eval(e, globalenv())
}
cargar("R/persistence.R", "tag_label")
cargar("R/cashflow_export_module.R", c(".bucket_labels"))
cargar("R/cashflow_preview_module.R", c("cashflow_tabla_columnas", ".cf_columna_hoy"))

periodos <- function(cols) Filter(function(c) grepl("^b[0-9]+$", c$campo), cols)
marcadas <- function(cols) vapply(Filter(function(c) isTRUE(c$destacar), periodos(cols)), `[[`, "", "campo")
titulo   <- function(cols, campo) Find(function(c) identical(c$campo, campo), cols)$titulo %||%
                                  Find(function(c) identical(c$campo, campo), cols)$etiqueta

# ── 1. By days: Luis's week, 21–27 dic, today Tuesday 22 ─────────────────────
dias <- seq(as.Date("2026-12-21"), as.Date("2026-12-27"), by = "day")
lbl_d <- .bucket_labels(dias, "daily", "es")
cols <- cashflow_tabla_columnas(lbl_d, dias, "daily", as.Date("2026-12-22"))
ok("by days: only today's column (the 2nd) is marked", identical(marcadas(cols), "b2"))
tit <- vapply(periodos(cols), function(c) paste(unlist(c[c("titulo", "etiqueta", "nombre")]), collapse = ""), "")
ok(sprintf("by days: its title is «Hoy · %s» (tablas.flujo.hoy) and no other says Hoy", lbl_d[2]),
   sum(grepl(paste0("^Hoy · ", lbl_d[2], "$"), tit)) == 1L && sum(grepl("Hoy", tit)) == 1L)
ok("the other columns keep their labels", all(vapply(lbl_d[-2], function(l) any(tit == l), logical(1))))
ok("Día 0 and Total are never marked",
   !any(vapply(Filter(function(c) c$campo %in% c("Dia0", "Total"), cols), function(c) isTRUE(c$destacar), logical(1))))

# ── 2. By weeks: today inside a week marks that week ─────────────────────────
semanas <- seq(as.Date("2026-12-14"), as.Date("2027-01-11"), by = "week")
lbl_s <- .bucket_labels(semanas, "weekly", "es")
ok("by weeks: Tuesday 22 marks the week of Monday 21 (the 2nd)",
   identical(marcadas(cashflow_tabla_columnas(lbl_s, semanas, "weekly", as.Date("2026-12-22"))), "b2"))
ok("by weeks: a Sunday stays in its week (27 dic -> the 2nd), the Monday after moves on (28 -> the 3rd)",
   identical(marcadas(cashflow_tabla_columnas(lbl_s, semanas, "weekly", as.Date("2026-12-27"))), "b2") &&
     identical(marcadas(cashflow_tabla_columnas(lbl_s, semanas, "weekly", as.Date("2026-12-28"))), "b3"))
ok("by weeks: the last week holds its 7 days and no more",
   identical(marcadas(cashflow_tabla_columnas(lbl_s, semanas, "weekly", as.Date("2027-01-17"))), "b5") &&
     length(marcadas(cashflow_tabla_columnas(lbl_s, semanas, "weekly", as.Date("2027-01-18")))) == 0L)

# ── 3. Today outside the range, or no periods: nothing marked ────────────────
ok("a range in the past or the future marks nothing",
   length(marcadas(cashflow_tabla_columnas(lbl_d, dias, "daily", as.Date("2027-02-01")))) == 0L &&
     length(marcadas(cashflow_tabla_columnas(lbl_d, dias, "daily", as.Date("2026-12-01")))) == 0L &&
     length(marcadas(cashflow_tabla_columnas(lbl_s, semanas, "weekly", as.Date("2026-12-13")))) == 0L)
ok("without buckets (the old call) nothing is marked and nothing breaks",
   length(marcadas(cashflow_tabla_columnas(lbl_d))) == 0L)

# ── 4. The words, in both languages ──────────────────────────────────────────
es <- jsonlite::fromJSON("www/i18n/es.json"); en <- jsonlite::fromJSON("www/i18n/en.json")
ok("tablas.flujo.hoy: «Hoy» / «Today»", identical(es[["tablas.flujo.hoy"]], "Hoy") && identical(en[["tablas.flujo.hoy"]], "Today"))

# ── 5. The server passes the periods, the grouping and the browser's today ──
srv <- paste(readLines("R/cashflow_preview_module.R", warn = FALSE), collapse = "\n")
ok("the server builds the columns with all_buckets, grouping_used and hoy_usuario()",
   grepl("cashflow_tabla_columnas\\(ed\\$bucket_labels %\\|\\|% character\\(0\\), ed\\$all_buckets,\\s*ed\\$grouping_used %\\|\\|% \"daily\", hoy_usuario\\(\\)\\)", srv))

# ── 6. The dark summary rows: band kept, frame in its text colour ────────────
uc <- paste(readLines("R/ui_components.R", warn = FALSE), collapse = "\n")
ok("tr.hdt-resumen td.hdt-destacar keeps encabezado and frames in oscuro-texto, bold",
   grepl("table\\.hdt-tabla tr\\.hdt-resumen td\\.hdt-destacar,\\s*table\\.hdt-tabla tbody tr\\.hdt-resumen:hover td\\.hdt-destacar \\{[^}]*background: var\\(--hd-encabezado\\);[^}]*inset 2px 0 0 var\\(--hd-oscuro-texto\\), inset -2px 0 0 var\\(--hd-oscuro-texto\\);[^}]*font-weight: 800", uc))
ok("the dark-row rule comes after the light one, so it wins the background",
   regexpr("tr\\.hdt-resumen td\\.hdt-destacar", uc) > regexpr("td\\.hdt-destacar:not\\(\\.hdt-tc-estado\\)", uc))

source("R/tema_registro.R"); source("R/tema_contraste.R")
for (t in names(HD_TEMAS)) local({
  tk <- tema_tokens(t)
  f <- tk[["encabezado"]]
  textos <- c("oscuro-texto", "leg-oscuro-exito-6ee7a0", "leg-oscuro-peligro-ff8a8a", "leg-oscuro-texto-2-a9bdd3")
  r <- vapply(textos, function(x) tema_contraste(tk[[x]], f), numeric(1))
  ok(sprintf("%s: every text of the dark rows and the frame on encabezado >= 4.5 (min %.2f)", t, min(r)), all(r >= 4.5))
  ok(sprintf("%s: the solid title, primario-texto on primario >= 4.5 (%.2f)", t,
             tema_contraste(tk[["primario-texto"]], tk[["primario"]])),
     tema_contraste(tk[["primario-texto"]], tk[["primario"]]) >= 4.5)
})

cat(sprintf("\n%d passed, %d failed\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
