# =============================================================================
# tests/test_tema_t61.R
# TEMA 6 (T6-1): R/global.R and R/tiers_module.R to theme roles.
#   1. CALENDAR_THEME (R/global.R, 14 hand-written colours) was dead code:
#      nothing read it. It is gone and must not come back, neither defined
#      nor read, in R/, app.R, www/ or scripts/.
# Run from project root:  Rscript tests/test_tema_t61.R
# =============================================================================
cat("=== test_tema_t61 ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else           { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
leer <- function(f) readLines(f, warn = FALSE, encoding = "UTF-8")
codigo <- c("app.R", list.files(c("R", "scripts"), pattern = "\\.R$", recursive = TRUE, full.names = TRUE),
            list.files("www", pattern = "\\.(js|css|html)$", recursive = TRUE, full.names = TRUE))

# ── 1. CALENDAR_THEME stays gone ─────────────────────────────────────────────
donde <- codigo[vapply(codigo, function(f) any(grepl("CALENDAR_THEME", leer(f), fixed = TRUE)), logical(1))]
ok(sprintf("1: CALENDAR_THEME is neither defined nor read anywhere (%d files looked at%s)",
           length(codigo), if (length(donde)) paste0("; found in ", paste(donde, collapse = ", ")) else ""),
   length(codigo) > 50L && !length(donde))

# ── 2. The calendar's currency pill: moneda_color(), its tint by color-mix ──
# T136: the colour is the currency's place in the client's order, the same
# rule as Bancos, Pasivos and the Reporte (R/monedas.R). The palette by code
# (.CURRENCY_COLORS / .currency_color) is gone.
m <- new.env(); m$`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
sys.source("R/monedas.R", envir = m)
bancos <- paste(leer("R/bancos_module.R"), collapse = "\n")
ok("2: the palette by code is gone from R/bancos_module.R",
   !grepl(".CURRENCY_COLORS", bancos, fixed = TRUE) && !grepl(".currency_color", bancos, fixed = TRUE))
g <- paste(leer("R/global.R"), collapse = "\n")
cuerpo <- regmatches(g, regexpr("calendar_html <- function\\([\\s\\S]*?\\n\\}\\n", g, perl = TRUE))
ok("2: calendar_html() takes the colour and its tint from moneda_color() with the order it is given (currentColor if R/monedas.R is not loaded), with no hex of its own",
   length(cuerpo) == 1L &&
     grepl("monedas_orden        = NULL", cuerpo, fixed = TRUE) &&
     grepl('cur_col  <- tryCatch(moneda_color(cur, monedas_orden), error = function(e) "currentColor")', cuerpo, fixed = TRUE) &&
     grepl("moneda_color(cur, monedas_orden, pct = 13)", cuerpo, fixed = TRUE) &&
     !grepl("#[0-9A-Fa-f]{6}", cuerpo) && !grepl("rgba(", cuerpo, fixed = TRUE))
ok("2: its one caller passes the session's order",
   any(grepl("monedas_orden        = monedas_orden_sesion(shared, available)", leer("R/ledger_module.R"), fixed = TRUE)))
o <- m$monedas_orden_colores(c("MXN", "USD", "USD", "EUR"), "MXN")
ok("2: the pill's colour and tint by place (MXN base, USD 2nd, any other grey)",
   identical(m$moneda_color("MXN", o), "var(--hd-moneda-1)") && identical(m$moneda_color(" usd ", o), "var(--hd-moneda-2)") &&
     identical(m$moneda_color("XYZ", o), "var(--hd-moneda-otra)") && identical(m$moneda_color("MXN", NULL), "var(--hd-moneda-otra)") &&
     identical(m$moneda_color("MXN", o, pct = 13), "color-mix(in srgb, var(--hd-moneda-1) 13%, transparent)"))

# ── 3. A color-mix percentage inside sprintf() is written %% ────────────────
# color-mix(... 30%, ...) in a sprintf() format is an invalid format: the
# permissions editor's header failed to draw that way on the first try of
# T6-1 (seen in the browser test). Every literal sprintf() format in the
# app is evaluated with dummy arguments, and none may carry a bare N%.
archivos_r <- c("app.R", list.files("R", pattern = "\\.R$", recursive = TRUE, full.names = TRUE))
malos <- character()
for (f in archivos_r) {
  for (ex in tryCatch(parse(f, keep.source = FALSE), error = function(e) list())) {
    llamadas <- list(); recorre <- function(x) {
      if (is.call(x)) {
        if (identical(x[[1]], as.name("sprintf")) && length(x) >= 2L && is.character(x[[2]])) llamadas[[length(llamadas) + 1L]] <<- x[[2]]
        for (y in as.list(x)[-1]) if (!missing(y)) recorre(y)
      }
    }
    recorre(ex)
    for (fmt in llamadas) if (grepl("color-mix", fmt, fixed = TRUE) && grepl("[0-9]%[^%]|[0-9]%$", gsub("%%", "", fmt)))
      malos <- c(malos, sprintf("%s: %s", f, substr(fmt, 1, 80)))
  }
}
ok(sprintf("3: no sprintf() format with color-mix has a bare N%% (%d files parsed%s)", length(archivos_r),
           if (length(malos)) paste0("; ", paste(malos, collapse = " | ")) else ""), !length(malos))
t <- readLines("R/tiers_module.R", warn = FALSE, encoding = "UTF-8")
i <- grep("letter-spacing:1px; text-transform:uppercase; background:%s; border:1px solid color-mix", t, fixed = TRUE)
ok("3: the permissions editor's tier pill builds (its sprintf() runs)",
   length(i) == 1L && grepl("30%, transparent)", sprintf(regmatches(t[i], regexpr('"[^"]+"', t[i])) |> (\(s) substr(s, 2, nchar(s) - 1))(), "#0D1B3E"), fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
