# =============================================================================
# tests/test_calendario_textos.R
# The Calendario's texts come from the dictionary (tr()), not by hand:
# Cobros/Pagos, «Haz clic en un día…», the URG/IMP marks, the month's name
# and the month picker, «Cambiar mes», and the «Sin datos» notice.
#   1. In Spanish calendar_html() shows exactly what it showed before.
#   2. In English it shows the English texts and none of the Spanish ones.
#   3. mes_es() follows the language too; the «Sin datos» notice
#      (R/ledger_module.R) writes no Spanish by hand.
# Against master, 2 and 3 fail.
# Run from the repo root:  Rscript tests/test_calendario_textos.R
# =============================================================================
cat("=== test_calendario_textos ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(lubridate); library(stringr) })
for (f in c("R/i18n.R", "R/monedas.R", "R/zona.R")) suppressMessages(source(f))
es_funcion <- function(e) is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
  is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function"))
for (e in parse(Sys.getenv("GLOBAL_R", "R/global.R"), keep.source = FALSE, encoding = "UTF-8"))
  if (es_funcion(e)) eval(e, globalenv())

dd <- data.frame(Fecha = as.Date("2026-12-10"), Moneda = "MXN", Parte = "ACEROS", Importe = 1000,
                 stringsAsFactors = FALSE)
cal <- function(idioma) {
  options(hopdesk.idioma = idioma)
  on.exit(options(hopdesk.idioma = NULL))
  suppressMessages(as.character(calendar_html(dd, as.Date("2026-12-01"), "MXN", ledger = "AP",
                                              tags_day = list("2026-12-10" = "both"))))
}
es <- cal("es"); en <- cal("en")

ok("1a Spanish: Cobros / Pagos on the toggle", grepl(">Cobros</button>", es, fixed = TRUE) && grepl(">Pagos</button>", es, fixed = TRUE))
ok("1b Spanish: the hint and «Cambiar mes»",
   grepl("Haz clic en un día para ver el detalle", es, fixed = TRUE) && grepl('title="Cambiar mes"', es, fixed = TRUE))
ok("1c Spanish: «diciembre 2026», the picker's «ene» … «dic», the mark «● URG+IMP»",
   grepl("diciembre 2026", es, fixed = TRUE) && grepl(">ene</button>", es, fixed = TRUE) &&
     grepl(">dic</button>", es, fixed = TRUE) && grepl("● URG+IMP", es, fixed = TRUE))

ok("2a English: Collections / Payments on the toggle",
   grepl(">Collections</button>", en, fixed = TRUE) && grepl(">Payments</button>", en, fixed = TRUE))
ok("2b English: the hint, «Change month», «December 2026», the picker's «Jan»",
   grepl("Click a day to see its detail", en, fixed = TRUE) && grepl('title="Change month"', en, fixed = TRUE) &&
     grepl("December 2026", en, fixed = TRUE) && grepl(">Jan</button>", en, fixed = TRUE))
ok("2c English: none of the Spanish texts is left",
   !any(vapply(c(">Cobros<", ">Pagos<", "Haz clic", "Cambiar mes", "diciembre", ">ene<"),
               function(t) grepl(t, en, fixed = TRUE), logical(1))))

options(hopdesk.idioma = "en"); m_en <- mes_es(as.Date("2026-02-14")); options(hopdesk.idioma = NULL)
ok("3a mes_es() follows the language («February 2026» in English, «febrero 2026» in Spanish)",
   identical(m_en, "February 2026") && identical(mes_es(as.Date("2026-02-14")), "febrero 2026"))
led <- paste(readLines(Sys.getenv("LEDGER_R", "R/ledger_module.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ok("3b the «Sin datos» notice writes no Spanish by hand (R/ledger_module.R)",
   !any(vapply(c("Sin datos SAP cargados", "el filtro de empresa", "Sin facturas en ", "Todas las facturas en ",
                 '"Sin datos: "', '" | combinado: "'), function(t) grepl(t, led, fixed = TRUE), logical(1))))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
