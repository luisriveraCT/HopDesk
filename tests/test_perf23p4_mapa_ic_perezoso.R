# =============================================================================
# tests/test_perf23p4_mapa_ic_perezoso.R
# PERF23 partida 4 (2026-12-16): the Mapa IC's library -- vis, visNetwork-binding
# and htmlwidgets, ~860 KB, 644 KB of it JavaScript -- went with EVERY page,
# because treasuryMapUI() held visNetworkOutput() and the page carries the
# dependencies of its static UI. Now the widget comes from the server
# (output$map_net_ui, a renderUI), and Shiny suspends that output while
# Interco keeps the map's view display:none (until «Mapa IC»): the library
# arrives the first time the map is seen. renderVisNetwork and the proxy are
# as before.
#   1. treasuryMapUI() and intercoUI() carry none of the three dependencies.
#   2. The widget's container is inside Interco's map view, which starts
#      display:none (else Shiny would draw it at once and nothing is saved).
#   3. Guard: every visNetworkOutput() in R/ and app.R is inside a renderUI()
#      (a new one in a static UI would bring the library back), with its
#      counter-proof.
#   4. The real treasuryMapServer (testServer): the renderUI brings the widget
#      with the three dependencies, under the id renderVisNetwork draws, and
#      the map still draws.
# Run from project root:  Rscript --vanilla tests/test_perf23p4_mapa_ic_perezoso.R
# =============================================================================
cat("=== test_perf23p4_mapa_ic_perezoso ===\n\n")
suppressPackageStartupMessages({ library(shiny); library(htmltools) })
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
COMPANY_MAP <- c(ZZZ = "Otra Empresa")
cargar <- function(archivo, nombre) for (e in parse(archivo, keep.source = FALSE))
  if (is.call(e) && as.character(e[[1]]) %in% c("<-", "=") && identical(as.character(e[[2]]), nombre)) eval(e, envir = globalenv())
cargar("R/erp_connector_registry.R", "SAP_B1_ERP_TYPE")
source("R/zona.R")
cargar("R/vencidos_module.R", "facturas_ids")
for (f in c("R/tema_registro.R", "R/i18n.R", "R/monedas.R", "R/ppl_generator.R", "R/pagos_layouts.R", "R/hd_registro.R",
            "R/hd_piezas.R", "R/hd_columnas.R", "R/hd_table.R")) source(f)
.i18n_dir <- file.path(getwd(), "www", "i18n")
puede <- function(usuario, permiso) TRUE
source("R/treasury_map_module.R")
cargar("R/interco_module.R", "intercoUI")

.pass <- 0L; .fail <- 0L
ok <- function(label, cond, detalle = NULL) {
  if (isTRUE(cond)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L; if (length(detalle)) cat("       ", detalle, "\n") }
}
GRUPO <- c("vis", "visNetwork-binding", "htmlwidgets")
deps_de <- function(x) vapply(htmltools::findDependencies(x), function(d) d$name, "")

cat("== 1. The static UI carries none of the map's library ==\n")
d_mapa <- deps_de(treasuryMapUI("ic-icmap"))
ok("1.1 treasuryMapUI() carries no vis / visNetwork-binding / htmlwidgets", !any(GRUPO %in% d_mapa),
   paste(intersect(GRUPO, d_mapa), collapse = ", "))
ui_ic <- intercoUI("ic")
d_ic <- deps_de(ui_ic)
ok("1.2 intercoUI() carries none of them either", !any(GRUPO %in% d_ic), paste(intersect(GRUPO, d_ic), collapse = ", "))

cat("== 2. The widget's container waits in Interco's hidden map view ==\n")
q <- htmltools::tagQuery(ui_ic)
vista <- q$find("#ic-ic_map_view")
estilo <- if (vista$length() == 1L) vista$selectedTags()[[1]]$attribs$style %||% "" else ""
ok("2.1 the map view starts display:none (Shiny suspends what is inside it)", grepl("display:\\s*none", estilo), estilo)
ok("2.2 the widget's container (map_net_ui) is inside that view", vista$find("#ic-icmap-map_net_ui")$length() == 1L)

cat("== 3. Guard: every visNetworkOutput() is inside a renderUI() ==\n")
fuera_de_renderui <- function(archivos) {
  m <- character(0)
  for (f in archivos) {
    pd <- utils::getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8"))
    if (is.null(pd)) next
    padre <- function(id) pd$parent[match(id, pd$id)]
    for (s in pd$id[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text == "visNetworkOutput"]) {
      id <- padre(padre(s)); dentro <- FALSE
      while (!is.na(id) && id > 0) {
        hijos <- pd[pd$parent == id & pd$token == "expr", ]
        cab <- if (nrow(hijos)) hijos$id[order(hijos$line1, hijos$col1)][1] else NA
        if (!is.na(cab) && any(pd$parent == cab & pd$token == "SYMBOL_FUNCTION_CALL" & pd$text == "renderUI")) { dentro <- TRUE; break }
        id <- padre(id)
      }
      if (!dentro) m <- c(m, sprintf("%s:%d", f, pd$line1[match(s, pd$id)]))
    }
  }
  m
}
archivos <- c(list.files("R", "\\.R$", recursive = TRUE, full.names = TRUE), "app.R")
n_vno <- sum(vapply(archivos, function(f) length(grep("visNetworkOutput(", readLines(f, warn = FALSE), fixed = TRUE)), 0L))
fuera <- fuera_de_renderui(archivos)
ok(sprintf("3.1 no visNetworkOutput() outside a renderUI (%d found in the code)", n_vno), n_vno >= 1L && !length(fuera),
   paste(fuera, collapse = ", "))
tmp <- tempfile(fileext = ".R")
writeLines(c('ui <- function(id) div(visNetwork::visNetworkOutput("x"))',
             'srv <- function(output) output$y <- renderUI(visNetwork::visNetworkOutput("y"))'), tmp)
f3 <- fuera_de_renderui(tmp)
ok("3.2 counter-proof: one in a static UI is caught, the one inside renderUI is not", length(f3) == 1L && grepl(":1$", f3))
unlink(tmp)

cat("== 4. The real treasuryMapServer ==\n")
ar <- data.frame(.ini = "BBB", Parte = "Empresa A", Documento = c("D-1", "D-2"),
                 `Fecha de vencimiento` = as.Date(c("2026-10-05", "2026-10-12")), `Saldo vencido` = c(100, 200),
                 Moneda = "MXN", check.names = FALSE, stringsAsFactors = FALSE)
shared <- list(company_map = function() c(AAA = "Empresa A", BBB = "Empresa B"), current_user = function() "tester")
ic_rv <- reactive(list(ar = ar))
shiny::testServer(treasuryMapServer, args = list(shared = shared, ic_invoices_rv = ic_rv), {
  session$setInputs(map_cur = "MXN")
  session$flushReact()
  w <- tryCatch(output$map_net_ui, error = function(e) NULL)
  d <- vapply(w$deps %||% list(), function(x) x$name %||% "", "")
  ok("4.1 the renderUI brings the widget with vis, visNetwork-binding and htmlwidgets", all(GRUPO %in% d),
     paste(d, collapse = ", "))
  ok("4.2 ...under the id renderVisNetwork draws (map_net), as a visNetwork widget",
     grepl(sprintf("id=\"%s\"", session$ns("map_net")), w$html %||% "", fixed = TRUE) && grepl("visNetwork", w$html %||% "", fixed = TRUE))
  red <- tryCatch(output$map_net, error = function(e) NULL)
  ok("4.3 the map still draws (renderVisNetwork, unchanged)", !is.null(red) && nzchar(as.character(red)[1]))
})

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
