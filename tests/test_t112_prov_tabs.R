# =============================================================================
# tests/test_t112_prov_tabs.R
# T112: Proveedores' "Importar Excel" tab is shown/hidden by permission only
# once the module's UI is in the page (input$ui_pintada, sent by
# proveedoresUI() every time it is drawn), and again on every redraw.
# Before: proveedoresServer runs with Ajustes whether or not the section is
# open, so show/hideTab went to a tabset not yet there -- the console error
# "There is no tabsetPanel ... 'prov_mod-prov_tabs'" (staff at home, seen in
# Chrome in T106) -- and, drawn later, the tab stayed visible to whoever may
# not write the catalog.
# T147: one mechanism that fails closed. The UI is born with
# prov-escritura-pendiente on its root (no ＋ Nuevo proveedor, no Importar
# Excel, no Inactivar selección) and only the server, with
# can_manage_proveedores, takes it off. show/hideTab are gone.
#   1  before the UI is drawn: the server says nothing
#   2  drawn, without can_manage_proveedores: the class stays (hidden)
#   3  drawn again: it stays again (the new DOM is born hidden too)
#   4  the permission arrives (ver como, a jump): the class goes
#   5  the observer starts by waiting for ui_pintada
#   6  the UI is born hidden: the class on the root, and the CSS hides
#      ＋ Nuevo proveedor, the Importar Excel tab and pane, and the bar
#   7  show/hideTab are never called
#
# Run from project root:  Rscript tests/test_t112_prov_tabs.R
# =============================================================================
cat("=== test_t112_prov_tabs ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") } else { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n") }
}
source("tests/helpers/proveedores_testserver.R")
# The module runs in globalenv: these are found before shiny's.
llamadas <- character()
assign("showTab", function(inputId, target, ...) { llamadas <<- c(llamadas, paste("show", inputId, target)); invisible() }, envir = globalenv())
assign("hideTab", function(inputId, target, ...) { llamadas <<- c(llamadas, paste("hide", inputId, target)); invisible() }, envir = globalenv())
assign("puede", function(usuario, permiso, ...) isTRUE(usuario$escribe), envir = globalenv())
# Every shinyjs call goes through jsFuncHelper(fxn, params): keep the
# toggleClass ones as "<id> <class> <condition>".
clases <- character()
invisible(suppressMessages(trace("jsFuncHelper", where = asNamespace("shinyjs"), print = FALSE,
  tracer = quote(if (identical(fxn, "toggleClass"))
    clases <<- c(clases, paste(params$id, params$class, isTRUE(params$condition)))))))

usuario <- reactiveVal(list(escribe = FALSE))
shared <- list(proveedores_db = reactiveVal(prov_fila("p-1", "PROVEEDOR FICTICIO", "012180001234567891")),
               proveedores_inactivos_db = reactiveVal(prov_fila("p-0", "X", "0")[0, ]),
               company_map = reactive(c(NTS = "Ficticia")), effective_client_id = function() "prueba",
               home_client_id = function() "prueba", current_user = function() "prueba",
               usuario = function() usuario(), parte_alias_map_db = reactiveVal(NULL))
PEND <- "prov_raiz prov-escritura-pendiente"

suppressWarnings(suppressMessages(shiny::testServer(proveedoresServer, args = list(shared = shared), {
  session$flushReact()
  ok("1 antes de que la UI esté en la página: el servidor no dice nada", !length(clases))
  session$setInputs(ui_pintada = 0.1)
  ok("2 dibujada, sin can_manage_proveedores: la clase se queda (escondido)", identical(clases, paste(PEND, TRUE)))
  session$setInputs(ui_pintada = 0.2)
  ok("3 dibujada de nuevo: se vuelve a quedar (el DOM nuevo nace escondido)",
     identical(clases, rep(paste(PEND, TRUE), 2)))
  usuario(list(escribe = TRUE)); session$flushReact()
  ok("4 llega el permiso (ver como, un salto): la clase se va", identical(utils::tail(clases, 1), paste(PEND, FALSE)))
})))
suppressMessages(untrace("jsFuncHelper", where = asNamespace("shinyjs")))

src <- readLines("R/proveedores_module.R", warn = FALSE, encoding = "UTF-8")
i <- grep('shinyjs::toggleClass("prov_raiz", "prov-escritura-pendiente"', src, fixed = TRUE)
ini <- max(grep("^    observe\\(\\{", src[seq_len(i)]))
ok("5 el observer que muestra lo que escribe empieza esperando ui_pintada",
   length(i) == 1L && any(grepl("req(input$ui_pintada)", src[ini:i], fixed = TRUE)))

html <- as.character(proveedoresUI("prov_mod"))
css  <- gsub("[[:space:]]+", " ", html)
ok("6 la UI nace escondida: la clase en la raíz, y el CSS esconde ＋ Nuevo proveedor, Importar Excel y la barra",
   grepl('id="prov_mod-prov_raiz" class="prov-escritura-pendiente"', html, fixed = TRUE) &&
   grepl('id="prov_mod-cat_new"[^>]*prov-escribe|prov-escribe[^>]*id="prov_mod-cat_new"', html) &&
   all(vapply(c(".prov-escritura-pendiente .prov-escribe", '.prov-escritura-pendiente .nav-link[data-value="importar"]',
                '.prov-escritura-pendiente .tab-pane[data-value="importar"]', ".prov-escritura-pendiente .prov-catalogo .hdt-acciones"),
              function(r) grepl(r, css, fixed = TRUE), logical(1))))
ok("7 show/hideTab ya no se llaman", !length(llamadas))

cat(sprintf("
=== results: %d passed, %d failed ===
", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
