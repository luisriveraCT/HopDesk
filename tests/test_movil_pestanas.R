# =============================================================================
# tests/test_movil_pestanas.R  (MÓVIL F2, «Menú en este teléfono») -- no Chrome
# R/movil_pestanas.R, www/hd_barra_movil.js, www/hd_movil.css
# (hopdesk_coord/tablas/tareas/MOVIL_F2_pestanas_paso0.md):
#   1. the default comes from the registry (HD_PESTANA_TELEFONO, R/tier_registry.R), a saved
#      value is cleaned, and a phone never hides every entry it may see;
#   2. the server reads and saves per user in preferencias (an in-memory store
#      local to this test; aws.s3 is never patched), a failed save says so and
#      puts the browser back, a staff member visiting a client never writes;
#   3. the browser only puts a class (menu_js_pintar() stays the one writer of
#      display), the class hides only at <= 768 px, the texts are in both
#      dictionaries.
# The Chrome check is tests/test_movil_pestanas_chromote.R.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_movil_pestanas.R
# =============================================================================
cat("=== test_movil_pestanas ===\n\n")
suppressPackageStartupMessages(library(shiny))
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
leer <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
`%||%` <- function(a, b) if (is.null(a)) b else a

source("R/i18n.R")
source("R/tier_registry.R")
source("R/permisos.R")
source("R/avisos.R")
source("R/movil_pestanas.R")

# The registry, as app.R writes it (read from app.R, never copied here).
app <- leer("app.R")
reg <- function(nombre) {
  m <- regmatches(app, regexpr(paste0("\n", nombre, " <- c\\([^)]*\\)"), app))
  eval(parse(text = sub("^\n[^<]*<- ", "", m)))
}
HD_PESTANAS_FINANCIERAS <- reg("HD_PESTANAS_FINANCIERAS")
TELEFONO <- names(Filter(isTRUE, HD_PESTANA_TELEFONO))

# ── 1. The rules ───────────────────────────────────────────────────────────
OPC <- movil_pestanas_opciones()
ok("the phone's default is a per-tab map of the registry (R/tier_registry.R), not a list in app.R",
   is.list(HD_PESTANA_TELEFONO) && identical(TELEFONO, c("PAN", "CAL", "REQ", "RPT")) &&
     !grepl("TELEFONO <-", app, fixed = TRUE) && grepl("source(\"R/movil_pestanas.R\")", app, fixed = TRUE))
ok("every name in HD_PESTANA_TELEFONO is a real tab code (a code that does not exist fails here)",
   length(HD_PESTANA_TELEFONO) > 0L && !is.null(names(HD_PESTANA_TELEFONO)) &&
     all(names(HD_PESTANA_TELEFONO) %in% c(HD_PESTANAS_FINANCIERAS, HD_MENU_GRUPO)) &&
     all(vapply(HD_PESTANA_TELEFONO, function(v) is.logical(v) && length(v) == 1L && !is.na(v), logical(1))))
ok("the module reads that map", identical(movil_pestanas_telefono(), TELEFONO))
ok("the options are the client tabs and Grupo, in the registry's order",
   identical(OPC, c(HD_PESTANAS_FINANCIERAS, "GRUPO")))
ok("the default hides everything but the phone list",
   identical(movil_pestanas_defecto(), setdiff(OPC, TELEFONO)))
ok("a tab new to the registry starts hidden on a phone",
   "NUEVA" %in% movil_pestanas_defecto(c(OPC, "NUEVA")))
ok("validas: NULL is the default, list() is «hide nothing»",
   is.null(movil_pestanas_validas(NULL)) && identical(movil_pestanas_validas(list()), character(0)))
ok("validas: unknown codes go, the order is the registry's, once each",
   identical(movil_pestanas_validas(c("RPT", "XX", "VEN", "VEN")), c("VEN", "RPT")))
ok("validas: a JSON-read list of strings works; anything else is the default",
   identical(movil_pestanas_validas(list("PH", "BNC")), c("PH", "BNC")) &&
     is.null(movil_pestanas_validas(list(1, 2))) && is.null(movil_pestanas_validas(42)) &&
     is.null(movil_pestanas_validas(NA_character_)))
vis_cliente <- c("PAN", "CAL", "VEN", "PH", "BNC", "IC", "PSV", "REQ", "FC", "RPT")
ok("efectivas: nothing saved is the default",
   identical(movil_pestanas_efectivas(NULL, vis_cliente), movil_pestanas_defecto()))
ok("efectivas: every visible entry hidden -> the first one (Panorama) comes back",
   !"PAN" %in% movil_pestanas_efectivas(OPC, vis_cliente) &&
     all(setdiff(vis_cliente, "PAN") %in% movil_pestanas_efectivas(OPC, vis_cliente)))
ok("efectivas: a tier without Panorama keeps its own first entry",
   identical(setdiff(c("REQ", "RPT"), movil_pestanas_efectivas(OPC, c("REQ", "RPT"))), "REQ"))
ok("efectivas: staff at home (only Grupo) never loses Grupo to the default",
   !"GRUPO" %in% movil_pestanas_efectivas(NULL, "GRUPO"))
ok("the browser's text: \"\" is none, unknown codes are refused",
   identical(.movil_pestanas_de_texto(""), character(0)) &&
     identical(.movil_pestanas_de_texto("RPT,VEN"), c("VEN", "RPT")) &&
     is.null(.movil_pestanas_de_texto("VEN,<script>")) && is.null(.movil_pestanas_de_texto(NULL)))

# ── 2. The server, with an in-memory store ─────────────────────────────────
.mem <- new.env()
.s3_preload_cache <- new.env(); .s3_missing_cache <- new.env()
.s3_key <- function(key, client_id = NULL) paste0(client_id, "/", key)
.s3_read_with <- function(key, client_id = NULL) .mem[[paste0(client_id, "/", key)]]
.fallar_escrituras <- 0L
.s3_leer_para_escribir <- function(key, client_id) .mem[[paste0(client_id, "/", key)]]
.s3_write <- function(obj, key, client_id = NULL) {
  if (.fallar_escrituras > 0L) { .fallar_escrituras <<- .fallar_escrituras - 1L; stop("simulada") }
  assign(paste0(client_id, "/", key), obj, envir = .mem)
}
log_action <- function(...) invisible(TRUE)
CID <- "cliente_prueba"

# A session made of plain functions: what the module sends is kept here.
arrancar <- function(usuario = "ana", vis = setNames(OPC %in% vis_cliente, OPC), jump = NULL) {
  env <- new.env(); env$msgs <- list(); env$notifs <- 0L
  ses <- list(
    sendCustomMessage = function(type, message) env$msgs[[length(env$msgs) + 1L]] <- list(type = type, msg = message),
    sendNotification  = function(...) env$notifs <- env$notifs + 1L)
  env$input <- reactiveValues(hd_tel_ocultas = NULL, hd_tel_defecto = NULL)
  env$menu_vis <- reactiveVal(vis); env$jump <- reactiveVal(jump); env$cargado <- reactiveVal(0L)
  movil_pestanas_servidor(env$input, ses, env$menu_vis,
                          usuario = function() list(user = usuario), home = function() CID,
                          jump = env$jump, cargado = env$cargado)
  shiny:::flushReact()                     # the session starts (ignoreInit, as in app.R)
  env$cargado(1L); shiny:::flushReact()    # the client's configuration is read
  env$ultimo <- function() env$msgs[[length(env$msgs)]]$msg
  env
}
guardado <- function(u = "ana") tryCatch(prefs_leer(CID, u)$tel_ocultas, error = function(e) "ERROR")

a <- arrancar()
m <- a$ultimo()
ok("the browser gets the default with nothing saved",
   identical(a$msgs[[1]]$type, "hd_tel_pestanas") && identical(as.character(m$ocultas), movil_pestanas_defecto()) &&
     isTRUE(m$guarda))
ok("it offers only what menu_visible() shows (Grupo is not the client's)",
   identical(as.character(m$opciones), vis_cliente) && identical(as.character(m$todas), OPC))

a$input$hd_tel_ocultas <- "VEN,PH,IC"; shiny:::flushReact()
ok("a change is saved per user in preferencias",
   identical(as.character(guardado()), c("VEN", "PH", "IC")) && is.null(guardado("beto")))
ok("and the browser gets it back", identical(as.character(a$ultimo()$ocultas), c("VEN", "PH", "IC")))

a$input$hd_tel_ocultas <- ""; shiny:::flushReact()
ok("«hide nothing» is saved as an empty list, not as the default",
   identical(length(guardado()), 0L) && !is.null(guardado()) && identical(length(a$ultimo()$ocultas), 0L))

b <- arrancar()
ok("a new session reads what was saved", identical(length(b$ultimo()$ocultas), 0L))

a$input$hd_tel_ocultas <- paste(OPC, collapse = ","); shiny:::flushReact()
ok("everything hidden is saved with Panorama back", !"PAN" %in% guardado() && "CAL" %in% guardado())

a$input$hd_tel_ocultas <- "VEN,<b>"; shiny:::flushReact()
ok("an unknown code changes nothing: the saved value is still the last good one",
   !"PAN" %in% guardado() && "CAL" %in% guardado())

a$input$hd_tel_defecto <- 1; shiny:::flushReact()
ok("«Volver a lo de siempre» clears the choice (the registry decides again)",
   is.null(guardado()) && identical(as.character(a$ultimo()$ocultas), movil_pestanas_defecto()))

n0 <- length(a$msgs); .fallar_escrituras <- 5L
a$input$hd_tel_ocultas <- "VEN"; shiny:::flushReact()
.fallar_escrituras <- 0L
ok("a failed save says so and nothing changes",
   a$notifs >= 1L && is.null(guardado()))
ok("... and the browser is told what is saved again",
   length(a$msgs) > n0 && identical(as.character(a$ultimo()$ocultas), movil_pestanas_defecto()))

v <- arrancar(usuario = "ana", jump = "otro_cliente")
antes <- as.list(.mem)
v$input$hd_tel_ocultas <- "VEN"; shiny:::flushReact()
ok("staff visiting a client: the default, no saving, the switches off",
   isFALSE(v$ultimo()$guarda) && identical(as.character(v$ultimo()$ocultas), movil_pestanas_defecto()) &&
     identical(as.list(.mem), antes))

a$menu_vis(setNames(OPC %in% c("REQ", "RPT"), OPC)); shiny:::flushReact()
ok("a «ver como» to a smaller tier: the list follows the menu",
   identical(as.character(a$ultimo()$opciones), c("REQ", "RPT")))

# ── 3. The browser and the sheet ───────────────────────────────────────────
js  <- leer("www/hd_barra_movil.js")
css <- gsub("(?s)/\\*.*?\\*/", "", leer("www/hd_movil.css"), perl = TRUE)
ok("the JS never writes an entry's display (menu_js_pintar() is the one writer, T87-M8)",
   !grepl("style\\.(setProperty\\(['\"]display|display\\s*=(?!=))", js, perl = TRUE))
ok("the JS only toggles .hd-tel-oculta on the entry's li",
   grepl("li.classList.toggle('hd-tel-oculta'", js, fixed = TRUE))
ok("its switches are never Shiny inputs of their own",
   grepl("data-shiny-no-bind-input", js, fixed = TRUE))
ok("it sends the hidden codes and «lo de siempre» as events",
   grepl("setInputValue('hd_tel_ocultas'", js, fixed = TRUE) && grepl("setInputValue('hd_tel_defecto'", js, fixed = TRUE))
pos <- regexpr("@media (max-width: 768px)", css, fixed = TRUE)
ok("the class hides only under max-width: 768px (a laptop is unchanged)",
   pos > 0 && regexpr("li.hd-tel-oculta", css, fixed = TRUE) > pos &&
     !grepl("hd-tel", substr(css, 1L, pos - 1L)))
ok("no colour written for the switches (theme roles only)",
   !grepl("#[0-9a-fA-F]{3,8}\\b|rgba?\\(|hsla?\\(", css))
claves <- c("comun.movil.menu_tel", "comun.movil.menu_tel_ayuda", "comun.movil.menu_tel_defecto",
            "comun.movil.menu_tel_visita", "comun.movil.menu_tel_no_guardado")
es <- jsonlite::fromJSON("www/i18n/es.json"); en <- jsonlite::fromJSON("www/i18n/en.json")
ok("every text in both dictionaries, and they differ",
   all(vapply(claves, function(k) nzchar(es[[k]] %||% "") && nzchar(en[[k]] %||% "") && es[[k]] != en[[k]], logical(1))))
ok("the browser's texts are written as literal keys (the page dictionary finds them)",
   all(vapply(claves[1:4], function(k) grepl(sprintf("t('%s')", k), js, fixed = TRUE), logical(1))))
ok("the R notice comes from the dictionary",
   grepl('tr("comun.movil.menu_tel_no_guardado")', leer("R/movil_pestanas.R"), fixed = TRUE))
ok("app.R calls the module once (next to «Mi tema»), outside the menu block",
   lengths(regmatches(app, gregexpr("movil_pestanas_servidor(", app, fixed = TRUE))) == 1L)

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
