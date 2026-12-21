# =============================================================================
# tests/test_t67_tema_app.R
# TEMA 6-7 (b): each user's own theme, through app.R's own code. The pieces
# are taken from app.R's parse tree (never copied): the read of the user's
# preference on tema_cargado, hd_tema, the «Mi tema» selector under the user's name and
# the observer that saves it. Run in testServer on the in-memory S3
# (tests/helpers/s3_memoria.R, aws.s3 never patched).
#   1 the saved preference paints the session; a failed read (or none) is the
#     client's theme and the start goes on (arranque NULL);
#   2 choosing saves in preferencias.rds of the home client, with its T72
#     entry, and repaints; «Como mi empresa» removes it;
#   3 checked on the server: a theme the client does not allow, unknown or
#     staff-only writes nothing;
#   4 a HopDesk staff member visiting a client sees the client's theme, gets no
#     selector and never writes;
#   5 the selector: «Como mi empresa (X)» and the allowed themes, the chosen one
#     selected; none with a single theme.
# Run from project root:  Rscript tests/test_t67_tema_app.R
# =============================================================================
# [CAMBIA NAVIDAD] Not a test of the season: a day outside every theme window,
# so a Marca client is Marca any day of the year (tests/test_tema_navidad.R
# covers the season). tema_hoy() in R/tema_registro.R reads it.
Sys.setenv(HD_TEMA_HOY = "2026-07-01")
cat("=== test_t67_tema_app ===\n\n")
source("tests/helpers/s3_memoria.R")
suppressPackageStartupMessages(library(shiny))
for (f in c("R/tema_registro.R", "R/i18n.R", "R/tier_registry.R", "R/permisos.R", "R/avisos.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
.i18n_dir <- file.path(getwd(), "www", "i18n")
LOGS <- list()
log_action <- function(...) { LOGS[[length(LOGS) + 1L]] <<- list(...); invisible(NULL) }

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

# ── app.R's pieces ───────────────────────────────────────────────────────────
piezas <- local({
  out <- list()
  es <- function(e, txt) identical(paste(deparse(e), collapse = ""), txt)
  visitar <- function(e) if (is.call(e)) {
    if (identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
        as.character(e[[2]]) %in% c("tema_usuario_rv", "hd_tema", ".menu_tema_usuario"))
      out[[as.character(e[[2]])]] <<- e
    if (identical(e[[1]], as.name("observeEvent")) && es(e[[2]], "tema_cargado()")) out$leer <<- e
    if (identical(e[[1]], as.name("observeEvent")) && es(e[[2]], "input$mi_tema")) out$guardar <<- e
    for (x in as.list(e)[-1]) if (!missing(x)) visitar(x)
  }
  for (e in parse("app.R", keep.source = FALSE, encoding = "UTF-8")) visitar(e)
  out
})
ok("0: app.R has the five pieces (read, hd_tema, menu, save)",
   all(c("tema_usuario_rv", "hd_tema", ".menu_tema_usuario", "leer", "guardar") %in% names(piezas)))

CID <- "acme"
prefs_de <- function(cid = CID, u = "ana") tryCatch(prefs_leer(cid, u)$tema, error = function(e) "ERROR")
servidor <- function(cfg, home = CID, salto = NULL, user = "ana") function(input, output, session) {
  current_user_info <- reactive(list(user = user))
  home_client_id    <- reactiveVal(home)
  jump_client_id    <- reactiveVal(salto)
  group_config_rv   <- reactiveVal(cfg)
  tema_cargado      <- reactiveVal(0L)
  for (p in c("tema_usuario_rv", "leer", "hd_tema", ".menu_tema_usuario", "guardar")) eval(piezas[[p]])
  session$userData$hd_tema <- hd_tema
  session$userData$cargar  <- function() tema_cargado(tema_cargado() + 1L)
  output$t    <- renderText(hd_tema())
  output$menu <- renderUI(.menu_tema_usuario(!is.null(salto)))
}
# A real session always flushes once before the first click; testServer does
# not until something is read or set. Every block flushes before it clicks or
# loads: without it, observeEvent(input$mi_tema) and observeEvent(tema_cargado())
# (both ignoreInit = TRUE) take the first event for their init, and the case
# passes or fails for the wrong reason.
correr <- function(...) suppressMessages(suppressWarnings(testServer(...)))
CFG <- list(group_name = "Grupo Acme", tema = "clasico")

# ── 1. Reading ───────────────────────────────────────────────────────────────
s3_memoria_reset(); suppressMessages(prefs_guardar(CID, "ana", list(tema = "marca")))
v <- list()
correr(servidor(CFG), {
  v$antes <<- output$t; session$flushReact(); session$userData$cargar(); session$flushReact(); v$despues <<- output$t
})
ok("1a the saved preference (Marca) paints the session once the client is known",
   identical(v$antes, "clasico") && identical(v$despues, "marca"))
.mem_falla <- paste0(CID, "/", .PREFERENCIAS_KEY)
correr(servidor(CFG), { session$flushReact(); session$userData$cargar(); session$flushReact(); v$fallo <<- output$t })
.mem_falla <- character()
ok("1b a failed read of the preferences: the client's theme, and the session goes on",
   identical(v$fallo, "clasico"))
s3_memoria_reset()
correr(servidor(NULL), { session$flushReact(); session$userData$cargar(); session$flushReact(); v$nulo <<- output$t })
ok("1c no preferences and no config (arranque NULL): the default", identical(v$nulo, HD_TEMA_OMISION))

# ── 2. Saving ────────────────────────────────────────────────────────────────
s3_memoria_reset(); LOGS <- list()
correr(servidor(CFG), {
  session$flushReact(); session$setInputs(mi_tema = "marca"); v$elegido <<- output$t
})
ev <- Filter(function(l) identical(l$action, "guardar_preferencias"), LOGS)
ok("2a choosing Marca saves it in acme/preferencias.rds and repaints", identical(prefs_de(), "marca") &&
     identical(v$elegido, "marca"))
ok("2b with its T72 entry: client_id, the home, and the change", length(ev) == 1L &&
     identical(ev[[1]]$client_id, CID) && identical(ev[[1]]$viewer_home_client_id, CID) &&
     identical(ev[[1]]$metadata$cambios$tema$despues, "marca"))
correr(servidor(CFG), { session$flushReact(); session$setInputs(mi_tema = ""); v$empresa <<- output$t })
ok("2c «Como mi empresa» removes the preference: the client's theme", is.null(prefs_de()) &&
     identical(v$empresa, "clasico"))

# ── 3. Checked on the server ─────────────────────────────────────────────────
s3_memoria_reset(); n0 <- .mem_escrituras
correr(servidor(c(CFG, list(opciones_tema = "clasico"))), { session$flushReact(); session$setInputs(mi_tema = "marca") })
correr(servidor(CFG), { session$flushReact(); session$setInputs(mi_tema = "neon") })
viejo <- HD_TEMAS$marca$ofrecer; HD_TEMAS$marca$ofrecer <- FALSE
correr(servidor(CFG), { session$flushReact(); session$setInputs(mi_tema = "marca") })
HD_TEMAS$marca$ofrecer <- viejo
ok("3 a theme the client does not allow, an unknown one or a staff-only one: nothing written",
   .mem_escrituras == n0)

# ── 4. A staff visit ─────────────────────────────────────────────────────────
s3_memoria_reset(); suppressMessages(prefs_guardar("hd-admin", "luis", list(tema = "marca"))); n0 <- .mem_escrituras
correr(servidor(CFG, home = "hd-admin", salto = CID, user = "luis"), {
  session$flushReact(); session$userData$cargar(); session$flushReact(); v$visita <<- output$t
  v$menu_visita <<- paste(as.character(output$menu$html), collapse = "")
  session$setInputs(mi_tema = "clasico")
})
ok("4a a staff member visiting acme sees acme's theme, not their own Marca", identical(v$visita, "clasico"))
ok("4b no «Mi tema» selector while visiting, and nothing written",
   !grepl("<select", v$menu_visita, fixed = TRUE) && .mem_escrituras == n0)

# ── 5. The menu ──────────────────────────────────────────────────────────────
correr(servidor(modifyList(CFG, list(tema = "marca"))), { v$menu <<- paste(as.character(output$menu$html), collapse = "") })
ok("5a the selector: «Como mi empresa (Marca)», Clásico and Marca; «Como mi empresa» selected",
   grepl(tr("comun.tema.como_empresa", tema = tr("comun.tema.marca")), v$menu, fixed = TRUE) &&
     grepl(tr("comun.tema.clasico"), v$menu, fixed = TRUE) && grepl("mi_tema", v$menu, fixed = TRUE) &&
     grepl('<option value="" selected>', v$menu, fixed = TRUE) && !grepl('id=', v$menu, fixed = TRUE))
s3_memoria_reset(); suppressMessages(prefs_guardar(CID, "ana", list(tema = "marca")))
correr(servidor(CFG), { session$flushReact(); session$userData$cargar(); session$flushReact()
  v$menu_marca <<- paste(as.character(output$menu$html), collapse = "") })
ok("5c the saved Marca is the selected option", grepl('<option value="marca" selected>', v$menu_marca, fixed = TRUE))
correr(servidor(c(CFG, list(opciones_tema = "clasico"))), { v$uno <<- paste(as.character(output$menu$html), collapse = "") })
ok("5b a single theme to pick: no selector", !grepl("<select", v$uno, fixed = TRUE))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail) 1L else 0L)
