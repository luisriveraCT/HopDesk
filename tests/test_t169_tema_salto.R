# =============================================================================
# tests/test_t169_tema_salto.R
# T169: one hdTema message per jump, and it carries the theme of the client
# being entered -- into a client and back home. Never the previous client's
# theme under the new client's id.
# app.R's own pieces, taken from its parse tree (never copied):
# tema_usuario_rv and its read on tema_cargado, hd_tema, tema_cargado,
# effective_client_id, the hdTema observer, and the trigger options of the
# context switch (observeEvent(jump_client_id()): ignoreInit, ignoreNULL,
# priority -3). The switch's body is a stand-in that does what app.R's does
# for the theme: reload group_config_rv for the new client, then bump
# tema_cargado (tests/test_tema_cliente.R 4f checks that order in app.R).
# Before T169 (since 9e8d987b, TEMA 6-7) hd_tema depended on jump_client_id():
# the hdTema observer (priority 0) ran before the switch (priority -3) and
# sent the previous client's theme under the new id, then the right one.
#   1 sign-in, a jump into a Marca client and back home: one message each,
#     the right theme;
#   2 two clients with the same config, and a staff member whose own theme is
#     Marca: home is Marca (theirs), the visit is the client's (Clásico) --
#     the jump alone must recompute, the config does not change;
#   3 the user's own theme chosen at home still repaints at once.
# Run from project root:  Rscript tests/test_t169_tema_salto.R
# =============================================================================
# [CAMBIA NAVIDAD] Not a test of the season: a day outside every theme window,
# so a Marca client is Marca any day of the year (tests/test_tema_navidad.R
# covers the season). tema_hoy() in R/tema_registro.R reads it.
Sys.setenv(HD_TEMA_HOY = "2026-07-01")
cat("=== test_t169_tema_salto ===\n\n")
source("tests/helpers/s3_memoria.R")
suppressPackageStartupMessages(library(shiny))
for (f in c("R/tema_registro.R", "R/i18n.R", "R/tier_registry.R", "R/permisos.R", "R/avisos.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
.i18n_dir <- file.path(getwd(), "www", "i18n")
log_action <- function(...) invisible(NULL)

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

# ── app.R's pieces ───────────────────────────────────────────────────────────
piezas <- local({
  out <- list()
  txt <- function(e) paste(deparse(e), collapse = " ")
  visitar <- function(e) if (is.call(e)) {
    if (identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
        as.character(e[[2]]) %in% c("tema_usuario_rv", "hd_tema", "tema_cargado", "effective_client_id"))
      out[[as.character(e[[2]])]] <<- e
    if (identical(e[[1]], as.name("observeEvent")) && identical(txt(e[[2]]), "tema_cargado()")) out$leer <<- e
    if (identical(e[[1]], as.name("observe")) && grepl("sendCustomMessage(\"hdTema\"", txt(e), fixed = TRUE)) out$enviar <<- e
    if (identical(e[[1]], as.name("observeEvent")) && identical(txt(e[[2]]), "jump_client_id()") &&
        grepl("Switching to client context", txt(e), fixed = TRUE)) {
      a <- as.list(e)[-1]
      out$salto_opciones <<- a[names(a) %in% c("ignoreInit", "ignoreNULL", "priority")]
    }
    for (x in as.list(e)[-1]) if (!missing(x)) visitar(x)
  }
  for (e in parse("app.R", keep.source = FALSE, encoding = "UTF-8")) visitar(e)
  out
})
ok("0 app.R has the pieces (hd_tema, tema_cargado, the read, the hdTema observer, the switch's options)",
   all(c("tema_usuario_rv", "leer", "hd_tema", "tema_cargado", "effective_client_id", "enviar", "salto_opciones") %in% names(piezas)) &&
     length(piezas$salto_opciones) == 3L)

CONFIGS <- list(
  "hd-admin" = list(group_name = "HopDesk", tema = "clasico"),
  acme       = list(group_name = "Grupo Acme", tema = "marca"),
  gemelo     = list(group_name = "HopDesk", tema = "clasico"))   # the same config as home

servidor <- function(home = "hd-admin", user = "luis") function(input, output, session) {
  current_user_info <- reactive(list(user = user))
  home_client_id    <- reactiveVal(home)
  jump_client_id    <- reactiveVal(NULL)
  group_config_rv   <- reactiveVal(.schema_group_config())
  for (p in c("tema_usuario_rv", "leer", "hd_tema", "tema_cargado", "effective_client_id")) eval(piezas[[p]])
  # The hdTema observer, with a session whose sendCustomMessage writes down
  # what goes out (a child environment: everything else is the server's).
  reg <- new.env(); reg$m <- list()
  env_msg <- new.env(parent = environment())
  env_msg$session <- list(sendCustomMessage = function(type, message)
    if (identical(type, "hdTema")) reg$m[[length(reg$m) + 1L]] <- message)
  eval(piezas$enviar, envir = env_msg)
  # The context switch: app.R's trigger and options, a stand-in body.
  eval(as.call(c(list(as.name("observeEvent"), quote(jump_client_id()), quote({
    cid <- jump_client_id() %||% home_client_id()
    group_config_rv(CONFIGS[[cid]])
    tema_cargado(isolate(tema_cargado()) + 1L)
  })), piezas$salto_opciones)))
  # Phase 1b at sign-in: home's group_config, then the bump.
  session$userData$entrar   <- function() { group_config_rv(CONFIGS[[home]]); tema_cargado(tema_cargado() + 1L) }
  session$userData$saltar   <- function(cid) jump_client_id(cid)
  session$userData$mensajes <- function() reg$m
  session$userData$tu       <- tema_usuario_rv
}
correr <- function(...) suppressMessages(suppressWarnings(testServer(...)))
par_de <- function(m) sprintf("%s@%s", m$tema, m$cliente)
nuevos <- function(antes, ahora) if (length(ahora) > length(antes)) vapply(ahora[(length(antes) + 1L):length(ahora)], par_de, "") else character()

# ── 1. Into a Marca client and back home ─────────────────────────────────────
s3_memoria_reset()
v <- list()
correr(servidor(), {
  session$flushReact()                                    # a real session's first flush
  session$userData$entrar(); session$flushReact(); m1 <- session$userData$mensajes()
  session$userData$saltar("acme"); session$flushReact(); m2 <- session$userData$mensajes()
  session$userData$saltar(NULL);   session$flushReact(); m3 <- session$userData$mensajes()
  v$entrada <<- nuevos(list(), m1); v$ida <<- nuevos(m1, m2); v$vuelta <<- nuevos(m2, m3)
})
cat("      | sign-in:", v$entrada, "· into acme:", v$ida, "· back home:", v$vuelta, "\n")
ok("1a sign-in: one message, home's theme (clasico@hd-admin)", identical(v$entrada, "clasico@hd-admin"))
ok("1b into a Marca client: ONE message, and it is Marca for that client (marca@acme)", identical(v$ida, "marca@acme"))
ok("1c back home: ONE message, and it is home's Clásico (clasico@hd-admin)", identical(v$vuelta, "clasico@hd-admin"))
ok("1d never the previous client's theme under the new client's id",
   !any(c("clasico@acme", "marca@hd-admin") %in% c(v$entrada, v$ida, v$vuelta)))

# ── 2. The same config on both sides; the staff member's own theme is Marca ──
s3_memoria_reset(); suppressMessages(prefs_guardar("hd-admin", "luis", list(tema = "marca")))
v <- list()
correr(servidor(), {
  session$flushReact()
  session$userData$entrar(); session$flushReact(); m1 <- session$userData$mensajes()
  session$userData$saltar("gemelo"); session$flushReact(); m2 <- session$userData$mensajes()
  session$userData$saltar(NULL);     session$flushReact(); m3 <- session$userData$mensajes()
  v$casa <<- nuevos(list(), m1); v$ida <<- nuevos(m1, m2); v$vuelta <<- nuevos(m2, m3)
})
cat("      | home:", v$casa, "· into gemelo:", v$ida, "· back home:", v$vuelta, "\n")
ok("2a at home the staff member's own Marca is painted (the last message: marca@hd-admin)",
   identical(tail(v$casa, 1L), "marca@hd-admin"))
ok("2b a visit to a client with the same config: ONE message, the client's Clásico (clasico@gemelo)",
   identical(v$ida, "clasico@gemelo"))
ok("2c back home: ONE message, their own Marca again (marca@hd-admin)", identical(v$vuelta, "marca@hd-admin"))

# ── 3. The user's own theme chosen at home repaints at once ──────────────────
s3_memoria_reset()
v <- list()
correr(servidor(), {
  session$flushReact()
  session$userData$entrar(); session$flushReact(); m1 <- session$userData$mensajes()
  session$userData$tu("marca"); session$flushReact(); m2 <- session$userData$mensajes()
  v$elige <<- nuevos(m1, m2)
})
ok("3 choosing Marca from the menu at home sends it right away (marca@hd-admin)", identical(v$elige, "marca@hd-admin"))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
