# =============================================================================
# tests/test_tema_navidad.R
# The Navidad theme (2026-12-18): a theme of the registry with a window.
#   1 the window: 20 Dec to 6 Jan, both included, across the new year, on
#     Mexico City's day (the server runs on UTC);
#   2 who sees it: in season, whoever would see Marca without having chosen
#     it (their client's theme); a user's own Marca stays Marca; Clásico
#     stays Clásico; a choice of Navidad is Marca out of season; offered to
#     clients only in season, staff always;
#   3 the ornament: www/hd_temporada.css carries no colour (masks + roles),
#     every rule is drawn only through --hd-adorno-contenido, which is none in
#     every theme without a season; nothing moves under reduced motion; the
#     sheet is in tema_head(); the name in both dictionaries.
# Fails on f3ee949c: there is no Navidad theme.
# Run from project root:  Rscript tests/test_tema_navidad.R
# =============================================================================
cat("=== test_tema_navidad ===\n\n")
suppressPackageStartupMessages({ library(shiny); library(htmltools) })
`%||%` <- function(a, b) if (is.null(a)) b else a
for (f in c("R/tema_registro.R", "R/tema_contraste.R", "R/zona.R")) suppressMessages(source(f, encoding = "UTF-8"))

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
d <- as.Date

# ── 1 the window ─────────────────────────────────────────────────────────────
ok("1a Navidad is a theme of the registry, offered, with the bridge",
   "navidad" %in% names(HD_TEMAS) && isTRUE(HD_TEMAS$navidad$ofrecer) && isTRUE(HD_TEMAS$navidad$puente))
ok("1b its roles are exactly Marca's (every theme gives every role a value)",
   setequal(names(HD_TEMAS$navidad$tokens), names(HD_TEMAS$marca$tokens)))
fuera  <- d(c("2026-12-19", "2027-01-07", "2027-07-01", "2026-11-30"))
dentro <- d(c("2026-12-20", "2026-12-24", "2026-12-31", "2027-01-01", "2027-01-06"))
ok("1c in season from 20 Dec to 6 Jan, both included, across the new year",
   all(vapply(dentro, function(h) tema_en_temporada("navidad", h), logical(1))) &&
     !any(vapply(fuera, function(h) tema_en_temporada("navidad", h), logical(1))))
ok("1f HD_TEMA_HOY fixes the day for tests and captures; unset, it is today's; an explicit `ahora` always wins",
   local({ v <- Sys.getenv("HD_TEMA_HOY"); on.exit(Sys.setenv(HD_TEMA_HOY = v))
     Sys.setenv(HD_TEMA_HOY = "2026-07-01"); a <- identical(tema_hoy(), d("2026-07-01")) &&
       identical(tema_hoy(as.POSIXct("2026-12-24 18:00", tz = "UTC")), d("2026-12-24")) &&
       !tema_en_temporada("navidad")
     Sys.unsetenv("HD_TEMA_HOY"); a && identical(tema_hoy(), as.Date(format(Sys.time(), "%Y-%m-%d", tz = "America/Mexico_City"))) }))
ok("1d a theme without a season always applies",
   tema_en_temporada("marca", d("2027-07-01")) && tema_en_temporada("clasico", d("2026-12-24")))
ok("1e the day is Mexico City's: 20 Dec 03:00 UTC is still the 19th (out), 06:30 UTC the 20th",
   identical(tema_hoy(as.POSIXct("2026-12-20 03:00", tz = "UTC")), d("2026-12-19")) &&
     identical(tema_hoy(as.POSIXct("2026-12-20 06:30", tz = "UTC")), d("2026-12-20")))

# ── 2 who sees it ────────────────────────────────────────────────────────────
nav <- d("2026-12-24"); ene <- d("2027-01-07")
cfg_marca <- list(tema = "marca"); cfg_clas <- list(tema = "clasico"); cfg_nada <- list()
ok("2a in season, a Marca client's users who chose nothing see Navidad; out of it, Marca",
   identical(tema_de_usuario(NULL, cfg_marca, hoy = nav), "navidad") &&
     identical(tema_de_usuario(NULL, cfg_marca, hoy = ene), "marca"))
ok("2b a user who chose Marca keeps Marca in season (their way out)",
   identical(tema_de_usuario("marca", cfg_marca, hoy = nav), "marca"))
ok("2c Clásico (chosen by the client, or the default) is never touched",
   identical(tema_de_usuario(NULL, cfg_clas, hoy = nav), "clasico") &&
     identical(tema_de_usuario(NULL, cfg_nada, hoy = nav), "clasico") &&
     identical(tema_de_usuario(NULL, NULL, hoy = nav), "clasico"))
ok("2d staff visiting a Marca client in season see what the client sees: Navidad",
   identical(tema_de_usuario("clasico", cfg_marca, viendo_cliente = TRUE, hoy = nav), "navidad"))
ok("2e a client or a user who chose Navidad: Navidad in season, Marca after it (nobody edits anything)",
   identical(tema_de_usuario(NULL, list(tema = "navidad"), hoy = nav), "navidad") &&
     identical(tema_de_usuario(NULL, list(tema = "navidad"), hoy = ene), "marca") &&
     identical(tema_de_usuario("navidad", cfg_clas, hoy = nav), "navidad") &&
     identical(tema_resolver(usuario = "navidad", hoy = ene), "marca"))
ok("2f a Clásico user may pick Navidad in season (offered), not after it",
   "navidad" %in% temas_ofrecidos(FALSE, nav) && !"navidad" %in% temas_ofrecidos(FALSE, ene) &&
     "navidad" %in% temas_ofrecidos(TRUE, ene))
ok("2g after the season a client that chose Navidad does not list it to its users",
   !"navidad" %in% local({ tema_hoy <- function(...) ene; environment(temas_para_usuarios) <- environment()
     environment(temas_ofrecidos) <- environment(); environment(tema_en_temporada) <- environment()
     temas_para_usuarios(list(tema = "navidad")) }))
ok("2h a seasonal theme without `sobre` would only be chosen, never laid over anyone",
   local({ HD_TEMAS$navidad$temporada$sobre <- NULL
     for (fn in c("tema_de_temporada", "tema_en_temporada")) { g <- get(fn); environment(g) <- environment(); assign(fn, g) }
     identical(tema_de_temporada("marca", nav), "marca") }))
ok("2i the weekly mails of a client that chose Navidad are Marca's after the season",
   local({ load_group_config <- function(client_id) list(tema = "navidad")
     tema_hoy <- function(...) ene
     for (fn in c("tema_elegido_cliente", "tema_resolver")) { g <- get(fn); environment(g) <- environment(); assign(fn, g) }
     identical(tema_elegido_cliente("cli-x"), "marca") }))

# ── 3 the ornament ───────────────────────────────────────────────────────────
css <- paste(readLines("www/hd_temporada.css", encoding = "UTF-8", warn = FALSE), collapse = "\n")
sin_coment <- gsub("/\\*.*?\\*/", "", css, perl = TRUE)
ok("3a hd_temporada.css carries no colour of its own (no hex, rgb, hsl or named fill)",
   !grepl("#[0-9A-Fa-f]{3,8}\\b|rgba?\\(|hsla?\\(", sin_coment) &&
     !grepl("(background|color)[a-z-]*:\\s*(white|black|gold|red|green)", sin_coment))
fuera_media <- sub("@media[^{]*\\{.*$", "", sin_coment)
reglas <- regmatches(fuera_media, gregexpr("[^{}]+\\{[^{}]*\\}", fuera_media))[[1]]
dibujo <- reglas[grepl("::after|::before", reglas)]
ok(sprintf("3b every ornament (%d) is drawn only through --hd-adorno-contenido, and paints a role", length(dibujo)),
   length(dibujo) >= 4L &&
     all(grepl("content:\\s*var\\(--hd-adorno-contenido, none\\)", dibujo)) &&
     all(grepl("var\\(--hd-(adorno|acento-texto)\\)", dibujo)))
ok("3c adorno-contenido is none in every theme without a season, \"\" in a seasonal one",
   all(vapply(names(HD_TEMAS), function(n) {
     v <- HD_TEMAS[[n]]$tokens[["adorno-contenido"]]
     if (is.null(HD_TEMAS[[n]]$temporada)) identical(v, "none") else identical(v, "\"\"")
   }, logical(1))))
ok("3d the generated sheet gives the ornament to Navidad only",
   local({ t <- readLines("www/hd_temas.css", warn = FALSE)
     sum(grepl("--hd-adorno-contenido: \"\";", t, fixed = TRUE)) == 1L &&
       sum(grepl("--hd-adorno-contenido: none;", t, fixed = TRUE)) == 2L }))
ok("3e what moves stops under prefers-reduced-motion",
   grepl("@media \\(prefers-reduced-motion: reduce\\)\\s*\\{[^}]*animation: none", sin_coment) &&
     length(gregexpr("animation:\\s*hd-", sin_coment)[[1]]) == 1L)
ok("3f tema_head() loads the sheet, versioned",
   grepl(paste0("hd_temporada.css?v=", HD_TEMAS_CSS_VERSION),
         paste(as.character(htmltools::renderTags(tema_head())$head), collapse = ""), fixed = TRUE))
ok("3g the gold on Navidad's bar is visible (adorno and emblema >= 3:1 on barra-fondo)",
   local({ tk <- tema_tokens("navidad")
     tema_contraste(tk[["adorno"]], tk[["barra-fondo"]]) >= 3 && tema_contraste(tk[["emblema"]], tk[["barra-fondo"]]) >= 3 }))
ok("3h the theme's name in both dictionaries",
   all(vapply(c("www/i18n/es.json", "www/i18n/en.json"), function(f)
     nzchar(jsonlite::fromJSON(f)[["comun.tema.navidad"]] %||% ""), logical(1))))

# ── 4 «Mi tema» says what the person sees (Integrador's condition) ──────────
# app.R's .menu_tema_usuario(), taken from the file and drawn with stand-ins:
# the «Como mi empresa (…)» option names Navidad in season, the client's
# theme out of it.
app_txt <- readLines("app.R", encoding = "UTF-8", warn = FALSE)
ini <- grep("^  \\.menu_tema_usuario <- function\\(in_jump\\) \\{$", app_txt)
fin <- ini - 1L + match("  }", app_txt[ini:length(app_txt)])
mi_tema <- function(hoy, cfg) {
  e <- new.env(parent = globalenv())
  e$group_config_rv <- function() cfg
  e$tema_usuario_rv <- function() NULL
  e$tr <- function(k, ...) { a <- list(...); if (length(a)) paste0(k, "(", a$tema, ")") else k }
  e$tags <- htmltools::tags
  eval(parse(text = app_txt[ini:fin]), envir = e)
  viejo <- tema_hoy; on.exit(assign("tema_hoy", viejo, envir = globalenv()))
  assign("tema_hoy", function(...) hoy, envir = globalenv())
  as.character(e$.menu_tema_usuario(FALSE))
}
ok("4a app.R: «Como mi empresa» goes through tema_de_temporada()",
   length(ini) == 1L && !is.na(fin) &&
     any(grepl("empresa  <- tema_de_temporada(tema_resolver(cliente = cfg[[\"tema\"]]))", app_txt[ini:fin], fixed = TRUE)))
ok("4b in season, a Marca client's «Mi tema» says «Como mi empresa (Navidad)»",
   grepl("comun.tema.como_empresa(comun.tema.navidad)", mi_tema(nav, cfg_marca), fixed = TRUE))
ok("4c out of season it says the client's theme (Marca), and Navidad is not offered",
   local({ h <- mi_tema(ene, cfg_marca)
     grepl("comun.tema.como_empresa(comun.tema.marca)", h, fixed = TRUE) && !grepl("comun.tema.navidad", h, fixed = TRUE) }))
ok("4d a Clásico client's option says Clásico in season too",
   grepl("comun.tema.como_empresa(comun.tema.clasico)", mi_tema(nav, cfg_clas), fixed = TRUE))

cat(sprintf("\n%d passed, %d failed\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
