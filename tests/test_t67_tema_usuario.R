# =============================================================================
# tests/test_t67_tema_usuario.R
# TEMA 6-7 (a, b): which themes a client's users may pick, and which theme a
# session paints (R/tema_registro.R):
#   temas_para_usuarios(cfg): empty = every offered theme; the dev's ticks
#     narrow it; the client's own theme is always in; unknown ticks ignored.
#   tema_de_usuario(elegido, cfg, viendo_cliente): the user's own if allowed,
#     else the client's, else the default; a visiting staff member sees the
#     client's.
# Run from project root:  Rscript tests/test_t67_tema_usuario.R
# =============================================================================
# [CAMBIA NAVIDAD] Not a test of the season: a day outside every theme window,
# so a Marca client is Marca any day of the year (tests/test_tema_navidad.R
# covers the season). tema_hoy() in R/tema_registro.R reads it.
Sys.setenv(HD_TEMA_HOY = "2026-07-01")
cat("=== test_t67_tema_usuario ===\n\n")
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
suppressMessages(source("R/tema_registro.R", encoding = "UTF-8"))
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
OFREC <- temas_ofrecidos(FALSE)
ok("0: Clásico and Marca are offered (TEMA 6-6)", all(c("clasico", "marca") %in% OFREC))

# ── temas_para_usuarios ──────────────────────────────────────────────────────
ok("A1: no config: every offered theme", identical(temas_para_usuarios(NULL), OFREC))
ok("A2: nothing ticked (empty): every offered theme",
   identical(temas_para_usuarios(list(opciones_tema = character())), OFREC))
ok("A3: the dev ticked only Clásico: Clásico",
   identical(temas_para_usuarios(list(opciones_tema = "clasico")), "clasico"))
ok("A4: the client's own theme is always in, even unticked",
   identical(temas_para_usuarios(list(opciones_tema = "clasico", tema = "marca")), c("clasico", "marca")))
ok("A5: ticks it does not know are ignored (all unknown = every offered one)",
   identical(temas_para_usuarios(list(opciones_tema = c("neon", " MARCA "))), "marca") &&
     identical(temas_para_usuarios(list(opciones_tema = "neon")), OFREC))
viejo <- HD_TEMAS$marca$ofrecer; HD_TEMAS$marca$ofrecer <- FALSE
ok("A6: a theme no longer offered leaves the list, unless it is the client's own",
   identical(temas_para_usuarios(list(opciones_tema = c("clasico", "marca"))), "clasico") &&
     identical(temas_para_usuarios(list(tema = "marca")), c("clasico", "marca")))
HD_TEMAS$marca$ofrecer <- viejo

# ── tema_de_usuario ──────────────────────────────────────────────────────────
ok("B1: nothing chosen anywhere: the default", identical(tema_de_usuario(), HD_TEMA_OMISION))
ok("B2: the client's when the user chose nothing",
   identical(tema_de_usuario(NULL, list(tema = "marca")), "marca"))
ok("B3: the user's own when allowed",
   identical(tema_de_usuario("marca", list(tema = "clasico")), "marca"))
ok("B4: the user's own not allowed (dev unticked it): the client's",
   identical(tema_de_usuario("marca", list(tema = "clasico", opciones_tema = "clasico")), "clasico"))
ok("B5: a staff member visiting the client sees the client's, not their own",
   identical(tema_de_usuario("marca", list(tema = "clasico"), viendo_cliente = TRUE), "clasico"))
ok("B6: an unknown choice (a theme removed later): the client's, never an error",
   identical(tema_de_usuario("neon", list(tema = "marca")), "marca") &&
     identical(tema_de_usuario(NA_character_, NULL), HD_TEMA_OMISION))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail) 1L else 0L)
