# =============================================================================
# tests/test_menu_tema.R
# The ☰ menu follows the chosen theme (Luis, 2026-12-18: «se queda siempre en
# el tema nuevo»). Its panel (R/ui_components.R, nav.navbar .navbar-collapse)
# sits outside .hd-marca, where the brand palette (--hd-marino, --hd-crema...)
# is Marca's fixed value in every theme; so the panel must paint with roles.
#   1 the panel's rules use no palette name, no hex, no rgb();
#   2 every --hd-* they use is a role every theme defines;
#   3 Marca looks exactly as before (each role = the palette value it replaced);
#   4 Clásico gets its own colours, and the pairs read (>= 4.5).
# Fails on b82340bd: the panel used --hd-blanco, --hd-linea, --hd-tinta,
# --hd-crema, --hd-marino, --hd-oro-velo and --hd-oro.
# Run from project root:  Rscript tests/test_menu_tema.R
# =============================================================================
cat("=== test_menu_tema ===\n\n")
for (f in c("R/tema_registro.R", "R/tema_contraste.R")) suppressMessages(source(f, encoding = "UTF-8"))
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

# The panel's CSS: every rule whose selector names .navbar-collapse.
src <- paste(readLines("R/ui_components.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
reglas <- regmatches(src, gregexpr("nav\\.navbar[^{}]*\\.navbar-collapse[^{}]*\\{[^{}]*\\}", src))[[1]]
ok("0 el panel del menú está en ui_components.R (>= 8 reglas)", length(reglas) >= 8L)
cuerpo <- paste(sub("^[^{]*\\{", "", reglas), collapse = "\n")

paleta <- names(.HD_PALETA)
usadas <- unique(sub("var\\(--hd-([a-z0-9-]+)\\)", "\\1", regmatches(cuerpo, gregexpr("var\\(--hd-[a-z0-9-]+\\)", cuerpo))[[1]]))
ok(sprintf("1a sin nombres de la paleta (%s)", paste(intersect(usadas, paleta), collapse = ", ")),
   !length(intersect(usadas, paleta)))
ok("1b sin hex ni rgb() escritos a mano", !grepl("#[0-9A-Fa-f]{3,8}\\b|rgba?\\(", cuerpo))
otros <- setdiff(usadas, c("barra-alto"))   # a size of the bar, not a colour
for (t in names(HD_TEMAS)) {
  tk <- tema_tokens(t)
  ok(sprintf("2 %s define todos los roles que usa el menú (%s)", t, paste(setdiff(otros, names(tk)), collapse = ", ")),
     all(otros %in% names(tk)))
}

# 3 Marca: each role is the palette value it replaced (the menu looked right there).
antes <- c(superficie = "blanco", `primario-suave` = "linea", texto = "tinta", `superficie-2` = "crema",
           primario = "marino", `barra-fondo` = "marino", `menu-acento` = "oro")
mk <- tema_tokens("marca")
ok("3a en Marca cada rol vale lo mismo que el nombre de paleta que sustituye",
   all(vapply(names(antes), function(r) identical(toupper(mk[[r]]), toupper(.HD_PALETA[[antes[[r]]]])), logical(1))))
ok("3b el velo del activo: el 14 % del acento, como el oro-velo de antes",
   grepl("color-mix(in srgb, var(--hd-menu-acento) 14%, transparent)", cuerpo, fixed = TRUE) &&
   identical(.HD_PALETA[["oro-velo"]], "rgba(201, 174, 110, 0.14)") && identical(toupper(mk[["menu-acento"]]), "#C9AE6E"))
ok("3c los roles que usa el menú son justo esos (nada se quedó fuera)",
   setequal(setdiff(otros, c("sombra-flotante", "radio-sm")), names(antes)))

# 4 every theme: its own colours, readable.
for (t in names(HD_TEMAS)) {
  tk <- tema_tokens(t)
  ok(sprintf("4 %s: texto y activo sobre el panel, y el pie del usuario, se leen (>= 4.5)", t),
     tema_pasa_aa(tk[["texto"]], tk[["superficie"]]) && tema_pasa_aa(tk[["primario"]], tk[["superficie"]]) &&
     tema_pasa_aa(tk[["primario"]], tema_mezcla("menu-acento", 14, t, sobre = tk[["superficie"]])) &&
     tema_pasa_aa(tk[["texto"]], tk[["superficie-2"]]) && tema_pasa_aa(tk[["barra-texto"]], tk[["barra-fondo"]]))
}
ok("4b en Clásico el menú es azul de Clásico: pie, texto activo y raya, nada del marino ni del oro de Marca",
   { tc <- tema_tokens("clasico"); all(vapply(c("barra-fondo", "primario", "menu-acento"), function(r)
     !toupper(tc[[r]]) %in% toupper(c(.HD_PALETA[["marino"]], .HD_PALETA[["oro"]], tc[["acento"]], tc[["encabezado"]])), logical(1))) })

cat(sprintf("\n%d passed, %d failed\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
