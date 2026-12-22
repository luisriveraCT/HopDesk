# =============================================================================
# tests/test_hda_tokens_json.R
# HDA F1: tema_tokens_json() is the one source of HopDesk Analytics' brand
# values, and adding it changed nothing in HopDesk.
#   1 the light block is exactly tema_tokens("marca") on HD_ROLES_HDA, in that
#     order; the dark block is the theme's `oscuro` list, only those roles;
#   2 the same input gives the same bytes (and the script writes them);
#   3 contrast: the button text on the button, the button on its soft tint,
#     the navy on HDA's dark surfaces;
#   4 nothing visible moved: every theme's tokens and the three generated
#     CSS files are the same as origin/master's registry gives (when git has
#     origin/master), and the CSS files are the committed ones.
# Fails on 48b7b84e: tema_tokens_json() does not exist.
# Run from project root:  Rscript tests/test_hda_tokens_json.R
# =============================================================================
cat("=== test_hda_tokens_json ===\n\n")
suppressMessages(source("R/tema_registro.R", encoding = "UTF-8"))
suppressMessages(source("R/tema_contraste.R", encoding = "UTF-8"))

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

# ── 1 what the JSON says ─────────────────────────────────────────────────────
j  <- tema_tokens_json("marca")
js <- jsonlite::fromJSON(j, simplifyVector = FALSE)
tk <- tema_tokens("marca")
ok("1a el tema es marca y la versión es la del CSS",
   identical(js$tema, "marca") && identical(as.integer(js$version), as.integer(HD_TEMAS_CSS_VERSION)))
ok("1b claro: los roles de HD_ROLES_HDA, en ese orden", identical(names(js$claro), HD_ROLES_HDA))
ok("1c claro: cada valor es el de tema_tokens('marca')",
   identical(unlist(js$claro), unlist(tk[HD_ROLES_HDA])))
ok("1d el primario claro es el marino de la paleta", identical(js$claro$primario, .HD_PALETA$marino))
os <- HD_TEMAS$marca$oscuro
ok("1e oscuro: la lista del tema, solo roles de HD_ROLES_HDA",
   length(js$oscuro) > 0 && all(names(js$oscuro) %in% HD_ROLES_HDA) &&
   identical(unlist(js$oscuro), unlist(os[names(js$oscuro)])))
ok("1f oscuro: el oro es el mismo que en claro", identical(js$oscuro$acento, js$claro$acento))
ok("1g un tema que no existe se rechaza",
   inherits(tryCatch(tema_tokens_json("nohay"), error = function(e) e), "error"))
ok("1h Clásico no tiene oscuro: su bloque sale vacío (un objeto, no una lista)",
   grepl('"oscuro": \\{\\}', tema_tokens_json("clasico")))

# ── 2 the same bytes ─────────────────────────────────────────────────────────
ok("2a dos llamadas, la misma salida", identical(as.character(j), as.character(tema_tokens_json("marca"))))
rs <- file.path(R.home("bin"), "Rscript")
f1 <- tempfile(fileext = ".json"); f2 <- tempfile(fileext = ".json")
s1 <- system2(rs, c("--vanilla", "scripts/generar_tokens_hda.R", f1), stdout = TRUE, stderr = TRUE)
s2 <- system2(rs, c("--vanilla", "scripts/generar_tokens_hda.R", f2), stdout = TRUE, stderr = TRUE)
b1 <- if (file.exists(f1)) readBin(f1, "raw", file.size(f1)) else raw()
b2 <- if (file.exists(f2)) readBin(f2, "raw", file.size(f2)) else raw()
ok("2b el script escribe el archivo y sale igual dos veces", length(b1) > 0 && identical(b1, b2))
ok("2c el archivo es el JSON de la función, en LF y sin BOM",
   identical(rawToChar(b1), paste0(as.character(j), "\n")) && !any(b1 == as.raw(13)) &&
   !identical(b1[1:3], as.raw(c(0xEF, 0xBB, 0xBF))))
ok("2d el script se niega sin destino",
   !identical(attr(suppressWarnings(system2(rs, c("--vanilla", "scripts/generar_tokens_hda.R"),
                                             stdout = TRUE, stderr = TRUE)), "status"), NULL))

# ── 3 contrast (WCAG AA, 4.5) ────────────────────────────────────────────────
ok("3a claro: el texto del botón sobre el primario", tema_pasa_aa(js$claro$`primario-texto`, js$claro$primario))
ok("3b claro: el primario sobre su tinte suave", tema_pasa_aa(js$claro$primario, js$claro$`primario-suave`))
ok("3c claro: el texto sobre la superficie y sobre el fondo",
   tema_pasa_aa(js$claro$texto, js$claro$superficie) && tema_pasa_aa(js$claro$texto, js$claro$fondo))
# HDA's dark surfaces (dashboard/plantilla.html: --plane, --surface, --surface-2).
hda_oscuro <- c("#0C0E11", "#1A1A19", "#212223")
ok("3d oscuro: el texto del botón sobre el primario", tema_pasa_aa(js$oscuro$`primario-texto`, js$oscuro$primario))
ok("3e oscuro: el primario sobre su tinte suave", tema_pasa_aa(js$oscuro$primario, js$oscuro$`primario-suave`))
ok("3f oscuro: el primario sobre las superficies oscuras de HDA", all(tema_pasa_aa(js$oscuro$primario, hda_oscuro)))

# ── 4 nothing visible moved ──────────────────────────────────────────────────
ok("4a el CSS generado es el que está en www/ (Clásico y Marca sin cambio)", {
  leer <- function(f) readLines(f, warn = FALSE, encoding = "UTF-8")
  identical(leer("www/hd_temas.css"), tema_css()) &&
  identical(leer("www/hd_clasico_legado.css"), tema_legado_css()) &&
  identical(leer("www/hd_tema_bootstrap.css"), tema_puente_css())
})
base_txt <- tryCatch(suppressWarnings(system2("git", c("show", "origin/master:R/tema_registro.R"),
                                               stdout = TRUE, stderr = FALSE)), error = function(e) NULL)
if (length(base_txt) && is.null(attr(base_txt, "status"))) {
  base <- new.env()
  fb <- tempfile(fileext = ".R"); writeLines(base_txt, fb, useBytes = TRUE)
  sys.source(fb, envir = base)
  # [CAMBIA ROSA] The Rosa (tema/emblema-rosa) adds two roles to every theme:
  # emblema (the emblem on the bar) and menu-acento (the ☰ menu's active
  # item). They are the only change allowed: each theme's tokens without them,
  # and each generated CSS without their lines, are origin/master's. Once the
  # Rosa is in origin/master this drops nothing. HDA reads neither (not in
  # HD_ROLES_HDA), so its JSON must not move at all (4d).
  # [CAMBIA NAVIDAD] Navidad (tema/navidad) adds a theme -- its own blocks in
  # the CSS -- and two roles to every theme: adorno and adorno-contenido (the
  # seasonal ornament; none outside Navidad). The themes origin/master has
  # keep every other value; the CSS of those themes, without the new roles'
  # lines and Navidad's blocks, is origin/master's.
  # [CAMBIA NAVIDAD 2] barra-activa (the open section's name in the bar) joins them.
  # [CAMBIA ICONOS] the icono-* set (a mail's icon circle, the app's coloured icons) joins them.
  NUEVOS_ROSA <- c("emblema", "menu-acento", "adorno", "adorno-contenido", "barra-activa", "adorno-fondo", "adorno-fondo-2",
                   "icono-violeta", "icono-verde", "icono-azul", "icono-ambar", "icono-rojo", "icono-oro", "icono-turquesa",
                   "icono-texto")
  TEMAS_NUEVOS <- "navidad"
  viejos <- setdiff(intersect(names(HD_TEMAS), names(base$HD_TEMAS)), TEMAS_NUEVOS)   # [CAMBIA NAVIDAD 2] Navidad is in origin/master and is being redone
  # [CAMBIA REPORTE] (tema/espacio, 7107a8b5) the legacy role
  # borde-fuerte-cdd3e0 is renamed fondo-cdd3e0 (the Reporte's screen ground);
  # 4b leaves those two names out and checks Clásico keeps the hex.
  RENOMBRADOS_REPORTE <- c("leg-borde-fuerte-cdd3e0", "leg-fondo-cdd3e0")
  sin_rosa <- function(tk) tk[setdiff(names(tk), c(NUEVOS_ROSA, RENOMBRADOS_REPORTE))]
  # Drops a new theme's sections (from its "/* … navidad … */" header to the
  # next header), the new roles' lines and the blank lines.
  sin_rosa_css <- function(l) {
    cab <- grepl("^/\\* ", l)
    sec <- cumsum(cab)
    nueva <- vapply(split(l, sec), function(s) any(grepl(paste0("^/\\* (Roles: )?(", paste(TEMAS_NUEVOS, collapse = "|"), ")( |:|\\*)"), s[1])), logical(1))
    l <- l[!(sec %in% as.integer(names(nueva)[nueva]))]
    l <- l[!grepl(paste0("--hd-(", paste(NUEVOS_ROSA, collapse = "|"), "):"), l)]
    l[nzchar(trimws(l))]
  }
  ok("4b los tokens de cada tema son los de origin/master [CAMBIA ROSA: + emblema, menu-acento] [CAMBIA NAVIDAD: + navidad, adorno, adorno-contenido] [CAMBIA REPORTE: borde-fuerte-cdd3e0 -> fondo-cdd3e0]",
     identical(setdiff(names(HD_TEMAS), TEMAS_NUEVOS), setdiff(names(base$HD_TEMAS), TEMAS_NUEVOS)) &&
     all(vapply(viejos, function(t)
       all(NUEVOS_ROSA %in% names(tema_tokens(t))) &&
         identical(sin_rosa(tema_tokens(t)), sin_rosa(base$tema_tokens(t))), logical(1))) &&
     # Once tema/espacio is in origin/master the base has the new name too.
     identical(tema_tokens("clasico")[["leg-fondo-cdd3e0"]],
               base$tema_tokens("clasico")[["leg-fondo-cdd3e0"]] %||%
                 base$tema_tokens("clasico")[["leg-borde-fuerte-cdd3e0"]]))
  # [CAMBIA REPORTE] (tema/espacio, 2026-12-21) the Reporte's screen ground
  # moves from the legacy borde-fuerte-cdd3e0 to fondo-cdd3e0 (Clásico keeps
  # the same hex): those legacy lines are the only other change allowed.
  sin_rep <- function(x) { x <- unlist(strsplit(paste(x, collapse = "\n"), "\n")); x[!grepl("leg-(borde-fuerte|fondo)-cdd3e0", x)] }
  ok("4c los tres CSS generados son los de origin/master [CAMBIA ROSA/NAVIDAD: solo las líneas de sus roles y los bloques de Navidad]",
     identical(sin_rep(sin_rosa_css(tema_css())), sin_rep(sin_rosa_css(base$tema_css()))) &&
     identical(sin_rep(tema_legado_css()), sin_rep(base$tema_legado_css())) &&
     identical(sin_rep(sin_rosa_css(tema_puente_css())), sin_rep(sin_rosa_css(base$tema_puente_css()))))
  # Only `version` may differ: it is HD_TEMAS_CSS_VERSION, which every change
  # to the generated CSS bumps; HDA's values (tema, claro, oscuro) may not.
  sin_version <- function(j) { x <- jsonlite::fromJSON(j); x$version <- NULL; x }
  ok("4d los valores del JSON de HDA son los de origin/master (la Rosa no toca HD_ROLES_HDA; solo cambia version)",
     identical(HD_ROLES_HDA, base$HD_ROLES_HDA) &&
       all(vapply(viejos, function(t) identical(sin_version(tema_tokens_json(t)), sin_version(base$tema_tokens_json(t))), logical(1))))
} else cat(" SKIP: 4b/4c (sin origin/master en git)\n")

cat(sprintf("\n%d passed, %d failed\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
