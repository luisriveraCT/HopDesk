# =============================================================================
# tests/test_temas_guardian.R
# Guard for the design engine (TEMA, R/tema_registro.R). Fails when:
#   1. a file gains hand-written colours (hex, rgb(), hsl()) outside a line
#      that defines a CSS custom property. Ratchet: each file may stay or go
#      DOWN; lower .TRINQUETE in the same commit that migrates a file. A file
#      not in the table starts at 0;
#   2. a file listed in .EXENTOS has no reason, or is missing;
#   3. the themes do not define the same roles, or a name is defined twice
#      across paleta / comunes / roles;
#   4. CSS or R uses a var(--hd-*) that nothing defines (a typo fails silently
#      in CSS);
#   5. www/hd_temas.css differs from what the registry generates, or
#      www/hd_marca.css disagrees with the registry on a value;
#   6. a text pair fails WCAG AA (4.5:1) in Marca, or in Clásico one of the
#      pairs that pass today (some of Clásico's do not; TEMA_inventario.md §2);
#   6c. sombra-flotante (the wide shadow) is used by anything but the Clima
#      bubble, the collapsed menu and the bridge's .dropdown-menu;
#   7. R/tema_registro.R does anything at the top other than define literal
#      data and functions (rule 29: shinyapps.io loads R/ before app.R), or
#      hd_bs_theme() stops being the theme app.R had (identical()).
#   8. Clásico's legacy tokens break their rules (see the section);
#   9. the Bootstrap bridge (www/hd_tema_bootstrap.css) differs from the
#      registry, has a rule outside html[data-hd-tema="<theme with bridge>"]
#      (Clásico has none), a colour written by hand, a triplet off its role,
#      or paints a text pair below AA.
#
# Run from project root:  Rscript tests/test_temas_guardian.R
# =============================================================================
cat("=== test_temas_guardian ===\n\n")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

tema <- new.env()
sys.source("R/tema_registro.R", envir = tema)

RE_HEX <- "(?<![&\\w])#(?:[0-9a-fA-F]{8}|[0-9a-fA-F]{6}|[0-9a-fA-F]{3,4})(?![0-9a-zA-Z_-])"
RE_FUN <- "\\b(?:rgba?|hsla?)\\("
RE_DEF <- "^\\s*--[a-zA-Z0-9-]+\\s*:"
cuenta <- function(x, re) sum(lengths(regmatches(x, gregexpr(re, x, perl = TRUE))))
leer   <- function(f) readLines(f, warn = FALSE, encoding = "UTF-8")
colores_a_mano <- function(f) {
  x <- leer(f)
  x <- x[!grepl(RE_DEF, x, perl = TRUE)]
  cuenta(x, RE_HEX) + cuenta(x, RE_FUN)
}
archivos <- c("app.R",
  list.files("R",   pattern = "\\.R$",          recursive = TRUE, full.names = TRUE),
  list.files("www", pattern = "\\.(css|js)$",   recursive = TRUE, full.names = TRUE))
# PERF5: www/hd_bs/ is bslib's and shiny's own CSS, compiled from hd_bs_theme()
# and captured byte for byte (scripts/generar_bootstrap_css.R; checked by
# test_perf5_bootstrap_precompilado) -- before, the same bytes were compiled at
# run time and never sat in the repo. Not the app's colours: not counted.
archivos <- archivos[!startsWith(archivos, "www/hd_bs/")]

# ── 1. Ratchet ───────────────────────────────────────────────────────────────
# Counts on master e2d3882 (app.R already without its three bs_theme copies).
.TRINQUETE <- c(
  "R/audit_log_viewer_module.R" = 0L, # TEMA 6-3: Actividad and its PDF to roles
  "R/audit_sticky_ui.R" = 0L,         # TEMA 6-3
  "R/auth_reset.R" = 0L,              # TEMA 6-9: the reset mail by {{rol}}
  "R/avisos_correos.R" = 0L,                 # TEMA 4b: CORREO_COLORES from the registry (Marca roles + the mails' palette tones)
  "R/bancos_module.R" = 0L,           # TEMA-Bancos: dead CSS (-50), then the migration; T136: the currency palette by code gone (moneda_color())
  "R/cashflow_export_module.R" = 0L,           # TEMA 4b: the documents' colours are roles (.cf_doc_colores)
  "R/cashflow_preview_module.R" = 0L,         # TEMA 5b: the Flujo preview's toolbar, var(--hd-*)
  "R/email_service.R" = 0L,                  # TEMA 4b: the mails' colours are roles ({{rol}}, .email_pintar)
  "R/empresas_module.R" = 0L,                 # TEMA 5b: Empresas' cards, var(--hd-*)
  "R/forecasting_module.R" = 0L,     # TEMA 6-4: the chart by tema_color()
  "R/global.R" = 0L,                 # TEMA 6-1: CALENDAR_THEME (dead code, 14) gone; the currency pill by color-mix (2)
  "R/hd_columnas.R" = 0L,                     # TEMA 5b: the tags are the etq-a/b/c-* commons, var(--hd-*)
  "R/ledger_module.R" = 0L,          # TEMA 6-2: the invoice search box to roles
  "R/pagos_audit_viewer_module.R" = 0L,       # TEMA 4: the receipt paints in R ({{rol}}, tema_pintar)
  "R/pasivos_table_module.R" = 0L,   # TEMA 6-2
  "R/pasivos_table_styles.R" = 0L,    # stage 4; T136: the currency badges by moneda_color()
  "R/pasivos_wizard_module.R" = 0L,  # TEMA 6-2
  "R/pasivos_wizard_steps.R" = 0L,   # TEMA 6-2
  "R/proveedores_module.R" = 0L,     # TEMA 6-2
  "R/reporte_module.R" = 0L,                 # TEMA 4b: the report's colours are roles ({{rol}}, .rpt_pintar); reporteUI var(--hd-*)
  "R/requisiciones_persistence.R" = 1L,
  "R/settings/settings_hub.R" = 0L,           # TEMA 5b: IC labels, var(--hd-*)
  "R/settings/settings_policies.R" = 0L,     # TEMA 4: the policy calendar simulator is var(--hd-*)
  "R/staging_browse_module.R" = 0L,          # TEMA 4: dead .sb_css gone, the provision button is var(--hd-provision)
  "R/tier_registry.R" = 8L,
  "R/tiers_module.R" = 0L,           # TEMA 6-1: the 34 to roles
  "R/treasury_map_module.R" = 4L,    # stage 4: only the 4 transparent #00000000 of vis.js (exempt)
  "R/ui_components.R" = 0L,           # T183: the currency pills paint moneda_color() (stage 4 had kept their 6 hex)
  "www/panorama.css" = 0L            # TEMA 6-5: its four to the brand variables
)

# ── 2. Exempt files, each with its reason ────────────────────────────────────
.EXENTOS <- c(
  "R/tema_registro.R"   = "the registry: where every colour lives",
  "www/hd_temas.css"    = "generated from the registry",
  "R/bancos_formatos.R" = "BanBajío's Excel layout: a bank format, not the app's look",
  "R/tema_contraste.R"  = "the contrast checker: its colours are worked examples in its comments",
  "www/hd_clasico_legado.css" = "generated from the registry's legacy tokens",
  "www/hd_tema_bootstrap.css" = "generated from the registry's Bootstrap bridge (.HD_PUENTE_BS)"
)

for (f in setdiff(archivos, names(.EXENTOS))) {
  n <- colores_a_mano(f)
  tope <- if (f %in% names(.TRINQUETE)) .TRINQUETE[[f]] else 0L
  if (n > 0L || tope > 0L)
    ok(sprintf("%s: %d hand-written colours (ratchet %d)", f, n, tope), n <= tope)
}
ok("ratchet lists only existing files",
   all(file.exists(names(.TRINQUETE))) ||
     { message("  missing: ", paste(names(.TRINQUETE)[!file.exists(names(.TRINQUETE))], collapse = ", ")); FALSE })
ok("every exempt file exists and says why",
   all(file.exists(names(.EXENTOS))) && all(nzchar(trimws(.EXENTOS))))

# The table engine's palette (--hdt-*) is a layer over the roles: the count
# above skips --x: definitions, so a hex there would pass unseen and Marca would
# never reach a table.
hdt_def <- regmatches(leer("www/hdtable.css"),
                      gregexpr("--hdt-[a-z0-9-]+\\s*:[^;]*", leer("www/hdtable.css"), perl = TRUE))
hdt_def <- grep("^--hdt-alto", unlist(hdt_def), value = TRUE, invert = TRUE)
ok(sprintf("www/hdtable.css: its %d --hdt-* definitions are var(--hd-*) or var(--hdt-*), no hex", length(hdt_def)),
   length(hdt_def) >= 39L && all(grepl("^--hdt-[a-z0-9-]+\\s*:\\s*var\\(--hdt?-[a-z0-9-]+\\)\\s*$", hdt_def)))
ok("www/hdtable.css: the palette also covers .hdt-tip (it hangs from body, outside .hdt)",
   any(grepl("^\\.hdt, \\.hdt-tip \\{", leer("www/hdtable.css"))))

# ── 3. Same roles in every theme, no name defined twice ──────────────────────
roles <- lapply(tema$HD_TEMAS, function(t) names(t$tokens))
ok("every theme defines the same roles",
   all(vapply(roles, function(r) setequal(r, roles[[1]]), logical(1))))
ok("every theme has a dictionary key for its name",
   all(vapply(tema$HD_TEMAS, function(t) grepl("^comun\\.tema\\.", t$nombre %||% ""), logical(1))))
todas <- c(names(tema$.HD_PALETA), names(tema$.HD_COMUNES), roles[[1]],
           if (length(tema$.HD_LEGADO)) paste0("leg-", names(tema$.HD_LEGADO)))
ok("no token is defined twice (paleta / comunes / roles)", !anyDuplicated(todas))
ok("the default theme exists", tema$HD_TEMA_OMISION %in% names(tema$HD_TEMAS))
ok("every value is one non-empty string",
   all(vapply(c(tema$.HD_PALETA, tema$.HD_COMUNES, unlist(lapply(tema$HD_TEMAS, `[[`, "tokens"), recursive = FALSE)),
              function(v) is.character(v) && length(v) == 1L && nzchar(v), logical(1))))

# ── 4. No var(--hd-*) without a definition ──────────────────────────────────
definidos <- unique(c(todas, unlist(lapply(archivos, function(f)
  sub("^--hd-", "", unlist(regmatches(leer(f), gregexpr("--hd-[a-zA-Z0-9-]+(?=\\s*:)", leer(f), perl = TRUE))))))))
usados <- unlist(lapply(archivos, function(f) {
  x <- leer(f)
  if (grepl("\\.R$", f)) x <- x[!grepl("^\\s*#", x)]   # an R comment may quote a pattern
  m <- unlist(regmatches(x, gregexpr("var\\(--hd-[a-zA-Z0-9-]+", x, perl = TRUE)))
  if (length(m)) paste0(f, ": ", sub("^var\\(--hd-", "", m)) else character()
}))
huerfanos <- usados[!sub("^.*: ", "", usados) %in% definidos]
ok("every var(--hd-*) has a definition",
   length(huerfanos) == 0L || { message("  undefined: ", paste(unique(huerfanos), collapse = "; ")); FALSE })

# ── 5. The generated file and hd_marca.css agree with the registry ──────────
sin_fin <- function(x) { x <- sub("\r$", "", x); while (length(x) && !nzchar(x[length(x)])) x <- x[-length(x)]; x }
ok("www/hd_temas.css is what scripts/generar_temas_css.R generates",
   identical(sin_fin(leer("www/hd_temas.css")), sin_fin(tema$tema_css())))
marca_css <- paste(leer("www/hd_marca.css"), collapse = "\n")
pares <- regmatches(marca_css, gregexpr("--hd-([a-zA-Z0-9-]+)\\s*:\\s*([^;]+);", marca_css, perl = TRUE))[[1]]
nombres <- sub("^--hd-([a-zA-Z0-9-]+)\\s*:.*$", "\\1", pares)
valores <- trimws(sub("^--hd-[a-zA-Z0-9-]+\\s*:\\s*([^;]+);$", "\\1", pares))
marca_reg <- tema$tema_tokens("marca")
norm <- function(v) tolower(gsub("\\s+", "", v))
distintos <- nombres[!(nombres %in% names(marca_reg)) |
                     norm(valores) != norm(vapply(nombres, function(n) marca_reg[[n]] %||% "", character(1)))]
ok(sprintf("hd_marca.css: its %d values equal the registry's", length(nombres)),
   length(nombres) > 30L && (length(distintos) == 0L || { message("  differ: ", paste(distintos, collapse = ", ")); FALSE }))

# ── 6. Contrast (R/tema_contraste.R, the Diseñador 2's) ─────────────────────
sys.source("R/tema_contraste.R", envir = tema)
contraste <- tema$tema_contraste
.PARES <- list(
  c("texto", "fondo"), c("texto", "superficie"), c("texto", "superficie-2"),
  c("texto-2", "superficie"), c("texto-2", "fondo"),
  # TEMA 6-7: texto-tenue carries information (notes' dates, route amounts,
  # footnotes): readable on every surface.
  c("texto-tenue", "superficie"), c("texto-tenue", "fondo"), c("texto-tenue", "superficie-2"),
  c("primario-texto", "primario"), c("primario-texto", "primario-hover"),
  c("texto-inverso", "barra-fondo"), c("barra-texto", "barra-fondo"), c("barra-activa", "barra-fondo"),
  c("encabezado-texto", "encabezado"), c("enlace", "superficie"),
  c("acento-texto", "superficie"),
  c("exito", "superficie"), c("peligro", "superficie"), c("info", "superficie"),
  c("exito-texto", "exito-suave"), c("peligro-texto", "peligro-suave"),
  c("aviso-texto", "aviso-suave"), c("info", "info-suave"),
  c("exito-texto", "superficie"), c("peligro-texto", "superficie"), c("aviso-texto", "superficie"),
  c("encabezado-texto", "encabezado-hover"), c("encabezado-texto", "pago-encabezado"),
  c("oscuro-texto", "oscuro-fondo"), c("oscuro-texto", "oscuro-fondo-2"),
  c("oscuro-texto-2", "oscuro-fondo"),
  c("foco-color", "superficie"), c("foco-color", "fondo"),
  c("oscuro-exito", "oscuro-fondo"), c("oscuro-peligro", "oscuro-fondo"),
  c("cobro", "superficie"), c("pago", "superficie"), c("provision", "superficie"),
  c("texto", "seleccion"), c("texto", "hover"),
  c("etq-a-texto", "etq-a-pastilla"), c("etq-b-texto", "etq-b-pastilla"),
  c("etq-c-texto", "etq-c-pastilla"),
  c("modo-pago", "superficie"), c("modo-pago", "modo-pago-suave"),
  c("primario-texto", "modo-pago"),
  # A currency's colour (T136): as text on the page (Bancos, the Calendario's
  # badge) and under white text (Pasivos' pills).
  c("moneda-1", "superficie"), c("moneda-2", "superficie"), c("moneda-3", "superficie"),
  c("moneda-otra", "superficie"),
  c("texto-inverso", "moneda-1"), c("texto-inverso", "moneda-2"), c("texto-inverso", "moneda-3"),
  c("texto-inverso", "moneda-otra"),
  # The access pages (common: the same pair in every theme): field text, the button.
  c("acceso-texto", "acceso-campo"), c("acceso-fondo", "acceso-oro"),
  c("acceso-carga-texto", "acceso-carga-fondo"),
  # The table engine (www/hdtable.css): neutral badge, the dark summary band,
  # white on the danger button and on the "rows copied" notice.
  c("texto-2", "superficie-2"), c("oscuro-texto", "encabezado"),
  c("oscuro-exito", "encabezado"), c("oscuro-texto-2", "encabezado"),
  c("texto-inverso", "peligro-texto"), c("texto-inverso", "texto"),
  # TEMA7: the header's band and every other row carry text; a muted text may
  # sit on a selected or hovered row.
  c("texto", "tabla-encabezado"), c("texto-2", "tabla-encabezado"), c("texto-tenue", "tabla-encabezado"),
  c("texto", "cebra"), c("texto-2", "cebra"), c("texto-tenue", "cebra"),
  c("texto-2", "seleccion"), c("texto-tenue", "seleccion"), c("texto-2", "hover"), c("texto-tenue", "hover")
)
# Clásico pairs that fail today (its values are what the app has): they may
# not get worse, and a migration that fixes one removes it from here.
# Text on a soft fill uses exito-texto / peligro-texto, which pass (the fills
# alone, #198754 on #D1E7DD at 3.49, are not text pairs). Can only shrink.
.CLASICO_BAJO_AA <- c("oscuro-peligro/oscuro-fondo",   # 4.15: Bancos' red on its dark band today (TEMA_e4_mapas2 Q3)
                      # TEMA7: Clásico's texto-tenue (#9CA3AF, 2.4-2.5) is #5F6673 now and passes
                      # everywhere: its 3 exceptions are gone (TEMA 6-7 had kept them).
                      # T136: Bancos' and the Calendario's MXN terracota (3.98), kept by the
                      # Coordinador's call (2026-12-02); Pasivos' white pill on it too.
                      "moneda-1/superficie", "texto-inverso/moneda-1")
ok("every listed Clásico exception is a pair this test checks",
   all(.CLASICO_BAJO_AA %in% vapply(.PARES, paste, character(1), collapse = "/")))
for (t in names(tema$HD_TEMAS)) {
  tk <- tema$tema_tokens(t)
  for (p in .PARES) {
    id <- paste(p, collapse = "/")
    r <- contraste(tk[[p[1]]], tk[[p[2]]])
    if (t == "clasico" && id %in% .CLASICO_BAJO_AA)
      ok(sprintf("[%s] %s = %.2f (below AA today, listed)", t, id, r), r < 4.5)
    else
      ok(sprintf("[%s] %s = %.2f >= 4.5", t, id, r), r >= 4.5)
  }
}

# ── 6a. TEMA7: three levels and a control edge, in every theme ─────────────
# The page, the cards and tables, the header's band must read as different
# pieces; the edge of a field or a quiet button must be found (3:1) wherever
# it sits. Every other row is barely there, never a stripe that competes.
for (t in names(tema$HD_TEMAS)) {
  tk <- tema$tema_tokens(t)
  for (fondo in c("superficie", "fondo", "tabla-encabezado", "superficie-2")) {
    r <- contraste(tk[["borde-control"]], tk[[fondo]])
    ok(sprintf("[%s] borde-control on %s = %.2f >= 3", t, fondo, r), r >= 3)
  }
  capas <- list(c("superficie", "fondo", 1.05), c("tabla-encabezado", "superficie", 1.10),
                c("hover", "superficie", 1.08))
  for (cp in capas) {
    r <- contraste(tk[[cp[1]]], tk[[cp[2]]])
    ok(sprintf("[%s] layer %s / %s = %.2f >= %s", t, cp[1], cp[2], r, cp[3]), r >= as.numeric(cp[3]))
  }
  r <- contraste(tk[["cebra"]], tk[["superficie"]])
  ok(sprintf("[%s] cebra / superficie = %.2f, barely (1.01 .. 1.08)", t, r), r >= 1.01 && r <= 1.08)
}

# ── 6b. .hd-marca follows the theme (TEMA 6-10) ─────────────────────────────
# www/hd_marca.css: brand values only under html[data-hd-tema="marca"]; every
# other theme gets .HD_MARCA_MAPA (generated into hd_temas.css, checked in 5).
.SEL_MARCA <- "html[data-hd-tema=\"marca\"] .hd-marca"
bloques_css <- function(texto) {
  texto <- gsub("(?s)/\\*.*?\\*/", "", texto, perl = TRUE)
  texto <- gsub("@font-face\\s*\\{[^{}]*\\}", "", texto, perl = TRUE)
  m <- regmatches(texto, gregexpr("([^{}]+)\\{([^{}]*)\\}", texto, perl = TRUE))[[1]]
  lapply(m, function(b) list(sel = trimws(sub("\\{.*$", "", b)), cuerpo = sub("^[^{]*\\{", "", b)))
}
# A block that defines a --hd-* with a fixed value (not var() / color-mix of var()).
fijos_fuera_de_marca <- function(texto) {
  malos <- character(0)
  for (b in bloques_css(texto)) {
    defs <- regmatches(b$cuerpo, gregexpr("--hd-[a-z0-9-]+\\s*:\\s*[^;]+", b$cuerpo, perl = TRUE))[[1]]
    if (!length(defs) || !grepl("hd-marca", b$sel, fixed = TRUE) || identical(b$sel, .SEL_MARCA)) next
    v <- trimws(sub("^--hd-[a-z0-9-]+\\s*:", "", defs))
    fijo <- !grepl("^(var\\(--hd-[a-z0-9-]+\\)|color-mix\\(in srgb, var\\(--hd-[a-z0-9-]+\\) [0-9]+%, (var\\(--hd-[a-z0-9-]+\\)|transparent)\\))$", v)
    if (any(fijo)) malos <- c(malos, paste0(b$sel, " { ", paste(defs[fijo], collapse = "; "), " }"))
  }
  malos
}
hojas <- setdiff(list.files("www", pattern = "\\.css$", full.names = TRUE),
                 c("www/hd_clasico_legado.css", "www/hd_tema_bootstrap.css"))
fuera <- unlist(lapply(hojas, function(f) fijos_fuera_de_marca(paste(leer(f), collapse = "\n"))))
ok(sprintf("no .hd-marca rule in www/*.css (%d sheets) gives a --hd-* a fixed value outside the Marca block", length(hojas)),
   length(fuera) == 0L || { message("  fixed: ", paste(fuera, collapse = " | ")); FALSE })
ok("the check catches a fixed value (plain .hd-marca, another theme) and lets the Marca block and the map through",
   length(fijos_fuera_de_marca(".hd-marca { --hd-oro: #C9AE6E; }")) == 1L &&
   length(fijos_fuera_de_marca("[data-hd-tema=\"clasico\"] .x.hd-marca { --hd-marino: #1E3A5F; }")) == 1L &&
   length(fijos_fuera_de_marca(paste0(.SEL_MARCA, " { --hd-oro: #C9AE6E; }"))) == 0L &&
   length(fijos_fuera_de_marca(".a .hd-marca { --hd-oro: color-mix(in srgb, var(--hd-acento) 85%, var(--hd-superficie)); --hd-x: var(--hd-y); }")) == 0L &&
   length(fijos_fuera_de_marca(".hd-marca { font-family: var(--hd-sans); }")) == 0L)
marca_bloques <- Filter(function(b) grepl("--hd-[a-z0-9-]+\\s*:", b$cuerpo, perl = TRUE), bloques_css(marca_css))
ok("hd_marca.css: one block of variables, under the Marca theme",
   length(marca_bloques) == 1L && identical(marca_bloques[[1]]$sel, .SEL_MARCA))
# Every brand variable is either mapped or a role of every theme (kept as is).
tema_roles_todos <- Reduce(intersect, lapply(names(tema$HD_TEMAS), function(t)
  c(names(tema$.HD_COMUNES), names(tema$HD_TEMAS[[t]]$tokens))))
sin_mapa <- setdiff(nombres, names(tema$.HD_MARCA_MAPA))
ok(sprintf("the map covers hd_marca.css: %d mapped, the other %d (%s) are roles of every theme",
           length(intersect(nombres, names(tema$.HD_MARCA_MAPA))), length(sin_mapa), paste(sin_mapa, collapse = ", ")),
   all(names(tema$.HD_MARCA_MAPA) %in% nombres) && all(sin_mapa %in% tema_roles_todos))
otros_temas <- setdiff(names(tema$HD_TEMAS), tema$.HD_MARCA_TEMA)
ok("every role the map names exists in every theme",
   all(vapply(otros_temas, function(t) all(vapply(names(tema$.HD_MARCA_MAPA), function(v)
     !inherits(try(tema$tema_marca_color(v, t), silent = TRUE), "try-error"), logical(1))), logical(1))))
ok("tema_marca_color(): Marca's value under Marca, the role (or its mix) elsewhere",
   identical(tema$tema_marca_color("marino", "marca"), "#13213A") &&
   identical(tema$tema_marca_color("marino", "clasico"), tema$tema_color("encabezado", "clasico")) &&
   identical(tema$tema_marca_color("oro-claro", "clasico"),
             tema$.tema_mezclar_hex(tema$tema_color("acento", "clasico"), 45L, tema$tema_color("superficie", "clasico"))))
# The text pairs of www/panorama.css (and Requisiciones / the ☰ panel, same
# variables), each through the map, in every theme: text on the dark band,
# chips, cards, the strong badge and the four kinds of aviso.
.PARES_MARCA <- list(
  c("blanco", "marino"), c("marino", "blanco"), c("marino", "papel"), c("tinta", "papel"), c("tinta", "blanco"),   # T158: the Clima bubble
  c("gris", "blanco"), c("gris", "papel"), c("pizarra", "crema"),
  c("acento-texto", "papel"), c("acento-texto", "blanco"),
  c("oro-claro", "marino"), c("oro", "marino"), c("marino", "oro"),
  c("sube-tinta", "sube"), c("sube", "marino"), c("baja", "marino"),
  c("ambar-fg", "ambar-bg"), c("salvia-fg", "salvia-bg"), c("olivo-fg", "olivo-bg"), c("lila-fg", "lila-bg")
)
# Marca's pairs below AA: none. Gold as TEXT is acento-texto (the Coordinador,
# 2026-11-24: oro-osc #B0924F read 2.75-2.97 as the date line and the
# request icon); oro-osc stays for fills and ornaments only. Can only shrink.
.MARCA_BAJO_AA <- character(0)
# Gold as text is never oro-osc (nor oro / oro-claro on a light surface):
# a `color:` with oro-osc in any .hd-marca sheet fails.
oro_texto <- unlist(lapply(c("www/panorama.css", "www/requisiciones.css", "R/ui_components.R"), function(f) {
  x <- leer(f); i <- grep("(^|[;{\\s])color\\s*:\\s*var\\(--hd-oro-osc\\)", x, perl = TRUE)
  if (length(i)) paste0(f, ":", i) else character(0)
}))
ok("gold as text uses acento-texto: no color: var(--hd-oro-osc) in panorama.css, requisiciones.css, ui_components.R",
   length(oro_texto) == 0L || { message("  oro-osc as text: ", paste(oro_texto, collapse = ", ")); FALSE })
ok("every listed Marca exception is a pair this test checks",
   all(.MARCA_BAJO_AA %in% vapply(.PARES_MARCA, paste, character(1), collapse = "/")))
for (t in names(tema$HD_TEMAS)) for (p in .PARES_MARCA) {
  id <- paste(p, collapse = "/")
  r <- contraste(tema$tema_marca_color(p[1], t), tema$tema_marca_color(p[2], t))
  if (t == tema$.HD_MARCA_TEMA && id %in% .MARCA_BAJO_AA)
    ok(sprintf("[%s · .hd-marca] %s = %.2f (below AA today, listed)", t, id, r), r < 4.5)
  else
    ok(sprintf("[%s · .hd-marca] %s = %.2f >= 4.5", t, id, r), r >= 4.5)
}
# The Diseñador's condition: where marino is the theme's encabezado, the band
# reads both ways (encabezado-texto on it, it on the page).
for (t in otros_temas) for (p in list(c("encabezado", "superficie"), c("encabezado", "fondo"), c("encabezado-texto", "encabezado"))) {
  r <- contraste(tema$tema_color(p[1], t), tema$tema_color(p[2], t))
  ok(sprintf("[%s] %s/%s = %.2f >= 4.5 (marino -> encabezado)", t, p[1], p[2], r), r >= 4.5)
}

# ── 6c. TEMA7: sombra-flotante, only for what floats over the page ─────────
# Cards got one short shadow (sombra); what floats over the page keeps a wide
# one: the Clima bubble, the collapsed ☰ menu and Bootstrap's dropdowns
# (Coordinador, 2026-12-10). Anything else that uses it fails here: a card
# or a modal with sombra-flotante is a new decision, not a slip. In Clásico
# it is the same shadow as sombra (no visible change there).
.FLOTANTE_PERMITIDO <- list(
  list(archivo = "www/panorama.css", sel = ".hd-panorama .pan-clima-globo"),
  list(archivo = "R/ui_components.R", sel = "nav.navbar .navbar-collapse"))
.FLOTANTE_PUENTE <- ".dropdown-menu"   # the only bridge rule with {sombra-flotante}
# "<file> :: <selector>" of every block that uses var(--hd-sombra-flotante).
usos_flotante <- function(textos) {
  unlist(lapply(names(textos), function(f) {
    bl <- Filter(function(b) grepl("var(--hd-sombra-flotante)", b$cuerpo, fixed = TRUE),
                 bloques_css(paste(textos[[f]], collapse = "\n")))
    vapply(bl, function(b) paste(f, "::", trimws(sub("(?s)^.*[\"(;]", "", b$sel, perl = TRUE))), character(1))
  }))
}
flotante_mal <- function(textos, bloques_puente) {
  permitidos <- vapply(.FLOTANTE_PERMITIDO, function(a) paste(a$archivo, "::", a$sel), character(1))
  puente_mal <- Filter(function(b) any(grepl("{sombra-flotante}", b$decl, fixed = TRUE)) &&
                         !identical(b$sel, .FLOTANTE_PUENTE), bloques_puente)
  c(setdiff(usos_flotante(textos), permitidos),
    vapply(puente_mal, function(b) paste("puente ::", paste(b$sel, collapse = ", ")), character(1)))
}
.textos_flotante <- local({
  fs <- archivos[!archivos %in% c("www/hd_temas.css", "www/hd_clasico_legado.css", "www/hd_tema_bootstrap.css")]
  fs <- fs[vapply(fs, function(f) any(grepl("--hd-sombra-flotante", leer(f), fixed = TRUE)), logical(1))]
  setNames(lapply(fs, leer), fs)
})
for (t in names(tema$HD_TEMAS)) {
  tk <- tema$tema_tokens(t)
  ok(sprintf("[%s] sombra-flotante is a shadow role, defined", t),
     "sombra-flotante" %in% tema$HD_ROLES_SOMBRA && nzchar(tk[["sombra-flotante"]] %||% ""))
}
ok("[clasico] sombra-flotante = sombra (no visible change in Clásico)",
   identical(tema$tema_tokens("clasico")[["sombra-flotante"]], tema$tema_tokens("clasico")[["sombra"]]))
ok("[marca] sombra-flotante is wider than sombra (a blur of 16px or more)",
   grepl("\\b(1[6-9]|[2-9][0-9])px\\s+rgba", tema$tema_tokens("marca")[["sombra-flotante"]], perl = TRUE) &&
     !grepl("\\b(1[6-9]|[2-9][0-9])px\\s+rgba", tema$tema_tokens("marca")[["sombra"]], perl = TRUE))
mal_flot <- flotante_mal(.textos_flotante, tema$.tema_puente_bloques())
ok("sombra-flotante only on the Clima bubble, the ☰ menu and .dropdown-menu",
   length(mal_flot) == 0L || { message("  not allowed: ", paste(mal_flot, collapse = " | ")); FALSE })
ok("sombra-flotante: the three are there (bubble, ☰ menu, the bridge's .dropdown-menu)",
   setequal(usos_flotante(.textos_flotante),
            vapply(.FLOTANTE_PERMITIDO, function(a) paste(a$archivo, "::", a$sel), character(1))) &&
     any(vapply(tema$.tema_puente_bloques(), function(b)
       identical(b$sel, .FLOTANTE_PUENTE) && any(grepl("{sombra-flotante}", b$decl, fixed = TRUE)), logical(1))))
# Mutants: a card, a modal and a bridge rule with sombra-flotante must fail.
.mut_pan <- .textos_flotante
.mut_pan[["www/panorama.css"]] <- c(.mut_pan[["www/panorama.css"]],
  ".hd-panorama .pan-tarjeta { box-shadow: var(--hd-sombra-flotante); }")
.mut_modal <- c(.textos_flotante, list(`www/x.css` = ".modal-content { box-shadow: var(--hd-sombra-flotante); }"))
.mut_puente <- c(tema$.tema_puente_bloques(), list(list(sel = ".card", decl = c(`box-shadow` = "{sombra-flotante}"))))
ok("sombra-flotante: the check catches a card, a modal and a bridge rule (mutants)",
   length(flotante_mal(.mut_pan, tema$.tema_puente_bloques())) == 1L &&
     length(flotante_mal(.mut_modal, tema$.tema_puente_bloques())) == 1L &&
     length(flotante_mal(.textos_flotante, .mut_puente)) == 1L)

# ── 7. Rule 29 and the Bootstrap theme ──────────────────────────────────────
exprs <- parse("R/tema_registro.R", keep.source = FALSE)
literal <- function(e) {
  if (is.atomic(e) || is.name(e)) return(TRUE)
  if (is.call(e) && identical(e[[1]], as.name("function"))) return(TRUE)
  if (is.call(e) && as.character(e[[1]])[1] %in% c("list", "c")) return(all(vapply(as.list(e)[-1], literal, logical(1))))
  FALSE
}
ok("R/tema_registro.R: only assignments of literal data or functions at the top",
   all(vapply(exprs, function(e) is.call(e) && identical(e[[1]], as.name("<-")) && literal(e[[3]]), logical(1))))
ok("hd_bs_theme() is identical() to the theme app.R wrote three times",
   identical(tema$hd_bs_theme(),
             bslib::bs_theme(version = 5, bootswatch = "flatly", primary = "#0A58CA")))
app <- leer("app.R")
app_codigo <- sub("#.*$", "", app)   # comments may name the functions
ok("app.R: no bs_theme() of its own, hd_bs_tema() three times (PERF5: precompiled or hd_bs_theme()), tema_head() once (the ui)",
   !any(grepl("bs_theme\\(", app_codigo)) &&
     sum(grepl("hd_bs_tema\\(\\)", app_codigo)) == 3L && sum(grepl("tema_head\\(\\)", app_codigo)) == 1L)
# app.R does not rely on shinyapps' autoload: it source()s each file of R/
# (T15 and local runs source app.R directly). 2026-11-19: the branch passed
# test_autocarga_shiny and still failed to start in T15 ("could not find
# function hd_bs_theme").
fuente <- grep('^\\s*source\\("R/tema_registro\\.R"\\)', app)
primer_uso <- grep("hd_bs_theme\\(\\)|hd_bs_tema\\(\\)|hd_bs_dependencias\\(|tema_head\\(\\)", sub("#.*$", "", app))
ok("app.R source()s R/tema_registro.R before its first hd_bs_tema() / hd_bs_dependencias() / tema_head()",
   length(fuente) == 1L && length(primer_uso) > 0L && fuente < min(primer_uso))
cab <- htmltools::renderTags(tema$tema_head())$head
ok("tema_head(): the tokens and the attribute go in <head>, with the default theme",
   grepl("hd_temas.css?v=", cab, fixed = TRUE) &&
     grepl(sprintf(",D='%s',", tema$HD_TEMA_OMISION), cab, fixed = TRUE) &&
     grepl("h.setAttribute('data-hd-tema',t);", cab, fixed = TRUE))
ok("the generated CSS puts the default theme on :root",
   any(grepl(sprintf('^:root, \\[data-hd-tema="%s"\\] \\{$', tema$HD_TEMA_OMISION), leer("www/hd_temas.css"))))

# ── 8. Clásico's legacy tokens (--hd-leg-<rol>-<hex>) ───────────────────────
# A migration (stage 4) may add legacy tokens, but only by removing at least
# as many hand-written colours: raise .TOPE_LEGADO and lower .TRINQUETE in
# the same commit. Their sum never grows. Then the legacy only shrinks.
.TOPE_LEGADO   <- 223L   # T136: the Reporte's currencies by moneda-k, 7 legacy tokens no longer used, -7; stage 4: cashflow_preview.css (70 -> 0) +22, pasivos_table_styles.R (39 -> 4) +13; TEMA-P1: pasivos' dead CSS gone, -13; treasury_map_module.R (76 -> 4) +37; bancos_module.R (62 -> 11) +18; cashflow_export_module.R (203 -> 0) +18, its tags to etq-* -2; ui_components.R Calendario (-125) +36, Notas (-35) +9; the rest (-64) +9; reporte_module.R (157 -> 0) +31; hdtable.css palette and bubble (23 -> 12) +18; the rest (12 -> 0) +5; requisiciones.css (28 -> 0) +1; email_service.R (79 -> 0) +9; settings_policies.R (20 -> 0) +8; app.R (99 -> 0) +2; pagos_audit_viewer_module.R (7 -> 0) +1; TEMA 5b (26 -> 0) +3; TEMA 6-2 Pasivos, Calendario, Proveedores (10 -> 0) +1; TEMA 6-1 tiers_module.R (34 -> 0) +7; TEMA 6-3 Actividad, its PDF and the sticky bar (21 -> 0) +1; TEMA 6-9 the limit warning's text by aviso-texto (aviso-texto-f59e0b) +1; the account mails readable (the Coordinador): 3 legacy tokens no longer used, -3
.TOTAL_INICIAL <- 1338L   # sum(.TRINQUETE) + .TOPE_LEGADO on e2d3882 + TEMA stage 1
leg <- tema$.HD_LEGADO
ok(sprintf("legacy tokens: %d (ratchet %d)", length(leg), .TOPE_LEGADO), length(leg) <= .TOPE_LEGADO)
ok(sprintf("hand-written + legacy never grows: %d <= %d", sum(.TRINQUETE) + .TOPE_LEGADO, .TOTAL_INICIAL),
   sum(.TRINQUETE) + .TOPE_LEGADO <= .TOTAL_INICIAL)
# A legacy token points to a theme role or to a common (etq-*), never to the
# palette. A colour token holds the hex in its name; a shadow token, a shadow
# with that colour and the hash of its value.
legado_valido <- function(leg) vapply(names(leg), function(n) {
  p <- tema$tema_legado_partes(n)
  !is.null(p) && p$rol %in% c(roles[[1]], names(tema$.HD_COMUNES)) &&
    # A tint (p<N>): 1..99, a colour role that is #rrggbb in every theme.
    (is.null(p$pct) || (p$pct >= 1L && p$pct <= 99L && !p$rol %in% tema$HD_ROLES_SOMBRA &&
       all(vapply(names(tema$HD_TEMAS), function(t)
         grepl("^#[0-9A-Fa-f]{6}$", c(tema$.HD_COMUNES, tema$HD_TEMAS[[t]]$tokens)[[p$rol]] %||% ""), logical(1))))) &&
    (if (p$rol %in% tema$HD_ROLES_SOMBRA)
       tema$.tema_sombra_con_color(leg[[n]], p$hex) && identical(p$hash, tema$tema_hash_sombra(leg[[n]]))
     else is.null(p$hash) && identical(toupper(leg[[n]]), p$hex))
}, logical(1))
ok("every legacy token is <rol>-<hex> of a real role or common; a colour holds that hex, a shadow role a shadow with that colour",
   all(legado_valido(leg)))
ok("legacy check: a common with another hex fails, the palette fails, a common with its hex passes",
   !legado_valido(list(`etq-a-texto-c62828` = "#B42318")) &&
     !legado_valido(stats::setNames(list("#123456"), paste0(names(tema$.HD_PALETA)[1], "-123456"))) &&
     legado_valido(list(`etq-a-texto-c62828` = "#C62828")))
ok("www/hd_clasico_legado.css is what scripts/generar_temas_css.R generates",
   identical(sin_fin(leer("www/hd_clasico_legado.css")), sin_fin(tema$tema_legado_css())))
ok("tema_head() links the legacy file too",
   grepl("hd_clasico_legado.css?v=", cab, fixed = TRUE))

# The mechanism, on a registry copy with one legacy token.
prueba <- new.env(); sys.source("R/tema_registro.R", envir = prueba)
s1 <- "0 4px 20px rgba(0, 0, 0, 0.45)"; s2 <- "0 2px 6px rgba(0,0,0,0.06)"
n1 <- paste0("sombra-000000-", tema$tema_hash_sombra(s1)); n2 <- paste0("sombra-000000-", tema$tema_hash_sombra(s2))
prueba$.HD_LEGADO <- stats::setNames(list("#0D1B2A", s1, s2), c("texto-2-0d1b2a", n1, n2))
ok("legacy shadows: two shadows of one colour get two names (hash), spaces and case do not matter",
   n1 != n2 && identical(tema$tema_hash_sombra(s1), tema$tema_hash_sombra("0 4PX 20px  rgba(0,0,0,0.45)")))
ok("legacy shadows: name parts read back (rol, hex, hash); a colour has no hash",
   identical(tema$tema_legado_partes(n1)[c("rol", "hex")], list(rol = "sombra", hex = "#000000")) &&
     identical(tema$tema_legado_partes(n1)$hash, tema$tema_hash_sombra(s1)) &&
     identical(tema$tema_legado_partes("texto-2-0d1b2a"), list(rol = "texto-2", hex = "#0D1B2A", hash = NULL, pct = NULL)))
ok("legacy shadows: the whole shadow is kept and must use the colour in its name",
   prueba$.tema_sombra_con_color(s1, "#000000") && !prueba$.tema_sombra_con_color(s1, "#1E3A5F") &&
     identical(prueba$tema_color(paste0("leg-", n1), "clasico"), s1) &&
     identical(prueba$tema_color(paste0("leg-", n2), "marca"), prueba$tema_color("sombra", "marca")))
ok("tema_mezcla(): rgba like color-mix over transparent; flattened onto a background with `sobre`; leg-* too",
   identical(tema$tema_mezcla("provision", 25, "clasico"), "rgba(124, 58, 237, 0.25)") &&
     identical(tema$tema_mezcla("provision", 100, "clasico", sobre = "#FFFFFF"), "#7C3AED") &&
     identical(tema$tema_mezcla("provision", 0, "clasico", sobre = "#FFFFFF"), "#FFFFFF") &&
     identical(prueba$tema_mezcla("leg-texto-2-0d1b2a", 50, "clasico"), "rgba(13, 27, 42, 0.5)"))
css_leg <- paste(prueba$tema_legado_css(), collapse = "\n")
ok("legacy: Clásico gets today's hex, Marca gets the role (R side)",
   identical(prueba$tema_color("leg-texto-2-0d1b2a", "clasico"), "#0D1B2A") &&
     identical(prueba$tema_color("leg-texto-2-0d1b2a", "marca"), prueba$tema_color("texto-2", "marca")))
ok("legacy: the CSS sends every theme to the role and Clásico (and :root by default) to the hex",
   grepl("--hd-leg-texto-2-0d1b2a: var(--hd-texto-2);", css_leg, fixed = TRUE) &&
     grepl("--hd-leg-texto-2-0d1b2a: #0D1B2A;", css_leg, fixed = TRUE) &&
     grepl('[data-hd-tema="clasico"], :root:not([data-hd-tema]) {', css_leg, fixed = TRUE))
ok("retiring: var(--hd-leg-ROL-hex) -> var(--hd-ROL), \"leg-ROL-hex\" -> \"ROL\", nothing else",
   identical(tema$tema_legado_retirar(c(
       ".x { color: var(--hd-leg-texto-2-0d1b2a); border: 1px solid var(--hd-borde); }",
       "style = \"background:var(--hd-leg-encabezado-1e3a5f)\"",
       "tema_color(\"leg-peligro-texto-b91c1c\", tema)",
       "box-shadow: var(--hd-leg-sombra-000000-3fa2c1); x <- tema_color('leg-foco-4a88c7-0a1b2c')",
       "color: #0d1b2a; /* leg-texto-0d1b2a in a comment, unquoted */",
       ".y { background: var(--hd-leg-provision-p15-e0cffc); } tema_color(\"leg-acento-p8-fff7ed\", t)")),
     c(".x { color: var(--hd-texto-2); border: 1px solid var(--hd-borde); }",
       "style = \"background:var(--hd-encabezado)\"",
       "tema_color(\"peligro-texto\", tema)",
       "box-shadow: var(--hd-sombra); x <- tema_color('foco')",
       "color: #0d1b2a; /* leg-texto-0d1b2a in a comment, unquoted */",
       ".y { background: color-mix(in srgb, var(--hd-provision) 15%, var(--hd-superficie)); } tema_color(\"acento-p8\", t)")))
# Tints (p<N>), on a copy of the registry with three of them.
tinte <- new.env(); sys.source("R/tema_registro.R", envir = tinte)
tinte$.HD_LEGADO <- list(`provision-p15-e0cffc` = "#E0CFFC", `acento-p8-fff7ed` = "#FFF7ED", `texto-2-0d1b2a` = "#0D1B2A")
sup_m <- tinte$tema_color("superficie", "marca")
css_t <- paste(tinte$tema_legado_css(), collapse = "\n")
ok("tint: name parts read back with its pct; a tint with a shadow hash is malformed",
   identical(tinte$tema_legado_partes("provision-p15-e0cffc"), list(rol = "provision", hex = "#E0CFFC", hash = NULL, pct = 15L)) &&
     is.null(tinte$tema_legado_partes("sombra-p10-000000-3fa2c1")) &&
     identical(tinte$tema_legado_partes("texto-2-0d1b2a")$rol, "texto-2"))
ok("tint: Clásico gets today's hex; Marca the role at N % over its surface (R side, flattened)",
   identical(tinte$tema_color("leg-provision-p15-e0cffc", "clasico"), "#E0CFFC") &&
     identical(tinte$tema_color("leg-provision-p15-e0cffc", "marca"),
               tinte$tema_mezcla("provision", 15, "marca", sobre = sup_m)) &&
     identical(tinte$tema_color("leg-acento-p8-fff7ed", "marca"), tinte$tema_mezcla("acento", 8, "marca", sobre = sup_m)) &&
     identical(tinte$tema_color("leg-texto-2-0d1b2a", "marca"), tinte$tema_color("texto-2", "marca")))
ok("tint: the CSS sends other themes to color-mix(role N%, surface) and Clásico to the hex",
   grepl("--hd-leg-provision-p15-e0cffc: color-mix(in srgb, var(--hd-provision) 15%, var(--hd-superficie));", css_t, fixed = TRUE) &&
     grepl("--hd-leg-provision-p15-e0cffc: #E0CFFC;", css_t, fixed = TRUE) &&
     grepl("--hd-leg-texto-2-0d1b2a: var(--hd-texto-2);", css_t, fixed = TRUE))
ok("tint: tema_color(\"<rol>-p<N>\") after retiring = the same colour Marca had; unknown or non-colour roles still fail",
   identical(tinte$tema_color("provision-p15", "marca"), tinte$tema_color("leg-provision-p15-e0cffc", "marca")) &&
     inherits(tryCatch(tinte$tema_color("noexiste-p15", "marca"), error = function(e) e), "error") &&
     inherits(tryCatch(tinte$tema_color("sombra-p15", "marca"), error = function(e) e), "error"))
ok("tint check: pct out of range, a shadow role, a wrong hex all fail; a good one passes",
   legado_valido(list(`provision-p15-e0cffc` = "#E0CFFC")) &&
     !legado_valido(list(`provision-p15-e0cffd` = "#E0CFFC")) &&
     !legado_valido(list(`sombra-p15-000000` = "0 1px 2px rgba(0,0,0,0.1)")) &&
     !legado_valido(list(`provision-p100-e0cffc` = "#E0CFFC")) && !legado_valido(list(`provision-p0-e0cffc` = "#E0CFFC")))
sesion <- function(valor) list(userData = list(hd_tema = function() valor))
ok("tema_de_sesion(): the session's theme; the default with no session, no value or an unknown one",
   identical(tema$tema_de_sesion(NULL), tema$HD_TEMA_OMISION) &&
     identical(tema$tema_de_sesion(sesion("marca")), "marca") &&
     identical(tema$tema_de_sesion(sesion("oscuro")), tema$HD_TEMA_OMISION) &&
     identical(tema$tema_de_sesion(sesion(NULL)), tema$HD_TEMA_OMISION) &&
     identical(tema$tema_de_sesion(list(userData = list())), tema$HD_TEMA_OMISION))
ok("the retiring script exists and uses tema_legado_retirar()",
   file.exists("scripts/retirar_legado_clasico.R") &&
     any(grepl("tema_legado_retirar(", leer("scripts/retirar_legado_clasico.R"), fixed = TRUE)))

# ── 9. The Bootstrap bridge (www/hd_tema_bootstrap.css, TEMA stage 2) ───────
# Clásico keeps flatly: no rule of the bridge reaches it, EXCEPT the common
# block of TEMA7 (.HD_PUENTE_COMUN): the page's colour on <body> and a 3:1
# edge on fields and quiet buttons. What a theme without a bridge may get is
# the explicit list below, written here on purpose: adding a rule to the
# common block does not widen it, this test has to be changed too.
con_puente <- names(tema$HD_TEMAS)[vapply(tema$HD_TEMAS, function(x) isTRUE(x$puente), logical(1))]
ok("every theme says whether it has a bridge; Clásico has none",
   all(vapply(tema$HD_TEMAS, function(x) is.logical(x$puente) && length(x$puente) == 1L && !is.na(x$puente), logical(1))) &&
     identical(tema$HD_TEMAS$clasico$puente, FALSE) && length(con_puente) > 0L)
ok("tema_head() links the bridge, after the tokens it points at",
   grepl("hd_tema_bootstrap.css?v=", cab, fixed = TRUE) &&
     regexpr("hd_temas.css?v=", cab, fixed = TRUE) < regexpr("hd_tema_bootstrap.css?v=", cab, fixed = TRUE))
ok("www/hd_tema_bootstrap.css is what scripts/generar_temas_css.R generates",
   identical(sin_fin(leer("www/hd_tema_bootstrap.css")), sin_fin(tema$tema_puente_css())))
puente <- leer("www/hd_tema_bootstrap.css")
puente_txt <- paste(puente, collapse = "\n")
puente_txt <- gsub("(?s)/\\*.*?\\*/", "", puente_txt, perl = TRUE)   # comments span lines
selectores <- trimws(unlist(strsplit(unlist(regmatches(puente_txt, gregexpr("(?<=^|\\})[^{}]+(?=\\{)", puente_txt, perl = TRUE))), ",(?![^()]*\\))", perl = TRUE)))   # TEMA7: not the commas inside :where(...)
selectores <- selectores[nzchar(selectores)]
raices <- sprintf('html[data-hd-tema="%s"]', names(tema$HD_TEMAS))
ok(sprintf("bridge: all %d selectors start with html[data-hd-tema=\"<a theme>\"]", length(selectores)),
   length(selectores) > 50L &&
     all(vapply(selectores, function(s) any(vapply(raices, function(r)   # one root at a time: substr() only recycles to s
       startsWith(s, r) && (nchar(s) == nchar(r) || substr(s, nchar(r) + 1L, nchar(r) + 1L) == " "), logical(1))),
                logical(1))))
# TEMA7: the only (selector after the root, declaration) a theme without a
# bridge may get. Anything else under Clásico fails.
.SIN_PUENTE_PERMITIDO <- list(
  list(sel = "body", decl = "background-color: var(--hd-fondo)"),
  list(sel = ":where(.form-control, .form-select, .form-check-input, .selectize-control .selectize-input)",
       decl = "border-color: var(--hd-borde-control)"),
  list(sel = c(".btn-secondary", tema$.HD_BTN_DEFAULT_SEL, ".btn-outline-secondary", ".btn-outline-default"),
       decl = "--bs-btn-border-color: var(--hd-borde-control)"))
reglas_de <- function(txt) {   # list(sel = selectors, decl = declarations) per rule
  m <- regmatches(txt, gregexpr("[^{}]+\\{[^{}]*\\}", txt, perl = TRUE))[[1]]
  lapply(m, function(r) {
    p <- strsplit(r, "{", fixed = TRUE)[[1]]
    list(sel = trimws(strsplit(p[1], ",(?![^()]*\\))", perl = TRUE)[[1]]),
         decl = trimws(Filter(function(x) nzchar(trimws(x)), strsplit(sub("\\}\\s*$", "", p[2]), ";", fixed = TRUE)[[1]])))
  })
}
sin_puente_mal <- function(txt) {   # rules that reach a theme without a bridge and are not on the list
  malas <- character(0)
  for (t in setdiff(names(tema$HD_TEMAS), con_puente)) {
    raiz <- sprintf('html[data-hd-tema="%s"]', t)
    for (r in reglas_de(txt)) {
      if (!any(grepl(raiz, r$sel, fixed = TRUE))) next
      resto <- trimws(substring(r$sel, nchar(raiz) + 1L))
      permitida <- any(vapply(.SIN_PUENTE_PERMITIDO, function(a)
        all(startsWith(r$sel, raiz)) && setequal(resto, a$sel) && all(r$decl %in% a$decl), logical(1)))
      if (!permitida) malas <- c(malas, paste(t, paste(resto, collapse = ", "), paste(r$decl, collapse = "; ")))
    }
  }
  malas
}
malas <- sin_puente_mal(puente_txt)
ok("bridge: a theme without a bridge (Clásico) gets only the common block's page and control edges",
   length(malas) == 0L || { message("  not allowed: ", paste(malas, collapse = " | ")); FALSE })
ok("bridge: the common block reaches Clásico (page, fields, quiet buttons)",
   all(vapply(.SIN_PUENTE_PERMITIDO, function(a) grepl(paste0('html[data-hd-tema="clasico"] ', a$sel[1]), puente_txt, fixed = TRUE),
              logical(1))))
# Mutants: a Marca token or another property slipped into the common block
# must fail the check above.
con_mutante <- function(extra) {
  m <- new.env(); for (n in ls(tema, all.names = TRUE)) assign(n, get(n, tema), envir = m)
  m$.HD_PUENTE_COMUN <- c(m$.HD_PUENTE_COMUN, list(extra))
  environment(m$tema_puente_css) <- m
  gsub("(?s)/\\*.*?\\*/", "", paste(m$tema_puente_css(), collapse = "\n"), perl = TRUE)
}
ok("bridge: the check catches a Marca token slipped into the common block (mutants)",
   length(sin_puente_mal(con_mutante(list(sel = "", decl = c(`--bs-body-bg` = "{superficie}"))))) > 0L &&
     length(sin_puente_mal(con_mutante(list(sel = "body", decl = c(color = "{texto}"))))) > 0L &&
     length(sin_puente_mal(con_mutante(list(sel = ".btn-primary", decl = c(`--bs-btn-border-color` = "{borde-control}"))))) > 0L)
plantillas <- unlist(lapply(c(tema$.tema_puente_bloques(), tema$.HD_PUENTE_COMUN), function(b) unname(b$decl)))
fijas <- gsub("\\{[^}]+\\}", "", plantillas)
ok("bridge: no colour written by hand in a template (only {rol}, {rgb:rol}, {rgba:rol:a})",
   length(plantillas) > 100L && cuenta(fijas, RE_HEX) == 0L && cuenta(fijas, RE_FUN) == 0L)
ok("bridge: every var(--hd-*) of the generated file is a role or a común",
   all(sub("^var\\(--hd-", "", unlist(regmatches(puente, gregexpr("var\\(--hd-[a-zA-Z0-9-]+", puente)))) %in%
         c(names(tema$.HD_COMUNES), roles[[1]])))
ok("bridge: each *-rgb triplet is its role's hex in that theme",
   all(vapply(con_puente, function(t) {
     tk <- tema$tema_tokens(t)
     trip <- function(r) paste(strtoi(substring(tk[[r]], c(2, 4, 6), c(3, 5, 7)), 16L), collapse = ", ")
     # Only this theme's block (two themes may share a value: Navidad's danger is Marca's).
     css <- tema$tema_puente_css()
     ini <- match(paste0("/* ", t, " */"), css)
     fin <- c(which(grepl("^/\\* [a-z]+ \\*/$", css) & seq_along(css) > ini), length(css) + 1L)[1] - 1L
     blq <- css[ini:fin]
     identical(sum(grepl(paste0("--bs-primary-rgb: ", trip("primario"), ";"), blq, fixed = TRUE)), 1L) &&
       identical(sum(grepl(paste0("--bs-danger-rgb: ", trip("peligro"), ";"), blq, fixed = TRUE)), 1L)
   }, logical(1))))
ok("bridge: a bad template stops the generator (unknown role, non-hex role, bad form)",
   inherits(tryCatch(tema$.tema_puente_valor("{no-existe}", "marca"), error = function(e) e), "error") &&
     inherits(tryCatch(tema$.tema_puente_valor("{rgb:sombra}", "marca"), error = function(e) e), "error") &&
     inherits(tryCatch(tema$.tema_puente_valor("{hsl:primario}", "marca"), error = function(e) e), "error") &&
     identical(tema$.tema_puente_valor("{borde} {rgba:primario:0.5}", "marca"), "var(--hd-borde) rgba(19, 33, 58, 0.5)"))
# A container with data-bs-theme="dark" redefines --bs-* inside it, out of
# the bridge's reach.
bs_dark <- unlist(lapply(c("app.R", list.files("R", pattern = "\\.R$", recursive = TRUE, full.names = TRUE)),
                         function(f) if (any(grepl("data-bs-theme", sub("#.*$", "", leer(f)), fixed = TRUE))) f))
ok("no data-bs-theme in app.R or R/ (it would hide the bridge)",
   length(bs_dark) == 0L || { message("  in: ", paste(bs_dark, collapse = ", ")); FALSE })
# Contrast of what the bridge paints, in every theme that has it: a button's
# text on its fill and on its hover fill (Bootstrap's 15 % mix where the
# theme has no hover role), an outline button's colour on the surface, and an
# alert's text on its soft fill.
mezclar <- function(hex, pct, con) {   # color-mix(in srgb, hex pct%, con)
  v <- strtoi(substring(hex, c(2, 4, 6), c(3, 5, 7)), 16L) * pct / 100 + (if (con == "white") 255 else 0) * (100 - pct) / 100
  sprintf("#%02X%02X%02X", as.integer(round(v[1])), as.integer(round(v[2])), as.integer(round(v[3])))
}
b <- tema$.HD_PUENTE_BOTONES
for (t in con_puente) {
  tk <- tema$tema_tokens(t)
  for (i in seq_along(b$clase)) {
    f <- tk[[b$fondo[i]]]; x <- tk[[b$texto[i]]]
    h <- if (is.na(b$hover[i])) mezclar(f, 85, b$mezcla[i]) else tk[[b$hover[i]]]
    a <- if (is.na(b$hover[i])) mezclar(f, 80, b$mezcla[i]) else h
    for (par in list(c("fill", f), c("hover", h), c("active", a))) {
      r <- contraste(x, par[2])
      ok(sprintf("[%s] .btn-%s: %s on %s = %.2f >= 4.5", t, b$clase[i], b$texto[i], par[1], r), r >= 4.5)
    }
    r <- contraste(tk[[b$contorno[i]]], tk[["superficie"]])
    ok(sprintf("[%s] .btn-outline-%s: %s on superficie = %.2f >= 4.5", t, b$clase[i], b$contorno[i], r), r >= 4.5)
  }
  for (p in list(c("primario", "primario-suave"), c("exito-texto", "exito-suave"), c("peligro-texto", "peligro-suave"),
                 c("aviso-texto", "aviso-suave"), c("info", "info-suave"), c("enlace", "fondo"), c("texto-2", "fondo"),
                 c("primario", "superficie"), c("texto", "hover"),
                 # TEMA 6-8: .bg-secondary (white on texto-2), .badge.bg-light and the light /
                 # secondary alerts (texto-2 / texto on superficie-2).
                 c("texto-inverso", "texto-2"), c("texto-2", "superficie-2"), c("texto", "superficie-2"))) {
    r <- contraste(tk[[p[1]]], tk[[p[2]]])
    ok(sprintf("[%s] bridge %s on %s = %.2f >= 4.5", t, p[1], p[2], r), r >= 4.5)
  }
}

# TEMA 2b · the quiet button (.btn-secondary / .btn-default and their
# outlines): its text on its fill at rest, hover and active, read from the
# bridge's own blocks (change a role there and this follows). A transparent
# fill is checked on the page (fondo) and on a card (superficie).
rol_de <- function(tpl) { m <- regmatches(tpl, regexec("^\\{([a-z0-9-]+)\\}$", tpl))[[1]]; if (length(m)) m[2] else NA_character_ }
tranquilos <- Filter(function(bk) any(grepl("btn-(outline-)?secondary", bk$sel)), tema$.HD_PUENTE_BS)
ok(sprintf("bridge: the quiet button has its two blocks (secondary/default and their outlines): %d", length(tranquilos)),
   length(tranquilos) == 2L)
for (t in con_puente) {
  tk <- tema$tema_tokens(t)
  for (bk in tranquilos) {
    for (estado in c("", "hover-", "active-")) {
      tx <- rol_de(bk$decl[[paste0("--bs-btn-", estado, "color")]])
      bg <- bk$decl[[paste0("--bs-btn-", estado, "bg")]]
      fondos <- if (identical(bg, "transparent")) c("fondo", "superficie") else rol_de(bg)
      for (fd in fondos) {
        r <- contraste(tk[[tx]], tk[[fd]])
        ok(sprintf("[%s] %s %s: %s on %s = %.2f >= 4.5", t, bk$sel[1], if (nzchar(estado)) sub("-$", "", estado) else "rest", tx, fd, r),
           !is.na(tx) && !is.na(fd) && r >= 4.5)
      }
    }
  }
}
# The top bar: its text on its fill, in every theme (Clásico's is flatly's).
for (t in names(tema$HD_TEMAS)) {
  tk <- tema$tema_tokens(t)
  r <- contraste(tk[["barra-texto"]], tk[["barra-fondo"]])
  ok(sprintf("[%s] the top bar: barra-texto on barra-fondo = %.2f >= 4.5", t, r), r >= 4.5)
}
# The fragile point: the bridge beats bslib's .btn-default only by repeating
# its :not() chain, and paints the bar only through --bslib-navbar-light-bg.
# Both are read from the CSS bslib compiles today: if bslib changes either,
# this fails instead of the bridge falling behind in silence.
bs_css <- tryCatch({
  deps <- bslib::bs_theme_dependencies(tema$hd_bs_theme())
  d <- deps[[which(vapply(deps, function(x) x$name, "") == "bootstrap")[1]]]
  paste(readLines(file.path(d$src$file, d$stylesheet)[1], warn = FALSE), collapse = "\n")
}, error = function(e) { message("  ERROR compiling bslib: ", conditionMessage(e)); "" })
ok("bslib still writes .btn-default's selector as .HD_BTN_DEFAULT_SEL (the :not() chain the bridge repeats)",
   grepl(paste0(".btn-secondary,", tema$.HD_BTN_DEFAULT_SEL, "{"), bs_css, fixed = TRUE))
ok("bslib still paints the bar with var(--bslib-navbar-light-bg), and flatly sets it on .navbar",
   grepl(":where(.navbar){background-color:var(--bslib-navbar-light-bg)}", bs_css, fixed = TRUE) &&
     grepl(".navbar{--bslib-navbar-light-bg:", bs_css, fixed = TRUE))
ok("the generated bridge sets the bar's --bslib-navbar-light-bg to barra-fondo under each theme with a bridge",
   all(vapply(con_puente, function(t) grepl(paste0("html\\[data-hd-tema=\"", t, "\"\\] \\.navbar \\{[^}]*--bslib-navbar-light-bg: var\\(--hd-barra-fondo\\);"),
                                              puente_txt), logical(1))))
ok("the generated bridge carries the whole chain under each theme with a bridge",
   all(vapply(con_puente, function(t) grepl(paste0("html[data-hd-tema=\"", t, "\"] ", tema$.HD_BTN_DEFAULT_SEL),
                                              puente_txt, fixed = TRUE), logical(1))))

# ── Token sheets linked twice (TEMA stage 4, hdtable.css; E2's review) ──────
# hd_table_deps() links hd_temas.css and hd_clasico_legado.css itself, so a
# table renders on a page without tema_head(); in the app they are linked
# twice. Harmless only if (1) both links are the same URL (one download, same
# order) and (2) no other sheet defines --hd-* on :root or [data-hd-tema]: one
# linked between tema_head() and the first table would be silently overridden
# by the repeated copy. Other sheets use their own class (.hd-marca).
motor <- new.env()
for (f in c("R/i18n.R", "R/tema_registro.R", "R/hd_table.R")) sys.source(f, envir = motor)
hojas_tokens <- function(x) {
  h <- unlist(regmatches(x, gregexpr('href="(hd_temas|hd_clasico_legado)\\.css\\?v=[^"]*"', x, perl = TRUE)))
  sort(unique(h))
}
de_tema  <- hojas_tokens(as.character(htmltools::renderTags(motor$tema_head())$head))
de_motor <- hojas_tokens(as.character(htmltools::renderTags(motor$hd_table_deps())$head))
ok(sprintf("hd_table_deps() links the token sheets with the same URLs as tema_head() (%s)", paste(de_motor, collapse = " ")),
   length(de_tema) == 2L && identical(de_tema, de_motor))
raiz_hd <- function(f) {
  x <- paste(leer(f), collapse = "\n")
  x <- gsub("(?s)/\\*.*?\\*/", "", x, perl = TRUE)
  b <- regmatches(x, gregexpr("([^{}]+)\\{([^{}]*)\\}", x, perl = TRUE))[[1]]
  any(vapply(b, function(r) {
    # The rule must land on the root element itself: a selector part that
    # ends in :root / [data-hd-tema...] (TEMA 6-10: html[data-hd-tema="marca"]
    # .hd-marca targets the .hd-marca elements, not the root).
    partes <- trimws(strsplit(sub("\\{.*", "", r), ",", fixed = TRUE)[[1]])
    any(grepl("(:root|\\[data-hd-tema[^]]*\\])$", partes, perl = TRUE)) &&
      grepl("--hd-[a-zA-Z0-9-]+\\s*:", sub("^[^{]*\\{", "", r), perl = TRUE)
  }, logical(1)))
}
generadas <- c("www/hd_temas.css", "www/hd_clasico_legado.css", "www/hd_tema_bootstrap.css")
otras <- Filter(raiz_hd, setdiff(list.files("www", "\\.css$", recursive = TRUE, full.names = TRUE), generadas))
ok(sprintf("no other sheet defines --hd-* on :root or [data-hd-tema] (%s)", paste(otras, collapse = ", ")),
   length(otras) == 0L)
ok("the :root check sees a generated sheet (it is not blind)", raiz_hd("www/hd_temas.css"))

# ── The access pages' tokens (TEMA stage 4, app.R; integrador's conditions) ──
# HopDesk's brand before anyone is known: common tokens (one value in every
# theme), frozen at today's hex; the sign-in page and the activation page load
# them with tema_head() (the app's ui, with its own, comes only after sign-in).
.ACCESO_HOY <- list(`acceso-fondo` = "#07090D", `acceso-tarjeta` = "#0C1520", `acceso-tarjeta-2` = "#0B1420", `acceso-campo` = "#0F1B29", `acceso-campo-foco` = "#122030", `acceso-campo-texto` = "#2A3D52", `acceso-oro` = "#B49444", `acceso-oro-hover` = "#CBA84E", `acceso-texto` = "#D8E4F0", `acceso-texto-foco` = "#E8F0FA", `acceso-texto-2` = "#7A99B8", `acceso-lead` = "#9FB6CC", `acceso-etiqueta` = "#3D5878", `acceso-etiqueta-2` = "#6B8299", `acceso-nota` = "#51708D", `acceso-lema` = "#283F58", `acceso-pie` = "#1B2E40", `acceso-error` = "#E8837A",
  `acceso-sombra` = "0 40px 100px rgba(0,0,0,0.72), 0 0 0 1px rgba(180,148,68,0.05)",
  # The loading overlay (www/overlay_init.js), TEMA stage 5b.
  `acceso-carga-fondo` = "#F8F6F1", `acceso-carga-oro` = "#B8963E", `acceso-carga-oro-claro` = "#D4AF55", `acceso-carga-lema` = "#A09070", `acceso-carga-texto` = "#3A3630", `acceso-carga-texto-2` = "#9A8E7E", `acceso-carga-riel` = "#E4DDD0", `acceso-carga-pct` = "#B0A090")
ok("acceso-*: all of them are common tokens, none a theme role (one value in every theme)",
   all(names(.ACCESO_HOY) %in% names(tema$.HD_COMUNES)) &&
     !any(grepl("^acceso-", unlist(lapply(tema$HD_TEMAS, function(t) names(t$tokens))))) &&
     setequal(grep("^acceso-", names(tema$.HD_COMUNES), value = TRUE), names(.ACCESO_HOY)))
ok("acceso-*: each value is today's (frozen)",
   identical(lapply(names(.ACCESO_HOY), function(n) toupper(tema$.HD_COMUNES[[n]])), lapply(.ACCESO_HOY, toupper) |> unname()))
app_txt <- leer("app.R")
entre <- function(desde, hasta) { i <- grep(desde, app_txt)[1]; j <- i - 1L + grep(hasta, app_txt[i:length(app_txt)])[1]; app_txt[i:j] }
ok("the sign-in page (secure_app's tags_top) links hd_temas.css, where acceso-* live",
   any(grepl("href = paste0(\"hd_temas.css?v=\", HD_TEMAS_CSS_VERSION)", entre("tags_top = tagList\\(", "head_auth = "), fixed = TRUE)))

# Today's column in a period matrix (Pasivos, hd_table destacar) stands out
# in every theme (Luis, 2026-12-21): a solid title in primario with
# primario-texto (a pair .PARES checks at 4.5) and the column framed.
local({ uc <- paste(leer("R/ui_components.R"), collapse = "\n")
  ok("today's column (hdt-destacar): solid title in primario / primario-texto, framed column, bold amounts",
     grepl("table\\.hdt-tabla th\\.hdt-destacar \\{[^}]*background: var\\(--hd-primario\\) !important; color: var\\(--hd-primario-texto\\) !important", uc) &&
       grepl("table\\.hdt-tabla td\\.hdt-destacar \\{[^}]*inset 2px 0 0 var\\(--hd-primario\\), inset -2px 0 0 var\\(--hd-primario\\)[^}]*font-weight: 700", uc))
})
# tema_pintar() with a character above U+FFFF before a {{rol}} (an emoji in
# a mail's title): every marker still resolves (2026-12-21).
ok("tema_pintar(): an emoji (above U+FFFF) before the markers does not cut them",
   local({ x <- paste0(intToUtf8(127881), " {{superficie-2}} {{acento@20}}")
     r <- tryCatch(tema$tema_pintar(x, "marca"), error = function(e) NULL)
     !is.null(r) && !grepl("{{", r, fixed = TRUE) && startsWith(r, intToUtf8(127881)) }))
ok("the activation / forgot / reset page (.invite_page_shell) links hd_temas.css, where acceso-* live",
   any(grepl("href = paste0(\"hd_temas.css?v=\", HD_TEMAS_CSS_VERSION)", entre("^\\.invite_page_shell <- function", "^}"), fixed = TRUE)))

# ── The client's theme (TEMA stage 5) ───────────────────────────────────────
# The browser only ever applies a theme of the registry: the head script's
# closed list is HD_TEMAS's names, and anything else is the default.
js <- tema$.tema_js()
lista_js <- regmatches(js, regexpr("var L=\\[[^]]*\\]", js))
ok("the head script's closed list is exactly the registry's themes",
   length(lista_js) == 1L &&
     setequal(strsplit(gsub("var L=\\[|\\]|'", "", lista_js), ",")[[1]], names(tema$HD_TEMAS)))
ok("the head script falls back to the default for anything not in the list, and stores per client",
   grepl("function ok(t){return L.indexOf(t)>=0?t:D;}", js, fixed = TRUE) &&
     grepl("'hd-tema:'+m.cliente", js, fixed = TRUE) && grepl("addCustomMessageHandler('hdTema'", js, fixed = TRUE))
# TEMA 6-6: a tier's colour is data, and its badge (white text) mixes it with
# the theme's encabezado (nivel_fondo()). Every tier reads at 4.5:1 in every
# theme, and no badge paints the bare tier colour.
reg_niv <- new.env(); sys.source("R/tier_registry.R", envir = reg_niv)
for (tt in names(tema$HD_TEMAS)) {
  textos <- unique(c(tema$tema_color("barra-texto", tt), tema$tema_color("texto-inverso", tt)))
  r <- vapply(names(reg_niv$TIER_REGISTRY), function(n) {
    f <- tema$nivel_fondo_hex(reg_niv$nivel_color(n), tt, reg_niv$.NIVEL_MEZCLA)
    min(vapply(textos, function(x) tema$tema_contraste(x, f), numeric(1))) }, numeric(1))
  ok(sprintf("%s: every tier badge reads at 4.5:1 with its colour at %d%% (lowest %s %.2f)",
             tt, reg_niv$.NIVEL_MEZCLA, names(which.min(r)), min(r)), min(r) >= 4.5)
}
ok("nivel_fondo() is a color-mix of the tier colour with the theme's encabezado",
   identical(reg_niv$nivel_fondo("#6610f2"), sprintf("color-mix(in srgb, #6610f2 %d%%, var(--hd-encabezado))", reg_niv$.NIVEL_MEZCLA)))
insignias <- c(grep("tier_color", leer("app.R"), value = TRUE, fixed = TRUE),
               grep(".tier_color(", leer("R/tiers_module.R"), value = TRUE, fixed = TRUE))
insignias <- insignias[!grepl("<-\\s*(nivel_color|function)", insignias)]
ok(sprintf("every tier badge paints nivel_fondo(), never the bare tier colour (%d uses)", length(insignias)),
   length(insignias) >= 5L && all(grepl("nivel_fondo(", insignias, fixed = TRUE)))

ok("every theme says whether it is offered (ofrecer TRUE/FALSE); the default one is",
   all(vapply(tema$HD_TEMAS, function(t) is.logical(t$ofrecer) && length(t$ofrecer) == 1L && !is.na(t$ofrecer), logical(1))) &&
     isTRUE(tema$HD_TEMAS[[tema$HD_TEMA_OMISION]]$ofrecer))
# A theme other than Clásico (whose legacy tokens keep today's look) may be
# offered to clients only once NO file of the app paints a hand-written
# colour (TEMA 6-5: every file, not a short list of "client screens": T6-0
# found client screens that list missed). Those would stay in Clásico under
# it. The only colours allowed to stay are DATA, declared here one by one
# with their reason: each keeps its count in .TRINQUETE, and is never a look.
.DATOS <- c(
  "R/tier_registry.R"             = "each tier's identity colour (its badge), the same in every theme",
  "R/requisiciones_persistence.R" = "a folder's default colour; the user picks the others",
  "R/treasury_map_module.R"       = "vis.js's transparent #00000000 (no colour at all)")
ok("every data file is in the ratchet with its count, and says why",
   all(names(.DATOS) %in% names(.TRINQUETE)) && all(nzchar(trimws(.DATOS))) && all(file.exists(names(.DATOS))))
ok("a data file holds nothing but its data: its count is what it is today, never more",
   all(vapply(names(.DATOS), colores_a_mano, integer(1)) <= .TRINQUETE[names(.DATOS)]))
quedan <- vapply(setdiff(archivos, c(names(.EXENTOS), names(.DATOS))), colores_a_mano, integer(1))
quedan <- quedan[quedan > 0L]
ofrecidos <- setdiff(names(tema$HD_TEMAS)[vapply(tema$HD_TEMAS, function(t) isTRUE(t$ofrecer), logical(1))], "clasico")
cat(sprintf("      | hand-written colours left outside data: %d (%s)\n", sum(quedan),
            if (length(quedan)) paste(sprintf("%s %d", names(quedan), quedan), collapse = ", ") else "none"))
ok(sprintf("a theme is offered to clients only with 0 hand-written colours in the whole app but data (%d left; offered: %s)",
           sum(quedan), if (length(ofrecidos)) paste(ofrecidos, collapse = ", ") else "none"),
   !length(ofrecidos) || sum(quedan) == 0L)
# A seasonal theme (temporada) is offered only in its window; staff see it always.
.ofrec_en <- function(hoy) names(tema$HD_TEMAS)[vapply(names(tema$HD_TEMAS), function(n)
  isTRUE(tema$HD_TEMAS[[n]]$ofrecer) && tema$tema_en_temporada(n, hoy), logical(1))]
ok("temas_ofrecidos(): clients get the offered ones in season, staff every theme",
   all(vapply(as.Date(c("2026-07-01", "2026-12-24", "2027-01-06", "2027-01-07")), function(h)
     setequal(tema$temas_ofrecidos(FALSE, h), .ofrec_en(h)), logical(1))) &&
     setequal(tema$temas_ofrecidos(TRUE), names(tema$HD_TEMAS)))

# The loading overlay shows before the client's theme arrives: HopDesk's own
# colours only (acceso-*), never a theme role that would change under Marca.
ov <- unique(unlist(regmatches(leer("www/overlay_init.js"), gregexpr("var\\(--hd-[a-z0-9-]+\\)", leer("www/overlay_init.js")))))
ok(sprintf("www/overlay_init.js paints only acceso-* tokens (%d)", length(ov)),
   length(ov) >= 8L && all(grepl("^var\\(--hd-acceso-", ov)))

# ── TEMA 6-11: «Cliente: …» on the .tiers-header band ──────────────────────
# The context switcher (Usuarios' header_badge) sits on the dark band
# (ui_components.R .tiers-header: oscuro-fondo -> oscuro-borde, text
# oscuro-texto). It inherits the band's text dimmed (opacity-75), its icon is
# oscuro-texto-2 and its button btn-outline-light: no fixed colour, and every
# piece readable in every theme.
src_tiers <- paste(leer("R/tiers_module.R"), collapse = "\n")
ini_badge <- regexpr("output$header_badge <- renderUI(", src_tiers, fixed = TRUE)
badge_src <- if (ini_badge > 0L) {
  resto <- substring(src_tiers, ini_badge + 1L)
  fin   <- regexpr("\n    output\\$", resto, perl = TRUE)
  substring(src_tiers, ini_badge, ini_badge + if (fin > 0L) fin else nchar(resto))
} else ""
ok("tiers header_badge: no fixed colour and no legacy texto/acento token in the context switcher",
   nzchar(badge_src) && cuenta(badge_src, RE_HEX) + cuenta(badge_src, RE_FUN) == 0L &&
     !grepl("--hd-leg-(texto|acento)", badge_src) && !grepl("btn-outline-secondary", badge_src, fixed = TRUE))
ok("tiers header_badge: the text inherits the band (opacity-75), icon oscuro-texto-2, button for a dark ground",
   grepl("class = \"opacity-75\"", badge_src, fixed = TRUE) &&
     grepl("var(--hd-oscuro-texto-2)", badge_src, fixed = TRUE) &&
     grepl("btn-outline-light", badge_src, fixed = TRUE))
es_json <- jsonlite::fromJSON("www/i18n/es.json"); en_json <- jsonlite::fromJSON("www/i18n/en.json")
ok("tiers header_badge: «Cliente:» and «Cambiar» come from the dictionary, in es and en",
   !grepl("\"Cliente: \"|\" Cambiar\"", badge_src) &&
     all(vapply(c("niveles.ctx.cliente", "niveles.ctx.cambiar"), function(k)
       grepl(sprintf("tr(\"%s\")", k), badge_src, fixed = TRUE) &&
         nzchar(es_json[[k]] %||% "") && nzchar(en_json[[k]] %||% ""), logical(1))))
# The band's colours per theme: Clásico paints its legacy hex, every other
# theme the role (hd_clasico_legado.css).
.mezcla_hex <- function(a, b, p) {
  ca <- strtoi(substring(a, c(2, 4, 6), c(3, 5, 7)), 16L); cb <- strtoi(substring(b, c(2, 4, 6), c(3, 5, 7)), 16L)
  paste0("#", paste(sprintf("%02X", round(ca * p + cb * (1 - p))), collapse = ""))
}
.banda <- function(t, leg_nombre) {
  p <- tema$tema_legado_partes(leg_nombre)
  if (identical(t, "clasico")) p$hex else c(tema$.HD_COMUNES, tema$HD_TEMAS[[t]]$tokens)[[p$rol]]
}
banda_ok <- vapply(names(tema$HD_TEMAS), function(t) {
  tk     <- c(tema$.HD_COMUNES, tema$HD_TEMAS[[t]]$tokens)
  fondos <- c(.banda(t, "oscuro-fondo-0d1b3e"), .banda(t, "oscuro-borde-1b3d7a"))
  texto  <- .banda(t, "oscuro-texto-ffffff")
  boton  <- if (isTRUE(tema$HD_TEMAS[[t]]$puente)) tk[["barra-texto"]] else "#ECF0F1"   # flatly's light (measured in Chrome, T6-11)
  all(vapply(fondos, function(f)
    tema$tema_contraste(.mezcla_hex(texto, f, 0.75), f) >= 4.5 &&
      tema$tema_contraste(tk[["oscuro-texto-2"]], f) >= 3 &&
      tema$tema_contraste(boton, f) >= 4.5, logical(1)))
}, logical(1))
ok(sprintf("tiers header_badge readable on the band in every theme (text 4.5, icon 3, button 4.5): %s",
           paste(names(banda_ok), ifelse(banda_ok, "ok", "NO"), collapse = ", ")), all(banda_ok))

# ── T6-12: TODAY in Flujo › Calendario ──────────────────────────────────────
# R/ui_components.R: the today tile sets --cal-hoy / --cal-hoy-texto from
# theme roles (Cobros primario / primario-texto, Pagos modo-pago /
# texto-inverso); a ring in --cal-hoy (kept on hover and on urgent days) and
# the number in a filled pill, weight 800. No fixed colour in the piece, and
# readable in every theme. (The day itself, the user's: test_t612_calendario_hoy.)
uic <- leer("R/ui_components.R")
hoy_css <- paste(uic[grepl("cal-tile--today", uic, fixed = TRUE) |
                       grepl("--cal-hoy", uic, fixed = TRUE)], collapse = "\n")
ini_pill <- grep(".cal-tile.cal-tile--today .cal-daynum {", uic, fixed = TRUE)
pill_css <- if (length(ini_pill) == 1L) paste(uic[ini_pill:(ini_pill + 3L)], collapse = "\n") else ""
ok("calendar today: no fixed colour; --cal-hoy and --cal-hoy-texto only from theme roles",
   nzchar(hoy_css) && cuenta(paste(hoy_css, pill_css), RE_HEX) + cuenta(paste(hoy_css, pill_css), RE_FUN) == 0L &&
     all(grepl("^var\\(--hd-[a-z0-9-]+\\)$", trimws(unlist(regmatches(hoy_css,
       gregexpr("(?<=--cal-hoy:|--cal-hoy-texto:)[^;]+", hoy_css, perl = TRUE)))))))
ok("calendar today: a ring in --cal-hoy (also on hover) and the number in a filled pill, bold 800",
   grepl(".cal-tile.cal-tile--today, .cal-tile.cal-tile--today:hover { box-shadow: 0 0 0 2px var(--cal-hoy);", hoy_css, fixed = TRUE) &&
     grepl("background: var(--cal-hoy); color: var(--cal-hoy-texto);", pill_css, fixed = TRUE) &&
     grepl("font-weight: 800", pill_css, fixed = TRUE) &&
     # after every weekend / themed number rule, so it is the one that paints
     ini_pill > max(grep("cal-tile--weekend .cal-daynum", uic, fixed = TRUE)))
hoy_ok <- vapply(names(tema$HD_TEMAS), function(t) {
  tk <- c(tema$.HD_COMUNES, tema$HD_TEMAS[[t]]$tokens)
  pares <- list(c(tk[["primario"]], tk[["primario-texto"]]), c(tk[["modo-pago"]], tk[["texto-inverso"]]))
  fondos <- c(tk[["superficie"]], tk[["hover"]], tk[["superficie-2"]])
  all(vapply(pares, function(p) tema$tema_contraste(p[2], p[1]) >= 4.5 &&
               all(vapply(c(fondos, if (identical(p[1], tk[["modo-pago"]])) tk[["modo-pago-suave"]]),
                          function(f) tema$tema_contraste(p[1], f) >= 3, logical(1))), logical(1)))
}, logical(1))
ok(sprintf("calendar today readable in every theme (pill text 4.5, ring 3 on the tile's grounds): %s",
           paste(names(hoy_ok), ifelse(hoy_ok, "ok", "NO"), collapse = ", ")), all(hoy_ok))

cat(sprintf("\n=== %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
