# =============================================================================
# R/tema_registro.R
# HopDesk's design engine (TEMA): the one place that says what the app looks
# like. Approved design: hopdesk_coord/tablas/reportes/TEMA_paso0.md.
#
# Two layers of CSS custom properties, all named --hd-*:
#   paleta   the brand's constants (navy, ink, paper, gold...). The same in
#            every theme; www/hd_marca.css defines the same values under
#            .hd-marca and tests/test_temas_guardian.R keeps them equal.
#   roles    what a colour is FOR (fondo, primario, peligro...). Each theme
#            gives every role its value; screens use roles, never hex.
#   comunes  roles that are the same in every theme (tags A/B/C are a product
#            rule; type and spacing scales).
#
# www/hd_temas.css is GENERATED from this file by scripts/generar_temas_css.R
# and committed; nothing writes www/ at run time. The CSS puts the default
# theme on :root, so a page with no data-hd-tema attribute (or a script that
# never ran) still gets it, and the other themes on [data-hd-tema="..."].
# Emails, Word, Excel, PDF and SVG take resolved hex from tema_tokens(),
# because Gmail and Word do not understand var().
#
# Themes:
#   clasico  the bright-blue look the app has today (bslib flatly, #0A58CA).
#            Bootstrap keeps painting its own components with flatly (the
#            bridge in www/hd_tema_bootstrap.css applies under marca only).
#            Each role holds the most used hand-written value of its group
#            (TEMA_inventario.md §3), so moving a screen from hex to roles
#            keeps its look under Clásico.
#   marca    Panorama's look (navy + Fraunces), the official one. Default
#            only once Luis switches it on (TEMA stage 5).
#
# Loaded by shinyapps.io in alphabetical order before app.R (rule 29): only
# literal data and function definitions up here, no calls into other files.
# =============================================================================

HD_TEMA_OMISION <- "clasico"

# Bumped with every change to the generated file (browser cache on shinyapps.io).
HD_TEMAS_CSS_VERSION <- 35L

# ── Paleta (same in every theme) ─────────────────────────────────────────────
.HD_PALETA <- list(
  marino        = "#13213A",
  tinta         = "#1A2233",
  pizarra       = "#3B4558",
  gris          = "#5A6474",
  niebla        = "#B7C2D4",
  linea         = "#E3E8F0",
  papel         = "#F7F6F2",
  crema         = "#F3F1EA",
  blanco        = "#FFFFFF",
  oro           = "#C9AE6E",
  `oro-osc`     = "#B0924F",
  `oro-claro`   = "#E4CF9B",
  `oro-velo`    = "rgba(201, 174, 110, 0.14)",
  `ambar-bg`    = "#F7E9E1", `ambar-bd`  = "#E8CBBB", `ambar-tag`  = "#F0D6C8", `ambar-fg`  = "#9A4524",
  `salvia-bg`   = "#E2EEEF", `salvia-bd` = "#C6DDDF", `salvia-tag` = "#D0E5E7", `salvia-fg` = "#1E5B63",
  `lila-bg`     = "#F3E8EE", `lila-bd`   = "#E6CFDC", `lila-tag`   = "#EBD8E3", `lila-fg`   = "#6B3358",
  `olivo-bg`    = "#EEF0E2", `olivo-bd`  = "#DADFC6", `olivo-tag`  = "#E2E6CF", `olivo-fg`  = "#56602F",
  sube          = "#E6A383",
  `sube-tinta`  = "#2A0F04",   # text on sube (Panorama's strong badge and urgent tag); TEMA 6-5
  baja          = "#A9C3D6",
  # The weekly mails' own tones (R/avisos_correos.R, CORREO_COLORES): Marca's,
  # used only there (the week's chart, the sand and review boxes, the lines).
  lino          = "#EDEBE4", `lino-bd`   = "#E4E1D8", `lino-riel`  = "#ECE9E1",
  arena         = "#EFE6D2", `arena-fg`  = "#6B5320", `arena-osc`  = "#E6D6AC",
  `niebla-osc`  = "#9AA6BA", `ambar-osc` = "#7C3519", bruma        = "#D7DCE5",
  `pizarra-clara` = "#5B6A86", `marino-claro` = "#2A3A58",
  serif         = "'Fraunces', Georgia, 'Times New Roman', serif",
  sans          = "'Lato', system-ui, -apple-system, 'Segoe UI', sans-serif"
)

# ── Comunes (roles with one value in every theme) ────────────────────────────
.HD_COMUNES <- list(
  # Tags A (red), B (orange), C (yellow): pill text / pill / row (Luis'
  # rule; the same values as www/hdtable.css and HD_ETIQUETAS today).
  `etq-a-texto` = "#B42318", `etq-a-pastilla` = "#FFE1DE", `etq-a-fila` = "#FFF0F0",
  `etq-b-texto` = "#B54708", `etq-b-pastilla` = "#FFE8D1", `etq-b-fila` = "#FFF3E6",
  `etq-c-texto` = "#8A6100", `etq-c-pastilla` = "#FFF1B8", `etq-c-fila` = "#FFFBE6",
  # The access pages (sign-in, activation, forgot/reset password, app.R):
  # HopDesk's own brand, shown before anyone is known, so ONE value in every
  # theme -- today's (TEMA stage 4, app.R). The guardian freezes them.
  `acceso-fondo` = "#07090D", `acceso-tarjeta` = "#0C1520", `acceso-tarjeta-2` = "#0B1420",
  `acceso-campo` = "#0F1B29", `acceso-campo-foco` = "#122030", `acceso-campo-texto` = "#2A3D52",
  `acceso-oro` = "#B49444", `acceso-oro-hover` = "#CBA84E", `acceso-texto` = "#D8E4F0",
  `acceso-texto-foco` = "#E8F0FA", `acceso-texto-2` = "#7A99B8", `acceso-lead` = "#9FB6CC",
  `acceso-etiqueta` = "#3D5878", `acceso-etiqueta-2` = "#6B8299", `acceso-nota` = "#51708D",
  `acceso-lema` = "#283F58", `acceso-pie` = "#1B2E40", `acceso-error` = "#E8837A",
  `acceso-sombra` = "0 40px 100px rgba(0,0,0,0.72), 0 0 0 1px rgba(180,148,68,0.05)",
  # The loading overlay (www/overlay_init.js), between sign-in and the app:
  # HopDesk's cream and gold, the same in every theme (it shows before the
  # client's theme has arrived), frozen at today's hex like the rest of acceso-*.
  `acceso-carga-fondo` = "#F8F6F1", `acceso-carga-oro` = "#B8963E", `acceso-carga-oro-claro` = "#D4AF55",
  `acceso-carga-lema` = "#A09070", `acceso-carga-texto` = "#3A3630", `acceso-carga-texto-2` = "#9A8E7E",
  `acceso-carga-riel` = "#E4DDD0", `acceso-carga-pct` = "#B0A090",
  # Type scale: absorbs today's 46 font sizes (TEMA_inventario.md §5).
  `txt-xs` = "11px", `txt-sm` = "12px", `txt-md` = "13px",
  `txt-base` = "14px", `txt-lg` = "16px", `txt-xl` = "20px",
  `esp-1` = "4px", `esp-2` = "8px", `esp-3` = "12px",
  `esp-4` = "16px", `esp-5` = "24px", `esp-6` = "32px",
  pildora = "999px"
)

# ── Temas (every theme gives every role a value) ─────────────────────────────
.HD_LATO <- "Lato, -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, 'Helvetica Neue', Arial, sans-serif"

HD_TEMAS <- list(
  clasico = list(
    nombre = "comun.tema.clasico",
    ofrecer = TRUE,   # a client may choose it (TEMA stage 5; see temas_ofrecidos())
    puente = FALSE,   # Bootstrap keeps flatly's colours: Clásico is today's look
    tokens = list(
      # Values: the most used of each group, TEMA_inventario.md §3 (n).
      # TEMA7: the page a shade under the white cards and tables (was #FFFFFF,
      # 1.00: everything one piece); 1.07 with the cards' border and shadow.
      fondo              = "#F5F7FA",
      superficie         = "#FFFFFF",   # 137
      `superficie-2`     = "#F5F8FC",
      borde              = "#E5E7EB",   # 34
      `borde-fuerte`     = "#CCCCCC",   # 30
      # TEMA7: the edge of what you type in or press (fields, quiet buttons,
      # the table's tools): >= 3:1 on the card, the page and the band (3.58 / 3.33 / 3.16).
      # Flatly's were #DEE2E6 (1.30) and #95A5A6 (2.56).
      `borde-control`    = "#7F8897",
      `tabla-encabezado` = "#EEF1F6",   # TEMA7: the table header's band (1.13 on the rows; it was white)
      cebra              = "#FAFBFD",   # TEMA7: every other row, barely (1.04)
      texto              = "#374151",   # 16
      `texto-2`          = "#5B6270",   # TEMA7: >= 4.5 on the new page and band (#6B7280 gave 4.43 / 4.27)
      `texto-tenue`      = "#5F6673",   # TEMA7: >= 4.5 on every surface, selection included (was #9CA3AF, 2.4)
      `texto-inverso`    = "#FFFFFF",
      primario           = "#0A58CA",   # 54, bslib's primary
      `primario-hover`   = "#094BAC",   # Bootstrap's 15% shade of it
      `primario-texto`   = "#FFFFFF",
      `primario-suave`   = "#E8F0FE",
      acento             = "#B49444",   # 50, login and account emails
      `acento-texto`     = "#8B6914",
      enlace             = "#0A58CA",
      `barra-fondo`      = "#0A58CA",   # the navbar flatly paints today
      `barra-texto`      = "#FFFFFF",
      `barra-activa`     = "#FFFFFF",   # the open section's name in the bar (= barra-texto here)
      emblema            = "#FFFFFF",   # the Rosa on the bar: gold does not read on the bright blue
      `menu-acento`      = "#0A58CA",   # the ☰ menu's active item: its bar and a 14 % veil (Clásico's blue)
      adorno             = "#B49444",   # a seasonal theme's ornament (www/hd_temporada.css); hidden here
      `adorno-contenido` = "none",      # the ornament's CSS content: none (no box at all) in every theme without a season
      `adorno-fondo`     = "#0A58CA",   # a seasonal illustration's own ground (Panorama's band); = barra-fondo here, unused
      `adorno-fondo-2`   = "#0A58CA",
      encabezado         = "#1E3A5F",   # 46, document and table headers (COBROS)
      `encabezado-texto` = "#FFFFFF",
      `encabezado-hover` = "#2A5080",
      `encabezado-borde` = "#163050",
      `pago-encabezado`  = "#3A1E5F",   # the Flujo's PAGOS header
      # A small dark surface: Flujo neto / Posición acumulada rows, Día 0, login.
      `oscuro-fondo`     = "#162D4A",
      `oscuro-fondo-2`   = "#112338",
      `oscuro-borde`     = "#0E1E30",
      `oscuro-texto`     = "#E8EEF5",
      `oscuro-texto-2`   = "#B0C4DE",
      `oscuro-exito`     = "#3FB950",   # positive / negative on the dark band (Bancos)
      `oscuro-peligro`   = "#F85149",
      # Fill (stripes, icons) and text are separate: a fill colour need not
      # read as text (TEMA_e4_mapas.md P8).
      exito              = "#198754", `exito-suave`   = "#D1E7DD", `exito-texto`   = "#065F46",
      aviso              = "#F59E0B", `aviso-suave`   = "#FFF3CD", `aviso-texto`   = "#856404",
      `aviso-fuerte`     = "#D97706",   # due today to the day after (Pasivos)
      peligro            = "#DC2626", `peligro-suave` = "#FEE2E2", `peligro-texto` = "#B91C1C",
      info               = "#0A58CA", `info-suave`    = "#E8F0FE",
      cobro              = "#1F5FD1",   # the table engine's (--hdt-cobro)
      pago               = "#15804A",   # the table engine's (--hdt-pago)
      # The Calendario's Pagos mode (Cobros is primario): today's brown.
      `modo-pago`        = "#7B4F2E",
      `modo-pago-suave`  = "#F5EDE6",
      `modo-pago-borde`  = "#EBD9CE",
      `modo-pago-dato`   = "#D4A98C",
      provision          = "#7C3AED",   # 8
      # A currency's colour by its place in the client's order (T136,
      # moneda_color() in R/monedas.R): the base, the 2nd, the 3rd, any other.
      # Clásico keeps the colours Bancos and the Calendario showed for networks
      # (MXN terracota, USD blue, EUR indigo, the other grey): the Coordinador's
      # call, 2026-12-02. moneda-1 is below AA today (3.98), listed in the guardian.
      `moneda-1`         = "#C0674A",
      `moneda-2`         = "#185FA5",
      `moneda-3`         = "#3C3489",
      `moneda-otra`      = "#5F5E5A",
      # Icons (Luis, 2026-12-21: «íconos de color, con emoción, no emojis»):
      # a vivid set, the same in every theme, for an icon's circle in a mail
      # and for Font Awesome icons in the app. White on each >= 4.5.
      `icono-violeta`    = "#6D28D9",
      `icono-verde`      = "#15803D",
      `icono-azul`       = "#1D4ED8",
      `icono-ambar`      = "#B45309",
      `icono-rojo`       = "#DC2626",
      `icono-oro`        = "#A16207",
      `icono-turquesa`   = "#0F766E",
      `icono-texto`      = "#FFFFFF",
      seleccion          = "#D8E5FF",   # the table engine's (--hdt-sel)
      hover              = "#F0F4FF",   # the table engine's (--hdt-hover)
      `fuente-titulos` = .HD_LATO,
      `fuente-texto`   = .HD_LATO,
      `radio-sm`       = "0.25rem",
      `radio-md`       = "0.375rem",
      radio            = "0.5rem",
      sombra           = "0 0.5rem 1rem rgba(0, 0, 0, 0.15)",
      `sombra-flotante` = "0 0.5rem 1rem rgba(0, 0, 0, 0.15)",   # TEMA7: what floats (Clima bubble, the collapsed menu, dropdowns); here the same as sombra
      foco             = "0 0 0 0.25rem rgba(10, 88, 202, 0.25)",
      `foco-color`     = "#0A58CA"   # a focus outline or border (foco is a whole shadow)
    )
  ),
  marca = list(
    nombre = "comun.tema.marca",
    # TEMA 6-6: offered to clients (Luis, 2026-12-02, after seeing it on a
    # test client). The guardian keeps an offered theme free of hand-written
    # colours in client files. The default (HD_TEMA_OMISION) stays Clasico.
    ofrecer = TRUE,
    puente = TRUE,    # www/hd_tema_bootstrap.css maps Bootstrap onto these roles
    tokens = list(
      # TEMA7: three levels -- the page a shade darker and warmer than the
      # paper (#F7F6F2 was 1.08 against the white cards: one piece), the
      # cards and tables white, the table header in a band of its own.
      fondo              = "#EEECE5",
      superficie         = "#FFFFFF",
      `superficie-2`     = "#F3F1EA",   # crema
      borde              = "#CFC8B6",   # TEMA7: a card's edge you can see (1.67; #D9D4C6 was 1.48)
      `borde-fuerte`     = "#B7C2D4",   # niebla
      # TEMA7: the edge of what you type in or press (fields, quiet buttons,
      # the table's tools): >= 3:1 on the card, the page and the band.
      `borde-control`    = "#7D8798",
      `tabla-encabezado` = "#F1EEE6",   # TEMA7: the table header's band (1.16 on the rows; it was white)
      cebra              = "#FBFAF7",   # TEMA7: every other row, barely (1.04)
      texto              = "#1A2233",   # tinta
      `texto-2`          = "#5A6474",   # gris
      `texto-tenue`      = "#5A6782",   # TEMA7: >= 4.5 on the darker page too (#5F6D87 fell to 4.41 there)
      `texto-inverso`    = "#FFFFFF",
      primario           = "#13213A",   # marino
      `primario-hover`   = "#24365A",
      `primario-texto`   = "#FFFFFF",
      `primario-suave`   = "#E3E8F0",   # linea
      acento             = "#C9AE6E",   # oro: decoration and focus, never text
      `acento-texto`     = "#8A6D2C",   # gold that reads as text
      enlace             = "#1E5B63",
      `barra-fondo`      = "#13213A",
      `barra-texto`      = "#FFFFFF",
      `barra-activa`     = "#FFFFFF",   # the open section's name in the bar
      emblema            = "#C9AE6E",   # the Rosa on the navy bar: gold on navy
      `menu-acento`      = "#C9AE6E",   # the ☰ menu's active item: its bar and a 14 % veil (Marca's gold)
      adorno             = "#C9AE6E",   # a seasonal theme's ornament; hidden here
      `adorno-contenido` = "none",
      `adorno-fondo`     = "#13213A",   # = barra-fondo here, unused
      `adorno-fondo-2`   = "#13213A",
      encabezado         = "#13213A",
      `encabezado-texto` = "#FFFFFF",
      `encabezado-hover` = "#24365A",
      `encabezado-borde` = "#0B1527",
      `pago-encabezado`  = "#6B3358",   # lila-fg
      `oscuro-fondo`     = "#13213A",
      `oscuro-fondo-2`   = "#0E192C",
      `oscuro-borde`     = "#24365A",
      `oscuro-texto`     = "#F3F1EA",
      `oscuro-texto-2`   = "#B7C2D4",
      `oscuro-exito`     = "#9CCBA8",
      `oscuro-peligro`   = "#E6A383",   # Panorama's warm signal on the navy bar
      exito              = "#2F6B4F", `exito-suave`   = "#E3EFE8", `exito-texto`   = "#2F6B4F",
      aviso              = "#C08A3E", `aviso-suave`   = "#F7E9E1", `aviso-texto`   = "#9A4524",
      `aviso-fuerte`     = "#9A4524",
      peligro            = "#B42318", `peligro-suave` = "#FDECEA", `peligro-texto` = "#B42318",
      info               = "#1E5B63", `info-suave`    = "#E2EEEF",
      cobro              = "#24508F",
      pago               = "#2F6B4F",
      # The Calendario's Pagos mode: Panorama's ambar (pago is green here, = exito).
      `modo-pago`        = "#9A4524",   # ambar-fg
      `modo-pago-suave`  = "#F7E9E1",   # ambar-bg
      `modo-pago-borde`  = "#E8CBBB",   # ambar-bd
      `modo-pago-dato`   = "#D9B19C",
      provision          = "#6B3358",   # lila-fg
      # Currencies by place (T136): warm base, blue 2nd, lila 3rd, grey (all >= 4.5).
      `moneda-1`         = "#9A4524",   # ambar-fg
      `moneda-2`         = "#24508F",   # cobro
      `moneda-3`         = "#6B3358",   # lila-fg
      `moneda-otra`      = "#5A6474",   # gris
      # Icons (Luis, 2026-12-21: «íconos de color, con emoción, no emojis»):
      # a vivid set, the same in every theme, for an icon's circle in a mail
      # and for Font Awesome icons in the app. White on each >= 4.5.
      `icono-violeta`    = "#6D28D9",
      `icono-verde`      = "#15803D",
      `icono-azul`       = "#1D4ED8",
      `icono-ambar`      = "#B45309",
      `icono-rojo`       = "#DC2626",
      `icono-oro`        = "#A16207",
      `icono-turquesa`   = "#0F766E",
      `icono-texto`      = "#FFFFFF",
      seleccion          = "#E3E8F0",
      hover              = "#EDF1F8",   # TEMA7: cool, so a hovered row is not the warm header band
      `fuente-titulos` = "'Fraunces', Georgia, 'Times New Roman', serif",
      `fuente-texto`   = "'Lato', system-ui, -apple-system, 'Segoe UI', sans-serif",
      `radio-sm`       = "12px",
      `radio-md`       = "18px",
      radio            = "24px",
      sombra           = "0 1px 3px rgba(19, 33, 58, 0.10)",   # TEMA7: one short level, no wide blur
      `sombra-flotante` = "0 1px 2px rgba(19, 33, 58, 0.06), 0 8px 24px rgba(19, 33, 58, 0.06)",   # TEMA7: the old wide shadow, only for what floats over the page (guardian, section 6c)
      foco             = "0 0 0 3px rgba(201, 174, 110, 0.55)",
      `foco-color`     = "#7A5F22"   # gold a 1-2 px outline can carry; TEMA7: >= 4.5 on the darker page (#8A6D2C fell to 4.13)
    ),
    # HDA F1: the brand roles in dark mode, for HopDesk Analytics (which has
    # a dark mode; HopDesk does not yet, F4). Only exported by
    # tema_tokens_json(); never written to www/. The navy lightened so it reads
    # on HDA's dark surfaces (>= 7:1 on #1A1A19), the gold unchanged.
    oscuro = list(
      primario           = "#8FA6CC",
      `primario-hover`   = "#A9BCDB",
      `primario-texto`   = "#0E192C",
      `primario-suave`   = "#1E2A40",
      acento             = "#C9AE6E"
    )
  ),
  # Navidad (2026-12-18): Marca for the holidays. A deeper navy, the brand's
  # gold, fir green for what goes well and a contained wine for provisions
  # and the Flujo's payments header; a fine ornament (the gold hairline under
  # the bar, a star by «HopDesk» and by the greeting, a fir sprig on Clima:
  # www/hd_temporada.css) that every other theme hides through adorno-contenido.
  # `temporada` (month-day, both days included; the window may cross the new
  # year) is when it applies: outside it the theme is not offered, a client
  # or user who chose it sees `respaldo`, and nobody needs to touch code in
  # January. `sobre`: during the window, whoever would see that theme without
  # having chosen it themselves (their client's, or the default) sees this
  # one; a user who picks Marca in «Mi tema» keeps Marca. Without `sobre`
  # the theme is only chosen, never put on anyone.
  navidad = list(
    nombre = "comun.tema.navidad",
    ofrecer = TRUE,
    puente = TRUE,
    temporada = list(desde = "12-20", hasta = "01-06", sobre = "marca", respaldo = "marca"),
    tokens = list(
      # Navidad 2 «Bosque y nieve», second pass (Luis, 2026-12-21): white
      # grounds and dark text everywhere; colour only in solid, intentional
      # accents -- deep red and bright gold as the luxury; pine and wood
      # back as intentional accents (Luis, third pass): links, the menu,
      # cobros, pagos, edges and controls. Visible edges, warm shadows.
      # Panorama's band keeps its pine night (adorno-fondo).
      fondo              = "#FAF4E8",   # warm ivory: its own, not Marca's stone
      superficie         = "#FFFFFF",
      `superficie-2`     = "#F6EEDF",
      borde              = "#DCC9A8",
      `borde-fuerte`     = "#BFA27A",
      `borde-control`    = "#7A5A3A",
      `tabla-encabezado` = "#F3E9D6",   # light and clean
      cebra              = "#FDF9F1",
      texto              = "#17140F",
      `texto-2`          = "#4F3A28",
      `texto-tenue`      = "#5E4632",
      `texto-inverso`    = "#FFFFFF",
      primario           = "#8E1520",   # deep Christmas red: buttons, the open tab
      `primario-hover`   = "#701019",
      `primario-texto`   = "#FFFFFF",
      `primario-suave`   = "#FBEAEB",
      acento             = "#D4A72C",   # bright gold
      `acento-texto`     = "#7A5A12",
      enlace             = "#1F5A3F",
      `barra-fondo`      = "#8E1520",   # deep red, with its gold edge
      `barra-texto`      = "#FFFFFF",
      `barra-activa`     = "#F6CF57",   # the open section's name in the bar: bright gold
      emblema            = "#F6CF57",
      `menu-acento`      = "#1F5A3F",
      adorno             = "#F6CF57",   # bright gold: the edge of the bar, the stars
      `adorno-contenido` = "\"\"",        # the ornament is drawn (content: "")
      `adorno-fondo`     = "#16402C",   # Panorama's band: the pine night Luis kept
      `adorno-fondo-2`   = "#1E5139",
      encabezado         = "#7A111B",   # solid deep red: Clima, the Cinta, dark headers
      `encabezado-texto` = "#FFFFFF",
      `encabezado-hover` = "#8E1520",
      `encabezado-borde` = "#5A0C14",
      `pago-encabezado`  = "#16402C",   # pine, in a dose
      `oscuro-fondo`     = "#7A111B",
      `oscuro-fondo-2`   = "#5A0C14",
      `oscuro-borde`     = "#5E0D15",
      `oscuro-texto`     = "#FFFFFF",
      `oscuro-texto-2`   = "#F6DDB0",
      `oscuro-exito`     = "#B5E3C2",
      `oscuro-peligro`   = "#FFC2B3",
      exito              = "#1F6B43", `exito-suave`   = "#E6F2EA", `exito-texto`   = "#1A5A38",
      aviso              = "#B7791F", `aviso-suave`   = "#FCF1DE", `aviso-texto`   = "#7F4410",
      `aviso-fuerte`     = "#7F4410",
      peligro            = "#B4161E", `peligro-suave` = "#FDECEC", `peligro-texto` = "#A3141B",
      info               = "#1F5A3F", `info-suave`    = "#E4EFE7",
      cobro              = "#1F5A3F",
      pago               = "#7A4A26",
      `modo-pago`        = "#7A4A26",
      `modo-pago-suave`  = "#FCF1DE",
      `modo-pago-borde`  = "#EED3A8",
      `modo-pago-dato`   = "#D9A96E",
      provision          = "#8E1520",
      `moneda-1`         = "#7A4A26",
      `moneda-2`         = "#1F5A3F",
      `moneda-3`         = "#8E1520",
      `moneda-otra`      = "#4F3A28",
      # Icons (Luis, 2026-12-21: «íconos de color, con emoción, no emojis»):
      # a vivid set, the same in every theme, for an icon's circle in a mail
      # and for Font Awesome icons in the app. White on each >= 4.5.
      `icono-violeta`    = "#6D28D9",
      `icono-verde`      = "#15803D",
      `icono-azul`       = "#1D4ED8",
      `icono-ambar`      = "#B45309",
      `icono-rojo`       = "#DC2626",
      `icono-oro`        = "#A16207",
      `icono-turquesa`   = "#0F766E",
      `icono-texto`      = "#FFFFFF",
      seleccion          = "#FCF3DC",   # a gold veil
      hover              = "#F7EEDC",
      `fuente-titulos` = "'Fraunces', Georgia, 'Times New Roman', serif",
      `fuente-texto`   = "'Lato', system-ui, -apple-system, 'Segoe UI', sans-serif",
      `radio-sm`       = "12px",
      `radio-md`       = "18px",
      radio            = "24px",
      sombra           = "0 1px 2px rgba(92, 61, 32, 0.12), 0 2px 6px rgba(92, 61, 32, 0.08)",
      `sombra-flotante` = "0 2px 4px rgba(92, 61, 32, 0.10), 0 10px 28px rgba(92, 61, 32, 0.12)",
      foco             = "0 0 0 3px rgba(212, 167, 44, 0.55)",
      `foco-color`     = "#7A5A12"
    )
  )
)

# ── Legado de Clásico ────────────────────────────────────────────────────────
# A screen moved from hex to roles (TEMA stage 4) unifies a colour with its
# role when they are close (ΔE <= 2). When today's colour is farther, the
# screen still uses the role, through a legacy token that keeps the exact
# value under Clásico only:
#     --hd-leg-<rol>-<hex>   e.g. --hd-leg-texto-0d1b2a
#     clasico -> #0D1B2A     every other theme -> var(--hd-texto)
# Usable in a .css, in an inline style = and from R (tema_color("leg-texto-
# 0d1b2a", tema) for Word, PDF and emails). Generated to
# www/hd_clasico_legado.css. When Clásico retires, scripts/
# retirar_legado_clasico.R turns every var(--hd-leg-ROL-hex) into
# var(--hd-ROL). The guardian ratchets the count. Entries: "<rol>-<hex>" =
# "#HEX" (the hex in the name, lower case, without #, is the value). For a
# shadow role (HD_ROLES_SOMBRA: a whole box-shadow, not a colour) the value
# is the whole shadow of today, the hex names its colour and a hash of the
# shadow (tema_hash_sombra()) tells apart two shadows of one colour:
#     `sombra-000000-<hash>` = "0 4px 20px rgba(0, 0, 0, 0.45)"
# A colour that today is a light tint of a role (no ΔE <= 2 mix exists)
# names the percentage: elsewhere it is the role at N % over the surface,
# not the solid role (TEMA_e4_mapas2 §v7):
#     --hd-leg-<rol>-p<N>-<hex>   e.g. --hd-leg-provision-p15-e0cffc
#     clasico -> #E0CFFC
#     every other theme -> color-mix(in srgb, var(--hd-provision) 15%, var(--hd-superficie))
# N is 1..99, colour roles only. From R, tema_color() gives it flattened
# (#RRGGBB), and also reads "<rol>-p<N>" without the legacy prefix, which
# is what the retiring script leaves in R code.
.HD_LEGADO <- list(
  `acento-00c4a7` = "#00C4A7",
  `acento-7c3aed` = "#7C3AED",
  `acento-c2185b` = "#C2185B",
  `acento-f97316` = "#F97316",
  `acento-p35-fed7aa` = "#FED7AA",
  `acento-p8-fff7ed` = "#FFF7ED",
  `acento-texto-6d28d9` = "#6D28D9",
  `aviso-e0a100` = "#E0A100",
  `aviso-e8b86a` = "#E8B86A",
  `aviso-f0a05a` = "#F0A05A",
  `aviso-fde047` = "#FDE047",
  `aviso-ffc107` = "#FFC107",
  `aviso-fuerte-b45309` = "#B45309",
  `aviso-fuerte-c05e0e` = "#C05E0E",
  `aviso-fuerte-e65100` = "#E65100",
  `aviso-fuerte-e67e22` = "#E67E22",
  `aviso-fuerte-fd7e14` = "#FD7E14",
  `aviso-fuerte-p14-fff3e0` = "#FFF3E0",
  `aviso-fuerte-p6-fff8f0` = "#FFF8F0",
  `aviso-p51-ffe58f` = "#FFE58F",
  `aviso-p7-fffdf0` = "#FFFDF0",
  `aviso-suave-fde68a` = "#FDE68A",
  `aviso-suave-fef9c3` = "#FEF9C3",
  `aviso-suave-fff4dc` = "#FFF4DC",
  `aviso-suave-fffaf0` = "#FFFAF0",
  `aviso-suave-fffbeb` = "#FFFBEB",
  `aviso-texto-664d03` = "#664D03",
  `aviso-texto-78350f` = "#78350F",
  `aviso-texto-7a3d00` = "#7A3D00",
  `aviso-texto-7a5c00` = "#7A5C00",
  `aviso-texto-854d0e` = "#854D0E",
  `aviso-texto-92400e` = "#92400E",
  `aviso-texto-997404` = "#997404",
  `aviso-texto-9a5600` = "#9A5600",
  `borde-d0dff7` = "#D0DFF7",
  `borde-d6e0f0` = "#D6E0F0",
  `borde-dce1ec` = "#DCE1EC",
  `borde-dce3ef` = "#DCE3EF",
  `borde-dddddd` = "#DDDDDD",
  `borde-dde4ed` = "#DDE4ED",
  `borde-dde4f0` = "#DDE4F0",
  `borde-dde7f7` = "#DDE7F7",
  `borde-dee2e6` = "#DEE2E6",
  `borde-e0e0e0` = "#E0E0E0",
  `borde-e4eaf4` = "#E4EAF4",
  `borde-e8ecf2` = "#E8ECF2",
  `borde-e8ecf4` = "#E8ECF4",
  `borde-eeeeee` = "#EEEEEE",
  `borde-f0f0f0` = "#F0F0F0",
  `borde-f3f4f6` = "#F3F4F6",
  `borde-fuerte-adb5bd` = "#ADB5BD",
  `borde-fuerte-b0c6de` = "#B0C6DE",
  `borde-fuerte-b8ccde` = "#B8CCDE",
  `borde-fuerte-c5d0e6` = "#C5D0E6",
  `borde-fuerte-cbd5e1` = "#CBD5E1",
  `borde-fuerte-d0d9ec` = "#D0D9EC",
  `borde-fuerte-d1d5db` = "#D1D5DB",
  `encabezado-07090d` = "#07090D",
  `encabezado-0d1b3e` = "#0D1B3E",
  `encabezado-163368` = "#163368",
  `encabezado-1a2e5a` = "#1A2E5A",
  `encabezado-1a3a6b` = "#1A3A6B",
  `encabezado-1b3d7a` = "#1B3D7A",
  `encabezado-borde-0f1e3d` = "#0F1E3D",
  `encabezado-borde-2a5298` = "#2A5298",
  `encabezado-hover-1e4080` = "#1E4080",
  `encabezado-hover-2563a8` = "#2563A8",
  `encabezado-hover-4a6fa5` = "#4A6FA5",
  `etq-a-fila-fff5f5` = "#FFF5F5",
  `etq-a-texto-c62828` = "#C62828",
  `etq-a-texto-p68-e57373` = "#E57373",
  `etq-b-fila-fff3ec` = "#FFF3EC",
  `etq-b-texto-bf360c` = "#BF360C",
  `etq-b-texto-e65100` = "#E65100",
  `etq-b-texto-p79-e8874a` = "#E8874A",
  `etq-c-fila-fffbf0` = "#FFFBF0",
  `etq-c-texto-f57f17` = "#F57F17",
  `etq-c-texto-p78-f0c040` = "#F0C040",
  `exito-047857` = "#047857",
  `exito-059669` = "#059669",
  `exito-0d9f8a` = "#0D9F8A",
  `exito-10b981` = "#10B981",
  `exito-16a34a` = "#16A34A",
  `exito-p46-a3d9b3` = "#A3D9B3",
  `exito-suave-6ee7b7` = "#6EE7B7",
  `exito-suave-d1fae5` = "#D1FAE5",
  `exito-suave-e7f6ee` = "#E7F6EE",
  `exito-suave-e9f7ef` = "#E9F7EF",
  `exito-texto-064e3b` = "#064E3B",
  `exito-texto-0f5132` = "#0F5132",
  `exito-texto-155724` = "#155724",
  `exito-texto-15804a` = "#15804A",
  `exito-texto-1a5c2e` = "#1A5C2E",
  `exito-texto-1b3a2a` = "#1B3A2A",
  `exito-texto-2d6a4f` = "#2D6A4F",
  `exito-texto-2e7d32` = "#2E7D32",
  `foco-4a88c7-21e45b` = "0 0 0 2px rgba(74,136,199,0.3)",
  `foco-color-1e3a5f` = "#1E3A5F",
  `foco-color-4a88c7` = "#4A88C7",
  `fondo-cdd3e0` = "#CDD3E0",   # the Reporte's screen ground (was borde-fuerte-cdd3e0)
  `hover-e8eef8` = "#E8EEF8",
  `hover-f0f4fa` = "#F0F4FA",
  `info-0dcaf0` = "#0DCAF0",
  `info-0ea5e9` = "#0EA5E9",
  `info-1565c0` = "#1565C0",
  `info-2456d6` = "#2456D6",
  `info-suave-e6edff` = "#E6EDFF",
  `info-suave-e8f4fd` = "#E8F4FD",
  `modo-pago-6a1b9a` = "#6A1B9A",
  `modo-pago-p19-ede0d6` = "#EDE0D6",
  `modo-pago-p20-f0e0d5` = "#F0E0D5",
  `modo-pago-p4-fdf8f5` = "#FDF8F5",
  `modo-pago-p7-fdf5ee` = "#FDF5EE",
  `oscuro-borde-1b3d7a` = "#1B3D7A",
  `oscuro-borde-1e2733` = "#1E2733",
  `oscuro-borde-2e4a6e` = "#2E4A6E",
  `oscuro-borde-3a5a80` = "#3A5A80",
  `oscuro-exito-6ee7a0` = "#6EE7A0",
  `oscuro-exito-6ee7c4` = "#6EE7C4",
  `oscuro-fondo-0d1117` = "#0D1117",
  `oscuro-fondo-0d1b3e` = "#0D1B3E",
  `oscuro-fondo-16213e` = "#16213E",
  `oscuro-fondo-1c2e42` = "#1C2E42",
  `oscuro-fondo-2-0d1e30` = "#0D1E30",
  `oscuro-fondo-2-1a1a2e` = "#1A1A2E",
  `oscuro-peligro-ff8080` = "#FF8080",
  `oscuro-peligro-ff8a8a` = "#FF8A8A",
  `oscuro-texto-2-484f58` = "#484F58",
  `oscuro-texto-2-6b8299` = "#6B8299",
  `oscuro-texto-2-7b9ab8` = "#7B9AB8",
  `oscuro-texto-2-7eb3f5` = "#7EB3F5",
  `oscuro-texto-2-8b949e` = "#8B949E",
  `oscuro-texto-2-a9bdd3` = "#A9BDD3",
  `oscuro-texto-c8d8ea` = "#C8D8EA",
  `oscuro-texto-ffffff` = "#FFFFFF",
  `pago-encabezado-8b3a0a` = "#8B3A0A",
  `peligro-9f1239` = "#9F1239",
  `peligro-be123c` = "#BE123C",
  `peligro-dc3545` = "#DC3545",
  `peligro-suave-fca5a5` = "#FCA5A5",
  `peligro-suave-fda4af` = "#FDA4AF",
  `peligro-suave-ffecec` = "#FFECEC",
  `peligro-texto-4c0519` = "#4C0519",
  `peligro-texto-7b1111` = "#7B1111",
  `peligro-texto-7f1d1d` = "#7F1D1D",
  `peligro-texto-881337` = "#881337",
  `peligro-texto-991b1b` = "#991B1B",
  `peligro-texto-c22b2b` = "#C22B2B",
  `peligro-texto-dc3545` = "#DC3545",
  `primario-0d6efd` = "#0D6EFD",
  `primario-1a6cc4` = "#1A6CC4",
  `primario-1d4ed8` = "#1D4ED8",
  `primario-2456d6` = "#2456D6",
  `primario-2563eb` = "#2563EB",
  `primario-6366f1` = "#6366F1",
  `primario-hover-0344a8` = "#0344A8",
  `primario-p42-9db8e8` = "#9DB8E8",
  `primario-suave-d6e4f0` = "#D6E4F0",
  `primario-suave-d8e6f5` = "#D8E6F5",
  `primario-suave-e6edff` = "#E6EDFF",
  `provision-6d28d9` = "#6D28D9",
  `provision-p12-f1e9ff` = "#F1E9FF",
  `provision-p8-f6f0ff` = "#F6F0FF",
  `sombra-000000-0351f6` = "0 -4px 10px rgba(0,0,0,.12)",
  `sombra-000000-0504d0` = "0 1px 4px rgba(0,0,0,.05)",
  `sombra-000000-0d67d2` = "0 2px 8px rgba(0,0,0,0.16)",
  `sombra-000000-12d688` = "0 2px 10px rgba(0,0,0,0.20)",
  `sombra-000000-17659d` = "0 2px 6px rgba(0,0,0,0.06)",
  `sombra-000000-44cce5` = "0 4px 20px rgba(0,0,0,0.45)",
  `sombra-000000-453bbb` = "0 4px 16px rgba(0,0,0,0.26)",
  `sombra-000000-8810b0` = "-4px 0 24px rgba(0,0,0,0.13)",
  `sombra-000000-b72920` = "0 6px 20px rgba(0,0,0,.18)",
  `sombra-000000-e70fe4` = "0 1px 4px rgba(0,0,0,.12)",
  `sombra-000000-e7d0fb` = "0 3px 10px rgba(0,0,0,0.10)",
  `sombra-0a2864-404c10` = "0 6px 24px rgba(10,40,100,0.13)",
  `sombra-2563eb-091a02` = "0 0 6px 3px rgba(37,99,235,0.75)",
  `sombra-7c3aed-bcc0b2` = "0 0 6px 3px rgba(124,58,237,0.75)",
  `superficie-2-e2e8f0` = "#E2E8F0",
  `superficie-2-e9ecef` = "#E9ECEF",
  `superficie-2-eef1f8` = "#EEF1F8",
  `superficie-2-f0f7ff` = "#F0F7FF",
  `superficie-2-f1f3f5` = "#F1F3F5",
  `superficie-2-f2f2f2` = "#F2F2F2",
  `superficie-2-f8f9ff` = "#F8F9FF",
  `superficie-f5f0e8` = "#F5F0E8",
  `texto-000000` = "#000000",
  `texto-07090d` = "#07090D",
  `texto-0d1b2a` = "#0D1B2A",
  `texto-0d2240` = "#0D2240",
  `texto-111827` = "#111827",
  `texto-141b2d` = "#141B2D",
  `texto-1a1a1a` = "#1A1A1A",
  `texto-1a1a2e` = "#1A1A2E",
  `texto-1e293b` = "#1E293B",
  `texto-1f2937` = "#1F2937",
  `texto-2-374b5f` = "#374B5F",
  `texto-2-475569` = "#475569",
  `texto-2-495057` = "#495057",
  `texto-2-4a5568` = "#4A5568",
  `texto-2-4a5b6b` = "#4A5B6B",
  `texto-2-555555` = "#555555",
  `texto-2-5a6377` = "#5A6377",
  `texto-2-5a7596` = "#5A7596",
  `texto-2-606060` = "#606060",
  `texto-2-64748b` = "#64748B",
  `texto-2-666666` = "#666666",
  `texto-2-6c757d` = "#6C757D",
  `texto-2-6c8ebf` = "#6C8EBF",
  `texto-2-888888` = "#888888",
  `texto-212529` = "#212529",
  `texto-222222` = "#222222",
  `texto-23303d` = "#23303D",
  `texto-2c3e50` = "#2C3E50",
  `texto-333333` = "#333333",
  `texto-444444` = "#444444",
  `texto-4b5563` = "#4B5563",
  `texto-555555` = "#555555",
  `texto-tenue-888888` = "#888888",
  `texto-tenue-94a3b8` = "#94A3B8",
  `texto-tenue-999999` = "#999999",
  `texto-tenue-9ba8b5` = "#9BA8B5",
  `texto-tenue-aaaaaa` = "#AAAAAA",
  `texto-tenue-bbbbbb` = "#BBBBBB"
)

# Roles whose value is a whole box-shadow, not a colour.
HD_ROLES_SOMBRA <- c("sombra", "sombra-flotante", "foco")

# Does a shadow use this colour (as #hex or as rgb()/rgba() of it)?
.tema_sombra_con_color <- function(sombra, hex) {
  rgb <- strtoi(substring(sub("^#", "", hex), c(1, 3, 5), c(2, 4, 6)), 16L)
  grepl(hex, sombra, ignore.case = TRUE, fixed = FALSE) ||
    grepl(sprintf("rgba?\\(\\s*%d\\s*,\\s*%d\\s*,\\s*%d\\s*[,)]", rgb[1], rgb[2], rgb[3]), sombra)
}

# "texto-2-6b7280" -> list(rol = "texto-2", hex = "#6B7280"); NULL if malformed.
# A shadow role's name also carries a short hash of the whole shadow, since
# one colour can have several shadows: "sombra-000000-3fa2c1"
# -> list(rol = "sombra", hex = "#000000", hash = "3fa2c1").
# A tint names its percentage: "provision-p15-e0cffc" -> list(rol =
# "provision", hex = "#E0CFFC", hash = NULL, pct = 15L). pct is NULL otherwise.
tema_legado_partes <- function(nombre) {
  m <- regmatches(nombre, regexec("^(.+?)-(?:p([1-9][0-9]?)-)?([0-9a-f]{6})(?:-([0-9a-f]{6}))?$", nombre, perl = TRUE))[[1]]
  if (length(m) != 5L) return(NULL)
  pct <- if (nzchar(m[3])) as.integer(m[3]) else NULL
  if (!is.null(pct) && nzchar(m[5])) return(NULL)   # a tint is a colour, never a shadow
  list(rol = m[2], hex = paste0("#", toupper(m[4])), hash = if (nzchar(m[5])) m[5] else NULL, pct = pct)
}

# A #rrggbb at pct % over a solid #rrggbb, flattened (what color-mix(in srgb,
# A pct%, B) paints). Pure: no theme lookup, so the legacy values can use it.
.tema_mezclar_hex <- function(hex, pct, sobre) {
  a <- max(0, min(100, pct)) / 100
  rgb <- strtoi(substring(hex, c(2, 4, 6), c(3, 5, 7)), 16L)
  f <- strtoi(substring(sobre, c(2, 4, 6), c(3, 5, 7)), 16L)
  m <- as.integer(round(rgb * a + f * (1 - a)))
  sprintf("#%02X%02X%02X", m[1], m[2], m[3])
}

# The hash in a legacy shadow's name: the first 6 hex of the MD5 of the
# shadow, lower case and without spaces ("0 4px 20px rgba(0,0,0,0.45)").
tema_hash_sombra <- function(valor) {
  f <- tempfile(); on.exit(unlink(f))
  writeBin(charToRaw(tolower(gsub("\\s+", "", valor))), f)
  substr(unname(tools::md5sum(f)), 1L, 6L)
}

# The value of every legacy token under a theme.
.tema_legado_valores <- function(tema) {
  if (!length(.HD_LEGADO)) return(list())
  if (identical(tema, "clasico")) return(.HD_LEGADO)
  roles <- c(.HD_COMUNES, HD_TEMAS[[tema]]$tokens)   # a legacy token may point to a common (etq-*)
  stats::setNames(lapply(names(.HD_LEGADO), function(n) {
    p <- tema_legado_partes(n)
    if (is.null(p$pct)) roles[[p$rol]] else .tema_mezclar_hex(roles[[p$rol]], p$pct, roles[["superficie"]])
  }), names(.HD_LEGADO))
}

# One line of code with the legacy tokens turned into their roles: what
# scripts/retirar_legado_clasico.R applies to every file.
tema_legado_retirar <- function(lineas) {
  # A tint first (the general pattern would leave var(--hd-<rol>-p<N>)).
  lineas <- gsub("var\\(--hd-leg-([a-z0-9-]+?)-p([1-9][0-9]?)-[0-9a-f]{6}\\)",
                 "color-mix(in srgb, var(--hd-\\1) \\2%, var(--hd-superficie))", lineas, perl = TRUE)
  lineas <- gsub("var\\(--hd-leg-([a-z0-9-]+?)-[0-9a-f]{6}(?:-[0-9a-f]{6})?\\)", "var(--hd-\\1)", lineas, perl = TRUE)
  gsub("([\"'])leg-([a-z0-9-]+?)-[0-9a-f]{6}(?:-[0-9a-f]{6})?([\"'])", "\\1\\2\\3", lineas, perl = TRUE)
}

# A role (or legacy token) at N % over transparent, for what cannot take
# var() or color-mix(): SVG in a data: URI, vis.js canvas, Word, Excel. The
# same colour as color-mix(in srgb, var(--hd-rol) N%, transparent):
#   tema_mezcla("provision", 25)                 "rgba(124, 58, 237, 0.25)"
# `sobre`: a solid background to flatten onto, for places with no alpha
# (Word, Excel, emails): tema_mezcla("provision", 25, sobre = "#FFFFFF").
tema_mezcla <- function(rol, pct, tema = HD_TEMA_OMISION, sobre = NULL) {
  hex <- tema_color(rol, tema)
  if (!grepl("^#[0-9A-Fa-f]{6}$", hex)) stop("[tema] tema_mezcla needs a #rrggbb role: ", rol, call. = FALSE)
  a <- max(0, min(100, pct)) / 100
  rgb <- strtoi(substring(hex, c(2, 4, 6), c(3, 5, 7)), 16L)
  if (is.null(sobre)) return(sprintf("rgba(%d, %d, %d, %s)", rgb[1], rgb[2], rgb[3], format(a)))
  .tema_mezclar_hex(hex, pct, sobre)
}

# ── Lectura ──────────────────────────────────────────────────────────────────

temas_disponibles <- function() names(HD_TEMAS)

tema_valido <- function(tema) {
  t <- tolower(trimws(as.character(tema %||% "")))[1]
  !is.na(t) && t %in% names(HD_TEMAS)
}

# ── Temporada (a theme with a window: Navidad) ───────────────────────────────
# The day a season is judged on: the clients' (ZONA_OMISION, Mexico City),
# through hoy_en() of R/zona.R -- the server runs on UTC, and a window must
# not open at 18:00 on the 19th. zona.R loads after this file (rule 29), so
# hoy_en() is looked up when called. A test that sources this file alone,
# without R/zona.R, gets the day of the machine's own zone.
# HD_TEMA_HOY (YYYY-MM-DD) fixes that day for a test or a capture: a test that
# is not about a season pins a day outside every window, so it reads the same
# any day of the year. Never set on the server.
tema_hoy <- function(ahora = Sys.time()) {
  fijo <- Sys.getenv("HD_TEMA_HOY")
  if (missing(ahora) && nzchar(fijo)) return(as.Date(fijo))
  hoy <- get0("hoy_en", mode = "function")
  if (is.function(hoy)) return(hoy(ahora = ahora))
  as.Date(format(ahora, "%Y-%m-%d"))
}

# TRUE when `tema` applies on `hoy`: a theme without `temporada` always does;
# one with it, between desde and hasta (month-day, both included; desde >
# hasta crosses the new year).
tema_en_temporada <- function(tema, hoy = tema_hoy()) {
  v <- HD_TEMAS[[tolower(trimws(tema))]]$temporada
  if (is.null(v)) return(TRUE)
  md <- format(as.Date(hoy), "%m-%d")
  if (v$desde <= v$hasta) md >= v$desde && md <= v$hasta else md >= v$desde || md <= v$hasta
}

# A valid theme as it stands on `hoy`: itself in its window, else its
# `respaldo` (or the default), so a choice of Navidad is Marca in January.
.tema_vigente <- function(t, hoy) {
  t <- tolower(trimws(t))
  if (tema_en_temporada(t, hoy)) return(t)
  r <- HD_TEMAS[[t]]$temporada$respaldo
  if (tema_valido(r) && tema_en_temporada(r, hoy)) tolower(trimws(r)) else HD_TEMA_OMISION
}

# The seasonal theme laid over `tema` on `hoy` (temporada$sobre), or `tema`.
tema_de_temporada <- function(tema, hoy = tema_hoy()) {
  for (n in names(HD_TEMAS)) {
    v <- HD_TEMAS[[n]]$temporada
    if (!is.null(v$sobre) && identical(v$sobre, tema) && tema_en_temporada(n, hoy)) return(n)
  }
  tema
}

# The theme a person sees: theirs, else their client's, else the system's.
# Anything unknown (a theme removed later, a failed read passed as NULL) falls
# through; it never errors. A seasonal theme out of its window is its respaldo.
tema_resolver <- function(usuario = NULL, cliente = NULL, hoy = tema_hoy()) {
  for (t in list(usuario, cliente)) if (tema_valido(t)) return(.tema_vigente(t, hoy))
  HD_TEMA_OMISION
}

# The themes a client may choose (ofrecer = TRUE, and in season); HopDesk
# staff see every theme, to try one on a test client before it is offered
# (TEMA stage 5) or out of its season.
temas_ofrecidos <- function(es_staff = FALSE, hoy = tema_hoy()) {
  if (isTRUE(es_staff)) return(names(HD_TEMAS))
  si <- vapply(names(HD_TEMAS), function(n) isTRUE(HD_TEMAS[[n]]$ofrecer) && tema_en_temporada(n, hoy), logical(1))
  names(HD_TEMAS)[si]
}

# TEMA 6-7: the themes a client's users may pick, from its group_config
# (`opciones_tema` -- never a name starting with "tema": `cfg$tema` would
# partially match it in a config without `tema` -- ticked by the client's dev next to «Tema de la
# empresa»). Empty, NULL or nothing it knows = every offered theme, so a new
# theme reaches everyone without anyone doing anything. The client's own theme
# is always in: an organisation is never left without one. Registry order.
temas_para_usuarios <- function(cfg = NULL, hoy = tema_hoy()) {
  ofrec <- temas_ofrecidos(FALSE, hoy)
  marcados <- tolower(trimws(as.character(unlist(cfg[["opciones_tema"]] %||% character()))))
  marcados <- intersect(marcados[!is.na(marcados)], ofrec)
  base <- if (length(marcados)) marcados else ofrec
  propio <- if (tema_valido(cfg[["tema"]]) && tema_en_temporada(cfg[["tema"]], hoy)) tolower(trimws(cfg[["tema"]])) else character()
  names(HD_TEMAS)[names(HD_TEMAS) %in% union(base, propio)]
}

# TEMA 6-7: the theme a session paints. The user's own (preferencias.rds) when
# their client allows it, else the client's, else the default. A HopDesk staff
# member visiting a client (viendo_cliente = TRUE) sees the client's, to review
# what the client sees. A choice the dev later unticks is not erased; it just
# stops applying until it is allowed again.
# In a season with `sobre` (Navidad over Marca), a session that did not pick
# its own theme gets the seasonal one; a user's own choice is kept as it is.
tema_de_usuario <- function(elegido = NULL, cfg = NULL, viendo_cliente = FALSE, hoy = tema_hoy()) {
  propio <- if (!isTRUE(viendo_cliente) && tema_valido(elegido) &&
                tolower(trimws(elegido)) %in% temas_para_usuarios(cfg, hoy)) elegido else NULL
  t <- tema_resolver(usuario = propio, cliente = cfg[["tema"]], hoy = hoy)
  if (is.null(propio)) tema_de_temporada(t, hoy) else t
}

# The theme of a Shiny session, for colours drawn in R (SVG in data: URIs,
# vis.js, Word...). The server puts a reactive in session$userData$hd_tema:
# the theme of the client being viewed (app.R, TEMA stage 5); read inside a
# render, a change of theme redraws. Outside a reactive context (a download's
# content) it is read isolated. No session, or no reactive: the default.
tema_de_sesion <- function(session = shiny::getDefaultReactiveDomain()) {
  rv <- if (is.null(session)) NULL else session$userData$hd_tema
  if (!is.function(rv)) return(tema_resolver(NULL))
  v <- tryCatch(rv(), error = function(e)
    tryCatch(shiny::isolate(rv()), error = function(e2) NULL))
  tema_resolver(v)
}

# A client's theme, read from its group_config.rds when called (never when
# this file loads: rule 29). For what runs outside the client's session (the
# emails). Any failure -- no file, a failed read, no load_group_config() in a
# test by pieces -- is the default theme: a theme never stops anything.
tema_de_cliente <- function(client_id) tema_resolver(cliente = tema_elegido_cliente(client_id))

# The theme a client CHOSE: its group_config's `tema` when it is one of the
# registry's, else NULL (never chose, unknown, or the read failed). For what
# must tell "chose Clásico" from "chose nothing": the weekly mails keep Marca
# for a client that never chose (D2, TEMA 5a).
tema_elegido_cliente <- function(client_id) {
  if (is.null(client_id) || !nzchar(client_id %||% "")) return(NULL)
  leer <- get0("load_group_config", mode = "function")
  if (is.null(leer)) return(NULL)
  cfg <- tryCatch(leer(client_id = client_id), error = function(e) NULL)
  t <- if (is.list(cfg)) cfg$tema else NULL
  if (tema_valido(t)) tema_resolver(cliente = t) else NULL   # out of season: its respaldo
}

# The theme of a mail about a client (TEMA 6-9): ONE rule for every mail with
# a known client -- the weekly mails, the invitation, the welcome, the reset,
# the user-limit notices, a user request, a limit change (a mail to HopDesk
# staff about a client too): the theme the client chose, else Marca (the
# brand). A mail with no client, or about HopDesk itself (hd-admin, staff),
# is Clásico, and never another client's theme.
# Read when called, never when this file loads (rule 29: get0, as
# tema_elegido_cliente() does). A read that fails, or a theme the registry
# does not know, is Marca: a theme never stops a mail.
# Cache by cid for `ttl` seconds (5 minutes): the job's run reads each client
# once; the app, which lives for days, sees a client's new theme within 5
# minutes, never a stale one until a restart. correo_tema_olvidar() empties it.
.correo_tema_cache_env <- function() {
  e <- get0(".hd_correo_tema_cache", envir = globalenv(), inherits = FALSE)
  if (!is.environment(e)) {
    e <- new.env(parent = emptyenv())
    assign(".hd_correo_tema_cache", e, envir = globalenv())
  }
  e
}
correo_tema <- function(cid, ttl = 300, ahora = Sys.time()) {
  if (is.null(cid) || length(cid) != 1L || is.na(cid) || !nzchar(trimws(cid))) return(HD_TEMA_OMISION)
  cid <- trimws(cid)
  if (identical(cid, get0(".HD_ADMIN_CID", ifnotfound = "hd-admin"))) return(HD_TEMA_OMISION)
  cache <- .correo_tema_cache_env()
  hay <- cache[[cid]]
  if (is.list(hay) && as.numeric(difftime(ahora, hay$t, units = "secs")) < ttl) return(hay$v)
  elegir <- get0("tema_elegido_cliente", mode = "function")
  t <- if (is.null(elegir)) NULL else tryCatch(elegir(cid), error = function(e) NULL)
  v <- if (is.character(t) && length(t) == 1L && isTRUE(tema_valido(t))) tolower(trimws(t)) else "marca"
  assign(cid, list(v = v, t = ahora), envir = cache)
  v
}
correo_tema_olvidar <- function() {
  e <- .correo_tema_cache_env()
  rm(list = ls(e, all.names = TRUE), envir = e)
}
# A mail that lists accounts (the reset): the client's theme when every account
# is of one client, else Clásico (never one client's theme in another's mail).
correo_tema_de <- function(cids) {
  cids <- unique(trimws(as.character(cids[!is.na(cids)])))
  cids <- cids[nzchar(cids)]
  if (length(cids) == 1L) correo_tema(cids) else HD_TEMA_OMISION
}

# Every --hd-* value of a theme, resolved: paleta + comunes + its roles +
# its legacy tokens (as "leg-<rol>-<hex>").
tema_tokens <- function(tema = HD_TEMA_OMISION) {
  if (!tema_valido(tema)) tema <- HD_TEMA_OMISION
  tema <- tolower(trimws(tema))
  leg <- .tema_legado_valores(tema)
  if (length(leg)) names(leg) <- paste0("leg-", names(leg))
  c(.HD_PALETA, .HD_COMUNES, HD_TEMAS[[tema]]$tokens, leg)
}

# ── HopDesk Analytics (HDA F1) ──────────────────────────────────────────────
# The brand roles HDA reads, in this order. HDA's own data palette (series,
# sequential scale, traffic light) is not here: it stays HDA's.
HD_ROLES_HDA <- c("fondo", "superficie", "superficie-2", "borde", "texto", "texto-2",
                  "texto-tenue", "primario", "primario-hover", "primario-texto",
                  "primario-suave", "acento", "acento-texto", "foco-color",
                  "radio-sm", "sombra", "fuente-texto", "fuente-titulos")

# The one source of HDA's brand values: a JSON with the roles above, light
# (the theme's tokens) and dark (the theme's `oscuro` list; a role it lacks
# is left to HDA's own dark value). scripts/generar_tokens_hda.R writes it to
# HDA's dashboard/tokens_hopdesk.json. Same input, same bytes.
tema_tokens_json <- function(tema = "marca") {
  if (!tema_valido(tema)) stop("tema_tokens_json: unknown theme ", tema, call. = FALSE)
  tema <- tolower(trimws(tema))
  tk <- tema_tokens(tema)
  falta <- setdiff(HD_ROLES_HDA, names(tk))
  if (length(falta)) stop("tema_tokens_json: the theme has no ", paste(falta, collapse = ", "), call. = FALSE)
  os <- HD_TEMAS[[tema]]$oscuro %||% list()
  os <- os[intersect(HD_ROLES_HDA, names(os))]
  jsonlite::toJSON(list(
    version = HD_TEMAS_CSS_VERSION,
    tema    = tema,
    claro   = tk[HD_ROLES_HDA],
    oscuro  = if (length(os)) os else structure(list(), names = character())
  ), auto_unbox = TRUE, pretty = TRUE)
}

# ── The emblem: «A · Rosa» (Luis, 2026-12-18) ───────────────────────────────
# A faceted compass rose in a graduated bezel; the north point is longer.
# Drawn with currentColor: the colour is the CSS value `color` (a role, never
# a hex), set on the <svg> itself. `centro` fills the hub of the full version
# (the background it sits on). Below 40 px the simple one (no graduation, no
# diagonal points, a thicker ring), as the design package says. Returns the
# SVG as a string: the app wraps it in HTML(), the report and
# scripts/generar_iconos.R paste it. Literal data only (rule 29).
.HD_ROSA_PUNTA <- function(rot, largo, ancho, op) {
  d1 <- sprintf("M60 %s 60 60 %s %sZ", largo, 60 - ancho, 60 - ancho)
  d2 <- sprintf("M60 %s 60 60 %s %sZ", largo, 60 + ancho, 60 - ancho)
  p <- sprintf('<path d="%s" fill="currentColor"/><path d="%s" fill="currentColor" opacity="%s"/>', d1, d2, op)
  if (rot == 0) p else sprintf('<g transform="rotate(%d 60 60)">%s</g>', rot, p)
}
hd_emblema <- function(tam = 24, simple = tam < 40, color = "var(--hd-emblema)",
                       centro = "var(--hd-barra-fondo)", clase = "hd-emblema", titulo = NULL,
                       estilo = NULL) {
  tam <- as.numeric(tam)[1]
  aria <- if (is.null(titulo)) 'aria-hidden="true"' else
    sprintf('role="img" aria-label="%s"', gsub('"', "&quot;", titulo, fixed = TRUE))
  cuerpo <- if (isTRUE(simple)) paste0(
    '<circle cx="60" cy="60" r="54" stroke="currentColor" stroke-width="5"/>',
    .HD_ROSA_PUNTA(0, 8, 11, "0.5"),
    paste(vapply(c(90L, 180L, 270L), function(r) .HD_ROSA_PUNTA(r, 16, 11, "0.5"), ""), collapse = "")
  ) else paste0(
    '<circle cx="60" cy="60" r="56" stroke="currentColor" stroke-width="1.2"/>',
    '<circle cx="60" cy="60" r="52" stroke="currentColor" stroke-width="4" stroke-dasharray="0.45 4.088" stroke-dashoffset="0.225" transform="rotate(-90 60 60)" opacity="0.55"/>',
    '<circle cx="60" cy="60" r="52" stroke="currentColor" stroke-width="8" stroke-dasharray="1.4 39.44" stroke-dashoffset="0.7" transform="rotate(-90 60 60)"/>',
    '<circle cx="60" cy="60" r="46" stroke="currentColor" stroke-width="0.5" opacity="0.5"/>',
    paste(vapply(c(45L, 135L, 225L, 315L), function(r)
      sprintf('<g transform="rotate(%d 60 60)"><path d="M60 30 60 60 56 56Z" fill="currentColor" opacity="0.75"/><path d="M60 30 60 60 64 56Z" fill="currentColor" opacity="0.35"/></g>', r), ""),
      collapse = ""),
    .HD_ROSA_PUNTA(0, 7, 8, "0.45"),
    paste(vapply(c(90L, 180L, 270L), function(r) .HD_ROSA_PUNTA(r, 14, 8, "0.45"), ""), collapse = ""),
    sprintf('<circle cx="60" cy="60" r="3.2" style="fill:%s" stroke="currentColor" stroke-width="1.1"/>', centro)
  )
  sprintf('<svg class="%s" width="%s" height="%s" viewBox="0 0 120 120" fill="none" xmlns="http://www.w3.org/2000/svg" style="color:%s%s" %s>%s</svg>',
          clase, tam, tam, color, if (is.null(estilo)) "" else paste0(";", estilo), aria, cuerpo)
}

# ── The documents' typeface (T136) ──────────────────────────────────────────
# The PDFs Chrome prints on the server (the financial report, the Flujo,
# Actividad and Archivos de pago) write the app's text face, Lato, from the
# app's own files (www/fonts, SIL OFL), embedded as data: URIs. Never a web
# font: the report used to @import Inter from Google, so a server without
# network (or a slow answer) printed it in Linux's generic sans; the Flujo
# named 'Yoxall', a face only installed on one PC. Latin subset (U+0000-00FF,
# € and quotes): Spanish and English. ~70 KB read on each export (no cache:
# rule 29 keeps this file to literal data and functions). Files missing
# (a script without www/) -> only the fallback stack, silently: this file is
# also loaded by the avisos job, whose public logs carry nothing but its log
# (test_avisos_job_logs).
.DOC_FUENTE_ARCHIVOS <- list(
  list(archivo = "lato-400-latin.woff2",        peso = 400L, estilo = "normal"),
  list(archivo = "lato-700-latin.woff2",        peso = 700L, estilo = "normal"),
  list(archivo = "lato-400-italic-latin.woff2", peso = 400L, estilo = "italic"))
.doc_fuentes_dir <- function() file.path(Sys.getenv("HD_APP_DIR", getwd()), "www", "fonts")
documento_fuentes_css <- function(dir = .doc_fuentes_dir()) {
  rutas <- file.path(dir, vapply(.DOC_FUENTE_ARCHIVOS, `[[`, character(1), "archivo"))
  if (!all(file.exists(rutas))) return("")
  css <- paste(vapply(seq_along(rutas), function(i) {
    f <- .DOC_FUENTE_ARCHIVOS[[i]]
    sprintf("@font-face{font-family:'Lato';font-style:%s;font-weight:%d;src:url(data:font/woff2;base64,%s) format('woff2');}",
            f$estilo, f$peso, gsub("[\r\n]", "", jsonlite::base64_enc(readBin(rutas[i], "raw", file.info(rutas[i])$size))))   # one line: base64_enc wraps at 76
  }, character(1)), collapse = "\n")
  css
}

# "<rol>-p<N>" (no legacy prefix): the role at N % over the surface,
# flattened; what a retired tint leaves in R code.
# A standalone document (a mail, the report's iframe, a receipt, a PDF) cannot
# use var(--hd-*): its colours are {{rol}} or {{rol@pct}} markers that this
# turns into the theme's values (tema_color() / tema_mezcla()). `tema` NULL is
# the default theme. One copy for every document that paints in R.
tema_pintar <- function(html, tema = NULL) {
  tema <- tema %||% HD_TEMA_OMISION
  # perl = TRUE: the default engine counts positions wrongly after a
  # character above U+FFFF (an emoji such as U+1F389 in a mail's title) and
  # cut «{{superficie-2}}» into «uperficie-2}» (2026-12-21, the Integrador).
  marcas <- unique(regmatches(html, gregexpr("\\{\\{[a-z0-9-]+(@[0-9]+)?\\}\\}", html, perl = TRUE))[[1]])
  for (mk in marcas) {
    p <- strsplit(substr(mk, 3L, nchar(mk) - 2L), "@", fixed = TRUE)[[1]]
    v <- if (length(p) == 2L) tema_mezcla(p[1], as.integer(p[2]), tema) else tema_color(p[1], tema)
    html <- gsub(mk, v, html, fixed = TRUE)
  }
  html
}

tema_color <- function(rol, tema = HD_TEMA_OMISION) {
  tk <- tema_tokens(tema)
  v <- tk[[rol]]
  if (is.null(v)) {
    m <- regmatches(rol, regexec("^(.+)-p([1-9][0-9]?)$", rol))[[1]]
    if (length(m) == 3L && grepl("^#[0-9A-Fa-f]{6}$", tk[[m[2]]] %||% ""))
      v <- .tema_mezclar_hex(tk[[m[2]]], as.integer(m[3]), tk[["superficie"]])
  }
  if (is.null(v)) stop("[tema] rol desconocido: ", rol, call. = FALSE)
  v
}

# ── .hd-marca in every theme (TEMA 6-10) ─────────────────────────────────────
# Panorama, Requisiciones' folders panel and form and the ☰ menu panel carry
# the class .hd-marca and paint only with the brand variables (--hd-marino,
# --hd-oro...). www/hd_marca.css gives them Marca's values only under
# html[data-hd-tema="marca"]. In every other theme this map points each
# variable at a role of the active theme (Luis, 2026-11-24: Panorama follows
# the chosen theme like any screen). A string is a role;
# c(rol, pct, sobre) is color-mix(in srgb, rol pct%, sobre), where sobre is a
# role or "transparent". The brand variables that are also roles of every
# theme (borde, radio, radio-md, radio-sm, sombra, foco, pildora) are not
# redefined: the theme's own value applies.
# oro and sube are lightened towards encabezado-texto: they are text on the
# dark band (marino), and the plain acento / oscuro-peligro of Clásico give
# 3.98 and 3.43 there (4.76 and 4.78 this way). tests/test_temas_guardian.R
# checks Panorama's text pairs through this map in every theme.
.HD_MARCA_TEMA <- "marca"
.HD_MARCA_MAPA <- list(
  marino        = "encabezado",
  tinta         = "texto",
  pizarra       = "texto",
  gris          = "texto-2",
  niebla        = "borde-fuerte",
  linea         = "primario-suave",
  papel         = "fondo",
  crema         = "superficie-2",
  blanco        = "superficie",
  oro           = c("acento", "85", "encabezado-texto"),
  `oro-osc`     = "acento-texto",
  `oro-claro`   = c("acento", "45", "superficie"),
  `oro-velo`    = c("acento", "14", "transparent"),
  `ambar-bg`    = "aviso-suave",
  `ambar-bd`    = c("aviso", "35", "superficie"),
  `ambar-tag`   = c("aviso", "22", "superficie"),
  `ambar-fg`    = "aviso-texto",
  `salvia-bg`   = "info-suave",
  `salvia-bd`   = c("info", "35", "superficie"),
  `salvia-tag`  = c("info", "22", "superficie"),
  `salvia-fg`   = "info",
  `lila-bg`     = "modo-pago-suave",
  `lila-bd`     = c("modo-pago", "35", "superficie"),
  `lila-tag`    = c("modo-pago", "22", "superficie"),
  `lila-fg`     = "modo-pago",
  `olivo-bg`    = "exito-suave",
  `olivo-bd`    = c("exito", "35", "superficie"),
  `olivo-tag`   = c("exito", "22", "superficie"),
  `olivo-fg`    = "exito-texto",
  sube          = c("oscuro-peligro", "70", "encabezado-texto"),
  `sube-tinta`  = "oscuro-fondo-2",
  baja          = "oscuro-texto-2",
  serif         = "fuente-titulos",
  sans          = "fuente-texto"
)

# The CSS value of one map entry.
.marca_mapa_css <- function(m) {
  if (length(m) == 1L) return(paste0("var(--hd-", m, ")"))
  sobre <- if (identical(m[3], "transparent")) "transparent" else paste0("var(--hd-", m[3], ")")
  paste0("color-mix(in srgb, var(--hd-", m[1], ") ", m[2], "%, ", sobre, ")")
}

# The colour a brand variable paints inside .hd-marca under `tema` (hex, or
# rgba for a mix over transparent): Marca's value under Marca, the map's role
# otherwise. For the guardian's contrast pairs and any R code that needs it.
tema_marca_color <- function(var, tema = HD_TEMA_OMISION) {
  if (!tema_valido(tema)) tema <- HD_TEMA_OMISION
  if (identical(tolower(trimws(tema)), .HD_MARCA_TEMA)) return(tema_color(var, .HD_MARCA_TEMA))
  m <- .HD_MARCA_MAPA[[var]]
  if (is.null(m)) return(tema_color(var, tema))
  if (length(m) == 1L) return(tema_color(m, tema))
  if (identical(m[3], "transparent")) return(tema_mezcla(m[1], as.integer(m[2]), tema))
  .tema_mezclar_hex(tema_color(m[1], tema), as.integer(m[2]), tema_color(m[3], tema))
}

# ── Data colours on a theme (TEMA 6-6) ───────────────────────────────────────
# A tier's colour (TIER_REGISTRY$color) is data: its identity, the same in
# every theme, never replaced by a role. Its badge carries white text
# (barra-texto / texto-inverso), so the colour is mixed with the theme's
# encabezado: the badge keeps its hue and reads. 74 % is the most of the tier
# colour that leaves every tier at 4.5:1 or more in every theme (compras is
# the tightest: 4.55 in Clásico); the guardian checks it. nivel_fondo() and
# .NIVEL_MEZCLA live in R/tier_registry.R, next to nivel_color(): every
# fixture that loads the tiers loads that file. Here, the same colour as a
# hex for a theme (checks); `mezcla` is .NIVEL_MEZCLA.
nivel_fondo_hex <- function(color, tema = HD_TEMA_OMISION, mezcla = get0(".NIVEL_MEZCLA", ifnotfound = NA_integer_)) {
  if (is.na(mezcla)) stop("[tema] nivel_fondo_hex: load R/tier_registry.R or pass mezcla", call. = FALSE)
  .tema_mezclar_hex(color, mezcla, tema_color("encabezado", tema))
}

# ── CSS ──────────────────────────────────────────────────────────────────────

.tema_bloque <- function(selector, valores, titulo = NULL) {
  c(if (!is.null(titulo)) paste0("/* ", titulo, " */"),
    paste0(selector, " {"),
    paste0("  --hd-", names(valores), ": ", unlist(valores, use.names = FALSE), ";"),
    "}")
}

# The text of www/hd_temas.css (scripts/generar_temas_css.R writes it).
tema_css <- function() {
  otros <- setdiff(names(HD_TEMAS), HD_TEMA_OMISION)
  lineas <- c(
    "/* ============================================================================",
    "   www/hd_temas.css: GENERATED from R/tema_registro.R by",
    "   scripts/generar_temas_css.R. Do not edit by hand.",
    paste0("   Default theme on :root: ", HD_TEMA_OMISION, ". The others on <html data-hd-tema=\"...\">."),
    "   ========================================================================== */",
    "",
    .tema_bloque(":root", .HD_PALETA, "Paleta: the same in every theme"),
    "",
    .tema_bloque(":root", .HD_COMUNES, "Comunes: the same in every theme"),
    "",
    .tema_bloque(paste0(":root, [data-hd-tema=\"", HD_TEMA_OMISION, "\"]"),
                 HD_TEMAS[[HD_TEMA_OMISION]]$tokens,
                 paste0("Roles: ", HD_TEMA_OMISION, " (default)"))
  )
  for (t in otros)
    lineas <- c(lineas, "", .tema_bloque(paste0("[data-hd-tema=\"", t, "\"]"),
                                         HD_TEMAS[[t]]$tokens, paste0("Roles: ", t)))
  c(lineas, "",
    .tema_bloque(paste0(":root:not([data-hd-tema=\"", .HD_MARCA_TEMA, "\"]) .hd-marca"),
                 lapply(.HD_MARCA_MAPA, .marca_mapa_css),
                 paste0(".hd-marca outside ", .HD_MARCA_TEMA, ": the brand variables point at the theme's roles (TEMA 6-10)")),
    "")
}

# The text of www/hd_clasico_legado.css. Every theme but Clásico gets the
# role; Clásico (also on :root while it is the default) gets today's hex.
tema_legado_css <- function() {
  cab <- c(
    "/* ============================================================================",
    "   www/hd_clasico_legado.css: GENERATED from .HD_LEGADO in R/tema_registro.R",
    "   by scripts/generar_temas_css.R. Do not edit by hand.",
    "   --hd-leg-<rol>-<hex>: today's exact colour under Clasico, the role elsewhere.",
    "   Can only shrink (tests/test_temas_guardian.R).",
    "   ========================================================================== */")
  if (!length(.HD_LEGADO)) return(c(cab, "", "/* (empty) */", ""))
  a_rol <- stats::setNames(lapply(names(.HD_LEGADO), function(n) {
    p <- tema_legado_partes(n)
    if (is.null(p$pct)) paste0("var(--hd-", p$rol, ")")
    else sprintf("color-mix(in srgb, var(--hd-%s) %d%%, var(--hd-superficie))", p$rol, p$pct)
  }), paste0("leg-", names(.HD_LEGADO)))
  clasico <- stats::setNames(.HD_LEGADO, paste0("leg-", names(.HD_LEGADO)))
  sel <- "[data-hd-tema=\"clasico\"]"
  if (identical(HD_TEMA_OMISION, "clasico")) sel <- paste0(sel, ", :root:not([data-hd-tema])")
  c(cab, "",
    .tema_bloque(":root", a_rol, "Every theme: the role"), "",
    .tema_bloque(sel, clasico, "Clasico: today's exact value"), "")
}

# ── Puente con Bootstrap ─────────────────────────────────────────────────────
# bslib compiles flatly once (hd_bs_theme()); some of its colours are --bs-*
# variables, others are written into a class (.btn-primary { --bs-btn-bg:
# #0A58CA }, .form-control:focus { border-color: #85ace5 }). The bridge,
# www/hd_tema_bootstrap.css, re-points them at the roles, so the ~600
# Bootstrap classes in the modules follow the theme without touching them.
# Only themes with puente = TRUE get a block, every rule under
# html[data-hd-tema="<tema>"] (0,1,1: beats Bootstrap's :root,[data-bs-theme]
# whatever the load order). Clásico has none: Bootstrap stays as it is.
#
# Values are templates, expanded per theme by tema_puente_css():
#   {rol}           var(--hd-rol)
#   {rgb:rol}       the role's hex as "r, g, b" (Bootstrap's *-rgb triplets,
#                   which var() cannot produce)
#   {rgba:rol:a}    rgba() of the role at alpha a
# Anything else is literal and may not hold a colour (no #hex, no rgb()):
# the guardian checks it.
# bslib 0.9's selector for a plain .btn-default (as it compiles it, quotes
# included). The guardian fails if bslib ever writes another one.
.HD_BTN_DEFAULT_SEL <- ".btn-default:not(.btn-primary):not(.btn-info):not(.btn-success):not(.btn-warning):not(.btn-danger):not(.btn-dark):not(.btn-light):not([class*='btn-outline-'])"
.HD_PUENTE_BS <- list(
  list(sel = "", decl = c(
    `--bs-primary` = "{primario}", `--bs-primary-rgb` = "{rgb:primario}",
    `--bs-primary-text-emphasis` = "{primario}", `--bs-primary-bg-subtle` = "{primario-suave}",
    `--bs-primary-border-subtle` = "{borde-fuerte}",
    `--bs-body-color` = "{texto}", `--bs-body-color-rgb` = "{rgb:texto}",
    # TEMA7: what Bootstrap paints with the body colour (modal, fields,
    # dropdowns, cards, .table) is a surface, white; the page itself takes
    # fondo through <body> (.HD_PUENTE_COMUN). With fondo here a modal and
    # its comment field were the page's colour (Requisiciones' detail).
    `--bs-body-bg` = "{superficie}", `--bs-body-bg-rgb` = "{rgb:superficie}",
    `--bs-emphasis-color` = "{texto}", `--bs-emphasis-color-rgb` = "{rgb:texto}",
    `--bs-secondary-color` = "{texto-2}", `--bs-secondary-color-rgb` = "{rgb:texto-2}",
    `--bs-heading-color` = "{texto}",
    `--bs-border-color` = "{borde}",
    `--bs-link-color` = "{enlace}", `--bs-link-color-rgb` = "{rgb:enlace}",
    `--bs-link-hover-color` = "{primario}", `--bs-link-hover-color-rgb` = "{rgb:primario}",
    `--bs-focus-ring-color` = "{rgba:foco-color:0.35}",
    `--bs-font-sans-serif` = "{fuente-texto}", `--bs-body-font-family` = "{fuente-texto}",
    `--bs-success` = "{exito}", `--bs-success-rgb` = "{rgb:exito}",
    `--bs-success-text-emphasis` = "{exito-texto}", `--bs-success-bg-subtle` = "{exito-suave}",
    `--bs-success-border-subtle` = "{borde-fuerte}",
    `--bs-danger` = "{peligro}", `--bs-danger-rgb` = "{rgb:peligro}",
    `--bs-danger-text-emphasis` = "{peligro-texto}", `--bs-danger-bg-subtle` = "{peligro-suave}",
    `--bs-danger-border-subtle` = "{borde-fuerte}",
    `--bs-warning` = "{aviso}", `--bs-warning-rgb` = "{rgb:aviso}",
    `--bs-warning-text-emphasis` = "{aviso-texto}", `--bs-warning-bg-subtle` = "{aviso-suave}",
    `--bs-warning-border-subtle` = "{borde-fuerte}",
    `--bs-info` = "{info}", `--bs-info-rgb` = "{rgb:info}",
    `--bs-info-text-emphasis` = "{info}", `--bs-info-bg-subtle` = "{info-suave}",
    `--bs-info-border-subtle` = "{borde-fuerte}",
    # TEMA 6-8: Flatly's greys (measured in Marca by T6-0): secondary, light,
    # dark, the secondary / tertiary backgrounds, the translucent border
    # (cards' headers). Clásico has no bridge: it keeps Flatly as it is.
    `--bs-secondary` = "{texto-2}", `--bs-secondary-rgb` = "{rgb:texto-2}",
    `--bs-secondary-text-emphasis` = "{texto}", `--bs-secondary-bg-subtle` = "{superficie-2}",
    `--bs-secondary-border-subtle` = "{borde}",
    `--bs-light` = "{superficie-2}", `--bs-light-rgb` = "{rgb:superficie-2}",
    `--bs-light-text-emphasis` = "{texto-2}", `--bs-light-bg-subtle` = "{superficie}",
    `--bs-light-border-subtle` = "{borde}",
    `--bs-dark` = "{texto}", `--bs-dark-rgb` = "{rgb:texto}",
    `--bs-dark-text-emphasis` = "{texto}", `--bs-dark-bg-subtle` = "{primario-suave}",
    `--bs-dark-border-subtle` = "{borde-fuerte}",
    `--bs-secondary-bg` = "{superficie-2}", `--bs-secondary-bg-rgb` = "{rgb:superficie-2}",
    `--bs-tertiary-bg` = "{fondo}", `--bs-tertiary-bg-rgb` = "{rgb:fondo}",
    `--bs-border-color-translucent` = "{borde}")),
  # TEMA 6-8: Flatly (bootswatch) writes these with literal colours on top of
  # Bootstrap's variables, so a variable alone does not reach them.
  list(sel = c(".alert-light"), decl = c(`background-color` = "{superficie-2}")),
  list(sel = c(".alert-light", ".alert-light a", ".alert-light .alert-link"), decl = c(color = "{texto}")),
  list(sel = c(".alert-secondary"), decl = c(`background-color` = "{superficie-2}", color = "{texto}")),
  list(sel = c(".bg-light"), decl = c(color = "{texto}", `--bslib-color-bg` = "{superficie-2}", `--bslib-color-fg` = "{texto}")),
  list(sel = c(".badge.bg-light"), decl = c(color = "{texto-2}")),
  list(sel = c(".bg-secondary"), decl = c(color = "{texto-inverso}", `--bslib-color-bg` = "{texto-2}", `--bslib-color-fg` = "{texto-inverso}")),
  list(sel = c(".text-dark"), decl = c(`--bslib-color-fg` = "{texto}")),
  list(sel = c("h1", "h2", "h3", "h4", "h5", "h6", ".h1", ".h2", ".h3", ".h4", ".h5", ".h6"),
       decl = c(`font-family` = "{fuente-titulos}")),
  # TEMA 6-6: the navbar's «HopDesk» is the logo in Marca -- Fraunces, as
  # written (no forced capitals), no image (Luis, 2026-12-02).
  list(sel = c("nav.navbar .navbar-brand"),
       decl = c(`font-family` = "{fuente-titulos}", `text-transform` = "none",
                `letter-spacing` = "normal", `font-weight` = "600")),
  list(sel = c(".bg-primary"), decl = c(`--bslib-color-bg` = "{primario}", `--bslib-color-fg` = "{primario-texto}")),
  list(sel = c(".text-primary"), decl = c(`--bslib-color-fg` = "{primario}")),
  # Forms: focus, checked boxes (Shiny's own inputs too), range.
  list(sel = c(".form-control:focus", ".form-select:focus", ".form-check-input:focus",
               ".shiny-input-container .checkbox input:focus", ".shiny-input-container .checkbox-inline input:focus",
               ".shiny-input-container .radio input:focus", ".shiny-input-container .radio-inline input:focus"),
       decl = c(`border-color` = "{foco-color}", `box-shadow` = "{foco}")),
  list(sel = c(".nav-link:focus-visible", ".nav-tabs>li>a:focus-visible", ".nav-pills>li>a:focus-visible"),
       decl = c(`box-shadow` = "{foco}")),
  list(sel = c(".form-check-input:checked", ".form-check-input[type=\"checkbox\"]:indeterminate",
               ".shiny-input-container .checkbox input:checked", ".shiny-input-container .checkbox-inline input:checked",
               ".shiny-input-container .radio input:checked", ".shiny-input-container .radio-inline input:checked"),
       decl = c(`background-color` = "{primario}", `border-color` = "{primario}")),
  list(sel = c(".form-range::-webkit-slider-thumb"), decl = c(`background-color` = "{primario}")),
  list(sel = c(".form-range::-moz-range-thumb"), decl = c(`background-color` = "{primario}")),
  # Navigation.
  list(sel = c(".nav-tabs"), decl = c(`--bs-nav-tabs-border-color` = "{borde}",
                                      `--bs-nav-tabs-link-active-color` = "{primario}",
                                      `--bs-nav-tabs-link-active-bg` = "{superficie}",
                                      `--bs-nav-tabs-link-active-border-color` = "{borde} {borde} {superficie}")),
  list(sel = c(".nav-tabs .nav-link.active", ".nav-tabs>li>a.active"), decl = c(color = "{primario}")),
  list(sel = c(".nav-pills"), decl = c(`--bs-nav-pills-link-active-bg` = "{primario}",
                                       `--bs-nav-pills-link-active-color` = "{primario-texto}")),
  list(sel = c(".nav-pills>li.active>a", ".dropdown-menu>li.active>a"),
       decl = c(color = "{primario-texto}", `background-color` = "{primario}")),
  list(sel = c(".dropdown-menu"), decl = c(
    `--bs-dropdown-bg` = "{superficie}", `--bs-dropdown-border-color` = "{borde}",
    `--bs-dropdown-link-color` = "{texto}", `--bs-dropdown-link-hover-color` = "{texto}",
    `--bs-dropdown-link-hover-bg` = "{hover}", `--bs-dropdown-link-active-color` = "{primario-texto}",
    `--bs-dropdown-link-active-bg` = "{primario}", `box-shadow` = "{sombra-flotante}")),   # TEMA7: a menu floats
  list(sel = c(".list-group"), decl = c(
    `--bs-list-group-active-color` = "{primario-texto}", `--bs-list-group-active-bg` = "{primario}",
    `--bs-list-group-active-border-color` = "{primario}", `--bs-list-group-action-hover-bg` = "{hover}",
    `--bs-list-group-disabled-bg` = "{superficie-2}")),
  list(sel = c(".pagination"), decl = c(
    `--bs-pagination-color` = "{enlace}", `--bs-pagination-bg` = "{superficie}",
    `--bs-pagination-border-color` = "{borde}", `--bs-pagination-hover-color` = "{primario}",
    `--bs-pagination-hover-bg` = "{hover}", `--bs-pagination-focus-box-shadow` = "{foco}",
    `--bs-pagination-active-color` = "{primario-texto}", `--bs-pagination-active-bg` = "{primario}",
    `--bs-pagination-active-border-color` = "{primario}", `--bs-pagination-disabled-color` = "{texto-tenue}",
    `--bs-pagination-disabled-bg` = "{superficie}")),
  list(sel = c(".progress", ".progress-stacked"), decl = c(`--bs-progress-bar-bg` = "{primario}")),
  list(sel = c(".progress-bar-primary"), decl = c(`background-color` = "{primario}", color = "{primario-texto}")),
  # Alerts: flatly paints them solid with white text; a theme gets its soft
  # fill and the text role that reads on it.
  list(sel = c(".alert"), decl = c(color = "var(--bs-alert-color)")),
  list(sel = c(".alert a", ".alert .alert-link"), decl = c(color = "inherit")),
  list(sel = c(".alert-primary"), decl = c(`background-color` = "{primario-suave}", `--bs-alert-color` = "{primario}")),
  list(sel = c(".alert-success"), decl = c(`background-color` = "{exito-suave}", `--bs-alert-color` = "{exito-texto}")),
  list(sel = c(".alert-danger"), decl = c(`background-color` = "{peligro-suave}", `--bs-alert-color` = "{peligro-texto}")),
  list(sel = c(".alert-warning"), decl = c(`background-color` = "{aviso-suave}", `--bs-alert-color` = "{aviso-texto}")),
  list(sel = c(".alert-info"), decl = c(`background-color` = "{info-suave}", `--bs-alert-color` = "{info}")),
  # The top bar (TEMA 2b). bslib paints it with --bslib-navbar-light-bg (flatly
  # compiles .navbar { --bslib-navbar-light-bg: #0A58CA }); nothing in the
  # repo paints it. Hover and active in barra-texto: the tab links live in the
  # ☰ panel, which has its own colours (R/ui_components.R, T51).
  list(sel = c(".navbar"), decl = c(
    `--bslib-navbar-light-bg` = "{barra-fondo}", `--bslib-navbar-dark-bg` = "{barra-fondo}",
    `--bs-navbar-color` = "{barra-texto}", `--bs-navbar-brand-color` = "{barra-texto}",
    `--bs-navbar-brand-hover-color` = "{barra-texto}", `--bs-navbar-hover-color` = "{barra-texto}",
    `--bs-navbar-active-color` = "{barra-texto}")),
  # The quiet button (TEMA 2b): .btn-secondary and .btn-default, which Shiny
  # gives every actionButton() without a class. flatly paints both grey
  # (#95a5a6, white text: 2.56:1); a theme gets its surface, ink and border.
  # The .btn-default selector repeats bslib's :not() chain (0,10,0) to beat it;
  # the guardian checks it against the CSS bslib compiles.
  # TEMA7: the edge is borde-control (3:1; niebla was 1.80), hover darkens it
  # to the ink, and disabled is its own state (a soft fill, faint text, the
  # thin border) instead of the same button at Bootstrap's 65 % opacity.
  list(sel = c(".btn-secondary", .HD_BTN_DEFAULT_SEL), decl = c(
    `--bs-btn-color` = "{texto}", `--bs-btn-bg` = "{superficie}", `--bs-btn-border-color` = "{borde-control}",
    `--bs-btn-hover-color` = "{texto}", `--bs-btn-hover-bg` = "{hover}", `--bs-btn-hover-border-color` = "{texto}",
    `--bs-btn-focus-shadow-rgb` = "{rgb:foco-color}",
    `--bs-btn-active-color` = "{texto}", `--bs-btn-active-bg` = "{seleccion}", `--bs-btn-active-border-color` = "{texto}",
    `--bs-btn-disabled-color` = "{texto-tenue}", `--bs-btn-disabled-bg` = "{superficie-2}",
    `--bs-btn-disabled-border-color` = "{borde}")),
  list(sel = c(".btn-outline-secondary", ".btn-outline-default"), decl = c(
    `--bs-btn-color` = "{texto-2}", `--bs-btn-bg` = "transparent", `--bs-btn-border-color` = "{borde-control}",
    `--bs-btn-hover-color` = "{texto}", `--bs-btn-hover-bg` = "{hover}", `--bs-btn-hover-border-color` = "{texto}",
    `--bs-btn-focus-shadow-rgb` = "{rgb:foco-color}",
    `--bs-btn-active-color` = "{texto}", `--bs-btn-active-bg` = "{seleccion}", `--bs-btn-active-border-color` = "{texto}",
    `--bs-btn-disabled-color` = "{texto-tenue}", `--bs-btn-disabled-bg` = "{superficie-2}",
    `--bs-btn-disabled-border-color` = "{borde}")),
  # TEMA 6-6: the light outline button is the bar's "Salir" (app.R,
  # btn-outline-light). It sits on the bar: its text and border are the bar's
  # text, never flatly's light grey #ECF0F1.
  list(sel = c(".btn-outline-light"), decl = c(
    `--bs-btn-color` = "{barra-texto}", `--bs-btn-border-color` = "color-mix(in srgb, {barra-texto} 60%, transparent)",
    `--bs-btn-hover-color` = "{barra-texto}", `--bs-btn-hover-bg` = "color-mix(in srgb, {barra-texto} 12%, transparent)",
    `--bs-btn-hover-border-color` = "{barra-texto}",
    `--bs-btn-focus-shadow-rgb` = "{rgb:barra-texto}",
    `--bs-btn-active-color` = "{barra-texto}", `--bs-btn-active-bg` = "color-mix(in srgb, {barra-texto} 20%, transparent)",
    `--bs-btn-active-border-color` = "{barra-texto}",
    `--bs-btn-disabled-color` = "{barra-texto}",
    `--bs-btn-disabled-border-color` = "color-mix(in srgb, {barra-texto} 60%, transparent)")),
  # TEMA 6-6b: the veil behind a modal is the theme's encabezado (Bootstrap
  # paints it black at 50 %), and .text-bg-light's text is the theme's ink
  # (Bootstrap writes color: #000 !important, so the bridge must too).
  list(sel = c(".modal-backdrop"), decl = c(`--bs-backdrop-bg` = "{encabezado}")),
  list(sel = c(".text-bg-light"), decl = c(color = "{texto} !important"))
)

# ── TEMA7: lo común a todos los temas ───────────────────────────────────────
# The few rules every theme gets, Clásico included (Clásico has no bridge:
# Bootstrap keeps flatly's look, except for these): the page's colour on
# <body>, and a 3:1 edge on what you type in or press. Same templates as the
# bridge (roles only, no colour by hand), emitted under each theme's root
# before the bridges, so a bridge may still say more.
# Fields go through :where() (0,1,1): they beat Bootstrap's .form-control
# (0,1,0) but not its :focus, .is-invalid or selectize's .focus (0,2,0),
# which keep their own colour. Buttons only set the variable for the resting
# edge (--bs-btn-border-color); hover, focus and disabled read others.
.HD_PUENTE_COMUN <- list(
  list(sel = "body", decl = c(`background-color` = "{fondo}")),
  list(sel = ":where(.form-control, .form-select, .form-check-input, .selectize-control .selectize-input)",
       decl = c(`border-color` = "{borde-control}")),
  list(sel = c(".btn-secondary", .HD_BTN_DEFAULT_SEL, ".btn-outline-secondary", ".btn-outline-default"),
       decl = c(`--bs-btn-border-color` = "{borde-control}"))
)

# Bootstrap's coloured buttons: fill, the text on it, hover fill (NA: the fill
# mixed 15 % towards `mezcla`, 20 % when pressed: Bootstrap's own rule;
# black under white text, white under dark text, so the text keeps its
# contrast) and the colour of the outline variant (it reads as text on white,
# so a -texto role where the fill is light).
.HD_PUENTE_BOTONES <- list(
  clase    = c("primary",        "success",       "danger",        "warning",     "info"),
  fondo    = c("primario",       "exito",         "peligro",       "aviso",       "info"),
  texto    = c("primario-texto", "texto-inverso", "texto-inverso", "texto",       "texto-inverso"),
  hover    = c("primario-hover", NA,              NA,              NA,            NA),
  mezcla   = c("black",          "black",         "black",         "white",       "black"),
  contorno = c("primario",       "exito-texto",   "peligro-texto", "aviso-texto", "info")
)

# Expand one template for a theme (see .HD_PUENTE_BS).
.tema_puente_valor <- function(tpl, tema) {
  tok <- c(.HD_COMUNES, HD_TEMAS[[tema]]$tokens)
  hex_rgb <- function(rol) {
    h <- tok[[rol]]
    if (is.null(h) || !grepl("^#[0-9A-Fa-f]{6}$", h)) stop("[tema] puente: ", rol, " is not a #rrggbb role", call. = FALSE)
    paste(strtoi(substring(h, c(2, 4, 6), c(3, 5, 7)), 16L), collapse = ", ")
  }
  m <- gregexpr("\\{[^}]+\\}", tpl)
  regmatches(tpl, m) <- list(vapply(regmatches(tpl, m)[[1]], function(x) {
    p <- strsplit(substr(x, 2L, nchar(x) - 1L), ":", fixed = TRUE)[[1]]
    if (length(p) == 1L) {
      if (is.null(tok[[p]])) stop("[tema] puente: unknown role ", p, call. = FALSE)
      paste0("var(--hd-", p, ")")
    } else if (p[1] == "rgb" && length(p) == 2L) hex_rgb(p[2])
    else if (p[1] == "rgba" && length(p) == 3L) paste0("rgba(", hex_rgb(p[2]), ", ", p[3], ")")
    else stop("[tema] puente: bad template ", x, call. = FALSE)
  }, character(1)))
  tpl
}

# Every block of the bridge, buttons included, as list(sel, decl) with the
# templates still unexpanded.
.tema_puente_bloques <- function() {
  b <- .HD_PUENTE_BOTONES
  botones <- lapply(seq_along(b$clase), function(i) {
    f <- paste0("{", b$fondo[i], "}"); t <- paste0("{", b$texto[i], "}")
    h <- if (is.na(b$hover[i])) paste0("color-mix(in srgb, ", f, " 85%, ", b$mezcla[i], ")") else paste0("{", b$hover[i], "}")
    a <- if (is.na(b$hover[i])) paste0("color-mix(in srgb, ", f, " 80%, ", b$mezcla[i], ")") else h
    list(sel = paste0(".btn-", b$clase[i]), decl = c(
      `--bs-btn-color` = t, `--bs-btn-bg` = f, `--bs-btn-border-color` = f,
      `--bs-btn-hover-color` = t, `--bs-btn-hover-bg` = h, `--bs-btn-hover-border-color` = h,
      `--bs-btn-focus-shadow-rgb` = paste0("{rgb:", b$fondo[i], "}"),
      `--bs-btn-active-color` = t, `--bs-btn-active-bg` = a, `--bs-btn-active-border-color` = a,
      `--bs-btn-disabled-color` = t, `--bs-btn-disabled-bg` = f, `--bs-btn-disabled-border-color` = f))
  })
  contornos <- lapply(seq_along(b$clase), function(i) {
    c0 <- paste0("{", b$contorno[i], "}"); f <- paste0("{", b$fondo[i], "}"); t <- paste0("{", b$texto[i], "}")
    list(sel = paste0(".btn-outline-", b$clase[i]), decl = c(
      `--bs-btn-color` = c0, `--bs-btn-border-color` = c0,
      `--bs-btn-hover-color` = t, `--bs-btn-hover-bg` = f, `--bs-btn-hover-border-color` = f,
      `--bs-btn-focus-shadow-rgb` = paste0("{rgb:", b$fondo[i], "}"),
      `--bs-btn-active-color` = t, `--bs-btn-active-bg` = f, `--bs-btn-active-border-color` = f,
      `--bs-btn-disabled-color` = c0, `--bs-btn-disabled-border-color` = c0))
  })
  c(.HD_PUENTE_BS, botones, contornos)
}

# The text of www/hd_tema_bootstrap.css (scripts/generar_temas_css.R).
tema_puente_css <- function() {
  lineas <- c(
    "/* ============================================================================",
    "   www/hd_tema_bootstrap.css: GENERATED from .HD_PUENTE_BS in R/tema_registro.R",
    "   by scripts/generar_temas_css.R. Do not edit by hand.",
    "   Every theme first gets the common block (.HD_PUENTE_COMUN: the page and",
    "   the edge of fields and quiet buttons); then Bootstrap (flatly) re-pointed",
    "   at the theme's roles, only under the themes with puente = TRUE. Clasico",
    "   has no bridge: apart from the common block, Bootstrap stays as it is.",
    "   ========================================================================== */")
  bloque <- function(b, t) {
    raiz <- paste0("html[data-hd-tema=\"", t, "\"]")
    sel <- if (identical(b$sel, "")) raiz else paste(raiz, b$sel)   # one selector per line
    sel <- c(if (length(sel) > 1L) paste0(sel[-length(sel)], ","), paste0(sel[length(sel)], " {"))
    val <- vapply(unname(b$decl), .tema_puente_valor, character(1), tema = t)
    c(sel, paste0("  ", names(b$decl), ": ", val, ";"), "}")
  }
  for (t in names(HD_TEMAS)) {
    lineas <- c(lineas, "", paste0("/* ", t, ": comun */"))
    for (b in .HD_PUENTE_COMUN) lineas <- c(lineas, bloque(b, t))
  }
  for (t in names(HD_TEMAS)[vapply(HD_TEMAS, function(x) isTRUE(x$puente), logical(1))]) {
    lineas <- c(lineas, "", paste0("/* ", t, " */"))
    for (b in .tema_puente_bloques()) lineas <- c(lineas, bloque(b, t))
  }
  c(lineas, "")
}

# ── Para app.R ───────────────────────────────────────────────────────────────

# The one Bootstrap theme of every page (it was written three times in app.R).
# No per-session Sass: themes switch through the CSS custom properties.
hd_bs_theme <- function() {
  bslib::bs_theme(version = 5, bootswatch = "flatly",
                  primary = HD_TEMAS$clasico$tokens$primario)
}

# ── PERF5: that theme, compiled ahead (no Sass in a new process) ─────────────
# Compiling hd_bs_theme() costs ~0.7 s of CPU on the first page of every new
# process (a cold start on Connect Cloud). Five dependencies depend on it:
# bootstrap and four that shiny/bslib compile with the session's theme
# (bslib-component-css, selectize, bootstrap-datepicker, shiny-sass).
# scripts/generar_bootstrap_css.R captures them from a live session with
# hd_bs_theme() into www/hd_bs/, byte for byte, each with its version + ".1"
# so it wins over the one compiled at run time wherever it sits on the page
# (resolveDependencies keeps the highest). The pages then pass bslib's own
# precompiled theme, bs_theme(version = 5), which compiles nothing.
# Decided ONCE per process, for the 3 pages (app, login, invitation): with
# no manifest, other package versions, another theme or any error, the pages
# use hd_bs_theme() exactly as before, and the log says so in one fixed line.
HD_BS_PAQUETES  <- c("bslib", "sass", "shiny", "shinyWidgets", "htmltools")
HD_BS_TEMATICAS <- c("bootstrap", "bslib-component-css", "selectize", "bootstrap-datepicker", "shiny-sass")
# Which of them each page asks for by itself (measured live,
# test_perf5_ui_real_igual): a page gets only its own, so the precompiled
# page links exactly the files the Sass one did. A page that starts using
# another kind of control fails that test until it is added here.
HD_BS_PAGINAS <- list(
  app        = HD_BS_TEMATICAS,
  login      = c("bootstrap", "shiny-sass", "selectize"),
  invitacion = c("bootstrap", "shiny-sass"))
.hd_bs_huella <- function() {   # what the compiled CSS depends on, besides the packages
  t <- hd_bs_theme()
  paste(bslib::theme_version(t), bslib::theme_bootswatch(t) %||% "", HD_TEMAS$clasico$tokens$primario, sep = "|")
}
.hd_bs_dir <- function() file.path(Sys.getenv("HD_APP_DIR", getwd()), "www", "hd_bs")
.hd_bs_evaluar <- function(dir) {
  man_p <- file.path(dir, "manifiesto.json")
  if (!file.exists(man_p)) return(list(ok = FALSE, motivo = paste("no existe", man_p)))
  man <- jsonlite::fromJSON(man_p, simplifyVector = FALSE)
  inst <- vapply(HD_BS_PAQUETES, function(p) as.character(utils::packageVersion(p)), character(1))
  esp  <- vapply(HD_BS_PAQUETES, function(p) as.character(man$versiones[[p]] %||% "?"), character(1))
  if (!identical(unname(esp), unname(inst)))
    return(list(ok = FALSE, motivo = paste0("versiones distintas: ",
      paste(sprintf("%s %s (manifiesto %s)", HD_BS_PAQUETES, inst, esp)[esp != inst], collapse = ", "))))
  if (!identical(man$huella, .hd_bs_huella()))
    return(list(ok = FALSE, motivo = paste0("el tema cambió: ", .hd_bs_huella(), " (manifiesto ", man$huella, ")")))
  faltan <- names(man$archivos)[!file.exists(file.path(dir, names(man$archivos)))]
  if (length(faltan)) return(list(ok = FALSE, motivo = paste("faltan", length(faltan), "archivos, p. ej.", faltan[1])))
  deps <- readRDS(file.path(dir, "dependencias.rds"))
  if (!identical(sort(vapply(deps, `[[`, character(1), "name")), sort(HD_BS_TEMATICAS)))
    return(list(ok = FALSE, motivo = "dependencias.rds no trae las 5 dependencias"))
  deps <- lapply(deps, function(d) { d$src <- list(file = normalizePath(file.path(dir, d$src$file), winslash = "/")); d })
  list(ok = TRUE, deps = deps, motivo = "")
}
.hd_bs_decidir <- function(dir = .hd_bs_dir()) {
  d <- tryCatch(.hd_bs_evaluar(dir), error = function(e) list(ok = FALSE, motivo = paste("error:", conditionMessage(e))))
  if (isTRUE(d$ok)) message("[PERF5] tema precompilado: ", length(d$deps), " dependencias de www/hd_bs, sin Sass")
  else message("[PERF5] AVISO: SE USA SASS (respaldo, mas lento) -- ", d$motivo,
               " -- regenerar con scripts/generar_bootstrap_css.R")
  d
}
# The process's one decision (kept in an option: rule 29 keeps this file to
# literal data and functions).
hd_bs_decision <- function() {
  d <- getOption("hd.perf5.decision")
  if (is.null(d)) { d <- .hd_bs_decidir(); options(hd.perf5.decision = d) }
  d
}
hd_bs_tema <- function() if (isTRUE(hd_bs_decision()$ok)) bslib::bs_theme(version = 5) else hd_bs_theme()
hd_bs_dependencias <- function(pagina = c("app", "login", "invitacion")) {
  pagina <- match.arg(pagina)
  d <- hd_bs_decision()
  if (!isTRUE(d$ok)) return(NULL)
  Filter(function(x) x$name %in% HD_BS_PAGINAS[[pagina]], d$deps)
}

# The browser side of the theme (TEMA stage 5), one line of JavaScript:
#  - first paint: the default theme, or the one this browser last saw for
#    the last client it showed (localStorage "hd-tema:<client>"), if it is
#    in the closed list. Only a convenience: no storage (private window,
#    blocked) paints the default and the server corrects it;
#  - the server's "hdTema" message ({tema, cliente}) sets the attribute and
#    remembers it per client. Anything not in the list is the default.
.tema_js <- function() {
  lista <- paste0("['", paste(names(HD_TEMAS), collapse = "','"), "']")
  paste0(
    "(function(){var L=", lista, ",D='", HD_TEMA_OMISION, "',h=document.documentElement;",
    "function ok(t){return L.indexOf(t)>=0?t:D;}",
    "var t=D;try{var c=localStorage.getItem('hd-tema-cliente');",
    "if(c)t=ok(localStorage.getItem('hd-tema:'+c));}catch(e){}",
    "h.setAttribute('data-hd-tema',t);",
    "function reg(){if(!(window.Shiny&&Shiny.addCustomMessageHandler))return false;",
    "Shiny.addCustomMessageHandler('hdTema',function(m){var v=ok(m&&m.tema);",
    "h.setAttribute('data-hd-tema',v);",
    "try{if(m&&m.cliente){localStorage.setItem('hd-tema:'+m.cliente,v);",
    "localStorage.setItem('hd-tema-cliente',m.cliente);}}catch(e){}});return true;}",
    "if(!reg())document.addEventListener('DOMContentLoaded',reg);})();")
}

# Goes in a page's header: the generated tokens and the theme attribute.
# tags$head() is hoisted into <head>, so the attribute is set while the page
# parses, before anything paints, and no server message is needed for it:
# nothing here can hold up the start. The CSS does not depend on it either
# (:root carries the default theme). The server's message changes it later.
tema_head <- function() {
  htmltools::tags$head(
    htmltools::tags$link(rel = "stylesheet", type = "text/css",
                         href = paste0("hd_temas.css?v=", HD_TEMAS_CSS_VERSION)),
    htmltools::tags$link(rel = "stylesheet", type = "text/css",
                         href = paste0("hd_clasico_legado.css?v=", HD_TEMAS_CSS_VERSION)),
    # The Bootstrap bridge: rules only under themes with puente = TRUE.
    htmltools::tags$link(rel = "stylesheet", type = "text/css",
                         href = paste0("hd_tema_bootstrap.css?v=", HD_TEMAS_CSS_VERSION)),
    # A seasonal theme's ornament (Navidad): drawn only where --hd-adorno-contenido says.
    htmltools::tags$link(rel = "stylesheet", type = "text/css",
                         href = paste0("hd_temporada.css?v=", HD_TEMAS_CSS_VERSION)),
    htmltools::tags$script(htmltools::HTML(.tema_js())),
    hd_iconos_head()
  )
}

# An icon: the Rosa on the bar's navy, in the emblem's colour, both from the
# theme Marca (the brand's: an icon shows before anyone is known). `radio` is
# the corner as a share of the side (0 = square, iOS rounds it itself).
hd_icono_svg <- function(tam, simple = TRUE, radio = 0.25) {
  tk <- tema_tokens("marca")
  fondo <- tk[["barra-fondo"]]; oro <- tk[["emblema"]]
  emb <- hd_emblema(tam * 0.74, simple = simple, color = oro, centro = fondo, clase = "e")
  emb <- sub("<svg ", sprintf('<svg x="%s" y="%s" ', tam * 0.13, tam * 0.13), emb, fixed = TRUE)
  sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="%s" height="%s" viewBox="0 0 %s %s"><rect width="%s" height="%s" rx="%s" fill="%s"/>%s</svg>',
          tam, tam, tam, tam, tam, tam, tam * radio, fondo, emb)
}

# The browser and phone icons (the Rosa on navy, scripts/generar_iconos.R),
# for every page: the app (through tema_head()), the sign-in page and the
# pages above secure_app (app.R). The version follows the theme sheet's, so a
# regenerated icon is not served stale from the browser's cache.
hd_iconos_head <- function() {
  v <- HD_TEMAS_CSS_VERSION
  htmltools::tagList(
    htmltools::tags$link(rel = "icon", type = "image/svg+xml", href = paste0("favicon.svg?v=", v)),
    htmltools::tags$link(rel = "icon", type = "image/png", sizes = "32x32", href = paste0("favicon-32.png?v=", v)),
    htmltools::tags$link(rel = "icon", type = "image/png", sizes = "16x16", href = paste0("favicon-16.png?v=", v)),
    htmltools::tags$link(rel = "apple-touch-icon", sizes = "180x180", href = paste0("apple-touch-icon.png?v=", v)),
    # The home screen (Luis, 2026-12-25; reportes/VEL_sesion_telefono_paso0.md
    # §3): full screen, its name and the bar's navy. www/manifest.json takes
    # start_url and scope relative to itself: the app's own path on any host.
    htmltools::tags$link(rel = "manifest", href = paste0("manifest.json?v=", v)),
    htmltools::tags$meta(name = "apple-mobile-web-app-capable", content = "yes"),
    htmltools::tags$meta(name = "mobile-web-app-capable", content = "yes"),
    htmltools::tags$meta(name = "apple-mobile-web-app-title", content = "HopDesk"),
    htmltools::tags$meta(name = "theme-color", content = tema_tokens("marca")[["barra-fondo"]])
  )
}
