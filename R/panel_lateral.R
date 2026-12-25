# =============================================================================
# R/panel_lateral.R -- one side panel for the Asesor and for Notas (Luis,
# 2026-12-25 PM)
#
#   - There is nothing on screen until the user opens the function from its
#     entry in the menu (☰). That click opens the panel.
#   - The panel sits on one side (Asesor right, Notas left), under the navbar,
#     and its width is dragged from its inner edge: 340 px at first, 280 px
#     at least, at most half the window. The width is remembered per panel
#     (localStorage); whether it was open is not.
#   - Two buttons in its header: Ocultar and Cerrar. Cerrar closes it with
#     nothing left. Ocultar leaves two small bubbles, the function's icon
#     (opens it again) and an «x» (closes it).
#   - The bubbles live bottom-right, always above Shiny's notifications
#     (www/panel_lateral.js follows their height in --hd-avisos-alto), and
#     left of an open right panel. The room the tabs keep at their foot
#     (--hd-notas-reserva) still applies. On a narrow screen they wait while
#     a panel is open (it takes the whole width).
#   - On a narrow screen a panel takes the whole width and only one is open
#     at a time: opening one hides the other.
#
# The moves are the browser's (www/panel_lateral.js, window.hdPanel); the server
# hears each state in input hdpanel_<id> ("abierto" | "oculto" | "cerrado",
# id with "-" as "_") and can open one with panel_lateral_abrir(session, id).
#
# A panel drawn with cerrar = FALSE (the staff advisor) has no Cerrar and no
# «x»: it starts hidden, its bubble is on screen from the first moment and
# goes first in the dock, and anything that would close it (hdPanel.cerrar,
# alternar, the server's «cerrar») hides it instead.
# =============================================================================

PANEL_LATERAL_ANCHO <- list(inicial = 340L, minimo = 280L, maximo = 0.5)

# The input a panel reports its state to.
panel_lateral_input <- function(id) paste0("hdpanel_", gsub("-", "_", id, fixed = TRUE))

# Opens a panel from the server (e.g. a link elsewhere in the app).
panel_lateral_abrir <- function(session, id) session$sendCustomMessage("hd-panel", list(id = id, paso = "abrir"))

# The JS of a menu entry or a button that opens the panel. In the menu (☰)
# the collapsed navbar closes first, as the phone's «Notas del mes» did.
panel_lateral_abrir_js <- function(id, menu = FALSE)
  # From a ☰ entry: the ☰ panel closes first, by its own button (its JS in
  # R/ui_components.R closes it only for tab links, outside clicks and Esc).
  paste0(if (menu) "var n = document.querySelector('nav.navbar.hd-menu-abierto'), b = document.getElementById('hd-menu-btn'); if (n && b) b.click(); " else "",
         sprintf("return hdPanel.abrir('%s');", id))

# A side panel. `id`: its DOM id; `lado`: "der" | "izq"; `titulo`: text;
# `icono`: a fontawesome name, for its bubble; `cabecera`: extra buttons
# before Ocultar/Cerrar; `cerrar`: FALSE for a panel that can only be hidden
# (no Cerrar, no «x», its bubble always on screen); `...`: the body.
panel_lateral <- function(id, lado = c("der", "izq"), titulo, icono, ..., cabecera = NULL, cerrar = TRUE) {
  lado <- match.arg(lado)
  cerrar <- !isFALSE(cerrar)
  shiny::div(
    id = id, class = paste0("hd-panel hd-panel-", lado), `data-estado` = if (cerrar) "cerrado" else "oculto",
    `data-cerrable` = if (cerrar) NULL else "0",
    `data-icono` = as.character(shiny::icon(icono)), `data-titulo` = titulo,
    role = "complementary", `aria-label` = titulo,
    shiny::div(class = "hd-panel-borde", `aria-hidden` = "true"),
    shiny::div(class = "hd-panel-cab",
      shiny::tags$strong(class = "hd-panel-titulo", titulo),
      cabecera,
      shiny::tags$button(type = "button", class = "btn btn-outline-secondary btn-sm hd-panel-ocultar",
                         onclick = sprintf("return hdPanel.ocultar('%s');", id),
                         shiny::icon("eye-slash"), " ", tr("comun.panel.ocultar")),
      if (cerrar) shiny::tags$button(type = "button", class = "btn btn-outline-secondary btn-sm hd-panel-cerrar",
                         onclick = sprintf("return hdPanel.cerrar('%s');", id),
                         `aria-label` = tr("comun.panel.cerrar"), title = tr("comun.panel.cerrar"),
                         shiny::icon("xmark"))),
    shiny::div(class = "hd-panel-cuerpo", ...))
}

# Once per page: the styles, the script and the bubbles' dock.
panel_lateral_base <- function() {
  shiny::tagList(
    shiny::tags$style(shiny::HTML(paste0(
      ".hd-panel{display:none;position:fixed;top:var(--hd-barra-alto);bottom:0;width:", PANEL_LATERAL_ANCHO$inicial, "px;",
      "max-width:100vw;z-index:1040;background:var(--hd-superficie);color:var(--hd-texto);",
      "box-shadow:var(--hd-sombra);flex-direction:column}",
      ".hd-panel[data-estado='abierto']{display:flex}",
      ".hd-panel-der{right:0;border-left:1px solid var(--hd-borde)}",
      ".hd-panel-izq{left:0;border-right:1px solid var(--hd-borde)}",
      ".hd-panel-borde{position:absolute;top:0;bottom:0;width:6px;cursor:ew-resize;z-index:2}",
      ".hd-panel-der .hd-panel-borde{left:-3px}",
      ".hd-panel-izq .hd-panel-borde{right:-3px}",
      ".hd-panel-borde:hover,.hd-panel.arrastrando .hd-panel-borde{background:var(--hd-borde)}",
      ".hd-panel.arrastrando{user-select:none}",
      ".hd-panel-cab{display:flex;align-items:center;gap:6px;padding:8px 10px;border-bottom:1px solid var(--hd-borde);",
      "background:var(--hd-superficie-2)}",
      ".hd-panel-titulo{flex:1;min-width:0;overflow:hidden;text-overflow:ellipsis;white-space:nowrap}",
      ".hd-panel-ocultar{font-weight:600}",
      ".hd-panel-cuerpo{flex:1;min-height:0;display:flex;flex-direction:column;overflow-y:auto}",
      # the bubbles: bottom-right, above Shiny's notices (their height, set by
      # www/panel_lateral.js), left of an open right panel, above the Panorama Cinta
      "#hd-burbujas{position:fixed;right:16px;bottom:calc(16px + var(--hd-avisos-alto));z-index:1041;",
      "display:flex;flex-direction:column;align-items:flex-end;gap:6px}",
      "body:has(.hd-panel-der[data-estado='abierto']) #hd-burbujas{right:calc(var(--hd-panel-der-ancho) + 16px)}",
      "body:has(.tab-pane.active .hd-panorama .pan-cinta) #hd-burbujas{bottom:calc(var(--pan-cinta-alto) + 28px + var(--hd-avisos-alto))}",
      # with reduced motion the Cinta wraps and grows: a fixed, higher place (as T49 did)
      "@media (prefers-reduced-motion: reduce){body:has(.tab-pane.active .hd-panorama .pan-cinta) #hd-burbujas{bottom:calc(90px + var(--hd-avisos-alto))}}",
      ".hd-burbuja-par{display:flex;gap:4px}",
      ".hd-burbuja{width:36px;height:36px;border-radius:50%;padding:0;display:inline-flex;align-items:center;",
      "justify-content:center;box-shadow:var(--hd-sombra)}",
      ".hd-burbuja-x{width:24px;height:24px;align-self:flex-end;font-size:.7rem}",
      # a narrow screen: the whole width, one at a time (www/panel_lateral.js)
      # (and while one is open there, the other's bubbles would sit on its foot: they wait)
      "@media (max-width: 767.98px){.hd-panel{width:100vw !important;left:0;right:0}.hd-panel-borde{display:none}",
      "body:has(.hd-panel[data-estado='abierto']) #hd-burbujas{display:none}}",
      ":root{--hd-panel-der-ancho:", PANEL_LATERAL_ANCHO$inicial, "px;--hd-avisos-alto:0px}"))),
    shiny::tags$script(src = "panel_lateral.js?v=3"),
    shiny::div(id = "hd-burbujas", `aria-live` = "polite",
               `data-abrir` = tr("comun.panel.abrir"), `data-cerrar` = tr("comun.panel.cerrar"),
               `data-minimo` = PANEL_LATERAL_ANCHO$minimo, `data-maximo` = PANEL_LATERAL_ANCHO$maximo,
               `data-inicial` = PANEL_LATERAL_ANCHO$inicial))
}
