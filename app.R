# =============================================================================
# app.R
# =============================================================================

# PERF10 (2026-12-10): R's JIT compiler off for this process, as the very first
# thing app.R does. With it on (R's default, level 3), the first session after
# a process start spent ~27 s compiling server() and every *Server before the
# app page loaded, plus ~6.5 s more inside it (tablas/reportes/PERF9b_LISTO.md).
# Measured off (tablas/reportes/PERF10_LISTO.md, 3 rounds against "as today"):
# the first opening's datos came 38.6 s sooner, warm openings and the Flujo were
# no slower, and ~26 MB less memory stayed live. Our code spends its time in
# packages (already compiled when installed) and in S3, not in R loops of its
# own, so running it interpreted costs nothing measurable. It must run before
# the first session; nothing in app.R or R/ may turn the JIT back on
# (tests/test_perf10_jit.R guards both). Shiny's autoload of R/ is off
# (R/_disable_autoload.R, PERF19): this file is the only loader, in prod as in
# the tests, and the costly compiling is the first session's, which always
# comes after this line.
invisible(compiler::enableJIT(0))

# Bootstrap: ALWAYS source global.R, unconditionally, on every app.R launch.
#
# CRITICAL FIX (found 2026-08-27): this used to be
# `if (!exists("S3_KEYS", envir = .GlobalEnv)) source("R/global.R")` -- a
# guard meant only to avoid a harmless double-source in the
# source("R/global.R") + runApp() dev workflow. Its real effect: in any
# persistent R session (an RStudio console kept open across multiple
# presses of "Run App"), S3_KEYS survives from the FIRST run, so every
# later "Run App" in that same session silently skipped reloading
# global.R -- and, critically, R/persistence.R too, since persistence.R is
# ONLY ever source()'d from inside global.R (line ~98), never directly by
# app.R. Every code fix landing in persistence.R or global.R itself
# (including the cross-tenant .app_data_cache isolation fix a few commits
# before this one, AND the .load_proveedores_raw fix) would sit correctly
# on disk but NEVER ACTUALLY LOAD into that session -- while fixes in
# files app.R sources unconditionally below (pagar_hoy_module.R,
# audit_log_viewer_module.R, ...) took effect immediately, producing the
# exact confusing split this incident showed: some fixes "worked", others
# silently didn't, with no error anywhere. Worse, .app_data_cache itself
# (reset to list() at the top of global.R) never got a fresh start either,
# so stale/cross-client cache entries from earlier in the session outlived
# any number of "Run App" clicks -- full data appearing to "vanish" again
# after every relaunch, not just once.
# global.R only does idempotent work (library() calls, readRenviron(),
# constant/function (re)definitions) -- there is no correctness reason to
# ever skip re-running it, only a now-proven-dangerous one.
options(hdt.esperar_vista = TRUE)   # T102: a table's data go only once it can be seen (R/hd_table.R)
source("R/s3_lote.R")   # PERF2: the S3 reads of Phase 1 / Phase 2 in one batch
source("R/apertura_lecturas.R")   # T171: the tables a session could not read when it opened
source("R/global.R")

source("R/pagar_hoy_module.R")
source("R/search_module.R")
source("R/escalera_vencimientos.R")   # T154: the maturity ladder (Vencidos · Escalera)
source("R/vencidos_module.R")
source("R/ic_mapa_llave.R")
source("R/treasury_map_module.R")
source("R/reporte_module.R")
source("R/audit_sticky_ui.R")
source("R/audit_log_viewer_module.R")
source("R/pagos_audit_viewer_module.R")
# T31: the account checks (user name, name, job title, e-mail, password) and
# the unique user name, shared by the activation page and Usuarios.
source("R/usuarios_cuentas.R")
source("R/correos_pendientes.R")   # Correo del usuario (2): the queue of an account with no e-mail
source("R/mi_correo.R")            # Correo del usuario (4): the user registers their own e-mail (☰ panel)
# T31: "¿Olvidaste tu contraseña?" -- request, link, new password, alerts.
source("R/auth_reset.R")
# T162: the failed sign-in limit (auth_check_credentials() calls it).
source("R/login_intentos.R")
source("R/sesion_pase.R")      # sesión persistente: the signed pass in an HttpOnly cookie
source("R/passkeys.R")         # passkeys (huella o Face ID): WebAuthn on top of the pass; off without HOPDESK_PASSKEY_RP
source("R/passkeys_modulo.R")  # passkeys: «Huella o Face ID» in the ☰ panel (register, list, remove)
source("R/multifirma.R")       # multi-signature core: configuration, proposals, signatures, apply
source("R/multifirma_intervencion.R")   # the HopDesk intervention in a multifirma (requests, key, notice, apply)
source("R/multifirma_intervencion_staff.R")   # its screen for HopDesk, in Niveles › Solicitudes
source("R/actualizador.R")     # Luis 2026-12-22: local updater for a client whose ERP is behind a VPN
source("R/tiers_module.R")
source("R/empresas_module.R")
source("R/interco_module.R")
source("R/visor_documentos.R")       # T153: document viewer (Requisiciones, Pasivos)
source("R/requisiciones_module.R")
# Panorama (front B): its data, Publicar (with front C's Alertas del equipo),
# and the screen. T15 sources app.R directly, so a module missing here is a
# start-up failure there even when shinyapps' autoload would have found it.
source("R/avisos_alertas_module.R")
source("R/avisos_correo_vigia.R")   # T80b: the weekly email not gone out, in Panorama
source("R/notificaciones.R")         # T138 F3: the Notificaciones email's queue, recipients and vigía
# Banxico FIX (USD/MXN): Panorama's Cinta, Exportar, the Pasivos wizard and the
# approximate USD amounts. Without this line T15 would not see it, and every
# caller (each wraps it in tryCatch) would quietly show nothing.
source("R/fx_banxico.R")
# The rate of each currency against the base, with its origin (Banxico,
# crossed, typed by the user today): Flujo's preview and Exportar.
source("R/fx_tipos.R")
# T116 F3: the market's rates for Panorama's «Tipos» and «Tasas» -- global
# caches filled by a child process; Panorama only reads them.
source("R/mercado_datos.R")
# The Agenda's rows, read by Panorama and the Agenda alike (T60).
source("R/agenda_filas.R")
source("R/panorama_datos.R")
source("R/panorama_publicar_module.R")
source("R/panorama_historial_module.R")   # T95c
source("R/panorama_module.R")
# Asesor con IA (ASESOR_IA_paso1): pilot only, dev bucket; nothing shows elsewhere.
source("R/asesor_codigos.R")
source("R/asesor_contexto.R")
source("R/asesor_autorizados.R")
source("R/asesor_exportaciones.R")
source("R/asesor_exportaciones_pantalla.R")
source("R/asesor_herramientas.R")
source("R/asesor_staff_herramientas.R")
source("R/asesor_staff_contexto.R")
source("R/asesor_consumo.R")
source("R/asesor_api.R")
source("R/asesor_module.R")
source("R/asesor_staff_module.R")
source("R/asesor_bitacora.R")
source("R/asesor_bitacora_visor.R")
source("R/asesor_accesos.R")
source("R/panel_lateral.R")
source("R/staging_browse_module.R")
source("R/pasivos_engine.R")   # T109: the engine of the wizard, the Lista and the costs -- it relied on shinyapps' autoload, so arranque_app.R (T15) had none
source("R/pasivos_table_pivot.R")
source("R/pasivos_table_styles.R")
source("R/pasivos_rates.R")
source("R/pasivos_wizard_validate.R")
source("R/pasivos_wizard_steps.R")
source("R/pasivos_wizard_module.R")
source("R/pasivos_edit_confirm_module.R")
source("R/pasivos_list_module.R")
source("R/pasivos_deuda.R")
source("R/pasivos_table_module.R")
source("R/cashflow_preview_module.R")
source("R/diagnostico_cliente.R")   # VEL-CLIC: the browser's clicks and JS errors, one line each in the log
source("R/perfil_apertura.R")   # PERF19a: [PERFIL], where R spends an opening (off: HOPDESK_PERFIL_APERTURA=0)
source("R/tema_registro.R")   # TEMA: hd_bs_theme(), tema_head() (used by ui below)
source("R/movil_pestanas.R")   # MÓVIL F2: the ☰ entries a phone shows, per person
# bancos_parser.R / bancos_persistence.R / bancos_module.R sourced in global.R

diag_linea_version()   # PERF14: "[VERSION] utc=… <hash>" once per process, if the deploy wrote VERSION (R/diagnostico_cliente.R)

AR_CONFIG <- list(
  ledger       = "AR",
  title        = "Cuentas por cobrar",
  title_prefix = "Cobros esperados",
  party_label  = "Cliente",
  code_col     = "Código de cliente",
  sap_endpoint = "Invoices"
)

AP_CONFIG <- list(
  ledger       = "AP",
  title        = "Cuentas por pagar",
  title_prefix = "Pagos programados",
  party_label  = "Proveedor",
  code_col     = "Código de proveedor",
  sap_endpoint = "PurchaseInvoices"
)

# Panorama (front B). Luis, 2026-11-10: Panorama is everyone's home screen;
# he approved it on 2026-11-12 (B4). FALSE puts the Calendar back as home.
PANORAMA_ES_INICIO <- TRUE

# The client tabs: the ones a staff user only sees inside a client context
# (admin deployment) and a tier's tab list chooses from. One list for the
# first paint (menu_css_inicial) and the menu's one observer (T87-M8).
HD_PESTANAS_FINANCIERAS <- c("PAN", "CAL", "VEN", "PH", "BNC", "IC", "PSV", "REQ", "FC", "RPT")
# HOTFIX2 (2026-12-22): app.R corre en su propio entorno en shinyapps; las
# funciones de R/ (movil_pestanas_opciones) viven en el global y no la veían:
# «object HD_PESTANAS_FINANCIERAS not found» tumbaba la sesión al entrar.
assign("HD_PESTANAS_FINANCIERAS", HD_PESTANAS_FINANCIERAS, envir = globalenv())

# ── UI ─────────────────────────────────────────────────────────────────────────
ui <- bslib::page_navbar(
  title    = tagList(HTML(hd_emblema(22)), "HopDesk"),   # the Rosa in the theme's role `emblema`
  window_title = "HopDesk",
  theme    = hd_bs_tema(),   # PERF5: precompiled (www/hd_bs) or hd_bs_theme(), decided once per process
  fillable = TRUE,
  id       = "nav",
  selected = if (PANORAMA_ES_INICIO) "PAN" else "CAL",
  header   = tagList(
    hd_bs_dependencias(),   # PERF5: the 5 theme dependencies compiled ahead (NULL with the fallback)
    shinyjs::useShinyjs(),
    app_styles(),
    app_scripts(),
    tags$link(rel = "stylesheet", type = "text/css", href = "cashflow_preview.css?v=7"),
    # MÓVIL F2 punto 4: the Calendario on a phone, a compact month with dots and the
    # chosen day listed under it (www/cal_movil.*; a laptop sees nothing new).
    tags$link(rel = "stylesheet", type = "text/css", href = "cal_movil.css?v=1"), tags$script(src = "cal_movil.js?v=1"),
    # MÓVIL F3 parte 2: a requisition's detail on a phone (full screen, 44 px
    # decision buttons; www/req_movil.css; a laptop sees nothing new).
    tags$link(rel = "stylesheet", type = "text/css", href = "req_movil.css?v=1"),
    tema_head(),   # theme tokens (www/hd_temas.css) + <html data-hd-tema>, R/tema_registro.R
    # T88-1b: the loading overlay on the app page too, in <head> so it paints before the first frame (www/overlay_init.js)
    tags$head(tags$script(src = "overlay_init.js?v=14", `data-pagina` = "app")),
    # T107: every button answers the instant it is clicked (www/hd_botones.js;
    # hd_boton(), hd_boton_listo() and HD_BOTONES_SIN_ESPERA in R/ui_components.R).
    tags$head(tags$link(rel = "stylesheet", type = "text/css", href = "hd_botones.css?v=1"),
              tags$script(src = "hd_botones.js?v=1")),
    tags$head(tags$script(src = "hd_diagnostico.js?v=6", `data-pagina` = "app")),   # VEL-CLIC + VEL-TIEMPO + PERF9 (R/diagnostico_cliente.R)
    # Passkeys: hdPasskeyCrear / hdPasskeyFirmar; the ☰ line shows only where the browser can.
    tags$head(tags$script(src = "passkeys.js?v=2"),
              tags$style(HTML(".hd-passkey-boton{display:none!important}html.hd-passkey-si .hd-passkey-boton{display:block!important}"))),
    # Brand tokens (navy, gold, Fraunces) and Panorama, each under its root class.
    tags$link(rel = "stylesheet", type = "text/css", href = "hd_marca.css?v=3"),   # TEMA 6-5: --hd-sube-tinta; TEMA7: borde, sombra
    tags$link(rel = "stylesheet", type = "text/css", href = "panorama.css?v=13"),   # Urgente en cobre; Ver más (2026-12-22); Publicar con imágenes y tablas (2026-12-22); Publicar: tipos 5 o 3+2, vista previa fija; emblema Rosa: big figures lining + tabular; TEMA 6-5: colours by variable; 6-10: gold as text = acento-texto; T158: the Clima's why tooltip; TEMA7: sombra-flotante
    tags$script(src = "panorama.js?v=4"),   # Urgente: Ver más cuando la línea se corta (2026-12-22); T158: the Clima's why tooltip
    tags$link(rel = "stylesheet", type = "text/css", href = "hd_movil.css?v=4"),   # MÓVIL F0: a phone (<= 768 px) lays every tab out at its own width
    tags$script(src = "hd_barra_movil.js?v=3"),   # MÓVIL F2: on a phone the band keeps ☰ and ⋯; ⋯ opens a sheet with the rest (moves nodes, never clones)
    # Hide shinymanager's default floating session/logout widget (uses .mfb-* classes)
    tags$style(HTML("[id*=shinymanager],[class*=shinymanager],[class*=mfb-]{display:none!important}")),
    # T87-M8: every menu entry is born hidden, in every deployment; the first
    # paint (menu_css_inicial) and the menu's one observer show what may be
    # seen (R/tier_registry.R).
    tags$style(HTML(HD_MENU_CSS_OCULTO)),
    tags$script(HTML("
      $(document).on('shiny:connected', function() {
        function hideSmWidgets() {
          document.querySelectorAll('[id*=\"shinymanager\"],[class*=\"shinymanager\"],[class*=\"mfb-\"]')
            .forEach(function(e){ e.style.setProperty('display','none','important'); });
        }
        hideSmWidgets();
        new MutationObserver(hideSmWidgets)
          .observe(document.body, {childList:true, subtree:true});
      });
    ")),
    tags$script(HTML("
      Shiny.addCustomMessageHandler('updateTabLabel', function(msg) {
        var attempts = 0;
        function tryUpdate() {
          var all = document.querySelectorAll('#' + msg.tabsetId + ' [data-value]');
          var found = false;
          for (var i = 0; i < all.length; i++) {
            if (all[i].getAttribute('data-value') === msg.value) {
              all[i].textContent = msg.label;
              found = true;
              break;
            }
          }
          if (!found && attempts < 10) { attempts++; setTimeout(tryUpdate, 150); }
        }
        tryUpdate();
      });
    ")),
    tags$script(HTML("
      $(document).on('shiny:connected', function() {
        // val is optional — provided by shown.bs.tab via event.target.
        // Without it we fall back to querying the active element, checking
        // both regular nav-links and dropdown-items (bslib nav_menu children).
        function syncBar(val) {
          if (val === undefined) {
            var active = document.querySelector('.nav-link.active') ||
                         document.querySelector('.dropdown-item.active');
            val = active ? (active.getAttribute('data-value') || '') : '';
          }
          var bar     = document.querySelector('.control-bar');
          // The Reporte keeps the band and its ☰ like every tab (D2, 2026-12-21):
          // its actions are a strip under the band (R/reporte_module.R).
          var rptWrap = document.getElementById('rpt-rpt_main_wrap');
          var noBar   = val === 'RPT' || val === 'TIERS' || val === 'EMP' || val === 'PAN';
          if (bar)     bar.style.display    = noBar ? 'none' : '';
          if (bar)     bar.classList.toggle('cb-mode-cal', val === 'CAL');
          if (rptWrap) rptWrap.style.display = (val === 'RPT') ? 'block' : 'none';
        }
        // Only react to outer navbar tab switches — inner tabsets (e.g., company
        // tabs inside Agenda de Hoy) also fire shown.bs.tab and would incorrectly
        // un-hide the control bar with their company-name data-values.
        $(document).on('shown.bs.tab', function(e) {
          if ($(e.target).closest('nav.navbar').length) {
            syncBar(e.target.getAttribute('data-value') || '');
          }
        });
        setTimeout(syncBar, 200);
        // shiny:idle fires after Shiny finishes initial processing — reliably
        // catches the case where 200ms wasn't enough on slow connections.
        $(document).one('shiny:idle', function() { syncBar(); });
      });
    ")),
    tags$script(HTML("
      // Keep-alive: ping Shiny every 90s so the WebSocket never idles out.
      // Browsers throttle background timers when the tab is hidden, but 90s
      // is short enough that even a 10x throttle stays under proxy timeouts.
      setInterval(function() {
        if (Shiny.shinyapp && Shiny.shinyapp.isConnected()) {
          Shiny.setInputValue('.__keepalive__', Math.random());
        }
      }, 90000);
    ")),
    tags$script(HTML("
      // IC code-to-name lookup — populated by server via 'icLookupData' message.
      // Keyed as: icLookup[ledger][ini][numericCode] = 'Company Name'
      window.icLookup = {};

      Shiny.addCustomMessageHandler('icLookupData', function(data) {
        window.icLookup = data;
        // Update every visible IC input immediately after lookup is loaded
        document.querySelectorAll('input[type=\"text\"]').forEach(function(inp) {
          if (/^ic_(ar|ap)_[A-Z]+_\\d+$/.test(inp.id)) _icUpdateLabel(inp);
        });
      });

      function _icUpdateLabel(input) {
        var m = input.id.match(/^ic_(ar|ap)_([A-Z]+)_(\\d+)$/);
        if (!m) return;
        var ledger = m[1], ini = m[2], slot = m[3];
        var lbl = document.getElementById('ic_lbl_' + ledger + '_' + ini + '_' + slot);
        if (!lbl) return;
        var raw  = input.value.trim().toUpperCase();
        var name = '';
        if (window.icLookup[ledger] && window.icLookup[ledger][ini]) {
          var lkpIni = window.icLookup[ledger][ini];
          // Try exact match first, then with common SAP prefixes
          name = lkpIni[raw] || lkpIni['C' + raw] || lkpIni['P' + raw] || '';
        }
        lbl.textContent = name;
        lbl.style.color = name ? 'var(--hd-leg-primario-0d6efd)' : 'var(--hd-leg-texto-tenue-aaaaaa)';
      }

      // Live-update label as user types
      document.addEventListener('input', function(e) {
        if (e.target && /^ic_(ar|ap)_[A-Z]+_\\d+$/.test(e.target.id)) {
          _icUpdateLabel(e.target);
        }
      });
    ")),
    div(
      class = "control-bar bg-white",
      div(
        class = "cb-row",
        # Left zone — company pills (scrollable)
        div(class = "cb-zone-emp",
          div(class = "emp-strip-outer",
            div(class = "emp-strip", id = "emp-strip",
              uiOutput("empresa_ui")
            )
          )
        ),
        # Center zone — controls grouped in a card
        div(class = "cb-zone-controls",
          div(class = "cb-field cb-month",
            uiOutput("month_ui")
          ),
          div(class = "cb-field cb-currency",
            uiOutput("currency_ui")
          ),
          shinyWidgets::radioGroupButtons(
            inputId  = "ic_mode", label = NULL,
            choices  = stats::setNames(c("exclude", "include", "only"),
                                  c(tr("comun.app.ic.sin"), tr("comun.app.ic.con"), tr("comun.app.ic.solo"))),
            selected = "exclude", size = "sm", status = "outline-secondary"
          )
        ),
        # MÓVIL F0: on a phone the actions hide behind this "⋯" (www/hd_movil.css)
        tags$button(type = "button", class = "btn btn-outline-secondary btn-sm cb-mas",
                    title = tr("comun.movil.mas_acciones"), `aria-label` = tr("comun.movil.mas_acciones"),
                    onclick = "this.closest('.control-bar').classList.toggle('hd-cb-abierta')",
                    "⋯"),
        # Right zone — action buttons
        div(class = "cb-zone-actions d-flex align-items-center gap-2",
          actionButton("btn_export",    icon("file-export"),       label = NULL,
                       class = "btn btn-outline-secondary btn-sm cb-act",
                       title = tr("comun.app.boton.exportar")),
          actionButton("btn_refresh",   icon("rotate"),           label = NULL,
                       class = "btn btn-outline-secondary btn-sm cb-act",
                       title = tr("comun.app.boton.actualizar_erp")),
          actionButton("btn_search",    icon("magnifying-glass"), label = NULL,
                       class = "btn btn-outline-secondary btn-sm cb-act",
                       title = tr("comun.app.boton.buscar_facturas")),
          actionButton("btn_settings",  icon("gear"),             label = NULL,
                       class = "btn btn-outline-secondary btn-sm cb-act",
                       title = tr("comun.app.boton.configuracion")),
          actionButton("btn_add_entry", icon("plus"), label = paste0(" ", tr("comun.app.boton.agregar")),
                       class = "btn btn-primary btn-sm")
        )
      )
    ),
    # The side panels live here (top-level DOM) so position:fixed isn't
    # clipped by bslib's tab-content overflow container. Nothing shows until
    # the user opens one from the menu (Luis, 2026-12-25; R/panel_lateral.R).
    panel_lateral_base(),
    panel_lateral("notas", "izq", tr("comun.movil.notas_mes"), "sticky-note", uiOutput("notes_panel")),
    asesorPanelUI("ase"),
    # The Staff advisor: its panel is drawn by the server only for staff with
    # the permission (R/asesor_staff_module.R); it only hides, never closes.
    asesorStaffUI("ase_staff"),
    # MÓVIL F2: the ⋯ sheet's home (www/hd_barra_movil.js), outside any
    # uiOutput so a re-render never takes the moved nodes with it. Empty and
    # hidden on a laptop.
    tags$nav(id = "hd-movil", class = "hd-movil", `aria-label` = tr("comun.movil.opciones"))
  ),

  # Panorama (front B): every tier sees it; each user receives only the avisos
  # meant for them (filtered on the server, R/avisos.R avisos_visibles()).
  bslib::nav_panel(
    title = tagList(icon("compass"), " ", tr("panorama.pestana")), value = "PAN",
    div(class = "h-100 overflow-auto",
      panoramaUI("pan")
    )
  ),

  bslib::nav_panel(
    title = tagList(icon("calendar"), paste0(" ", tr("comun.app.pestana.calendario"))), value = "CAL",
    # cf-slide-wrapper clips overflow so only the visible panel shows.
    # .cf-preview-active (toggled by cashflowPreviewServer) slides both
    # panels left by 100%, revealing the preview and hiding the calendar.
    div(class = "h-100 cf-slide-wrapper",
      # Panel A — Calendar
      div(id = "cf-panel-calendar", class = "cf-panel cf-panel-calendar h-100",
        div(id = "cal_ar_wrapper", class = "h-100 position-relative",
          ledgerModuleUI("ar")
        ),
        shinyjs::hidden(
          div(id = "cal_ap_wrapper", class = "h-100 position-relative",
            ledgerModuleUI("ap")
          )
        )
      ),
      # Panel B — Cash Flow Preview (Stage 1: placeholder; content added in later stages)
      cashflowPreviewUI("cfp")
    )
  ),

  bslib::nav_panel(
    title = tagList(
      icon("clock-rotate-left"), paste0(" ", tr("comun.app.pestana.vencidos"), "\u00a0"),
      tags$span(id    = "ven_tab_badge",
                class = "badge rounded-pill bg-danger",
                style = "font-size:.6rem; vertical-align:middle; display:none;",
                "")
    ),
    value = "VEN",
    div(class = "h-100 overflow-auto",
      vencidosUI("ven")
    )
  ),

  bslib::nav_panel(
    title = tagList(icon("calendar-day"), paste0(" ", tr("comun.app.pestana.agenda"))),
    value = "PH",
    pagarHoyUI("ph")
  ),

  bslib::nav_panel(
    title = tagList(icon("building-columns"), paste0(" ", tr("comun.app.pestana.bancos"))),
    value = "BNC",
    div(class = "h-100 overflow-auto p-0",
      bancosUI("bnc")
    )
  ),
  bslib::nav_panel(
    title = tagList(icon("arrows-left-right"), paste0(" ", tr("comun.app.pestana.interco"))),
    value = "IC",
    div(class = "h-100 overflow-auto p-0",
      intercoUI("ic")
    )
  ),
  bslib::nav_panel(
    title = tagList(icon("calendar-check"), paste0(" ", tr("comun.app.pestana.pasivos"))),
    value = "PSV",
    div(class = "h-100 overflow-auto",
      pasivos_table_module_ui("pt")
    )
  ),
  # Requisiciones (front E): shown only with can_view_requisiciones (see the
  # "Pestañas por nivel" observer); the module also checks it on the server.
  bslib::nav_panel(
    title = tagList(icon("clipboard-list"), " ", tr("requisiciones.pestana")),
    value = "REQ",
    div(class = "h-100 overflow-auto",
      requisicionesUI("req")
    )
  ),
  bslib::nav_panel(
    title = tagList(icon("chart-line"), paste0(" ", tr("comun.app.pestana.forecasting"))),
    value = "FC",
    div(class = "h-100 overflow-auto",
      forecastingUI("fc")
    )
  ),
  bslib::nav_panel(
    title = tagList(icon("file-pdf"), paste0(" ", tr("comun.app.pestana.reporte"))),
    value = "RPT",
    reporteUI("rpt")
  ),
  # Stage 5 (design placeholder, not implemented — see
  # docs/saas_rebuild/STAGE_5_HOPDESK_OPS_PLACEHOLDER.md and
  # R/hopdesk_ops_placeholder.R): a future "Soporte"/dashboard nav
  # destination for Hopdesk staff's own ticketing + cross-client
  # dashboards would likely live alongside or within this GRUPO menu,
  # visible only when is_staff (reuse Stage 1's tier-registry-derived
  # is_staff — no new visibility mechanism for this). Not decided or
  # scoped here; this comment only marks where it would attach.
  bslib::nav_menu(
    title = tagList(icon("building-user"), paste0(" ", tr("comun.app.pestana.grupo"))),
    value = "GRUPO",
    bslib::nav_panel(
      title = tagList(icon("users-gear"), paste0(" ", tr("comun.app.pestana.usuarios"))),
      value = "TIERS",
      tiersUI("trs")
    ),
    bslib::nav_panel(
      title = tagList(icon("building"), paste0(" ", tr("comun.app.pestana.empresas"))),
      value = "EMP",
      empresasUI("emp")
    )
  ),
  bslib::nav_spacer(),
  # "Notas del mes" is a menu entry on every screen (Luis, 2026-12-25: no
  # floating button until it is opened); it opens the side panel.
  bslib::nav_item(
    tags$a(id = "abrir_notas_menu", class = "nav-link", href = "#", role = "button",
           onclick = panel_lateral_abrir_js("notas", menu = TRUE),
           icon("sticky-note"), " ", tr("comun.movil.notas_mes"))
  ),
  bslib::nav_item(asesorBotonUI("ase")),
  bslib::nav_item(
    uiOutput("navbar_user_badge")
  ),
  bslib::nav_item(
    actionButton("btn_logout",
                 label = tagList(icon("right-from-bracket"), paste0(" ", tr("comun.app.salir"))),
                 class = "btn btn-sm btn-outline-light",
                 style = "margin:4px 8px; font-size:.8rem; opacity:.9;")
  )
)

# -- Brand mark ---------------------------------------------------------------
# Shared by the login screen and by the invitation-activation page. An invitee
# meets HopDesk for the first time on that page, arriving from a mail they have
# every reason to distrust, so it has to look like the product. One definition,
# used twice, instead of a copy left to drift.
.hopdesk_brandmark <- function(subtitle = NULL) {
    tags$div(
      style = "text-align:center; padding: 2px 0 4px;",

      # ── The emblem: «A · Rosa» (R/tema_registro.R, hd_emblema()) ─────────────
      tags$div(style = "display:flex; justify-content:center; margin:0 0 10px;",
               HTML(hd_emblema(64, color = "var(--hd-acceso-oro)",
                               centro = "var(--hd-superficie)", clase = "hd-emblema-acceso"))),

      # Brand name
      tags$div(
        style = paste0("font-size:1.55rem; font-weight:700; letter-spacing:0.22em; ",
                       "color:var(--hd-acceso-oro); text-transform:uppercase;"),
        "HopDesk"
      ),
      # Tagline
      tags$div(
        style = paste0("font-size:0.67rem; color:var(--hd-acceso-lema); letter-spacing:0.28em; ",
                       "text-transform:uppercase; margin-top:4px; margin-bottom:16px;"),
        tr("niveles.correo.lema")   # the same tagline the emails carry (tema/correos)
      ),

    if (is.null(subtitle)) NULL else tags$div(
      style = paste0("font-size:1.2rem; font-weight:300; color:var(--hd-acceso-texto-2); ",
                     "letter-spacing:0.04em; margin-bottom:2px;"),
      subtitle
    )
  )
}

# T69c: the navbar filtered by tier from the first paint. secure_app() calls
# a function `ui` with the request only once its token is valid, and the
# token's user row -- the same one res_auth$tier reads in the server -- is in
# shinymanager's own registry. So the tier is looked up server side, from the
# token shinymanager has already resolved; nothing the browser sends is taken
# as the tier. Since T87-M8 the CSS SHOWS the tier's tabs (every entry is born
# hidden, HD_MENU_CSS_OCULTO): on any error -- shinymanager:::.tok is
# internal -- there is no CSS and the menu stays hidden until the observer
# (fail-closed; test_t69c_barra_inicial checks .tok still exists).
# is_valid_server(), never is_valid(): is_valid() is single use (it counts
# each call), secure_app() has just spent it, and a second call here would
# both fail and spend the token again.
.t69c_estilo_inicial <- function(request) {
  css <- tryCatch({
    token <- gsub("\"", "", shiny::parseQueryString(request$QUERY_STRING %||% "")$token %||% "")
    tok <- shinymanager:::.tok
    if (nzchar(token) && isTRUE(tok$is_valid_server(token)))
      menu_css_inicial(tok$get(token)$tier, HD_PESTANAS_FINANCIERAS)
  }, error = function(e) NULL)
  if (is.null(css)) NULL else tags$head(tags$style(id = "hd-t69c-pestanas", HTML(css)))
}

secured_ui <- shinymanager::secure_app(
  local({
    pagina <- ui   # the page above; `ui` is redefined below as the router
    function(request) tagList(.t69c_estilo_inicial(request), pagina)
  }),
  language = "es",
  tags_top = tagList(
    hd_bs_dependencias("login"),   # PERF5 (see theme = below)
    tags$link(rel = "stylesheet", type = "text/css", href = paste0("hd_temas.css?v=", HD_TEMAS_CSS_VERSION)),   # TEMA: acceso-* (one sheet, not tema_head(): the login waits on nothing more)
    tags$style(HTML("
      /* ── HopDesk login skin ─────────────────────────────────── */

      /* Page background: near-black with faint angular grid */
      body {
        background: var(--hd-acceso-fondo) !important;
      }
      body::before {
        content: '';
        position: fixed; inset: 0; z-index: 0; pointer-events: none;
        background-image:
          linear-gradient(color-mix(in srgb, var(--hd-acceso-oro) 3.2%, transparent) 1px, transparent 1px),
          linear-gradient(90deg, color-mix(in srgb, var(--hd-acceso-oro) 3.2%, transparent) 1px, transparent 1px);
        background-size: 56px 56px;
      }

      /* Hide shinymanager default heading — replaced in tags_top */
      #shinymanager-content h2,
      .shinymanager-panel h2,
      h2.text-center {
        display: none !important;
      }

      /* Login card */
      #shinymanager-content .well,
      #shinymanager-content .panel,
      #shinymanager-content .card,
      .shinymanager-panel {
        background: var(--hd-acceso-tarjeta) !important;
        border: 1px solid color-mix(in srgb, var(--hd-acceso-oro) 20%, transparent) !important;
        border-radius: 3px !important;
        box-shadow: var(--hd-acceso-sombra) !important;
        position: relative; z-index: 1;
      }

      /* Labels */
      #shinymanager-content label {
        color: var(--hd-acceso-etiqueta) !important;
        font-size: 0.7rem !important;
        letter-spacing: 0.14em !important;
        text-transform: uppercase !important;
      }

      /* Text inputs */
      #shinymanager-content .form-control {
        background: var(--hd-acceso-campo) !important;
        border: 1px solid color-mix(in srgb, var(--hd-acceso-oro) 20%, transparent) !important;
        color: var(--hd-acceso-texto) !important;
        border-radius: 2px !important;
        font-size: 0.9rem !important;
        padding: 9px 12px !important;
      }
      #shinymanager-content .form-control:focus {
        border-color: color-mix(in srgb, var(--hd-acceso-oro) 55%, transparent) !important;
        box-shadow: 0 0 0 3px color-mix(in srgb, var(--hd-acceso-oro) 7%, transparent) !important;
        background: var(--hd-acceso-campo-foco) !important;
        color: var(--hd-acceso-texto-foco) !important;
      }

      /* Login button */
      #shinymanager-content .btn-primary {
        background: var(--hd-acceso-oro) !important;
        border-color: var(--hd-acceso-oro) !important;
        color: var(--hd-acceso-fondo) !important;
        font-weight: 700 !important;
        letter-spacing: 0.15em !important;
        border-radius: 2px !important;
        text-transform: uppercase !important;
        font-size: 0.76rem !important;
        padding: 11px !important;
        width: 100% !important;
        margin-top: 6px !important;
      }
      #shinymanager-content .btn-primary:hover {
        background: var(--hd-acceso-oro-hover) !important;
        border-color: var(--hd-acceso-oro-hover) !important;
      }

      /* Divider */
      #shinymanager-content hr {
        border-color: color-mix(in srgb, var(--hd-acceso-oro) 10%, transparent) !important;
        margin-top: 12px !important;
        margin-bottom: 8px !important;
      }

      /* Tighten card inner padding */
      #shinymanager-content .panel-body,
      #shinymanager-content .card-body,
      #shinymanager-content .well {
        padding-top: 10px !important;
        padding-bottom: 12px !important;
      }
    ")),
    # JS backup — hides the h3 heading and strips spacer by known id/selector
    tags$script(HTML("
      $(function() {
        var fix = function() {
          $('#auth-shinymanager-auth-head').hide();
          $('div[style*=\"height: 70px\"]').hide();
          $('.panel-auth > br').hide();
          $('.panel-auth .panel-body').css('padding-top', '4px');
        };
        fix();
        var n = 0, t = setInterval(function() {
          fix();
          if (n++ > 15) clearInterval(t);
        }, 200);
      });
    ")),

    # T161: Enter in the user field never sends; Enter and "Entrar" send only
    # with both fields filled (www/login_guardia.js, window capture: runs
    # before shinymanager's bindEnter whatever the order).
    i18n_head_parcial("cuentas.entrar."),   # T161 falta_*, T162 espera / bloqueada / sin_verificar
    tags$script(src = "login_guardia.js?v=3"),

    # ── Loading overlay (www/overlay_init.js) ────────────────────────────────
    i18n_head_parcial("cuentas.carga."),   # its texts: the sign-in page has no whole dictionary
    tags$script(src = "overlay_init.js?v=14"),
    tags$script(src = "hd_diagnostico.js?v=6", `data-pagina` = "entrada"),   # VEL-TIEMPO: here only the 3 sign-in time marks, kept in sessionStorage

    .hopdesk_brandmark(tr("cuentas.entrar.subtitulo"))
  ),
  tags_bottom = tagList(
    # Passkeys (R/passkeys.R, www/passkeys.js): drawn only when the feature is
    # on, shown only where the browser can do passkeys. ?passkey_no=1 shows
    # the error line. Its «?» (passkeys_fila_entrada) shows the first-time steps.
    if (isTRUE(tryCatch(passkeys_activo(), error = function(e) FALSE))) tagList(
      passkeys_fila_entrada(tags$button(id = "hd-passkey-entrar", type = "button", class = "btn", `data-hd-espera` = "no",
        style = paste0("display:none; background:transparent; ",
                       "border:1px solid var(--hd-acceso-oro); color:var(--hd-acceso-oro); font-weight:600;"),
        icon("fingerprint"), " ", tr("cuentas.passkey.entrar"))),
      tags$p(id = "hd-passkey-error", style = "display:none; text-align:center; font-size:0.8rem; color:var(--hd-acceso-oro); padding-top:6px;",
             tr("cuentas.passkey.entrar_error")),
      tags$script(src = "passkeys.js?v=2")),
    # T31: "forgot password" opens its own page above secure_app (?olvide=1).
    tags$p(style = "text-align:center; font-size:0.8rem; padding-top:6px;",
           tags$a(href = "?olvide=1", style = "color:var(--hd-acceso-oro);", tr("cuentas.olvide.enlace"))),
    tags$p(
      style = paste0("text-align:center; color:var(--hd-acceso-pie); font-size:0.7rem; ",
                     "padding-top:10px; letter-spacing:0.08em;"),
      paste0("\u00a9 ", format(Sys.Date(), "%Y"), " HopDesk")
    )
  ),
  head_auth = tagList(hd_iconos_head(), tags$style(HTML("
    /* ── HopDesk login skin ───────────────────────────────────────── */

    /* Breathing room at top (replaces the removed 70px hardcoded spacer) */
    .panel-auth { padding-top: 28px !important; }

    /* Remove the hardcoded 70px spacer div and flanking br tags */
    .panel-auth > div[style*='height: 70'] { height: 0 !important; display: none !important; }
    .panel-auth > br { display: none !important; }

    /* Hide shinymanager's auth heading */
    #auth-shinymanager-auth-head { display: none !important; }

    /* Tighten the card's top padding */
    .panel-auth .panel-body { padding-top: 4px !important; padding-bottom: 14px !important; }

    /* Phone: 16 px on each side for the whole sign-in block (fields, buttons,
       links), which otherwise runs to the screen's edges. Computer: unchanged. */
    @media (max-width: 768px) {
      .panel-auth .panel-body { padding-left: 16px !important; padding-right: 16px !important; }
    }

    /* Form labels */
    .panel-auth label {
      font-size: 0.7rem !important;
      letter-spacing: 0.12em !important;
      text-transform: uppercase !important;
      color: var(--hd-acceso-etiqueta-2) !important;
      font-weight: 400 !important;
      margin-bottom: 4px !important;
    }

    /* Text inputs */
    .panel-auth .form-control {
      border: 1px solid color-mix(in srgb, var(--hd-acceso-oro) 30%, transparent) !important;
      border-radius: 2px !important;
      background: color-mix(in srgb, var(--hd-acceso-oro) 2.5%, transparent) !important;
      color: var(--hd-acceso-campo-texto) !important;
      padding: 9px 12px !important;
      box-shadow: none !important;
    }
    .panel-auth .form-control:focus {
      border-color: var(--hd-acceso-oro) !important;
      box-shadow: 0 0 0 3px color-mix(in srgb, var(--hd-acceso-oro) 10%, transparent) !important;
      background: color-mix(in srgb, var(--hd-acceso-oro) 5%, transparent) !important;
      outline: none !important;
    }

    /* Login button */
    .panel-auth .btn-primary {
      background: var(--hd-acceso-oro) !important;
      border-color: var(--hd-acceso-oro) !important;
      color: var(--hd-blanco) !important;
      font-weight: 600 !important;
      letter-spacing: 0.14em !important;
      border-radius: 2px !important;
      font-size: 0.76rem !important;
      text-transform: uppercase !important;
      padding: 10px !important;
      width: 100% !important;
      margin-top: 4px !important;
    }
    .panel-auth .btn-primary:hover {
      background: var(--hd-acceso-oro-hover) !important;
      border-color: var(--hd-acceso-oro-hover) !important;
    }

    /* Divider */
    .panel-auth hr {
      border-color: color-mix(in srgb, var(--hd-acceso-oro) 18%, transparent) !important;
      margin-top: 14px !important;
      margin-bottom: 8px !important;
    }
  "))),
  enable_admin     = FALSE,
  theme = hd_bs_tema()   # PERF5: the same decision as the app page
)

# ── Invitation activation page ───────────────────────────────────────────────
# Reported 2026-10-27: the "Activar mi cuenta" button in the invitation mail
# lands on the login screen.
#
# The account-setup flow did exist -- a modal fired by ?invite=<token> down in
# server(). It was unreachable by the only person who ever needs it. Read
# secure_app()'s source: when the request carries no VALID shinymanager token
# it returns the auth page and the application's own `ui` is never sent. The
# invitee has no account yet, by definition, so that branch is the only one
# they can ever hit. A modal shown over a login form is the wrong answer
# anyway: the form asks for credentials they do not have.
#
# So ?invite= is intercepted one level ABOVE secure_app and answered with its
# own page. No login, no application UI, no data -- just the account setup.
# Everything else still goes through shinymanager untouched.
# T31: the same page answers ?olvide= ("forgot password") and ?reset=<token>
# (the mailed link); only its title changes.
.invite_page_shell <- function(titulo = tr("cuentas.activacion.titulo_pagina")) {
  fluidPage(
    theme = hd_bs_tema(),   # PERF5: the same decision as the app page
    hd_bs_dependencias("invitacion"),
    tags$link(rel = "stylesheet", type = "text/css", href = paste0("hd_temas.css?v=", HD_TEMAS_CSS_VERSION)),   # TEMA: acceso-* (one sheet; this page is above secure_app)
    tags$head(
      tags$title(titulo),
      hd_iconos_head(),   # the Rosa icons (R/tema_registro.R)
      # The address carries a one-time token (?invite=, ?reset=): no
      # Referer leaves this page, and it loads nothing from a third party.
      tags$meta(name = "referrer", content = "no-referrer"),
      tags$style(HTML("
        body { background:var(--hd-acceso-fondo) !important; color:var(--hd-acceso-texto); }
        .hd-activate-err { color:var(--hd-acceso-error); font-size:0.78rem; margin:-8px 0 10px; }
        .hd-activate-wrap {
          max-width: 420px; margin: 0 auto; padding: 54px 20px 40px;
        }
        .hd-activate-card {
          background:var(--hd-acceso-tarjeta-2); border:1px solid color-mix(in srgb, var(--hd-acceso-oro) 18%, transparent);
          border-radius:3px; padding:26px 24px 22px;
        }
        .hd-activate-card label {
          color:var(--hd-acceso-texto-2) !important; font-size:0.72rem !important;
          letter-spacing:0.12em !important; text-transform:uppercase !important;
          font-weight:600 !important;
        }
        .hd-activate-card .form-control {
          background:var(--hd-acceso-campo) !important; border:1px solid color-mix(in srgb, var(--hd-acceso-oro) 20%, transparent) !important;
          color:var(--hd-acceso-texto) !important; border-radius:2px !important;
          font-size:0.9rem !important; padding:9px 12px !important;
        }
        .hd-activate-card .form-control:focus {
          border-color:color-mix(in srgb, var(--hd-acceso-oro) 55%, transparent) !important;
          box-shadow:0 0 0 3px color-mix(in srgb, var(--hd-acceso-oro) 7%, transparent) !important;
          background:var(--hd-acceso-campo-foco) !important;
        }
        .hd-activate-card .btn-primary {
          background:var(--hd-acceso-oro) !important; border-color:var(--hd-acceso-oro) !important;
          color:var(--hd-acceso-fondo) !important; font-weight:700 !important;
          letter-spacing:0.15em !important; border-radius:2px !important;
          text-transform:uppercase !important; font-size:0.76rem !important;
          padding:11px !important; width:100% !important; margin-top:6px !important;
        }
        .hd-activate-card .btn-primary:hover {
          background:var(--hd-acceso-oro-hover) !important; border-color:var(--hd-acceso-oro-hover) !important;
        }
        .hd-activate-note { color:var(--hd-acceso-nota); font-size:0.78rem; }
        .hd-activate-lead { color:var(--hd-acceso-lead); font-size:0.92rem; }
        .hd-activate-user {
          background:var(--hd-acceso-campo); border:1px solid color-mix(in srgb, var(--hd-acceso-oro) 35%, transparent);
          border-radius:2px; color:var(--hd-acceso-oro-hover); font-weight:700;
          letter-spacing:0.08em; padding:12px; text-align:center;
          font-size:1.15rem; margin:14px 0;
        }
        .hd-activate-foot {
          text-align:center; color:var(--hd-acceso-pie); font-size:0.7rem;
          padding-top:16px; letter-spacing:0.08em;
        }
      "))
    ),
    tags$div(
      class = "hd-activate-wrap",
      .hopdesk_brandmark(),
      tags$div(class = "hd-activate-card", uiOutput("invite_body")),
      tags$p(class = "hd-activate-foot",
             paste0("© ", format(Sys.Date(), "%Y"), " HopDesk"))
    )
  )
}

ui <- function(request) {
  query <- shiny::parseQueryString(request$QUERY_STRING %||% "")
  if (nzchar(query[["invite"]] %||% "")) return(.invite_page_shell())
  if (nzchar(query[["reset"]] %||% "") || nzchar(query[["olvide"]] %||% ""))
    return(.invite_page_shell(tr("cuentas.olvide.titulo_pagina")))
  # Sesión persistente (R/sesion_pase.R): the signed-in page fetches
  # ?emitir=<one-time code> for its pass, "Salir" fetches ?salir_pase=1 to
  # clear it, and a page with no live shinymanager token but a good pass is
  # answered 302 to ?token=... (a token minted with shinymanager's own API).
  # All three do nothing while HOPDESK_PASE_KEY is not set.
  if (nzchar(query[["emitir"]] %||% "")) return(sesion_pase_emitir(query[["emitir"]], request))
  if (nzchar(query[["salir_pase"]] %||% "")) return(sesion_pase_borrar_respuesta(request))
  if (nzchar(query[["pase_ok"]] %||% "")) return(sesion_pase_ok_respuesta(request))
  if (nzchar(query[["renovar_pase"]] %||% "")) return(sesion_pase_renovar(request))
  # Passkeys (R/passkeys.R): the sign-in page's button fetches
  # ?passkey_reto=entrar (the get() options; 204 when off) and then goes to
  # ?passkey=<answer>: 302 to ?token=... with a new pass, or to ?passkey_no=1.
  if (nzchar(query[["passkey_reto"]] %||% "")) return(passkey_reto_respuesta(request))
  if (nzchar(query[["passkey"]] %||% "")) return(tryCatch(passkey_entrar(request), error = function(e) {
    message("[PASSKEY] entry failed")
    shiny::httpResponse(302L, content_type = "text/plain", content = "",
                        headers = list(Location = "./?passkey_no=1", `Cache-Control` = "no-store")) }))
  if (!tok_sesion_vigente(gsub("\"", "", query[["token"]] %||% ""))) {
    entrar <- tryCatch(sesion_pase_entrar(request), error = function(e) {
      message("[PASE] entry failed: ", conditionMessage(e)); NULL })
    if (!is.null(entrar)) return(entrar)
  }
  secured_ui(request)
}

# ── IMPORTANT: Shiny global reactive environment is a process-level singleton ──
# shiny:::.getReactiveEnvironment() is ONE object shared across ALL runApp()
# calls in the same R session.  Its internal priority queue (.priorities vector
# + .itemsByPriority fastmap) can be left corrupted when an app run crashes
# mid-flush: .priorities still contains entries whose map keys were already
# consumed, so every subsequent runApp() in THAT session immediately fails with:
#   "Error in ctx$executeFlushCallbacks() : attempt to apply non-function"
# (dequeue returns NULL because the map has no item for the stale priority).
#
# The fix is ALWAYS to restart R before re-running after a crash.
# Do NOT try to debug by re-sourcing in the same session — the patches
# themselves corrupt the queue further (environment(fn)<-foreign_env severs
# the closure, making orig_fn unfindable and producing silent infinite
# recursion).  If you must diagnose in-session, reset the queue first:
#
#   re  <- shiny:::.getReactiveEnvironment()
#   pf  <- get(".pendingFlush", envir = environment(get("flush", envir = re)))
#   env <- environment(get("dequeue", envir = pf))
#   assign(".priorities",      numeric(0),            envir = env)
#   assign(".itemsByPriority", shiny:::Map$new(),      envir = env)
#
# ── Server ─────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  # ── Session diagnostics ──────────────────────────────────────────────────────
  .t_session <- proc.time()
  .GlobalEnv$.session_count <- .GlobalEnv$.session_count + 1L
  .sn <- .GlobalEnv$.session_count
  # PERF14: own UTC time right after the tag, the same format as .diag_utc()
  # (written inline: some fixtures run server() without diagnostico_cliente.R).
  message(sprintf("[SESSION] utc=%s server() #%d started (the gate or the app: see [LOAD] Auth gate)",
                  format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"), .sn))

  # ── Invitation activation ────────────────────────────────────────────────────
  # Fills the page that `ui` serves for ?invite=<token> (see .invite_page_shell
  # above secure_app). Registered FIRST, before anything tenant-scoped, and
  # followed by an early return: the invitee has no account yet, so nothing
  # below this belongs to them.
  # The token is single-use: marked "accepted" after the account is created.
  .param_url <- function(nombre) {
    qs <- session$clientData$url_search
    if (!nzchar(qs %||% "")) return(NULL)
    # shiny::parseQueryString, not a hand-rolled strsplit(pairs, "="): the
    # address bar also carries shinymanager's token="..." and language="...",
    # and any value containing "=" -- or a bare flag with none -- made the old
    # `[[`(kv, 2) throw, which the tryCatch turned into "no invite token".
    params <- tryCatch(shiny::parseQueryString(qs), error = function(e) list())
    v <- params[[nombre]] %||% NULL
    if (!is.character(v) || length(v) != 1L || !nzchar(v)) NULL else v
  }
  invite_token_rv <- reactive(.param_url("invite"))
  # T31: ?reset=<token> (the mailed link) and ?olvide=1 ("forgot password").
  # The token is only ever read here, from the address: the page never puts
  # it in a field, and nothing below prints it.
  reset_token_rv <- reactive(if (is.null(invite_token_rv())) .param_url("reset"))
  olvide_rv      <- reactive(if (is.null(invite_token_rv()) && is.null(reset_token_rv())) .param_url("olvide"))

  # Set once the account exists, so the page can switch to the success state
  # without a reload -- the user name the invitee chose is shown once more.
  invite_done_rv <- reactiveVal(NULL)

  # ── "¿Olvidaste tu contraseña?" (T31) ──────────────────────────────────────
  # The page says the same thing whatever happens -- an e-mail with or
  # without an account, a limit reached, a failed read -- and never shows
  # the e-mail back. The request runs after the page answers
  # (later::later), so its time tells nothing either: reset_solicitar()
  # (R/auth_reset.R) does the lookup, the limits, the mail, log and alerts.
  olvide_hecho <- reactiveVal(FALSE)
  .titulo_acceso <- function(clave) tags$h5(style = "color:var(--hd-acceso-oro); letter-spacing:0.04em;", tr(clave))
  .volver_login <- function()
    tags$p(class = "hd-activate-note mt-3", tags$a(href = "./", tr("cuentas.olvide.volver")))
  .sin_token_en_barra <- function()
    tags$script(HTML("history.replaceState(null, '', location.pathname);"))
  .pagina_olvide <- function() {
    if (isTRUE(olvide_hecho())) return(tagList(
      .titulo_acceso("cuentas.olvide.titulo"),
      tags$p(class = "hd-activate-lead", tr("cuentas.olvide.respuesta")),
      .volver_login()))
    tagList(
      .titulo_acceso("cuentas.olvide.titulo"),
      tags$p(class = "hd-activate-lead", tr("cuentas.olvide.intro")),
      textInput("olvide_correo", tr("cuentas.olvide.correo")),
      actionButton("olvide_enviar", tr("cuentas.olvide.boton"), class = "btn btn-primary"),
      .volver_login())
  }
  observeEvent(input$olvide_enviar, {
    if (is.null(olvide_rv()) || isTRUE(olvide_hecho())) return()
    correo <- input$olvide_correo   # as typed: reset_solicitar() checks it
    olvide_hecho(TRUE)
    later::later(function() tryCatch(reset_solicitar(correo),
                                     error = function(e) message("[RESET] request failed: ", conditionMessage(e))), 0)
  }, ignoreInit = TRUE)

  # ── The mailed link (?reset=<token>) ─────────────────────────────────────
  # An expired, used, unknown or malformed token all read the same.
  reset_hecho <- reactiveVal(FALSE)
  .reset_vigente <- NULL   # TRUE / FALSE once the link was resolved (once per session)
  output$reset_error <- renderUI(NULL)
  .pagina_reset <- function() {
    if (isTRUE(reset_hecho())) return(tagList(
      .titulo_acceso("cuentas.reset.titulo_hecho"),
      tags$p(class = "hd-activate-lead", tr("cuentas.reset.nota_hecho")),
      tags$a(href = "./", class = "btn btn-primary mt-2", tr("cuentas.activacion.ir")),
      .sin_token_en_barra()))
    # Resolved once per session: every re-render would log another
    # "enlace_invalido" and count toward the 5-in-15-minutes alert.
    if (is.null(.reset_vigente))
      .reset_vigente <<- !is.null(reset_resolver(isolate(reset_token_rv())))
    if (!.reset_vigente) return(tagList(
      .titulo_acceso("cuentas.activacion.invalido_titulo"),
      tags$p(class = "hd-activate-lead", tr("cuentas.reset.enlace_invalido")),
      tags$a(href = "./?olvide=1", class = "btn btn-primary mt-2", tr("cuentas.reset.pedir_otro")),
      .sin_token_en_barra()))
    tagList(
      .titulo_acceso("cuentas.reset.titulo"),
      passwordInput("reset_pw_new",  tr("cuentas.activacion.contrasena")),
      passwordInput("reset_pw_conf", tr("cuentas.activacion.confirmar")),
      tags$p(class = "hd-activate-note", tr("cuentas.activacion.regla")),
      uiOutput("reset_error"),
      actionButton("reset_enviar", tr("cuentas.reset.boton"), class = "btn btn-primary"))
  }
  observeEvent(input$reset_enviar, {
    token <- reset_token_rv()
    if (is.null(token) || isTRUE(reset_hecho())) return()
    r <- tryCatch(reset_aplicar(token, input$reset_pw_new, input$reset_pw_conf),
                  error = function(e) { message("[RESET] change failed: ", conditionMessage(e))
                                        list(ok = FALSE, error = "comun.reintentar") })
    if (isTRUE(r$ok)) reset_hecho(TRUE)
    else output$reset_error <- renderUI(tags$p(class = "hd-activate-err", tr(r$error)))
  }, ignoreInit = TRUE)

  output$invite_body <- renderUI({
    token <- invite_token_rv()
    if (!nzchar(token %||% "")) {
      if (!is.null(reset_token_rv())) return(.pagina_reset())
      if (!is.null(olvide_rv())) return(.pagina_olvide())
      return(NULL)
    }

    done <- invite_done_rv()
    if (!is.null(done)) {
      return(tagList(
        tags$h5(style = "color:var(--hd-acceso-oro); letter-spacing:0.04em;", tr("cuentas.activacion.titulo_hecho")),
        tags$p(class = "hd-activate-lead",
               tr("cuentas.activacion.anota_usuario"), tags$strong(tr("cuentas.activacion.no_es_correo"))),
        tags$div(class = "hd-activate-user", done$username),
        tags$p(class = "hd-activate-note", tr("cuentas.activacion.nota_hecho")),
        tags$a(href = done$app_url, class = "btn btn-primary mt-2", tr("cuentas.activacion.ir")),
        # The one-time token leaves the address bar (and the history).
        tags$script(HTML("history.replaceState(null, '', location.pathname);"))
      ))
    }

    invite <- tryCatch(resolve_invite(token), error = function(e) NULL)
    if (is.null(invite)) {
      return(tagList(
        tags$h5(style = "color:var(--hd-acceso-oro); letter-spacing:0.04em;", tr("cuentas.activacion.invalido_titulo")),
        tags$p(class = "hd-activate-lead", tr("cuentas.activacion.invalido_texto")),
        tags$p(class = "hd-activate-note", tr("cuentas.activacion.invalido_nota")),
        tags$a(href = app_public_url(session), class = "btn btn-primary mt-2", tr("cuentas.activacion.ir"))
      ))
    }

    client_label <- tryCatch({
      reg <- read_client_registry()
      idx <- which(reg$client_id == invite$client_id)
      if (length(idx)) reg$display_name[idx[1]] else invite$client_id
    }, error = function(e) invite$client_id)

    # Every field is required (T31). The name comes filled with what the
    # inviter wrote, and the user name with a suggestion from it: both can
    # be changed. Under each field, its own error (invite_err_<campo>).
    campo_err <- function(campo) uiOutput(paste0("invite_err_", campo))
    tagList(
      tags$h5(style = "color:var(--hd-acceso-oro); letter-spacing:0.04em;", tr("cuentas.activacion.titulo")),
      # One text node, not tags$strong(x) followed by ".": Shiny puts a space
      # between children. Name and client are typed by people: tr_negritas()
      # escapes every piece.
      tags$p(class = "hd-activate-lead",
             tr_negritas("cuentas.activacion.saludo", nombre = invite$display_name, cliente = client_label)),
      tags$p(class = "hd-activate-note", tr("cuentas.activacion.cuenta", correo = invite$email)),
      tags$hr(style = "border-color:color-mix(in srgb, var(--hd-acceso-oro) 15%, transparent);"),
      textInput("invite_nombre", tr("cuentas.activacion.nombre"), value = invite$display_name %||% ""),
      campo_err("nombre"),
      textInput("invite_puesto", tr("cuentas.activacion.puesto")),
      campo_err("puesto"),
      textInput("invite_usuario", tr("cuentas.activacion.usuario"),
                value = substr(derive_username(invite$display_name), 1, USUARIO_MAX)),
      tags$p(class = "hd-activate-note", tr("cuentas.activacion.usuario_ayuda")),
      campo_err("usuario"),
      passwordInput("invite_pw_new",  tr("cuentas.activacion.contrasena")),
      campo_err("contrasena"),
      passwordInput("invite_pw_conf", tr("cuentas.activacion.confirmar")),
      campo_err("confirmar"),
      tags$p(class = "hd-activate-note", tr("cuentas.activacion.regla")),
      uiOutput("invite_pw_error"),
      actionButton("invite_pw_submit", tr("cuentas.activacion.boton"), class = "btn btn-primary")
    )
  })

  output$invite_pw_error <- renderUI(NULL)
  .invite_campos <- c("nombre", "puesto", "usuario", "contrasena", "confirmar")
  invite_mostrar_errores <- function(errores = list()) {
    for (campo in .invite_campos) local({
      clave <- errores[[campo]]
      output[[paste0("invite_err_", campo)]] <- renderUI(
        if (!is.null(clave)) tags$p(class = "hd-activate-err", tr(clave)))
    })
  }

  observeEvent(input$invite_pw_submit, {
    token <- invite_token_rv()
    req(nzchar(token %||% ""))
    output$invite_pw_error <- renderUI(NULL)
    invite <- tryCatch(resolve_invite(token), error = function(e) NULL)
    if (is.null(invite)) {
      invite_mostrar_errores()
      output$invite_pw_error <- renderUI(
        tags$p(class = "text-danger small mt-1", tr("cuentas.activacion.enlace_ya_no")))
      return()
    }
    # Create the user account in the target client's folder
    # The invitee is outside the app: a generic message, details only in the log.
    # A failed read used to come back as "no users", and the save below then
    # left the client with the invitee as its only account (CM08, 2026-11-01).
    invite_reintentar <- function(e) {
      message("[INVITE] ", invite$client_id, ": ", conditionMessage(e))
      output$invite_pw_error <- renderUI(
        tags$p(class = "text-danger small mt-1", tr("comun.reintentar")))
    }
    tryCatch({
      # T31: the invitee types name, job title and user name. The account
      # (UUID, next free code) is saved only after its user name is reserved
      # in the global index; a taken name or a wrong field comes back here,
      # under its field, with nothing saved.
      res <- activar_invitacion(invite, list(
        nombre = input$invite_nombre, puesto = input$invite_puesto, usuario = input$invite_usuario,
        contrasena = input$invite_pw_new, confirmar = input$invite_pw_conf))
      invite_mostrar_errores(res$errores %||% list())
      # Taken meanwhile (another tab, a retry): the message under the button.
      if (!is.null(res$errores$invitacion))
        output$invite_pw_error <- renderUI(tags$p(class = "text-danger small mt-1", tr(res$errores$invitacion)))
      if (!isTRUE(res$ok)) return()
      username <- res$username
      # Its log row (activacion_usuario) was written with the account's save
      # (activar_invitacion -> auth_save_usuarios(evento =), T72-G).
      avisar_cuenta_nueva(invite$client_id, res$cuenta, por = username, via = "invitacion")   # T82
      update_client_user_count(invite$client_id)
      tryCatch(notify_user_limit(invite$client_id),
               error = function(e) message("[INVITE] notify_user_limit failed: ", e$message))

      # The user name is shown on the page and mailed too: it is the one
      # credential that is not the e-mail.
      # Same scrubbed, pinned address the invitation itself used -- never the
      # worker-specific, token-carrying URL of whatever session is running.
      app_url <- app_public_url(session)

      client_label <- tryCatch({
        reg <- read_client_registry()
        idx <- which(reg$client_id == invite$client_id)
        if (length(idx)) reg$display_name[idx[1]] else invite$client_id
      }, error = function(e) invite$client_id)

      tryCatch(
        send_email(to      = invite$email,
                   subject = tr("cuentas.activacion.asunto_bienvenida"),
                   # TEMA stage 5: the new user's client's theme.
                   html    = email_welcome_html(res$nombre, username,
                                                client_label, app_url,
                                                tema = correo_tema(invite$client_id))),   # TEMA 6-9
        error = function(e) message("[INVITE] welcome email failed: ", e$message)
      )

      invite_done_rv(list(username = username,
                          app_url  = if (nzchar(app_url)) app_url else "./"))
    }, error = invite_reintentar)
  }, ignoreInit = TRUE)

  # The activation page mounts nothing else. Everything below this point --
  # module registration, the S3 preload, the ERP/SAP fetch -- belongs to a
  # signed-in tenant, and an invitee has none: no account, no client, no
  # token. Before this early return the page took ~15s to paint, because the
  # whole application booted behind it for a visitor who cannot use any of
  # it, and ANY stranger hitting /?invite=<cualquier cosa> triggered that.
  # The block above is registered first, unconditionally, so a session whose
  # clientData has not arrived yet degrades to the old full boot rather than
  # to an empty page.
  # ?olvide= and ?reset= (T31) are that same page: nobody is signed in.
  if (nzchar(isolate(invite_token_rv()) %||% "") || !is.null(isolate(reset_token_rv())) ||
      !is.null(isolate(olvide_rv()))) {
    message("[INVITE] account page -- application boot skipped (session #", .sn, ")")
    return(invisible(NULL))
  }

  # PERF14 (2026-12-10): the sign-in page ("the gate") is the session whose
  # URL carries no live shinymanager token -- never "session #1". The number
  # only held for a process's first session: with the process alive all day
  # (the vigilante, AWS), every sign-in page (Luis's, each vigilante visit)
  # ran the whole boot (modules, ERP, the SAP trigger) in the one R process,
  # and got showOverlay ~3 s in -- the loading screen over the login form, and,
  # once its 120 s cap took it down, a click that left no mark: Panorama
  # showed empty, then the overlay came back (Luis, prod s=8). The gate's
  # session is never the app: a good sign-in reloads the page with the token
  # (a new session). is_valid_server(), never is_valid() (single use, T69c).
  # T148: the token this session started with (sesion_token(), R/auth.R),
  # read once -- as secure_server() reads its own token_start. A signed-in
  # session is always born from a page whose URL already carries its token
  # (a login adds it and reloads), so the start is the moment to read it.
  .t148_token_inicio <- isolate(sesion_token(session))
  .es_puerta <- !tok_sesion_vigente(.t148_token_inicio)

  # Tell the browser to show (or keep showing) the loading overlay the instant
  # the app's session connects.  Priority 10 fires before Phase 1 (priority 0)
  # so the message is queued in the very first flush.  Never to the gate.
  if (!.es_puerta) {
    observe({
      session$sendCustomMessage("showOverlay", list())
    }, priority = 10)
  }

  # Keep-alive — absorbs the JS heartbeat ping with zero side effects
  observeEvent(input[[".__keepalive__"]], {}, ignoreInit = TRUE)

  # ── Logout button ─────────────────────────────────────────────────────────────
  # found 2026-08-03: "Salir doesn't log out" and "a copied URL logs in forever"
  # are the same bug. The old handler cleared cookies and called location.reload()
  # -- but shinymanager validates purely off the URL's ?token= query string
  # (confirmed by reading the installed shinymanager source: getToken() reads
  # query$token only; secure_app()'s per-request filter calls .tok$is_valid(token)
  # on every page load; cookies are never consulted anywhere in that path).
  # Clearing cookies was dead code from the start. Reloading the SAME url left
  # the SAME still-registered, still-valid token in place, so shinymanager just
  # logged the user right back in -- Salir appeared to do nothing, and a token
  # never actually expired short of the 15-min inactivity timeout.
  # shinymanager's own secure_server() already wires a real revocation path
  # that nothing in this app was triggering: an internal observeEvent on
  # session$input$.shinymanager_logout that calls .tok$remove(token) (deletes
  # the token from its in-memory valid-token registry for good -- this registry
  # is what .tok$is_valid()/is_valid_server() check, so removal invalidates the
  # token everywhere, including any other tab/session holding a copy of the same
  # url), then clearQueryString() (strips ?token= from the address bar) and
  # session$reload(). That input is normally fired by shinymanager's own
  # built-in fab-button logout, only rendered when enable_admin = TRUE; this app
  # sets enable_admin = FALSE and uses its own navbar "Salir" button instead, so
  # the real revocation path existed but was never wired to anything. Firing it
  # here reuses the package's own tested logic instead of re-inventing (and
  # re-breaking) it. keep_token's refresh-survival behavior is untouched --
  # this only changes what an explicit Salir click does.
  # Sesión persistente: "Salir" also revokes every pass of the user (all
  # devices) and clears this browser's cookie before shinymanager's logout.
  observeEvent(input$btn_logout, {
    .log_logout_once()
    tryCatch(sesion_pase_revocar(session$userData$login_user), error = function(e) NULL)
    shinyjs::runjs(paste0(
      # The sign-in page that follows does not open the fingerprint prompt by itself (www/passkeys.js).
      "try{sessionStorage.setItem('hd_salio','1');}catch(e){}",
      "var hdSalir=function(){Shiny.setInputValue('.shinymanager_logout', Math.random(), {priority: 'event'});};",
      if (sesion_pase_activo()) "fetch('./?salir_pase=1',{credentials:'same-origin',cache:'no-store'}).then(hdSalir,hdSalir);"
      else "hdSalir();"))
  }, ignoreInit = TRUE)

  # ── Authentication gate ──────────────────────────────────────────────────────
  # keep_token = TRUE: without it, shinymanager strips its own auth token from
  # the URL right after login (resetQueryString()), so ANY refresh afterward
  # has no token to present and falls through to the login screen -- visually
  # identical to a real logout but entirely self-inflicted (found 2026-07-29,
  # the #1 collaboration complaint: "refresh forces a logout"). Trade-off,
  # accepted: the token now sits visibly in the browser URL, so a copied/
  # shared/bookmarked link would let someone else assume that session until
  # the inactivity timeout (secure_server()'s own default, 15 minutes -- see
  # removed timeout_session on secure_app() above, which never did anything;
  # it isn't a real argument to secure_app()/auth_ui(), so it was silently
  # ignored the whole time).
  # T148: "Salir" does kill the token (.tok$remove), so that trade-off holds
  # only while the session that owns the link is still signed in.
  res_auth <- shinymanager::secure_server(
    check_credentials = auth_check_credentials(),
    keep_token         = TRUE
  )
  message(sprintf("[AUTH] secure_server() resolved at t+%.1fs (session #%d)",
                  (proc.time() - .t_session)[["elapsed"]], .sn))
  # VEL-CLIC: only the app page sends input$hd_diag (the sign-in page loads
  # www/hd_diagnostico.js just for VEL-TIEMPO's marks, kept in the browser;
  # invitations never load it). cid: the same client_id the
  # audit log uses (current_user_info(), defined below; read when an event comes).
  diagnostico_cliente_server(input, session, sesion_n = .sn, cliente = function() {
    info <- shiny::isolate(current_user_info())
    if (is.null(info) || identical(info$user, "unknown")) NULL else info$client_id
  }, perfilar = !.es_puerta)   # PERF19a: the profile is the app session's, never the sign-in page's

  # PERF14: the gate stops here. shinymanager's own server (the login form,
  # the token, the inactivity timeout), the logout and keep-alive observers
  # and VEL-CLIC's diagnostics are registered above; nothing below belongs
  # to a visitor who has not signed in. The session stays connected, so the
  # vigilante's open sign-in page still keeps the process alive.
  if (.es_puerta) {
    message(sprintf("[LOAD] Auth gate session #%d -- application boot skipped (t+%.1fs)",
                    .sn, (proc.time() - .t_session)[["elapsed"]]))
    return(invisible(NULL))
  }
  .usuario_desconocido <- function()
    list(user = "unknown", name = "unknown", tier = "",
         account_code = "", group_ids = "[]",
         client_id = tolower(Sys.getenv("CLIENT_ID")),
         allowed_clients = "[]", is_staff = FALSE)

  # Current authenticated user — available throughout server.
  # Uses res_auth (reactiveValues from secure_server) directly as both the
  # reactive trigger and data source. This is more reliable than get_session_info
  # which has no reactive dependency and only reflects static session state.
  # T148: the ONLY reader of res_auth. secure_server() fills res_auth from the
  # token's user row without asking whether the token is still alive, and
  # "Salir" leaves that row behind: a copied link of a session that already
  # left ran the whole server as its account (its companies, its bank
  # accounts and its users reached the browser under the login screen, and
  # any input it sent was obeyed). A token that is not alive gives the login
  # page's own "unknown" (tok_sesion_vigente(), R/auth.R, fails closed).
  current_user_info <- reactive({
    if (!tok_sesion_vigente(.t148_token_inicio)) return(.usuario_desconocido())
    user_val  <- tryCatch(res_auth$user,            error = function(e) NULL)
    tier_val  <- tryCatch(res_auth$tier,            error = function(e) NULL)
    name_val  <- tryCatch(res_auth$name,            error = function(e) NULL)
    code_val  <- tryCatch(res_auth$account_code,    error = function(e) NULL)
    gids_val  <- tryCatch(res_auth$group_ids,       error = function(e) NULL)
    cid_val   <- tryCatch(res_auth$client_id,       error = function(e) NULL)
    ac_val    <- tryCatch(res_auth$allowed_clients, error = function(e) NULL)
    .cid <- function(v) if (!is.null(v) && nzchar(v %||% "")) v else tolower(Sys.getenv("CLIENT_ID"))
    if (is.null(user_val) || !nzchar(user_val %||% ""))
      return(.usuario_desconocido())
    list(
      user            = user_val %||% "unknown",
      name            = name_val %||% user_val %||% "unknown",
      tier            = tier_val %||% "",
      account_code    = code_val %||% "",
      group_ids       = gids_val %||% "[]",
      client_id       = .cid(cid_val),
      allowed_clients = ac_val   %||% "[]",
      is_staff        = is_staff_tier(tier_val %||% "")
    )
  })

  # ── Login/logout activity logging ─────────────────────────────────────────
  # Stage 1 of the Actividad audit overhaul (2026-08-26): log_action had no
  # login/logout call sites at all -- Actividad could not answer "who logged
  # in/out and when," let alone how long they were active. session$userData
  # caches the login moment/user/client the instant auth resolves to a real
  # user (once per session, read back by .log_logout_once() below without
  # depending on a still-live reactive context) and the explicit "Salir"
  # click / the session's own teardown (tab close, inactivity timeout) each
  # attempt to log the matching "logout" entry with the computed active-
  # duration -- logout_logged guards so whichever fires first wins and the
  # other is a no-op, never a duplicate entry.
  #
  # Manual guard flag (login_logged reactiveVal), not observeEvent(once=TRUE)
  # -- see emergency_lock_checked just below for the exact same fix and why:
  # once + req() self-destroys on current_user_info()'s first "unknown"
  # placeholder firing regardless of whether req() passed, silently disabling
  # the check for the real user that resolves moments later.
  login_logged <- reactiveVal(FALSE)
  observe({
    info <- current_user_info()
    if (isTRUE(login_logged())) return()
    if (is.null(info) || info$user == "unknown") return()
    login_logged(TRUE)
    session$userData$login_ts        <- Sys.time()
    session$userData$login_user      <- info$user
    session$userData$login_client_id <- info$client_id
    # The credential moment for credencial_fresca() (R/sesion_pase.R): the
    # password, the passkey, or -- by pass -- the pass's own credential.
    session$userData$hd_credencial_at <- credencial_momento_de(isolate(res_auth$login_at))
    log_action(info$user, "auth", "login",
               sprintf("Inicio de sesión: %s", info$user),
               target_id = info$user,
               metadata  = list(user = info$user, tier = info$tier, is_staff = info$is_staff),
               client_id             = info$client_id,
               viewer_home_client_id = info$client_id)
  })

  # Sesión persistente: after a sign-in WITH the password (not one by pass,
  # not a reload of the same token), the page fetches its pass once.
  # Once this browser HOLDS its pass -- ?pase_ok=1 answers 200 only when the
  # request carried a pass that verifies (E2 point 1: a 204 from ?emitir= can
  # carry no cookie, or the browser may block it) --, ?token= leaves the address bar (replaceState, the rest of the
  # query stays): a copied link or the history no longer carries a live token,
  # and a reload comes back through the pass. Without the pass (no key, or the
  # fetch failed) the token stays, as before: a reload must not ask for the
  # password. replaceState fires no event, so clientData$url_search -- what
  # sesion_token() reads for T133/T148 -- keeps this session's token.
  .js_quitar_token <- paste0(
    "var hdQuitarToken=function(){try{var u=new URL(window.location.href);",
    "if(!u.searchParams.has('token'))return;u.searchParams.delete('token');",
    "var q=u.searchParams.toString();",
    "window.history.replaceState(window.history.state,'',u.pathname+(q?'?'+q:'')+u.hash);}catch(e){}};",
    "var hdPaseOk=function(){return fetch('./?pase_ok=1',{credentials:'same-origin',cache:'no-store'})",
    ".then(function(r){if(r&&r.status===200)hdQuitarToken();});};")
  pase_pedido <- reactiveVal(FALSE)
  observe({
    info <- current_user_info()
    if (isTRUE(isolate(pase_pedido())) || is.null(info) || identical(info$user, "unknown")) return()
    pase_pedido(TRUE)
    tok <- .t148_token_inicio
    via <- isTRUE(tryCatch(shinymanager:::.tok$get(tok)$hd_via_pase, error = function(e) FALSE))
    cod <- tryCatch(sesion_pase_codigo(list(user = info$user, client_id = info$client_id,
                                            login_at = isolate(res_auth$login_at), hd_via_pase = via), tok),
                    error = function(e) NULL)
    if (is.character(cod) && grepl("^[0-9a-f]{32}$", cod))
      shinyjs::runjs(paste0(.js_quitar_token, sprintf(
        "fetch('./?emitir=%s',{credentials:'same-origin',cache:'no-store'}).then(hdPaseOk).catch(function(){});",
        cod)))
    else if (via && isTRUE(tryCatch(sesion_pase_activo(), error = function(e) FALSE)))
      shinyjs::runjs(paste0(.js_quitar_token, "hdPaseOk().catch(function(){});"))
  })
  # E2 point 2: renew the pass every hour while this page is signed in AND
  # someone used it in that hour (click, key, touch or scroll), so its 12 h
  # count from the last activity: a forgotten tab does not keep the pass
  # alive (E2, 2nd review B). The first run (sign-in) only starts listening:
  # ?emitir= or the entry by pass has just issued a pass. After each renewal
  # ?pase_ok=1 marks the new pass seen (E2, 2nd review A).
  .js_actividad <- paste0(
    "if(!window.hdActividadLista){window.hdActividadLista=1;window.hdUltimaActividad=Date.now();",
    "['click','keydown','touchstart','scroll'].forEach(function(n){document.addEventListener(n,",
    "function(){window.hdUltimaActividad=Date.now();},{passive:true,capture:true});});}")
  pase_renovaciones <- 0L
  observe({
    invalidateLater(PASE_RENOVAR_MS)
    info <- current_user_info()
    if (is.null(info) || identical(info$user, "unknown")) return()
    if (!isTRUE(tryCatch(sesion_pase_activo(), error = function(e) FALSE))) return()
    pase_renovaciones <<- pase_renovaciones + 1L
    if (pase_renovaciones == 1L) shinyjs::runjs(.js_actividad)
    else shinyjs::runjs(paste0(.js_actividad, .js_quitar_token, sprintf(
      "if(Date.now()-window.hdUltimaActividad<%d)fetch('./?renovar_pase=1',{credentials:'same-origin',cache:'no-store'}).then(hdPaseOk).catch(function(){});",
      as.integer(PASE_RENOVAR_MS))))
  })

  logout_logged <- reactiveVal(FALSE)
  .log_logout_once <- function() {
    if (isTRUE(isolate(logout_logged()))) return(invisible(NULL))
    isolate(logout_logged(TRUE))
    login_ts <- session$userData$login_ts
    user     <- session$userData$login_user
    cid      <- session$userData$login_client_id %||% Sys.getenv("CLIENT_ID")
    if (is.null(user) || !nzchar(user)) return(invisible(NULL))
    # T87: a session that ends inside a client leaves it (reason "cierre").
    dentro <- tryCatch(isolate(jump_client_id()), error = function(e) NULL)
    if (!is.null(dentro)) t87_registrar_salto(dentro, NULL, user = user, home = cid, motivo = "cierre")
    dur_secs <- if (!is.null(login_ts))
      as.numeric(difftime(Sys.time(), login_ts, units = "secs")) else NA_real_
    log_action(user, "auth", "logout",
               sprintf("Cierre de sesión: %s%s", user,
                       if (!is.na(dur_secs))
                         paste0(" (", format_session_duration(dur_secs), " activo)") else ""),
               target_id = user,
               metadata  = list(user = user, duration_seconds = dur_secs,
                                login_ts  = if (!is.null(login_ts)) format(login_ts, "%Y-%m-%d %H:%M:%S") else NA_character_,
                                logout_ts = format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
               client_id             = cid,
               viewer_home_client_id = cid)
  }
  # Covers a tab close / inactivity timeout / browser crash -- any session
  # end that never routed through the "Salir" button's own call to
  # .log_logout_once() above.
  # T74: then write the activity log right away -- the host may sleep the
  # process minutes after the last session, and later:: dies with it.
  session$onSessionEnded(function() {
    .log_logout_once()
    tryCatch(.audit_flush_ahora(), error = function(e) NULL)
    # T144 (prod OOM, 2026-12-02): collect the ended session's garbage right
    # away. R grows its heap with dead sessions' objects before it collects
    # them and never gives that memory back, so reloads and closes ratchet the
    # process up to the container's 1 GB. Measured on dev (login, 4 reloads,
    # 3 sessions, all closed): peak 887 -> 758 MB. A second later, once the
    # session is torn down; it never fails the session's end.
    # PERF-MEM-b: the function is made in globalenv, NOT here -- made here, it
    # kept server()'s frame (and so this session) alive while it ran, and its
    # gc() could not collect the very session it was for (~42 MB held until
    # some later gc, 10-70 s). Two passes: the session has objects with
    # finalizers, which the first pass runs and the second frees.
    later::later(local(function() tryCatch({ gc(); invisible(gc()) }, error = function(e) NULL), envir = globalenv()), delay = 1)
  })

  # ── Emergency lock: terminate active sessions of locked accounts ─────────────
  # Runs once on session init. If the just-authenticated user appears in the
  # emergency lock file, reload the session immediately — this handles the case
  # where an account is locked while already logged in.
  #
  # Manual guard flag instead of observeEvent(..., once = TRUE) — same fix as
  # redirected_to_staff_home() below: once + req() self-destroys on the very
  # first firing of current_user_info() (its "unknown" placeholder, before
  # auth resolves) regardless of whether req() passed, so the check never
  # actually ran for the real user. This silently disabled the emergency-lock
  # kick-out for already-active sessions.
  emergency_lock_checked <- reactiveVal(FALSE)
  observe({
    info <- current_user_info()
    if (isTRUE(emergency_lock_checked())) return()
    if (is.null(info) || info$user == "unknown") return()
    lock <- tryCatch(read_emergency_lock(), error = function(e) NULL)
    # Checked once a fresh list is read; while S3 cannot be read (no list,
    # or only a stale one) it checks again every minute (CM14).
    if (is.null(lock) || isTRUE(attr(lock, "vieja"))) invalidateLater(60000)
    else emergency_lock_checked(TRUE)
    if (is.data.frame(lock) && nrow(lock) > 0 &&
        any(tolower(lock$username) == tolower(info$user))) {
      message("[SECURITY] Active session terminated — account locked: ", info$user)
      session$reload()
    }
  })

  # ── T133: sessions opened before the account's last password change ──────
  # The login moment (login_at, put in the token by auth_check_credentials())
  # against the account's password_changed_at, from the credentials cache
  # (auth_credenciales_de(): hd-admin's and the session's own folder, each
  # cached 60 s -- T166b; one S3 read a minute per folder at most, never
  # one per session). Checked when the session starts (a refresh, a new tab
  # or a copied link come in with an old token), when the accounts change
  # (shared$usuarios_db, T83) and every 5 minutes (another process, or a
  # staff member inside a client). An old one leaves through the same path
  # as "Salir". Manual flag, never once + req (the emergency lock's lesson).
  # The session that changed its own password renewed its login_at first
  # (.t133_renovar_login), so it stays. T189: the same check also closes a
  # session whose token another tab revoked with «Salir».
  .t133_token <- function() sesion_token(session)   # R/auth.R (T148 reads it too)
  .t133_renovar_login <- function(changed_at) {
    .tok_renovar_login(.t133_token(), changed_at)
    tryCatch(res_auth$login_at <- changed_at, error = function(e) NULL)
    session$userData$hd_credencial_at <- credencial_momento_de(changed_at)   # the password was just typed
    invisible(NULL)
  }
  sesion_vieja_cerrada <- reactiveVal(FALSE)
  observe({
    if (isTRUE(sesion_vieja_cerrada())) return()
    invalidateLater(5 * 60 * 1000)
    tryCatch({
      tryCatch(shared$usuarios_db(), error = function(e) NULL)   # T83 signal: re-check when accounts change
      info <- current_user_info()
      if (is.null(info) || identical(info$user, "unknown")) return()
      login_at <- isolate(tryCatch(res_auth$login_at, error = function(e) NULL))
      if (!sesion_debe_cerrarse(info$user, info$client_id, login_at, auth_credenciales_de(info$client_id))) {   # T166b: its folder only
        # T189 (PENDIENTES 321): «Salir» in another tab with the same link
        # takes the token out of shinymanager's registry (.tok$remove), but a
        # session already open stayed the account: current_user_info() asks
        # the registry only when it is computed (T148). Asked here too -- in
        # memory, 0 S3 reads -- so a revoked token leaves by the same path, at
        # the latest 5 minutes after «Salir». No row in Actividad: «Salir»
        # already wrote it. Only when the password check keeps the session:
        # an old password closes as before, with its row (T133 unchanged).
        if (tok_sesion_vigente(.t133_token())) return()
        sesion_vieja_cerrada(TRUE)
        message("[SECURITY] Session closed: token revoked (", info$user, ")")
        shinyjs::runjs("Shiny.setInputValue('.shinymanager_logout', Math.random(), {priority: 'event'});")
        return()
      }
      sesion_vieja_cerrada(TRUE)
      message("[SECURITY] Session closed: password changed after this login (", info$user, ")")
      log_action(user = info$user, module = "auth", action = "sesion_cerrada_contrasena",
                 description = tr("cuentas.log.sesion_cerrada_contrasena"), target_id = info$user,
                 client_id = info$client_id, viewer_home_client_id = info$client_id)
      # The sign-in page says why (www/login_guardia.js): the logout clears the
      # URL and reloads, so the reason goes in this tab's sessionStorage.
      shinyjs::runjs("try { sessionStorage.setItem('hd_login_motivo', 'contrasena'); } catch (e) {} Shiny.setInputValue('.shinymanager_logout', Math.random(), {priority: 'event'});")
    }, error = function(e) message("[SECURITY] password-change session check skipped: ", conditionMessage(e)))
  })

  # ── First-login password change gate ─────────────────────────────────────────
  # Accounts created via direct script (not the invite flow) have
  # requires_password_change = TRUE. If set, intercept navigation here and show
  # only the password-change UI — no modules are accessible until the password is set.
  #
  # Same once + req() fix as above.
  force_pw_checked <- reactiveVal(FALSE)
  observe({
    info <- current_user_info()
    if (isTRUE(force_pw_checked())) return()
    if (is.null(info) || info$user == "unknown") return()
    force_pw_checked(TRUE)
    # The account's own folder (T31 follow-up): without client_id this read
    # CLIENT_ID's (hd-admin in production), where a client's user has no
    # row, so the gate never showed for them.
    usuarios <- tryCatch(auth_load_usuarios(client_id = info$client_id), error = function(e) NULL)
    if (is.null(usuarios) || !nrow(usuarios)) return()
    row <- usuarios[tolower(usuarios$username) == tolower(info$user), , drop = FALSE]
    if (!nrow(row)) return()
    needs_change <- isTRUE(row$requires_password_change[1])
    if (needs_change) {
      showModal(modalDialog(
        title   = tagList(icon("lock"), paste0(" ", tr("comun.app.pw.titulo"))),
        footer  = NULL,
        easyClose = FALSE,
        size    = "s",
        tags$p(class = "text-muted small",
               tr("comun.app.pw.nota")),
        passwordInput("force_pw_new",  tr("comun.app.pw.nueva"), width = "100%"),
        passwordInput("force_pw_conf", tr("comun.app.pw.confirmar"), width = "100%"),
        uiOutput("force_pw_error"),
        actionButton("force_pw_submit", tr("comun.app.pw.boton"),
                     class = "btn btn-primary w-100 mt-2")
      ))
    }
  })

  # ── Stage 4 / Stage 2 Part A: set home_client_id from user record at login ────
  # Sets once per session and never changes again for the session's lifetime —
  # this is the user's home, not their current context. Staff (client_id =
  # "hd-admin") have an empty home; client users are locked to their own
  # prefix and have no context switcher.
  #
  # Deliberately NOT once = TRUE: current_user_info() legitimately fires once
  # with its "unknown" placeholder before shinymanager's auth resolves, and
  # observeEvent(once = TRUE) self-destroys on that very first firing
  # regardless of whether the inner req() below passed — req() only stops
  # that one invocation, it does not stop the once-wrapper from tearing the
  # whole observer down. That combination left home_client_id() permanently
  # NULL for every session, silently falling back through effective_client_id()
  # %||% to Sys.getenv("CLIENT_ID") (always "hd-admin" in this shared
  # deployment) — a native client user ended up reading Hopdesk's own S3
  # folder instead of their own. Idempotency is enforced explicitly instead,
  # by checking home_client_id() is still unset.
  observeEvent(current_user_info(), {
    if (!is.null(home_client_id())) return()
    info <- current_user_info()
    req(!is.null(info$user) && nzchar(info$user) && info$user != "unknown")
    cid <- info$client_id
    if (!is.null(cid) && nzchar(cid)) home_client_id(cid)
  }, ignoreNULL = TRUE)

  output$force_pw_error <- renderUI(NULL)

  observeEvent(input$force_pw_submit, {
    pw1 <- input$force_pw_new
    pw2 <- input$force_pw_conf
    # The one password rule (T31), the same as every other screen.
    err_pass <- contrasena_error(pw1)
    if (is.null(err_pass) && !identical(pw1, pw2)) err_pass <- "cuentas.error.contrasenas_distintas"
    if (!is.null(err_pass)) {
      output$force_pw_error <- renderUI(tags$p(class = "text-danger small mt-1", tr(err_pass)))
      return()
    }
    info     <- current_user_info()
    # Read and save in the account's own folder, never CLIENT_ID's (hd-admin
    # in production): that would save hd-admin's table, not the client's.
    usuarios <- tryCatch(auth_load_usuarios(client_id = info$client_id), error = function(e) NULL)
    if (is.null(usuarios)) return()
    idx <- which(tolower(usuarios$username) == tolower(info$user))
    if (!length(idx)) return()
    base_usuarios <- usuarios
    usuarios$password_hash[idx]            <- hash_password(pw1)
    usuarios$requires_password_change[idx] <- FALSE
    cambio_en <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    usuarios$password_changed_at[idx]      <- cambio_en
    tryCatch({
      # T72-H: the change leaves its row (it left none): who and that it was
      # changed -- never the password, its hash or anything from them.
      auth_save_usuarios(usuarios, client_id = info$client_id, base = base_usuarios,
                         evento = list(accion = "cambio_contrasena_obligatorio", modulo = "auth",
                                       usuario = info$user, home = info$client_id,
                                       descripcion = tr("cuentas.log.contrasena_obligatoria"),
                                       target_id = info$user))
      .t133_renovar_login(cambio_en)   # T133: this session changed it, so it stays
      removeModal()
      showNotification(tr("niveles.usuarios.aviso.contrasena_actualizada"), type = "message", duration = 4)
    }, error = function(e) {
      # The reason stays in the server's log; the person gets "try again".
      message("[AUTH] forced password change not saved for ", info$user, ": ", conditionMessage(e))
      output$force_pw_error <- renderUI(tags$p(class = "text-danger small mt-1", tr("comun.reintentar")))
    })
  }, ignoreInit = TRUE)


  # ── Shared state ────────────────────────────────────────────────────────────
  # All auxiliary objects are pre-loaded in global.R at process start.
  # Reading from .app_data_cache is instant (in-memory) vs ~400ms per S3 call.
  cf_preview_open   <- reactiveVal(FALSE)   # TRUE = preview panel visible
  cf_preview_prefill <- reactiveVal(NULL)   # Stage 5: export modal pre-fill payload
  sap_data          <- reactiveVal(list(AR = NULL, AP = NULL))
  moves_db              <- reactiveVal(NULL)
  policy_moves_db       <- reactiveVal(NULL)
  policy_catalog_db     <- reactiveVal(NULL)
  partner_policies_db   <- reactiveVal(NULL)
  holiday_overrides_db  <- reactiveVal(NULL)
  notes_df          <- reactiveVal(NULL)
  tags_db           <- reactiveVal(NULL)
  manual_inv        <- reactiveVal(NULL)
  sap_ov_db         <- reactiveVal(NULL)
  interco_v2        <- reactiveVal(list(ar_prefix = "C", ap_prefix = "P", companies = list()))
  pagar_hoy_db      <- reactiveVal(NULL)
  abonos_db         <- reactiveVal(NULL)
  proveedores_db     <- reactiveVal(NULL)
  parte_alias_map_db <- reactiveVal(NULL)   # populated in Phase 2 via register_synced
  conciliacion_rv    <- reactiveVal(NULL)   # populated in Phase 2 via register_synced
  proveedores_inactivos_db <- reactiveVal(NULL)
  papelera_rv           <- reactiveVal(NULL)
  active_entry_ledger   <- reactiveVal(NULL)
  sap_loading       <- reactiveVal(FALSE)
  sap_snapshot_info <- reactiveVal(list(AR = NULL, AP = NULL))
  current_user      <- reactive({
    # Prefer res_auth-driven current_user_info (reliable across overlay logins)
    ci <- tryCatch(current_user_info(), error = function(e) NULL)
    if (!is.null(ci) && nzchar(ci$user %||% "") && ci$user != "unknown") return(ci$user)
    # Fallback: shinymanager session cookie
    sm <- tryCatch(shinymanager::get_session_info(session), error = function(e) NULL)
    if (!is.null(sm) && nzchar(sm$user %||% "")) sm$user
    else session$user %||% "anon"
  })
  ctas_cuentas      <- reactiveVal(NULL)
  # Bancos module reactive vals
  bancos_movimientos_db <- reactiveVal(NULL)
  bancos_cuentas_db     <- reactiveVal(NULL)
  bancos_confirmados_db <- reactiveVal(NULL)
  .s3_load_complete     <- reactiveVal(FALSE)
  .carga_lista          <- reactiveVal(FALSE)   # AWS1b: Phase 2 at 100% (shared$carga_lista: writes that wait for it)
  .phase1_done          <- reactiveVal(FALSE)

  # ── Empresa data — live source from empresas.rds ─────────────────────────────
  # Populated by empresasServer after load/save; falls back to static COMPANY_MAP.
  empresas_db <- reactiveVal(NULL)

  # ── Grupos data — conglomerate / client-group registry ───────────────────────
  grupos_db        <- reactiveVal(NULL)

  # Stage 2 Part A: home vs. jump are two structurally separate reactiveVals —
  # never one conflated variable. home_client_id is set once at login and never
  # changes; jump_client_id is NULL unless a staff session is mid-jump (only a
  # session where current_user_info()$is_staff is TRUE may ever set it — see
  # tiers_module.R's context switcher). effective_client_id is what every data
  # loader keys off: the jumped client if any, else home.
  home_client_id      <- reactiveVal(NULL)
  jump_client_id      <- reactiveVal(NULL)
  effective_client_id <- reactive({ jump_client_id() %||% home_client_id() })

  # ── Nivel efectivo y permisos de la sesión (frente A1) ───────────────────────
  # A staff session inside a client works as the client's IT tier, and may
  # switch with "Ver como" to any client tier. The choice is per session and
  # resets on every jump: it is never remembered. Identity (current_user_info)
  # never changes; only the tier used for permissions and tabs does.
  ver_como_rv <- reactiveVal(NULL)
  observeEvent(jump_client_id(), { ver_como_rv(NULL) }, ignoreNULL = FALSE)

  tier_efectivo <- reactive({
    info <- current_user_info()
    if (isTRUE(info$is_staff) && !is.null(jump_client_id()))
      return(ver_como_rv() %||% nivel_ti())
    info$tier %||% ""
  })

  # Read by has_capability() (R/pasivos_capabilities.R), which has no `shared`.
  session$userData$usuario <- function() usuario_sesion()
  # T69: which tables' data may travel to this browser (hd_table_server reads
  # it before every push). By the effective tier, so a staff "ver como" sees
  # exactly what that tier gets. A tier with a tab list only gets its tabs'
  # tables (nivel_tabla_permitida(), R/tier_registry.R).
  # T87-M6: and a screen behind a permission (Usuarios) only to who may open it.
  session$userData$hd_tabla_permitida <- function(tabla) nivel_tabla_permitida_usuario(usuario_sesion(), tabla)
  # The same rule for a whole tab, for modules that push something of their
  # own without a bound output (the Agenda's badges).
  # Both fail closed while the tier is not known yet (the session's start).
  session$userData$hd_pestana_permitida <- function(tab) nivel_pestana_permitida(tier_efectivo(), tab)

  # Bumped by the Usuarios screen after saving permissions or tier config.
  permisos_version <- reactiveVal(0L)

  # ── T188: the two files the session's permissions come from ─────────────────
  # usuario_sesion() used to read them itself, each under tryCatch -> NULL: a
  # FAILED read of the client's tiers_config.rds was taken for "never
  # configured" (the registry's defaults, which can be MORE than the client
  # set: an Admin whose payment confirmation was switched off had it back),
  # and a failed usuarios.rds dropped the user's own overrides. Silently, for
  # the whole session. Now .permisos_leer() reads them strictly, as an opening
  # table (R/apertura_lecturas.R): a failure is marked, named in the opening's
  # or the jump's notice and read once more 10 s later -- the retry puts what
  # it reads here, and the permissions come back by themselves. While a source
  # this context needs is not read (failed, or not yet), the session gets
  # permisos_minimos() (R/permisos.R): every key OFF but the tier's locked
  # ones -- the closed state of a session whose tier is not known yet.
  # Each holds list(ok, cid, user, valor) of its last read; usuario_sesion()
  # takes it only for the client (and user) it was read for.
  .permisos_cfg_rv <- reactiveVal(NULL)
  .permisos_ov_rv  <- reactiveVal(NULL)

  # Reads what the session's current context needs: the user's own overrides
  # at home (a staff session inside a client has none), the tier config of
  # the client the session is in for a client tier (a staff tier has none).
  # Returns the sources whose read failed (their marks: "permisos_usuario",
  # "tiers_config"). Nothing before the user and the home client are known.
  .permisos_leer <- function() isolate({
    info <- current_user_info()
    user <- info$user %||% ""
    home <- home_client_id()
    if (is.null(home) || !nzchar(user) || identical(user, "unknown")) return(character())
    jumped   <- isTRUE(info$is_staff) && !is.null(jump_client_id())
    cid      <- effective_client_id()
    fallidas <- character()
    if (!jumped) {
      ov <- function(ok, v = "{}") .permisos_ov_rv(list(ok = ok, cid = home, user = user, valor = v))
      apertura_cargar(session, "permisos_usuario",
        function() {
          u <- auth_load_usuarios(client_id = home)   # stop()s on a failed read; no file: no rows
          if (!is.data.frame(u) || !nrow(u)) return("{}")
          row <- u[tolower(trimws(u$username)) == tolower(trimws(user)), , drop = FALSE]
          if (nrow(row)) row$permisos[1] %||% "{}" else "{}"
        },
        function(v) ov(TRUE, v),
        al_fallar = function() { fallidas <<- c(fallidas, "permisos_usuario"); ov(FALSE) })
    }
    if (!is_staff_tier(tier_efectivo())) {
      cf <- function(ok, v = NULL) .permisos_cfg_rv(list(ok = ok, cid = cid, valor = v))
      apertura_cargar(session, "tiers_config",
        function() .s3_leer_para_escribir(S3_KEYS$tiers_config, cid),   # NULL: none saved; stop(): not read
        function(v) cf(TRUE, v),
        al_fallar = function() { fallidas <<- c(fallidas, "tiers_config"); cf(FALSE) })
    }
    fallidas
  })

  # What usuario_sesion() resolves from, for `info` and `tier`: leidos = FALSE
  # when a source this context needs is not read for it.
  .permisos_fuentes <- function(info, tier) {
    out <- list(leidos = TRUE, overrides = "{}", cfg = NULL)
    jumped <- isTRUE(info$is_staff) && !is.null(jump_client_id())
    if (!jumped && nzchar(info$user %||% "") && !identical(info$user, "unknown")) {
      ov <- .permisos_ov_rv()
      if (permisos_fuente_vigente(ov, home_client_id(), info$user)) out$overrides <- ov$valor %||% "{}"
      else out$leidos <- FALSE
    }
    if (!is_staff_tier(tier)) {
      cf <- .permisos_cfg_rv()
      if (permisos_fuente_vigente(cf, effective_client_id())) out["cfg"] <- list(cf$valor)
      else out$leidos <- FALSE
    }
    out
  }

  # Read at sign-in, as soon as the user and the home client are known --
  # after the read-ahead (priority 100), before anything that shows a
  # permission (the menu is at -1) -- and on every jump, before the menu too.
  # (The jump observer, at -3, drops every mark of the context left with
  # apertura_salto(); a source that failed is read once more there, so it
  # goes into that jump's notice and retry.) At the opening, the notice and
  # the retry come at the end of Phase 2, as group_config's.
  .permisos_obs <- observe({
    current_user_info(); home_client_id(); jump_client_id()
    .permisos_leer()
  }, priority = 50)
  # After a save in Usuarios: read again; a failure gets its notice and its
  # retry now (the opening's already went).
  .permisos_releer_obs <- observeEvent(permisos_version(), {
    if (length(.permisos_leer())) apertura_fin_permisos(session)
  }, ignoreInit = TRUE, priority = 50)

  usuario_sesion <- reactive({
    info <- current_user_info()
    tier <- tier_efectivo()
    f    <- .permisos_fuentes(info, tier)
    list(user = info$user, name = info$name, tier = tier, tier_real = info$tier,
         is_staff = isTRUE(info$is_staff), viendo_como = isTRUE(info$is_staff) && !is.null(jump_client_id()),
         permisos = if (f$leidos) permisos_resueltos(tier, f$overrides, f$cfg) else permisos_minimos(tier))
  })

  hop_grants_db    <- reactiveVal(.schema_hop_grants())

  # S3-folder isolation is the real fence: CLIENT_ID prefix in .s3_key() ensures
  # every deployment reads only its own folder (e.g. networks/ or hopdesk/).
  # No in-app filtering by visible_initials needed — stub returns NULL (= no filter).
  visible_initials <- reactive({ NULL })

  # Named vector: initials → nombre_corto for active, non-deleted companies.
  # Falls back to the static COMPANY_MAP only while empresas_db is NULL (loading).
  # An empty data.frame means the client has no companies — return c(), never the
  # hardcoded Networks fallback. This prevents cross-client data leakage when
  # switching from a populated client (e.g. networks) to an empty one (e.g. hopdesk).
  company_map_rv <- reactive({
    # Admin deployment: for a STAFF session, company pills only make sense in
    # a jumped client context — hd-admin's own S3 prefix may contain stale or
    # seeded empresa data, so ignore it while staff sit at home. This must
    # NOT apply to a native client session: jump_client_id() is a staff-only
    # concept and is always NULL for a client user, so checking it alone here
    # was zeroing out every native client's own real company list too (found
    # during Stage 3b, 2026-07-16 — the actual gate is is_staff, not "is
    # jump_client_id set").
    if (IS_ADMIN_DEPLOYMENT) {
      is_staff <- isTRUE(tryCatch(current_user_info()$is_staff, error = function(e) FALSE))
      if (is_staff && is.null(tryCatch(jump_client_id(), error = function(e) NULL))) return(c())
    }
    df <- empresas_db()
    if (is.null(df)) return(c())  # NULL = still loading: no companies yet, never another client's
    active <- df[
      (is.na(df$deleted) | df$deleted != TRUE) &
      (isTRUE(df$activa) | df$activa == TRUE), , drop = FALSE]
    if (!nrow(active)) c() else setNames(active$nombre_corto, active$initials)
  })

  # ── Empresa toggle state ─────────────────────────────────────────────────────
  # Starts empty; refreshes to full selection when empresas loads.
  empresa_sel_rv <- reactiveVal(character(0))

  # When empresas data arrives, preserve the user's current filter — only
  # auto-add empresas they haven't seen before. The names seen last time are
  # kept per session (they used to live in .GlobalEnv, shared by every session
  # and client, so another session's list decided what counted as "new").
  prev_company_names <- character(0)
  observeEvent(empresas_db(), {
    cmap     <- company_map_rv()
    all_now  <- unname(cmap)
    cur_sel  <- empresa_sel_rv()
    # Track which full names were present last time so we can detect new arrivals.
    prev       <- prev_company_names
    new_cos    <- setdiff(all_now, prev)
    keep_sel   <- intersect(cur_sel, all_now)
    # If the user had a non-empty selection, preserve it and append any new empresas.
    # If somehow empty (first load or all empresas removed), default to all.
    new_sel    <- if (length(keep_sel)) union(keep_sel, new_cos) else all_now
    if (!identical(new_sel, cur_sel)) empresa_sel_rv(new_sel)
    prev_company_names <<- all_now
  }, ignoreNULL = TRUE)

  # Single handler for all empresa toggle buttons — works for both static and
  # dynamic company lists. Buttons fire input$emp_btn_clicked with the initials.
  observeEvent(input$emp_btn_clicked, {
    initials <- input$emp_btn_clicked
    cmap     <- company_map_rv()
    nombre   <- cmap[[initials]]
    if (!is.null(nombre)) {
      cur <- empresa_sel_rv()
      empresa_sel_rv(if (nombre %in% cur) setdiff(cur, nombre) else union(cur, nombre))
    }
  }, ignoreInit = TRUE, ignoreNULL = TRUE)

  # Empty until the data says which (T39); the selector shows the base meanwhile.
  currency_choices <- list(
    AR = reactiveVal(character()),
    AP = reactiveVal(character())
  )

  ic_map_target <- reactiveVal(NULL)

  # Initialize empty; populated in Phase 2 alongside the other deferred keys.
  # Avoids two synchronous S3 reads blocking the server() body at startup.
  pasivos_provisions_db        <- reactiveVal(.schema_pasivos_provision())
  pasivos_liabilities_db       <- reactiveVal(.schema_pasivos_liability())
  # One-shot flag: set TRUE by PPM save handlers before they update
  # pasivos_provisions_db so the ledger auto-refresh observer skips re-opening
  # the calendar modal after an external provision add.
  suppress_ledger_prov_refresh <- reactiveVal(FALSE)

  # Forecasting reactiveVals — populated in Phase 2.
  forecasting_series_observations_db <- reactiveVal(.schema_forecasting_series_observations())
  forecasting_metrics_db             <- reactiveVal(.schema_forecasting_metrics())
  forecasting_subscriptions_db       <- reactiveVal(.schema_forecasting_subscriptions())
  forecasting_manual_curves_db       <- reactiveVal(.schema_forecasting_manual_curves())
  active_cal_ledger                  <- reactiveVal("AR")
  # .cal_fade_pending     <- reactiveVal(FALSE)  # OVERLAY FADE — abandoned (see observer below)
  # .ar_post_phase2_count <- reactiveVal(0L)     # OVERLAY FADE — abandoned (see observer below)
  # Starts empty; Phase 2 loads the session's own client (and the context-switch
  # observer reloads it on a jump). It used to start with load_group_config()
  # without a client_id -- the process's (hd-admin's) group name and logo -- and,
  # since nothing reloaded it for a native client, kept it for the whole session.
  group_config_rv <- reactiveVal(.schema_group_config())

  # ── Treasury data by tier (T69b) ───────────────────────────────────────────
  # Every treasury reactive listed in HD_REACTIVOS_TESORERIA (tier_registry.R)
  # is wrapped here, before anything takes it: reading it gives its empty
  # start value when the effective tier may not see any of its tabs (Compras:
  # only PAN and REQ) or is not known yet (fail closed). So no output, modal,
  # badge or Panorama section of a treasury tab has anything to send to that
  # browser, whoever reads it. Writing goes straight through, and the loads
  # (Phase 1/2, the client jump, the sync bus) are untouched: a staff "ver
  # como" back to a full tier sees everything again at once. App.R's own
  # bookkeeping (process caches, SAP change checks) reads crudo(x)().
  .rv_por_nivel <- function(rv, nombre) {
    force(rv); force(nombre)
    inicial <- isolate(rv())
    f <- function(value) {
      if (!missing(value)) return(rv(value))
      permitido <- tryCatch(nivel_reactivo_permitido(tier_efectivo(), nombre), error = function(e) FALSE)
      if (!isTRUE(permitido)) return(inicial)
      rv()
    }
    attr(f, "crudo") <- rv
    f
  }
  # The raw reactive is a function: not through %||%, which looked at it with
  # is.na() -- the "is.na() applied to ... 'closure'" warnings in prod's log,
  # 20 per sign-in (T88-3c). Same result, no warning.
  crudo <- function(x) { r <- attr(x, "crudo"); if (is.null(r)) x else r }
  # …and a session may write a treasury table only if it may read it:
  # .s3_write() asks this before writing (a whole-copy save from the empty
  # value would wipe the table). Fail closed while the tier is unknown.
  session$userData$hd_escritura_permitida <- function(key) nivel_escritura_permitida(tier_efectivo(), key)
  # What a refused write records (.t69b_revisar_escritura): the tier and the
  # tenancy, for the server log and app_audit.
  session$userData$hd_nivel_efectivo <- function() tier_efectivo()
  session$userData$hd_cliente      <- function() effective_client_id()
  session$userData$hd_cliente_casa <- function() home_client_id()
  for (.nm in names(HD_REACTIVOS_TESORERIA))
    if (exists(.nm, envir = environment(), inherits = FALSE))
      assign(.nm, .rv_por_nivel(get(.nm, envir = environment(), inherits = FALSE), .nm), envir = environment())

  # ── Requisiciones ↔ Calendario / Pasivos / historial (E3b) ────────────────
  # The tabs that show the evidence clip start before requisicionesServer(),
  # and each module keeps its own copy of `shared`: so these entries are in
  # the list from the start and reach Requisiciones through req_puente,
  # filled in once it starts. Contract: requisiciones/E3b_tareas.md.
  req_puente  <- new.env(parent = emptyenv())
  req_version <- reactiveVal(0L)
  # Correo del usuario (4): «Mi correo» (R/mi_correo.R), opened from the ☰
  # panel and from Panorama's notice (destino MI_CUENTA). Its state (the
  # account's address) is shared$mi_correo. Never while visiting a client.
  # `shared` is read lazily (it is built just below).
  mi_correo_estado <- mi_correo_server("mic", usuario = current_user_info,
    visitando = function() !is.null(tryCatch(jump_client_id(), error = function(e) NULL)),
    senal = function() tryCatch(shared$usuarios_db(), error = function(e) 0),
    tema = function() tryCatch(correo_tema(current_user_info()$client_id), error = function(e) NULL))
  # Passkeys: «Huella o Face ID» (R/passkeys_modulo.R), opened from the ☰
  # panel and from Ajustes › «Mi cuenta». Also while visiting a client: the
  # passkey is the person's, and current_user_info() stays their own account;
  # visitando() only adds the line «para tu cuenta (usuario X)» to the dialog.
  passkeys <- passkeys_server("pk", usuario = current_user_info,
    visitando = function() !is.null(tryCatch(jump_client_id(), error = function(e) NULL)))

  # A fresh credential (fingerprint or password) for what moves money or
  # access when the session's credential is older than 12 h: the window and
  # its checks, once per session (credencial_fresca(), R/sesion_pase.R).
  credencial_fresca_servidor(input, output, session,
                             usuario = function() session$userData$login_user,
                             cliente = function() effective_client_id(),
                             casa    = function() home_client_id())

  shared <- list(
    req_version         = req_version,
    req_clip            = function(provision_ids)
      requisiciones_clip(tryCatch(effective_client_id(), error = function(e) NULL),
                         tryCatch(usuario_sesion(), error = function(e) NULL), provision_ids),
    req_abrir_evidencia = function(provision_id) {
      f <- req_puente$abrir
      if (is.function(f)) f(provision_id) else invisible(FALSE)
    },
    # MÓVIL F3 (D2): one requisition's detail by its id -- Panorama's REQ:<id>
    # (E2) and the approval e-mail's ?req=<id>. The module takes the id (its
    # permission, a well-formed id) and opens it once its list is read; here
    # only the tab is chosen. TRUE when the id was taken.
    req_abrir_detalle = function(id) {
      f <- req_puente$abrir_detalle
      if (!is.function(f) || !isTRUE(f(id))) return(invisible(FALSE))
      updateNavbarPage(session, "nav", selected = "REQ")
      invisible(TRUE)
    },
    sap_data          = sap_data,
    carga_lista       = .carga_lista,   # AWS1b: read-only for modules (Panorama's last visit waits for it)
    sap_loading       = sap_loading,
    moves_db             = moves_db,
    policy_moves_db      = policy_moves_db,
    policy_catalog_db    = policy_catalog_db,
    partner_policies_db  = partner_policies_db,
    holiday_overrides_db = holiday_overrides_db,
    notes_df          = notes_df,
    tags_db           = tags_db,
    manual_inv        = manual_inv,
    sap_ov_db         = sap_ov_db,
    interco_v2        = interco_v2,
    pagar_hoy_db      = pagar_hoy_db,
    abonos_db         = abonos_db,
    proveedores_db    = proveedores_db,
    proveedores_inactivos_db = proveedores_inactivos_db,
    parte_alias_map_db     = parte_alias_map_db,
    papelera_rv       = papelera_rv,
    sap_snapshot_info = sap_snapshot_info,
    active_cal_ledger   = active_cal_ledger,
    active_entry_ledger = active_entry_ledger,
    current_user        = current_user,
    current_user_info   = current_user_info,
    usuario             = usuario_sesion,
    tier_efectivo       = tier_efectivo,
    ver_como            = ver_como_rv,
    permisos_version    = permisos_version,
    amount_col        = reactive("Saldo vencido"),
    empresa_sel       = empresa_sel_rv,
    empresas_db       = empresas_db,
    grupos_db         = grupos_db,
    home_client_id      = home_client_id,
    jump_client_id      = jump_client_id,
    effective_client_id = effective_client_id,
    hop_grants_db     = hop_grants_db,
    # T83: signals only (a number that changes), not tables: Usuarios and
    # Invitaciones re-read their own lists when another session changed them.
    usuarios_db       = reactiveVal(0),
    mi_correo         = mi_correo_estado,   # Correo del usuario (4): list(correo, leido)
    passkeys_abrir    = passkeys$abrir,     # «Huella o Face ID» from Ajustes › «Mi cuenta»
    # T133: after a session changes its OWN password (Usuarios), it renews
    # its login moment so it is not closed as an old one.
    sesion_renovar_login = .t133_renovar_login,
    invitaciones_db   = reactiveVal(0),
    # T103 F2: same kind of signal -- an ERP snapshot was saved elsewhere.
    erp_foto_db       = reactiveVal(0),
    visible_initials  = visible_initials,
    company_map       = company_map_rv,
    ctas_cuentas           = ctas_cuentas,
    bancos_movimientos     = bancos_movimientos_db,
    bancos_movimientos_db  = bancos_movimientos_db,   # alias: sync_bus uses this name
    bancos_cuentas         = bancos_cuentas_db,
    bancos_confirmados     = bancos_confirmados_db,
    bancos_confirmados_db  = bancos_confirmados_db,   # alias: sync_bus uses this name
    conciliacion_rv        = conciliacion_rv,
    pasivos_provisions_db        = pasivos_provisions_db,
    pasivos_liabilities_db       = pasivos_liabilities_db,
    suppress_ledger_prov_refresh = suppress_ledger_prov_refresh,
    forecasting_series_observations_db = forecasting_series_observations_db,
    forecasting_metrics_db             = forecasting_metrics_db,
    forecasting_subscriptions_db       = forecasting_subscriptions_db,
    forecasting_manual_curves_db       = forecasting_manual_curves_db,
    ic_map_target          = ic_map_target,
    currency_choices  = currency_choices,
    month_val         = list(
      AR = reactive(input$month_sel %||% hoy_usuario()),
      AP = reactive(input$month_sel %||% hoy_usuario())
    ),
    currency = list(
      AR = reactive(input$cur_ar),
      AP = reactive(input$cur_ap)
    ),
    ic_mode = list(
      AR = reactive(input$ic_mode %||% "exclude"),
      AP = reactive(input$ic_mode %||% "exclude")
    ),
    group_config   = group_config_rv,
    # T175: TRUE while this session holds `tabla` as not read -- at the opening
    # (Phase 2, T171) or on the last client jump (CM38) -- so its copy may be
    # the empty one. The saves that work from that copy (alias map, policy
    # catalog) refuse. Not reactive: the callers ask at the moment of saving.
    tabla_no_leida = function(tabla) !apertura_leida(session, tabla),
    group_name     = reactive({ group_config_rv()$group_name %||% "" }),
    group_logo_raw = reactive({ group_config_rv()$logo_raw }),
    group_logo_ext = reactive({ group_config_rv()$logo_ext %||% "png" }),
    # The client's base currency: list(moneda, origen) -- "ajuste" (chosen in
    # Ajustes generales) or "omision" (MONEDA_BASE_OMISION). R/monedas.R;
    # nothing else decides it (Luis, 2026-11-16).
    moneda_base_cliente = reactive(moneda_base_resolver(group_config_rv()$moneda_base)),
    cf_preview_open   = cf_preview_open,
    cf_preview_prefill = cf_preview_prefill,
    # Banxico FIX for Panorama's Cinta: list(valor, cambio_pct, fecha), or
    # NULL when there is no figure (nothing is shown then). R/fx_banxico.R:
    # one global daily cache, kept 10 minutes per process, failing closed.
    fx_fix            = function() fx_fix()
  )
  # Read by moneda_base_sesion() (R/ui_components.R), for code that has no `shared`.
  session$userData$moneda_base <- function() shared$moneda_base_cliente()$moneda

  # TEMA stage 5: the theme of the client being viewed. group_config_rv() is
  # reloaded on every jump and return (and holds the empty schema when the
  # read failed), so this follows effective_client_id() with no read of its
  # own; anything unknown or missing is the default. Only this session's
  # userData: nothing is shared between sessions. tema_de_sesion() (Word,
  # PDF, Excel, SVG) reads the same reactive.
  # TEMA 6-7: the user's own theme (preferencias.rds of their home client)
  # when their client allows it, else the client's (tema_de_usuario()). Read
  # when this client's config is known (tema_cargado). No preference, or a
  # failed read: NULL, the client's theme, and the start goes on. A HopDesk
  # staff member visiting a client sees the client's.
  tema_usuario_rv <- reactiveVal(NULL)
  observeEvent(tema_cargado(), {
    u   <- isolate(current_user_info())$user %||% ""
    cid <- isolate(home_client_id()) %||% ""
    t   <- if (nzchar(u) && nzchar(cid)) tryCatch(prefs_leer(cid, u)$tema, error = function(e) NULL) else NULL
    tema_usuario_rv(if (is.character(t) && length(t) == 1L && !is.na(t)) t else NULL)
  }, ignoreInit = TRUE)
  # T169: the jump is read isolated and the theme is recomputed on
  # tema_cargado. jump_client_id() changes at the START of a jump, and its
  # context switch (observeEvent(jump_client_id()) below) reads the new
  # client's group_config later. Reacting to the jump itself sent the previous
  # client's theme under the new client's id (and the page remembered it for
  # that client) until the second message. tema_cargado also covers a jump
  # between two clients with identical configs (the reactiveVal does not
  # change, so only the bump says "recompute with the new jump").
  hd_tema <- reactive({
    tema_cargado()
    tema_de_usuario(tema_usuario_rv(), group_config_rv(),
                    viendo_cliente = !is.null(isolate(jump_client_id())))
  })
  session$userData$hd_tema <- hd_tema
  # The page's <html data-hd-tema>: R/tema_registro.R's head script applies
  # it (closed list) and remembers it per client for the next first paint.
  # Sent only once THIS client's group_config has been read (Phase 2 at sign-
  # in, the context switch on a jump: each bumps tema_cargado): before that
  # group_config_rv() holds the empty schema, and sending its default would
  # flash Clásico over the Marca the head script already painted. The client
  # is read isolated, so a jump sends nothing until its own config is in.
  tema_cargado <- reactiveVal(0L)
  observe({
    req(tema_cargado() > 0L)
    session$sendCustomMessage("hdTema", list(tema = hd_tema(),
                                             cliente = isolate(effective_client_id()) %||% ""))
  })

  # ── Cash Flow Preview toggle ─────────────────────────────────────────────────
  observeEvent(input$btn_preview_open, {
    cf_preview_open(!cf_preview_open())
  }, ignoreInit = TRUE)

  # ── Calendario fijo por nivel (Compras ve solo CxP) ─────────────────────────
  observe({
    fijo <- nivel_calendario(tier_efectivo())
    if (!is.null(fijo)) {
      active_cal_ledger(fijo)
      if (fijo == "AR") { shinyjs::show("cal_ar_wrapper"); shinyjs::hide("cal_ap_wrapper") }
      else              { shinyjs::hide("cal_ar_wrapper"); shinyjs::show("cal_ap_wrapper") }
    }
    shinyjs::runjs(sprintf(
      "document.body.classList.toggle('hd-cal-fijo', %s);
       if (!document.getElementById('hd-cal-fijo-css')) {
         var st = document.createElement('style'); st.id = 'hd-cal-fijo-css';
         st.textContent = 'body.hd-cal-fijo .cal-ledger-toggle{display:none!important}';
         document.head.appendChild(st);
       }", tolower(!is.null(fijo))))
  })

  # The server refuses anyway; this only keeps the button from being offered.
  observe({
    shinyjs::toggle("btn_add_entry", condition = puede(usuario_sesion(), "can_register_payments"))
  })

  # ── Calendar ledger toggle (Cobros / Pagos pill) ────────────────────────────
  observeEvent(input$cal_ledger_toggle, {
    ledger <- input$cal_ledger_toggle
    if (!ledger %in% c("AR", "AP")) return()
    if (!is.null(nivel_calendario(tier_efectivo()))) return()   # fixed by tier
    active_cal_ledger(ledger)
    if (ledger == "AR") {
      shinyjs::show("cal_ar_wrapper"); shinyjs::hide("cal_ap_wrapper")
    } else {
      shinyjs::hide("cal_ar_wrapper"); shinyjs::show("cal_ap_wrapper")
    }
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  # ── Cross-session sync bus ───────────────────────────────────────────────────
  # Registry-based: every shared reactiveVal declared here propagates to other
  # sessions within 3s of its save_*() call bumping the version.
  # pagar_hoy_db uses the in-memory .agenda_sync$data slot (no S3 hit);
  # all other keys re-read from S3 only when their version changes.
  # All loaders accept client_id = NULL so setup_sync_bus() can pass the active
  # client context through to each S3 read when a staff member has jumped contexts.
  register_synced(
    "pagar_hoy_db",
    S3_KEYS$pagar_hoy_sync,
    # No process-global copy any more (it mixed clients and went stale): the
    # per-session loader reads this session's own client from S3, shared or
    # per-user file depending on that client's own sync setting.
    function(client_id = NULL) NULL,
    per_session_loader = function(shared) {
      cid  <- isolate(tryCatch(shared$effective_client_id(), error = function(e) NULL))
      user <- isolate(tryCatch(shared$current_user(), error = function(e) ""))
      if (is.null(cid) || !nzchar(cid)) return(NULL)
      # NULL on a failed read: the session keeps its agenda, never an empty one.
      tryCatch(safe_load_pagar_hoy(username = user, client_id = cid), error = function(e) NULL)
    }
  )
  register_synced("bancos_confirmados_db", S3_KEYS$bancos_confirmados,
                  load_bancos_confirmados)
  register_synced("bancos_movimientos_db", S3_KEYS$bancos_movimientos,
                  function(client_id = NULL)
                    load_bancos_movimientos(include_deleted = TRUE,
                                            client_id       = client_id))
  register_synced("ctas_cuentas",          S3_KEYS$ctas_cuentas,
                  load_ctas_cuentas)
  register_synced("proveedores_db",        S3_KEYS$proveedores,
                  load_proveedores)
  register_synced("empresas_db",           S3_KEYS$empresas,
                  load_empresas)
  register_synced("grupos_db",             S3_KEYS$grupos,
                  load_grupos)
  register_synced("pasivos_provisions_db",  S3_KEYS$pasivos_provisions,
                  load_pasivos_provisions)
  register_synced("pasivos_liabilities_db", S3_KEYS$pasivos_liabilities,
                  load_pasivos_liabilities)
  register_synced("papelera_rv", S3_KEYS$papelera,        load_papelera)
  # manual_inv was missing from this registry entirely (found 2026-07-24, a
  # real incident: an open tab's stale copy silently survives forever,
  # never self-healing like every other key here does) -- one-line fix,
  # same shape as papelera_rv above.
  register_synced("manual_inv",  S3_KEYS$manual,          load_manual)
  register_synced("notes_df",   S3_KEYS$notes,          load_notes)
  register_synced("tags_db",    S3_KEYS$tags,            load_tags)
  register_synced("moves_db",   S3_KEYS$moves,           load_moves)
  register_synced("policy_catalog_db", S3_KEYS$policy_catalog, load_policy_catalog)
  register_synced("forecasting_series_observations_db",
                  S3_KEYS$forecasting_series_observations,
                  load_forecasting_series_observations)
  register_synced("forecasting_metrics_db",
                  S3_KEYS$forecasting_metrics,
                  load_forecasting_metrics)
  register_synced("forecasting_subscriptions_db",
                  S3_KEYS$forecasting_subscriptions,
                  load_forecasting_subscriptions)
  register_synced("forecasting_manual_curves_db",
                  S3_KEYS$forecasting_manual_curves,
                  load_forecasting_manual_curves)
  register_synced("conciliacion_rv",    S3_KEYS$conciliacion,    load_conciliacion)
  register_synced("parte_alias_map_db", S3_KEYS$parte_alias_map, load_parte_alias_map)

  # The following 8 were found missing entirely (2026-07-29): each has a real,
  # actively-used save_*()/load_*() pair, but a change to any of them by one
  # session was invisible to every other open session until that session's
  # next full login -- not slow, just never, until then. Same shape as every
  # registration above.
  register_synced("abonos_db",                S3_KEYS$abonos,           load_abonos)
  register_synced("interco_v2",                S3_KEYS$interco_v2,      load_interco_v2)
  register_synced("sap_ov_db",                 S3_KEYS$sap_overrides,   load_sap_overrides)
  register_synced("proveedores_inactivos_db",  S3_KEYS$proveedores_inactivos, load_proveedores_inactivos)
  register_synced("partner_policies_db",       S3_KEYS$partner_policies, load_partner_policies)
  register_synced("policy_moves_db",           S3_KEYS$policy_moves,    load_policy_moves)
  register_synced("holiday_overrides_db",      S3_KEYS$holiday_overrides, load_holiday_overrides)
  # hop_grants_db is intentionally NOT client-scoped (staff access grants are
  # global to the Hopdesk deployment, stored under a fixed hd-admin/ key --
  # see .HOP_GRANTS_KEY in R/persistence.R, same convention as the emergency
  # lock file) -- load_hop_grants() takes no client_id argument at all, unlike
  # every other loader here, so wrap it to tolerate being called with one
  # (setup_sync_bus() always passes client_id when a staff session has jumped
  # to another client's context; without this wrapper that call would error).
  register_synced("hop_grants_db", .HOP_GRANTS_KEY,
                  function(client_id = NULL) load_hop_grants())
  # T83: the client's accounts (auth_save_usuarios) and the invitations
  # (pending_invites.rds) as SIGNALS: the loader reads nothing, it only hands
  # a new number so Usuarios / Invitaciones re-read their own lists (strict,
  # their own client). Their s3_key is no table's on purpose: a registered
  # table's failed .s3_write is staged by the offline queue (R/offline_queue.R),
  # and usuarios / pending_invites must never be replayed from a local copy.
  # PERF16 (b): senal = TRUE -- a session's base keeps the process's number for
  # them (their observers may re-read from a copy the process keeps).
  register_synced("usuarios_db",     SENAL_USUARIOS,     function(client_id = NULL) as.numeric(Sys.time()), senal = TRUE)
  register_synced("invitaciones_db", SENAL_INVITACIONES, function(client_id = NULL) as.numeric(Sys.time()), senal = TRUE)
  register_synced("erp_foto_db",     SENAL_FOTO_ERP,     function(client_id = NULL) as.numeric(Sys.time()), senal = TRUE)   # T103 F2

  # PERF16 (b): .sync_fijar_base(cid) fixes the session's base -- the client's
  # stamp read BEFORE its data: at sign-in (PERF11's observer, below) and on
  # every jump. Until then the bus waits (60 s at most, then the way before).
  .sync_fijar_base <- setup_sync_bus(session, shared, poll_ms = 8000,
                                     active_client_rv = effective_client_id, sesion_n = .sn, espera_base_s = 60)   # PERF16: [SYNC]'s s=

  # ── Abono parcial ─────────────────────────────────────────────────────────────
  setup_abono_browse(input, output, session,
                     sap_data, abonos_db, pagar_hoy_db, current_user,
                     client_id = shared$effective_client_id,
                     autorizado = function() puede_o_avisa(shared, "can_register_payments"))

  # ── Pasivos lifecycle observers and module ────────────────────────────────────
  setup_pasivos_observers(input, output, session, shared)
  setup_pasivos_module(input, output, session, shared)
  # pt$abrir_provision_manual: the "+ Provisión manual" form, prefilled from a
  # requisition (E3b); Requisiciones' "Crear provisión" opens it.
  pt <- pasivos_table_module_server("pt", shared)

  # ── Stage 4: wizard, edit-confirm ─────────────────────────────────────────
  setup_pasivos_wizard(input, output, session, shared)
  setup_pasivos_edit_confirm(input, output, session, shared)

  # ── Stage 6.1: Forecasting module ─────────────────────────────────────────
  forecastingServer("fc", shared)

  # ── Requisiciones (front E) ───────────────────────────────────────────────
  # Reads S3 only while its tab is open.
  req_srv <- requisicionesServer("req", shared, activa = reactive(identical(input$nav, "REQ")),
                                 abrir_provision = pt$abrir_provision_manual)
  req_puente$abrir <- req_srv$abrir_por_provision
  req_puente$abrir_detalle <- req_srv$abrir_por_id
  # MÓVIL F3: the approval e-mail's button carries ?req=<id> (scripts/
  # notificaciones_job.R). Once signed in, with the permissions read, that
  # requisition opens; an id the session cannot see opens nothing. Once per
  # session (a guard flag, not once = TRUE: see emergency_lock_checked).
  req_enlace_visto <- reactiveVal(FALSE)
  observe({
    if (isTRUE(req_enlace_visto()) || .es_puerta) return()
    info <- current_user_info()
    if (is.null(info) || identical(info$user, "unknown") || !isTRUE(.permisos_fuentes(info, tier_efectivo())$leidos)) return()
    req_enlace_visto(TRUE)
    id <- tryCatch(parseQueryString(isolate(session$clientData$url_search) %||% "")$req, error = function(e) NULL)
    if (is.character(id) && length(id) == 1L && nzchar(id)) isolate(shared$req_abrir_detalle(id))
  })
  # shared$req_version(): moves when this process wrote requisitions or their
  # evidence (the same in-memory counter the tab polls), so other tabs'
  # clips refresh. Cheap: no S3.
  observe({
    invalidateLater(5000)
    v <- .reqm_version(tryCatch(effective_client_id(), error = function(e) NULL))
    if (!identical(v, isolate(req_version()))) req_version(v)
  })

  # ── The ☰ menu (T87-M8) ──────────────────────────────────────────────────────
  # ONE observer paints every menu entry -- the client tabs and the Grupo
  # dropdown -- from usuario_sesion() (the effective tier, its resolved
  # permissions) and whether a staff session is inside a client.
  # menu_visible() decides and menu_js_pintar() writes (R/tier_registry.R);
  # no other code sets an entry's display (tests/test_t87_m8.R's guardian).
  # While the tier is unknown nothing is sent: the hidden rule and the first
  # paint's CSS stay (fail-closed). It replaces the Grupo observer (T87-M7),
  # "Pestañas por nivel" and the admin deployment's tab observer, which wrote
  # the same inline style without agreeing: a "ver como" from Compras to Admin
  # left the tabs that should come back hidden until a jump.
  # It is only CSS: what keeps treasury data away from a tier without those
  # tabs is server side -- the table gate (hd_table_server), the read gate on
  # the treasury reactives and the write gate in .s3_write() (tier_registry.R).
  menu_vis <- reactive({
    u <- usuario_sesion()
    if (!.nivel_conocido(u$tier %||% "")) return(NULL)
    en_cliente <- !IS_ADMIN_DEPLOYMENT || !is.null(tryCatch(jump_client_id(), error = function(e) NULL))
    menu_visible(u, HD_PESTANAS_FINANCIERAS, en_cliente)
  })
  observe({
    vis <- menu_vis()
    if (!is.null(vis)) shinyjs::runjs(menu_js_pintar(vis))
  }, priority = -1)
  # The active tab just hidden (a "ver como", a tier change, a jump in or
  # back home): go to the first entry the session may see -- the client tabs
  # in their order, then Usuarios and Empresas. Every selectable entry counts
  # (T117: only the client tabs did, so "ver como" Compras left Usuarios and
  # its system accounts drawn, and going home left the client's tab drawn).
  # GRUPO is the dropdown, not a panel. Moves the tab, never paints.
  observe({
    vis <- menu_vis()
    if (is.null(vis)) return()
    sel <- setdiff(names(vis), "GRUPO")
    ver <- sel[vis[sel]]
    if (length(ver) && isTRUE(input$nav %in% setdiff(sel, ver)))
      updateNavbarPage(session, "nav", selected = ver[1])
  }, priority = -1)

  # ── Admin deployment: the staff landing tab and the hop grants ──────────────
  if (IS_ADMIN_DEPLOYMENT) {
    # After login: staff sessions get moved off the default CAL landing tab to
    # TIERS (Usuarios, inside the Grupo dropdown) — "GRUPO" itself is a
    # bslib::nav_menu (dropdown container), not a selectable nav_panel, so it
    # cannot be passed to updateNavbarPage(); TIERS is its real child panel.
    # Client sessions do nothing — they're already on CAL. Uses a manual
    # guard flag instead of observeEvent(..., once = TRUE): once + req() has
    # ambiguous timing if req() aborts before info$user is genuinely resolved,
    # which is the mechanism behind the tesoreria routing incident.
    #
    # Stage 5 (design placeholder, not implemented — see
    # docs/saas_rebuild/STAGE_5_HOPDESK_OPS_PLACEHOLDER.md and
    # R/hopdesk_ops_placeholder.R): today staff land on TIERS at home. A
    # future cross-client ops dashboard might become the actual landing
    # destination for a staff session instead — not a decision to make now,
    # just a marker of where that redirect target would be wired in.
    redirected_to_staff_home <- reactiveVal(FALSE)
    observe({
      info <- current_user_info()
      if (isTRUE(redirected_to_staff_home())) return()      # already handled
      if (is.null(info) || info$user == "unknown") return() # not resolved yet
      redirected_to_staff_home(TRUE)                         # mark BEFORE acting
      if (isTRUE(info$is_staff)) updateNavbarPage(session, "nav", selected = "TIERS")
    })

    # Load hop grants once after login — needed immediately for context-jump
    # checks. Same once + req() fix as above: manual guard flag instead of
    # once = TRUE, which previously left hop_grants_db() permanently empty for
    # every session.
    hop_grants_loaded <- reactiveVal(FALSE)
    observe({
      info <- current_user_info()
      if (isTRUE(hop_grants_loaded())) return()
      if (is.null(info) || info$user == "unknown") return()
      hop_grants_loaded(TRUE)
      hg <- tryCatch(load_hop_grants(), error = function(e) NULL)
      if (!is.null(hg)) hop_grants_db(hg)
    }, priority = -2)
  }

  # ── Username badge in navbar ──────────────────────────────────────────────────
  output$navbar_user_badge <- renderUI({
    cid <- tryCatch(jump_client_id(), error = function(e) NULL)  # dep — re-renders on every jump
    info  <- shared$current_user_info()
    user  <- info$user %||% ""
    if (!nzchar(user) || user == "unknown") return(NULL)
    name  <- info$name %||% user
    tier  <- info$tier %||% ""
    in_jump <- !is.null(cid)
    tier_color <- nivel_color(tier)

    ver_como_ui <- if (in_jump && isTRUE(info$is_staff)) {
      niv <- niveles_cliente()
      tags$span(
        title = tr("niveles.ver_como_ayuda"),
        style = "display:flex; align-items:center; gap:4px; margin-left:4px;",
        tags$span(tr("niveles.ver_como"), style = "font-size:.7rem; opacity:.8;"),
        tags$select(
          id = "ver_como_sel", class = "form-select form-select-sm",
          style = "font-size:.72rem; padding:1px 22px 1px 6px; width:auto;",
          onchange = "Shiny.setInputValue('ver_como', this.value, {priority:'event'})",
          lapply(niv, function(t) {
            tags$option(value = t, selected = if (identical(t, isolate(tier_efectivo()))) NA,
                        nivel_nombre(t))
          })
        ),
        # T117: going back home takes ~10 s to redraw the header and this
        # card (the jump reloads every table); until then they still named
        # the client. On the click that goes home -- and only then: never a
        # jump into a client -- both say "Volviendo a casa…" at once. Each
        # sign leaves with its output's new value or an error, and after 30 s
        # whatever happens (it must never stay). It is HERE, in the staff-only
        # part of the card, so a client's page never carries the home id or
        # this logic (M1). Bound once per page (window flag); its CSS goes to
        # <head> so it outlives this card. HTML(): tags$script escapes
        # & < > (T106); HTML() keeps the CSS's '>' as it is.
        tags$script(HTML(sprintf("(function(){
  if (window.hdVolviendoCasa) return;
  window.hdVolviendoCasa = true;
  var CASA = %s, TEXTO = %s, IDS = ['trs-header_badge', 'navbar_user_badge'];
  var css = document.createElement('style');
  css.textContent = '.hd-ctx-volviendo > *{display:none!important}.hd-ctx-volviendo::after{content:attr(data-hd-volviendo);font-size:.75rem;opacity:.85;white-space:nowrap}';
  document.head.appendChild(css);
  function quitar(el) { clearTimeout(el._hdVolviendo); el.classList.remove('hd-ctx-volviendo'); el.removeAttribute('data-hd-volviendo'); }
  $(document).on('click', '#trs-modal_ctx_confirm', function() {
    var s = document.getElementById('trs-modal_ctx_select');
    var destino = s ? (s.selectize ? s.selectize.getValue() : s.value) : '';
    if (destino !== CASA) return;
    if (!document.getElementById('ver_como_sel')) return;
    IDS.forEach(function(id) {
      var el = document.getElementById(id);
      if (!el) return;
      quitar(el);
      el.setAttribute('data-hd-volviendo', TEXTO);
      el.classList.add('hd-ctx-volviendo');
      el._hdVolviendo = setTimeout(function() { quitar(el); }, 30000);
    });
  });
  $(document).on('shiny:value shiny:error', function(e) {
    if (e.target ? IDS.indexOf(e.target.id) !== -1 : false) quitar(e.target);
  });
})();", jsonlite::toJSON(.HD_ADMIN_CID, auto_unbox = TRUE), jsonlite::toJSON(tr("niveles.ctx.volviendo"), auto_unbox = TRUE))))
      )
    } else NULL

    client_pill <- if (in_jump)
      tags$span(
        toupper(cid),
        style = "font-size:.65rem; font-weight:700; letter-spacing:1px; text-transform:uppercase;
                 background:var(--hd-leg-aviso-fuerte-e65100); border:1px solid color-mix(in srgb, var(--hd-barra-texto) 35%, transparent);
                 padding:2px 7px; border-radius:20px; margin-left:4px;"
      )
    else NULL

    tags$span(
      # flex-wrap (T117): inside the ☰ card (~300 px at 1293) the name, two
      # pills and "Ver como" do not fit on one line; they wrap, never clip.
      style = "display:flex; flex-wrap:wrap; align-items:center; gap:6px; margin:4px 4px 4px 0; font-size:.8rem; opacity:.9; color:var(--hd-barra-texto); min-width:0;",
      icon("user-circle"),
      tags$span(name),
      tags$span(nivel_nombre(tier), style = sprintf(
        "font-size:.65rem; font-weight:700; letter-spacing:1px; text-transform:uppercase;
         background:%s; border:1px solid color-mix(in srgb, var(--hd-barra-texto) 35%%, transparent); padding:2px 7px; border-radius:20px;",
        nivel_fondo(tier_color)   # TEMA 6-6: the tier colour mixed with the theme (data rule, R/tema_registro.R)
      )),
      client_pill,
      ver_como_ui,
      .menu_tema_usuario(in_jump),   # TEMA 6-7: its own line
      # Correo del usuario (4): their address, or «Registra tu correo»; opens «Mi correo».
      if (!in_jump) mi_correo_boton(NS("mic"), tryCatch(mi_correo_estado()$correo, error = function(e) NA_character_)),
      # Passkeys: «Huella o Face ID» (R/passkeys_modulo.R); NULL while the feature is off.
      # Also while visiting: it registers the person's own account.
      passkeys_boton(NS("pk"))
    )
  })

  # TEMA 6-7: «Mi tema» under the user's name, in the ☰ panel's foot: a
  # one-line selector with «Como mi empresa (X)» and the themes their client
  # allows. Not a dropdown: the panel lists every .dropdown-menu open (Grupo's
  # rule, R/ui_components.R), so one there was a long list in dark ink on the
  # navy foot (Chrome, 2026-12-03). A plain <select> with no id and no name:
  # Shiny never binds it, so drawing it sends nothing; only a change does.
  # Nothing while visiting a client (staff sees the client's) nor with a
  # single theme to pick.
  .menu_tema_usuario <- function(in_jump) {
    cfg      <- group_config_rv()
    opciones <- temas_para_usuarios(cfg)
    if (isTRUE(in_jump) || length(opciones) < 2L) return(NULL)
    elegido  <- tema_usuario_rv()
    elegido  <- if (!is.null(elegido) && tolower(elegido) %in% opciones) tolower(elegido) else ""
    empresa  <- tema_de_temporada(tema_resolver(cliente = cfg[["tema"]]))
    opcion <- function(valor, texto) tags$option(value = valor, selected = if (identical(valor, elegido)) NA, texto)
    tags$label(class = "hd-mi-tema",
      style = "flex-basis:100%; display:flex; align-items:center; gap:8px; margin:2px 0 0; font-size:.75rem; font-weight:400;",
      tags$span(tr("comun.tema.mi_tema"), style = "white-space:nowrap;"),
      tags$select(class = "form-select form-select-sm", `aria-label` = tr("comun.tema.mi_tema"),
        style = "flex:1; min-width:0; width:auto; font-size:.75rem; padding-top:2px; padding-bottom:2px;",
        onchange = "Shiny.setInputValue('mi_tema', this.value, {priority: 'event'});",
        opcion("", tr("comun.tema.como_empresa", tema = tr(HD_TEMAS[[empresa]]$nombre))),
        lapply(opciones, function(t) opcion(t, tr(HD_TEMAS[[t]]$nombre)))))
  }

  # TEMA 6-7: saves the user's theme in preferencias.rds of their home client
  # (prefs_guardar(): strict re-read, T72 entry). Checked on the server: ""
  # (as the company) or a theme their client allows. A staff member visiting
  # a client never writes; a failed save says so and changes nothing.
  observeEvent(input$mi_tema, {
    if (!is.null(jump_client_id())) return()
    u   <- current_user_info()$user %||% ""
    cid <- home_client_id() %||% ""
    t   <- tolower(trimws(as.character(input$mi_tema %||% "")))[1]
    if (is.na(t) || !nzchar(u) || u == "unknown" || !nzchar(cid)) return()
    if (nzchar(t) && !(tema_valido(t) && t %in% temas_para_usuarios(group_config_rv()))) return()
    valor <- if (nzchar(t)) t else NULL
    guardado <- tryCatch({ prefs_guardar(cid, u, list(tema = valor), home = cid); TRUE },
                         error = function(e) { message("[TEMA] mi_tema not saved: ", conditionMessage(e)); FALSE })
    if (guardado) tema_usuario_rv(valor)
    else showNotification(tr("comun.tema.no_guardado"), type = "error", duration = 8)
  }, ignoreInit = TRUE)

  # MÓVIL F2: which ☰ entries a phone shows, the person's choice like «Mi tema»
  # (only a class; the menu's one painter stays menu_js_pintar(); R/movil_pestanas.R).
  movil_pestanas_servidor(input, session, menu_vis, current_user_info, home_client_id, jump_client_id, tema_cargado)

  # Only a staff session inside a client may switch, and only to a client tier.
  observeEvent(input$ver_como, {
    info <- current_user_info()
    t <- input$ver_como
    if (!isTRUE(info$is_staff) || is.null(jump_client_id())) return()
    if (!t %in% niveles_cliente()) return()
    ver_como_rv(t)
    tryCatch(log_action(
      user = info$user, module = "niveles", action = "ver_como",
      description = sprintf("%s (como %s)", info$user, nivel_nombre(t)),
      target_id = t, metadata = list(nivel = t),
      client_id = jump_client_id(),
      viewer_home_client_id = tryCatch(home_client_id(), error = function(e) NULL)
    ), error = function(e) NULL)
  }, ignoreInit = TRUE)

  # ── Diagnostic: log every sap_data() write ───────────────────────────────────
  # Fires whenever sap_data() is written (snapshot seed, cache hit, live fetch).
  # Two writes in the same session = unnecessary calendar double-render.
  observe({
    d       <- crudo(sap_data)()
    ar_rows <- if (!is.null(d$AR)) nrow(d$AR) else 0L
    ap_rows <- if (!is.null(d$AP)) nrow(d$AP) else 0L
    t_now   <- proc.time()
    since_armed <- sprintf("  [+%.1fs since sap armed]",
                           (t_now - .t_sap_armed)[["elapsed"]])
    prev_hoff <- .GlobalEnv$.t_last_curchoices_done
    since_handoff <- if (!is.null(prev_hoff))
      sprintf("  [+%.1fs since %s handoff]",
              (t_now - prev_hoff$t)[["elapsed"]], prev_hoff$ledger)
    else ""
    message(sprintf("[ERP_DATA] written at t+%.1fs — AR=%d rows  AP=%d rows (session #%d)%s%s",
                    (t_now - .t_session)[["elapsed"]], ar_rows, ap_rows, .sn,
                    since_armed, since_handoff))
    # Stamp so CAL_HTML can report how long it took from this write to render.
    .GlobalEnv$.t_last_sap_data_write <- t_now
  })

  # ── SAP loader ───────────────────────────────────────────────────────────────
  # .sap_running:   mutex prevents double-runs (autoInvalidate fires while SAP
  #                 is already mid-fetch after a manual refresh)
  # .sap_ever_done: prevents autoInvalidate from immediately re-running on
  #                 the same session that just loaded
  .sap_running    <- FALSE
  .sap_ever_done  <- FALSE
  .sap_triggered  <- FALSE

  load_sap_data <- function(force = FALSE) {
    # A staff session at home (not jumped into any client) has no ERP to
    # fetch — hd-admin has no SAP credentials and no companies. Skip the
    # fetch entirely rather than running it just to get an empty result.
    if (isTRUE(current_user_info()$is_staff) && is.null(jump_client_id())) {
      message(sprintf("[SAP] Skipping fetch — staff session at home, nothing to fetch (session #%d)", .sn))
      return(invisible(NULL))
    }
    message(sprintf("[ERP] load_erp_data() starting at t+%.1fs (session #%d)",
                    (proc.time() - .t_session)[["elapsed"]], .sn))
    if (.sap_running)               return(invisible(NULL))
    if (.sap_ever_done && !force)   return(invisible(NULL))

    .sap_running <<- TRUE
    sap_loading(TRUE)
    session$sendCustomMessage("refresh_start", list())
    showNotification(tr("tablas.datos_sap.aviso.conectando"), id = "erp_load",
                     duration = NULL, type = "message")
    on.exit({
      .sap_running   <<- FALSE
      sap_loading(FALSE)
      session$sendCustomMessage("refresh_end", list())
      removeNotification("erp_load")
    })

    load_ledger <- function(ledger_name) {
      result <- tryCatch(
        fetch_all_companies(ledger_name, isolate(company_map_rv()),
                            client_id = isolate(effective_client_id())),
        sap_no_connection = function(e) {
          # Transport failure (VPN/network) — fall through to snapshot silently;
          # the snapshot block below shows the dated "SAP no disponible" notification.
          NULL
        },
        error = function(e) {
          showNotification(tr("tablas.datos_sap.aviso.error_ledger", ledger = ledger_name, error = e$message), type = "warning")
          NULL
        }
      )
      if (!is.null(result)) {
        # T103 C6: the live rows are shown, but if the snapshot could not be
        # saved the user is told so -- it used to be a warning in the log and
        # "snapshot saved". Same notice as every other failed save (T74).
        if (identical(sap_ultimo_resumen(ledger_name)$motivo, "no_guardado"))
          showNotification(tr("tablas.datos_sap.aviso.no_guardado", ledger = ledger_name),
                           type = "error", duration = NULL)
        info <- sap_snapshot_info()
        info[[ledger_name]] <- list(ts = Sys.time(), is_live = TRUE)
        sap_snapshot_info(info)
        return(result)
      }
      # SAP failed — reuse already-seeded snapshot data (no second S3 read)
      cur <- crudo(sap_data)()[[ledger_name]]
      if (!is.null(cur)) {
        message("[SAP] ", ledger_name, " unavailable — keeping seeded snapshot")
        return(cur)
      }
      # Nothing seeded yet — last resort S3 read
      snap <- tryCatch(load_sap_snapshot(ledger_name, client_id = isolate(effective_client_id())),
                       error = function(e) NULL)
      if (!is.null(snap)) {
        lbl <- format(snap$saved_at, "%d %b %Y %H:%M", tz = (input$client_tz %||% "America/Mexico_City"))
        showNotification(
          tr("tablas.datos_sap.aviso.respaldo", ledger = ledger_name, fecha = lbl),
          type = "warning", duration = 8
        )
        info <- sap_snapshot_info()
        info[[ledger_name]] <- list(ts = snap$saved_at, is_live = FALSE)
        sap_snapshot_info(info)
        return(snap$data)
      }
      NULL
    }

    t0_ar <- proc.time()
    message(sprintf("[ERP] Fetching AR from ERP at t+%.1fs (session #%d)",
                    (proc.time() - .t_session)[["elapsed"]], .sn))
    ar <- load_ledger("AR")
    message(sprintf("[ERP] AR done in %.1fs — starting AP (session #%d)",
                    (proc.time() - t0_ar)[["elapsed"]], .sn))
    t0_ap <- proc.time()
    ap <- load_ledger("AP")
    message(sprintf("[ERP] AP done in %.1fs — total fetch %.1fs (session #%d)",
                    (proc.time() - t0_ap)[["elapsed"]],
                    (proc.time() - t0_ar)[["elapsed"]], .sn))
    .sap_ever_done <<- TRUE

    # Only write sap_data() if something actually changed.
    # If SAP failed for both ledgers and we're returning the same snapshot
    # data already seeded in .data_loaded, writing again triggers a full
    # calendar re-render for nothing.
    current    <- crudo(sap_data)()
    ar_changed <- !identical(current$AR, ar)
    ap_changed <- !identical(current$AP, ap)
    message(sprintf("[SAP] identical() check — ar_changed=%s  ap_changed=%s (session #%d)",
                    ar_changed, ap_changed, .sn))
    if (ar_changed || ap_changed) {
      sap_data(list(AR = ar, AP = ap))
      if (!is.null(ar) || !is.null(ap))
        showNotification(tr("tablas.datos_sap.aviso.actualizados"), type = "message", duration = 3)
    }
    # Always cache at process level — even when data didn't change.
    # This is the only way session #2 knows session #1 already ran the fetch.
    # ar/ap here are either live data or the fallback snapshot — either way
    # session #2 should use them rather than re-fetching, but ONLY a session
    # in the same client context — keyed by client id so this can never seed
    # a different client's (or a staff-at-home session's) sap_data().
    .sap_cache_set(effective_client_id(), ar, ap)
    message(sprintf("[SAP] Cross-session cache written at t+%.1fs (session #%d)",
                    (proc.time() - .t_session)[["elapsed"]], .sn))
  }

  # ── T103 F2: an ERP snapshot saved elsewhere ─────────────────────────────────
  # scripts/actualizar_erp.R (a machine inside the client's VPN) or another
  # session's Refrescar saved a new snapshot and bumped erp_foto_db
  # (avisar_foto_erp(), R/sap_api.R). An open session used to keep its seeded
  # data until F5: its own Refrescar cannot reach SAP from the hosted app and
  # falls back to what it already holds. Here it re-reads both snapshots:
  #   - T69b/M6 first: a tier that may not see sap_data reads nothing;
  #   - not for staff at home (no client) nor while this session is fetching
  #     (load_sap_data brings its own);
  #   - strict reads: one that fails changes nothing (never an empty copy);
  #     a ledger whose file does not exist keeps what the session has;
  #   - sap_data is written only if it changed -- the echo of this session's
  #     own save, or a repeated signal, recomputes nothing (T102's tables
  #     downstream decide the rest).
  observeEvent(shared$erp_foto_db(), {
    if (!isTRUE(tryCatch(nivel_reactivo_permitido(tier_efectivo(), "sap_data"), error = function(e) FALSE))) return()
    if (isTRUE(current_user_info()$is_staff) && is.null(jump_client_id())) return()
    if (.sap_running) return()
    cid <- tryCatch(effective_client_id(), error = function(e) NULL)
    if (is.null(cid) || !nzchar(cid)) return()
    r <- foto_erp_releer(cid, crudo(sap_data)())   # R/sap_api.R: strict reads, identical()
    if (!isTRUE(r$leida)) {
      message(sprintf("[SAP] snapshot signal: not read, session keeps its data (%s)", r$error))
      return()
    }
    if (!isTRUE(r$cambio)) return()
    sap_data(r$datos)
    info <- crudo(sap_snapshot_info)()
    for (l in names(r$info)) info[[l]] <- r$info[[l]]
    sap_snapshot_info(info)
    .sap_cache_set(cid, r$datos$AR, r$datos$AP)
    # No time in the notice (CM27: a time shown carries the user's zone): the
    # companies' "Última actualización" tooltip shows it, from sap_snapshot_info.
    showNotification(tr("tablas.datos_sap.aviso.foto_nueva"), type = "message", duration = 5)
    message(sprintf("[SAP] snapshot signal: session #%d re-read the ERP snapshot", .sn))
  }, ignoreInit = TRUE)

  # ── PERF11: the session's read-ahead (R/s3_lote.R) ───────────────────────────
  # As soon as the tenant is known -- before the modules' first flush, the
  # sync loaders and Phase 1, which all read in series today (dev T15 of
  # bbd3c908: 50-64 GET/HEAD between Phase 1 and the 100 %) -- one batch reads
  # every key of the opening into an environment of THIS session. Dropped at
  # the 100 % (.carga_lista), at S3_PREVIA_SEG at the latest, or when the
  # session ends; never read inside a write operation; "no_se" never kept.
  # Priority 100: it runs before every observer the same login invalidates.
  .previa_abierta <- FALSE
  observe({
    if (.previa_abierta) return()
    cid_pv <- tolower(tryCatch(home_client_id(), error = function(e) NULL) %||% "")
    if (!nzchar(cid_pv)) return()
    .previa_abierta <<- TRUE
    # PERF16 (b): the base first, then the data -- a bump between the two is
    # reloaded; one before the base is in what the batch reads.
    isolate(tryCatch(.sync_fijar_base(cid_pv),
                     error = function(e) message("[sync_bus] base failed: ", conditionMessage(e))))
    if (!is.function(get0("s3_previa_abrir", mode = "function"))) return()
    isolate(tryCatch(
      s3_previa_abrir(s3_previa_llaves(cid_pv, tryCatch(current_user_info()$user, error = function(e) NULL)),
                      session = session, listo = .carga_lista),
      error = function(e) message("[LOAD] read-ahead failed: ", conditionMessage(e))))
  }, priority = 100)

  # ── Phase 1: SAP snapshot seed (fast path) ───────────────────────────────────
  # Fires once on the first Shiny tick after the browser connects.
  # Loads ONLY the two SAP snapshots (AR + AP) and seeds sap_data() immediately.
  # Setting .s3_load_complete(TRUE) + .phase1_done(TRUE) allows:
  #   - CUR_CHOICES (priority=1) and calendar renderUIs (priority=0) to proceed
  #   - SAP dispatch observer (priority=-1) to fire
  #   - Phase 2 (priority=-2) to load aux data AFTER the UI is already rendering
  .data_loaded <- FALSE
  observe({
    if (.data_loaded) return()
    # The auth gate (PERF14: .es_puerta, not "session #1") never needs app data and
    # its event loop must stay free so the login form renders immediately.
    # Skipping here also prevents the SAP dispatch from running in the gate
    # (which would block login button clicks until the SAP fetch completes).
    if (.es_puerta) {   # PERF14: the gate returns before here; kept as a second lock
      .data_loaded <<- TRUE
      message(sprintf("[LOAD] Auth gate session #%d — skipping data load", .sn))
      return()
    }

    # Tenant gate (2026-09-25). Read home_client_id() REACTIVELY -- outside the
    # isolate() below -- so this observer re-fires when login resolves it, and
    # refuse to load anything until it has. This used to read it inside
    # isolate() and fall back to Sys.getenv("CLIENT_ID"), which on the shared
    # deployment is "hd-admin": whenever Phase 1 happened to run before the
    # auth observer had fired, it loaded hd-admin's own stale snapshots and
    # rendered them as this client's live data -- showing invoices the client
    # had already deleted and making a finished cleanup look undone. The flag
    # is only consumed once we actually commit to loading, so an early pass
    # cannot burn it.
    cid_p1 <- tolower(tryCatch(home_client_id(), error = function(e) NULL) %||% "")
    if (!nzchar(cid_p1)) return()

    .data_loaded <<- TRUE
    isolate({
      t0 <- proc.time()
      message(sprintf("[LOAD] Phase 1 start at t+%.1fs (session #%d)",
                      (proc.time() - .t_session)[["elapsed"]], .sn))

      # Load SAP snapshots + policy_moves together so the first calendar render
      # already uses policy-adjusted dates for all previously-seen invoices.
      t0_snap <- proc.time()
      # PERF2: the three in one batch (R/s3_lote.R), only for the reads right
      # below: snapshots are written by other processes and policy_moves is
      # sync-registered, so they leave the cache again straight after.
      .p1_lote <- if (is.function(get0("s3_lote_precargar", mode = "function")))
        tryCatch(s3_lote_precargar(vapply(c(S3_KEYS_CRITICAL$sap_snap_ar, S3_KEYS_CRITICAL$sap_snap_ap, S3_KEYS$policy_moves),
                                          .s3_key, character(1), client_id = cid_p1, USE.NAMES = FALSE),
                                   etiqueta = "Phase 1 batch"),
                 error = function(e) character()) else character()
      if (length(.p1_lote)) later::later(function() s3_lote_soltar(.p1_lote), 0)
      ar_snap <- tryCatch(load_sap_snapshot("AR", client_id = cid_p1), error = function(e) NULL)
      ap_snap <- tryCatch(load_sap_snapshot("AP", client_id = cid_p1), error = function(e) NULL)
      pm_snap <- tryCatch(load_policy_moves(client_id = cid_p1),       error = function(e) NULL)
      s3_lote_soltar(.p1_lote)
      message(sprintf("[LOAD] SAP snapshots + policy_moves fetched in %.1fs",
                      (proc.time() - t0_snap)[["elapsed"]]))

      if (!is.null(pm_snap)) policy_moves_db(pm_snap)

      if (!is.null(ar_snap) || !is.null(ap_snap)) {
        sap_data(list(
          AR = if (!is.null(ar_snap)) ar_snap$data else NULL,
          AP = if (!is.null(ap_snap)) ap_snap$data else NULL
        ))
        sap_snapshot_info(list(
          AR = if (!is.null(ar_snap)) list(ts = ar_snap$saved_at, is_live = FALSE) else NULL,
          AP = if (!is.null(ap_snap)) list(ts = ap_snap$saved_at, is_live = FALSE) else NULL
        ))
      }

      message(sprintf(
        "[LOAD] Phase 1 done in %.1fs — handing off to CUR_CHOICES (p1) + SAP dispatch (p-1), Phase 2 queued (p-2)",
        (proc.time() - t0)[["elapsed"]]
      ))
      .s3_load_complete(TRUE)
      .phase1_done(TRUE)
      session$sendCustomMessage("loadingProgress", list(pct = 45))
    })
  })

  # ── Phase 1b: the client's group_config, right after Phase 1 ─────────────────
  # Name, logo, base currency and theme. Phase 2 (priority -2) runs after the
  # SAP dispatch (-1), which can take a minute or more: read there, a client
  # with its own theme saw Clásico all that time (measured ~70 s in dev). One
  # small read, at -0.5: after Phase 1 and the first renders (so the first
  # screen is not later), before the SAP dispatch. Once per session; the
  # context-switch observer reloads it on a jump, as before. Same tenant rule
  # as Phase 1/2: the home client resolved at sign-in, never CLIENT_ID.
  .grupo_cargado <- FALSE
  observe({
    if (.grupo_cargado) return()
    req(.phase1_done())
    cid_g <- tolower(tryCatch(home_client_id(), error = function(e) NULL) %||% "")
    req(nzchar(cid_g))
    .grupo_cargado <<- TRUE
    isolate({
      t1 <- proc.time()
      # T175 (P7): a read that fails is marked like Phase 2's tables (its
      # notice and its retry come with Phase 2's, which runs after this). The
      # retry puts the config and bumps the theme again, as here.
      apertura_cargar(session, "group_config",
                      function() tryCatch(load_group_config(client_id = cid_g), error = function(e) NULL),
                      function(cfg) {
                        if (!is.null(cfg)) group_config_rv(cfg)
                        tema_cargado(tema_cargado() + 1L)   # TEMA 5: this client's theme is known now
                      })
      message(sprintf("[LOAD] Phase 1b group_config %.1fs [cid=%s]", (proc.time() - t1)[["elapsed"]], cid_g))
    })
  }, priority = -0.5)

  # ── Phase 2: aux data loader (low-priority) ───────────────────────────────────
  # Triggered by .phase1_done(). Runs at priority=-2 so CUR_CHOICES (p1),
  # calendar renderUIs (p0), and SAP dispatch (p-1) all execute first.
  # Batch-fetches all deferred, non-sync-registered S3 keys into
  # .s3_preload_cache, then loads the 14 aux reactive vals -- those load_*()
  # calls are guaranteed cache hits for non-registered keys, and guaranteed
  # live S3 reads for sync-registered keys (see the two comments below).
  observe({
    req(.phase1_done())
    # Phase 1 now only completes once the tenant is resolved, so this is
    # belt-and-braces -- but it is resolved here, outside isolate(), for the
    # same reason, and never defaults to the deployment's own CLIENT_ID.
    cid_lo <- tolower(tryCatch(home_client_id(), error = function(e) NULL) %||% "")
    req(nzchar(cid_lo))
    isolate({
      t0     <- proc.time()
      # Resolve the home client prefix set at login (before Phase 1 — no jump
      # can have happened yet). Inside isolate() this reads the current value
      # without creating a reactive dependency — Phase 2 fires once, at
      # startup; the Stage 4.4 observer below is what reloads on a jump.
      message(sprintf("[LOAD] Phase 2 start at t+%.1fs (session #%d) [cid=%s]",
                      (proc.time() - .t_session)[["elapsed"]], .sn, cid_lo))

      # Any S3 key backed by a live sync_bus registration can be mutated by
      # another session (in this process or a sibling worker) at any moment,
      # so a leftover process-cache hit for one of these can never be trusted
      # at a brand-new session's very first load -- only the 8s poll
      # (R/sync_bus.R) is allowed to treat a cache hit as valid, and only
      # after its own version check. Computed here (outside the local({})
      # block below) so it's also visible to the explicit cache-clear loop
      # further down, after that block closes.
      #
      # Generalized 2026-08-20 from the narrower, hand-picked "notes"/
      # "sync_versions" exclusion below to cover every registered key, not
      # just those two. Root-caused incident: a treasurer's invoice-date
      # moves (`invoice_moves.rds`, registered as "moves_db") sat correctly
      # written in S3 but silently invisible to every session connecting to
      # a long-lived worker process for over a day -- that worker's own
      # preload cache had been populated before the move and nothing at
      # session-start ever re-checked it, hard refresh included (the 8s poll
      # only refreshes an ALREADY-running session; it never protects a new
      # session's first load). Without this, the next registered table hits
      # the identical incident before anyone notices.
      .synced_s3_keys <- unique(vapply(.SYNC_REGISTRY, function(e) e$s3_key %||% NA_character_,
                                        character(1)))

      # Batch-fetch all deferred S3 keys not already in the preload cache.
      # PERF2: one curl::multi batch (R/s3_lote.R) for those AND the session's
      # sync-registered tables, read now, for this session's load_*() calls
      # below; it returns the registered ones it stored, which are taken back
      # out of the cache once Phase 2 has read them (s3_lote_soltar(), further
      # down): later readers go to S3 as before (the 2026-08-20 incident).
      .perf2_transitorias <- local({
        t0_fetch <- proc.time()
        message("[LOAD] Fetching deferred S3 objects...")
        # keys_needed: logical names whose file-suffix keys are not yet in cache.
        # Cache keyed by file suffix (e.g. "interco_v2.rds") to match .s3_read().
        # "notes" and "sync_versions" were originally the only two hand-picked
        # exclusions here, to ensure every load_notes() call (Phase 2, sync bus,
        # panel toggle) always hits S3 directly rather than serving one
        # session's Phase-2 cache hit as stale data to another session that
        # started before a note was saved. See the comment above this block
        # for why this is now generalized to every sync-registered key.
        SKIP_PRELOAD <- union(c("sync_versions", "notes"),
                               names(S3_KEYS)[unname(S3_KEYS) %in% .synced_s3_keys])
        # Check for already-cached full-prefix keys (e.g. "networks/movimientos.rds")
        # set by a previous session for the same client.
        keys_needed <- names(S3_KEYS)[
          !vapply(paste0(cid_lo, "/", unname(S3_KEYS)), exists,
                  logical(1), envir = .s3_preload_cache, inherits = FALSE) &
          !names(S3_KEYS) %in% SKIP_PRELOAD
        ]
        if (is.function(get0("s3_lote_precargar", mode = "function"))) {
          # "notes" and "sync_versions" stay out (always a direct read, above).
          llave <- function(k) vapply(k, .s3_key, character(1), client_id = cid_lo, USE.NAMES = FALSE)
          sinc_full <- llave(setdiff(intersect(unname(S3_KEYS), .synced_s3_keys),
                                     unname(unlist(S3_KEYS[c("sync_versions", "notes")]))))
          # A registered key is never taken from an earlier session's leftover:
          # cleared first, then read in this batch.
          s3_lote_soltar(sinc_full, cache = .s3_preload_cache)
          puestas <- s3_lote_precargar(c(llave(unlist(S3_KEYS[keys_needed], use.names = FALSE)), sinc_full),
                                       etiqueta = "Phase 2 batch", cache = .s3_preload_cache)
          intersect(puestas, sinc_full)
        } else if (length(keys_needed)) {
          bucket <- .s3_bucket()
          raw <- lapply(S3_KEYS[keys_needed], function(key_suffix) {
            tryCatch({
              out <- NULL
              suppressMessages(
                capture.output(
                  out <- aws.s3::s3readRDS(
                    object = paste0(cid_lo, "/", key_suffix),
                    bucket = bucket
                  ),
                  type = "output"
                )
              )
              list(ok = TRUE, valor = out)
            }, error = function(e) list(ok = FALSE))
          })
          for (i in seq_along(keys_needed)) {
            # A2 (PERF2): only a read that worked is cached. A failed one (a
            # timeout, a 403, a 404) leaves the key out, so its load_*() reads
            # S3 the usual way, with retries; it used to cache NULL here, an
            # empty table for every later session of the process.
            if (!isTRUE(raw[[i]]$ok)) next
            # Store under full prefix key so .s3_read_with() gets a cache hit
            # without cross-client collisions in the shared global cache.
            full_key <- paste0(cid_lo, "/", S3_KEYS[[keys_needed[i]]])
            assign(full_key, raw[[i]]$valor, envir = .s3_preload_cache)
          }
          message(sprintf("[LOAD] %d deferred objects fetched in %.1fs",
                          length(keys_needed),
                          (proc.time() - t0_fetch)[["elapsed"]]))
          character()
        } else {
          message("[LOAD] All S3 keys already cached")
          character()
        }
      })

      # Excluding a registered key from the batch-prefetch above (SKIP_PRELOAD)
      # only stops THIS step from writing a fresh entry for it -- it does NOT
      # clear a stale entry already sitting in .s3_preload_cache from earlier
      # in this same worker process's life (an older session's own prefetch,
      # or a stale entry pre-dating this fix). Explicitly clear every
      # sync-registered key's cache entry here so the individual load_*()
      # calls below are a guaranteed live S3 read, exactly mirroring what
      # R/sync_bus.R's poll loop already does before every version-triggered
      # reload (see its own "found 2026-07-24" comment for the same pattern).
      # (PERF2: except what THIS session's batch just read -- live S3 reads too.)
      for (.rk in intersect(unname(S3_KEYS), .synced_s3_keys)) {
        .rk_full <- paste0(cid_lo, "/", .rk)
        if (.rk_full %in% .perf2_transitorias) next
        suppressWarnings(rm(list = intersect(.rk_full, ls(.s3_preload_cache)), envir = .s3_preload_cache))
      }
      # PERF2: whatever happens below, the session's registered tables leave the
      # cache as soon as this observer is done (later() runs after it, even
      # if it errors); the explicit s3_lote_soltar() before "Phase 2 done" is
      # the normal path.
      if (length(.perf2_transitorias))
        later::later(function() s3_lote_soltar(.perf2_transitorias), 0)

      # Load aux objects with per-item timing (non-registered keys are
      # guaranteed cache hits from the batch-prefetch above; sync-registered
      # keys are guaranteed live S3 reads from the explicit clear above)
      # T171 (P1): each load goes through apertura_cargar() (R/apertura_lecturas.R):
      # the value goes into the session as always, and a table whose S3 read
      # failed under it (not a 404 S3 confirmed) is marked in this session --
      # one notice when Phase 2 ends, one retry, and no save of its whole copy.
      # .f2(tabla, cargar, poner): cargar() is the load as it always was.
      .f2 <- function(tabla, cargar, poner) apertura_cargar(session, tabla, cargar, poner)
      t1 <- proc.time(); .f2("moves", function() tryCatch(load_moves(client_id = cid_lo), error = function(e) NULL), moves_db)
      message(sprintf("[LOAD]   moves            %.1fs", (proc.time() - t1)[["elapsed"]]))
      # policy_moves_db is loaded in Phase 1 so the first calendar render already
      # has policy-adjusted dates. Only load here as a fallback when Phase 1 failed.
      t1 <- proc.time()
      if (is.null(policy_moves_db()))
        .f2("policy_moves", function() tryCatch(load_policy_moves(client_id = cid_lo), error = function(e) NULL), policy_moves_db)
      message(sprintf("[LOAD]   policy_moves     %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time(); .f2("policy_catalog", function() tryCatch(load_policy_catalog(client_id = cid_lo), error = function(e) NULL), policy_catalog_db)
      message(sprintf("[LOAD]   policy_catalog   %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time(); .f2("partner_policies", function() tryCatch(load_partner_policies(client_id = cid_lo), error = function(e) NULL), partner_policies_db)
      message(sprintf("[LOAD]   partner_policies %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time(); .f2("holiday_overrides", function() tryCatch(load_holiday_overrides(client_id = cid_lo), error = function(e) NULL), holiday_overrides_db)
      message(sprintf("[LOAD]   holiday_overrides %.1fs", (proc.time() - t1)[["elapsed"]]))
      mercado_inhabiles_refrescar()   # T116 F2: the staff's official calendar (global; once an hour per process)
      t1 <- proc.time(); .f2("notes", function() tryCatch(load_notes(client_id = cid_lo), error = function(e) NULL), notes_df)
      message(sprintf("[LOAD]   notes            %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time(); .f2("tags", function() tryCatch(load_tags(client_id = cid_lo), error = function(e) NULL), tags_db)
      message(sprintf("[LOAD]   tags             %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time(); .f2("manual", function() tryCatch(load_manual(client_id = cid_lo), error = function(e) NULL), manual_inv)
      message(sprintf("[LOAD]   manual           %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time(); .f2("sap_overrides", function() tryCatch(load_sap_overrides(client_id = cid_lo), error = function(e) NULL), sap_ov_db)
      message(sprintf("[LOAD]   sap_overrides    %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time()
      .f2("interco_v2", function() tryCatch(load_interco_v2(client_id = cid_lo), error = function(e) NULL),
          function(v) interco_v2(v %||% list(ar_prefix = "C", ap_prefix = "P", companies = list())))
      message(sprintf("[LOAD]   interco_v2       %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time()
      local({
        # Strict (CM34a): "does not exist" is not "could not be read". A
        # failed read of the config used to count as .missing and run the
        # first-run migration below, writing the legacy pagar_hoy.rds (or an
        # empty table) over the shared Agenda. Now a failed read writes
        # nothing, the session's Agenda is left as it is, and the user is told.
        .agenda_no_leida <- function(que, e = NULL) {
          message(sprintf("[LOAD] agenda: %s could not be read for %s -- nothing written%s",
                          que, cid_lo, if (is.null(e)) "" else paste0(": ", conditionMessage(e))))
          showNotification(tr("tablas.agenda.aviso.no_leida"), type = "error", duration = 10)
        }
        cfg <- tryCatch(leer_agenda_sync_config_estricta(cid_lo), error = function(e) e)
        if (inherits(cfg, "error")) { .agenda_no_leida("agenda_sync_config", cfg); return(invisible()) }

        # Helper: merge any items the user added before Phase 2 finished loading
        # (e.g., from Agregar immediately after login). Takes the S3 data as
        # canonical and appends any in-memory-only rows not yet in S3 (by id).
        .merge_early_adds <- function(s3_ph) {
          early <- tryCatch(pagar_hoy_db(), error = function(e) NULL)
          if (is.null(early) || !nrow(early)) return(s3_ph)
          extra <- dplyr::anti_join(early, s3_ph, by = "id")
          if (nrow(extra)) {
            message(sprintf("[LOAD] pagar_hoy: merging %d item(s) added before Phase 2", nrow(extra)))
            dplyr::bind_rows(s3_ph, extra)
          } else s3_ph
        }

        if (isTRUE(cfg$.missing)) {
          # First deploy: migrate existing shared pagar_hoy.rds → sync file,
          # enable sync. Only when S3 says the sync file does not exist either
          # (FALSE; NA -- S3 could not answer -- migrates nothing): an existing
          # shared Agenda is never written over (CM34a).
          existe_sync <- .s3_existe(S3_KEYS$pagar_hoy_sync, cid_lo)
          if (!identical(existe_sync, FALSE)) {
            if (is.na(existe_sync)) { .agenda_no_leida("pagar_hoy_sync (exists?)"); return(invisible()) }
            # The sync file is there: load it (strictly) and only turn sync on.
            d <- tryCatch(.pagar_hoy_vivo(TRUE, NULL, cid_lo), error = function(e) e)
            if (inherits(d, "error")) { .agenda_no_leida("pagar_hoy_sync", d); return(invisible()) }
            tryCatch(save_agenda_sync_config(TRUE, "system", client_id = cid_lo), error = function(e) NULL)
            ph <- .merge_early_adds(d)
            if (!identical(ph, d))   # early adds: persisted rebased on S3, as below
              ph <- tryCatch(save_pagar_hoy(ph, current_user(), client_id = cid_lo, base = d),
                             error = function(e) ph)
            pagar_hoy_db(ph)
            return(invisible())
          }
          message("[LOAD] agenda_sync: first run — migrating pagar_hoy.rds to sync")
          # The legacy file, strictly: a failed read migrates nothing.
          ph <- tryCatch(.pagar_hoy_vivo(FALSE, NULL, cid_lo), error = function(e) e)
          if (inherits(ph, "error")) { .agenda_no_leida("pagar_hoy (legacy)", ph); return(invisible()) }
          ph <- .merge_early_adds(ph)
          migrado <- tryCatch({ save_pagar_hoy_sync(ph, client_id = cid_lo); TRUE }, error = function(e) {
            message("[LOAD] agenda_sync migrate write failed: ", e$message); FALSE })
          # Sync is turned on only once its file was written (CM34a).
          if (migrado)
            tryCatch(save_agenda_sync_config(TRUE, "system", client_id = cid_lo), error = function(e) NULL)
          pagar_hoy_db(ph)
        } else if (isTRUE(cfg$is_enabled)) {
          # Read from S3 on every login; nothing is kept in process memory.
          # Strictly (CM34a): a failed read is not an empty Agenda, and the
          # early-added rows are never persisted on top of it.
          d <- tryCatch(.pagar_hoy_vivo(TRUE, NULL, cid_lo), error = function(e) e)
          if (inherits(d, "error")) { .agenda_no_leida("pagar_hoy_sync", d); return(invisible()) }
          ph <- .merge_early_adds(d)
          if (!identical(ph, d)) {
            # Early-add items were merged in — persist immediately, rebased on
            # S3 so a login never writes back an old copy of the agenda.
            ph <- tryCatch(save_pagar_hoy(ph, current_user(), client_id = cid_lo, base = d),
                           error = function(e) ph)
          }
          pagar_hoy_db(ph)
        } else {
          ph <- tryCatch(
            load_pagar_hoy_user(current_user(), client_id = cid_lo),
            error = function(e) tryCatch(load_pagar_hoy(client_id = cid_lo), error = function(e2) NULL))
          ph <- .merge_early_adds(ph %||% .schema_pagar_hoy())
          pagar_hoy_db(ph)
        }
      })
      message(sprintf("[LOAD]   pagar_hoy        %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time(); .f2("abonos", function() tryCatch(load_abonos(client_id = cid_lo), error = function(e) NULL), abonos_db)
      message(sprintf("[LOAD]   abonos           %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time(); .f2("papelera", function() tryCatch(load_papelera(client_id = cid_lo), error = function(e) NULL), papelera_rv)
      message(sprintf("[LOAD]   papelera         %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time(); .f2("proveedores", function() tryCatch(load_proveedores(client_id = cid_lo), error = function(e) NULL), proveedores_db)
      message(sprintf("[LOAD]   proveedores      %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time()
      .f2("proveedores_inactivos", function() tryCatch(load_proveedores_inactivos(client_id = cid_lo), error = function(e) NULL), proveedores_inactivos_db)
      message(sprintf("[LOAD]   prov_inactivos   %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time(); .f2("ctas_cuentas", function() tryCatch(load_ctas_cuentas(client_id = cid_lo), error = function(e) NULL), ctas_cuentas)
      message(sprintf("[LOAD]   ctas_cuentas     %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time()
      .f2("bancos_cuentas", function() tryCatch(load_bancos_cuentas(client_id = cid_lo), error = function(e) NULL), bancos_cuentas_db)
      message(sprintf("[LOAD]   bancos_cuentas   %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time()
      .f2("bancos_movimientos", function() tryCatch(
        load_bancos_movimientos(include_deleted = TRUE, client_id = cid_lo), error = function(e) NULL), bancos_movimientos_db)
      message(sprintf("[LOAD]   bancos_movs      %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time()
      .f2("bancos_confirmados", function() tryCatch(load_bancos_confirmados(client_id = cid_lo), error = function(e) NULL), bancos_confirmados_db)
      message(sprintf("[LOAD]   bancos_confirm   %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time(); .f2("conciliacion", function() tryCatch(load_conciliacion(client_id = cid_lo), error = function(e) NULL), conciliacion_rv)
      message(sprintf("[LOAD]   conciliacion     %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time(); .f2("parte_alias_map", function() tryCatch(load_parte_alias_map(client_id = cid_lo), error = function(e) NULL), parte_alias_map_db)
      message(sprintf("[LOAD]   parte_alias_map  %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time()
      .f2("pasivos_provisions", function() tryCatch(load_pasivos_provisions(client_id = cid_lo), error = function(e) NULL),
          function(v) if (!is.null(v)) pasivos_provisions_db(v))
      message(sprintf("[LOAD]   pasivos_provs    %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time()
      .f2("pasivos_liabilities", function() tryCatch(load_pasivos_liabilities(client_id = cid_lo), error = function(e) NULL),
          function(v) if (!is.null(v)) pasivos_liabilities_db(v))
      message(sprintf("[LOAD]   pasivos_liabs    %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time()
      .f2("fc_observations", function() tryCatch(load_forecasting_series_observations(client_id = cid_lo), error = function(e) NULL),
          function(v) if (!is.null(v)) forecasting_series_observations_db(v))
      message(sprintf("[LOAD]   fc_observations  %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time()
      .f2("fc_metrics", function() tryCatch(load_forecasting_metrics(client_id = cid_lo), error = function(e) NULL),
          function(v) if (!is.null(v)) forecasting_metrics_db(v))
      message(sprintf("[LOAD]   fc_metrics       %.1fs", (proc.time() - t1)[["elapsed"]]))
      t1 <- proc.time()
      .f2("fc_subscriptions", function() tryCatch(load_forecasting_subscriptions(client_id = cid_lo), error = function(e) NULL),
          function(v) if (!is.null(v)) forecasting_subscriptions_db(v))
      message(sprintf("[LOAD]   fc_subscriptions %.1fs", (proc.time() - t1)[["elapsed"]]))
      # Seed catalogs on first run (idempotent — no-op if already populated).
      tryCatch(forecasting_seed_if_empty(client_id = cid_lo), error = function(e)
        warning("[LOAD] forecasting_seed_if_empty: ", conditionMessage(e)))

      t1 <- proc.time()
      .f2("grupos", function() tryCatch(load_grupos(client_id = cid_lo), error = function(e) NULL),
          function(v) if (!is.null(v)) grupos_db(v))
      message(sprintf("[LOAD]   grupos           %.1fs", (proc.time() - t1)[["elapsed"]]))

      # empresas_db is not handled by the context-switch observer for the initial
      # login event (ignoreInit = TRUE suppresses the first jump_client_id fire,
      # and login itself never sets jump_client_id). Load it here in Phase 2 so
      # it is always available after startup.
      t1 <- proc.time()
      .f2("empresas", function() tryCatch(load_empresas(client_id = cid_lo), error = function(e) NULL),
          function(v) if (!is.null(v)) empresas_db(v))
      message(sprintf("[LOAD]   empresas         %.1fs", (proc.time() - t1)[["elapsed"]]))

      # group_config (name, logo, base currency, theme) is no longer read here:
      # the observer right after Phase 1 does it, so the client's theme does
      # not wait behind the SAP dispatch (TEMA 5).

      s3_lote_soltar(.perf2_transitorias)   # PERF2: see the batch above

      # Populate global cache so save_*() callbacks update it. Every call
      # passes cid_lo explicitly -- these keys are now client_id-scoped (see
      # R/global.R's .cache_get/.cache_set fix, 2026-08-27); a bare key here
      # would silently fall back to the CLIENT_ID env var (always "hd-admin"
      # in this shared deployment) instead of THIS session's real client,
      # reproducing the exact cross-tenant cache bug that fix closes.
      # T171: only a table this session READ goes into the process cache. A
      # failed read's empty table there was every later session's table:
      # load_moves() answers from this cache before S3, so one timeout here
      # emptied the invoice moves of each new session of the client in this
      # process, with no failure to see.
      .leida <- function(tabla) apertura_leida(session, tabla)
      if (.leida("moves"))         .cache_set("moves",        crudo(moves_db)(),        cid_lo)
      if (.leida("notes"))         .cache_set("notes",        crudo(notes_df)(),        cid_lo)
      if (.leida("tags"))          .cache_set("tags",         crudo(tags_db)(),         cid_lo)
      if (.leida("manual"))        .cache_set("manual",       crudo(manual_inv)(),      cid_lo)
      if (.leida("sap_overrides")) .cache_set("sap_overrides", crudo(sap_ov_db)(),       cid_lo)
      if (.leida("interco_v2"))    .cache_set("interco_v2",   crudo(interco_v2)(),      cid_lo)
      .cache_set("pagar_hoy",    crudo(pagar_hoy_db)(),    cid_lo)
      if (.leida("abonos"))        .cache_set("abonos",       crudo(abonos_db)(),       cid_lo)
      if (.leida("papelera"))      .cache_set("papelera",     crudo(papelera_rv)(),     cid_lo)
      if (.leida("proveedores"))   .cache_set("proveedores",  proveedores_db(),  cid_lo)
      if (.leida("ctas_cuentas"))  .cache_set("ctas_cuentas", crudo(ctas_cuentas)(),    cid_lo)
      if (.leida("conciliacion"))  .cache_set("conciliacion", crudo(conciliacion_rv)(), cid_lo)

      # T171 (P2, P3): the tables not read -- one notice, one log line, one
      # retry in 10 s (R/apertura_lecturas.R). Nothing marked: nothing at all.
      apertura_fin_fase2(session)

      message(sprintf("[LOAD] Phase 2 done in %.1fs at t+%.1fs (session #%d)",
                      (proc.time() - t0)[["elapsed"]],
                      (proc.time() - .t_session)[["elapsed"]], .sn))
      session$sendCustomMessage("loadingProgress", list(pct = 100))
      .carga_lista(TRUE)
      # .cal_fade_pending(TRUE)  # OVERLAY FADE — abandoned; see observer below
    })
  }, priority = -2)

  # Reads a SAP snapshot from an arbitrary client prefix, bypassing .s3_key()
  # (which always reads from the native CLIENT_ID folder).
  .load_sap_snapshot_for_client <- function(ledger, client_id) {
    key      <- if (toupper(ledger) == "AR") S3_KEYS_CRITICAL$sap_snap_ar else S3_KEYS_CRITICAL$sap_snap_ap
    full_key <- paste0(tolower(client_id), "/", key)
    # CM38: a snapshot that is not there is NULL (the client has no SAP data);
    # one that is there but cannot be read stop()s, so the jump says so
    # instead of showing "no data". T175 (P8): aws.s3::object_exists() answers
    # FALSE to a 403 or a 5xx too, not only to a 404 (aws.s3 0.3.22, s3HTTP's
    # HEAD), so it read as "no data". s3_objeto_existe() tells them apart:
    # FALSE only when S3 said 404; NA (403, another status, the network) stops.
    existe <- s3_objeto_existe(full_key, .s3_bucket())
    if (is.na(existe)) stop("[S3] could not tell whether ", full_key, " exists (403, another status or the network)", call. = FALSE)
    if (!isTRUE(existe)) return(NULL)
    aws.s3::s3readRDS(object = full_key, bucket = .s3_bucket())
  }

  # ── Stage 4.4 / Stage 2 Part A: context-switch reload ─────────────────────────
  # Fires when jump_client_id() changes — both jumping into a client AND
  # jumping back to home (ignoreNULL = FALSE) — and reloads every financial
  # reactiveVal, including the SAP snapshot, from effective_client_id()'s S3
  # prefix. This observer runs AFTER Phase 2 (priority -3). Never fires for a
  # client session (jump_client_id() is never settable by a non-staff session
  # — enforced in tiers_module.R's context switcher).
  .salto_anterior <- NULL   # T87: the client a jump leaves
  observeEvent(jump_client_id(), {
    jcid          <- jump_client_id()
    effective_cid <- effective_client_id()

    message(sprintf("[CTX] Switching to client context '%s'", effective_cid))

    # PERF16 (b): the base of the client entered (home too), BEFORE its loads
    # below; it also drops the session's read-ahead, read before it.
    tryCatch(.sync_fijar_base(effective_cid),
             error = function(e) message("[sync_bus] base failed: ", conditionMessage(e)))

    # T171/T175: the jump is counted (a retry programmed before it, which
    # reads the client left, does nothing) and the marks of the context left
    # go: every table below is loaded again and marked again if it fails.
    apertura_salto(session)
    # T188: .permisos_obs (priority 50) already read the permission sources
    # for the client entered; apertura_salto() just dropped their marks. One
    # that did not read is read once more here, so it is marked for this
    # jump's notice and retry (the session keeps permisos_minimos() meanwhile).
    if (!isTRUE(.permisos_fuentes(current_user_info(), tier_efectivo())$leidos)) .permisos_leer()

    # This observer only runs on a jump, so a failed read here is always a
    # read for the NEW client. It never keeps the previous client's value
    # (CM38: that showed client A's data under client B, and the saves that
    # still write the session's copy would have written it into B). T175:
    # each load goes through salto_cargar() (R/apertura_lecturas.R), the
    # opening's mechanism: a read that fails -- swallowed by the loader, or a
    # stop() -- marks the table with this client's full keys, so .s3_write()
    # refuses the session's whole copy; a stop() leaves an empty copy in the
    # reactive (CM38). One notice and one retry for the whole jump, below.
    # `tabla`: the names Phase 2 uses (comun.carga.tabla.*).
    .ctx_load <- function(tabla, fn, rv, vacio = NULL, valor = function(v) v)
      salto_cargar(session, tabla, function() fn(client_id = effective_cid), rv, vacio = vacio, valor = valor)
    # Some loaders turn a failed read into an empty table (empresas, group
    # config, policy catalog, alias map): on a jump they are read strictly
    # first (.s3_leer_para_escribir: NULL when the file is not there, stop()
    # when it cannot be read), so a failure counts as one (CM38).
    .estricto <- function(key, fn) function(client_id) {
      .s3_leer_para_escribir(key, client_id)
      fn(client_id = client_id)
    }

    .ctx_load("bancos_confirmados",    load_bancos_confirmados,            bancos_confirmados_db)
    .ctx_load("ctas_cuentas",          load_ctas_cuentas,                  ctas_cuentas)
    .ctx_load("bancos_movimientos",
              function(client_id) load_bancos_movimientos(include_deleted = TRUE, client_id = client_id),
                                                                           bancos_movimientos_db)
    .ctx_load("proveedores",           load_proveedores,                   proveedores_db)
    .ctx_load("empresas",              .estricto(S3_KEYS$empresas, load_empresas), empresas_db)
    .ctx_load("grupos",                load_grupos,                        grupos_db)
    .ctx_load("pasivos_provisions",    load_pasivos_provisions,            pasivos_provisions_db)
    .ctx_load("pasivos_liabilities",   load_pasivos_liabilities,           pasivos_liabilities_db)
    .ctx_load("papelera",              load_papelera,                      papelera_rv)
    .ctx_load("notes",                 load_notes,                         notes_df)
    .ctx_load("tags",                  load_tags,                          tags_db)
    .ctx_load("moves",                 load_moves,                         moves_db)
    .ctx_load("policy_catalog",        .estricto(S3_KEYS$policy_catalog, load_policy_catalog), policy_catalog_db)
    .ctx_load("fc_observations",       load_forecasting_series_observations, forecasting_series_observations_db)
    .ctx_load("fc_metrics",            load_forecasting_metrics,           forecasting_metrics_db)
    .ctx_load("fc_subscriptions",      load_forecasting_subscriptions,     forecasting_subscriptions_db)
    .ctx_load("fc_curves",             load_forecasting_manual_curves,     forecasting_manual_curves_db)
    .ctx_load("conciliacion",          load_conciliacion,                  conciliacion_rv)
    .ctx_load("parte_alias_map",       .estricto(S3_KEYS$parte_alias_map, load_parte_alias_map), parte_alias_map_db)
    .ctx_load("manual",                load_manual,                        manual_inv)
    .ctx_load("abonos",                load_abonos,                        abonos_db)
    .ctx_load("sap_overrides",         load_sap_overrides,                 sap_ov_db)
    # Reactives that Phase 2 loads from the env-var prefix but the context switch
    # must reload from the active client's prefix.
    .ctx_load("bancos_cuentas",        load_bancos_cuentas,                bancos_cuentas_db)
    .ctx_load("partner_policies",      load_partner_policies,              partner_policies_db)
    .ctx_load("holiday_overrides",     load_holiday_overrides,             holiday_overrides_db)
    .ctx_load("policy_moves",          load_policy_moves,                  policy_moves_db)
    .ctx_load("proveedores_inactivos", load_proveedores_inactivos,         proveedores_inactivos_db)
    local({
      # CM34a: the previous client's Agenda goes FIRST. A failed read used to
      # leave ph NULL and pagar_hoy_db() still holding the other client's
      # rows under this one (shown, and a confirm/Vaciar base). Now the
      # Agenda is emptied before reading, the reads are strict (a failed
      # read is never "sync off" nor an empty agenda), and if they fail it
      # stays empty with a notice. Every Agenda save rereads S3 strictly and
      # rebases (CM33), so nothing is ever saved from that empty copy.
      pagar_hoy_db(.schema_pagar_hoy())
      # safe_load_pagar_hoy() reads the sync config strictly and then the file
      # that config points to (shared, or this user's) -- both strict.
      ph <- tryCatch(safe_load_pagar_hoy(username = current_user(), client_id = effective_cid),
                     error = function(e) {
        message(sprintf("[CTX]   pagar_hoy NOT LOADED for %s: %s", effective_cid, conditionMessage(e)))
        NULL
      })
      if (is.null(ph)) {
        showNotification(tr("tablas.agenda.aviso.no_leida"), type = "error", duration = 10)
      } else {
        pagar_hoy_db(ph); message("[CTX]   pagar_hoy OK")
      }
    })
    # interco_v2 uses a cache keyed to the native deployment — bypass it with client_id.
    # NULL (no IC config for this client, or a read that failed: T175 marks
    # that one) becomes the empty struct.
    local({
      ic_vacio <- list(ar_prefix = "C", ap_prefix = "P", rfcs = character(), companies = list())
      .ctx_load("interco_v2", load_interco_v2, interco_v2, vacio = ic_vacio, valor = function(v) v %||% ic_vacio)
    })
    .ctx_load("group_config", .estricto(S3_KEYS$group_config, load_group_config), group_config_rv,
              vacio = .schema_group_config())
    tema_cargado(isolate(tema_cargado()) + 1L)   # TEMA 5: the new client's theme is known now

    # Load SAP snapshots from jumped client — always overwrite so jumping to an
    # empty client clears the calendar (no guard: NULL = no data for this client).
    # CM38: one that exists but cannot be read is NULL too (never the previous
    # client's). T175: it is marked as not read (sap_ar / sap_ap) and retried
    # with the jump's other tables; poner() sets its ledger only, so the
    # retry of one never touches the other. is_live is always FALSE for
    # context-jump data (we never hit live SAP for jumped clients).
    sap_data(list(AR = NULL, AP = NULL))
    sap_snapshot_info(list(AR = NULL, AP = NULL))
    .ctx_snap <- function(ledger) {
      tabla <- paste0("sap_", tolower(ledger))
      poner <- function(snap) {
        d <- isolate(sap_data()) %||% list(); i <- isolate(sap_snapshot_info()) %||% list()
        d[ledger] <- list(if (!is.null(snap)) snap$data else NULL)
        i[ledger] <- list(if (!is.null(snap)) list(ts = snap$saved_at, is_live = FALSE) else NULL)
        sap_data(d); sap_snapshot_info(i)
      }
      apertura_cargar(session, tabla, function() .load_sap_snapshot_for_client(ledger, effective_cid),
                      poner, al_fallar = function() poner(NULL))
      if (!apertura_leida(session, tabla)) message(sprintf("[CTX]   %s WARN: not read", tabla))
    }
    .ctx_snap("AR")
    .ctx_snap("AP")
    new_snap <- isolate(sap_data())
    # Seed the cross-session SAP cache so subsequent sessions on the same R
    # process AND ON THE SAME CLIENT get the client's snapshot immediately —
    # keyed by effective_cid so this can never seed a different client's (or
    # a staff-at-home session's) lookup. T175: only when both ledgers were
    # read -- a ledger that failed is NULL here, and in the cache the client's
    # own sessions would take it as "no data" until it expires.
    if (apertura_leida(session, "sap_ar") && apertura_leida(session, "sap_ap") &&
        (!is.null(new_snap$AR) || !is.null(new_snap$AP)))
      .sap_cache_set(effective_cid, new_snap$AR, new_snap$AP)
    message(sprintf("[CTX]   sap_data OK (AR=%d AP=%d rows)",
                    nrow(new_snap$AR %||% data.frame()), nrow(new_snap$AP %||% data.frame())))

    # T175: one notice naming every table this jump could not read, one log
    # line with their full keys and one retry in 10 s (apertura_fin_salto(),
    # as at the opening). CM38's audit row stays: the tables' names (never
    # their content) in this client's log.
    apertura_fin_salto(session)
    local({
      fallidas <- apertura_no_leidas(session)
      if (length(fallidas)) {
        tryCatch(log_action(user = current_user() %||% "unknown", module = "clientes",
                            action = "ctx_load_fallido",
                            description = paste(fallidas, collapse = ", "),
                            target_id = effective_cid, s3_key = NA_character_,
                            client_id = effective_cid,
                            viewer_home_client_id = home_client_id()),
                 error = function(e) message("[CTX]   ctx_load_fallido not logged: ", conditionMessage(e)))
      }
    })

    # Dual audit log — only when jumping TO another client, not when resetting home
    if (!is.null(jcid)) {
      log_action(user        = current_user() %||% "unknown",
                 module      = "clientes",
                 action      = "client_access",
                 description = sprintf("Staff switched active context to '%s'", effective_cid),
                 target_id   = effective_cid,
                 s3_key      = NA_character_,
                 client_id   = "hd-admin",
                 viewer_home_client_id = home_client_id())
    }
    # T87: the exit of the client LEFT (the previous jump value, never the new
    # one) and the entry of the one entered, each whole in hd-admin and as a
    # neutral signed row in that client. The reason of a forced exit (access
    # revoked, grace over) is left in userData by whoever forced it.
    t87_registrar_salto(.salto_anterior, jcid, user = current_user() %||% "unknown",
                        home = home_client_id(), motivo = session$userData$hd_salida_motivo)
    .salto_anterior <<- jcid
    session$userData$hd_salida_motivo <- NULL

    message(sprintf("[CTX] Context switch to '%s' complete", effective_cid))
  }, ignoreInit = TRUE, ignoreNULL = FALSE, priority = -3)

  # ── OVERLAY FADE TIMING — ALL APPROACHES ABANDONED ──────────────────────────
  #
  # Goal: send session$sendCustomMessage("calFadeNow", list()) at the exact moment
  # the AR calendar is fully settled so the loading screen fades cleanly.
  # The JS calFadeNow handler in overlay_init.js section 9 does a double-rAF fade.
  # The 30 s fallback in section 8 (loadingProgress handler) is now the only thing
  # that actually fades the overlay.
  #
  # WHAT WE TRIED (in order):
  #
  # 1. shinyjs::delay(2000) after Phase 2
  #    observeEvent(.cal_fade_pending(), {
  #      if (!isTRUE(.cal_fade_pending())) return()
  #      .cal_fade_pending(FALSE)
  #      shinyjs::delay(2000, { session$sendCustomMessage("calFadeNow", list()) })
  #    }, ignoreInit = TRUE)
  #    FAILED: 2 s was too short.  Phase 2 triggers CUR_CHOICES → AR render #1,
  #    then a second cascade fires ~8–10 s later (empresa/IC).  calFadeNow arrived
  #    before the cascade, overlay faded, cascade blanked the calendar.
  #
  # 2. MutationObserver in JS (2 s DOM-quiet + .cal-outer present)
  #    calFadeNow handler watched #ar-calendar via MutationObserver and faded only
  #    after 2 s of quiet.  Still failed: when calFadeNow arrived just after render
  #    #1, the observer saw 2 s of quiet (render #1 looked settled) and faded before
  #    render #2 arrived and blanked the calendar.
  #
  # 3. Server-side render counter via Shiny.setInputValue('cal_ar_rendered', ...)
  #    Added the setInputValue call to the AR renderUI script in ledger_module.R and
  #    counted arrivals in an observer here.
  #    n >= 2: a second AR render never arrived in practice — the console stopped at
  #            [OVERLAY] cal_ar_rendered #1 — so the 30 s fallback was the only fade.
  #    n >= 1: overlay was already hidden before the browser round-trip completed;
  #            something in the JS was hiding it even earlier (root cause unconfirmed).
  #
  # Nothing left to try that isn't just a longer timer in disguise.
  # The overlay_init.js 30 s fallback is now the active fade mechanism.
  # Do NOT add code here without first understanding why the browser-side hides
  # the overlay before server-side signals even arrive.
  #
  # Reactive vals that supported this (.cal_fade_pending, .ar_post_phase2_count)
  # are commented out above.  The setInputValue call in ledger_module.R is also gone.

  .t_sap_armed <- proc.time()   # used by SAP_DATA observer to report the gap
  if (.es_puerta) {   # PERF14: the gate returns before here; kept as a second lock
    message(sprintf("[SAP] sap_trigger armed at t+%.1fs — inactive (auth gate, session #%d)",
                    (proc.time() - .t_session)[["elapsed"]], .sn))
  } else {
    message(sprintf("[SAP] sap_trigger armed at t+%.1fs — fires in 10s (fallback) or on Phase 1 completion (session #%d)",
                    (proc.time() - .t_session)[["elapsed"]], .sn))
  }
  # PERF-MEM: never reactiveTimer() -- in shiny 1.11 a closed session is not
  # unscheduled once it fired, and the pending timer holds the whole session.
  sap_trigger <- reactive({ invalidateLater(10000); Sys.time() })   # fallback: Phase 1 completes in ~1s normally

  # Heartbeat: print progress every 5s while waiting for S3 load / sap_trigger.
  # Silences once .sap_triggered flips TRUE so it doesn't run during SAP fetch.
  # No-op for the auth gate (PERF14) — it skips all data loading so .sap_triggered
  # never becomes TRUE there; without this guard the heartbeat fires forever.
  .hb_timer <- reactive({ invalidateLater(5000); Sys.time() })   # PERF-MEM: not reactiveTimer()
  observe({
    if (.es_puerta || .sap_triggered) return()
    .hb_timer()
    message(sprintf("[WAIT] t+%.1fs — S3 loading, SAP trigger pending (session #%d)",
                    (proc.time() - .t_session)[["elapsed"]], .sn))
  })

  # Shared SAP dispatch — called from both the primary and fallback observers.
  # Runs at most once per session (guarded by .sap_triggered).
  .dispatch_sap <- function() {
    if (.sap_triggered) return()
    .sap_triggered <<- TRUE
    if (isTRUE(current_user_info()$is_staff) && is.null(jump_client_id())) {
      message(sprintf("[SAP] Skipping dispatch — staff session at home, nothing to fetch (session #%d)", .sn))
      .sap_ever_done <<- TRUE
      return()
    }
    message(sprintf("[SAP] sap_trigger fired at t+%.1fs (session #%d)",
                    (proc.time() - .t_session)[["elapsed"]], .sn))
    # Keyed by this session's own client id — never reads any other client's
    # entry, so a staff-at-home session can never inherit a client's data and
    # vice versa.
    cache <- .sap_cache_get(effective_client_id())
    if (.sap_cache_fresh(cache)) {
      message("[SAP] Cross-session cache hit for '", effective_client_id(), "' — skipping live fetch")
      if (!identical(crudo(sap_data)()$AR, cache$AR) || !identical(crudo(sap_data)()$AP, cache$AP))
        sap_data(list(AR = cache$AR, AP = cache$AP))
      .sap_ever_done <<- TRUE
      return()
    }
    message(sprintf("[SAP] No fresh cross-session cache for '%s' — proceeding to live fetch (session #%d)",
                    effective_client_id(), .sn))
    load_sap_data()
  }

  # Primary: fires immediately when S3 batch load signals completion.
  # req() suspends the observer until .s3_load_complete() is TRUE —
  # prevents the initial-flush race where sap_trigger() returns Sys.time()
  # (not NULL) and the old single-observer guard fired too early.
  #
  # priority = -1: runs AFTER all default-priority (0) observers and outputs,
  # meaning both CUR_CHOICES observers and both calendar renderUI outputs finish
  # on snapshot data before load_sap_data() blocks the event loop.
  # Without this, the primary observe competed with CUR_CHOICES at priority 0,
  # won the scheduler race, and blocked AP CUR_CHOICES for 45-52s.
  observe({
    req(.s3_load_complete())
    message(sprintf(
      "[SAP] Dispatching at t+%.1fs (priority -1) — snapshot UI already rendered (session #%d)",
      (proc.time() - .t_session)[["elapsed"]], .sn))
    isolate(.dispatch_sap())
  }, priority = -1)

  # Fallback: fires at t+35s if .s3_load_complete never fires (e.g. .data_loaded errors).
  # ignoreInit=TRUE prevents this from running on the initial flush.
  # Same priority = -1 so it also yields to CUR_CHOICES and calendar renders.
  # Gate guard (PERF14): .s3_load_complete() is never set TRUE for the auth gate,
  # so the primary observer never fires — but the 35s timer would still trigger
  # this fallback and start a blocking SAP fetch inside the auth session.
  observeEvent(sap_trigger(), {
    if (.es_puerta) return()
    isolate(.dispatch_sap())
  }, once = TRUE, ignoreInit = TRUE, priority = -1)

  # Fetch current SOFR and TIIE28 and write them to the forecasting store.
  # Called on startup and on every manual refresh so provision interest calculations
  # always reflect the latest published rates.
  #
  # BUG (found 2026-09-03, unrelated to the SAP/ERP fetch above -- that one is
  # correct and untouched): this never passed client_id, so
  # forecasting_set_estimate()/pasivos_log_audit() defaulted to
  # Sys.getenv("CLIENT_ID") ("hd-admin", the shared deployment's own env-level
  # default) instead of the session's real effective_client_id() ("networks"
  # for a real client session) -- every session's rate refresh silently wrote
  # into hd-admin's own pasivos_estimates.rds/pasivos_audit.rds regardless of
  # which client was actually using the app. Low severity (SOFR/TIIE28 are
  # public market rates, identical for every client, not client financial
  # data), but still a real cross-tenant scoping bug and needless repeated
  # writes to the wrong place.
  # desde_cache = TRUE (T144, sign-in): the rates come from the market cache
  # the background child keeps (tasas_variables_desde_cache()) -- no network
  # in the app's process, so a slow Banxico or FRED never freezes every user
  # of it again. FALSE (the Refrescar button, a person who asked): asks the
  # sources, as before.
  .refresh_variable_rates <- function(desde_cache = FALSE) {
    jobs <- list(list(fn = .fetch_sofr,   metric = "sofr"),
                 list(fn = .fetch_tiie28, metric = "tiie28"),
                 list(fn = .fetch_prime,  metric = "prime"))   # PRIME (paso 0 PRIME): antes solo la del día de captura
    cid <- tryCatch(effective_client_id(), error = function(e) NULL)
    # No tenant resolved yet (this fires from session$onFlushed, which can beat
    # the auth observer): skip this round rather than writing public market
    # rates into whichever prefix CLIENT_ID happens to name. The next manual
    # refresh picks them up.
    if (is.null(cid) || !nzchar(cid)) return(invisible(FALSE))
    if (isTRUE(desde_cache)) {
      # The same jobs, each answering from the cache (no network) what the
      # sources answer: list(today, date_today); NA = skipped below.
      tasas <- tryCatch(tasas_variables_desde_cache(mercado_cache()$tasas), error = function(e) NULL)
      jobs <- lapply(names(tasas), function(m) { v <- tasas[[m]]; list(fn = function() v, metric = m) })
    }
    for (job in jobs) {
      res <- tryCatch(job$fn(), error = function(e) list(error = conditionMessage(e)))
      rate <- res$today %||% NA_real_
      if (!is.null(res$error) || is.na(rate)) next
      tryCatch(
        # T192: under the observation's day, never after the client's (T131 A8).
        forecasting_set_estimate(job$metric, tasa_fecha_estimacion(res$date_today, hoy_cliente(shared)), rate,
                                 source_method = "auto_refresh", client_id = cid),
        error = function(e) NULL
      )
    }
  }

  # Fire once after first render; from the market cache, never the network (T144).
  session$onFlushed(function() .refresh_variable_rates(desde_cache = TRUE), once = TRUE)
  # T116 F3: the market caches, at most once an hour per process; the
  # requests run in a child process, so no session waits for them.
  session$onFlushed(function() tryCatch(mercado_datos_refrescar(), error = function(e) NULL), once = TRUE)

  observeEvent(input$btn_refresh, {
    removeModal()
    .refresh_variable_rates()
    tryCatch(mercado_datos_refrescar(), error = function(e) NULL)   # T116 F3 (once an hour at most)

    # Force-reload S3 bancos data unconditionally so any edits made by other
    # concurrent users are visible immediately — independent of ERP connectivity.
    tryCatch({
      shared$bancos_movimientos_db(load_bancos_movimientos(include_deleted = TRUE, client_id = effective_client_id()))
      shared$bancos_confirmados_db(load_bancos_confirmados(client_id = effective_client_id()))
      shared$conciliacion_rv(load_conciliacion(client_id = effective_client_id()))
    }, error = function(e)
      showNotification(tr("comun.aviso.error_leer_s3", error = e$message),
                       type = "warning", duration = 6)
    )

    load_sap_data(force = TRUE)
  })
  autoInvalidate <- reactive({ invalidateLater(30 * 60 * 1000); Sys.time() })   # PERF-MEM: not reactiveTimer()
  observeEvent(autoInvalidate(), { load_sap_data() })

  # Actualizador local (R/actualizador.R, Luis 2026-12-22): what a client's
  # machine brought from its ERP through the VPN is promoted into the snapshot
  # once the client's companies are known, and again every 5 minutes while the
  # session is open (at most once a minute per client in this process). When
  # something was promoted, this session re-reads the snapshot it shows.
  actualizador_tick <- reactive({ invalidateLater(5 * 60 * 1000); Sys.time() })
  observeEvent(list(company_map_rv(), actualizador_tick()), {
    cmap <- company_map_rv()
    cid  <- tryCatch(effective_client_id(), error = function(e) NULL)
    if (!length(cmap) || is.null(cid) || !nzchar(cid)) return()
    r <- actualizador_promover_seguro(cid, cmap)
    if (!length(r$empresas)) return()
    for (lib in c("AR", "AP")) {
      snap <- tryCatch(load_sap_snapshot(lib, client_id = cid), error = function(e) NULL)
      if (is.null(snap)) next
      d <- isolate(sap_data()) %||% list(); d[lib] <- list(snap$data); sap_data(d)
      i <- isolate(sap_snapshot_info()) %||% list()
      i[lib] <- list(list(ts = snap$saved_at, is_live = FALSE)); sap_snapshot_info(i)
    }
  }, priority = -5)

  # ── Cash Flow Word export ─────────────────────────────────────────────────
  setup_cashflow_export_server(input, output, session, shared)

  # ── Search modal ─────────────────────────────────────────────────────────────
  # The lupa (R/search_module.R): opens on the Calendario's month.
  lupaServer("lupa", shared, abrir = reactive(input$btn_search), mes = reactive(input$month_sel))

  # ── Control UIs ──────────────────────────────────────────────────────────────
  output$empresa_ui <- renderUI({
    t0_emp   <- proc.time()
    sel      <- empresa_sel_rv()
    snap_inf <- sap_snapshot_info()

    # Returns list(dt, is_live) using the latest of AR/AP timestamps, or NULL.
    company_snap_lbl <- function() {
      entries <- Filter(Negate(is.null), list(snap_inf$AR, snap_inf$AP))
      if (!length(entries)) return(NULL)
      latest <- entries[[which.max(sapply(entries, function(x) as.numeric(x$ts)))]]
      list(
        dt      = format(latest$ts, "%d/%m/%Y %H:%M",
                         tz = (input$client_tz %||% "America/Mexico_City")),
        is_live = isTRUE(latest$is_live)
      )
    }

    cmap    <- company_map_rv()
    tip_inf <- company_snap_lbl()   # shared across all pills (same SAP timestamp)

    out <- div(
      class = "d-flex gap-1 align-items-center",
      lapply(names(cmap), function(initials) {
        nombre   <- cmap[[initials]]
        active   <- nombre %in% sel
        is_snap  <- !is.null(tip_inf) && !tip_inf$is_live
        snap_cls <- if (active && is_snap) " snapshot" else ""

        btn <- tags$button(`data-hd-espera` = "auto",
          id      = paste0("emp_btn_", initials),
          class   = paste0("btn btn-sm emp-toggle-btn",
                           if (active) " active" else "",
                           snap_cls),
          type    = "button",
          onclick = paste0("Shiny.setInputValue('emp_btn_clicked', '", initials,
                           "', {priority:'event'})"),
          initials
        )

        if (!is.null(tip_inf)) {
          div(class = "emp-tooltip-wrap",
            btn,
            tags$div(class = "emp-tooltip",
              if (!tip_inf$is_live)
                tags$div(style = "font-weight:700; margin-bottom:2px;", tr("comun.app.snapshot")),
              tags$div(tr("comun.app.ultima_actualizacion", fecha = tip_inf$dt))
            )
          )
        } else {
          btn
        }
      })
    )
    message(sprintf("[EMPRESA_UI] rendered in %.2fs", (proc.time() - t0_emp)[["elapsed"]]))
    out
  })

  output$month_ui <- renderUI({
    shinyWidgets::airMonthpickerInput("month_sel", NULL,
                                      value = hoy_usuario(), autoClose = TRUE,
                                      addon = "none")
  })

  output$currency_ui <- renderUI({
    t0_cur_ui  <- proc.time()
    tab        <- input$nav %||% "CAL"
    ledger_tab <- if (tab == "CAL") active_cal_ledger() else "AR"
    result <- if (ledger_tab == "AR") {
      choices <- currency_choices$AR()
      if (!length(choices)) choices <- moneda_base_sesion(session)
      current <- isolate(input$cur_ar)
      if (is.null(current) || !current %in% choices) current <- choices[1]
      selectInput("cur_ar", NULL, choices = choices, selected = current)
    } else {
      choices <- currency_choices$AP()
      if (!length(choices)) choices <- moneda_base_sesion(session)
      current <- isolate(input$cur_ap)
      if (is.null(current) || !current %in% choices) current <- choices[1]
      selectInput("cur_ap", NULL, choices = choices, selected = current)
    }
    message(sprintf("[CURRENCY_UI] rendered tab=%s in %.2fs",
                    ledger_tab, (proc.time() - t0_cur_ui)[["elapsed"]]))
    result
  })

  # ── Modules ──────────────────────────────────────────────────────────────────
  t0_mod <- proc.time()
  ar_state <- ledgerModuleServer("ar", config = AR_CONFIG, shared = shared)
  message(sprintf("[SERVER] ledger AR registered in %.2fs (session #%d)",
                  (proc.time() - t0_mod)[["elapsed"]], .sn))
  t0_mod <- proc.time()
  ap_state <- ledgerModuleServer("ap", config = AP_CONFIG, shared = shared)
  # Expose the fully-filtered, pre-month-filter data to Search and Vencidos so
  # they are guaranteed to show exactly what the calendar knows about.
  shared$df_combined_AR <- ar_state$df_combined
  shared$df_combined_AP <- ap_state$df_combined
  cashflowPreviewServer("cfp", shared = shared)
  # Panorama after df_combined_AR exists in `shared` (its Cobros de hoy card
  # reads the Calendar's own CxC rows). Reads S3 only while its tab is open.
  panoramaServer("pan", shared,
                 activa = reactive(identical(input$nav, "PAN")),
                 ir_a   = function(tab) updateNavbarPage(session, "nav", selected = tab),
                 tz     = reactive(input$client_tz %||% "America/Mexico_City"))
  # The advisor reads the same `shared` as Panorama; it renders nothing outside the pilot.
  asesorServer("ase", shared, ir_a = function(tab) updateNavbarPage(session, "nav", selected = tab))
  asesorStaffServer("ase_staff", shared)
  message(sprintf("[SERVER] ledger AP registered in %.2fs (session #%d)",
                  (proc.time() - t0_mod)[["elapsed"]], .sn))
  t0_mod <- proc.time()
  pagarHoyServer("ph", shared = shared)
  message(sprintf("[SERVER] pagarHoy registered in %.2fs (session #%d)",
                  (proc.time() - t0_mod)[["elapsed"]], .sn))
  t0_mod <- proc.time()
  vencidosServer("ven", shared = shared)
  message(sprintf("[SERVER] vencidos registered in %.2fs (session #%d)",
                  (proc.time() - t0_mod)[["elapsed"]], .sn))
  t0_mod <- proc.time()
  bancosServer("bnc", shared = shared)
  intercoServer("ic", shared = shared)
  reporteServer("rpt", shared = shared, active_tab = reactive(input$nav))
  observeEvent(input$btn_export_rpt, {
    shiny::updateNavbarPage(session, "nav", selected = "RPT")
  }, ignoreInit = TRUE)
  message(sprintf("[SERVER] bancos registered in %.2fs (session #%d)",
                  (proc.time() - t0_mod)[["elapsed"]], .sn))

  # ── Manual entry ─────────────────────────────────────────────────────────────
  observeEvent(input$btn_add_entry, {
    if (!puede_o_avisa(shared, "can_register_payments")) return()
    showModal(modalDialog(
      title = tr("comun.app.entrada.titulo"), size = "s", easyClose = TRUE,
      footer = tagList(
        modalButton(tr("comun.cancelar")),
        actionButton("pick_ar",    tr("comun.app.entrada.cobro"), class = "btn btn-primary"),
        actionButton("pick_ap",    tr("comun.app.entrada.pago"),  class = "btn btn-success"),
        actionButton("pick_abono", tr("comun.app.entrada.abono"), class = "btn btn-warning")
      )
    ))
  })

  observeEvent(input$pick_ar, {
    if (!puede_o_avisa(shared, "can_register_payments")) return()
    active_entry_ledger("AR"); removeModal()
    show_combined_entry_modal("AR", sap_data, session,
                              empresa_vals = empresa_sel_rv())
  }, ignoreInit = TRUE)

  observeEvent(input$pick_ap, {
    if (!puede_o_avisa(shared, "can_register_payments")) return()
    active_entry_ledger("AP"); removeModal()
    show_combined_entry_modal("AP", sap_data, session,
                              empresa_vals = empresa_sel_rv())
  }, ignoreInit = TRUE)

  observeEvent(input$pick_abono, {
    if (!puede_o_avisa(shared, "can_register_payments")) return()
    removeModal()
    show_abono_modal(sap_data, session, empresa_vals = unname(company_map_rv()))
  }, ignoreInit = TRUE)

  observeEvent(input$me_save, {
    if (!puede_o_avisa(shared, "can_register_payments")) return()
    ledger  <- active_entry_ledger()
    req(ledger)
    edit_id <- session$userData[["me_edit_id"]] %||% ""
    doc     <- trimws(input$me_documento %||% "")
    if (!nzchar(doc)) {
      showNotification(tr("tablas.manual.aviso.documento_obligatorio"), type = "warning")
      return()
    }
    # CM22: a cleared date saved the item with no due date (it then never
    # shows and cannot be deleted) and, when editing, gave Agenda's row NA.
    if (!fecha_valida(input$me_fecha)) {
      showNotification(tr("comun.aviso.fecha_requerida"), type = "warning")
      return()
    }
    # T66: the Importe field (hd_numero_input) no longer stops a negative or
    # a text; checked here. Empty or a text (NA) used to become 0 silently.
    rev_imp <- hd_numero_revisar(input$me_importe, tr("tablas.facturas.importe"), min = 0)
    if (!rev_imp$ok) {
      showNotification(rev_imp$aviso, type = "warning")
      return()
    }

    if (nzchar(edit_id)) {
      # ── Edit mode: replace existing row by id ────────────────────────────
      existing <- manual_inv() |> dplyr::filter(.data$id == edit_id)
      new_row <- tibble::tibble(
        id                     = edit_id,
        ledger                 = ledger,
        Empresa                = input$me_empresa,
        Moneda                 = toupper(trimws(input$me_moneda)),
        Documento              = doc,
        Factura                = trimws(input$me_factura  %||% ""),
        Parte                  = trimws(input$me_parte    %||% ""),
        Codigo                 = trimws(input$me_codigo   %||% ""),
        Importe                = rev_imp$valor,
        `Fecha de vencimiento` = as.Date(input$me_fecha),
        Notas                  = trimws(input$me_notas    %||% ""),
        created_by             = if (nrow(existing)) existing$created_by[1] else current_user(),
        created_at             = if (nrow(existing)) existing$created_at[1] else Sys.time(),
        updated_at             = Sys.time()
      )
      new_row <- editar_manual(existing, new_row)
      mi_base <- manual_inv()   # CM09: only this row is applied on S3 as it is now
      df <- upsert_manual(mi_base, new_row)
      # Saved first, as in insert mode (R17): if S3 fails, nothing changes in
      # the session, the Agenda is not touched, nothing says "Entrada
      # actualizada", and the modal stays so Guardar can be tried again.
      guardado <- tryCatch({ save_manual(df, client_id = effective_client_id(), base = mi_base); TRUE },
                           error = function(e) e)
      if (!isTRUE(guardado)) {
        showNotification(tr("comun.error_guardar"), type = "error", duration = 6)
        tryCatch(log_action(current_user(), paste0("ledger_", ledger), "editar_item_fallido",
                            paste0("Falló al guardar la edición de ", doc, ": ", conditionMessage(guardado)),
                            target_id = edit_id,
                            metadata = list(empresa = input$me_empresa, documento = doc, ledger = ledger),
                            client_id = effective_client_id(), viewer_home_client_id = home_client_id()),
                 error = function(e) NULL)
        return()
      }
      manual_inv(df)
      .sync_staged(
        data.frame(Empresa   = input$me_empresa,
                   Moneda    = toupper(trimws(input$me_moneda)),
                   Documento = doc,
                   stringsAsFactors = FALSE),
        ledger     = ledger,
        ph_rv      = pagar_hoy_db,
        new_date   = as.Date(input$me_fecha),
        new_imp    = rev_imp$valor,
        new_parte  = trimws(input$me_parte %||% ""),
        username   = current_user(),
        client_id  = effective_client_id())
      session$userData[["me_edit_id"]] <- ""
      removeModal()
      active_entry_ledger(NULL)
      showNotification(tr("tablas.manual.aviso.actualizada"), type = "message", duration = 2)

    } else {
      # ── Insert mode ──────────────────────────────────────────────────────
      new_row <- tibble::tibble(
        id                     = uuid::UUIDgenerate(),
        ledger                 = ledger,
        Empresa                = input$me_empresa,
        Moneda                 = toupper(trimws(input$me_moneda)),
        Documento              = doc,
        Factura                = trimws(input$me_factura  %||% ""),
        Parte                  = trimws(input$me_parte    %||% ""),
        Codigo                 = trimws(input$me_codigo   %||% ""),
        Importe                = rev_imp$valor,
        `Fecha de vencimiento` = as.Date(input$me_fecha),
        Notas                  = trimws(input$me_notas    %||% ""),
        created_by             = current_user(),
        created_at             = Sys.time(),
        updated_at             = Sys.time()
      )
      mi_base <- manual_inv()   # CM09: only this row is applied on S3 as it is now
      df <- upsert_manual(mi_base, new_row)
      # Saved first (R17, C): if S3 fails, nothing changes in the session,
      # nothing is sent to the Agenda and nothing says "Entrada agregada";
      # the modal stays so Guardar can be tried again.
      guardado <- tryCatch({ save_manual(df, client_id = effective_client_id(), base = mi_base); TRUE },
                           error = function(e) e)
      if (!isTRUE(guardado)) {
        showNotification(tr("comun.error_guardar"), type = "error", duration = 6)
        tryCatch(log_action(current_user(), paste0("ledger_", ledger), "agregar_item_fallido",
                            paste0("Falló al guardar la entrada ", doc, ": ", conditionMessage(guardado)),
                            target_id = new_row$id,
                            metadata = list(empresa = input$me_empresa, documento = doc, ledger = ledger),
                            client_id = effective_client_id(), viewer_home_client_id = home_client_id()),
                 error = function(e) NULL)
        return()
      }
      manual_inv(df)
      tryCatch(log_action(current_user(), paste0("ledger_", ledger), "agregar_item",
                          sprintf("Entrada agregada: %s %s por %s %s", new_row$Empresa, doc,
                                  format(new_row$Importe, big.mark = ",", nsmall = 2), new_row$Moneda),
                          target_id = new_row$id,
                          metadata = list(empresa = new_row$Empresa, documento = doc, ledger = ledger,
                                          parte = new_row$Parte, importe = new_row$Importe,
                                          moneda = new_row$Moneda,
                                          fecha = as.character(new_row$`Fecha de vencimiento`)),
                          client_id = effective_client_id(), viewer_home_client_id = home_client_id()),
               error = function(e) NULL)
      avisos_actividad(effective_client_id(), "crear_item", current_user(), list(cuerpo = paste(new_row$Empresa, doc, sep = " · ")))

      # ── Stage to Agenda de hoy if toggle is active ───────────────────────
      # Re-derive the staged row from the manual_inv row that now actually
      # exists (df, just written above) instead of rebuilding it from the
      # form input a second time -- keeps Agenda a mirror of the root write
      # rather than a second, independently-computed copy that can drift
      # from it.
      # Sending to the Agenda needs can_register_payments, on every path
      # (Luis, 2026-11-03); the entry itself is saved either way.
      send_to_agenda <- isTRUE(input$me_agenda_active) &&
                        puede_o_avisa(shared, "can_register_payments")
      if (send_to_agenda) {
        manual_row <- df[df[["id"]] == new_row$id, , drop = FALSE]
        ph_row     <- stage_manual_row_to_agenda(manual_row, current_user())
        # The Agenda as S3 holds it now; a failed read is NOT replaced by this
        # session's copy, and a failed write is not announced as sent. The
        # entry itself is already saved either way.
        cid_ag <- effective_client_id(); usr_ag <- current_user()
        agenda <- agregar_a_agenda(
          leer    = function() safe_load_pagar_hoy(usr_ag, client_id = cid_ag),
          cambio  = function(ph_base) upsert_pagar_hoy(ph_base, ph_row, keys = "id"),
          guardar = function(ph, base) save_pagar_hoy(ph, usr_ag, client_id = cid_ag,
                                                      base = base))   # CM09: rebased on S3 (A2)
        if (isTRUE(agenda$ok)) pagar_hoy_db(agenda$ph)
        else showNotification(tr("tablas.manual.aviso.error_agenda", error = agenda$error),
                              type = "warning", duration = 8)
        send_to_agenda <- isTRUE(agenda$ok)
      }

      removeModal()
      active_entry_ledger(NULL)
      showNotification(
        if (send_to_agenda) tr("tablas.manual.aviso.agregada_agenda")
        else tr("tablas.manual.aviso.agregada"),
        type = "message", duration = 2)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$me_cancel, {
    session$userData[["me_edit_id"]] <- ""
    removeModal(); active_entry_ledger(NULL)
  }, ignoreInit = TRUE)

  # ── Business partner suggestions in Nueva entrada modal (AP and AR) ───────────
  me_prov_query   <- reactive({ input$me_parte %||% "" })
  me_prov_query_d <- debounce(me_prov_query, 300)

  output$me_prov_suggestions <- renderUI({
    ldr <- active_entry_ledger()
    req(ldr %in% c("AP", "AR"))
    q <- trimws(me_prov_query_d())
    if (nchar(q) < 2) return(NULL)

    if (ldr == "AP") {
      # ── AP: fuzzy match against proveedores catalog with IC badges ─────────
      provs <- shared$proveedores_db() %||% data.frame()
      if (!nrow(provs)) return(NULL)

      matches <- tryCatch(
        find_proveedor_matches(
          query          = list(parte = q, rfc = "", no_cuenta = "", nombre = q, alias = ""),
          proveedores_df = provs,
          threshold      = 15L,
          top_n          = 8L
        ),
        error = function(e) NULL
      )
      if (is.null(matches) || !nrow(matches)) return(NULL)

      empresa_full <- input$me_empresa %||% ""
      empresa_init <- names(company_map_rv())[company_map_rv() == empresa_full][1] %||% NA_character_
      registry     <- shared$interco_v2()
      # PENDIENTES 347: ic_codigos_por_empresa() (R/interco_module.R) never
      # makes the bare prefix "P" a code when the company has none.
      ap_ic_codes  <- if (!is.null(registry) && !is.na(empresa_init)) {
        toupper(ic_codigos_por_empresa(registry, empresa_init)[[empresa_init]]$ap)
      } else character()
      # IC RFCs: use the GLOBAL set of all known IC company RFCs (not filtered by
      # empresa).  The rfcs dict accumulates RFCs from every scanner run, so even
      # when NL/NCS/NRS have no open IC invoices today, the RFCs of their IC partners
      # (scanned from NTS/NG data) are still available for badge detection.
      ap_ic_rfcs <- if (!is.null(registry$rfcs) && length(registry$rfcs)) {
        unique(toupper(trimws(unname(registry$rfcs))))
      } else character()
      ap_ic_rfcs <- ap_ic_rfcs[nzchar(ap_ic_rfcs)]

      div(class = "prov-suggest-box",
        style = "border:1px solid var(--hd-leg-borde-dee2e6); border-radius:6px; margin-top:-8px; margin-bottom:8px; overflow:hidden;",
        lapply(seq_len(nrow(matches)), function(i) {
          m         <- matches[i, ]
          score_pct <- paste0(min(m$.score, 100L), "%")
          payload   <- jsonlite::toJSON(
            list(nombre = m$nombre %||% "", alias = m$alias %||% "", moneda = m$moneda %||% ""),
            auto_unbox = TRUE
          )
          is_ic_sug <- length(ap_ic_codes) > 0 && (
            (nzchar(m$codigo %||% "") && toupper(m$codigo %||% "") %in% ap_ic_codes) ||
            (nzchar(m$rfc    %||% "") && toupper(m$rfc    %||% "") %in% ap_ic_rfcs)
          )
          tags$div(
            class       = "prov-suggest-item d-flex align-items-center gap-2 px-3 py-2",
            style       = if (is_ic_sug)
              "cursor:pointer; border-bottom:1px solid var(--hd-leg-borde-f0f0f0); background:var(--hd-hover); transition:background 0.1s;"
            else
              "cursor:pointer; border-bottom:1px solid var(--hd-leg-borde-f0f0f0); transition:background 0.1s;",
            onmouseover = "this.style.background='var(--hd-leg-hover-e8eef8)'",
            onmouseout  = if (is_ic_sug) "this.style.background='var(--hd-hover)'"
                          else           "this.style.background=''",
            onclick     = paste0(
              "Shiny.setInputValue('me_prov_pick', ", payload, ", {priority:'event'})"
            ),
            tags$span(class = "fw-semibold flex-grow-1 small", m$nombre %||% ""),
            if (is_ic_sug) tags$span(
              class = "badge",
              style = "background:var(--hd-leg-primario-0d6efd); color:var(--hd-primario-texto); font-size:0.65em; white-space:nowrap;",
              tr("comun.app.intercompany")
            ) else NULL,
            tags$span(class = "text-muted small", m$alias %||% ""),
            tags$span(
              class = "badge ms-auto",
              style = "background:var(--hd-leg-superficie-2-e9ecef); color:var(--hd-leg-texto-2-495057); font-size:0.7em;",
              score_pct
            )
          )
        })
      )

    } else {
      # ── AR: match against the same all-partes pool used by payment policies ─
      sap_d    <- tryCatch(shared$sap_data(),               error = function(e) list())
      pp_db    <- tryCatch(shared$partner_policies_db(),    error = function(e) NULL)
      pasiv_db <- tryCatch(shared$pasivos_liabilities_db(), error = function(e) NULL)

      from_sap <- c(
        if (!is.null(sap_d$AR) && "Parte" %in% names(sap_d$AR)) unique(sap_d$AR$Parte) else character(),
        if (!is.null(sap_d$AP) && "Parte" %in% names(sap_d$AP)) unique(sap_d$AP$Parte) else character()
      )
      from_pp <- if (!is.null(pp_db) && nrow(pp_db)) pp_db$parte else character()
      from_pasivos <- if (!is.null(pasiv_db) && nrow(pasiv_db) && "parte" %in% names(pasiv_db))
        unique(pasiv_db$parte[pasiv_db$estado %in% c("active", "paused") & nzchar(pasiv_db$parte %||% "")])
      else character()

      all_p   <- sort(unique(c(from_sap, from_pp, from_pasivos)))
      all_p   <- all_p[nzchar(trimws(all_p))]
      q_norm  <- strip_accents(tolower(q))
      matches <- head(all_p[grepl(q_norm, strip_accents(tolower(all_p)), fixed = TRUE)], 8L)
      if (!length(matches)) return(NULL)

      div(class = "prov-suggest-box",
        style = "border:1px solid var(--hd-leg-borde-dee2e6); border-radius:6px; margin-top:-8px; margin-bottom:8px; overflow:hidden;",
        lapply(matches, function(nombre) {
          payload <- jsonlite::toJSON(
            list(nombre = nombre, alias = "", moneda = ""),
            auto_unbox = TRUE
          )
          tags$div(
            class       = "prov-suggest-item d-flex align-items-center gap-2 px-3 py-2",
            style       = "cursor:pointer; border-bottom:1px solid var(--hd-leg-borde-f0f0f0); transition:background 0.1s;",
            onmouseover = "this.style.background='var(--hd-leg-hover-e8eef8)'",
            onmouseout  = "this.style.background=''",
            onclick     = paste0(
              "Shiny.setInputValue('me_prov_pick', ", payload, ", {priority:'event'})"
            ),
            tags$span(class = "fw-semibold flex-grow-1 small", nombre)
          )
        })
      )
    }
  })

  observeEvent(input$me_prov_pick, {
    p <- input$me_prov_pick
    req(p)
    updateTextInput(session, "me_parte",  value = p$nombre %||% "")
    updateTextInput(session, "me_codigo", value = p$alias  %||% "")
    if (!is.null(p$moneda) && nzchar(p$moneda %||% ""))
      updateSelectInput(session, "me_moneda", selected = p$moneda)
  }, ignoreInit = TRUE)

  # ── Notes ─────────────────────────────────────────────────────────────────────
  notes_handlers(input, output, session, shared, notes_df, current_user)

  # ── Settings ──────────────────────────────────────────────────────────────────
  observeEvent(input$btn_settings, {
    show_settings_modal(input, output, session, shared)
  }, ignoreInit = TRUE)
  settings_observers(input, output, session, shared)
  settings_catalogo_edit_observer(input, output, session, shared)
  settings_alias_counter(input, output, session)
  settings_cancel_edit_observer(input, output, session)
  settings_cuentas_observer(input, output, session, shared)
  settings_sincro_observer(input, output, session, shared, pagar_hoy_db)
  settings_policies_observer(input, output, session, shared)
  settings_companies_observer(input, output, session, shared)

  # ── Grupo modules (Usuarios + Empresas) ───────────────────────────────────────
  tiersServer("trs",    shared = shared)
  empresasServer("emp", shared = shared)

  message(sprintf("[SERVER] registration complete at t+%.2fs (session #%d) — reactive flush starting",
                  (proc.time() - .t_session)[["elapsed"]], .sn))
}

# onStart fires only when a server really starts (runApp), never on a plain
# source() of this file: that is where the local prod -> dev account copy
# runs (R/global.R, .hopdesk_copia_dev_al_arrancar; DEVSYNC paso 0).
shinyApp(ui, server, onStart = .hopdesk_copia_dev_al_arrancar)
