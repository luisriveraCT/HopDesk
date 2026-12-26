# =============================================================================
# R/tiers_module.R
# Panel "Usuarios" — gestión de cuentas, permisos y configuración de tiers.
# Visible para dev y admin. Dev ve todo (incluyendo otras cuentas dev).
# Admin ve solo cuentas no-dev y no puede asignar tier dev.
# La sección "Config. de Tiers" es exclusiva para dev.
# =============================================================================

# Permission names, groups, staff-only keys and perm_visible_keys() live in
# R/permisos.R; tiers, colours, invitable tiers and locked keys in
# R/tier_registry.R. This file only renders and saves them.

# ── Activity tab views registry (2026-09-03) ─────────────────────────────────
# The single source of truth for every switchable view inside the Actividad
# tab (see tiersServer's activity_section below, which is entirely generic
# over this list). To add a new structured audit view in a future stage
# (Bancos/Pasivos activity are next), append ONE entry here -- id (used as
# the reactiveVal value and the button's input-id suffix, so keep it a
# simple identifier), label/icon for the button, can_view(shared) -> logical
# for independent per-view permission gating, and ui(ns) -> the view's own
# UI. Module-file scope (not inside tiersServer) since every field here is a
# pure function reference or a static string, safe to build once rather than
# per-session; the function references below (auditLogViewerUI,
# .payment_audit_can_view, etc.) must already exist when this file is
# sourced, which app.R's source() order guarantees.
.ACTIVITY_VIEWS <- list(
  list(id = "actividad", label = "niveles.actividad.vista.actividad", icon = "clock-rotate-left",
       can_view = function(shared) TRUE,
       ui       = function(ns) auditLogViewerUI(ns("activity_viewer"))),
  list(id = "pagos", label = "niveles.actividad.vista.pagos", icon = "file-invoice-dollar",
       can_view = .payment_audit_can_view,
       ui       = function(ns) pagosAuditViewerUI(ns("pagos_viewer")))
)

.tier_color <- function(t) nivel_color(t)

# ── UI ────────────────────────────────────────────────────────────────────────

tiersUI <- function(id) {
  ns <- NS(id)

  div(
    class = "p-3 hd-scroll-pestana",   # T56: room at the end for "Notas del mes" (R/ui_components.R)
    style = "overflow-y: auto; max-height: calc(100vh - var(--hd-barra-alto) - 17px);",   # the bar's height (T51)

    # The table engine from the start (T28): every table of these tabs sits
    # in a renderUI of a tab not shown yet, and each sends its data when the
    # session starts. Loaded with the first table drawn instead, the engine
    # missed the other tabs' first messages and they stayed "Cargando…"
    # (found in the T28 screenshots: Principal opening Seguridad, then
    # Clientes). With it here, every message is kept until its table shows.
    hd_table_deps(),

    # Header
    div(
      class = "tiers-header",
      icon("users-gear", class = "fa-2x"),
      div(
        tags$h4(class = "mb-0 fw-bold", tr("niveles.encabezado.titulo")),
        tags$p(class = "mb-0 small opacity-75", tr("niveles.encabezado.subtitulo"))
      ),
      uiOutput(ns("header_badge"))
    ),

    # Stage 2 Part C: the tab bar is built dynamically server-side (see
    # tiersServer's output$main_tabs_ui) so Hopdesk-internal tabs can be
    # omitted entirely for a non-staff session — not rendered and then
    # locked, genuinely absent. See .tiers_all_panels()/tiers_visible_tab_keys().
    uiOutput(ns("main_tabs_ui"))
  )
}

# ?ir=<destino> of the address (the staff e-mails' link): the destino, or NULL.
# Only names known here; anything else is NULL.
TIERS_DESTINOS <- c("solicitudes")
# The theme a client approved from Usuarios starts with (Luis, F0 decision 3).
TEMA_CLIENTE_NUEVO <- "marca"
tiers_ir_a <- function(url_search) {
  ir <- tryCatch(shiny::parseQueryString(url_search %||% "")$ir, error = function(e) NULL)
  if (is.character(ir) && length(ir) == 1L && ir %in% TIERS_DESTINOS) ir else NULL
}

# All 9 Usuarios/Grupo sub-tabs, keyed by the same tab keys
# tiers_visible_tab_keys() (R/tiers_tab_config.R) filters on. tiersServer's
# output$main_tabs_ui picks which of these to actually include for a given
# session — this function itself applies no visibility logic.
.tiers_all_panels <- function(ns) {
  list(
    # ── Tab: Usuarios ──────────────────────────────────────────────────────
    usuarios = bslib::nav_panel(
      title = tagList(icon("users"), " ", tr("niveles.pestana.usuarios")),
      value = "usuarios",
      div(
        class = "mt-3",
        uiOutput(ns("sin_dev_ui")),   # Luis 2026-12-21: this client has no Dev
        fluidRow(
          column(
            width = 7,
            div(
              class = "card border-0 shadow-sm",
              div(
                class = "card-header bg-white py-2 d-flex align-items-center justify-content-between",
                tags$span(class = "fw-semibold", tagList(icon("users"), " ", tr("niveles.usuarios.cuentas"))),
                uiOutput(ns("new_user_btn_ui"))
              ),
              uiOutput(ns("cupo_ui")),   # the client's seats (cupo_cliente)
              # Create form (hidden by default)
              shinyjs::hidden(
                div(
                  id = ns("create_form_wrap"),
                  class = "card-body border-bottom",
                  style = "background:var(--hd-leg-superficie-2-f8f9ff);",
                  tags$h6(class = "fw-semibold mb-3", style = "color:var(--hd-primario);",
                          tagList(icon("user-plus"), " ", tr("niveles.cupo.boton.nueva"))),
                  fluidRow(
                    column(6,
                      textInput(ns("new_display_name"), tr("niveles.usuarios.alta.nombre"),
                                placeholder = tr("niveles.usuarios.alta.nombre_ej"))
                    ),
                    column(6,
                      textInput(ns("new_username"), tr("niveles.usuarios.alta.usuario"),
                                placeholder = "Ej: tesoreria")
                    )
                  ),
                  # T31: job title, required for every new account.
                  fluidRow(
                    column(6, textInput(ns("new_puesto"), tr("cuentas.usuarios.puesto"))),
                    # Correo del usuario (1): optional. Without one, the account's
                    # e-mails wait in its queue (R/correos_pendientes.R) until it
                    # registers one.
                    column(6, textInput(ns("new_email"), tr("cuentas.usuarios.correo_opcional")),
                           tags$small(class = "text-muted d-block", style = "margin-top:-10px;",
                                      tr("cuentas.usuarios.correo_opcional_ayuda")))
                  ),
                  fluidRow(
                    column(6, passwordInput(ns("new_password"),  tr("niveles.usuarios.alta.contrasena"))),
                    column(6, passwordInput(ns("new_password2"), tr("niveles.usuarios.confirmar_contrasena")))
                  ),
                  fluidRow(
                    column(6, uiOutput(ns("new_tier_ui"))),
                    column(6,
                      tags$div(style = "margin-top:26px;",
                        checkboxInput(ns("new_activo"), tr("niveles.usuarios.alta.activa"), value = TRUE))
                    )
                  ),
                  div(
                    class = "d-flex gap-2 mt-1",
                    actionButton(ns("btn_save_new_user"),
                                 tagList(icon("floppy-disk"), " ", tr("niveles.usuarios.alta.crear")),
                                 class = "btn btn-primary btn-sm"),
                    actionButton(ns("btn_cancel_new_user"), tr("comun.cancelar"),
                                 class = "btn btn-outline-secondary btn-sm")
                  )
                )
              ),
              div(class = "card-body p-0",
                  tiers_usuarios_ui(ns("usuarios")))
            )
          ),
          column(width = 5, uiOutput(ns("perm_editor_ui")))
        ),
        actualizador_ui(ns("actualizador")),   # Luis 2026-12-22 (R/actualizador.R)
        div(
          class = "alert alert-light border small mt-3",
          icon("circle-info", class = "text-primary"),
          tags$strong(" ", tr("niveles.usuarios.nota.titulo"), " "),
          HTML(tr("niveles.usuarios.nota.texto"))
        )
      )
    ),

    # ── Tab: Actividad ────────────────────────────────────────────────────
    actividad = bslib::nav_panel(
      title = tagList(icon("clock-rotate-left"), " ", tr("niveles.pestana.actividad")),
      value = "actividad",
      div(
        class = "mt-3",
        tags$h6(class = "fw-semibold mb-0",
                tagList(icon("clock-rotate-left"), " ", tr("niveles.actividad.titulo"))),
        uiOutput(ns("activity_section"))
      )
    ),

    # ── Tab: Seguridad (principal only) — hidden entirely from clients ────
    security = bslib::nav_panel(
      title = tagList(icon("shield-halved"), " ", tr("niveles.pestana.seguridad")),
      value = "security",
      uiOutput(ns("security_section"))
    ),

    # ── Tab: Clientes (principal / hopdesk) — hidden entirely from clients ─
    clients = bslib::nav_panel(
      title = tagList(icon("building-user"), " ", tr("niveles.pestana.clientes")),
      value = "clients",
      uiOutput(ns("clients_section"))
    ),

    # ── Tab: Invitaciones (can_manage_invites) — visible to dev too ───────
    invites = bslib::nav_panel(
      title = tagList(icon("envelope-open-text"), " ", tr("niveles.pestana.invitaciones")),
      value = "invites",
      uiOutput(ns("invites_section"))
    ),

    # ── Tab: Accesos de Salto — hidden entirely from clients ──────────────
    hop_perms = bslib::nav_panel(
      title = tagList(icon("key"), " ", tr("niveles.pestana.accesos")),
      value = "hop_perms",
      uiOutput(ns("hop_section"))
    ),

    # ── Tab: Notificaciones (principal / hopdesk) — hidden entirely from clients
    notifications = bslib::nav_panel(
      title = tagList(icon("bell"), " ", tr("niveles.pestana.notificaciones")),
      value = "notifications",
      uiOutput(ns("notifications_section"))
    ),

    # ── Tab: Bitácora Global — hidden entirely from clients ───────────────
    global_audit = bslib::nav_panel(
      title = tagList(icon("scroll"), " ", tr("niveles.pestana.bitacora")),
      value = "global_audit",
      uiOutput(ns("global_audit_section"))
    ),

    # ── Tab: Bitácora del asesor (can_read_asesor_bitacora) — staff only ──
    asesor_bitacora = bslib::nav_panel(
      title = tagList(icon("comments"), " ", tr("niveles.pestana.asesor_bitacora")),
      value = "asesor_bitacora",
      asesor_bitacora_visor_ui(ns("asesor_bitacora"))
    ),

    # ── Tab: Exportaciones del asesor (can_prepare_asesor_export) — staff only ──
    asesor_exportaciones = bslib::nav_panel(
      title = tagList(icon("file-signature"), " ", tr("niveles.pestana.asesor_exportaciones")),
      value = "asesor_exportaciones",
      asesor_exportaciones_ui(ns("asesor_exportaciones"))
    ),

    # ── Tab: Config. de Tiers (who sees Usuarios; editing: T167) ──────────
    tier_config = bslib::nav_panel(
      title = tagList(icon("sliders"), " ", tr("niveles.pestana.config")),
      value = "tier_config",
      uiOutput(ns("tier_config_section"))
    )
  )
}

# ── T124: "Otros correos" in the user editor ──────────────────────────────────
# One field per extra address, each with its ×, and "+ Agregar correo" (hidden
# at CORREOS_EXTRA_MAX). Adding and removing happen in the browser only; the
# list travels as ONE input, edit_emails_extra = JSON {u: <username>, v: [...]},
# and the server validates it whole (correos_validar()). `u` ties it to this
# user: a value left from editing someone else is never applied.
# Drawn without usuarios_cuentas.R (get0, the JSON read inline): tests that
# load this file by pieces open the editor too (test_t79_permisos_grupos,
# test_editor_permisos_abre). The save validates with correos_validar().
.tiers_correos_extra_ui <- function(ns, row) {
  ex <- row$emails_extra %||% NA_character_
  extras <- if (length(ex) != 1L || is.na(ex) || !nzchar(trimws(ex))) character() else
    tryCatch(as.character(unlist(jsonlite::fromJSON(ex))), error = function(e) character())
  extras <- extras[!is.na(extras) & nzchar(trimws(extras))]
  tope <- get0("CORREOS_EXTRA_MAX", ifnotfound = 4L)
  js <- "
(function () {
  if (window._t124Correos) return;
  window._t124Correos = true;
  function enviar(box) {
    var v = Array.from(box.querySelectorAll('.t124-lista .t124-correo')).map(function (i) { return i.value; });
    Shiny.setInputValue(box.dataset.input, JSON.stringify({ u: box.dataset.usuario, v: v }), { priority: 'event' });
  }
  function boton(box) {
    var n = box.querySelectorAll('.t124-lista .t124-fila').length;
    box.querySelector('.t124-agregar').hidden = n >= Number(box.dataset.max);
  }
  window.t124CorreosIniciar = function (id) {
    var box = document.getElementById(id);
    if (box && window.Shiny && Shiny.setInputValue) { boton(box); enviar(box); }
  };
  document.addEventListener('click', function (e) {
    var add = e.target.closest && e.target.closest('.t124-correos .t124-agregar');
    if (add) {
      var box = add.closest('.t124-correos');
      if (box.querySelectorAll('.t124-lista .t124-fila').length >= Number(box.dataset.max)) return;
      box.querySelector('.t124-lista').appendChild(box.querySelector('template.t124-molde').content.cloneNode(true));
      var ins = box.querySelectorAll('.t124-lista .t124-correo');
      ins[ins.length - 1].focus();
      boton(box); enviar(box);
      return;
    }
    var q = e.target.closest && e.target.closest('.t124-correos .t124-quitar');
    if (q) {
      var b2 = q.closest('.t124-correos');
      q.closest('.t124-fila').remove();
      boton(b2); enviar(b2);
    }
  });
  document.addEventListener('input', function (e) {
    var box = e.target.closest && e.target.closest('.t124-correos');
    if (box) enviar(box);
  });
})();"
  fila <- function(v) div(class = "input-group input-group-sm mb-1 t124-fila",
    tags$input(type = "email", class = "form-control t124-correo", value = v, maxlength = get0("CORREO_MAX", ifnotfound = 254L),
               `aria-label` = tr("cuentas.usuarios.correo_extra")),
    tags$button(type = "button", class = "btn btn-outline-secondary t124-quitar",
                title = tr("cuentas.usuarios.correo_quitar"), `aria-label` = tr("cuentas.usuarios.correo_quitar"),
                HTML("&times;")))
  div(class = "mb-2 t124-correos", id = ns("correos_extra"), `data-input` = ns("edit_emails_extra"),
      `data-max` = tope, `data-usuario` = row$username %||% "",
      tags$label(class = "form-label", tr("cuentas.usuarios.correos_extra")),
      div(class = "t124-lista", lapply(extras, fila)),
      tags$button(type = "button", class = "btn btn-sm btn-outline-secondary t124-agregar",
                  icon("plus"), " ", tr("cuentas.usuarios.correo_agregar")),
      tags$template(class = "t124-molde", fila("")),
      tags$small(class = "text-muted d-block mt-1", tr("cuentas.usuarios.correos_extra_ayuda")),
      # HTML(): tags$script would escape && (T106).
      tags$script(HTML(js)),
      tags$script(HTML(sprintf("window.t124CorreosIniciar && window.t124CorreosIniciar('%s');", ns("correos_extra")))))
}


# ── Permission editor panel ────────────────────────────────────────────────────

.tiers_perm_editor_ui <- function(ns, row, viewer_tier = "", registry = NULL,
                                  viewer_is_staff = FALSE, config = NULL, puede_guardar = TRUE,
                                  puede_dar = function(t) TRUE, huellas = NA_integer_) {
  tier <- row$tier %||% ""

  current_perms <- permisos_resueltos(tier, row$permisos %||% "{}", config)
  overrides     <- tryCatch(jsonlite::fromJSON(row$permisos %||% "{}"),
                            error = function(e) list())

  # puede_dar (Luis 2026-12-21): a staff tier only for who may give it here;
  # the row's own tier always stays, so the select never changes it unasked.
  asignables   <- Filter(function(a) identical(a, tier) || isTRUE(puede_dar(a)),
                         niveles_asignables(viewer_tier, viewer_is_staff))
  tier_choices <- setNames(asignables, vapply(asignables, nivel_nombre, character(1)))
  bloqueados   <- permisos_bloqueados(tier)
  tier_es_tope <- nivel_es_tope(tier)

  perm_fila <- function(k) {
    is_locked <- k %in% bloqueados
    is_override <- k %in% names(overrides)
    current_val <- if (is_locked) TRUE else isTRUE(current_perms[[k]])

    badge <- if (is_locked && tier_es_tope) {
      tags$span(class = "tiers-perm-override", style = "color:var(--hd-lila-fg);",
                icon("lock", class = "fa-xs"), " ", tr("permisos.insignia.obligatorio_principal"))
    } else if (is_locked) {
      tags$span(class = "tiers-perm-override", style = "color:var(--hd-exito-texto);",
                icon("lock", class = "fa-xs"), " ", tr("permisos.insignia.obligatorio"))
    } else if (is_override) {
      tags$span(class = "tiers-perm-override", tr("permisos.insignia.personalizado"))
    } else if (k %in% names(PERMISOS_DEDUCIDOS)) {
      # T138 F3: nobody set it here; it follows its source (the weekly email).
      tags$span(class = "tiers-perm-default", tr("permisos.insignia.deducido"))
    } else {
      tags$span(class = "tiers-perm-default", tr("permisos.insignia.por_nivel"))
    }

    tooltip_text <- if (is_locked && tier_es_tope)
      tr("permisos.insignia.bloqueado_principal")
    else
      NULL

    cb <- if (is_locked) {
      locked_cb <- tags$div(class = "form-check",
               tags$input(type = "checkbox", class = "form-check-input",
                          checked = NA, disabled = NA,
                          style = "cursor:not-allowed; opacity:.6;"))
      if (!is.null(tooltip_text))
        tags$span(title = tooltip_text, locked_cb)
      else
        locked_cb
    } else {
      # T79: shiny's input container is 300px wide with a bottom margin; that
      # pushed the name to the right and made each row ~56px. Auto width, no
      # margin: the name sits next to its box. Same id.
      htmltools::tagAppendAttributes(
        checkboxInput(ns(paste0("perm_", k)), label = NULL, value = current_val, width = "auto"),
        style = "margin-bottom:0;")
    }
    # The badge stays on one line ("Por nivel", not "Por / nivel").
    badge <- htmltools::tagAppendAttributes(badge, style = "white-space:nowrap;")

    div(class = "tiers-perm-row",
        div(class = "d-flex align-items-center gap-2 flex-grow-1",
            cb,
            tags$span(permiso_nombre(k),
                      class = if (is_locked) "small fw-semibold" else "small")),
        badge)
  }

  # T79: one block per permission group, with its title. Grouped AFTER
  # perm_visible_keys(): a client never sees an internal key, and a group left
  # empty (e.g. "interno" for a client) is not drawn. A key whose group is not
  # in PERMISOS_GRUPOS falls into "sin_grupo" ("Otros"), last: none disappears.
  claves   <- perm_visible_keys(viewer_is_staff)
  grupo_de <- vapply(claves, function(k) {
    g <- PERMISOS[[k]]$grupo %||% ""
    if (g %in% PERMISOS_GRUPOS) g else "sin_grupo"
  }, character(1))
  grupos_dibujados <- intersect(c(PERMISOS_GRUPOS, "sin_grupo"), grupo_de)
  # T79b: each group title has an id the "Ir a:" links jump to. Not "perm_*":
  # that prefix is the checkboxes' (the save reads input$perm_<key>).
  id_grupo <- function(g) ns(paste0("editor_permisos_grupo_", g))
  perm_rows <- lapply(grupos_dibujados, function(g) {
    tagList(
      div(class = "tiers-perm-grupo", `data-grupo` = g, id = id_grupo(g),
          style = paste("padding:6px 12px; font-size:.7rem; font-weight:700;",
                        "text-transform:uppercase; letter-spacing:.6px;",
                        "color:var(--hd-texto-2); background:var(--hd-superficie-2);",
                        "border-bottom:1px solid var(--hd-borde);"),
          tr(paste0("permisos.grupo.", g))),
      lapply(claves[grupo_de == g], perm_fila))
  })

  display_name <- row$display_name %||% row$username %||% tr("cuentas.usuarios.usuario")

  div(
    id = ns("editor_permisos_card"),   # T79: "editar" scrolls here
    class = "card border-0 shadow-sm",
    div(
      class = "card-header py-3",
      style = "background: linear-gradient(120deg,var(--hd-leg-oscuro-fondo-2-1a1a2e) 0%,var(--hd-leg-oscuro-fondo-16213e) 100%); color:var(--hd-texto-inverso); border-radius:8px 8px 0 0;",
      div(
        class = "d-flex align-items-center gap-3",
        div(class = "rounded-circle d-flex align-items-center justify-content-center flex-shrink-0",
            style = "width:42px; height:42px; background:color-mix(in srgb, var(--hd-texto-inverso) 15%, transparent); font-size:1.1rem;",
            icon("user-pen")),
        div(
          tags$p(class = "mb-0",
                 style = "font-size:.7rem; opacity:.65; text-transform:uppercase; letter-spacing:.8px;",
                 tr("niveles.usuarios.editor.editando")),
          tags$h5(class = "mb-0 fw-bold", style = "font-size:1.05rem;", display_name),
          div(class = "d-flex align-items-center gap-2 mt-1",
              tags$span(
                style = sprintf("font-size:.65rem; font-weight:700; letter-spacing:1px; text-transform:uppercase; background:%s; border:1px solid color-mix(in srgb, var(--hd-texto-inverso) 30%%, transparent); padding:2px 8px; border-radius:20px;",
                                nivel_fondo(.tier_color(tier))),
                nivel_nombre(tier)),
              tags$span(style = "font-size:.75rem; opacity:.6;",
                        paste0("@", row$username %||% "")))
        )
      )
    ),
    div(
      class = "card-body p-3",
      # T79b: the permissions sit below the user's data; one link per group
      # DRAWN above (so a client never gets "Internos", an empty group no link)
      # jumps straight to its title. Wraps onto more lines when narrow.
      div(class = "tiers-ir-grupos d-flex flex-wrap align-items-center justify-content-end small mb-1",
          style = "column-gap:.6rem; row-gap:.15rem;",
          tags$span(class = "text-muted", icon("arrow-down", class = "fa-xs"), " ", tr("permisos.ir_a")),
          lapply(grupos_dibujados, function(g)
            tags$a(href = "#", class = "tiers-ir-grupo", `data-grupo` = g,
                   style = "white-space:nowrap;",
                   onclick = sprintf(
                     "document.getElementById('%s')?.scrollIntoView({behavior:'smooth',block:'start'});return false;",
                     id_grupo(g)),
                   tr(paste0("permisos.grupo_corto.", g))))),
      tags$h6(class = "fw-semibold mb-2 small text-muted text-uppercase", tr("niveles.usuarios.editor.datos")),
      # T31: the user name is shown, not edited (no input: the server never
      # reads one). Job title and e-mail are edited here, next to the name.
      div(class = "mb-2",
          tags$label(class = "form-label", tr("cuentas.usuarios.usuario")),
          tags$div(class = "form-control-plaintext fw-semibold", row$username %||% ""),
          tags$small(class = "text-muted", tr("cuentas.usuarios.usuario_fijo"))),
      div(class = "mb-2",
          textInput(ns("edit_display_name"), tr("cuentas.usuarios.nombre"),
                    value = row$display_name %||% "", width = "100%")),
      div(class = "mb-2",
          textInput(ns("edit_puesto"), tr("cuentas.usuarios.puesto"),
                    value = if (is.na(row$puesto %||% NA)) "" else row$puesto, width = "100%")),
      div(class = "mb-2",
          textInput(ns("edit_email"), tr("cuentas.usuarios.correo_principal"),
                    value = if (is.na(row$email %||% NA)) "" else row$email, width = "100%")),
      .tiers_correos_extra_ui(ns, row),
      div(class = "mb-2",
          passwordInput(ns("edit_password"), tr("niveles.usuarios.editor.contrasena"),
                        value = "", width = "100%")),
      div(class = "mb-2",
          passwordInput(ns("edit_password2"), tr("niveles.usuarios.confirmar_contrasena"),
                        value = "", width = "100%")),
      # Passkeys (R/passkeys.R): how many devices sign in with this account's
      # fingerprint or Face ID, and «Quitar huellas» (all of them). NA: the
      # feature is off or the table could not be read -- nothing is shown.
      if (isTRUE(puede_guardar) && !is.na(huellas) && huellas > 0L)
        div(class = "mb-3 d-flex align-items-center gap-2 small",
            tags$span(class = "flex-grow-1", icon("fingerprint"), " ",
                      tr("niveles.usuarios.editor.huellas", n = as.character(huellas))),
            actionButton(ns("quitar_huellas"), tr("niveles.usuarios.editor.quitar_huellas"),
                         class = "btn btn-sm btn-outline-danger")),
      div(class = "mb-3",
          checkboxInput(ns("edit_activo"), tr("niveles.usuarios.editor.activo"), value = isTRUE(row$activo))),
      tags$hr(class = "my-2"),
      div(class = "mb-3",
          tags$label(tr("niveles.usuarios.nivel"), class = "form-label small fw-semibold mb-1"),
          selectInput(ns("edit_tier"), NULL,
                      choices = tier_choices, selected = tier, width = "100%")),
      tags$h6(id = ns("editor_permisos_seccion"),
              class = "fw-semibold mb-2 small text-muted text-uppercase", tr("niveles.usuarios.editor.permisos")),
      div(class = "border rounded", perm_rows),

      # ── Allowed clients (principal editing hopdesk/principal with can_jump_clients) ──
      # [[ ]]: permisos_resueltos() is a named logical vector; `$` on it throws.
      if (isTRUE(current_perms[["can_jump_clients"]]) &&
          nivel_es_tope(viewer_tier) &&
          !is.null(registry) && is.data.frame(registry) && nrow(registry)) {
        active_clients  <- registry[registry$status == "active", , drop = FALSE]
        client_choices  <- setNames(active_clients$client_id, active_clients$display_name)
        current_allowed <- tryCatch(
          jsonlite::fromJSON(row$allowed_clients %||% "[]"),
          error = function(e) character(0)
        )
        tagList(
          tags$hr(class = "my-2"),
          tags$h6(class = "fw-semibold mb-2 small text-muted text-uppercase",
                  tagList(icon("arrow-right-arrow-left"), " ", tr("niveles.usuarios.editor.contextos"))),
          checkboxGroupInput(
            ns("edit_allowed_clients"),
            label   = NULL,
            choices  = client_choices,
            selected = intersect(current_allowed, active_clients$client_id),
            inline  = TRUE
          )
        )
      },

      div(class = "mt-3 d-flex gap-2",
          # T167: only for who may save (can_edit_accounts); the server checks it again.
          if (isTRUE(puede_guardar))
            actionButton(ns("btn_save_perms"),
                         tagList(icon("floppy-disk"), " ", tr("niveles.usuarios.guardar_cambios")),
                         class = "btn btn-primary btn-sm"),
          actionButton(ns("btn_cancel_perms"), tr("comun.cancelar"),
                       class = "btn btn-outline-secondary btn-sm"))
    )
  )
}

# ── Tier config card (one per tier) ───────────────────────────────────────────

.tier_config_card_ui <- function(ns, tier_key, tier_label, defaults, locked = TRUE,
                                 viewer_is_staff = FALSE) {
  perm_rows <- lapply(perm_visible_keys(viewer_is_staff), function(k) {
    is_sys_locked <- k %in% permisos_bloqueados(tier_key)
    val           <- if (is_sys_locked) TRUE else isTRUE(defaults[[k]])
    # Disable when section is locked OR it's a system-locked permission
    is_disabled   <- locked || is_sys_locked

    cb <- if (is_disabled) {
      tags$div(class = "form-check",
               tags$input(type = "checkbox", class = "form-check-input",
                          checked = if (val) NA else NULL,
                          disabled = NA,
                          style = if (is_sys_locked) "cursor:not-allowed; opacity:.5;"
                                  else "opacity:.55;"))
    } else {
      checkboxInput(ns(paste0("cfg_", tier_key, "_", k)), label = NULL, value = val)
    }

    div(
      style = "display:flex; align-items:center; gap:6px; padding:5px 10px; border-bottom:1px solid var(--hd-leg-borde-f0f0f0);",
      cb,
      tags$span(permiso_nombre(k), style = "font-size:.82rem;"),
      if (is_sys_locked)
        tags$span(style = "color:var(--hd-exito); font-size:.65rem; margin-left:auto; white-space:nowrap;",
                  icon("lock", class = "fa-xs"))
    )
  })

  div(
    class = "card border-0 shadow-sm h-100",
    div(class = "card-header py-2 px-3",
        style = sprintf("background:%s; color:var(--hd-texto-inverso);", nivel_fondo(.tier_color(tier_key))),
        tags$span(class = "fw-bold small", tier_label)),
    div(class = "card-body p-0 tiers-cfg-body", div(perm_rows))
  )
}

# ── Helpers ───────────────────────────────────────────────────────────────────

# Returns the next account_code ("U0001", "U0002", ...) based on all existing
# accounts (including soft-deleted ones so codes are never reused).
.next_account_code <- function(all_u) {
  if (is.null(all_u) || !nrow(all_u) || !"account_code" %in% names(all_u))
    return("U0001")
  codes <- all_u$account_code
  nums  <- suppressWarnings(as.integer(sub("^U0*", "", codes[grepl("^U\\d+$", codes)])))
  nums  <- nums[!is.na(nums)]
  if (!length(nums)) return("U0001")
  sprintf("U%04d", max(nums) + 1L)
}

# ── Server ────────────────────────────────────────────────────────────────────

# Row of `usuarios` (the viewer's filtered list) whose username is `uname`,
# or NULL when that account is not there (or not visible to this viewer).
# Every action on an account looks it up this way, never by row position.
.fila_usuario <- function(usuarios, uname) {
  if (is.null(usuarios) || !nrow(usuarios) || length(uname) != 1 || is.na(uname)) return(NULL)
  i <- which(usuarios$username == as.character(uname))
  if (length(i) == 1) i else NULL
}

# ── Usuarios on the table engine (T28) ──────────────────────────────────────
# The viewer's list (usuarios_rv(): no deleted accounts, only the tiers it
# may see -- decided on the server) as rows, id = the username: the same key
# .fila_usuario() looks every action up by. The tier by its name; Estado
# "activo" only when activo is TRUE (an NA reads Inactivo, not "NA").
.usuarios_filas <- function(usuarios) {
  vacia <- data.frame(id = character(0), codigo = character(0), nombre = character(0), usuario = character(0),
                      puesto = character(0), nivel = character(0), estado = character(0), stringsAsFactors = FALSE)
  if (is.null(usuarios) || !is.data.frame(usuarios) || !nrow(usuarios)) return(vacia)
  u <- usuarios[!is.na(usuarios$username) & nzchar(usuarios$username) & !duplicated(usuarios$username), , drop = FALSE]
  if (!nrow(u)) return(vacia)
  data.frame(id = as.character(u$username),
             codigo = as.character(if ("account_code" %in% names(u)) u$account_code else NA_character_),
             nombre = as.character(u$display_name),
             # T31: who manages users sees name, user name and job title
             # (an old account's empty job title reads as an empty cell).
             usuario = as.character(u$username),
             puesto = as.character(if ("puesto" %in% names(u)) u$puesto else NA_character_),
             nivel = vapply(as.character(u$tier), function(t) if (is.na(t)) "" else nivel_nombre(t), character(1),
                            USE.NAMES = FALSE),
             estado = ifelse(u$activo %in% TRUE, "activo", "inactivo"), stringsAsFactors = FALSE)
}

tiers_usuarios_ui <- function(id) hd_table_ui(shiny::NS(id, "tabla"))

# The table only: what ✎ and ✕ do (the permissions editor; the delete modal
# with the last-live-Dev lock) stays in tiersServer. usuarios(): the
# viewer's list; con_codigo(): staff sees the "#" column. editar() /
# eliminar(): list(id = username, nonce) for ✎ (or a double click) / ✕ --
# NULL (never req(): see tiers_solicitudes_server) for any other action or
# without permitido(). ✕ skips the bar's confirmation (sin_confirmar): the
# module's own modal says more (the lock, the protected tier).
tiers_usuarios_server <- function(id, usuarios, con_codigo, permitido) {
  moduleServer(id, function(input, output, session) {
    # permitido() first: usuarios_rv() answers from the session's local copy
    # (.usuarios_local) before it checks req_authorized(), so the list alone
    # is no gate (integrator's review of 8b9355d).
    datos <- reactive({
      if (!isTRUE(permitido())) return(NULL)
      .usuarios_filas(usuarios())
    })
    columnas <- reactive(c(
      if (isTRUE(con_codigo())) list(col_texto("codigo", "niveles.tablas.usuarios.codigo", ancho = 70)),
      list(col_texto("nombre", "niveles.tablas.usuarios.nombre"),
           col_texto("usuario", "niveles.tablas.usuarios.usuario"),
           col_texto("puesto", "niveles.tablas.usuarios.puesto"),
           col_texto("nivel", "niveles.tablas.usuarios.nivel"),
           col_insignia("estado", "niveles.tablas.usuarios.estado", mapa = list(
             activo   = list(texto = "niveles.tablas.usuarios.activo", tono = "exito"),
             inactivo = list(texto = "niveles.tablas.usuarios.inactivo", tono = "neutro"))))))
    t <- hd_table_server("tabla", tabla = "usuarios", datos = datos, columnas = columnas,
      acciones_fila = c("editar", "eliminar"), sin_confirmar = "eliminar",
      filtros = list(list(campo = "nivel"), list(campo = "estado")),
      vacio = "niveles.tablas.usuarios.vacio")
    accion <- function(nombres) reactive({
      a <- t$accion()
      if (is.null(a) || !a$accion %in% nombres || !isTRUE(permitido()) || !length(a$ids)) return(NULL)
      list(id = a$ids[1], nonce = a$nonce)
    })
    list(datos = datos, editar = accion(c("editar", "detalle")), eliminar = accion("eliminar"))
  })
}

# ── Cuentas bloqueadas on the table engine (T28) ─────────────────────────────
# One row per locked account; its id is the lower-case username, the same key
# the unlock removes (all its spellings), so the action names the account,
# never a row position. No lock list (NULL) or an empty one: 0 rows.
.bloqueadas_filas <- function(lock_df) {
  vacia <- data.frame(id = character(0), usuario = character(0), bloqueado_el = as.POSIXct(character(0)),
                      por = character(0), motivo = character(0), stringsAsFactors = FALSE)
  if (is.null(lock_df) || !is.data.frame(lock_df) || !nrow(lock_df)) return(vacia)
  id <- tolower(trimws(as.character(lock_df$username)))
  quedan <- !is.na(id) & nzchar(id) & !duplicated(id)
  lock_df <- lock_df[quedan, , drop = FALSE]
  data.frame(id = id[quedan], usuario = as.character(lock_df$username),
             bloqueado_el = as.POSIXct(lock_df$locked_at), por = as.character(lock_df$locked_by),
             motivo = as.character(lock_df$reason), stringsAsFactors = FALSE)
}

# T162: the accounts waiting after failed sign-ins (login_esperas_vigentes(),
# R/login_intentos.R), as rows of the same table. id "intentos:<user>", so
# it never collides with an emergency lock of the same name; "Bloqueado el"
# is the last failure, the reason says until when (in the browser's zone,
# the zone written: CM27, every time shown carries its zone).
.bloqueadas_esperas <- function(esperas, zona = "UTC") {
  vacia <- .bloqueadas_filas(NULL)
  if (is.null(esperas) || !is.data.frame(esperas) || !nrow(esperas)) return(vacia)
  hasta <- format(esperas$bloqueado_hasta, "%H:%M %Z", tz = zona)
  data.frame(id = paste0("intentos:", esperas$usuario), usuario = esperas$usuario,
             bloqueado_el = as.POSIXct(esperas$ultimo_fallo),
             por = rep(tr("niveles.tablas.bloqueadas.por_sistema"), nrow(esperas)),
             motivo = vapply(hasta, function(h) tr("niveles.tablas.bloqueadas.motivo_intentos", hora = h), character(1), USE.NAMES = FALSE),
             stringsAsFactors = FALSE)
}

tiers_bloqueadas_ui <- function(id) hd_table_ui(shiny::NS(id, "tabla"))

# The table and its 🔓. permitido(): Principal (checked here, on the server:
# without it the table gets no rows and an unlock that arrives anyway does
# nothing). refresh / actividad: the tab's reactiveVals, bumped as before.
# Returns list(datos) for the tests.
tiers_bloqueadas_server <- function(id, shared, permitido, refresh, actividad) {
  moduleServer(id, function(input, output, session) {
    datos <- reactive({
      if (!isTRUE(permitido())) return(NULL)
      refresh()
      filas <- .bloqueadas_filas(read_emergency_lock())   # a failed read is the table's notice, never "no locks"
      # T162: plus the sign-in waits of real accounts, as the sign-in finds
      # them (T166b: hd-admin's accounts and the index's active names, the
      # index being the sign-in's router; never every client folder). Strict too.
      esperas <- get0("login_esperas_vigentes", mode = "function")
      if (is.null(esperas)) return(filas)
      zona <- tryCatch(zona_navegador(), error = function(e) "UTC")
      rbind(filas, .bloqueadas_esperas(esperas(auth_nombres_entrada()), zona))
    })
    t <- hd_table_server("tabla", tabla = "cuentas_bloqueadas", datos = datos,
      columnas = list(col_texto("usuario", "niveles.tablas.bloqueadas.usuario"),
                      col_fecha_hora("bloqueado_el", "niveles.tablas.bloqueadas.bloqueado_el"),
                      col_texto("por", "niveles.tablas.bloqueadas.por"),
                      col_texto("motivo", "niveles.tablas.bloqueadas.motivo")),
      acciones_fila = "desbloquear",
      vacio = list(texto = "niveles.tablas.bloqueadas.vacio", tono = "exito"))

    observeEvent(t$accion(), {
      a <- t$accion()
      req(identical(a$accion, "desbloquear"), isTRUE(permitido()))
      username <- tolower(trimws(a$ids[1] %||% ""))
      req(nzchar(username))
      # Removing a lock gives the access back: 12 h, fingerprint again (R/sesion_pase.R).
      # The table's row action is the input "tabla-accion": it is fired again as it came.
      if (!credencial_fresca(session, "desbloquear_cuenta", "tabla-accion")) return()
      current_viewer <- shared$current_user() %||% "unknown"
      # T162: a sign-in wait row: its counter row goes (never the lock list).
      if (startsWith(username, "intentos:")) {
        quien <- sub("^intentos:", "", username)
        req(nzchar(quien))
        tryCatch({
          login_desbloquear(quien)
          refresh(refresh() + 1L)
          showNotification(tr("niveles.bloqueadas.aviso.desbloqueada", usuario = quien),
                           type = "message", duration = 4)
          log_action(user        = shared$current_user(),
                     module      = "seguridad",
                     action      = "emergency_unlock",
                     description = paste0("Sign-in wait (failed attempts) removed from '", quien, "' by ", current_viewer),
                     target_id   = quien,
                     s3_key      = "hd-admin/login_intentos.rds",
                     client_id             = "hd-admin",
                     viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL))
          actividad(actividad() + 1L)
        }, error = function(e) {
          showNotification(tr("niveles.bloqueadas.aviso.error_desbloquear", error = e$message), type = "error")
        })
        return(invisible(NULL))
      }
      # Multifirma: a client's account whose client protects the unlock --
      # the principal tier proposes it there, and that client's signers sign.
      dueno <- tryCatch(list(v = multifirma_cliente_de_cuenta(username)), error = function(e) NULL)
      if (is.null(dueno)) {
        showNotification(tr("tablas.ajustes.multifirma.lectura_fallida"), type = "warning", duration = 6)
        return(invisible(NULL))
      }
      if (!is.null(dueno$v)) {
        g <- multifirma_gancho(shared, "desbloqueo", username, list(usuario = username), cid = dueno$v, staff = TRUE)
        if (identical(g, "propuesta")) refresh(refresh() + 1L)
        if (!identical(g, "libre")) return(invisible(NULL))
      }
      tryCatch({
        # On S3's current list (CM13): only this user's lock is removed.
        modificar_emergency_lock(function(l) l[tolower(l$username) != username, , drop = FALSE])
        refresh(refresh() + 1L)
        showNotification(tr("niveles.bloqueadas.aviso.desbloqueada", usuario = username),
                         type = "message", duration = 4)
        log_action(user        = shared$current_user(),
                   module      = "seguridad",
                   action      = "emergency_unlock",
                   description = paste0("Lock removed from '", username, "' by ", current_viewer),
                   target_id   = username,
                   s3_key      = "hd-admin/emergency_lock.rds",
                   client_id             = "hd-admin",
                   viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL))
        actividad(actividad() + 1L)
      }, error = function(e) {
        showNotification(tr("niveles.bloqueadas.aviso.error_desbloquear", error = e$message), type = "error")
      })
    }, ignoreInit = TRUE)

    list(datos = datos)
  })
}

# ── Solicitudes pendientes (client requests) on the table engine (T28) ──────
# The pending requests only, newest last as stored; id = the request's id.
.solicitudes_filas <- function(reqs) {
  vacia <- data.frame(id = character(0), propuesto = character(0), nombre = character(0),
                      solicitado_por = character(0), fecha = as.POSIXct(character(0)),
                      limite = integer(0), stringsAsFactors = FALSE)
  if (is.null(reqs) || !is.data.frame(reqs) || !nrow(reqs)) return(vacia)
  p <- reqs[!is.na(reqs$status) & reqs$status == "pending" & !is.na(reqs$id) & nzchar(reqs$id), , drop = FALSE]
  p <- p[!duplicated(p$id), , drop = FALSE]
  if (!nrow(p)) return(vacia)
  data.frame(id = as.character(p$id), propuesto = as.character(p$client_id_proposed),
             nombre = as.character(p$display_name), solicitado_por = as.character(p$requested_by),
             fecha = as.POSIXct(as.character(p$requested_at), tz = "America/Mexico_City"),
             limite = suppressWarnings(as.integer(p$max_users)), stringsAsFactors = FALSE)
}

tiers_solicitudes_ui <- function(id) hd_table_ui(shiny::NS(id, "tabla"))

# The table only; what a row opens (the review modal, which approves or
# rejects) stays in tiersServer. revisar(): list(id, nonce) each time ℹ or a
# double click names a request -- only for permitido() (Principal), checked
# here on the server; otherwise the table has no rows and nothing is named.
tiers_solicitudes_server <- function(id, permitido, refresh) {
  moduleServer(id, function(input, output, session) {
    datos <- reactive({
      if (!isTRUE(permitido())) return(NULL)
      refresh()
      # The strict reader (read_client_requests() turns a failed read into
      # "no requests"): a failure is the table's notice (P7).
      .solicitudes_filas(leer_hd_admin("client_requests.rds", .schema_client_requests))
    })
    t <- hd_table_server("tabla", tabla = "solicitudes", datos = datos,
      columnas = list(col_texto("propuesto", "niveles.tablas.solicitudes.propuesto"),
                      col_texto("nombre", "niveles.tablas.solicitudes.nombre"),
                      col_texto("solicitado_por", "niveles.tablas.solicitudes.solicitado_por"),
                      col_fecha_hora("fecha", "niveles.tablas.solicitudes.fecha"),
                      col_numero("limite", "niveles.tablas.solicitudes.limite")),
      acciones_fila = "detalle",
      vacio = "niveles.tablas.solicitudes.vacio")
    # NULL, never req(), when nothing is named: an observeEvent(..., ignoreInit
    # = TRUE) on a reactive that fails at start-up drops the first real click
    # (Shiny only marks it initialized once it gives a value; integrator, T28).
    revisar <- reactive({
      a <- t$accion()
      if (is.null(a) || !identical(a$accion, "detalle") || !isTRUE(permitido()) || !length(a$ids)) return(NULL)
      list(id = a$ids[1], nonce = a$nonce)
    })
    list(datos = datos, revisar = revisar)
  })
}

# ── Cola de correos (hd-admin's email queue) on the table engine (T28) ──────
# What is still to go out: pending and failed emails, id = the queue's id.
.cola_filas <- function(q) {
  vacia <- data.frame(id = character(0), para = character(0), asunto = character(0),
                      estado = character(0), intentos = integer(0), stringsAsFactors = FALSE)
  if (is.null(q) || !is.data.frame(q) || !nrow(q)) return(vacia)
  q <- q[!is.na(q$status) & q$status %in% c("pending", "failed") & !is.na(q$id) & nzchar(q$id), , drop = FALSE]
  q <- q[!duplicated(q$id), , drop = FALSE]
  if (!nrow(q)) return(vacia)
  data.frame(id = as.character(q$id), para = as.character(q$to), asunto = as.character(q$subject),
             estado = as.character(q$status), intentos = suppressWarnings(as.integer(q$attempts)),
             stringsAsFactors = FALSE)
}

tiers_cola_ui <- function(id) hd_table_ui(shiny::NS(id, "tabla"))

# The table only; sending again stays in tiersServer. reintentar():
# list(id, nonce) for ↻ on a row; reintentar_todo(): the bar's "Reintentar
# todo" (the whole queue, as before). Both only for permitido() (HopDesk
# staff: the queue is global, every client's mail), checked here on the
# server; otherwise the table has no rows and nothing is retried.
tiers_cola_server <- function(id, permitido, refresh) {
  moduleServer(id, function(input, output, session) {
    datos <- reactive({
      if (!isTRUE(permitido())) return(NULL)
      refresh()
      .cola_filas(read_email_queue())   # strict: a failed read is the table's notice (P7)
    })
    t <- hd_table_server("tabla", tabla = "cola_correos", datos = datos, piezas = c("acc_fila", "barra_acc"),
      columnas = list(col_texto("para", "niveles.tablas.cola.para"),
                      col_texto("asunto", "niveles.tablas.cola.asunto"),
                      col_insignia("estado", "niveles.tablas.cola.estado", mapa = list(
                        pending = list(texto = "niveles.tablas.cola.pendiente", tono = "aviso"),
                        failed  = list(texto = "niveles.tablas.cola.fallido", tono = "peligro"))),
                      col_numero("intentos", "niveles.tablas.cola.intentos")),
      acciones_fila = "reintentar",
      acciones_barra = list(list(accion = "reintentar_todo", texto = "niveles.tablas.cola.reintentar_todo",
                                 sin_seleccion = TRUE)),
      vacio = list(texto = "niveles.tablas.cola.vacio", tono = "exito"))
    # NULL, never req(), when it isn't this action (see revisar() above: a
    # req() at start-up makes ignoreInit drop the first real click).
    accion <- function(nombre) reactive({
      a <- t$accion()
      if (is.null(a) || !identical(a$accion, nombre) || !isTRUE(permitido())) return(NULL)
      list(id = a$ids[1] %||% NA_character_, nonce = a$nonce)
    })
    list(datos = datos, reintentar = accion("reintentar"), reintentar_todo = accion("reintentar_todo"))
  })
}

# ── Invitaciones pendientes on the table engine (T28) ───────────────────────
# pending_invites.rds is ONE global file in hd-admin/ with a client_id per
# row. Staff sees every client's (its job is onboarding clients); anyone else
# only its own client's -- a row with no client_id goes to nobody. Done here,
# on the server: the browser never gets another client's emails. id = the
# invite's token (what the ✕ button already carried); the client shows by
# its name and the tier by its name.
.invitaciones_filas <- function(invites, registry, staff, own_client, ahora = Sys.time()) {
  vacia <- data.frame(id = character(0), email = character(0), nombre = character(0), cliente = character(0),
                      nivel = character(0), expira = as.Date(character(0)), stringsAsFactors = FALSE)
  if (is.null(invites) || !is.data.frame(invites) || !nrow(invites)) return(vacia)
  p <- invites[!is.na(invites$status) & invites$status == "pending" & !is.na(invites$token) &
                 nzchar(invites$token), , drop = FALSE]
  if (!isTRUE(staff))
    p <- p[!is.na(p$client_id) & p$client_id %in% own_client, , drop = FALSE]   # own_client NA/NULL: none
  p <- p[!duplicated(p$token), , drop = FALSE]
  # T57: past its expiry an invitation is no longer pending -- its link is
  # refused -- even if nobody opened it to mark it "expired". The link's own
  # rule (invitacion_vencida); an unreadable date (NA) stays, to be revoked.
  p <- p[!(invitacion_vencida(p$expires_at, ahora) %in% TRUE), , drop = FALSE]
  if (!nrow(p)) return(vacia)
  etiqueta <- function(cid) {
    nm <- if (is.data.frame(registry) && nrow(registry)) registry$display_name[match(cid, registry$client_id)] else NA
    ifelse(is.na(nm) | !nzchar(nm), cid, nm)
  }
  data.frame(id = as.character(p$token), email = as.character(p$email), nombre = as.character(p$display_name),
             cliente = etiqueta(as.character(p$client_id)),
             nivel = vapply(as.character(p$tier), function(t) if (is.na(t)) "" else nivel_nombre(t), character(1),
                            USE.NAMES = FALSE),
             expira = as.Date(substr(as.character(p$expires_at), 1, 10)), stringsAsFactors = FALSE)
}

tiers_invitaciones_ui <- function(id) hd_table_ui(shiny::NS(id, "tabla"))

# ── Where a new invitation goes (T58) ───────────────────────────────────────
# The one place that decides it, for the form and for Enviar: the client
# being viewed (current_client_id()), for staff too -- to invite another
# client's team, staff enters that client first. Its name and logo are the
# group's (Ajustes › Empresas, group_config.rds of that client; without a
# name, the registry's, then the id). en_casa: staff at home (hd-admin),
# where nobody is invited (Coordinador): the button is off and Enviar refuses.
.inv_destino <- function(client_id, registry = NULL, group_config = NULL) {
  cid <- tolower(trimws(as.character(client_id %||% "")))
  if (length(cid) != 1L || is.na(cid)) cid <- ""
  nombre <- trimws(as.character(group_config$group_name %||% ""))
  if (length(nombre) != 1L || is.na(nombre) || !nzchar(nombre)) {
    nombre <- if (is.data.frame(registry) && nrow(registry) && nzchar(cid))
      registry$display_name[match(cid, registry$client_id)] else NA_character_
    if (is.na(nombre) || !nzchar(nombre)) nombre <- cid
  }
  list(client_id = cid, nombre = nombre, logo_raw = group_config$logo_raw,
       logo_ext = group_config$logo_ext %||% "png", en_casa = identical(cid, .HD_ADMIN_CID))
}

# "Empresa: <name> <logo>", read-only, in place of the old "Cliente destino".
.inv_destino_ui <- function(d) {
  div(class = "mb-3",
      tags$label(class = "form-label", tr("niveles.invitaciones.empresa")),
      div(class = "d-flex align-items-center gap-2 inv-destino",
          tags$span(class = "fw-semibold", d$nombre),   # text: escaped by htmltools
          logo_grupo_img(d$logo_raw, d$logo_ext, alto = 24)),
      if (isTRUE(d$en_casa)) tags$div(class = "form-text text-warning", tr("niveles.invitaciones.entra_a_cliente")))
}

# ── Clientes registrados on the table engine (T28) ──────────────────────────
# Each client's last activity: the newest ts of its active audit chunk
# (app_audit.rds only, never the historical ones), NA without one. Read as
# before -- one object per client, on each refresh.
.clientes_ultima_actividad <- function(cids) {
  vapply(as.character(cids), function(cid) tryCatch({
    df <- suppressMessages(suppressWarnings(
      aws.s3::s3readRDS(object = paste0(cid, "/app_audit.rds"), bucket = .s3_bucket())))
    if (is.data.frame(df) && nrow(df) && "ts" %in% names(df)) {
      ts <- suppressWarnings(as.POSIXct(df$ts)); ts <- ts[!is.na(ts)]
      if (length(ts)) as.numeric(max(ts)) else NA_real_
    } else NA_real_
  }, error = function(e) NA_real_), numeric(1), USE.NAMES = FALSE)
}

# One row per registered client, id = client_id. cupo: "lleno" with no seat
# left, "quedan_<n>" with n = 1..CUPO_POCOS seats left (the old red /
# yellow row, which said "⚠ N restantes"), "" otherwise (T28 P3: a badge,
# not a tinted row; the number stays, coordinator's review of 209dc08).
# ultima: .clientes_ultima_actividad().
.CUPO_POCOS <- 2L
.clientes_filas <- function(registry, ultima = NULL) {
  vacia <- data.frame(id = character(0), nombre = character(0), cupo = character(0), usuarios = character(0),
                      contacto = character(0), ultima = as.POSIXct(character(0)), estado = character(0),
                      stringsAsFactors = FALSE)
  if (is.null(registry) || !is.data.frame(registry) || !nrow(registry)) return(vacia)
  r <- registry[!is.na(registry$client_id) & nzchar(registry$client_id) & !duplicated(registry$client_id), , drop = FALSE]
  if (!nrow(r)) return(vacia)
  maxu <- suppressWarnings(as.integer(r$max_users)); cur <- suppressWarnings(as.integer(r$current_users))
  resta <- maxu - cur
  if (is.null(ultima)) ultima <- rep(NA_real_, nrow(r))
  data.frame(id = as.character(r$client_id), nombre = as.character(r$display_name),
             cupo = ifelse(is.na(resta), "", ifelse(resta <= 0, "lleno",
                           ifelse(resta <= .CUPO_POCOS, paste0("quedan_", resta), ""))),
             usuarios = sprintf("%s / %s", ifelse(is.na(cur), "?", cur), ifelse(is.na(maxu), "?", maxu)),
             contacto = as.character(r$contact_email),
             ultima = as.POSIXct(as.numeric(ultima), origin = "1970-01-01"),
             estado = ifelse(r$status %in% "active", "active", "archived"), stringsAsFactors = FALSE)
}

tiers_clientes_ui <- function(id) hd_table_ui(shiny::NS(id, "tabla"))

# The table only; editing a client and its contacts stay in tiersServer.
# editar() / contactos(): list(id = client_id, nonce) for ✎ / 📇 -- NULL
# (never req(): see tiers_solicitudes_server) for anyone permitido() doesn't
# allow (HopDesk, Principal) or for any other action.
tiers_clientes_server <- function(id, permitido, refresh) {
  moduleServer(id, function(input, output, session) {
    datos <- reactive({
      if (!isTRUE(permitido())) return(NULL)
      refresh()
      registry <- leer_hd_admin("client_registry.rds", .schema_client_registry)   # strict (P7)
      .clientes_filas(registry, .clientes_ultima_actividad(registry$client_id))
    })
    t <- hd_table_server("tabla", tabla = "clientes", datos = datos,
      columnas = list(col_texto("id", "niveles.tablas.clientes.id"),
                      col_texto("nombre", "niveles.tablas.clientes.nombre"),
                      col_insignia("cupo", "niveles.tablas.clientes.cupo", mapa = c(
                        list(lleno = list(texto = "niveles.tablas.clientes.lleno", tono = "peligro")),
                        # "Quedan 1" / "Quedan 2": the number in the text,
                        # built here in the session's language.
                        stats::setNames(lapply(seq_len(.CUPO_POCOS), function(n)
                          list(texto = tr("niveles.tablas.clientes.quedan", n = n), tono = "aviso")),
                          paste0("quedan_", seq_len(.CUPO_POCOS))))),
                      col_texto("usuarios", "niveles.tablas.clientes.usuarios"),
                      col_texto("contacto", "niveles.tablas.clientes.contacto"),
                      col_fecha_hora("ultima", "niveles.tablas.clientes.ultima"),
                      col_insignia("estado", "niveles.tablas.clientes.estado", mapa = list(
                        active   = list(texto = "niveles.tablas.clientes.activo", tono = "exito"),
                        archived = list(texto = "niveles.tablas.clientes.archivado", tono = "neutro")))),
      acciones_fila = c("editar", "contactos"),
      vacio = "niveles.tablas.clientes.vacio")
    accion <- function(nombre) reactive({
      a <- t$accion()
      if (is.null(a) || !identical(a$accion, nombre) || !isTRUE(permitido()) || !length(a$ids)) return(NULL)
      list(id = a$ids[1], nonce = a$nonce)
    })
    list(datos = datos, editar = accion("editar"), contactos = accion("contactos"))
  })
}

# ── Accesos de salto activos on the table engine (T28) ──────────────────────
# What is left of each access, in words (what the old .fmt_remaining() said,
# now from the dictionary): no expiry, expired, minutes, hours and minutes,
# or days.
.accesos_quedan <- function(expira, ahora = Sys.time()) {
  secs <- as.numeric(difftime(expira, ahora, units = "secs"))
  vapply(seq_along(secs), function(i) {
    s <- secs[i]
    if (is.na(expira[i])) return(tr("niveles.tablas.accesos.sin_expiracion"))
    if (!is.finite(s) || s <= 0) return(tr("niveles.tablas.accesos.expirado"))
    if (s < 3600) return(gsub("{n}", round(s / 60), tr("niveles.tablas.accesos.min"), fixed = TRUE))
    if (s < 86400)
      return(gsub("{m}", sprintf("%02.0f", floor((s %% 3600) / 60)),
                  gsub("{h}", floor(s / 3600), tr("niveles.tablas.accesos.horas"), fixed = TRUE), fixed = TRUE))
    gsub("{n}", floor(s / 86400), tr("niveles.tablas.accesos.dias"), fixed = TRUE)
  }, character(1))
}

# The active accesses (not revoked, not expired), id = the grant's id.
# Principal sees everyone's; any other staff only its own (grantee == me),
# decided here on the server. asesor: the temporary accesses to «Bitácora
# del asesor» (R/asesor_accesos.R, their own table), listed after the visits
# with id "asesor:<id>" and tipo "bitacora"; one of those always expires (a
# row without an expiry is not live).
.accesos_filas <- function(grants, registry, principal, me, ahora = Sys.time(), asesor = NULL) {
  vacia <- data.frame(id = character(0), tipo = character(0), usuario = character(0), cliente = character(0),
                      quedan = character(0), expira = as.POSIXct(character(0)), stringsAsFactors = FALSE)
  activas <- function(g, tipo, prefijo, sin_vencimiento) {
    if (is.null(g) || !is.data.frame(g) || !nrow(g)) return(NULL)
    expira <- as.POSIXct(g$expires_at)
    vive <- if (sin_vencimiento) is.na(expira) | expira > ahora else !is.na(expira) & expira > ahora
    g <- g[!(g$revoked %in% TRUE) & vive & !is.na(g$id) & nzchar(g$id), , drop = FALSE]
    if (!isTRUE(principal)) g <- g[!is.na(g$grantee) & g$grantee %in% me, , drop = FALSE]
    g <- g[!duplicated(g$id), , drop = FALSE]
    if (!nrow(g)) return(NULL)
    nm <- if (is.data.frame(registry) && nrow(registry)) registry$display_name[match(g$client_id, registry$client_id)] else NA
    exp_g <- as.POSIXct(g$expires_at)
    data.frame(id = paste0(prefijo, as.character(g$id)), tipo = tipo, usuario = as.character(g$grantee),
               cliente = ifelse(is.na(nm) | !nzchar(nm), as.character(g$client_id), nm),
               quedan = .accesos_quedan(exp_g, ahora), expira = exp_g, stringsAsFactors = FALSE)
  }
  filas <- rbind(vacia, activas(grants, "visita", "", TRUE), activas(asesor, "bitacora", "asesor:", FALSE))
  rownames(filas) <- NULL
  filas
}

# The staff accounts an access can be given to (the direct grant, the
# advisor's log): not deleted, a staff tier from IT up, never the top one.
.hop_staff_opciones <- function(all_staff) {
  if (is.null(all_staff) || !nrow(all_staff)) return(character(0))
  cands <- all_staff[
    (is.na(all_staff$deleted) | all_staff$deleted != TRUE) &
    !is.na(all_staff$tier) &
      all_staff$tier %in% Filter(function(t) !nivel_es_tope(t) && nivel_al_menos(t, nivel_ti()),
                                 niveles_todos()),
    , drop = FALSE]
  if (nrow(cands)) setNames(cands$username, cands$display_name %||% cands$username) else character(0)
}

tiers_accesos_ui <- function(id) hd_table_ui(shiny::NS(id, "tabla"))

# permitido(): HopDesk staff (the tab). principal(): sees everyone's, with
# the Usuario column; anyone else only its own. me(): the viewer's user.
# puede_revocar(): who gets ⊘ (Principal with can_manage_hopdesk_perms);
# for anyone else the button is hidden and revocar() stays NULL.
# accesos_asesor: the strict reader of the advisor log's accesses
# (asesor_accesos_leer); given, they are listed too, with a Tipo column.
tiers_accesos_server <- function(id, permitido, principal, me, puede_revocar, refresh, accesos_asesor = NULL) {
  moduleServer(id, function(input, output, session) {
    datos <- reactive({
      if (!isTRUE(permitido())) return(NULL)
      refresh()
      registry <- tryCatch(read_client_registry(), error = function(e) .schema_client_registry())   # names only
      .accesos_filas(leer_hd_admin("hop_grants.rds", .schema_hop_grants),   # strict (P7)
                     registry, principal = isTRUE(principal()), me = me(),
                     asesor = if (is.function(accesos_asesor)) accesos_asesor())   # strict too
    })
    columnas <- reactive(c(
      if (is.function(accesos_asesor)) list(col_insignia("tipo", "niveles.tablas.accesos.tipo", mapa = list(
        visita   = list(texto = "niveles.tablas.accesos.tipo_visita", tono = "neutro"),
        bitacora = list(texto = "niveles.tablas.accesos.tipo_bitacora", tono = "aviso")))),
      if (isTRUE(principal())) list(col_texto("usuario", "niveles.tablas.accesos.usuario")),
      list(col_texto("cliente", "niveles.tablas.accesos.cliente"),
           col_texto("quedan", "niveles.tablas.accesos.quedan"),
           col_fecha_hora("expira", "niveles.tablas.accesos.expira"))))
    t <- hd_table_server("tabla", tabla = "accesos_salto", datos = datos, columnas = columnas,
      acciones_fila = "revocar",
      acciones_ocultas = reactive(if (isTRUE(puede_revocar())) character(0) else "revocar"),
      vacio = "niveles.tablas.accesos.vacio")
    revocar <- reactive({
      a <- t$accion()
      if (is.null(a) || !identical(a$accion, "revocar") || !isTRUE(puede_revocar()) || !length(a$ids)) return(NULL)
      list(id = a$ids[1], nonce = a$nonce)
    })
    list(datos = datos, revocar = revocar)
  })
}

# ── Contactos activos (one client's, in its modal) on the table engine (T28) ─
.contactos_filas <- function(contacts) {
  vacia <- data.frame(id = character(0), nombre = character(0), email = character(0), cargo = character(0),
                      alertas = character(0), stringsAsFactors = FALSE)
  if (is.null(contacts) || !is.data.frame(contacts) || !nrow(contacts)) return(vacia)
  a <- contacts[contacts$active %in% TRUE & !is.na(contacts$id) & nzchar(contacts$id) & !duplicated(contacts$id), ,
                drop = FALSE]
  if (!nrow(a)) return(vacia)
  data.frame(id = as.character(a$id), nombre = as.character(a$name), email = as.character(a$email),
             cargo = as.character(a$role), alertas = ifelse(a$receives_limit_alerts %in% TRUE, "si", ""),
             stringsAsFactors = FALSE)
}

tiers_contactos_ui <- function(id) hd_table_ui(shiny::NS(id, "tabla"))

# cliente(): the client whose contacts are open. desactivar(): list(id,
# nonce) once ⊘ is confirmed in the bar; NULL otherwise or without
# permitido(). The contacts are read strictly, so a failed read is the
# table's notice, never "no contacts" (P7).
tiers_contactos_server <- function(id, permitido, cliente, refresh) {
  moduleServer(id, function(input, output, session) {
    datos <- reactive({
      cid <- cliente()
      if (!isTRUE(permitido()) || is.null(cid) || !nzchar(cid)) return(NULL)
      refresh()
      .contactos_filas(.hd_admin_completar(.s3_leer_para_escribir("contacts.rds", cid), .schema_contacts))
    })
    t <- hd_table_server("tabla", tabla = "contactos", datos = datos,
      columnas = list(col_texto("nombre", "niveles.tablas.contactos.nombre"),
                      col_texto("email", "niveles.tablas.contactos.email"),
                      col_texto("cargo", "niveles.tablas.contactos.cargo"),
                      col_insignia("alertas", "niveles.tablas.contactos.alertas", mapa = list(
                        si = list(texto = "niveles.tablas.contactos.si", tono = "exito")))),
      acciones_fila = "desactivar",
      vacio = "niveles.tablas.contactos.vacio")
    desactivar <- reactive({
      a <- t$accion()
      if (is.null(a) || !identical(a$accion, "desactivar") || !isTRUE(permitido()) || !length(a$ids)) return(NULL)
      list(id = a$ids[1], nonce = a$nonce)
    })
    list(datos = datos, desactivar = desactivar)
  })
}

# The table only; revoking stays in tiersServer (with its tenant check).
# revocar(): list(id = token, nonce) once ⊘ is confirmed in the bar -- NULL
# (never req(): see tiers_solicitudes_server) for anyone permitido() doesn't
# allow (Dev, HopDesk, Principal) or for any other action.
tiers_invitaciones_server <- function(id, permitido, staff, own_client, refresh) {
  moduleServer(id, function(input, output, session) {
    datos <- reactive({
      if (!isTRUE(permitido())) return(NULL)
      refresh()
      registry <- tryCatch(read_client_registry(), error = function(e) .schema_client_registry())   # names only
      .invitaciones_filas(leer_hd_admin("pending_invites.rds", .schema_pending_invites),   # strict (P7)
                          registry, staff = isTRUE(staff()), own_client = own_client())
    })
    t <- hd_table_server("tabla", tabla = "invitaciones", datos = datos,
      columnas = list(col_texto("email", "niveles.tablas.invitaciones.email"),
                      col_texto("nombre", "niveles.tablas.invitaciones.nombre"),
                      col_texto("cliente", "niveles.tablas.invitaciones.cliente"),
                      col_texto("nivel", "niveles.tablas.invitaciones.nivel"),
                      col_fecha("expira", "niveles.tablas.invitaciones.expira")),
      acciones_fila = "revocar",
      vacio = "niveles.tablas.invitaciones.vacio")
    revocar <- reactive({
      a <- t$accion()
      if (is.null(a) || !identical(a$accion, "revocar") || !isTRUE(permitido()) || !length(a$ids)) return(NULL)
      list(id = a$ids[1], nonce = a$nonce)
    })
    list(datos = datos, revocar = revocar)
  })
}

# The header's "Cliente: …" (T117): the group's visible name when the data
# has one; home without one says so in words (never the internal id
# .HD_ADMIN_CID on screen); any other client without one keeps its id.
tiers_ctx_etiqueta <- function(grps, cid) {
  nombre <- tryCatch({
    if (is.data.frame(grps) && all(c("client_id", "name") %in% names(grps))) {
      hit <- grps[!is.na(grps$client_id) & grps$client_id == cid & !is.na(grps$name) & nzchar(grps$name), , drop = FALSE]
      if (nrow(hit)) hit$name[1] else NA_character_
    } else NA_character_
  }, error = function(e) NA_character_)
  if (!is.na(nombre)) nombre
  else if (identical(cid, .HD_ADMIN_CID)) tr("niveles.ctx.casa")
  else cid
}

# T187: saving one tier of a client's "Configuración de niveles". The file
# holds every tier, and this is its only writer: the save used to write the
# session's copy read at sign-in, unconditionally, so a copy that failed to
# read (NULL) left the file with the one tier being saved, and two sessions
# saving overwrote each other. Now the strict read inside .s3_con_reintento()
# takes the ETag, only [[tk]] changes on what was just read, and the write
# goes with If-Match (If-None-Match when there is no file): someone else's
# save in between is an s3_conflicto, read again, at most 3 tries. A failed
# read stop()s -- nothing is written. nivel_de(before) builds the tier's new
# list from the screen (T138 F3's deduced keys need the stored `before`).
# -> list(full = what was written, before = the tier as it was stored).
.tiers_config_guardar <- function(cid, tk, nivel_de) {
  # T72-B: a named function, so the write layer finds it in the call stack
  # (T72_DEUDA_EVENTO) and does not alarm; no evento= yet -- the hand
  # log_action of the save carries the before/after the viewer's diff reads.
  # Local, as it was in the observer: the T72 path scan does not take it for
  # a handler that writes and leaves without a log (the handler logs).
  .tiers_guardar_inline <- function(full_config, cid) .s3_write(full_config, S3_KEYS$tiers_config, client_id = cid)
  .s3_con_reintento(function() {
    full_config <- tryCatch(.s3_leer_para_escribir(S3_KEYS$tiers_config, cid), error = function(e)   # 404 -> NULL
      stop(structure(class = c("tiers_config_no_leida", "error", "condition"),
                     list(message = conditionMessage(e), call = NULL))))
    if (!is.list(full_config)) full_config <- list()
    before_tk <- full_config[[tk]]
    full_config[[tk]] <- nivel_de(before_tk)
    .tiers_guardar_inline(full_config, cid)
    list(full = full_config, before = before_tk)
  })
}

tiersServer <- function(id, shared) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    current_tier <- reactive({
      tryCatch(shared$current_user_info()$tier, error = function(e) "")
    })

    # Usuarios panel is visible to dev / hopdesk / principal
    # Real tier (identity), not "Ver como": staff keep their own powers here.
    is_principal      <- reactive({ nivel_es_tope(current_tier()) })
    is_hopdesk        <- reactive({ is_staff_tier(current_tier()) && !is_principal() })
    is_dev            <- reactive({ nivel_es_ti(current_tier()) })
    # Invitaciones: the permission, never the tier (it used to be "staff or
    # the client's IT tier", whatever can_manage_invites said). By default
    # the same people hold it (R/tier_registry.R); now a per-user switch counts.
    puede_invitar     <- reactive(isTRUE(tryCatch(puede(shared$usuario(), "can_manage_invites"),
                                                  error = function(e) FALSE)))
    # Staff's own permissions (home usuarios.rds), never "Ver como": internal
    # actions are judged on who you are, not on the tier you are viewing as.
    staff_perms       <- reactive({
      if (!is_staff_tier(current_tier())) return(list())
      .audit_viewer_resolve_perms(shared)
    })
    # Luis 2026-12-21: may this session give tier `t` here? A client tier,
    # always (the rank rule still applies); a staff tier, only in hd-admin,
    # only the top tier, only with can_grant_staff_access (nivel_staff_permitido).
    puede_dar_nivel <- function(t) nivel_staff_permitido(t, current_client_id(), current_tier(),
                                                         puede(list(permisos = staff_perms()), "can_grant_staff_access"))
    req_authorized    <- reactive({
      is_staff_tier(current_tier()) ||
        puede(tryCatch(shared$usuario(), error = function(e) NULL), "can_view_tiers")
    })
    # T167: who EDITS Usuarios (the four saves: create, edit, delete an
    # account, the tier configuration; and the «Editar configuración»
    # button), at home and in a jump: staff, or can_edit_accounts (deduced
    # from can_view_tiers while nobody set it) -- always within the panel.
    puede_editar      <- reactive({
      isTRUE(req_authorized()) &&
        (is_staff_tier(current_tier()) ||
           puede(tryCatch(shared$usuario(), error = function(e) NULL), "can_edit_accounts"))
    })
    # A refused save: the warning every time (puede_o_avisa), and one
    # "intento rechazado" in Actividad per (action, target) and session, at
    # most N (option hopdesk.usuarios_intentos_tope, 20) and one cap line
    # (intento_tope(), R/permisos.R). The state lives in this session.
    intentos_usuarios <- new.env(parent = emptyenv())
    intentos_usuarios$vistos <- character(); intentos_usuarios$tope_escrito <- FALSE
    edicion_negada <- function(accion, objetivo = NA_character_) {
      if (isTRUE(puede_editar())) return(FALSE)
      puede_o_avisa(shared, "can_edit_accounts")
      objetivo <- if (length(objetivo) && !is.na(objetivo[1])) as.character(objetivo[1]) else ""
      n <- getOption("hopdesk.usuarios_intentos_tope", 20L)
      que <- intento_tope(intentos_usuarios, c(accion, objetivo), n)
      if (que %in% c("escribir", "tope")) tryCatch(log_action(
        user        = tryCatch(shared$current_user(), error = function(e) NULL) %||% "",
        module      = "usuarios",
        action      = if (que == "tope") "intentos_tope_usuarios" else "intento_rechazado_usuarios",
        description = if (que == "tope") tr("niveles.log.intentos_tope", tope = as.character(n))
                      else tr("niveles.log.intento_rechazado", accion = tr(paste0("niveles.log.accion.", accion))),
        target_id   = if (que == "tope") NA_character_ else objetivo,
        metadata    = if (que == "tope") list(tope = as.integer(n), resultado = "tope")
                      else list(accion = accion, permiso = "can_edit_accounts", resultado = "rechazado"),
        client_id             = current_client_id(),
        viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL)
      ), error = function(e) message("[TIERS] intento rechazado sin log: ", conditionMessage(e)))
      TRUE
    }
    # Stage 2 Part A: effective_client_id() (home, or jumped if mid-jump) is
    # the single source of truth — this reactive just exposes it under this
    # module's existing name so its ~10 internal call sites don't all need
    # touching.
    current_client_id <- reactive({
      tryCatch(shared$effective_client_id(), error = function(e) tolower(Sys.getenv("CLIENT_ID")))
    })
    actualizador_server("actualizador", shared, current_client_id)

    # Hopdesk's own staff vs. a client's user. Fails CLOSED: if the viewer's
    # identity can't be resolved we treat them as a client, so a half-loaded
    # session can never be mistaken for staff.
    viewer_is_staff <- reactive({
      isTRUE(tryCatch(shared$current_user_info()$is_staff, error = function(e) FALSE))
    })

    # ── Stage 2 Part C: dynamic tab bar ───────────────────────────────────────
    # Built exactly once, right after the viewer's is_staff is genuinely known
    # (same manual-guard pattern as Stage 1's landing-tab fix) — is_staff never
    # changes after login, so building this once avoids losing the viewer's
    # current sub-tab selection on every unrelated current_user_info() change
    # (e.g. a jump changes client_id, not is_staff).
    built_tabs_ui <- reactiveVal(NULL)
    observe({
      if (!is.null(built_tabs_ui())) return()                # already built
      info <- shared$current_user_info()
      if (is.null(info) || info$user == "unknown") return()  # not resolved yet
      # T87-M5: a session that cannot open Usuarios gets no tab bar at all (its
      # tabs used to be built and only the menu item hidden). Re-checked when
      # its permissions change, so a later grant builds it.
      if (!isTRUE(req_authorized())) return()
      visible <- tiers_visible_tab_keys(isTRUE(info$is_staff))
      panels  <- .tiers_all_panels(ns)[visible]
      # ?ir=solicitudes (the staff e-mails' link, 2026-12-18): who reviews
      # client requests opens on Clientes, where the pending ones are.
      seleccion <- if (identical(tiers_ir_a(isolate(session$clientData$url_search)), "solicitudes") &&
                       "clients" %in% visible && isTRUE(is_principal())) "clients" else NULL
      built_tabs_ui(do.call(bslib::navset_pill, c(
        list(id = ns("main_tab"), selected = seleccion),
        unname(panels),
        list(bslib::nav_spacer(), bslib::nav_item(uiOutput(ns("cfg_lock_btn"))))
      )))
    })
    output$main_tabs_ui <- renderUI({ built_tabs_ui() })

    # ── Header badge (+ context switcher for hopdesk) ────────────────────────
    output$header_badge <- renderUI({
      tier <- current_tier()
      if (!nzchar(tier)) return(NULL)
      badge <- tags$span(class = "tiers-dev-badge", toupper(nivel_nombre(tier)))

      if (!is_hopdesk() && !is_principal()) return(tags$span(class = "ms-auto", badge))

      # Resolve display name for the active client context
      grps       <- shared$grupos_db()
      active_cid <- current_client_id()
      ctx_label  <- tiers_ctx_etiqueta(grps, active_cid)

      tags$div(
        class = "ms-auto d-flex align-items-center gap-2",
        # TEMA 6-11: on the dark .tiers-header band. The text inherits the
        # band's own colour (oscuro-texto) dimmed like its subtitle; the icon
        # and the button are made for a dark ground. No fixed colours here.
        tags$span(
          class = "opacity-75",
          style = "font-size:.75rem; white-space:nowrap;",
          icon("circle-nodes", style = "color:var(--hd-oscuro-texto-2); margin-right:3px;"),
          tr("niveles.ctx.cliente"), " ",
          tags$strong(ctx_label)
        ),
        actionButton(
          ns("btn_switch_ctx"),
          tagList(icon("arrow-right-arrow-left"), " ", tr("niveles.ctx.cambiar")),
          class = "btn btn-sm btn-outline-light",
          style = "font-size:.73rem; padding:3px 9px;"
        ),
        badge
      )
    })

    # ── Client context switcher modal (hopdesk only) ─────────────────────────
    observeEvent(input$btn_switch_ctx, {
      req(isTRUE(shared$current_user_info()$is_staff))
      # Build choices from user's allowed_clients intersected with live registry.
      # Principal sees all clients; hopdesk sees only grant-covered clients.
      registry <- tryCatch(read_client_registry(), error = function(e) .schema_client_registry())
      allowed_json <- shared$current_user_info()$allowed_clients %||% "[]"
      allowed_vec  <- tryCatch(jsonlite::fromJSON(allowed_json), error = function(e) character(0))

      if (isTRUE(is_principal())) {
        # Principal can jump to any registered active client
        valid <- registry[registry$status == "active", , drop = FALSE]
        # Also include the current deployment even if not formally in the registry
        current_deploy <- tolower(trimws(Sys.getenv("CLIENT_ID")))
        if (nzchar(current_deploy) && current_deploy != "hd-admin" &&
            !current_deploy %in% valid$client_id) {
          valid <- rbind(
            valid,
            data.frame(client_id = current_deploy, display_name = current_deploy,
                       status = "active", stringsAsFactors = FALSE)
          )
        }
      } else {
        # Also include any clients covered by active hop grants
        me  <- shared$current_user() %||% ""
        now <- Sys.time()
        hop <- tryCatch(load_hop_grants(), error = function(e) .schema_hop_grants())
        granted_ids <- if (is.data.frame(hop) && nrow(hop)) {
          active_hop <- hop[
            !is.na(hop$grantee) & hop$grantee == me &
            (is.na(hop$revoked) | hop$revoked != TRUE) &
            (is.na(hop$expires_at) | hop$expires_at > now),
            , drop = FALSE]
          unique(active_hop$client_id[!is.na(active_hop$client_id)])
        } else character(0)
        all_allowed <- unique(c(allowed_vec, granted_ids))
        valid <- registry[registry$client_id %in% all_allowed &
                            registry$status == "active", , drop = FALSE]
      }

      # hd-admin is always a valid destination for staff; prepend it
      hd_choice <- c("hd-admin" = "hd-admin")
      if (nrow(valid)) {
        client_choices <- setNames(valid$client_id, valid$display_name)
        choices <- c(hd_choice, client_choices[order(names(client_choices))])
      } else {
        choices <- hd_choice
      }

      showModal(modalDialog(
        title = tagList(icon("arrow-right-arrow-left"), " ", tr("niveles.contexto.titulo")),
        tags$p(class = "text-muted small mb-3",
               tr("niveles.contexto.ayuda")),
        selectInput(ns("modal_ctx_select"), label = tr("niveles.contexto.cliente"),
                    choices = choices, selected = current_client_id(), width = "100%"),
        footer = tagList(
          modalButton(tr("comun.cancelar")),
          actionButton(ns("modal_ctx_confirm"), tr("niveles.contexto.cambiar"),
                       class = "btn btn-primary",
                       icon  = icon("arrow-right-arrow-left"))
        ),
        size = "s", easyClose = TRUE
      ))
    })

    observeEvent(input$modal_ctx_confirm, {
      req(isTRUE(shared$current_user_info()$is_staff))
      new_cid <- input$modal_ctx_select
      req(nzchar(new_cid %||% ""))
      # Principal can jump freely; hopdesk requires an active grant per client.
      # Always load fresh from S3 so grants take effect immediately without session restart.
      if (!isTRUE(is_principal()) && new_cid != "hd-admin") {
        grants <- tryCatch(load_hop_grants(), error = function(e) .schema_hop_grants())
        me     <- shared$current_user() %||% ""
        active_rows <- if (is.data.frame(grants) && nrow(grants))
          grants[
            !is.na(grants$grantee)    & grants$grantee    == me &
            !is.na(grants$client_id)  & grants$client_id  == new_cid &
            (is.na(grants$revoked) | grants$revoked != TRUE) &
            (is.na(grants$expires_at) | grants$expires_at > Sys.time()),
            , drop = FALSE]
        else data.frame()
        if (!nrow(active_rows)) {
          showNotification(
            tr("niveles.accesos.aviso.sin_acceso", cliente = new_cid),
            type = "error", duration = 5
          )
          removeModal()
          return()
        }
      }
      shared$jump_client_id(resolve_jump_target(new_cid, shared$home_client_id()))
      message("[CTX] context switched to: ", new_cid)
      removeModal()
    })

    # ── Config lock state ─────────────────────────────────────────────────────
    tier_config_locked <- reactiveVal(TRUE)

    output$cfg_lock_btn <- renderUI({
      # T167: the same rule as the save below (was dev / hopdesk only: the
      # principal and anyone with the panel never got it).
      if (!isTRUE(puede_editar())) return(NULL)
      if (!identical(input$main_tab, "tier_config")) return(NULL)
      locked <- tier_config_locked()
      if (locked) {
        actionButton(ns("btn_toggle_lock"),
                     tagList(icon("lock"), " ", tr("niveles.config.editar")),
                     class = "btn btn-outline-secondary fw-semibold",
                     style = "font-size:.8rem; padding:5px 16px; letter-spacing:.2px;")
      } else {
        actionButton(ns("btn_toggle_lock"),
                     tagList(icon("lock-open"), " ", tr("niveles.config.bloquear")),
                     class = "btn btn-danger fw-bold",
                     style = "font-size:.8rem; padding:5px 16px;")
      }
    })

    # Sesión persistente (Luis, 2026-12-18): unlocking asks for the password
    # again (a session may have come in by its pass, with no password typed
    # in hours). Locking again never asks. sesion_reautenticar()
    # (R/sesion_pase.R) is the sign-in's own check: the attempt limit, the
    # emergency lock and the folder routing included.
    cfg_reauth_error <- reactiveVal(FALSE)
    observeEvent(input$btn_toggle_lock, {
      if (!isTRUE(puede_editar())) return()
      if (!isTRUE(tier_config_locked())) { tier_config_locked(TRUE); return() }
      cfg_reauth_error(FALSE)
      showModal(modalDialog(
        title = tr("niveles.config.reauth.titulo"),
        tags$p(tr("niveles.config.reauth.texto")),
        passwordInput(ns("cfg_reauth_pwd"), tr("niveles.config.reauth.campo"), width = "100%"),
        # Passkeys: the device's fingerprint or Face ID instead of the password,
        # when this account has one (shown only where the browser can).
        if (isTRUE(cfg_huella_disponible()))
          tags$div(class = "mt-2", actionButton(ns("btn_cfg_reauth_huella"),
            tagList(icon("fingerprint"), " ", tr("niveles.config.reauth.huella")),
            class = "btn btn-outline-secondary btn-sm hd-passkey-boton")),
        uiOutput(ns("cfg_reauth_error")),
        footer = tagList(modalButton(tr("niveles.config.reauth.cancelar")),
                         actionButton(ns("btn_cfg_reauth_ok"), tr("niveles.config.reauth.confirmar"),
                                      class = "btn btn-primary")),
        easyClose = TRUE))
    })
    output$cfg_reauth_error <- renderUI({
      e <- cfg_reauth_error()
      if (identical(e, "huella"))
        tags$div(class = "text-danger small mt-2", tr("niveles.config.reauth.huella_mal"))
      else if (isTRUE(e))
        tags$div(class = "text-danger small mt-2", tr("niveles.config.reauth.incorrecta"))
    })
    # Passkeys (R/passkeys.R): unlocking with the device instead of the
    # password. The challenge is bound to this user and to "permisos"; the
    # credential must be this user's own; spent once (passkey_confirmar()).
    cfg_usuario <- function() tryCatch(shared$current_user(), error = function(e) NULL) %||% ""
    cfg_huella_disponible <- function() {
      if (!isTRUE(tryCatch(passkeys_activo(), error = function(e) FALSE))) return(FALSE)
      t <- tryCatch(.pk_tabla_leer(), error = function(e) NULL)
      !is.null(t) && nrow(passkey_listar(cfg_usuario(), t)) > 0L
    }
    observeEvent(input$btn_cfg_reauth_huella, {
      if (!isTRUE(puede_editar())) return()
      t <- tryCatch(.pk_tabla_leer(), error = function(e) NULL)
      op <- if (is.null(t)) NULL else passkey_opciones_firma("permisos", cfg_usuario(), tabla = t)
      if (is.null(op)) { cfg_reauth_error("huella"); return() }
      session$sendCustomMessage("hdPasskeyFirmar", list(opciones = op, input = ns("cfg_reauth_firma")))
    })
    observeEvent(input$cfg_reauth_firma, {
      if (!isTRUE(puede_editar())) return()
      r <- input$cfg_reauth_firma
      if (!is.null(r$error)) {
        if (!identical(r$error, "NotAllowedError")) cfg_reauth_error("huella")
        return()
      }
      if (isTRUE(tryCatch(passkey_confirmar(cfg_usuario(), r), error = function(e) FALSE))) {
        cfg_reauth_error(FALSE)
        removeModal()
        tier_config_locked(FALSE)
        tryCatch(log_action(user = cfg_usuario(), module = "seguridad", action = "permisos_con_huella",
                            description = tr("cuentas.passkey.log.permisos"),
                            client_id = tryCatch(current_client_id(), error = function(e) NULL),
                            viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL)),
                 error = function(e) message("[PASSKEY] log_action failed"))
      } else cfg_reauth_error("huella")
    })
    observeEvent(input$btn_cfg_reauth_ok, {
      if (!isTRUE(puede_editar())) return()
      pwd <- isolate(input$cfg_reauth_pwd) %||% ""
      updateTextInput(session, "cfg_reauth_pwd", value = "")
      usuario <- tryCatch(shared$current_user(), error = function(e) NULL) %||% ""
      if (isTRUE(tryCatch(sesion_reautenticar(usuario, pwd), error = function(e) FALSE))) {
        cfg_reauth_error(FALSE)
        removeModal()
        tier_config_locked(FALSE)
      } else {
        cfg_reauth_error(TRUE)
      }
    })

    # ── Tier config (S3) ──────────────────────────────────────────────────────
    # Stores custom tier defaults; NULL = use hardcoded auth_resolve_perms defaults
    #
    # Scoping fix (2026-09-04, Grupo activity-logging audit): this used to
    # read/write via .s3_read()/.s3_write() with NO client_id, which fall
    # back to Sys.getenv("CLIENT_ID") -- always "hd-admin" for this single
    # shared deployment (ARCHITECTURE.md §3), regardless of which client a
    # session is jumped into or which client's own dev-tier user is saving.
    # Any client's dev user editing "Config. de Tiers" was silently
    # overwriting the SAME one global file every other client's session
    # also reads from get_tier_defaults() below. In practice this file is
    # only ever consulted to pre-fill THIS SAME admin screen's own preview
    # checkboxes (confirmed: btn_save_perms/btn_save_new_user build real
    # user permissions via auth_resolve_perms() directly, never through
    # tier_config_rv()), so the real-world impact was a shared, cosmetic
    # preview default rather than live permission escalation -- still a
    # genuine cross-tenant write-isolation bug, worth fixing regardless of
    # its blast radius. Now reads/writes .s3_key(key, client_id=
    # current_client_id())'s own per-client file via .s3_read_with()/the
    # existing client_id= param on .s3_write().
    tier_config_rv <- reactiveVal(NULL)
    # T187: the strict read (outside a write operation: no HEAD, AWS1b), so a
    # read that failed is told apart from "no config saved yet": it sets
    # tier_config_fallo(), the cards say so instead of showing the registry's
    # defaults as the client's, and the save is refused.
    tier_config_fallo <- reactiveVal(FALSE)

    observe({
      cid <- current_client_id()  # explicit dependency: re-fetch on a jump/home switch
      req(req_authorized())
      cfg <- tryCatch(list(v = .s3_leer_para_escribir(S3_KEYS$tiers_config, client_id = cid)), error = function(e) NULL)
      tier_config_fallo(is.null(cfg))
      tier_config_rv(cfg$v)  # NULL on a client with no saved config yet, not last client's stale value
    })

    # Defaults this client gives a tier: registry, then its own tier config.
    get_tier_defaults <- function(tier_key) {
      as.list(permisos_resueltos(tier_key, "{}", tier_config_rv()))
    }

    # ── Usuarios data ─────────────────────────────────────────────────────────
    .usuarios_local <- reactiveVal(NULL)
    # T83: bumped when another session changed this client's accounts (an
    # activation, a reset, an edit): the list is read again from S3.
    .usuarios_releer <- reactiveVal(0L)

    # Full list (unfiltered) — used for saves to avoid data loss
    all_usuarios_rv <- reactive({
      .usuarios_releer()
      ovr <- .usuarios_local()
      if (!is.null(ovr)) return(ovr)
      req(req_authorized())
      # A failed read now stop()s instead of returning an empty table; say so
      # and cancel every consumer (req), so no save goes on with no users.
      u <- tryCatch(auth_load_usuarios(client_id = current_client_id()), error = function(e) {
        message("[TIERS] usuarios read failed: ", conditionMessage(e))
        showNotification(tr("comun.reintentar"), type = "error", duration = 8)
        NULL
      })
      req(!is.null(u))
      u
    })

    # Clear local cache whenever the client context changes so the next
    # all_usuarios_rv() call fetches the correct folder from S3.
    # The account being edited or deleted belongs to the previous client: drop
    # it too, so no action ever lands on a same-named account of the new one.
    observeEvent(current_client_id(), {
      .usuarios_local(NULL)
      selected_user(NULL)
      # Close the delete modal only if it is ours (another modal may be open).
      if (!is.null(isolate(pending_del_user()))) removeModal()
      pending_del_user(NULL)
    }, ignoreInit = TRUE)

    # Filtered list shown in the table (excludes soft-deleted and tier-filtered)
    usuarios_rv <- reactive({
      df <- all_usuarios_rv()
      req(!is.null(df))
      # Exclude soft-deleted accounts from display
      if (nrow(df) > 0 && "deleted" %in% names(df))
        df <- df[is.na(df$deleted) | df$deleted != TRUE, , drop = FALSE]
      # S3-folder isolation ensures this deployment's usuarios.rds only contains
      # this client's users — no client_id filter needed here.
      # Principal sees all tiers. Hopdesk sees all except principal.
      # Lower tiers cannot see hopdesk or dev rows.
      #
      # The principal exclusion must apply to hopdesk too (not just non-staff
      # viewers) — otherwise a hopdesk viewer can open a principal row's
      # editor, whose tier <select> doesn't offer "Principal" as a choice and
      # silently defaults to its first option on save, demoting the account.
      if (nrow(df) > 0) {
        vt <- current_tier()
        df <- df[vapply(df$tier, function(t) nivel_puede_ver_fila(vt, t), logical(1)), , drop = FALSE]
      }
      df
    })

    # ── Users table (T28: on the table engine) ────────────────────────────────
    # The rows are usuarios_rv() -- already filtered on the server (deleted
    # accounts out, only the tiers this viewer may see) -- by username. ✎ /
    # double click and ✕ name the account; the two handlers below look it up
    # with .fila_usuario() as before. "#" (account code) for staff only.
    usuarios_t <- tiers_usuarios_server("usuarios", usuarios = usuarios_rv, permitido = req_authorized,
                                        con_codigo = reactive(isTRUE(is_hopdesk()) || isTRUE(is_principal())))

    # ── New user form ─────────────────────────────────────────────────────────
    # shinyjs in a module server auto-prepends the namespace — use bare IDs here
    observeEvent(input$btn_new_user, { shinyjs::toggle("create_form_wrap") })
    observeEvent(input$btn_cancel_new_user, { shinyjs::hide("create_form_wrap") })

    output$new_tier_ui <- renderUI({
      viewer_tier     <- current_tier()
      viewer_is_staff <- isTRUE(shared$current_user_info()$is_staff)

      # Same rank/internal_only rule the save handler enforces below — kept
      # in sync via tier_assignment_allowed() so the dropdown never offers a
      # tier the server would reject anyway.
      tier_keys <- Filter(puede_dar_nivel, niveles_asignables(viewer_tier, viewer_is_staff))

      choices <- setNames(tier_keys, vapply(tier_keys, nivel_nombre, character(1)))
      selectInput(ns("new_tier"), tr("niveles.usuarios.nivel"), choices = choices, selected = nivel_alta(), width = "100%")
    })

    # ── Giving a staff tier (Luis 2026-12-21) ─────────────────────────────────
    # Refused: a warning, and one log line. Allowed: a modal where the giver
    # TYPES the target user name to enable the button (Coordinador); the
    # save then runs again with `confirmado`, checked against the same user
    # name and tier, and auth_save_usuarios() gets acceso_staff = TRUE.
    staff_pendiente <- reactiveVal(NULL)
    negar_staff <- function(objetivo, tier) {
      showNotification(tr("niveles.usuarios.aviso.nivel_no_permitido"), type = "error")
      tryCatch(log_action(
        user        = tryCatch(shared$current_user(), error = function(e) NULL) %||% "",
        module      = "usuarios",
        action      = "intento_acceso_staff",
        description = tr("niveles.staff.log.negado", usuario = objetivo, nivel = nivel_nombre(tier)),
        target_id   = objetivo,
        metadata    = list(tier = tier, permiso = "can_grant_staff_access", resultado = "rechazado"),
        client_id             = current_client_id(),
        viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL)
      ), error = function(e) message("[TIERS] intento de staff sin log: ", conditionMessage(e)))
    }
    staff_confirmado <- function(confirmado, usuario, tier) {
      is.list(confirmado) && identical(confirmado$usuario, tolower(usuario)) && identical(confirmado$tier, tier)
    }
    pedir_confirmacion_staff <- function(tipo, usuario, nombre, tier) {
      usuario <- tolower(usuario)
      staff_pendiente(list(tipo = tipo, usuario = usuario, tier = tier))
      showModal(modalDialog(
        title = tr("niveles.staff.confirmar.titulo"),
        tags$p(tr("niveles.staff.confirmar.texto", nombre = nombre, usuario = usuario, nivel = nivel_nombre(tier))),
        textInput(ns("staff_conf_usuario"), tr("niveles.staff.confirmar.escribe", usuario = usuario),
                  value = "", width = "100%"),
        footer = tagList(modalButton(tr("comun.cancelar")),
                         shinyjs::disabled(actionButton(ns("btn_staff_confirmar"),
                                                        tr("niveles.staff.confirmar.boton"), class = "btn-danger"))),
        easyClose = FALSE))
    }
    staff_escrito_ok <- function() {
      p <- staff_pendiente()
      !is.null(p) && identical(tolower(trimws(input$staff_conf_usuario %||% "")), p$usuario)
    }
    observeEvent(input$staff_conf_usuario, {
      shinyjs::toggleState("btn_staff_confirmar", condition = staff_escrito_ok())
    }, ignoreNULL = FALSE)
    observeEvent(input$btn_staff_confirmar, {
      p <- staff_pendiente()
      if (!staff_escrito_ok()) {
        showNotification(tr("niveles.staff.confirmar.no_coincide"), type = "error"); return()
      }
      staff_pendiente(NULL)
      removeModal()
      if (identical(p$tipo, "alta")) alta_guardar(confirmado = p) else edicion_guardar(confirmado = p)
    })
    evento_staff <- function(ev, usuario, tier) {
      ev$accion      <- "otorgar_acceso_staff"
      ev$descripcion <- tr("niveles.staff.log.otorgado", usuario = usuario, nivel = nivel_nombre(tier))
      ev$metadata    <- c(ev$metadata, list(acceso_staff = TRUE, confirmado = "usuario_escrito"))
      ev
    }

    alta_guardar <- function(confirmado = NULL) {
      if (edicion_negada("crear_usuario", tolower(trimws(input$new_username %||% "")))) return()   # T167
      if (!credencial_fresca(session, "crear_usuario", "btn_save_new_user")) return()   # 12 h: fingerprint again (R/sesion_pase.R)
      display_name <- trimws(input$new_display_name %||% "")
      username     <- tolower(trimws(input$new_username %||% ""))
      password     <- input$new_password  %||% ""
      password2    <- input$new_password2 %||% ""
      tier         <- input$new_tier      %||% ""

      if (!nzchar(display_name)) {
        showNotification(tr("niveles.usuarios.aviso.nombre_mostrar_obligatorio"), type = "error"); return()
      }
      # T31: name and job title are required for every new account, with
      # the same checks as the activation page.
      err_dato <- c(nombre_error(display_name), puesto_error(input$new_puesto))
      if (length(err_dato)) {
        showNotification(tr(err_dato[[1]]), type = "error"); return()
      }
      # Correo del usuario (1): optional; when given, the editor's check.
      new_email <- trimws(input$new_email %||% "")
      if (nzchar(new_email) && !is.null(correo_error(new_email))) {
        showNotification(tr(correo_error(new_email)), type = "error"); return()
      }
      if (!nzchar(username) || !grepl("^[a-z0-9_]+$", username)) {
        showNotification(tr("niveles.usuarios.aviso.usuario_invalido"),
                         type = "error"); return()
      }
      # The one password rule (T31): 8 to 128, a digit and a symbol.
      err_pass <- contrasena_error(password)
      if (!is.null(err_pass)) {
        showNotification(tr(err_pass), type = "error"); return()
      }
      if (!identical(password, password2)) {
        showNotification(tr("niveles.usuarios.aviso.contrasenas_distintas"), type = "error"); return()
      }
      # ── HARD WALL: tier assignment gates ────────────────────────────────────────
      # Generic rank-based rule: a viewer may only assign a tier at or below
      # their own rank, and an internal_only (staff) tier only if the viewer
      # session itself is_staff. Enforced here regardless of what the
      # dropdown (UI layer, new_tier_ui above) offered — a forged request
      # cannot bypass it. Anything not assignable is refused.
      viewer_is_staff <- isTRUE(shared$current_user_info()$is_staff)
      if (!tier_assignment_allowed(tier, current_tier(), viewer_is_staff)) {
        showNotification(tr("niveles.usuarios.aviso.nivel_no_permitido"), type = "error"); return()
      }
      if (!puede_dar_nivel(tier)) { negar_staff(username, tier); return() }

      all_u <- all_usuarios_rv()
      if (!is.null(all_u) && username %in% tolower(all_u$username)) {
        showNotification(tr("niveles.usuarios.aviso.usuario_existe"), type = "error"); return()
      }
      # NA: the global index could not be read, so the name is not verified (CM18)
      disponible <- check_username_available(username)
      if (is.na(disponible)) {
        showNotification(tr("niveles.hdadmin.no_se_leyo"), type = "error", duration = 6); return()
      }
      if (!isTRUE(disponible)) {
        showNotification(tr("niveles.usuarios.aviso.usuario_registrado"),
                         type = "error", duration = 6); return()
      }

      if (is_staff_tier(tier) && !staff_confirmado(confirmado, username, tier)) {
        pedir_confirmacion_staff("alta", username, display_name, tier); return()
      }

      new_row <- data.frame(
        id            = uuid::UUIDgenerate(),
        account_code  = .next_account_code(all_u),
        username      = username,
        password_hash = hash_password(password),
        display_name  = display_name,
        tier          = tier,
        client_id     = current_client_id(),
        permisos      = "{}",
        activo        = isTRUE(input$new_activo),
        created_at    = as.character(Sys.time()),
        last_login    = NA_character_,
        deleted       = FALSE,
        deleted_at    = NA_character_,
        stringsAsFactors = FALSE
      )
      new_row$puesto              <- texto_limpio(input$new_puesto)
      new_row$email               <- if (nzchar(new_email)) correo_normalizar(new_email) else NA_character_
      new_row$password_changed_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

      # Multifirma: an account of a "firmas" tier, or with a critical
      # permission, waits for the signatures (a proposal; nothing saved here).
      g <- multifirma_gancho_usuario(shared, current_client_id(), NULL, new_row,
             list(tipo = "crear", usuario = username, fila = as.list(new_row),
                  criticos = .mf_cuenta(new_row, tier_config_rv())$criticos), tier_config_rv())
      if (identical(g, "propuesta")) {
        shinyjs::hide("create_form_wrap")
        for (campo in c("new_display_name", "new_username", "new_puesto", "new_email", "new_password", "new_password2"))
          updateTextInput(session, campo, value = "")
        activity_refresh(activity_refresh() + 1L)
      }
      if (!identical(g, "libre")) return()

      # T31: reserve the name in the global index, save, and give the name
      # back if the save fails (guardar_cuenta_nueva). The check above is a
      # courtesy; this is the one that counts, read inside the change.
      updated <- .hd_admin_agregar(all_u, new_row)
      # T72-G: its log row (the log_action that came after, same words and
      # metadata) rides with the save.
      ev_alta <- list(accion = "crear_usuario", modulo = "usuarios",
                      usuario = shared$current_user(),
                      home = tryCatch(shared$home_client_id(), error = function(e) NULL),
                      descripcion = paste0("Cuenta '", username, "' creada (tier: ", tier, ")"),
                      target_id = new_row$account_code,
                      metadata = list(tier = tier, display_name = display_name))
      if (is_staff_tier(tier)) ev_alta <- evento_staff(ev_alta, username, tier)
      saved <- tryCatch({ guardar_cuenta_nueva(all_u, new_row, current_client_id(),
                                               ocupados = .usuarios_en_credenciales(), evento = ev_alta,
                                               acceso_staff = is_staff_tier(tier)); "ok" },
                        usuario_ocupado = function(e) "ocupado",
                        usuario_no_comprobado = function(e) "no_comprobado",   # T166 (A)
                        cupo_lleno = function(e) "cupo_lleno",   # PENDIENTES:289 (its line: guardar_cuenta_nueva)
                        error = function(e) { message("[TIERS] create user save failed: ", e$message); "error" })
      if (identical(saved, "ocupado")) {
        showNotification(tr("niveles.usuarios.aviso.usuario_registrado"), type = "error", duration = 6)
        return()
      }
      if (identical(saved, "no_comprobado")) {
        showNotification(tr("cuentas.error.usuario_no_comprobado"), type = "error", duration = 6)
        return()
      }
      if (identical(saved, "cupo_lleno")) {
        showNotification(tr("niveles.cupo.lleno"), type = "error", duration = 8)
        clients_refresh(clients_refresh() + 1L)   # the strip and the button catch up
        return()
      }
      if (!identical(saved, "ok")) {
        showNotification(tr("niveles.usuarios.aviso.no_guardada"),
                         type = "error", duration = 6)
        return()
      }
      tryCatch(
        update_client_user_count(current_client_id()),
        error = function(e) message("[TIERS] user count update failed: ", e$message)
      )
      tryCatch(
        notify_user_limit(current_client_id()),
        error = function(e) message("[TIERS] notify_user_limit failed: ", e$message)
      )
      .usuarios_local(updated)
      shinyjs::hide("create_form_wrap")
      updateTextInput(session, "new_display_name", value = "")
      updateTextInput(session, "new_username",      value = "")
      updateTextInput(session, "new_puesto",        value = "")
      updateTextInput(session, "new_email",         value = "")
      showNotification(tr("niveles.usuarios.aviso.creada", usuario = username, codigo = as.character(new_row$account_code)),
                       type = "message", duration = 3)
      avisar_cuenta_nueva(current_client_id(), new_row, por = shared$current_user(), via = "alta")   # T82
      activity_refresh(activity_refresh() + 1L)
    }
    observeEvent(input$btn_save_new_user, alta_guardar())

    # ── Delete account ────────────────────────────────────────────────────────
    # pending_del_user holds the username awaiting confirmation
    pending_del_user <- reactiveVal(NULL)

    observeEvent(usuarios_t$eliminar(), {
      usuarios <- usuarios_rv()
      idx      <- .fila_usuario(usuarios, usuarios_t$eliminar()$id)
      req(!is.null(idx))

      row      <- usuarios[idx, ]
      uname    <- row$username
      dname    <- row$display_name %||% uname
      tier     <- row$tier

      # Constraint pre-check: protected tiers need at least one account alive
      all_u      <- all_usuarios_rv()
      protegido  <- nivel_unico_vivo(tier)
      sin_fila   <- all_u[all_u$username != uname, , drop = FALSE]
      if (length(usuarios_niveles_perdidos(all_u, sin_fila))) {
        showNotification(
          tr("niveles.usuarios.aviso.no_eliminar_ultima", usuario = uname, nivel = nivel_nombre(tier)),
          type = "error", duration = 5)
        return()
      }

      pending_del_user(uname)

      # Warn extra loudly when deleting a protected account
      extra_warning <- if (protegido) {
        tags$p(class = "text-danger fw-semibold mb-0",
               icon("triangle-exclamation"), " ",
               tr("niveles.usuarios.eliminar.protegida", nivel = nivel_nombre(tier),
                  n = usuarios_vivos_nivel(sin_fila, tier)))
      } else NULL

      showModal(modalDialog(
        title = tagList(icon("trash"), " ", tr("niveles.usuarios.eliminar.titulo")),
        tags$p(tr("niveles.usuarios.eliminar.texto")),
        tags$div(
          class = "alert alert-warning py-2",
          tags$strong(dname), tags$span(class = "text-muted ms-2", paste0("@", uname)),
          tags$span(
            class = "badge ms-2",
            style = sprintf("background:%s; color:var(--hd-texto-inverso);", nivel_fondo(.tier_color(tier))),
            nivel_nombre(tier))
        ),
        extra_warning,
        tags$p(class = "text-muted small mb-0",
               icon("database"), " ", HTML(tr("niveles.usuarios.eliminar.oculta"))),
        footer = tagList(
          modalButton(tr("comun.cancelar")),
          actionButton(ns("btn_confirm_delete"),
                       tagList(icon("trash"), " ", tr("niveles.usuarios.eliminar.confirmar")),
                       class = "btn btn-danger btn-sm")
        ),
        easyClose = TRUE
      ))
    })

    observeEvent(input$btn_confirm_delete, {
      uname <- pending_del_user()
      req(!is.null(uname))
      removeModal()
      if (edicion_negada("borrar_usuario", uname)) { pending_del_user(NULL); return() }   # T167
      if (!credencial_fresca(session, "borrar_usuario", "btn_confirm_delete")) return()   # 12 h: fingerprint again (after the refusal)

      # The account named in the modal, wherever its row is now.
      usuarios <- usuarios_rv()
      idx      <- .fila_usuario(usuarios, uname)
      if (is.null(idx)) {
        pending_del_user(NULL)
        showNotification(tr("niveles.usuarios.ya_no_esta"), type = "warning", duration = 5)
        return()
      }

      # [[ ]]: a tibble usuarios.rds (hd-admin's, in prod) made these 1x1
      # tables -- row_idx came out empty and nothing was deleted (T124).
      target_user <- usuarios[["username"]][idx]
      target_tier <- usuarios[["tier"]][idx]
      all_u       <- all_usuarios_rv()

      # Final constraint guard (race-condition safety — re-check at save time)
      if (nivel_unico_vivo(target_tier)) {
        if (length(usuarios_niveles_perdidos(all_u, all_u[all_u$username != target_user, , drop = FALSE]))) {
          showNotification(
            tr("niveles.usuarios.aviso.eliminacion_cancelada", nivel = nivel_nombre(target_tier)),
            type = "error", duration = 5)
          pending_del_user(NULL)
          return()
        }
      }

      # Multifirma: deleting a signer waits for the signatures.
      g <- multifirma_gancho_usuario(shared, current_client_id(), all_u[all_u$username == target_user, , drop = FALSE], NULL,
                                     list(tipo = "borrar", usuario = target_user), tier_config_rv())
      if (!identical(g, "libre")) {
        pending_del_user(NULL)
        if (identical(g, "propuesta")) { selected_user(NULL); activity_refresh(activity_refresh() + 1L) }
        return()
      }

      # Soft delete — mark the row, keep in S3 for audit trail
      row_idx <- which(all_u$username == target_user)
      if (length(row_idx) == 1) {
        all_u[row_idx, "deleted"]    <- TRUE
        all_u[row_idx, "deleted_at"] <- as.character(Sys.time())
        all_u[row_idx, "activo"]     <- FALSE
        # T166b: a person's delete frees the name, even of an account a limit
        # change had deleted before.
        if (!"desactivada_por_limite" %in% names(all_u)) all_u$desactivada_por_limite <- FALSE
        all_u[row_idx, "desactivada_por_limite"] <- FALSE
      }
      # T72-H: its log row (the log_action that came after, same words and
      # metadata) rides with the save.
      ev_baja <- list(accion = "eliminar_usuario", modulo = "usuarios", usuario = shared$current_user(),
                      home = tryCatch(shared$home_client_id(), error = function(e) NULL),
                      descripcion = paste0("Cuenta '", target_user, "' eliminada (tier: ", target_tier, ")"),
                      target_id = target_user, metadata = list(tier = target_tier))
      # T166b: the save itself gives the name back in the index (same call).
      saved <- tryCatch(auth_save_usuarios(all_u, client_id = current_client_id(),
                                           base = all_usuarios_rv(), evento = ev_baja),
                        error = function(e) { message("[TIERS] delete save failed: ", e$message); FALSE })
      if (isFALSE(saved)) {
        showNotification(tr("niveles.usuarios.aviso.cambio_no_guardado"),
                         type = "error", duration = 6)
        pending_del_user(NULL)
        return()
      }
      # T74: the account is deleted, but its username stays taken.
      if (length(attr(saved, "indice_pendiente")))
        showNotification(tr("comun.error_guardar"), type = "warning", duration = NULL)
      tryCatch(
        update_client_user_count(current_client_id()),
        error = function(e) message("[TIERS] user count update failed: ", e$message)
      )
      .usuarios_local(all_u)
      pending_del_user(NULL)
      selected_user(NULL)
      showNotification(tr("niveles.usuarios.aviso.desactivada", usuario = target_user),
                       type = "message", duration = 4)
      activity_refresh(activity_refresh() + 1L)
    })

    # ── Perm editor ───────────────────────────────────────────────────────────
    # The username being edited, never a row position.
    selected_user <- reactiveVal(NULL)

    observeEvent(usuarios_t$editar(), {
      selected_user(usuarios_t$editar()$id)
      # T79: bring the panel into view (the user may have scrolled down the
      # table to click "editar"). renderUI may not have drawn it yet: retry
      # for ~3 s, and do nothing if it never appears.
      shinyjs::runjs(sprintf(
        "(function(n){var f=function(){var e=document.getElementById('%s');if(e){e.scrollIntoView({behavior:'smooth',block:'start'});}else if(n-->0){setTimeout(f,100);}};f();})(30);",
        ns("editor_permisos_card")))
    })
    observeEvent(input$btn_cancel_perms, { selected_user(NULL) })

    # T83: the accounts changed in another session (shared$usuarios_db, the
    # sync bus's signal; auth_save_usuarios() sends it). The list is read
    # again -- but not while a permission editor is open (it is drawn from the
    # list: re-reading would redraw it and lose what is being ticked): then
    # once it closes (saved or cancelled). The saves rebase on S3's current
    # table anyway (CM15), so waiting never loses anyone's change.
    .usuarios_senal <- if (is.function(shared$usuarios_db)) shared$usuarios_db else function() 0
    .usuarios_releer_pendiente <- reactiveVal(FALSE)
    .usuarios_releer_ya <- function() {
      .usuarios_releer_pendiente(FALSE)
      .usuarios_local(NULL)
      .usuarios_releer(isolate(.usuarios_releer()) + 1L)
    }
    observeEvent(.usuarios_senal(), {
      if (!is.null(selected_user())) .usuarios_releer_pendiente(TRUE) else .usuarios_releer_ya()
    }, ignoreInit = TRUE)
    observe({
      if (is.null(selected_user()) && isTRUE(.usuarios_releer_pendiente())) isolate(.usuarios_releer_ya())
    })

    output$perm_editor_ui <- renderUI({
      usuarios <- usuarios_rv()
      idx      <- .fila_usuario(usuarios, selected_user())
      req(!is.null(idx))
      registry <- tryCatch(read_client_registry(), error = function(e) .schema_client_registry())
      .tiers_perm_editor_ui(ns, usuarios[idx, ], viewer_tier = current_tier(),
                            config = tier_config_rv(),
                            registry = registry,
                            viewer_is_staff = isTRUE(tryCatch(shared$current_user_info()$is_staff,
                                                              error = function(e) FALSE)),
                            puede_guardar = isTRUE(puede_editar()),
                            puede_dar = puede_dar_nivel,
                            huellas = huellas_de(usuarios[["username"]][idx]))
    })

    # Passkeys: the devices registered for `usuario` (NA when off or unreadable),
    # read once per account, minute or «Quitar huellas» (.pk_conteo_memo).
    huellas_version <- reactiveVal(0L)
    huellas_conteo <- .pk_conteo_memo()
    huellas_de <- function(usuario) huellas_conteo(usuario, huellas_version())
    # «Quitar huellas»: every passkey of the edited account goes. Only who may
    # edit accounts (edicion_negada: can_edit_accounts, the attempt limit).
    observeEvent(input$quitar_huellas, {
      req(!is.null(selected_user()))
      if (edicion_negada("quitar_huellas", selected_user())) return()
      usuarios <- usuarios_rv()
      idx <- .fila_usuario(usuarios, selected_user())
      if (is.null(idx)) return()
      objetivo <- usuarios[["username"]][idx]
      if (isTRUE(tryCatch(passkey_quitar(objetivo, NULL), error = function(e) FALSE))) {
        showNotification(tr("cuentas.passkey.usuarios_quitadas", usuario = objetivo), type = "message", duration = 4)
        cid <- tryCatch(current_client_id(), error = function(e) NULL)
        tryCatch(log_action(user = shared$current_user(), module = "usuarios", action = "quitar_huellas",
                            description = tr("cuentas.passkey.log.quitar_usuario", usuario = objetivo),
                            target_id = objetivo, client_id = cid,
                            viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL)),
                 error = function(e) message("[PASSKEY] log_action failed"))
      } else showNotification(tr("cuentas.passkey.usuarios_no"), type = "error")
      huellas_version(huellas_version() + 1L)
    }, ignoreInit = TRUE)

    observeEvent(input$edit_tier, {
      req(!is.null(selected_user()))
      base_perms <- get_tier_defaults(input$edit_tier)
      for (k in perm_visible_keys(isTRUE(tryCatch(shared$current_user_info()$is_staff,
                                                  error = function(e) FALSE))))
        updateCheckboxInput(session, paste0("perm_", k), value = isTRUE(base_perms[[k]]))
    }, ignoreInit = TRUE)

    edicion_guardar <- function(confirmado = NULL) {
      req(!is.null(selected_user()))
      # T124: a session that cannot open Usuarios (staff or can_view_tiers)
      # writes nothing here, whatever its browser sends. T167: nor one that
      # may only look (can_edit_accounts off): refused with a warning and logged.
      if (edicion_negada("editar_usuario", selected_user())) return()
      if (!credencial_fresca(session, "editar_usuario", "btn_save_perms")) return()   # 12 h: fingerprint again
      usuarios <- usuarios_rv()
      idx      <- .fila_usuario(usuarios, selected_user())
      if (is.null(idx)) {
        selected_user(NULL)
        showNotification(tr("niveles.usuarios.ya_no_esta"), type = "warning", duration = 5)
        return()
      }

      # [[ ]]: usuarios.rds can be a tibble, where [idx, "col"] is a 1x1 table --
      # full_idx then came out empty and the save said "Cambios guardados"
      # without writing anything (T124, seen in Chrome on dev).
      original_tier <- usuarios[["tier"]][idx]
      new_tier      <- input$edit_tier %||% original_tier

      # Safety guards — tier assignment walls (same generic rank/internal_only
      # rule as the create-user handler above; see comment there).
      viewer_is_staff <- isTRUE(shared$current_user_info()$is_staff)
      if (!tier_assignment_allowed(new_tier, current_tier(), viewer_is_staff)) {
        showNotification(tr("niveles.usuarios.aviso.nivel_no_permitido"), type = "error"); return()
      }
      # Luis 2026-12-21: moving an account TO a staff tier (not keeping one).
      sube_a_staff <- is_staff_tier(new_tier) && !identical(new_tier, original_tier)
      if (sube_a_staff && !puede_dar_nivel(new_tier)) {
        negar_staff(usuarios[["username"]][idx], new_tier); return()
      }

      base_perms <- get_tier_defaults(new_tier)

      # Permissions this viewer never saw were never rendered, so their inputs
      # do not exist. Reading them would yield NULL -> isTRUE(NULL) == FALSE,
      # silently rewriting a staff permission to FALSE every time a client
      # admin edits any user. Carry those stored overrides through untouched
      # and only recompute the ones actually on screen.
      vis_keys  <- perm_visible_keys(viewer_is_staff)
      prev_ovr  <- tryCatch(
        as.list(jsonlite::fromJSON(usuarios[["permisos"]][idx] %||% "{}")),
        error = function(e) list()
      )
      overrides <- prev_ovr[setdiff(names(prev_ovr), vis_keys)]

      # T138 F3: what the boxes showed -- the stored user, or the new tier's
      # defaults once the tier was changed (the edit_tier observer).
      mostrado <- if (identical(new_tier, usuarios[["tier"]][idx]))
        permisos_resueltos(new_tier, usuarios[["permisos"]][idx] %||% "{}", tier_config_rv()) else base_perms
      for (k in vis_keys) {
        if (k %in% permisos_bloqueados(new_tier)) next
        val <- isTRUE(input[[paste0("perm_", k)]])
        # A deduced key (Notificaciones) is stored only when the person
        # changed its box; otherwise it keeps following its source.
        if (k %in% names(PERMISOS_DEDUCIDOS)) {
          fuente <- PERMISOS_DEDUCIDOS[[k]]
          fuente_val <- fuente %in% permisos_bloqueados(new_tier) || isTRUE(input[[paste0("perm_", fuente)]])
          overrides[[k]] <- permiso_deducido_guardar(val, mostrado[[k]], fuente_val,
                                                     if (.permiso_fijado(prev_ovr, k)) prev_ovr[[k]] else NULL)
          next
        }
        if (!identical(val, isTRUE(base_perms[[k]]))) overrides[[k]] <- val
      }

      # Write back to full user list (not the filtered view)
      target_user  <- usuarios[["username"]][idx]
      all_u        <- all_usuarios_rv()
      full_idx     <- which(all_u$username == target_user)

      # Validate password change before touching user data
      new_pass  <- trimws(input$edit_password  %||% "")
      new_pass2 <- trimws(input$edit_password2 %||% "")
      if (nzchar(new_pass)) {
        # The one password rule (T31): only a NEW password is checked.
        err_pass <- contrasena_error(new_pass)
        if (!is.null(err_pass)) {
          showNotification(tr(err_pass), type = "error"); return()
        }
        if (!identical(new_pass, new_pass2)) {
          showNotification(tr("niveles.usuarios.aviso.contrasenas_distintas"), type = "error"); return()
        }
      }

      # The user name is NOT edited here (T31): it is the key of the audit
      # log, the notices and the preferences, and unique in all of HopDesk.
      # input$edit_username is never read, so a forged value changes nothing.
      # Name, job title and e-mail: checked only when they change, so an
      # old account whose fields are empty can still be edited; job title
      # and e-mail may be left empty (Luis fills them in later).
      .viejo <- function(col) if (length(full_idx) == 1 && col %in% names(all_u)) all_u[[col]][full_idx] else NA
      new_display <- trimws(input$edit_display_name %||% "")
      new_puesto  <- trimws(input$edit_puesto %||% "")
      new_email   <- trimws(input$edit_email %||% "")
      err_dato <- c(
        if (nzchar(new_display) && !identical(new_display, .viejo("display_name"))) nombre_error(new_display),
        if (nzchar(new_puesto) && !identical(new_puesto, .viejo("puesto"))) puesto_error(new_puesto),
        if (nzchar(new_email) && !identical(tolower(new_email), .viejo("email"))) correo_error(new_email))
      if (length(err_dato)) {
        showNotification(tr(err_dato[[1]]), type = "error"); return()
      }
      # T124: the other e-mails. NULL (the editor's script never ran) leaves
      # them alone; a list for another user (u) is ignored. Checked whole,
      # before anything is written.
      extras_nuevos <- NULL
      pl <- tryCatch(jsonlite::fromJSON(input$edit_emails_extra %||% "", simplifyVector = TRUE), error = function(e) NULL)
      if (is.list(pl) && identical(tolower(as.character(pl$u %||% "")), tolower(target_user))) {
        principal_final <- if (is.null(input$edit_email)) (.viejo("email") %||% "") else new_email
        vc <- correos_validar(if (is.na(principal_final)) "" else principal_final, pl$v)
        if (!is.null(vc$error)) {
          showNotification(tr(vc$error, correo = vc$correo, n = as.character(CORREOS_EXTRA_MAX)), type = "error")
          return()
        }
        extras_nuevos <- vc$extras
      }
      correos_antes <- c(.viejo("email"), correos_extra_leer(.viejo("emails_extra")))

      if (sube_a_staff && !staff_confirmado(confirmado, target_user, new_tier)) {
        nombre_dest <- .viejo("display_name")
        pedir_confirmacion_staff("edicion", target_user,
                                 if (is.na(nombre_dest) || !nzchar(nombre_dest)) target_user else nombre_dest, new_tier)
        return()
      }

      if (length(full_idx) == 1) {
        # Basic user fields
        if (nzchar(new_display)) all_u[full_idx, "display_name"] <- new_display
        # A field that never reached the server (NULL) leaves its value alone.
        if (!is.null(input$edit_puesto))
          all_u[full_idx, "puesto"] <- if (nzchar(new_puesto)) new_puesto else NA_character_
        if (!is.null(input$edit_email))
          all_u[full_idx, "email"]  <- if (nzchar(new_email)) correo_normalizar(new_email) else NA_character_
        if (!is.null(extras_nuevos))
          all_u[full_idx, "emails_extra"] <- correos_extra_json(extras_nuevos)
        cambio_en <- NULL
        if (nzchar(new_pass)) {
          cambio_en <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
          all_u[full_idx, "password_hash"]       <- hash_password(new_pass)
          all_u[full_idx, "password_changed_at"] <- cambio_en
        }
        all_u[full_idx, "activo"] <- isTRUE(input$edit_activo)

        all_u[full_idx, "tier"]     <- new_tier
        # as.character(): a tibble refuses a "json" object in a text column (T124).
        all_u[full_idx, "permisos"] <- as.character(jsonlite::toJSON(overrides, auto_unbox = TRUE))

        # Save allowed_clients if the field was shown in the editor
        if (!is.null(input$edit_allowed_clients) && is_principal()) {
          all_u[full_idx, "allowed_clients"] <- as.character(jsonlite::toJSON(
            as.character(input$edit_allowed_clients), auto_unbox = FALSE))
        }

        # Protected tiers: demoting or deactivating the last live account of
        # the tier is refused (auth_save_usuarios() refuses it too).
        perdidos <- usuarios_niveles_perdidos(all_usuarios_rv(), all_u)
        if (length(perdidos)) {
          showNotification(
            tr("niveles.usuarios.aviso.falta_nivel_activo", nivel = nivel_nombre(perdidos[[1]])),
            type = "error", duration = 5)
          return()
        }

        # Multifirma: what needs the signatures (a "firmas" tier, a critical
        # permission, reactivating; a signer deactivated or demoted) becomes
        # a proposal, and the rest of this save (name, e-mails, password) is
        # written as always.
        antes_u <- all_usuarios_rv()[full_idx, , drop = FALSE]
        despues_u <- all_u[full_idx, , drop = FALSE]
        criticos_de <- function(f) .mf_cuenta(f, tier_config_rv())$criticos
        g <- multifirma_gancho_usuario(shared, current_client_id(), antes_u, despues_u,
               list(tipo = "editar", usuario = target_user, tier = despues_u[["tier"]][[1]],
                    permisos = despues_u[["permisos"]][[1]], activo = isTRUE(despues_u[["activo"]][[1]]),
                    criticos = setdiff(criticos_de(despues_u), criticos_de(antes_u))), tier_config_rv())
        if (identical(g, "error")) return()
        if (identical(g, "propuesta")) {
          for (k in c("tier", "permisos", "activo")) all_u[[k]][full_idx] <- antes_u[[k]][[1]]
          if (identical(all_u, all_usuarios_rv())) {
            selected_user(NULL)
            activity_refresh(activity_refresh() + 1L)
            return()
          }
        }

        # T72-H: its log row rides with the save -- written only if it saved
        # (it used to be written after the block, saved or not).
        ev_edicion <- list(accion = "editar_usuario", modulo = "usuarios", usuario = shared$current_user(),
                           home = tryCatch(shared$home_client_id(), error = function(e) NULL),
                           descripcion = paste0("Permisos/tier de '", target_user, "' actualizados"),
                           target_id = target_user,
                           metadata = list(tier = new_tier, overrides_count = length(overrides)))
        # T124: a change of e-mails (main or others) says so, with before and
        # after -- it used to leave no trace.
        cl <- function(x) { x <- tolower(trimws(as.character(x))); x[!is.na(x) & nzchar(x)] }
        correos_despues <- c(all_u$email[full_idx], correos_extra_leer(all_u$emails_extra[full_idx]))
        if (!identical(cl(correos_antes), cl(correos_despues))) {
          ev_edicion$descripcion <- tr("cuentas.log.correos", usuario = target_user)
          ev_edicion$metadata$correos <- list(antes = cl(correos_antes), despues = cl(correos_despues))
        }
        if (sube_a_staff) ev_edicion <- evento_staff(ev_edicion, target_user, new_tier)
        saved <- tryCatch({ auth_save_usuarios(all_u, client_id = current_client_id(),
                                               base = all_usuarios_rv(), evento = ev_edicion,
                                               acceso_staff = sube_a_staff); TRUE },
                          error = function(e) { message("[TIERS] save perms failed: ", e$message); FALSE })
        if (!saved) {
          showNotification(tr("niveles.usuarios.aviso.permisos_no_guardados"),
                           type = "error", duration = 6)
          return()
        }
        .usuarios_local(all_u)
        tryCatch(shared$permisos_version(shared$permisos_version() + 1L), error = function(e) NULL)
        # Correo del usuario (2): a new address delivers the account's queue
        # (R/correos_pendientes.R); never stops the save.
        if (!identical(cl(correos_antes), cl(correos_despues)) && length(usuario_correos(all_u[full_idx, , drop = FALSE]))) {
          ent <- tryCatch(correos_pendientes_entregar(current_client_id(), target_user,
                                                      usuario_correos(all_u[full_idx, , drop = FALSE]),
                                                      quien = shared$current_user(),
                                                      home = tryCatch(shared$home_client_id(), error = function(e) NULL)),
                          error = function(e) { message("[TIERS] pending e-mails not delivered: ", e$message); NULL })
          if (!is.null(ent) && ent$enviados > 0L)
            showNotification(tr_n("cuentas.correos_pendientes.entregados", ent$enviados), type = "message", duration = 4)
        }
        # T133: one's OWN password, saved: this session renews its login
        # moment (any other session of the account closes). Another
        # account's password: nothing here -- its sessions close.
        if (!is.null(cambio_en) && is.function(shared$sesion_renovar_login) &&
            identical(tolower(target_user), tolower(shared$current_user() %||% "")) &&
            identical(current_client_id(), tryCatch(shared$home_client_id(), error = function(e) NULL)))
          shared$sesion_renovar_login(cambio_en)
      }

      selected_user(NULL)
      showNotification(tr("niveles.usuarios.aviso.cambios_guardados"), type = "message", duration = 2)
      activity_refresh(activity_refresh() + 1L)
    }
    observeEvent(input$btn_save_perms, edicion_guardar())

    # ── Tier config section ───────────────────────────────────────────────────
    # Client tiers only: the config is the client's own, staff tiers are not its to set.
    TIER_META <- setNames(lapply(niveles_cliente(), nivel_nombre), niveles_cliente())

    selected_tier_rv <- reactiveVal(nivel_ti())

    observeEvent(input$btn_tier_prev, {
      tier_keys <- names(TIER_META)
      cur_idx   <- match(selected_tier_rv(), tier_keys)
      if (cur_idx > 1) {
        selected_tier_rv(tier_keys[cur_idx - 1])
        tier_config_locked(TRUE)
      }
    })

    observeEvent(input$btn_tier_next, {
      tier_keys <- names(TIER_META)
      cur_idx   <- match(selected_tier_rv(), tier_keys)
      if (cur_idx < length(tier_keys)) {
        selected_tier_rv(tier_keys[cur_idx + 1])
        tier_config_locked(TRUE)
      }
    })

    # ── Security panel (principal only) ─────────────────────────────────────────

    security_lock_refresh <- reactiveVal(0)   # bump to re-read lock file

    output$security_section <- renderUI({
      if (!isTRUE(is_principal())) {
        return(div(class = "alert alert-warning mt-3",
                   icon("lock"), " ", tr("niveles.bloqueadas.solo_principal")))
      }

      # Depends on the tier only: the locked accounts are a table of the
      # engine (tiers_bloqueadas_server), refreshed through its datos(), so
      # ↻ or a lock never rebuilds it (T28 P6).
      ns <- session$ns

      div(
        class = "mt-3",

        # ── Lock a new account ───────────────────────────────────────────────
        div(class = "card border-0 shadow-sm mb-3",
          div(class = "card-header py-2 fw-semibold",
              style = "background:var(--hd-aviso-suave);",
              tagList(icon("lock"), " ", tr("niveles.bloqueadas.titulo"))),
          div(class = "card-body",
            tags$p(class = "small text-muted",
                   tr("niveles.bloqueadas.ayuda")),
            fluidRow(
              column(4, {
                # Collect all active usernames across every registered client folder.
                # The username index only covers users created post-Stage 2; scanning
                # client folders directly gives complete coverage including legacy users.
                all_unames <- tryCatch({
                  registry  <- read_client_registry()
                  cids <- c("hd-admin",
                            registry$client_id[registry$status == "active"])
                  cids <- unique(cids)
                  names_per_client <- lapply(cids, function(cid) {
                    u <- tryCatch(auth_load_usuarios(client_id = cid),
                                  error = function(e) NULL)
                    if (is.null(u) || !nrow(u)) return(character(0))
                    active <- u[is.na(u$deleted) | u$deleted != TRUE, , drop = FALSE]
                    tolower(trimws(active$username))
                  })
                  sort(unique(unlist(names_per_client)))
                }, error = function(e) character(0))
                selectizeInput(
                  ns("sec_lock_user"),
                  label    = tr("niveles.usuarios.alta.usuario"),
                  choices  = all_unames,
                  multiple = TRUE,
                  options  = list(
                    placeholder    = tr("niveles.bloqueadas.usuario_ej"),
                    create         = TRUE,
                    maxItems       = 1L,
                    searchField    = "value",
                    dropdownParent = "body"
                  ),
                  width = "100%"
                )
              }),
              column(6, textInput(ns("sec_lock_reason"), tr("niveles.bloqueadas.motivo"), placeholder = tr("niveles.bloqueadas.motivo_ej"))),
              column(2,
                tags$div(style = "margin-top:26px;",
                  actionButton(ns("btn_lock_account"),
                               tagList(icon("lock"), " ", tr("niveles.bloqueadas.bloquear")),
                               class = "btn btn-warning btn-sm w-100")))
            )
          )
        ),

        # ── Currently locked accounts ────────────────────────────────────────
        div(class = "card border-0 shadow-sm",
          div(class = "card-header py-2 fw-semibold d-flex align-items-center justify-content-between",
              tagList(icon("shield-halved"), " ", tr("niveles.bloqueadas.actuales")),
              actionButton(ns("btn_sec_refresh"), tagList(icon("arrows-rotate")),
                           class = "btn btn-sm btn-outline-secondary")),
          div(class = "card-body p-0", tiers_bloqueadas_ui(ns("bloq")))
        )
      )
    })

    observeEvent(input$btn_sec_refresh, {
      security_lock_refresh(security_lock_refresh() + 1L)
    })

    observeEvent(input$btn_lock_account, {
      req(is_principal())
      username <- tolower(trimws(input$sec_lock_user  %||% ""))
      reason   <- trimws(input$sec_lock_reason %||% "")
      if (!nzchar(username)) {
        showNotification(tr("niveles.bloqueadas.aviso.falta_usuario"), type = "error"); return()
      }
      if (!nzchar(reason)) {
        showNotification(tr("niveles.bloqueadas.aviso.falta_motivo"), type = "error"); return()
      }
      current_viewer <- shared$current_user() %||% "unknown"
      existing <- tryCatch(read_emergency_lock(), error = function(e) .schema_emergency_lock())
      if (is.null(existing)) existing <- .schema_emergency_lock()
      if (any(tolower(existing$username) == username)) {
        showNotification(tr("niveles.bloqueadas.aviso.ya_bloqueado", usuario = username), type = "warning"); return()
      }
      new_row <- data.frame(
        username  = username,
        locked_at = Sys.time(),
        locked_by = current_viewer,
        reason    = reason,
        stringsAsFactors = FALSE
      )
      tryCatch({
        ya <- FALSE
        modificar_emergency_lock(function(l) {
          if (any(tolower(l$username) == username)) { ya <<- TRUE; return(l) }
          .hd_admin_agregar(l, new_row)
        })
        if (ya) {
          showNotification(tr("niveles.bloqueadas.aviso.ya_bloqueado", usuario = username), type = "warning"); return()
        }
        security_lock_refresh(security_lock_refresh() + 1L)
        updateSelectizeInput(session, "sec_lock_user", selected = character(0))
        updateTextInput(session, "sec_lock_reason", value = "")
        showNotification(tr("niveles.bloqueadas.aviso.bloqueada", usuario = username),
                         type = "message", duration = 4)
        log_action(user        = shared$current_user(),
                   module      = "seguridad",
                   action      = "emergency_lock",
                   description = paste0("Lock applied to '", username, "' — reason: ", reason),
                   target_id   = username,
                   s3_key      = "hd-admin/emergency_lock.rds",
                   client_id             = "hd-admin",
                   viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL))
        activity_refresh(activity_refresh() + 1L)
      }, error = function(e) {
        showNotification(tr("niveles.bloqueadas.aviso.error_bloquear", error = e$message), type = "error")
      })
    }, ignoreInit = TRUE)

    # ── Clientes panel (principal + hopdesk) ─────────────────────────────────

    clients_refresh         <- reactiveVal(0L)
    clientes_sin_dev_refresh <- reactiveVal(0L)
    requests_refresh        <- reactiveVal(0L)
    activity_refresh        <- reactiveVal(0L)
    solicitar_usuarios_sent <- reactiveVal(FALSE)  # session-level: TRUE after request sent

    # Seguridad › Cuentas bloqueadas: the table and its 🔓 (T28). Here, once
    # activity_refresh exists. Principal only, checked on the server.
    tiers_bloqueadas_server("bloq", shared, permitido = is_principal,
                            refresh = security_lock_refresh, actividad = activity_refresh)

    # The client's seats, from the accounts as they are now (not the
    # registry's current_users, which follows them after each save).
    cupo_rv <- reactive({
      cid <- current_client_id()
      if (!nzchar(cid %||% "") || identical(cid, "hd-admin")) return(NULL)
      clients_refresh()
      # A failed read (its req) must not take the button with it: no strip,
      # and the button falls back to the registry.
      u <- tryCatch(all_usuarios_rv(), error = function(e) NULL)
      cupo_cliente(u, tryCatch(read_client_registry(), error = function(e) NULL), cid)
    })
    output$cupo_ui <- renderUI({
      if (!isTRUE(puede_editar())) return(NULL)   # who may create accounts
      c <- cupo_rv()
      if (is.null(c)) return(NULL)
      nivel <- if (c$quedan <= 0L) "danger" else if (c$quedan <= 2L) "warning" else "primary"
      pct <- min(100, round(100 * c$usadas / c$tope))
      div(class = "card-body py-2 border-bottom hd-cupo",
        div(class = "d-flex flex-wrap gap-3 small mb-1",
          tags$span(tr("niveles.correo.limite.activos"), ": ", tags$strong(c$usadas)),
          tags$span(tr("niveles.correo.limite.limite"), ": ", tags$strong(c$tope)),
          tags$span(tr("niveles.correo.limite.disponibles"), ": ",
                    tags$strong(class = paste0("text-", nivel), c$quedan))),
        div(class = "progress", style = "height:6px;", role = "progressbar",
            `aria-valuenow` = c$usadas, `aria-valuemin` = 0, `aria-valuemax` = c$tope,
            `aria-label` = tr("niveles.cupo.barra", usadas = c$usadas, tope = c$tope),
            div(class = paste0("progress-bar bg-", nivel), style = sprintf("width:%d%%;", pct))),
        if (c$quedan <= 0L) tags$p(class = "small text-danger mb-0 mt-1", tr("niveles.cupo.lleno")),
        # The included Dev apart, never added to the seats (Luis 2026-12-21:
        # «que se sienta sutil … que viene incluido»; cuenta_dev_incluida()).
        tags$p(class = "small text-muted fst-italic mb-0 mt-1", tr("niveles.cupo.dev_incluida")))
    })

    # ── New-user button: dynamic based on client's remaining user slots ────────
    output$new_user_btn_ui <- renderUI({
      if (!isTRUE(puede_editar())) return(NULL)   # T167: only who may create
      ns <- session$ns
      cid <- current_client_id()

      # hd-admin has no user-limit concept — always show normal button
      if (!nzchar(cid) || cid == "hd-admin") {
        return(actionButton(ns("btn_new_user"),
                            tagList(icon("user-plus"), " ", tr("niveles.cupo.boton.nueva")),
                            class = "btn btn-sm btn-outline-primary"))
      }

      registry <- tryCatch(read_client_registry(), error = function(e) NULL)
      row <- if (!is.null(registry))
        registry[registry$client_id == cid, , drop = FALSE]
      else
        NULL

      # If registry entry missing, fall back to normal button
      if (is.null(row) || !nrow(row)) {
        return(actionButton(ns("btn_new_user"),
                            tagList(icon("user-plus"), " ", tr("niveles.cupo.boton.nueva")),
                            class = "btn btn-sm btn-outline-primary"))
      }

      # The same seats the strip shows (cupo_rv): the accounts as they are now.
      c <- cupo_rv()
      rem <- if (is.null(c)) as.integer(row$max_users[1]) - as.integer(row$current_users[1]) else c$quedan

      if (rem <= 0) {
        # At capacity: show "Solicitar usuarios" (or "Solicitud enviada" if already sent)
        if (isTRUE(solicitar_usuarios_sent())) {
          tags$span(class = "btn btn-sm btn-secondary disabled",
                    tagList(icon("check"), " ", tr("niveles.cupo.boton.enviada")))
        } else {
          actionButton(ns("btn_solicitar_usuarios"),
                       tagList(icon("hand-paper"), " ", tr("niveles.cupo.boton.solicitar")),
                       class = "btn btn-sm btn-warning")
        }
      } else if (rem <= 2) {
        # Warning zone: normal button with an amber badge showing slots left
        tagList(
          actionButton(ns("btn_new_user"),
                       tagList(icon("user-plus"), " ", tr("niveles.cupo.boton.nueva")),
                       class = "btn btn-sm btn-outline-warning"),
          tags$span(class = "badge bg-warning text-dark ms-1",
                    tagList(icon("triangle-exclamation"), " ", rem))
        )
      } else {
        actionButton(ns("btn_new_user"),
                     tagList(icon("user-plus"), " ", tr("niveles.cupo.boton.nueva")),
                     class = "btn btn-sm btn-outline-primary")
      }
    })

    observeEvent(input$btn_solicitar_usuarios, {
      cid <- current_client_id()
      req(nzchar(cid), cid != "hd-admin")
      req(!isTRUE(solicitar_usuarios_sent()))

      registry <- tryCatch(read_client_registry(), error = function(e) NULL)
      req(!is.null(registry))
      row <- registry[registry$client_id == cid, , drop = FALSE]
      req(nrow(row) == 1)

      dname   <- row$display_name[1]
      cur     <- as.integer(row$current_users[1])
      max     <- as.integer(row$max_users[1])
      contact <- row$contact_email[1] %||% ""

      # T74: it returns FALSE when the write fails; the user used to read
      # "sent" anyway.
      enviada <- append_hd_notification(
        type         = "user_request",
        client_id    = cid,
        message_text = sprintf("'%s' solicita más usuarios (%d/%d).", dname, cur, max),
        metadata     = list(current_users = cur, max_users = max, contact_email = contact)
      )
      if (!isTRUE(enviada)) {
        showNotification(tr("niveles.solicitudes.aviso.error_guardar"), type = "error", duration = NULL)
        return()
      }

      # Email to all HopDesk staff with can_manage_invites
      tryCatch({
        # Was filtering on hd_staff$can_manage_invites, which is a resolved
        # permission and not a column -- so this list was always empty and
        # the request never reached anyone. See hd_staff_emails_with_perm().
        staff_emails <- hd_staff_emails_with_perm("can_manage_invites")
        if (length(staff_emails)) {
          html <- email_user_request_html(dname, cur, max, contact, tema = correo_tema(cid))   # TEMA 6-9
          subj <- sprintf("[HopDesk] Solicitud de más usuarios — %s", dname)
          for (addr in staff_emails) send_email(addr, subj, html)
        }
      }, error = function(e) message("[LIMIT] user_request email failed: ", e$message))

      solicitar_usuarios_sent(TRUE)
      showNotification(
        tr("niveles.solicitudes.aviso.enviada_equipo"),
        type = "message", duration = 6
      )
      log_action(
        user        = shared$current_user(),
        module      = "usuarios",
        action      = "solicitar_usuarios",
        description = sprintf("'%s' solicitó aumento de límite (%d/%d)", dname, cur, max),
        target_id   = cid,
        s3_key      = paste0(cid, "/app_audit.rds"),
        client_id             = cid,
        viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL)
      )
      activity_refresh(activity_refresh() + 1L)
    }, ignoreInit = TRUE)

    # ── Every client has a Dev (Luis, 2026-12-21) ──────────────────────────
    # Staff, in Clientes: the active clients without a live Dev nor a pending
    # Dev invitation (one read per client, only while this tab is open).
    output$clientes_sin_dev_ui <- renderUI({
      clients_refresh(); clientes_sin_dev_refresh(); input$btn_clients_refresh
      req(isTRUE(viewer_is_staff()))
      reg <- tryCatch(leer_hd_admin("client_registry.rds", .schema_client_registry), error = function(e) NULL)
      if (is.null(reg)) return(NULL)
      activos <- reg[reg$status %in% "active", , drop = FALSE]
      r <- clientes_sin_dev(activos$client_id)
      if (!length(r$sin_dev)) return(NULL)
      nombres <- vapply(r$sin_dev, function(c) {
        n <- activos$display_name[match(c, activos$client_id)]; if (is.na(n) || !nzchar(n)) c else n
      }, character(1))
      div(class = "alert alert-warning d-flex gap-2 align-items-start py-2",
          icon("triangle-exclamation", class = "mt-1"),
          div(tags$strong(tr("niveles.dev.sin_dev_staff_titulo", n = as.character(length(nombres)))),
              tags$div(class = "small", paste(nombres, collapse = ", ")),
              tags$div(class = "small text-muted", tr("niveles.dev.sin_dev_staff_texto"))))
    })
    # Usuarios of a client: the same notice for that client, to whoever sees
    # the panel (its words say who can fix it).
    output$sin_dev_ui <- renderUI({
      cid <- current_client_id(); clientes_sin_dev_refresh()
      req(nzchar(cid %||% ""), !identical(cid, "hd-admin"))
      u <- all_usuarios_rv()
      req(is.data.frame(u))
      if (dev_vivo(u)) return(NULL)
      inv <- tryCatch(read_pending_invites(), error = function(e) NULL)
      if (invitacion_dev_pendiente(inv, cid)) return(NULL)
      clave <- if (nivel_ti() %in% niveles_invitables_por(current_tier())) "niveles.dev.sin_dev_tope"
               else if (isTRUE(viewer_is_staff())) "niveles.dev.sin_dev_staff_cliente" else "niveles.dev.sin_dev_cliente"
      div(class = "alert alert-warning d-flex gap-2 align-items-start py-2 mb-3",
          icon("triangle-exclamation", class = "mt-1"),
          div(tags$strong(tr("niveles.dev.sin_dev_titulo", nivel = nivel_nombre(nivel_ti()))),
              tags$div(class = "small", tr(clave, nivel = nivel_nombre(nivel_ti())))))
    })

    output$clients_section <- renderUI({
      if (!isTRUE(is_hopdesk()) && !isTRUE(is_principal())) {
        return(div(class = "alert alert-warning mt-3",
                   icon("lock"), " ", tr("niveles.clientes.solo_staff_principal")))
      }

      # Depends on the tier only: the pending requests and the registered
      # clients are tables of the engine (tiers_solicitudes_server,
      # tiers_clientes_server), refreshed through requests_refresh and
      # clients_refresh in their own datos() (T28 P6).
      ns <- session$ns

      div(
        class = "mt-3",

        # ── Toolbar ──────────────────────────────────────────────────────────
        div(class = "d-flex gap-2 mb-3",
          actionButton(ns("btn_new_client_req"),
                       tagList(icon("plus"), " ", tr("niveles.solicitudes.boton.nueva")),
                       class = "btn btn-primary btn-sm"),
          actionButton(ns("btn_clients_refresh"),
                       tagList(icon("arrows-rotate")),
                       class = "btn btn-outline-secondary btn-sm")
        ),
        uiOutput(ns("clientes_sin_dev_ui")),   # Luis 2026-12-21

        # ── Pending requests (principal only) ─────────────────────────────
        # Always there for Principal, with its own "none" message (T28 P8).
        if (isTRUE(is_principal())) {
          div(class = "card border-warning shadow-sm mb-3",
            div(class = "card-header py-2 fw-semibold",
                style = "background:var(--hd-aviso-suave);",
                tagList(icon("clock"), " ", tr("niveles.tablas.solicitudes.titulo"))),
            div(class = "card-body p-0", tiers_solicitudes_ui(ns("solic")))
          )
        },

        # ── Client registry table ─────────────────────────────────────────
        div(class = "card border-0 shadow-sm",
          div(class = "card-header py-2 fw-semibold",
              tagList(icon("list"), " ", tr("niveles.tablas.clientes.titulo"))),
          div(class = "card-body p-0", tiers_clientes_ui(ns("clientes"))))
      )
    })

    observeEvent(input$btn_clients_refresh, {
      clients_refresh(clients_refresh() + 1L)
      requests_refresh(requests_refresh() + 1L)
    })

    # ── New client request modal ──────────────────────────────────────────────
    observeEvent(input$btn_new_client_req, {
      req(is_hopdesk() || is_principal())
      ns <- session$ns
      showModal(modalDialog(
        title  = tagList(icon("building-user"), " ", tr("niveles.solicitudes.modal.titulo_nueva")),
        footer = tagList(
          modalButton(tr("niveles.solicitudes.modal.cancelar")),
          actionButton(ns("btn_submit_client_req"), tr("niveles.solicitudes.modal.enviar"),
                       class = "btn btn-primary")
        ),
        size = "m",
        textInput(ns("req_client_id"), tr("niveles.solicitudes.modal.id"),
                  placeholder = "acme-corp"),
        textInput(ns("req_display_name"), tr("niveles.solicitudes.modal.nombre"),
                  placeholder = tr("niveles.solicitudes.modal.nombre_ej")),
        textInput(ns("req_contact_email"), tr("niveles.solicitudes.modal.contacto"),
                  placeholder = "admin@acmecorp.com"),
        hd_numero_input(ns("req_max_users"), tr("niveles.clientes.limite_usuarios"), formato = "entero", value = 5, min = 1, max = 500),
        textAreaInput(ns("req_notes"), tr("niveles.solicitudes.modal.notas"), rows = 2)
      ))
    }, ignoreInit = TRUE)

    observeEvent(input$btn_submit_client_req, {
      req(is_hopdesk() || is_principal())
      cid_prop  <- tolower(trimws(input$req_client_id    %||% ""))
      dname     <- trimws(input$req_display_name %||% "")
      email     <- trimws(input$req_contact_email %||% "")
      notes     <- trimws(input$req_notes %||% "")
      # T66: the field no longer stops a text, a decimal or a number out of
      # 1..500; checked here. Empty or a text (NA) used to become 5 silently,
      # a decimal was truncated.
      rev_max <- hd_numero_revisar(input$req_max_users, tr("niveles.clientes.limite_usuarios"),
                                   min = 1, max = 500, entero = TRUE)
      if (!rev_max$ok) {
        showNotification(rev_max$aviso, type = "error"); return()
      }
      max_u     <- as.integer(rev_max$valor)

      if (!nzchar(cid_prop) || grepl("[^a-z0-9_-]", cid_prop)) {
        showNotification(tr("niveles.solicitudes.aviso.id_invalido"),
                         type = "error"); return()
      }
      if (!nzchar(dname)) {
        showNotification(tr("niveles.solicitudes.aviso.nombre_obligatorio"), type = "error"); return()
      }

      existing_reg <- tryCatch(read_client_registry(), error = function(e) .schema_client_registry())
      if (any(existing_reg$client_id == cid_prop)) {
        showNotification(tr("niveles.solicitudes.aviso.id_existe", id = cid_prop),
                         type = "error"); return()
      }
      existing_req <- tryCatch(read_client_requests(), error = function(e) .schema_client_requests())
      if (any(existing_req$client_id_proposed == cid_prop &
              existing_req$status == "pending")) {
        showNotification(tr("niveles.solicitudes.aviso.pendiente", id = cid_prop),
                         type = "warning"); return()
      }

      new_req <- data.frame(
        id                 = uuid::UUIDgenerate(),
        requested_by       = shared$current_user() %||% "unknown",
        client_id_proposed = cid_prop,
        display_name       = dname,
        contact_email      = email,
        max_users          = max_u,
        notes              = notes,
        status             = "pending",
        requested_at       = as.character(Sys.time()),
        reviewed_by        = NA_character_,
        reviewed_at        = NA_character_,
        rejection_reason   = NA_character_,
        stringsAsFactors   = FALSE
      )

      # On S3's current requests (CM13); the pending check runs again there.
      dup <- FALSE
      quien <- shared$current_user() %||% "unknown"
      casa  <- tryCatch(shared$home_client_id(), error = function(e) NULL)
      saved <- tryCatch({
        modificar_client_requests(function(r) {
          if (any(r$client_id_proposed == cid_prop & r$status == "pending")) { dup <<- TRUE; return(r) }
          .hd_admin_agregar(r, new_req)
        }, evento = evento_parte_de("solicitud_nuevo_cliente", "clientes", quien, casa)); TRUE
      }, error = function(e) { message("[CLIENTS] request save failed: ", e$message); FALSE })

      if (!saved) {
        showNotification(tr("niveles.solicitudes.aviso.error_guardar"), type = "error")
        return()
      }
      if (dup) {
        showNotification(tr("niveles.solicitudes.aviso.pendiente", id = cid_prop),
                         type = "warning"); return()
      }
      removeModal()
      requests_refresh(requests_refresh() + 1L)
      showNotification(tr("niveles.solicitudes.aviso.enviada", id = cid_prop),
                       type = "message", duration = 4)
      message(sprintf("[CLIENTS] Solicitud de cliente '%s' guardada por %s", cid_prop, quien))
      log_action(user        = quien,
                 module      = "clientes",
                 action      = "solicitud_nuevo_cliente",
                 description = paste0("Solicitud para '", cid_prop, "' (", dname, ")"),
                 target_id   = cid_prop,
                 s3_key      = "hd-admin/client_requests.rds",
                 metadata    = list(cliente = cid_prop, nombre = dname, contacto = email,
                                    limite = max_u, solicitud = new_req$id),
                 client_id             = "hd-admin",
                 viewer_home_client_id = casa)
      activity_refresh(activity_refresh() + 1L)
      avisar_staff_alta("solicitud", list(cliente = dname, id = cid_prop, contacto = email,
                                          limite = max_u, por = quien), quien = quien, casa = casa)
      avisar_cliente_alta("solicitud", dname, cid_prop, email, quien = quien, casa = casa)   # Luis 2026-12-21
    }, ignoreInit = TRUE)

    # ── Review request modal (principal only) ─────────────────────────────────
    # Opened by ℹ or a double click on a pending request (T28): the table
    # names the request by its id.
    solicitudes_t <- tiers_solicitudes_server("solic", permitido = is_principal, refresh = requests_refresh)
    observeEvent(solicitudes_t$revisar(), {
      req(is_principal())
      rid <- solicitudes_t$revisar()$id
      req(nzchar(rid %||% ""))
      reqs <- tryCatch(read_client_requests(), error = function(e) NULL)
      req(!is.null(reqs))
      row <- reqs[reqs$id == rid, , drop = FALSE]
      req(nrow(row) == 1)
      ns <- session$ns

      showModal(modalDialog(
        title  = tagList(icon("magnifying-glass"), " ", tr("niveles.solicitudes.modal.titulo_revisar")),
        footer = tagList(
          modalButton(tr("niveles.solicitudes.modal.cerrar")),
          actionButton(ns("btn_reject_req"),  tr("niveles.solicitudes.modal.rechazar"), class = "btn btn-outline-danger"),
          actionButton(ns("btn_approve_req"), tr("niveles.solicitudes.modal.aprobar"),  class = "btn btn-success")
        ),
        size = "m",
        tags$dl(class = "row mb-0",
          tags$dt(class="col-sm-4", tr("niveles.solicitudes.modal.id")),       tags$dd(class="col-sm-8", tags$code(row$client_id_proposed)),
          tags$dt(class="col-sm-4", tr("niveles.solicitudes.modal.nombre")),   tags$dd(class="col-sm-8", row$display_name),
          tags$dt(class="col-sm-4", tr("niveles.solicitudes.modal.contacto")), tags$dd(class="col-sm-8", row$contact_email %||% "—"),
          tags$dt(class="col-sm-4", tr("niveles.solicitudes.modal.limite")),   tags$dd(class="col-sm-8", row$max_users),
          tags$dt(class="col-sm-4", tr("niveles.solicitudes.modal.solicitado_por")), tags$dd(class="col-sm-8", row$requested_by),
          tags$dt(class="col-sm-4", tr("niveles.solicitudes.modal.notas")),    tags$dd(class="col-sm-8", row$notes %||% "—")
        ),
        tags$hr(),
        textAreaInput(ns("review_rejection_reason"), tr("niveles.solicitudes.modal.motivo"), rows = 2)
      ))

      # Store the request id for the approve/reject handlers
      session$userData$reviewing_req_id <- rid
    }, ignoreInit = TRUE)

    # The review's two buttons (Aprobar / Rechazar) start here. Every press
    # leaves a [CLIENTS] line in the server's log, and every stop says why:
    # on screen (dictionary), in the log and in hd-admin's activity
    # (<accion>_fallido). They used to stop on silent req()s, so «pulsé
    # Aprobar y no pasó nada» could not be told from «no lo pulsé»
    # (grupo-colibri, 2026-12-18). NULL = stopped; else what the step needs.
    .solic_revision <- function(accion) {
      quien <- shared$current_user() %||% "unknown"
      casa  <- tryCatch(shared$home_client_id(), error = function(e) NULL)
      rid   <- session$userData$reviewing_req_id %||% ""
      message(sprintf("[CLIENTS] %s: %s, solicitud '%s'", accion, quien, rid))
      cortar <- function(clave, motivo, cid = NA_character_, ...) {
        message(sprintf("[CLIENTS] %s detenido (%s, solicitud '%s'): %s", accion, quien, rid, motivo))
        showNotification(tr(clave, ...), type = "error", duration = 8)
        log_action(user        = quien,
                   module      = "clientes",
                   action      = paste0(accion, "_fallido"),
                   description = sprintf("No se completó para '%s': %s", if (is.na(cid)) rid else cid, motivo),
                   target_id   = if (is.na(cid)) rid else cid,
                   s3_key      = "hd-admin/client_requests.rds",
                   metadata    = list(cliente = cid, solicitud = rid, motivo = motivo),
                   client_id             = "hd-admin",
                   viewer_home_client_id = casa)
        activity_refresh(activity_refresh() + 1L)
        invisible(NULL)
      }
      if (!isTRUE(staff_perms()$can_approve_clients))
        return(cortar("niveles.solicitudes.aviso.sin_permiso", "la cuenta no tiene can_approve_clients"))
      if (!nzchar(rid))
        return(cortar("niveles.solicitudes.aviso.sin_solicitud", "ninguna solicitud abierta en la ventana"))
      # Strict (leer_hd_admin): read_client_requests() turns a failed read
      # into an empty table, which read here as «that request is gone».
      reqs <- tryCatch(leer_hd_admin("client_requests.rds", .schema_client_requests), error = function(e) {
        message("[CLIENTS] client_requests: ", conditionMessage(e)); NULL })
      if (is.null(reqs))
        return(cortar("niveles.hdadmin.no_se_leyo", "no se pudo leer client_requests"))
      idx <- which(reqs$id == rid)
      if (length(idx) != 1L)
        return(cortar("niveles.solicitudes.aviso.ya_no_esta", sprintf("%d solicitudes con ese id", length(idx))))
      row <- reqs[idx, , drop = FALSE]
      # Already resolved (another session, a double press): nothing again.
      if (!identical(row$status, "pending"))
        return(cortar("niveles.solicitudes.aviso.ya_resuelta", paste("ya estaba", row$status),
                      cid = row$client_id_proposed,
                      estado = tr(paste0("niveles.solicitudes.estado.", row$status))))
      list(quien = quien, casa = casa, rid = rid, row = row, cortar = cortar)
    }

    observeEvent(input$btn_approve_req, {
      v <- .solic_revision("aprobacion_cliente")   # the permission and the request, refused and logged there
      if (is.null(v)) return()
      if (!credencial_fresca(session, "aprobar_cliente", "btn_approve_req")) return()   # 12 h: fingerprint again
      row <- v$row; rid <- v$rid; reviewer <- v$quien
      cliente <- row$client_id_proposed

      # 0. The registry, read strictly: if it cannot be read, nothing is done
      #    (CM13); if the client already exists, its folder must not be reset.
      existe <- tryCatch(
        cliente %in% leer_hd_admin("client_registry.rds", .schema_client_registry)$client_id,
        error = function(e) { message("[CLIENTS] registry read failed: ", e$message); NA })
      if (is.na(existe))
        return(v$cortar("niveles.hdadmin.no_se_leyo", "no se pudo leer client_registry", cid = cliente))
      if (existe)
        return(v$cortar("niveles.hdadmin.cliente_existe", "ya está en el registro", cid = cliente, cliente = cliente))

      # 1. Initialize S3 folder. A folder with data, or one that can't be
      #    checked, stops here with its own notice (CM25); nothing was written.
      init_error <- tryCatch({
        initialize_client_folder(cliente, created_by = reviewer); NULL
      }, error = function(e) {
        message("[CLIENTS] initialize_client_folder failed: ", e$message); e
      })
      if (!is.null(init_error))
        return(v$cortar(init_cliente_aviso(init_error), paste("carpeta:", conditionMessage(init_error)),
                        cid = cliente, cliente = cliente))
      log_action(user        = reviewer,
                 module      = "clientes",
                 action      = "carpeta_cliente_creada",
                 description = paste0("Carpeta del cliente '", cliente, "' creada"),
                 target_id   = cliente,
                 s3_key      = paste0(cliente, "/"),
                 metadata    = list(cliente = cliente, solicitud = rid),
                 client_id             = "hd-admin",
                 viewer_home_client_id = v$casa)
      # 1b. A new client starts on the Marca theme (Luis, F0 decision 3); the
      #     ones that exist keep what they see (HD_TEMA_OMISION unchanged). A
      #     theme already chosen is kept. Never stops the approval: without
      #     it the client sees the system's default, and can choose later.
      tryCatch(modificar_group_config(function(cfg) {
        if (is.na(cfg$tema %||% NA_character_)) cfg$tema <- TEMA_CLIENTE_NUEVO
        cfg
      }, client_id = cliente, evento = evento_parte_de("aprobacion_cliente", "clientes", reviewer, v$casa)),
      error = function(e) message("[CLIENTS] the new client's theme was not set: ", conditionMessage(e)))

      # 2. Add to client_registry, on S3's current registry
      new_entry <- data.frame(
        client_id     = cliente,
        display_name  = row$display_name,
        max_users     = row$max_users,
        current_users = 0L,
        contact_email = row$contact_email %||% NA_character_,
        status        = "active",
        created_at    = as.character(Sys.time()),
        created_by    = reviewer,
        stringsAsFactors = FALSE
      )
      saved_reg <- tryCatch({
        modificar_client_registry(function(registry) {
          if (new_entry$client_id %in% registry$client_id) return(registry)
          .hd_admin_agregar(registry, new_entry)
        }, evento = evento_parte_de("aprobacion_cliente", "clientes", reviewer, v$casa)); TRUE
      }, error = function(e) { message("[CLIENTS] registry save failed: ", e$message); FALSE })
      # The folder stays (empty): pressing Aprobar again keeps it and goes on.
      if (!saved_reg)
        return(v$cortar("niveles.solicitudes.aviso.error_registro", "no se guardó client_registry", cid = cliente))

      # 3. Update request status
      req_ok <- tryCatch({
        modificar_client_requests(function(r) {
          i <- which(r$id == rid)
          r$status[i]      <- "approved"
          r$reviewed_by[i] <- reviewer
          r$reviewed_at[i] <- as.character(Sys.time())
          r
        }, evento = evento_parte_de("aprobacion_cliente", "clientes", reviewer, v$casa)); TRUE
      }, error = function(e) { message("[CLIENTS] request update failed: ", e$message); FALSE })
      # The client exists already; only the request's status could not be saved.
      if (!req_ok) showNotification(tr("niveles.hdadmin.no_se_guardo"), type = "warning", duration = 6)

      removeModal()
      clients_refresh(clients_refresh()   + 1L)
      requests_refresh(requests_refresh() + 1L)
      showNotification(tr("niveles.solicitudes.aviso.aprobado", id = cliente),
                       type = "message", duration = 5)
      message(sprintf("[CLIENTS] Cliente '%s' aprobado por %s", cliente, reviewer))
      # client_id is the NEW client (row$client_id_proposed), not "hd-admin" --
      # initialize_client_folder() above has already created that client's
      # own app_audit.rds. viewer_home_client_id stays the reviewer's real
      # home (hd-admin for staff/principal); log_action()'s own dual-write
      # (home_cid != cid) then files this in BOTH hd-admin's log (Hopdesk's
      # own record of "we approved this client") AND the new client's own
      # log -- otherwise their own genesis event, the one entry that would
      # explain their own existence, was never visible to them (found
      # 2026-09-04 auditing Grupo/tiers_module.R activity logging).
      log_action(user        = reviewer,
                 module      = "clientes",
                 action      = "aprobacion_cliente",
                 description = paste0("Cliente '", row$client_id_proposed,
                                      "' (", row$display_name, ") aprobado"),
                 target_id   = row$client_id_proposed,
                 s3_key      = "hd-admin/client_registry.rds",
                 metadata    = list(cliente = cliente, nombre = row$display_name, limite = row$max_users,
                                    contacto = row$contact_email, solicitud = rid,
                                    solicitado_por = row$requested_by, estado_guardado = isTRUE(req_ok)),
                 client_id             = row$client_id_proposed,
                 viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL))
      activity_refresh(activity_refresh() + 1L)
      session$userData$reviewing_req_id <- NULL
      avisar_staff_alta("aprobado", list(cliente = row$display_name, id = cliente, contacto = row$contact_email,
                                         limite = row$max_users, por = reviewer), quien = reviewer, casa = v$casa)
      avisar_cliente_alta("aprobado", row$display_name, cliente, row$contact_email, quien = reviewer, casa = v$casa,
                          tema = tryCatch(correo_tema(cliente), error = function(e) NULL))   # Luis 2026-12-21
      # Every client has a Dev (Luis, 2026-12-21): the approval invites it, to
      # the request's contact e-mail. Never stops the approval (the client is
      # already created): without it, the "sin Dev" notice says what is missing.
      dev <- tryCatch(invitar_dev_cliente(cliente, row$display_name, row$contact_email, por = reviewer,
                                          por_nivel = current_tier(), session = session,
                                          evento = evento_parte_de("aprobacion_cliente", "clientes", reviewer, v$casa)),
                      error = function(e) { message("[CLIENTS] Dev invitation failed: ", conditionMessage(e)); NULL })
      if (is.null(dev)) {
        showNotification(tr("niveles.dev.no_invitado"), type = "warning", duration = 10)
      } else {
        showNotification(tr(if (dev$enviado) "niveles.dev.invitado_ok" else "niveles.dev.invitado_sin_correo",
                            correo = tolower(trimws(row$contact_email))), type = "message", duration = 8)
        tryCatch(log_action(user = reviewer, module = "clientes", action = "invitacion_dev_cliente",
                            description = tr("niveles.dev.log", cliente = cliente),
                            target_id = cliente, s3_key = "hd-admin/pending_invites.rds",
                            metadata = list(cliente = cliente, tier = nivel_ti(), correo_enviado = dev$enviado),
                            client_id = cliente, viewer_home_client_id = v$casa),
                 error = function(e) message("[CLIENTS] Dev invitation not logged: ", conditionMessage(e)))
      }
      clientes_sin_dev_refresh(clientes_sin_dev_refresh() + 1L)
    }, ignoreInit = TRUE)

    observeEvent(input$btn_reject_req, {
      v <- .solic_revision("rechazo_cliente")
      if (is.null(v)) return()
      row <- v$row; rid <- v$rid; reviewer <- v$quien
      reason <- trimws(input$review_rejection_reason %||% "")

      saved <- tryCatch({
        modificar_client_requests(function(r) {
          i <- which(r$id == rid)
          r$status[i]           <- "rejected"
          r$reviewed_by[i]      <- reviewer
          r$reviewed_at[i]      <- as.character(Sys.time())
          r$rejection_reason[i] <- if (nzchar(reason)) reason else NA_character_
          r
        }, evento = evento_parte_de("rechazo_cliente", "clientes", reviewer, v$casa)); TRUE
      },
                        error = function(e) { message("[CLIENTS] reject save failed: ", e$message); FALSE })
      if (!saved)
        return(v$cortar("niveles.solicitudes.aviso.error_rechazo", "no se guardó client_requests",
                        cid = row$client_id_proposed))
      removeModal()
      requests_refresh(requests_refresh() + 1L)
      showNotification(tr("niveles.solicitudes.aviso.rechazada", id = row$client_id_proposed),
                       type = "warning", duration = 4)
      message(sprintf("[CLIENTS] Solicitud '%s' rechazada por %s", row$client_id_proposed, reviewer))
      log_action(user        = reviewer,
                 module      = "clientes",
                 action      = "rechazo_cliente",
                 description = paste0("Solicitud '", row$client_id_proposed, "' rechazada",
                                      if (nzchar(reason)) paste0(" — motivo: ", reason) else ""),
                 target_id   = row$client_id_proposed,
                 s3_key      = "hd-admin/client_requests.rds",
                 metadata    = list(cliente = row$client_id_proposed, nombre = row$display_name,
                                    solicitud = rid, solicitado_por = row$requested_by,
                                    motivo = if (nzchar(reason)) reason else NULL),
                 client_id             = "hd-admin",
                 viewer_home_client_id = v$casa)
      activity_refresh(activity_refresh() + 1L)
      session$userData$reviewing_req_id <- NULL
    }, ignoreInit = TRUE)

    # ── Client edit modal (display_name, contact_email, max_users) ───────────
    pending_client_edit <- reactiveVal(NULL)   # stores validated edit before confirmation

    # The registered clients' table (T28): ✎ and 📇 name the client by its id.
    clientes_t <- tiers_clientes_server("clientes", refresh = clients_refresh,
                                        permitido = reactive(isTRUE(is_hopdesk()) || isTRUE(is_principal())))

    observeEvent(clientes_t$editar(), {
      req(is_hopdesk() || is_principal())
      cid <- clientes_t$editar()$id
      req(nzchar(cid %||% ""))
      ns <- session$ns

      registry <- tryCatch(read_client_registry(), error = function(e) NULL)
      req(!is.null(registry))
      row <- registry[registry$client_id == cid, , drop = FALSE]
      req(nrow(row) == 1)

      showModal(modalDialog(
        title  = tagList(icon("pencil"), " ", tr("niveles.clientes.editar.titulo", cliente = row$display_name[1])),
        footer = tagList(
          modalButton(tr("comun.cancelar")),
          actionButton(ns("btn_save_client_edit"), tagList(icon("floppy-disk"), " ", tr("niveles.usuarios.guardar_cambios")),
                       class = "btn btn-primary btn-sm")
        ),
        size = "m", easyClose = FALSE,
        textInput(ns("edit_display_name"), tr("niveles.clientes.editar.nombre"),
                  value = row$display_name[1]),
        textInput(ns("edit_contact_email"), tr("niveles.clientes.editar.correo"),
                  value = row$contact_email[1] %||% ""),
        hd_numero_input(ns("edit_max_users"), tr("niveles.clientes.limite_usuarios"), formato = "entero",
                        value = row$max_users[1], min = 1L, max = 500L, step = 1L),
        tags$p(class = "text-muted small mt-2",
               tagList(icon("info-circle"),
                       " ", tr("niveles.clientes.editar.limite_ayuda")))
      ))
      session$userData$editing_client_id <- cid
    }, ignoreInit = TRUE)

    observeEvent(input$btn_save_client_edit, {
      req(is_hopdesk() || is_principal())
      cid <- session$userData$editing_client_id %||% ""
      req(nzchar(cid))
      ns <- session$ns

      new_dname   <- trimws(input$edit_display_name  %||% "")
      new_contact <- trimws(input$edit_contact_email %||% "")
      # T66: the field no longer stops a text, a decimal or more than 500;
      # checked here. Empty or a text (NA) used to become 1 silently (and
      # opened the panel to deactivate accounts), a decimal was truncated.
      # Below 1 keeps its own aviso (limite_minimo) next.
      rev_max <- hd_numero_revisar(input$edit_max_users, tr("niveles.clientes.limite_usuarios"),
                                   max = 500, entero = TRUE)
      if (!rev_max$ok) {
        showNotification(rev_max$aviso, type = "error"); return()
      }
      new_max     <- as.integer(rev_max$valor)

      if (!nzchar(new_dname)) {
        showNotification(tr("niveles.clientes.aviso.nombre_vacio"), type = "error"); return()
      }
      if (is.na(new_max) || new_max < 1L) {
        showNotification(tr("niveles.clientes.aviso.limite_minimo"), type = "error"); return()
      }

      registry <- tryCatch(read_client_registry(), error = function(e) NULL)
      req(!is.null(registry))
      row <- registry[registry$client_id == cid, , drop = FALSE]
      req(nrow(row) == 1)
      old_max <- as.integer(row$max_users[1])
      cur     <- as.integer(row$current_users[1])

      needs_deact <- new_max < cur

      # Load active users for the deactivation panel (if needed)
      active_users <- if (needs_deact) {
        tryCatch({
          u <- auth_load_usuarios(client_id = cid)
          # The included Dev takes no seat, so it is never on the list to
          # deactivate (Luis 2026-12-21; cuenta_dev_incluida()).
          u[(is.na(u$deleted) | u$deleted != TRUE) & !u$account_code %in% cuenta_dev_incluida(u), , drop = FALSE]
        }, error = function(e) NULL)
      } else NULL

      pending_client_edit(list(
        client_id    = cid,
        display_name = new_dname,
        contact_email = new_contact,
        new_max_users = new_max,
        old_max_users = old_max,
        current_users = cur,
        needs_deact   = needs_deact,
        active_users  = active_users,
        original_reg_row = row   # for rollback
      ))

      removeModal()

      # Build choices for deactivation checklist (values = account_code)
      deact_choices <- if (needs_deact && !is.null(active_users) && nrow(active_users)) {
        setNames(
          active_users$account_code,
          paste0(active_users$display_name %||% active_users$username,
                 " (@", active_users$username, ")")
        )
      } else NULL

      showModal(modalDialog(
        title     = tagList(icon("exclamation-triangle"), " ", tr("niveles.clientes.confirmar.titulo")),
        footer    = tagList(
          modalButton(tr("comun.cancelar")),
          actionButton(ns("btn_confirm_limit_change"),
                       tagList(icon("check"), " ", tr("comun.confirmar")),
                       class = "btn btn-warning btn-sm")
        ),
        size      = "m",
        easyClose = FALSE,

        tags$dl(class = "row mb-2",
          tags$dt(class = "col-sm-5", tr("niveles.clientes.confirmar.cliente")),
          tags$dd(class = "col-sm-7", row$display_name[1]),
          if (new_dname != row$display_name[1]) tagList(
            tags$dt(class = "col-sm-5", tr("niveles.clientes.confirmar.nuevo_nombre")),
            tags$dd(class = "col-sm-7", new_dname)
          ),
          if (old_max != new_max) tagList(
            tags$dt(class = "col-sm-5", tr("niveles.clientes.limite_usuarios")),
            tags$dd(class = "col-sm-7",
              tagList(
                tags$span(class = "text-muted", old_max), " → ",
                tags$strong(
                  style = if (new_max < old_max) "color:var(--hd-peligro)" else "color:var(--hd-leg-exito-16a34a)",
                  new_max
                )
              )
            )
          )
        ),

        # Deactivation panel — only when new limit < current users
        if (needs_deact && !is.null(deact_choices)) {
          div(class = "alert alert-warning mt-2 mb-0",
            tags$p(class = "fw-semibold mb-2",
                   tagList(icon("triangle-exclamation"),
                           " ", tr("niveles.clientes.confirmar.excede", tope = as.integer(new_max),
                                   activos = as.integer(cur)))),
            tags$p(class = "small mb-2",
                   tr("niveles.clientes.confirmar.seleccionar")),
            checkboxGroupInput(
              ns("limit_confirm_keep"),
              label    = tr("niveles.clientes.confirmar.mantener"),
              choices  = deact_choices,
              selected = active_users$account_code   # all start checked
            ),
            uiOutput(ns("limit_confirm_counter"))
          )
        }
      ))
    }, ignoreInit = TRUE)

    # Reactive counter and button gate for the deactivation checklist
    observe({
      p <- pending_client_edit()
      req(!is.null(p), isTRUE(p$needs_deact))
      keep  <- input$limit_confirm_keep %||% character(0)
      ok    <- length(keep) <= as.integer(p$new_max_users)
      shinyjs::toggleState("btn_confirm_limit_change", condition = ok)
    })

    output$limit_confirm_counter <- renderUI({
      p <- pending_client_edit()
      req(!is.null(p), isTRUE(p$needs_deact))
      keep  <- input$limit_confirm_keep %||% character(0)
      n_keep <- length(keep)
      n_max  <- as.integer(p$new_max_users)
      color  <- if (n_keep <= n_max) "text-success" else "text-danger"
      tags$p(class = paste("small fw-semibold mt-1", color),
             tr("niveles.clientes.confirmar.contador", n = n_keep,
                total = as.integer(p$current_users), tope = n_max))
    })

    observeEvent(input$btn_confirm_limit_change, {
      req(is_hopdesk() || is_principal())
      p <- pending_client_edit()
      req(!is.null(p))

      cid      <- p$client_id
      new_max  <- as.integer(p$new_max_users)
      old_max  <- as.integer(p$old_max_users)
      reviewer <- shared$current_user() %||% "unknown"
      now_str  <- as.character(Sys.time())

      # ── Step A: deactivate unchecked users (if needed) ────────────────────
      deact_names <- character(0)
      if (isTRUE(p$needs_deact)) {
        keep_codes <- input$limit_confirm_keep %||% character(0)
        if (length(keep_codes) > new_max) {
          showNotification(
            tr("niveles.clientes.aviso.maximo_cuentas", n = as.character(new_max)), type = "error")
          return()
        }
        usuarios_orig <- tryCatch(
          auth_load_usuarios(client_id = cid), error = function(e) NULL)
        if (is.null(usuarios_orig)) {
          showNotification(tr("niveles.clientes.aviso.error_leer_usuarios"), type = "error"); return()
        }
        usuarios_new  <- usuarios_orig
        active_codes  <- p$active_users$account_code
        to_deact_idx  <- which(
          usuarios_new$account_code %in% active_codes &
          !usuarios_new$account_code %in% keep_codes
        )
        if (length(to_deact_idx)) {
          usuarios_new$deleted[to_deact_idx]    <- TRUE
          usuarios_new$deleted_at[to_deact_idx] <- now_str
          usuarios_new$activo[to_deact_idx]     <- FALSE
          # T166b: deleted by the limit, not by a person: the name stays
          # reserved (the screen promises no data is lost, and the rollback
          # below brings the accounts back).
          if (!"desactivada_por_limite" %in% names(usuarios_new)) usuarios_new$desactivada_por_limite <- FALSE
          usuarios_new$desactivada_por_limite[to_deact_idx] <- TRUE
          deact_names <- paste0(
            usuarios_new$display_name[to_deact_idx] %||%
            usuarios_new$username[to_deact_idx],
            " (@", usuarios_new$username[to_deact_idx], ")")
        }
        perdidos <- usuarios_niveles_perdidos(usuarios_orig, usuarios_new)
        if (length(perdidos)) {
          showNotification(
            tr("niveles.clientes.aviso.falta_nivel", nivel = nivel_nombre(perdidos[[1]])),
            type = "error", duration = 6)
          return()
        }
        # T72-H: a staff-only trace of this write (the change's rows are
        # cambio_limite_usuarios and the per-user ones below, after step B).
        parte_limite <- evento_parte_de("cambio_limite_usuarios", "clientes", reviewer,
                                        tryCatch(shared$home_client_id(), error = function(e) NULL))
        ok_users <- tryCatch({
          auth_save_usuarios(usuarios_new, client_id = cid, base = usuarios_orig, evento = parte_limite); TRUE
        }, error = function(e) { message("[CLIENTS] deact save failed: ", e$message); FALSE })
        if (!ok_users) {
          showNotification(tr("niveles.clientes.aviso.error_desactivar"),
                           type = "error"); return()
        }
      }

      # ── Step B: update registry (max_users + display_name + contact_email) ─
      # On S3's current registry (CM13): a failed read saves nothing.
      reg_found <- FALSE
      ok_reg <- tryCatch({
        modificar_client_registry(function(registry) {
          reg_idx <- which(registry$client_id == cid)
          if (!length(reg_idx)) return(registry)
          reg_found <<- TRUE
          registry$display_name[reg_idx]  <- p$display_name
          registry$contact_email[reg_idx] <- p$contact_email
          registry$max_users[reg_idx]     <- new_max
          registry
        }, evento = evento_parte_de("cambio_limite_usuarios", "clientes", reviewer,
                                    tryCatch(shared$home_client_id(), error = function(e) NULL))); TRUE
      }, error = function(e) { message("[CLIENTS] reg save failed: ", e$message); FALSE })
      # T72-H: a rollback says so in the log (it used to be only a console
      # message), and no account is logged as deactivated.
      ev_revertido <- list(accion = "cambio_limite_revertido", modulo = "clientes", usuario = reviewer,
                           home = tryCatch(shared$home_client_id(), error = function(e) NULL),
                           descripcion = tr("niveles.clientes.log.limite_revertido", cliente = cid),
                           target_id = cid)
      if (ok_reg && !reg_found) {
        if (isTRUE(p$needs_deact)) {
          tryCatch(auth_save_usuarios(usuarios_orig, client_id = cid, base = usuarios_new, evento = ev_revertido),
                   error = function(e) message("[CLIENTS] rollback failed: ", e$message))
        }
        showNotification(tr("niveles.clientes.aviso.no_encontrado"), type = "error"); return()
      }
      if (!ok_reg) {
        # Rollback Step A: restore original usuarios
        if (isTRUE(p$needs_deact)) {
          tryCatch(auth_save_usuarios(usuarios_orig, client_id = cid, base = usuarios_new, evento = ev_revertido),
                   error = function(e) message("[CLIENTS] rollback failed: ", e$message))
        }
        showNotification(tr("niveles.clientes.aviso.error_revertido"),
                         type = "error"); return()
      }

      # Per-user audit entries (T72-H: only now, once step B held -- a
      # rollback above leaves none; their words are the ones of always).
      if (isTRUE(p$needs_deact)) {
        for (i in seq_along(to_deact_idx)) {
          log_action(user        = reviewer,
                     module      = "clientes",
                     action      = "user_deactivated_by_limit_reduction",
                     description = paste0("Cuenta '",
                       usuarios_new$username[to_deact_idx[i]],
                       "' desactivada por reducción de límite en '", cid, "'"),
                     target_id   = usuarios_new$account_code[to_deact_idx[i]],
                     s3_key      = paste0(cid, "/usuarios.rds"),
                     # T87: the client's neutral line names the account.
                     metadata    = list(nombre = usuarios_new$display_name[to_deact_idx[i]] %||% usuarios_new$username[to_deact_idx[i]]),
                     client_id             = cid,
                     viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL))
        }
      }

      # ── Step C: recompute current_users ───────────────────────────────────
      tryCatch(update_client_user_count(cid),
               error = function(e) message("[CLIENTS] count update failed: ", e$message))

      # ── Audit log (both hd-admin and client logs) ─────────────────────────
      limit_meta <- list(old_max_users = old_max, new_max_users = new_max,
                         changed_by = reviewer, deactivated_count = length(deact_names))
      log_action(user        = reviewer,
                 module      = "clientes",
                 action      = "cambio_limite_usuarios",
                 description = sprintf("Límite de '%s' cambiado de %d a %d por %s",
                                       cid, old_max, new_max, reviewer),
                 target_id   = cid,
                 s3_key      = "hd-admin/client_registry.rds",
                 client_id             = "hd-admin",
                 viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL),
                 metadata    = limit_meta)
      log_action(user        = reviewer,
                 module      = "clientes",
                 action      = "cambio_limite_usuarios",
                 description = sprintf("Límite cambiado de %d a %d por %s",
                                       old_max, new_max, reviewer),
                 target_id   = cid,
                 s3_key      = paste0(cid, "/app_audit.rds"),
                 client_id             = cid,
                 viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL),
                 metadata    = limit_meta)

      removeModal()
      pending_client_edit(NULL)
      clients_refresh(clients_refresh() + 1L)
      activity_refresh(activity_refresh() + 1L)
      showNotification(
        tr("niveles.clientes.aviso.limite_actualizado", cliente = p$display_name, n = as.character(new_max)),
        type = "message", duration = 4)

      # ── 3.7: notify all principal-tier accounts ───────────────────────────
      tryCatch(
        notify_limit_change_to_principals(
          client_id   = cid,
          client_name = p$display_name,
          old_limit   = old_max,
          new_limit   = new_max,
          changed_by  = reviewer,
          deactivated = deact_names
        ),
        error = function(e) message("[CLIENTS] principal notify failed: ", e$message)
      )
    }, ignoreInit = TRUE)

    # ── Contacts modal ───────────────────────────────────────────────────────
    contacts_client_rv <- reactiveVal(NULL)  # client_id whose contacts are open
    contacts_refresh   <- reactiveVal(0L)

    # The open client's active contacts (T28): ⊘ desactivar, confirmed in the
    # bar, names the contact by its id.
    contactos_t <- tiers_contactos_server("contactos", cliente = contacts_client_rv, refresh = contacts_refresh,
                                          permitido = reactive(isTRUE(is_hopdesk()) || isTRUE(is_principal())))

    observeEvent(clientes_t$contactos(), {
      req(is_hopdesk() || is_principal())
      cid <- clientes_t$contactos()$id
      req(nzchar(cid %||% ""))
      contacts_client_rv(cid)
      contacts_refresh(contacts_refresh() + 1L)
      ns <- session$ns

      registry <- tryCatch(read_client_registry(), error = function(e) .schema_client_registry())
      row      <- registry[registry$client_id == cid, , drop = FALSE]
      dname    <- if (nrow(row)) row$display_name[1] else cid

      # hd_modal (T28 P5): almost the whole window, ✕ at the top. The table
      # is fixed (its datos() follows contacts_refresh); the form below is
      # never rebuilt -- adding a contact empties it.
      showModal(hd_modal(
        titulo = tagList(icon("address-book"), " ",
                         gsub("{cliente}", dname, tr("niveles.tablas.contactos.titulo"), fixed = TRUE)),
        div(class = "mb-3", tiers_contactos_ui(ns("contactos"))),
        .tiers_contactos_form(ns)
      ))
    }, ignoreInit = TRUE)

    .tiers_contactos_form <- function(ns) {
        # ── Add new contact form ─────────────────────────────────────────
        div(class = "card border-0 shadow-sm",
          div(class = "card-header py-2 fw-semibold small",
              style = "background:var(--hd-leg-superficie-2-f0f7ff);",
              tagList(icon("user-plus"), " ", tr("niveles.contactos.agregar_titulo"))),
          div(class = "card-body",
            fluidRow(
              column(4, textInput(ns("contact_name"),  tr("niveles.contactos.nombre"),
                                  placeholder = tr("niveles.contactos.nombre_ej"))),
              column(4, textInput(ns("contact_email"), tr("niveles.contactos.correo"),
                                  placeholder = "maria@empresa.com")),
              column(4, textInput(ns("contact_role"),  tr("niveles.contactos.cargo"),
                                  placeholder = tr("niveles.contactos.cargo_ej")))
            ),
            fluidRow(
              column(6,
                checkboxInput(ns("contact_limit_alerts"),
                              tr("niveles.contactos.alertas"), value = TRUE)
              ),
              column(6,
                div(style = "margin-top:26px;",
                  actionButton(ns("btn_add_contact"),
                               tagList(icon("plus"), " ", tr("niveles.contactos.agregar")),
                               class = "btn btn-primary btn-sm")
                )
              )
            )
          )
        )
    }

    observeEvent(input$btn_add_contact, {
      req(is_hopdesk() || is_principal())
      cid   <- contacts_client_rv()
      req(nzchar(cid %||% ""))
      name  <- trimws(input$contact_name  %||% "")
      email <- trimws(input$contact_email %||% "")
      role  <- trimws(input$contact_role  %||% "")
      alerts <- isTRUE(input$contact_limit_alerts)

      if (!nzchar(name))  { showNotification(tr("niveles.contactos.aviso.nombre_obligatorio"), type = "error"); return() }
      if (!nzchar(email)) { showNotification(tr("niveles.contactos.aviso.email_obligatorio"), type = "error"); return() }
      if (!grepl("@", email)) { showNotification(tr("niveles.contactos.aviso.email_invalido"), type = "error"); return() }

      saved <- tryCatch({
        add_contact(cid, name = name, email = email, role = role,
                    receives_limit_alerts = alerts); TRUE
      }, error = function(e) { message("[CONTACTS] add failed: ", e$message); FALSE })

      if (!saved) {
        showNotification(tr("niveles.contactos.aviso.error_guardar"), type = "error"); return()
      }
      contacts_refresh(contacts_refresh() + 1L)
      updateTextInput(session, "contact_name",  value = "")
      updateTextInput(session, "contact_email", value = "")
      updateTextInput(session, "contact_role",  value = "")
      showNotification(tr("niveles.contactos.aviso.agregado", nombre = name),
                       type = "message", duration = 3)
      # client_id must be the TARGET client (cid), not "hd-admin" -- contacts
      # genuinely live at <cid>/contacts.rds (s3_key below already says so
      # correctly); this was hard-coded wrong, so the target client's own
      # contact changes never appeared in their own Actividad log and
      # instead got misfiled as if they were a Hopdesk-internal action
      # (found 2026-09-04 auditing Grupo/tiers_module.R activity logging).
      log_action(user        = shared$current_user(),
                 module      = "clientes",
                 action      = "agregar_contacto",
                 description = paste0("Contacto '", name, "' (", email, ") agregado a '", cid, "'"),
                 target_id   = cid,
                 s3_key      = paste0(cid, "/contacts.rds"),
                 client_id             = cid,
                 viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL))
      activity_refresh(activity_refresh() + 1L)
    }, ignoreInit = TRUE)

    observeEvent(contactos_t$desactivar(), {
      req(is_hopdesk() || is_principal())
      cid        <- contacts_client_rv()
      contact_id <- contactos_t$desactivar()$id
      req(nzchar(cid %||% ""), nzchar(contact_id %||% ""))

      # CM20b: the name comes from the row the table showed (its strict
      # read, by id), not from another lenient read -- that one never
      # failed loudly, so a failed read made the click do nothing at all.
      # If the table moved on meanwhile, the id stands for the name.
      filas  <- tryCatch(contactos_t$datos(), error = function(e) NULL)
      nombre <- if (is.data.frame(filas)) filas$nombre[match(contact_id, filas$id)] else NA_character_
      if (is.na(nombre) || !nzchar(nombre)) nombre <- contact_id

      # TRUE: saved inactive. FALSE: nothing to deactivate (already
      # inactive, e.g. by another session): no success, no log. NA: failed.
      res <- tryCatch(isTRUE(deactivate_contact(cid, contact_id)),
                      error = function(e) { message("[CONTACTS] deactivate failed: ", e$message); NA })

      if (is.na(res)) {
        showNotification(tr("niveles.contactos.desactivar_error"), type = "error"); return()
      }
      contacts_refresh(contacts_refresh() + 1L)
      if (!res) {
        showNotification(tr("niveles.contactos.ya_inactivo", nombre = nombre),
                         type = "message", duration = 3)
        return()
      }
      showNotification(tr("niveles.contactos.desactivado", nombre = nombre),
                       type = "warning", duration = 3)
      # Same fix as agregar_contacto above -- client_id is the target client.
      log_action(user        = shared$current_user(),
                 module      = "clientes",
                 action      = "desactivar_contacto",
                 description = paste0("Contacto '", nombre, "' desactivado de '", cid, "'"),
                 target_id   = cid,
                 s3_key      = paste0(cid, "/contacts.rds"),
                 client_id             = cid,
                 viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL))
      activity_refresh(activity_refresh() + 1L)
    }, ignoreInit = TRUE)

    # ── Invitaciones tab ─────────────────────────────────────────────────────
    invites_refresh <- reactiveVal(0L)
    # T83: an invitation created, revoked, purged or accepted in another
    # session (shared$invitaciones_db, sent by modificar_pending_invites() and
    # the purge) refreshes Invitaciones and the queue, as ↻ does.
    .invitaciones_senal <- if (is.function(shared$invitaciones_db)) shared$invitaciones_db else function() 0
    observeEvent(.invitaciones_senal(), invites_refresh(isolate(invites_refresh()) + 1L), ignoreInit = TRUE)

    output$invites_section <- renderUI({
      # dev can invite its own client's teammates — a client's own IT dept
      # doesn't need to ask Hopdesk to onboard their own team (Stage 2 Part C).
      can_invite <- isTRUE(puede_invitar())
      if (!can_invite) {
        return(div(class = "alert alert-warning mt-3",
                   icon("lock"), " ", tr("niveles.invitaciones.sin_permiso")))
      }
      # The pending invitations and the email queue are tables of the engine
      # (tiers_invitaciones_server, tiers_cola_server), refreshed through
      # invites_refresh in their own datos(): ↻ or a revoke never rebuilds
      # this form (T28 P6).
      registry <- tryCatch(read_client_registry(), error = function(e) .schema_client_registry())

      # ── Alcance por tenant ──────────────────────────────────────────────────
      # pending_invites.rds es UN SOLO archivo global en hd-admin/ con una
      # columna client_id por fila. Sin filtrar aquí, el dev de un cliente veía
      # los correos, nombres y tiers de TODOS los demás clientes, y podía
      # elegir cualquier cliente destino -- incluido hd-admin. Staff ve todo
      # porque su trabajo es dar de alta clientes; un cliente ve lo suyo.
      staff_view <- isTRUE(viewer_is_staff())
      # T58: no "Cliente destino" any more -- the invitation goes to the
      # client being viewed, shown with its group's name and logo.
      destino <- inv_destino(registry)
      # The invitations a client sees are filtered on the server too, in
      # .invitaciones_filas() (the table's datos()), never in the browser.

      tagList(
        # The delivery mode, checked again on ↻ (its own output, T28).
        uiOutput(ns("inv_estado_correo")),
        div(
          class = "mt-3",
          fluidRow(
            # ── New invite form ──────────────────────────────────────────────
            column(4,
              div(
                class = "card border-0 shadow-sm mb-3",
                div(class = "card-header bg-white py-2 fw-semibold",
                    tagList(icon("envelope"), " ", tr("niveles.invitaciones.nueva"))),
                div(
                  class = "card-body",
                  textInput(ns("inv_email"),        tr("niveles.invitaciones.correo"),
                            placeholder = "usuario@empresa.com"),
                  textInput(ns("inv_display_name"), tr("niveles.usuarios.alta.nombre"),
                            placeholder = tr("niveles.invitaciones.nombre_ej")),
                  # T58: where the invitation goes, read-only -- the client
                  # being viewed, with its group's name and logo. The same
                  # .inv_destino() decides it in Enviar's handler; nothing
                  # comes from the browser.
                  .inv_destino_ui(destino),
                  selectInput(ns("inv_tier"), tr("niveles.invitaciones.nivel"),
                              choices = setNames(niveles_invitables_por(current_tier()),
                                                 vapply(niveles_invitables_por(current_tier()), nivel_nombre, character(1))),
                              width = "100%"),
                  uiOutput(ns("inv_send_error")),
                  div(
                    class = "d-flex gap-2 mt-2",
                    actionButton(ns("btn_send_invite"), tagList(icon("paper-plane"), " ", tr("niveles.invitaciones.enviar")),
                                 class = "btn btn-primary btn-sm",
                                 disabled = isTRUE(destino$en_casa),
                                 title = if (isTRUE(destino$en_casa)) tr("niveles.invitaciones.entra_a_cliente")),
                    actionButton(ns("btn_inv_refresh"), icon("rotate"),
                                 class = "btn btn-outline-secondary btn-sm")
                  )
                )
              )
            ),
            # ── Pending invites table ────────────────────────────────────────
            column(8,
              div(
                class = "card border-0 shadow-sm mb-3",
                div(class = "card-header bg-white py-2 fw-semibold",
                    tagList(icon("clock"), " ", tr("niveles.invitaciones.pendientes"))),
                div(class = "card-body p-0", tiers_invitaciones_ui(ns("invit")))
              ),
              # ── Email queue panel ──────────────────────────────────────────
              # Sólo staff. La cola vive en hd-admin/email_queue.rds y es
              # global: muestra destinatarios y asuntos de TODOS los clientes.
              # Always there for staff, with its own "empty" message (T28
              # P8): a table of the engine (tiers_cola_server), with ↻ per
              # row and "Reintentar todo" in its bar.
              if (staff_view) {
                div(
                  class = "card border-0 shadow-sm",
                  div(class = "card-header bg-white py-2 fw-semibold",
                      tagList(icon("triangle-exclamation", style = "color:var(--hd-leg-aviso-fuerte-e65100)"), " ",
                              tr("niveles.tablas.cola.titulo"))),
                  div(class = "card-body p-0", tiers_cola_ui(ns("cola")))
                )
              }
            )
          )
        )
      )
    })

    # Delivery mode is invisible from the UI otherwise: in sandbox or with a
    # missing key the form looks identical while nobody receives anything.
    # Its own output, so ↻ (invites_refresh) checks it again -- as when the
    # whole tab was rebuilt -- without rebuilding the form or the tables.
    output$inv_estado_correo <- renderUI({
      invites_refresh()
      # T87-M2: the email service's state (its key, .Renviron, the runbook)
      # is HopDesk's operation: staff see it whole; a client is only told to
      # share the link by hand when no email goes out.
      if (!isTRUE(viewer_is_staff())) {
        vivo <- isTRUE(tryCatch(email_service_status()$live, error = function(e) FALSE))
        if (vivo) return(NULL)
        return(div(class = "alert alert-warning d-flex align-items-start gap-2 mt-3 mb-0 py-2",
                   icon("triangle-exclamation", class = "mt-1"),
                   div(class = "small", tr("niveles.correo.estado.cliente_manual"))))
      }
      esvc <- tryCatch(email_service_status(),
                       error = function(e) list(mode = "unconfigured",
                                                label = "Estado desconocido",
                                                detail = ""))
      div(
        class = paste0("alert d-flex align-items-start gap-2 mt-3 mb-0 py-2 ",
                       if (isTRUE(esvc$mode == "live")) "alert-success" else "alert-warning"),
        icon(if (isTRUE(esvc$mode == "live")) "circle-check" else "triangle-exclamation",
             class = "mt-1"),
        div(
          tags$strong(esvc$label),
          tags$div(class = "small", esvc$detail),
          if (!isTRUE(esvc$mode == "live"))
            tags$div(class = "small text-muted mt-1",
                     tr("niveles.invitaciones.correo_manual"))
        )
      )
    })

    # T58: where a new invitation goes -- the form shows it and Enviar uses
    # it, from this one function, so what is seen is where it is saved. The
    # group's name and logo are read for that same client.
    inv_destino <- function(registry = NULL)
      .inv_destino(current_client_id(), registry,
                   tryCatch(load_group_config(client_id = current_client_id()), error = function(e) NULL))

    observeEvent(input$btn_send_invite, {
      # La UI dejaba entrar a dev (un cliente onboardea a su propio equipo),
      # pero este gate sólo admitía hopdesk/principal: req() abortaba en
      # silencio y el botón "Enviar" NO HACÍA NADA para ese usuario, sin un
      # solo mensaje de error. Los dos gates tienen que decir lo mismo.
      if (!puede_o_avisa(shared, "can_manage_invites")) return()
      if (!credencial_fresca(session, "invitar_usuario", "btn_send_invite")) return()   # 12 h: fingerprint again

      email_in   <- tolower(trimws(input$inv_email        %||% ""))
      dname_in   <- trimws(input$inv_display_name %||% "")

      # ── El alcance de tenant se decide AQUÍ, no en el navegador ────────────
      # T58: for everyone, the client being viewed -- the same inv_destino()
      # the form shows. Nothing is read from the browser (there is no
      # client field any more): a Shiny.setInputValue cannot seed an account
      # in another client, nor in hd-admin.
      destino   <- inv_destino()
      client_in <- destino$client_id

      if (!nzchar(client_in %||% "")) {
        output$inv_send_error <- renderUI(
          tags$p(class = "text-danger small mt-1", tr("niveles.invitaciones.sin_destino")))
        return()
      }
      # Staff at home (hd-admin) invites nobody (Coordinador, T58): the
      # button is off there, and a forged click is refused here too.
      if (isTRUE(destino$en_casa)) {
        output$inv_send_error <- renderUI(
          tags$p(class = "text-danger small mt-1", tr("niveles.invitaciones.entra_a_cliente")))
        return()
      }

      # Mismo razonamiento para el tier: el desplegable sólo ofrece estos,
      # así que cualquier otro valor llegó forjado. Sin esto, una invitación
      # podría crear una cuenta 'principal' o 'hopdesk'. El tier de TI solo
      # lo ofrece a principal, y aquí se vuelve a juzgar por su tier real.
      tier_in <- trimws(input$inv_tier %||% "")
      if (!tier_in %in% niveles_invitables_por(current_tier())) {
        output$inv_send_error <- renderUI(
          tags$p(class = "text-danger small mt-1", tr("niveles.invitaciones.nivel_no_permitido")))
        return()
      }
      if (!grepl("^[^@]+@[^@]+\\.[^@]+$", email_in)) {
        output$inv_send_error <- renderUI(
          tags$p(class = "text-danger small mt-1", tr("niveles.invitaciones.correo_invalido")))
        return()
      }
      if (!nzchar(dname_in)) {
        output$inv_send_error <- renderUI(
          tags$p(class = "text-danger small mt-1", tr("niveles.invitaciones.nombre_obligatorio")))
        return()
      }

      # The NAME of whoever pressed Enviar, so the mail can say who invited
      # them -- an invitation that names its sender is the difference between
      # "I'll click this" and "I'll ask someone first". Only the name: the
      # address is deliberately not read, because the mail carries no
      # Reply-To (see email_service_status()) and these invitations go to
      # people who are not users yet.
      #
      # Looked up in the INVITER's own client, not in client_in: staff invite
      # into tenants they are not members of, so their account lives
      # elsewhere. Best-effort -- failing to resolve it drops the name from
      # the sentence rather than inventing one.
      inviter_name <- tryCatch({
        me  <- shared$current_user() %||% ""
        cid <- shared$current_user_info()$client_id %||% ""
        u   <- auth_load_usuarios(client_id = cid)
        idx <- which(tolower(u$username) == tolower(me) & !(u$deleted %in% TRUE))
        nm  <- if (length(idx)) trimws(u$display_name[idx[1]] %||% "") else ""
        if (is.na(nm) || !nzchar(nm)) me else nm
      }, error = function(e) "")

      # Multifirma: an account of a tier that needs the signatures is invited
      # by a proposal; once signed, this same invitation and mail go out
      # (usuarios_aplicar_firmado). A failed read of the multifirma: nothing.
      bloq <- tryCatch(multifirma_invitacion_bloqueada(client_in, tier_in), error = function(e) NA)
      if (is.na(bloq)) {
        output$inv_send_error <- renderUI(
          tags$p(class = "text-danger small mt-1", tr("tablas.ajustes.multifirma.lectura_fallida")))
        return()
      }
      if (isTRUE(bloq)) {
        config_cli <- tryCatch(.s3_leer_para_escribir(S3_KEYS$tiers_config, client_in), error = function(e) NULL)
        g <- multifirma_gancho(shared, "usuarios", paste0("invitacion:", email_in),
               list(tipo = "invitar", email = email_in, display_name = dname_in, tier = tier_in,
                    invited_by = shared$current_user(), inviter_name = inviter_name,
                    criticos = .mf_cuenta(list(username = "", tier = tier_in, permisos = "{}", activo = TRUE),
                                          if (is.list(config_cli)) config_cli else NULL)$criticos),
               cid = client_in)
        if (identical(g, "propuesta")) {
          updateTextInput(session, "inv_email", value = "")
          updateTextInput(session, "inv_display_name", value = "")
          output$inv_send_error <- renderUI(NULL)
        }
        if (!identical(g, "libre")) return()
      }
      token <- tryCatch(
        create_invite(email = email_in, display_name = dname_in,
                      client_id = client_in, tier = tier_in,
                      invited_by = shared$current_user()),
        cupo_lleno = function(e) {   # PENDIENTES:289: no seat for one more
          cupo_lleno_registrar("enviar_invitacion", "invites", shared$current_user(), client_in,
                               tryCatch(shared$home_client_id(), error = function(e2) NULL), e$cupo)
          e
        },
        error = function(e) { message("[INVITE] create failed: ", e$message); NULL }
      )
      if (inherits(token, "cupo_lleno")) {
        output$inv_send_error <- renderUI(tags$p(class = "text-danger small mt-1",
          tr("niveles.cupo.invitacion_lleno", usadas = token$cupo$usadas,
             apartados = token$cupo$apartados, tope = token$cupo$tope)))
        return()
      }
      if (is.null(token)) {
        output$inv_send_error <- renderUI(
          tags$p(class = "text-danger small mt-1", tr("niveles.invitaciones.error_crear")))
        return()
      }
      # The invite exists: empty the form so a second "Enviar" can't send the
      # same person another one. The refresh used to rebuild the form and do
      # this; since T28 it only re-reads the tables. A failed create keeps
      # what was typed, to fix and send again.
      updateTextInput(session, "inv_email", value = "")
      updateTextInput(session, "inv_display_name", value = "")
      # Build the invite URL. NOT from this session's address bar: on
      # shinyapps.io that path carries a /_w_<hex>/ worker segment and
      # shinymanager's ?token=, so the mailed link pointed at the inviter's
      # own worker. app_public_url() prefers HOPDESK_APP_URL and scrubs both.
      correo <- invitacion_correo_enviar(token, email_in, dname_in, client_in, tier_in,
                                         inviter_name = inviter_name, session = session)
      invite_url <- correo$url
      sent <- correo$enviado
      output$inv_send_error <- renderUI(NULL)

      # The token is valid whether or not the mail went out, so ALWAYS surface
      # the link: if delivery failed, staff can still hand it over by other
      # means instead of the invitee waiting for a mail that never arrives.
      showModal(modalDialog(
        title = if (isTRUE(sent))
          tagList(icon("paper-plane"), " ", tr("niveles.invitaciones.enviada"))
        else
          tagList(icon("triangle-exclamation"), " ", tr("niveles.invitaciones.no_enviada")),
        if (isTRUE(sent)) {
          tags$p(HTML(tr("niveles.invitaciones.enviada_texto",
                         correo = paste0("<strong>", htmltools::htmlEscape(email_in), "</strong>"))))
        } else {
          tagList(
            tags$p(class = "text-danger",
                   tr("niveles.invitaciones.fallo"), " ",
                   tags$strong(email_error_of(sent))),
            tags$p(class = "small text-muted", tr("niveles.invitaciones.cola"))
          )
        },
        tags$div(
          class = "mt-2",
          tags$label(class = "form-label small fw-semibold", tr("niveles.invitaciones.enlace")),
          tags$input(type = "text", class = "form-control form-control-sm",
                     readonly = NA, value = invite_url,
                     onclick = "this.select()")
        ),
        footer = modalButton(tr("comun.cerrar")), easyClose = TRUE, size = "l"
      ))
      invites_refresh(invites_refresh() + 1L)
      # Real gap, not just unlogged noise: this creates a usable signup
      # token bound to a tier and a specific client -- exactly the kind of
      # credential-adjacent event that needs an audit trail. client_id is
      # the TARGET client (client_in), not "hd-admin" -- same reasoning as
      # the clients-tab fixes above, and correct here because
      # pending_invites.rds carries a real per-row client_id even though the
      # file itself is physically stored once, globally, at hd-admin/.
      tryCatch(log_action(
        user        = shared$current_user(),
        module      = "invites",
        action      = "enviar_invitacion",
        description = sprintf("Invitación creada para %s (%s) en '%s', tier %s — correo: %s",
                              email_in, dname_in, client_in, tier_in,
                              if (isTRUE(sent)) "enviado" else
                                paste0("NO enviado (", email_error_of(sent), ")")),
        target_id   = token,
        s3_key      = .INVITES_KEY,
        metadata    = list(email = email_in, display_name = dname_in, tier = tier_in,
                           email_sent = isTRUE(sent),
                           email_mode = email_service_status()$mode),
        client_id             = client_in,
        viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL)
      ), error = function(e) NULL)
    }, ignoreInit = TRUE)

    observeEvent(input$btn_inv_refresh, { invites_refresh(invites_refresh() + 1L) })

    # T57: the expired invitations are deleted (purgar_invitaciones_vencidas,
    # R/persistence.R) when someone who sees the table opens Invitaciones --
    # once per session -- and with ↻. Staff purges every client's; anyone
    # else only its own client's. The table hides them anyway (the link's
    # rule), so this never has to finish first, and an error is only logged:
    # it never takes the tab down.
    inv_purga <- function() {
      if (!isTRUE(puede_invitar())) return(invisible(NULL))
      clientes <- if (isTRUE(viewer_is_staff())) NULL else current_client_id()
      if (!is.null(clientes) && !nzchar(clientes %||% "")) return(invisible(NULL))
      n <- tryCatch(purgar_invitaciones_vencidas(clientes),
                    error = function(e) { message("[INVITES] purge of expired invitations failed: ", conditionMessage(e)); NULL })
      for (cid in names(n))   # counts only: no token, no email
        tryCatch(log_action(
          user        = shared$current_user(),
          module      = "invites",
          action      = "invitacion_vencida_eliminada",
          description = sprintf("%d invitación(es) vencida(s) eliminada(s)", n[[cid]]),
          s3_key      = .INVITES_KEY,
          metadata    = list(eliminadas = n[[cid]]),
          client_id             = if (nzchar(cid)) cid else .HD_ADMIN_CID,
          viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL)
        ), error = function(e) NULL)
      invisible(n)
    }
    inv_purgada <- FALSE
    observeEvent(input$main_tab, {
      if (inv_purgada || !identical(input$main_tab, "invites")) return()
      inv_purgada <<- TRUE
      inv_purga()
    })
    observeEvent(input$btn_inv_refresh, inv_purga(), ignoreInit = TRUE)

    # The pending invitations' table (T28): ⊘, confirmed in its bar, names
    # the invite by its token. Tenant-scoped rows in its datos().
    invitaciones_t <- tiers_invitaciones_server("invit", refresh = invites_refresh,
      permitido  = reactive(isTRUE(puede_invitar())),
      staff      = viewer_is_staff, own_client = current_client_id)

    observeEvent(invitaciones_t$revocar(), {
      if (!puede_o_avisa(shared, "can_manage_invites")) return()
      token <- invitaciones_t$revocar()$id
      req(nzchar(token %||% ""))
      invites <- tryCatch(read_pending_invites(), error = function(e) NULL)
      req(!is.null(invites))
      idx <- which(invites$token == token)
      if (length(idx)) {
        inv_client <- invites$client_id[idx[1]]
        inv_email  <- invites$email[idx[1]]
        # El token llega del navegador (el id de la fila), así que cualquiera
        # puede mandar uno arbitrario. Sin esta comprobación, un cliente podía
        # revocar la invitación de OTRO cliente con sólo conocer su token.
        if (!isTRUE(viewer_is_staff()) && !identical(inv_client, current_client_id())) {
          showNotification(tr("niveles.invitaciones.aviso.otra_empresa"),
                           type = "error", duration = 5)
          return()
        }
        # On S3's current invites (CM13); a failed save is said, not swallowed.
        revocada <- tryCatch({
          modificar_pending_invites(function(inv) {
            i <- which(inv$token == token)[1]
            if (!is.na(i)) inv$status[i] <- "revoked"
            inv
          }); TRUE
        }, error = function(e) { message("[INVITES] revoke save failed: ", e$message); FALSE })
        if (!revocada) {
          showNotification(tr("niveles.hdadmin.no_se_guardo"), type = "error", duration = 6)
          return()
        }
        tryCatch(log_action(
          user        = shared$current_user(),
          module      = "invites",
          action      = "revocar_invitacion",
          description = sprintf("Invitación a %s (%s) revocada", inv_email %||% "?", inv_client %||% "?"),
          target_id   = token,
          s3_key      = .INVITES_KEY,
          client_id             = inv_client,
          viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL)
        ), error = function(e) NULL)
      }
      invites_refresh(invites_refresh() + 1L)
    }, ignoreInit = TRUE)

    # Drains everything that piled up while email was unconfigured — the
    # normal first action after installing the Resend key.
    # The queue's table (T28): ↻ on a row and the bar's "Reintentar todo"
    # reach these two handlers, staff only (checked in the table and here).
    cola_t <- tiers_cola_server("cola", refresh = invites_refresh,
                                permitido = reactive(isTRUE(is_hopdesk()) || isTRUE(is_principal())))

    observeEvent(cola_t$reintentar_todo(), {
      req(isTRUE(is_hopdesk()) || isTRUE(is_principal()))
      res <- tryCatch(retry_all_queued_emails(),
                      error = function(e) list(sent = 0L, failed = 0L))
      showNotification(
        tr("niveles.cola.aviso.reintento", enviados = as.character(res$sent), fallidos = as.character(res$failed)),
        type = if (res$failed > 0L) "warning" else "message", duration = 6
      )
      invites_refresh(invites_refresh() + 1L)
      tryCatch(log_action(
        user        = shared$current_user(),
        module      = "invites",
        action      = "reintentar_cola_email",
        description = sprintf("Reintento masivo de la cola de emails: %d enviado(s), %d fallido(s)",
                              res$sent, res$failed),
        client_id             = "hd-admin",
        viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL)
      ), error = function(e) NULL)
    }, ignoreInit = TRUE)

    observeEvent(cola_t$reintentar(), {
      # La cola es global de hd-admin: reintentar desde aquí reenvía correo de
      # cualquier cliente. El panel ya es staff-only, pero la acción llega del
      # navegador y el gate tiene que estar tambien en el servidor.
      req(isTRUE(is_hopdesk()) || isTRUE(is_principal()))
      queue_id <- cola_t$reintentar()$id
      req(nzchar(queue_id %||% ""))
      ok <- tryCatch(retry_queued_email(queue_id), error = function(e) FALSE)
      showNotification(
        if (ok) tr("niveles.cola.aviso.enviado") else tr("niveles.cola.aviso.reintento_fallido"),
        type = if (ok) "message" else "error", duration = 4
      )
      invites_refresh(invites_refresh() + 1L)
      # A pure retry of Hopdesk's own send queue (hd-admin/email_queue.rds),
      # not a client-data mutation -- hd-admin is the correct (and only
      # possible) target here, unlike the two handlers above.
      tryCatch(log_action(
        user        = shared$current_user(),
        module      = "invites",
        action      = "reintentar_email",
        description = sprintf("Reintento de envío de email (cola '%s'): %s",
                              queue_id, if (ok) "exitoso" else "fallido"),
        target_id   = queue_id,
        client_id             = "hd-admin",
        viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL)
      ), error = function(e) NULL)
    }, ignoreInit = TRUE)

    # ── Notificaciones panel ─────────────────────────────────────────────────
    notif_refresh <- reactiveVal(0L)

    # ── Accesos de Salto panel ────────────────────────────────────────────────

    hop_refresh     <- reactiveVal(0L)
    dg_selected     <- reactiveVal(list())    # list of list(client_id, label) for direct grant
    hop_grace_start <- reactiveVal(NULL)      # POSIXct when 30-min grace period began, or NULL

    # Clear grace clock whenever the jump changes (new jump, or back to home)
    observeEvent(shared$jump_client_id(), {
      req(IS_ADMIN_DEPLOYMENT)
      hop_grace_start(NULL)
    }, ignoreInit = TRUE, ignoreNULL = FALSE)

    # ── Grant watchdog: poll every 30 s while staff is mid-jump ─────────────────
    # Revoked  → immediate kick back home
    # Expired  → 30-minute grace, then kick
    # hop_watchdog_should_poll() makes this structurally impossible to reach
    # for a session at home — staff or client — since jump_client_id() is
    # NULL whenever there's no active jump. No more "cid != hd-admin" string
    # check standing in for that. is_principal() stays excluded there —
    # unlike hopdesk, principal jumps without ever needing a grant row, so a
    # missing grant row would otherwise look like "revoked" and kick them out
    # every 30s. is_dev() is dropped: Stage 1 made dev unable to ever set
    # jump_client_id() at all, so that exemption was already dead — this was
    # explicitly deferred to Stage 2 to clean up.
    observe({
      req(IS_ADMIN_DEPLOYMENT)
      cid <- shared$jump_client_id()
      req(hop_watchdog_should_poll(is_principal(), cid))
      invalidateLater(30000)   # reschedule; won't fire again once the jump ends

      me  <- shared$current_user() %||% ""
      now <- Sys.time()
      grants <- tryCatch(load_hop_grants(), error = function(e) NULL)
      if (is.null(grants)) return()

      my_rows <- grants[
        !is.na(grants$grantee)   & grants$grantee   == me &
        !is.na(grants$client_id) & grants$client_id == cid,
        , drop = FALSE]

      # Any non-revoked + non-expired row = still authorised
      valid_rows <- if (nrow(my_rows))
        my_rows[(is.na(my_rows$revoked) | my_rows$revoked != TRUE) &
                (is.na(my_rows$expires_at) | my_rows$expires_at > now), , drop = FALSE]
      else data.frame()

      if (nrow(valid_rows) > 0) {
        hop_grace_start(NULL)   # grant is live — clear any stale grace clock
        return()
      }

      # Determine revoked vs expired
      non_revoked <- if (nrow(my_rows))
        my_rows[is.na(my_rows$revoked) | my_rows$revoked != TRUE, , drop = FALSE]
      else data.frame()

      if (!nrow(non_revoked)) {
        # Grant was explicitly revoked (or no record at all) — kick immediately
        showNotification(
          tr("niveles.accesos.aviso.revocado", cliente = cid),
          type = "error", duration = 8
        )
        hop_grace_start(NULL)
        session$userData$hd_salida_motivo <- "revocado"   # T87: why the staff left
        shared$jump_client_id(NULL)
        return()
      }

      # Grant expired but not revoked — start or continue grace period
      grace <- hop_grace_start()
      if (is.null(grace)) {
        hop_grace_start(now)
        showNotification(
          tr("niveles.accesos.aviso.expirado", cliente = cid),
          type = "warning", duration = 15
        )
      } else {
        elapsed_mins <- as.numeric(difftime(now, grace, units = "mins"))
        if (elapsed_mins >= 30) {
          showNotification(
            tr("niveles.accesos.aviso.gracia_terminada", cliente = cid),
            type = "error", duration = 8
          )
          hop_grace_start(NULL)
          session$userData$hd_salida_motivo <- "vencido"   # T87: why the staff left
          shared$jump_client_id(NULL)
        }
      }
    })

    .HOP_DURATIONS <- c(
      "7200", "21600", "43200", "86400", "604800", "2592000", "0")
    names(.HOP_DURATIONS) <- vapply(c("2h", "6h", "12h", "24h", "semana", "mes", "sin_limite"),
                                    function(k) tr(paste0("niveles.accesos.duracion.", k)), "")

    .client_label <- function(cid, registry) {
      nm <- registry$display_name[registry$client_id == cid]
      if (length(nm) && nzchar(nm[1])) nm[1] else cid
    }

    .dur_label <- function(secs) {
      secs <- suppressWarnings(as.numeric(secs))
      if (!is.finite(secs) || secs == 0) return(tr("niveles.accesos.duracion.sin_limite"))
      lut <- c(7200, 21600, 43200, 86400, 604800, 2592000)
      nms <- c("2h", "6h", "12h", "24h", tr("niveles.accesos.duracion.semana"), tr("niveles.accesos.duracion.mes"))
      nms[which.min(abs(lut - secs))]
    }

    # The tab's frame depends on the role only (T28 P6): the active accesses
    # are a table of the engine (tiers_accesos_server), fixed here; the
    # request cards and the forms (hop_dinamico) follow hop_refresh.
    output$hop_section <- renderUI({
      can_see <- isTRUE(shared$current_user_info()$is_staff)
      if (!can_see) {
        return(div(class = "alert alert-warning mt-3",
                   icon("lock"), " ", tr("niveles.accesos.solo_staff")))
      }
      header_row <- div(
        class = "d-flex align-items-center justify-content-between mt-3 mb-3",
        tags$h6(class = "fw-semibold mb-0",
                tagList(icon("key"), " ", tr("niveles.pestana.accesos"))),
        actionButton(ns("btn_hop_refresh"), icon("rotate"),
                     class = "btn btn-sm btn-outline-secondary")
      )
      tabla <- div(class = "mb-3",
        tags$p(class = "small fw-semibold text-muted mb-1", tr("niveles.tablas.accesos.titulo")),
        tiers_accesos_ui(ns("accesos")))
      # Principal: requests and the direct grant first, the accesses last;
      # staff: its accesses first, then its request form and history.
      # The HopDesk interventions in a client's multifirma (its own module:
      # R/multifirma_intervencion_staff.R) close the tab for every role.
      intervenciones <- multifirma_intervencion_staff_ui(ns("mf_intervenciones"))
      if (isTRUE(is_principal())) tagList(header_row, uiOutput(ns("hop_dinamico")), tags$hr(), tabla, intervenciones)
      else tagList(header_row, tabla, uiOutput(ns("hop_dinamico")), intervenciones)
    })

    output$hop_dinamico <- renderUI({
      if (!isTRUE(shared$current_user_info()$is_staff)) return(NULL)
      hop_refresh()

      me        <- shared$current_user() %||% ""
      principal <- isTRUE(is_principal())
      reqs      <- tryCatch(load_hop_requests(), error = function(e) .schema_hop_requests())
      registry  <- tryCatch(read_client_registry(), error = function(e) .schema_client_registry())
      active_reg <- registry[
        !is.na(registry$status) & registry$status == "active" &
        registry$client_id != "hd-admin", , drop = FALSE]

      if (principal) {
        # ── Principal view ────────────────────────────────────────────────────
        # A request stays "pending" until every client in it is decided.
        now <- Sys.time()
        pending_reqs <- if (is.data.frame(reqs) && nrow(reqs))
          reqs[!is.na(reqs$status) & reqs$status == "pending", , drop = FALSE]
        else data.frame()
        if (nrow(pending_reqs))
          pending_reqs <- pending_reqs[order(pending_reqs$requested_at, decreasing = TRUE), , drop = FALSE]

        req_cards <- if (nrow(pending_reqs)) {
          do.call(tagList, lapply(seq_len(nrow(pending_reqs)), function(ri) {
            req_row   <- pending_reqs[ri, ]
            req_id    <- req_row$id %||% ""
            clients_v <- tryCatch(jsonlite::fromJSON(req_row$clients_json %||% "[]"),
                                  error = function(e) character(0))
            decisions <- tryCatch(jsonlite::fromJSON(req_row$decisions_json %||% "{}"),
                                  error = function(e) list())
            age_secs  <- tryCatch(as.numeric(difftime(now, req_row$requested_at, units = "secs")),
                                  error = function(e) 0)
            age_lbl   <- if (age_secs < 60) "hace un momento"
                         else if (age_secs < 3600) sprintf("hace %d min", round(age_secs / 60))
                         else sprintf("hace %.0fh", age_secs / 3600)

            # One row per client: pending = duration select + buttons; decided = badge
            client_rows <- lapply(seq_along(clients_v), function(ci) {
              cid <- clients_v[[ci]]
              dec <- decisions[[cid]] %||% "pending"
              lbl <- .client_label(cid, active_reg)
              if (dec == "pending") {
                dur_id <- ns(paste0("hop_dur_", ri, "_", ci))
                div(
                  class = "d-flex align-items-center gap-2 py-2 border-bottom flex-wrap",
                  style = "font-size:.84rem;",
                  tags$span(style = "min-width:110px; font-weight:500;", lbl),
                  div(
                    style = "width:145px; flex-shrink:0;",
                    selectInput(dur_id, label = NULL, choices = .HOP_DURATIONS,
                                selected = "86400", width = "100%")
                  ),
                  tags$button(`data-hd-espera` = "auto",
                    class   = "btn btn-sm btn-success",
                    onclick = sprintf(
                      "var d=document.getElementById('%s').value; Shiny.setInputValue('%s','%s:%s:'+d,{priority:'event'});",
                      dur_id, ns("hop_approve"), req_id, cid),
                    tagList(icon("check"), " Aprobar")
                  ),
                  tags$button(`data-hd-espera` = "auto",
                    class   = "btn btn-sm btn-outline-danger",
                    onclick = sprintf(
                      "Shiny.setInputValue('%s','%s:%s',{priority:'event'});",
                      ns("hop_deny"), req_id, cid),
                    tagList(icon("xmark"), " Denegar")
                  )
                )
              } else {
                badge <- if (dec == "approved")
                  tags$span(class = "badge bg-success",
                             tagList(icon("check"), " Aprobado"))
                else
                  tags$span(class = "badge bg-danger",
                             tagList(icon("xmark"), " Denegado"))
                div(
                  class = "d-flex align-items-center gap-2 py-2 border-bottom",
                  style = "font-size:.84rem;",
                  tags$span(style = "min-width:110px; font-weight:500;", lbl),
                  badge
                )
              }
            })

            div(
              class = "card border-0 shadow-sm mb-2",
              div(
                class = "card-body py-2 px-3",
                div(
                  class = "d-flex align-items-center gap-2 mb-2",
                  tags$strong(req_row$requester_name %||% req_row$requester,
                              style = "font-size:.88rem;"),
                  tags$span(class = "text-muted", style = "font-size:.75rem;",
                            paste0("@", req_row$requester %||% "")),
                  tags$span(class = "text-muted ms-auto", style = "font-size:.73rem;", age_lbl)
                ),
                if (nzchar(req_row$message %||% ""))
                  tags$p(class = "mb-2 small fst-italic text-muted",
                         tagList(icon("comment", style = "color:var(--hd-leg-texto-tenue-bbbbbb)"), " ",
                                 tags$q(req_row$message))),
                do.call(tagList, client_rows)
              )
            )
          }))
        } else {
          div(class = "alert alert-light border small mb-3",
              icon("inbox", class = "text-muted"), " ", tr("niveles.accesos.sin_solicitudes"))
        }

        # Staff list for direct grant form
        all_staff <- tryCatch(auth_load_usuarios(client_id = "hd-admin"),
                              error = function(e) NULL)
        staff_choices <- .hop_staff_opciones(all_staff)

        direct_section <- div(
          class = "card border-0 shadow-sm mt-3 mb-2",
          div(
            class = "card-body py-3 px-3",
            tags$h6(
              class = "fw-semibold mb-3",
              tagList(icon("circle-arrow-right", style = "color:var(--hd-leg-acento-c2185b)"), " ", tr("niveles.accesos.directo"))
            ),
            if (length(staff_choices)) {
              tagList(
                div(
                  class = "row g-2 align-items-end mb-2",
                  div(
                    class = "col-auto",
                    selectInput(
                      ns("direct_grantee"),
                      label    = tr("niveles.accesos.personal"),
                      choices  = c(stats::setNames("", tr("niveles.accesos.seleccionar")), staff_choices),
                      selected = "",
                      width    = "240px"
                    )
                  )
                ),
                uiOutput(ns("direct_grant_clients"))
              )
            } else {
              div(class = "text-muted small",
                  icon("users-slash"), " ", tr("niveles.accesos.sin_personal"))
            }
          )
        )

        # Temporary access to «Bitácora del asesor» (R/asesor_accesos.R): its
        # own table, never hop_grants; given by whoever holds both keys.
        asesor_section <- if (isTRUE(puede_dar_acceso_asesor()) && length(staff_choices) && nrow(active_reg)) {
          nombres <- ifelse(is.na(active_reg$display_name) | !nzchar(active_reg$display_name),
                            active_reg$client_id, active_reg$display_name)
          div(class = "card border-0 shadow-sm mt-3 mb-2",
            div(class = "card-body py-3 px-3",
              tags$h6(class = "fw-semibold mb-1", tagList(icon("comments"), " ", tr("niveles.asesor_accesos.titulo"))),
              tags$p(class = "text-muted small mb-2", tr("niveles.asesor_accesos.ayuda")),
              div(class = "row g-2 align-items-end",
                div(class = "col-auto", selectInput(ns("abv_grantee"), tr("niveles.asesor_accesos.personal"),
                  choices = c(stats::setNames("", tr("niveles.accesos.seleccionar")), staff_choices),
                  selected = "", width = "220px")),
                div(class = "col-auto", selectInput(ns("abv_cliente"), tr("niveles.asesor_accesos.cliente"),
                  choices = c(stats::setNames("", tr("niveles.accesos.seleccionar")),
                              stats::setNames(active_reg$client_id, nombres)),
                  selected = "", width = "220px")),
                div(class = "col-auto", selectInput(ns("abv_horas"), tr("niveles.asesor_accesos.duracion"),
                  choices = stats::setNames(as.character(ASESOR_ACCESOS_HORAS),
                    vapply(ASESOR_ACCESOS_HORAS, function(h) tr("niveles.asesor_accesos.horas", h = h), character(1))),
                  selected = "8", width = "140px")),
                div(class = "col-auto", actionButton(ns("btn_abv_dar"), tr("niveles.asesor_accesos.dar"),
                                                     class = "btn btn-sm btn-primary")))))
        }

        tagList(
          tags$p(class = "small fw-semibold text-muted mb-2",
                 tr("niveles.accesos.pendientes", n = nrow(pending_reqs))),
          req_cards,
          direct_section,
          asesor_section
        )

      } else {
        # ── Staff view ────────────────────────────────────────────────────────
        my_reqs <- if (is.data.frame(reqs) && nrow(reqs))
          reqs[!is.na(reqs$requester) & reqs$requester == me, , drop = FALSE]
        else data.frame()
        if (nrow(my_reqs))
          my_reqs <- my_reqs[order(my_reqs$requested_at, decreasing = TRUE), , drop = FALSE]

        client_choices <- if (nrow(active_reg))
          setNames(active_reg$client_id, active_reg$display_name)
        else character(0)

        form_section <- if (length(client_choices)) {
          div(
            class = "card border-0 bg-light mt-2",
            div(
              class = "card-body py-3 px-3",
              tags$h6(class = "fw-semibold mb-3",
                      tagList(icon("paper-plane"), " ", tr("niveles.accesos.solicitar"))),
              tags$p(class = "text-muted small mb-2",
                     tr("niveles.accesos.solicitar_ayuda")),
              checkboxGroupInput(
                ns("hop_req_clients"),
                label    = tr("niveles.accesos.clientes"),
                choices  = client_choices,
                selected = NULL,
                inline   = TRUE
              ),
              textAreaInput(
                ns("hop_req_message"),
                label       = tr("niveles.accesos.razon"),
                value       = "",
                placeholder = tr("niveles.accesos.razon_ej"),
                rows        = 2,
                width       = "100%"
              ),
              actionButton(
                ns("btn_hop_request_submit"),
                tagList(icon("paper-plane"), " ", tr("niveles.accesos.enviar")),
                class = "btn btn-primary btn-sm mt-1"
              )
            )
          )
        } else {
          div(class = "alert alert-warning mt-2",
              tagList(icon("triangle-exclamation"), " ", tr("niveles.accesos.sin_registrados")))
        }

        # History: show per-client decisions from decisions_json
        history_section <- if (nrow(my_reqs)) {
          recent <- my_reqs[seq_len(min(5L, nrow(my_reqs))), , drop = FALSE]
          tagList(
            tags$p(class = "small fw-semibold text-muted mt-3 mb-1", tr("niveles.accesos.historial")),
            do.call(tagList, lapply(seq_len(nrow(recent)), function(i) {
              r         <- recent[i, ]
              clients_v <- tryCatch(jsonlite::fromJSON(r$clients_json   %||% "[]"),
                                    error = function(e) character(0))
              decisions <- tryCatch(jsonlite::fromJSON(r$decisions_json %||% "{}"),
                                    error = function(e) list())
              overall   <- if (r$status == "pending")
                tags$span(class = "badge bg-warning text-dark me-1", "Pendiente")
              else
                tags$span(class = "badge bg-secondary me-1", "Resuelta")
              client_badges <- lapply(clients_v, function(cid) {
                lbl <- .client_label(cid, active_reg)
                dec <- decisions[[cid]] %||% "pending"
                cls <- switch(dec,
                  approved = "badge bg-success me-1",
                  denied   = "badge bg-danger me-1",
                  "badge bg-warning text-dark me-1"
                )
                tags$span(class = cls, lbl)
              })
              div(
                class = "py-2 border-bottom",
                style = "font-size:.82rem;",
                div(class = "d-flex align-items-center gap-1 mb-1",
                    overall,
                    tags$span(class = "text-muted ms-auto",
                              tryCatch(format(r$requested_at, "%d/%m/%y %H:%M",
                                             tz = "America/Mexico_City"),
                                       error = function(e) ""))),
                if (length(client_badges))
                  div(class = "d-flex flex-wrap gap-1", do.call(tagList, client_badges))
              )
            }))
          )
        } else NULL

        tagList(form_section, history_section)
      }
    })

    observeEvent(input$btn_hop_refresh, { hop_refresh(hop_refresh() + 1L) })

    # Staff submits a request — no duration; principal decides per client
    observeEvent(input$btn_hop_request_submit, {
      req(isTRUE(shared$current_user_info()$is_staff) && !isTRUE(is_principal()))
      clients_sel <- input$hop_req_clients
      req(length(clients_sel) > 0)
      me      <- shared$current_user()           %||% ""
      me_name <- shared$current_user_info()$name %||% me
      msg_txt <- trimws(input$hop_req_message %||% "")
      req(nzchar(me))
      init_decisions <- setNames(as.list(rep("pending", length(clients_sel))), clients_sel)
      new_req <- data.frame(
        id             = uuid::UUIDgenerate(),
        requester      = me,
        requester_name = me_name,
        clients_json   = jsonlite::toJSON(clients_sel, auto_unbox = FALSE),
        decisions_json = jsonlite::toJSON(init_decisions, auto_unbox = TRUE),
        message        = msg_txt,
        requested_at   = Sys.time(),
        status         = "pending",
        stringsAsFactors = FALSE
      )
      tryCatch({
        modificar_hop_requests(function(r) .hd_admin_agregar(r, new_req))
        append_hd_notification(
          type         = "hop_request",
          client_id    = "hd-admin",
          message_text = sprintf("%s solicita acceso a: %s",
                                 me_name, paste(clients_sel, collapse = ", ")),
          metadata     = list(requester  = me,
                              request_id = new_req$id,
                              clients    = clients_sel,
                              message    = msg_txt)
        )
        showNotification(tr("niveles.accesos.aviso.solicitud_enviada"), type = "message", duration = 3)
        log_action(user        = me,
                   module      = "tiers",
                   action      = "hop_access_requested",
                   description = sprintf("%s solicitó acceso a: %s",
                                         me_name, paste(clients_sel, collapse = ", ")),
                   target_id   = new_req$id,
                   metadata    = list(clients = clients_sel, message = msg_txt),
                   client_id             = "hd-admin",
                   viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL))
        activity_refresh(activity_refresh() + 1L)
        hop_refresh(hop_refresh() + 1L)
      }, error = function(e)
        showNotification(tr("niveles.accesos.aviso.error", error = e$message), type = "error", duration = 5))
    }, ignoreInit = TRUE)

    # Records one client's decision on S3's current request (CM13), so two
    # principals deciding different clients of one request no longer undo each
    # other. Returns the request's decisions and whether all are in.
    .hop_decidir <- function(req_id, cid, clients_v, decision) {
      out <- list(decisions = list(), all_done = FALSE)
      modificar_hop_requests(function(r) {
        x <- hop_request_decidir(r, req_id, cid, clients_v, decision)
        out <<- x[c("decisions", "all_done")]
        x$requests
      })
      out
    }
    .hop_aviso_resuelta <- function(row, req_id, clients_v, decisions) {
      n_ok <- sum(vapply(clients_v, function(c) identical(decisions[[c]], "approved"), logical(1)))
      n_no <- sum(vapply(clients_v, function(c) identical(decisions[[c]], "denied"),   logical(1)))
      append_hd_notification(
        type         = "hop_resolved",
        client_id    = "hd-admin",
        message_text = sprintf("Solicitud de %s resuelta: %d aprobado(s), %d denegado(s).",
                               row$requester_name %||% row$requester, n_ok, n_no),
        metadata     = list(request_id = req_id, requester = row$requester,
                            decisions  = decisions)
      )
    }

    # Principal approves one client within a request
    # event value: "request_id:client_id:duration_secs"
    observeEvent(input$hop_approve, {
      req(isTRUE(staff_perms()$can_manage_hopdesk_perms))
      if (!credencial_fresca(session, "aprobar_acceso", "hop_approve")) return()   # 12 h: fingerprint again
      parts    <- strsplit(input$hop_approve, ":", fixed = TRUE)[[1]]
      req(length(parts) >= 3)
      req_id   <- parts[1]
      cid      <- parts[2]
      req(nzchar(req_id), nzchar(cid))
      dur_secs <- tryCatch(as.numeric(parts[3]), error = function(e) 86400)
      if (!is.finite(dur_secs) || dur_secs < 0) dur_secs <- 86400
      me <- shared$current_user() %||% ""
      tryCatch({
        reqs    <- load_hop_requests()
        ri      <- which(reqs$id == req_id & reqs$status == "pending")
        req(length(ri) > 0)
        row     <- reqs[ri[1], ]
        clients_v <- tryCatch(jsonlite::fromJSON(row$clients_json %||% "[]"),
                              error = function(e) character(0))
        req(cid %in% clients_v)
        # Create grant for this client
        now    <- Sys.time()
        new_g  <- data.frame(
          id         = uuid::UUIDgenerate(),
          request_id = req_id,
          grantee    = row$requester,
          client_id  = cid,
          granted_by = me,
          granted_at = now,
          expires_at = if (dur_secs == 0) as.POSIXct(NA) else now + dur_secs,
          revoked    = FALSE,
          stringsAsFactors = FALSE
        )
        updated_grants <- modificar_hop_grants(function(g) .hd_admin_agregar(g, new_g))
        bump_sync_version("hop_grants_db", client_id = .HD_ADMIN_CID)
        shared$hop_grants_db(updated_grants)
        # Record the decision; resolve the request when all clients decided
        dec <- .hop_decidir(req_id, cid, clients_v, "approved")
        if (dec$all_done) .hop_aviso_resuelta(row, req_id, clients_v, dec$decisions)
        showNotification(
          tr("niveles.accesos.aviso.aprobado", usuario = row$requester_name %||% row$requester, cliente = cid, duracion = .dur_label(dur_secs)),
          type = "message", duration = 3
        )
        # client_id is the granted client (cid), not "hd-admin" -- per Mouse's
        # explicit call (2026-09-04, Grupo activity-logging audit): a client
        # should be able to see which Hopdesk staff had access to their own
        # books and when, not just have this live purely in Hopdesk's
        # internal bookkeeping. log_action()'s existing dual-write
        # (viewer_home_client_id stays the reviewer's real "hd-admin" home)
        # still files a copy in hd-admin's own log too, same as before.
        log_action(user        = me,
                   module      = "tiers",
                   action      = "hop_access_approved",
                   description = sprintf("%s aprobó acceso de %s a %s (%s)",
                                         me, row$requester_name %||% row$requester, cid,
                                         .dur_label(dur_secs)),
                   target_id   = req_id,
                   metadata    = list(client_id = cid, grantee = row$requester,
                                      duration_secs = dur_secs, grant_id = new_g$id),
                   client_id             = cid,
                   viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL))
        activity_refresh(activity_refresh() + 1L)
        hop_refresh(hop_refresh() + 1L)
      }, error = function(e)
        showNotification(tr("niveles.accesos.aviso.error_aprobar", error = e$message), type = "error", duration = 5))
    }, ignoreInit = TRUE)

    # Principal denies one client within a request
    # event value: "request_id:client_id"
    observeEvent(input$hop_deny, {
      req(isTRUE(staff_perms()$can_manage_hopdesk_perms))
      parts <- strsplit(input$hop_deny, ":", fixed = TRUE)[[1]]
      req(length(parts) >= 2)
      req_id <- parts[1]
      cid    <- parts[2]
      req(nzchar(req_id), nzchar(cid))
      tryCatch({
        reqs    <- load_hop_requests()
        ri      <- which(reqs$id == req_id & reqs$status == "pending")
        req(length(ri) > 0)
        row     <- reqs[ri[1], ]
        clients_v <- tryCatch(jsonlite::fromJSON(row$clients_json %||% "[]"),
                              error = function(e) character(0))
        req(cid %in% clients_v)
        dec <- .hop_decidir(req_id, cid, clients_v, "denied")
        if (dec$all_done) .hop_aviso_resuelta(row, req_id, clients_v, dec$decisions)
        showNotification(tr("niveles.accesos.aviso.denegado", usuario = row$requester_name %||% row$requester, cliente = cid),
                         type = "warning", duration = 3)
        # Same reasoning as hop_access_approved above -- client_id = cid.
        log_action(user        = shared$current_user() %||% "",
                   module      = "tiers",
                   action      = "hop_access_denied",
                   description = sprintf("%s denegó acceso de %s a %s",
                                         shared$current_user() %||% "", row$requester_name %||% row$requester, cid),
                   target_id   = req_id,
                   metadata    = list(client_id = cid, grantee = row$requester),
                   client_id             = cid,
                   viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL))
        activity_refresh(activity_refresh() + 1L)
        hop_refresh(hop_refresh() + 1L)
      }, error = function(e)
        showNotification(tr("niveles.accesos.aviso.error_denegar", error = e$message), type = "error", duration = 5))
    }, ignoreInit = TRUE)

    # Principal revokes an active grant
    # The active accesses' table (T28): ⊘, confirmed in its bar, names the
    # grant by its id; only Principal with the permission gets it.
    accesos_t <- tiers_accesos_server("accesos", refresh = hop_refresh,
      permitido     = reactive(isTRUE(shared$current_user_info()$is_staff)),
      principal     = is_principal,
      me            = reactive(shared$current_user() %||% ""),
      puede_revocar = reactive(isTRUE(is_principal()) && isTRUE(staff_perms()$can_manage_hopdesk_perms)),
      accesos_asesor = asesor_accesos_leer)

    observeEvent(accesos_t$revocar(), {
      req(isTRUE(staff_perms()$can_manage_hopdesk_perms))
      grant_id <- accesos_t$revocar()$id
      req(nzchar(grant_id %||% ""))
      # The advisor log's accesses (their own table): their own path.
      if (startsWith(grant_id, "asesor:")) { revocar_acceso_asesor(sub("^asesor:", "", grant_id)); return() }
      tryCatch({
        grants <- load_hop_grants()
        idx    <- which(grants$id == grant_id)
        req(length(idx) > 0)
        grantee_v  <- grants$grantee[idx[1]]
        cid_v      <- grants$client_id[idx[1]]
        grants <- modificar_hop_grants(function(g) { g$revoked[g$id == grant_id] <- TRUE; g })
        bump_sync_version("hop_grants_db", client_id = .HD_ADMIN_CID)
        shared$hop_grants_db(grants)
        showNotification(tr("niveles.accesos.aviso.acceso_revocado"), type = "warning", duration = 3)
        # Same reasoning as hop_access_approved above -- client_id = cid_v.
        log_action(user        = shared$current_user() %||% "",
                   module      = "tiers",
                   action      = "hop_access_revoked",
                   description = sprintf("%s revocó acceso de %s a %s",
                                         shared$current_user() %||% "", grantee_v, cid_v),
                   target_id   = grant_id,
                   metadata    = list(client_id = cid_v, grantee = grantee_v),
                   client_id             = cid_v,
                   viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL))
        activity_refresh(activity_refresh() + 1L)
        hop_refresh(hop_refresh() + 1L)
      }, error = function(e)
        showNotification(tr("niveles.accesos.aviso.error_revocar", error = e$message), type = "error", duration = 5))
    }, ignoreInit = TRUE)

    # ── Temporary access to «Bitácora del asesor» (R/asesor_accesos.R) ──────
    # Given and revoked by whoever holds can_manage_hopdesk_perms AND
    # can_read_asesor_bitacora (asked here, on the server). Class S: the
    # client sees nothing. Nothing is read at start-up: the summaries of
    # ended accesses go when someone opens this tab (and at once on revoke).
    puede_dar_acceso_asesor <- reactive({
      p <- list(permisos = staff_perms())
      is_staff_tier(current_tier()) && puede(p, "can_manage_hopdesk_perms") && puede(p, "can_read_asesor_bitacora")
    })
    resumir_accesos_asesor <- function() tryCatch({
      registry <- tryCatch(read_client_registry(), error = function(e) .schema_client_registry())
      asesor_accesos_resumir(nombre_cliente = function(cid) {
        n <- registry$display_name[match(cid, registry$client_id)]
        if (length(n) == 1L && !is.na(n) && nzchar(n)) n else cid
      })
    }, error = function(e) cat(sprintf("[ASESOR] acceso: resumen no enviado: %s\n", conditionMessage(e)), file = stderr()))
    revocar_acceso_asesor <- function(id) {
      if (!isTRUE(puede_dar_acceso_asesor())) return(invisible())
      tryCatch({
        f <- asesor_acceso_revocar(id, shared$current_user() %||% "")
        if (is.null(f)) return(invisible())
        resumir_accesos_asesor()
        showNotification(tr("niveles.asesor_accesos.aviso.revocado"), type = "warning", duration = 3)
        hop_refresh(hop_refresh() + 1L)
      }, error = function(e)
        showNotification(tr("niveles.asesor_accesos.aviso.error_revocar", error = conditionMessage(e)), type = "error", duration = 5))
    }
    observeEvent(input$main_tab, {
      if (identical(input$main_tab, "hop_perms") && isTRUE(shared$current_user_info()$is_staff)) resumir_accesos_asesor()
    }, ignoreInit = TRUE)
    observeEvent(input$btn_abv_dar, {
      if (!isTRUE(puede_dar_acceso_asesor())) return()
      grantee <- as.character(input$abv_grantee %||% "")
      cid     <- as.character(input$abv_cliente %||% "")
      horas   <- suppressWarnings(as.integer(input$abv_horas))
      # What the browser sent counts only if it is one of the choices.
      staff    <- .hop_staff_opciones(tryCatch(auth_load_usuarios(client_id = .HD_ADMIN_CID), error = function(e) NULL))
      registry <- tryCatch(read_client_registry(), error = function(e) .schema_client_registry())
      activos  <- registry$client_id[!is.na(registry$status) & registry$status == "active" & registry$client_id != .HD_ADMIN_CID]
      if (length(grantee) != 1L || !grantee %in% staff || length(cid) != 1L || !cid %in% activos ||
          length(horas) != 1L || !horas %in% ASESOR_ACCESOS_HORAS) {
        showNotification(tr("niveles.asesor_accesos.aviso.datos"), type = "warning", duration = 3)
        return()
      }
      tryCatch({
        asesor_acceso_dar(grantee, cid, horas, shared$current_user() %||% "")
        showNotification(tr("niveles.asesor_accesos.aviso.dado", usuario = grantee, horas = horas), type = "message", duration = 4)
        hop_refresh(hop_refresh() + 1L)
      }, error = function(e)
        showNotification(tr("niveles.asesor_accesos.aviso.error_dar", error = conditionMessage(e)), type = "error", duration = 5))
    }, ignoreInit = TRUE)

    # ── Direct grant: client list renderUI ───────────────────────────────────

    # Reset selection when grantee changes
    observeEvent(input$direct_grantee, { dg_selected(list()) }, ignoreInit = TRUE)

    output$direct_grant_clients <- renderUI({
      req(isTRUE(is_principal()))
      grantee <- input$direct_grantee
      req(nzchar(grantee %||% ""))

      selected <- dg_selected()

      registry   <- tryCatch(read_client_registry(), error = function(e) .schema_client_registry())
      active_reg <- registry[
        !is.na(registry$status) & registry$status == "active" &
        registry$client_id != "hd-admin", , drop = FALSE]

      if (!nrow(active_reg))
        return(div(class = "text-muted small", tr("niveles.accesos.sin_activos")))

      selected_ids <- vapply(selected, `[[`, character(1), "client_id")
      avail_reg    <- active_reg[!active_reg$client_id %in% selected_ids, , drop = FALSE]
      avail_choices <- if (nrow(avail_reg))
        setNames(
          avail_reg$client_id,
          ifelse(is.na(avail_reg$display_name) | !nzchar(avail_reg$display_name %||% ""),
                 avail_reg$client_id, avail_reg$display_name)
        )
      else character(0)

      search_row <- div(
        class = "d-flex align-items-end gap-2 mb-2 mt-1",
        div(
          style = "flex:1; max-width:280px;",
          selectizeInput(
            ns("dg_client_search"),
            label   = NULL,
            choices = c(stats::setNames("", tr("niveles.accesos.buscar_opcion")), avail_choices),
            selected = "",
            options = list(placeholder = tr("niveles.accesos.buscar")),
            width   = "100%"
          )
        ),
        actionButton(
          ns("dg_add_client"),
          tagList(icon("plus"), " ", tr("niveles.accesos.agregar")),
          class = "btn btn-sm btn-outline-secondary"
        )
      )

      added_rows <- if (length(selected)) {
        lapply(selected, function(x) {
          div(
            class = "d-flex align-items-center gap-2 py-1",
            style = "font-size:.84rem;",
            tags$span(style = "min-width:140px; font-weight:500;", x$label),
            div(
              style = "width:160px;",
              selectInput(
                ns(paste0("dg_dur_", x$client_id)),
                label    = NULL,
                choices  = .HOP_DURATIONS,
                selected = "86400",
                width    = "100%"
              )
            ),
            tags$button(`data-hd-espera` = "auto",
              class   = "btn btn-sm btn-outline-danger py-0 px-2",
              style   = "font-size:.74rem; line-height:1.8;",
              onclick = sprintf(
                "Shiny.setInputValue('%s','%s',{priority:'event'});",
                ns("dg_remove_client"), x$client_id
              ),
              icon("xmark")
            )
          )
        })
      } else list()

      tagList(
        tags$p(class = "text-muted small mb-1",
               tr("niveles.accesos.agregar_para", usuario = grantee)),
        search_row,
        if (length(added_rows))
          div(class = "mt-1 mb-1", do.call(tagList, added_rows))
        else
          div(class = "text-muted small fst-italic mb-1", tr("niveles.accesos.sin_agregados")),
        if (length(selected))
          actionButton(
            ns("btn_direct_grant"),
            tagList(icon("circle-arrow-right"), " ", tr("niveles.accesos.conceder")),
            class = "btn btn-sm btn-primary mt-2"
          )
      )
    })

    observeEvent(input$dg_add_client, {
      req(isTRUE(is_principal()))
      cid <- input$dg_client_search
      req(nzchar(cid %||% ""))
      current <- dg_selected()
      if (!any(vapply(current, function(x) x$client_id == cid, logical(1)))) {
        registry <- tryCatch(read_client_registry(), error = function(e) .schema_client_registry())
        lbl_v <- registry$display_name[registry$client_id == cid]
        lbl   <- if (length(lbl_v) && nzchar(lbl_v[1] %||% "")) lbl_v[1] else cid
        dg_selected(c(current, list(list(client_id = cid, label = lbl))))
      }
    }, ignoreInit = TRUE)

    observeEvent(input$dg_remove_client, {
      req(isTRUE(is_principal()))
      cid <- input$dg_remove_client
      req(nzchar(cid %||% ""))
      dg_selected(Filter(function(x) x$client_id != cid, dg_selected()))
    }, ignoreInit = TRUE)

    observeEvent(input$btn_direct_grant, {
      req(isTRUE(staff_perms()$can_manage_hopdesk_perms))
      if (!credencial_fresca(session, "otorgar_acceso", "btn_direct_grant")) return()   # 12 h: fingerprint again
      grantee  <- input$direct_grantee
      req(nzchar(grantee %||% ""))
      selected <- dg_selected()
      req(length(selected) > 0)

      to_grant <- Filter(Negate(is.null), lapply(selected, function(x) {
        dur_val <- input[[paste0("dg_dur_", x$client_id)]]
        if (is.null(dur_val)) return(NULL)
        list(
          client_id = x$client_id,
          label     = x$label,
          dur_secs  = { s <- tryCatch(as.numeric(dur_val), error = function(e) 86400); if (!is.finite(s) || s < 0) 86400 else s }
        )
      }))

      if (!length(to_grant)) {
        showNotification(tr("niveles.accesos.aviso.sin_clientes"), type = "warning", duration = 3)
        return()
      }

      me  <- shared$current_user() %||% ""
      now <- Sys.time()
      tryCatch({
        new_rows <- do.call(rbind, lapply(to_grant, function(g) {
          data.frame(
            id         = uuid::UUIDgenerate(),
            request_id = NA_character_,
            grantee    = grantee,
            client_id  = g$client_id,
            granted_by = me,
            granted_at = now,
            expires_at = if (g$dur_secs == 0) as.POSIXct(NA) else now + g$dur_secs,
            revoked    = FALSE,
            stringsAsFactors = FALSE
          )
        }))
        updated <- modificar_hop_grants(function(g) .hd_admin_agregar(g, new_rows))
        bump_sync_version("hop_grants_db", client_id = .HD_ADMIN_CID)
        shared$hop_grants_db(updated)
        labels <- paste(vapply(to_grant, `[[`, character(1), "label"), collapse = ", ")
        append_hd_notification(
          type         = "hop_resolved",
          client_id    = "hd-admin",
          message_text = sprintf("Acceso directo concedido a %s en: %s.", grantee, labels),
          metadata     = list(grantee = grantee, clients = labels, granted_by = me)
        )
        showNotification(
          tr("niveles.accesos.aviso.concedido", usuario = grantee, n = as.character(length(to_grant))),
          type = "message", duration = 4
        )
        # Unlike hop_approve/hop_deny/hop_revoke (always exactly one target
        # client), a direct grant can cover several clients in one click --
        # this summary entry stays hd-admin-only (Hopdesk's own record of
        # the whole action), and each granted client ALSO gets its own
        # entry filed directly under their own log (viewer_home_client_id
        # deliberately set equal to that same client_id, so log_action()'s
        # dual-write does NOT also duplicate it into hd-admin -- the
        # summary entry already covers that side).
        log_action(user        = me,
                   module      = "tiers",
                   action      = "hop_access_direct_grant",
                   description = sprintf("%s concedió acceso directo a %s en: %s",
                                         me, grantee, labels),
                   target_id   = grantee,
                   metadata    = list(clients = vapply(to_grant, `[[`, character(1), "client_id"),
                                      durations_secs = vapply(to_grant, `[[`, numeric(1), "dur_secs")),
                   client_id             = "hd-admin",
                   viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL))
        for (g in to_grant) {
          tryCatch(log_action(
            user        = me,
            module      = "tiers",
            action      = "hop_access_direct_grant",
            description = sprintf("%s concedió acceso directo a %s (%s)",
                                  me, grantee, .dur_label(g$dur_secs)),
            target_id   = grantee,
            metadata    = list(grantee = grantee, duration_secs = g$dur_secs),
            client_id             = g$client_id,
            viewer_home_client_id = g$client_id
          ), error = function(e) NULL)
        }
        activity_refresh(activity_refresh() + 1L)
        dg_selected(list())
        hop_refresh(hop_refresh() + 1L)
      }, error = function(e)
        showNotification(tr("niveles.accesos.aviso.error_conceder", error = e$message), type = "error", duration = 5))
    }, ignoreInit = TRUE)

    # ── Notificaciones panel ──────────────────────────────────────────────────

    output$notifications_section <- renderUI({
      can_see <- isTRUE(is_hopdesk()) || isTRUE(is_principal())
      if (!can_see) {
        return(div(class = "alert alert-warning mt-3",
                   icon("lock"), " ", tr("niveles.notificaciones.solo_staff")))
      }
      notif_refresh()
      notifs <- tryCatch(read_hd_notifications(), error = function(e) NULL)

      if (is.null(notifs) || !nrow(notifs)) {
        return(div(class = "mt-3 alert alert-light border",
                   icon("bell-slash", class = "text-muted"),
                   " ", tr("niveles.notificaciones.ninguna")))
      }

      # Newest first
      if ("created_at" %in% names(notifs)) {
        notifs <- notifs[order(notifs$created_at, decreasing = TRUE), , drop = FALSE]
      }

      viewer <- shared$current_user() %||% ""

      tagList(
        div(
          class = "d-flex align-items-center justify-content-between mt-3 mb-2",
          tags$h6(class = "fw-semibold mb-0",
                  tagList(icon("bell"), " ", tr("niveles.notificaciones.titulo"))),
          div(
            class = "d-flex gap-2",
            actionButton(ns("btn_mark_all_read"), tagList(icon("check-double"), " ", tr("niveles.notificaciones.marcar_todas")),
                         class = "btn btn-sm btn-outline-secondary"),
            actionButton(ns("btn_notif_refresh"), icon("rotate"),
                         class = "btn btn-sm btn-outline-secondary")
          )
        ),
        div(
          class = "d-flex flex-column gap-2",
          lapply(seq_len(min(nrow(notifs), 50L)), function(i) {
            n    <- notifs[i, ]
            read_by <- tryCatch(jsonlite::fromJSON(n$read_by %||% "[]"),
                                error = function(e) character(0))
            is_read <- viewer %in% read_by
            type_icon <- switch(n$type %||% "",
              user_limit_warning = icon("triangle-exclamation", style = "color:var(--hd-leg-aviso-fuerte-e65100)"),
              user_limit_reached = icon("circle-xmark",         style = "color:var(--hd-peligro)"),
              user_request       = icon("user-plus",            style = "color:var(--hd-leg-info-1565c0)"),
              cambio_limite      = icon("sliders",              style = "color:var(--hd-leg-modo-pago-6a1b9a)"),
              hop_request        = icon("key",                  style = "color:var(--hd-leg-acento-c2185b)"),
              hop_resolved       = icon("key",                  style = "color:var(--hd-leg-exito-texto-2e7d32)"),
              icon("bell",                                       style = "color:var(--hd-leg-texto-2-555555)")
            )
            div(
              class = paste("card border-0 shadow-sm",
                            if (is_read) "opacity-60" else ""),
              div(
                class = "card-body py-2 px-3 d-flex align-items-start gap-3",
                div(class = "mt-1", type_icon),
                div(
                  class = "flex-grow-1",
                  tags$p(class = "mb-0 small", n$message %||% ""),
                  tags$span(
                    class = "text-muted",
                    style = "font-size:.73rem;",
                    format(as.POSIXct(n$created_at %||% "", tz = "UTC"),
                           "%d %b %Y %H:%M", tz = "America/Mexico_City")
                  )
                ),
                if (!is_read)
                  tags$button(`data-hd-espera` = "auto",
                    class   = "btn btn-sm btn-link py-0 text-muted",
                    style   = "font-size:.75rem; white-space:nowrap;",
                    onclick = sprintf(
                      "Shiny.setInputValue('%s','%s',{priority:'event'})",
                      ns("mark_notif_read"), n$id),
                    tr("niveles.notificaciones.marcar_leida")
                  )
              )
            )
          })
        )
      )
    })

    observeEvent(input$btn_notif_refresh, { notif_refresh(notif_refresh() + 1L) })

    observeEvent(input$mark_notif_read, {
      nid    <- input$mark_notif_read
      viewer <- shared$current_user() %||% ""
      req(nzchar(nid), nzchar(viewer))
      tryCatch({
        modificar_hd_notifications(function(n) hd_notifications_marcar_leidas(n, viewer, ids = nid))
        notif_refresh(notif_refresh() + 1L)
      }, error = function(e) {
        message("[NOTIF] mark read failed: ", e$message)
        showNotification(tr("niveles.hdadmin.no_se_guardo"), type = "error")
      })
    }, ignoreInit = TRUE)

    observeEvent(input$btn_mark_all_read, {
      viewer <- shared$current_user() %||% ""
      req(nzchar(viewer))
      tryCatch({
        modificar_hd_notifications(function(n) hd_notifications_marcar_leidas(n, viewer))
        notif_refresh(notif_refresh() + 1L)
      }, error = function(e) {
        message("[NOTIF] mark-all failed: ", e$message)
        showNotification(tr("niveles.hdadmin.no_se_guardo"), type = "error")
      })
    }, ignoreInit = TRUE)

    # ── Bitácora Global panel (Stage 4 Part A/B/C) ────────────────────────────
    # Gate is can_view_client_audit_logs (renamed/split from the old
    # can_view_global_audit — see ARCHITECTURE.md §6 / Stage 4 Part A). This
    # fixes gap #2: a plain hopdesk session now opens this tab by default and
    # sees a client selector instead of being locked out entirely.
    global_audit_allowed_ids <- reactive({
      registry <- tryCatch(read_client_registry(), error = function(e) .schema_client_registry())
      active   <- registry[registry$status == "active", , drop = FALSE]
      choices  <- setNames(active$client_id, active$display_name)
      choices[order(names(choices))]   # alphabetical, matching the context-switcher modal
    })

    # "Hopdesk (interno)" is only ever offered to a viewer with
    # can_view_staff_audit_log (principal) — absent from choices entirely for
    # everyone else, not just gated on selection.
    global_audit_include_staff <- reactive({
      isTRUE(.audit_viewer_resolve_perms(shared)$can_view_staff_audit_log)
    })

    # The HopDesk interventions (R/multifirma_intervencion_staff.R): the top
    # tier authorizes with can_manage_hopdesk_perms; who holds
    # can_apply_multifirma_intervencion uploads case B and applies. Always
    # the session's OWN staff permissions, never "ver como".
    multifirma_intervencion_staff_server("mf_intervenciones",
      quien = reactive(tryCatch(shared$current_user_info()$user, error = function(e) NULL)),
      es_principal = reactive(isTRUE(is_principal()) && puede(list(permisos = staff_perms()), "can_manage_hopdesk_perms")),
      puede_aplicar = reactive(isTRUE(is_staff_tier(current_tier())) &&
                                 puede(list(permisos = staff_perms()), "can_apply_multifirma_intervencion")),
      clientes = reactive({ cl <- global_audit_allowed_ids(); cl[cl != .HD_ADMIN_CID] }),
      evento = function(accion, descripcion, metadata = list())
        list(usuario = tryCatch(shared$current_user_info()$user, error = function(e) NA_character_), modulo = "multifirma",
             accion = accion, descripcion = descripcion, metadata = metadata,
             home = tryCatch(shared$home_client_id(), error = function(e) NULL)))

    # The advisor's conversation log (R/asesor_bitacora_visor.R): judged on
    # the session's OWN staff permissions, never "ver como"; it asks again
    # on every read. Part 3c: other staff read one client's log under a
    # temporary access (R/asesor_accesos.R), checked strictly on every read.
    puede_leer_bitacora <- reactive(isTRUE(is_staff_tier(current_tier())) &&
                                      puede(list(permisos = staff_perms()), "can_read_asesor_bitacora"))
    asesor_visor <- asesor_bitacora_visor_server("asesor_bitacora",
      puede_leer = puede_leer_bitacora,
      quien = reactive(tryCatch(shared$current_user_info()$user, error = function(e) NULL)),
      clientes = global_audit_allowed_ids,
      activo = reactive(identical(input$main_tab, "asesor_bitacora")),
      accesos = asesor_accesos_leer,
      resumir = function() resumir_accesos_asesor(),
      nombre_cliente = function(cid) {
        registry <- tryCatch(read_client_registry(), error = function(e) .schema_client_registry())
        registry$display_name[match(cid, registry$client_id)]
      })
    # The «Bitácora del asesor» tab only for staff who can read it: the key,
    # or a live temporary access. Nothing is read at start: the tab bar
    # reaches the browser (and input$main_tab exists) only once Usuarios is
    # opened, and each time that screen is shown again a session without the
    # key reads its accesses once (a new access then shows the tab).
    shiny::observe({
      oculto <- session$clientData[[sprintf("output_%s_hidden", ns("main_tabs_ui"))]]   # Shiny's visibility flag, not an id
      if (!identical(oculto, FALSE) || is.null(isolate(built_tabs_ui())) || !isTRUE(viewer_is_staff())) return()
      if (!isTRUE(isolate(puede_leer_bitacora()))) isolate(asesor_visor$comprobar())
    })
    shiny::observe({
      if (is.null(input$main_tab) || !isTRUE(viewer_is_staff())) return()
      ver <- isTRUE(puede_leer_bitacora()) || length(asesor_visor$vivos()) > 0L
      if (ver) bslib::nav_show("main_tab", "asesor_bitacora") else bslib::nav_hide("main_tab", "asesor_bitacora")
    })

    # «Exportaciones del asesor» (R/asesor_exportaciones_pantalla.R): staff
    # with can_prepare_asesor_export, judged on the session's OWN staff
    # permissions (never "ver como"). Nothing is read until the tab is open.
    puede_preparar_export <- reactive(isTRUE(is_staff_tier(current_tier())) &&
                                        puede(list(permisos = staff_perms()), "can_prepare_asesor_export"))
    # Reviewing, shortening the wait and rejecting: the top tier only, with its
    # own key -- granted to anyone else it does nothing (part 3a).
    puede_aprobar_export <- reactive(isTRUE(is_principal()) && isTRUE(is_staff_tier(current_tier())) &&
                                       puede(list(permisos = staff_perms()), "can_approve_asesor_export"))
    asesor_exportaciones_server("asesor_exportaciones", puede = puede_preparar_export, puede_aprobar = puede_aprobar_export,
      quien = reactive(tryCatch(shared$current_user_info()$user, error = function(e) NULL)),
      clientes = global_audit_allowed_ids,
      activo = reactive(identical(input$main_tab, "asesor_exportaciones")))
    shiny::observe({
      if (is.null(input$main_tab) || !isTRUE(viewer_is_staff())) return()
      if (isTRUE(puede_preparar_export()) || isTRUE(puede_aprobar_export())) bslib::nav_show("main_tab", "asesor_exportaciones")
      else bslib::nav_hide("main_tab", "asesor_exportaciones")
    })

    output$global_audit_section <- renderUI({
      perms   <- .audit_viewer_resolve_perms(shared)
      can_see <- isTRUE(is_principal()) || isTRUE(perms$can_view_client_audit_logs)
      if (!can_see) {
        return(div(class = "alert alert-warning mt-3",
                   icon("lock"),
                   " ", tr("niveles.bitacora.requiere_permiso"), " ", tags$code("can_view_client_audit_logs")))
      }
      auditLogViewerUI(ns("global_viewer"))
    })

    auditLogViewerServer(
      "global_viewer",
      shared             = shared,
      mode               = "multi_client",
      allowed_client_ids = global_audit_allowed_ids,
      include_staff_log  = global_audit_include_staff
    )

    output$tier_config_section <- renderUI({
      dev <- isTRUE(req_authorized())
      if (!dev) {
        return(div(class = "alert alert-warning mt-3",
                   icon("lock"), " ", tr("niveles.config.solo_con_acceso")))
      }
      # T187: the client's tier config could not be read: never the
      # registry's defaults as if they were the client's.
      if (isTRUE(tier_config_fallo()))
        return(div(class = "alert alert-warning mt-3",
                   icon("triangle-exclamation"), " ", tr("niveles.config.aviso.no_leida")))

      locked    <- tier_config_locked()
      sel_tier  <- selected_tier_rv()
      tier_keys <- names(TIER_META)
      cur_idx   <- match(sel_tier, tier_keys)
      has_prev  <- cur_idx > 1
      has_next  <- cur_idx < length(tier_keys)
      defaults  <- get_tier_defaults(sel_tier)

      # T167: a client's tiers never hold internal keys (the save writes only
      # perm_visible_keys(FALSE)): staff in a jump see what is saved.
      perm_rows <- lapply(perm_visible_keys(FALSE), function(k) {
        is_sys_locked <- k %in% permisos_bloqueados(sel_tier)
        val           <- if (is_sys_locked) TRUE else isTRUE(defaults[[k]])
        is_disabled   <- locked || is_sys_locked

        cb <- if (is_disabled) {
          tags$div(class = "form-check",
                   tags$input(type = "checkbox", class = "form-check-input",
                              checked  = if (val) NA else NULL,
                              disabled = NA,
                              style    = if (is_sys_locked)
                                           "cursor:not-allowed; opacity:.5;"
                                         else "opacity:.55;"))
        } else {
          checkboxInput(ns(paste0("cfg_", sel_tier, "_", k)), label = NULL, value = val)
        }

        div(
          class = "tiers-cfg-row",
          style = "display:flex; align-items:center; gap:8px; padding:7px 14px; border-bottom:1px solid var(--hd-leg-borde-f0f0f0);",
          cb,
          tags$span(permiso_nombre(k), style = "font-size:.85rem; flex-grow:1;"),
          if (is_sys_locked)
            tags$span(style = "color:var(--hd-exito); font-size:.65rem; white-space:nowrap;",
                      icon("lock", class = "fa-xs"), " obligatorio")
        )
      })

      nav_btn_style <- paste0(
        "background:color-mix(in srgb, var(--hd-texto-inverso) 18%, transparent); border:1px solid color-mix(in srgb, var(--hd-texto-inverso) 35%, transparent);",
        " color:var(--hd-texto-inverso); padding:4px 12px; border-radius:6px; line-height:1;"
      )

      tryCatch({
        div(
          class = "mt-3",
          div(
            class = "alert alert-info border-0 small mb-3",
            icon("circle-info"),
            " ", tr("niveles.config.ayuda.inicio"), " ",
            tags$strong(tr("niveles.config.ayuda.por_defecto")),
            tr("niveles.config.ayuda.fin")
          ),
          div(
            class = "card border-0 shadow",
            div(
              class = "card-header d-flex align-items-center justify-content-center gap-2 py-2 px-3",
              style = sprintf(
                "background:%s; color:var(--hd-texto-inverso); border-radius:8px 8px 0 0;",
                nivel_fondo(.tier_color(sel_tier))
              ),
              if (has_prev)
                actionButton(ns("btn_tier_prev"), icon("chevron-left"),
                             class = "btn btn-sm", style = nav_btn_style)
              else
                tags$span(style = "width:34px; display:inline-block;"),
              div(
                class = "d-flex flex-column align-items-center px-2",
                tags$span(
                  style = "font-size:.65rem; opacity:.7; text-transform:uppercase; letter-spacing:.8px;",
                  tr("niveles.usuarios.nivel")
                ),
                tags$span(class = "fw-bold fs-6", TIER_META[[sel_tier]])
              ),
              if (has_next)
                actionButton(ns("btn_tier_next"), icon("chevron-right"),
                             class = "btn btn-sm", style = nav_btn_style)
              else
                tags$span(style = "width:34px; display:inline-block;")
            ),
            div(class = "card-body p-0 tiers-cfg-body", perm_rows)
          ),
          div(
            class = "d-flex justify-content-end mt-3",
            if (locked && isTRUE(puede_editar()))   # T167: the hint only where the button is
              tags$span(
                class = "text-muted small fst-italic",
                style = "line-height:2;",
                icon("lock"),
                " ", tr("niveles.config.ayuda_bloqueada", boton = tr("niveles.config.editar"))
              )
            else if (!locked)
              actionButton(ns("btn_save_tier_config"),
                           tagList(icon("floppy-disk"), " ", tr("comun.guardar")),
                           class = "btn btn-primary btn-sm fw-semibold")
          )
        )
      }, error = function(e) {
        div(class = "alert alert-danger mt-3",
            icon("triangle-exclamation"),
            " ", tr("niveles.config.error_dibujar"), " ",
            tags$code(conditionMessage(e)),
            tags$br(),
            tags$small(class = "text-muted", tr("niveles.config.error_dibujar_ayuda")))
      })
    })

    # ── Actividad (audit log viewer — Stage 4 Part B/C shared module) ────────
    # req_authorized() (dev/hopdesk/principal) is unchanged — out of scope for
    # Stage 4 to touch who *within* a client can see their own Actividad tab.
    # The staff-at-home-sees-hd-admin-log leak (Stage 4 Part A gap #1) is fixed
    # inside auditLogViewerServer()'s read_audit_log_scoped() call, not here.
    #
    # Multi-view selector (2026-09-03, generalized from the 2026-08-25 binary
    # actividad<->pagos toggle): swaps this same panel between the generic
    # Actividad log and any number of structured audit views (payment files
    # today; Bancos/Pasivos activity are the next planned entries). Adding a
    # future view means appending ONE entry to .ACTIVITY_VIEWS below --
    # nothing else in this block should need to change. Each entry's button
    # is only rendered when that view's own can_view(shared) passes, matching
    # this repo's "genuinely absent, not rendered-then-locked" convention for
    # permission-gated UI (see Stage 2 Part C's tab-bar comment above) --
    # every view gates independently, not behind one shared boolean.
    activity_view <- reactiveVal("actividad")
    # A single actionButton that CYCLES to the next view on each click
    # (2026-09-05) -- NOT a segmented control showing every option at once
    # (that was radioGroupButtons, tried first and explicitly rejected: it
    # rendered as two joined-together buttons, not one). This is one button,
    # one label, at all times -- its own icon/label just changes to name
    # whichever view is now showing after each click, cycling back to the
    # first view after the last.
    observeEvent(input$activity_view_cycle, {
      visible_ids <- vapply(
        Filter(function(v) isTRUE(tryCatch(v$can_view(shared), error = function(e) FALSE)), .ACTIVITY_VIEWS),
        `[[`, character(1), "id")
      if (length(visible_ids) < 2) return()
      cur  <- if (isTRUE(activity_view() %in% visible_ids)) activity_view() else visible_ids[1]
      idx  <- match(cur, visible_ids)
      next_idx <- if (is.na(idx) || idx >= length(visible_ids)) 1L else idx + 1L
      activity_view(visible_ids[next_idx])
    }, ignoreInit = TRUE)

    output$activity_section <- renderUI({
      req(req_authorized())
      visible <- Filter(function(v) isTRUE(tryCatch(v$can_view(shared), error = function(e) FALSE)),
                        .ACTIVITY_VIEWS)
      visible_ids <- vapply(visible, `[[`, character(1), "id")
      # Falls back to "actividad" if the current selection's permission was
      # revoked mid-session (e.g. a staff jump ending) rather than rendering
      # a view the viewer can no longer see.
      view_id    <- if (isTRUE(activity_view() %in% visible_ids)) activity_view() else "actividad"
      view_entry <- Find(function(v) identical(v$id, view_id), .ACTIVITY_VIEWS)

      tagList(
        if (length(visible) > 1)
          div(class = "d-flex justify-content-end mb-2",
              actionButton(ns("activity_view_cycle"),
                           tagList(icon(view_entry$icon), " ", tr(view_entry$label)),
                           class = "btn btn-sm btn-primary",
                           title = tr("niveles.actividad.cambiar_vista")))
        else NULL,
        view_entry$ui(ns)
      )
    })

    auditLogViewerServer(
      "activity_viewer",
      shared = c(shared, list(refresh_signal = activity_refresh)),
      mode   = "own_client"
    )

    pagosAuditViewerServer("pagos_viewer", shared = shared)

    # Sesión persistente (Integrador, 2026-12-18): the lock is not only the
    # screen's. A save while locked (inputs sent by hand, e.g. with a stolen
    # session) is refused: the warning, and one audit line per (tier,
    # session), capped as edicion_negada(). Outside the save's observer, so
    # the save's own log_action stays the first one in it.
    .cfg_guardar_bloqueado <- function() {
      showNotification(tr("niveles.config.aviso.bloqueada"), type = "warning")
      message("[PERMISOS] tier config save refused: the configuration is locked")
      que <- intento_tope(intentos_usuarios, c("guardar_bloqueado", selected_tier_rv()),
                          getOption("hopdesk.usuarios_intentos_tope", 20L))
      if (identical(que, "escribir")) tryCatch(log_action(
        user = tryCatch(shared$current_user(), error = function(e) NULL) %||% "",
        module = "usuarios", action = "intento_guardar_bloqueado",
        description = tr("niveles.log.guardar_bloqueado"),
        target_id = selected_tier_rv(), client_id = current_client_id(),
        viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL)),
        error = function(e) NULL)
      invisible(NULL)
    }
    observeEvent(input$btn_save_tier_config, {
      if (edicion_negada("guardar_niveles", selected_tier_rv())) return()   # T167
      if (isTRUE(tier_config_locked())) return(.cfg_guardar_bloqueado())
      tk  <- selected_tier_rv()
      req(tk %in% niveles_cliente())
      cid <- current_client_id()
      # T187: the cards came from a read that failed -- they showed the
      # registry's defaults, not the client's: nothing is saved from them.
      if (isTRUE(tier_config_fallo())) {
        showNotification(tr("niveles.config.aviso.no_leida"), type = "error")
        return()
      }

      # Client keys only: internal keys are never the client's to set, and
      # saving them here used to switch them OFF for every user of the tier.
      claves <- perm_visible_keys(FALSE)
      mostrado <- get_tier_defaults(tk)   # what the cards showed (T138 F3)
      # The tier's new list from the screen. T187: `before_tk` is the tier as
      # S3 holds it at the save (.tiers_config_guardar), never the sign-in copy.
      nivel_de <- function(before_tk) Filter(Negate(is.null), lapply(setNames(claves, claves), function(k) {
        if (k %in% permisos_bloqueados(tk)) return(TRUE)
        val <- isTRUE(input[[paste0("cfg_", tk, "_", k)]])
        # T138 F3: a deduced key is stored only when the person changed it
        # (NULL = not stored: it keeps following its source).
        if (k %in% names(PERMISOS_DEDUCIDOS)) {
          fuente <- PERMISOS_DEDUCIDOS[[k]]
          fuente_val <- fuente %in% permisos_bloqueados(tk) || isTRUE(input[[paste0("cfg_", tk, "_", fuente)]])
          return(permiso_deducido_guardar(val, mostrado[[k]], fuente_val,
                                          if (.permiso_fijado(before_tk, k)) before_tk[[k]] else NULL))
        }
        val
      }))

      # Multifirma: a tier that gains a critical permission waits for the
      # signatures (the tier's settings as S3 holds them now).
      mf <- tryCatch(multifirma_leer(cid), error = function(e) NULL)
      if (is.null(mf) || multifirma_protege(mf, "usuarios")) {
        actual <- tryCatch(list(v = .s3_leer_para_escribir(S3_KEYS$tiers_config, cid)), error = function(e) NULL)
        antes_tk <- if (is.list(actual$v)) actual$v[[tk]] else NULL
        despues_tk <- nivel_de(antes_tk)
        criticos <- multifirma_nivel_criticos(tk, antes_tk, despues_tk)
        if (is.null(actual) || length(criticos)) {
          g <- multifirma_gancho(shared, "usuarios", paste0("nivel:", tk),
                                 list(tipo = "nivel", nivel = tk, permisos = despues_tk, criticos = criticos), cid = cid)
          if (identical(g, "propuesta")) tier_config_locked(TRUE)
          if (!identical(g, "libre")) return()
        }
      }

      tryCatch({
        r <- .tiers_config_guardar(cid, tk, nivel_de)
        before_tk   <- r$before
        full_config <- r$full
        tier_config_rv(full_config)   # what S3 holds now, other sessions' tiers included
        tier_config_locked(TRUE)
        tryCatch(shared$permisos_version(shared$permisos_version() + 1L), error = function(e) NULL)
        showNotification(
          tr("niveles.config.aviso.guardada", nivel = TIER_META[[tk]]),
          type = "message", duration = 2)
        tryCatch(log_action(
          user        = shared$current_user() %||% "",
          module      = "tiers",
          action      = "guardar_tier_config",
          description = sprintf("Configuración del tier «%s» actualizada", TIER_META[[tk]] %||% tk),
          target_id   = tk,
          metadata    = list(tier = tk, before = before_tk, after = full_config[[tk]]),
          client_id             = cid,
          viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) NULL)
        ), error = function(e) NULL)
      }, tiers_config_no_leida = function(e) {
        showNotification(tr("niveles.config.aviso.no_leida"), type = "error")
      }, s3_conflicto = function(e) {
        showNotification(tr("comun.guardado_conflicto"), type = "error")
      }, error = function(e) {
        showNotification(tr("niveles.config.aviso.error_guardar", error = e$message), type = "error")
      })
    })

  })
}
