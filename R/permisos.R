# =============================================================================
# R/permisos.R
# Permission registry + puede(), the only way to check a permission.
#
# Each key has its name in www/i18n/*.json ("permisos.<key>"), a default per
# tier (TIER_REGISTRY$<tier>$permisos in R/tier_registry.R) and at least one
# server-side puede() call. tests/test_permisos_vivos.R fails otherwise, so no
# checkbox is ever decorative again.
#
# Fields:
#   grupo       section in the permission editor.
#   interno     Hopdesk-staff permission: a client session never sees it, and
#               a client tier can never hold it (fail-closed, see
#               perm_visible_keys()).
#   pendiente   front that will add the puede() call (e.g. "E"); the live
#               test skips it until then. Remove the field once wired.
#
# Resolution, lowest to highest precedence:
#   1. tier default (registry)
#   2. the client's own "Configuración de niveles" (tiers_config.rds)
#   3. the user's own overrides (usuarios.rds$permisos JSON)
#   4. locked keys of the tier (always ON)
# Internal keys only ever resolve ON for a staff tier.
# =============================================================================

PERMISOS <- list(
  # ── Usuarios y grupo ────────────────────────────────────────────────────
  can_view_tiers                 = list(grupo = "grupo"),
  # T167: edit Usuarios -- create, edit and delete accounts and save the
  # client's "Configuración de niveles". Deduced from can_view_tiers while
  # nobody set it (PERMISOS_DEDUCIDOS): who had the panel keeps editing; a
  # "view only" is this key off. Read by tiersServer (R/tiers_module.R).
  can_edit_accounts              = list(grupo = "grupo"),
  can_manage_empresas            = list(grupo = "grupo"),
  can_manage_invites             = list(grupo = "grupo"),
  # T82: told in Panorama when someone joins the client (a new account or an
  # invitation accepted). By tier dev and admin; per user for anyone else.
  # Read by avisar_cuenta_nueva() (R/usuarios_cuentas.R).
  can_receive_account_notices    = list(grupo = "grupo"),
  # T80b: told in Panorama when the client's weekly email has not gone out
  # (Monday from 17:00, Friday from 17:50 Mexico). By tier dev and admin,
  # HopDesk staff; per user for anyone else. Read by correo_vigia_avisos()
  # (R/avisos_correo_vigia.R).
  can_receive_email_job_notices  = list(grupo = "grupo"),
  # T91a: take down (Desactivar) a Panorama publication someone ELSE made;
  # one's own needs nothing. Never edit another's text. By tier dev and
  # admin, HopDesk staff. Read by the Publicadas observer
  # (R/panorama_publicar_module.R) and the note delete (R/notes_handlers.R).
  can_moderate_panorama          = list(grupo = "grupo"),
  can_configure_erp              = list(grupo = "grupo"),
  # Luis 2026-12-22: download the local updater (actualizador/) from Usuarios,
  # for a client whose ERP is only reachable through a VPN. Tier dev by
  # default; per user for anyone else. Read by actualizador_server()
  # (R/actualizador.R), on the download itself.
  can_download_updater           = list(grupo = "grupo"),
  # Multifirma: see the card in Ajustes, arm it and propose changes to its
  # configuration (which then need the signers). Tier dev and admin by
  # default. Never signs by itself: signing is being a signer. Read by
  # R/settings/settings_multifirma.R (.mfc_puede_gestionar()).
  can_manage_multifirma          = list(grupo = "grupo"),
  # The IC registry only: Admin edits it without the ERP connection's secrets.
  can_manage_interco             = list(grupo = "grupo"),
  can_manage_sync                = list(grupo = "grupo"),
  can_manage_group_branding      = list(grupo = "grupo"),
  can_view_payment_audit         = list(grupo = "grupo"),
  # ── Requisiciones ───────────────────────────────────────────────────────
  can_view_requisiciones         = list(grupo = "requisiciones", pendiente = "E"),
  can_create_requisiciones       = list(grupo = "requisiciones", pendiente = "E"),
  can_edit_requisiciones         = list(grupo = "requisiciones", pendiente = "E"),
  can_trash_own_requisiciones    = list(grupo = "requisiciones", pendiente = "E"),
  can_trash_others_requisiciones = list(grupo = "requisiciones", pendiente = "E"),
  # T138: approve, return or reject a requisition (never one's own: the
  # server refuses it). Only when the client turned approvals on. By tier
  # dev and admin. Read by the decision observers (R/requisiciones_module.R)
  # and Panorama's Pendiente (requisiciones_pendientes_de()).
  can_approve_requisiciones      = list(grupo = "requisiciones"),
  # ── Provisiones, pagos y pasivos ────────────────────────────────────────
  can_edit_provisiones           = list(grupo = "tesoreria"),
  can_convert_provisiones        = list(grupo = "tesoreria"),
  can_register_payments          = list(grupo = "tesoreria"),
  can_confirm_payments           = list(grupo = "tesoreria"),
  can_manage_pasivos             = list(grupo = "tesoreria"),
  can_manage_proveedores         = list(grupo = "tesoreria"),
  can_manage_bancos              = list(grupo = "tesoreria"),
  # Saving or applying payment policies reschedules invoices (save_moves).
  can_manage_policies            = list(grupo = "tesoreria"),
  # Pronósticos (T26): refreshing a series, refreshing all, and editing a
  # subscription change the rates Pasivos uses for its amounts.
  can_refresh_forecasting             = list(grupo = "tesoreria"),
  can_refresh_forecasting_all         = list(grupo = "tesoreria"),
  can_edit_forecasting_subscriptions  = list(grupo = "tesoreria"),
  # Asesor con IA (ASESOR_IA_paso1): ask the advisor panel questions about
  # this client's data. Spends API credit, so it is a permission of its own.
  # Tiers hopdesk, dev, admin and finance by default (Luis, 2026-12-25 PM:
  # finance, admin and dev from the start, not only Treasury). Read by asesor_activo()
  # (R/asesor_module.R), on every question as well as for the button.
  can_use_asesor                      = list(grupo = "tesoreria"),
  # Asesor: notas de contexto (E2_asesor_contexto_bitacora_paso0.md §1). Write
  # a note (a draft), and approve one written by someone else. Read by
  # R/asesor_contexto.R (asesor_contexto_proponer / _aprobar and the rest).
  can_edit_asesor_contexto            = list(grupo = "tesoreria"),
  can_approve_asesor_contexto         = list(grupo = "tesoreria"),
  # Who the advisor's exports go to (E2_asesor_exportacion_paso0.md §1):
  # register and revoke the client's authorized person (at most two). A
  # client permission, by tier dev and admin; giving it is signed when the
  # client protects "usuarios" (MULTIFIRMA_PERMISOS_CRITICOS). Read by the
  # «Persona autorizada» tab (R/settings/settings_asesor_contexto.R).
  can_designate_asesor_receptor       = list(grupo = "tesoreria"),
  # ── Panorama ────────────────────────────────────────────────────────────
  can_publish_panorama           = list(grupo = "panorama", pendiente = "B"),
  # Receives the Monday and Friday Panorama emails (Luis, 2026-11-11: by
  # tier dev and admin; per user for whoever else he names). Read by the
  # scheduled job (front D).
  can_receive_weekly_email       = list(grupo = "panorama"),
  # T138 F3: the Notificaciones email (30 min after a requisition gets an
  # A/B/C tag). No tier has it: while neither the client's tier config nor
  # the user set it, it is what can_receive_weekly_email resolved to
  # (PERMISOS_DEDUCIDOS). Read by notif_destinatarios() (R/notificaciones_correo.R).
  can_receive_notifications      = list(grupo = "panorama"),
  # ── Internos de Hopdesk ─────────────────────────────────────────────────
  can_approve_clients            = list(grupo = "interno", interno = TRUE),
  can_manage_hopdesk_perms       = list(grupo = "interno", interno = TRUE),
  # Luis 2026-12-21: give a staff tier (create an account at it, or move one
  # to it). Only in hd-admin and only the top tier: nivel_staff_permitido()
  # below asks both, so a per-user grant to a lower staff tier is not enough.
  # Read by tiersServer (R/tiers_module.R).
  can_grant_staff_access         = list(grupo = "interno", interno = TRUE),
  can_jump_clients               = list(grupo = "interno", interno = TRUE),
  can_view_client_audit_logs     = list(grupo = "interno", interno = TRUE),
  can_view_staff_audit_log       = list(grupo = "interno", interno = TRUE),
  # Read the advisor's conversation log (E2 paso 0 §2.3): the top tier only
  # at the start. Read by R/asesor_bitacora_visor.R (via tiersServer).
  can_read_asesor_bitacora       = list(grupo = "interno", interno = TRUE),
  # Register a client's signed export request (the PDF, the folio, the
  # notice; E2_asesor_exportacion_paso0.md §2): the top tier only at the start.
  # Read by R/asesor_exportaciones_pantalla.R (via tiersServer).
  can_prepare_asesor_export      = list(grupo = "interno", interno = TRUE),
  # Approve, shorten the wait of, or reject an export request (§3). Only the
  # top tier, by "*"; the screen also asks nivel_es_tope(), so granting it
  # to anyone else does nothing. Read by R/asesor_exportaciones_pantalla.R.
  can_approve_asesor_export      = list(grupo = "interno", interno = TRUE),
  can_manage_tables              = list(grupo = "interno", interno = TRUE, pendiente = "T"),
  # T116 F2: capture the official non-working days (hd-admin/mercado/, one
  # calendar for every client). Read by R/settings/settings_mercado.R.
  can_capture_market_calendar    = list(grupo = "interno", interno = TRUE),
  # Market series by code (YAHOO_paso0.md, piece 3): add a series to
  # hd-admin/mercado/catalogo_extra.rds. Read by R/settings/settings_mercado_series.R.
  can_manage_market_series       = list(grupo = "interno", interno = TRUE),
  # The HopDesk intervention in a client's multifirma (INT_multifirma_paso0b.md
  # §6): upload case B (the legal representative's signed PDF) and, holding
  # the key, apply it once. Authorizing stays with the top tier and
  # can_manage_hopdesk_perms. Read by tiersServer for
  # R/multifirma_intervencion_staff.R.
  can_apply_multifirma_intervencion = list(grupo = "interno", interno = TRUE),
  # The staff advisor (reportes/VEL_asesor_staff_paso0.md §8): only the top
  # tier at first ("*"). Read by asesor_staff_activo() (R/asesor_staff_contexto.R).
  can_use_asesor_staff           = list(grupo = "interno", interno = TRUE)
)

PERMISOS_GRUPOS <- c("grupo", "tesoreria", "requisiciones", "panorama", "interno")

# T138 F3: keys deduced from another while nobody set them (key -> source).
# Not a migration: a key absent (or null) in both the client's tier config
# and the user's overrides takes its source's resolved value, so it follows
# the source until someone changes it on purpose.
PERMISOS_DEDUCIDOS <- c(can_receive_notifications = "can_receive_weekly_email",
                        can_edit_accounts         = "can_view_tiers")

# Whether `lista` (a tier config or a user's overrides) sets `k` to TRUE or
# FALSE. Missing, NULL or NA: not set.
.permiso_fijado <- function(lista, k) {
  if (!is.list(lista) || !k %in% names(lista)) return(FALSE)
  v <- lista[[k]]
  length(v) == 1L && !is.na(suppressWarnings(as.logical(v)))
}

# What an editor stores for a deduced key (T138 F3). `val` is the box now,
# `mostrado` what it showed when drawn, `fuente_val` its source's box now and
# `previo` what was stored (NULL = nothing). Untouched: as it was (NULL keeps
# it following its source). Changed to the source's value: NULL (it follows
# again). Changed to anything else: that value. NULL = store nothing. Pure.
permiso_deducido_guardar <- function(val, mostrado, fuente_val, previo = NULL) {
  if (identical(isTRUE(val), isTRUE(mostrado))) return(previo)
  if (identical(isTRUE(val), isTRUE(fuente_val))) return(NULL)
  isTRUE(val)
}

# Luis 2026-12-21: may this viewer give `tier` to an account of `client_id`?
# Any client tier: TRUE (the rank rules still apply, tier_assignment_allowed).
# A staff tier: only into hd-admin (in a client folder the sign-in drops it,
# a dead account), only the top tier, and only with can_grant_staff_access.
# `con_permiso`: the caller's puede(<the viewer's own permissions, never "Ver
# como">, "can_grant_staff_access"). Fail-closed on anything unknown.
nivel_staff_permitido <- function(tier, client_id, viewer_tier, con_permiso) {
  if (!is_staff_tier(tier)) return(TRUE)
  identical(tolower(trimws(client_id %||% "")), "hd-admin") &&
    isTRUE(nivel_es_tope(viewer_tier)) && isTRUE(con_permiso)
}

permisos_claves  <- function() names(PERMISOS)
permiso_interno  <- function(k) isTRUE(PERMISOS[[k]]$interno)
permisos_internos <- function() names(Filter(function(p) isTRUE(p$interno), PERMISOS))
permiso_nombre   <- function(k) tr(paste0("permisos.", k))
permisos_de_grupo <- function(g) names(Filter(function(p) identical(p$grupo, g), PERMISOS))

# Keys a viewer may see. Fail-closed: a caller that forgets is_staff = TRUE
# hides the internal permissions rather than exposing them.
perm_visible_keys <- function(is_staff) {
  if (isTRUE(is_staff)) permisos_claves() else setdiff(permisos_claves(), permisos_internos())
}

# Tier defaults as a named logical vector over every key.
permisos_por_defecto <- function(tier) {
  out <- setNames(rep(FALSE, length(PERMISOS)), permisos_claves())
  on  <- .nivel(tier)$permisos
  if (identical(on, "*")) out[] <- TRUE else out[intersect(on, names(out))] <- TRUE
  if (!is_staff_tier(tier)) out[permisos_internos()] <- FALSE
  out
}

permisos_bloqueados <- function(tier) intersect(.nivel(tier)$bloqueados %||% character(), permisos_claves())

.aplicar_overrides <- function(base, ov, tier) {
  if (is.null(ov) || !length(ov)) return(base)
  for (k in intersect(names(ov), names(base))) {
    if (permiso_interno(k) && !is_staff_tier(tier)) next
    base[[k]] <- isTRUE(as.logical(ov[[k]]))
  }
  base
}

.json_a_lista <- function(json) {
  if (is.list(json)) return(json)
  tryCatch(jsonlite::fromJSON(json %||% "{}", simplifyVector = FALSE),
           error = function(e) list())
}

# Full resolution. Returns a named logical vector over every key; an unknown
# tier gets every key OFF.
#   overrides_json   the user's own permisos JSON (or a list)
#   config_cliente   the client's tiers_config.rds list (tier -> key -> bool)
permisos_resueltos <- function(tier, overrides_json = "{}", config_cliente = NULL) {
  base <- permisos_por_defecto(tier)
  if (!es_nivel(tier)) return(base)
  cfg <- if (!is.null(config_cliente)) config_cliente[[tier]] else NULL
  ov  <- .json_a_lista(overrides_json)
  if (!is.null(cfg)) base <- .aplicar_overrides(base, cfg, tier)
  base <- .aplicar_overrides(base, ov, tier)
  # T138 F3: a deduced key nobody set follows its source.
  for (k in names(PERMISOS_DEDUCIDOS))
    if (!.permiso_fijado(cfg, k) && !.permiso_fijado(ov, k)) base[[k]] <- base[[PERMISOS_DEDUCIDOS[[k]]]]
  base[permisos_bloqueados(tier)] <- TRUE
  base
}

# T188: what a session gets while a source of its permissions is not read --
# the client's tiers_config.rds or the user's own overrides (usuarios.rds),
# because the read failed or has not happened yet. Every key OFF but the
# tier's locked ones, which are ON whatever those sources say. Never the
# registry's defaults: a failed read is not "never configured", and the
# defaults can be MORE than the client set (an Admin whose payment
# confirmation was switched off had it back). An unknown tier: all OFF, as
# permisos_resueltos() gives it.
permisos_minimos <- function(tier) {
  out <- stats::setNames(rep(FALSE, length(PERMISOS)), permisos_claves())
  if (es_nivel(tier)) out[permisos_bloqueados(tier)] <- TRUE
  out
}

# T188: a permission source as app.R keeps it (.permisos_leer()):
# list(ok, cid, user, valor). It counts only when it was read (ok) for this
# client -- and this user, for the user's own overrides: never another
# client's tier config after a jump, never a read that failed. valor NULL
# with ok = TRUE is a file that does not exist (nothing configured).
permisos_fuente_vigente <- function(fuente, cid, user = NULL) {
  is.list(fuente) && isTRUE(fuente$ok) && is.character(cid) && length(cid) == 1L &&
    identical(fuente$cid, cid) && (is.null(user) || identical(fuente$user, user))
}

# Legacy shape: a named list of booleans. Kept for the existing call sites.
auth_resolve_perms <- function(tier, permisos_json) {
  as.list(permisos_resueltos(tier, permisos_json))
}

# `usuario`: list with $permisos (output of permisos_resueltos()), as built by
# usuario_sesion() in app.R. Anything else answers FALSE.
puede <- function(usuario, permiso) {
  if (!permiso %in% permisos_claves()) {
    warning("[permisos] permiso desconocido: ", permiso, call. = FALSE)
    return(FALSE)
  }
  p <- usuario$permisos
  if (is.null(p)) return(FALSE)
  # T119: a key that is not there is FALSE (fail-closed). p[["k"]] on an
  # atomic vector without that name stop()s ("subscript out of bounds").
  permiso %in% names(p) && isTRUE(p[[permiso]])
}

# T167: a per-session cap on logging refused attempts (the warning to the
# user is not capped). `estado`: an environment owned by the caller's
# session (vistos = keys already logged, tope_escrito). Returns "escribir"
# (a new key under the cap), "repetido" (already logged), "tope" (the first
# new key past the cap: log the one cap line) or "omitir" (log nothing).
intento_tope <- function(estado, llave, n_max = 20L) {
  llave <- paste(llave, collapse = "|")
  if (llave %in% estado$vistos) return("repetido")
  if (length(estado$vistos) >= n_max) {
    if (isTRUE(estado$tope_escrito)) return("omitir")
    estado$tope_escrito <- TRUE
    return("tope")
  }
  estado$vistos <- c(estado$vistos, llave)
  "escribir"
}

# T87-M5: the refusal's text for `usuario`. The permission is named only to
# someone who can see Usuarios (staff, or can_view_tiers) -- who can do
# something about it; anyone else is told to ask who manages the users, and
# never learns the names of permissions they do not hold.
permiso_denegado_texto <- function(usuario, permiso = NULL) {
  ve_usuarios <- isTRUE(usuario$is_staff) || isTRUE(tryCatch(puede(usuario, "can_view_tiers"), error = function(e) FALSE))
  nombre <- if (!is.null(permiso) && length(permiso) == 1L && !is.na(permiso) && permiso %in% permisos_claves())
    permiso_nombre(permiso) else NULL
  if (ve_usuarios && !is.null(nombre)) tr("permisos.denegado", permiso = nombre) else tr("permisos.denegado_generico")
}

# For observers: shows the standard refusal and returns FALSE when the
# session's user lacks `permiso`. Usage: if (!puede_o_avisa(shared, "k")) return()
puede_o_avisa <- function(shared, permiso, session = shiny::getDefaultReactiveDomain()) {
  u <- tryCatch(shiny::isolate(shared$usuario()), error = function(e) NULL)
  if (puede(u, permiso)) return(TRUE)
  message(sprintf("[permisos] denegado %s a %s (%s)", permiso,
                  u$user %||% "?", u$tier %||% "?"))
  if (!is.null(session))
    shiny::showNotification(permiso_denegado_texto(u, permiso), type = "error", session = session)
  FALSE
}
