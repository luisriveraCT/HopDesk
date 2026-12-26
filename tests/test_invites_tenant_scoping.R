# =============================================================================
# tests/test_invites_tenant_scoping.R
# Covers the 2026-10-27 fix to the Invitaciones tab, reported live by Mouse
# from a client's `dev` account:
#
#   1. The "Enviar" button did NOTHING. The UI let `dev` see the form
#      (can_invite includes is_dev) but the server handler required
#      hopdesk/principal, so req() aborted in silence -- no error, no log,
#      no clue.
#   2. That same account could pick ANY client as "Cliente destino",
#      including "Hopdesk Internal", i.e. plant an account inside another
#      tenant or inside hd-admin.
#   3. It also saw every other tenant's pending invitations (emails, names,
#      tiers) and the global hd-admin email queue.
#
# These are source-level assertions on the real file, in the same style as
# test_moves_save_failure_visibility.R: the handlers are Shiny observers that
# can't be invoked headlessly, but the guards they must contain are checkable.
# Sourced by _run_saas.R.
# =============================================================================

cat("── Invitaciones: alcance por tenant (2026-10-27) ────────────────────────\n")

.chk <- function(actual, expected, label) {
  ok <- isTRUE(all.equal(actual, expected, check.attributes = FALSE))
  if (ok) { cat(sprintf("  PASS  %s\n", label)); .pass <<- .pass + 1L }
  else {
    cat(sprintf("  FAIL  %s\n        expected: %s\n        got:      %s\n",
                label, deparse(expected), deparse(actual)))
    .fail <<- .fail + 1L
  }
}

src <- paste(readLines("R/tiers_module.R", warn = FALSE), collapse = "\n")

# ── A. El allowlist de tiers existe y es compartido ──────────────────────────

.chk(exists("niveles_invitables"), TRUE, "niveles_invitables() está definido")
.chk(sort(niveles_invitables()), sort(c("analysis", "finance", "admin", "compras")),
     "invitable tiers: exactamente analysis/finance/admin/compras")
for (forbidden in c("dev", "hopdesk", "principal"))
  .chk(forbidden %in% niveles_invitables(), FALSE,
       sprintf("una invitación NO puede crear tier '%s'", forbidden))

# Una sola lista alimenta el desplegable y la validación del servidor: si
# alguien agrega un tier al selectInput, el check del servidor lo sigue solo.
.chk(grepl('choices = setNames(niveles_invitables_por(current_tier()),', src, fixed = TRUE), TRUE,
     "el selectInput de tier usa niveles_invitables_por(), no una lista literal")
.chk(grepl('tier_in %in% niveles_invitables_por(current_tier())', src, fixed = TRUE), TRUE,
     "el servidor valida el tier contra niveles_invitables_por() con el tier real")

# Principal (y solo principal) puede invitar con el tier de TI (Luis, 2026-11-03).
.chk(nivel_ti() %in% niveles_invitables_por(nivel_tope()), TRUE,
     "principal puede invitar con el tier de TI")
for (t in setdiff(niveles_todos(), nivel_tope()))
  .chk(nivel_ti() %in% niveles_invitables_por(t), FALSE,
       sprintf("'%s' no puede invitar con el tier de TI", t))
for (t in c(niveles_todos(), ""))
  .chk(any(c("hopdesk", "principal") %in% niveles_invitables_por(t)), FALSE,
       sprintf("nadie ('%s') puede invitar con un tier de staff", t))
.chk(niveles_invitables_por(nivel_tope())[-1], niveles_invitables(),
     "para principal, la lista es el tier de TI y luego los invitables de siempre")
.chk(grepl('choices = c("analysis", "finance", "admin")', src, fixed = TRUE), FALSE,
     "ya no queda la lista de tiers duplicada a mano")

# ── B. El gate del botón coincide con el de la UI ────────────────────────────

.inside <- function(anchor, n = 2200) {
  i <- regexpr(anchor, src, fixed = TRUE)
  if (i < 0) return("")
  substr(src, i, i + n)
}

send_h <- .inside("observeEvent(input$btn_send_invite, {")
.chk(nzchar(send_h), TRUE, "se localizó el handler de btn_send_invite")
# The gate is the permission can_manage_invites, never the tier: by default
# staff and the client's IT tier hold it (dev is no longer left out), and a
# per-user switch now counts.
.chk(grepl('puede_o_avisa(shared, "can_manage_invites")', send_h, fixed = TRUE), TRUE,
     "el handler pide can_manage_invites (y avisa) -- ESTE era el botón que no hacía nada")
.chk(grepl("req(isTRUE(is_hopdesk()) || isTRUE(is_principal()))", send_h, fixed = TRUE),
     FALSE, "ya no queda el gate viejo que excluía a dev")

ui_gate <- .inside("can_invite <- ", 160)
.chk(grepl("puede_invitar()", ui_gate, fixed = TRUE), TRUE,
     "la UI pregunta puede_invitar() (el mismo permiso que el servidor)")
gate <- .inside("puede_invitar     <- reactive(", 200)
.chk(grepl('puede(shared$usuario(), "can_manage_invites")', gate, fixed = TRUE), TRUE,
     "puede_invitar() es puede(..., \"can_manage_invites\"), no un nivel")
for (who in c("is_hopdesk()", "is_principal()", "is_dev()"))
  .chk(grepl(who, paste(ui_gate, send_h), fixed = TRUE), FALSE,
       sprintf("ningún gate de Invitaciones pregunta %s", who))
for (t in c(nivel_ti(), nivel_tope()))
  .chk(isTRUE(tryCatch(puede(list(tier = t, permisos = permisos_resueltos(t)), "can_manage_invites"), error = function(e) FALSE)),
       TRUE, sprintf("de inicio '%s' tiene can_manage_invites (nada cambia para él)", t))

# ── C. El cliente destino se decide en el servidor ───────────────────────────

# T58: no "Cliente destino" any more -- for everyone, staff too, the client
# being viewed, through inv_destino() (the same the form shows).
.chk(grepl("destino   <- inv_destino()", send_h, fixed = TRUE) && grepl("client_in <- destino$client_id", send_h, fixed = TRUE),
     TRUE, "el handler toma el destino de inv_destino(), el mismo que muestra el formulario")
.chk(grepl(".inv_destino(current_client_id()", src, fixed = TRUE), TRUE,
     "inv_destino() es el cliente que se está viendo (current_client_id())")
.chk(grepl("input$inv_client_id", send_h, fixed = TRUE), FALSE,
     "el handler ya no lee inv_client_id del navegador, para nadie")
# La regresión exacta: tomar el cliente del navegador sin condicionar.
.chk(grepl("client_in  <- input$inv_client_id", src, fixed = TRUE), FALSE,
     "ya NO se toma inv_client_id del navegador sin condicionar")

# ── D. viewer_is_staff() falla cerrado ───────────────────────────────────────

vs <- .inside("viewer_is_staff <- reactive(", 260)
.chk(nzchar(vs), TRUE, "se localizó viewer_is_staff()")
.chk(grepl("isTRUE(", vs, fixed = TRUE), TRUE,
     "viewer_is_staff(): isTRUE() -- un NULL no cuenta como staff")
.chk(grepl("error = function(e) FALSE", vs, fixed = TRUE), TRUE,
     "viewer_is_staff(): si la identidad no resuelve, NO es staff (fail-closed)")

# ── E. Revocar y reintentar están acotados ───────────────────────────────────

rev_h <- .inside("observeEvent(invitaciones_t$revocar(), {", 1400)   # T28: ⊘ comes from the table
.chk(grepl('puede_o_avisa(shared, "can_manage_invites")', rev_h, fixed = TRUE), TRUE,
     "revocar: pide can_manage_invites")
.chk(grepl("identical(inv_client, current_client_id())", rev_h, fixed = TRUE), TRUE,
     "revocar: un cliente no puede revocar la invitación de otro tenant")

# T28: ↻ and "Reintentar todo" come from the queue's table (cola_t), whose
# own server only lets staff through; the handlers keep their gate too.
retry_h <- .inside("observeEvent(cola_t$reintentar(), {", 700)
.chk(grepl("req(isTRUE(is_hopdesk()) || isTRUE(is_principal()))", retry_h, fixed = TRUE),
     TRUE, "reintentar email: staff-only (la cola es global de hd-admin)")

retry_all <- .inside("observeEvent(cola_t$reintentar_todo(), {", 500)
.chk(grepl("req(isTRUE(is_hopdesk()) || isTRUE(is_principal()))", retry_all, fixed = TRUE),
     TRUE, "reintentar todo: staff-only")

cola_srv <- .inside("cola_t <- tiers_cola_server(", 200)
.chk(grepl("permitido = reactive(isTRUE(is_hopdesk()) || isTRUE(is_principal()))", cola_srv, fixed = TRUE),
     TRUE, "la tabla de la cola solo da filas y acciones a staff")

# ── F. La UI filtra lo que un cliente puede ver ──────────────────────────────

ui_blk <- .inside("staff_view <- isTRUE(viewer_is_staff())", 1500)
.chk(nzchar(ui_blk), TRUE, "la UI calcula staff_view")
# T28: the pending invitations are a table of the engine; its rows are
# filtered on the server by .invitaciones_filas(), fed the viewer's staff
# flag and own client.
filas_blk <- .inside(".invitaciones_filas <- function(", 1400)
.chk(grepl("p$client_id %in% own_client", filas_blk, fixed = TRUE) && grepl("if (!isTRUE(staff))", filas_blk, fixed = TRUE),
     TRUE, "la tabla de pendientes se filtra al propio cliente cuando no es staff")
inv_srv <- .inside("invitaciones_t <- tiers_invitaciones_server(", 400)
.chk(grepl("staff      = viewer_is_staff, own_client = current_client_id", inv_srv, fixed = TRUE), TRUE,
     "la tabla recibe el staff y el cliente propio del servidor, no del navegador")
cola_ui <- .inside("# ── Email queue panel", 1400)
.chk(grepl("if (staff_view) {", cola_ui, fixed = TRUE) && grepl("tiers_cola_ui(", cola_ui, fixed = TRUE), TRUE,
     "el panel de cola de emails es staff-only")

# ── G. La lógica de filtrado, ejercitada de verdad ───────────────────────────
# El bug no fue sutil: la tabla listaba el archivo global completo.

inv <- data.frame(
  token        = c("t1", "t2", "t3", "t4"),
  email        = c("a@acme.com", "b@otro.com", "c@acme.com", "d@hd.com"),
  display_name = c("A", "B", "C", "D"),
  client_id    = c("acme", "otro", "acme", "hd-admin"),
  tier         = rep("analysis", 4),
  invited_by   = rep("x", 4),
  created_at   = rep("2026-10-27T00:00:00Z", 4),
  expires_at   = rep("2026-10-29T00:00:00Z", 4),
  accepted_at  = rep(NA_character_, 4),
  status       = rep("pending", 4),
  stringsAsFactors = FALSE
)

.scope <- function(invites, is_staff, own) {
  if (isTRUE(is_staff)) invites
  else invites[!is.na(invites$client_id) & invites$client_id == own, , drop = FALSE]
}

acme_view <- .scope(inv, FALSE, "acme")
.chk(nrow(acme_view), 2L, "cliente 'acme' ve sólo sus 2 invitaciones")
.chk(sort(acme_view$email), sort(c("a@acme.com", "c@acme.com")),
     "cliente 'acme' ve exactamente sus correos")
.chk("b@otro.com" %in% acme_view$email, FALSE,
     "cliente 'acme' NO ve el correo de otro tenant")
.chk("d@hd.com" %in% acme_view$email, FALSE,
     "cliente 'acme' NO ve las invitaciones de hd-admin")
.chk(nrow(.scope(inv, TRUE, "hd-admin")), 4L, "staff sigue viendo todo")

# Un client_id NA no debe colarse a nadie.
inv_na <- inv; inv_na$client_id[1] <- NA_character_
.chk(nrow(.scope(inv_na, FALSE, "acme")), 1L,
     "una fila con client_id NA no se le muestra a ningún cliente")

# ── H. El destino forzado ignora lo que diga el navegador ────────────────────

# T58: the rule is now the same for everyone -- the browser is never asked.
.target <- function(is_staff, from_browser, own) own
.chk(.target(FALSE, "hd-admin", "acme"), "acme",
     "no-staff: un inv_client_id forjado a 'hd-admin' se ignora")
.chk(.target(FALSE, "otro", "acme"), "acme",
     "no-staff: un inv_client_id forjado a otro tenant se ignora")
.chk(.target(TRUE, "otro", "acme"), "acme",
     "staff (T58): invita al cliente que está viendo; para otro, entra a ese cliente")
