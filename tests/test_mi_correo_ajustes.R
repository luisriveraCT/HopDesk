# =============================================================================
# tests/test_mi_correo_ajustes.R
# «Mi correo» leaves the ☰ panel once the address is confirmed (Luis: «ya no
# tiene función ahí»), so changing it lives in Ajustes › «Mi cuenta»
# (R/settings/settings_hub.R), the same dialog as the ☰ line (R/mi_correo.R).
#   1. the ☰ line: only while the account has no confirmed address;
#   2. the sidebar: «Mi cuenta» › «Mi correo» for the account at home, with
#      passkeys on or off; never while staff visits a client; with passkeys
#      on, «Huella o Face ID» follows it;
#   3. on the real settings_observers(): a click calls the state's abrir()
#      once; with unsaved IC changes it asks first and opens only after
#      «salir sin guardar».
# Run from project root:  Rscript --vanilla tests/test_mi_correo_ajustes.R
# =============================================================================
cat("=== test_mi_correo_ajustes ===\n\n")
suppressPackageStartupMessages({ library(shiny); library(dplyr) })

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(a, b) if (is.null(a)) b else a

for (f in c("R/i18n.R", "R/tier_registry.R", "R/permisos.R",
            "R/hd_registro.R", "R/hd_piezas.R", "R/monedas.R", "R/hd_columnas.R", "R/hd_table.R",
            "R/settings/settings_cuentas.R", "R/settings/settings_bp.R", "R/mercado.R", "R/settings/settings_mercado.R",
            "R/catalogo_mercado.R", "R/mercado_series.R", "R/settings/settings_mercado_series.R", "R/multifirma.R", "R/settings/settings_multifirma.R", "R/settings/settings_hub.R",
            "R/asesor_contexto.R", "R/asesor_autorizados.R", "R/settings/settings_asesor_contexto.R", "R/mi_correo.R"))
  suppressMessages(source(f))
log_action <- function(...) invisible(NULL)
showNotification <- function(...) invisible("id")
insertUI <- function(...) invisible(NULL)
removeModal <- function(...) invisible(NULL)
load_sap_snapshot <- function(...) list(data = NULL)
proveedoresServer <- function(...) invisible(NULL)
save_interco_v2 <- function(...) invisible(NULL)
bump_sync_version <- function(...) invisible(NULL)
MODALES <- list()
showModal <- function(ui, ...) { MODALES[[length(MODALES) + 1L]] <<- paste(as.character(ui), collapse = ""); invisible(NULL) }

# ── 1. The ☰ line ────────────────────────────────────────────────────────────
ok("1.1 con el correo confirmado, el ☰ no dibuja «Mi correo»", is.null(mi_correo_boton(NS("mic"), "ana@acme.mx")))
for (v in list(NA_character_, NULL, "")) {
  b <- as.character(mi_correo_boton(NS("mic"), v))
  ok(sprintf("1.2 sin correo (%s): la línea amarilla invita a registrarlo y abre el diálogo", deparse(v)),
     grepl("btn-warning", b, fixed = TRUE) && grepl(tr("cuentas.mi_correo.registrar"), b, fixed = TRUE) &&
       grepl("mic-abrir", b, fixed = TRUE))
}

# ── 2. The sidebar ───────────────────────────────────────────────────────────
estado <- function() list(correo = "ana@acme.mx", leido = TRUE)
usuario_de <- function(t) list(user = paste0("u.", t), tier = t, is_staff = is_staff_tier(t),
                               permisos = permisos_resueltos(t, "{}", NULL))
ventana <- function(u, visita = NULL, mi_correo = estado) {
  MODALES <<- list()
  show_settings_modal(list(), list(), NULL, list(usuario = function() u, mi_correo = mi_correo,
                                                 jump_client_id = function() visita))
  MODALES[[length(MODALES)]]
}
txt_cuenta <- tr("tablas.ajustes.hub.mi_cuenta"); txt_correo <- tr("cuentas.mi_correo.titulo")
for (pk in c(FALSE, TRUE)) {
  passkeys_activo <- function() pk
  for (t in c(niveles_cliente()[1], "hopdesk")) {
    h <- ventana(usuario_de(t))
    ok(sprintf("2.1 %s, huella %s: «Mi cuenta» › «Mi correo», visible siempre (fuera de .hd-passkey-boton)",
               t, if (pk) "encendida" else "apagada"),
       grepl(sprintf('<hr class="my-1"/>\\s*<p[^>]*>%s</p>\\s*<button[^>]*id="stg_btn_correo"', txt_cuenta), h) &&
         grepl(txt_correo, h, fixed = TRUE) && !grepl('hd-passkey-boton">\\s*<button[^>]*id="stg_btn_correo"', h))
  }
}
h <- ventana(usuario_de("hopdesk"))
ok("2.2 con huella encendida, «Huella o Face ID» va debajo de «Mi correo», en .hd-passkey-boton",
   regexpr("stg_btn_correo", h, fixed = TRUE) < regexpr("stg_btn_huella", h, fixed = TRUE) &&
     grepl('<div class="hd-passkey-boton">\\s*<button[^>]*id="stg_btn_huella"', h))
h <- ventana(usuario_de("hopdesk"), visita = "acme")
ok("2.3 staff de visita en un cliente: sin «Mi correo» (ahí no se escribe nada); la huella sigue",
   !grepl("stg_btn_correo", h, fixed = TRUE) && grepl("stg_btn_huella", h, fixed = TRUE) &&
     grepl(sprintf('<div class="hd-passkey-boton">\\s*<hr class="my-1"/>\\s*<p[^>]*>%s</p>\\s*<button[^>]*id="stg_btn_huella"', txt_cuenta), h))
passkeys_activo <- function() FALSE
h <- ventana(usuario_de("hopdesk"), visita = "acme")
ok("2.4 de visita y sin huella: ni «Mi cuenta»", !grepl(txt_cuenta, h, fixed = TRUE))
h <- ventana(usuario_de("hopdesk"), mi_correo = NULL)
ok("2.5 sin el módulo (fixtures): la ventana abre igual, sin la línea", nzchar(h) && !grepl("stg_btn_correo", h, fixed = TRUE))

# ── 3. The real observers ────────────────────────────────────────────────────
CMAP <- c(NTS = "Networks Trucking", NCS = "Networks Crossdocking")
REG  <- list(ar_prefix = "C", ap_prefix = "P", rfcs = character(),
             companies = list(NTS = list(ar = "1027", ap = character()), NCS = list(ar = character(), ap = character())))
correr <- function(clics) {
  abiertos <- 0L; MODALES <<- list()
  mc <- function() list(correo = "ana@acme.mx", leido = TRUE)
  attr(mc, "abrir") <- function() { abiertos <<- abiertos + 1L; invisible(TRUE) }
  error <- tryCatch(suppressMessages({
    shared <- list(usuario = reactiveVal(list(permisos = c(can_manage_interco = TRUE))),
                   current_user = function() "dev", effective_client_id = function() "acme",
                   home_client_id = function() "acme", company_map = reactiveVal(CMAP),
                   interco_v2 = reactiveVal(REG), proveedores_db = reactiveVal(NULL), sap_data = function() list(),
                   mi_correo = mc)
    testServer(function(input, output, session) settings_observers(input, output, session, shared),
               { session$flushReact(); clics(session, function() abiertos) })
    NULL
  }), error = function(e) conditionMessage(e))
  list(error = error, abiertos = abiertos, modales = MODALES)
}
sin_guardar <- tr("tablas.ajustes.hub.sin_guardar.titulo")
r <- correr(function(session, n) session$setInputs(stg_btn_correo = 1))
ok("3.1 un clic abre «Mi correo» una vez", is.null(r$error) && r$abiertos == 1L && !length(r$modales))
paso <- NA
r <- correr(function(session, n) {
  session$setInputs(stg_btn_interco = 1)
  session$setInputs(ic_ar_NTS_1 = "9999")
  session$setInputs(stg_btn_correo = 1)
  paso <<- n()
  session$setInputs(ic_discard_confirm = 1)
})
ok("3.2 con cambios sin guardar pregunta primero; «salir sin guardar» lo abre",
   is.null(r$error) && identical(paso, 0L) && r$abiertos == 1L &&
     any(grepl(sin_guardar, unlist(r$modales), fixed = TRUE)))
r <- correr(function(session, n) {
  session$setInputs(stg_btn_interco = 1)
  session$setInputs(ic_ar_NTS_1 = "9999")
  session$setInputs(stg_btn_correo = 1)
  session$setInputs(ic_discard_cancel = 1)
})
ok("3.3 «seguir editando»: no abre nada", is.null(r$error) && r$abiertos == 0L)

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
