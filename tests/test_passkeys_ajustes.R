# =============================================================================
# tests/test_passkeys_ajustes.R
# Ajustes › «Mi cuenta» › «Huella o Face ID» (R/settings/settings_hub.R): the
# same passkeys dialog as the ☰ line (R/passkeys_modulo.R), from Ajustes.
#   1. the sidebar has the line only while passkeys_activo(), for a client and
#      for staff alike, wrapped in .hd-passkey-boton (hidden where the browser
#      cannot do passkeys); off, or without R/passkeys.R loaded, no line and
#      no error;
#   2. on the real settings_observers(): a click calls shared$passkeys_abrir()
#      once; with unsaved IC changes it asks first (the dialog takes the
#      window's place) and opens only after «salir sin guardar»; «seguir»
#      opens nothing.
#
# Run from project root:  Rscript tests/test_passkeys_ajustes.R
# =============================================================================
cat("=== test_passkeys_ajustes ===\n\n")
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
            "R/catalogo_mercado.R", "R/mercado_series.R", "R/settings/settings_mercado_series.R", "R/multifirma.R", "R/settings/settings_multifirma.R", "R/asesor_autorizados.R", "R/settings/settings_asesor_contexto.R", "R/settings/settings_hub.R"))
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

# ── 1. The sidebar ───────────────────────────────────────────────────────────
usuario_de <- function(t) list(user = paste0("u.", t), tier = t, is_staff = is_staff_tier(t),
                               permisos = permisos_resueltos(t, "{}", NULL))
ventana <- function(u) {
  MODALES <<- list()
  show_settings_modal(list(), list(), NULL, list(usuario = function() u))
  MODALES[[length(MODALES)]]
}
txt_cuenta <- tr("tablas.ajustes.hub.mi_cuenta"); txt_huella <- tr("cuentas.passkey.boton")
passkeys_activo <- function() TRUE
for (t in c("admin", "hopdesk")) {
  h <- ventana(usuario_de(t))
  ok(sprintf("1.1 %s, con la función encendida: «Mi cuenta» › «Huella o Face ID», dentro de .hd-passkey-boton", t),
     grepl('id="stg_btn_huella"', h, fixed = TRUE) && grepl(txt_cuenta, h, fixed = TRUE) && grepl(txt_huella, h, fixed = TRUE) &&
       grepl('<div class="hd-passkey-boton">\\s*<hr class="my-1"/>\\s*<p[^>]*>Mi cuenta</p>\\s*<button[^>]*id="stg_btn_huella"', h))
}
h <- ventana(usuario_de("hopdesk"))
ok("1.2 va al pie del menú, después de Admin (staff tiene Admin)",
   regexpr(tr("tablas.ajustes.hub.admin"), h, fixed = TRUE) > 0L &&
     regexpr(tr("tablas.ajustes.hub.admin"), h, fixed = TRUE) < regexpr("stg_btn_huella", h, fixed = TRUE))
passkeys_activo <- function() FALSE
h <- ventana(usuario_de("hopdesk"))
ok("1.3 apagada: ni la línea ni «Mi cuenta» (no se esconde: no existe)",
   nzchar(h) && !grepl("stg_btn_huella", h, fixed = TRUE) && !grepl(txt_cuenta, h, fixed = TRUE))
rm(passkeys_activo)
h <- tryCatch(ventana(usuario_de("hopdesk")), error = function(e) "")
ok("1.4 sin R/passkeys.R cargado (fixtures): la ventana abre igual, sin la línea", nzchar(h) && !grepl("stg_btn_huella", h, fixed = TRUE))
ok("1.5 «Mi cuenta» existe en es y en",
   all(c("tablas.ajustes.hub.mi_cuenta") %in% names(i18n_dict("es"))) &&
     identical(tr("tablas.ajustes.hub.mi_cuenta", idioma = "en"), "My account"))

# ── 2. The real observers ────────────────────────────────────────────────────
CMAP <- c(NTS = "Networks Trucking", NCS = "Networks Crossdocking")
REG  <- list(ar_prefix = "C", ap_prefix = "P", rfcs = character(),
             companies = list(NTS = list(ar = "1027", ap = character()), NCS = list(ar = character(), ap = character())))
correr <- function(clics) {
  abiertos <- 0L; MODALES <<- list()
  error <- tryCatch(suppressMessages({
    shared <- list(usuario = reactiveVal(list(permisos = c(can_manage_interco = TRUE))),
                   current_user = function() "dev", effective_client_id = function() "acme",
                   home_client_id = function() "acme", company_map = reactiveVal(CMAP),
                   interco_v2 = reactiveVal(REG), proveedores_db = reactiveVal(NULL), sap_data = function() list(),
                   passkeys_abrir = function() { abiertos <<- abiertos + 1L; invisible(TRUE) })
    testServer(function(input, output, session) settings_observers(input, output, session, shared),
               { session$flushReact(); clics(session, function() abiertos) })
    NULL
  }), error = function(e) conditionMessage(e))
  list(error = error, abiertos = abiertos, modales = MODALES)
}
sin_guardar <- tr("tablas.ajustes.hub.sin_guardar.titulo")

r <- correr(function(session, n) session$setInputs(stg_btn_huella = 1))
ok("2.1 un clic abre el diálogo de huella una vez", is.null(r$error) && r$abiertos == 1L && !length(r$modales))

paso <- NA
r <- correr(function(session, n) {
  session$setInputs(stg_btn_interco = 1)
  session$setInputs(ic_ar_NTS_1 = "9999")          # an unsaved change in Intercompany
  session$setInputs(stg_btn_huella = 1)
  paso <<- n()
  session$setInputs(ic_discard_confirm = 1)
})
ok("2.2 con cambios sin guardar pregunta primero y no abre; «salir sin guardar» lo abre",
   is.null(r$error) && identical(paso, 0L) && r$abiertos == 1L &&
     any(grepl(sin_guardar, unlist(r$modales), fixed = TRUE)))
r <- correr(function(session, n) {
  session$setInputs(stg_btn_interco = 1)
  session$setInputs(ic_ar_NTS_1 = "9999")
  session$setInputs(stg_btn_huella = 1)
  session$setInputs(ic_discard_cancel = 1)
})
ok("2.3 «seguir editando»: no abre nada", is.null(r$error) && r$abiertos == 0L)
r <- correr(function(session, n) { session$setInputs(stg_btn_interco = 1); session$setInputs(stg_btn_huella = 1) })
ok("2.4 en Intercompany sin cambios: abre directo", is.null(r$error) && r$abiertos == 1L &&
     !any(grepl(sin_guardar, unlist(r$modales), fixed = TRUE)))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
