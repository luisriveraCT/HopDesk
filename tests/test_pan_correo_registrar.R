# =============================================================================
# tests/test_pan_correo_registrar.R
# Correo del usuario, part 3: Panorama's «Registra tu correo» notice
# (R/panorama_datos.R panorama_correo_aviso(), R/panorama_module.R).
#   A. the notice, pure: only for an account that was read and has no
#      e-mail, and that could receive something (weekly e-mail or
#      Notificaciones) or already has e-mails waiting; the count in the
#      title; it opens MI_CUENTA; one per user (clave correo|registrar|<u>).
#   B. it is a condition: always in Pendiente, never discarded.
#   C. MI_CUENTA is a valid destino that opens «Mi correo» (mic-abrir) and
#      changes no tab.
#   D. on the real panoramaServer (testServer): the notice is among the
#      visible avisos with its count; not once the account has an e-mail;
#      not while visiting a client; following it opens «Mi correo» and
#      changes no tab.
# Run from project root:  Rscript --vanilla tests/test_pan_correo_registrar.R
# =============================================================================
cat("=== test_pan_correo_registrar ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else           { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/s3_memoria.R")   # the avisos are read from S3: the in-memory store
invisible(source("tests/helpers/vencidos_fixture_app.R", local = FALSE))
s3_memoria_reinstalar()
.i18n_dir <- file.path(getwd(), "www", "i18n")
for (f in c("R/tier_registry.R", "R/permisos.R", "R/agenda_filas.R", "R/ui_components.R", "R/avisos.R",
            "R/avisos_alertas_module.R", "R/panorama_datos.R", "R/panorama_publicar_module.R", "R/panorama_module.R",
            "R/correos_pendientes.R"))
  suppressMessages(source(f))

TIER <- niveles_cliente()[1]
quien <- function(permisos = permisos_resueltos(TIER)) list(user = "Ana", tier = TIER, permisos = permisos)
sin  <- list(correo = NA_character_, leido = TRUE)
T0 <- as.POSIXct("2026-12-21 18:00:00", tz = "UTC")

# ── A. The notice ────────────────────────────────────────────────────────────
a <- panorama_correo_aviso(quien(), sin, 3L, ahora = T0)
ok("A1: sin correo y con algo que recibir: un aviso, con su clave por usuario y su vínculo",
   nrow(a) == 1L && identical(a$clave, "correo|registrar|ana") && identical(a$enlace, "MI_CUENTA") &&
     identical(a$tipo, "automatico") && identical(a$severidad, "atencion"))
ok("A2: el título dice cuántos esperan", identical(a$titulo, tr_n("panorama.correo_registrar.titulo_n", 3L)))
ok("A3: con 0 o sin saber cuántos, el título sin número",
   identical(panorama_correo_aviso(quien(), sin, 0L)$titulo, tr("panorama.correo_registrar.titulo")) &&
     identical(panorama_correo_aviso(quien(), sin, NA)$titulo, tr("panorama.correo_registrar.titulo")))
ok("A4: con correo, nada", !nrow(panorama_correo_aviso(quien(), list(correo = "a@b.mx", leido = TRUE), 3L)))
ok("A5: si la cuenta no se leyó, nada (nunca un aviso por una lectura fallida)",
   !nrow(panorama_correo_aviso(quien(), list(correo = NA_character_, leido = FALSE), 3L)) &&
     !nrow(panorama_correo_aviso(quien(), NULL, 3L)))
apagado <- quien(); apagado$permisos[c("can_receive_weekly_email", "can_receive_notifications")] <- FALSE
ok("A6: quien no recibiría nada por correo y no tiene pendientes no lo ve; con pendientes sí",
   !nrow(panorama_correo_aviso(apagado, sin, 0L)) && nrow(panorama_correo_aviso(apagado, sin, 2L)) == 1L)
ok("A7: lo ve su nivel (avisos_visibles lo deja pasar)", nrow(avisos_visibles("cli", quien(), df = a)) == 1L)

# ── B. A condition ───────────────────────────────────────────────────────────
ok("B1: es una condición (correo|...)", isTRUE(.pan_es_condicion(a)))
vista <- T0 + 3600   # already seen
b <- panorama_bloques(panorama_feed(a, vista, usuario = "ana", nivel = TIER), "ana", vista, T0 + 7200)
ok("B2: va en Pendiente aunque ya se haya visto, y no se puede descartar",
   nrow(b$pendiente) == 1L && !nrow(b$antes) && !isTRUE(b$pendiente$descartable[1]))

# ── C. The destino ───────────────────────────────────────────────────────────
d <- panorama_destino("MI_CUENTA")
ok("C1: MI_CUENTA es un vínculo válido, no cambia de pestaña y abre «Mi correo»",
   isTRUE(panorama_enlace_ok("MI_CUENTA")) && is.na(d$tab) && identical(d$abrir, "mic-abrir"))

# ── D. The real module ───────────────────────────────────────────────────────
s3_memoria_reset()
pend_n <- 2L
correos_pendientes_cuantos <- function(cid, usuario, ...) pend_n
corrido <- character(); ido <- character()
shinyjs_runjs <- function(x) corrido <<- c(corrido, x)
assignInNamespace("runjs", function(code) { corrido <<- c(corrido, code); invisible() }, "shinyjs")
salir <- NULL
correr <- function(mc, salto = NULL, expr) {
  shared <- list(interco_v2 = function() list(ar_prefix = "C", ap_prefix = "P", companies = list()),
    company_map = function() CMAP,
    ic_mode = list(AR = function() "exclude", AP = function() "exclude"),
    df_combined_AR = function() NULL, df_combined_AP = function() NULL, pagar_hoy_db = function() NULL,
    pasivos_provisions_db = function() NULL, sap_snapshot_info = function() list(),
    effective_client_id = function() "cli", usuario = function() quien(),
    current_user_info = function() list(user = "ana", name = "Ana", is_staff = FALSE),
    tier_efectivo = function() TIER, fx_fix = function() NULL, moneda_base_cliente = function() list(moneda = "MXN"),
    mi_correo = function() mc, jump_client_id = function() salto)
  res <- NULL
  shiny::testServer(panoramaServer, args = list(shared = shared, activa = shiny::reactive(TRUE),
                                                ir_a = function(tab) ido <<- c(ido, tab)), {
    session$flushReact()
    res <<- eval(expr)
  })
  res
}
vis <- function(mc, salto = NULL) correr(mc, salto, quote(visibles()))
v1 <- tryCatch(vis(sin), error = function(e) { message("  ERROR testServer: ", conditionMessage(e)); NULL })
if (!is.data.frame(v1)) message("  visibles() = ", paste(class(v1), collapse = "/"))
ok("D1: sin correo, el aviso está entre lo visible, con su número",
   is.data.frame(v1) && sum(v1$clave %in% "correo|registrar|ana") == 1L &&
     identical(v1$titulo[v1$clave %in% "correo|registrar|ana"], tr_n("panorama.correo_registrar.titulo_n", 2L)))
v2 <- tryCatch(vis(list(correo = "ana@x.mx", leido = TRUE)), error = function(e) NULL)
ok("D2: con correo, no", is.data.frame(v2) && !any(v2$clave %in% "correo|registrar|ana"))
v3 <- tryCatch(vis(sin, salto = "otro"), error = function(e) NULL)
ok("D3: de visita en un cliente, no", is.data.frame(v3) && !any(v3$clave %in% "correo|registrar|ana"))
corrido <- character(); ido <- character()
tryCatch(correr(sin, NULL, quote({ session$setInputs(ir = "MI_CUENTA"); session$flushReact(); TRUE })),
         error = function(e) message("  ERROR ir: ", conditionMessage(e)))
ok("D4: seguir el vínculo abre «Mi correo» y no cambia de pestaña",
   any(grepl("Shiny.setInputValue('mic-abrir'", corrido, fixed = TRUE)) && !length(ido))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail) quit(status = 1)
