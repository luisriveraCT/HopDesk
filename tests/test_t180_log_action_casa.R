# =============================================================================
# tests/test_t180_log_action_casa.R
# T180 (2026-12-15): a log_action() without the actor's home, in a CLIENT
# user's session, on the shared deployment (CLIENT_ID = "hd-admin").
# log_action() took the deployment's CLIENT_ID as the home, so the row was
# "staff inside acme" (T87): signed "hd-staff" in the client's own log, with
# the user's name taken out, and copied whole to hd-admin. Two real holes
# that the syntax guardian (test_saas_log_action_scoping.R) let pass:
#   H1. pasivos_log_audit() (R/pasivos_audit.R) forwards its
#       viewer_home_client_id = NULL, and none of its 26 callers gives one:
#       every Pasivos action of a client user;
#   H2. "Enviar abonos a Agenda" (R/staging_browse_module.R) wrote
#       viewer_home_client_id = NULL literally.
# The fix: no home -> this session's home, then the deployment's (R/app_audit.R),
# and H2 passes the session's home itself. Outside a session, and for staff
# jumped into a client, nothing changes; an explicit home still wins.
# Real log_action() and pasivos_log_audit(); the real abono observer through
# testServer (the abono fixture's pieces). S3 is tests/helpers/s3_memoria.R.
# Run from project root:  Rscript --vanilla tests/test_t180_log_action_casa.R
# =============================================================================
cat("=== test_t180_log_action_casa ===\n\n")
suppressPackageStartupMessages({ library(shiny); library(tibble); library(dplyr) })
source("tests/helpers/s3_memoria.R")
cargar <- function(archivo, nombres) for (e in parse(archivo, keep.source = FALSE))
  if (is.call(e) && as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres)
    eval(e, envir = globalenv())
cargar("R/global.R", "%||%")   # the app's own: NULL, length 0 and NA all fall through
cargar("R/persistence.R", c("active_abonos_summary", "upsert_pagar_hoy"))
cargar("R/data_pipeline.R", "abonos_por_reflejar")   # abonos etapa 1: abono_facturas() nets with it
cargar("R/ui_components.R", c("moneda_base_sesion", "monedas_para_capturar", "monedas_para_filtrar"))
suppressMessages(for (f in c("R/zona.R", "R/i18n.R", "R/monedas.R", "R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R",
                             "R/hd_table.R", "R/staging_browse_module.R", "R/app_audit.R", "R/pasivos_audit.R")) source(f))
assign(".i18n_dir", file.path(getwd(), "www", "i18n"), envir = globalenv())
source("tests/helpers/abono_datos_prueba.R")

.pass <- 0L; .fail <- 0L
ok <- function(label, cond, detalle = NULL) {
  if (isTRUE(cond)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else {
    cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L
    if (length(detalle)) cat("       ", paste(utils::head(detalle, 5), collapse = "\n        "), "\n")
  }
}

# The staff directory (hd-admin's users): ana is acme's own user, not staff.
STAFF <- list(user = "zz_t180_staff", nombre = "Zelda Kanaryx Qwertzil", code = "S9180")
auth_load_usuarios <- function(client_id = NULL)
  data.frame(username = STAFF$user, display_name = STAFF$nombre, account_code = STAFF$code, tier = "hopdesk",
             stringsAsFactors = FALSE)
# pasivos_log_audit()'s own table is not what this test is about.
.pasivos_audit_leer_para_agregar <- function(client_id) NULL
save_pasivos_audit <- function(df, client_id = NULL) invisible(TRUE)
.pasivos_audit_agregar <- function(nuevas, client_id) invisible(TRUE)   # T186: the append, as one write operation
# The Agenda (pagar_hoy) in memory.
D <- abono_datos_prueba(hoy_usuario())
ALMACEN <- new.env()
safe_load_pagar_hoy <- function(username = NULL, client_id = NULL) ALMACEN$ph
save_pagar_hoy <- function(df, username = NULL, client_id = NULL, base = NULL) { ALMACEN$ph <- df; invisible(TRUE) }
# Every log_action() call, as its caller wrote it, then the real one.
.log_action_real <- log_action
LLAMADAS <- list()
log_action <- function(...) { LLAMADAS[[length(LLAMADAS) + 1L]] <<- list(...); .log_action_real(...) }

log_de <- function(cid) {
  .audit_flush_ahora()
  x <- tryCatch(read_audit_log(cid), error = function(e) NULL)
  if (is.null(x)) .APP_AUDIT_SCHEMA() else x
}
texto <- function(df) paste(unlist(lapply(df, as.character)), collapse = " | ")
sesion <- function(casa) { s <- MockShinySession$new(); s$userData$hd_cliente_casa <- function() casa; s }
reinicia <- function(despliegue) {
  s3_memoria_reset(); Sys.setenv(CLIENT_ID = despliegue); t87_directorio_invalidar(); LLAMADAS <<- list()
}
pasivo <- function(user, cid) pasivos_log_audit("liability.created", user = user, empresa = "NLM",
                                                target_kind = "liability", target_id = "L-1",
                                                after = list(monto = 100), client_id = cid)

# The real abono observer of acme's screen, as `user`, with the session's home `casa`.
abono_enviar <- function(user, casa) {
  ALMACEN$ph <- D$pagar_hoy
  hoy <- hoy_usuario()
  f <- abono_facturas(D$sap$AP, D$abonos, "AP", desde = hoy - 15, hasta = hoy + 15)
  id <- f$id[f$Documento == "F-101"]
  servidor <- function(input, output, session)
    setup_abono_browse(input, output, session,
      sap_data = reactive(D$sap), abonos_db = reactiveVal(D$abonos), pagar_hoy_db = reactiveVal(D$pagar_hoy),
      current_user = function() user, client_id = function() "acme", autorizado = function() TRUE)
  testServer(servidor, {
    session$userData$hd_cliente_casa <- function() casa
    session$flushReact()
    session$setInputs(`ab_tabla-sel` = list(id))
    session$setInputs(ab_stage = 1)
  })
  list(guardo = any(ALMACEN$ph$Documento == "F-101" & ALMACEN$ph$tipo_item == "abono"),
       llamada = Find(function(a) identical(a$action, "enviar_abonos_a_agenda"), LLAMADAS))
}

cat("== 1. H1 · Pasivos de un usuario del cliente, despliegue compartido ==\n")
reinicia("hd-admin")
withReactiveDomain(sesion("acme"), pasivo("ana", "acme"))
a <- log_de("acme"); h <- log_de("hd-admin")
ok("1.1 la fila de acme la firma ana, no «hd-staff»", nrow(a) == 1L && identical(a$user, "ana"),
   sprintf("acme: %s", paste(a$user, collapse = ",")))
ok("1.2 a hd-admin no llega nada", nrow(h) == 0L, sprintf("hd-admin: %d fila(s) de %s", nrow(h), paste(h$user, collapse = ",")))

cat("== 2. H2 · Enviar abonos a Agenda, el observador real ==\n")
reinicia("hd-admin")
r <- abono_enviar("ana", "acme")
a <- log_de("acme"); h <- log_de("hd-admin")
ok("2.1 no está ciega: el abono se guardó en la Agenda y se registró", isTRUE(r$guardo) && !is.null(r$llamada))
ok("2.2 la llamada pasa la casa de la sesión, no un NULL", identical(r$llamada$viewer_home_client_id, "acme"),
   sprintf("viewer_home_client_id = %s", deparse(r$llamada$viewer_home_client_id)))
ok("2.3 la fila de acme la firma ana", any(a$action == "enviar_abonos_a_agenda" & a$user == "ana") &&
     !any(a$user == "hd-staff"), sprintf("acme: %s", paste(a$user, collapse = ",")))
ok("2.4 a hd-admin no llega nada", nrow(h) == 0L)

cat("== 3. Staff saltado a acme: igual que antes ==\n")
reinicia("hd-admin")
withReactiveDomain(sesion("hd-admin"), pasivo(STAFF$user, "acme"))
a <- log_de("acme"); h <- log_de("hd-admin")
ok("3.1 hd-admin guarda la fila completa, con el usuario del staff",
   any(h$user == STAFF$user & h$action == "liability.created") && grepl("home_client", texto(h), fixed = TRUE))
ok("3.2 acme la recibe firmada hd-staff:<código>, sin el usuario del staff",
   identical(a$user, paste0("hd-staff:", STAFF$code)) && !grepl(STAFF$user, texto(a), fixed = TRUE))
reinicia("hd-admin")
r <- abono_enviar(STAFF$user, "hd-admin")
a <- log_de("acme"); h <- log_de("hd-admin")
ok("3.3 el abono del staff saltado: completo en hd-admin y firmado en acme",
   any(h$user == STAFF$user & h$action == "enviar_abonos_a_agenda") &&
     any(a$user == paste0("hd-staff:", STAFF$code) & a$action == "enviar_abonos_a_agenda"))

cat("== 4. Fuera de una sesión: igual que antes ==\n")
reinicia("hd-admin")
.log_action_real("erp_bot", "erp", "erp_actualizado", "sin casa", client_id = "acme")
h <- log_de("hd-admin")
ok("4.1 sin casa ni sesión, la casa es el CLIENT_ID del despliegue (llega a hd-admin, como antes)",
   any(h$description == "sin casa"))
reinicia("hd-admin")
.log_action_real("erp_bot", "erp", "erp_actualizado", "con casa", client_id = "acme", viewer_home_client_id = "acme")
a <- log_de("acme"); h <- log_de("hd-admin")
ok("4.2 con la casa escrita (los scripts), la fila es del cliente y nada llega a hd-admin",
   identical(a$user, "erp_bot") && nrow(h) == 0L)

cat("== 5. La casa escrita gana a la de la sesión ==\n")
reinicia("hd-admin")
withReactiveDomain(sesion("acme"), .log_action_real("ana", "notes", "eliminar_nota", "en beta", client_id = "beta",
                                                    viewer_home_client_id = "beta"))
b <- log_de("beta"); a <- log_de("acme")
ok("5.1 en una sesión de acme, una fila de beta con casa beta queda en beta y no llega a acme",
   identical(b$user, "ana") && nrow(a) == 0L)

cat("== 6. Despliegue de un solo cliente: igual que antes ==\n")
reinicia("acme")
withReactiveDomain(sesion("acme"), pasivo("ana", "acme"))
a <- log_de("acme"); h <- log_de("hd-admin")
ok("6.1 la fila de acme la firma ana y nada llega a hd-admin", identical(a$user, "ana") && nrow(h) == 0L)

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
