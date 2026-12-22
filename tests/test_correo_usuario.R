# =============================================================================
# tests/test_correo_usuario.R
# Correo del usuario, parts 1 and 2 (hopdesk_coord/tablas/tareas/
# CORREO_USUARIO_paso0.md):
#   A. the queue of an account with no e-mail (R/correos_pendientes.R), pure:
#      the same (usuario, clave) replaces, never duplicates; the cap of
#      CORREOS_PENDIENTES_MAX per user drops the oldest; adding never drops
#      an expired row in silence (it leaves on delivery, logged);
#      vigentes() leaves out the expired;
#   B. on the in-memory S3: guardar() writes the client's file; entregar()
#      empties the user's queue in one write, sends only the valid ones
#      (oldest first, to every address, with queue_on_fail = TRUE), leaves
#      the other users' rows, and logs the expired ones; a user with no
#      queue sends nothing and writes nothing;
#   C. "Nueva cuenta" on the real tiersServer: an optional e-mail is saved
#      in lowercase; empty is NA; a bad one is refused with nothing saved.
#   D. the account editor: giving an account with no e-mail its address
#      delivers its queue (and says so); a save that does not change the
#      e-mails delivers nothing.
# S3 is the in-memory store of tests/helpers/s3_memoria.R (no network);
# send_email and log_action are local stand-ins.
# Run from project root:  Rscript tests/test_correo_usuario.R
# =============================================================================
cat("=== test_correo_usuario ===\n\n")
source("tests/helpers/s3_memoria.R")
suppressPackageStartupMessages(library(shiny))

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/server_usuarios_archivos.R")
cargar_server_usuarios()
IS_ADMIN_DEPLOYMENT <- TRUE
registro <- list()
log_action <- function(...) { registro[[length(registro) + 1L]] <<- list(...); invisible(NULL) }
enviados <- list()
send_email <- function(to, subject, html, queue_on_fail = TRUE) {
  enviados[[length(enviados) + 1L]] <<- list(to = to, subject = subject, queue_on_fail = queue_on_fail)
  !grepl("FALLA", subject)
}

T0 <- as.POSIXct("2026-12-21 12:00:00", tz = "UTC")
h  <- function(n) T0 + n * 3600
vacia <- .schema_correos_pendientes()
ag <- function(df, u, clave, n = 0, vence = h(n + 24), asunto = clave)
  correos_pendientes_agregar(df, u, clave, asunto, "<p>x</p>", vence, ahora = h(n))

# ── A. Pure ──────────────────────────────────────────────────────────────────
x <- ag(vacia, "Ana", "semanal|lunes", 0, asunto = "semana 1")
x <- ag(x, "ana", "semanal|lunes", 1, asunto = "semana 2")
ok("A1: la misma (usuario, clave) reemplaza a la anterior, sin duplicar",
   nrow(x) == 1L && identical(x$asunto, "semana 2") && identical(x$usuario, "ana"))
x <- ag(x, "ana", "notif|r1", 2)
ok("A2: claves distintas conviven", nrow(x) == 2L && setequal(x$clave, c("semanal|lunes", "notif|r1")))
y <- vacia
for (i in 1:12) y <- ag(y, "ana", paste0("notif|", i), i, vence = h(1000))
y <- ag(y, "beto", "notif|b", 0, vence = h(1000))
ok("A3: tope de CORREOS_PENDIENTES_MAX por usuario; salen las más viejas",
   sum(y$usuario == "ana") == CORREOS_PENDIENTES_MAX &&
     !any(c("notif|1", "notif|2") %in% y$clave[y$usuario == "ana"]) && "notif|12" %in% y$clave)
ok("A3b: el tope de un usuario no toca a otro", sum(y$usuario == "beto") == 1L)
z <- ag(vacia, "ana", "notif|viejo", 0, vence = h(5))
z <- ag(z, "beto", "notif|b", 0, vence = h(5))
z <- ag(z, "ana", "notif|nuevo", 10)
ok("A4: agregar no borra en silencio las vencidas (salen al entregar, con su línea)",
   identical(sort(z$clave), c("notif|b", "notif|nuevo", "notif|viejo")))
v <- ag(ag(vacia, "ana", "a", 0, vence = h(5)), "ana", "b", 1, vence = h(50))
ok("A5: vigentes() deja fuera las vencidas, la más nueva primero",
   identical(correos_pendientes_vigentes(v, "ANA", ahora = h(10))$clave, "b") &&
     identical(correos_pendientes_vigentes(v, "ana", ahora = h(0))$clave, c("b", "a")))
ok("A6: sin usuario o sin clave se rechaza",
   inherits(tryCatch(ag(vacia, "", "x"), error = function(e) e), "error") &&
     inherits(tryCatch(ag(vacia, "ana", ""), error = function(e) e), "error"))

# ── B. On the in-memory S3 ───────────────────────────────────────────────────
s3_memoria_reset()
K <- paste0("acme/", CORREOS_PENDIENTES_KEY)
ok("B0: la cola vive bajo avisos/ (el rol de los jobs solo escribe ahí)", startsWith(CORREOS_PENDIENTES_KEY, "avisos/"))
correos_pendientes_guardar("acme", "ana", "notif|viejo", "Vencido", "<p>v</p>", vence = h(2), ahora = h(0))
correos_pendientes_guardar("acme", "ana", "semanal|lunes", "Semana", "<p>s</p>", vence = h(200), ahora = h(1))
correos_pendientes_guardar("acme", "ana", "notif|r9", "Requisición", "<p>r</p>", vence = h(200), ahora = h(3))
correos_pendientes_guardar("acme", "beto", "notif|b", "De Beto", "<p>b</p>", vence = h(200), ahora = h(3))
ok("B1: guardar() escribe en el archivo del cliente",
   exists(K, envir = .mem) && nrow(get(K, envir = .mem)) == 4L)
g <- Filter(function(l) identical(l$action, "correo_pendiente_guardado"), registro)
ok("B1c: cada correo guardado deja su línea (firmada por sistema, con su clave)",
   length(g) == 4L && all(vapply(g, function(l) identical(l$user, "sistema"), logical(1))) &&
     identical(g[[2]]$metadata$clave, "semanal|lunes") && identical(g[[2]]$target_id, "ana"))
ok("B1b: cuantos() cuenta solo las vigentes del usuario",
   correos_pendientes_cuantos("acme", "ana", ahora = h(5)) == 2L &&
     correos_pendientes_cuantos("acme", "beto", ahora = h(5)) == 1L)
enviados <- list(); registro <- list()
r <- correos_pendientes_entregar("acme", "ana", c("ana@x.mx", "ana2@x.mx"), ahora = h(5))
ok("B2: entrega solo las vigentes, la más vieja primero, a todos sus correos",
   identical(vapply(enviados, `[[`, "", "subject"), c("Semana", "Requisición")) &&
     all(vapply(enviados, function(e) identical(e$to, c("ana@x.mx", "ana2@x.mx")), logical(1))))
ok("B3: cada envío va con queue_on_fail = TRUE (una falla cae a la cola de reintento)",
   all(vapply(enviados, function(e) isTRUE(e$queue_on_fail), logical(1))))
ok("B4: la cola del usuario queda vacía; la de otro usuario sigue",
   identical(get(K, envir = .mem)$usuario, "beto"))
ok("B5: regresa enviados, fallidos y vencidos",
   identical(r, list(enviados = 2L, fallidos = 0L, vencidos = 1L)))
linea <- Filter(function(l) identical(l$action, "correos_pendientes_entregados"), registro)
ok("B6: la escritura lleva su línea en la bitácora, con los vencidos (y ninguna «sin_evento»)",
   length(linea) == 1L && identical(linea[[1]]$client_id, "acme") && identical(linea[[1]]$user, "ana") &&
     identical(linea[[1]]$metadata$vencidos, 1L) && identical(linea[[1]]$metadata$claves_vencidas, "notif|viejo") &&
     !any(vapply(registro, function(l) identical(l$action, "sin_evento"), logical(1))))
antes <- .mem_escrituras; enviados <- list()
r2 <- correos_pendientes_entregar("acme", "ana", "ana@x.mx", ahora = h(6))
ok("B7: sin cola no manda nada", !length(enviados) && r2$enviados == 0L)
ok("B8: sin correos a quién mandar no toca la cola",
   { n0 <- nrow(get(K, envir = .mem)); correos_pendientes_entregar("acme", "beto", character(), ahora = h(6))
     nrow(get(K, envir = .mem)) == n0 })
correos_pendientes_guardar("acme", "carla", "notif|f", "FALLA", "<p>f</p>", vence = h(200), ahora = h(3))
r3 <- correos_pendientes_entregar("acme", "carla", "c@x.mx", ahora = h(5))
ok("B9: un envío fallido se cuenta (send_email ya lo encoló para reintento)",
   r3$fallidos == 1L && r3$enviados == 0L)
# B10: a row that arrives between entregar()'s read and its write stays.
correos_pendientes_guardar("acme", "dina", "notif|1", "Uno", "<p>1</p>", vence = h(200), ahora = h(3))
.leer_orig <- leer_tabla_para_escribir
leer_tabla_para_escribir <- function(...) {
  r <- .leer_orig(...)
  leer_tabla_para_escribir <<- .leer_orig
  correos_pendientes_guardar("acme", "dina", "notif|2", "Dos", "<p>2</p>", vence = h(200), ahora = h(4))
  r
}
enviados <- list()
correos_pendientes_entregar("acme", "dina", "d@x.mx", ahora = h(5))
leer_tabla_para_escribir <- .leer_orig
q <- get(K, envir = .mem)
ok("B10: un correo que llega entre la lectura y la escritura se queda en la cola (no se pierde)",
   identical(q$clave[q$usuario == "dina"], "notif|2") && identical(vapply(enviados, `[[`, "", "subject"), "Uno"))

# ── C. Nueva cuenta, on the real tiersServer ─────────────────────────────────
auth_get_credentials <- function() data.frame(user = character(), stringsAsFactors = FALSE)
update_client_user_count <- function(...) invisible(NULL)
notify_user_limit <- function(...) invisible(NULL)
avisar_cuenta_nueva <- function(...) invisible(NULL)
DEV <- niveles_unico_vivo()[1]
u <- function(name, tier = "admin")
  data.frame(id = paste0("id_", name), account_code = paste0("U000", match(name, c("dev1", "ana"))),
             username = name, password_hash = "x", display_name = toupper(name), tier = tier, client_id = "acme",
             permisos = "{}", group_ids = "[]", allowed_clients = "[]", email = NA_character_,
             requires_password_change = FALSE, activo = TRUE, created_at = "", last_login = NA_character_,
             deleted = FALSE, deleted_at = NA_character_, stringsAsFactors = FALSE)
TABLA <- rbind(u("dev1", DEV), u("ana"))
KEY <- "acme/usuarios.rds"; K_I <- "hd-admin/username_index.rds"
shared <- list(
  current_user_info   = reactiveVal(list(user = "luis", tier = nivel_tope(), is_staff = TRUE)),
  usuario             = reactiveVal(list(user = "luis", tier = nivel_tope(), permisos = permisos_resueltos(nivel_tope()))),
  effective_client_id = function() "acme", home_client_id = function() "hd-admin", current_user = function() "luis",
  jump_client_id = function() "acme", permisos_version = reactiveVal(0L), hop_grants_db = reactiveVal(NULL),
  grupos_db = reactiveVal(NULL))
avisos <- character(0)
showNotification <- function(ui, ...) { avisos <<- c(avisos, paste(ui, collapse = "")); invisible("id") }
showModal <- function(ui) invisible(NULL)
removeModal <- function(...) invisible(NULL)

s3_memoria_reset(); assign(KEY, TABLA, envir = .mem)
assign(K_I, data.frame(username = c("dev1", "ana"), home_folder = "acme", account_code = c("U0001", "U0002"),
                       created_at = "", active = TRUE, stringsAsFactors = FALSE), envir = .mem)
s3 <- function() get(KEY, envir = .mem)
cola_ana <- function() { q <- get0(paste0("acme/", CORREOS_PENDIENTES_KEY), envir = .mem)
  if (is.null(q)) .schema_correos_pendientes() else q[q$usuario == "ana", , drop = FALSE] }
.al_final <- FALSE
res <- tryCatch(testServer(tiersServer, args = list(shared = shared), {
  session$flushReact()
  nueva <- local({ n <- 0L; function(...) {
    n <<- n + 1L
    do.call(session$setInputs, utils::modifyList(
      list(new_tier = "admin", new_activo = TRUE, new_password = "Segura#2026", new_password2 = "Segura#2026",
           new_puesto = "Contadora"),
      list(...)))
    session$setInputs(btn_save_new_user = n); session$flushReact() } })
  antes <- s3(); avisos <<- character(0)
  nueva(new_display_name = "Diana", new_username = "diana", new_email = "diana@empresa<script>")
  ok("C1: un correo inválido en Nueva cuenta se rechaza con aviso y no se guarda nada",
     identical(s3(), antes) && any(grepl(tr("cuentas.error.correo_formato"), avisos, fixed = TRUE)))
  nueva(new_display_name = "Diana", new_username = "diana", new_email = "  Diana@Empresa.MX ")
  d <- s3()[s3()$username %in% "diana", ]
  ok("C2: el correo opcional se guarda en minúsculas", nrow(d) == 1L && identical(d$email, "diana@empresa.mx"))
  nueva(new_display_name = "Elena", new_username = "elena", new_email = "")
  e <- s3()[s3()$username %in% "elena", ]
  ok("C3: sin correo la cuenta se crea igual, con el correo vacío (NA)", nrow(e) == 1L && is.na(e$email))

  # ── D. The account editor delivers the queue ──
  correos_pendientes_guardar("acme", "ana", "semanal|lunes", "Tu semana", "<p>s</p>",
                             vence = Sys.time() + 86400, ahora = Sys.time() - 60)
  clic <- function(a, id, n) { session$setInputs(`usuarios-tabla-accion` = list(accion = a, ids = id, nonce = n)); session$flushReact() }
  guardar <- local({ n <- 0L; function(...) {
    n <<- n + 1L
    session$setInputs(edit_tier = "admin", edit_activo = TRUE, edit_password = "", edit_password2 = "", ...)
    session$setInputs(btn_save_perms = n); session$flushReact() } })
  enviados <<- list(); avisos <<- character(0)
  clic("editar", "ana", 1)
  guardar(edit_display_name = "ANA", edit_puesto = "", edit_email = "")
  ok("D1: guardar sin cambiar los correos no entrega nada", !length(enviados) && nrow(cola_ana()) == 1L)
  clic("editar", "ana", 2)
  guardar(edit_display_name = "ANA", edit_puesto = "", edit_email = "Ana@Empresa.mx")
  ok("D2: al ponerle correo desde el editor se entrega su cola, a su correo nuevo",
     length(enviados) == 1L && identical(enviados[[1]]$to, "ana@empresa.mx") && !nrow(cola_ana()))
  ok("D3: y lo dice", any(grepl(tr_n("cuentas.correos_pendientes.entregados", 1L), avisos, fixed = TRUE)))
  correos_pendientes_guardar("acme", "ana", "notif|x", "Otra", "<p>o</p>", vence = Sys.time() + 86400)
  enviados <<- list()
  clic("editar", "ana", 3)
  guardar(edit_display_name = "Ana R", edit_puesto = "", edit_email = "ana@empresa.mx")
  ok("D4: con correo ya puesto, un guardado que no cambia los correos no toca la cola (ni la lee)",
     !length(enviados) && nrow(cola_ana()) == 1L)
  .al_final <<- TRUE
}), error = function(e) { message("  ERROR testServer: ", conditionMessage(e)); FALSE })
ok("C: el módulo corrió hasta el final", isTRUE(.al_final))
form <- as.character(htmltools::tagList(.tiers_all_panels(NS("trs"))))
ok("C4: el formulario de Nueva cuenta trae el campo con su texto del diccionario",
   grepl(tr("cuentas.usuarios.correo_opcional"), form, fixed = TRUE) && grepl("trs-new_email", form, fixed = TRUE))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail) quit(status = 1)
