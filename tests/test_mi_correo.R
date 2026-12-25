# =============================================================================
# tests/test_mi_correo.R
# Correo del usuario, part 4: «Mi correo» (R/mi_correo.R), the user registers
# their own e-mail with a code sent to it.
#   A. mi_correo_revisar(), pure: format; not their current one; not used by
#      another live account of the client (main or other e-mails) nor by
#      another account in the global index (fingerprint); their own index
#      row does not count; the code is 6 random digits.
#   B. mi_correo_guardar() on the in-memory S3: saves the address (lowercase)
#      on S3's current table, keeps the others' rows, logs before and after;
#      checks again and refuses an address another session just took.
#   C. the module on testServer: a bad address sends nothing; a good one
#      mails a code; a wrong code saves nothing; the right one saves, delivers
#      the waiting e-mails and updates the state; an expired code, too many
#      tries and a staff visit save nothing.
#   D. the e-mail carries the code and escapes the name.
#   E. app.R loads the file, runs the module, shares its state and draws
#      the button in the ☰ panel only at home, and only while the account
#      has no confirmed address (Ajustes › «Mi cuenta» changes it: the
#      state's "abrir" attribute, C7b/C10b).
# S3 is the in-memory store (tests/helpers/s3_memoria.R); send_email and
# log_action are local stand-ins.
# Run from project root:  Rscript --vanilla tests/test_mi_correo.R
# =============================================================================
cat("=== test_mi_correo ===\n\n")
source("tests/helpers/s3_memoria.R")
suppressPackageStartupMessages(library(shiny))
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
Sys.setenv(HOPDESK_SECRETS_KEY = openssl::base64_encode(openssl::rand_bytes(32)))
source("tests/helpers/server_usuarios_archivos.R")
cargar_server_usuarios()
source("R/mi_correo.R")
registro <- list()
log_action <- function(...) { registro[[length(registro) + 1L]] <<- list(...); invisible(NULL) }
enviados <- list(); envio_ok <- TRUE
send_email <- function(to, subject, html, queue_on_fail = TRUE) {
  enviados[[length(enviados) + 1L]] <<- list(to = to, subject = subject, html = html)
  envio_ok
}
codigo_de <- function(html) regmatches(html, regexpr("[0-9]{6}", html))

HASH <- hash_password("Segura#2026")   # a real hash: a plaintext one is migrated (and written) on read
u <- function(name, email = NA_character_, extra = NA_character_, deleted = FALSE)
  data.frame(id = paste0("id_", name), account_code = paste0("U", name), username = name, password_hash = HASH,
             display_name = toupper(name), tier = "admin", client_id = "acme", permisos = "{}",
             group_ids = "[]", allowed_clients = "[]", email = email, emails_extra = extra,
             requires_password_change = FALSE, activo = TRUE, created_at = "", last_login = NA_character_,
             deleted = deleted, deleted_at = NA_character_, stringsAsFactors = FALSE)
TABLA <- rbind(u("ana"), u("beto", "beto@acme.mx", '["beto2@acme.mx"]'), u("viejo", "viejo@acme.mx", deleted = TRUE))
IDX <- data.frame(username = c("ana", "beto", "zoe"), home_folder = c("acme", "acme", "otro"),
                  account_code = "U", created_at = "", active = TRUE,
                  correo_huella = c(correo_huella("ana@viejo.mx"), correo_huella("beto@acme.mx"), correo_huella("zoe@otro.mx")),
                  stringsAsFactors = FALSE)

# ── A. Pure ──────────────────────────────────────────────────────────────────
rv <- function(correo, usuario = "ana", us = TABLA, idx = IDX)
  mi_correo_revisar(correo, usuario, "acme", us, idx, tryCatch(correo_huella(correo_normalizar(correo)), error = function(e) NA))
ok("A1: un correo mal escrito se rechaza", identical(rv("ana@")$error, "cuentas.error.correo_formato"))
ok("A2: un correo bueno pasa, normalizado", is.null(rv(" Ana@Nueva.MX ")$error) && identical(rv(" Ana@Nueva.MX ")$correo, "ana@nueva.mx"))
ok("A3: su correo actual: «ya es tu correo»", identical(rv("beto@acme.mx", "beto")$error, "cuentas.mi_correo.error.mismo"))
ok("A4: el correo principal de otra cuenta del cliente: ocupado", identical(rv("beto@acme.mx")$error, "cuentas.mi_correo.error.ocupado"))
ok("A5: otro correo (emails_extra) de otra cuenta: ocupado", identical(rv("BETO2@acme.mx")$error, "cuentas.mi_correo.error.ocupado"))
ok("A6: el de una cuenta borrada no cuenta", is.null(rv("viejo@acme.mx")$error))
ok("A7: el de una cuenta de OTRO cliente (huella del índice): ocupado", identical(rv("zoe@otro.mx")$error, "cuentas.mi_correo.error.ocupado"))
ok("A8: su propia fila del índice no cuenta", is.null(rv("ana@viejo.mx")$error))
ok("A9: sin huella (sin llave) no se revisa el índice; la tabla sí",
   is.null(mi_correo_revisar("zoe@otro.mx", "ana", "acme", TABLA, IDX, NA_character_)$error) &&
     identical(mi_correo_revisar("beto@acme.mx", "ana", "acme", TABLA, IDX, NA_character_)$error, "cuentas.mi_correo.error.ocupado"))
ok("A10: una cuenta que no está: sin_cuenta", identical(rv("x@y.mx", "nadie")$error, "cuentas.mi_correo.error.sin_cuenta"))
cods <- replicate(20, mi_correo_codigo_nuevo())
ok("A11: el código son 6 dígitos y cambia", all(grepl("^[0-9]{6}$", cods)) && length(unique(cods)) > 15L)

# ── B. Save ──────────────────────────────────────────────────────────────────
K <- "acme/usuarios.rds"; KI <- "hd-admin/username_index.rds"
reset <- function() { s3_memoria_reset(); assign(K, TABLA, envir = .mem); assign(KI, IDX, envir = .mem)
  registro <<- list(); enviados <<- list(); envio_ok <<- TRUE }
reset()
g <- mi_correo_guardar("acme", "ana", "Ana@Nueva.mx")
t <- get(K, envir = .mem)
ok("B1: se guarda su correo (en minúsculas) y las demás filas siguen igual",
   isTRUE(g$ok) && identical(t$email[t$username == "ana"], "ana@nueva.mx") &&
     { cols <- c("username", "email", "emails_extra", "deleted")
       a <- t[t$username != "ana", cols]; b <- TABLA[TABLA$username != "ana", cols]
       isTRUE(all.equal(a[order(a$username), ], b[order(b$username), ], check.attributes = FALSE)) })
ok("B2: regresa sus correos (para entregar la cola)", identical(g$correos, "ana@nueva.mx"))
lg <- Filter(function(l) identical(l$action, "cambiar_mi_correo"), registro)
ok("B3: la bitácora dice antes y después, con su usuario",
   length(lg) == 1L && identical(lg[[1]]$user, "ana") && identical(lg[[1]]$client_id, "acme") &&
     identical(lg[[1]]$metadata$correos$despues, "ana@nueva.mx") && !length(lg[[1]]$metadata$correos$antes))
reset()
t2 <- TABLA; t2$email[t2$username == "beto"] <- "otra@acme.mx"; t2$emails_extra[t2$username == "beto"] <- '["ana@nueva.mx"]'
assign(K, t2, envir = .mem)
g2 <- mi_correo_guardar("acme", "ana", "ana@nueva.mx")
ok("B4: si otra sesión ya lo tomó, se rechaza al guardar y no se escribe nada",
   identical(g2$error, "cuentas.mi_correo.error.ocupado") && isTRUE(all.equal(get(K, envir = .mem), t2)))

# ── C. The module ────────────────────────────────────────────────────────────
showModal <- function(ui) { modal <<- paste(as.character(ui), collapse = ""); invisible(NULL) }
removeModal <- function(...) { modal <<- ""; invisible(NULL) }
avisos <- character(0)
showNotification <- function(ui, ...) { avisos <<- c(avisos, paste(ui, collapse = "")); invisible("id") }
modal <- ""
reset()
correos_pendientes_guardar("acme", "ana", "semanal|lunes", "Tu semana", "<p>s</p>", vence = Sys.time() + 86400, ahora = Sys.time() - 60)
reloj <- Sys.time()
visita <- reactiveVal(FALSE)
info <- reactiveVal(list(user = "ana", name = "Ana <b>", client_id = "acme"))
.al_final <- FALSE
res <- tryCatch(testServer(mi_correo_server, args = list(usuario = info, visitando = function() visita(),
                                                         ahora = function() reloj), {
  session$flushReact()
  ok("C0: el estado dice que no tiene correo", is.na(session$returned()$correo) && isTRUE(session$returned()$leido))
  session$setInputs(abrir = 1)
  ok("C1: abrir muestra el campo del correo", grepl("mic-correo|\"correo\"", modal) || grepl("correo", modal))
  session$setInputs(correo = "beto@acme.mx", mandar = 1)
  ok("C2: un correo ocupado: aviso en el diálogo y no se manda nada",
     !length(enviados) && grepl(tr("cuentas.mi_correo.error.ocupado"), modal, fixed = TRUE))
  session$setInputs(correo = "Ana@Nueva.mx", mandar = 2)
  ok("C3: un correo bueno: se le manda un código (a ese correo, no al de nadie más)",
     length(enviados) == 1L && identical(enviados[[1]]$to, "ana@nueva.mx") && length(codigo_de(enviados[[1]]$html)) == 1L)
  cod <- codigo_de(enviados[[1]]$html)
  malo <- sprintf("%06d", (as.integer(cod) + 1L) %% 1000000L)
  session$setInputs(codigo = malo, confirmar = 1)
  ok("C4: un código equivocado no guarda nada",
     is.na(get(K, envir = .mem)$email[1]) && grepl(tr("cuentas.mi_correo.error.codigo"), modal, fixed = TRUE))
  session$setInputs(codigo = paste0(" ", cod, " "), confirmar = 2)
  t <- get(K, envir = .mem)
  ok("C5: el código bueno guarda el correo", identical(t$email[t$username == "ana"], "ana@nueva.mx"))
  ok("C6: y le entrega lo que le esperaba, a su correo nuevo, y lo dice",
     length(enviados) == 2L && identical(enviados[[2]]$subject, "Tu semana") &&
       any(grepl(tr_n("cuentas.mi_correo.listo_con", 1L), avisos, fixed = TRUE)))
  session$flushReact()
  ok("C7: el estado ya trae su correo", identical(session$returned()$correo, "ana@nueva.mx"))
  modal <<- ""
  f_abrir <- attr(session$returned, "abrir")
  ok("C7b [MI CORREO EN AJUSTES]: el estado cuelga abrir(); abre el diálogo con su correo de hoy, para cambiarlo",
     is.function(f_abrir) && isTRUE(f_abrir()) && grepl("ana@nueva.mx", modal, fixed = TRUE) &&
       grepl(tr("cuentas.mi_correo.mandar"), modal, fixed = TRUE))

  # an expired code
  reset(); enviados <<- list()
  session$setInputs(correo = "ana@otra.mx", mandar = 3)
  cod <- codigo_de(enviados[[1]]$html)
  reloj <<- reloj + (MI_CORREO_MINUTOS + 1) * 60
  session$setInputs(codigo = cod, confirmar = 3)
  ok("C8: un código vencido no guarda nada", is.na(get(K, envir = .mem)$email[1]) &&
       grepl(tr("cuentas.mi_correo.error.caduco"), modal, fixed = TRUE))
  # too many wrong tries
  reloj <<- Sys.time(); reset(); enviados <<- list()
  session$setInputs(correo = "ana@otra.mx", mandar = 4)
  cod <- codigo_de(enviados[[1]]$html)
  for (k in seq_len(MI_CORREO_INTENTOS)) session$setInputs(codigo = "000000x", confirmar = 3 + k)
  session$setInputs(codigo = cod, confirmar = 100)
  ok("C9: tras MI_CORREO_INTENTOS códigos equivocados, ni el bueno guarda", is.na(get(K, envir = .mem)$email[1]))
  # a staff visit
  visita(TRUE); enviados <<- list()
  session$setInputs(correo = "ana@otra.mx", mandar = 5)
  ok("C10: de visita en un cliente no se manda ni se guarda nada", !length(enviados))
  modal <<- ""; n_avisos <- length(avisos)
  ok("C10b [MI CORREO EN AJUSTES]: de visita, abrir() no abre el diálogo y avisa",
     identical(attr(session$returned, "abrir")(), FALSE) && !nzchar(modal) &&
       any(grepl(tr("cuentas.mi_correo.error.visitando"), avisos[-seq_len(n_avisos)], fixed = TRUE)))
  visita(FALSE)
  # a send that fails
  envio_ok <<- FALSE
  session$setInputs(correo = "ana@otra2.mx", mandar = 6)
  ok("C11: si el código no sale, lo dice", grepl(tr("cuentas.mi_correo.error.no_salio"), modal, fixed = TRUE))
  envio_ok <<- TRUE
  .al_final <<- TRUE
}), error = function(e) { message("  ERROR testServer: ", conditionMessage(e)); FALSE })
ok("C: el módulo corrió hasta el final", isTRUE(.al_final))

# ── D. The e-mail ────────────────────────────────────────────────────────────
h <- mi_correo_email_html("Ana <script>", "042917", idioma = "es")
ok("D1: el correo trae el código y escapa el nombre",
   grepl("042917", h, fixed = TRUE) && !grepl("<script>", h, fixed = TRUE) && grepl("Ana &lt;script&gt;", h, fixed = TRUE))

# ── E. app.R ─────────────────────────────────────────────────────────────────
app <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ok("E1: app.R carga R/mi_correo.R", grepl('source("R/mi_correo.R")', app, fixed = TRUE))
ok("E2: app.R corre el módulo y comparte su estado (shared$mi_correo)",
   grepl('mi_correo_estado <- mi_correo_server("mic"', app, fixed = TRUE) && grepl("mi_correo         = mi_correo_estado", app, fixed = TRUE))
ok("E3: el botón va en el panel ☰ y solo en casa",
   grepl('if (!in_jump) mi_correo_boton(NS("mic")', app, fixed = TRUE))
b1 <- as.character(mi_correo_boton(NS("mic"), NA_character_))
ok("E4: sin correo el botón invita a registrarlo y abre «Mi correo»",
   grepl(tr("cuentas.mi_correo.registrar"), b1, fixed = TRUE) && grepl("mic-abrir", b1, fixed = TRUE))
ok("E5 [MI CORREO EN AJUSTES]: con el correo ya confirmado, el ☰ no lleva la línea (se cambia en Ajustes › Mi cuenta)",
   is.null(mi_correo_boton(NS("mic"), "a@b.mx")) && !is.null(mi_correo_boton(NS("mic"), "")))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail) quit(status = 1)
