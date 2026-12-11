# =============================================================================
# tests/test_t161_login_enter.R
# T161: the sign-in never sends itself. shinymanager's bindEnter.js clicked
# "Entrar" on an Enter in the USER field too: picking the saved user from
# Chrome's autofill list with Enter sent the form with the password Chrome had
# filled, and an Enter with half a password was a wrong attempt.
#   1. www/login_guardia.js, in node over a small fake DOM
#      (tests/helpers/t161_login_dom.js, with bindEnter as it is in
#      shinymanager 1.0.410):
#        - Enter in the user field sends nothing, and the focus goes to the
#          password, whether bindEnter was bound before or after the guard;
#        - Enter in the password, or a click on the button, with a field
#          empty sends nothing, shows no loading screen, marks the field;
#        - both filled: one sending, one loading screen;
#        - the same on the password-change form (pwd_one, pwd_two, update_pwd);
#        - counter-proof: without the guard the same model sends (the bug).
#   2. R/auth.R: an empty user or password returns FALSE before the
#      credentials are read (no scrypt), and the log line names no user.
#   3. the two texts exist in es and en; app.R loads the guard in tags_top.
# Run from project root:  Rscript tests/test_t161_login_enter.R
# =============================================================================
cat("=== test_t161_login_enter ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
GUARDIA <- Sys.getenv("T161_GUARDIA", "www/login_guardia.js")   # the mutants point it elsewhere
DOM <- "tests/helpers/t161_login_dom.js"
es <- jsonlite::fromJSON("www/i18n/es.json")
en <- jsonlite::fromJSON("www/i18n/en.json")

# ── 1. The guard, in node ───────────────────────────────────────────────────
node <- Sys.which("node")
if (!nzchar(node)) {
  cat(" SKIP: node no está instalado (las pruebas 1 no corren)\n")
} else {
  correr <- function(guardia) {
    out <- system2(node, c(shQuote(DOM), shQuote(guardia), shQuote("www/i18n/es.json")), stdout = TRUE)
    jsonlite::fromJSON(paste(enc2utf8(out), collapse = ""), simplifyVector = FALSE)
  }
  r <- correr(GUARDIA)
  nada <- function(x) identical(x$envios, 0L) && identical(x$cargas, 0L)
  ok("1a Enter en USUARIO (contraseña autollenada): 0 envíos, 0 pantalla de carga, foco a la contraseña",
     nada(r$enter_usuario) && identical(r$enter_usuario$foco, "auth-user_pwd"))
  ok("1b igual con bindEnter enlazado ANTES de la guarda (el orden de carga no importa)",
     nada(r$enter_usuario_bind_antes) && identical(r$enter_usuario_bind_antes$foco, "auth-user_pwd"))
  ok("1c Enter en CONTRASEÑA con el usuario vacío: no envía, marca el usuario y le pone el foco",
     nada(r$enter_pwd_usuario_vacio) && identical(r$enter_pwd_usuario_vacio$foco, "auth-user_id") &&
       identical(r$enter_pwd_usuario_vacio$invalido, "true") &&
       identical(r$enter_pwd_usuario_vacio$aviso, es[["cuentas.entrar.falta_usuario"]]))
  ok("1d un usuario de puros espacios cuenta como vacío",
     nada(r$enter_pwd_usuario_blancos) && identical(r$enter_pwd_usuario_blancos$foco, "auth-user_id"))
  ok("1e Enter en CONTRASEÑA vacía: no envía y pide la contraseña",
     nada(r$enter_pwd_vacia) && identical(r$enter_pwd_vacia$aviso, es[["cuentas.entrar.falta_contrasena"]]))
  ok("1f los dos campos llenos + Enter en contraseña: 1 envío y 1 pantalla de carga",
     identical(r$enter_pwd_lleno$envios, 1L) && identical(r$enter_pwd_lleno$cargas, 1L))
  ok("1g clic en «Iniciar sesión» con la contraseña vacía: 0 envíos, 0 pantalla de carga, foco a la contraseña",
     nada(r$clic_vacio) && identical(r$clic_vacio$foco, "auth-user_pwd"))
  ok("1h clic con los dos campos llenos: 1 envío y 1 pantalla de carga",
     identical(r$clic_lleno$envios, 1L) && identical(r$clic_lleno$cargas, 1L))
  ok("1i al escribir en el campo marcado se quita la marca y el aviso",
     is.null(r$escribir_quita_aviso$invalido) && identical(r$escribir_quita_aviso$aviso, 0L))
  ok("1j cambio de contraseña: Enter en el primer campo no envía y pasa al segundo",
     nada(r$pwd_one_enter) && identical(r$pwd_one_enter$foco, "password-pwd_two"))
  ok("1k cambio de contraseña: Enter en el segundo con los dos llenos envía 1 vez; el botón con uno vacío no",
     identical(r$pwd_two_enter$envios, 1L) && nada(r$update_pwd_vacio))
  ok("1l otra tecla en el usuario no se toca (ni detenida ni prevenida)",
     isFALSE(r$otra_tecla$detenida) && isFALSE(r$otra_tecla$prevenida))
  ok("1n Enter con los dos llenos: primero el change de usuario y contraseña (Shiny manda el valor al momento), luego el envío",
     identical(unlist(r$orden_enter), c("change:auth-user_id", "change:auth-user_pwd", "envio")))
  ok("1o el focus_input tardío de shinymanager no regresa el foco al usuario si un campo ya lo tiene",
     identical(r$focus_tardio$foco, "auth-user_pwd") && nada(r$focus_tardio))
  ok("1p ...y al inicio (nadie con el foco) sí pone el foco en el usuario, como siempre",
     identical(r$focus_al_inicio$foco, "auth-user_id"))
  s <- correr("-")
  ok("1m contraprueba: sin la guarda, el mismo modelo envía con Enter en usuario y con clic vacío (el bug)",
     identical(s$enter_usuario$envios, 1L) && identical(s$clic_vacio$envios, 1L) &&
       identical(s$enter_pwd_usuario_vacio$envios, 1L))
  ok("1q contraprueba: sin la guarda, el focus_input tardío sí se lleva el foco al usuario",
     identical(s$focus_tardio$foco, "auth-user_id"))
}

# ── 2. The server: an empty attempt is never an attempt ─────────────────────
ex <- parse("R/auth.R", keep.source = FALSE, encoding = "UTF-8")
h <- new.env()
leidas <- 0L
h$auth_get_credentials <- function() { leidas <<- leidas + 1L; stop("se leyeron las credenciales") }
for (e in ex) if (is.call(e) && identical(as.character(e[[1]]), "<-") &&
                  identical(as.character(e[[2]]), "auth_check_credentials")) eval(e, envir = h)
chk <- h$auth_check_credentials()
intento <- function(u, p) {
  msgs <- character()
  r <- withCallingHandlers(tryCatch(chk(u, p), error = function(e) "leyó"),
                           message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  list(r = r, msgs = msgs)
}
vacios <- list(c("", "secreta"), c("   ", "secreta"), c("luis.rivera", ""), list(NULL, "x"), list(NA_character_, "x"),
               list("luis.rivera", NULL), list(character(0), "x"))
res <- lapply(vacios, function(v) intento(v[[1]], v[[2]]))
ok("2a usuario o contraseña vacíos (\"\", espacios, NULL, NA, character(0)): FALSE sin leer credenciales ni correr scrypt",
   leidas == 0L && all(vapply(res, function(x) is.list(x$r) && isFALSE(x$r$result) && is.null(x$r$user_info), logical(1))))
ok("2b la línea del log dice «intento vacío ignorado» y no lleva el usuario",
   all(vapply(res, function(x) length(x$msgs) == 1L && grepl("[AUTH] intento vacío ignorado", x$msgs, fixed = TRUE) &&
                !grepl("luis", x$msgs, fixed = TRUE), logical(1))))
lleno <- intento("luis.rivera", " ")
ok("2c una contraseña de un espacio NO es vacía (las contraseñas no se recortan): sí llega a leer credenciales",
   identical(lleno$r, "leyó") && leidas == 1L)
lleno <- intento("luis.rivera", "secreta")
ok("2d un intento con los dos campos llega a leer credenciales (la guarda no se traga los reales)",
   identical(lleno$r, "leyó") && leidas == 2L)

# ── 3. Texts and loading ────────────────────────────────────────────────────
claves <- c("cuentas.entrar.falta_usuario", "cuentas.entrar.falta_contrasena")
ok("3a las dos llaves existen en es y en, con texto",
   all(vapply(claves, function(k) nzchar(es[[k]] %||% "") && nzchar(en[[k]] %||% ""), logical(1))))
js <- paste(readLines("www/login_guardia.js", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ok("3b la guarda usa esas llaves", all(vapply(claves, function(k) grepl(k, js, fixed = TRUE), logical(1))))
app <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
top <- regmatches(app, regexpr("tags_top = tagList\\([\\s\\S]*?tags_bottom = ", app, perl = TRUE))
ok("3c app.R carga login_guardia.js en tags_top de secure_app (la página de entrada)",
   length(top) == 1L && grepl("tags$script(src = \"login_guardia.js", top, fixed = TRUE))
ok("3d la página de entrada trae los textos de la guarda (i18n_head_parcial de cuentas.entrar.falta_ o de todo cuentas.entrar., T162)",
   length(top) == 1L && grepl("i18n_head_parcial\\(\"cuentas\\.entrar\\.(falta_)?\"\\)", top))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
