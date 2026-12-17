# =============================================================================
# tests/test_t189_token_revocado_sondeo.R
# T189 (PENDIENTES 321): «Salir» in one tab revokes the token
# (shinymanager's .tok$remove), but another tab ALREADY OPEN with the same
# link stayed the account -- reading and saving -- until it reloaded or sat
# idle 15 minutes: current_user_info() asks the registry only when it is
# computed (T148), and T133's 5-minute poll only compared the password change.
# Now that poll also asks tok_sesion_vigente() (in memory, no S3) and a
# revoked token leaves by the same path as «Salir».
#
#   B  The REAL T133 block of app.R, by parse (no copy): .t133_token,
#      .t133_renovar_login, sesion_vieja_cerrada and the observer -- with the
#      real tok_sesion_vigente(), sesion_token(), sesion_debe_cerrarse() of
#      R/auth.R, on shinymanager's real .tok, in testServer with a session
#      whose URL carries the token:
#        B1  a live token stays, poll after poll
#        B2  revoked at mid-session: closed at the next poll (<= 5 min),
#            [SECURITY] line, no row in Actividad
#        B3  revoked, and the accounts change (T83 signal): closed at once
#        B4  closed once: nothing more after it
#        B5  T133 as before: a password changed after the login closes it,
#            with its row in Actividad
#        B6  a session that is not an account (the sign-in page) is left alone
#        B7  revoked AND an old password: T133's path, with its row (the
#            password check goes first, so its rows never depend on which
#            tab's poll ran first)
#   C  The wiring (AST): the check sits in the branch where the password
#      check keeps the session, asks the block's own token, leaves by the
#      same logout, writes no log_action; the 5-minute fallback stays.
# Counter-test: on 072ef5fd B2, B3, B4 and C fail (the revoked tab stays the account).
# Run from the repo root: Rscript --vanilla tests/test_t189_token_revocado_sondeo.R
# =============================================================================
cat("=== test_t189_token_revocado_sondeo ===\n\n")
suppressPackageStartupMessages({ library(shiny); library(shinymanager) })
`%||%` <- function(a, b) if (is.null(a)) b else a
for (e in parse("R/auth.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]]) %in% c("tok_sesion_vigente", "sesion_token", ".tok_renovar_login",
                                  "sesion_vieja", "sesion_debe_cerrarse"))
    eval(e, globalenv())

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

CID <- "acme"
LOGIN_AT <- "2026-12-17T10:00:00Z"
CREDS <- data.frame(user = "ana", client_id = CID, password_changed_at = "2026-12-01T09:00:00Z",
                    stringsAsFactors = FALSE)
auth_credenciales_de <- function(client_id) CREDS
LOGS <- list()
log_action <- function(...) { LOGS[[length(LOGS) + 1L]] <<- list(...); invisible(NULL) }
tr <- function(clave, ...) clave
tok <- shinymanager:::.tok

# ── The real T133 block ──────────────────────────────────────────────────────
srv <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("server")),
              parse("app.R", keep.source = FALSE, encoding = "UTF-8"))
cuerpo   <- as.list(srv[[1]][[3]][[3]])[-1]
nombre_de <- function(e) if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]])) as.character(e[[2]]) else ""
texto_de  <- function(e) paste(deparse(e, width.cutoff = 500L), collapse = "\n")
es_sondeo <- function(e) is.call(e) && identical(e[[1]], as.name("observe")) &&
  grepl("sesion_debe_cerrarse(", texto_de(e), fixed = TRUE)
PIEZAS <- c(".t133_token", ".t133_renovar_login", "sesion_vieja_cerrada")
elegidos <- Filter(function(e) nombre_de(e) %in% PIEZAS || es_sondeo(e), cuerpo)
ok("B0 app.R trae el bloque de la T133 (sus tres piezas y un solo observador)",
   all(vapply(PIEZAS, function(n) sum(vapply(elegidos, nombre_de, "") == n) == 1L, TRUE)) &&
     sum(vapply(elegidos, es_sondeo, TRUE)) == 1L)

servidor <- function(input, output, session) {
  res_auth <- reactiveValues(user = USUARIO, login_at = LOGIN_AT, client_id = CID)
  current_user_info <- reactive(list(user = res_auth$user, client_id = CID))
  shared <- list(usuarios_db = reactiveVal(0L))
  for (st in elegidos) eval(st)   # in this function's environment, in app.R's order
}
sesion_con <- function(token) {
  s <- shiny::MockShinySession$new()
  s$clientData <- list(url_search = sprintf('?token="%s"&language="es"', token), url_hostname = "127.0.0.1",
                       url_pathname = "/", url_protocol = "http:", url_port = 1234, pixelratio = 1)
  s
}
MIN5 <- 5 * 60 * 1000
# Runs guion(session) in testServer; returns its value and the messages R wrote.
correr <- function(token, guion) {
  LOGS <<- list(); msgs <- character(); caja <- new.env()
  tryCatch(withCallingHandlers(
    suppressWarnings(testServer(servidor, session = sesion_con(token), {
      session$flushReact()
      g <- guion; environment(g) <- environment()
      caja$out <- g(session)
    })),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }),
    error = function(e) message("  ERROR (testServer): ", conditionMessage(e)))
  list(out = caja$out, msgs = msgs)
}
cerrada_por_token <- function(r) sum(grepl("[SECURITY] Session closed: token revoked (ana)", r$msgs, fixed = TRUE))
saltada <- function(r) any(grepl("session check skipped", r$msgs, fixed = TRUE))

cat("\n== B. el bloque real de la T133 en testServer, sobre el .tok de shinymanager ==\n")
USUARIO <- "ana"

# B1 -- a live token stays.
tok$add("t189-viva", list(user = "ana", client_id = CID, login_at = LOGIN_AT))
r <- correr("t189-viva", function(session) {
  session$elapse(MIN5 + 1); session$elapse(MIN5 + 1)
  isolate(sesion_vieja_cerrada())
})
ok("B1 token vivo: la sesión sigue después de dos sondeos", identical(r$out, FALSE) && !cerrada_por_token(r) && !saltada(r))
tok$remove("t189-viva")

# B2 -- revoked at mid-session («Salir» in another tab with the same link).
tok$add("t189-b2", list(user = "ana", client_id = CID, login_at = LOGIN_AT))
r <- correr("t189-b2", function(session) {
  antes <- isolate(sesion_vieja_cerrada())
  tok$remove("t189-b2")                          # the other tab's «Salir»
  session$elapse(4 * 60 * 1000)
  a_los_4 <- isolate(sesion_vieja_cerrada())
  session$elapse(60 * 1000 + 1)
  list(antes = antes, a_los_4 = a_los_4, despues = isolate(sesion_vieja_cerrada()))
})
ok("B2 revocado a media sesión: abierta antes, y cerrada en el siguiente sondeo (5 min)",
   identical(r$out$antes, FALSE) && identical(r$out$a_los_4, FALSE) && identical(r$out$despues, TRUE))
ok("B2b ... con la línea [SECURITY] del servidor, una vez", cerrada_por_token(r) == 1L && !saltada(r))
ok("B2c ... y sin fila en Actividad («Salir» ya la escribió)", !length(LOGS))

# B3 -- revoked, then the accounts change (T83's signal): closed at once.
tok$add("t189-b3", list(user = "ana", client_id = CID, login_at = LOGIN_AT))
r <- correr("t189-b3", function(session) {
  tok$remove("t189-b3")
  shared$usuarios_db(1L); session$flushReact()
  isolate(sesion_vieja_cerrada())
})
ok("B3 revocado y la señal de cuentas (T83): cerrada en ese momento, sin esperar 5 min",
   identical(r$out, TRUE) && cerrada_por_token(r) == 1L)

# B4 -- closed once: nothing more.
tok$add("t189-b4", list(user = "ana", client_id = CID, login_at = LOGIN_AT))
r <- correr("t189-b4", function(session) {
  tok$remove("t189-b4")
  session$elapse(MIN5 + 1); session$elapse(MIN5 + 1); session$elapse(MIN5 + 1)
  isolate(sesion_vieja_cerrada())
})
ok("B4 cerrada una vez: tres sondeos después, una sola línea", identical(r$out, TRUE) && cerrada_por_token(r) == 1L)

# B5 -- T133 as before: a password changed after this login.
tok$add("t189-b5", list(user = "ana", client_id = CID, login_at = LOGIN_AT))
CREDS$password_changed_at <- "2026-12-17T11:00:00Z"
r <- correr("t189-b5", function(session) {
  session$elapse(MIN5 + 1)
  isolate(sesion_vieja_cerrada())
})
CREDS$password_changed_at <- "2026-12-01T09:00:00Z"
ok("B5 la T133 como antes: contraseña cambiada después del login, cerrada con su fila en Actividad",
   identical(r$out, TRUE) && !cerrada_por_token(r) &&
     any(grepl("password changed after this login", r$msgs, fixed = TRUE)) &&
     length(LOGS) == 1L && identical(LOGS[[1]]$action, "sesion_cerrada_contrasena"))
tok$remove("t189-b5")

# B6 -- the sign-in page (no account): left alone, even with no live token.
USUARIO <- "unknown"
r <- correr("t189-nadie", function(session) {
  session$elapse(MIN5 + 1)
  isolate(sesion_vieja_cerrada())
})
USUARIO <- "ana"
ok("B6 una sesión que no es una cuenta (la página de entrada) no se toca", identical(r$out, FALSE) && !cerrada_por_token(r))

# B7 -- revoked AND a password changed after this login: T133's own path.
# Both at mid-session, before the same poll (at sign-in the password alone
# would close it first, and the order would not be tested).
tok$add("t189-b7", list(user = "ana", client_id = CID, login_at = LOGIN_AT))
r <- correr("t189-b7", function(session) {
  abierta <- !isolate(sesion_vieja_cerrada())
  tok$remove("t189-b7")
  CREDS$password_changed_at <<- "2026-12-17T11:00:00Z"
  session$elapse(MIN5 + 1)
  abierta && isolate(sesion_vieja_cerrada())
})
CREDS$password_changed_at <- "2026-12-01T09:00:00Z"
ok("B7 revocado y con la contraseña cambiada: cierra la T133, con su fila (la T133 va primero)",
   identical(r$out, TRUE) && !cerrada_por_token(r) &&
     length(LOGS) == 1L && identical(LOGS[[1]]$action, "sesion_cerrada_contrasena"))

# ── C. The wiring ────────────────────────────────────────────────────────────
cat("\n== C. el cableado en app.R ==\n")
obs <- Filter(es_sondeo, cuerpo)
cuerpo_try <- if (length(obs) == 1L) {
  bloque <- obs[[1]][[2]]                                     # observe({ ... })
  tc <- Filter(function(x) is.call(x) && identical(x[[1]], as.name("tryCatch")), as.list(bloque)[-1])
  if (length(tc) == 1L) vapply(as.list(tc[[1]][[2]])[-1], texto_de, "") else character()
} else character()
i_unk  <- grep('identical(info$user, "unknown")', cuerpo_try, fixed = TRUE)
i_tok  <- grep("tok_sesion_vigente(", cuerpo_try, fixed = TRUE)
i_pass <- grep("sesion_debe_cerrarse(", cuerpo_try, fixed = TRUE)
ok("C1 la revisión del token va después de «unknown», dentro de la rama donde la contraseña deja seguir la sesión",
   length(i_unk) == 1L && length(i_tok) == 1L && length(i_pass) == 1L && i_unk < i_pass && i_tok == i_pass &&
     startsWith(cuerpo_try[i_pass], "if (!sesion_debe_cerrarse("))
rama <- if (length(i_tok) == 1L) cuerpo_try[i_tok] else ""
ok("C2 pregunta por el token de la sesión (.t133_token()) y sale por el mismo logout que «Salir»",
   grepl("if \\(tok_sesion_vigente\\(\\.t133_token\\(\\)\\)\\)\\s*return\\(\\)", rama, perl = TRUE) &&   # deparse breaks the line
     grepl("sesion_vieja_cerrada(TRUE)", rama, fixed = TRUE) &&
     grepl("Shiny.setInputValue('.shinymanager_logout'", rama, fixed = TRUE) && grepl("return()", rama, fixed = TRUE))
ok("C3 sin log_action en esa rama", nzchar(rama) && !grepl("log_action(", rama, fixed = TRUE))
ok("C4 el respaldo de 5 min sigue", length(obs) == 1L && grepl("invalidateLater(5 * 60 * 1000)", texto_de(obs[[1]]), fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
