# =============================================================================
# tests/test_t166_nombre_repetido.R
# T166 (B), Coordinador 2026-12-11: one user name in two folders.
# shinymanager takes every row of the name and fails on two ("the condition
# has length > 1"). Now auth_check_credentials() hands it only that name's
# row, and two or more rows never sign in:
#   - a password that matches no row is an ordinary failure: counted (T162)
#     and the usual answer, so nobody learns the name is repeated;
#   - one that matches is refused with its own notice ("repetido", to the
#     page through login_aviso / www/login_guardia.js), hd-admin is told once
#     per name and process, and it is NOT counted as a failed attempt;
#   - the log never names the user;
#   - the alta refuses a name active in the index under another folder.
#
# The real auth_check_credentials() with shinymanager and scrypt; T162's
# pieces (login_*), the lock list and avisos_agregar() are stand-ins that
# record their calls. No S3.
#
# Run from project root:  Rscript --vanilla tests/test_t166_nombre_repetido.R
# T166_AUTH / T166_UC = another copy of R/auth.R / R/usuarios_cuentas.R (mutants).
# =============================================================================
cat("=== test_t166_nombre_repetido ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(a, b) if (is.null(a)) b else a
suppressPackageStartupMessages(library(shinymanager))
source("R/tier_registry.R")
for (e in parse(Sys.getenv("T166_AUTH", "R/auth.R"), keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]]) %in% c("auth_check_credentials", "hash_password", "verify_password",
                                  ".auth_alguna_coincide", ".auth_repetidos_avisados", ".auth_avisar_repetido"))
    eval(e, globalenv())
sys.source(Sys.getenv("T166_UC", "R/usuarios_cuentas.R"), envir = globalenv())

tr <- function(k, ...) k
read_emergency_lock <- function() data.frame(username = character())
fallos <- 0L; exitos <- 0L; avisos_pagina <- character(); avisos_hd <- list()
login_espera          <- function(u, a) 0
login_registrar_fallo <- function(u, a) { fallos <<- fallos + 1L; 0 }
login_registrar_exito <- function(u, a) { exitos <<- exitos + 1L; invisible(TRUE) }
login_relleno_scrypt  <- function(p, c) invisible(FALSE)
login_aviso           <- function(tipo, segundos = 0) { avisos_pagina <<- c(avisos_pagina, tipo); invisible(TRUE) }
avisos_agregar        <- function(client_id, aviso, por = "sistema") {
  avisos_hd[[length(avisos_hd) + 1L]] <<- list(client_id = client_id, aviso = aviso); invisible("id") }

h1 <- hash_password("uno-1!"); h2 <- hash_password("dos-2!"); h3 <- hash_password("tres-3!")
creds <- data.frame(user = c("repe", "repe", "solo"), password = c(h1, h2, h3), is_hashed_password = TRUE,
                    name = c("Repe A", "Repe B", "Solo"), client_id = c("alfa", "beta", "alfa"),
                    stringsAsFactors = FALSE)
auth_get_credentials <- function() creds
chk <- auth_check_credentials()
reiniciar <- function() { fallos <<- 0L; exitos <<- 0L; avisos_pagina <<- character() }
intento <- function(u, p) {
  msgs <- character()
  r <- tryCatch(withCallingHandlers(chk(u, p),
                  message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }),
                error = function(e) list(result = "ERROR", user_info = NULL, error = conditionMessage(e)))
  r$log <- msgs
  r
}

# ── The sign-in ──────────────────────────────────────────────────────────────
reiniciar(); r1 <- intento("repe", "uno-1!")
ok("R1 nombre repetido con la contraseña de una fila: no entra, sin error, con el aviso «repetido», sin contar fallo ni éxito",
   identical(r1$result, FALSE) && identical(r1$user_info$message, "cuentas.entrar.repetido") &&
     identical(avisos_pagina, "repetido") && fallos == 0L && exitos == 0L)
reiniciar(); r1b <- intento(" REPE ", "dos-2!")
ok("R1b ... igual con la de la otra fila (y con mayúsculas y espacios)",
   identical(r1b$result, FALSE) && identical(r1b$user_info$message, "cuentas.entrar.repetido") && fallos == 0L)

reiniciar(); r2 <- intento("repe", "otra-9!")
ok("R2 nombre repetido con una contraseña que no es de ninguna fila: la negativa de siempre, contada como fallo",
   identical(r2$result, FALSE) && is.null(r2$user_info) && fallos == 1L && !"repetido" %in% avisos_pagina)

ok("R3 hd-admin sabe una sola vez (por nombre y proceso), con su clave, para staff, sin contraseña ni hash",
   length(avisos_hd) == 1L && identical(avisos_hd[[1]]$client_id, "hd-admin") &&
     identical(avisos_hd[[1]]$aviso$clave, "login_repetido|repe") && identical(avisos_hd[[1]]$aviso$repetir, FALSE) &&
     identical(avisos_hd[[1]]$aviso$niveles, niveles_staff()) &&
     !any(grepl("c2NyeXB0|uno-1|dos-2", unlist(avisos_hd[[1]]$aviso))))

reiniciar(); r4 <- intento("solo", "tres-3!")
ok("R4 un nombre único entra como hoy", isTRUE(r4$result) && exitos == 1L && fallos == 0L)
reiniciar(); r4b <- intento("solo", "mala-0!")
ok("R4b ... y su contraseña equivocada cuenta como fallo", identical(r4b$result, FALSE) && fallos == 1L)

ok("R5 el log nunca trae el nombre", !any(grepl("repe", tolower(c(r1$log, r1b$log, r2$log)), fixed = TRUE)) &&
     any(grepl("one user name in 2 folders", r1$log, fixed = TRUE)))

# ── The alta ─────────────────────────────────────────────────────────────────
indice <- data.frame(username = "repe", home_folder = "alfa", account_code = "U0001",
                     created_at = "", active = TRUE, stringsAsFactors = FALSE)
modificar_hd_admin <- function(key, schema_fn, cambio, ...) { indice <<- cambio(indice); invisible(indice) }
r6 <- tryCatch(reservar_usuario("Repe", "beta", "U0002"), error = function(e) e)
ok("R6 el alta se niega con un nombre activo en el índice bajo otra carpeta",
   inherits(r6, "usuario_ocupado") && nrow(indice) == 1L && identical(indice$home_folder, "alfa"))

# ── The page and the dictionary ──────────────────────────────────────────────
es <- jsonlite::fromJSON("www/i18n/es.json"); en <- jsonlite::fromJSON("www/i18n/en.json")
claves <- c("cuentas.entrar.repetido", "cuentas.aviso_repetido.titulo", "cuentas.aviso_repetido.cuerpo")
ok("R7 las claves nuevas están en es y en", all(claves %in% names(es)) && all(claves %in% names(en)))
gj <- paste(readLines("www/login_guardia.js", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ok("R8 login_guardia.js conoce el tipo «repetido»", grepl("repetido: 'cuentas.entrar.repetido'", gj, fixed = TRUE))
nodo <- Sys.which("node")
if (nzchar(nodo)) {
  out <- system2(nodo, c("tests/helpers/t162_aviso_dom.js", "www/login_guardia.js"), stdout = TRUE, stderr = TRUE)
  res <- jsonlite::fromJSON(paste(out, collapse = "\n"))
  ok("R9 en la página, «repetido» pone su texto en la alerta roja",
     identical(res$repetido, "Tu usuario necesita una revisión antes de entrar. Ya avisamos a soporte de HopDesk."))
} else cat(" SKIP: node no está instalado\n")

cat(sprintf("\nT166 nombre repetido: %d PASS / %d FAIL\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
