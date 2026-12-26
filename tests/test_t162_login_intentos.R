# =============================================================================
# tests/test_t162_login_intentos.R
# T162: a real limit on failed sign-ins (R/login_intentos.R and its calls in
# auth_check_credentials(), R/auth.R).
#   1. the counter: 5 failures wait 30 s, the ladder 2 / 10 / 30 min and its
#      cap, a success forgets, 24 h forget, the 5000-row cap keeps the waits,
#      nothing typed is stored;
#   2. the real auth_check_credentials() (shinymanager + scrypt): during a
#      wait the right password is refused and scrypt never runs; empty
#      attempts never count; a name that does not exist waits the same and
#      takes the same time (ratio, not seconds); a failed read never denies
#      and never unlocks; a failed write never breaks the sign-in and the
#      limit holds in the process; a 412 keeps the other writer's row;
#      nothing goes to the offline queue; the log never holds what was typed;
#      the notice reaches the page (espera / bloqueada / sin_verificar);
#   3. the Cuentas bloqueadas panel: the wait shows and 🔓 removes it;
#   4. wiring: app.R sources the file, the page carries the texts, the
#      subkey is its own.
#   6. PERF11's read-ahead (R/s3_lote.R): with an old copy of the counter in
#      the batch, a failure adds to what S3 holds, its PUT carries its own
#      If-Match, a 412 reads again and keeps the attempt, and the wait and
#      the panel read S3 (no batch copy, no batch ETag noted).
# S3 is the in-memory store of tests/helpers/s3_memoria.R (no network).
# Run from project root:  Rscript tests/test_t162_login_intentos.R
# T162_LI = another copy of R/login_intentos.R; T162_AUTH = of R/auth.R
# (mutants).
# =============================================================================
cat("=== test_t162_login_intentos ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/s3_memoria.R")
suppressPackageStartupMessages({ library(shiny); library(shinymanager) })
suppressMessages(source("R/i18n.R"))
source("R/secrets_encryption.R")
Sys.setenv(HOPDESK_SECRETS_KEY = openssl::base64_encode(as.raw(1:32)))   # a test key, never a real one
source(Sys.getenv("T162_LI", "R/login_intentos.R"))
for (e in parse(Sys.getenv("T162_AUTH", "R/auth.R"), keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]]) %in% c("auth_check_credentials", "hash_password", "verify_password"))
    eval(e, globalenv())

KEY <- "hd-admin/login_intentos.rds"
T0  <- as.POSIXct("2026-12-10 12:00:00", tz = "UTC")
seg <- function(s) T0 + s
nuevo_proceso <- function() {           # a fresh R process: no copy, nothing unsent
  s3_memoria_reset()
  .login_mem$tabla <- NULL; .login_mem$local <- NULL
  rm(list = ls(.emergency_lock_cache), envir = .emergency_lock_cache)
}
fila <- function(u) { t <- get0(KEY, envir = .mem); if (is.null(t)) t[0, ] else t[t$huella == login_huella(u), , drop = FALSE] }

# ── 1. The counter ───────────────────────────────────────────────────────────
nuevo_proceso()
s <- vapply(1:4, function(i) login_registrar_fallo("ana", seg(i)), numeric(1))
ok("1a cuatro fallos: ninguna espera todavía", all(s == 0) && login_espera("ana", seg(5)) == 0)
s5 <- login_registrar_fallo("ana", seg(5))
ok("1b el quinto fallo: espera de 30 s", s5 == 30 && abs(login_espera("ana", seg(5)) - 30) < 1e-6)
ok("1c el archivo guarda 5 fallos seguidos", identical(fila("ana")$fallos, 5L))
esc <- c()
t <- seg(5)
for (i in 1:4) { t <- t + 1 + login_espera("ana", t); esc <- c(esc, login_registrar_fallo("ana", t)) }
ok("1d la escalera tras cada espera: 2 min, 10 min, 30 min, y se queda en 30 min",
   identical(esc, c(120, 600, 1800, 1800)))
login_registrar_exito("ana", t)
ok("1e un éxito borra la fila (en S3 y en el proceso)", !nrow(fila("ana")) && login_espera("ana", t) == 0)

nuevo_proceso()
for (i in 1:4) login_registrar_fallo("beto", seg(i))
invisible(login_registrar_fallo("beto", seg(25 * 3600)))
ok("1f un fallo 25 h después del último empieza de nuevo (1, no 5)", identical(fila("beto")$fallos, 1L))

nuevo_proceso()
vieja <- data.frame(huella = sprintf("h%05d", 1:5100), fallos = 1L,
                    ultimo_fallo = seg(-3600) - (1:5100), bloqueado_hasta = as.POSIXct(NA, tz = "UTC"))
vieja$bloqueado_hasta[5100] <- seg(600)                         # the oldest row is waiting
vieja <- rbind(vieja, data.frame(huella = "h_olvidada", fallos = 3L, ultimo_fallo = seg(-25 * 3600),
                                 bloqueado_hasta = as.POSIXct(NA, tz = "UTC")))
assign(KEY, vieja, envir = .mem)
invisible(login_registrar_fallo("caro", seg(0)))
tab <- get(KEY, envir = .mem)
ok("1g tope de 5000 filas; la fila en espera más vieja se queda; la de hace 25 h se olvida",
   nrow(tab) == 5000L && "h05100" %in% tab$huella && !"h_olvidada" %in% tab$huella &&
     login_huella("caro") %in% tab$huella)

nuevo_proceso()
invisible(login_registrar_fallo("MiClaveSecreta99", seg(0)))
crudo <- rawToChar(serialize(get(KEY, envir = .mem), NULL, ascii = TRUE))
ok("1h el archivo no guarda el texto escrito (solo su huella HMAC de 64 hex)",
   !grepl("miclavesecreta99", tolower(crudo), fixed = TRUE) && grepl("^[0-9a-f]{64}$", get(KEY, envir = .mem)$huella))
ok("1i la huella no distingue mayúsculas ni espacios, como el login", identical(login_huella(" Ana "), login_huella("ana")))

# ── 2. The real auth_check_credentials() ─────────────────────────────────────
creds <- data.frame(user = "ana", password = hash_password("clave"), is_hashed_password = TRUE,
                    stringsAsFactors = FALSE)
auth_get_credentials <- function() creds
chk <- auth_check_credentials()
scrypts <- 0L
invisible(suppressMessages(trace("verifyPassword", quote(scrypts <<- scrypts + 1L), where = asNamespace("scrypt"), print = FALSE)))
avisos <- list()
sesion_falsa <- list(sendCustomMessage = function(type, message) avisos[[length(avisos) + 1L]] <<- c(type = type, message))
intento <- function(u, p) {
  msgs <- character()
  # An error is an answer too (a mutant that lets a failed write break the
  # sign-in): result "ERROR", so every check on it fails instead of the run.
  r <- tryCatch(withCallingHandlers(shiny::withReactiveDomain(sesion_falsa, chk(u, p)),
                           message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }),
                error = function(e) list(result = "ERROR", user_info = NULL, error = conditionMessage(e)))
  r$log <- msgs
  r
}
ultimo_aviso <- function() if (length(avisos)) avisos[[length(avisos)]] else NULL

nuevo_proceso(); avisos <- list()
for (i in 1:4) intento("ana", "mala")
ok("2a cuatro contraseñas malas: ningún aviso de espera", !length(avisos))
r5 <- intento("ana", "mala")
ok("2b la quinta: rechazo y aviso «espera» de 30 s a la página",
   identical(r5$result, FALSE) && identical(ultimo_aviso()$type, "hd_login_aviso") &&
     identical(ultimo_aviso()$tipo, "espera") && ultimo_aviso()$segundos %in% 29:30)
scrypts <- 0L
r6 <- intento("ana", "clave")
ok("2c durante la espera, la contraseña CORRECTA se rechaza", identical(r6$result, FALSE) && is.null(r6$user_info))
ok("2d ... sin correr scrypt (no dice si era la buena)", scrypts == 0L)
ok("2e ... y no cuenta ni alarga la espera", identical(fila("ana")$fallos, 5L))
try({ t <- get(KEY, envir = .mem); t$bloqueado_hasta <- Sys.time() - 1; assign(KEY, t, envir = .mem) }, silent = TRUE)
r7 <- intento("ana", "clave")
ok("2f pasada la espera, la correcta entra y la fila se borra", isTRUE(r7$result) && !nrow(fila("ana")))

nuevo_proceso()
for (i in 1:6) intento("ana", "")
for (i in 1:6) intento("   ", "clave")
ok("2g los intentos vacíos no cuentan (T161): ni fila ni escritura", is.null(get0(KEY, envir = .mem)) && .mem_escrituras == 0L)

nuevo_proceso(); avisos <- list()
for (i in 1:5) rx <- intento("nadie_existe", "x")
ok("2h un usuario que no existe espera igual (quinto fallo: 30 s), sin decir que no existe",
   identical(ultimo_aviso()$tipo, "espera") && ultimo_aviso()$segundos %in% 29:30 && identical(rx$result, FALSE))

# Equal time (memoria T114: a ratio, never seconds). Interleaved, 11 pairs,
# medians: a busy machine slows both sides alike. The counter's rows are
# cleared before each attempt so nobody reaches a wait.
una <- function(u) {
  rm(list = intersect(KEY, ls(.mem)), envir = .mem); .login_mem$local <- NULL
  system.time(intento(u, "mala"))[["elapsed"]]
}
razon_de <- function() {
  t <- vapply(1:11, function(i) c(una("ana"), una("nadie_existe")), numeric(2))
  median(t[2, ]) / median(t[1, ])
}
nuevo_proceso()
razon <- razon_de()
ok(sprintf("2i el mismo tiempo exista o no el usuario (razón %.2f, entre 0.6 y 1.6)", razon), razon > 0.6 && razon < 1.6)
relleno <- login_relleno_scrypt; login_relleno_scrypt <- function(password, creds) invisible(NULL)
razon_sin <- razon_de(); login_relleno_scrypt <- relleno
ok(sprintf("2j contraprueba: sin el scrypt de relleno la razón cae (%.2f < 0.5)", razon_sin), razon_sin < 0.5)

# Rule 16, availability first. The file exists (another name's row) and
# cannot be read: S3 does not say "no file", so nothing may be written.
nuevo_proceso()
assign(KEY, data.frame(huella = login_huella("otro"), fallos = 2L, ultimo_fallo = Sys.time(),
                       bloqueado_hasta = as.POSIXct(NA, tz = "UTC")), envir = .mem)
.mem_falla <- KEY
r <- intento("ana", "clave")
ok("2k lectura fallida y sin copia: la correcta ENTRA (un hipo de S3 no deja fuera a nadie)", isTRUE(r$result))
for (i in 1:5) intento("ana", "mala")
ok("2l ... los fallos cuentan en el proceso: el sexto intento espera", identical(intento("ana", "clave")$result, FALSE))
ok("2m ... y nada se escribe sobre una lectura fallida", .mem_escrituras == 0L)
nuevo_proceso()
for (i in 1:5) intento("ana", "mala")                               # S3 has the wait; this process read it
.mem_falla <- KEY
ok("2n lectura fallida con copia del proceso que tiene la espera: NO desbloquea",
   identical(intento("ana", "clave")$result, FALSE))

# A failed write (the 11-to-15 IAM lock).
nuevo_proceso(); .mem_falla_escritura <- KEY
encolado <- 0L
.queue_stage_entry <- function(...) { encolado <<- encolado + 1L; invisible(NULL) }
r <- intento("ana", "clave")
ok("2o escritura fallida: la correcta entra", isTRUE(r$result))
for (i in 1:5) rr <- intento("ana", "mala")
ok("2p ... cinco malas: el sexto espera igual (el límite se queda en el proceso)",
   identical(intento("ana", "clave")$result, FALSE))
ok("2q ... la línea del log dice «not saved» con solo 8 caracteres de la huella",
   any(grepl("login counter not saved \\([0-9a-f]{8}\\)", rr$log)))
ok("2r ... nada va a la cola offline ni a put_object", encolado == 0L && .mem_subidas == 0L)
nuevo_proceso()
assign(KEY, data.frame(huella = login_huella("ana"), fallos = 3L, ultimo_fallo = Sys.time(),
                       bloqueado_hasta = as.POSIXct(NA, tz = "UTC")), envir = .mem)
.mem_falla_escritura <- KEY
ok("2o2 escritura fallida al borrar la fila de un éxito (ana tenía 3 fallos): entra igual",
   isTRUE(intento("ana", "clave")$result))
.mem_falla_escritura <- character()
login_registrar_exito("ana")
ok("2s cuando S3 vuelve, el éxito limpia también la fila del proceso",
   is.null(.login_mem$local) || !any(.login_mem$local$huella == login_huella("ana")))

# AWS1: another process writes between our read and our write.
nuevo_proceso()
invisible(login_registrar_fallo("beto", seg(0)))
otro <- TRUE
.mem_antes_de_escribir <- function(object) if (otro && identical(object, KEY)) {
  otro <<- FALSE
  t <- get(KEY, envir = .mem)
  s3_memoria_escribir_otro(KEY, rbind(t, data.frame(huella = login_huella("caro"), fallos = 2L,
                                                    ultimo_fallo = seg(0), bloqueado_hasta = as.POSIXct(NA, tz = "UTC"))))
}
invisible(login_registrar_fallo("ana", seg(1)))
.mem_antes_de_escribir <- NULL
tab <- get(KEY, envir = .mem)
ok("2t un 412 vuelve a leer: quedan la fila del otro proceso (caro) y la nuestra (ana)",
   all(vapply(c("beto", "caro", "ana"), function(u) login_huella(u) %in% tab$huella, logical(1))))

nuevo_proceso()
typed <- "Contra$Escrita.En.Usuario"
logs <- unlist(lapply(1:6, function(i) intento(typed, "otra_clave")$log))
ok("2u el log nunca trae lo escrito (ni el usuario ni la contraseña)",
   length(logs) > 0 && !any(grepl(tolower(typed), tolower(logs), fixed = TRUE)) && !any(grepl("otra_clave", logs, fixed = TRUE)))

# The emergency lock and its unreadable list: their notice reaches the page now.
nuevo_proceso(); avisos <- list()
candado <- data.frame(username = "ana", locked_at = T0, locked_by = "luis", reason = "r")
assign("hd-admin/emergency_lock.rds", candado, envir = .mem)
r <- intento("ana", "clave")
ok("2v bloqueo de emergencia: rechazo y aviso «bloqueada» a la página", identical(r$result, FALSE) && identical(ultimo_aviso()$tipo, "bloqueada"))
nuevo_proceso(); avisos <- list()
assign("hd-admin/emergency_lock.rds", candado, envir = .mem); .mem_falla <- "hd-admin/emergency_lock.rds"
r <- intento("ana", "clave")
ok("2w lista de bloqueos ilegible: rechazo (CM14) y aviso «sin_verificar»", identical(r$result, FALSE) && identical(ultimo_aviso()$tipo, "sin_verificar"))

nuevo_proceso()
llave <- Sys.getenv("HOPDESK_SECRETS_KEY"); Sys.unsetenv("HOPDESK_SECRETS_KEY")
for (i in 1:5) suppressMessages(login_registrar_fallo("ana", seg(i)))
ok("2x sin HOPDESK_SECRETS_KEY: el límite vale en el proceso y nada se escribe en S3",
   suppressMessages(login_espera("ana", seg(6))) > 0 && .mem_escrituras == 0L)
Sys.setenv(HOPDESK_SECRETS_KEY = llave)
suppressMessages(untrace("verifyPassword", where = asNamespace("scrypt")))

# ── 3. The Cuentas bloqueadas panel ──────────────────────────────────────────
for (f in c("R/hd_registro.R", "R/hd_piezas.R", "R/monedas.R", "R/hd_columnas.R", "R/hd_table.R"))
  suppressMessages(source(f))
for (e in parse("R/tiers_module.R", keep.source = FALSE))
  if (is.call(e) && as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]]) &&
      as.character(e[[2]]) %in% c(".bloqueadas_filas", ".bloqueadas_esperas", "tiers_bloqueadas_ui", "tiers_bloqueadas_server"))
    eval(e, envir = globalenv())
# T166b: the panel takes the names the sign-in knows from auth_nombres_entrada()
# (the real one: outside the shared deployment it is auth_get_credentials()$user).
for (e in parse(Sys.getenv("T162_AUTH", "R/auth.R"), keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]]) %in% c("auth_nombres_entrada", "auth_compartido", ".AUTH_HD_ADMIN"))
    eval(e, envir = globalenv())
registro <- character(0)
log_action <- function(user, module, action, ...) registro <<- c(registro, action)
showNotification <- function(ui, ...) { registro <<- c(registro, paste("aviso:", ui)); invisible("id") }
creds <- data.frame(user = c("ana", "beto"), password = "x", is_hashed_password = TRUE, stringsAsFactors = FALSE)
source("tests/helpers/credencial_fresca_prueba.R")   # the fresh credential is not what this tests
panel <- function(principal, pasos = function(session) NULL) {
  caja <- new.env()
  testServer(tiers_bloqueadas_server,
             args = list(shared = list(current_user = function() "luis", home_client_id = function() "hd-admin"),
                         permitido = reactive(principal), refresh = reactiveVal(0L), actividad = reactiveVal(0L)), {
    session$flushReact()
    caja$filas <- session$returned$datos()
    pasos(session)
  })
  caja$filas
}
nuevo_proceso()
for (i in 1:5) login_registrar_fallo("Beto", Sys.time())
for (i in 1:5) login_registrar_fallo("inventado", Sys.time())
f <- suppressMessages(panel(TRUE))
ok("3a Principal ve la espera de beto (id intentos:beto, por «Sistema», «hasta HH:MM» con su zona escrita); el nombre inventado no sale",
   identical(f$id, "intentos:beto") && identical(f$por, tr("niveles.tablas.bloqueadas.por_sistema")) &&
     grepl(sub("\\{hora\\}.*", "", tr("niveles.tablas.bloqueadas.motivo_intentos", hora = "")), f$motivo, fixed = TRUE) &&
     grepl("[0-9]{2}:[0-9]{2} [A-Za-z0-9+-]+$", f$motivo))
invisible(suppressMessages(panel(TRUE, function(session)
  session$setInputs(`tabla-accion` = list(accion = "desbloquear", ids = "intentos:beto", nonce = 1)))))
ok("3b 🔓 quita la espera de beto (la de «inventado» sigue) y queda en el registro",
   !nrow(fila("beto")) && nrow(fila("inventado")) == 1L && "emergency_unlock" %in% registro)
ok("3c ... beto vuelve a intentar enseguida", login_espera("beto") == 0)
for (i in 1:5) login_registrar_fallo("beto", Sys.time()); registro <- character(0)
invisible(suppressMessages(panel(FALSE, function(session)
  session$setInputs(`tabla-accion` = list(accion = "desbloquear", ids = "intentos:beto", nonce = 1)))))
ok("3d sin ser Principal: un 🔓 mandado a mano no quita nada", nrow(fila("beto")) == 1L && !length(registro))

# ── 4. Wiring ────────────────────────────────────────────────────────────────
app <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ok("4a app.R carga R/login_intentos.R (sin él auth_check_credentials() no limita nada)",
   grepl('source("R/login_intentos.R")', app, fixed = TRUE))
ok("4b la página de entrada trae todos los textos cuentas.entrar.* (espera, bloqueada, sin_verificar)",
   grepl('i18n_head_parcial("cuentas.entrar.")', app, fixed = TRUE))
dic <- function(l) jsonlite::fromJSON(sprintf("www/i18n/%s.json", l))
claves <- c("cuentas.entrar.espera", "cuentas.entrar.bloqueada", "cuentas.entrar.sin_verificar",
            "niveles.tablas.bloqueadas.motivo_intentos", "niveles.tablas.bloqueadas.por_sistema")
ok("4c las llaves nuevas están en es y en en", all(claves %in% names(dic("es"))) && all(claves %in% names(dic("en"))))
m <- .secrets_master_key()
sub <- list(.secrets_enc_key(m), .secrets_mac_key(m), .secrets_correo_key(m), .secrets_login_key(m))
ok("4d la subllave del login no coincide con ninguna otra", length(unique(lapply(sub, as.raw))) == 4L)

# ── 5. The page's notice (node) ──────────────────────────────────────────────
nodo <- Sys.which("node")
if (nzchar(nodo)) {
  out <- system2(nodo, c("tests/helpers/t162_aviso_dom.js", Sys.getenv("T162_GUARDIA", "www/login_guardia.js")),
                 stdout = TRUE, stderr = TRUE)
  res <- jsonlite::fromJSON(paste(out, collapse = "\n"))
  ok("5a el aviso llega antes que la alerta y la espera; la alerta dice «0:30» con su ícono",
     identical(res$antes, "Demasiados intentos. Vuelve a intentar en 0:30.") && isTRUE(res$icono))
  ok("5b la cuenta regresiva baja al segundo", identical(res$despues, "Demasiados intentos. Vuelve a intentar en 0:29."))
  ok("5c al llegar a 0 la alerta se va", isTRUE(res$se_fue))
  ok("5d «bloqueada» pone su texto", identical(res$bloqueada, "Esta cuenta ha sido bloqueada. Contacta a tu administrador."))
  ok("5e un tipo desconocido no toca la alerta", identical(res$desconocido, "Usuario o contraseña incorrectos"))
} else cat(" SKIP: node no está instalado\n")

# ── 6. PERF11: the session's read-ahead (R/s3_lote.R) ────────────────────────
# The batch holds an OLD copy of the counter (as if s3_previa_llaves() took
# its key in) and this session's notes of the batch's ETags. The counter reads
# its key in its own write operation, never from the batch (rule 15), writes
# with its own If-Match, and a 412 under the batch never loses the attempt.
# The reads that only decide (the wait, the panel) ask S3 and note nothing.
suppressMessages(source("R/s3_lote.R"))
ok("6z la lectura previa de la PERF11 está cargada (R/s3_lote.R)",
   all(vapply(c(".s3_previa_buscar", "s3_previa_entorno", ".s3_previa_nota_marcar"), exists, logical(1), mode = "function")))
ses <- new.env(); ses$userData <- new.env(); ses$token <- "tok-previa"
en_sesion <- function(expr) shiny::withReactiveDomain(ses, expr)
# The headers of every PUT of the counter: every write of the in-memory S3
# passes .mem_condicion() (tests/helpers/s3_memoria.R), so this wraps it --
# aws.s3 itself is never swapped here (test_s3_parches_guardian).
cabeceras <- list()
.mem_condicion_orig <- .mem_condicion
.mem_condicion <- function(object, headers) {
  if (identical(object, KEY)) cabeceras[[length(cabeceras) + 1L]] <<- headers
  .mem_condicion_orig(object, headers)
}
OTRA <- "acme/pagar_hoy.rds"
fila_ana <- function(n, hasta = as.POSIXct(NA, tz = "UTC"))
  data.frame(huella = login_huella("ana"), fallos = as.integer(n), ultimo_fallo = seg(0), bloqueado_hasta = hasta)
con_lote <- function(copia, notas = TRUE) {   # the batch, read before S3 changed
  ses$userData$hd_s3_previa <- NULL; ses$userData$hd_s3_previa_notas <- NULL
  e <- new.env(parent = emptyenv())
  assign(KEY, list(estado = "ok", valor = copia, etag = "v-lote"), envir = e)
  assign(OTRA, list(estado = "ok", valor = data.frame(x = 1), etag = "v-otra"), envir = e)
  ses$userData$hd_s3_previa <- e
  if (notas) en_sesion({
    .s3_etag_anotar(KEY, TRUE, "v-lote"); .s3_previa_nota_marcar(KEY)
    .s3_etag_anotar(OTRA, TRUE, "v-otra"); .s3_previa_nota_marcar(OTRA)
  })
  invisible(e)
}
nota_sesion <- function(k) get0(paste(k, "sesion:tok-previa", sep = "\x1f"), envir = .s3_etag_escritura, inherits = FALSE)

nuevo_proceso(); cabeceras <- list()
s3_memoria_escribir_otro(KEY, fila_ana(3))   # S3 now: ana with 3 failures, written after the batch
con_lote(.login_intentos_schema())           # the batch: nobody
etag_s3 <- get(KEY, envir = .mem_etag)
s4 <- en_sesion(login_registrar_fallo("ana", seg(10)))
ok("6a con el lote activo, el fallo se suma a lo que hay en S3 (3 → 4), no a la copia del lote",
   identical(fila("ana")$fallos, 4L) && isTRUE(s4 == 0))
ok("6b el PUT del contador lleva SU If-Match (el ETag de S3 al leer), nunca el del lote",
   length(cabeceras) == 1L && identical(cabeceras[[1]][["If-Match"]], etag_s3) && !identical(etag_s3, "v-lote"))
ok("6c el contador no usa ni borra las notas del lote de la sesión (la suya y la de otra tabla siguen)",
   identical(nota_sesion(KEY)$etag, "v-lote") && identical(nota_sesion(OTRA)$etag, "v-otra") &&
     setequal(ses$userData$hd_s3_previa_notas, c(KEY, OTRA)))

nuevo_proceso(); cabeceras <- list()
s3_memoria_escribir_otro(KEY, fila_ana(4))
con_lote(.login_intentos_schema())
otro <- TRUE; etag_otro <- NA_character_
.mem_antes_de_escribir <- function(object) if (otro && identical(object, KEY)) {
  otro <<- FALSE
  s3_memoria_escribir_otro(KEY, rbind(get(KEY, envir = .mem),
                                      data.frame(huella = login_huella("caro"), fallos = 2L, ultimo_fallo = seg(0),
                                                 bloqueado_hasta = as.POSIXct(NA, tz = "UTC"))))
  etag_otro <<- get(KEY, envir = .mem_etag)
}
s5 <- en_sesion(login_registrar_fallo("ana", seg(11)))
.mem_antes_de_escribir <- NULL
tab <- get(KEY, envir = .mem)
ok("6d con el lote, un 412 vuelve a leer S3 y no se traga el intento: ana pasa de 4 a 5 (espera de 30 s) y la fila de caro se queda",
   identical(fila("ana")$fallos, 5L) && isTRUE(s5 == 30) && login_huella("caro") %in% tab$huella)
ok("6e el reintento manda el If-Match nuevo (el ETag tras la escritura del otro), ninguno el del lote",
   length(cabeceras) == 2L && identical(cabeceras[[2]][["If-Match"]], etag_otro) &&
     !any(vapply(cabeceras, function(h) identical(h[["If-Match"]], "v-lote"), logical(1))))

nuevo_proceso()
s3_memoria_escribir_otro(KEY, fila_ana(5, hasta = seg(600)))   # S3: ana waits until +10 min
con_lote(.login_intentos_schema(), notas = FALSE)               # the batch: nobody waits
.login_mem$tabla <- NULL; .login_mem$local <- NULL
espera <- en_sesion(login_espera("ana", seg(12)))
ok("6f la espera en la entrada se lee de S3, nunca del lote (el lote dice «nadie»; S3, «ana espera»)",
   is.numeric(espera) && espera > 0)
ok("6g esa lectura no anota el ETag del lote ni marca una nota de la sesión",
   is.null(nota_sesion(KEY)) && !KEY %in% ses$userData$hd_s3_previa_notas)
vig <- en_sesion(login_esperas_vigentes(c("ana", "beto"), seg(12)))
ok("6h el panel (Cuentas bloqueadas) también lee S3: ana aparece en espera, y sin nota del lote",
   identical(vig$usuario, "ana") && is.null(nota_sesion(KEY)))
.mem_condicion <- .mem_condicion_orig

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
