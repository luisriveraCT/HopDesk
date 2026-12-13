# =============================================================================
# tests/test_t166b_entrada.R
# T166b (tareas/T166b_paso0.md, approved 2026-12-13): the sign-in on the
# shared hd-admin deployment is routed by the index. It reads hd-admin's
# accounts, hd-admin/username_index.rds, the registry and ONLY the folder of
# the name typed, each cached on its own; it never reads every client folder.
#   E  routing: a client's name reads its folder only; staff signs in against
#      hd-admin; a suspended client never signs in; a name in two folders
#      keeps T166 (B)'s refusal;
#   T  equal time (T162): an unknown name reads one client folder too (a hash
#      of the name picks it) and runs the filler scrypt on a real staff hash;
#   F  rule 16: an unreadable index uses the copy there was, and with no copy
#      the full load (never a refusal); hd-admin's accounts or the registry
#      with no copy is "could not verify", not counted, for EVERY name alike;
#      the name's own folder that fails is the usual answer, exactly as a
#      made-up name's (the Coordinador's case: nothing in the answer or in
#      what its time is made of tells whether the name exists);
#   C  the per-folder cache: 60 s, invalidated per folder, let go after
#      10 min unused; the index invalidated after an alta;
#   S  T133 reads hd-admin and the session's own folder only;
#   N  the user-name net and Bloqueadas never read client folders;
#   G  the cost guardian: with 1,000 clients, reads per sign-in, per T133
#      check and per burst of unknown names (the full load is 1,002);
#   L  the log line per sign-in, with no user name;
#   P  the start-up preload keeps only reads that worked;
#   U  a single-client deployment is unchanged (the full table).
#
# Real R/auth.R, R/usuarios_cuentas.R and R/persistence.R, with shinymanager
# and scrypt; S3 is tests/helpers/s3_memoria.R. Reads are counted through a
# wrapper of the helper's .mem_leer (as test_t166_credenciales.R does);
# aws.s3 itself is only touched by the helper. T162's pieces (login_*), the
# lock list and avisos_agregar() are stand-ins that record their calls.
#
# Run from project root:  Rscript --vanilla tests/test_t166b_entrada.R
# T166B_AUTH = another copy of R/auth.R (mutants).
# =============================================================================
cat("=== test_t166b_entrada ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
suppressPackageStartupMessages(library(shinymanager))

# ── In-memory S3, with every read counted ────────────────────────────────────
source("tests/helpers/s3_memoria.R")
lecturas <- character()
.mem_leer_helper <- .mem_leer
.mem_leer <- function(object) { lecturas <<- c(lecturas, object); .mem_leer_helper(object) }

source("R/tier_registry.R")
sys.source(Sys.getenv("T166B_AUTH", "R/auth.R"), envir = globalenv())
sys.source("R/usuarios_cuentas.R", envir = globalenv())
Sys.setenv(CLIENT_ID = "hd-admin")

tr <- function(k, ...) k
read_emergency_lock <- function() data.frame(username = character())
fallos <- 0L; avisos_pagina <- character(); relleno_con <- NULL; avisos_hd <- list()
login_espera          <- function(u, a) 0
login_registrar_fallo <- function(u, a) { fallos <<- fallos + 1L; 0 }
login_registrar_exito <- function(u, a) invisible(TRUE)
login_relleno_scrypt  <- function(p, c) { relleno_con <<- c; invisible(FALSE) }
login_aviso           <- function(tipo, segundos = 0) { avisos_pagina <<- c(avisos_pagina, tipo); invisible(TRUE) }
avisos_agregar        <- function(client_id, aviso, por = "sistema") {
  avisos_hd[[length(avisos_hd) + 1L]] <<- list(client_id = client_id, aviso = aviso); invisible("id") }

STAFF <- niveles_staff()[1]; CLIENTE <- niveles_cliente()[1]
H <- hash_password("clave-1!")
cuentas <- function(users, tier, cid, borrado = FALSE) data.frame(
  id = paste0(cid, "-", users), account_code = sprintf("U%04d", seq_along(users)), username = users,
  password_hash = H, display_name = users, tier = tier, client_id = cid, activo = TRUE,
  deleted = borrado, deleted_at = NA_character_, stringsAsFactors = FALSE)
indice <- function(u, casa, activo = TRUE) data.frame(
  username = u, home_folder = casa, account_code = "U0001", created_at = "2026-12-13", active = activo,
  stringsAsFactors = FALSE)
registro <- function(cid, status) data.frame(client_id = cid, status = status, stringsAsFactors = FALSE)

reiniciar_caches <- function() {
  auth_invalidate_credentials()
  rm(list = ls(.auth_ref, all.names = TRUE), envir = .auth_ref)
  .auth_soltado_at <<- NULL
}
poner <- function(key, valor) assign(key, valor, envir = .mem)
plantar <- function() {
  s3_memoria_reset(); reiniciar_caches()
  lecturas <<- character(); fallos <<- 0L; avisos_pagina <<- character(); relleno_con <<- NULL
  Sys.setenv(CLIENT_ID = "hd-admin")
  poner("hd-admin/usuarios.rds", cuentas("mouse", STAFF, "hd-admin"))
  poner("hd-admin/client_registry.rds", registro(c("alfa", "beta", "gamma"), c("active", "active", "suspended")))
  poner("hd-admin/username_index.rds",
        indice(c("mouse", "ana", "beto", "gus", "viejo"), c("hd-admin", "alfa", "beta", "gamma", "alfa"),
               c(TRUE, TRUE, TRUE, TRUE, FALSE)))
  poner("alfa/usuarios.rds", cuentas("ana", CLIENTE, "alfa"))
  poner("beta/usuarios.rds", cuentas("beto", CLIENTE, "beta"))
  poner("gamma/usuarios.rds", cuentas("gus", CLIENTE, "gamma"))
}
chk <- auth_check_credentials()
registro_log <- character()
entrar <- function(u, p = "clave-1!") {
  registro_log <<- character()
  invisible(withCallingHandlers(chk(u, p), message = function(m) {
    registro_log <<- c(registro_log, conditionMessage(m)); invokeRestart("muffleMessage") }))
}
carpetas_leidas <- function() sub("/usuarios\\.rds$", "", grep("/usuarios\\.rds$", lecturas, value = TRUE))
callado <- function(expr) suppressMessages(expr)

# ── E. Routing ───────────────────────────────────────────────────────────────
plantar()
r <- entrar("Ana ")
ok("E1 un nombre de cliente entra y lee hd-admin, el índice, el registro y SOLO su carpeta",
   isTRUE(r$result) && setequal(lecturas, c("hd-admin/usuarios.rds", "hd-admin/username_index.rds",
                                            "hd-admin/client_registry.rds", "alfa/usuarios.rds")) &&
     length(lecturas) == 4L)
lecturas <- character()
r <- entrar("ana")
ok("E2 la segunda entrada en 60 s no lee nada", isTRUE(r$result) && !length(lecturas))
lecturas <- character()
r <- entrar("beto")
ok("E3 otro cliente: solo su carpeta (lo demás en caché)", isTRUE(r$result) && identical(lecturas, "beta/usuarios.rds"))
r <- entrar("ana", "otra-clave")
ok("E4 contraseña equivocada: no entra y cuenta el fallo", isFALSE(r$result) && fallos == 1L)

plantar()
r <- entrar("mouse")
ok("E5 el staff entra contra la tabla de hd-admin y lee una carpeta de relleno (no la de nadie más)",
   isTRUE(r$result) && length(carpetas_leidas()) == 2L && "hd-admin" %in% carpetas_leidas() &&
     setdiff(carpetas_leidas(), "hd-admin") %in% c("alfa", "beta"))

plantar()
r <- entrar("gus")
ok("E6 un cliente suspendido no entra, y su carpeta no se lee", isFALSE(r$result) && !"gamma" %in% carpetas_leidas())
ok("E6b ...y la respuesta es la de siempre, contada", is.null(r$user_info) && fallos == 1L)

plantar()
poner("alfa/usuarios.rds", cuentas(c("ana", "viejo"), CLIENTE, "alfa"))
r <- entrar("viejo")
ok("E7 un nombre con su fila del índice inactiva no entra (aunque su carpeta lo tuviera)", isFALSE(r$result))

plantar()
poner("beta/usuarios.rds", rbind(cuentas("beto", CLIENTE, "beta"), cuentas("ana", CLIENTE, "beta")))
poner("hd-admin/username_index.rds", indice(c("mouse", "ana", "beto", "ana"), c("hd-admin", "alfa", "beta", "beta")))
r <- entrar("ana")
ok("E8 un nombre en dos carpetas (dos filas activas del índice): T166 (B) lo niega con su aviso",
   isFALSE(r$result) && identical(r$user_info$message, "cuentas.entrar.repetido") && "repetido" %in% avisos_pagina &&
     setequal(setdiff(carpetas_leidas(), "hd-admin"), c("alfa", "beta")))

# ── T. Equal time for a name that does not exist (T162) ─────────────────────
plantar()
r <- entrar("nadie")
esperada <- .auth_carpeta_relleno("nadie", c("alfa", "beta"))
ok("T1 un nombre que no existe: se niega con la respuesta de siempre y cuenta el fallo",
   isFALSE(r$result) && is.null(r$user_info) && fallos == 1L)
ok("T2 ...lee UNA carpeta de cliente, la que elige el hash del nombre, como un nombre real",
   identical(setdiff(carpetas_leidas(), "hd-admin"), esperada) && length(lecturas) == 4L)
ok("T3 ...y corre el scrypt de relleno con un hash real del staff de hd-admin",
   is.data.frame(relleno_con) && H %in% relleno_con$password)
ok("T4 la carpeta de relleno es siempre la misma para el mismo nombre, y solo de clientes activos",
   identical(.auth_carpeta_relleno("nadie", c("alfa", "beta")), esperada) &&
     all(vapply(sprintf("n%d", 1:40), function(n) .auth_carpeta_relleno(n, c("alfa", "beta")), "") %in% c("alfa", "beta")) &&
     length(unique(vapply(sprintf("n%d", 1:40), function(n) .auth_carpeta_relleno(n, c("alfa", "beta")), ""))) == 2L)
plantar(); entrar("ana"); n_real <- length(lecturas)
plantar(); entrar("nadie"); n_falso <- length(lecturas)
ok("T5 con la caché fría, un nombre real y uno falso hacen las mismas lecturas", n_real == n_falso && n_real == 4L)
lecturas <- character(); entrar("nadie")
ok("T6 con la caché caliente, ninguno lee", !length(lecturas))

# ── F. Rule 16 ───────────────────────────────────────────────────────────────
plantar(); entrar("ana")
.auth_ref$indice$at <- Sys.time() - 120          # the copy is old...
.mem_falla <- "hd-admin/username_index.rds"      # ...and S3 fails
lecturas <- character()
r <- entrar("ana")
ok("F1 índice ilegible con copia vieja: se usa la copia y la entrada pasa", isTRUE(r$result) &&
     any(grepl("kept the copy", registro_log)))
lecturas <- character(); r <- entrar("beto")
ok("F2 ...y no se vuelve a intentar antes de 10 s", isTRUE(r$result) && !"hd-admin/username_index.rds" %in% lecturas)

plantar(); .mem_falla <- "hd-admin/username_index.rds"
r <- entrar("ana")
ok("F3 índice ilegible y sin copia: la carga completa de hoy, y la entrada pasa",
   isTRUE(r$result) && any(grepl("full load", registro_log)) &&
     all(c("alfa", "beta") %in% carpetas_leidas()))
plantar(); poner("hd-admin/username_index.rds", indice("x", "alfa")[0, ])
r <- entrar("ana")
ok("F4 un índice sin filas activas cuenta como sin copia: carga completa", isTRUE(r$result) && any(grepl("full load", registro_log)))

# Nothing in the answer or its time tells whether the name exists
# (Coordinador, 2026-12-13): what one attempt shows -- the answer, whether it
# counted, the page's notice -- and what its time is made of: the reads (all,
# and of client folders) and the filler scrypt. Each from a cold cache.
intento_visto <- function(u, p = "clave-1!", falla) {
  plantar(); .mem_falla <<- falla
  relleno_con <<- NULL
  r <- entrar(u, p)
  list(result = r$result, mensaje = r$user_info$message %||% "", contado = fallos, avisos = avisos_pagina,
       lecturas = length(lecturas), de_clientes = length(setdiff(carpetas_leidas(), "hd-admin")),
       scrypt = !is.null(relleno_con))
}
inventado <- Find(function(n) identical(.auth_carpeta_relleno(n, c("alfa", "beta")), "alfa"), sprintf("nadie%02d", 1:60))
real  <- intento_visto("ana", falla = "alfa/usuarios.rds")
log_real <- registro_log
falso <- intento_visto(inventado, "otra-clave", falla = "alfa/usuarios.rds")
ok("F5 la carpeta de un nombre real no se lee: la respuesta de siempre, contada, con el scrypt de relleno",
   isFALSE(real$result) && !nzchar(real$mensaje) && real$contado == 1L && isTRUE(real$scrypt))
ok("F5b ...idéntica, en todo lo que se ve y en las lecturas, a la de un nombre inventado cuya carpeta de relleno falla",
   identical(real, falso))
ok("F5c ...y el registro lo dice: folder failed", any(grepl("folder failed", log_real, fixed = TRUE)))
.mem_falla <- character(); lecturas <- character()
r <- entrar("ana")
ok("F6 ...una lectura fallida no se guarda: el siguiente intento lee y entra", isTRUE(r$result) && "alfa/usuarios.rds" %in% lecturas)

vistos <- function(falla) lapply(list(cliente = c("ana", "clave-1!"), staff = c("mouse", "clave-1!"),
                                      inventado = c("nadie", "otra-clave")),
                                 function(x) intento_visto(x[1], x[2], falla = falla))
v <- vistos("hd-admin/client_registry.rds")
ok("F7 registro ilegible sin copia: «no se pudo verificar» para todos (cliente, staff e inventado), sin contar",
   all(vapply(v, function(x) isFALSE(x$result) && identical(x$mensaje, "niveles.hdadmin.login_sin_verificar") &&
                               x$contado == 0L && "sin_verificar" %in% x$avisos, logical(1))))
ok("F8 ...idéntico para los tres, con las mismas lecturas y ninguna carpeta de cliente",
   identical(v$cliente, v$staff) && identical(v$cliente, v$inventado) && v$cliente$de_clientes == 0L)
plantar(); entrar("ana")
.auth_ref$registro$at <- Sys.time() - 120; .mem_falla <- "hd-admin/client_registry.rds"
r <- entrar("beto")
ok("F9 registro ilegible con copia vieja: se usa la copia", isTRUE(r$result))

v <- vistos("hd-admin/usuarios.rds")
ok("F10 hd-admin ilegible: «no se pudo verificar» para todos, sin contar",
   all(vapply(v, function(x) isFALSE(x$result) && identical(x$mensaje, "niveles.hdadmin.login_sin_verificar") &&
                               x$contado == 0L, logical(1))))
ok("F11 ...idéntico para los tres, sin leer carpetas de clientes",
   identical(v$cliente, v$staff) && identical(v$cliente, v$inventado) && v$cliente$de_clientes == 0L)

# ── C. The per-folder cache ──────────────────────────────────────────────────
plantar(); entrar("ana"); entrar("beto")
auth_invalidate_credentials("alfa")
ok("C1 invalidar alfa deja la copia de beta", !exists("alfa", envir = .auth_carpetas, inherits = FALSE) &&
     exists("beta", envir = .auth_carpetas, inherits = FALSE))
entrar("ana")
usuarios_alfa <- callado(auth_load_usuarios("alfa"))
usuarios_alfa$display_name[1] <- "Ana A."
callado(auth_save_usuarios(usuarios_alfa, client_id = "alfa", base = callado(auth_load_usuarios("alfa"))))
ok("C2 guardar las cuentas de alfa invalida alfa y deja beta",
   !exists("alfa", envir = .auth_carpetas, inherits = FALSE) && exists("beta", envir = .auth_carpetas, inherits = FALSE))
lecturas <- character()
invisible(callado(auth_credenciales_carpeta("beta", Sys.time() + 61)))
ok("C3 pasados 60 s la carpeta se vuelve a leer", identical(lecturas, "beta/usuarios.rds"))
.auth_soltado_at <- NULL
invisible(callado(auth_credenciales_carpeta("hd-admin", Sys.time() + 13 * 60)))   # beta was last asked at +61 s
ok("C4 una carpeta sin pedirse en 10 min se suelta", !exists("beta", envir = .auth_carpetas, inherits = FALSE))

plantar(); entrar("ana")
nueva <- cuentas("nuevo", CLIENTE, "alfa"); nueva$id <- "alfa-nuevo"; nueva$account_code <- "U0002"
callado(guardar_cuenta_nueva(callado(auth_load_usuarios("alfa")), nueva, "alfa"))
r <- entrar("nuevo")
ok("C5 una cuenta recién creada en este proceso entra en seguida (el índice se vuelve a leer)", isTRUE(r$result))

plantar(); entrar("ana")
callado(guardar_cuenta_nueva(callado(auth_load_usuarios("alfa")), cuentas("otra", CLIENTE, "alfa"), "alfa"))
u3 <- callado(auth_load_usuarios("alfa")); u3$deleted[u3$username == "ana"] <- TRUE
callado(auth_save_usuarios(u3, client_id = "alfa", base = callado(auth_load_usuarios("alfa"))))
r <- entrar("ana")
ok("C6 una cuenta borrada ya no entra en seguida", isFALSE(r$result))

# ── S. T133 per folder ───────────────────────────────────────────────────────
plantar(); lecturas <- character()
cr <- callado(auth_credenciales_de("alfa"))
ok("S1 la revisión T133 de una sesión de alfa lee hd-admin y alfa, nunca beta",
   setequal(carpetas_leidas(), c("hd-admin", "alfa")) && "ana" %in% cr$user && !"beto" %in% cr$user)
lecturas <- character(); cr <- callado(auth_credenciales_de("hd-admin"))
ok("S2 la del staff solo lee hd-admin (en caché: nada)", !length(lecturas) && "mouse" %in% cr$user)
u <- callado(auth_load_usuarios("alfa")); u$password_changed_at <- "2026-12-13T10:00:00Z"
assign("alfa/usuarios.rds", u, envir = .mem); auth_invalidate_credentials("alfa")
ok("S3 sesion_debe_cerrarse con la carpeta de la sesión: cierra la que entró antes del cambio y deja la de después",
   isTRUE(sesion_debe_cerrarse("ana", "alfa", "2026-12-13T09:00:00Z", callado(auth_credenciales_de("alfa")))) &&
     isFALSE(sesion_debe_cerrarse("ana", "alfa", "2026-12-13T11:00:00Z", callado(auth_credenciales_de("alfa")))))
app <- readLines("app.R", warn = FALSE, encoding = "UTF-8")
ok("S4 app.R: la revisión T133 usa auth_credenciales_de(info$client_id), no la tabla completa",
   any(grepl("sesion_debe_cerrarse(info$user, info$client_id, login_at, auth_credenciales_de(info$client_id))", app, fixed = TRUE)) &&
     !any(grepl("sesion_debe_cerrarse\\(.*auth_get_credentials", app)))

# ── N. The user-name net and Bloqueadas ──────────────────────────────────────
plantar(); lecturas <- character()
ok("N1 la red de nombres en el despliegue compartido: solo hd-admin",
   identical(sort(callado(.usuarios_en_credenciales())), "mouse") && identical(carpetas_leidas(), "hd-admin"))
plantar(); .mem_falla <- "beta/usuarios.rds"
ok("N2 una carpeta de cliente que falla ya no frena la red", identical(callado(.usuarios_en_credenciales()), "mouse"))
plantar(); .mem_falla <- "hd-admin/usuarios.rds"
ok("N3 hd-admin ilegible: usuario_no_comprobado (regla 16)",
   inherits(tryCatch(callado(.usuarios_en_credenciales()), error = function(e) e), "usuario_no_comprobado"))
plantar(); lecturas <- character()
ok("N4 Bloqueadas: los nombres de hd-admin y los activos del índice, sin leer carpetas de clientes",
   setequal(callado(auth_nombres_entrada()), c("mouse", "ana", "beto", "gus")) && identical(carpetas_leidas(), "hd-admin"))
tm <- readLines("R/tiers_module.R", warn = FALSE, encoding = "UTF-8")
ok("N5 tiers_module.R: Bloqueadas usa auth_nombres_entrada(), no auth_get_credentials()",
   any(grepl("esperas(auth_nombres_entrada())", tm, fixed = TRUE)) && !any(grepl("auth_get_credentials()", tm, fixed = TRUE)))

# ── G. The cost guardian: 1,000 clients ──────────────────────────────────────
N <- 1000L
plantar()
cids <- sprintf("c%04d", seq_len(N))
poner("hd-admin/client_registry.rds", registro(cids, "active"))
poner("hd-admin/username_index.rds", indice(c("mouse", paste0("u", cids)), c("hd-admin", cids)))
for (i in seq_len(N)) poner(paste0(cids[i], "/usuarios.rds"), cuentas(paste0("u", cids[i]), CLIENTE, cids[i]))
reiniciar_caches(); lecturas <- character()
callado(.load_or_init_credentials())
antes <- length(lecturas)
ok("G0 antes (la carga completa): 1,002 lecturas por refresco", antes == N + 2L)
reiniciar_caches(); lecturas <- character()
r <- entrar("uc0500")
ok("G1 una entrada con la caché fría: 3 (staff, índice, registro) + 1 carpeta = 4 lecturas",
   isTRUE(r$result) && length(lecturas) == 4L)
lecturas <- character(); r <- entrar("uc0700")
ok("G2 otra entrada: 1 lectura (su carpeta)", isTRUE(r$result) && length(lecturas) == 1L)
lecturas <- character()
for (k in 1:50) entrar(sprintf("falso%02d", k))
ok("G3 50 nombres falsos seguidos: a lo más 50 lecturas (una carpeta cada uno), nunca 1,002 por intento",
   length(lecturas) <= 50L && all(grepl("/usuarios\\.rds$", lecturas)))
lecturas <- character(); callado(auth_credenciales_de("c0500"))
ok("G4 una revisión T133: 0 o 1 lecturas", length(lecturas) <= 1L)
lecturas <- character(); callado(.usuarios_en_credenciales()); callado(auth_nombres_entrada())
ok("G5 la red de nombres y Bloqueadas: 0 lecturas de carpetas de clientes", !length(setdiff(carpetas_leidas(), "hd-admin")))

# ── L. The log ───────────────────────────────────────────────────────────────
plantar()
entrar("ana")
linea <- sub("\n$", "", grep("^\\[AUTH\\] sign-in: index ", registro_log, value = TRUE))
ok("L1 una línea por entrada: índice, carpeta y milisegundos",
   length(linea) == 1L && grepl("^\\[AUTH\\] sign-in: index read, folder read, [0-9]+ ms \\(T166b\\)$", linea))
entrar("ana"); linea <- grep("^\\[AUTH\\] sign-in: index ", registro_log, value = TRUE)
ok("L2 la segunda dice cache/cache", grepl("index cache, folder cache", linea))
entrar("nadiexyz")
ok("L3 ninguna línea nombra al usuario escrito", length(registro_log) > 0L && !any(grepl("nadiexyz", registro_log, fixed = TRUE)))
plantar(); entrar("ana")
ok("L4 las lecturas se registran con milisegundos (%.3f)", any(grepl("^\\[AUTH\\] folder read in [0-9]+\\.[0-9]{3} s", registro_log)))

# ── P. Start-up preload ──────────────────────────────────────────────────────
plantar()
callado(auth_precargar_entrada()); lecturas <- character()
r <- entrar("ana")
ok("P1 después de la precarga, la primera entrada solo lee su carpeta", isTRUE(r$result) && identical(lecturas, "alfa/usuarios.rds"))
plantar(); .mem_falla <- "hd-admin/username_index.rds"
callado(auth_precargar_entrada())
ok("P2 una lectura fallida de la precarga no se guarda", !exists("indice", envir = .auth_ref, inherits = FALSE) &&
     exists("registro", envir = .auth_ref, inherits = FALSE))
gl <- readLines("R/global.R", warn = FALSE, encoding = "UTF-8")
ok("P3 R/global.R llama a la precarga al arrancar", any(grepl("auth_precargar_entrada()", gl, fixed = TRUE)))

# ── U. A single-client deployment is unchanged ───────────────────────────────
plantar(); Sys.setenv(CLIENT_ID = "alfa")
r <- entrar("ana")
ok("U1 CLIENT_ID de un cliente: la tabla completa de siempre (su carpeta y el staff), sin índice",
   isTRUE(r$result) && !"hd-admin/username_index.rds" %in% lecturas && "alfa/usuarios.rds" %in% lecturas)
Sys.setenv(CLIENT_ID = "hd-admin")

s3_memoria_restaurar()
cat(sprintf("\nT166b entrada: %d PASS / %d FAIL\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
