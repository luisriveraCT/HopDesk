# =============================================================================
# tests/test_sesion_pase.R
# Sesión persistente (R/sesion_pase.R): the signed pass, its lifetimes, the
# rotation, the stolen-copy rule, the account read again on each use, the
# one-time ?emitir= code, "Salir", and app.R's hooks. Pure: a fake table in
# memory instead of S3, fake readers for the account and the lock, a fake
# shinymanager registry and a FAKE key (never a real secret).
# Run from project root:  Rscript tests/test_sesion_pase.R
# =============================================================================
cat("=== test_sesion_pase ===\n\n")
suppressPackageStartupMessages({ library(shiny) })
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}

# The pieces sesion_pase.R leans on, as the app has them (or fakes).
.HD_ADMIN_CID <- "hd-admin"
sesion_vieja <- function(login_at, changed_at) {
  leer <- function(x) { x <- as.character(x %||% NA_character_)[1]
    if (is.na(x) || !nzchar(x)) return(as.POSIXct(NA)); as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC") }
  l <- leer(login_at); c <- leer(changed_at); !is.na(l) && !is.na(c) && c > l
}
LOG <- list()
log_action <- function(...) { LOG[[length(LOG) + 1L]] <<- list(...); invisible(TRUE) }
source("R/sesion_pase.R")

Sys.setenv(HOPDESK_PASE_KEY = "llave-falsa-solo-para-pruebas")
LL <- .pase_llave()
T0 <- as.POSIXct("2026-12-18 18:00:00", tz = "UTC")
utc <- function(x) .pase_utc(x)

# ── Fake table (stands for hd-admin/sesion_pases.rds) ──
MEM <- new.env()
MEM$t <- .pase_tabla_schema(); MEM$falla_leer <- FALSE; MEM$falla_escribir <- FALSE; MEM$escrituras <- 0L
leer_f <- function() if (MEM$falla_leer) NULL else .pase_completar(MEM$t)
mod_f  <- function(cambio) { if (MEM$falla_escribir) return(FALSE)
  MEM$t <- .pase_completar(MEM$t); n <- cambio(MEM$t); if (!identical(n, MEM$t)) { MEM$t <- n; MEM$escrituras <- MEM$escrituras + 1L }; TRUE }
reiniciar <- function() { MEM$t <- .pase_tabla_schema(); MEM$falla_leer <- FALSE; MEM$falla_escribir <- FALSE; MEM$escrituras <- 0L }

# ── Fake account readers ──
fila_ana <- function(...) {
  f <- data.frame(user = "ana", password = "HASH-NO-DEBE-SALIR", is_hashed_password = TRUE, admin = FALSE,
                  name = "Ana", tier = "finance", account_code = NA_character_, group_ids = "[]",
                  client_id = "networks", allowed_clients = "[]", password_changed_at = NA_character_,
                  stringsAsFactors = FALSE)
  m <- list(...); for (k in names(m)) f[[k]] <- m[[k]]; f
}
CUENTA <- new.env(); CUENTA$ruta <- list(estado = "ok", filas = fila_ana()); CUENTA$lock <- data.frame(username = character())
PZ <- list(leer = leer_f, modificar = mod_f,
           entrada = function(u) CUENTA$ruta, lock = function() CUENTA$lock)
cuenta_normal <- function() { CUENTA$ruta <- list(estado = "ok", filas = fila_ana()); CUENTA$lock <- data.frame(username = character()) }

# A pass as ?emitir= would issue it, with its row in the table.
emitir_pase <- function(pwd_at = T0, emitido = T0, u = "ana", casa = "networks") {
  campos <- list(u = u, casa = casa, jti = .pase_jti(), pwd_at = utc(pwd_at), emitido = utc(emitido))
  MEM$t <- rbind(.pase_completar(MEM$t), .pase_fila(.pase_huella(u, LL), campos$jti, campos$emitido))
  list(campos = campos, texto = pase_firmar(campos, LL))
}

# ── Fake shinymanager registry ──
Registro <- function() { e <- new.env(); e$tokens <- list()
  e$generate <- function(user) paste0("tok-", length(e$tokens) + 1L)
  e$add <- function(token, info) { e$tokens[[token]] <- info; invisible(e) }; e }

cat("-- 1. firma y vigencias --\n")
p <- emitir_pase()
ok("1a pase válido se verifica", identical(pase_verificar(p$texto, LL, T0 + 60)$u, "ana"))
ok("1b firma alterada: NULL", is.null(pase_verificar(sub(".$", if (endsWith(p$texto, "a")) "b" else "a", p$texto), LL, T0)))
ok("1c datos alterados (otro usuario, misma firma): NULL", {
  partes <- strsplit(p$texto, ".", fixed = TRUE)[[1]]
  otro <- .pase_b64(paste("luis", "hd-admin", p$campos$jti, p$campos$pwd_at, p$campos$emitido, sep = "|"))
  is.null(pase_verificar(paste0(otro, ".", partes[2]), LL, T0)) })
ok("1d otra llave: NULL", is.null(pase_verificar(p$texto, "otra-llave", T0)))
ok("1e deslizante: 11 h 59 m vale", !is.null(pase_verificar(p$texto, LL, T0 + PASE_DESLIZANTE_S - 60)))
ok("1f deslizante: 12 h 1 m no vale", is.null(pase_verificar(p$texto, LL, T0 + PASE_DESLIZANTE_S + 60)))
ok("1g absoluto: renovado hace 1 min pero contraseña de hace 24 h 1 m: no vale", {
  q <- pase_firmar(list(u = "ana", casa = "networks", jti = "x", pwd_at = utc(T0), emitido = utc(T0 + PASE_ABSOLUTO_S)), LL)
  is.null(pase_verificar(q, LL, T0 + PASE_ABSOLUTO_S + 60)) })
ok("1h emitido en el futuro: no vale", {
  q <- pase_firmar(list(u = "ana", casa = "networks", jti = "x", pwd_at = utc(T0), emitido = utc(T0 + 3600)), LL)
  is.null(pase_verificar(q, LL, T0)) })
ok("1i basura, vacío, NA, vector y texto enorme: NULL sin error",
   all(vapply(list("", NA_character_, c("a", "b"), "a.b.c", "zzz.yyy", strrep("x", 5000), 42), function(x) is.null(pase_verificar(x, LL, T0)), logical(1))))
ok("1j el pase no lleva nivel ni permisos (solo 5 campos de identidad y fechas)", {
  v <- strsplit(.pase_unb64(strsplit(p$texto, ".", fixed = TRUE)[[1]][1]), "|", fixed = TRUE)[[1]]
  length(v) == 5L && !any(grepl("finance|tier|admin", v)) })

cat("-- 2. cookie --\n")
ok("2a Set-Cookie: Path de la app, HttpOnly, Secure, SameSite=Lax, Max-Age", {
  v <- pase_cookie_valor("abc", 3600, "/Hopdesk/")
  grepl("Path=/Hopdesk/;", v, fixed = TRUE) && grepl("HttpOnly", v) && grepl("Secure", v) && grepl("SameSite=Lax", v) && grepl("Max-Age=3600", v) })
ok("2b se lee entre otras cookies (la de afinidad de shinyapps)",
   identical(pase_de_cookie("session=aXAt%3d; hd_pase=AAA.BBB; otra=1"), "AAA.BBB"))
ok("2c sin cookie, NULL o NA: \"\"", all(vapply(list("session=1", NULL, NA_character_, ""), function(x) identical(pase_de_cookie(x), ""), logical(1))))
ok("2d borrar: Max-Age=0, con el mismo Path", { v <- pase_cookie_borrar("/Hopdesk/"); grepl("Max-Age=0", v) && grepl("Path=/Hopdesk/;", v, fixed = TRUE) })
SHA <- function(f) list(HTTP_X_REDX_FRONTEND_NAME = f)
ok("2e ruta en shinyapps: X-Redx-Frontend-Name da /Hopdesk/", identical(pase_ruta(SHA("1weh8r-luis-rivera.shinyapps.io/Hopdesk/")), "/Hopdesk/"))
ok("2f ruta SIN la barra final (/Hopdesk): igual /Hopdesk/, nunca /", identical(pase_ruta(SHA("1weh8r-luis-rivera.shinyapps.io/Hopdesk")), "/Hopdesk/"))
ok("2g sin la cabecera (local, o un host propio como la EC2): /", identical(pase_ruta(list(PATH_INFO = "/")), "/"))
ok("2h cabecera rara (solo el host, comillas, punto y coma, ..): NULL, no se pone cookie",
   all(vapply(c("host.io", "host.io/", "host.io/a;b/", "host.io/a b/", "host.io/\"x\"/"), function(f) is.null(pase_ruta(SHA(f))), logical(1))))

cat("-- 3. decidir: rotación, revocación, robo, falla cerrada --\n")
reiniciar(); p <- emitir_pase()
d <- pase_decidir(p$texto, T0 + 600, PZ)
ok("3a válido: ok, con un jti nuevo", identical(d$estado, "ok") && !identical(d$nuevo$jti, p$campos$jti))
ok("3b la tabla marca el viejo como reemplazado y agrega el nuevo",
   nrow(MEM$t) == 2L && !is.na(MEM$t$reemplazado[MEM$t$jti == p$campos$jti]) && is.na(MEM$t$reemplazado[MEM$t$jti == d$nuevo$jti]))
ok("3c el nuevo conserva pwd_at (el tope absoluto no se alarga)", identical(d$nuevo$pwd_at, p$campos$pwd_at))
ok("3b2 el viejo apunta a su sucesor", identical(MEM$t$sucesor[MEM$t$jti == p$campos$jti], d$nuevo$jti))
ok("3d el viejo dentro de la gracia (otra pestaña a la vez): ok, recibe el MISMO sucesor, sin fila nueva", {
  r <- pase_decidir(p$texto, T0 + 600 + PASE_GRACIA_S - 10, PZ)
  identical(r$estado, "ok") && identical(r$nuevo$jti, d$nuevo$jti) && nrow(MEM$t) == 2L })
ok("3d2 E2-4: el viejo DESPUÉS de la gracia con el sucesor nunca presentado (se perdió el 302): ok, recibe el sucesor, sin revocar", {
  r <- pase_decidir(p$texto, T0 + 600 + PASE_GRACIA_S + 10, PZ)
  identical(r$estado, "ok") && identical(r$nuevo$jti, d$nuevo$jti) && identical(r$nuevo$emitido, d$nuevo$emitido) && nrow(MEM$t) == 2L })
ok("3d3 el sucesor entregado es un pase válido", !is.null(pase_verificar(pase_firmar(d$nuevo, LL), LL, T0 + 900)))
ok("3d4 presentar el sucesor (joven) lo marca visto, sin rotar", {
  r <- pase_decidir(pase_firmar(d$nuevo, LL), T0 + 900, PZ)
  identical(r$estado, "ok") && identical(r$nuevo$jti, d$nuevo$jti) && !is.na(MEM$t$visto[MEM$t$jti == d$nuevo$jti]) && nrow(MEM$t) == 2L })
ok("3d5 E2-C: la reentrega queda marcada en la fila del sucesor", !is.na(MEM$t$reentregado[MEM$t$jti == d$nuevo$jti]))
ok("3e el viejo DESPUÉS de la gracia con el sucesor ya visto: robo, y se borran TODOS los pases del usuario", {
  r <- pase_decidir(p$texto, T0 + 600 + PASE_GRACIA_S + 400, PZ)
  identical(r$estado, "robo") && !any(MEM$t$huella == .pase_huella("ana", LL)) })
ok("3f tras el robo, ni el nuevo entra", identical(pase_decidir(pase_firmar(d$nuevo, LL), T0 + 900, PZ)$estado, "no"))
reiniciar(); p <- emitir_pase(); MEM$falla_leer <- TRUE
ok("3g tabla ilegible: no (falla cerrada)", identical(pase_decidir(p$texto, T0 + 60, PZ)$estado, "no"))
reiniciar(); p <- emitir_pase(); MEM$falla_escribir <- TRUE
ok("3h la rotación no se pudo escribir: no", identical(pase_decidir(p$texto, T0 + 700, PZ)$estado, "no"))
reiniciar(); p <- emitir_pase(); MEM$falla_escribir <- TRUE
ok("3h2 pase joven y la marca de visto no se pudo escribir: entra igual (no es autorización)", identical(pase_decidir(p$texto, T0 + 60, PZ)$estado, "ok"))
reiniciar(); p <- emitir_pase()
ok("3h3 rotación con la fila revocada a media escritura: no (nunca un pase sin fila)", {
  mod_rev <- function(cambio) { MEM$t <- MEM$t[0, ]; mod_f(cambio) }
  identical(pase_decidir(p$texto, T0 + 700, list(leer = leer_f, modificar = mod_rev,
            entrada = function(u) CUENTA$ruta, lock = function() CUENTA$lock))$estado, "no") })
reiniciar(); p <- emitir_pase(); MEM$t <- .pase_tabla_schema()
ok("3i jti que no está en la tabla (revocado o vencido): no", identical(pase_decidir(p$texto, T0 + 60, PZ)$estado, "no"))
reiniciar(); p <- emitir_pase(); Sys.setenv(HOPDESK_PASE_KEY = "")
ok("3j sin HOPDESK_PASE_KEY: no, y no lee nada", { MEM$falla_leer <- TRUE; identical(pase_decidir(p$texto, T0 + 60, PZ)$estado, "no") })
Sys.setenv(HOPDESK_PASE_KEY = "llave-falsa-solo-para-pruebas")

cat("-- 3c. E2-C: el script ladrón que rota primero y nunca llama ?pase_ok= --\n")
ok("3o el escenario de E2: el ladrón rota J1->J2, la víctima (J2 aún joven) lo recibe por reentrega, el ladrón rota J2->J3; la víctima con J2 = robo", {
  reiniciar(); cuenta_normal(); j1 <- emitir_pase()
  l1 <- pase_decidir(j1$texto, T0 + 700, PZ)                                  # thief: J1 -> J2 (unseen)
  v1 <- pase_decidir(j1$texto, T0 + 1000, PZ)                                 # victim: re-handed J2 (young: not rotated)
  j2 <- pase_firmar(v1$nuevo, LL)
  invisible(sesion_pase_ok_respuesta(list(HTTP_COOKIE = paste0("hd_pase=", j2)), T0 + 1001, PZ))   # victim's pase_ok: J2 seen
  l2 <- pase_decidir(pase_firmar(l1$nuevo, LL), T0 + 1400, PZ)                # thief: J2 -> J3 (unseen)
  v2 <- pase_decidir(j2, T0 + 4600, PZ)                                       # victim with J2, an hour later
  identical(v1$estado, "ok") && identical(v1$nuevo$jti, l1$nuevo$jti) && identical(l2$estado, "ok") &&
    !identical(l2$nuevo$jti, l1$nuevo$jti) && identical(v2$estado, "robo") && !nrow(MEM$t) })
ok("3o2 si el sucesor reentregado ya tiene 10 min, la víctima lo recibe ROTADO y el ladrón cae en robo al presentar J2", {
  reiniciar(); cuenta_normal(); j1 <- emitir_pase()
  l1 <- pase_decidir(j1$texto, T0 + 700, PZ)
  v1 <- pase_decidir(j1$texto, T0 + 3600, PZ)
  invisible(sesion_pase_ok_respuesta(list(HTTP_COOKIE = paste0("hd_pase=", pase_firmar(v1$nuevo, LL))), T0 + 3601, PZ))
  identical(v1$estado, "ok") && !identical(v1$nuevo$jti, l1$nuevo$jti) &&
    identical(pase_decidir(pase_firmar(l1$nuevo, LL), T0 + 4300, PZ)$estado, "robo") })
ok("3p el móvil real: UNA respuesta perdida, reentrega, y después todo normal (sin robo)", {
  reiniciar(); cuenta_normal(); j1 <- emitir_pase()
  d1 <- pase_decidir(j1$texto, T0 + 700, PZ)                                  # rotation whose 302 is lost
  v1 <- pase_decidir(j1$texto, T0 + 3600, PZ)                                 # re-handed J2
  j2 <- pase_firmar(v1$nuevo, LL)
  invisible(sesion_pase_ok_respuesta(list(HTTP_COOKIE = paste0("hd_pase=", j2)), T0 + 3601, PZ))
  v2 <- pase_decidir(j2, T0 + 7200, PZ)                                       # next renewal: normal rotation
  j3 <- pase_firmar(v2$nuevo, LL)
  invisible(sesion_pase_ok_respuesta(list(HTTP_COOKIE = paste0("hd_pase=", j3)), T0 + 7201, PZ))
  v3 <- pase_decidir(j3, T0 + 10800, PZ)
  identical(v1$estado, "ok") && identical(v2$estado, "ok") && !identical(v2$nuevo$jti, v1$nuevo$jti) && identical(v3$estado, "ok") })

cat("-- 3b. E2-3: un pase joven no rota (F5 y pestañas restauradas no escriben) --\n")
reiniciar(); cuenta_normal(); p <- emitir_pase(); MEM$escrituras <- 0L
r1 <- pase_decidir(p$texto, T0 + 30, PZ)
ok("3k primer uso de un pase joven: ok con el MISMO pase, 1 escritura (visto), sin fila nueva",
   identical(r1$estado, "ok") && identical(r1$nuevo, p$campos) && MEM$escrituras == 1L && nrow(MEM$t) == 1L && !is.na(MEM$t$visto[1]))
for (k in 1:8) invisible(pase_decidir(p$texto, T0 + 40 + k, PZ))
ok("3l ocho usos más (8 pestañas restauradas): 0 escrituras", MEM$escrituras == 1L && nrow(MEM$t) == 1L)
ok("3m a los 10 min sí rota", { r <- pase_decidir(p$texto, T0 + PASE_ROTAR_S, PZ)
  identical(r$estado, "ok") && !identical(r$nuevo$jti, p$campos$jti) && nrow(MEM$t) == 2L })
ok("3n la opción hopdesk.pase_rotar_s cambia el umbral (para el navegador de pruebas)", {
  reiniciar(); p <- emitir_pase(); op <- options(hopdesk.pase_rotar_s = 0); on.exit(options(op))
  r <- pase_decidir(p$texto, T0 + 5, PZ); options(op)
  !identical(r$nuevo$jti, p$campos$jti) && nrow(MEM$t) == 2L })

cat("-- 4. la cuenta se vuelve a leer en cada uso --\n")
caso <- function(etiqueta, preparar) {
  reiniciar(); cuenta_normal(); p <- emitir_pase(); preparar()
  r <- pase_decidir(p$texto, T0 + 60, PZ); cuenta_normal()
  ok(etiqueta, identical(r$estado, "no"))
}
caso("4a «no se pudo verificar» (hd-admin o el registro ilegibles): no", function() CUENTA$ruta <- list(estado = "sin_verificar", filas = fila_ana()[0, ]))
caso("4b cuenta desactivada o cliente archivado (sin filas): no", function() CUENTA$ruta <- list(estado = "ok", filas = fila_ana()[0, ]))
caso("4c el nombre en dos carpetas: no", function() CUENTA$ruta <- list(estado = "ok", filas = rbind(fila_ana(), fila_ana(client_id = "otro"))))
caso("4d la cuenta ahora vive en otra carpeta: no", function() CUENTA$ruta <- list(estado = "ok", filas = fila_ana(client_id = "otro")))
caso("4e lista de bloqueo ilegible: no (CM14)", function() CUENTA$lock <- NULL)
caso("4f cuenta en emergency_lock: no", function() CUENTA$lock <- data.frame(username = "ANA"))
caso("4g contraseña cambiada o restablecida después: no (T133)", function() CUENTA$ruta <- list(estado = "ok", filas = fila_ana(password_changed_at = utc(T0 + 30))))
caso("4h el lector de la cuenta truena: no", function() CUENTA$ruta <- NULL)
reiniciar(); cuenta_normal(); p <- emitir_pase()
ok("4i contraseña cambiada ANTES del pase: entra", { CUENTA$ruta <- list(estado = "ok", filas = fila_ana(password_changed_at = utc(T0 - 3600)))
  r <- identical(pase_decidir(p$texto, T0 + 60, PZ)$estado, "ok"); cuenta_normal(); r })

cat("-- 5. entrar (el gancho de ui()) --\n")
reiniciar(); cuenta_normal(); p <- emitir_pase(); reg <- Registro(); LOG <- list()
req <- list(HTTP_COOKIE = paste0("session=x; hd_pase=", p$texto), QUERY_STRING = "",
            HTTP_X_REDX_FRONTEND_NAME = "1weh8r-luis-rivera.shinyapps.io/Hopdesk/")
r <- sesion_pase_entrar(req, T0 + 700, PZ, reg)
ok("5a responde 302 a ./?token=\"...\" (el formato de shinymanager)",
   identical(r$status, 302L) && grepl('^\\./\\?token="tok-1"&language="es"$', r$headers$Location))
ok("5b el token quedó en el registro de shinymanager", "tok-1" %in% names(reg$tokens))
info <- reg$tokens[["tok-1"]]
ok("5c user_info: usuario, casa, nivel ACTUAL leído de la cuenta, sin la contraseña",
   identical(info$user, "ana") && identical(info$client_id, "networks") && identical(info$tier, "finance") && is.null(info[["password"]]) && !"password" %in% names(info))
ok("5d login_at = momento de la contraseña (T133 sigue funcionando) y hd_via_pase", identical(info$login_at, p$campos$pwd_at) && isTRUE(info$hd_via_pase))
ok("5e Set-Cookie trae un pase NUEVO y válido (rotación)", {
  nuevo <- sub("^hd_pase=([^;]+);.*$", "\\1", r$headers$`Set-Cookie`)
  !identical(nuevo, p$texto) && !is.null(pase_verificar(nuevo, LL, T0 + 760)) })
ok("5f Max-Age = lo que queda de las 24 h", grepl(sprintf("Max-Age=%d", as.integer(PASE_ABSOLUTO_S - 700)), r$headers$`Set-Cookie`))
ok("5g log_action de la entrada, sin el pase", length(LOG) == 1L && identical(LOG[[1]]$action, "entrar_con_pase") &&
   !any(grepl(p$campos$jti, unlist(LOG[[1]]), fixed = TRUE)) && identical(LOG[[1]]$viewer_home_client_id, "networks"))
ok("5h Cache-Control: no-store", identical(r$headers$`Cache-Control`, "no-store"))
ok("5h2 el pase rotado lleva Path=/Hopdesk/ y SameSite=Lax", grepl("Path=/Hopdesk/;", r$headers$`Set-Cookie`, fixed = TRUE) && grepl("SameSite=Lax", r$headers$`Set-Cookie`))
reiniciar(); cuenta_normal(); p2 <- emitir_pase()
ok("5h3 cabecera de ruta rara: NULL, sin token y sin rotar", { g <- Registro()
  is.null(sesion_pase_entrar(list(HTTP_COOKIE = paste0("hd_pase=", p2$texto), HTTP_X_REDX_FRONTEND_NAME = "host.io/a;b/"), T0 + 60, PZ, g)) &&
    !length(g$tokens) && nrow(MEM$t) == 1L })
ok("5i sin cookie: NULL (sigue el formulario de siempre)", is.null(sesion_pase_entrar(list(HTTP_COOKIE = "session=x"), T0, PZ, Registro())))
ok("5j pase inválido: NULL, sin token nuevo", { g <- Registro(); is.null(sesion_pase_entrar(list(HTTP_COOKIE = "hd_pase=zzz.yyy"), T0, PZ, g)) && !length(g$tokens) })
reiniciar(); cuenta_normal(); p <- emitir_pase(); dk <- pase_decidir(p$texto, T0 + 700, PZ)
invisible(pase_decidir(pase_firmar(dk$nuevo, LL), T0 + 710, PZ))   # the rotated pass was used: seen
ok("5k copia robada: 302 que BORRA la cookie, sin token", { g <- Registro()
  r2 <- sesion_pase_entrar(list(HTTP_COOKIE = paste0("hd_pase=", p$texto)), T0 + 700 + PASE_GRACIA_S + 5, PZ, g)
  identical(r2$status, 302L) && grepl("Max-Age=0", r2$headers$`Set-Cookie`) && !length(g$tokens) })
Sys.setenv(HOPDESK_PASE_KEY = "")
ok("5l sin HOPDESK_PASE_KEY: NULL aunque traiga cookie", is.null(sesion_pase_entrar(list(HTTP_COOKIE = paste0("hd_pase=", p$texto)), T0, PZ, Registro())))
Sys.setenv(HOPDESK_PASE_KEY = "llave-falsa-solo-para-pruebas")

ok("5a2 conserva el query de la petición (el ?ir=solicitudes del correo) sin el token viejo ni language", {
  reiniciar(); cuenta_normal(); p3 <- emitir_pase(); g <- Registro()
  r3 <- sesion_pase_entrar(list(HTTP_COOKIE = paste0("hd_pase=", p3$texto), QUERY_STRING = '?ir=solicitudes&token="viejo"&language="en"&x=a%20b'), T0 + 60, PZ, g)
  identical(r3$headers$Location, './?ir=solicitudes&x=a%20b&token="tok-1"&language="es"') })
ok("5a3 pase_destino sin query: solo token y language", identical(pase_destino("", "t"), './?token="t"&language="es"'))
ok("5a4 un valor con & o = no rompe el query (se codifica)", identical(pase_destino("?ir=a%26b%3Dc", "t"), './?ir=a%26b%3Dc&token="t"&language="es"'))
cat("-- 5b. E2-1: ?pase_ok=1 dice si el navegador GUARDÓ el pase --\n")
reiniciar(); cuenta_normal(); p <- emitir_pase()
OKR <- function(cookie, t, pz = PZ) sesion_pase_ok_respuesta(list(HTTP_COOKIE = cookie), t, pz)
ok("5m con un pase válido en la cookie: 200 \"ok\", no-store",
   { r <- OKR(paste0("x=1; hd_pase=", p$texto), T0 + 5)
     identical(r$status, 200L) && identical(r$content, "ok") && identical(r$headers$`Cache-Control`, "no-store") })
ok("5m2 E2-A: ?pase_ok= marca visto el jti de la galleta (una escritura, solo si estaba en NA)",
   { MEM$escrituras <- 0L; OKR(paste0("hd_pase=", p$texto), T0 + 6); OKR(paste0("hd_pase=", p$texto), T0 + 7)
     !is.na(MEM$t$visto[MEM$t$jti == p$campos$jti]) && MEM$escrituras == 0L })   # 5m already marked it
ok("5n sin cookie (navegador que la bloquea): 204", identical(OKR("x=1", T0)$status, 204L))
ok("5o pase alterado o vencido: 204", identical(OKR("hd_pase=zzz.yyy", T0)$status, 204L) &&
   identical(OKR(paste0("hd_pase=", p$texto), T0 + PASE_ABSOLUTO_S + 5)$status, 204L))
Sys.setenv(HOPDESK_PASE_KEY = "")
ok("5p sin HOPDESK_PASE_KEY: 204", identical(OKR(paste0("hd_pase=", p$texto), T0)$status, 204L))
Sys.setenv(HOPDESK_PASE_KEY = "llave-falsa-solo-para-pruebas")
ok("5q tabla ilegible: 204 (el token se queda)", { MEM$falla_leer <- TRUE
  r <- OKR(paste0("hd_pase=", p$texto), T0 + 5); MEM$falla_leer <- FALSE; identical(r$status, 204L) })
ok("5q2 E2-B: pase firmado pero revocado (otro usuario del mismo navegador): 204", {
  reiniciar(); pr <- emitir_pase(u = "otra"); MEM$t <- MEM$t[0, ]
  identical(OKR(paste0("hd_pase=", pr$texto), T0 + 5)$status, 204L) })
ok("5q3 respuesta perdida: el navegador conserva el pase VIEJO (reemplazado): 204 y no marca nada", {
  reiniciar(); cuenta_normal(); p1 <- emitir_pase(); d1 <- pase_decidir(p1$texto, T0 + 700, PZ)
  r <- OKR(paste0("hd_pase=", p1$texto), T0 + 701)
  identical(r$status, 204L) && is.na(MEM$t$visto[MEM$t$jti == d1$nuevo$jti]) })
ok("5q4 ...y luego ese viejo, ya pasada la gracia, recibe su sucesor (no es robo)",
   identical(pase_decidir(p1$texto, T0 + 700 + PASE_GRACIA_S + 30, PZ)$estado, "ok"))
ok("5q5 E2-A, el escenario: renovación rota J1->J2 y ?pase_ok= marca J2; la copia robada de J1 a la media hora = robo", {
  reiniciar(); cuenta_normal(); j1 <- emitir_pase()
  ren <- sesion_pase_renovar(list(HTTP_COOKIE = paste0("hd_pase=", j1$texto)), T0 + 3600, PZ)
  j2 <- sub("^hd_pase=([^;]+);.*$", "\\1", ren$headers$`Set-Cookie`)
  ok2 <- OKR(paste0("hd_pase=", j2), T0 + 3601)
  ladron <- pase_decidir(j1$texto, T0 + 5400, PZ)
  identical(ok2$status, 200L) && identical(ladron$estado, "robo") && !nrow(MEM$t) })

cat("-- 5c. E2-2: ?renovar_pase=1 cada hora desde la sesión activa --\n")
reiniciar(); cuenta_normal(); p <- emitir_pase(); LOG <- list()
REQR <- list(HTTP_COOKIE = paste0("hd_pase=", p$texto), HTTP_X_REDX_FRONTEND_NAME = "1weh8r-luis-rivera.shinyapps.io/Hopdesk/")
rr <- sesion_pase_renovar(REQR, T0 + 3600, PZ)
nuevo_r <- sub("^hd_pase=([^;]+);.*$", "\\1", rr$headers$`Set-Cookie` %||% "")
ok("5r a la hora: 204 con un pase NUEVO (rotado), Path de la app", identical(rr$status, 204L) &&
   !identical(nuevo_r, p$texto) && grepl("Path=/Hopdesk/;", rr$headers$`Set-Cookie`, fixed = TRUE))
ok("5s el deslizante cuenta desde la renovación: a las 12 h 30 m del login el pase renovado sigue vivo, el original no",
   !is.null(pase_verificar(nuevo_r, LL, T0 + 12.5 * 3600)) && is.null(pase_verificar(p$texto, LL, T0 + 12.5 * 3600)))
ok("5t renovar no acuña token ni escribe log_action", length(LOG) == 0L)
ok("5u Max-Age = lo que queda de las 24 h (el tope absoluto no se alarga)",
   grepl(sprintf("Max-Age=%d", as.integer(PASE_ABSOLUTO_S - 3600)), rr$headers$`Set-Cookie`))
ok("5v renovar con la cuenta desactivada: 204 sin cookie", { CUENTA$ruta <- list(estado = "ok", filas = fila_ana()[0, ])
  r <- sesion_pase_renovar(list(HTTP_COOKIE = paste0("hd_pase=", nuevo_r)), T0 + 7200, PZ); cuenta_normal()
  identical(r$status, 204L) && is.null(r$headers$`Set-Cookie`) })
ok("5w renovar con una copia robada: 204 que BORRA la cookie", {
  invisible(pase_decidir(nuevo_r, T0 + 3700, PZ))   # the renewed pass was used: seen
  r <- sesion_pase_renovar(REQR, T0 + 3600 + PASE_GRACIA_S + 200, PZ)
  identical(r$status, 204L) && grepl("Max-Age=0", r$headers$`Set-Cookie`) })
ok("5x renovar sin cookie: 204 sin nada", is.null(sesion_pase_renovar(list(HTTP_COOKIE = "x=1"), T0, PZ)$headers$`Set-Cookie`))

cat("-- 6. emitir (tras entrar CON contraseña) --\n")
REQ <- SHA("1weh8r-luis-rivera.shinyapps.io/Hopdesk/")
reiniciar(); .pase_mem$codigos <- list(); .pase_mem$emitidos <- character()
inf <- list(user = "Ana", client_id = "networks", login_at = utc(T0))
cod <- sesion_pase_codigo(inf, "tok-A", T0)
ok("6a código de un solo uso", is.character(cod) && nchar(cod) == 32L)
ok("6b mismo token otra vez (una recarga): sin código", is.null(sesion_pase_codigo(inf, "tok-A", T0)))
ok("6c entrada POR pase: sin código (la rotación ya va en el 302)", is.null(sesion_pase_codigo(c(inf, hd_via_pase = TRUE), "tok-B", T0)))
r <- sesion_pase_emitir(cod, REQ, T0 + 5, mod_f)
ok("6d ?emitir= pone la cookie con Path=/Hopdesk/ y agrega la fila",
   grepl("^hd_pase=", r$headers$`Set-Cookie` %||% "") && grepl("Path=/Hopdesk/;", r$headers$`Set-Cookie`, fixed = TRUE) && nrow(MEM$t) == 1L)
ok("6e el pase emitido es válido y su usuario va en minúsculas", identical(pase_verificar(sub("^hd_pase=([^;]+);.*$", "\\1", r$headers$`Set-Cookie`), LL, T0 + 10)$u, "ana"))
ok("6f el código ya se gastó", is.null(sesion_pase_emitir(cod, REQ, T0 + 6, mod_f)$headers$`Set-Cookie`))
cod2 <- sesion_pase_codigo(inf, "tok-C", T0)
ok("6g código vencido (más de 60 s): sin cookie", is.null(sesion_pase_emitir(cod2, REQ, T0 + PASE_CODIGO_S + 5, mod_f)$headers$`Set-Cookie`))
cod3 <- sesion_pase_codigo(inf, "tok-D", T0); MEM$falla_escribir <- TRUE
ok("6h la fila no se pudo escribir: sin cookie (nunca un pase que no está en la tabla)", is.null(sesion_pase_emitir(cod3, REQ, T0 + 1, mod_f)$headers$`Set-Cookie`))
ok("6i código inventado: sin cookie", is.null(sesion_pase_emitir("inventado", REQ, T0, mod_f)$headers$`Set-Cookie`))
MEM$falla_escribir <- FALSE; cod4 <- sesion_pase_codigo(inf, "tok-F", T0)
ok("6k cabecera de ruta rara: sin cookie y sin fila", { n0 <- nrow(MEM$t)
  is.null(sesion_pase_emitir(cod4, SHA("host.io/a;b/"), T0 + 1, mod_f)$headers$`Set-Cookie`) && nrow(MEM$t) == n0 })
ok("6l el código solo puede ser hex de 32 (va dentro de un runjs)", { .pase_jti_real <- .pase_jti
  .pase_jti <<- function() "x');alert(1);//aaaaaaaaaaaaaaaaaaaa"
  r <- is.null(sesion_pase_codigo(inf, "tok-G", T0)); .pase_jti <<- .pase_jti_real; r })
Sys.setenv(HOPDESK_PASE_KEY = "")
ok("6j sin HOPDESK_PASE_KEY: sin código", is.null(sesion_pase_codigo(inf, "tok-E", T0)))
Sys.setenv(HOPDESK_PASE_KEY = "llave-falsa-solo-para-pruebas")

cat("-- 7. Salir --\n")
reiniciar(); cuenta_normal(); a <- emitir_pase(); b <- emitir_pase(); otro <- emitir_pase(u = "luis", casa = "hd-admin")
ok("7a Salir borra TODOS los pases del usuario (todos sus dispositivos) y no los de otros",
   isTRUE(sesion_pase_revocar("ANA ", mod_f)) && !any(MEM$t$huella == .pase_huella("ana", LL)) && any(MEM$t$huella == .pase_huella("luis", LL)))
ok("7b después de Salir, el pase no entra", identical(pase_decidir(a$texto, T0 + 60, PZ)$estado, "no"))
ok("7c escritura fallida: FALSE (se dice)", { MEM$falla_escribir <- TRUE; identical(sesion_pase_revocar("luis", mod_f), FALSE) })
ok("7d ?salir_pase=: borra la cookie", grepl("Max-Age=0", sesion_pase_borrar_respuesta(REQ)$headers$`Set-Cookie`))
ok("7e la tabla guarda huellas, nunca el nombre", !any(grepl("ana|luis", unlist(MEM$t), ignore.case = TRUE)))

cat("-- 8. app.R --\n")
src <- paste(readLines("app.R", warn = FALSE), collapse = "\n")
ok("8a app.R hace source(\"R/sesion_pase.R\")", grepl('source\\("R/sesion_pase.R"\\)', src))
ui_txt <- regmatches(src, regexpr("ui <- function\\(request\\) \\{[\\s\\S]*?\\n\\}", src, perl = TRUE))
pos <- function(x) regexpr(x, ui_txt, fixed = TRUE)[1]
ok("8b en ui(): ?invite= y ?reset= van ANTES del pase (no cambian)",
   pos("query[[\"invite\"]]") > 0 && pos("query[[\"invite\"]]") < pos("sesion_pase_emitir") && pos("query[[\"reset\"]]") < pos("sesion_pase_entrar"))
ok("8c en ui(): el pase solo sin token vivo (tok_sesion_vigente) y antes de secured_ui",
   pos("tok_sesion_vigente") > 0 && pos("tok_sesion_vigente") < pos("sesion_pase_entrar(request)") && pos("sesion_pase_entrar(request)") < pos("secured_ui(request)"))
ok("8d Salir revoca los pases", grepl("observeEvent\\(input\\$btn_logout, \\{[\\s\\S]{0,200}sesion_pase_revocar", src, perl = TRUE))
ok("8f el observe de la emisión lee su bandera con isolate()", grepl("isTRUE(isolate(pase_pedido()))", src, fixed = TRUE))
ok("8g runjs del código solo con hex de 32", grepl('grepl("^[0-9a-f]{32}$", cod)', src, fixed = TRUE))
ok("8h en ui(): ?pase_ok= y ?renovar_pase= antes del pase y de secured_ui",
   pos("sesion_pase_ok_respuesta(request)") > 0 && pos("sesion_pase_renovar(request)") > 0 &&
   pos("sesion_pase_renovar(request)") < pos("sesion_pase_entrar(request)"))
ok("8i el token sale de la barra SOLO con el 200 de ?pase_ok=", grepl("r.status===200)hdQuitarToken()", src, fixed = TRUE) &&
   !grepl("status===204)hdQuitarToken", src, fixed = TRUE) && !grepl('"hdQuitarToken();"', src, fixed = TRUE))
ok("8j la sesión activa renueva el pase cada hora, solo con actividad, y luego llama ?pase_ok=",
   grepl("invalidateLater(PASE_RENOVAR_MS)", src, fixed = TRUE) &&
   grepl("hdUltimaActividad<%d)fetch('./?renovar_pase=1'", src, fixed = TRUE) &&
   grepl("renovar_pase=1',{credentials:'same-origin',cache:'no-store'}).then(hdPaseOk)", src, fixed = TRUE))
ok("8k sin Sys.sleep en los reintentos de la tabla (bloquearía a todo el proceso)",
   !grepl("Sys.sleep", paste(readLines("R/sesion_pase.R", warn = FALSE), collapse = "\n"), fixed = TRUE))
ok("8e la emisión va después de la puerta (nunca en la página de entrada)",
   regexpr("if (.es_puerta) {", src, fixed = TRUE)[1] < regexpr("sesion_pase_codigo(", src, fixed = TRUE)[1])

cat("-- 9. pase nacido de una passkey: 7 días sin uso, 30 días absolutos (Luis, 2026-12-25) --\n")
reiniciar(); cuenta_normal()
emitir_huella <- function(pwd_at = T0, emitido = T0, u = "ana", casa = "networks") {
  campos <- list(u = u, casa = casa, jti = .pase_jti(), pwd_at = utc(pwd_at), emitido = utc(emitido), org = "h")
  MEM$t <- rbind(.pase_completar(MEM$t), .pase_fila(.pase_huella(u, LL), campos$jti, campos$emitido))
  list(campos = campos, texto = pase_firmar(campos, LL))
}
D <- 86400
h <- emitir_huella()
ok("9a huella: 6 d 23 h sin uso vale; 7 d 1 h no", !is.null(pase_verificar(h$texto, LL, T0 + 7 * D - 3600)) &&
   is.null(pase_verificar(h$texto, LL, T0 + 7 * D + 3600)))
ok("9b huella: renovado ayer, a los 29 d 23 h de la passkey vale; a los 30 d 1 h no", {
  q <- pase_firmar(modifyList(h$campos, list(emitido = utc(T0 + 29 * D))), LL)
  !is.null(pase_verificar(q, LL, T0 + 30 * D - 3600)) && is.null(pase_verificar(q, LL, T0 + 30 * D + 3600)) })
ok("9c contraseña: sigue en 12 h / 24 h (5 campos)", {
  p <- emitir_pase(); v <- strsplit(.pase_unb64(strsplit(p$texto, ".", fixed = TRUE)[[1]][1]), "|", fixed = TRUE)[[1]]
  length(v) == 5L && is.null(pase_verificar(p$texto, LL, T0 + 13 * 3600)) && is.null(p$campos$org) })
ok("9d un pase de contraseña no se vuelve de huella agregando «|h» (la firma no cuadra)", {
  p <- emitir_pase(); partes <- strsplit(p$texto, ".", fixed = TRUE)[[1]]
  falso <- paste0(.pase_b64(paste0(.pase_unb64(partes[1]), "|h")), ".", partes[2])
  is.null(pase_verificar(falso, LL, T0 + 60)) })
ok("9e un sexto campo que no es «h» (firmado bien) no vale", {
  datos <- .pase_b64(paste("ana", "networks", "j", utc(T0), utc(T0), "c", sep = "|"))
  is.null(pase_verificar(paste0(datos, ".", .pase_hmac(datos, LL)), LL, T0 + 60)) })
ok("9f rotar conserva el origen y el momento de la passkey (no alarga los 30 días)", {
  reiniciar(); h <- emitir_huella()
  d <- pase_decidir(h$texto, T0 + 3 * D, PZ)
  identical(d$estado, "ok") && identical(d$nuevo$org, "h") && identical(d$nuevo$pwd_at, h$campos$pwd_at) &&
    !identical(d$nuevo$jti, h$campos$jti) && is.null(pase_verificar(pase_firmar(d$nuevo, LL), LL, T0 + 30 * D + 60)) })
ok("9g entrar con un pase de huella: Max-Age = lo que queda de los 30 días; login_at = la passkey", {
  reiniciar(); h <- emitir_huella(); reg <- Registro()
  r <- sesion_pase_entrar(list(HTTP_COOKIE = paste0("hd_pase=", h$texto), HTTP_X_REDX_FRONTEND_NAME = "/Hopdesk/",
                               QUERY_STRING = ""), T0 + 2 * D, PZ, reg)
  identical(r$status, 302L) && grepl(sprintf("Max-Age=%d", as.integer(30 * D - 2 * D)), r$headers$`Set-Cookie`, fixed = TRUE) &&
    identical(reg$tokens[[1]]$login_at, h$campos$pwd_at) })
ok("9h la tabla guarda las filas de 6 días (huella) y limpia las de 8", {
  t <- rbind(.pase_tabla_schema(), .pase_fila("x", "j6", utc(T0 - 6 * D)), .pase_fila("x", "j8", utc(T0 - 8 * D)))
  identical(.pase_limpiar(t, T0)$jti, "j6") })
ok("9i Salir revoca también los pases de huella", {
  reiniciar(); emitir_huella(); emitir_pase(); sesion_pase_revocar("ana", mod_f); nrow(MEM$t) == 0L })
ok("9j la cuenta se lee de nuevo en cada uso: bloqueo de emergencia saca a un pase de huella", {
  reiniciar(); h <- emitir_huella(); CUENTA$lock <- data.frame(username = "ana")
  d <- pase_decidir(h$texto, T0 + D, PZ); cuenta_normal(); identical(d$estado, "no") })
ok("9k cambiar la contraseña después de la passkey vence el pase de huella (T133)", {
  reiniciar(); h <- emitir_huella(); CUENTA$ruta <- list(estado = "ok", filas = fila_ana(password_changed_at = utc(T0 + 3600)))
  d <- pase_decidir(h$texto, T0 + D, PZ); cuenta_normal(); identical(d$estado, "no") })

cat("-- 10. credencial fresca para lo que mueve dinero o accesos --\n")
if (!exists("tr")) tr <- function(clave, ...) clave
ses <- function(m) { e <- new.env(); e$hd_credencial_at <- m; list(userData = e) }
ok("10a vigente: sin momento no; 11 h sí; 13 h no; 10 min en el futuro no",
   !credencial_fresca_vigente(ses(NULL), T0) && credencial_fresca_vigente(ses(T0), T0 + 11 * 3600) &&
   !credencial_fresca_vigente(ses(T0), T0 + 13 * 3600) && !credencial_fresca_vigente(ses(T0 + 600), T0))
ok("10b el momento sale del login_at ISO; basura = NULL",
   identical(as.numeric(credencial_momento_de(utc(T0))), as.numeric(T0)) && is.null(credencial_momento_de("x")) &&
   is.null(credencial_momento_de(NULL)))
ok("10c sin la ventana conectada: FALSE (nunca deja pasar)", {
  s <- ses(T0 - 2 * D); s$input <- list(); s$ns <- function(x) x
  suppressWarnings(!isTRUE(tryCatch(credencial_fresca(s, "x", "b", T0), error = function(e) FALSE))) })
ok("10d el JS de reenvío lleva id y valor como JSON",
   identical(.cf_reenviar_js("pg-confirm_ap_NRS", structure(3L, class = "shinyActionButtonValue")),
             "Shiny.setInputValue(\"pg-confirm_ap_NRS\",3,{priority:'event'});") &&
   identical(.cf_reenviar_js("hop", "r1:c2:x\"y"), "Shiny.setInputValue(\"hop\",\"r1:c2:x\\\"y\",{priority:'event'});"))
ok("10o una acción de tabla (desbloquear) se reenvía entera: accion, ids y nonce", {
  js <- .cf_reenviar_js("tb-tabla-accion", list(accion = "desbloquear", ids = list("beto"), nonce = 7))
  v <- jsonlite::fromJSON(sub("^Shiny.setInputValue\\(\"tb-tabla-accion\",(.*),\\{priority:'event'\\}\\);$", "\\1", js))
  identical(v$accion, "desbloquear") && identical(v$ids, "beto") && identical(v$nonce, 7L) })
CF <- new.env(); CF$js <- character(); CF$log <- list(); CF$reaut <- 0L
pz_cf <- list(reautenticar = function(u, p) { CF$reaut <- CF$reaut + 1L; identical(u, "ana") && identical(p, "buena") },
              firma = function(u, r) identical(r$id, "bien"), opciones = function(u) list(challenge = "c"),
              huella = function(u) TRUE, runjs = function(js) CF$js <- c(CF$js, js),
              log = function(...) CF$log[[length(CF$log) + 1L]] <- list(...))
srv_cf <- function(input, output, session) {
  credencial_fresca_servidor(input, output, session, usuario = function() "ana",
                             cliente = function() "networks", casa = function() "hd-staff", piezas = pz_cf)
  observeEvent(input$boton, { if (!credencial_fresca(session, "confirmar_pagos", "boton")) return(); CF$hecho <- (CF$hecho %||% 0L) + 1L })
}
testServer(srv_cf, {
  session$userData$hd_credencial_at <- Sys.time() - 13 * 3600
  session$setInputs(boton = 1)
  ok("10e credencial de 13 h: la acción NO corre y no hay reenvío todavía", is.null(CF$hecho) && !length(CF$js))
  session$setInputs(hd_cf_pwd = "mala", hd_cf_ok = 1)
  ok("10f contraseña mala: nada corre, ni se marca fresca", is.null(CF$hecho) && !length(CF$js) &&
     !credencial_fresca_vigente(session))
  session$setInputs(hd_cf_pwd = "buena", hd_cf_ok = 2)
  ok("10g contraseña buena: fresca, log con la acción y la casa, y reenvía el botón con su valor",
     credencial_fresca_vigente(session) && length(CF$js) == 1L && grepl('boton",1,', CF$js[1], fixed = TRUE) &&
     identical(CF$log[[1]]$action, "credencial_fresca") && identical(CF$log[[1]]$viewer_home_client_id, "hd-staff") &&
     identical(CF$log[[1]]$user, "ana"))
  session$setInputs(boton = 2)
  ok("10h ya fresca: la acción corre a la primera", identical(CF$hecho, 1L))
  session$userData$hd_credencial_at <- Sys.time() - 2 * 86400; CF$js <- character()
  session$setInputs(boton = 3)
  session$setInputs(hd_cf_firma = list(error = "NotAllowedError"))
  ok("10i huella cancelada: nada", identical(CF$hecho, 1L) && !length(CF$js))
  session$setInputs(hd_cf_firma = list(id = "mal"))
  ok("10j huella que no verifica: nada", identical(CF$hecho, 1L) && !length(CF$js) && !credencial_fresca_vigente(session))
  session$setInputs(hd_cf_firma = list(id = "bien"))
  ok("10k huella buena: fresca y reenvía", credencial_fresca_vigente(session) && length(CF$js) == 1L &&
     length(CF$log) == 2L && identical(CF$log[[2]]$action, "credencial_fresca"))
})
ok("10l cada acción sensible pasa por credencial_fresca(), después de su permiso", {
  leer <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  ph <- leer("R/pagar_hoy_module.R"); br <- leer("R/bancos_respuesta.R"); sc <- leer("R/settings/settings_cuentas.R"); tm <- leer("R/tiers_module.R")
  all(vapply(c('"confirmar_pagos", paste0("confirm_ap_", emp)', '"confirmar_pagos", paste0("do_confirm_ap_", emp)',
               '"confirmar_cobros", paste0("confirm_ar_", emp)', '"confirmar_cobros", paste0("do_confirm_ar_", emp)',
               '"archivo_ppl", paste0("dl_preview_", emp)', '"archivo_ppl", "preview_all"'),
             function(x) grepl(x, ph, fixed = TRUE), logical(1))) &&
    lengths(regmatches(ph, gregexpr("stop(tr(\"sesion.fresca.ppl_bloqueado\")", ph, fixed = TRUE))) == 2L &&
    grepl('"can_confirm_payments")) return()\n    if (!credencial_fresca(session, "confirmar_pagos_banco", "btr_confirmar"))', br, fixed = TRUE) &&
    grepl('"can_manage_bancos")) return()\n    if (!credencial_fresca(session, "cuenta_bancaria", "cuenta_save"))', sc, fixed = TRUE) &&
    grepl('"can_manage_bancos")) return()\n    if (!credencial_fresca(session, "cuenta_bancaria", "cuenta_delete"))', sc, fixed = TRUE) &&
    all(vapply(c('"crear_usuario", "btn_save_new_user"', '"borrar_usuario", "btn_confirm_delete"', '"editar_usuario", "btn_save_perms"',
                 '"invitar_usuario", "btn_send_invite"', '"aprobar_acceso", "hop_approve"', '"otorgar_acceso", "btn_direct_grant"',
                 '"aprobar_cliente", "btn_approve_req"', '"desbloquear_cuenta", "tabla-accion"'),
               function(x) grepl(x, tm, fixed = TRUE), logical(1))) &&
    grepl('if (!credencial_fresca(session, "cambiar_correo", "mandar")) return()', leer("R/mi_correo.R"), fixed = TRUE) })
ok("10n el candado va DESPUÉS de la negativa (quien no puede recibe su «no» y su línea en el registro, no la huella)", {
  tm <- paste(readLines("R/tiers_module.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  pos <- function(x) regexpr(x, tm, fixed = TRUE)[1]
  pos('if (edicion_negada("borrar_usuario", uname))') < pos('"borrar_usuario", "btn_confirm_delete"') &&
    pos('v <- .solic_revision("aprobacion_cliente")') < pos('"aprobar_cliente", "btn_approve_req"') &&
    pos('if (edicion_negada("crear_usuario"') < pos('"crear_usuario", "btn_save_new_user"') &&
    pos('if (edicion_negada("editar_usuario", selected_user())) return()') < pos('"editar_usuario", "btn_save_perms"') })
ok("10m app.R: la ventana se conecta una vez y el momento sale del login_at", {
  a <- paste(readLines("app.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  grepl("credencial_fresca_servidor(input, output, session,", a, fixed = TRUE) &&
    grepl("session$userData$hd_credencial_at <- credencial_momento_de(isolate(res_auth$login_at))", a, fixed = TRUE) &&
    grepl("usuario = function() session$userData$login_user", a, fixed = TRUE) })

cat("-- 9. una ráfaga con un mismo pase nunca hace un bucle --\n")
# 2026-12-25 21:35 in prod: 20 entries with one pass in 6 s (the browser's
# redirect cap). Each response's cookie is the next request's, as a browser does.
# Before the fix these do not exist: the section must still report FAILs.
TOPE <- get0("PASE_RAFAGA_TOPE", ifnotfound = 5L)
limpiar_rafagas <- function() { e <- get0(".PASE_RAFAGAS"); if (is.environment(e)) rm(list = ls(e), envir = e) }
rafaga <- function(n, desde, cada = 0.3, query = '?token="x"&language="es"') {
  limpiar_rafagas()
  reiniciar(); cuenta_normal(); pp <- emitir_pase(emitido = desde - 7200); g <- Registro(); LOG <<- list()
  lecturas <- 0L; PZc <- PZ; PZc$leer <- function() { lecturas <<- lecturas + 1L; leer_f() }
  texto <- pp$texto; res <- list(); msgs <- character()
  for (i in seq_len(n)) {
    r <- withCallingHandlers(sesion_pase_entrar(list(HTTP_COOKIE = paste0("hd_pase=", texto), QUERY_STRING = query, PATH_INFO = "/",
                                                     HTTP_SEC_FETCH_DEST = "document", HTTP_X_REDX_FRONTEND_NAME = "/Hopdesk/"),
                                                desde + (i - 1) * cada, PZc, g),
                             message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
    res[i] <- list(r)
    if (!is.null(r$headers$`Set-Cookie`)) texto <- sub("^hd_pase=([^;]+);.*$", "\\1", r$headers$`Set-Cookie`)
  }
  list(res = res, tokens = length(g$tokens), log = LOG, lecturas = lecturas, msgs = msgs, pase = pp)
}
x <- rafaga(25, T0 + 3600)
n302 <- sum(vapply(x$res, function(r) identical(r$status, 302L), logical(1)))
ok("9a 25 vueltas en 7 s con un pase: a lo más PASE_RAFAGA_TOPE (5) respuestas 302, el resto la página de entrada (NULL)", length(x$res) == 25L &&
   n302 == TOPE && all(vapply(x$res[-(1:TOPE)], is.null, logical(1))))
ok("9b y a lo más 5 tokens en el registro de shinymanager", x$tokens == TOPE)
ok("9c una sola fila de auditoría (entrar_con_pase) por la ráfaga", length(x$log) == 1L && identical(x$log[[1]]$action, "entrar_con_pase"))
ok("9d pasado el tope no se lee la tabla de pases (cada vuelta de más no cuesta S3)", x$lecturas == TOPE)
ok("9e la primera vuelta rota y las siguientes siguen al sucesor (la cuenta sigue al pase rotado)",
   grepl("(rotated) vez=1", x$msgs[1], fixed = TRUE) && grepl("young: not rotated) vez=2", x$msgs[2], fixed = TRUE))
ok("9f el log dice el tope y lo que traía la petición, sin token ni pase",
   any(grepl("^\\[PASE\\] 6 entries with one pass in 30 s: the sign-in page", x$msgs)) &&
     all(grepl("url_token=yes path=/ dest=document purpose=-", x$msgs[c(1, 6)], fixed = TRUE)) &&
     !any(grepl(x$pase$campos$jti, x$msgs, fixed = TRUE)) && !any(grepl("tok-", x$msgs, fixed = TRUE)))
y <- rafaga(2, T0 + 3600, cada = 31)
ok("9g dos entradas a más de 30 s: dos entradas normales, cada una con su fila", length(y$log) == 2L &&
     all(vapply(y$res, function(r) identical(r$status, 302L), logical(1))))
z <- rafaga(TOPE, T0 + 3600, cada = 1)
ok("9h hasta el tope todas entran (dos pestañas o una recarga no pierden la sesión)", all(vapply(z$res, function(r) identical(r$status, 302L), logical(1))))
ok("9i otro usuario con su propio pase no se frena por la ráfaga de otro", {
  x2 <- rafaga(TOPE + 1L, T0 + 3600)
  pb <- emitir_pase(emitido = T0 + 3000, u = "beto"); CUENTA$ruta <- list(estado = "ok", filas = fila_ana(user = "beto"))
  r <- sesion_pase_entrar(list(HTTP_COOKIE = paste0("hd_pase=", pb$texto), HTTP_X_REDX_FRONTEND_NAME = "/Hopdesk/"), T0 + 3602, PZ, Registro())
  cuenta_normal(); is.null(x2$res[[TOPE + 1L]]) && identical(r$status, 302L) })
limpiar_rafagas()

cat(sprintf("\n=== %d PASS, %d FAIL ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
