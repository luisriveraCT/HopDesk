# =============================================================================
# tests/test_t148_token_revocado.R
# T148: a copied link of a session that already pressed "Salir" ran the whole
# server as its account. shinymanager's .tok$remove() takes the token out of
# the live registry but leaves its user row, and secure_server() fills
# res_auth from that row without asking. Measured in Chrome (2026-12-04, on
# 795e6004): under the login screen the browser got the account's login,
# companies, bank-account labels and 61 download URLs, and the server obeyed
# its inputs. app.R's current_user_info() -- the only reader of res_auth --
# now asks tok_sesion_vigente() (R/auth.R) first.
#
#   A  tok_sesion_vigente() on shinymanager's real registry: live, removed,
#      malformed, a broken registry (fail closed), and it never spends the
#      token (is_valid_server, not the single-use is_valid).
#   B  The REAL server code, taken from app.R by parse (no copy): the
#      authentication gate, the token's reader, current_user_info, the login
#      and logout records, "Salir", usuario_sesion -- plus the real
#      panoramaPublicarServer on top. testServer with a session whose URL
#      carries the token, against shinymanager's real .tok:
#        live token    -> the account; its login is recorded; "Salir" records
#                         its logout; Publicar writes (the harness sees writes)
#        revoked token -> "unknown"; no login record; "Salir" writes nothing;
#                         Publicar, forced by setInputs, writes nothing
#        no token      -> "unknown" (the login page, as before)
#   C  The wiring in app.R (text): the check is the first line of
#      current_user_info, and the token is read once, isolated.
# S3 is an in-memory store local to this test; aws.s3 is never touched.
# Run from the repo root: Rscript tests/test_t148_token_revocado.R
# =============================================================================
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(tibble) })
`%||%` <- function(a, b) if (is.null(a)) b else a
.i18n_dir <- file.path(getwd(), "www", "i18n")
for (f in c("R/i18n.R", "R/tier_registry.R", "R/permisos.R", "R/avisos.R", "R/hd_registro.R", "R/hd_piezas.R",
            "R/monedas.R", "R/hd_columnas.R", "R/hd_table.R", "R/avisos_alertas_module.R", "R/panorama_datos.R",
            "R/panorama_publicar_module.R", "R/apertura_lecturas.R"))
  suppressMessages(source(f))
# Only what this test needs from R/auth.R (it reaches S3 elsewhere).
for (e in parse("R/auth.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]]) %in% c("tok_sesion_vigente", "sesion_token"))
    eval(e, globalenv())
# And from R/sesion_pase.R, what the login observer calls (the credential moment).
for (e in parse("R/sesion_pase.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% c("credencial_momento_de", ".pase_leer_utc"))
    eval(e, globalenv())
format_session_duration <- function(secs) sprintf("%.0f s", secs)

pass <- 0L; fail <- 0L
ok <- function(nombre, cond) {   # an error counts as a failure (the base has no tok_sesion_vigente)
  if (isTRUE(tryCatch(cond, error = function(e) FALSE))) { pass <<- pass + 1L; cat("  ok  ", nombre, "\n") }
  else { fail <<- fail + 1L; cat("  FALLA", nombre, "\n") }
}

CID <- "acme"; Sys.setenv(CLIENT_ID = CID)
NIV <- niveles_cliente(); TI <- nivel_ti()
.mem <- new.env()
.s3_read_with <- function(key, client_id = NULL) .mem[[paste0(client_id, "/", key)]]
.s3_leer_para_escribir <- function(key, client_id) .mem[[paste0(client_id, "/", key)]]
.s3_existe <- function(key, client_id) !is.null(.mem[[paste0(client_id, "/", key)]])
.s3_write <- function(obj, key, client_id = NULL) assign(paste0(client_id, "/", key), obj, envir = .mem)
leer_tabla_para_escribir <- function(key, client_id, schema) .mem[[paste0(client_id, "/", key)]] %||% schema()
if (!exists("S3_KEYS")) S3_KEYS <- list(tiers_config = "tiers_config.rds")
auth_load_usuarios <- function(client_id = NULL) data.frame(
  username = "ana", display_name = "Ana", tier = TI, permisos = "{}", deleted = FALSE, activo = TRUE,
  stringsAsFactors = FALSE)
auth_check_credentials <- function() function(user, password) list(result = FALSE)
registro <- list()
log_action <- function(user, module, action, ...) {
  registro[[length(registro) + 1L]] <<- list(user = user, action = action); invisible(NULL)
}
acciones <- function() vapply(registro, `[[`, "", "action")

tok <- shinymanager:::.tok

# ── A. tok_sesion_vigente() ──────────────────────────────────────────────────
cat("== A. tok_sesion_vigente() sobre el registro real de shinymanager ==\n")
ok("A0 el registro de esta versión trae is_valid_server() (shinymanager 1.0.410)",
   is.function(tok$is_valid_server) && is.function(tok$remove) && is.function(tok$add))
tok$add("t148-a", list(user = "ana", tier = TI, client_id = CID))
ok("A1 token vivo: TRUE", tok_sesion_vigente("t148-a"))
ok("A2 se puede preguntar otra vez (no gasta el token)", tok_sesion_vigente("t148-a") && tok_sesion_vigente("t148-a"))
tok$remove("t148-a")
ok("A3 tras .tok$remove (lo que hace «Salir»): FALSE", !tok_sesion_vigente("t148-a"))
ok("A4 la fila del usuario sigue en el registro (por eso res_auth la llenaba)", identical(tok$get("t148-a")$user, "ana"))
ok("A5 vacío, NA, NULL, dos tokens o un número: FALSE",
   !tok_sesion_vigente("") && !tok_sesion_vigente(NA_character_) && !tok_sesion_vigente(NULL) &&
   !tok_sesion_vigente(c("t148-a", "t148-a")) && !tok_sesion_vigente(5))
roto <- list(is_valid_server = function(token) stop("registro roto"))
ok("A6 un registro que falla: FALSE (falla cerrado)", !tok_sesion_vigente("t148-a", registro = roto))
ok("A7 un registro sin el método: FALSE", !tok_sesion_vigente("t148-a", registro = list()))
url <- function(q) list(clientData = list(url_search = q))
ok("A8 sesion_token(): el token sin comillas, con o sin otros parámetros",
   identical(sesion_token(url('?token="abc"&language="es"')), "abc") && identical(sesion_token(url("?token=abc")), "abc"))
ok("A9 sesion_token(): sin token, sin url_search o con una sesión rota: \"\"",
   identical(sesion_token(url("?mocksearch=1")), "") && identical(sesion_token(url(NULL)), "") &&
   identical(sesion_token(NULL), "") && identical(sesion_token(list(clientData = 5)), ""))

# ── B. The real server code from app.R ──────────────────────────────────────
cat("== B. el server real de app.R (por parse) en testServer ==\n")
srv <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("server")),
              parse("app.R", keep.source = FALSE, encoding = "UTF-8"))
ok("B0 app.R define server <- function(input, output, session)", length(srv) == 1L)
cuerpo <- as.list(srv[[1]][[3]][[3]])[-1]
nombre_de <- function(e) if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]])) as.character(e[[2]]) else ""
texto_de  <- function(e) paste(deparse(e, width.cutoff = 500L), collapse = "\n")
NECESARIOS <- c("res_auth", "current_user_info", "login_logged", "logout_logged", ".log_logout_once",
                "permisos_version", "usuario_sesion")
OPCIONALES <- c(".t148_token_inicio", ".usuario_desconocido",   # T148 (absent in the base)
                # T188: where usuario_sesion() takes its permission sources from
                ".permisos_cfg_rv", ".permisos_ov_rv", ".permisos_leer", ".permisos_fuentes",
                ".permisos_obs", ".permisos_releer_obs")
es_login  <- function(e) is.call(e) && identical(e[[1]], as.name("observe")) && grepl("login_logged(TRUE)", texto_de(e), fixed = TRUE)
es_salir  <- function(e) is.call(e) && identical(e[[1]], as.name("observeEvent")) && startsWith(texto_de(e), "observeEvent(input$btn_logout")
elegidos  <- Filter(function(e) nombre_de(e) %in% c(NECESARIOS, OPCIONALES) || es_login(e) || es_salir(e), cuerpo)
hallados  <- vapply(elegidos, nombre_de, "")
ok("B1 cada pieza necesaria está una sola vez en server()",
   all(vapply(NECESARIOS, function(n) sum(hallados == n) == 1L, TRUE)) &&
   sum(vapply(elegidos, es_login, TRUE)) == 1L && sum(vapply(elegidos, es_salir, TRUE)) == 1L)

servidor <- function(input, output, session) {
  .t_session <- proc.time(); .sn <- 1L
  tier_efectivo       <- reactive(current_user_info()$tier)
  jump_client_id      <- reactiveVal(NULL)
  home_client_id      <- function() CID
  effective_client_id <- function() CID
  for (st in elegidos) eval(st)            # in this function's environment, in app.R's order
  shared <- list(effective_client_id = effective_client_id, home_client_id = home_client_id,
                 current_user = function() current_user_info()$user, usuario = usuario_sesion,
                 current_user_info = current_user_info)
  panoramaPublicarServer("pub", shared)
}
# A session whose URL carries `url_search`, as the browser's would.
sesion_con <- function(url_search) {
  s <- shiny::MockShinySession$new()
  s$clientData <- list(url_search = url_search, url_hostname = "127.0.0.1", url_pathname = "/",
                       url_protocol = "http:", url_port = 1234, pixelratio = 1)
  s
}
correr <- function(url_search, guion) {
  rm(list = ls(.mem), envir = .mem); registro <<- list()
  caja <- new.env()   # expr assigns in testServer's own mask, not here
  suppressWarnings(suppressMessages(testServer(servidor, session = sesion_con(url_search), {
    session$flushReact()
    g <- guion; environment(g) <- environment()   # sees the server's objects
    caja$out <- g(session)
  })))
  caja$out
}
publicar <- function(session) {
  session$setInputs(`pub-titulo` = "Hola", `pub-mensaje` = "", `pub-vence` = Sys.Date() + 3, `pub-enlace` = "")
  session$setInputs(`pub-publicar` = 1)
}
escrito <- function() !is.null(.mem[[paste0(CID, "/", .AVISOS_KEY)]])

# Live token: the harness does see the account and its writes.
tok$add("t148-viva", list(user = "ana", name = "Ana", tier = TI, client_id = CID))
v <- correr('?token="t148-viva"&language="es"', function(session) {
  r <- list(user = current_user_info()$user, puede = puede(usuario_sesion(), "can_publish_panorama"),
            login = "login" %in% acciones())
  publicar(session); r$escribe <- escrito()
  session$setInputs(btn_logout = 1); r$logout <- "logout" %in% acciones()
  r
})
ok("B2 token vivo: current_user_info() es la cuenta", identical(v$user, "ana"))
ok("B3 token vivo: su login queda registrado", isTRUE(v$login))
ok("B4 token vivo: tiene can_publish_panorama y Publicar escribe (el arnés ve escrituras)", isTRUE(v$puede) && isTRUE(v$escribe))
ok("B5 token vivo: «Salir» registra su logout", isTRUE(v$logout))

# Revoked token: what "Salir" leaves behind, and the copied link comes in.
tok$add("t148-muerta", list(user = "ana", name = "Ana", tier = TI, client_id = CID))
tok$remove("t148-muerta")
m <- correr('?token="t148-muerta"&language="es"', function(session) {
  r <- list(user = current_user_info()$user, tier = current_user_info()$tier,
            puede = puede(usuario_sesion(), "can_publish_panorama"), login = "login" %in% acciones())
  publicar(session); r$escribe <- escrito()
  session$setInputs(btn_logout = 1); r$registros <- length(registro)
  r
})
ok("B6 token revocado: current_user_info() es «unknown», sin nivel", identical(m$user, "unknown") && identical(m$tier, ""))
ok("B7 token revocado: ningún «Inicio de sesión» en Actividad", identical(m$login, FALSE))
ok("B8 token revocado: sin can_publish_panorama", identical(m$puede, FALSE))
ok("B9 token revocado: Publicar forzado con setInputs no escribe nada", identical(m$escribe, FALSE))
ok("B10 token revocado: «Salir» no escribe nada (0 registros en toda la sesión)", identical(m$registros, 0L))

n <- correr("", function(session) list(user = current_user_info()$user, registros = length(registro)))
ok("B11 sin token (la página de login): «unknown» y nada escrito", identical(n$user, "unknown") && identical(n$registros, 0L))
tok$remove("t148-viva")

# ── C. The wiring in app.R ───────────────────────────────────────────────────
cat("== C. el cableado en app.R ==\n")
cui <- Filter(function(e) nombre_de(e) == "current_user_info", cuerpo)[[1]]
primera <- texto_de(as.list(cui[[3]][[2]])[[2]])
ok("C1 la primera línea de current_user_info() pregunta tok_sesion_vigente(.t148_token_inicio)",
   grepl("tok_sesion_vigente(.t148_token_inicio)", primera, fixed = TRUE) && grepl("^if \\(!", primera))
ini <- Filter(function(e) nombre_de(e) == ".t148_token_inicio", cuerpo)
ok("C2 el token se lee una vez, aislado (isolate(sesion_token(session)))",
   length(ini) == 1L && identical(texto_de(ini[[1]][[3]]), "isolate(sesion_token(session))"))
ok("C3 res_auth solo se lee dentro de current_user_info()",
   all(vapply(Filter(function(e) nombre_de(e) != "current_user_info", cuerpo),
              function(e) !grepl("res_auth$", texto_de(e), fixed = TRUE) ||
                grepl("res_auth$login_at", texto_de(e), fixed = TRUE), TRUE)))

cat(sprintf("\n=== %d passed, %d failed ===\n", pass, fail))
if (fail > 0L) quit(status = 1L)
