# =============================================================================
# tests/test_t133_sesiones_chromote.R
# T133 (2026-12-03): a password change closes the sessions opened before it,
# seen in a real browser (chromote), two accounts and several tabs at once.
#
#   - an admin changes ANOTHER account's password: every open session of that
#     account falls back to the login form; the admin's do not;
#   - the old token (a copied link) no longer gets in -- and the server session
#     shinymanager still starts for it is closed too (see the note at it);
#   - a fresh login after the change stays in, even when the signal comes again;
#   - an account changes its OWN password: that session stays (it renewed its
#     login moment in shinymanager's token registry), a refresh of it too, and
#     its other session falls;
#   - each closed session leaves one sesion_cerrada_contrasena row.
#
# Not the full app.R (live_app_harness.R's header says why): a small
# shinymanager app that sources the REAL R/auth.R (auth_check_credentials ->
# login_at, .normalize_credentials, the credentials cache, sesion_vieja,
# sesion_debe_cerrarse, .tok_renovar_login) and embeds the T133 block of the
# REAL app.R, extracted verbatim, so this test breaks when either drifts.
# What is stubbed: where the accounts are read from (an in-memory table
# instead of usuarios.rds), the emergency lock (empty), tr() and log_action()
# (a line in a file). The admin's two buttons do what Usuarios does after a
# good save (tiers_module.R): write password_changed_at, auth_save_usuarios'
# cache invalidation + usuarios_db signal and, only for one's own password,
# shared$sesion_renovar_login(cambio_en).
# =============================================================================
cat("=== test_t133_sesiones_chromote ===\n\n")

.pass <- 0L; .fail <- 0L; .skip <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) {
    cat(" PASS:", label, "\n"); .pass <<- .pass + 1L
  } else {
    cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L
  }
}

.deps_ok <- all(vapply(
  c("chromote", "callr", "curl", "jsonlite", "shiny", "shinymanager", "shinyjs", "scrypt"),
  requireNamespace, logical(1), quietly = TRUE
))
.chrome_ok <- .deps_ok && !inherits(tryCatch(chromote::find_chrome(), error = function(e) e), "error")

if (!.chrome_ok) {
  cat(" SKIP: chromote/Chrome not available -- the T133 browser check did not run.\n")
  .skip <- 1L
  cat("\n=== results:", .pass, "passed,", .fail, "failed,", .skip, "skipped ===\n")
  invisible(NULL)
} else {

source("tests/helpers/live_app_harness.R")

# ── The real T133 block of app.R, verbatim ────────────────────────────────────
app_txt <- readLines("app.R", warn = FALSE, encoding = "UTF-8")
ini <- grep("^\\s*# ── T133: sessions opened before the account's last password change", app_txt)
fin <- grep("^\\s*# ── First-login password change gate", app_txt)
fin <- fin[fin > (ini[1] %||% Inf)][1] - 1L
ok("app.R has the T133 block, once, before the first-login gate", length(ini) == 1L && !is.na(fin))
bloque <- paste(app_txt[ini[1]:fin], collapse = "\n")
ok("the block has the observer, the renewal and the logout path",
   grepl("sesion_debe_cerrarse(", bloque, fixed = TRUE) &&
   grepl(".t133_renovar_login <- function", bloque, fixed = TRUE) &&
   grepl(".shinymanager_logout", bloque, fixed = TRUE))

LOGF <- tempfile(fileext = ".log")
FILAS_CRUDAS <- character(0)
file.create(LOGF)

app_code <- '
library(shiny)
library(shinymanager)
library(shinyjs)
`%||%` <- function(a, b) if (is.null(a)) b else a

# T166b: the shared deployment, as in prod, set here: the .Renviron of the
# runner must not decide which sign-in path this test takes. tier_registry.R is
# real (a client folder drops staff tiers when it is read).
Sys.setenv(CLIENT_ID = "hd-admin")
REPO <- "__REPO__"   # once: pegar() pastes each mark exactly once
sys.source(file.path(REPO, "R", "tier_registry.R"), envir = globalenv())
sys.source(file.path(REPO, "R", "auth.R"), envir = globalenv())

# Stubs: only where the accounts come from and what auth.R calls around them.
# In globalenv, where auth.R lives: shinyAppFile() evaluates this file in its
# own environment, which the real functions never look into.
evalq({
nivel_es_ti <- function(tier) identical(tier, "admin_ti")
tr <- function(clave, ...) clave
read_emergency_lock <- function() data.frame(username = character(0))
LOGF <- "__LOGF__"
log_action <- function(user, module, action, description = "", target_id = "", client_id = NA,
                       viewer_home_client_id = NA, ...) {
  dom <- shiny::getDefaultReactiveDomain()
  cat(paste(action, user, client_id, viewer_home_client_id, sep = "|"),
      " @", format(Sys.time(), "%H:%M:%OS3"), " s=", substr(if (is.null(dom)) "-" else dom$token, 1, 8),
      " url=", if (is.null(dom)) "-" else substr(isolate(dom$clientData$url_search) %||% "", 1, 30),
      "\n",
      file = LOGF, append = TRUE, sep = "")
}

CUENTAS <- data.frame(
  username            = c("admin1", "victima"),
  password_hash       = c(hash_password("pw-admin1"), hash_password("pw-victima")),
  tier                = c("admin", "operador"),
  display_name        = c("Admin Uno", "Victima"),
  client_id           = c("networks", "networks"),
  password_changed_at = c(NA_character_, NA_character_),
  stringsAsFactors = FALSE
)
.load_or_init_credentials <- function() .normalize_credentials(CUENTAS, "networks")
# T166b: the shared sign-in reads hd-admin, the user-name index, the client
# registry and the name folder, all through .cred_leer(): served here, no S3.
.cred_leer <- function(key) {
  df <- switch(key,
    "hd-admin/username_index.rds" = data.frame(username = CUENTAS$username, home_folder = "networks",
                                               active = TRUE, stringsAsFactors = FALSE),
    "hd-admin/client_registry.rds" = data.frame(client_id = "networks", status = "active", stringsAsFactors = FALSE),
    "networks/usuarios.rds" = CUENTAS,
    NULL)   # hd-admin/usuarios.rds and the rest: no file (no staff accounts here)
  list(ok = TRUE, df = df)
}

USUARIOS_DB <- reactiveVal(0)   # the T83 signal, one per process as in app.R
ahora_iso <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
guardar_cambio <- function(usuario) {   # what a good save does (auth_save_usuarios)
  cambio_en <- ahora_iso()
  CUENTAS$password_changed_at[tolower(CUENTAS$username) == tolower(usuario)] <<- cambio_en
  auth_invalidate_credentials("networks")   # T166b: per folder, as auth_save_usuarios() does
  USUARIOS_DB(isolate(USUARIOS_DB()) + 1)
  cambio_en
}
}, globalenv())

ui <- shinymanager::secure_app(
  fluidPage(
    shinyjs::useShinyjs(),
    actionButton("btn_otra", "Cambiar la de victima"),
    actionButton("btn_propia", "Cambiar la mia"),
    actionButton("btn_senal", "Solo la senal"),
    textOutput("who")
  ),
  enable_admin = FALSE,
  # The real www/login_guardia.js (start_bg_app serves www/) with the text of
  # its "why was I signed out" notice: the closed tab must say why.
  tags_top = tags$div(
    tags$script(HTML(paste0("window.HD_I18N = ", jsonlite::toJSON(list(
      cuentas.entrar.sesion_cerrada_contrasena = jsonlite::fromJSON(file.path(REPO, "www", "i18n", "es.json"))[["cuentas.entrar.sesion_cerrada_contrasena"]]),
      auto_unbox = TRUE), ";"))),
    tags$script(src = "login_guardia.js"))
)

server <- function(input, output, session) {
  res_auth <- shinymanager::secure_server(
    check_credentials = auth_check_credentials(),
    keep_token = TRUE
  )
  current_user_info <- reactive({
    u <- res_auth$user
    if (is.null(u)) return(NULL)
    list(user = u, client_id = res_auth$client_id %||% "networks")
  })
  output$who <- renderText({
    req(res_auth$user)
    paste0("Dentro: ", res_auth$user, " desde ", res_auth$login_at %||% "?")
  })

__BLOQUE__

  shared <- list(usuarios_db = USUARIOS_DB, sesion_renovar_login = .t133_renovar_login)

  observeEvent(input$btn_otra, { guardar_cambio("victima") })
  observeEvent(input$btn_propia, {
    cambio_en <- guardar_cambio(res_auth$user)
    shared$sesion_renovar_login(cambio_en)
  })
  observeEvent(input$btn_senal, { USUARIOS_DB(USUARIOS_DB() + 1) })
}

shinyApp(ui, server)
'
# Pasted, not sub(): a replacement string would eat the block's backslashes.
pegar <- function(txt, marca, valor) {
  p <- strsplit(txt, marca, fixed = TRUE)[[1]]
  stopifnot(length(p) == 2L)
  paste0(p[1], valor, p[2])
}
app_code <- pegar(app_code, "__REPO__", normalizePath(getwd(), winslash = "/"))
app_code <- pegar(app_code, "__LOGF__", normalizePath(LOGF, winslash = "/"))
app_code <- pegar(app_code, "__BLOQUE__", bloque)

PORT <- 39133L
app <- NULL
ses <- list()
on.exit({
  for (s in ses) try(s$close(), silent = TRUE)
  stop_bg_app(app)
}, add = TRUE)

app <- tryCatch(start_bg_app(app_code, PORT, timeout_s = 60),
                error = function(e) { message("startup error: ", e$message); NULL })
ok("fixture app (real auth.R + real T133 block) started", !is.null(app))

if (!is.null(app)) {
  base_url <- sprintf("http://127.0.0.1:%d/", PORT)
  en_login <- function(s) grepl("Please authenticate", body_text(s) %||% "")
  dentro   <- function(s, u) grepl(paste0("Dentro: ", u, " desde "), body_text(s) %||% "")
  abrir <- function(nombre) { s <- new_chromote_session(); ses[[nombre]] <<- s; s }
  # The notice login_guardia.js puts above the form, by its class.
  avisos_motivo <- function(s) tryCatch(s$Runtime$evaluate(
    "document.querySelectorAll(\".hd-login-motivo\").length")$result$value, error = function(e) NA)
  conectado <- function(s) isTRUE(tryCatch(s$Runtime$evaluate(
    "!!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected() && document.querySelector('#auth-go_auth'))"
  )$result$value, error = function(e) FALSE))
  # A form filled before Shiny is connected loses the click (seen: the login
  # form back with no "incorrect" message). Wait for the connection, and try
  # twice: what is tested is the session check, not the typing.
  entrar <- function(s, u, pw) {
    for (intento in 1:2) {
      s$Page$navigate(base_url, wait_ = TRUE)
      poll_until(function() en_login(s) && conectado(s), timeout_s = 30)
      Sys.sleep(0.5)
      fill_input(s, "#auth-user_id", u)
      fill_input(s, "#auth-user_pwd", pw)
      click_selector(s, "#auth-go_auth")
      if (isTRUE(poll_until(function() dentro(s, u), timeout_s = 20))) return(TRUE)
      message("  [login ", u, " no entró, intento ", intento, "] ",
              gsub("\\s+", " ", substr(body_text(s) %||% "", 1, 300)))
    }
    FALSE
  }
  sigue_dentro <- function(s, u, seg = 4) {   # stays in for `seg` seconds
    t0 <- Sys.time()
    while (as.numeric(Sys.time() - t0, units = "secs") < seg) {
      if (!dentro(s, u)) return(FALSE)
      Sys.sleep(0.5)
    }
    dentro(s, u)
  }
  filas_log <- function() {
    x <- readLines(LOGF, warn = FALSE)
    x <- x[startsWith(x, "sesion_cerrada_contrasena|")]
    FILAS_CRUDAS <<- x   # with time and Shiny session, for the failure message
    sub(" @.*$", "", x)
  }

  sA  <- abrir("A");  ok("admin1 logs in (tab A)",   entrar(sA,  "admin1",  "pw-admin1"))
  sA2 <- abrir("A2"); ok("admin1 logs in (tab A2)",  entrar(sA2, "admin1",  "pw-admin1"))
  sV1 <- abrir("V1"); ok("victima logs in (tab V1)", entrar(sV1, "victima", "pw-victima"))
  sV2 <- abrir("V2"); ok("victima logs in (tab V2)", entrar(sV2, "victima", "pw-victima"))
  url_v1 <- current_url(sV1)
  ok("V1's url carries its token (the copied link)", grepl("token=", url_v1))
  ok("the login moment is in res_auth (auth_check_credentials -> token)",
     grepl("desde [0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9:]{8}Z", body_text(sV1)))
  ok("nothing closed yet", length(filas_log()) == 0L)

  Sys.sleep(1.3)   # the change must be strictly later (second precision)

  # ── 1. The admin changes ANOTHER account's password ─────────────────────────
  click_selector(sA, "#btn_otra")
  ok("victima's tab V1 falls back to the login form",
     poll_until(function() en_login(sV1), timeout_s = 20))
  ok("victima's tab V2 falls back to the login form too",
     poll_until(function() en_login(sV2), timeout_s = 20))
  ok("the admin's tab A stays in", sigue_dentro(sA, "admin1"))
  ok("the admin's other tab A2 stays in", sigue_dentro(sA2, "admin1", 1))
  ok("V1's old token is gone from its url", !grepl("token=", current_url(sV1)))
  ok("notice: V1's login says why (one notice from login_guardia.js)",
     poll_until(function() identical(avisos_motivo(sV1), 1L), timeout_s = 10))
  ok("notice: V2's login says why too", poll_until(function() identical(avisos_motivo(sV2), 1L), timeout_s = 10))
  ok("notice: a reload of V2's login no longer shows it (read once)", {
    sV2$Page$reload(wait_ = TRUE)
    poll_until(function() en_login(sV2), timeout_s = 20) && { Sys.sleep(1.5); identical(avisos_motivo(sV2), 0L) }
  })

  sV3 <- abrir("V3")
  ok("the copied link (old token) in a new tab asks for the login", {
    sV3$Page$navigate(url_v1, wait_ = TRUE)
    poll_until(function() en_login(sV3), timeout_s = 20) && !dentro(sV3, "victima")
  })
  # shinymanager 1.0.410: .tok$remove() drops the token from `tokens` but not
  # from `tokens_user`, and secure_server() fills res_auth from .tok$get()
  # without asking whether the token is still valid. So the dead link shows
  # the login form AND starts a server session as victima; the start-up check
  # of T133 finds it old, logs it and closes it. Three rows, the third one
  # from V1's dead token, a moment later.
  ok("three rows sesion_cerrada_contrasena, all victima, with client_id and viewer_home: V1, V2 and the dead link",
     {
       poll_until(function() length(filas_log()) >= 3L, timeout_s = 15)
       Sys.sleep(1)
       f <- filas_log()
       tok_v1 <- sub("^.*token=%22([0-9a-f]{20}).*$", "\\1", url_v1)
       r <- identical(f, rep("sesion_cerrada_contrasena|victima|networks|networks", 3)) &&
            sum(grepl(tok_v1, FILAS_CRUDAS, fixed = TRUE)) == 2L
       if (!r) message("  filas: ", paste(FILAS_CRUDAS, collapse = " ; "))
       r
     })
  # That server session sits behind the LOGIN page, which loads no shinyjs
  # (neither does app.R's secure_app page), so the logout runjs does nothing
  # there: the session shows nothing and lives until the tab closes. Pinned
  # here as it is (reported to the Integrador with the shinymanager finding):
  # only the login form, and the flag keeps it to one row.
  ok("the dead link's tab shows only the login form (no app)",
     en_login(sV3) && !dentro(sV3, "victima") && !grepl("Cambiar la", body_text(sV3) %||% ""))
  click_selector(sA, "#btn_senal")
  Sys.sleep(3)
  ok("with the signal again, the dead link's session logs no second row",
     length(filas_log()) == 3L)

  # ── 2. A login after the change stays in ────────────────────────────────────
  ok("victima logs in again (new password moment is before this login)",
     entrar(sV1, "victima", "pw-victima"))
  click_selector(sA, "#btn_senal")
  ok("with the signal again, the new session stays in", sigue_dentro(sV1, "victima"))

  Sys.sleep(1.3)

  # ── 3. admin1 changes ITS OWN password from tab A ───────────────────────────
  click_selector(sA, "#btn_propia")
  ok("admin1's other tab A2 falls back to the login form",
     poll_until(function() en_login(sA2), timeout_s = 20))
  ok("notice: A2's login says why (one notice)", poll_until(function() identical(avisos_motivo(sA2), 1L), timeout_s = 10))
  ok("tab A, the one that changed it, stays in", sigue_dentro(sA, "admin1"))
  ok("a refresh of tab A (same token) stays in: the renewed login_at is in the token", {
    sA$Page$reload(wait_ = TRUE)
    poll_until(function() dentro(sA, "admin1"), timeout_s = 30) && sigue_dentro(sA, "admin1", 3)
  })
  ok("victima's new session was not touched by admin1's change", dentro(sV1, "victima"))
  ok("four rows in all: victima three times, admin1 once (tab A2)", {
    f <- filas_log()
    r <- length(f) == 4L && sum(f == "sesion_cerrada_contrasena|admin1|networks|networks") == 1L
    if (!r) message("  filas: ", paste(FILAS_CRUDAS, collapse = " ; "))
    r
  })
}

cat("\n=== results:", .pass, "passed,", .fail, "failed,", .skip, "skipped ===\n")
if (.fail > 0) stop("Tests FAILED.")
invisible(NULL)
}
