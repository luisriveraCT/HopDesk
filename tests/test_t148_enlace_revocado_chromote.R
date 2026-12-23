# =============================================================================
# tests/test_t148_enlace_revocado_chromote.R
# T148 (2026-12-04): the copied link of a session that already pressed
# "Salir", in a real browser against the REAL app (tests/helpers/
# arranque_app.R: the dev bucket, every S3 write a no-op).
#
#   1. Tab 1 signs in as the client test user and waits for the app; its
#      websocket messages are recorded (the control: the harness does see the
#      account's identity -- the navbar badge with its display name, T185d --
#      and its companies' tables there). Since T185 the login no longer
#      reaches a session that does not open Actividad, which this user cannot.
#      T185D_MUTANTE=1 looks for a name that is never sent: the control fails.
#   2. Tab 1 presses "Salir" (shinymanager's .tok$remove): it falls to the
#      login, its URL without the token.
#   3. Tab 2 opens the link tab 1 had (token now revoked), recording every
#      message the server sends.
#   Tab 2 must stay on the login, and its messages must carry nothing of the
#   account: not its login nor its badge and display name, not its
#   companies' tables (ph-tbl_<ap|ar>_<co>),
#   not one of its companies' keys. On e2c0fc25 (before T148) they all
#   arrive under the login screen -- the paso 0 measured ~20 KB of them.
#
# Credentials come from the environment (.Renviron.local), never the repo;
# the password is never printed:
#   HOPDESK_TEST_CLIENTE_USER / HOPDESK_TEST_CLIENTE_PASS  a Networks client user
# Without them the test SKIPS with exit status 2: a skip is never a pass.
#
# Run from project root:  Rscript tests/test_t148_enlace_revocado_chromote.R
# ARR_RAIZ=<checkout> runs it against that checkout's app.R (e2c0fc25 must fail).
# =============================================================================
cat("=== test_t148_enlace_revocado_chromote ===\n\n")
source("tests/helpers/credenciales_prueba.R"); credenciales_prueba()   # .Renviron.local + usuarios de prueba (PENDIENTES 436)
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
u <- c(user = Sys.getenv("HOPDESK_TEST_CLIENTE_USER"), pass = Sys.getenv("HOPDESK_TEST_CLIENTE_PASS"))
if (!all(nzchar(u))) {
  cat("SKIP: faltan HOPDESK_TEST_CLIENTE_USER / HOPDESK_TEST_CLIENTE_PASS en .Renviron.local.\n",
      "    Esta prueba NO paso: no se corrio.\n")
  quit(status = 2L)
}

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}
source("tests/helpers/live_app_harness.R")
repo <- normalizePath(".", winslash = "/")
raiz <- Sys.getenv("ARR_RAIZ", repo)
PORT <- 39148L
app <- NULL; b1 <- NULL; b2 <- NULL
on.exit({ for (x in list(b1, b2)) try(if (!is.null(x)) x$close(), silent = TRUE); stop_bg_app(app) }, add = TRUE)

ev <- function(b, js) {
  r <- b$Runtime$evaluate(js, returnByValue = TRUE)
  if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
# Every websocket message the page receives, kept in window.__frames from
# before the page's own scripts run (a new document gets it again).
GRABA_JS <- "(function(){ window.__frames = []; var W = window.WebSocket;
  window.WebSocket = function(a, b){ var s = b === undefined ? new W(a) : new W(a, b);
    s.addEventListener('message', function(e){ window.__frames.push(typeof e.data === 'string' ? e.data : '[binario]'); });
    return s; };
  window.WebSocket.prototype = W.prototype; ['CONNECTING','OPEN','CLOSING','CLOSED'].forEach(function(k){ window.WebSocket[k] = W[k]; }); })();"
pestana <- function() {
  b <- new_chromote_session()
  invisible(b$Emulation$setDeviceMetricsOverride(width = 1293L, height = 632L, deviceScaleFactor = 1, mobile = FALSE))
  invisible(b$Page$addScriptToEvaluateOnNewDocument(source = GRABA_JS))
  b
}
frames <- function(b) unlist(ev(b, "window.__frames || []"))
# The page is settled once the server has said "idle" and nothing new has
# come for `quieto_s` (the login gate alone runs the whole server: minutes).
# A frame's shape: its top-level keys, and for values/custom/inputMessages
# the names inside ("values:navbar_user_badge"). Used to tell the periodic
# frames from the ones that carry something.
forma_de <- function(f) {
  j <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(j)) return("[no JSON]")
  partes <- unlist(lapply(names(j), function(k) {
    v <- j[[k]]
    if (k %in% c("values", "custom", "errors") && is.list(v)) {
      if (!length(v)) return(paste0(k, ":{}"))
      return(paste0(k, ":", names(v)))
    }
    if (k == "inputMessages" && is.list(v)) {
      if (!length(v)) return("inputMessages:[]")
      return(paste0("inputMessages:", vapply(v, function(m) m$id %||% "?", "")))
    }
    if (k == "busy") return(paste0("busy:", v))
    k
  }))
  paste(sort(partes), collapse = " ")
}
# The periodic frames (measured 2026-12-23, T148_FORMAS=1): a pair
# {"busy":"busy"} / {"busy":"idle"}, Shiny's bracket around a server flush
# that sends nothing. server() runs whole even on the sign-in page, so its
# own timers (observers with invalidateLater: the requisitions version every
# 5 s, the sync bus) keep producing that pair on a page that sits still --
# on the dead link's sign-in page about one pair every 10-30 s. That is why
# the quiet below (20-30 s with no new frame) was never reached and each
# asentada() ran to its 300 s: the test took 630 s and the runner's 600 s cut
# it as "hung". They are told apart by their TYPE, never by time; an empty
# values message (the same kind of empty flush) counts as one too. Any frame
# with content -- values, custom messages, recalculating, errors -- still
# restarts the quiet.
es_periodico <- function(f) {
  fo <- forma_de(f)
  fo %in% c("busy:busy", "busy:idle", "errors:{} inputMessages:[] values:{}")
}
asentada <- function(b, max_s = 300, quieto_s = 25) {
  t0 <- Sys.time(); n <- -1L; t_ult <- Sys.time()
  repeat {
    fr <- tryCatch(frames(b), error = function(e) character(0))
    k <- sum(!vapply(fr, es_periodico, logical(1)))
    if (k != n) { n <- k; t_ult <- Sys.time() }
    idle <- any(grepl('"busy":"idle"', fr, fixed = TRUE))
    if ((idle && as.numeric(Sys.time() - t_ult, units = "secs") >= quieto_s) ||
        as.numeric(Sys.time() - t0, units = "secs") >= max_s) break
    Sys.sleep(1)
  }
  per <- fr[vapply(fr, es_periodico, logical(1))]
  cat(sprintf("    asentada: %.0f s; %d mensajes, %d periódicos (%s); idle: %s\n",
              as.numeric(Sys.time() - t0, units = "secs"), length(fr), length(per),
              paste(names(table(vapply(per, forma_de, ""))), collapse = ", "), idle))
  if (nzchar(Sys.getenv("T148_FORMAS"))) {
    tb <- sort(table(vapply(fr, forma_de, "")), decreasing = TRUE)
    for (i in seq_along(tb)) cat(sprintf("      %3d × %s\n", tb[[i]], substr(names(tb)[i], 1, 160)))
  }
  idle
}
ids_de <- function(fr) unique(unlist(lapply(fr, function(f) {
  j <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(j)) return(NULL)
  c(names(j$values), names(j$custom), vapply(j$inputMessages %||% list(), function(m) m$id %||% "", ""))
})))
login_visible <- function(b) isTRUE(tryCatch(ev(b,
  "!!document.getElementById('auth-user_id') && document.getElementById('auth-user_id').offsetParent !== null"),
  error = function(e) FALSE))

cat("== la app real (", raiz, ", dev, escrituras anuladas)\n")
app <- start_bg_app(sprintf('Sys.setenv(ARR_MODO = "normal", ARR_RAIZ = "%s"); setwd("%s"); source("tests/helpers/arranque_app.R")$value',
                            raiz, repo), PORT, timeout_s = 300)
URL <- sprintf("http://127.0.0.1:%d/", PORT)

# ── 1. Tab 1 signs in ─────────────────────────────────────────────────────────
b1 <- pestana(); invisible(b1$Page$navigate(URL, wait_ = FALSE))
poll_until(function() isTRUE(tryCatch(ev(b1, "!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 120)
asentada(b1, max_s = 300, quieto_s = 10)
ev(b1, sprintf("(function(){ var u = document.getElementById('auth-user_id'), p = document.getElementById('auth-user_pwd');
   u.value = %s; p.value = %s; $(u).trigger('change'); $(p).trigger('change'); return true; })()",
   jsonlite::toJSON(u[["user"]], auto_unbox = TRUE), jsonlite::toJSON(u[["pass"]], auto_unbox = TRUE)))
Sys.sleep(0.6); ev(b1, "document.getElementById('auth-go_auth').click(); true")
dentro <- poll_until(function() isTRUE(tryCatch(ev(b1,
  "(function(){ var f = document.getElementById('auth-user_id'); return (!f || f.offsetParent === null) && !!document.querySelector('.nav-link[data-value]'); })()"),
  error = function(e) FALSE)), timeout_s = 300, interval_s = 1)
ok("1. la pestaña 1 entra con el usuario de cliente", isTRUE(dentro))
asentada(b1, max_s = 300, quieto_s = 20)
enlace <- ev(b1, "location.href")
ok("1. su URL lleva el token (keep_token)", grepl("token=", enlace, fixed = TRUE))
# T185d: the account's identity the live session receives. Its login used to
# travel in Actividad's rows (the whole client's log, sent at the opening
# even to a user who cannot open Usuarios); since T185 they are sent only
# once that table is seen, and this client user has no Usuarios at all. What
# still reaches the live session is the navbar badge (navbar_user_badge) with
# the account's display name: read from tab 1's page, never printed, it is the
# control's mark (step 1) and what the revoked link must not get (step 3).
# T185D_MUTANTE=1 looks for a name that is never sent: the control must fail.
nombre <- tryCatch(ev(b1, "(function(){ var s = document.querySelector('#navbar_user_badge > span > span');
  return s ? s.textContent.trim() : ''; })()"), error = function(e) "")
if (identical(Sys.getenv("T185D_MUTANTE"), "1")) nombre <- paste0(nombre, " (T185D: nunca se manda)")
nombre_html <- as.character(htmltools::htmlEscape(nombre))
# The badge's HTML each message carries (renderUI: values$navbar_user_badge$html).
insignia_de <- function(fr) unlist(lapply(fr, function(f) {
  if (!grepl("navbar_user_badge", f, fixed = TRUE)) return(NULL)
  h <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE)$values$navbar_user_badge$html, error = function(e) NULL)
  if (is.character(h)) h else NULL
}))
lleva_nombre <- function(fr) nzchar(nombre) &&
  (any(grepl(nombre, fr, fixed = TRUE)) || any(grepl(nombre_html, fr, fixed = TRUE)))
viva <- frames(b1); ids_viva <- ids_de(viva)
empresas <- unique(sub("^ph-tbl_a[pr]_(.+)-excel$", "\\1", grep("^ph-tbl_a[pr]_.+-excel$", ids_viva, value = TRUE)))
ok("1. control: la sesión viva sí recibe la insignia del menú con el nombre para mostrar de la cuenta",
   nzchar(nombre) && any(grepl(nombre_html, insignia_de(viva), fixed = TRUE)))
ok("1. control: la sesión viva sí recibe las tablas de sus empresas (ph-tbl_*-excel)", length(empresas) > 0L)
cat("    empresas de la cuenta (llaves):", length(empresas), "\n")

# ── 2. "Salir" ────────────────────────────────────────────────────────────────
ev(b1, "Shiny.setInputValue('btn_logout', Math.random(), {priority: 'event'}); true")
cayo <- poll_until(function() login_visible(b1), timeout_s = 120)
ok("2. «Salir»: la pestaña 1 cae al login y su URL ya no lleva el token",
   isTRUE(cayo) && !grepl("token=", ev(b1, "location.href"), fixed = TRUE))
b1$close(); b1 <- NULL
Sys.sleep(3)

# ── 3. The copied link, token revoked ─────────────────────────────────────────
b2 <- pestana(); invisible(b2$Page$navigate(enlace, wait_ = FALSE))
poll_until(function() isTRUE(tryCatch(ev(b2, "!!document.getElementById('auth-user_id')"), error = function(e) FALSE)), timeout_s = 120)
idle2 <- asentada(b2, max_s = 300, quieto_s = 30)
muerto <- frames(b2); ids_muerto <- ids_de(muerto)
cat("    enlace muerto:", length(muerto), "mensajes,", sum(nchar(muerto, "bytes")), "bytes; idle:", idle2, "\n")
ok("3. el enlace copiado muestra el login y se queda ahí", login_visible(b2))
ok("3. el servidor terminó de hablar (idle) antes de medir", isTRUE(idle2))
ok("3. ningún mensaje lleva el login de la cuenta", !any(grepl(u[["user"]], muerto, fixed = TRUE)))
ok("3. ni la insignia del menú ni el nombre para mostrar de la cuenta llegan",
   nzchar(nombre) && !length(insignia_de(muerto)) && !lleva_nombre(muerto))
tablas <- grep("^ph-tbl_a[pr]_.+-excel$", ids_muerto, value = TRUE)
ok("3. ninguna tabla de sus empresas (ph-tbl_*-excel) llega", length(tablas) == 0L)
if (length(tablas)) cat("    llegaron:", length(tablas), "\n")
ok("3. ninguna llave de sus empresas aparece en los mensajes",
   length(empresas) > 0L && !any(vapply(empresas, function(e) any(grepl(e, muerto, fixed = TRUE)), TRUE)))
b2$close(); b2 <- NULL

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
