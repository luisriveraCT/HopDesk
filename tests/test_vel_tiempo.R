# =============================================================================
# tests/test_vel_tiempo.R  (VEL-TIEMPO)
# How long each real opening took, measured by the browser
# (www/hd_diagnostico.js, section T) and written by R/diagnostico_cliente.R as
# ONE [TIEMPO] line per session.
#   T  the final event: one line, every field, seconds with 1 decimal
#   C  closing first: the last progress, once, "nunca" + cierre=si; a session
#      that never sent times (the sign-in page) writes nothing
#   U  one line per session, whatever the browser repeats; the cap of events
#   V  bounds: numbers out of [0, 3600] s / non numbers -> "-", unknown words
#      dropped, a malformed event -> nothing, no error
#   P  proceso_nuevo: the first REAL app session of the process (not the
#      sign-in session before it), and proceso=<s>
#   H  PERF18: oculta_s, vuelta, soltada in the line (nunca: hidden, not back;
#      "-" from a browser before PERF18); the opening ends with the data
#   N  only numbers and known words in the line (no user data)
#   A  app.R: the 2 lines (sign-in page and app page)
#   X  VEL-CONEXION: conexion= (app page start -> Shiny connected), R and node
#   J  the browser side with node (tests/helpers/vel_tiempo_node.js); the
#      250 ms poll stops once the line goes or at 5 min
# Run from project root:  Rscript tests/test_vel_tiempo.R
# =============================================================================
cat("=== test_vel_tiempo ===\n\n")
suppressPackageStartupMessages(library(shiny))
source("R/diagnostico_cliente.R")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

# One session in a testServer with a collector; its end runs onSessionEnded.
correr <- function(pasos, cid = "networks", sn = 6L) {
  lineas <- character()
  srv <- function(input, output, session)
    diagnostico_cliente_server(input, session, sesion_n = sn, cliente = function() cid,
                               escribir = function(l) lineas <<- c(lineas, l))
  shiny::testServer(srv, { session$flushReact(); pasos(session) })
  lineas
}
ev <- function(fase = "final", ...) {
  base <- list(tipo = "tiempo", fase = fase, desde = "clic", entrada = 2.1, escribir = 6, recarga = 14.2, app = 41,
               datos = 97.3, quieta = 118.4, kb_datos = 2310, kb_quieta = 2950, total = 123.5, motivo = "quitar", oculta = FALSE)
  x <- list(...)
  for (k in names(x)) base[k] <- list(x[[k]])
  base
}
manda <- function(s, e) s$setInputs(hd_diag = e)
UTC_RE <- "utc=[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}\\.[0-9]{3}Z"
LINEA <- "^\\[TIEMPO\\] utc=[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}\\.[0-9]{3}Z entrada=(-|[0-9.]+s) escribir=(-|[0-9.]+s) recarga=(-|[0-9.]+s) app=(-|[0-9.]+s) datos=(nunca|[0-9.]+s) quieta=(nunca|[0-9.]+s) kb_datos=(-|[0-9]+) kb_quieta=(-|[0-9]+) total=(-|[0-9.]+s) desde=(clic|pagina) proceso_nuevo=(si|no) proceso=[0-9]+s motivo=(quitar|tope|error|-) oculta=(si|no|-) oculta_s=(-|[0-9.]+s) vuelta=(-|nunca|[0-9.]+s) soltada=(cuadros|directa|tope|error|-) conexion=(-|[0-9.]+s) s=(-|[0-9]+) cid=(-|[a-z0-9-]+)( cierre=si)?$"

.diag_proceso$primera <- NULL
# ── T ───────────────────────────────────────────────────────────────────────
l <- correr(function(s) manda(s, ev()))
ok("T1 the final event: one [TIEMPO] line", length(l) == 1L && startsWith(l, "[TIEMPO] "))
ok("T2 ... with every field, seconds with 1 decimal, s= and cid=",
   grepl("entrada=2.1s escribir=6.0s recarga=14.2s app=41.0s datos=97.3s quieta=118.4s kb_datos=2310 kb_quieta=2950 total=123.5s desde=clic", l, fixed = TRUE) &&
     grepl("motivo=quitar oculta=no oculta_s=- vuelta=- soltada=- conexion=- s=6 cid=", l, fixed = TRUE))
ok("T3 ... and nothing else in it (N1: only numbers and known words)", grepl(LINEA, l))

# PERF14: the line's own time, right after the tag, in UTC (this laptop is
# UTC-6: a local time would be 6 h off) and with milliseconds.
utc_de <- function(x) as.numeric(as.POSIXct(sub("^\\[[A-Z]+\\] utc=([^ ]+)Z .*$", "\\1", x), tz = "UTC",
                                            format = "%Y-%m-%dT%H:%M:%OS"))
antes <- as.numeric(Sys.time()); l5 <- correr(function(s) manda(s, ev())); despues <- as.numeric(Sys.time())
ok("T5 utc= right after the tag: the moment R wrote the line, in UTC (between before and after, 1 ms margin)",
   length(l5) == 1L && grepl(paste0("^\\[TIEMPO\\] ", UTC_RE, " entrada="), l5) &&
     utc_de(l5) >= antes - 0.001 && utc_de(l5) <= despues + 0.001)

ok("T4 oculta=si when the tab was in the background; anything but TRUE/FALSE -> '-'",
   grepl(" oculta=si ", correr(function(s) manda(s, ev(oculta = TRUE))), fixed = TRUE) &&
     grepl(" oculta=- ", correr(function(s) manda(s, ev(oculta = "si"))), fixed = TRUE))

# ── C ───────────────────────────────────────────────────────────────────────
l <- correr(function(s) manda(s, ev("avance", app = 41, datos = NULL, quieta = NULL, kb_datos = NULL, kb_quieta = NULL, total = NULL)))
ok("C1 closed before the final: the last progress, once, at the end", length(l) == 1L && grepl(" cierre=si$", l))
ok("C2 ... what never came says nunca", grepl("app=41.0s datos=nunca quieta=nunca", l, fixed = TRUE) && grepl(LINEA, l))
l <- correr(function(s) { s$setInputs(hd_diag = list(tipo = "clic", que = "nav:CAL", t = 1, n = 1)) })
ok("C3 a session that never sent times (the sign-in page) writes no [TIEMPO] at the end", !any(startsWith(l, "[TIEMPO]")))
l <- correr(function(s) { manda(s, ev("avance", datos = NULL)); manda(s, ev("avance", app = 50, datos = NULL)) })
ok("C4 the LAST progress is the one written", length(l) == 1L && grepl("app=50.0s", l, fixed = TRUE))

# ── U ───────────────────────────────────────────────────────────────────────
l <- correr(function(s) { manda(s, ev()); manda(s, ev(app = 99)); manda(s, ev("avance")) })
ok("U1 final, final again, a progress, then the close: one line", length(l) == 1L && !grepl("cierre", l))
l <- correr(function(s) { for (i in 1:12) manda(s, ev("avance", app = i, datos = NULL)); manda(s, ev()) })
ok("U2 past 10 timing events the rest is not read (the line is the 10th progress, at the close)",
   length(l) == 1L && grepl("app=10.0s", l, fixed = TRUE) && grepl("cierre=si", l, fixed = TRUE))

# ── V ───────────────────────────────────────────────────────────────────────
l <- correr(function(s) manda(s, ev(entrada = -1, escribir = 4000, recarga = NaN, app = "41", datos = Inf, kb_datos = 2e6,
                                    total = c(1, 2), motivo = "<script>")))
ok("V1 out of range / not one number -> '-', datos -> nunca, an unknown motivo -> '-'",
   length(l) == 1L && grepl("entrada=- escribir=- recarga=- app=- datos=nunca", l, fixed = TRUE) &&
     grepl("kb_datos=- ", l, fixed = TRUE) && grepl("total=- ", l, fixed = TRUE) && grepl("motivo=- ", l, fixed = TRUE) && grepl(LINEA, l))
l <- correr(function(s) {
  manda(s, ev(fase = "otra")); manda(s, ev(desde = "url")); manda(s, list(tipo = "tiempo")); manda(s, "tiempo")
  manda(s, list(tipo = "tiempo", fase = list("final"), desde = "clic"))
})
ok("V2 an unknown fase or desde, a bare list, a string: nothing, no error", length(l) == 0L)
l <- correr(function(s) manda(s, ev(nombre = "Luis Rivera", url = "https://x/?token=abc", rfc = "ABCD123456XYZ")))
ok("V3 extra fields never reach the line", length(l) == 1L && !grepl("Luis|token|ABCD", l) && grepl(LINEA, l))
ok("V4 boundaries: 0 and 3600 s go, kb rounded", grepl("app=0.0s", correr(function(s) manda(s, ev(app = 0))), fixed = TRUE) &&
     grepl("total=3600.0s", correr(function(s) manda(s, ev(total = 3600))), fixed = TRUE) &&
     grepl("kb_datos=12 ", correr(function(s) manda(s, ev(kb_datos = 11.6))), fixed = TRUE))

# ── H (PERF18) ──────────────────────────────────────────────────────────────
l <- correr(function(s) manda(s, ev(oculta = TRUE, oculta_s = 95.24, vuelta = 0.36, soltada = "directa")))
ok("H1 the three PERF18 fields, after oculta=: oculta_s and vuelta in seconds, soltada as sent",
   length(l) == 1L && grepl(" oculta=si oculta_s=95.2s vuelta=0.4s soltada=directa conexion=- s=6 cid=", l, fixed = TRUE) && grepl(LINEA, l))
l <- correr(function(s) manda(s, ev(oculta = TRUE, oculta_s = 300, soltada = "directa")))
l2 <- correr(function(s) manda(s, ev(oculta = FALSE, oculta_s = 0, soltada = "cuadros")))
ok("H2 hidden and no vuelta: nunca (not back in time); never hidden: vuelta=-",
   grepl(" oculta=si oculta_s=300.0s vuelta=nunca soltada=directa ", l, fixed = TRUE) &&
     grepl(" oculta=no oculta_s=0.0s vuelta=- soltada=cuadros ", l2, fixed = TRUE))
l <- correr(function(s) manda(s, ev(oculta = TRUE)))
ok("H3 a browser with the code before PERF18 (no oculta_s): oculta_s=- vuelta=- soltada=-, never 'nunca'",
   grepl(" oculta=si oculta_s=- vuelta=- soltada=- ", l, fixed = TRUE))
l <- correr(function(s) manda(s, ev(oculta = TRUE, oculta_s = -1, vuelta = 4000, soltada = "<b>")))
ok("H4 out of range or unknown -> '-' (vuelta out of range with oculta_s missing: '-')",
   grepl(" oculta_s=- vuelta=- soltada=- ", l, fixed = TRUE) && grepl(LINEA, l))
# VEL-CONEXION: conexion = seconds from the app page's start to Shiny connected
# (Luis, prod 2026-12-17: ~189 s with the Wi-Fi down; the server then took 14 s).
l  <- correr(function(s) manda(s, ev(soltada = "tope", conexion = 189.34)))
l2 <- correr(function(s) manda(s, ev(conexion = 4000)))
l3 <- correr(function(s) manda(s, ev(conexion = "189")))
ok("X1 VEL-CONEXION: conexion in seconds, right after soltada=; out of range or not a number -> '-'",
   length(l) == 1L && grepl(" soltada=tope conexion=189.3s s=6 cid=", l, fixed = TRUE) && grepl(LINEA, l) &&
     grepl(" conexion=- s=6 ", l2, fixed = TRUE) && grepl(" conexion=- s=6 ", l3, fixed = TRUE))
# The register of openings: a hidden tab sends a progress with datos and
# quieta, and keeps its final for the return -- the opening ends there.
abierta <- function(f) {
  k <- NULL
  srv <- function(input, output, session)
    diagnostico_cliente_server(input, session, sesion_n = 9L, cliente = function() "x", escribir = function(l) NULL)
  shiny::testServer(srv, { session$flushReact(); f(session)
    k <<- ls(.diag_proceso$aperturas, sorted = TRUE); k <<- k[length(k)]
    k <<- is.null(.diag_proceso$aperturas[[k]]$fin) })
  k
}
ok("H5 the opening ends with a progress that brings datos and quieta; one without them leaves it open",
   identical(abierta(function(s) manda(s, ev("avance", oculta = TRUE, oculta_s = 30, soltada = "directa"))), FALSE) &&
     identical(abierta(function(s) manda(s, ev("avance", datos = NULL, quieta = NULL))), TRUE))

# ── P ───────────────────────────────────────────────────────────────────────
.diag_proceso$primera <- NULL
.diag_proceso$inicio <- Sys.time() - 42
lineas <- character()
escr <- function(l) lineas <<- c(lineas, l)
srv <- function(input, output, session)
  diagnostico_cliente_server(input, session, sesion_n = 1L, cliente = function() NULL, escribir = escr)
shiny::testServer(srv, { session$flushReact() })                                  # the sign-in session: no times
shiny::testServer(srv, { session$flushReact(); session$setInputs(hd_diag = ev()) })  # the first real one
shiny::testServer(srv, { session$flushReact(); session$setInputs(hd_diag = ev()) })  # the next one
ok("P1 the first REAL app session says proceso_nuevo=si (the sign-in session before it does not count)",
   length(lineas) == 2L && grepl("proceso_nuevo=si", lineas[1], fixed = TRUE))
ok("P2 the next one says no", grepl("proceso_nuevo=no", lineas[2], fixed = TRUE))
ok("P3 proceso=<seconds since the file loaded when the session started>", grepl("proceso=4[2-9]s", lineas[1]))
ok("P4 no client yet: cid=-", grepl(" cid=-$", lineas[1]))

# ── A ───────────────────────────────────────────────────────────────────────
app <- readLines("app.R", warn = FALSE)
i_ent <- grep('tags$script(src = "hd_diagnostico.js?v=6", `data-pagina` = "entrada")', app, fixed = TRUE)
i_app <- grep('tags$script(src = "hd_diagnostico.js?v=6", `data-pagina` = "app")', app, fixed = TRUE)
i_sec <- grep("^secured_ui <- shinymanager::secure_app\\(", app)
i_ov  <- grep('tags$script(src = "overlay_init.js?v=13"),', app, fixed = TRUE)
ok("A1 the sign-in page loads it once, right after its overlay_init.js, inside secure_app()",
   length(i_ent) == 1L && length(i_sec) == 1L && i_ent > i_sec && any(i_ov == i_ent - 1L))
ok("A2 the app page loads it once, saying data-pagina=app", length(i_app) == 1L && i_app < i_sec)
ok("A3 no other copy of the script anywhere in app.R", length(grep("src = \"hd_diagnostico.js", app, fixed = TRUE)) == 2L)
i_ses <- grep('message(sprintf("[SESSION] ', app, fixed = TRUE)
ok("A4 PERF14: the [SESSION] line starts with utc=, in .diag_utc()'s format, in UTC",
   length(i_ses) == 1L && grepl('"[SESSION] utc=%s server() #%d started', app[i_ses], fixed = TRUE) &&
     grepl('format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")', app[i_ses + 1L], fixed = TRUE) &&
     identical(.diag_utc(as.POSIXct("2026-12-10 09:08:16.7979", tz = "America/Mexico_City")), "2026-12-10T15:08:16.797Z"))

# ── J ───────────────────────────────────────────────────────────────────────
node <- Sys.which("node")
if (nzchar(node)) {
  out <- tryCatch(system2(node, c(normalizePath("tests/helpers/vel_tiempo_node.js"), normalizePath("www/hd_diagnostico.js")),
                          stdout = TRUE, stderr = TRUE), error = function(e) "")
  r <- tryCatch(jsonlite::fromJSON(paste(out, collapse = ""), simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(r)) cat(paste(out, collapse = "\n"), "\n")
  ok("J1 sign-in page: no clicks, no errors, no Shiny -- only the click hook for the marks",
     isTRUE(r$e0_sin_diag) && identical(r$e0_un_listener, "click"))
  ok("J2 sign-in page: sessionStorage gets ONLY {a, b, c}, numbers: a = navigation start, b = the frame, c = the click",
     identical(r$e1_claves, "a,b,c") && identical(r$e1$a, 997000L) && identical(r$e1$b, 998200L) && identical(r$e1$c, 1004200L))
  ok("J3 a click elsewhere changes nothing; a retry writes over c", isTRUE(r$e2_igual) && identical(r$e3_c, 1009000L))
  ok("J4 the app page reads the marks and removes them at once", identical(r$l1$c, 1009000L) && isTRUE(r$l1_borrada))
  ok("J5 older than 10 min: dropped (and removed); malformed or out of order: dropped; a bad b alone -> null b",
     is.null(r$l2_vieja) && isTRUE(r$l2_borrada) && is.null(r$l3_mala) && is.null(r$l4_desorden) &&
       is.null(r$l5_b_mala$b) && identical(r$l5_b_mala$c, 3L))
  ok("J6 connected: a first progress goes at once (a reload before the app still leaves a line); the marks gone",
     isTRUE(r$a1_avance) && isTRUE(r$a1_marcas_borradas))
  ok("J7 d waits for the overlay to go even with the menu there; then a second progress", isTRUE(r$a2_sin_d) && isTRUE(r$a2_d))
  ok("J8 f needs 1.5 s of quiet (1 s is not enough)", isTRUE(r$a3_sin_f))
  a4 <- r$a4
  ok("J9 the final: entrada=2 escribir=6 recarga=14 app=40 datos=97 quieta=104 total=112 (s), desde=clic",
     identical(a4$fase, "final") && identical(a4$desde, "clic") && identical(a4$entrada, 2L) && identical(a4$escribir, 6L) &&
       identical(a4$recarga, 14L) && identical(a4$app, 40L) && identical(a4$datos, 97L) && identical(a4$quieta, 104L) &&
       identical(a4$total, 112L))
  ok("J10 kb: characters on the socket up to e and up to the START of the quiet (lengths only)",
     identical(a4$kb_datos, 1000L) && identical(a4$kb_quieta, 1000L))
  ok("J11 the event carries only the known fields (no content, no names)",
     identical(r$a4_claves, "app,conexion,datos,desde,entrada,escribir,fase,kb_datos,kb_quieta,motivo,oculta,oculta_s,quieta,recarga,soltada,tipo,total,vuelta"))
  ok("X2 VEL-CONEXION: connected at the first look of the poll: conexion = 0.5 s from the app page's start",
     identical(r$a4_conexion, 0.5))
  ok("X3 ... Shiny connected 189.3 s after the page started: nothing goes before; the first progress says 189.3, and it stays",
     isTRUE(r$x1_nada) && identical(r$x1_conexion, 189.3) && identical(r$x1_fija, 189.3))
  ok("X4 ... isConnected() true but the socket still CONNECTING (Shiny 1.11: only !!$socket): no mark until it is OPEN",
     isTRUE(r$x4_sin_marca) && identical(r$x4_conexion, 189.3))
  ok("J17 oculta: false while visible; true once the tab was hidden at some point", identical(r$a4$oculta, FALSE) && isTRUE(r$o1_oculta))
  ok("J18 PERF14: html.hld-entrando covers before the overlay exists: no d with the menu there; d once the class goes",
     isTRUE(r$e1_tapada_sin_d) && isTRUE(r$e1_d))
  ok("J12 after the final: the socket hook removed, nothing more sent", isTRUE(r$a5_socket_soltado) && isTRUE(r$a6_una_vez))
  ok("J13 busy again inside the 1.5 s: the quiet starts over (f = 13.4 s)", is.null(r$b1_antes) && identical(r$b1_f, 2013400L))
  ok("J14 without the sign-in marks: from the app page's start, desde=pagina; at 5 min the final with datos null",
     isTRUE(r$c1_sigue) && identical(r$c2$fase, "final") && identical(r$c2$desde, "pagina") && is.null(r$c2$datos) &&
       is.null(r$c2$entrada) && identical(r$c2$app, 40L))
  ok("J15 the 250 ms poll stops (clearInterval) as soon as the line goes -- never alive the whole session",
     isTRUE(r$r0_vivo) && isTRUE(r$r1_parado))
  ok("J16 ... and at 5 min with nunca (alive until then)", isTRUE(r$r2_vivo_antes) && isTRUE(r$r2_parado))
} else cat(" SKIP: J (no node in PATH): the browser side goes to Chrome\n")

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
