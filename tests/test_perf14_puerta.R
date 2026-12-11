# =============================================================================
# tests/test_perf14_puerta.R  (PERF14)
# The sign-in page ("the gate") is the session whose URL carries no live
# shinymanager token -- not "session #1". With the process alive all day (the
# vigilante, AWS), every sign-in page after the first ran the whole boot
# (modules, ERP, the SAP trigger) and got showOverlay: the loading screen over
# the login form, and once its 120 s cap took it down, a click that set no
# mark -- the app page came uncovered, Panorama empty, then the overlay again
# (Luis, prod 2026-12-10, s=8: escribir=212 s > the 120 s cap).
#   B  The REAL statements of app.R's server(), taken by parse (no copy): the
#      token read, .es_puerta, the showOverlay observer and the gate's return,
#      run in order with observe()/isolate() stubbed. No token, a revoked one
#      or an unknown one: the gate (returns, no showOverlay, says so in the
#      log); a live one: the app, whatever the session number. The check
#      never spends the token (secure_server() reads it after).
#   C  The wiring (text/AST): no session number decides gate vs app; one
#      showOverlay, inside !.es_puerta; nothing but shinymanager's server and
#      the diagnostics is registered before the gate returns; the log line is
#      the one tablas/scripts/vel_prod.R reads.
#   V  [VERSION]: app.R prints the deploy's hash once per process (the real
#      statement, run in a folder with and without the file); publicar.sh
#      writes it; .gitignore keeps it out of git.
#   N  www/overlay_init.js in node with a page that reaches DOM-ready
#      (tests/helpers/perf14_overlay_node.js): the app page is covered from
#      the first frame with or without the mark; a click after the sign-in
#      page's cap covers and marks again (H.active released by _hldSoltar);
#      the click, then the reload 0.9 s later.
# Run from the repo root: Rscript --vanilla tests/test_perf14_puerta.R
# =============================================================================
cat("=== test_perf14_puerta ===\n\n")
`%||%` <- function(a, b) if (is.null(a)) b else a
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

# Only what this test needs from R/auth.R (it reaches S3 elsewhere).
for (e in parse("R/auth.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]]) %in% c("tok_sesion_vigente", "sesion_token"))
    eval(e, globalenv())
tok <- shinymanager:::.tok

# ── The statements, from app.R ──────────────────────────────────────────────
srv <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("server")),
              parse("app.R", keep.source = FALSE, encoding = "UTF-8"))
cuerpo <- if (length(srv) == 1L) as.list(srv[[1]][[3]][[3]])[-1] else list()
texto_de  <- function(e) paste(deparse(e, width.cutoff = 500L), collapse = "\n")
nombre_de <- function(e) if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]])) as.character(e[[2]]) else ""
es_if_de  <- function(e, cond) is.call(e) && identical(e[[1]], as.name("if")) && identical(texto_de(e[[2]]), cond)
nombres <- vapply(cuerpo, nombre_de, "")
i_tok   <- which(nombres == ".t148_token_inicio")
i_pta   <- which(nombres == ".es_puerta")
i_ov    <- which(vapply(cuerpo, function(e) grepl("\"showOverlay\"", texto_de(e), fixed = TRUE), TRUE))
i_gate  <- which(vapply(cuerpo, function(e) es_if_de(e, ".es_puerta") && grepl("application boot skipped", texto_de(e), fixed = TRUE), TRUE))
i_diag  <- which(vapply(cuerpo, function(e) is.call(e) && identical(e[[1]], as.name("diagnostico_cliente_server")), TRUE))
ok("B0 server() has each piece once: the token read, .es_puerta, the showOverlay statement, the gate's return",
   length(srv) == 1L && length(i_tok) == 1L && length(i_pta) == 1L && length(i_ov) == 1L && length(i_gate) == 1L)

# The four statements, in app.R's order, as the body of one function (a
# return() inside is the function's own), then a sentinel: reached = the app.
caja <- new.env()
isolate <- function(x) x
observe <- function(x, priority = 0, ...) { caja$observadores <- (caja$observadores %||% 0L) + 1L; eval(substitute(x), parent.frame()) }
correr <- function(url_search, sn = 4L) {
  rm(list = ls(caja), envir = caja)
  f <- function(session, .sn) NULL
  body(f) <- as.call(c(as.name("{"), quote(.t_session <- proc.time()),
                       cuerpo[c(i_tok, i_pta, i_ov, i_gate)], quote(caja$llego <- TRUE)))
  session <- list(clientData = list(url_search = url_search),
                  sendCustomMessage = function(type, message) caja$enviados <- c(caja$enviados, type))
  caja$log <- character()
  withCallingHandlers(f(session, sn), message = function(m) {
    caja$log <- c(caja$log, conditionMessage(m)); invokeRestart("muffleMessage") })
  list(app = isTRUE(caja$llego), enviados = caja$enviados %||% character(), log = caja$log)
}
puerta <- function(r, sn) !r$app && !length(r$enviados) &&
  any(grepl(sprintf("^\\[LOAD\\] Auth gate session #%d -- application boot skipped \\(t\\+[0-9.]+s\\)", sn), r$log))

cat("== B. the real statements ==\n")
tok$add("perf14-vivo", list(user = "ana"))
tok$add("perf14-salio", list(user = "ana")); tok$remove("perf14-salio")
r <- correr("?mocksearch=1")
ok("B1 no token (the sign-in page): the gate -- returns, no showOverlay, '[LOAD] Auth gate session #4 ...' in the log", puerta(r, 4L))
r <- correr('?token="perf14-vivo"&language="es"')
ok("B2 a live token: the app -- past the gate, showOverlay sent once, no gate line",
   r$app && identical(r$enviados, "showOverlay") && !any(grepl("Auth gate", r$log, fixed = TRUE)))
# shinymanager's is_valid() records every call and says FALSE from the second
# on; secure_app() spends that one call serving the page, so a gate asking
# is_valid() would send every session to the gate. Asked here AFTER B2: still
# its first call -> B2's check never touched it.
ok("B3 ... and the check did not spend the token (the single-use is_valid() still accepts it once)",
   isTRUE(tok$is_valid("perf14-vivo")))
ok("B4 a revoked token (a copied link after Salir): the gate", puerta(correr('?token="perf14-salio"', 7L), 7L))
ok("B5 a token the process never gave (another process's, after a restart): the gate", puerta(correr('?token="no-existe"', 9L), 9L))
ok("B6 the number does not decide: session #1 with a live token is the app; #12 without one is the gate",
   correr('?token="perf14-vivo"', 1L)$app && puerta(correr("", 12L), 12L))
tok$remove("perf14-vivo")

# ── C. The wiring ───────────────────────────────────────────────────────────
cat("== C. the wiring ==\n")
app <- readLines("app.R", warn = FALSE, encoding = "UTF-8")
codigo <- sub("#.*$", "", app)   # good enough here: no '#' inside the strings that matter
ok("C1 no session number decides anything: no .sn compared with a number left in app.R",
   !any(grepl("\\.sn\\s*(<=|>=|==|!=|<|>)\\s*[0-9]", codigo)))
ok("C2 one showOverlay in app.R, and it is inside if (!.es_puerta)",
   sum(grepl("sendCustomMessage(\"showOverlay\"", codigo, fixed = TRUE)) == 1L && es_if_de(cuerpo[[i_ov]], "!.es_puerta"))
ok("C3 order: the token, .es_puerta, showOverlay, ... the diagnostics, then the gate's return",
   length(i_diag) == 1L && i_tok < i_pta && i_pta < i_ov && i_ov < i_diag && i_diag < i_gate &&
     identical(texto_de(cuerpo[[i_tok]]), ".t148_token_inicio <- isolate(sesion_token(session))") &&
     identical(texto_de(cuerpo[[i_pta]]), ".es_puerta <- !tok_sesion_vigente(.t148_token_inicio)"))
# what the statements before the gate call (empty when there is no gate: C4/C5 fail, not the script)
antes <- if (length(i_gate) == 1L) unique(unlist(lapply(cuerpo[seq_len(i_gate - 1L)], all.names))) else character()
servidores <- grep("(Server|_server)$", antes, value = TRUE)
ok(sprintf("C4 before the gate returns, only shinymanager's server and the diagnostics are registered (%s)",
           paste(servidores, collapse = ", ")),
   length(i_gate) == 1L && setequal(servidores, c("secure_server", "diagnostico_cliente_server")))
ok("C5 ... and nothing reads data before it (no load_*, .s3_*, s3_*, readRDS)",
   length(i_gate) == 1L && !any(grepl("^(load_|\\.s3_|s3_|readRDS$|leer_tabla)", antes)))
vp <- "../hopdesk_coord/tablas/scripts/vel_prod.R"
ok("C6 the gate's log line is the one vel_prod.R counts as 'arranque omitido'",
   any(grepl("Auth gate session #%d -- application boot skipped", app, fixed = TRUE)) &&
     (!file.exists(vp) || any(grepl("Auth gate session #%d -- application boot skipped", readLines(vp, warn = FALSE), fixed = TRUE))))

# ── V. [VERSION]: which commit each process runs (for vel_prod.R; on AWS the only record) ──
cat("== V. [VERSION] ==\n")
for (e in parse("R/diagnostico_cliente.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) &&
      as.character(e[[2]]) %in% c(".diag_utc", "diag_linea_version")) eval(e, globalenv())
top <- parse("app.R", keep.source = FALSE, encoding = "UTF-8")
es_source <- function(e) is.call(e) && identical(e[[1]], as.name("source"))
i_sources <- which(vapply(top, es_source, TRUE))
i_diag_src <- which(vapply(top, function(e) identical(texto_de(e), 'source("R/diagnostico_cliente.R")'), TRUE))
i_llamada <- which(vapply(top, function(e) identical(texto_de(e), "diag_linea_version()"), TRUE))
# app.R's bootstrap must not mix `if` with its source() lines (tests/test_stage7_global_always_resourced.R):
# the line is one bare call, after every source() that comes before ui/server, and no top-level `if` mentions VERSION
i_ui <- which(vapply(top, function(e) is.call(e) && identical(e[[1]], as.name("<-")) && identical(texto_de(e[[2]]), "ui"), TRUE))[1]
ok("V1 app.R: one bare, unconditional diag_linea_version() at the top level, after the source() block (after diagnostico_cliente.R) and before ui",
   length(i_llamada) == 1L && length(i_diag_src) == 1L && i_llamada > max(i_sources[i_sources < i_ui]) &&
     isTRUE(i_llamada < i_ui) &&
     !any(vapply(top, function(e) is.call(e) && identical(e[[1]], as.name("if")) && grepl("VERSION", texto_de(e), fixed = TRUE), TRUE)))
version_con <- function(contenido) {   # runs diag_linea_version() in a folder with that VERSION file
  d <- tempfile("ver"); dir.create(d); vieja <- setwd(d); on.exit({ setwd(vieja); unlink(d, recursive = TRUE) })
  if (!is.null(contenido)) writeLines(contenido, "VERSION")
  m <- character()
  withCallingHandlers(eval(top[[i_llamada]], globalenv()), message = function(x) { m <<- c(m, conditionMessage(x)); invokeRestart("muffleMessage") })
  m
}
ok("V2 with the deploy's hash: one line, utc= in .diag_utc()'s format, then the hash",
   { m <- version_con("62b9cff7a1b2c3d4e5f60718293a4b5c6d7e8f90")
     length(m) == 1L && grepl("^\\[VERSION\\] utc=[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}\\.[0-9]{3}Z 62b9cff7a1b2c3d4e5f60718293a4b5c6d7e8f90\n?$", m) })
ok("V3 no file (local runs, tests): nothing; a file that is not a hash: nothing; spaces and capitals are cleaned",
   !length(version_con(NULL)) && !length(version_con("hola; rm -rf /")) && !length(version_con("")) &&
     !length(version_con("62b9c")) && grepl(" 62b9cff7\n?$", version_con("  62B9CFF7  ")))
pub <- readLines("infra/servidor/publicar.sh", warn = FALSE)
i_tar <- grep('tar -xzf "$TMP/p.tar.gz" -C "$DESTINO.nuevo"', pub, fixed = TRUE)
i_vw  <- grep('echo "$QUE" > "$DESTINO.nuevo/VERSION"', pub, fixed = TRUE)
ok("V4 hopdesk-publicar writes VERSION with the package hash (HopDesk only), after unpacking and before the smoke test",
   length(i_tar) == 1L && length(i_vw) == 1L && i_vw > i_tar && i_vw < grep("prueba de humo", pub, fixed = TRUE)[1] &&
     grepl('if [ "$PAQ" = hopdesk ]', pub[i_vw], fixed = TRUE))
ok("V5 VERSION is never committed (.gitignore), and vel_prod.R reads the line",
   any(readLines(".gitignore", warn = FALSE) == "/VERSION") &&
     (!file.exists(vp) || any(grepl("\\[VERSION\\]", readLines(vp, warn = FALSE)))))

# ── N. The browser side ─────────────────────────────────────────────────────
node <- Sys.which("node")
if (nzchar(node)) {
  cat("== N. www/overlay_init.js in node ==\n")
  out <- tryCatch(system2(node, c(normalizePath("tests/helpers/perf14_overlay_node.js"), normalizePath("www/overlay_init.js")),
                          stdout = TRUE, stderr = TRUE), error = function(e) "")
  n <- tryCatch(jsonlite::fromJSON(paste(out, collapse = ""), simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(n)) cat(paste(out, collapse = "\n"), "\n")
  ok("N1 the sign-in page is not covered; the click shows the overlay and leaves the mark {t, pct 8}",
     isTRUE(n$e_sin_cubrir) && isTRUE(n$e_clic))
  ok("N2 the reload 0.9 s later: the app page covered from the first frame, the overlay from 8 %, the mark kept, the cap armed",
     isTRUE(n$a_cubre) && isTRUE(n$a_marca_sigue) && isTRUE(n$a_vigila))
  ok("N3 2026-12-10 (s=8): an overlay on the sign-in page goes at its 120 s cap, not before, and releases H.active",
     isTRUE(n$v_tapa_vieja) && isTRUE(n$v_antes_tope) && isTRUE(n$v_tope))
  ok("N4 ... a click after it covers again (overlay visible, not faded) and marks; the app page then comes covered",
     isTRUE(n$v_clic_tras_tope) && isTRUE(n$v_app_cubierta))
  ok("N5 an F5 on the app page (no mark): covered from the first frame, the overlay from 8 %, the 120 s cap armed",
     isTRUE(n$f5_cubre))
  ok("N6 ... the cap uncovers it, drops the mark and releases H.active", isTRUE(n$f5_tope))
  ok("N7 the bar goes on from the mark (30 %), capped at 44 %", isTRUE(n$barra_30) && isTRUE(n$barra_44))
  ok("N8 no sessionStorage at all: the app page still covers", isTRUE(n$sin_ss))
} else cat(" SKIP: N (no node in PATH)\n")

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
