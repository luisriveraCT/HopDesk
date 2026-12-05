# T150: the T15 (test_arranque_app_chromote.R) must not end its "loading is
# over" wait before the overlay even exists. Replays, in node, the page states
# of the TANDA84 false red (navbar in the HTML, overlay created late at 14 %)
# against the T15's own CARGA_TERMINADA_JS, and against the old check.
# No Chrome, no app. Run: Rscript --vanilla tests/test_t150_carga_terminada.R
.pass <- 0L; .fail <- 0L
ok <- function(label, result) {
  if (isTRUE(result)) { cat("  PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}
node <- Sys.which("node")
if (!nzchar(node)) { cat("SKIP: node not found\n"); quit(status = 0L) }

# The T15's own text: only its two assignments, read from the file, never copied.
ex <- parse("tests/test_arranque_app_chromote.R", keep.source = FALSE)
env <- new.env()
for (e in ex) if (is.call(e) && identical(e[[1]], as.name("<-")) &&
                  as.character(e[[2]]) %in% c("CARGA_MIN_S", "CARGA_TERMINADA_JS")) eval(e, env)
ok("the T15 defines CARGA_TERMINADA_JS and CARGA_MIN_S",
   is.character(env$CARGA_TERMINADA_JS) && is.numeric(env$CARGA_MIN_S))
NUEVA <- sprintf(env$CARGA_TERMINADA_JS, env$CARGA_MIN_S)
# The check before T150 (master 61149287), as a function of the same shape.
VIEJA <- "function(seg){ var o = document.getElementById('hopdesk-loading');
  return !o || o.style.display === 'none' || o.classList.contains('hld-fadeout'); }"

# One page state: readyState, the overlay (absent / its display / fadeout),
# whether _hld.salida.motivo is set, and seconds since signed in.
st <- function(rs, ov = NA, fade = FALSE, motivo = FALSE, hld = TRUE, seg = 0)
  list(rs = rs, ov = ov, fade = fade, motivo = motivo, hld = hld, seg = seg)
evaluar <- function(js, estados) {
  f <- tempfile(fileext = ".js"); on.exit(unlink(f))
  writeLines(c(
    sprintf("var F = (%s);", js),
    sprintf("var E = %s;", jsonlite::toJSON(estados, auto_unbox = TRUE, na = "null")),
    "var r = E.map(function (e) {",
    "  var o = e.ov === null ? null : { style: { display: e.ov },",
    "    classList: { contains: function (c) { return c === 'hld-fadeout' && e.fade; } } };",
    "  global.document = { readyState: e.rs, getElementById: function (id) { return id === 'hopdesk-loading' ? o : null; } };",
    "  global.window = e.hld ? { _hld: { salida: e.motivo ? { motivo: 'listo' } : { motivo: undefined } } } : {};",
    "  return !!F(e.seg);",
    "});",
    "console.log(JSON.stringify(r));"), f)
  out <- system2(node, shQuote(f), stdout = TRUE, stderr = TRUE)
  as.logical(jsonlite::fromJSON(paste(out, collapse = "")))
}

# The T15's loop, as it is: poll until "over", then look once more and judge.
juicio <- function(js, linea) {
  v <- evaluar(js, linea)
  i <- which(v)[1]
  if (is.na(i)) return(list(salio = NA, terminada = FALSE))
  list(salio = i, terminada = v[min(i + 1L, length(v))])
}

# 1. The TANDA84 timeline: signed in (navbar there) while the scripts still
#    load, no overlay yet; then the overlay is born, shown at 14 %; then it
#    reaches 100 % and goes.
tanda84 <- list(
  st("loading",     NA,     seg = 0),    # navbar in the HTML, overlay not created yet
  st("interactive", "flex", seg = 1),    # DOMContentLoaded: created and shown at 14 %
  st("complete",    "flex", seg = 30),
  st("complete",    "flex", seg = 60),
  st("complete",    "flex", fade = TRUE, motivo = TRUE, seg = 70),
  st("complete",    "none", fade = TRUE, motivo = TRUE, seg = 72))
v <- juicio(VIEJA, tanda84)
ok("contraprueba: the old check leaves the loop with no overlay yet (state 1)", identical(v$salio, 1L))
ok("contraprueba: ...and the next look finds the overlay at 14 % -> false red", identical(v$terminada, FALSE))
n <- juicio(NUEVA, tanda84)
ok("new check: it waits through the late overlay and leaves when it went (state 5)", identical(n$salio, 5L))
ok("new check: the judgement after it is 'over' -> no false red", identical(n$terminada, TRUE))

# 2. The second window: the overlay already created but still hidden (it is
#    born with display:none and shown in the same callback, or by showOverlay).
nacido_oculto <- list(st("interactive", "none", seg = 1), st("interactive", "flex", seg = 2))
ok("contraprueba: the old check takes a just-born hidden overlay for 'gone'", identical(evaluar(VIEJA, nacido_oculto)[1], TRUE))
ok("new check: a hidden overlay that never left is not 'gone'", identical(evaluar(NUEVA, nacido_oculto)[1], FALSE))

# 3. Cases the new check must still get right.
casos <- list(
  st("complete", "none", fade = TRUE, motivo = TRUE, seg = 0),   # left: over, at once
  st("complete", "flex", fade = TRUE, motivo = TRUE, seg = 0),   # fading out after leaving: over
  st("complete", "flex", seg = 999),                             # still covering: never over
  st("complete", NA, seg = env$CARGA_MIN_S - 1),                 # no overlay, too soon
  st("complete", NA, seg = env$CARGA_MIN_S),                     # no overlay, page loaded, long enough
  st("interactive", NA, seg = 999),                              # no overlay, page not loaded yet
  st("complete", NA, hld = FALSE, seg = env$CARGA_MIN_S),        # no overlay script at all
  st("complete", "none", seg = env$CARGA_MIN_S))                 # hidden, never shown, page loaded, long enough
esperado <- c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, TRUE, TRUE)
r <- evaluar(NUEVA, casos)
nombres <- c("overlay gone (motivo + display none)", "fading out after motivo", "overlay still covering at 999 s",
             "no overlay, CARGA_MIN_S - 1 s", "no overlay, page complete, CARGA_MIN_S s", "no overlay, page still interactive",
             "no _hld at all, page complete, CARGA_MIN_S s", "hidden never shown, page complete, CARGA_MIN_S s")
for (k in seq_along(casos)) ok(paste("new check:", nombres[k], "->", esperado[k]), identical(r[k], esperado[k]))

# 4. The T15 waits with seconds since signed in, and keeps the server logs.
t15 <- paste(readLines("tests/test_arranque_app_chromote.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ok("the T15 polls and judges with carga_terminada(t_vio_dentro)",
   lengths(regmatches(t15, gregexpr("carga_terminada(t_vio_dentro)", t15, fixed = TRUE))) == 2L)
ok("the T15 sets ARR_REGISTRO when it is empty (server logs always kept)",
   grepl('if (!nzchar(Sys.getenv("ARR_REGISTRO")))\n  Sys.setenv(ARR_REGISTRO', gsub("\r", "", t15), fixed = TRUE))

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
quit(status = if (.fail) 1L else 0L)
