# =============================================================================
# tests/test_perf9_salidas.R  (PERF9)
# Which outputs take the time in an opening: the browser's section S
# (www/hd_diagnostico.js) sends ONE {tipo:'salidas'} event and
# R/diagnostico_cliente.R writes ONE [SALIDAS] line, with the process's part
# (sessions open, other openings, overlap, seconds R was busy).
#   L  the line: every field, in order, s= and cid= at the end
#   U  one line per session, whatever the browser repeats; the cap of events
#   C  closed before the event: no [SALIDAS]; the opening is closed
#   V  no user data: ids masked (families, digits, hex), anything else dropped;
#      numbers bounded; the line <= 1500 characters with its end intact
#   G  the guard: R's and JS's family lists are equal, and every id the code
#      builds from data (paste0("prefix_", x) in an id) has its family
#   R  the register of openings with a fake clock: abriendo, max, solape, vivas;
#      old openings pruned; the sign-in page never enters it
#   H  the heartbeat: zero openings = zero pending later() callbacks (mutant:
#      a heartbeat that does not stop is caught); hard cap of 5 min; it
#      measures R busy; it holds no session frame (mutant: one that does)
#   J  the browser side with node (tests/helpers/perf9_salidas_node.js)
# Run from project root:  Rscript tests/test_perf9_salidas.R
# =============================================================================
cat("=== test_perf9_salidas ===\n\n")
suppressPackageStartupMessages(library(shiny))
source("R/diagnostico_cliente.R")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

P <- .diag_proceso
REAL_AHORA <- P$ahora
drenar <- function(seg = 1) { fin <- Sys.time() + seg; while (!later::loop_empty() && Sys.time() < fin) later::run_now(0.05) }
reiniciar <- function() {
  P$ahora <- REAL_AHORA
  for (k in ls(P$aperturas)) .diag_apertura_cerrar(k)
  drenar(2)
  rm(list = ls(P$aperturas), envir = P$aperturas)
  P$vivas <- 0L; P$bloqueado <- 0; P$latido <- FALSE; P$latido_esperado <- NA_real_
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
manda <- function(s, e) s$setInputs(hd_diag = e)
tiempo <- function(fase = "avance") list(tipo = "tiempo", fase = fase, desde = "clic", app = 10, datos = if (fase == "final") 20 else NULL,
                                         quieta = if (fase == "final") 25 else NULL)
ev <- function(...) {
  base <- list(tipo = "salidas", desde = "clic", n = 41, dobles = 3,
               ronda2 = list(id = "empresa_ui", t = 18.3), orden2 = list("empresa_ui", "ledger_ar-cal"),
               entradas = list(list(id = "month_sel", t = 2.1), list(id = "pagarHoy-bal_cur_NRS", t = 2.2)), srv = 9.8,
               huecos = list(n = 3, s = 7.4, max = 4.1), nav = list(n = 2, s = 0.3, max = 0.2),
               costo = list(n = 120, ms = 38, max = 2.1), custom = list(list(tipo = "hdt-datos", n = 7, t = 22.1)),
               top = list(list(id = "ledger_ar-cal", t = 22.4, srv = 3.1, r = 2, kb = 180),
                          list(id = "pagarHoy-calc_NRS", t = 20.1, srv = 0.4, r = 1, kb = 2.5)))
  x <- list(...)
  for (k in names(x)) base[k] <- list(x[[k]])
  base
}
ALFABETO <- "^[][A-Za-z0-9_.:*#@/=,+ -]+$"
# PERF14: the line's own UTC time sits right after the tag; L2 reads the rest.
UTC_RE <- "utc=[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}\\.[0-9]{3}Z"
sin_utc <- function(x) sub(paste0("^(\\[SALIDAS\\]) ", UTC_RE, " "), "\\1 ", x)

# ── L ───────────────────────────────────────────────────────────────────────
reiniciar()
l <- correr(function(s) { manda(s, tiempo()); manda(s, tiempo("final")); manda(s, ev()) })
ls_ <- l[startsWith(l, "[SALIDAS]")]
ok("L1 one [SALIDAS] line, after the [TIEMPO] one", length(ls_) == 1L && startsWith(l[1], "[TIEMPO]") && identical(l[2], ls_))
ok("L2 ... the browser's fields, in order",
   startsWith(sin_utc(ls_), paste0("[SALIDAS] n=41 dobles=3 ronda2=empresa_ui@18.3s orden2=empresa_ui,ledger_ar-cal ",
                          "entradas=month_sel@2.1s,pagarHoy-bal_cur_*@2.2s srv=9.8s huecos=3/7.4s/max=4.1s ",
                          "nav=2/0.3s/max=0.2s costo=38ms/max=2.1ms custom=hdt-datos:7@22.1s ",
                          "top=ledger_ar-cal:22.4s/srv=3.1s/2r/kb=180.0,pagarHoy-calc_*:20.1s/srv=0.4s/1r/kb=2.5 ")))
ok("L3 ... then the process's part and desde, s=, cid= at the end",
   grepl(" vivas=1 abriendo=0/max=0 solape=0.0s bloqueado=[0-9.]+s desde=clic s=6 cid=networks$", ls_))
ok("L4 ... nothing outside the line's alphabet", grepl(ALFABETO, ls_))
antes <- as.numeric(Sys.time())
l6 <- correr(function(s) { manda(s, tiempo()); manda(s, ev()) }); l6 <- l6[startsWith(l6, "[SALIDAS]")]
despues <- as.numeric(Sys.time())
u6 <- as.numeric(as.POSIXct(sub("^\\[SALIDAS\\] utc=([^ ]+)Z .*$", "\\1", l6), tz = "UTC", format = "%Y-%m-%dT%H:%M:%OS"))
ok("L6 PERF14: utc= right after the tag, the moment R wrote it, in UTC (between before and after, 1 ms margin)",
   length(l6) == 1L && grepl(paste0("^\\[SALIDAS\\] ", UTC_RE, " n=41 "), l6) && u6 >= antes - 0.001 && u6 <= despues + 0.001)
l <- correr(function(s) { manda(s, tiempo()); manda(s, ev(nav = NULL, ronda2 = NULL, orden2 = list(), custom = NULL)) })
l <- l[startsWith(l, "[SALIDAS]")]
ok("L5 what the browser did not have: '-' (no long tasks, no second round, nothing listed)",
   length(l) == 1L &&
   grepl("ronda2=- orden2=- ", l, fixed = TRUE) && grepl(" nav=- ", l, fixed = TRUE) && grepl(" custom=- top=", l, fixed = TRUE))

# ── U ───────────────────────────────────────────────────────────────────────
reiniciar()
l <- correr(function(s) { manda(s, tiempo()); manda(s, ev()); manda(s, ev(n = 99)) })
ok("U1 a repeated event: one line, the first", sum(startsWith(l, "[SALIDAS]")) == 1L && grepl("n=41 ", l[startsWith(l, "[SALIDAS]")]))
l <- correr(function(s) { for (i in 1:3) manda(s, ev(desde = "otro")); manda(s, ev()) })
ok("U2 an event with an unknown desde writes nothing, and counts: after 3 the 4th is not read",
   !any(startsWith(l, "[SALIDAS]")))
l <- correr(function(s) manda(s, ev()))
ok("U3 no timing events first (no opening): the line still goes, the process's part '-'",
   any(grepl(" vivas=- abriendo=- solape=- bloqueado=- desde=clic", l, fixed = TRUE)))

# ── C ───────────────────────────────────────────────────────────────────────
reiniciar()
cu_c <- NULL
l <- correr(function(s) { manda(s, tiempo()) })
ab <- ls(P$aperturas)
ok("C1 closed before the event: no [SALIDAS] line", !any(startsWith(l, "[SALIDAS]")))
ok("C2 ... its opening was closed by the session's end", length(ab) == 1L && !is.null(P$aperturas[[ab]]$fin))
ok("C3 ... and vivas is back to 0", identical(P$vivas, 0L))

# ── V ───────────────────────────────────────────────────────────────────────
ok("V1 families keep the prefix, digits and hex go, anything else is dropped",
   identical(.diag_id("pagarHoy-calc_NRS"), "pagarHoy-calc_*") &&
     identical(.diag_id("pagarHoy-tbl_ap_NRS-hdt"), "pagarHoy-tbl_*-hdt") &&
     identical(.diag_id("pagarHoy-bal_cur_NRS"), "pagarHoy-bal_cur_*") &&
     identical(.diag_id("ledger_ar-cal"), "ledger_ar-cal") &&
     identical(.diag_id("x-1234567-a1b2c3d4e5"), "x-#-#") &&
     is.null(.diag_id("ACME SA")) && is.null(.diag_id("acentó")) && is.null(.diag_id("a\"b")) &&
     is.null(.diag_id("")) && is.null(.diag_id(42)) && is.null(.diag_id(c("a", "b"))) &&
     nchar(.diag_id(strrep("x", 80))) == 60L)
reiniciar()
sucio <- ev(ronda2 = list(id = "ACME SA de CV", t = 5), orden2 = list("folio 1234567", "bien"),
            entradas = list(list(id = "pagarHoy-ppl_cuenta_NRS", t = 1, valor = "0123456789012345")),
            top = list(list(id = "ledger_ap-cal", t = 99999, srv = -1, r = "x", kb = 1e9, valor = "ACME 1234567.89")),
            custom = list(list(tipo = "hdt-datos", n = 2, t = 3, carga = "ACME")), srv = "9.8", n = -3)
l <- correr(function(s) { manda(s, tiempo()); manda(s, sucio) })
ls_ <- l[startsWith(l, "[SALIDAS]")]
ok("V2 a name with spaces or digits is dropped, a value field never travels",
   grepl("ronda2=- orden2=bien ", ls_, fixed = TRUE) && grepl("entradas=pagarHoy-ppl_cuenta_*@1.0s ", ls_, fixed = TRUE) &&
     !grepl("ACME|0123|1234|valor|carga", ls_))
ok("V3 numbers out of bounds or not numbers -> '-'",
   grepl("n=- ", ls_, fixed = TRUE) && grepl(" srv=- ", ls_, fixed = TRUE) &&
     grepl("top=ledger_ap-cal:-/srv=-/-r/kb=- ", ls_, fixed = TRUE))
largo <- function(i, c) paste0(strrep(c, 50), sprintf("_%02d", i))
lleno <- ev(orden2 = as.list(vapply(1:5, largo, "", "a")),
            entradas = lapply(1:15, function(i) list(id = largo(i, "b"), t = i)),
            custom = lapply(1:10, function(i) list(tipo = largo(i, "c"), n = i, t = i)),
            top = lapply(1:12, function(i) list(id = largo(i, "d"), t = 100 + i, srv = 1, r = 2, kb = 99)))
l <- correr(function(s) { manda(s, tiempo()); manda(s, lleno) })
ls_ <- l[startsWith(l, "[SALIDAS]")]
ok("V4 everything full: the line stays <= 1500 with its end (s=, cid=) intact and '+N' for what did not fit",
   nchar(ls_) <= 1500L && grepl(" desde=clic s=6 cid=networks$", ls_) && grepl("\\+[0-9]+", ls_))
ok("V5 ... and still only the line's alphabet", grepl(ALFABETO, ls_))
ok("V6 lists capped: at most 5 in orden2, 15 entradas, 10 custom, 12 top (more items are not read)",
   length(.diag_items(as.list(1:40), 5L)) == 5L && length(.diag_items(NULL, 5L)) == 0L &&
     length(.diag_items(c("a", "b"), 5L)) == 2L)
LINEA_REAL <- DIAG_SALIDAS_LINEA
DIAG_SALIDAS_LINEA <- 300L   # budgets that would not fit: the last cut still holds
l <- correr(function(s) { manda(s, tiempo()); manda(s, lleno) })
DIAG_SALIDAS_LINEA <- LINEA_REAL
ok("V7 the hard cut holds even when the per-list budgets would not fit (cap 300 -> 300)",
   nchar(l[startsWith(l, "[SALIDAS]")]) == 300L)

# ── G ───────────────────────────────────────────────────────────────────────
js <- readLines("www/hd_diagnostico.js", warn = FALSE, encoding = "UTF-8")
i0 <- grep("var DIAG_FAMILIAS = \\[", js)
i1 <- if (length(i0) == 1L) i0 + which(grepl("\\];", js[i0:length(js)]))[1] - 1L else NA_integer_
fam_js <- if (is.na(i1)) character(0) else regmatches(paste(js[i0:i1], collapse = " "),
                                                         gregexpr("'[^']+'", paste(js[i0:i1], collapse = " ")))[[1]]
fam_js <- gsub("'", "", fam_js)
ok("G1 www/hd_diagnostico.js has the same family list as R (DIAG_FAMILIAS)",
   length(i0) == 1L && setequal(fam_js, DIAG_FAMILIAS) && length(fam_js) == length(DIAG_FAMILIAS))

# The prefixes the code completes with something that is not a string literal,
# in an id: ns()/NS(), input[[ ]], output[[ ]], *Output(), *Input(), *Button(),
# inputId=/outputId=, or a helper function (name <- function(...) paste0(...))
# that returns such an id. A download's filename = function() is not an id.
CONTEXTO <- "(\\bns\\(|\\bNS\\(|input\\[\\[|output\\[\\[|[A-Za-z]Output\\(|[A-Za-z]Input\\(|[A-Za-z]Button\\(|inputId *=|outputId *=|<- *function\\([^)]*\\) *paste0\\()"
prefijos_de <- function(lineas) {
  lineas <- lineas[grepl(CONTEXTO, lineas) & grepl("paste0(", lineas, fixed = TRUE) & !grepl("^\\s*#", lineas)]
  m <- regmatches(lineas, gregexpr("paste0\\(\\s*\"[A-Za-z][A-Za-z0-9_.]*_\"\\s*,\\s*[A-Za-z.(]", lineas))
  unique(sub("^paste0\\(\\s*\"([^\"]+)\".*$", "\\1", unlist(m)))
}
fuentes <- c("app.R", list.files("R", pattern = "\\.R$", recursive = TRUE, full.names = TRUE))
en_codigo <- unique(unlist(lapply(fuentes, function(f) prefijos_de(readLines(f, warn = FALSE, encoding = "UTF-8")))))
faltan <- setdiff(en_codigo, DIAG_FAMILIAS)
if (length(faltan)) cat("   sin familia:", paste(faltan, collapse = " "), "\n")
ok("G2 every id prefix the code completes with data has its family (a new one makes this fail)",
   length(en_codigo) >= 40L && !length(faltan))
ok("G3 the scanner itself: a new output[[paste0(\"nuevo_\", emp)]] and a helper function are found; a literal-only paste0 is not",
   setequal(prefijos_de(c('      output[[paste0("nuevo_", emp)]] <- renderUI({',
                          '  .id_de <- function(x) paste0("otro_", x)',
                          '  uiOutput(ns(paste0("fijo_", "a")))',
                          '  # output[[paste0("comentado_", emp)]]',
                          '      filename = function() paste0("descarga_", format(hoy(), "%Y")),')),
            c("nuevo_", "otro_")))
ok("G4 the hd_table of a company (tbl_<libro>_<EMP>) and the pagar_hoy inputs are masked",
   any(grepl('paste0("tbl_", libro', readLines("R/pagar_hoy_module.R", warn = FALSE), fixed = TRUE)) &&
     identical(.diag_id("pagarHoy-tbl_ar_ABC-hdt"), "pagarHoy-tbl_*-hdt"))

# ── R ───────────────────────────────────────────────────────────────────────
reiniciar()
reloj <- 1000
P$ahora <- function() reloj
nueva_cuenta <- function() { cu <- new.env(parent = emptyenv()); cu$apertura <- NULL; cu }
P$vivas <- 2L
a <- nueva_cuenta(); b <- nueva_cuenta(); d <- nueva_cuenta()
reloj <- 1000; .diag_apertura_iniciar(a)
reloj <- 1010; P$vivas <- 3L; .diag_apertura_iniciar(b)
reloj <- 1015; .diag_apertura_iniciar(b)          # a second call changes nothing
reloj <- 1030; .diag_apertura_cerrar(a$apertura)
reloj <- 1040; .diag_apertura_iniciar(d)
reloj <- 1050; .diag_apertura_cerrar(b$apertura)
reloj <- 1060; .diag_apertura_cerrar(d$apertura)
ra <- .diag_salidas_proceso(a); rb <- .diag_salidas_proceso(b); rd <- .diag_salidas_proceso(d)
ok("R1 a (1000-1030): vivas=2, none opening at its start, 1 at most (b), solape 20 s",
   startsWith(ra, " vivas=2 abriendo=0/max=1 solape=20.0s "))
ok("R2 b (1010-1050): vivas=3, a opening at its start, still 1 at most (d came after a ended), solape 20+10 s",
   startsWith(rb, " vivas=3 abriendo=1/max=1 solape=30.0s "))
ok("R3 d (1040-1060): b opening at its start, solape 10 s", startsWith(rd, " vivas=3 abriendo=1/max=1 solape=10.0s "))
reloj <- 1060 + 601; e <- nueva_cuenta(); .diag_apertura_iniciar(e)
ok("R4 openings closed more than 10 min ago are pruned when one starts", identical(ls(P$aperturas), e$apertura))
P$ahora <- REAL_AHORA
reiniciar()
l <- correr(function(s) s$setInputs(hd_diag = list(tipo = "clic", que = "nav:CAL", t = 1, n = 1)))
ok("R5 a session that never sends times (the sign-in page) never enters the register", length(ls(P$aperturas)) == 0L)

# ── H ───────────────────────────────────────────────────────────────────────
reiniciar()
ok("H0 nothing pending at the start", later::loop_empty())
h <- nueva_cuenta(); .diag_apertura_iniciar(h)
ok("H1 an opening under way: the heartbeat is pending", !later::loop_empty() && isTRUE(P$latido))
drenar(0.6)
ok("H2 ... and stays while it is under way", !later::loop_empty() && isTRUE(P$latido))
.diag_apertura_cerrar(h$apertura); drenar(1)
ok("H3 zero openings = zero pending callbacks", later::loop_empty() && !isTRUE(P$latido))

# Mutant: a heartbeat that does not look at the openings never stops.
real_latido <- .diag_latido
reemplazar <- function(x, de, a) {   # in the syntax tree: every `de` call becomes `a`
  if (identical(x, de)) return(a)
  if (is.call(x)) for (i in seq_along(x)) if (!is.null(x[[i]])) x[[i]] <- reemplazar(x[[i]], de, a)
  x
}
mutante <- real_latido
body(mutante) <- reemplazar(body(real_latido), quote(length(.diag_abiertas())), TRUE)
cambiado <- !identical(deparse(body(mutante)), deparse(body(real_latido)))
.diag_latido <- mutante
h <- nueva_cuenta(); .diag_apertura_iniciar(h); .diag_apertura_cerrar(h$apertura); drenar(1)
mutante_atrapado <- !later::loop_empty()
.diag_latido <- real_latido
drenar(1)
ok("H4 mutant (a heartbeat that never stops) is caught by H3's check, and the real one cleans up after it",
   cambiado && mutante_atrapado && later::loop_empty())

# Hard cap: a session that died mid-opening (nobody closes it).
reiniciar()
reloj <- 5000; P$ahora <- function() reloj
h <- nueva_cuenta(); .diag_apertura_iniciar(h)
reloj <- 5000 + 299; drenar(0.5)
sigue <- is.null(P$aperturas[[h$apertura]]$fin) && !later::loop_empty()
reloj <- 5000 + 301; drenar(1)
ok("H5 an opening nobody closes ends at 5 min, and the heartbeat with it",
   sigue && identical(P$aperturas[[h$apertura]]$fin, 5301) && later::loop_empty())
P$ahora <- REAL_AHORA

# It measures R busy: 0.8 s blocked counts; idle time does not.
reiniciar()
h <- nueva_cuenta(); .diag_apertura_iniciar(h)
drenar(0.6)
b_quieto <- P$bloqueado
Sys.sleep(0.8)                       # R blocked: the callback cannot run
drenar(0.3)
b_ocupado <- P$bloqueado - b_quieto
.diag_apertura_cerrar(h$apertura); drenar(1)
ok(sprintf("H6 bloqueado: ~0.8 s blocked (got %.2f s), idle adds ~0 (got %.2f s)", b_ocupado, b_quieto),
   b_ocupado > 0.4 && b_ocupado < 1.2 && b_quieto < 0.15)

# The timer's jitter is not R busy: below 50 ms late counts 0, above it counts all.
reiniciar()
P$latido <- TRUE; P$latido_esperado <- 100
.diag_latido_cuenta(100.03); b_ruido <- P$bloqueado
.diag_latido_cuenta(100.40); b_tarde <- P$bloqueado
P$latido <- FALSE; P$latido_esperado <- NA_real_; P$bloqueado <- 0
ok("H8 30 ms late is jitter (0 s); 400 ms late is 0.4 s busy", identical(b_ruido, 0) && abs(b_tarde - 0.4) < 1e-9)

# It holds no session frame: an opening started from a frame with 50 MB lets
# the frame go while the heartbeat is pending. Mutant: a heartbeat closure made
# inside that frame keeps it.
vivo_mb <- function() { gc(); gc(); sum(gc()[, 2]) }
reiniciar()
abrir_desde_marco <- function(cu, mutar = FALSE) {
  grande <- runif(6.5e6)   # ~50 MB, only in this frame
  .diag_apertura_iniciar(cu)
  if (mutar) later::later(function() length(grande), 0.3)   # a session-capturing callback
  invisible(NULL)
}
base_mb <- vivo_mb()
h <- nueva_cuenta(); abrir_desde_marco(h)
real_mb <- vivo_mb() - base_mb
pendiente <- !later::loop_empty()
.diag_apertura_cerrar(h$apertura); drenar(1)
base_mb <- vivo_mb()
h <- nueva_cuenta(); abrir_desde_marco(h, mutar = TRUE)
mut_mb <- vivo_mb() - base_mb
.diag_apertura_cerrar(h$apertura); drenar(1)
ok(sprintf("H7 the heartbeat holds no frame: +%.1f MB while pending (mutant that does: +%.1f MB)", real_mb, mut_mb),
   pendiente && real_mb < 5 && mut_mb > 40)

# ── J ───────────────────────────────────────────────────────────────────────
node <- Sys.which("node")
if (nzchar(node)) {
  out <- tryCatch(system2(node, c(normalizePath("tests/helpers/perf9_salidas_node.js"), normalizePath("www/hd_diagnostico.js")),
                          stdout = TRUE, stderr = TRUE), error = function(e) "")
  r <- tryCatch(jsonlite::fromJSON(paste(out, collapse = ""), simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(r)) cat(paste(out, collapse = "\n"), "\n")
  e <- r$s_ev
  ok("J0 window.hdSinSalidas (only Chrome's A/B sets it): no section S, section T still there", isTRUE(r$p3_apagada))
  ok("J1 the page exposes section S and hooks shiny:message + shiny:inputchanged ('.hdsalidas'); without jQuery, on DOMContentLoaded",
     isTRUE(r$p1_expuesto) && isTRUE(r$p1_enganchado) && isTRUE(r$p2_sin_jq) && isTRUE(r$p2_dcl_engancha))
  ok("J2 the second round: opened by empresa_ui at 10.0 s, then ledger_ar-cal; 2 outputs twice",
     identical(e$ronda2$id, "empresa_ui") && identical(e$ronda2$t, 10L) &&
       identical(unlist(e$orden2), c("empresa_ui", "ledger_ar-cal")) && identical(e$dobles, 2L))
  ok("J3 a req() that failed while loading (an error, then a value) is NOT a second round",
     identical(Filter(function(x) x$id == "tabla", e$top)[[1]]$r, 1L) && !"tabla" %in% unlist(e$orden2))
  ok("J4 server seconds per output from recalculating -> recalculated (ledger 3 + 2 s, empresa_ui 0.3 + 0.2 s), total 5.6",
     identical(Filter(function(x) x$id == "ledger_ar-cal", e$top)[[1]]$srv, 5L) &&
       identical(Filter(function(x) x$id == "empresa_ui", e$top)[[1]]$srv, 0.5) && identical(e$srv, 5.6))
  ok("J5 top: latest first, with renders and size (a string's length, an html's length; kb)",
     identical(e$top[[1]]$t, 12.5) && identical(Filter(function(x) x$id == "ledger_ar-cal", e$top)[[1]]$kb, 20L) &&
       identical(Filter(function(x) x$id == "empresa_ui", e$top)[[1]]$kb, 4L))
  ok("J6 one gap: 3.5 s with no message and none of our renders running (a 3 s render of ours is not a gap)",
     identical(e$huecos$n, 1L) && identical(e$huecos$s, 3.5))
  ok("J7 long tasks (nav) and the listener's own cost (costo) travel",
     identical(e$nav$n, 2L) && identical(e$nav$s, 0.5) && identical(e$costo$n, 18L) && is.numeric(e$costo$ms))
  ok("J8 inputs: names only, once each, masked; .clientdata and hd_diag left out",
     identical(vapply(e$entradas, function(x) x$id, ""), c("month_sel", "pagarHoy-bal_cur_*")))
  ok("J9 custom: the TYPE and how many, never the payload", length(e$custom) == 1L && identical(e$custom[[1]]$tipo, "hdt-datos") &&
       identical(e$custom[[1]]$n, 2L))
  ok("J10 no value, html, payload or initials anywhere in the event", !grepl("ACME|1234|NRS|xxxx|yyyy|filas", r$s_json))
  ok("J11 the event carries only the known fields",
     identical(r$s_claves, "costo,custom,desde,dobles,entradas,huecos,n,nav,orden2,ronda2,srv,tipo,top"))
  ok("J12 at the end: sent once, listeners off ('.hdsalidas'), the long-task observer disconnected, everything dropped",
     isTRUE(r$s_una) && isTRUE(r$s_off) && isTRUE(r$s_po) && is.null(r$s_otra) && isTRUE(r$s_tras_fin))
  ok("J13 caps: 300 outputs, 12 in top, 15 inputs, 10 custom types; no PerformanceObserver -> nav null",
     identical(r$t_n, 300L) && identical(r$t_top, 12L) && identical(r$t_ent, 15L) && identical(r$t_cus, 10L) &&
       is.null(r$t_nav) && identical(r$t_desde, "pagina") && identical(r$t_t, 1L))
  i <- r$i
  ok("J14 the browser masks like R (families, digits, hex; dropped: spaces, accents, quotes, empty, non-strings; 60 max)",
     identical(i[[1]], "pagarHoy-calc_*") && identical(i[[2]], "pagarHoy-tbl_*-hdt") && identical(i[[3]], "pagarHoy-bal_cur_*") &&
       identical(i[[4]], "ledger_ar-cal") && identical(i[[5]], "x-#-#") && identical(i[[6]], "deadbeefcafe") &&
       all(vapply(i[c(7:9, 11:13)], is.null, TRUE)) && nchar(i[[10]]) == 60L)
  ok("J15 section T calls S once at its end, with its base and desde",
     length(r$f) == 1L && identical(r$f[[1]]$base, 500000L) && identical(r$f[[1]]$desde, "pagina"))
} else cat(" SKIP: J (no node in PATH): the browser side goes to Chrome\n")

reiniciar()
cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
