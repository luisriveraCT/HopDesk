# =============================================================================
# tests/test_perf19_perfil.R
# PERF19a (R/perfil_apertura.R): the profile of an opening in prod, and the
# rules it was approved with (2026-12-14):
#   A  one switch: HOPDESK_PERFIL_APERTURA=0/no/false/off turns it off
#   B  a profiler that fails leaves the opening alone (no error, no file,
#      nothing left running); the same through diagnostico_cliente_server()
#   C  a summary or a writer that fails: no error, profiler stopped, file gone
#   D  two openings at once: one profile, the other counted as concurrencia
#   E  at most one every hopdesk.perfil_cada_s seconds (fake clock)
#   F  the cap (hopdesk.perfil_tope_s) closes it by itself; a normal close
#      cancels the cap
#   G  the file is always deleted (normal close, failed writer, cap)
#   H  the line: classes and seconds from a fixture profile, the strip, only
#      the app's function names -- never a client, a key or a value
#   I  the hooks: diagnostico_cliente_server() starts it only with
#      perfilar = TRUE; data on screen closes it (quieta), and so does the
#      session's end (cierre); app.R passes perfilar = !.es_puerta
#   J  a real Rprof (wall clock), and a 120 s profile summarized fast
#   K  mutants of R/perfil_apertura.R (no tryCatch, no lock, no unlink, no
#      Rprof(NULL)) must each fail somewhere
# Run from project root:  Rscript --vanilla tests/test_perf19_perfil.R
# =============================================================================
cat("=== test_perf19_perfil ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}
Sys.unsetenv("HOPDESK_PERFIL_APERTURA")
TXT <- readLines("R/perfil_apertura.R", warn = FALSE, encoding = "UTF-8")

# A fresh copy of the module (from text, so the mutants below use the same
# path), with a fake profiler that only records its calls, a fake clock and a
# fake timer.
cargar <- function(txt = TXT) {
  E <- new.env(parent = globalenv())
  f <- tempfile(fileext = ".R"); writeLines(txt, f, useBytes = TRUE)
  sys.source(f, envir = E, keep.source = FALSE); unlink(f)
  E$llamadas <- list(); E$reloj <- 1000; E$tope <- NULL; E$cancelado <- 0L; E$lineas <- character()
  E$.perfil$rprof <- function(...) { a <- list(...); E$llamadas[[length(E$llamadas) + 1L]] <- a
    if (!is.null(a[[1]])) file.create(a[[1]]); invisible(NULL) }
  E$.perfil$ahora <- function() E$reloj
  E$.perfil$despues <- function(f, s) { E$tope <- list(f = f, s = s); function() E$cancelado <- E$cancelado + 1L }
  E$escribir <- function(l) E$lineas <- c(E$lineas, l)
  E
}
n_inicios <- function(E) sum(vapply(E$llamadas, function(a) !is.null(a[[1]]), TRUE))
n_paradas <- function(E) sum(vapply(E$llamadas, function(a) is.null(a[[1]]), TRUE))

# ── the cases (each takes a module copy: the mutants run them too) ────────────
caso_apagado <- function(E) {
  r <- vapply(c("0", "no", "false", "OFF"), function(v) {
    Sys.setenv(HOPDESK_PERFIL_APERTURA = v); on.exit(Sys.unsetenv("HOPDESK_PERFIL_APERTURA"))
    isFALSE(E$perfil_apertura_iniciar(1L, E$escribir))
  }, TRUE)
  all(r) && n_inicios(E) == 0L && is.null(E$.perfil$activo) &&
    isTRUE(E$perfil_apertura_iniciar(2L, E$escribir))   # unset: on
}
caso_falla_rprof <- function(E) {
  E$.perfil$rprof <- function(...) { a <- list(...); E$llamadas[[length(E$llamadas) + 1L]] <- a
    if (!is.null(a[[1]])) { file.create(a[[1]]); stop("el perfilador no arranca") } }
  r <- E$perfil_apertura_iniciar(1L, E$escribir)
  archivos <- unlist(lapply(E$llamadas, `[[`, 1))
  isFALSE(r) && is.null(E$.perfil$activo) && is.null(E$.perfil$archivo) && n_paradas(E) >= 1L &&
    length(archivos) == 1L && !file.exists(archivos) && isFALSE(E$perfil_apertura_cerrar(1L, "quieta", E$escribir)) &&
    !length(E$lineas)
}
caso_falla_escribir <- function(E) {
  E$perfil_apertura_iniciar(1L, E$escribir)
  archivo <- E$.perfil$archivo
  r <- E$perfil_apertura_cerrar(1L, "quieta", function(l) stop("el log no escribe"))
  isFALSE(r) && !is.null(archivo) && !file.exists(archivo) && n_paradas(E) >= 1L &&
    is.null(E$.perfil$activo) && E$cancelado == 1L
}
caso_dos <- function(E) {
  a <- E$perfil_apertura_iniciar(1L, E$escribir)
  b <- E$perfil_apertura_iniciar(2L, E$escribir)
  c2 <- E$perfil_apertura_cerrar(2L, "quieta", E$escribir)   # not its profile: nothing happens
  sigue <- identical(E$.perfil$activo, 1L) && n_inicios(E) == 1L
  c1 <- E$perfil_apertura_cerrar(1L, "quieta", E$escribir)
  isTRUE(a) && isFALSE(b) && isFALSE(c2) && sigue && isTRUE(c1) && length(E$lineas) == 1L &&
    grepl(" concurrencia=si/1 ", E$lineas) && grepl(" s=1$", E$lineas) && is.null(E$.perfil$activo)
}
caso_cada <- function(E) {
  options(hopdesk.perfil_cada_s = NULL)   # the default: 600
  E$reloj <- 1000; a <- E$perfil_apertura_iniciar(1L, E$escribir); E$perfil_apertura_cerrar(1L, "quieta", E$escribir)
  E$reloj <- 1599; b <- E$perfil_apertura_iniciar(2L, E$escribir)
  E$reloj <- 1601; c3 <- E$perfil_apertura_iniciar(3L, E$escribir)
  options(hopdesk.perfil_cada_s = 0)
  E$perfil_apertura_cerrar(3L, "quieta", E$escribir); d <- E$perfil_apertura_iniciar(4L, E$escribir)
  options(hopdesk.perfil_cada_s = NULL)
  isTRUE(a) && isFALSE(b) && isTRUE(c3) && isTRUE(d) && n_inicios(E) == 3L
}
caso_tope <- function(E) {
  E$perfil_apertura_iniciar(5L, E$escribir)
  archivo <- E$.perfil$archivo
  s <- E$tope$s
  E$tope$f()                                  # the timer fires
  segunda <- E$perfil_apertura_cerrar(5L, "quieta", E$escribir)   # the page's own close comes later: nothing
  identical(s, 120) && length(E$lineas) == 1L && grepl(" motivo=tope ", E$lineas) && !file.exists(archivo) &&
    isFALSE(segunda) && is.null(E$.perfil$activo)
}
caso_cierre_normal_borra <- function(E) {
  E$perfil_apertura_iniciar(7L, E$escribir)
  archivo <- E$.perfil$archivo
  existia <- file.exists(archivo)
  E$reloj <- E$reloj + 12
  r <- E$perfil_apertura_cerrar(7L, "quieta", E$escribir)
  isTRUE(r) && existia && !file.exists(archivo) && E$cancelado == 1L && n_paradas(E) >= 1L &&
    grepl(" frio=si motivo=quieta dur=12.0s muestras=0 ", E$lineas[1])
}

cat("== A. el interruptor ==\n")
ok("HOPDESK_PERFIL_APERTURA=0/no/false/OFF lo apaga (ni un Rprof); sin la variable, prende", caso_apagado(cargar()))

cat("== B. el perfilador falla ==\n")
ok("Rprof falla: iniciar da FALSE sin error, archivo borrado, Rprof(NULL), nada activo", caso_falla_rprof(cargar()))
E <- new.env()
sys.source("R/diagnostico_cliente.R", envir = E, keep.source = FALSE)
E$perfil_apertura_iniciar <- function(...) stop("todo mal")
r <- tryCatch({
  shiny::isolate(E$diagnostico_cliente_server(list(), NULL, sesion_n = 3L, escribir = function(l) NULL, perfilar = TRUE))
  "sigue"
}, error = function(e) conditionMessage(e))
ok("diagnostico_cliente_server con un perfil que lanza error: la sesión sigue", identical(r, "sigue"))

cat("== C. el resumen o el log fallan ==\n")
ok("escribir falla: cerrar da FALSE sin error, archivo borrado, Rprof(NULL), tope cancelado", caso_falla_escribir(cargar()))

cat("== D. dos aperturas a la vez ==\n")
ok("una sola con perfil; la otra no cierra la ajena y sale como concurrencia=si/1", caso_dos(cargar()))

cat("== E. una cada N minutos ==\n")
ok("600 s por omisión: a los 599 s no, a los 601 s sí; con 0, siempre", caso_cada(cargar()))

cat("== F/G. el tope y el archivo ==\n")
ok("el tope (120 s) cierra solo con motivo=tope; el cierre de la página después no hace nada", caso_tope(cargar()))
ok("cierre normal: archivo borrado, tope cancelado, frio=si en la primera sesión, dur del reloj", caso_cierre_normal_borra(cargar()))

cat("== H. la línea, sobre un perfil de muestra ==\n")
q <- function(...) paste0("\"", c(...), "\"", collapse = " ")
fuera <- c("serviceApp", "..stacktraceoff..", "captureStackTraces", "runApp", "eval", "source")
muestras <- c(
  rep(q("curl::curl_fetch_memory", ".s3_read_with", "s3_lote_leer", "cargar_cartera", "observe", fuera), 50),   # 1.0 s S3
  rep(q("compute_flags", "lapply", "filtrar_ic", "observe", fuera), 75),                                    # 1.5 s app
  rep(q("renderTags", "cliente_acme_AKIAIOSFODNN7EXAMPLE", "doTryCatch", fuera), 25),                       # 0.5 s shiny
  rep(q("service", fuera), 100),                                                                          # 2.0 s espera
  c("\"observeEvent(input$x, {", "  12345678 })\" \"filtrar_ic\" \"serviceApp\""))                          # a split frame: 1 app sample
APP <- c("cargar_cartera", "compute_flags", "filtrar_ic", "s3_lote_leer")
f <- tempfile(); writeLines(c("sample.interval=20000", muestras), f)
E <- cargar()
r <- E$.perfil_resumir(f, 251 * 0.02, APP)
ok("251 muestras (la partida en dos líneas cuenta una)", r$muestras == 251L)
ok("s3 1.0 s · app 1.52 s · shiny 0.5 s · espera 2.0 s",
   isTRUE(all.equal(c(r$s3, r$app, r$shiny, r$espera), c(1.0, 1.52, 0.5, 2.0))))
ok("top: la función más interna de la app; la S3 lleva quién la pidió (no la plomería genérica)",
   identical(r$top, "compute_flags:1.5") && identical(r$top_s3, "cargar_cartera:1.0"))
ok("tira: un carácter por segundo con la clase de más muestras", identical(r$tira, "SAA--A"))
E$.perfil$frio <- FALSE; E$.perfil$vivas <- 2L; E$.perfil$otras <- 0L
linea <- E$.perfil_linea(r, "quieta", 8L, 37)
cat("   ", linea, "\n")
ok("la línea completa", grepl(paste0("^\\[PERFIL\\] utc=\\S+Z frio=no motivo=quieta dur=5.0s muestras=251 ocupado=3.0s app=1.5s ",
   "shiny=0.5s s3=1.0s espera=2.0s top=compute_flags:1.5 top_s3=cargar_cartera:1.0 tira=SAA--A vivas=2 concurrencia=no resumen_ms=37 s=8$"), linea))
ok("nada del perfil que no sea una función de la app: ni el cliente, ni la llave, ni los dígitos del marco partido",
   !grepl("acme|AKIA|12345678|input|renderTags", linea))
ok("motivo desconocido -> ?; nombres raros se limpian",
   grepl(" motivo=\\? ", E$.perfil_linea(r, "x y", 1L, 0)) &&
   identical(E$.perfil_nombre(c("a b$c", "f\nmas", "x20261214", "")), c("abc", "f", "x#", "?")))
ok("archivo vacío o inexistente: sin error, cero muestras",
   E$.perfil_resumir(tempfile(), 3, APP)$muestras == 0L && E$.perfil_resumir(NULL, NA, APP)$tira == "")
unlink(f)
fa <- E$.perfil_funciones_app(".")
ok("las funciones de la app salen de sus archivos (app.R y R/)",
   all(c("diagnostico_cliente_server", "perfil_apertura_iniciar") %in% fa) && length(fa) > 500L)

cat("== I. los ganchos ==\n")
D <- new.env()
sys.source("R/diagnostico_cliente.R", envir = D, keep.source = FALSE)
D$hechos <- character()
D$perfil_apertura_iniciar <- function(sn, escribir, vivas = 0L) D$hechos <- c(D$hechos, sprintf("ini:%s:%d", sn, vivas))
D$perfil_apertura_cerrar <- function(sn, motivo, escribir) D$hechos <- c(D$hechos, sprintf("fin:%s:%s", sn, motivo))
sesion <- function() { s <- new.env(); s$fin <- NULL; s$onSessionEnded <- function(f) s$fin <- f; s }
s1 <- sesion()
cu <- shiny::isolate(D$diagnostico_cliente_server(list(), s1, sesion_n = 4L, escribir = function(l) NULL))
ok("sin perfilar (lo que pasa la puerta y los fixtures): no inicia", !length(D$hechos))
s2 <- sesion()
cu2 <- shiny::isolate(D$diagnostico_cliente_server(list(), s2, sesion_n = 5L, escribir = function(l) NULL, perfilar = TRUE))
ok("perfilar = TRUE: inicia con su número de sesión y las otras vivas", identical(D$hechos, "ini:5:1"))
D$.diag_tiempo(list(tipo = "tiempo", fase = "avance", desde = "clic", app = 9), cu2, 5L, function() NULL, function(l) NULL)
ok("un avance sin datos no cierra", identical(D$hechos, "ini:5:1"))
D$.diag_tiempo(list(tipo = "tiempo", fase = "avance", desde = "clic", datos = 30, quieta = 31), cu2, 5L, function() NULL, function(l) NULL)
ok("datos y quieta en pantalla: cierra con motivo=quieta", identical(D$hechos, c("ini:5:1", "fin:5:quieta")))
s2$fin()
ok("el fin de la sesión también llama al cierre (si ya cerró, el módulo no hace nada)",
   identical(D$hechos, c("ini:5:1", "fin:5:quieta", "fin:5:cierre")))
app <- readLines("app.R", warn = FALSE, encoding = "UTF-8")
ok("app.R carga R/perfil_apertura.R y pide el perfil solo fuera de la puerta",
   any(grepl("^source\\(\"R/perfil_apertura.R\"\\)", app)) &&
   sum(grepl("perfilar = !\\.es_puerta\\)", app)) == 1L && !any(grepl("perfilar = TRUE", app)))

cat("== J. Rprof de verdad ==\n")
P <- new.env(parent = globalenv())
sys.source("R/perfil_apertura.R", envir = P, keep.source = FALSE)
P$lineas <- character()
P$.perfil$despues <- function(f, s) function() NULL
inicio <- P$perfil_apertura_iniciar(9L, function(l) P$lineas <- c(P$lineas, l))
archivo <- P$.perfil$archivo
# The work is an app function (.perfil_nombre is one: R/perfil_apertura.R), so
# the line must label it -- with the working directory elsewhere by then (the
# T15 run of f04e7dc2 wrote app=0.0s top=-: the names were read from getwd()).
.perfil_nombre <- P$.perfil_nombre
t0 <- Sys.time(); while (as.numeric(Sys.time() - t0, units = "secs") < 0.6) x <- .perfil_nombre(rep("a b$c x20261214", 3e4))
Sys.sleep(0.3)
creado <- file.exists(archivo)
viejo_wd <- setwd(tempdir())
fin <- P$perfil_apertura_cerrar(9L, "quieta", function(l) P$lineas <- c(P$lineas, l))
setwd(viejo_wd)
cat("   ", P$lineas, "\n")
m <- as.integer(sub("^.* muestras=(\\d+) .*$", "\\1", P$lineas))
ok("inicia con Rprof real (tiempo de reloj), escribe una línea con muestras y borra el archivo",
   isTRUE(inicio) && creado && isTRUE(fin) && length(P$lineas) == 1L && m >= 5L && !file.exists(archivo))
ok("la función de la app sale en top aunque la carpeta de trabajo ya no sea la de la app",
   grepl(" top=\\.perfil_nombre:", P$lineas) && !grepl(" app=0\\.0s ", P$lineas))
arch2 <- tempfile(); Rprof(arch2, interval = 0.02); Rprof(NULL)
ok("después del cierre el perfilador queda libre para otro", file.exists(arch2)); unlink(arch2)
grande <- tempfile()
pila <- q("compute_flags", "lapply", "filtrar_ic", "observe", "contextFunc", "withReactiveDomain", "isolate",
          "doTryCatch", "tryCatchOne", "tryCatchList", "tryCatch", "flushReact", "serviceApp", rep("eval", 25), "runApp")
writeLines(c("sample.interval=20000", rep(c(pila, q("service", "serviceApp", "runApp")), 3000)), grande)
tt <- system.time(rg <- P$.perfil_resumir(grande, 120, APP))[["elapsed"]]
cat(sprintf("    120 s de perfil (6,000 muestras): resumen en %.2f s\n", tt))
ok("un perfil de 120 s se resume en menos de 2 s, y la tira se corta en 120 caracteres",
   tt < 2 && rg$muestras == 6000L && nchar(rg$tira) == 120L)
unlink(grande)

cat("== K. mutantes de R/perfil_apertura.R ==\n")
mutante <- function(viejo, nuevo) {
  i <- grep(viejo, TXT, fixed = TRUE)
  if (length(i) != 1L) stop("el mutante no encuentra su línea: ", viejo)
  t <- TXT; t[i] <- sub(viejo, nuevo, t[i], fixed = TRUE); t
}
cae <- function(txt, casos) any(vapply(casos, function(caso) !isTRUE(tryCatch(caso(cargar(txt)), error = function(e) FALSE)), TRUE))
TODOS <- list(caso_apagado, caso_falla_rprof, caso_falla_escribir, caso_dos, caso_cada, caso_tope, caso_cierre_normal_borra)
ok("el original pasa todos los casos", !cae(TXT, TODOS))
MUT <- list(
  `sin tryCatch al iniciar` = c("if (mio) .perfil_limpiar()", "stop(e)"),
  `sin candado de una a la vez` = c("if (!is.null(.perfil$activo)) {", "if (FALSE) {"),
  `sin unlink` = c("if (!is.null(.perfil$archivo)) try(unlink(.perfil$archivo), silent = TRUE)", "NULL"),
  `sin Rprof(NULL)` = c(".perfil_detener <- function() try(.perfil$rprof(NULL), silent = TRUE)", ".perfil_detener <- function() NULL"),
  `sin el interruptor` = c("!v %in% c(\"0\", \"no\", \"false\", \"off\", \"apagado\")", "TRUE"),
  `sin los N minutos` = c("if (!is.na(.perfil$ultimo) &&", "if (FALSE &&"),
  `sin cancelar el tope` = c("if (is.function(.perfil$cancelar_tope)) try(.perfil$cancelar_tope(), silent = TRUE)", "NULL"))
for (nm in names(MUT)) ok(sprintf("mutante atrapado -- %s", nm), cae(mutante(MUT[[nm]][1], MUT[[nm]][2]), TODOS))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
