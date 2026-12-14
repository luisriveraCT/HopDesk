# =============================================================================
# tests/test_t171_apertura.R
# T171 (P1-P4, P6): the tables a session could not read when it opened
# (R/apertura_lecturas.R; the hook in .s3_write(), R/persistence.R; Phase 2
# in app.R). Before, a failed S3 read at the opening was an empty table in the
# session with no notice, and a save of the session's whole copy wrote it.
#   A  apertura_cargar(): a timeout or a 403 under the load marks the table
#      (its full key); a read that worked, or a 404 S3 confirms, marks
#      nothing. The value goes into the session as always, read or not.
#   B  apertura_fin_fase2(): nothing marked, nothing at all; else ONE notice
#      naming the tables (dictionary), one log line with the full keys, and
#      ONE retry programmed in 10 s; a closed session is not retried.
#   C  the write gate (P4): a save of the session's whole copy of a marked
#      key stops with class s3_no_leida and writes nothing; a save inside a
#      write operation (`base` -> modificar_tabla) goes, and the mark STAYS
#      (the session's copy is still the empty one); another key, another
#      session, or no session at all: as before.
#   D  the retry (P3): S3 back -> the table goes into the session, the mark
#      goes, "ya se leyeron", and the whole-copy save goes; S3 still failing
#      -> it stays marked, "siguen sin leerse", and no further retry reads S3.
#   E  app.R: every load of Phase 2 goes through .f2() (the Agenda keeps its
#      own strict path); apertura_fin_fase2() runs after the last load and
#      before "Phase 2 done"; a table not read stays out of the process cache
#      (the block evaluated with a mark on moves); the file is sourced once;
#      .s3_write() asks the gate before the net and the offline queue; every
#      table named has its name in both dictionaries.
# In-memory S3 (tests/helpers/s3_memoria.R); shiny's MockShinySession for the
# session; notices recorded by swapping .apertura_avisar().
# Mutants (tests/... t171_mutantes): see the T171 LISTO report.
#
# Run from project root:  Rscript --vanilla tests/test_t171_apertura.R
# =============================================================================
cat("=== test_t171_apertura ===\n\n")
suppressPackageStartupMessages(library(shiny))
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n") }
}
source("tests/helpers/s3_memoria.R")                       # CLIENT_ID = acme; R/persistence.R; S3_KEYS
suppressMessages(sys.source("R/i18n.R", envir = globalenv()))
suppressMessages(sys.source("R/apertura_lecturas.R", envir = globalenv()))
options(hopdesk.idioma = "es")

CID   <- "acme"
full  <- function(key, cid = CID) paste0(cid, "/", key)
NOTAS <- full(S3_KEYS$notes); ETIQ <- full(S3_KEYS$tags)
notas <- function(ids) .normalize(tibble::tibble(id = ids, ledger = "AR", title = paste("nota", ids)), .schema_notes)
q <- function(expr) suppressWarnings(suppressMessages(expr))
AVISOS <- list()
.apertura_avisar <- function(session, texto, tipo = "warning", duracion = 15)
  AVISOS[[length(AVISOS) + 1L]] <<- list(texto = texto, tipo = tipo)
nueva_sesion <- function() MockShinySession$new()
en_sesion <- function(s, expr) withReactiveDomain(s, isolate(expr))
cargar_notas <- function() tryCatch(load_notes(client_id = CID), error = function(e) NULL)
cargar_etiq  <- function() tryCatch(load_tags(client_id = CID), error = function(e) NULL)
reiniciar <- function() { s3_memoria_reset(); AVISOS <<- list() }

cat("== A. apertura_cargar(): solo una lectura fallida marca la tabla ==\n")
reiniciar()
.mem[[NOTAS]] <- notas(c("n1", "n2", "n3"))
s <- nueva_sesion(); rv <- reactiveVal(NULL)
q(apertura_cargar(s, "notes", cargar_notas, rv))
ok("A1 una lectura que funciona no marca nada y pone la tabla", apertura_leida(s, "notes") && nrow(isolate(rv())) == 3L)
.mem_falla <- NOTAS
s <- nueva_sesion(); rv <- reactiveVal(NULL)
q(apertura_cargar(s, "notes", cargar_notas, rv))
ok("A2 un timeout marca la tabla con su llave completa",
   !apertura_leida(s, "notes") && identical(.apertura_llaves(s), NOTAS), paste(.apertura_llaves(s), collapse = ","))
ok("A3 ... y la sesion recibe la tabla vacia, como siempre (los modulos esperan un data.frame)",
   is.data.frame(isolate(rv())) && nrow(isolate(rv())) == 0L)
.mem_falla <- character(); .mem_prohibido <- ETIQ; .mem[[ETIQ]] <- .schema_tags()
s <- nueva_sesion()
q(apertura_cargar(s, "tags", cargar_etiq, function(v) NULL))
ok("A4 un 403 tambien marca", identical(apertura_no_leidas(s), "tags"))
.mem_prohibido <- character(); rm(list = ETIQ, envir = .mem)
s <- nueva_sesion()
q(apertura_cargar(s, "tags", cargar_etiq, function(v) NULL))
ok("A5 un 404 que S3 confirma (la tabla de verdad no existe) no marca", !length(apertura_no_leidas(s)))
.mem_falla <- NOTAS
v6 <- tryCatch(q(apertura_cargar(NULL, "notes", cargar_notas, function(v) NULL)), error = function(e) e)
ok("A6 sin sesion (un job) no hay registro donde marcar: carga como siempre y no falla",
   is.data.frame(v6) && nrow(v6) == 0L)
.mem_falla <- character()

cat("\n== B. Al terminar la fase 2: un aviso, una linea y un reintento ==\n")
reiniciar()
s <- nueva_sesion(); prog <- list()
programar <- function(f, seg) prog[[length(prog) + 1L]] <<- list(f = f, seg = seg)
q(apertura_fin_fase2(s, programar = programar))
ok("B1 sin tablas marcadas: ni aviso ni reintento", !length(AVISOS) && !length(prog))
.mem[[NOTAS]] <- notas("n1"); .mem[[ETIQ]] <- .schema_tags()   # they exist: a failed read is not a 404
.mem_falla <- c(NOTAS, ETIQ)
q(apertura_cargar(s, "notes", cargar_notas, function(v) NULL))
q(apertura_cargar(s, "tags", cargar_etiq, function(v) NULL))
linea <- character()
withCallingHandlers(apertura_fin_fase2(s, programar = programar),
                    message = function(m) { linea <<- c(linea, conditionMessage(m)); invokeRestart("muffleMessage") })
ok("B2 un solo aviso que nombra las dos tablas con su nombre del diccionario",
   length(AVISOS) == 1L && grepl("Notas", AVISOS[[1]]$texto, fixed = TRUE) && grepl("Etiquetas", AVISOS[[1]]$texto, fixed = TRUE),
   if (length(AVISOS)) AVISOS[[1]]$texto)
ok("B3 la linea del registro trae las llaves completas",
   any(grepl("[LOAD] no leídas (T171): ", linea, fixed = TRUE) & grepl(NOTAS, linea, fixed = TRUE) & grepl(ETIQ, linea, fixed = TRUE)),
   paste(linea, collapse = " | "))
ok("B4 un solo reintento, a los 10 s", length(prog) == 1L && identical(prog[[1]]$seg, 10))
cerrada <- nueva_sesion(); prog <- list(); AVISOS <- list()
q(apertura_cargar(cerrada, "notes", cargar_notas, function(v) NULL))
q(apertura_fin_fase2(cerrada, programar = programar))
cerrada$close(); .mem_falla <- character(); AVISOS <- list()
# Without a programmed retry B5 would pass without testing anything, and prog[[1]] would
# crash the whole file: B5a checks the retry exists and the call is guarded.
ok("B5a la sesion que luego se cierra tambien tenia su reintento programado", length(prog) == 1L)
if (length(prog)) q(prog[[1]]$f())
ok("B5 una sesion que ya se cerro no se reintenta", !apertura_leida(cerrada, "notes") && !length(AVISOS))
# B6: a client jump (or a forced exit, which is a jump home) between the end of
# Phase 2 and the retry cancels it. Phase 2's loads close over the HOME client:
# the retry would put that table into the session under the client jumped to
# and lift its mark (the CM38 mix-up).
reiniciar()
.mem[[NOTAS]] <- notas("n1")
puestas_b <- list(); poner_b <- function(v) puestas_b[[length(puestas_b) + 1L]] <<- v
s <- nueva_sesion(); prog <- list(); .mem_falla <- NOTAS
q(apertura_cargar(s, "notes", cargar_notas, poner_b))
q(apertura_fin_fase2(s, programar = programar))
.mem_falla <- character(); puestas_b <- list(); AVISOS <- list()
q(apertura_salto(s))
if (length(prog)) q(prog[[1]]$f())
# T175: the jump also drops the marks of the context left -- it loads every
# table again and marks again what fails (tests/test_t175_salto.R).
ok("B6 un salto de cliente antes del reintento lo cancela: no pone nada, no avisa y la marca del contexto anterior se va",
   length(prog) == 1L && !length(puestas_b) && apertura_leida(s, "notes") && !length(AVISOS))
# B7: the same without the jump: the programmed retry does run (B6 is not
# passing because the retry never does anything).
s <- nueva_sesion(); prog <- list(); .mem_falla <- NOTAS
q(apertura_cargar(s, "notes", cargar_notas, poner_b))
q(apertura_fin_fase2(s, programar = programar))
.mem_falla <- character(); puestas_b <- list(); AVISOS <- list()
if (length(prog)) q(prog[[1]]$f())
ok("B7 sin salto, el reintento programado si corre: pone la tabla y quita la marca",
   length(prog) == 1L && length(puestas_b) == 1L && nrow(puestas_b[[1]]) == 1L && apertura_leida(s, "notes"))
ok("B8 apertura_salto() sin sesion (un job) no falla",
   is.null(tryCatch(apertura_salto(NULL), error = function(e) "error")))

cat("\n== C. El candado de escritura (P4) ==\n")
reiniciar()
.mem[[NOTAS]] <- notas(c("n1", "n2", "n3", "n4", "n5"))
s <- nueva_sesion(); rv <- reactiveVal(NULL)
.mem_falla <- NOTAS
q(apertura_cargar(s, "notes", cargar_notas, rv))
.mem_falla <- character()
n0 <- .mem_escrituras
copia <- dplyr::bind_rows(isolate(rv()), notas("n6"))     # the session's empty copy + one new note
r <- en_sesion(s, tryCatch(q(save_notes(copia, client_id = CID)), error = function(e) e))
ok("C1 guardar la copia completa de una tabla marcada se niega con clase s3_no_leida",
   inherits(r, "s3_no_leida") && identical(r$llave, NOTAS), class(r)[1])
ok("C2 ... no escribe nada: S3 conserva sus 5 notas", .mem_escrituras == n0 && nrow(.mem[[NOTAS]]) == 5L)
ok("C3 ... y el mensaje sale del diccionario", identical(conditionMessage(r), tr("comun.carga.no_guardado")))
r2 <- en_sesion(s, tryCatch(q(save_notes(copia, client_id = CID, base = isolate(rv()))), error = function(e) e))
ok("C4 un guardado con base (modificar_tabla, dentro de una operacion) pasa: 6 notas en S3",
   !inherits(r2, "error") && nrow(.mem[[NOTAS]]) == 6L, if (inherits(r2, "error")) conditionMessage(r2))
ok("C5 ... y la marca se queda: la copia de la sesion sigue siendo la vacia", !apertura_leida(s, "notes"))
r3 <- en_sesion(s, tryCatch(q(save_notes(copia, client_id = CID)), error = function(e) e))
ok("C6 ... asi que la copia completa se sigue negando", inherits(r3, "s3_no_leida") && nrow(.mem[[NOTAS]]) == 6L)
una_etiqueta <- .normalize(tibble::tibble(ledger = "AR", Empresa = "E1", Moneda = "MXN", Documento = "F1", tag = "urgent"), .schema_tags)
r4 <- en_sesion(s, tryCatch(q(save_tags(una_etiqueta, client_id = CID)), error = function(e) e))
ok("C7 otra llave, no marcada, se guarda como antes", !inherits(r4, "error") && exists(ETIQ, envir = .mem))
otra <- nueva_sesion()
r5 <- en_sesion(otra, tryCatch(q(save_notes(notas(c("n1", "n2", "n3", "n4", "n5", "n6", "n7")), client_id = CID)), error = function(e) e))
ok("C8 otra sesion, sin marca, guarda la misma llave", !inherits(r5, "error") && nrow(.mem[[NOTAS]]) == 7L)
r6 <- tryCatch(q(save_notes(notas(c("n1", "n2", "n3", "n4", "n5", "n6", "n7", "n8")), client_id = CID)), error = function(e) e)
ok("C9 sin sesion (un job, un script) se guarda como antes", !inherits(r6, "error") && nrow(.mem[[NOTAS]]) == 8L)

cat("\n== D. El reintento (P3) ==\n")
reiniciar()
.mem[[NOTAS]] <- notas(c("n1", "n2", "n3")); .mem[[ETIQ]] <- .schema_tags()
s <- nueva_sesion(); rv_n <- reactiveVal(NULL); rv_t <- reactiveVal(NULL)
.mem_falla <- c(NOTAS, ETIQ)
q(apertura_cargar(s, "notes", cargar_notas, rv_n)); q(apertura_cargar(s, "tags", cargar_etiq, rv_t))
.mem_falla <- ETIQ                                        # notes are back; tags still fail
assign(NOTAS, notas("viejo"), envir = .s3_preload_cache)  # another session's batch left an older copy
AVISOS <- list()
r <- q(apertura_reintentar(s))
ok("D1 la tabla que ya se lee entra a la sesion, leida de S3 (no la copia vieja de la cache de precarga)",
   nrow(isolate(rv_n())) == 3L && !"viejo" %in% isolate(rv_n())$id)
ok("D2 ... pierde su marca; la que sigue fallando la conserva",
   apertura_leida(s, "notes") && !apertura_leida(s, "tags") && identical(r$ya, "notes") && identical(r$siguen, "tags"))
ok("D3 un aviso de lo que ya se leyo y otro de lo que sigue sin leerse",
   length(AVISOS) == 2L && grepl("Notas", AVISOS[[1]]$texto, fixed = TRUE) && grepl("Etiquetas", AVISOS[[2]]$texto, fixed = TRUE) &&
     identical(AVISOS[[2]]$tipo, "error"))
n0 <- .mem_escrituras
r7 <- en_sesion(s, tryCatch(q(save_notes(dplyr::bind_rows(isolate(rv_n()), notas("n4")), client_id = CID)), error = function(e) e))
ok("D4 ya leida, la copia completa se guarda", !inherits(r7, "error") && nrow(.mem[[NOTAS]]) == 4L && .mem_escrituras == n0 + 1L)
lecturas <- 0L
e_t <- get("tags", envir = .apertura_registro(s))
e_t$cargar <- function() { lecturas <<- lecturas + 1L; cargar_etiq() }
assign("tags", e_t, envir = .apertura_registro(s))
.mem_falla <- character(); AVISOS <- list()
r8 <- q(apertura_reintentar(s))
ok("D5 no hay un segundo reintento: no vuelve a leer S3 y la tabla sigue marcada",
   lecturas == 0L && !apertura_leida(s, "tags") && !length(r8$ya) && !length(AVISOS))

cat("\n== E. app.R y .s3_write() ==\n")
app_txt <- readLines("app.R", warn = FALSE, encoding = "UTF-8")
ex_app  <- parse("app.R", keep.source = FALSE)
buscar <- function(ex, cabeza, pista) {
  hallado <- NULL
  visitar <- function(e) {
    if (!is.null(hallado) || !is.call(e)) return(invisible())
    if (is.name(e[[1]]) && identical(as.character(e[[1]]), cabeza) &&
        any(grepl(pista, deparse(e, width.cutoff = 500L), fixed = TRUE))) { hallado <<- e; return(invisible()) }
    for (i in seq_along(e)[-1]) tryCatch({ x <- e[[i]]; if (!is.null(x)) visitar(x) }, error = function(err) NULL)
  }
  for (e in ex) visitar(e)
  hallado
}
fase2 <- buscar(ex_app, "observe", "Phase 2 start")
ok("E0 el observador de la fase 2 se encuentra en app.R", !is.null(fase2))
# Every call to a load_*() in Phase 2, and whether it sits inside .f2().
cargas <- list(); tablas_f2 <- character()
recorrer <- function(e, dentro = FALSE) {
  if (!is.call(e)) return(invisible())
  cab <- if (is.name(e[[1]])) as.character(e[[1]]) else ""
  if (identical(cab, ".f2")) { dentro <- TRUE; if (is.character(e[[2]])) tablas_f2 <<- c(tablas_f2, e[[2]]) }
  if (startsWith(cab, "load_")) cargas[[length(cargas) + 1L]] <<- list(f = cab, dentro = dentro)
  for (i in seq_along(e)[-1]) tryCatch({ x <- e[[i]]; if (!is.null(x)) recorrer(x, dentro) }, error = function(err) NULL)
}
recorrer(fase2)
fuera <- vapply(Filter(function(c) !c$dentro && !startsWith(c$f, "load_pagar_hoy"), cargas), function(c) c$f, character(1))
ok("E1 cada load_*() de la fase 2 va dentro de .f2() (la Agenda conserva su lectura estricta)",
   length(cargas) >= 27L && !length(fuera), paste(fuera, collapse = ", "))
ok("E2 las 27 tablas, cada una una vez", length(tablas_f2) == 27L && !anyDuplicated(tablas_f2), paste(tablas_f2, collapse = ","))
es <- i18n_dict("es"); en <- i18n_dict("en")
sin_nombre <- tablas_f2[!paste0("comun.carga.tabla.", tablas_f2) %in% intersect(names(es), names(en))]
ok("E3 cada tabla tiene su nombre en los dos diccionarios", !length(sin_nombre), paste(sin_nombre, collapse = ","))
i_fin  <- grep("apertura_fin_fase2(session)", app_txt, fixed = TRUE)
i_done <- grep("[LOAD] Phase 2 done", app_txt, fixed = TRUE)
i_f2   <- grep('.f2("', app_txt, fixed = TRUE)
ok("E4 apertura_fin_fase2() corre una vez, despues de la ultima carga y antes de 'Phase 2 done'",
   length(i_fin) == 1L && length(i_done) == 1L && i_fin > max(i_f2) && i_fin < i_done)
ok("E5 app.R carga R/apertura_lecturas.R una vez, arriba",
   sum(startsWith(app_txt, 'source("R/apertura_lecturas.R")')) == 1L)
# The process-cache block, evaluated with moves marked: moves stays out.
i0 <- grep(".leida <- function(tabla) apertura_leida(session, tabla)", app_txt, fixed = TRUE)
i1 <- grep('.cache_set("conciliacion"', app_txt, fixed = TRUE)
ok("E6 el bloque de la cache del proceso se encuentra", length(i0) == 1L && length(i1) == 1L && i1 > i0)
puestas <- character()
entorno <- new.env(parent = globalenv())
entorno$cid_lo <- CID; entorno$crudo <- function(x) x; entorno$session <- nueva_sesion()
for (rvn in c("moves_db", "notes_df", "tags_db", "manual_inv", "sap_ov_db", "interco_v2", "pagar_hoy_db", "abonos_db",
              "papelera_rv", "proveedores_db", "ctas_cuentas", "conciliacion_rv"))
  assign(rvn, function() data.frame(), envir = entorno)
entorno$.cache_set <- function(key, value, client_id = NULL) puestas <<- c(puestas, key)
.mem[[full(S3_KEYS$moves)]] <- .schema_moves(); .mem_falla <- full(S3_KEYS$moves)
q(apertura_cargar(entorno$session, "moves", function() tryCatch(load_moves(client_id = CID), error = function(e) NULL), function(v) NULL))
.mem_falla <- character()
eval(parse(text = app_txt[i0:i1]), entorno)
ok("E7 una tabla no leida no entra a la cache del proceso (load_moves() la leeria antes que S3); las demas si",
   !"moves" %in% puestas && all(c("notes", "tags", "pagar_hoy", "conciliacion") %in% puestas) && length(puestas) == 11L,
   paste(puestas, collapse = ","))
# .s3_write(): the gate before the net and the offline queue.
cuerpo <- deparse(.s3_write, width.cutoff = 500L)
i_gate <- grep("apertura_escritura_permitida(full_key)", cuerpo, fixed = TRUE)
i_red  <- grep(".s3_red_revisar(", cuerpo, fixed = TRUE)
i_cola <- grep(".queue_stage_entry(", cuerpo, fixed = TRUE)
ok("E8 .s3_write() pregunta al candado antes de la red y de la cola sin conexion",
   length(i_gate) == 1L && length(i_red) >= 1L && length(i_cola) >= 1L && i_gate < min(i_red) && i_gate < min(i_cola))
# The client-jump observer (Stage 4.4) cancels the retry before it loads anything.
salto <- buscar(ex_app, "observeEvent", "Switching to client context")
cuerpo_salto <- if (is.null(salto)) character() else deparse(salto[[3]], width.cutoff = 500L)
i_salto <- grep("apertura_salto(session)", cuerpo_salto, fixed = TRUE)
i_ctx   <- grep("^\\s*\\.ctx_load\\(", cuerpo_salto)
ok("E9 el observador del salto llama a apertura_salto(session) una vez, antes de su primera carga",
   !is.null(salto) && length(i_salto) == 1L && length(i_ctx) >= 1L && i_salto < min(i_ctx))
# The forced exits (access revoked, grace over: R/tiers_module.R) set
# shared$jump_client_id(NULL), a jump home: the same reactiveVal that observer
# watches, with ignoreNULL = FALSE, so they go through apertura_salto() too.
tiers_txt <- readLines("R/tiers_module.R", warn = FALSE, encoding = "UTF-8")
ok("E10 las salidas forzadas (revocado, gracia terminada) son un salto a casa por el mismo observador",
   !is.null(salto) && identical(deparse(salto[[2]]), "jump_client_id()") && identical(salto$ignoreNULL, FALSE) &&
   any(grepl("^\\s*jump_client_id\\s*=\\s*jump_client_id,", app_txt)) &&
   sum(grepl("shared$jump_client_id(NULL)", tiers_txt, fixed = TRUE)) >= 2L)

s3_memoria_restaurar()
cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
