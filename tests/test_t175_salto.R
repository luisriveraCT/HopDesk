# =============================================================================
# tests/test_t175_salto.R
# T175: the client jump (app.R, Stage 4.4) goes through the opening's
# mechanism (R/apertura_lecturas.R, T171). Before, CM38 only saw a failure
# when the loader stop()ped; 23 of the jump's loads turn a failed read into an
# empty table and said "OK", unmarked, so a save of the session's whole copy
# wrote that empty table into the client jumped to.
#   A  salto_cargar(): a read that fails -- swallowed by the loader or a
#      stop() -- marks the table with the full key of the client jumped to;
#      the reactive never keeps the previous client's rows (CM38's empty
#      copy, `vacio`, `valor`); interco_v2, which said "OK", is marked now.
#   B  the gate: the session's whole copy of that key is refused; the same
#      table of another client, and a save inside an operation, go.
#   C  the jump: apertura_salto() drops the marks of the context left and
#      counts the jump; apertura_fin_salto(): one notice, one [CTX] line, one
#      retry in 10 s that reads the client jumped to; a second jump cancels it.
#   D  P8: a SAP snapshot S3 answers 403 for stop()s (it read as "no data");
#      404 is NULL; one that is there is read.
#   E  P7 and the opening's hole: the group config of the opening goes
#      through apertura_cargar(); shared$tabla_no_leida() (app.R) sees a
#      table not read at the OPENING, and the five readers ask it.
#   F  structure: every load of the jump names its table (both dictionaries);
#      every table of Phase 2 is reloaded by the jump; apertura_fin_salto()
#      after the last load; the SAP cache only with both ledgers read; no
#      ctx_no_cargadas left.
# In-memory S3 (tests/helpers/s3_memoria.R); shiny's MockShinySession; notices
# recorded by swapping .apertura_avisar().
# Run from project root:  Rscript --vanilla tests/test_t175_salto.R
# =============================================================================
cat("=== test_t175_salto ===\n\n")
suppressPackageStartupMessages(library(shiny))
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n") }
}
source("tests/helpers/s3_memoria.R")                       # CLIENT_ID = acme; R/persistence.R; S3_KEYS
for (e in parse("R/global.R"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(as.character(e[[2]]), "S3_KEYS_CRITICAL"))
    eval(e, globalenv())
suppressMessages(sys.source("R/i18n.R", envir = globalenv()))
suppressMessages(sys.source("R/apertura_lecturas.R", envir = globalenv()))
options(hopdesk.idioma = "es")

A <- "acme"; B <- "beta"
full  <- function(key, cid) paste0(cid, "/", key)
notas <- function(ids) .normalize(tibble::tibble(id = ids, ledger = "AR", title = paste("nota", ids)), .schema_notes)
q <- function(expr) suppressWarnings(suppressMessages(expr))
AVISOS <- list()
.apertura_avisar <- function(session, texto, tipo = "warning", duracion = 15)
  AVISOS[[length(AVISOS) + 1L]] <<- list(texto = texto, tipo = tipo)
nueva_sesion <- function() MockShinySession$new()
en_sesion <- function(s, expr) withReactiveDomain(s, isolate(expr))
reiniciar <- function() { s3_memoria_reset(); AVISOS <<- list() }
prog <- list()
programar <- function(f, seg) prog[[length(prog) + 1L]] <<- list(f = f, seg = seg)
IC_VACIO <- list(ar_prefix = "C", ap_prefix = "P", rfcs = character(), companies = list())
NB <- full(S3_KEYS$notes, B); NA_ <- full(S3_KEYS$notes, A)

cat("== A. salto_cargar(): una tabla del salto ==\n")
reiniciar()
.mem[[NB]] <- notas(c("b1", "b2"))
s <- nueva_sesion(); rv <- reactiveVal(notas(c("a1", "a2", "a3")))   # client A's notes in the session
q(salto_cargar(s, "notes", function() load_notes(client_id = B), rv))
ok("A1 una lectura que funciona pone la tabla de B y no marca nada",
   apertura_leida(s, "notes") && identical(sort(isolate(rv())$id), c("b1", "b2")))
.mem_falla <- NB
s <- nueva_sesion(); rv <- reactiveVal(notas(c("a1", "a2", "a3")))
q(salto_cargar(s, "notes", function() load_notes(client_id = B), rv))
ok("A2 una lectura que falla SIN error (el loader la vuelve tabla vacia) marca la tabla con la llave completa de B",
   !apertura_leida(s, "notes") && identical(.apertura_llaves(s), NB), paste(.apertura_llaves(s), collapse = ","))
ok("A3 ... y la sesion nunca conserva las filas de A", is.data.frame(isolate(rv())) && nrow(isolate(rv())) == 0L)
# A strict load, as .estricto() does it in the jump: the strict read stop()s.
estricto_notas <- function() { .s3_leer_para_escribir(S3_KEYS$notes, B); load_notes(client_id = B) }
s <- nueva_sesion(); rv <- reactiveVal(notas(c("a1", "a2")))
q(salto_cargar(s, "notes", estricto_notas, rv))
e4 <- tryCatch(get("notes", envir = .apertura_registro(s)), error = function(e) NULL)
ok("A4 una carga estricta que lanza un error marca la tabla, con la llave que anoto el registro",
   !is.null(e4) && !is.null(e4$error) && identical(e4$llaves, NB))
ok("A5 ... y deja la copia vacia de la CM38: las columnas de la tabla, ninguna fila de A",
   nrow(isolate(rv())) == 0L && identical(names(isolate(rv())), names(notas("x"))))
.mem_falla <- character()
s <- nueva_sesion(); rv <- reactiveVal(list(group_name = "Grupo A"))
q(salto_cargar(s, "group_config", function() stop("S3 caido"), rv, vacio = list(group_name = "")))
ok("A6 con `vacio`, un error deja ese vacio; sin llave en el registro, la tabla se marca igual",
   identical(isolate(rv()), list(group_name = "")) && !apertura_leida(s, "group_config") && !length(.apertura_llaves(s)))
s <- nueva_sesion(); rv <- reactiveVal(list(cliente = "A"))
q(salto_cargar(s, "interco_v2", function() load_interco_v2(client_id = B), rv,
               vacio = IC_VACIO, valor = function(v) v %||% IC_VACIO))
ok("A7 interco sin archivo (404): la estructura vacia, sin marca", identical(isolate(rv()), IC_VACIO) && apertura_leida(s, "interco_v2"))
IC_B <- full(S3_KEYS$interco_v2, B)
reiniciar()   # A7's 404 left the key in the missing cache: A8 must reach S3
.mem[[IC_B]] <- list(ar_prefix = "C", ap_prefix = "P", companies = list(list(rfc = "X")))
.mem_falla <- IC_B
s <- nueva_sesion(); rv <- reactiveVal(list(cliente = "A"))
q(salto_cargar(s, "interco_v2", function() load_interco_v2(client_id = B), rv,
               vacio = IC_VACIO, valor = function(v) v %||% IC_VACIO))
ok("A8 interco con una lectura fallida: la estructura vacia, y ahora si queda marcada con su llave (antes decia «OK»)",
   identical(isolate(rv()), IC_VACIO) && !apertura_leida(s, "interco_v2") && identical(.apertura_llaves(s), IC_B))
.mem_falla <- character()

cat("\n== B. El candado con la llave del cliente al que se salto ==\n")
reiniciar()
.mem[[NB]] <- notas(c("b1", "b2", "b3")); .mem[[NA_]] <- notas("a1")
s <- nueva_sesion(); rv <- reactiveVal(NULL); .mem_falla <- NB
q(salto_cargar(s, "notes", function() load_notes(client_id = B), rv)); .mem_falla <- character()
r <- en_sesion(s, tryCatch(q(save_notes(dplyr::bind_rows(isolate(rv()), notas("b9")), client_id = B)), error = function(e) e))
ok("B1 la copia completa de la llave de B se niega (s3_no_leida) y S3 conserva sus 3 notas",
   inherits(r, "s3_no_leida") && identical(r$llave, NB) && nrow(.mem[[NB]]) == 3L, class(r)[1])
r2 <- en_sesion(s, tryCatch(q(save_notes(notas(c("a1", "a2")), client_id = A)), error = function(e) e))
ok("B2 la misma tabla de otro cliente (A) se guarda como antes", !inherits(r2, "error") && nrow(.mem[[NA_]]) == 2L)
r3 <- en_sesion(s, tryCatch(q(save_notes(dplyr::bind_rows(isolate(rv()), notas("b9")), client_id = B, base = isolate(rv()))),
                            error = function(e) e))
ok("B3 un guardado dentro de una operacion (con base) pasa: 4 notas en B",
   !inherits(r3, "error") && nrow(.mem[[NB]]) == 4L, if (inherits(r3, "error")) conditionMessage(r3))

cat("\n== C. El salto: empieza sin marcas, termina con un aviso y un reintento ==\n")
reiniciar()
.mem[[NA_]] <- notas(c("a1", "a2")); .mem[[NB]] <- notas("b1")
s <- nueva_sesion(); rv <- reactiveVal(NULL); prog <- list()
.mem_falla <- NA_                                          # the opening (client A) could not read the notes
q(apertura_cargar(s, "notes", function() tryCatch(load_notes(client_id = A), error = function(e) NULL), rv))
ok("C0 (la apertura marco las notas de A)", !apertura_leida(s, "notes"))
.mem_falla <- NB
q(apertura_salto(s))
ok("C1 al empezar el salto se van las marcas del contexto anterior, y el salto queda contado",
   !length(apertura_no_leidas(s)) && identical(.apertura_saltos(s), 1L))
q(salto_cargar(s, "notes", function() load_notes(client_id = B), rv))
AVISOS <- list(); linea <- character()
withCallingHandlers(apertura_fin_salto(s, programar = programar),
                    message = function(m) { linea <<- c(linea, conditionMessage(m)); invokeRestart("muffleMessage") })
ok("C2 un solo aviso, que nombra la tabla, y una linea [CTX] con la llave de B",
   length(AVISOS) == 1L && grepl("Notas", AVISOS[[1]]$texto, fixed = TRUE) &&
     any(grepl("[CTX] no leídas (T175): ", linea, fixed = TRUE) & grepl(NB, linea, fixed = TRUE)),
   paste(linea, collapse = " | "))
ok("C3 un solo reintento, a los 10 s", length(prog) == 1L && identical(prog[[1]]$seg, 10))
.mem_falla <- character(); AVISOS <- list()
if (length(prog)) q(prog[[1]]$f())
ok("C4 el reintento lee B, nunca A: la sesion tiene la nota de B y la marca se va",
   identical(isolate(rv())$id, "b1") && apertura_leida(s, "notes"))
s <- nueva_sesion(); rv <- reactiveVal(NULL); prog <- list()
q(apertura_salto(s)); .mem_falla <- NB
q(salto_cargar(s, "notes", function() load_notes(client_id = B), rv))
q(apertura_fin_salto(s, programar = programar))
q(apertura_salto(s))                                       # another jump before the retry
puesto <- isolate(rv()); .mem_falla <- character(); AVISOS <- list()
if (length(prog)) q(prog[[1]]$f())
ok("C5 un segundo salto antes del reintento lo cancela: no pone nada ni avisa",
   length(prog) == 1L && identical(isolate(rv()), puesto) && !length(AVISOS))
s <- nueva_sesion(); prog <- list(); AVISOS <- list()
q(apertura_salto(s)); q(salto_cargar(s, "notes", function() load_notes(client_id = B), reactiveVal(NULL)))
q(apertura_fin_salto(s, programar = programar))
ok("C6 un salto sin fallas: ni aviso ni reintento", !length(AVISOS) && !length(prog))
s <- nueva_sesion(); prog <- list(); rv <- reactiveVal(list(group_name = "Grupo A"))
q(apertura_salto(s))
q(salto_cargar(s, "group_config", function() stop("S3 caido"), rv, vacio = list(group_name = "")))
q(apertura_fin_salto(s, programar = programar)); AVISOS <- list()
if (length(prog)) q(prog[[1]]$f())
ok("C7 una carga que en el reintento vuelve a lanzar un error se queda marcada, no pone nada y pide recargar",
   length(prog) == 1L && !apertura_leida(s, "group_config") && identical(isolate(rv()), list(group_name = "")) &&
     length(AVISOS) == 1L && identical(AVISOS[[1]]$tipo, "error"))

cat("\n== D. P8: la foto de SAP que no se pudo leer no es «sin datos» ==\n")
reiniciar()
app_ex <- parse("app.R", keep.source = FALSE, encoding = "UTF-8")
buscar <- function(ex, prueba) {
  hallado <- NULL
  visitar <- function(e) {
    if (!is.null(hallado) || !is.call(e)) return(invisible())
    if (isTRUE(prueba(e))) { hallado <<- e; return(invisible()) }
    for (i in seq_along(e)[-1]) tryCatch({ x <- e[[i]]; if (!is.null(x) && is.call(x)) visitar(x) }, error = function(err) NULL)
  }
  for (e in ex) visitar(e)
  hallado
}
asig_snap <- buscar(app_ex, function(e) identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name(".load_sap_snapshot_for_client")))
ok("D0 .load_sap_snapshot_for_client() se encuentra en app.R", !is.null(asig_snap))
ent_snap <- new.env(parent = globalenv())
if (!is.null(asig_snap)) eval(asig_snap, ent_snap)
SNAP <- full(S3_KEYS_CRITICAL$sap_snap_ar, B)
.mem[[SNAP]] <- list(data = data.frame(x = 1:2), saved_at = Sys.time())
r <- tryCatch(q(ent_snap$.load_sap_snapshot_for_client("AR", B)), error = function(e) e)
ok("D1 una foto que existe se lee", is.list(r) && !inherits(r, "error") && nrow(r$data) == 2L)
.mem_prohibido <- SNAP
r <- tryCatch(q(ent_snap$.load_sap_snapshot_for_client("AR", B)), error = function(e) e)
ok("D2 una foto que S3 responde con 403 lanza un error (antes era «sin datos»): el salto la marca",
   inherits(r, "error"))
.mem_prohibido <- character(); rm(list = SNAP, envir = .mem)
r <- tryCatch(q(ent_snap$.load_sap_snapshot_for_client("AR", B)), error = function(e) e)
ok("D3 una foto que no existe (404) es NULL: sin datos, sin error", is.null(r))

cat("\n== E. P7 y el hueco de la apertura ==\n")
reiniciar()
obs1b <- buscar(app_ex, function(e) identical(e[[1]], as.name("observe")) &&
                  any(grepl("Phase 1b group_config", deparse(e, width.cutoff = 500L), fixed = TRUE)))
t1b <- if (is.null(obs1b)) "" else paste(deparse(obs1b, width.cutoff = 500L), collapse = "\n")
p_ac <- regexpr('apertura_cargar(session, "group_config"', t1b, fixed = TRUE)
p_lg <- gregexpr("load_group_config(", t1b, fixed = TRUE)[[1]]
ok("E1 la configuracion del grupo de la apertura pasa por apertura_cargar(); su poner sube el tema",
   p_ac > 0 && length(p_lg) == 1L && p_lg[1] > p_ac && grepl("tema_cargado(tema_cargado() + 1L)", t1b, fixed = TRUE))
# shared$tabla_no_leida, as app.R defines it, with a session that could not
# read the policy catalog at the OPENING (Phase 2: apertura_cargar).
def_tnl <- buscar(app_ex, function(e) !is.null(names(e)) && "tabla_no_leida" %in% names(e))
ent_tnl <- new.env(parent = globalenv())
s <- nueva_sesion(); ent_tnl$session <- s
CAT_A <- full(S3_KEYS$policy_catalog, A); .mem[[CAT_A]] <- data.frame(id = "p1"); .mem_falla <- CAT_A
q(apertura_cargar(s, "policy_catalog", function() tryCatch(load_policy_catalog(client_id = A), error = function(e) NULL), function(v) NULL))
.mem_falla <- character()
tnl <- if (is.null(def_tnl)) NULL else eval(def_tnl[["tabla_no_leida"]], ent_tnl)
ok("E2 shared$tabla_no_leida() ve el catalogo que no se leyo al ABRIR (antes solo veia los saltos)",
   is.function(tnl) && isTRUE(tnl("policy_catalog")) && identical(tnl("notes"), FALSE))
cuenta <- function(archivo, tabla) sum(grepl(sprintf('shared$tabla_no_leida("%s")', tabla), readLines(archivo, warn = FALSE, encoding = "UTF-8"), fixed = TRUE))
ok("E3 los cinco lectores preguntan a shared$tabla_no_leida(): alias (2), catalogo en Configuracion (2) y en Pasivos (1)",
   cuenta("R/pagar_hoy_module.R", "parte_alias_map") == 2L && cuenta("R/settings/settings_policies.R", "policy_catalog") == 2L &&
     cuenta("R/pasivos_wizard_module.R", "policy_catalog") == 1L)
fuentes <- c("app.R", list.files("R", pattern = "\\.R$", recursive = TRUE, full.names = TRUE))
quedan <- Filter(function(f) any(grepl("ctx_no_cargadas", readLines(f, warn = FALSE, encoding = "UTF-8"), fixed = TRUE)), fuentes)
ok("E4 no queda ctx_no_cargadas en la app", !length(quedan), paste(quedan, collapse = ", "))

cat("\n== F. La estructura del salto ==\n")
salto <- buscar(app_ex, function(e) identical(e[[1]], as.name("observeEvent")) &&
                  any(grepl("Switching to client context", deparse(e, width.cutoff = 500L), fixed = TRUE)))
fase2 <- buscar(app_ex, function(e) identical(e[[1]], as.name("observe")) &&
                  any(grepl("Phase 2 start", deparse(e, width.cutoff = 500L), fixed = TRUE)))
primeros <- function(ex, cabeza) {
  out <- character(); malas <- 0L
  visitar <- function(e) {
    if (!is.call(e)) return(invisible())
    if (identical(e[[1]], as.name(cabeza))) { if (is.character(e[[2]])) out <<- c(out, e[[2]]) else malas <<- malas + 1L }
    for (i in seq_along(e)[-1]) tryCatch({ x <- e[[i]]; if (!is.null(x) && is.call(x)) visitar(x) }, error = function(err) NULL)
  }
  if (!is.null(ex)) visitar(ex)
  list(tablas = out, malas = malas)
}
del_salto <- primeros(salto, ".ctx_load"); de_f2 <- primeros(fase2, ".f2")
tablas_salto <- c(del_salto$tablas, "sap_ar", "sap_ap")
ok("F1 cada carga del salto nombra su tabla (texto)", !is.null(salto) && length(del_salto$tablas) >= 29L && del_salto$malas == 0L,
   sprintf("%d con nombre, %d sin", length(del_salto$tablas), del_salto$malas))
es <- i18n_dict("es"); en <- i18n_dict("en")
sin_nombre <- tablas_salto[!paste0("comun.carga.tabla.", tablas_salto) %in% intersect(names(es), names(en))]
ok("F2 cada tabla del salto tiene su nombre en los dos diccionarios", !length(sin_nombre), paste(sin_nombre, collapse = ","))
faltan <- setdiff(de_f2$tablas, tablas_salto)
ok("F3 cada tabla de la fase 2 la vuelve a cargar el salto (sus marcas se borran y se renuevan)",
   length(de_f2$tablas) == 27L && !length(faltan), paste(faltan, collapse = ","))
cuerpo <- if (is.null(salto)) character() else deparse(salto[[3]], width.cutoff = 500L)
i_fin  <- grep("apertura_fin_salto(session)", cuerpo, fixed = TRUE)
i_ult  <- max(c(grep("^\\s*\\.ctx_load\\(", cuerpo), grep('.ctx_snap("AP")', cuerpo, fixed = TRUE)))
i_log  <- grep('"ctx_load_fallido"', cuerpo, fixed = TRUE)
ok("F4 apertura_fin_salto() corre una vez, despues de la ultima carga y antes de la fila ctx_load_fallido",
   length(i_fin) == 1L && i_fin > i_ult && length(i_log) == 1L && i_fin < i_log)
i_cache <- grep(".sap_cache_set(", cuerpo, fixed = TRUE)
guarda_sap <- if (length(i_cache)) paste(cuerpo[max(1L, i_cache - 3L):i_cache], collapse = " ") else ""
ok("F5 la cache de SAP del proceso solo se siembra con los dos libros leidos",
   length(i_cache) == 1L && grepl('apertura_leida(session, "sap_ar")', guarda_sap, fixed = TRUE) &&
     grepl('apertura_leida(session, "sap_ap")', guarda_sap, fixed = TRUE))
ok("F6 el salto no da su propio aviso de tablas: no queda comun.ctx.no_cargado en app.R ni en los diccionarios",
   !any(grepl("comun.ctx.no_cargado", readLines("app.R", warn = FALSE, encoding = "UTF-8"), fixed = TRUE)) &&
     !any(startsWith(c(names(es), names(en)), "comun.ctx.no_cargado")))

s3_memoria_restaurar()
cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
