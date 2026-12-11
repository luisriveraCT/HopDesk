# =============================================================================
# tests/test_aws1_concurrencia.R
# AWS1 (2026-12-07): a write never wipes what another writer saved between
# its read and its PUT. The read made to write takes the ETag (HEAD before
# GET); .s3_write() sends If-Match / If-None-Match; a 412 is an s3_conflicto
# (no unconditional fallback, no offline queue); modificar_tabla() and the
# sync stamp read again and repeat the change. Over S3 in memory
# (tests/helpers/s3_memoria.R: ETags, HEAD and 412 as S3), never dev nor prod.
#   C1 another writer between A's read and A's write: both rows survive
#   C2 the other writer before EVERY try: s3_conflicto after 3, nothing of A,
#      no fallback upload, nothing queued
#   C3 two creations at once (If-None-Match): both rows survive
#   C4 the ETag goes by operation/session (Velocidad): B's later read never lets A
#      write over a version A did not see
#   C5 a write with no read before it goes as before (no condition)
#   C6 one read, one conditional write: the entry is used up
#   C7 the sync stamp: two bumps at once, neither lost
#   C8 modificar_pasivos_liabilities() retries too
# Counter-proof: on 95dcab50 C1, C2, C3, C4 and C7 fail.
# Run from the repo root: Rscript --vanilla tests/test_aws1_concurrencia.R
# =============================================================================
cat("=== test_aws1_concurrencia ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/s3_memoria.R")
suppressMessages({ source("R/sync_bus.R"); source("R/pasivos_schemas.R"); source("R/pasivos_persistence.R") })
CID <- "acme"; KEY <- "aws1_prueba.rds"; FULL <- paste0(CID, "/", KEY)
esq <- function() tibble::tibble(id = character(), v = character())
fila <- function(id, v = id) tibble::tibble(id = id, v = v)
agrega <- function(id) function(df) dplyr::bind_rows(df, fila(id))
lee <- function(k = FULL) get0(k, envir = .mem, inherits = FALSE)
colas <- 0L; .queue_stage_entry <- function(...) { colas <<- colas + 1L; TRUE }   # counts any staging
silencio <- function(expr) suppressMessages(expr)

# ── C1 ────────────────────────────────────────────────────────────────────────
s3_memoria_reset(); s3_memoria_escribir_otro(FULL, fila("base"))
otro_hecho <- FALSE
.mem_antes_de_escribir <- function(object) if (identical(object, FULL) && !otro_hecho) {
  otro_hecho <<- TRUE; s3_memoria_escribir_otro(FULL, dplyr::bind_rows(lee(), fila("del_otro"))) }
r <- tryCatch(silencio(modificar_tabla(KEY, CID, esq, agrega("de_A"))), error = function(e) e)
.mem_antes_de_escribir <- NULL
ok("C1 otro escribió entre la lectura y el PUT de A: quedan las dos filas (base, del_otro, de_A)",
   !inherits(r, "error") && setequal(lee()$id, c("base", "del_otro", "de_A")))

# ── C2 ────────────────────────────────────────────────────────────────────────
s3_memoria_reset(); s3_memoria_escribir_otro(FULL, fila("base")); colas <- 0L; sub0 <- .mem_subidas
n_otro <- 0L
.mem_antes_de_escribir <- function(object) if (identical(object, FULL)) {
  n_otro <<- n_otro + 1L; s3_memoria_escribir_otro(FULL, dplyr::bind_rows(lee(), fila(sprintf("otro_%d", n_otro)))) }
r <- tryCatch(silencio(modificar_tabla(KEY, CID, esq, agrega("de_A"))), error = function(e) e)
.mem_antes_de_escribir <- NULL
ok("C2 conflicto en cada intento: sale un s3_conflicto tras 3", inherits(r, "s3_conflicto") && identical(n_otro, 3L))
ok("C2 nada de A quedó escrito; lo del otro sí", !"de_A" %in% lee()$id && all(c("otro_1", "otro_2", "otro_3") %in% lee()$id))
ok("C2 ni el respaldo sin condición (put_object) ni la cola offline", identical(.mem_subidas, sub0) && identical(colas, 0L))

# ── C3 ────────────────────────────────────────────────────────────────────────
s3_memoria_reset(); otro_hecho <- FALSE
.mem_antes_de_escribir <- function(object) if (identical(object, FULL) && !otro_hecho) {
  otro_hecho <<- TRUE; s3_memoria_escribir_otro(FULL, fila("alta_del_otro")) }
r <- tryCatch(silencio(modificar_tabla(KEY, CID, esq, agrega("alta_de_A"))), error = function(e) e)
.mem_antes_de_escribir <- NULL
ok("C3 dos altas a la vez (If-None-Match): quedan las dos", !inherits(r, "error") && setequal(lee()$id, c("alta_del_otro", "alta_de_A")))

# ── C4 ────────────────────────────────────────────────────────────────────────
s3_memoria_reset(); s3_memoria_escribir_otro(FULL, fila("base"))
sesion <- function(tok) structure(list(token = tok), class = "fake_session")
# AWS1b: A's read and write are one operation (as the app's writers now);
# B reads in its own operation, in between.
r <- tryCatch(silencio(shiny::withReactiveDomain(sesion("A"), s3_en_escritura(function() {
  .s3_leer_para_escribir(KEY, CID)                                                        # A sees version 1
  s3_memoria_escribir_otro(FULL, dplyr::bind_rows(lee(), fila("del_otro")))               # someone writes
  shiny::withReactiveDomain(sesion("B"), s3_en_escritura(function() .s3_leer_para_escribir(KEY, CID)))   # B sees version 2
  .s3_write(fila("solo_lo_de_A"), KEY, client_id = CID, permitir_reduccion = TRUE)
}))), error = function(e) e)
ok("C4 la escritura de A usa SU ETag (no el de B): 412 y lo del otro sigue ahí",
   inherits(r, "s3_conflicto") && setequal(lee()$id, c("base", "del_otro")))

# ── C5 / C6 ───────────────────────────────────────────────────────────────────
s3_memoria_reset(); s3_memoria_escribir_otro(FULL, fila("base"))
r <- tryCatch(silencio(.s3_write(dplyr::bind_rows(fila("base"), fila("ciega")), KEY, client_id = CID)), error = function(e) e)
ok("C5 una escritura sin lectura previa va como antes (sin condición)", !inherits(r, "error") && "ciega" %in% lee()$id)
silencio(.s3_leer_para_escribir(KEY, CID))
silencio(.s3_write(dplyr::bind_rows(lee(), fila("uno")), KEY, client_id = CID))
s3_memoria_escribir_otro(FULL, dplyr::bind_rows(lee(), fila("otro")))
r <- tryCatch(silencio(.s3_write(dplyr::bind_rows(lee(), fila("dos")), KEY, client_id = CID)), error = function(e) e)
ok("C6 la entrada se usa una vez: la segunda escritura ya no lleva el ETag viejo", !inherits(r, "error") && "dos" %in% lee()$id)

# ── C7 ────────────────────────────────────────────────────────────────────────
s3_memoria_reset()
SV <- paste0(CID, "/", S3_KEYS$sync_versions)
.SYNC_REGISTRY <- list(tabla_a = list(s3_key = "a.rds"), tabla_b = list(s3_key = "b.rds"))
.GlobalEnv$.sync_versiones <- list()
otro_hecho <- FALSE
.mem_antes_de_escribir <- function(object) if (identical(object, SV) && !otro_hecho) {
  otro_hecho <<- TRUE; s3_memoria_escribir_otro(SV, list(tabla_b = 7L)) }
silencio(bump_sync_version("tabla_a", client_id = CID))
.mem_antes_de_escribir <- NULL
sv <- lee(SV)
ok("C7 dos bumps a la vez: el sello queda con los dos (tabla_a y tabla_b = 7 o más)",
   is.list(sv) && isTRUE(sv$tabla_a >= 1L) && isTRUE(sv$tabla_b >= 7L))

# ── C8 ────────────────────────────────────────────────────────────────────────
s3_memoria_reset()
PL <- paste0(CID, "/", S3_KEYS$pasivos_liabilities)
s3_memoria_escribir_otro(PL, data.frame(id = "p1", nombre = "uno", estado = "active", stringsAsFactors = FALSE))
otro_hecho <- FALSE
.mem_antes_de_escribir <- function(object) if (identical(object, PL) && !otro_hecho) {
  otro_hecho <<- TRUE
  s3_memoria_escribir_otro(PL, rbind(lee(PL)[, c("id", "nombre", "estado")], data.frame(id = "p2", nombre = "dos", estado = "active"))) }
save_pasivos_liabilities <- function(df, client_id = NULL, mapa = NULL) { .s3_write(df, S3_KEYS$pasivos_liabilities, client_id = client_id); df }
r <- tryCatch(silencio(modificar_pasivos_liabilities(CID, function(df) { df$nombre[df$id == "p1"] <- "uno editado"; df })), error = function(e) e)
.mem_antes_de_escribir <- NULL
final <- lee(PL)
ok("C8 Pasivos: la edición de A y el pasivo del otro quedan los dos",
   !inherits(r, "error") && setequal(final$id, c("p1", "p2")) && identical(final$nombre[final$id == "p1"], "uno editado"))

# ── C9 / C10: the activity log (app_audit) ───────────────────────────────────
suppressMessages(source("R/app_audit.R"))
log_fila <- function(id) tibble::tibble(id = id, ts = as.POSIXct("2026-12-07 10:00:00", tz = "UTC"), user = "u",
                                        module = "m", action = "a", description = "d", target_id = NA_character_,
                                        s3_key = NA_character_, client_id = CID, metadata = NA_character_)
AK <- .audit_current_key(CID)
s3_memoria_reset(); s3_memoria_escribir_otro(AK, log_fila("viejo"))
.audit_pending[[CID]] <- log_fila("de_A"); otro_hecho <- FALSE
.mem_antes_de_escribir <- function(object) if (identical(object, AK) && !otro_hecho) {
  otro_hecho <<- TRUE; s3_memoria_escribir_otro(AK, dplyr::bind_rows(lee(AK), log_fila("de_otro_proceso"))) }
r1 <- silencio(later::with_temp_loop(.audit_flush_pending(CID)))   # 412: rows back to the queue
.mem_antes_de_escribir <- NULL
r2 <- silencio(later::with_temp_loop(.audit_flush_pending(CID)))   # the retry
ok("C9 log de Actividad: el flush que choca devuelve sus filas y al reintentar quedan las de los dos",
   identical(r1, FALSE) && isTRUE(r2) && setequal(lee(AK)$id, c("viejo", "de_otro_proceso", "de_A")))

real_max_a <- .MAX_AUDIT_ROWS; .MAX_AUDIT_ROWS <- 2L
A1 <- paste0(CID, "/app_audit_001.rds")
s3_memoria_reset(); s3_memoria_escribir_otro(A1, log_fila("archivado")); s3_memoria_escribir_otro(AK, dplyr::bind_rows(log_fila("x1"), log_fila("x2")))
.mem_falla_lista <- paste0(CID, "/app_audit_")
.audit_pending[[CID]] <- log_fila("nuevo")
silencio(later::with_temp_loop(.audit_flush_pending(CID)))
.mem_falla_lista <- character(); .MAX_AUDIT_ROWS <- real_max_a
ok("C10 rotación del log con listado fallido: app_audit_001 queda intacto y la fila nueva no se pierde",
   identical(lee(A1)$id, "archivado") && setequal(lee(AK)$id, c("x1", "x2", "nuevo")))

# ── C11: usuarios.rds (auth_save_usuarios) ───────────────────────────────────
suppressMessages({ source("R/tier_registry.R"); source("R/auth.R") })
UK <- paste0(CID, "/usuarios.rds")
NIV <- niveles_cliente()
usr <- function(u, nombre = u) data.frame(username = u, display_name = nombre, tier = NIV[1], activo = TRUE, deleted = FALSE,
                                          client_id = CID, stringsAsFactors = FALSE)
base_u <- rbind(usr("ana"), usr("beto"))
s3_memoria_reset(); s3_memoria_escribir_otro(UK, base_u)
mia <- base_u; mia$display_name[mia$username == "ana"] <- "Ana Editada"
otro_hecho <- FALSE
.mem_antes_de_escribir <- function(object) if (identical(object, UK) && !otro_hecho) {
  otro_hecho <<- TRUE; x <- lee(UK); x$display_name[x$username == "beto"] <- "Beto Editado"; s3_memoria_escribir_otro(UK, x) }
r <- tryCatch(silencio(auth_save_usuarios(mia, client_id = CID, base = base_u)), error = function(e) e)
.mem_antes_de_escribir <- NULL
u <- lee(UK)
ok("C11 Usuarios con base: el cambio de A (Ana) y el del otro (Beto) quedan los dos",
   !inherits(r, "error") && identical(u$display_name[u$username == "ana"], "Ana Editada") &&
     identical(u$display_name[u$username == "beto"], "Beto Editado"))
s3_memoria_reset(); s3_memoria_escribir_otro(UK, base_u); otro_hecho <- FALSE
.mem_antes_de_escribir <- function(object) if (identical(object, UK) && !otro_hecho) {
  otro_hecho <<- TRUE; x <- lee(UK); x$display_name[x$username == "beto"] <- "Beto Editado"; s3_memoria_escribir_otro(UK, x) }
r <- tryCatch(silencio(auth_save_usuarios(mia, client_id = CID)), error = function(e) e)
.mem_antes_de_escribir <- NULL
ok("C11 Usuarios sin base: s3_conflicto y el cambio del otro sigue ahí",
   inherits(r, "s3_conflicto") && identical(lee(UK)$display_name[lee(UK)$username == "beto"], "Beto Editado"))
s3_memoria_reset(); s3_memoria_escribir_otro(UK, base_u)
r <- tryCatch(silencio(auth_save_usuarios(usr("intruso"), client_id = CID, alta_inicial = TRUE)), error = function(e) e)
ok("C11 un alta inicial nunca pisa una tabla de usuarios que ya existe", inherits(r, "error") && setequal(lee(UK)$username, c("ana", "beto")))

# ── C12: the trail of generated payment files ────────────────────────────────
suppressMessages(source("R/pagos_generados_persistence.R"))
PK <- .pagos_current_key(CID)
pfila <- function(i) tibble::tibble(id = i, ts = as.POSIXct("2026-12-07 10:00:00", tz = "UTC"), user = "u", client_id = CID,
                                    empresa = "E", moneda = "MXN", cuenta_origen = NA_character_, banco_origen = NA_character_,
                                    n_pagos = 1L, total = 1, beneficiarios = NA_character_, source = "individual",
                                    archivo = "f.txt", tipo = "pago_ppl", detalle = NA_character_)
s3_memoria_reset(); s3_memoria_escribir_otro(PK, pfila("p0")); otro_hecho <- FALSE
.mem_antes_de_escribir <- function(object) if (identical(object, PK) && !otro_hecho) {
  otro_hecho <<- TRUE; s3_memoria_escribir_otro(PK, dplyr::bind_rows(lee(PK), pfila("del_otro"))) }
r <- silencio(add_pago_generado(as.list(pfila("de_A")), client_id = CID, max_attempts = 3, retry_delay = 0.01))
.mem_antes_de_escribir <- NULL
ok("C12 bitácora de pagos: dos registros a la vez, quedan los dos", isTRUE(r$ok) && setequal(lee(PK)$id, c("p0", "del_otro", "de_A")))

# ── C13: actualizar_erp's lock ────────────────────────────────────────────────
for (e in parse("scripts/actualizar_erp.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]])[1] %in% c(".LOCK_KEY", ".LOCK_TTL_HORAS", "erp_decir", "erp_lock_tomar")) eval(e, globalenv())
LK <- paste0(CID, "/", .LOCK_KEY)
s3_memoria_reset(); otro_hecho <- FALSE
.mem_antes_de_escribir <- function(object) if (identical(object, LK) && !otro_hecho) {
  otro_hecho <<- TRUE; s3_memoria_escribir_otro(LK, list(token = "de_B", usuario = "b", inicio = Sys.time())) }
t <- tryCatch(silencio(erp_lock_tomar(CID, "a")), error = function(e) e)
.mem_antes_de_escribir <- NULL
ok("C13 candado del ERP: si otra corrida lo toma entre el HEAD y el PUT, esta NO lo toma",
   identical(as.logical(t), FALSE) && identical(lee(LK)$token, "de_B"))

# ── C14: an attachment never over another object ─────────────────────────────
suppressMessages(source("R/adjuntos_s3.R"))
AJ <- paste0(CID, "/adjuntos/r1/e1.pdf")
s3_memoria_reset(); s3_memoria_escribir_otro(AJ, "ya estaba")
r <- tryCatch(silencio(.adj_s3_poner(charToRaw("%PDF-nuevo"), AJ, "application/pdf")), error = function(e) e)
ok("C14 un adjunto nunca va encima de un objeto que ya existe", inherits(r, "error") && identical(lee(AJ), "ya estaba"))
s3_memoria_reset()
r <- tryCatch(silencio(.adj_s3_poner(charToRaw("%PDF-nuevo"), AJ, "application/pdf")), error = function(e) e)
ok("C14 y uno nuevo sube normal", !inherits(r, "error") && !is.null(lee(AJ)))

# ── C15: editar una requisición con un escritor en medio (sucesor / Coordinador) ──
# requisicion_editar()'s cambio() collected the changed fields with
# cambiados <<- c(cambiados, k): with the retry after a 412 it would collect
# them twice, and the Actividad log and the history would repeat them.
suppressMessages({
  source("R/i18n.R"); source("R/permisos.R"); source("R/avisos.R"); source("R/empresas_identidad.R")
  source("R/agenda_filas.R"); source("R/requisiciones_persistence.R")
})
registro_log <- list()
log_action <- function(user, module, action, description = NA_character_, ...) {
  registro_log[[length(registro_log) + 1L]] <<- list(action = action, description = description, extra = list(...)); invisible(TRUE) }
s3_memoria_reset(); registro_log <- list()
req <- silencio(requisicion_crear(CID, list(titulo = "Cemento", empresa = "NCS", proveedor = "Cemex", monto = 15000,
                                            moneda = "MXN", notas = "nota"), "dani"))
rid <- if (is.list(req)) req$id %||% req[[1]] else req
RK <- paste0(CID, "/", REQ_KEYS$requisiciones); HK <- paste0(CID, "/", REQ_KEYS$historial)
registro_log <- list(); otro_hecho <- FALSE; reintentos <- 0L
.mem_antes_de_escribir <- function(object) if (identical(object, RK) && !otro_hecho) {
  otro_hecho <<- TRUE; x <- lee(RK); x$monto[x$id == rid] <- 99999; s3_memoria_escribir_otro(RK, x) }
avisos_c15 <- character()
r <- tryCatch(withCallingHandlers(requisicion_editar(CID, rid, list(titulo = "Cemento gris"), "dani"),
                                  message = function(m) { avisos_c15 <<- c(avisos_c15, conditionMessage(m)); invokeRestart("muffleMessage") }),
              error = function(e) e)
.mem_antes_de_escribir <- NULL
fila_r <- lee(RK)[lee(RK)$id == rid, ]
edit_log <- Filter(function(x) identical(x$action, "editar_requisicion"), registro_log)
txt_log <- paste(vapply(edit_log, function(x) paste(c(x$description, unlist(x$extra$metadata$detalle)), collapse = " "), ""), collapse = " ")
hist <- lee(HK); hist_ed <- hist[hist$requisicion_id == rid & hist$accion == "editada", , drop = FALSE]
ok("C15 hubo un 412 y un reintento", any(grepl("[AWS1] someone wrote", avisos_c15, fixed = TRUE)))
ok("C15 quedan el título de A y el monto del otro", !inherits(r, "error") && identical(fila_r$titulo, "Cemento gris") && isTRUE(fila_r$monto == 99999))
ok("C15 el log de Actividad lleva «titulo» UNA vez (un solo evento editar_requisicion)",
   length(edit_log) == 1L && lengths(regmatches(txt_log, gregexpr("titulo", txt_log, fixed = TRUE))) >= 1L &&
     !grepl("titulo,titulo", txt_log, fixed = TRUE))
ok("C15 el historial lleva «titulo» UNA vez", nrow(hist_ed) == 1L && identical(hist_ed$detalle, "titulo"))
rm(log_action)

# ── C16: borrado entre la lectura y la escritura (batería 2026-12-08) ──
# S3 answers If-Match on a deleted object with 404, not 412 (dev sonda
# 2026-12-08). Before, that 404 went to the put_object fallback and then to
# the offline queue, whose replay could bring back what someone deleted.
borra <- function(k = FULL) { suppressWarnings(rm(list = k, envir = .mem)); suppressWarnings(rm(list = k, envir = .mem_etag)) }
s3_memoria_reset(); s3_memoria_escribir_otro(FULL, fila("base")); colas <- 0L; sub0 <- .mem_subidas
r <- tryCatch(silencio(s3_en_escritura(function() {   # AWS1b: the read and the write, one operation
  .s3_leer_para_escribir(KEY, CID); borra()
  .s3_write(fila("de_A"), KEY, client_id = CID, permitir_reduccion = TRUE)
})), error = function(e) e)
ok("C16 borrado después de leer: s3_conflicto (no un error cualquiera)", inherits(r, "s3_conflicto"))
ok("C16 ni el respaldo sin condición ni la cola offline, y el objeto sigue borrado",
   identical(.mem_subidas, sub0) && identical(colas, 0L) && is.null(lee()))
s3_memoria_reset(); s3_memoria_escribir_otro(FULL, fila("base")); otro_hecho <- FALSE
.mem_antes_de_escribir <- function(object) if (identical(object, FULL) && !otro_hecho) { otro_hecho <<- TRUE; borra() }
r <- tryCatch(silencio(modificar_tabla(KEY, CID, esq, agrega("de_A"))), error = function(e) e)
.mem_antes_de_escribir <- NULL
ok("C16 modificar_tabla con un borrado en medio: relee (no existe) y escribe solo lo de A",
   !inherits(r, "error") && identical(lee()$id, "de_A"))
# ── C17: the write's net re-reads to count rows (AWS1b) ──
# When the row registry has no count, .s3_red_revisar() reads S3 again before
# the PUT. Inside the operation that re-read noted the ETag of what is there
# NOW, so the If-Match matched someone else's write: a false protection.
s3_memoria_reset(); s3_memoria_escribir_otro(FULL, fila("base")); n_cambio <- 0L
r <- tryCatch(silencio(modificar_tabla(KEY, CID, esq, function(df) {
  n_cambio <<- n_cambio + 1L
  if (n_cambio == 1L) {   # someone writes after A's read; the registry forgets the count (the net re-reads)
    s3_memoria_escribir_otro(FULL, dplyr::bind_rows(lee(), fila("del_otro")))
    for (env in Filter(Negate(is.null), list(get0(".s3_filas", mode = "environment")))) rm(list = ls(env, all.names = TRUE), envir = env)
  }
  dplyr::bind_rows(df, fila("de_A"))
})), error = function(e) e)
ok("C17 la red relee para contar (no para escribir): lo del otro no se pisa (412, relee y quedan las dos)",
   !inherits(r, "error") && n_cambio == 2L && setequal(lee()$id, c("base", "del_otro", "de_A")))

e404 <- structure(class = c("http_404", "http_400", "http_error", "error", "condition"), list(message = "Not Found (HTTP 404).", call = NULL))
ok("C16 s3_es_412: un 404 es conflicto solo si se mandó If-Match",
   isTRUE(s3_es_412(e404, list(`If-Match` = "abc"))) && !isTRUE(s3_es_412(e404, list())) &&
     !isTRUE(s3_es_412(e404, list(`If-None-Match` = "*"))) && !isTRUE(s3_es_412(e404)))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
