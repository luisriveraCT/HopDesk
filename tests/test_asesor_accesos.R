# =============================================================================
# tests/test_asesor_accesos.R -- temporary access to «Bitácora del asesor»
# (R/asesor_accesos.R; E2 paso 0 §2.4 and §3; paso 1, part 3a). In-memory
# S3, synthetic data.
#   1  pure: live and ended; the access that counts; a row without expiry
#      is never live
#   2  giving: only 1, 8, 24 or 72 h, never the internal log, never without
#      who or the client; its own table in hd-admin (never hop_grants), with
#      its event (class S, home hd-admin)
#   3  strict: a failed read stop()s, never "no accesses"; nothing written
#   4  revoking: at once, once, with its event; an unknown id is NULL
#   4  registering: the log row (class S, home hd-admin) and, under an
#      access, its counter as the second write of that action
#   6  the summary: each ended access once, with its counts and why; a live
#      one never; a failed read marks nothing
# Run from project root:  Rscript tests/test_asesor_accesos.R
# =============================================================================
cat("=== test_asesor_accesos ===\n\n")
source("tests/helpers/asesor_base.R")
Sys.setenv(S3_BUCKET = "antiguedad-rds-dev")
T0 <- as.POSIXct("2026-12-25 12:00:00", tz = "UTC")
FULL <- .s3_key(ASESOR_ACCESOS_LLAVE, client_id = .HD_ADMIN_CID)
EVS <- list()
.w_orig <- .s3_write
.s3_write <- function(...) { a <- list(...); EVS[[length(EVS) + 1L]] <<- a$evento; .w_orig(...) }
mal <- function(expr) inherits(tryCatch(expr, error = function(e) e), "error")
fila <- function(id, quien = "beto", cid = "networks", exp = T0 + 3600, rev = FALSE)
  data.frame(id = id, grantee = quien, client_id = cid, expires_at = exp, revoked = rev, stringsAsFactors = FALSE)

cat("== 1. Puras ==\n")
a <- rbind(fila("a"), fila("b", exp = T0 - 1), fila("c", rev = TRUE), fila("d", exp = as.POSIXct(NA)),
           fila("e", exp = T0 + 7200), fila("f", cid = "otro"), fila("g", quien = "carla", cid = "tercero"))
ok("1.1 vivo: sin revocar y con vencimiento por delante; sin vencimiento nunca",
   identical(.asesor_acceso_vivo(a, T0), c(TRUE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE)))
ok("1.2 terminado: revocado o vencido", identical(.asesor_acceso_terminado(a, T0), c(FALSE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)))
ok("1.3 el acceso que cuenta: el de esa persona y ese cliente que dura mas", identical(asesor_acceso_vigente(a, "beto", "networks", T0), "e") &&
   is.na(asesor_acceso_vigente(a, "beto", "networks", T0 + 9000)) && is.na(asesor_acceso_vigente(a, "zoe", "networks", T0)) &&
   identical(asesor_acceso_vigente(a, "beto", "otro", T0), "f") && is.na(asesor_acceso_vigente(a, "beto", "tercero", T0)))
ok("1.4 los clientes con acceso vivo de una persona", setequal(asesor_accesos_clientes(a, "beto", T0), c("networks", "otro")) &&
   !length(asesor_accesos_clientes(a, "beto", T0 + 9000)))

cat("\n== 2. Dar ==\n")
s3_memoria_reset()
ok("2.1 solo 1, 8, 24 o 72 h", mal(asesor_acceso_dar("beto", "networks", 0, "mouse", T0)) &&
   mal(asesor_acceso_dar("beto", "networks", 2, "mouse", T0)) && mal(asesor_acceso_dar("beto", "networks", "x", "mouse", T0)) &&
   mal(asesor_acceso_dar("beto", "networks", c(1, 8), "mouse", T0)) && mal(asesor_acceso_dar("beto", "networks", NA, "mouse", T0)))
ok("2.2 nunca la bitacora interna, nunca sin persona o sin cliente", mal(asesor_acceso_dar("beto", .HD_ADMIN_CID, 8, "mouse", T0)) &&
   mal(asesor_acceso_dar("", "networks", 8, "mouse", T0)) && mal(asesor_acceso_dar("beto", NA, 8, "mouse", T0)) &&
   mal(asesor_acceso_dar("beto", "networks", 8, "", T0)))
ok("2.3 nada de eso escribio", is.null(get0(FULL, envir = .mem, inherits = FALSE)))
EVS <- list()
id1 <- asesor_acceso_dar("beto", "networks", 8, "mouse", T0)
x <- asesor_accesos_leer()
ok("2.4 en su tabla de hd-admin, nunca en hop_grants", nrow(x) == 1L && x$id == id1 && grepl("^hd-admin/", FULL) &&
   is.null(get0(.s3_key("hop_grants.rds", client_id = .HD_ADMIN_CID), envir = .mem, inherits = FALSE)))
ok("2.5 vence a las 8 h, sin revocar, contadores en 0", as.numeric(difftime(x$expires_at, x$granted_at, units = "hours")) == 8 &&
   !isTRUE(x$revoked) && x$abiertas == 0L && x$copias == 0L && x$impresiones == 0L && !isTRUE(x$resumen_enviado) &&
   x$granted_by == "mouse" && x$grantee == "beto" && x$client_id == "networks")
ev <- EVS[[length(EVS)]]
ok("2.6 su evento: quien da, la accion, el acceso y casa hd-admin", identical(ev$usuario, "mouse") &&
   identical(ev$accion, "asesor_acceso_dar") && identical(ev$target_id, id1) && identical(ev$home, .T87_CASA_STAFF))
ok("2.7 sus acciones son de clase S", all(vapply(c("asesor_acceso_dar", "asesor_acceso_revocar", "asesor_acceso_resumen"),
   function(k) identical(ACCIONES_STAFF[[k]]$clase, "S"), TRUE)))

cat("\n== 3. Lectura estricta ==\n")
assign(".mem_falla", FULL, envir = globalenv())
ok("3.1 una lectura fallida es un error, nunca «sin accesos»", mal(asesor_accesos_leer()))
ok("3.2 dar, revocar y resumir no escriben sin leer", mal(asesor_acceso_dar("carla", "networks", 1, "mouse", T0)) &&
   mal(asesor_acceso_revocar(id1, "mouse", T0)) &&
   mal(asesor_accesos_resumir(T0 + 1e6, avisar = function(...) stop("no debia avisar"))))
assign(".mem_falla", character(), envir = globalenv())
ok("3.3 la tabla quedo igual", nrow(asesor_accesos_leer()) == 1L && !isTRUE(asesor_accesos_leer()$revoked))

cat("\n== 4. Registrar y contar ==\n")
LOG <- list()
assign("log_action", function(user, module, action, description, ..., target_id = NA, metadata = NULL, client_id = NULL,
                              viewer_home_client_id = NULL)
  LOG[[length(LOG) + 1L]] <<- list(user = user, module = module, action = action, target_id = target_id, client_id = client_id,
                                   casa = viewer_home_client_id, metadata = metadata), envir = globalenv())
reg <- function(accion, campo, n = 1L, acceso = id1)
  asesor_bitacora_registrar("beto", accion, "networks", "d", target_id = "conv-1", acceso = acceso, campo = campo, n = n)
EVS <- list()
reg("asesor_bitacora_abrir", "abiertas"); reg("asesor_bitacora_abrir", "abiertas")
reg("asesor_bitacora_copiar", "copias", n = 3L); reg("asesor_bitacora_imprimir_intento", "impresiones")
x <- asesor_accesos_leer()
de <- function(a) Filter(function(l) identical(l$action, a), LOG)
pant <- function() Filter(function(l) startsWith(l$action, "asesor_bitacora_"), LOG)
ok("4.1 cada accion queda en el registro: clase S, casa hd-admin, con el cliente", length(pant()) == 4L &&
   all(vapply(pant(), function(l) identical(l$casa, .T87_CASA_STAFF) && identical(l$client_id, "networks") &&
                identical(l$module, "asesor_bitacora"), TRUE)) && identical(pant()[[3]]$action, "asesor_bitacora_copiar"))
ok("4.2 y su contador en la fila del acceso", x$abiertas == 2L && x$copias == 3L && x$impresiones == 1L)
ok("4.3 cada contador lleva su evento: que accion cuenta, en que acceso, casa hd-admin", length(EVS) == 4L &&
   all(vapply(EVS, function(e) identical(e$accion, "asesor_acceso_contar") && identical(e$target_id, id1) &&
                identical(e$home, .T87_CASA_STAFF) && identical(e$usuario, "beto"), TRUE)) &&
   identical(EVS[[3]]$metadata$accion, "asesor_bitacora_copiar") && identical(EVS[[3]]$metadata$n, 3L) &&
   identical(EVS[[1]]$metadata$cliente, "networks") && identical(ACCIONES_STAFF$asesor_acceso_contar$clase, "S"))
n0 <- length(EVS)
reg("asesor_bitacora_copiar", "copias", n = 0L); reg("asesor_bitacora_abrir", "abiertas", acceso = NA_character_)
asesor_bitacora_registrar("mouse", "asesor_bitacora_abrir", "networks", "d")
ok("4.4 sin acceso temporal o sin nada que contar: solo el registro", length(EVS) == n0 && length(pant()) == 7L &&
   mal(reg("asesor_bitacora_abrir", "revoked")))
assign(".mem_falla", FULL, envir = globalenv())
sin <- utils::capture.output(reg("asesor_bitacora_abrir", "abiertas", acceso = NA_character_), type = "message")
ok("4.4b sin acceso temporal ni siquiera se lee la tabla de accesos (el nivel principal no paga una lectura por accion)",
   !any(grepl("contador", sin, fixed = TRUE)))
err <- utils::capture.output(reg("asesor_bitacora_abrir", "abiertas"), type = "message")
assign(".mem_falla", character(), envir = globalenv())
ok("4.5 si el contador no se guarda, el registro queda y la pantalla sigue (con su linea en stderr)", length(pant()) == 9L &&
   asesor_accesos_leer()$abiertas == 2L && any(grepl("contador abiertas no guardado", err, fixed = TRUE)))

cat("\n== 5. Revocar ==\n")
AV <- list(); avisar <- function(...) AV[[length(AV) + 1L]] <<- list(...)
id2 <- asesor_acceso_dar("carla", "otro", 1, "mouse", T0)
ok("5.0 antes de revocar, beto tiene acceso", identical(asesor_acceso_vigente(asesor_accesos_leer(), "beto", "networks", T0 + 60), id1))
EVS <- list()
r <- asesor_acceso_revocar(id1, "mouse", T0 + 600)
ok("5.1 revocado en el acto, con quien y cuando", isTRUE(r$revoked) && r$revoked_by == "mouse" &&
   as.numeric(r$revoked_at) == as.numeric(T0 + 600) && is.na(asesor_acceso_vigente(asesor_accesos_leer(), "beto", "networks", T0 + 660)))
ok("5.2 su evento", identical(EVS[[1]]$accion, "asesor_acceso_revocar") && identical(EVS[[1]]$target_id, id1) &&
   identical(EVS[[1]]$usuario, "mouse"))
r2 <- asesor_acceso_revocar(id1, "otra", T0 + 900)
ok("5.3 revocar otra vez no cambia quien ni cuando", r2$revoked_by == "mouse" && as.numeric(r2$revoked_at) == as.numeric(T0 + 600))
ok("5.4 un id que no esta: NULL; el otro acceso sigue", is.null(asesor_acceso_revocar("no-existe", "mouse", T0)) &&
   identical(asesor_acceso_vigente(asesor_accesos_leer(), "carla", "otro", T0 + 60), id2))

cat("\n== 6. Resumen ==\n")
EVS <- list()
m <- asesor_accesos_resumir(T0 + 700, nombre_cliente = function(cid) paste("Empresa", cid), avisar = avisar)
ok("6.1 el revocado se resume una vez; el vivo no", identical(m, id1) && length(AV) == 1L && isTRUE(asesor_accesos_leer()$resumen_enviado[1]) &&
   !isTRUE(asesor_accesos_leer()$resumen_enviado[2]))
ok("6.2 con sus conteos, el motivo y el nombre del cliente, en las notificaciones de HopDesk",
   identical(AV[[1]]$client_id, .HD_ADMIN_CID) && identical(AV[[1]]$type, "asesor_acceso_fin") &&
   identical(AV[[1]]$message_text, tr("niveles.asesor_accesos.resumen", usuario = "beto", cliente = "Empresa networks",
     motivo = tr("niveles.asesor_accesos.motivo.revocado"), abiertas = 2L, copias = 3L, impresiones = 1L)))
ok("6.3 la marca lleva su evento de sistema", identical(EVS[[1]]$accion, "asesor_acceso_resumen"))
m2 <- asesor_accesos_resumir(T0 + 800, avisar = avisar)
ok("6.4 una segunda mirada no repite nada", !length(m2) && length(AV) == 1L)
m3 <- asesor_accesos_resumir(T0 + 3601, avisar = avisar)
ok("6.5 al vencer, el que vencio, con su motivo", identical(m3, id2) && length(AV) == 2L &&
   grepl(tr("niveles.asesor_accesos.motivo.vencido"), AV[[2]]$message_text, fixed = TRUE))
# Two sessions at once: the second one's cambio sees the mark (If-Match).
id3 <- asesor_acceso_dar("beto", "networks", 1, "mouse", T0)
d <- asesor_accesos_leer(); d$revoked[d$id == id3] <- TRUE; d$resumen_enviado[d$id == id3] <- TRUE
.w_orig(d, ASESOR_ACCESOS_LLAVE, client_id = .HD_ADMIN_CID)
ok("6.6 lo que otra sesion ya resumio no se avisa otra vez", !length(asesor_accesos_resumir(T0 + 7200, avisar = avisar)) && length(AV) == 2L)

.s3_write <- .w_orig
terminar_prueba("test_asesor_accesos")
