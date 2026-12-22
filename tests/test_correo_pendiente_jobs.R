# =============================================================================
# tests/test_correo_pendiente_jobs.R
# Correo del usuario, part 2 (hopdesk_coord/tablas/tareas/
# CORREO_USUARIO_paso0.md): the jobs fill the queue of a user with no e-mail
# (R/correos_pendientes.R) instead of dropping them in silence.
#   W. scripts/avisos_job.R (weekly e-mail): a user with no e-mail who would
#      get it has it kept, in their language, clave semanal|<modo>, valid
#      CORREOS_PENDIENTES_DIAS days; test mode keeps nothing; a re-run keeps
#      one (same clave), and the client still counts as done (ya_corrido);
#      Friday adds its own; a user whose permission is off gets nothing;
#      it writes only under <cliente>/avisos/; delivery then sends both.
#   N. scripts/notificaciones_job.R (requisition notifications): the same
#      for each tag row, clave notif|<row id>; the row closes as usual; a
#      keep that fails counts as a failure (the row is tried again) and the
#      next run keeps it without resending to the others.
# On the in-memory S3 with the jobs' own fixture and a fake send_email().
# Run from project root:  Rscript --vanilla tests/test_correo_pendiente_jobs.R
# =============================================================================
cat("=== test_correo_pendiente_jobs ===\n\n")
source("tests/helpers/avisos_job_fixture.R")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
c_ <- fx_cuenta
cola <- function(cid = "acme") get0(.s3_key(CORREOS_PENDIENTES_KEY, client_id = cid), envir = .mem)
sin_correo <- function(cid, quien) {
  k <- .s3_key(S3_KEYS$usuarios, client_id = cid)
  u <- get(k, envir = .mem); u$email[u$username %in% quien] <- NA_character_; assign(k, u, envir = .mem)
}
lunes   <- function(prueba = FALSE) job_correr("lunes", prueba, hoy = FX_LUNES, ahora = FX_AHORA_L)
viernes <- function(prueba = FALSE) job_correr("viernes", prueba, hoy = FX_VIERNES, ahora = FX_AHORA_V)

# ── W. Weekly e-mail ─────────────────────────────────────────────────────────
cat("-- W. correo semanal --\n")
fx_reset(); sin_correo("acme", c("ti", "fin"))
l <- lunes(prueba = TRUE)
ok("W1: modo prueba no guarda nada en la cola (lo cuenta)", is.null(cola()) && c_(l, "en_cola") == 0L)
fx_reset(); sin_correo("acme", c("ti", "fin")); antes <- fx_firma()
l <- lunes()
q <- cola()
ok("W2: el usuario sin correo tiene su correo semanal en la cola (semanal|lunes), en su idioma",
   is.data.frame(q) && identical(q$usuario, "ti") && identical(q$clave, "semanal|lunes") &&
     grepl("week", q$asunto, ignore.case = TRUE) && grepl("THE WEEK AHEAD", q$html, fixed = TRUE))
ok("W3: vale CORREOS_PENDIENTES_DIAS días",
   isTRUE(all.equal(as.numeric(q$vence), as.numeric(FX_AHORA_L) + CORREOS_PENDIENTES_DIAS * 86400)))
ok("W4: quien tiene el permiso apagado (fin) no entra a la cola", !"fin" %in% q$usuario)
ok("W5: el log lo cuenta (en_cola) y los demás se mandan igual",
   c_(l, "en_cola") == 1L && c_(l, "enviado") == 3L &&
     !any(vapply(fx_enviados, function(x) any(grepl("^ti@acme", x$to)), logical(1))))
ok("W6: solo escribe bajo <cliente>/avisos/", {
  d <- fx_firma(); cam <- names(d)[!names(d) %in% names(antes) | d != antes[names(d)]]
  all(grepl("^(acme|beta)/avisos/", cam)) })
l2 <- lunes()
ok("W7: correrlo otra vez: los dos clientes ya salieron (ya_corrido; el que no tiene correo no lo impide) y la cola sigue con una fila",
   c_(l2, "ya_corrido") == 2L && nrow(cola()) == 1L)
l3 <- viernes()
ok("W8: el viernes guarda el suyo aparte (semanal|viernes)",
   c_(l3, "en_cola") == 1L && setequal(cola()$clave, c("semanal|lunes", "semanal|viernes")))
fx_enviados <<- list()
r <- correos_pendientes_entregar("acme", "ti", "ti@nuevo.mx", ahora = FX_AHORA_V + 60)
ok("W9: al registrar su correo le llegan los dos, el del lunes primero, y la cola queda vacía",
   r$enviados == 2L && length(fx_enviados) == 2L && identical(fx_enviados[[1]]$to, "ti@nuevo.mx") &&
     !nrow(cola()))

# ── N. Requisition notifications ─────────────────────────────────────────────
cat("-- N. notificaciones de requisiciones --\n")
source("scripts/notificaciones_job.R")
suppressMessages(notif_cargar())
s3_memoria_reinstalar()
enviados <- list(); envio_ok <- TRUE
send_email <- function(to, subject, html, queue_on_fail = TRUE) {
  enviados[[length(enviados) + 1L]] <<- list(to = to, subject = subject)
  if (envio_ok) structure(TRUE, resend_id = paste0("re_", length(enviados))) else structure(FALSE, error = "simulated")
}
T0 <- as.POSIXct("2026-12-03 15:00:00", tz = "UTC")
pon <- function(cid, k, x) assign(.s3_key(k, client_id = cid), x, envir = .mem)
lee <- function(cid, k) get0(.s3_key(k, client_id = cid), envir = .mem)
T_REQ <- niveles_cliente()[vapply(niveles_cliente(), function(t) {
  p <- permisos_resueltos(t); isTRUE(p[["can_view_requisiciones"]]) && isTRUE(p[["can_receive_notifications"]]) }, logical(1))][1]
T_SIN <- niveles_cliente()[vapply(niveles_cliente(), function(t) {
  p <- permisos_resueltos(t); isTRUE(p[["can_view_requisiciones"]]) && !isTRUE(p[["can_receive_notifications"]]) }, logical(1))][1]
n_reset <- function() {
  s3_memoria_reset()
  assign("hd-admin/client_registry.rds", data.frame(client_id = "acme", status = "active", stringsAsFactors = FALSE), envir = .mem)
  pon("acme", S3_KEYS$usuarios, data.frame(
    username = c("jefe", "ana", "compras1"), tier = c(T_REQ, T_REQ, T_SIN),
    email = c("jefe@acme.mx", NA, "compras1@acme.mx"), permisos = "{}",
    deleted = FALSE, activo = TRUE, stringsAsFactors = FALSE))
  pon("acme", REQ_KEYS$requisiciones, dplyr::bind_rows(.schema_requisiciones(), tibble::tibble(
    id = c("r1", "r2"), folio = c("REQ-2026-0001", "REQ-2026-0002"), titulo = c("Cemento", "Luz"),
    empresa = "NCS", proveedor = "Prov", monto = c(1850, 900), moneda = "MXN", creado_por = "compras1")))
  pon("acme", REQ_KEYS$etiquetas, tibble::tibble(id = c("f1", "f2"), requisicion_id = c("r1", "r2"), etiqueta = "urgent",
                                                 por = "jefe", en = T0))
  pon("acme", NOTIF_PENDIENTES_KEY, notif_cola_agregar(NULL, c("r1", "r2"), c("f1", "f2"), "urgent", "jefe", T0))
  enviados <<- list(); envio_ok <<- TRUE
}
correr <- function(prueba = FALSE, ahora = T0 + 31 * 60) notif_correr(prueba, ahora = ahora)
cuenta <- function(l, e) { x <- l[startsWith(l, paste0(e, "="))]; if (!length(x)) NA_integer_ else as.integer(sub("^[^=]+=", "", x)) }

n_reset()
l <- correr(prueba = TRUE)
ok("N1: modo prueba no guarda nada en la cola", is.null(cola()))
n_reset()
l <- correr()
q <- cola()
ok("N2: ana (sin correo) tiene en su cola una notificación por fila, notif|<id>",
   is.data.frame(q) && all(q$usuario == "ana") && nrow(q) == 2L && all(startsWith(q$clave, "notif|")) &&
     any(grepl("REQ-2026-0001", q$asunto, fixed = TRUE)) && cuenta(l, "en_cola") == 2L)
ok("N3: los demás reciben igual y las filas se cierran (guardar no es una falla)",
   cuenta(l, "enviado") == 2L && cuenta(l, "procesada") == 2L &&
     all(vapply(enviados, function(x) identical(x$to, "compras1@acme.mx"), logical(1))))
l2 <- correr(ahora = T0 + 50 * 60)
ok("N4: otra corrida no guarda de nuevo (las filas están cerradas)", nrow(cola()) == 2L && cuenta(l2, "pendientes") == 0L)

n_reset()
.mem_falla_escritura <- .s3_key(CORREOS_PENDIENTES_KEY, client_id = "acme")
l <- correr()
r <- lee("acme", NOTIF_ENVIADAS_KEY)
ok("N5: si guardar en la cola falla, se cuenta y la fila NO se cierra (se reintenta)",
   cuenta(l, "en_cola_fallido") == 2L && is.null(cola()) && !any(r$estado %in% "procesada"))
.mem_falla_escritura <- character()
n <- length(enviados)
l <- correr(ahora = T0 + 46 * 60)
ok("N6: la siguiente corrida la guarda y cierra la fila, sin volver a mandar a los demás",
   cuenta(l, "en_cola") == 2L && nrow(cola()) == 2L && length(enviados) == n && cuenta(l, "procesada") == 2L)

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail) quit(status = 1)
