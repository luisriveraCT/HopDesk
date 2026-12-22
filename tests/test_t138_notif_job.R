# =============================================================================
# tests/test_t138_notif_job.R
# T138 F3: scripts/notificaciones_job.R end to end on the in-memory S3, with
# a fake send_email():
#   1. test mode (the default): nothing sent, nothing recorded, the HTML in
#      avisos/prueba/
#   2. real mode: one email per recipient after 30 min, recorded; a re-run
#      sends nothing; before 30 min nothing; a changed tag is dropped
#      without an email; a failed send is retried for the missing ones
#      only, and closed as vencida after NOTIF_VENCE_HORAS
#   3. a client that cannot be read whole: nothing sent, nothing recorded
#   4. it writes only under <cliente>/avisos/, and never the queue
#   5. THE LOG IS PUBLIC: the code prints only the log; a full run lets
#      nothing else through; the log has no client, name, email or amount;
#      as Rscript without S3 it prints only job_no_arranco=1
# Counter-test: on e75420ec the script does not exist.
# Run from project root:  Rscript --vanilla tests/test_t138_notif_job.R
# =============================================================================
cat("=== test_t138_notif_job ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

cat("-- 5a. el código solo imprime el log --\n")
codigo <- function(f) { x <- readLines(f, warn = FALSE, encoding = "UTF-8"); x[!grepl("^\\s*#", x)] }
IMPRIME <- "\\b(cat|print|message|writeLines|warning|printf|str|show)\\s*\\("
salidas <- trimws(grep(IMPRIME, codigo("scripts/notificaciones_job.R"), value = TRUE))
ok(sprintf("notificaciones_job.R solo imprime el log (%s)", paste(salidas, collapse = " | ")),
   setequal(salidas, c('error = function(e) { cat("job_no_arranco=1\\n"); quit(status = 1L) })', 'cat(lineas, sep = "\\n")')))
# R/notificaciones.R prints once, in the app's vigía (never called by the job).
x <- codigo("R/notificaciones.R")
ok("R/notificaciones.R imprime solo el mensaje del vigía (que el job no llama)",
   identical(trimws(grep(IMPRIME, x, value = TRUE)),
             'if (is.null(cola) || is.null(env)) { message("[notificaciones] vigía: no se pudo leer la cola"); return(vacio) }'))
ok("R/notificaciones_correo.R (solo del job) no imprime nada",
   file.exists("R/notificaciones_correo.R") && !length(grep(IMPRIME, codigo("R/notificaciones_correo.R"))))

source("tests/helpers/s3_memoria.R")
source("scripts/notificaciones_job.R")     # defines; runs nothing (sourced, not Rscript)
suppressMessages(notif_cargar())
s3_memoria_reinstalar()

T0 <- as.POSIXct("2026-12-03 15:00:00", tz = "UTC")
pon <- function(cid, k, x) assign(.s3_key(k, client_id = cid), x, envir = .mem)
lee <- function(cid, k) get0(.s3_key(k, client_id = cid), envir = .mem)
T_REQ <- niveles_cliente()[vapply(niveles_cliente(), function(t) {
  p <- permisos_resueltos(t); isTRUE(p[["can_view_requisiciones"]]) && isTRUE(p[["can_receive_notifications"]]) }, logical(1))][1]
T_SIN <- niveles_cliente()[vapply(niveles_cliente(), function(t) {
  p <- permisos_resueltos(t); isTRUE(p[["can_view_requisiciones"]]) && !isTRUE(p[["can_receive_notifications"]]) }, logical(1))][1]

cliente <- function(cid) {
  pon(cid, S3_KEYS$usuarios, data.frame(
    username = c("jefe", "ana", "compras1"), tier = c(T_REQ, T_REQ, T_SIN),
    email = paste0(c("jefe", "ana", "compras1"), "@", cid, "-secreto.mx"), permisos = "{}",
    deleted = FALSE, activo = TRUE, stringsAsFactors = FALSE))
  pon(cid, REQ_KEYS$requisiciones, dplyr::bind_rows(.schema_requisiciones(), tibble::tibble(
    id = c("r1", "r2"), folio = c("REQ-2026-0001", "REQ-2026-0002"), titulo = c("Cemento Secreto", "Luz"),
    empresa = "NCS", proveedor = "Proveedor Secreto", monto = c(185000.5, 900), moneda = "MXN", creado_por = "compras1")))
  pon(cid, REQ_KEYS$etiquetas, tibble::tibble(id = c("f1", "f2"), requisicion_id = c("r1", "r2"), etiqueta = "urgent",
                                              por = "jefe", en = T0))
  pon(cid, NOTIF_PENDIENTES_KEY, notif_cola_agregar(NULL, c("r1", "r2"), c("f1", "f2"), "urgent", "jefe", T0))
}
reset <- function() {
  s3_memoria_reset()
  assign("hd-admin/client_registry.rds", data.frame(client_id = c("acme", "beta", "zeta"),
         status = c("active", "active", "archived"), stringsAsFactors = FALSE), envir = .mem)
  for (cid in c("acme", "beta", "zeta")) cliente(cid)
  enviados <<- list(); envio_ok <<- TRUE
}
enviados <- list(); envio_ok <- TRUE; falla_para <- character()
send_email <- function(to, subject, html, queue_on_fail = TRUE) {
  enviados[[length(enviados) + 1L]] <<- list(to = to, subject = subject, cola = queue_on_fail, html = html)
  if (envio_ok && !any(to %in% falla_para)) structure(TRUE, resend_id = paste0("re_", length(enviados))) else structure(FALSE, error = "simulated")
}
cuenta <- function(l, e) { x <- l[startsWith(l, paste0(e, "="))]; if (!length(x)) NA_integer_ else as.integer(sub("^[^=]+=", "", x)) }
firma <- function() { k <- ls(.mem, all.names = TRUE)
  vapply(k, function(z) paste(utils::capture.output(utils::str(get(z, envir = .mem), give.attr = FALSE, vec.len = 50)), collapse = ""), "") }
correr <- function(prueba = FALSE, ahora = T0 + 31 * 60) notif_correr(prueba, ahora = ahora)
registro <- function(cid = "acme") lee(cid, NOTIF_ENVIADAS_KEY)

cat("-- 1. modo prueba --\n")
reset(); antes <- firma()
l <- correr(prueba = TRUE)
ok("por defecto el job está en modo prueba",
   identical(formals(notif_correr)$prueba, quote(!identical(tolower(Sys.getenv("NOTIF_PRUEBA")), "false"))))
ok("prueba: nada enviado, nada registrado; un HTML por correo que mandaría",
   !length(enviados) && is.null(registro()) && cuenta(l, "prueba_html") == 8L &&
     any(grepl("^acme/avisos/prueba/notif_", ls(.mem))))
ok("prueba: solo escribe avisos/prueba/", {
  d <- firma(); cam <- names(d)[!names(d) %in% names(antes) | d != antes[names(d)]]
  length(cam) > 0 && all(grepl("^(acme|beta)/avisos/prueba/", cam)) })

cat("-- 2. envío real --\n")
reset()
l0 <- correr(ahora = T0 + 10 * 60)
ok("antes de 30 minutos no se manda nada", !length(enviados) && cuenta(l0, "pendientes") == 0L)
l <- correr()
ok("a los 30 minutos: jefe (el autor) no, ana (Notificaciones) y compras1 (la pidió) sí, por requisición y cliente",
   cuenta(l, "enviado") == 8L && setequal(unique(vapply(enviados, function(x) x$to[1], "")),
     c("ana@acme-secreto.mx", "compras1@acme-secreto.mx", "ana@beta-secreto.mx", "compras1@beta-secreto.mx")) &&
     all(!vapply(enviados, function(x) x$cola, logical(1))))
ok("el asunto dice la etiqueta y el folio", any(grepl("^Etiqueta A: REQ-2026-0001", vapply(enviados, function(x) x$subject, ""))))
ok("cada envío y cada cierre queda registrado", {
  r <- registro(); sum(r$estado == "enviada") == 4L && sum(r$estado == "procesada" & is.na(r$usuario)) == 2L &&
    all(!is.na(r$resend_id[r$estado == "enviada"])) })
n <- length(enviados); l2 <- correr(ahora = T0 + 50 * 60)
ok("correrlo otra vez no manda nada (las filas ya están cerradas)", length(enviados) == n && cuenta(l2, "pendientes") == 0L)

reset()
pon("acme", REQ_KEYS$etiquetas, dplyr::bind_rows(lee("acme", REQ_KEYS$etiquetas),
    tibble::tibble(id = "f3", requisicion_id = "r1", etiqueta = "both", por = "jefe", en = T0 + 600)))
l <- correr()
ok("la etiqueta cambió antes de los 30 minutos: esa fila se descarta, sin correo",
   cuenta(l, "descartada") == 1L && !any(vapply(enviados, function(x) grepl("acme", x$to[1]) && grepl("0001", x$subject), logical(1))) &&
     any(registro()$estado == "descartada" & registro()$motivo == "etiqueta"))

reset(); envio_ok <<- FALSE
l <- correr()
ok("un envío que falla: se cuenta, no se registra ni se cierra", cuenta(l, "fallido") == 8L && is.null(registro()))
envio_ok <<- TRUE
l <- correr(ahora = T0 + 46 * 60)
ok("la siguiente corrida lo manda (solo lo que falta)", cuenta(l, "enviado") == 8L && cuenta(l, "procesada") == 4L)
reset(); falla_para <<- "compras1@acme-secreto.mx"
l <- correr()
ok("falla para uno solo: los demás se registran, la fila no se cierra",
   cuenta(l, "fallido") == 2L && cuenta(l, "enviado") == 6L && !any(registro()$estado == "procesada"))
falla_para <<- character(); enviados <<- list()
l <- correr(ahora = T0 + 46 * 60)
ok("la siguiente corrida manda solo al que faltó (nunca reenvía a quien ya lo recibió)",
   cuenta(l, "enviado") == 2L && cuenta(l, "ya_enviado") == 2L &&
     all(vapply(enviados, function(x) identical(x$to[1], "compras1@acme-secreto.mx"), logical(1))))
reset(); envio_ok <<- FALSE
l <- correr(ahora = T0 + (NOTIF_VENCE_HORAS * 3600) + 60)
ok("fallando más de NOTIF_VENCE_HORAS: la fila se cierra como vencida (no se reintenta para siempre)",
   cuenta(l, "vencida") == 4L && all(registro()$estado %in% "vencida"))
envio_ok <<- TRUE


cat("-- 2b. MÓVIL F3: el botón abre ESA requisición (?req=<id>) --\n")
viejo_url <- Sys.getenv("HOPDESK_APP_URL", unset = NA); Sys.setenv(HOPDESK_APP_URL = "https://app.ejemplo.invalid")
reset(); invisible(correr())
if (is.na(viejo_url)) Sys.unsetenv("HOPDESK_APP_URL") else Sys.setenv(HOPDESK_APP_URL = viejo_url)
botones <- unlist(lapply(enviados, function(x) regmatches(x$html, gregexpr('href="https://app\\.ejemplo\\.invalid[^"]*"', x$html))[[1]]))
ok(sprintf("cada correo lleva su requisición en el botón (%s)", paste(unique(botones), collapse = ", ")),
   length(enviados) > 0L && length(botones) == length(enviados) &&
     setequal(unique(botones), c('href="https://app.ejemplo.invalid?req=r1"', 'href="https://app.ejemplo.invalid?req=r2"')))
ok("el botón dice «Abrir la requisición»", all(vapply(enviados, function(x) grepl("Abrir la requisición", x$html, fixed = TRUE), logical(1))))
cat("-- 3. lectura fallida --\n")
reset(); .mem_prohibido <<- .s3_key(REQ_KEYS$etiquetas, client_id = "beta")
l <- correr()
.mem_prohibido <<- character()
ok("un cliente que no se lee completo se omite (nada enviado ni registrado); los demás siguen",
   cuenta(l, "omitido_lectura") == 1L && is.null(registro("beta")) && !any(grepl("beta", vapply(enviados, function(x) x$to[1], ""))) &&
     cuenta(l, "enviado") == 4L)

cat("-- 4. dónde escribe --\n")
reset(); antes <- firma(); invisible(correr())
ok("solo escribe bajo <cliente>/avisos/ y nunca la cola", {
  d <- firma(); cam <- names(d)[!names(d) %in% names(antes) | d != antes[names(d)]]
  length(cam) > 0 && all(grepl("^(acme|beta)/avisos/", cam)) && !any(grepl("notificaciones_pendientes", cam)) })

cat("-- 5b. una corrida completa no deja escapar nada --\n")
fuga <- character(); log_total <- character()
corre <- function(...) {
  err <- textConnection("err_txt", "w", local = TRUE); sink(err, type = "message")
  out <- utils::capture.output(l <- tryCatch(notif_correr(...), error = function(e) character()))
  sink(type = "message"); close(err)
  fuga <<- c(fuga, out, err_txt); log_total <<- c(log_total, l); l
}
reset()
invisible(corre(TRUE, ahora = T0 + 31 * 60))
envio_ok <<- FALSE; invisible(corre(FALSE, ahora = T0 + 31 * 60)); envio_ok <<- TRUE
.mem_prohibido <<- .s3_key(REQ_KEYS$etiquetas, client_id = "beta")
f <- notif_correo_html; notif_correo_html <- function(...) stop("Cemento Secreto cuesta $185,000.50 para ana@acme-secreto.mx")
invisible(corre(FALSE, ahora = T0 + 31 * 60))
notif_correo_html <- f; .mem_prohibido <<- character()
invisible(corre(FALSE, ahora = T0 + 31 * 60))
ok(sprintf("nada se escapa por fuera del log (%d líneas)", length(fuga)), !length(fuga))
ok("el log son solo líneas evento=<entero> de NOTIF_EVENTOS",
   length(log_total) > 0 && all(grepl("^[a-z_]+=[0-9]+$", log_total)) && all(sub("=.*$", "", log_total) %in% NOTIF_EVENTOS))
ok("en el log no hay clientes, nombres, correos, folios ni montos",
   !grepl("acme|beta|zeta|Secreto|REQ-|@|\\$|ana|jefe|compras", paste(log_total, collapse = "\n")))
ok("las corridas pasaron por todo (envíos, fallas, omisión, error, prueba)", {
  s <- function(e) sum(as.integer(sub("^.*=", "", log_total[startsWith(log_total, paste0(e, "="))])))
  s("enviado") > 0 && s("fallido") > 0 && s("omitido_lectura") > 0 && s("error_cliente") > 0 && s("prueba_html") > 0 })
ok("notif_contar() rechaza un evento desconocido", inherits(tryCatch(notif_contar("acme"), error = function(e) e), "error"))
s3_memoria_restaurar()

cat("-- 5c. como Rscript, sin poder arrancar --\n")
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
muerto <- "http://127.0.0.1:9"
env <- c(NOTIF_PRUEBA = "false", S3_BUCKET = "hopdesk-prueba-no-existe", AWS_ACCESS_KEY_ID = "",
         AWS_SECRET_ACCESS_KEY = "", AWS_SESSION_TOKEN = "", AWS_DEFAULT_REGION = "us-east-1",
         http_proxy = muerto, https_proxy = muerto, HTTP_PROXY = muerto, HTTPS_PROXY = muerto,
         HOPDESK_APP_URL = "https://ejemplo.invalid")
viejo <- Sys.getenv(names(env), unset = NA); do.call(Sys.setenv, as.list(env))
salida <- suppressWarnings(system2(rscript, c("--vanilla", "scripts/notificaciones_job.R"), stdout = TRUE, stderr = TRUE))
for (k in names(viejo)) if (is.na(viejo[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, stats::setNames(list(viejo[[k]]), k))
ok(sprintf("sin S3, imprime solo job_no_arranco=1 y sale con error (%s)", paste(salida, collapse = " | ")),
   identical(as.character(salida), "job_no_arranco=1") && identical(attr(salida, "status"), 1L))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
