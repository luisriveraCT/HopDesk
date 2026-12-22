# =============================================================================
# scripts/notificaciones_job.R -- T138 F3: the Notificaciones emails
#
#   Rscript --vanilla scripts/notificaciones_job.R     (from the repo root)
#
# Environment (.github/workflows/notificaciones.yml sets it):
#   NOTIF_PRUEBA   "true" (the default; anything but "false" counts as true):
#                  nothing is sent and nothing is recorded; each email's HTML
#                  goes to <cliente>/avisos/prueba/notif_<fecha>_<n>.html
#   S3_BUCKET, AWS_REGION and the role's credentials; RESEND_* to send;
#   HOPDESK_APP_URL for the button.
#
# For every active client: the queue rows (R/notificaciones.R) whose wait is
# over and that are still open. Each row, decided against what S3 holds now
# (notif_decidir): dropped without an email when the tag changed, was taken
# off or the requisition is in the trash; otherwise one email per recipient
# (notif_destinatarios) not yet sent. A row is closed once everyone got it,
# or after NOTIF_VENCE_HORAS of failures (vencida). Every send is recorded
# right after it (notificaciones_enviadas.rds), so a re-run sends nothing
# twice. The queue is the app's: this job never writes it.
#
# A client that cannot be read whole (queue, record, tags, requisitions,
# users, tier config, preferences) is left out: nothing sent, nothing
# recorded, the next run tries again.
# Writes only under <cliente>/avisos/ (the role allows nothing else).
#
# THE LOG IS PUBLIC (a public repo's Actions log). It prints only
# "evento=<count>" lines from NOTIF_EVENTOS -- never a client, a name, an
# email, an amount or an error message. A client's error goes, with its
# text, to <cliente>/avisos/job_errores.rds and only counts in the log.
# tests/test_t138_notif_job.R fails if this file prints anything else.
# =============================================================================

# The weekly job's loader and helpers (job_cargar, job_clientes,
# job_guardar_prueba, .ERRORES_KEY): sourcing it defines them and runs nothing.
source("scripts/avisos_job.R")
NOTIF_JOB_ARCHIVOS <- c("R/requisiciones_persistence.R", "R/notificaciones.R", "R/notificaciones_correo.R")

NOTIF_EVENTOS <- c(
  "clientes", "clientes_ok", "omitido_lectura", "error_cliente", "pendientes",
  "enviado", "fallido", "ya_enviado", "descartada", "procesada", "vencida", "sin_destinatarios",
  "prueba_html", "prueba_no_escrito",
  "en_cola", "en_cola_fallido")   # Correo del usuario (2): kept for a user with no e-mail

.notif <- new.env(parent = emptyenv())
notif_reiniciar <- function() .notif$cuenta <- stats::setNames(integer(length(NOTIF_EVENTOS)), NOTIF_EVENTOS)
notif_contar <- function(evento, n = 1L) {
  if (!evento %in% NOTIF_EVENTOS) stop("evento de log desconocido", call. = FALSE)
  .notif$cuenta[[evento]] <- .notif$cuenta[[evento]] + as.integer(n)
  invisible(NULL)
}
notif_log <- function() sprintf("%s=%d", names(.notif$cuenta), as.integer(.notif$cuenta))

notif_cargar <- function() {
  job_cargar()
  for (f in NOTIF_JOB_ARCHIVOS) sys.source(f, envir = globalenv())
  invisible(TRUE)
}

# One row of the job's record, written right away (rebase on a strict read).
notif_registrar <- function(cid, clave, usuario, estado, motivo = NA_character_, resend_id = NA_character_) {
  fila <- tibble::tibble(id = uuid::UUIDgenerate(), clave = clave, usuario = usuario, estado = estado, motivo = motivo,
                         en = as.POSIXct(Sys.time(), tz = "UTC"), resend_id = resend_id)
  modificar_tabla(NOTIF_ENVIADAS_KEY, cid, .schema_notif_enviadas, function(df) dplyr::bind_rows(df, fila))
}

# Everything one client needs, read strictly; NULL if any read fails.
notif_leer_cliente <- function(cid) {
  tryCatch({
    u <- .s3_leer_para_escribir(S3_KEYS$usuarios, cid)
    if (!is.null(u) && !is.data.frame(u)) stop("usuarios.rds is not a table", call. = FALSE)
    conf <- .s3_leer_para_escribir(S3_KEYS$tiers_config, cid)
    pref <- .s3_leer_para_escribir(.PREFERENCIAS_KEY, cid)
    list(cola = leer_tabla_para_escribir(NOTIF_PENDIENTES_KEY, cid, .schema_notif_pendientes),
         enviadas = leer_tabla_para_escribir(NOTIF_ENVIADAS_KEY, cid, .schema_notif_enviadas),
         etiquetas = .req_leer("etiquetas", cid), reqs = .req_leer("requisiciones", cid),
         aprob = .req_leer("aprobaciones", cid), cfg = .req_config(cid),   # T165 §2
         usuarios = u, config = if (is.list(conf)) conf else NULL, prefs = if (is.data.frame(pref)) pref else NULL)
  }, error = function(e) NULL)
}

notif_cliente <- function(cid, ahora, prueba, url) {
  x <- notif_leer_cliente(cid)
  if (is.null(x)) return(notif_contar("omitido_lectura"))
  todo <- notif_por_procesar(x$cola, x$enviadas, ahora)
  notif_contar("pendientes", nrow(todo))
  if (!nrow(todo)) return(notif_contar("clientes_ok"))
  tema <- correo_tema(cid)
  n_html <- 0L
  for (k in seq_len(nrow(todo))) {
    fila <- todo[k, ]
    decision <- notif_decidir(fila, x$etiquetas, x$reqs, x$aprob, x$cfg)
    if (!identical(decision, "enviar")) {
      if (prueba) notif_contar("prueba_no_escrito") else notif_registrar(cid, fila$id, NA_character_, "descartada", decision)
      notif_contar("descartada")
      next
    }
    req <- x$reqs[x$reqs$id %in% fila$requisicion_id, , drop = FALSE][1, ]
    tipo <- notif_tipo(fila$tipo %||% NA_character_)[1]
    dests <- notif_destinatarios(x$usuarios, x$config, x$prefs, solicitante = req$creado_por, autor = fila$por,
                                 aprobadores = tipo == "por_aprobar", solo_solicitante = tipo == "decision",
                                 sin_correo = TRUE)   # Correo del usuario (2): those with no e-mail go to their queue
    if (!nrow(dests)) {
      if (prueba) notif_contar("prueba_no_escrito") else notif_registrar(cid, fila$id, NA_character_, "procesada", "sin_destinatarios")
      notif_contar("sin_destinatarios")
      next
    }
    ya <- x$enviadas$usuario[x$enviadas$clave %in% fila$id & x$enviadas$estado %in% "enviada"]
    # MÓVIL F3 (D2, OK del Coordinador): the button opens THIS requisition
    # (app.R reads ?req=<id> once signed in); without an address, none.
    url_req <- if (nzchar(url %||% "") && !is.na(req$id)) paste0(url, if (grepl("?", url, fixed = TRUE)) "&" else "?", "req=", utils::URLencode(req$id, reserved = TRUE)) else url
    d <- notif_correo_datos(fila, req, tema = tema, url = url_req,
                            decision = if (tipo == "decision") x$aprob[x$aprob$id %in% fila$ref_id, , drop = FALSE])
    fallas <- 0L
    for (i in seq_len(nrow(dests))) {
      dest <- dests[i, ]
      if (dest$usuario %in% ya) { notif_contar("ya_enviado"); next }
      html <- notif_correo_html(d, dest)
      # Correo del usuario (2): no address -> their queue (R/correos_pendientes.R),
      # clave notif|<row id>, valid CORREOS_PENDIENTES_DIAS days; delivered when
      # they register one. Kept is not a failure (the row closes); a keep
      # that failed is one (the row is tried again, nothing lost).
      if (!length(dest$correos[[1]])) {
        if (prueba) { notif_contar("prueba_no_escrito"); next }
        ok <- tryCatch(correos_pendientes_guardar(cid, dest$usuario, paste0("notif|", fila$id),
                                                  notif_correo_asunto(d, dest$idioma), html,
                                                  vence = as.POSIXct(ahora, tz = "UTC") + CORREOS_PENDIENTES_DIAS * 86400,
                                                  ahora = ahora), error = function(e) FALSE)
        if (isTRUE(ok)) notif_contar("en_cola") else { fallas <- fallas + 1L; notif_contar("en_cola_fallido") }
        next
      }
      if (prueba) {
        n_html <- n_html + 1L
        job_guardar_prueba(cid, sprintf("notif_%s_%d.html", format(ahora, "%Y%m%d%H%M", tz = "UTC"), n_html), html)
        notif_contar("prueba_html")
        next
      }
      r <- send_email(dest$correos[[1]], notif_correo_asunto(d, dest$idioma), html, queue_on_fail = FALSE)
      if (!isTRUE(r)) { fallas <- fallas + 1L; notif_contar("fallido"); next }
      notif_registrar(cid, fila$id, dest$usuario, "enviada", resend_id = as.character(attr(r, "resend_id") %||% NA))
      notif_contar("enviado")
    }
    if (prueba) { notif_contar("prueba_no_escrito"); next }
    if (fallas == 0L) { notif_registrar(cid, fila$id, NA_character_, "procesada"); notif_contar("procesada") }
    else if (fila$en < as.POSIXct(ahora, tz = "UTC") - NOTIF_VENCE_HORAS * 3600) {
      notif_registrar(cid, fila$id, NA_character_, "vencida", "fallas")
      notif_contar("vencida")
    }
  }
  notif_contar("clientes_ok")
}

# Runs the job silently and returns the log lines. stop()s only when the run
# cannot start (unreadable client registry).
notif_correr <- function(prueba = !identical(tolower(Sys.getenv("NOTIF_PRUEBA")), "false"), ahora = Sys.time()) {
  url <- tryCatch(app_public_url(), error = function(e) "")
  notif_reiniciar()
  callar <- function(expr) withCallingHandlers(expr,
    message = function(m) invokeRestart("muffleMessage"),
    warning = function(w) invokeRestart("muffleWarning"))
  utils::capture.output(callar({
    clientes <- job_clientes()
    notif_contar("clientes", length(clientes))
    for (cid in clientes)
      tryCatch(notif_cliente(cid, ahora, prueba, url), error = function(e) {
        notif_contar("error_cliente")
        if (prueba) return(notif_contar("prueba_no_escrito"))
        tryCatch(modificar_tabla(.ERRORES_KEY, cid, .schema_errores, function(df) dplyr::bind_rows(df,
                   tibble::tibble(cuando = as.POSIXct(Sys.time(), tz = "UTC"), modo = "notificaciones",
                                  mensaje = substr(conditionMessage(e), 1L, 500L)))), error = function(e2) NULL)
      })
  }), type = "output")
  notif_log()
}

# Loading is inside the same guard: a failed library() or sys.source() would
# otherwise print its error to the public log.
if (sys.nframe() == 0L) {
  lineas <- tryCatch(suppressWarnings(suppressMessages({ notif_cargar(); notif_correr() })),
                     error = function(e) { cat("job_no_arranco=1\n"); quit(status = 1L) })
  cat(lineas, sep = "\n")
  if (.notif$cuenta[["error_cliente"]] > 0L || .notif$cuenta[["fallido"]] > 0L) quit(status = 1L)
}
