# =============================================================================
# R/diagnostico_cliente.R  (VEL-CLIC)
# What the browser says about itself, one line per event in the server log:
# clicks on the navbar, the Cobros/Pagos switch and a calendar day, and the
# page's JavaScript errors (www/hd_diagnostico.js sends them as
# input$hd_diag). Added after 11 minutes of a dead page in prod
# (tablas/reportes/VEL_traba_prod_20261206.md): with these lines the next one
# tells "the clicks never left the browser" from "they arrived late" from
# "they arrived and nothing was drawn".
#   [CLIC] que=nav:CAL n=7 retraso=0.4s s=2 cid=networks [tapado=div#x.y]
#   [JS_ERROR] msg="..." donde=app.js:120:5 n=3 s=2 cid=networks
#     (the message can carry text without digits -- a JS error may quote a
#     value from the page; accepted risk, digit runs are still masked)
#   [DIAG] tope de clics alcanzado (navegador|servidor) s=2 cid=networks
# No user data: `que` is a zone and a tab's data-value, never a date, an
# amount or a name; every run of 4+ digits becomes "#"; the client_id is the
# tenant's slug (as log_action() logs it). Only message(): no S3, nothing
# shown, no i18n keys. The browser caps itself (100 clicks / 20 errors per
# page load), and the server caps again per session -- the browser is not
# to be trusted.
# VEL-TIEMPO: how long each real opening took, measured by the browser
# (www/hd_diagnostico.js, section T) and written as ONE line per session:
#   [TIEMPO] entrada=2.1s escribir=6.0s recarga=14.2s app=41.0s datos=97.3s
#     quieta=118.4s kb_datos=2310 kb_quieta=2950 total=123.5s desde=clic
#     proceso_nuevo=si proceso=12s motivo=quitar oculta=no s=6 cid=networks [cierre=si]
# oculta=si: the tab was in the background at some point (document.visibilityState);
# Chrome slows its timers there, so those numbers are inflated.
# Seconds from the click on "Entrar" (desde=clic) or, without the sign-in
# marks, from the app page's start (desde=pagina). "nunca" = it never came
# in the browser's 5 minutes; cierre=si = the session closed first (written
# by onSessionEnded with the last progress: the "reloaded several times"
# case). Only the app page sends these, so the sign-in session that closes
# on the reload never writes one. kb_* are characters received on Shiny's
# socket / 1024, never their content.
# =============================================================================

# The process: when this file was loaded and the first session that sent
# times (the first REAL app session of this R process -> proceso_nuevo=si).
.diag_proceso <- new.env(parent = emptyenv())
.diag_proceso$inicio <- Sys.time()
.diag_proceso$primera <- NULL

# Text from the browser, made safe for one log line: a single string or NULL;
# runs of 4+ digits -> "#" (RFC, folios, amounts), no line breaks or double
# quotes, cut to `max` characters. Anything that is not one string -> NULL.
.diag_limpiar <- function(x, max) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) return(NULL)
  x <- substr(x, 1L, 2000L)
  x <- gsub("[0-9]{4,}", "#", x)
  x <- gsub("[[:cntrl:]]+", " ", x)
  x <- gsub("\"", "'", x, fixed = TRUE)
  substr(x, 1L, max)
}

# The tenant's slug for the line, or "-" while it is not known.
.diag_cid <- function(cliente) {
  cid <- tryCatch(cliente(), error = function(e) NULL)
  if (!is.character(cid) || length(cid) != 1L || is.na(cid) || !grepl("^[a-z0-9-]{1,40}$", cid)) "-" else cid
}

# The session's observer. `sesion_n`: this process's session number (app.R's
# .sn); `cliente`: a function returning the session's client_id (NULL while
# signed out). `escribir` is message() in the app; tests pass a collector.
# Returns the per-session counter environment, invisibly (for tests).
diagnostico_cliente_server <- function(input, session, sesion_n = NA, cliente = function() NULL,
                                       tope_clics = 150L, tope_errores = 30L,
                                       escribir = function(linea) message(linea),
                                       ahora_ms = function() as.numeric(Sys.time()) * 1000) {
  # Counted in THIS session's environment: two sessions never share it.
  cuenta <- new.env(parent = emptyenv())
  cuenta$clic <- 0L; cuenta$error <- 0L
  cuenta$avisado <- c(clic = FALSE, error = FALSE)
  # The browser's own {tipo:'tope'}: written once per kind and session (a
  # browser that repeats it must not fill the log).
  cuenta$avisado_nav <- c(clic = FALSE, error = FALSE)
  # VEL-TIEMPO: the last progress, whether the line was written, the process's
  # age when this session started.
  cuenta$tiempo <- NULL; cuenta$tiempo_escrito <- FALSE; cuenta$tiempo_n <- 0L
  cuenta$proceso_s <- as.numeric(difftime(Sys.time(), .diag_proceso$inicio, units = "secs"))
  cuenta$proceso_nuevo <- NA
  if (!is.null(session) && is.function(session$onSessionEnded))
    session$onSessionEnded(function() tryCatch(.diag_tiempo_cierre(cuenta, sesion_n, cliente, escribir),
                                               error = function(e) NULL))
  shiny::observeEvent(input$hd_diag, {
    tryCatch(.diag_evento(input$hd_diag, cuenta, sesion_n, cliente, tope_clics, tope_errores, escribir, ahora_ms),
             error = function(e) NULL)   # a malformed event is dropped, never an error
  }, ignoreInit = TRUE)
  invisible(cuenta)
}

.diag_evento <- function(ev, cuenta, sesion_n, cliente, tope_clics, tope_errores, escribir, ahora_ms) {
  if (!is.list(ev)) return(invisible(FALSE))
  tipo <- ev$tipo
  if (!is.character(tipo) || length(tipo) != 1L || !tipo %in% c("clic", "error", "tope", "tiempo")) return(invisible(FALSE))
  if (identical(tipo, "tiempo")) return(.diag_tiempo(ev, cuenta, sesion_n, cliente, escribir))
  sfx <- .diag_sfx(sesion_n, cliente)
  n <- suppressWarnings(as.integer(ev$n)); n <- if (length(n) == 1L && !is.na(n)) n else NA_integer_
  if (identical(tipo, "tope")) {
    cual <- ev$cual
    if (!is.character(cual) || length(cual) != 1L || !cual %in% c("clic", "error")) return(invisible(FALSE))
    if (cuenta$avisado_nav[[cual]]) return(invisible(FALSE))
    cuenta$avisado_nav[[cual]] <- TRUE
    escribir(sprintf("[DIAG] tope de %s alcanzado (navegador)%s", if (cual == "clic") "clics" else "errores", sfx))
    return(invisible(TRUE))
  }
  clave <- tipo
  tope <- if (identical(clave, "clic")) tope_clics else tope_errores
  if (cuenta[[clave]] >= tope) {
    if (!cuenta$avisado[[clave]]) {
      cuenta$avisado[[clave]] <- TRUE
      escribir(sprintf("[DIAG] tope de %s alcanzado (servidor)%s", if (clave == "clic") "clics" else "errores", sfx))
    }
    return(invisible(FALSE))
  }
  if (identical(tipo, "clic")) {
    que <- .diag_limpiar(ev$que, 80L)
    if (is.null(que) || !grepl("^(nav|cal_toggle|cal_dia):", que)) return(invisible(FALSE))
    # retraso = the server's clock minus the browser's at the click. It also
    # carries the difference between the two clocks: what is read is the
    # jump from one click to the next, not the absolute value.
    t <- suppressWarnings(as.numeric(ev$t))
    retraso <- if (length(t) == 1L && is.finite(t)) sprintf("%.1fs", (ahora_ms() - t) / 1000) else "-"
    tapado <- .diag_limpiar(ev$tapado, 60L)
    cuenta$clic <- cuenta$clic + 1L
    escribir(sprintf("[CLIC] que=%s n=%s retraso=%s%s%s", que, if (is.na(n)) "-" else n, retraso, sfx,
                     if (is.null(tapado) || !nzchar(tapado)) "" else paste0(" tapado=", tapado)))
    return(invisible(TRUE))
  }
  msg <- .diag_limpiar(ev$msg, 200L); donde <- .diag_limpiar(ev$donde, 80L)
  if (is.null(msg)) return(invisible(FALSE))
  cuenta$error <- cuenta$error + 1L
  escribir(sprintf("[JS_ERROR] msg=\"%s\" donde=%s n=%s%s", msg, if (is.null(donde)) "-" else donde,
                   if (is.na(n)) "-" else n, sfx))
  invisible(TRUE)
}

.diag_sfx <- function(sesion_n, cliente)
  sprintf(" s=%s cid=%s", if (is.numeric(sesion_n) && length(sesion_n) == 1L && !is.na(sesion_n)) as.integer(sesion_n) else "-",
          .diag_cid(cliente))

# ── VEL-TIEMPO ───────────────────────────────────────────────────────────────
DIAG_TIEMPO_CAMPOS <- c("entrada", "escribir", "recarga", "app", "datos", "quieta")
DIAG_TIEMPO_MAX_S  <- 3600      # a number outside [0, 3600] s is "-"
DIAG_TIEMPO_MAX_KB <- 1e6
DIAG_TIEMPO_EVENTOS <- 10L      # timing events read per session (the browser sends 2-3)

# One number from the browser, bounded: a finite number in [0, max], or NULL.
.diag_num <- function(x, max) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < 0 || x > max) return(NULL)
  x
}

# The browser's event, cleaned: only the known fields, only bounded numbers,
# only the known words. NULL when it is not a timing event at all.
.diag_tiempo_limpio <- function(ev) {
  fase <- ev$fase; desde <- ev$desde
  if (!is.character(fase) || length(fase) != 1L || !fase %in% c("avance", "final")) return(NULL)
  if (!is.character(desde) || length(desde) != 1L || !desde %in% c("clic", "pagina")) return(NULL)
  motivo <- ev$motivo
  if (!is.character(motivo) || length(motivo) != 1L || !motivo %in% c("quitar", "tope", "error")) motivo <- NULL
  oculta <- ev$oculta
  v <- list(fase = fase, desde = desde, motivo = motivo,
            oculta = if (is.logical(oculta) && length(oculta) == 1L && !is.na(oculta)) oculta else NULL)
  for (k in c(DIAG_TIEMPO_CAMPOS, "total")) v[[k]] <- .diag_num(ev[[k]], DIAG_TIEMPO_MAX_S)
  for (k in c("kb_datos", "kb_quieta")) v[[k]] <- .diag_num(ev[[k]], DIAG_TIEMPO_MAX_KB)
  v
}

# The line. `cierre`: written by onSessionEnded (the browser never sent its
# final event). Missing datos/quieta at the end = "nunca": never came.
.diag_tiempo_linea <- function(v, cuenta, sesion_n, cliente, cierre = FALSE) {
  s <- function(k) if (is.null(v[[k]])) "-" else sprintf("%.1fs", v[[k]])
  nunca <- function(k) if (is.null(v[[k]])) "nunca" else sprintf("%.1fs", v[[k]])
  kb <- function(k) if (is.null(v[[k]])) "-" else sprintf("%d", as.integer(round(v[[k]])))
  sprintf("[TIEMPO] entrada=%s escribir=%s recarga=%s app=%s datos=%s quieta=%s kb_datos=%s kb_quieta=%s total=%s desde=%s proceso_nuevo=%s proceso=%ds motivo=%s oculta=%s%s%s",
          s("entrada"), s("escribir"), s("recarga"), s("app"), nunca("datos"), nunca("quieta"),
          kb("kb_datos"), kb("kb_quieta"), s("total"), v$desde,
          if (isTRUE(cuenta$proceso_nuevo)) "si" else "no", as.integer(round(cuenta$proceso_s)),
          if (is.null(v$motivo)) "-" else v$motivo, if (is.null(v$oculta)) "-" else if (v$oculta) "si" else "no",
          .diag_sfx(sesion_n, cliente), if (cierre) " cierre=si" else "")
}

.diag_tiempo <- function(ev, cuenta, sesion_n, cliente, escribir) {
  if (isTRUE(cuenta$tiempo_escrito) || cuenta$tiempo_n >= DIAG_TIEMPO_EVENTOS) return(invisible(FALSE))
  v <- .diag_tiempo_limpio(ev)
  if (is.null(v)) return(invisible(FALSE))
  cuenta$tiempo_n <- cuenta$tiempo_n + 1L
  if (is.na(cuenta$proceso_nuevo)) {   # the first real app session of this process
    if (is.null(.diag_proceso$primera)) .diag_proceso$primera <- cuenta
    cuenta$proceso_nuevo <- identical(.diag_proceso$primera, cuenta)
  }
  cuenta$tiempo <- v
  if (!identical(v$fase, "final")) return(invisible(FALSE))
  cuenta$tiempo_escrito <- TRUE
  escribir(.diag_tiempo_linea(v, cuenta, sesion_n, cliente))
  invisible(TRUE)
}

# The session closed before the browser's final event: the last progress,
# once. A session that never sent times (the sign-in page, an invitation)
# writes nothing.
.diag_tiempo_cierre <- function(cuenta, sesion_n, cliente, escribir) {
  if (isTRUE(cuenta$tiempo_escrito) || is.null(cuenta$tiempo)) return(invisible(FALSE))
  cuenta$tiempo_escrito <- TRUE
  escribir(.diag_tiempo_linea(cuenta$tiempo, cuenta, sesion_n, cliente, cierre = TRUE))
  invisible(TRUE)
}
