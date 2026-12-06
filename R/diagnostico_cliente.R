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
#   [DIAG] tope de clics alcanzado (navegador|servidor) s=2 cid=networks
# No user data: `que` is a zone and a tab's data-value, never a date, an
# amount or a name; every run of 4+ digits becomes "#"; the client_id is the
# tenant's slug (as log_action() logs it). Only message(): no S3, nothing
# shown, no i18n keys. The browser caps itself (100 clicks / 20 errors per
# page load), and the server caps again per session -- the browser is not
# to be trusted.
# =============================================================================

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
  shiny::observeEvent(input$hd_diag, {
    tryCatch(.diag_evento(input$hd_diag, cuenta, sesion_n, cliente, tope_clics, tope_errores, escribir, ahora_ms),
             error = function(e) NULL)   # a malformed event is dropped, never an error
  }, ignoreInit = TRUE)
  invisible(cuenta)
}

.diag_evento <- function(ev, cuenta, sesion_n, cliente, tope_clics, tope_errores, escribir, ahora_ms) {
  if (!is.list(ev)) return(invisible(FALSE))
  tipo <- ev$tipo
  if (!is.character(tipo) || length(tipo) != 1L || !tipo %in% c("clic", "error", "tope")) return(invisible(FALSE))
  sfx <- sprintf(" s=%s cid=%s", if (is.numeric(sesion_n) && length(sesion_n) == 1L && !is.na(sesion_n)) as.integer(sesion_n) else "-",
                 .diag_cid(cliente))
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
