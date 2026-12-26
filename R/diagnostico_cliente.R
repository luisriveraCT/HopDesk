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
#   [TIEMPO] utc=2026-12-10T15:08:16.797Z entrada=2.1s escribir=6.0s recarga=14.2s app=41.0s datos=97.3s
#     quieta=118.4s kb_datos=2310 kb_quieta=2950 total=123.5s desde=clic
#     proceso_nuevo=si proceso=12s motivo=quitar oculta=no oculta_s=0.0s vuelta=- soltada=cuadros conexion=1.2s
#     s=6 cid=acme [cierre=si]
# oculta=si: the tab was in the background at some point (document.visibilityState);
# Chrome slows its timers there, so before PERF18 those numbers were inflated.
# PERF18 (the browser marks from events too, so a hidden tab no longer
# inflates datos/quieta): oculta_s = seconds hidden while the page opened;
# vuelta = seconds from the person's return to the tab to data on screen
# ("-" never hidden, "nunca" hidden and not back within the browser's
# 5 minutes); soltada = how the loading overlay went (cuadros | directa |
# tope | error). A browser with the code before PERF18 sends none of the
# three: oculta_s=- vuelta=- soltada=- (tablas/scripts/vel_prod.R: medida=v1).
# conexion (VEL-CONEXION) = seconds from the app page's start to Shiny
# connected (whatever desde says); "-" from a browser before it. It tells the
# network from the server: on 2026-12-17 the socket took ~189 s (Wi-Fi down)
# and the server then took 14 s.
# utc= (PERF14): when R wrote the line, UTC with milliseconds (.diag_utc()).
# Seconds from the click on "Entrar" (desde=clic) or, without the sign-in
# marks, from the app page's start (desde=pagina). "nunca" = it never came
# in the browser's 5 minutes; cierre=si = the session closed first (written
# by onSessionEnded with the last progress: the "reloaded several times"
# case). Only the app page sends these, so the sign-in session that closes
# on the reload never writes one. kb_* are characters received on Shiny's
# socket / 1024, never their content.
# PERF9: which outputs take the time in that opening, measured by the browser
# from Shiny's own messages (www/hd_diagnostico.js, section S), plus how
# much of it the process spent on other sessions, measured here. ONE line:
#   [SALIDAS] utc=2026-12-10T15:08:16.803Z n=41 dobles=14 ronda2=empresa_ui@18.3s orden2=a,b,c
#     entradas=month_sel@2.1s srv=9.8s huecos=3/7.4s/max=4.1s nav=12/3.1s/max=0.8s
#     costo=38ms/max=2.1ms custom=hdt-datos:7@22.1s top=id:22.4s/srv=3.1s/2r/kb=180,...
#     vivas=3 abriendo=1/max=2 solape=21.4s bloqueado=26.0s desde=clic s=6 cid=networks
# Only output and input ids (masked: see DIAG_FAMILIAS), message types,
# seconds and sizes; never a value. Details in tablas/reportes/PERF9_paso0.md.
# =============================================================================

# The process: when this file was loaded and the first session that sent
# times (the first REAL app session of this R process -> proceso_nuevo=si).
.diag_proceso <- new.env(parent = emptyenv())
.diag_proceso$inicio <- Sys.time()
.diag_proceso$primera <- NULL
# PERF9: the sessions open in the process, the register of openings, and the
# heartbeat's count of seconds R was busy (see the PERF9 section at the end).
# Only numbers and keys: nothing here holds a session.
.diag_proceso$vivas <- 0L
.diag_proceso$aperturas <- new.env(parent = emptyenv())
.diag_proceso$n_aperturas <- 0L
.diag_proceso$bloqueado <- 0
.diag_proceso$latido <- FALSE
.diag_proceso$latido_esperado <- NA_real_
.diag_proceso$ahora <- function() as.numeric(Sys.time())   # seconds; tests put a fake clock here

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
                                       ahora_ms = function() as.numeric(Sys.time()) * 1000,
                                       perfilar = FALSE) {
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
  # PERF9: this session's opening in the process's register (set by its first
  # timing event), and its one [SALIDAS] line.
  cuenta$apertura <- NULL; cuenta$salidas_escrito <- FALSE; cuenta$salidas_n <- 0L
  tryCatch(.diag_proceso$vivas <- .diag_proceso$vivas + 1L, error = function(e) NULL)
  # PERF19a: app.R asks for the profile of an app session's opening
  # (perfilar = TRUE, never on the sign-in page); R/perfil_apertura.R decides
  # whether it runs. get0: some fixtures load this file without that one.
  if (isTRUE(perfilar)) tryCatch({
    f <- get0("perfil_apertura_iniciar", mode = "function")
    if (!is.null(f)) f(sesion_n, escribir, vivas = .diag_proceso$vivas - 1L)
  }, error = function(e) NULL)
  if (!is.null(session) && is.function(session$onSessionEnded))
    session$onSessionEnded(function() {
      tryCatch(.diag_tiempo_cierre(cuenta, sesion_n, cliente, escribir), error = function(e) NULL)
      tryCatch({
        .diag_proceso$vivas <- max(0L, .diag_proceso$vivas - 1L)
        .diag_apertura_cerrar(cuenta$apertura)
      }, error = function(e) NULL)
      tryCatch({   # PERF19a: closed before its data came (a reload, a closed tab)
        f <- get0("perfil_apertura_cerrar", mode = "function")
        if (!is.null(f)) f(sesion_n, "cierre", escribir)
      }, error = function(e) NULL)
    })
  shiny::observeEvent(input$hd_diag, {
    tryCatch(.diag_evento(input$hd_diag, cuenta, sesion_n, cliente, tope_clics, tope_errores, escribir, ahora_ms),
             error = function(e) NULL)   # a malformed event is dropped, never an error
  }, ignoreInit = TRUE)
  invisible(cuenta)
}

.diag_evento <- function(ev, cuenta, sesion_n, cliente, tope_clics, tope_errores, escribir, ahora_ms) {
  if (!is.list(ev)) return(invisible(FALSE))
  tipo <- ev$tipo
  if (!is.character(tipo) || length(tipo) != 1L || !tipo %in% c("clic", "error", "tope", "tiempo", "salidas")) return(invisible(FALSE))
  if (identical(tipo, "tiempo")) return(.diag_tiempo(ev, cuenta, sesion_n, cliente, escribir))
  if (identical(tipo, "salidas")) return(.diag_salidas(ev, cuenta, sesion_n, cliente, escribir))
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

# PERF14: the line's own time, in UTC with milliseconds, right after the tag
# ("[TIEMPO] utc=2026-12-10T15:08:16.797Z ..."). The platform's time is when
# its log received the line (seconds later when its buffer is busy); this one
# is when the app wrote it. app.R writes the same format in [SESSION].
.diag_utc <- function(t = Sys.time()) format(t, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")

# PERF14: which commit this R process runs, once at its start, for the speed
# logs ("[VERSION] utc=… <hash>"; tablas/scripts/vel_prod.R reads it per
# process -- on AWS there is no other record). The deploy writes the file
# VERSION with the package's hash (infra/servidor/publicar.sh). Without the
# file, or with anything but a hash, it writes nothing; whatever fails here,
# the app starts anyway. app.R calls it once, unconditionally, after its
# source() block (tests/test_stage7_global_always_resourced.R: no `if` there).
diag_linea_version <- function(archivo = "VERSION", escribir = message) {
  if (!file.exists(archivo)) return(invisible(FALSE))
  v <- tryCatch(tolower(trimws(readLines(archivo, n = 1L, warn = FALSE))), error = function(e) character())
  if (length(v) != 1L || is.na(v) || !grepl("^[0-9a-f]{7,40}$", v)) return(invisible(FALSE))
  escribir(sprintf("[VERSION] utc=%s %s", .diag_utc(), v))
  invisible(TRUE)
}

# ── VEL-TIEMPO ───────────────────────────────────────────────────────────────
DIAG_TIEMPO_CAMPOS <- c("entrada", "escribir", "recarga", "app", "datos", "quieta")
DIAG_TIEMPO_MAX_S  <- 3600      # a number outside [0, 3600] s is "-"
DIAG_TIEMPO_MAX_KB <- 1e6
DIAG_TIEMPO_EVENTOS <- 10L      # timing events read per session (the browser sends 2-4)
DIAG_TIEMPO_SOLTADA <- c("cuadros", "directa", "tope", "error")   # PERF18: overlay_init.js's _hldSoltar()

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
  soltada <- ev$soltada
  if (!is.character(soltada) || length(soltada) != 1L || !soltada %in% DIAG_TIEMPO_SOLTADA) soltada <- NULL
  v <- list(fase = fase, desde = desde, motivo = motivo,
            oculta = if (is.logical(oculta) && length(oculta) == 1L && !is.na(oculta)) oculta else NULL,
            soltada = soltada)
  for (k in c(DIAG_TIEMPO_CAMPOS, "total", "oculta_s", "vuelta", "conexion")) v[[k]] <- .diag_num(ev[[k]], DIAG_TIEMPO_MAX_S)
  for (k in c("kb_datos", "kb_quieta")) v[[k]] <- .diag_num(ev[[k]], DIAG_TIEMPO_MAX_KB)
  v
}

# The line. `cierre`: written by onSessionEnded (the browser never sent its
# final event). Missing datos/quieta at the end = "nunca": never came.
.diag_tiempo_linea <- function(v, cuenta, sesion_n, cliente, cierre = FALSE) {
  s <- function(k) if (is.null(v[[k]])) "-" else sprintf("%.1fs", v[[k]])
  nunca <- function(k) if (is.null(v[[k]])) "nunca" else sprintf("%.1fs", v[[k]])
  kb <- function(k) if (is.null(v[[k]])) "-" else sprintf("%d", as.integer(round(v[[k]])))
  # PERF18: no oculta_s = a browser with the code before it (nothing to say
  # about the return); hidden and no vuelta = not back in time
  vuelta <- if (!is.null(v$vuelta)) sprintf("%.1fs", v$vuelta) else
    if (!is.null(v$oculta_s) && isTRUE(v$oculta)) "nunca" else "-"
  sprintf("[TIEMPO] utc=%s entrada=%s escribir=%s recarga=%s app=%s datos=%s quieta=%s kb_datos=%s kb_quieta=%s total=%s desde=%s proceso_nuevo=%s proceso=%ds motivo=%s oculta=%s oculta_s=%s vuelta=%s soltada=%s conexion=%s%s%s",
          .diag_utc(), s("entrada"), s("escribir"), s("recarga"), s("app"), nunca("datos"), nunca("quieta"),
          kb("kb_datos"), kb("kb_quieta"), s("total"), v$desde,
          if (isTRUE(cuenta$proceso_nuevo)) "si" else "no", as.integer(round(cuenta$proceso_s)),
          if (is.null(v$motivo)) "-" else v$motivo, if (is.null(v$oculta)) "-" else if (v$oculta) "si" else "no",
          s("oculta_s"), vuelta, if (is.null(v$soltada)) "-" else v$soltada, s("conexion"),
          .diag_sfx(sesion_n, cliente), if (cierre) " cierre=si" else "")
}

.diag_tiempo <- function(ev, cuenta, sesion_n, cliente, escribir) {
  if (isTRUE(cuenta$tiempo_escrito) || cuenta$tiempo_n >= DIAG_TIEMPO_EVENTOS) return(invisible(FALSE))
  v <- .diag_tiempo_limpio(ev)
  if (is.null(v)) return(invisible(FALSE))
  cuenta$tiempo_n <- cuenta$tiempo_n + 1L
  # PERF9: only the app page sends times, so only a real opening enters the
  # register (the sign-in page never does); it leaves it with the final event.
  tryCatch(.diag_apertura_iniciar(cuenta), error = function(e) NULL)
  # ... with the final event, or with the data ready: PERF18, a hidden tab
  # sends a progress with datos and quieta and keeps its final for the
  # person's return -- the opening itself is over.
  if (identical(v$fase, "final") || (!is.null(v$datos) && !is.null(v$quieta))) {
    tryCatch(.diag_apertura_cerrar(cuenta$apertura), error = function(e) NULL)
    tryCatch({   # PERF19a: the same moment ends the profile, if this session has it
      f <- get0("perfil_apertura_cerrar", mode = "function")
      if (!is.null(f)) f(sesion_n, if (!is.null(v$datos) && !is.null(v$quieta)) "quieta" else "final", escribir)
    }, error = function(e) NULL)
  }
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

# ── PERF9 ────────────────────────────────────────────────────────────────────
# Id prefixes the code completes with DATA (an empresa's initials, a note's
# id, a currency, a tier...): in the line they keep the prefix and lose the
# rest ("pagarHoy-calc_*"). www/hd_diagnostico.js has the same list, and
# tests/test_perf9_salidas.R (G) fails if the two differ or if the code
# builds an id from data with a prefix that is not here.
DIAG_FAMILIAS <- c(
  "apr_", "bal_", "bal_cur_", "calc_", "cancel_note_", "cfg_", "chk_emp_",
  "conf_cuenta_ap_", "conf_cuenta_ar_", "conf_fecha_ap_", "conf_fecha_ar_",
  "confirm_ap_", "confirm_ar_", "cur_sel_", "delete_note_", "dg_dur_",
  "dl_ppl_", "dl_preview_", "do_confirm_ap_", "do_confirm_ar_", "edit_note_",
  "editor_permisos_grupo_", "fx_date_", "fx_mode_", "fx_rate_", "hdpanel_", "hdr_ap_",
  "hdr_ar_", "hop_dur_", "ic_", "ic_ap_", "ic_ar_", "invite_err_", "legend_",
  "open_icmap_", "perm_", "ph_badge_", "ppl_clasif_", "ppl_cuenta_",
  "pwiz_cargo_desc_", "pwiz_cargo_fecha_", "pwiz_cargo_moneda_",
  "pwiz_cargo_monto_", "pwiz_cargo_rm_", "pwiz_imp_base_", "pwiz_imp_nombre_",
  "pwiz_imp_rm_", "pwiz_imp_tipo_", "pwiz_imp_valor_", "pwiz_rm_custom_date_",
  "remove_ap_", "remove_ar_", "save_note_", "secret_", "tbl_",
  "c_", "export_fx_", "pwiz_")
DIAG_SALIDAS_LINEA   <- 1500L   # characters, the whole line
DIAG_SALIDAS_EVENTOS <- 3L      # 'salidas' events read per session (the browser sends 1)
DIAG_APERTURA_MAX_S  <- 300     # an opening the browser never closed ends here (5 min)
DIAG_APERTURA_PODA_S <- 600     # closed openings kept this long, for the overlaps
DIAG_LATIDO_S        <- 0.2     # the heartbeat's period
DIAG_LATIDO_UMBRAL_S <- 0.05    # a later lateness below this is the timer's jitter, not R busy

# One id from the browser (an output's, an input's, a custom message's
# table), made safe: each "-" part that starts with a family keeps only the
# prefix; runs of 4+ digits -> "#", hex runs of 8+ with a digit -> "#"; only
# [A-Za-z0-9_.:*#-], at most 60. Anything else -> NULL (dropped).
.diag_id <- function(x) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x)) return(NULL)
  p <- strsplit(substr(x, 1L, 200L), "-", fixed = TRUE)[[1]]
  fam <- DIAG_FAMILIAS[order(-nchar(DIAG_FAMILIAS))]
  for (i in seq_along(p)) {
    f <- fam[nchar(p[i]) > nchar(fam) & startsWith(p[i], fam)]
    if (length(f)) p[i] <- paste0(f[[1]], "*")
  }
  x <- gsub("[0-9]{4,}", "#", paste(p, collapse = "-"))
  m <- gregexpr("[0-9A-Fa-f]{8,}", x)
  r <- regmatches(x, m)[[1]]
  if (length(r)) regmatches(x, m) <- list(ifelse(grepl("[0-9]", r), "#", r))
  x <- substr(x, 1L, 60L)
  if (!grepl("^[A-Za-z0-9_.:*#-]+$", x)) return(NULL)
  x
}

# A list from the browser (array of objects or of strings), as a plain list,
# at most `tope` items.
.diag_items <- function(x, tope) {
  if (is.null(x)) return(list())
  if (is.data.frame(x)) x <- lapply(seq_len(nrow(x)), function(i) as.list(x[i, , drop = FALSE]))
  else if (!is.list(x)) x <- as.list(x)
  utils::head(x, tope)
}
.diag_de <- function(item, k) if (is.list(item)) item[[k]] else NULL
.diag_entero <- function(x, max = 1e5) { v <- .diag_num(x, max); if (is.null(v)) NULL else as.integer(round(v)) }

# Items joined with "," while they fit in `presupuesto` characters; "+N" when
# some did not.
.diag_lista <- function(v, presupuesto) {
  v <- unlist(v)
  if (!length(v)) return("-")
  out <- character(0); usado <- 0L
  for (i in seq_along(v)) {
    n <- nchar(v[[i]]) + (i > 1L)
    if (usado + n > presupuesto) { out <- c(out, sprintf("+%d", length(v) - i + 1L)); break }
    out <- c(out, v[[i]]); usado <- usado + n
  }
  paste(out, collapse = ",")
}

# ── The register of openings ──
# An opening: from a session's first timing event to its final one, or to
# the progress that brings datos and quieta (PERF18: a hidden tab keeps its
# final for the person's return), or to its close, or DIAG_APERTURA_MAX_S.
# Kept as numbers only: start, end, the
# heartbeat's count at both ends, the others opening at the start and at most.
.diag_abiertas <- function() {
  A <- .diag_proceso$aperturas
  k <- ls(A, sorted = TRUE)
  k[vapply(k, function(i) is.null(A[[i]]$fin), logical(1))]
}

.diag_aperturas_podar <- function(ahora) {
  A <- .diag_proceso$aperturas
  for (k in ls(A)) { f <- A[[k]]$fin; if (!is.null(f) && ahora - f > DIAG_APERTURA_PODA_S) rm(list = k, envir = A) }
}

.diag_apertura_iniciar <- function(cuenta) {
  if (!is.null(cuenta$apertura)) return(invisible(FALSE))
  P <- .diag_proceso; ahora <- P$ahora()
  .diag_aperturas_podar(ahora)
  .diag_latido_cuenta(ahora)
  abiertas <- .diag_abiertas()
  otras <- length(abiertas)
  for (o in abiertas) {   # every opening under way now has one more beside it
    a <- P$aperturas[[o]]; a$max_otras <- max(a$max_otras, otras); assign(o, a, envir = P$aperturas)
  }
  P$n_aperturas <- P$n_aperturas + 1L
  k <- sprintf("%08d", P$n_aperturas)
  assign(k, list(ini = ahora, fin = NULL, b0 = P$bloqueado, b1 = NULL,
                 otras0 = otras, max_otras = otras, vivas0 = P$vivas), envir = P$aperturas)
  cuenta$apertura <- k
  .diag_latido_asegurar()
  invisible(TRUE)
}

.diag_apertura_cerrar <- function(k, ahora = .diag_proceso$ahora()) {
  if (is.null(k)) return(invisible(FALSE))
  P <- .diag_proceso
  a <- P$aperturas[[k]]
  if (is.null(a) || !is.null(a$fin)) return(invisible(FALSE))
  .diag_latido_cuenta(ahora)
  a$fin <- ahora; a$b1 <- P$bloqueado
  assign(k, a, envir = P$aperturas)
  invisible(TRUE)
}

# ── The heartbeat ──
# While at least one opening is under way, a later() callback every 0.2 s;
# how late it runs is how long R was busy (with any session). It is a
# top-level function (it holds no session: the PERF-MEM lesson), it stops
# itself as soon as no opening is under way, and it closes openings older
# than DIAG_APERTURA_MAX_S (a session that died mid-opening), so zero
# openings means zero pending callbacks.
.diag_latido_cuenta <- function(ahora) {
  P <- .diag_proceso
  if (!isTRUE(P$latido) || !is.finite(P$latido_esperado)) return(invisible(0))
  tarde <- ahora - P$latido_esperado
  if (tarde > DIAG_LATIDO_UMBRAL_S) {
    P$bloqueado <- P$bloqueado + tarde
    P$latido_esperado <- ahora
  }
  invisible(tarde)
}

.diag_latido <- function() {
  P <- .diag_proceso
  tryCatch({
    ahora <- P$ahora()
    .diag_latido_cuenta(ahora)
    for (k in .diag_abiertas())
      if (ahora - P$aperturas[[k]]$ini >= DIAG_APERTURA_MAX_S) .diag_apertura_cerrar(k, ahora)
    P$latido <- FALSE
    if (length(.diag_abiertas())) .diag_latido_asegurar()
  }, error = function(e) P$latido <- FALSE)
  invisible(NULL)
}

.diag_latido_asegurar <- function() {
  P <- .diag_proceso
  if (isTRUE(P$latido)) return(invisible(FALSE))
  P$latido <- TRUE
  P$latido_esperado <- P$ahora() + DIAG_LATIDO_S
  later::later(.diag_latido, DIAG_LATIDO_S)
  invisible(TRUE)
}

# The process's part of the line: this session's opening against the others.
#   vivas     sessions open in the process when it started (this one included)
#   abriendo  other openings under way when it started / at most during it
#   solape    seconds of overlap with each other opening, added up
#   bloqueado seconds R was busy during it (any session, this one included)
.diag_salidas_proceso <- function(cuenta) {
  P <- .diag_proceso
  k <- cuenta$apertura
  a <- if (is.null(k)) NULL else P$aperturas[[k]]
  if (is.null(a)) return(" vivas=- abriendo=- solape=- bloqueado=-")
  ahora <- P$ahora()
  if (is.null(a$fin)) .diag_latido_cuenta(ahora)
  fin <- if (is.null(a$fin)) ahora else a$fin
  b1  <- if (is.null(a$b1)) P$bloqueado else a$b1
  solape <- 0
  for (o in setdiff(ls(P$aperturas), k)) {
    x <- P$aperturas[[o]]
    s <- min(fin, if (is.null(x$fin)) ahora else x$fin) - max(a$ini, x$ini)
    if (s > 0) solape <- solape + s
  }
  sprintf(" vivas=%d abriendo=%d/max=%d solape=%.1fs bloqueado=%.1fs",
          as.integer(a$vivas0), as.integer(a$otras0), as.integer(a$max_otras), solape, max(0, b1 - a$b0))
}

# ── The line ──
.diag_salidas <- function(ev, cuenta, sesion_n, cliente, escribir) {
  if (isTRUE(cuenta$salidas_escrito) || cuenta$salidas_n >= DIAG_SALIDAS_EVENTOS) return(invisible(FALSE))
  cuenta$salidas_n <- cuenta$salidas_n + 1L
  desde <- ev$desde
  if (!is.character(desde) || length(desde) != 1L || !desde %in% c("clic", "pagina")) return(invisible(FALSE))
  cuenta$salidas_escrito <- TRUE
  escribir(.diag_salidas_linea(ev, desde, cuenta, sesion_n, cliente))
  invisible(TRUE)
}

.diag_salidas_linea <- function(ev, desde, cuenta, sesion_n, cliente) {
  S  <- DIAG_TIEMPO_MAX_S
  sg <- function(x) { v <- .diag_num(x, S); if (is.null(v)) "-" else sprintf("%.1fs", v) }
  en <- function(x) { v <- .diag_entero(x); if (is.null(v)) "-" else as.character(v) }
  id_t <- function(item) {   # "id@12.3s", or NULL
    id <- .diag_id(.diag_de(item, "id")); if (is.null(id)) return(NULL)
    t <- .diag_num(.diag_de(item, "t"), S)
    if (is.null(t)) id else sprintf("%s@%.1fs", id, t)
  }
  tramo <- function(x, unidad_ms = FALSE) {   # n/sum/max=
    n <- .diag_entero(.diag_de(x, "n"))
    if (is.null(n)) return("-")
    if (unidad_ms) {
      s <- .diag_num(.diag_de(x, "ms"), 3.6e6); m <- .diag_num(.diag_de(x, "max"), 3.6e6)
      return(sprintf("%dms/max=%sms", as.integer(round(if (is.null(s)) 0 else s)),
                     if (is.null(m)) "-" else sprintf("%.1f", m)))
    }
    sprintf("%d/%s/max=%s", n, sg(.diag_de(x, "s")), sg(.diag_de(x, "max")))
  }

  r2 <- if (is.list(ev$ronda2)) id_t(ev$ronda2) else NULL
  orden2   <- Filter(Negate(is.null), lapply(.diag_items(ev$orden2, 5L),
                                             function(i) .diag_id(if (is.list(i)) i[[1]] else i)))
  entradas <- Filter(Negate(is.null), lapply(.diag_items(ev$entradas, 15L), id_t))
  custom   <- Filter(Negate(is.null), lapply(.diag_items(ev$custom, 10L), function(i) {
    tipo <- .diag_id(.diag_de(i, "tipo")); if (is.null(tipo)) return(NULL)
    n <- .diag_entero(.diag_de(i, "n")); t <- .diag_num(.diag_de(i, "t"), S)
    sprintf("%s:%s@%s", tipo, if (is.null(n)) "-" else n, if (is.null(t)) "-" else sprintf("%.1fs", t))
  }))
  top <- Filter(Negate(is.null), lapply(.diag_items(ev$top, 12L), function(i) {
    id <- .diag_id(.diag_de(i, "id")); if (is.null(id)) return(NULL)
    kb <- .diag_num(.diag_de(i, "kb"), DIAG_TIEMPO_MAX_KB)
    sprintf("%s:%s/srv=%s/%sr/kb=%s", id, sg(.diag_de(i, "t")), sg(.diag_de(i, "srv")), en(.diag_de(i, "r")),
            if (is.null(kb)) "-" else sprintf("%.1f", kb))
  }))

  cabeza <- sprintf("[SALIDAS] utc=%s n=%s dobles=%s ronda2=%s orden2=%s entradas=%s srv=%s huecos=%s nav=%s costo=%s custom=%s",
                    .diag_utc(), en(ev$n), en(ev$dobles), if (is.null(r2)) "-" else r2,
                    .diag_lista(orden2, 250L), .diag_lista(entradas, 200L), sg(ev$srv),
                    tramo(ev$huecos), tramo(ev$nav), tramo(ev$costo, unidad_ms = TRUE),
                    .diag_lista(custom, 150L))
  cola <- paste0(.diag_salidas_proceso(cuenta), " desde=", desde, .diag_sfx(sesion_n, cliente))
  linea <- paste0(cabeza, " top=",
                  .diag_lista(top, max(0L, DIAG_SALIDAS_LINEA - nchar(cabeza) - nchar(cola) - 10L)), cola)
  substr(linea, 1L, DIAG_SALIDAS_LINEA)
}
