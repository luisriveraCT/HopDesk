# =============================================================================
# R/movil_pestanas.R -- MÓVIL F2: which ☰ entries a phone shows
# (hopdesk_coord/tablas/tareas/MOVIL_F2_pestanas_paso0.md)
# =============================================================================
# Each person chooses, on a phone, which menu entries they do not want to see.
# Saved per user in preferencias.rds of their home client (tel_ocultas: the
# codes hidden; absent = the registry's default, HD_PESTANA_TELEFONO in
# R/tier_registry.R). Only a class in the browser (www/hd_barra_movil.js puts
# .hd-tel-oculta on the entry's li; www/hd_movil.css hides it at <= 768 px):
# menu_js_pintar() stays the one writer of the entries' display (T87-M8), and
# what a tier may not see is never offered here (menu_visible() decides).
# A laptop shows every entry it showed before: the class does nothing there.

# Every entry the phone setting can hide: the client tabs, then Grupo.
movil_pestanas_opciones <- function(pestanas = HD_PESTANAS_FINANCIERAS) {
  c(pestanas, HD_MENU_GRUPO[1])
}

# The hidden codes by default: every option not in `telefono`. A tab new to
# the registry starts hidden on a phone until it is added there.
movil_pestanas_telefono <- function() names(Filter(isTRUE, HD_PESTANA_TELEFONO))
movil_pestanas_defecto <- function(opciones = movil_pestanas_opciones(),
                                   telefono = movil_pestanas_telefono()) {
  setdiff(opciones, telefono)
}

# The saved value, cleaned. NULL (nothing saved, or anything unreadable) means
# the default; character(0) means "hide nothing". Only known codes, once each,
# in the registry's order.
movil_pestanas_validas <- function(x, opciones = movil_pestanas_opciones()) {
  if (is.null(x)) return(NULL)
  if (is.list(x)) {
    if (!length(x)) return(character(0))
    if (!all(vapply(x, function(v) is.character(v) && length(v) == 1L, logical(1)))) return(NULL)
    x <- unlist(x, use.names = FALSE)
  }
  if (!is.character(x) || anyNA(x)) return(NULL)
  opciones[opciones %in% x]
}

# What a session actually hides: the saved choice (or the default), never
# every entry the person may see. When it would leave none, the first visible
# one in the registry's order comes back (Panorama for a client).
# `visibles`: the codes menu_visible() shows to this session.
movil_pestanas_efectivas <- function(guardadas, visibles, opciones = movil_pestanas_opciones()) {
  ocultas <- if (is.null(guardadas)) movil_pestanas_defecto(opciones) else guardadas
  vis <- opciones[opciones %in% visibles]
  if (length(vis) && all(vis %in% ocultas)) ocultas <- setdiff(ocultas, vis[1])
  opciones[opciones %in% ocultas]
}

# The browser's value: the hidden codes joined by commas ("" = none).
.movil_pestanas_de_texto <- function(txt, opciones = movil_pestanas_opciones()) {
  if (!is.character(txt) || length(txt) != 1L || is.na(txt)) return(NULL)
  partes <- trimws(strsplit(txt, ",", fixed = TRUE)[[1]])
  partes <- partes[nzchar(partes)]
  if (!all(partes %in% opciones)) return(NULL)
  opciones[opciones %in% partes]
}

# The server part. `menu_vis`: app.R's menu_vis() (named logical, NULL while
# the tier is unknown). `usuario`: current_user_info. `home`, `jump`: the
# session's home client and the client a staff member visits (NULL at home).
# `cargado`: bumps once the client's configuration is read (tema_cargado).
# A staff member visiting a client never writes there (as with «Mi tema»):
# they see the default and the switches are off.
movil_pestanas_servidor <- function(input, session, menu_vis, usuario, home, jump, cargado) {
  guardadas_rv <- reactiveVal(NULL)

  quien <- function() {
    u   <- tryCatch(isolate(usuario())$user, error = function(e) NULL) %||% ""
    cid <- tryCatch(isolate(home()), error = function(e) NULL) %||% ""
    list(u = u, cid = cid, ok = nzchar(u) && u != "unknown" && nzchar(cid))
  }
  de_visita <- function() !is.null(tryCatch(isolate(jump()), error = function(e) NULL))

  # Read with the theme (the same moment, the same file): a failed read is the
  # default, and the start goes on.
  observeEvent(cargado(), {
    q <- quien()
    g <- if (q$ok && !de_visita())
      tryCatch(prefs_leer(q$cid, q$u)$tel_ocultas, error = function(e) NULL) else NULL
    guardadas_rv(movil_pestanas_validas(g))
  }, ignoreInit = TRUE)

  # The browser's state: what hides, what may be offered, whether it saves.
  observe({
    vis <- menu_vis()
    if (is.null(vis)) return()
    visibles <- names(vis)[vis]
    opciones <- movil_pestanas_opciones()
    session$sendCustomMessage("hd_tel_pestanas", list(
      ocultas  = I(movil_pestanas_efectivas(guardadas_rv(), visibles, opciones)),
      opciones = I(opciones[opciones %in% visibles]),
      todas    = I(opciones),
      guarda   = !de_visita()))
  })

  guardar <- function(valor) {
    q <- quien()
    if (!q$ok || de_visita()) return(invisible(FALSE))
    ok <- tryCatch({
      prefs_reemplazar(q$cid, q$u, "tel_ocultas", if (is.null(valor)) NULL else I(valor))
      TRUE
    }, error = function(e) { message("[MOVIL] tel_ocultas not saved: ", conditionMessage(e)); FALSE })
    if (ok) guardadas_rv(valor)
    else {
      showNotification(tr("comun.movil.menu_tel_no_guardado"), type = "error", duration = 8, session = session)
      # The browser goes back to what is saved.
      g <- guardadas_rv(); guardadas_rv(if (is.null(g)) character(0) else NULL); guardadas_rv(g)
    }
    invisible(ok)
  }

  observeEvent(input$hd_tel_ocultas, {
    x <- .movil_pestanas_de_texto(input$hd_tel_ocultas)
    if (is.null(x)) return()
    vis <- isolate(menu_vis())
    visibles <- if (is.null(vis)) character(0) else names(vis)[vis]
    # Never all of them: the same rule the browser follows.
    guardar(movil_pestanas_efectivas(x, visibles))
  }, ignoreInit = TRUE)

  observeEvent(input$hd_tel_defecto, guardar(NULL), ignoreInit = TRUE)

  invisible(guardadas_rv)
}
