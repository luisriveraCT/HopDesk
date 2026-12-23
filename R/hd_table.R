# ── hd_table: one table engine for HopDesk ───────────────────────────────────
# The server formats the rows once (R/hd_columnas.R) and sends them to the
# browser; www/hdtable.js paints, sorts, searches, selects and sums there.
# The browser only ever sends back ids and actions -- nothing by position.
#
#   t <- hd_table_server("facturas", tabla = "vencidos", datos = reactive(df),
#                        columnas = list(col_empresa("Empresa"), ...),
#                        piezas = c("densidad"), id_col = "id")
#   t$seleccion()   # ids marked, in the order they're shown
#   t$visibles()    # with visibles = TRUE: ids a search/filter/chip leaves, NULL if none narrows
#   t$accion()      # list(accion, ids, nonce) or NULL; from a cell (accion_celda): celda, columna, de = "celda"
#   t$periodo()     # "AAAA-MM" shown (with `periodo`), else NULL
#   t$ir_mes(m)     # show month m, as if chosen in the bar (with `periodo`)
#   t$ediciones()   # with edicion_celda: data.frame(id, valor, valido), every amount typed
#   t$limpiar_ediciones()   # back to the data's own values (after sending them)
#   t$opciones()    # with opcion_fila: data.frame(id, opcion), every row's choice
#   t$poner_opcion(op, ids = NULL)   # set it on those rows (NULL: all)
#   t$casillas()    # with casillas_columna: data.frame(id, <one logical per col_casilla>), every cell now
#   t$limpiar_casillas()   # every box back to the data's value (after the module rewrote the data)
#
# Server -> browser: one "hdt-datos" custom message each time `datos`
# changes (and "hdt-mes" from t$ir_mes()). Browser -> server: ns("sel") and ns("accion"), priority "event".
#
# accion() values: "detalle" (double click on a row, locked rows too),
# "encabezado" (the header switch, with `encabezado`; ids "si" or "no"),
# "crudos" (the crudos piece; the marked ids, maybe none), "adjuntos" (the
# clip of a row with .adjuntos; that row's id), "quitar_agenda" (the row
# action "agregar" on a row already in the Agenda, .agregado: the same
# button takes it out; that row's id), "campo" (a bar action's field
# changed, or showed with Editar: valor = what it holds, "" once Editar hides
# it; de = the action; no ids), and
# the names given in acciones_fila (one row's id; from a group's row, its
# rows' ids and de = "grupo") and acciones_barra. Actions
# that confirm ("eliminar" on a row, bar actions with confirmar = TRUE) only
# reach accion() once the user presses Confirmar in the table's own bar.
#
# With the `detalle` piece, seleccion() changes twice on a double click: the
# first click marks the row (and sends it), then the double click undoes it
# (and sends it again). Code observing seleccion() sees both.
#
# `columnas` may be a list of col_*() or a reactive returning one (a table
# pasted from Excel changes columns with each paste and with the header
# switch). When the columns change, the table keeps the sort (if its column's
# field is still there), the search and the selection.
#
# PERMISSIONS: the .acciones control column only HIDES row buttons the user
# may not use. A hidden button is not a permission check -- the module that
# uses the table must check the permission again when the action arrives.

# Relative paths, so the app also works under a sub-path.
hd_table_deps <- function() {
  # The engine's palette (--hdt-*) points to the theme tokens (TEMA stage 4):
  # carry their two sheets, so a table renders the same on any page, with or
  # without tema_head(). get0: a fixture may load this file without
  # R/tema_registro.R.
  v_tema <- get0("HD_TEMAS_CSS_VERSION", ifnotfound = 0L)
  htmltools::tagList(htmltools::singleton(htmltools::tags$head(
    i18n_head(),
    htmltools::tags$link(rel = "stylesheet", href = paste0("hd_temas.css?v=", v_tema)),
    htmltools::tags$link(rel = "stylesheet", href = paste0("hd_clasico_legado.css?v=", v_tema)),
    htmltools::tags$link(rel = "stylesheet", href = "hdtable.css?v=38"),
    htmltools::tags$script(src = "hdtable.js?v=61")
  )), fontawesome::fa_html_dependency())   # the actions' "fa:" icons, on any page
}

# alto: height of the scrolling area (the totals footer sits below it).
#   "auto" (default): as tall as its rows, never fewer than ~8; up to ~15
#   compact rows while 30 or fewer are visible, and above that it grows to
#   70% of the window (inside a modal, what fits without page scroll). On a
#   page, never more than what's left down to the window's bottom, so its
#   footer always shows. No table ever cuts, pages or hides rows.
#   "ventana": a table that is the whole page (Vencidos) or the whole modal
#   (the lupa): as tall as its rows up to everything left down to the
#   window's bottom, footer included (in a modal, the modal's own footer).
#   A CSS length ("420px", "60vh") is used as the maximum height, as before.
hd_table_ui <- function(id, alto = "auto") {
  ns <- shiny::NS(id)
  ventana <- identical(alto, "ventana")
  auto <- is.null(alto) || identical(alto, "auto") || ventana
  htmltools::tagList(
    hd_table_deps(),
    htmltools::div(
      id = ns("hdt"), class = paste(c("hdt", if (auto) "hdt-auto", if (ventana) "hdt-llenar"), collapse = " "), `data-ns` = ns(""),
      # T102: with options(hdt.esperar_vista = TRUE) (app.R) the browser says
      # when this container can be seen, and its data come only then.
      `data-vista` = if (isTRUE(getOption("hdt.esperar_vista"))) "1",
      style = if (!auto) paste0("--hdt-alto:", alto, ";"),
      htmltools::div(class = "hdt-cargando", tr("comun.cargando"))
    )
  )
}

# An optional argument whose piece the table doesn't have is ignored, with
# one message per table and argument (like pieces not built yet).
.hd_sin_pieza <- function(tabla, arg, pieza, valor, piezas) {
  if (is.null(valor) || pieza %in% piezas) return(valor)
  clave <- paste(tabla, arg, sep = "|")
  if (is.null(.hd_avisadas[[clave]])) {
    .hd_avisadas[[clave]] <- TRUE
    message(sprintf("hd_table '%s': `%s` ignored, the table doesn't have the '%s' piece.", tabla, arg, pieza))
  }
  NULL
}

# A table whose data failed (an error in datos(), reactive columnas, the
# rows or the notice): the server says why in its log, log_action keeps it
# (never throwing) and the browser shows "No se pudieron cargar los datos"
# where the rows would be -- above them if some were already shown. The
# rest of the session goes on.
.hd_falla_datos <- function(tabla, e, session, id, que = "datos") {
  msg <- conditionMessage(e)
  message(sprintf("hd_table '%s': the %s failed, the table shows a notice: %s", tabla, que, msg))
  if (exists("log_action", mode = "function")) tryCatch({
    u <- tryCatch(shiny::isolate(session$userData$usuario()), error = function(e) NULL)
    usuario <- if (is.list(u)) (u$user %||% u$username %||% "sistema") else if (is.character(u)) u[1] else "sistema"
    # T159: filed under the session's client, never the CLIENT_ID default
    # ("hd-admin"); without them (a fixture that loads hd_table alone) both
    # stay NULL and the line is what it was.
    cli <- function(k) tryCatch(shiny::isolate(session$userData[[k]]()), error = function(e) NULL)
    log_action(user = usuario, module = "hd_table", action = "datos_fallido",
               description = sprintf("La tabla '%s' no pudo cargar sus %s: %s", tabla, que, msg),
               metadata = list(tabla = tabla, que = que, error = msg),
               client_id = cli("hd_cliente"), viewer_home_client_id = cli("hd_cliente_casa"))
  }, error = function(e) NULL)
  tryCatch(session$sendCustomMessage("hdt-falla", list(id = id, que = que, texto = tr("tablas.error_datos"))),
           error = function(e) NULL)
  invisible(NULL)
}

# ── fichas ──────────────────────────────────────────────────────────────────
# fichas = list(campo = "etapa", orden = c(...), mostrar = "conteo" | "monto",
#               inicial = "revisar")
# One "Todas" chip plus one per value: first the values in `orden`, then any
# other value in the data, in order of appearance. `inicial`: the chip the
# table opens on (T09); NULL = Todas. Only on opening: after that the chip
# is the user's.
hd_fichas_validar <- function(fichas) {
  if (is.null(fichas)) return(NULL)
  if (!is.list(fichas) || !is.character(fichas$campo) || length(fichas$campo) != 1L || !nzchar(fichas$campo))
    stop("hd_table: `fichas` must be list(campo = <column name>, orden = <values>, mostrar = \"conteo\" | \"monto\").",
         call. = FALSE)
  desconocidos <- setdiff(names(fichas), c("campo", "orden", "mostrar", "inicial"))
  if (length(desconocidos))
    stop(sprintf("hd_table: unknown `fichas` field(s): %s.", paste(desconocidos, collapse = ", ")), call. = FALSE)
  fichas$mostrar <- fichas$mostrar %||% "conteo"
  if (!fichas$mostrar %in% c("conteo", "monto"))
    stop(sprintf("hd_table: fichas$mostrar must be \"conteo\" or \"monto\", not \"%s\".", fichas$mostrar), call. = FALSE)
  fichas$orden <- as.character(fichas$orden %||% character(0))
  if (!is.null(fichas$inicial) && !(is.character(fichas$inicial) && length(fichas$inicial) == 1L && nzchar(fichas$inicial)))
    stop("hd_table: fichas$inicial must be one value of the chips' field (or NULL for Todas).", call. = FALSE)
  fichas
}

hd_fichas_payload <- function(fichas, datos, columnas) {
  if (is.null(fichas)) return(NULL)
  if (!fichas$campo %in% names(datos))
    stop(sprintf("hd_table: fichas$campo '%s' is not in the data.", fichas$campo), call. = FALSE)
  if (identical(fichas$mostrar, "monto") &&
      !any(vapply(columnas, function(c) identical(c$tipo, "dinero") && isTRUE(c$sumar), logical(1))))
    stop("hd_table: fichas$mostrar = \"monto\" needs a col_dinero() with sumar = TRUE.", call. = FALSE)
  valores <- as.character(datos[[fichas$campo]])
  valores[is.na(valores)] <- ""
  presentes <- unique(valores[nzchar(valores)])
  orden <- c(fichas$orden, setdiff(presentes, fichas$orden))
  # Labels from the col_insignia() of the same field, if there is one.
  ins <- Filter(function(c) identical(c$tipo, "insignia") && identical(c$campo, fichas$campo), columnas)
  mapa <- if (length(ins)) ins[[1]]$mapa else list()
  list(
    valores  = I(valores),
    opciones = lapply(orden, function(v) list(valor = v, texto = .hd_texto(mapa[[v]]$texto %||% v))),
    mostrar  = fichas$mostrar,
    inicial  = if (!is.null(fichas$inicial) && fichas$inicial %in% orden) fichas$inicial
  )
}

# ── filtros ─────────────────────────────────────────────────────────────────
# filtros = list(list(campo = "Moneda"), list(campo = "Empresa", titulo = <key or text>), ...)
# One button per filter in the bar ("Moneda: Todas"), with a checkbox menu of
# the values in the data and their counts. Values chosen in one filter
# combine with OR; filters, with AND; all of it with the search and the chips.
hd_filtros_validar <- function(filtros) {
  if (is.null(filtros)) return(NULL)
  if (!is.list(filtros) || !length(filtros) || !all(vapply(filtros, is.list, logical(1))))
    stop("hd_table: `filtros` must be a list of list(campo = <column name>, titulo = <key or text>).",
         call. = FALSE)
  out <- lapply(seq_along(filtros), function(k) {
    f <- filtros[[k]]
    if (!is.character(f$campo) || length(f$campo) != 1L || !nzchar(f$campo))
      stop(sprintf("hd_table: filtros[[%d]] needs `campo` (one column name).", k), call. = FALSE)
    otros <- setdiff(names(f), c("campo", "titulo", "ayuda"))
    if (length(otros))
      stop(sprintf("hd_table: filtro '%s': unknown field(s) %s.", f$campo, paste(otros, collapse = ", ")),
           call. = FALSE)
    if (!is.null(f$titulo) && (!is.character(f$titulo) || length(f$titulo) != 1L || !nzchar(f$titulo)))
      stop(sprintf("hd_table: filtro '%s': `titulo` must be a dictionary key or text.", f$campo), call. = FALSE)
    # ayuda = c(valor = "<key>"): what each option means, shown only on hover
    # in the filter's menu (Luis: "el espacio es oro"). Keys, never text, so
    # it comes in both languages.
    if (!is.null(f$ayuda)) {
      a <- f$ayuda
      if (!is.character(a) || !length(a) || is.null(names(a)) || any(!nzchar(names(a))) || anyDuplicated(names(a)))
        stop(sprintf("hd_table: filtro '%s': `ayuda` must be c(<value> = \"<dictionary key>\", ...).", f$campo),
             call. = FALSE)
      faltan <- a[vapply(a, function(k) is.null(i18n_dict("es")[[k]]), logical(1))]
      if (length(faltan))
        stop(sprintf("hd_table: filtro '%s': ayuda key(s) not in the dictionary: %s.", f$campo,
                     paste(faltan, collapse = ", ")), call. = FALSE)
    }
    out_f <- list(campo = f$campo, titulo = f$titulo)
    if (!is.null(f$ayuda)) out_f$ayuda <- f$ayuda
    out_f
  })
  campos <- vapply(out, `[[`, character(1), "campo")
  if (anyDuplicated(campos))
    stop(sprintf("hd_table: filtros repeats '%s'.", campos[duplicated(campos)][1]), call. = FALSE)
  out
}

# Options: the values in the data, in the order of the field's col_insignia()
# map (labels from it too, like the chips), then the rest alphabetically,
# and "(Sin valor)" last when some row has none.
hd_filtros_payload <- function(filtros, datos, columnas) {
  if (is.null(filtros)) return(NULL)
  lapply(filtros, function(f) {
    if (!f$campo %in% names(datos))
      stop(sprintf("hd_table: filtro '%s' is not a column in the data.", f$campo), call. = FALSE)
    valores <- as.character(datos[[f$campo]])
    valores[is.na(valores)] <- ""
    col  <- Find(function(c) identical(c$campo, f$campo), columnas)
    mapa <- if (!is.null(col) && length(col$mapa)) col$mapa else list()   # col_insignia(), col_etiqueta()
    presentes <- unique(valores[nzchar(valores)])
    resto <- setdiff(presentes, names(mapa))
    orden <- c(intersect(names(mapa), presentes), resto[order(.hd_plano(resto), resto)])
    opciones <- lapply(orden, function(v) {
      op <- list(valor = v, texto = .hd_texto(mapa[[v]]$texto %||% v))
      if (!is.null(f$ayuda) && !is.na(f$ayuda[v])) op$ayuda <- tr(f$ayuda[[v]])   # only where there is one
      op
    })
    if (!all(nzchar(valores)))
      opciones <- c(opciones, list(list(valor = "", texto = tr("tablas.filtros.vacio"))))
    list(campo = f$campo, titulo = .hd_texto(f$titulo %||% col$titulo %||% f$campo),
         valores = I(valores), opciones = opciones)
  })
}

# ── periodo (nav_periodo) ───────────────────────────────────────────────────
# periodo = list(campo = "fecha", inicial = Sys.Date())
# "‹ oct 2026 ›" in the bar shows one month of that date column; a click on
# the month opens a month/year picker. t$periodo() is the month shown,
# "AAAA-MM", for a server that only wants to load that month. Rows with
# .fijar = TRUE show whatever the month (rows with no date, only then).
.hd_mes <- function(x) {
  if (is.character(x) && length(x) == 1L && grepl("^[0-9]{4}-[0-9]{2}$", x)) x <- paste0(x, "-01")
  d <- .hd_como_fecha(x)
  if (length(d) != 1L || is.na(d)) return(NA_character_)
  format(d, "%Y-%m")
}

hd_periodo_validar <- function(periodo, columnas) {
  if (is.null(periodo)) return(NULL)
  if (!is.list(periodo) || !is.character(periodo$campo) || length(periodo$campo) != 1L || !nzchar(periodo$campo))
    stop("hd_table: `periodo` must be list(campo = <date column>, inicial = <date or \"AAAA-MM\">).", call. = FALSE)
  otros <- setdiff(names(periodo), c("campo", "inicial", "fijar_titulo"))
  if (length(otros))
    stop(sprintf("hd_table: unknown `periodo` field(s): %s.", paste(otros, collapse = ", ")), call. = FALSE)
  col <- Find(function(c) identical(c$campo, periodo$campo), columnas)
  if (!is.null(col) && !identical(col$tipo, "fecha"))
    stop(sprintf("hd_table: periodo$campo '%s' is shown as a %s column, not a col_fecha().",
                 periodo$campo, col$tipo), call. = FALSE)
  inicial <- .hd_mes(periodo$inicial %||% Sys.Date())
  if (is.na(inicial))
    stop("hd_table: periodo$inicial must be a date or \"AAAA-MM\".", call. = FALSE)
  ft <- periodo$fijar_titulo
  if (!is.null(ft) && (!is.character(ft) || length(ft) != 1L || !nzchar(ft)))
    stop("hd_table: periodo$fijar_titulo must be a dictionary key or text.", call. = FALSE)
  list(campo = periodo$campo, inicial = inicial, fijar_titulo = ft)
}

# Each row's month ("AAAA-MM", "" without a date). The field must hold dates:
# Date, POSIXct or ISO text; anything else that doesn't read as one stops.
hd_periodo_payload <- function(periodo, datos) {
  if (is.null(periodo)) return(NULL)
  if (!periodo$campo %in% names(datos))
    stop(sprintf("hd_table: periodo$campo '%s' is not in the data.", periodo$campo), call. = FALSE)
  x <- datos[[periodo$campo]]
  d <- .hd_como_fecha(x)
  texto <- if (inherits(x, c("Date", "POSIXt"))) character(0) else trimws(as.character(x))
  if (length(texto) && any(is.na(d) & !is.na(texto) & nzchar(texto)))
    stop(sprintf("hd_table: periodo$campo '%s' is not a date column (e.g. \"%s\").", periodo$campo,
                 texto[is.na(d) & !is.na(texto) & nzchar(texto)][1]), call. = FALSE)
  meses <- ifelse(is.na(d), "", format(d, "%Y-%m"))
  # fijar_titulo: the small label under the pinned block. A key with
  # .uno/.otros goes as is (the browser picks the plural with {n}); any
  # other key is translated here.
  ft <- periodo$fijar_titulo
  if (!is.null(ft) && is.null(i18n_dict("es")[[paste0(ft, ".uno")]])) ft <- .hd_texto(ft)
  list(meses = I(meses), inicial = periodo$inicial, fijar_titulo = ft)
}

# ── secciones (agrupar) ─────────────────────────────────────────────────────
# secciones = c("Moneda", ".tipo"), levels in order; a level can also be
# list(campo = "Moneda", orden = "MXN") to put some values first (`orden`
# can be a function, called at each payload, e.g. the client's base
# currency first: it is read inside the payload's reactive context). Each
# section gets a band that sticks under the header while scrolling and, with
# the `subtotales` piece, says how many rows it has and what they add up to
# -- always over what the search, chips and filters leave.
# Values within a level: those in `orden`, then the field's col_insignia()
# map order, then alphabetically; ".tipo" is Cobros then Pagos; an empty
# value is "(Sin valor)", last.
hd_secciones_validar <- function(secciones) {
  if (is.null(secciones)) return(NULL)
  if (!(is.character(secciones) || is.list(secciones)) || !length(secciones))
    stop("hd_table: `secciones` must be field names in order, e.g. c(\"Moneda\", \".tipo\").", call. = FALSE)
  out <- lapply(seq_along(secciones), function(k) {
    s <- secciones[[k]]
    if (is.character(s) && length(s) == 1L && nzchar(s)) return(list(campo = s, orden = character(0)))
    if (!is.list(s) || !is.character(s$campo) || length(s$campo) != 1L || !nzchar(s$campo))
      stop(sprintf("hd_table: secciones[[%d]] must be a field name or list(campo, orden).", k), call. = FALSE)
    otros <- setdiff(names(s), c("campo", "orden"))
    if (length(otros))
      stop(sprintf("hd_table: seccion '%s': unknown field(s) %s.", s$campo, paste(otros, collapse = ", ")),
           call. = FALSE)
    if (is.function(s$orden)) return(list(campo = s$campo, orden = s$orden))   # read at each payload
    list(campo = s$campo, orden = as.character(s$orden %||% character(0)))
  })
  campos <- vapply(out, `[[`, character(1), "campo")
  if (anyDuplicated(campos))
    stop(sprintf("hd_table: secciones repeats '%s'.", campos[duplicated(campos)][1]), call. = FALSE)
  out
}

hd_secciones_payload <- function(secciones, datos, columnas) {
  if (is.null(secciones)) return(NULL)
  lapply(secciones, function(s) {
    if (!s$campo %in% names(datos))
      stop(sprintf("hd_table: seccion '%s' is not a column in the data.", s$campo), call. = FALSE)
    valores <- as.character(datos[[s$campo]])
    valores[is.na(valores)] <- ""
    tipo <- identical(s$campo, ".tipo")
    if (tipo) valores[!valores %in% c("cobro", "pago")] <- ""
    col  <- Find(function(c) identical(c$campo, s$campo), columnas)
    mapa <- if (!is.null(col) && length(col$mapa)) col$mapa else list()   # col_insignia(), col_etiqueta()
    presentes <- unique(valores[nzchar(valores)])
    orden_s <- if (is.function(s$orden)) as.character(s$orden() %||% character(0)) else s$orden
    primero <- c(orden_s, if (tipo) c("cobro", "pago"), names(mapa))
    resto <- setdiff(presentes, primero)
    orden <- c(intersect(unique(primero), presentes), resto[order(.hd_plano(resto), resto)])
    texto <- function(v) {
      if (tipo) return(tr(if (v == "cobro") "tablas.cobros" else "tablas.pagos"))
      .hd_texto(mapa[[v]]$texto %||% v)
    }
    opciones <- lapply(orden, function(v) list(valor = v, texto = texto(v)))
    if (!all(nzchar(valores)))
      opciones <- c(opciones, list(list(valor = "", texto = tr("tablas.filtros.vacio"))))
    list(campo = s$campo, valores = I(valores), opciones = opciones)
  })
}

# ── orden por omisión (Luis, 2026-12-21) ─────────────────────────────────────
# hd_registro's `orden = list(campo = "ImporteVer", dir = "desc")`: the order a
# table is born with, until the user sorts it by hand (then the user's order,
# or none, holds). With grupo, sorting by the summed column orders the groups
# by their total (hdtable.js, agrupar()). NULL: the data's own order.
hd_orden_payload <- function(tabla, cols, piezas_tabla) {
  o <- hd_tabla_def(tabla)$orden
  if (is.null(o)) return(NULL)
  if (!is.list(o) || !is.character(o$campo) || length(o$campo) != 1L || !nzchar(o$campo) ||
      !identical(sort(setdiff(names(o), "dir")), "campo") || !(o$dir %||% "asc") %in% c("asc", "desc"))
    stop(sprintf("hd_registro$%s$orden must be list(campo = <field>, dir = \"asc\" | \"desc\").", tabla), call. = FALSE)
  if (!"ordenar" %in% piezas_tabla)
    stop(sprintf("hd_table '%s': a default `orden` needs the piece 'ordenar'.", tabla), call. = FALSE)
  # Columns without that field (a test's own, a reduced view): no default.
  if (!o$campo %in% vapply(cols, function(c) c$campo, character(1))) return(NULL)
  list(campo = o$campo, dir = if (identical(o$dir, "desc")) -1L else 1L)
}

# ── grupo (expandir, sel_grupo) ─────────────────────────────────────────────
# grupo = c("Empresa", "Fecha", "Parte"): rows that share all these values
# (inside one section) make a group with a header row that opens and closes;
# a row with any of them empty, or alone with its values, stays a plain row.
# The ▶/▼, the count and the name go in the column of the last field shown.
hd_grupo_validar <- function(grupo) {
  if (is.null(grupo)) return(NULL)
  if (!is.character(grupo) || !length(grupo) || any(is.na(grupo) | !nzchar(grupo)))
    stop("hd_table: `grupo` must be the field names that make a group, e.g. c(\"Empresa\", \"Fecha\", \"Parte\").",
         call. = FALSE)
  if (anyDuplicated(grupo))
    stop(sprintf("hd_table: grupo repeats '%s'.", grupo[duplicated(grupo)][1]), call. = FALSE)
  grupo
}

hd_grupo_payload <- function(grupo, datos, columnas, titulos = FALSE) {
  if (is.null(grupo)) return(NULL)
  faltan <- setdiff(grupo, names(datos))
  if (length(faltan))
    stop(sprintf("hd_table: grupo field(s) not in the data: %s.", paste(faltan, collapse = ", ")), call. = FALSE)
  partes <- lapply(grupo, function(campo) {
    v <- as.character(datos[[campo]])
    v[is.na(v)] <- ""
    v
  })
  vacia  <- Reduce(`|`, lapply(partes, function(v) !nzchar(v)))
  claves <- do.call(paste, c(partes, sep = "\u001f"))
  claves[vacia] <- ""
  campos <- vapply(columnas, `[[`, character(1), "campo")
  mostrados <- intersect(rev(grupo), campos)
  out <- list(claves = I(claves), columna = if (length(mostrados)) match(mostrados[1], campos) - 1L else 0L)
  # sumas_columnas (T17c): the group's row is its subtotal, so it says which
  # group it is -- the last field's value (the Flujo's "Cobros" / "Pagos"),
  # whatever its rows' names. Only then sent.
  if (isTRUE(titulos)) out$titulos <- I(partes[[length(partes)]])
  out
}

# ── Row actions (acc_fila) ──────────────────────────────────────────────────
# Fixed catalog: icon ("fa:<name>[:<color>]" is a Font Awesome icon with an
# hd_icono() colour, drawn by hdtable.js; never an emoji), dictionary key for the title, and the order the
# buttons always appear in, right-aligned. "provision" only shows on rows
# with .provision = TRUE.
HD_ACCIONES_FILA <- list(
  crear_provision = list(icono = "",       clave = "tablas.accion.crear_provision", estilo = "texto"),
  agregar         = list(icono = "\uff0b", clave = "tablas.accion.agregar",   estilo = "icono", grupo = TRUE),
  cambiar_cuenta  = list(icono = "\u21d5", clave = "tablas.accion.cambiar_cuenta", estilo = "icono"),
  buscar          = list(icono = "fa:magnifying-glass", clave = "tablas.accion.buscar", estilo = "icono"),
  editar          = list(icono = "\u270e", clave = "tablas.accion.editar",    estilo = "icono"),
  # T28 (Administration): a client's contacts, after its edit button.
  contactos       = list(icono = "fa:address-card", clave = "tablas.accion.contactos", estilo = "icono"),
  provision       = list(icono = "fa:bolt:oro", clave = "tablas.accion.provision", estilo = "icono"),
  # T17b (P4): a converted provision's receipt (the return arrow of Pasivos' cells), on a row.
  comprobante     = list(icono = "\u21a9", clave = "tablas.accion.comprobante", estilo = "icono"),
  inactivar       = list(icono = "fa:ban:rojo", clave = "tablas.accion.inactivar", estilo = "icono"),
  reactivar       = list(icono = "fa:rotate:verde", clave = "tablas.accion.reactivar", estilo = "icono"),
  # T28: unlock an account (Seguridad); its own word, "Reactivar" there confuses.
  desbloquear     = list(icono = "fa:lock-open", clave = "tablas.accion.desbloquear", estilo = "icono"),
  erp             = list(icono = "fa:plug", clave = "tablas.accion.erp",   estilo = "icono"),
  deshacer        = list(icono = "\u21b6", clave = "tablas.accion.deshacer",  estilo = "icono",
                         confirmar = TRUE),
  detalle         = list(icono = "\u2139", clave = "tablas.accion.detalle",   estilo = "icono"),
  # T28: send a queued email again.
  reintentar      = list(icono = "\u21bb", clave = "tablas.accion.reintentar", estilo = "icono"),
  # T28: revoke an invitation or a hop access -- it takes access away, so it
  # confirms like eliminar (Luis, P2).
  revocar         = list(icono = "\u2298", clave = "tablas.accion.revocar",   estilo = "icono",
                         confirmar = TRUE, peligro = TRUE),
  desactivar      = list(icono = "\u2298", clave = "tablas.accion.desactivar", estilo = "icono",
                         confirmar = TRUE, peligro = TRUE),
  eliminar        = list(icono = "\u2715", clave = "tablas.accion.eliminar",  estilo = "icono",
                         confirmar = TRUE, peligro = TRUE)
)
# cambiar_cuenta, buscar (Agenda: the payee's account and the catalog
# lookup), inactivar/reactivar (Proveedores), erp and desactivar (Empresas, a
# soft delete that confirms like eliminar), contactos, desbloquear, reintentar
# and revocar (Administración, T28; revocar confirms) only hand the server the row's id;
# what opens next (a modal of its own) is the module's.
# crear_provision is the only button with text: it opens the provision form
# (it is neither "provision" = convert to payment, nor "agregar" = send to
# Agenda). eliminar always goes through the confirmation bar, even for one
# row (Luis: deletes and bulk actions confirm). deshacer (Bancos: undo a
# confirmation, an abono or a deletion) confirms the same way: one click put
# a paid item back in the calendar (Luis, T12 P5). grupo = TRUE: a group's row
# shows the button too, for all its rows (agregar: ＋ sends the ones not in
# the Agenda yet; ✓, when all of them are, takes them all out), with
# de = "grupo" in accion().

hd_acciones_fila_validar <- function(acciones_fila) {
  if (is.null(acciones_fila)) return(NULL)
  if (!is.character(acciones_fila) || !length(acciones_fila))
    stop("hd_table: `acciones_fila` must be a character vector of action names.", call. = FALSE)
  desconocidas <- setdiff(acciones_fila, names(HD_ACCIONES_FILA))
  if (length(desconocidas))
    stop(sprintf("hd_table: unknown row action(s): %s. Valid: %s.",
                 paste(desconocidas, collapse = ", "), paste(names(HD_ACCIONES_FILA), collapse = ", ")),
         call. = FALSE)
  names(HD_ACCIONES_FILA)[names(HD_ACCIONES_FILA) %in% acciones_fila]   # catalog order
}

# sin_confirmar (hd_table_server): these row actions skip the bar's
# confirmation in this table; the module asks in its own modal.
hd_acciones_fila_sin_confirmar <- function(meta, sin_confirmar, tabla = "") {
  if (!length(sin_confirmar)) return(meta)
  acciones <- vapply(meta, `[[`, character(1), "accion")
  if (!is.character(sin_confirmar) || length(setdiff(sin_confirmar, acciones)))
    stop(sprintf("hd_table '%s': `sin_confirmar` must name row actions of acciones_fila.", tabla), call. = FALSE)
  lapply(meta, function(a) { if (a$accion %in% sin_confirmar) a$confirmar <- FALSE; a })
}

hd_acciones_fila_meta <- function(acciones) {
  lapply(acciones, function(a) {
    def <- HD_ACCIONES_FILA[[a]]
    list(accion = a, icono = def$icono, titulo = tr(def$clave), estilo = def$estilo,
         confirmar = isTRUE(def$confirmar), peligro = isTRUE(def$peligro), grupo = isTRUE(def$grupo))
  })
}

# ── Bar actions (barra_acc) ─────────────────────────────────────────────────
# acciones_barra = list(list(accion = "mandar_papelera", texto = <key or text>,
#                            confirmar = TRUE, peligro = TRUE, sin_seleccion = FALSE,
#                            modo = "editar", campo = "fecha",
#                            confirmar_texto = <plural key>, tono = "rojo",
#                            limpiar_tras = TRUE), ...)
# modo = "editar": shown only while the bar's "Editar" is on (modo_editar).
# confirmar_texto: the confirmation's own words, a dictionary key with
# .uno/.otros and {n} ("¿Agregar {n} facturas a la Agenda del día?"),
# instead of the generic "¿{accion} {n} filas?".
# tono: the button in a tag's colour (rojo / naranja / amarillo, the tones of
# HD_ETIQUETAS), so "Etiqueta A" reads without reading.
# limpiar_tras = TRUE: the selection clears once the action is sent (the tag
# actions: Luis, smoke test). Without it the selection stays (Dif5).
# campo = "fecha": a date box next to the button (tomorrow by default; empty
# disables it), and accion() brings valor = "AAAA-MM-DD". campo_inicial: the
# box's first date instead of tomorrow -- a date, or a reactive returning one
# (the day modal: the day after the one shown). While it changes the table
# sends accion "campo" with valor, so the module can say something about it.
# Shown above the table while rows are marked; they send the marked ids in
# visible order. sin_seleccion = TRUE: always shown, sends the visible
# (unlocked) ids -- "Agregar todo".
hd_acciones_barra_validar <- function(acciones_barra) {
  if (is.null(acciones_barra)) return(NULL)
  if (!is.list(acciones_barra) || !length(acciones_barra))
    stop("hd_table: `acciones_barra` must be a list of list(accion, texto, ...).", call. = FALSE)
  campos <- c("accion", "texto", "confirmar", "peligro", "sin_seleccion", "modo", "campo", "confirmar_texto", "tono", "limpiar_tras",
              "campo_inicial")
  out <- lapply(seq_along(acciones_barra), function(k) {
    a <- acciones_barra[[k]]
    if (!is.list(a) || !is.character(a$accion) || length(a$accion) != 1L || !nzchar(a$accion))
      stop(sprintf("hd_table: acciones_barra[[%d]] needs `accion` (one name).", k), call. = FALSE)
    if (!is.character(a$texto) || length(a$texto) != 1L || !nzchar(a$texto))
      stop(sprintf("hd_table: acciones_barra '%s' needs `texto` (a dictionary key or text).", a$accion), call. = FALSE)
    otros <- setdiff(names(a), campos)
    if (length(otros))
      stop(sprintf("hd_table: acciones_barra '%s': unknown field(s) %s.", a$accion, paste(otros, collapse = ", ")),
           call. = FALSE)
    if (!is.null(a$modo) && !identical(a$modo, "editar"))
      stop(sprintf("hd_table: acciones_barra '%s': modo must be \"editar\".", a$accion), call. = FALSE)
    if (!is.null(a[["campo"]]) && !identical(a[["campo"]], "fecha"))
      stop(sprintf("hd_table: acciones_barra '%s': campo must be \"fecha\".", a$accion), call. = FALSE)
    if (!is.null(a$campo_inicial) && (is.null(a[["campo"]]) ||
        !(is.function(a$campo_inicial) || !is.na(.hd_fecha_iso(a$campo_inicial)))))
      stop(sprintf("hd_table: acciones_barra '%s': campo_inicial needs campo and must be a date or a reactive.",
                   a$accion), call. = FALSE)
    if (!is.null(a$confirmar_texto) && (!isTRUE(a[["confirmar"]]) || !is.character(a$confirmar_texto) ||
                                        length(a$confirmar_texto) != 1L ||
                                        is.null(i18n_dict("es")[[paste0(a$confirmar_texto, ".uno")]])))
      stop(sprintf("hd_table: acciones_barra '%s': confirmar_texto needs confirmar = TRUE and a dictionary key with .uno/.otros.",
                   a$accion), call. = FALSE)
    tonos <- vapply(HD_ETIQUETAS, `[[`, character(1), "tono", USE.NAMES = FALSE)
    if (!is.null(a$tono) && !(is.character(a$tono) && length(a$tono) == 1L && a$tono %in% tonos))
      stop(sprintf("hd_table: acciones_barra '%s': tono must be one of %s.", a$accion, paste(tonos, collapse = ", ")),
           call. = FALSE)
    list(accion = a$accion, texto = a$texto, confirmar = isTRUE(a[["confirmar"]]),
         peligro = isTRUE(a$peligro), sin_seleccion = isTRUE(a$sin_seleccion),
         modo = a$modo, campo = a[["campo"]], confirmar_texto = a$confirmar_texto, tono = a$tono,
         limpiar_tras = isTRUE(a$limpiar_tras), campo_inicial = a$campo_inicial)
  })
  nombres <- vapply(out, `[[`, character(1), "accion")
  if (anyDuplicated(nombres))
    stop(sprintf("hd_table: acciones_barra repeats '%s'.", nombres[duplicated(nombres)][1]), call. = FALSE)
  if ("detalle" %in% nombres)
    stop("hd_table: 'detalle' is reserved for the row double click.", call. = FALSE)
  out
}

# A date as "AAAA-MM-DD" (NA if it isn't one).
.hd_fecha_iso <- function(x) {
  d <- tryCatch(as.Date(x), error = function(e) as.Date(NA))
  if (length(d) != 1L || is.na(d)) NA_character_ else format(d, "%Y-%m-%d")
}

# campo_inicial is evaluated here, each time the data goes out (a reactive
# one follows it).
hd_acciones_barra_meta <- function(acciones) {
  lapply(acciones, function(a) {
    ini <- a$campo_inicial
    if (is.function(ini)) ini <- tryCatch(ini(), error = function(e) NULL)
    utils::modifyList(a, list(texto = .hd_texto(a$texto),
                              campo_inicial = if (!is.null(ini)) .hd_fecha_iso(ini)))
  })
}

# crudos: "Ver datos de origen" sends accion "crudos" with the marked ids
# -- maybe none: the module decides what to show (the lupa, the whole
# month). In the edit bar when the table has one. The calling table may name
# it as people already know it, with list(accion = "crudos", texto = ...) in
# acciones_barra (the lupa: "Ver datos SAP"); its modo, if given, too.
hd_crudos_meta <- function(acciones, piezas) {
  if (!"crudos" %in% piezas) return(acciones)
  propia <- Find(function(a) identical(a$accion, "crudos"), acciones %||% list())
  c(Filter(function(a) !identical(a$accion, "crudos"), acciones %||% list()), list(list(
    accion = "crudos", texto = propia$texto %||% tr("tablas.accion.crudos"), confirmar = FALSE, peligro = FALSE,
    sin_seleccion = FALSE, vacias = TRUE,
    modo = propia$modo %||% (if ("modo_editar" %in% piezas) "editar"))))
}

# Confirmation can't be dropped silently: an action that asks for it on a
# table without the `confirmar` piece is a programming error.
.hd_exigir_confirmar <- function(tabla, piezas, quien) {
  if (!"confirmar" %in% piezas)
    stop(sprintf("hd_table '%s': %s asks for confirmation but the table doesn't have the 'confirmar' piece.",
                 tabla, quien), call. = FALSE)
}

# ── edicion_celda (T14) ─────────────────────────────────────────────────────
# The table's editable column (col_dinero(editable = ...)), or NULL. At most
# one, and it must be the one column the table sums: the footer and the
# subtotals add what was typed (Abono parcial: Importe sums, Saldo doesn't).
# A table with one must have the piece -- like any other piece, never
# dropped silently.
hd_columna_editable <- function(columnas, tabla, piezas) {
  ed <- Filter(function(col) !is.null(col$editable), columnas)
  if (!length(ed)) return(NULL)
  if (!"edicion_celda" %in% piezas)
    stop(sprintf("hd_table '%s': col_dinero(\"%s\") is editable but the table doesn't have the 'edicion_celda' piece.",
                 tabla, ed[[1]]$campo), call. = FALSE)
  if (length(ed) > 1L)
    stop(sprintf("hd_table '%s': only one editable column per table (%s).", tabla,
                 paste(vapply(ed, `[[`, character(1), "campo"), collapse = ", ")), call. = FALSE)
  # If it sums, it's the only one that does (the footer adds what is typed);
  # one that doesn't sum (the Flujo's Día 0, T17c) can sit among columns
  # that do.
  suma <- Filter(function(col) identical(col$tipo, "dinero") && isTRUE(col$sumar), columnas)
  if (isTRUE(ed[[1]]$sumar) && (length(suma) != 1L || !identical(suma[[1]]$campo, ed[[1]]$campo)))
    stop(sprintf(paste0("hd_table '%s': the editable col_dinero(\"%s\") must be the only one with sumar = TRUE",
                        " (the footer adds what is typed); give the others sumar = FALSE."),
                 tabla, ed[[1]]$campo), call. = FALSE)
  ed[[1]]
}

# ── Matrix base (T17a): columna_fija, tono_celda, dinero_compacto ───────────
# A column that asks for one of them needs the piece, like edicion_celda:
# never dropped silently. Fixed columns are the first ones, one after the
# other, and never optional (a hidden one would leave a gap at the left).
hd_columnas_piezas <- function(columnas, tabla, piezas) {
  exigir <- function(pieza, usa, que) {
    cols <- Filter(usa, columnas)
    if (length(cols) && !pieza %in% piezas)
      stop(sprintf("hd_table '%s': col_*(\"%s\") %s but the table doesn't have the '%s' piece.",
                   tabla, cols[[1]]$campo, que, pieza), call. = FALSE)
  }
  exigir("columna_fija", function(c) isTRUE(c$fija), "is fija")
  exigir("tono_celda", function(c) !is.null(c$tono) || isTRUE(c$destacar), "has a tono or destacar")
  exigir("dinero_compacto", function(c) !is.null(c$formato) || !is.null(c$cero), "is compacto or entero, or cero = \"vacio\"")
  exigir("accion_celda", function(c) isTRUE(c$accion), "has accion = TRUE")
  exigir("casillas_columna", function(c) identical(c$tipo, "casilla"), "is a col_casilla()")
  fija <- vapply(columnas, function(c) isTRUE(c$fija), logical(1))
  if (any(fija)) {
    if (any(diff(fija) > 0) || !fija[1])
      stop(sprintf("hd_table '%s': fixed columns (fija = TRUE) must be the first ones, one after the other.", tabla),
           call. = FALSE)
    opc <- Filter(function(c) isTRUE(c$fija) && isTRUE(c$opcional), columnas)
    if (length(opc))
      stop(sprintf("hd_table '%s': col_*(\"%s\") can't be both fija and opcional.", tabla, opc[[1]]$campo),
           call. = FALSE)
  }
  invisible(TRUE)
}

# ── opcion_fila ─────────────────────────────────────────────────────────────
# The table's col_opcion(), or NULL. At most one, with the piece; an
# al_escribir needs the editable column it ties to; a burbuja names columns
# of the table.
hd_columna_opcion <- function(columnas, tabla, piezas) {
  op <- Filter(function(col) identical(col$tipo, "opcion"), columnas)
  if (!length(op)) return(NULL)
  if (!"opcion_fila" %in% piezas)
    stop(sprintf("hd_table '%s': col_opcion(\"%s\") needs the 'opcion_fila' piece.", tabla, op[[1]]$campo), call. = FALSE)
  if (length(op) > 1L)
    stop(sprintf("hd_table '%s': only one col_opcion() per table.", tabla), call. = FALSE)
  op <- op[[1]]
  if (!is.null(op$al_escribir) && is.null(hd_columna_editable(columnas, tabla, piezas)))
    stop(sprintf("hd_table '%s': col_opcion(\"%s\") al_escribir needs an editable column (edicion_celda).",
                 tabla, op$campo), call. = FALSE)
  campos <- vapply(columnas, `[[`, character(1), "campo")
  if (length(setdiff(unname(op$burbuja), campos)))
    stop(sprintf("hd_table '%s': col_opcion(\"%s\") burbuja names a field that isn't a column: %s.", tabla, op$campo,
                 paste(setdiff(unname(op$burbuja), campos), collapse = ", ")), call. = FALSE)
  op
}

# Each row's choice now: the data's, unless the person chose another (the
# browser's ns("opciones"): ids and valores). Checked again here: only rows
# that exist and aren't locked, only values among the options.
hd_opciones <- function(o, datos, col, id_col) {
  vacia <- data.frame(id = character(0), opcion = character(0), stringsAsFactors = FALSE)
  if (is.null(col) || is.null(datos) || !nrow(datos)) return(vacia)
  datos <- as.data.frame(datos, stringsAsFactors = FALSE)
  out <- data.frame(id = as.character(datos[[id_col]]), opcion = as.character(datos[[col$campo]]),
                    stringsAsFactors = FALSE)
  if (is.null(o) || !length(o$ids)) return(out)
  ids <- as.character(unlist(o$ids)); val <- as.character(unlist(o$valores))
  if (length(ids) != length(val)) return(out)
  bloq <- if (".bloqueada" %in% names(datos)) datos[[".bloqueada"]] %in% TRUE else rep(FALSE, nrow(datos))
  k <- match(ids, out$id)
  ok <- !is.na(k) & !duplicated(ids) & val %in% names(col$opciones)
  ok[ok] <- !bloq[k[ok]]
  out$opcion[k[ok]] <- val[ok]
  out
}

# casillas_columna (T68): every cell of every col_casilla() now -- the data's,
# unless the person ticked it otherwise (the browser's ns("casillas"): ids,
# campos and valores, one entry per cell changed). Checked again here: only
# rows that exist and aren't locked, only fields that are col_casilla(), only
# TRUE/FALSE. data.frame(id, <campo> = logical, ...).
hd_casillas <- function(o, datos, columnas, id_col) {
  cols <- Filter(function(c) identical(c$tipo, "casilla"), columnas %||% list())
  campos <- vapply(cols, function(c) c$campo, character(1))
  if (is.null(datos) || !nrow(datos) || !length(campos)) {
    vacia <- data.frame(id = character(0), stringsAsFactors = FALSE)
    for (f in campos) vacia[[f]] <- logical(0)
    return(vacia)
  }
  datos <- as.data.frame(datos, stringsAsFactors = FALSE)
  out <- data.frame(id = as.character(datos[[id_col]]), stringsAsFactors = FALSE)
  for (f in campos) {
    # A field the data doesn't have is all FALSE (and said), never a table
    # without the column.
    if (!f %in% names(datos)) message(sprintf("hd_casillas: field '%s' is not in the data; all FALSE.", f))
    v <- if (f %in% names(datos)) as.logical(datos[[f]]) else rep(FALSE, nrow(datos))
    v[is.na(v)] <- FALSE
    out[[f]] <- v
  }
  if (is.null(o) || !length(o$ids)) return(out)
  ids <- as.character(unlist(o$ids)); cps <- as.character(unlist(o$campos)); val <- unlist(o$valores)
  if (length(ids) != length(cps) || length(ids) != length(val)) return(out)
  val <- as.logical(val)
  bloq <- if (".bloqueada" %in% names(datos)) datos[[".bloqueada"]] %in% TRUE else rep(FALSE, nrow(datos))
  k <- match(ids, out$id)
  ok <- !is.na(k) & cps %in% campos & !is.na(val) & !duplicated(paste(ids, cps, sep = "\r"), fromLast = TRUE)   # the last one wins
  ok[ok] <- !bloq[k[ok]]
  for (q in which(ok)) out[[cps[q]]][k[q]] <- val[q]
  out
}

# The amounts typed (the browser's ns("ediciones"): ids and valores), checked
# again against the data as it is now: ids no longer there, or locked, drop
# out (like the selection), and `valido` comes from each row's current
# bounds -- never from the browser. A negative amount is only valid with a
# min below 0.
hd_ediciones <- function(e, datos, col, id_col) {
  vacia <- data.frame(id = character(0), valor = numeric(0), valido = logical(0), stringsAsFactors = FALSE)
  if (is.null(e) || is.null(col) || is.null(datos) || !length(e$ids)) return(vacia)
  ids <- as.character(unlist(e$ids))
  val <- suppressWarnings(as.numeric(unlist(e$valores)))
  if (length(ids) != length(val)) return(vacia)
  datos <- as.data.frame(datos, stringsAsFactors = FALSE)
  fila <- match(ids, as.character(datos[[id_col]]))
  bloq <- if (".bloqueada" %in% names(datos)) as.logical(datos[[".bloqueada"]]) %in% TRUE else rep(FALSE, nrow(datos))
  sigue <- !is.na(fila) & !is.na(val) & !duplicated(ids)
  sigue[sigue] <- !bloq[fila[sigue]]
  # editable$filas (T17c): a row that can't be typed in drops out too.
  if (!is.null(col$editable$filas)) {
    ef <- as.logical(datos[[col$editable$filas]]) %in% TRUE
    sigue[sigue] <- ef[fila[sigue]]
  }
  if (!any(sigue)) return(vacia)
  ids <- ids[sigue]; val <- round(val[sigue], 2); fila <- fila[sigue]
  mn <- .hd_editable_limite(col$editable$min, datos)[fila]
  mx <- .hd_editable_limite(col$editable$max, datos)[fila]
  valido <- (is.na(mn) | val >= mn - 1e-9) & (is.na(mx) | val <= mx + 1e-9) & (val >= 0 | (!is.na(mn) & mn < 0))
  data.frame(id = ids, valor = val, valido = valido, stringsAsFactors = FALSE)
}

# ── Export (excel) ──────────────────────────────────────────────────────────
# Text a spreadsheet would run as a formula gets an apostrophe in front:
# titles and notes are typed by people and must never execute on opening.
hd_neutralizar <- function(x) {
  x <- as.character(x)
  peligro <- !is.na(x) & grepl("^[=+@\t\r-]", x)
  x[peligro] <- paste0("'", x[peligro])
  x
}

# Writes the rows `ids` (visible ones, in visible order) with every column,
# titles as the header, and raw typed values: money as numbers, dates as
# real dates, the rest as (neutralized) text.
# campos: the columns shown (columnas_opc), in their order; NULL = all.
# ediciones: hd_ediciones() -- the file has what the screen shows, so the
# editable column carries what was typed (T14, P3).
hd_excel_escribir <- function(datos, columnas, ids, id_col, archivo, hoja = "datos", campos = NULL,
                              ediciones = NULL, opciones = NULL) {
  datos <- as.data.frame(datos, stringsAsFactors = FALSE)
  # opciones: hd_opciones() -- each row's choice, as on screen.
  op_col <- Find(function(col) identical(col$tipo, "opcion"), columnas)
  if (!is.null(op_col) && is.data.frame(opciones) && nrow(opciones)) {
    k <- match(as.character(opciones$id), as.character(datos[[id_col]]))
    datos[[op_col$campo]][k[!is.na(k)]] <- opciones$opcion[!is.na(k)]
  }
  ed_col <- Find(function(col) !is.null(col$editable), columnas)
  if (!is.null(ed_col) && is.data.frame(ediciones) && nrow(ediciones)) {
    k <- match(as.character(ediciones$id), as.character(datos[[id_col]]))
    datos[[ed_col$campo]][k[!is.na(k)]] <- ediciones$valor[!is.na(k)]
  }
  if (!is.null(campos))
    columnas <- Filter(function(col) col$campo %in% campos, columnas)
  filas <- match(as.character(ids), as.character(datos[[id_col]]))
  filas <- filas[!is.na(filas)]
  d <- datos[filas, , drop = FALSE]
  salida <- lapply(columnas, function(col) {
    # Money exports its number (v$orden), whatever the screen shows (T55).
    v <- if (identical(col$tipo, "dinero")) col$valores(d[[col$campo]], d[[col$moneda %||% ""]])
         else col$valores(d[[col$campo]])
    switch(col$tipo,
      dinero = v$orden,
      numero = v$orden,
      fecha  = as.Date(ifelse(nzchar(v$copiar), v$copiar, NA_character_)),
      fecha_hora = as.POSIXct(ifelse(nzchar(v$copiar), v$copiar, NA_character_), tz = ""),
      # A badge exports what the user sees, in their language ("Activo"),
      # never its raw value ("active") (T110).
      insignia = hd_neutralizar(v$mostrar),
      hd_neutralizar(v$copiar))
  })
  titulos <- vapply(columnas, function(col) .hd_texto(col$titulo), character(1))
  salida <- as.data.frame(salida, stringsAsFactors = FALSE, optional = TRUE)
  names(salida) <- make.unique(titulos)
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, substr(hoja, 1, 31))
  openxlsx::writeData(wb, 1, salida, headerStyle = openxlsx::createStyle(textDecoration = "bold"))
  for (j in seq_along(columnas)) {
    estilo <- switch(columnas[[j]]$tipo,
      dinero = openxlsx::createStyle(numFmt = "#,##0.00"),
      numero = openxlsx::createStyle(numFmt = if (isTRUE(columnas[[j]]$decimales > 0)) paste0("#,##0.", strrep("0", columnas[[j]]$decimales)) else "#,##0"),
      fecha  = openxlsx::createStyle(numFmt = "yyyy-mm-dd"),
      fecha_hora = openxlsx::createStyle(numFmt = "yyyy-mm-dd hh:mm:ss"),
      NULL)
    if (!is.null(estilo) && nrow(salida))
      openxlsx::addStyle(wb, 1, estilo, rows = seq_len(nrow(salida)) + 1L, cols = j, stack = TRUE)
  }
  openxlsx::saveWorkbook(wb, archivo, overwrite = TRUE)
  invisible(archivo)
}

# acciones_ocultas: a function / reactive giving the action names (row,
# group or bar) this user doesn't get -- e.g. "agregar_todo" without
# can_register_payments. Their buttons don't show, and an action that comes
# anyway is ignored (t$accion() never gives it). The module still checks the
# permission where it writes; this is what the user sees.
# ── accion_celda (T17b) ─────────────────────────────────────────────────────
# accion_celda = list(clic = "<action>"): what a click on a cell with an id
# sends (Pasivos: the provision's editor); without clic, cells only respond
# through their buttons. What travels to the browser: the click's action and
# the marks' and buttons' icons and titles. NULL for a table without the
# piece, so no other table's message changes.
hd_accion_celda_meta <- function(accion_celda, tabla, piezas) {
  if (!is.null(accion_celda) && !"accion_celda" %in% piezas)
    stop(sprintf("hd_table '%s': `accion_celda` needs the 'accion_celda' piece.", tabla), call. = FALSE)
  if (!"accion_celda" %in% piezas) return(NULL)
  clic <- accion_celda$clic
  if (!is.null(accion_celda) && (!is.list(accion_celda) || length(setdiff(names(accion_celda), "clic")) ||
                                 !(is.null(clic) || (is.character(clic) && length(clic) == 1L && grepl("^[a-z_]+$", clic)))))
    stop(sprintf("hd_table '%s': `accion_celda` must be list(clic = \"<action name>\").", tabla), call. = FALSE)
  list(clic = clic,
       mano    = tr("tablas.celda.mano"),
       marcas  = lapply(HD_CELDA_MARCAS, function(m) list(icono = m$icono, titulo = tr(m$clave))),
       botones = lapply(HD_CELDA_BOTONES, function(b) list(icono = b$icono, titulo = tr(b$clave))))
}

# sin_confirmar: row actions (of acciones_fila) that reach accion() on the
# click, without the bar's confirmation, because the module asks in its own
# modal -- one that says more than the bar can (Bancos' Historial: deleting
# a confirmation also deletes its linked movement; Luis, 2026-11-04: one
# confirmation, not two).
# An output the table doesn't use: the same value every time, without a
# reactive. Setting up a table at the session's start cost ~8 ms, mostly the
# reactive() of outputs whose piece is off (VEL, hd_table_server paso 0);
# dozens of tables are set up in each opening. A function called in a
# reactive context gives its value like a reactive that never changes.
.hd_fijo <- function(v) { force(v); function() v }

hd_table_server <- function(id, tabla, datos, columnas, piezas = NULL, id_col = "id",
                            fichas = NULL, acciones_fila = NULL, acciones_barra = NULL,
                            filtros = NULL, periodo = NULL, aviso = NULL, encabezado = NULL,
                            secciones = NULL, vacio = NULL, grupo = NULL, textos = NULL,
                            visibles = FALSE, acciones_ocultas = NULL, sin_confirmar = NULL,
                            accion_celda = NULL, nombre_excel = NULL) {
  if (!is.null(acciones_ocultas) && !is.function(acciones_ocultas))
    stop("hd_table: `acciones_ocultas` must be a function or reactive giving action names.", call. = FALSE)
  piezas_tabla <- hd_piezas_de(tabla, piezas)
  piezas_motor <- hd_piezas_motor(tabla, piezas_tabla)
  # columnas: a list of col_*(), or a reactive returning one -- a table pasted
  # from Excel has other columns with each paste and with the header switch.
  columnas_r   <- if (is.function(columnas)) columnas else local({ cols <- columnas; function() cols })
  cols_fijas   <- if (is.function(columnas)) list() else columnas
  if (!is.function(columnas)) hd_columnas_meta(columnas)   # fails early on a bad spec
  hd_columna_editable(cols_fijas, tabla, piezas_tabla)
  hd_columnas_piezas(cols_fijas, tabla, piezas_tabla)
  hd_columna_opcion(cols_fijas, tabla, piezas_tabla)
  celda_meta <- hd_accion_celda_meta(accion_celda, tabla, piezas_tabla)
  # sumas_columnas (T17c): every summed column adds up in its group's row --
  # several sums, so nothing that shows one total can come with it.
  if ("sumas_columnas" %in% piezas_tabla) {
    choca <- intersect(c("sumador_sel", "sumador_vis"), piezas_tabla)
    if (length(choca) || identical(fichas$mostrar, "monto"))
      stop(sprintf("hd_table '%s': 'sumas_columnas' adds up every summed column; it can't come with %s.", tabla,
                   if (length(choca)) paste(choca, collapse = ", ") else "fichas$mostrar = \"monto\""), call. = FALSE)
  }
  # sangria: a child row follows its parent in the module's order; sorting
  # would separate them.
  if ("sangria" %in% piezas_tabla && "ordenar" %in% piezas_tabla)
    stop(sprintf("hd_table '%s': 'sangria' keeps the module's row order; the table can't have 'ordenar' too.", tabla),
         call. = FALSE)
  # textos =list(contador = <plural key>, sin_bloqueadas = TRUE): the
  # table's own counter text ("594 facturas vencidas o con vencimiento hoy")
  # instead of its class's -- section bands keep the class's ("10 facturas")
  # -- and, with sin_bloqueadas, a count without the locked (paid) rows.
  if (!is.null(textos) && (!is.list(textos) || length(setdiff(names(textos), c("contador", "sin_bloqueadas"))) ||
                           (!is.null(textos$contador) && (!is.character(textos$contador) ||
                             is.null(i18n_dict("es")[[paste0(textos$contador, ".uno")]])))))
    stop("hd_table: `textos` must be list(contador = <dictionary key with .uno/.otros>, sin_bloqueadas = TRUE/FALSE).",
         call. = FALSE)
  contador     <- textos$contador %||% hd_contador_clave(tabla)
  fichas       <- .hd_sin_pieza(tabla, "fichas", "fichas", hd_fichas_validar(fichas), piezas_tabla)
  filtros      <- .hd_sin_pieza(tabla, "filtros", "filtros", hd_filtros_validar(filtros), piezas_tabla)
  periodo      <- .hd_sin_pieza(tabla, "periodo", "nav_periodo", hd_periodo_validar(periodo, cols_fijas), piezas_tabla)
  if (!is.null(aviso) && !is.function(aviso))
    stop("hd_table: `aviso` must be a reactive returning a text or NULL.", call. = FALSE)
  if (!is.null(encabezado) && !is.function(encabezado))
    stop("hd_table: `encabezado` must be a reactive returning TRUE or FALSE.", call. = FALSE)
  secciones    <- .hd_sin_pieza(tabla, "secciones", "agrupar", hd_secciones_validar(secciones), piezas_tabla)
  grupo        <- .hd_sin_pieza(tabla, "grupo", "expandir", hd_grupo_validar(grupo), piezas_tabla)
  # vacio: the table's own message when it has no rows at all (a key or
  # text), or list(texto, tono) to show it with the tone's icon ("exito":
  # a green check, "Sin vencimientos pendientes, todo al día").
  if (is.character(vacio)) vacio <- list(texto = vacio)
  if (!is.null(vacio) && (!is.list(vacio) || !is.character(vacio$texto) || length(vacio$texto) != 1L ||
                          !nzchar(vacio$texto) || length(setdiff(names(vacio), c("texto", "tono"))) ||
                          !(is.null(vacio$tono) || vacio$tono %in% c("exito", "aviso", "info", "neutro"))))
    stop("hd_table: `vacio` must be a key or text, or list(texto, tono = \"exito\"|\"aviso\"|\"info\"|\"neutro\").",
         call. = FALSE)
  acc_fila     <- .hd_sin_pieza(tabla, "acciones_fila", "acc_fila",
                                hd_acciones_fila_validar(acciones_fila), piezas_tabla)
  acc_fila_meta <- if (length(acc_fila)) hd_acciones_fila_meta(acc_fila) else NULL
  acc_fila_meta <- hd_acciones_fila_sin_confirmar(acc_fila_meta, sin_confirmar, tabla)
  for (a in acc_fila_meta) if (a$confirmar) .hd_exigir_confirmar(tabla, piezas_tabla, sprintf("row action '%s'", a$accion))
  acc_barra    <- .hd_sin_pieza(tabla, "acciones_barra", "barra_acc",
                                hd_acciones_barra_validar(acciones_barra), piezas_tabla)
  for (a in acc_barra) if (a$confirmar) .hd_exigir_confirmar(tabla, piezas_tabla, sprintf("bar action '%s'", a$accion))
  # An edit action on a table without the Editar button would never show.
  for (a in acc_barra) if (identical(a$modo, "editar") && !"modo_editar" %in% piezas_tabla)
    stop(sprintf("hd_table '%s': bar action '%s' is modo = \"editar\" but the table doesn't have the 'modo_editar' piece.",
                 tabla, a$accion), call. = FALSE)
  barra_meta <- function() hd_crudos_meta(if (length(acc_barra)) hd_acciones_barra_meta(acc_barra), piezas_tabla)

  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # hdt_pedir: the browser asks for the data again. The engine's script
    # can arrive after the first message -- a table whose hd_table_ui()
    # comes inside a renderUI, with nothing else loading hdtable.js first:
    # that message found no handler and was lost (T09, found in T10).
    # A table never stops the session (incident 2026-11-03: the Proveedores
    # catalog's datos() failed on a NULL source at startup and the whole app
    # hung on "Cargando… 14%"). An error in datos(), in reactive columnas or
    # while building the rows is caught: message() + log_action and the
    # table says so; req()/validate() (shiny.silent.error) go through as
    # before. Here, not in each module: every table gets it.
    # T102: with options(hdt.esperar_vista = TRUE) a table's data go only
    # while its container can be seen (the browser's hdt_vista: {v, n}, n =
    # the container). Hidden, the observer reads nothing -- no datos(), no
    # dependency -- so a table nobody opens costs nothing; seen again, it
    # reads what is current and sends it once. `enviado` is what was last
    # sent to which container: the same data to the same container is never
    # sent twice. Without the option (tests, fixtures): as before.
    esperar <- isTRUE(getOption("hdt.esperar_vista"))
    enviado <- new.env(parent = emptyenv())
    shiny::observe(label = "hdt_datos", {
      input$hdt_pedir
      # T69: a session whose tier may not receive this table never gets its
      # data, hidden tab or not (app.R sets the gate from the tier; none =
      # every table, as before). A gate that fails counts as "no".
      permitida <- session$userData$hd_tabla_permitida
      if (is.function(permitida) && !isTRUE(tryCatch(permitida(tabla), error = function(e) {
        message("[T69] table gate failed for '", tabla, "': ", conditionMessage(e)); FALSE })))
        return()
      # T102: after the gate, never before -- seen or not never opens it.
      vista <- if (esperar) input$hdt_vista
      if (esperar && !(is.list(vista) && identical(as.integer(vista$v), 1L))) return()
      sin_cambio <- FALSE
      carga <- tryCatch({
        df <- datos()
        shiny::req(!is.null(df))
        cols <- columnas_r()
        if (is.function(columnas) && !is.null(periodo)) hd_periodo_validar(periodo, cols)
        if (is.function(columnas)) hd_columna_editable(cols, tabla, piezas_tabla)
        if (is.function(columnas)) hd_columnas_piezas(cols, tabla, piezas_tabla)
        if (is.function(columnas)) hd_columna_opcion(cols, tabla, piezas_tabla)
        firma <- if (esperar) list(n = vista$n, df = df, cols = cols,
                                   enc = if (!is.null(encabezado)) isTRUE(encabezado()),
                                   oc = if (!is.null(acciones_ocultas)) tryCatch(as.character(unlist(acciones_ocultas())),
                                     error = function(e) { if (inherits(e, "shiny.silent.error")) stop(e); NULL }))
        if (esperar && identical(firma, enviado$firma)) { sin_cambio <- TRUE; NULL } else c(list(
        id       = ns("hdt"),
        tabla    = tabla,
        filas    = hd_filas(df, cols, id_col),
        columnas = hd_columnas_meta(cols),
        piezas   = I(piezas_motor),
        textos   = list(contador = contador, banda = hd_contador_clave(tabla),
                        sin_bloqueadas = isTRUE(textos$sin_bloqueadas),
                        vacio = if (!is.null(vacio)) .hd_texto(vacio$texto),
                        vacio_tono = vacio$tono, visibles = isTRUE(visibles)),
        fichas   = hd_fichas_payload(fichas, df, cols),
        filtros  = hd_filtros_payload(filtros, df, cols),
        periodo  = hd_periodo_payload(periodo, df),
        # "La primera fila es encabezado": the switch shows what the server
        # decided; toggling it sends accion "encabezado" with ids "si"/"no".
        encabezado = if (!is.null(encabezado)) isTRUE(encabezado()),
        secciones  = hd_secciones_payload(secciones, df, cols),
        # casillas_columna (T68): its groups (tier, job title) are not columns, so
        # the group's row says its name.
        grupo      = hd_grupo_payload(grupo, df, cols, titulos = any(c("sumas_columnas", "casillas_columna") %in% piezas_motor)),
        acciones_fila  = acc_fila_meta,
        acciones_barra = barra_meta()
        ),
        # accion_celda only: no other table's message changes.
        if (!is.null(celda_meta)) list(celda = celda_meta),
        # A registry default order only: no other table's message changes.
        if (!is.null(ord <- hd_orden_payload(tabla, cols, piezas_tabla))) list(orden = ord),
        # acciones_ocultas travel with the data too (T38): their own message
        # goes once, at the session's start, and an engine that arrives later
        # (a modal's tables) lost it while its data came again -- a user
        # without the permission saw ＋ and Agregar todo. Only tables that
        # have acciones_ocultas; no other table's message changes.
        if (!is.null(acciones_ocultas)) {
          oc <- tryCatch(as.character(unlist(acciones_ocultas())), error = function(e) {
            if (inherits(e, "shiny.silent.error")) stop(e)
            NULL
          })
          if (!is.null(oc)) list(ocultas = I(oc))
        })
      }, error = function(e) {
        if (inherits(e, "shiny.silent.error")) stop(e)
        .hd_falla_datos(tabla, e, session, ns("hdt"))
        NULL
      })
      # T118: the words this table hands the engine by key (its counter, its
      # band, its confirmations, its pinned label) travel with its data: the
      # page carries only what every page's JavaScript asks for, so a staff
      # table's words only reach a session that is sent that table.
      if (!is.null(carga))
        carga$i18n <- i18n_textos_navegador(c(
          carga$textos$contador, carga$textos$banda,
          lapply(carga$acciones_barra, function(a) if (is.list(a)) a[["confirmar_texto"]]),
          carga$periodo$fijar_titulo))
      if (sin_cambio) return()
      if (!is.null(carga)) {
        session$sendCustomMessage("hdt-datos", carga)
        if (esperar) enviado$firma <- firma
      }
    })

    # A line above the table in the warning tone ("Se pegaron 340 filas; se
    # guardaron 200"), written by the server with tr(); NULL hides it.
    if (!is.null(aviso)) {
      shiny::observe(label = "hdt_aviso", {
        input$hdt_pedir
        # The module's notice may fail too: never the session (see above).
        fallo <- FALSE
        texto <- tryCatch(aviso(), error = function(e) {
          if (inherits(e, "shiny.silent.error")) stop(e)
          .hd_falla_datos(tabla, e, session, ns("hdt"), que = "aviso")
          fallo <<- TRUE
          NULL
        })
        if (fallo) return()   # the failure's notice stays (a NULL aviso() would hide it)
        texto <- if (is.null(texto) || !length(texto) || is.na(texto[1]) || !nzchar(texto[1])) "" else as.character(texto[1])
        session$sendCustomMessage("hdt-nota", list(id = ns("hdt"), texto = texto))
      })
    }

    # Export: the browser sends the visible ids in visible order with a
    # nonce; once they're stored the server answers with the same nonce and
    # only then does the browser start the download, so the file can never
    # come out with another filter or order than the screen.
    # acciones_ocultas: what this user doesn't get; sent when it changes.
    # Only the objects the table's pieces use are created (see .hd_fijo);
    # the labels spare shiny's deparse of each expression.
    ocultas <- if (!is.null(acciones_ocultas)) shiny::reactiveVal(character(0), label = "hdt_ocultas") else .hd_fijo(character(0))
    if (!is.null(acciones_ocultas)) {
      shiny::observe(label = "hdt_ocultas", {
        input$hdt_pedir   # sent again when the engine arrives late (a modal, a renderUI)
        a <- tryCatch(as.character(unlist(acciones_ocultas())), error = function(e) {
          if (inherits(e, "shiny.silent.error")) stop(e)
          .hd_falla_datos(tabla, e, session, ns("hdt"), que = "aviso")
          NULL
        })
        if (is.null(a)) return()
        ocultas(a)
        session$sendCustomMessage("hdt-ocultas", list(id = ns("hdt"), acciones = I(a)))
      })
    }

    # exportado: each download that was written, for the module's audit
    # (Bancos, T12a): list(formato, ids, nonce). Set once the file is
    # written, so a download that failed never counts.
    exportado <- if ("excel" %in% piezas_tabla) shiny::reactiveVal(NULL, label = "hdt_exportado") else .hd_fijo(NULL)

    # edicion_celda: every amount typed, checked against the data as it is
    # now (hd_ediciones). A failure here is the table's, never the session's.
    # opcion_fila: each row's choice (hd_opciones), the same way.
    opciones <- if (!"opcion_fila" %in% piezas_tabla) .hd_fijo(hd_opciones(NULL, NULL, NULL, id_col)) else shiny::reactive(label = "hdt_opciones", {
      o <- input$opciones
      tryCatch({
        df <- datos()
        hd_opciones(o, df, hd_columna_opcion(columnas_r(), tabla, piezas_tabla), id_col)
      }, error = function(err) {
        if (inherits(err, "shiny.silent.error")) stop(err)
        message(sprintf("hd_table '%s': the row choices couldn't be checked: %s", tabla, conditionMessage(err)))
        hd_opciones(NULL, NULL, NULL, id_col)
      })
    })

    ediciones <- if (!"edicion_celda" %in% piezas_tabla) .hd_fijo(hd_ediciones(NULL, NULL, NULL, id_col)) else shiny::reactive(label = "hdt_ediciones", {
      e <- input$ediciones
      tryCatch({
        df <- datos()
        out <- hd_ediciones(e, df, hd_columna_editable(columnas_r(), tabla, piezas_tabla), id_col)
        # opcion_fila with al_escribir: an amount typed on a row whose choice
        # is another option doesn't count.
        op <- if ("opcion_fila" %in% piezas_tabla) hd_columna_opcion(columnas_r(), tabla, piezas_tabla)
        if (!is.null(op$al_escribir) && nrow(out)) {
          o <- opciones()
          out$valido <- out$valido & o$opcion[match(out$id, o$id)] %in% op$al_escribir
        }
        out
      }, error = function(err) {
        if (inherits(err, "shiny.silent.error")) stop(err)
        message(sprintf("hd_table '%s': the typed amounts couldn't be checked: %s", tabla, conditionMessage(err)))
        hd_ediciones(NULL, NULL, NULL, id_col)
      })
    })

    # casillas_columna (T68): every ticked cell, checked like the choices.
    casillas <- if (!"casillas_columna" %in% piezas_tabla) .hd_fijo(hd_casillas(NULL, NULL, NULL, id_col)) else shiny::reactive(label = "hdt_casillas", {
      o <- input$casillas
      tryCatch(hd_casillas(o, datos(), columnas_r(), id_col), error = function(err) {
        if (inherits(err, "shiny.silent.error")) stop(err)
        message(sprintf("hd_table '%s': the ticked cells couldn't be checked: %s", tabla, conditionMessage(err)))
        hd_casillas(NULL, NULL, NULL, id_col)
      })
    })

    if ("excel" %in% piezas_tabla) {
      vista <- shiny::reactiveVal(NULL)
      shiny::observeEvent(input$vista, {
        v <- input$vista
        vista(list(ids = as.character(unlist(v$ids)),
                   campos = if (!is.null(v$columnas)) as.character(unlist(v$columnas))))
        session$sendCustomMessage("hdt-excel", list(id = ns("hdt"), nonce = v$nonce))
      })
      output$excel <- shiny::downloadHandler(
        # nombre_excel: the file's name without .xlsx, or a function giving it
        # (Libro completo (SAP): client, ledgers and the snapshot's date).
        filename = function() {
          n <- if (is.function(nombre_excel)) nombre_excel() else nombre_excel
          if (length(n) && !is.na(n[1]) && nzchar(n[1])) paste0(gsub("[^[:alnum:]._-]+", "_", n[1]), ".xlsx")
          else paste0(tabla, "_", format(Sys.Date(), "%Y-%m-%d"), ".xlsx")
        },
        content  = function(file) {
          v <- shiny::isolate(vista())
          hd_excel_escribir(shiny::isolate(datos()), shiny::isolate(columnas_r()), v$ids %||% character(0),
                            id_col, file, hoja = tabla, campos = v$campos,
                            ediciones = shiny::isolate(ediciones()),
                            opciones = if ("opcion_fila" %in% piezas_tabla) shiny::isolate(opciones()))
          exportado(list(formato = "excel", ids = v$ids %||% character(0), nonce = stats::runif(1)))
        }
      )
      # The link is hidden (the visible button drives it), and Shiny never
      # gives a hidden download link its URL unless told not to suspend it.
      shiny::outputOptions(output, "excel", suspendWhenHidden = FALSE)
    }

    list(
      # Created the first time a module reads it: most tables never do.
      seleccion = local({
        r <- NULL
        function() {
          if (is.null(r)) r <<- shiny::reactive(as.character(unlist(input$sel)) %||% character(0), label = "hdt_sel")
          r()
        }
      }),
      # visibles = TRUE: the ids a search, a filter or a chip leaves showing,
      # or NULL while nothing narrows the table (every row shows). The Agenda:
      # with nothing marked, Confirmar takes what the search left (Luis).
      visibles  = if (!isTRUE(visibles)) .hd_fijo(NULL) else shiny::reactive(label = "hdt_vis", {
        v <- input$vis
        if (is.null(v) || !isTRUE(v$filtrada)) return(NULL)
        as.character(unlist(v$ids)) %||% character(0)
      }),
      # The month the browser shows; until it reports one, the initial month.
      periodo   = if (is.null(periodo)) .hd_fijo(NULL) else shiny::reactive(label = "hdt_periodo", {
        m <- input$periodo
        if (is.character(m) && length(m) == 1L && grepl("^[0-9]{4}-[0-9]{2}$", m)) m else periodo$inicial
      }),
      # A module that opens the table on a month of its own (the lupa: the
      # Calendario's month each time it opens). A container not painted yet
      # opens on it; t$periodo() follows once the browser shows it.
      ir_mes    = function(m) {
        if (is.null(periodo)) stop(sprintf("hd_table '%s': ir_mes() needs `periodo`.", tabla), call. = FALSE)
        m <- .hd_mes(m)
        if (is.na(m)) stop("hd_table: ir_mes() takes a date or \"AAAA-MM\".", call. = FALSE)
        session$sendCustomMessage("hdt-mes", list(id = ns("hdt"), mes = m))
      },
      exportado = if ("excel" %in% piezas_tabla) shiny::reactive(exportado(), label = "hdt_exp") else .hd_fijo(NULL),
      # edicion_celda (T14): data.frame(id, valor, valido) -- every amount
      # typed in the editable column (marked rows or not; the module takes
      # those it needs), a row not touched isn't there: its value is the
      # data's. valido = within the row's min/max now; the module still
      # checks again before writing. limpiar_ediciones(): the cells go back
      # to the data's values (after "Enviar a Agenda"); ediciones() follows
      # once the browser answers.
      ediciones = ediciones,
      limpiar_ediciones = function()
        session$sendCustomMessage("hdt-ediciones", list(id = ns("hdt"), limpiar = TRUE)),
      # opcion_fila: data.frame(id, opcion), every row's choice now (the
      # data's until the person picks another); poner_opcion(op, ids = NULL)
      # sets it for those rows (NULL: all), like "Aplicar todos: Mantener".
      opciones = opciones,
      # casillas_columna (T68): data.frame(id, <campo> = logical, ...), every
      # cell now (the data's until the person ticks another).
      casillas = casillas,
      limpiar_casillas = function()
        session$sendCustomMessage("hdt-casillas", list(id = ns("hdt"), limpiar = TRUE)),
      poner_opcion = function(opcion, ids = NULL) {
        op <- hd_columna_opcion(shiny::isolate(columnas_r()), tabla, piezas_tabla)
        if (is.null(op) || !(is.character(opcion) && length(opcion) == 1L && opcion %in% names(op$opciones)))
          stop(sprintf("hd_table '%s': poner_opcion() takes one of the col_opcion() options.", tabla), call. = FALSE)
        session$sendCustomMessage("hdt-opciones", list(id = ns("hdt"), opcion = opcion,
                                                       ids = if (!is.null(ids)) I(as.character(ids))))
      },
      accion    = shiny::reactive(label = "hdt_accion", {
        a <- input$accion
        if (is.null(a)) return(NULL)
        # A hidden action (acciones_ocultas) never reaches the module.
        if (as.character(a$accion) %in% shiny::isolate(ocultas())) return(NULL)
        # valor: what the action's own field holds (campo = "fecha": "AAAA-MM-DD").
        list(accion = as.character(a$accion), ids = as.character(unlist(a$ids)), nonce = a$nonce,
             valor = if (!is.null(a$valor)) as.character(a$valor),
             de = if (!is.null(a$de)) as.character(a$de),
             # accion_celda: which cell (its <campo>.id) and which column.
             celda = if (!is.null(a$celda)) as.character(a$celda),
             columna = if (!is.null(a$columna)) as.character(a$columna))
      })
    )
  })
}

# ── hd_modal: the window for a table (T09) ───────────────────────────────────
# Luis: "se pierde mucho espacio en blanco ... se necesita espacio para ver
# más cosas a la vez". Every modal that shows a table opens through this, so
# they all spend the window the same way:
#   - almost the whole window (98vw, small margins); a table inside with
#     alto = "ventana" grows down to the bottom of it;
#   - one compact header line: the title, then `encabezado` (pills, a view
#     switch, a total...) and ✕ at the right;
#   - no footer that only says "Cerrar": ✕, Esc and a click outside close it.
#     `pie`, when given, is a footer with something else in it, compact.
#   - cerrar_id: ✕ sends this input instead of closing (a window that checks
#     for unsaved changes first, like Ajustes).
#
#   showModal(hd_modal(titulo = "Pagos — CxP", encabezado = pastillas, tabla_ui))
hd_modal <- function(..., titulo, encabezado = NULL, pie = NULL, easyClose = TRUE, cerrar_id = NULL) {
  cerrar <- tr("comun.cerrar")
  boton <- if (is.null(cerrar_id))
    shiny::tags$button(type = "button", class = "btn-close hd-modal-cerrar", `data-bs-dismiss` = "modal",
                       `aria-label` = cerrar, title = cerrar)
  else shiny::tags$button(id = cerrar_id, type = "button", class = "btn-close hd-modal-cerrar action-button",
                          `aria-label` = cerrar, title = cerrar)
  shiny::modalDialog(
    title = NULL, footer = if (!is.null(pie)) shiny::div(class = "hd-modal-pie", pie),
    size = "xl", easyClose = easyClose,
    shiny::div(class = "hd-modal",
      hd_table_deps(),
      shiny::div(class = "hd-modal-encabezado",
        shiny::tags$h4(class = "hd-modal-titulo", titulo),
        if (!is.null(encabezado)) shiny::div(class = "hd-modal-extra", encabezado),
        boton),
      shiny::div(class = "hd-modal-cuerpo", ...))
  )
}
