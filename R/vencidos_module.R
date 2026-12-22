# =============================================================================
# R/vencidos_module.R
# "Vencidos" tab — all unconfirmed AR + AP invoices due today or earlier.
# Respects empresa_sel filter. Always excludes intercompany.
# Edit actions (tag / move / delete / stage) share handle_invoice_action()
# with the monthly search modal (search_module.R).
#
# The table is the hd_table engine (R/hd_table.R, www/hdtable.js), table
# "vencidos" of the registry. Its columns, pieces and actions come from the
# facturas_*() functions below, which the lupa (search_module.R) uses too,
# so the two tables can't drift apart. This module keeps what is its own:
# which rows go in (overdue as of today), the tab's badge, the empty message
# and the counter's text.
# =============================================================================

# ── Shared with the lupa: one table of invoices ────────────────────────────────

# Stored tag of each row (urgent / both / important / ""), from tags_db, by
# etiquetas_por_factura() (T52d): each invoice's own tags, by its posting
# date ("Fecha de contabilización" in df, NA when it has none). `facturas`:
# the ledgers' open invoices when df is only part of them, to tell a reused
# number.
facturas_etiquetas <- function(df, tags_df, facturas = NULL) {
  out <- rep("", nrow(df))
  if (is.null(tags_df) || !nrow(tags_df) || !nrow(df)) return(out)
  et <- etiquetas_por_factura(df, tags_df, df$Ledger, facturas)
  ifelse(et$urgent & et$important, "both", ifelse(et$urgent, "urgent", ifelse(et$important, "important", "")))
}

# Each invoice's id in the table: its ledger + company + currency + document
# + source + ids, unique even if two rows share a document. Built from the
# module's data in its own order, so the same data always gives the same ids.
facturas_ids <- function(df) {
  col <- function(n, def = "") { v <- df[[n]]; if (is.null(v)) rep(def, nrow(df)) else { v <- as.character(v); v[is.na(v)] <- def; v } }
  make.unique(paste(col("Ledger"), col("Empresa"), col("Moneda"), col("Documento"), col("source", SAP_B1_ERP_TYPE),
                    col("id"), col("provision_id"), sep = "|"), sep = "#")
}

# The data the table gets: one row per invoice, with its control columns.
# The order is the factory one (D3/G12): groups and loose rows by their
# strongest tag (A, B, C, none), then by amount, largest first; inside a group
# the same. The table's third click on a title comes back to it.
# The ledgers' open invoices (shared$df_combined_AR / _AP), each with its
# Ledger: what tells a reused number for the tags (T52d). NULL when the
# session has none yet.
.facturas_abiertas <- function(shared, ledgers = c("AR", "AP")) {
  partes <- lapply(ledgers, function(l) {
    f <- shared[[paste0("df_combined_", l)]]
    d <- if (is.function(f)) tryCatch(shiny::isolate(f()), error = function(e) NULL) else NULL
    if (!is.data.frame(d) || !nrow(d)) return(NULL)
    data.frame(Ledger = l, Empresa = d$Empresa, Moneda = d$Moneda, Documento = as.character(d$Documento),
               `Fecha de contabilización` = .fecha_contab(d), check.names = FALSE, stringsAsFactors = FALSE)
  })
  partes <- Filter(Negate(is.null), partes)
  if (length(partes)) do.call(rbind, partes) else NULL
}

# A row's posting date, or NA (manual rows, provisions, an old snapshot).
.fecha_contab <- function(df) {
  f <- df[["Fecha de contabilización"]]
  if (is.null(f)) as.Date(rep(NA_character_, nrow(df))) else suppressWarnings(as.Date(f))
}

# `facturas`: the ledgers' open invoices, to tell a reused number for the
# tags (T52d); by default the rows themselves.
facturas_datos <- function(df, tags_df, agenda_df = NULL, puede_convertir = FALSE, facturas = NULL) {
  vacio <- data.frame(
    id = character(), Tipo = character(), Clase = character(), Empresa = character(),
    Fecha = as.Date(character()), Parte = character(), Referencia = character(),
    Documento = character(), Origen = character(), FechaOriginal = as.Date(character()),
    Importe = numeric(), Moneda = character(), Etiqueta = character(),
    .tipo = character(), .bloqueada = logical(), .provision = logical(), .acciones = character(),
    .agregado = logical(), ImporteVer = numeric(), stringsAsFactors = FALSE)
  if (is.null(df) || !nrow(df)) return(vacio)
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  col <- function(n, def = "") { v <- df[[n]]; if (is.null(v)) rep(def, nrow(df)) else { v <- as.character(v); v[is.na(v)] <- def; v } }
  ledger    <- col("Ledger")
  empresa   <- col("Empresa")
  moneda    <- col("Moneda")
  documento <- col("Documento")
  source    <- col("source", SAP_B1_ERP_TYPE)
  inv_id    <- col("id")
  prov_id   <- col("provision_id")
  confirmed <- if ("confirmed" %in% names(df)) !is.na(df$confirmed) & as.logical(df$confirmed) else rep(FALSE, nrow(df))
  provision <- source == "provision" & nzchar(prov_id)
  origen <- vapply(source, function(s) switch(s,
    # Both the historical literal "sap" (pre-erp_type records)
    # and today's SAP_B1_ERP_TYPE value map to the same label --
    # never remove either case, they cover different eras of data.
    "sap"                  = "SAP",
    "sap_b1_service_layer" = "SAP",
    "manual"    = tr("tablas.facturas.manual"),
    "provision" = tr("tablas.provision"),
    "SAP"), character(1), USE.NAMES = FALSE)
  etiqueta <- facturas_etiquetas(data.frame(Ledger = ledger, Empresa = empresa, Moneda = moneda, Documento = documento,
                                            `Fecha de contabilización` = .fecha_contab(df), check.names = FALSE),
                                 tags_df, facturas)
  # Already in Agenda de Hoy: the same pending queue the Agenda reads.
  agregado <- rep(FALSE, nrow(df))
  if (!is.null(agenda_df) && nrow(agenda_df) && "status" %in% names(agenda_df)) {
    pend <- agenda_df[!is.na(agenda_df$status) & agenda_df$status == "pending", , drop = FALSE]
    k_ag <- paste(pend$ledger, pend$Empresa, pend$Moneda, pend$Documento, sep = "\u001f")
    agregado <- paste(ledger, empresa, moneda, documento, sep = "\u001f") %in% k_ag
  }
  out <- data.frame(
    id            = facturas_ids(df),
    # A provision shows only its own badge ("Provisión"), as today.
    Tipo          = ifelse(provision, "", ifelse(ledger == "AR", "cobro", "pago")),
    Clase         = ifelse(ledger == "AR", tr("tablas.facturas.cobro"), tr("tablas.facturas.pago")),
    Empresa       = empresa,
    Fecha         = as.Date(df$Fecha),
    Parte         = col("Parte"),
    Referencia    = col("Factura"),
    Documento     = documento,
    Origen        = origen,
    FechaOriginal = if ("FechaOriginal" %in% names(df)) as.Date(df$FechaOriginal) else as.Date(NA),
    # A confirmed ERP invoice stays, locked, in $0 (Luis, 2026-11-04:
    # confirmar siempre cierra); a HopDesk-made one leaves on its own path.
    Importe       = ifelse(confirmed & is_erp_sourced(source), 0, as.numeric(df$Importe)),
    Moneda        = moneda,
    Etiqueta      = etiqueta,
    .tipo         = ifelse(ledger == "AR", "cobro", "pago"),
    .bloqueada    = confirmed,
    .provision    = provision,
    # The ⚡ only for whoever may convert; the pasivos module checks again.
    .acciones     = ifelse(provision & puede_convertir, "provision", ""),
    .agregado     = agregado,
    stringsAsFactors = FALSE
  )
  # What the money column SHOWS (fix-aprox-pantallas): a provision quoted in
  # USD and paid in MXN converted at today's FIX, "≈" (ImporteVer.aprox);
  # the real amount elsewhere. Display only: ids, keys, the Agenda and every
  # action read Importe (tests/test_fix_aprox_pantallas_r.R guards it).
  v <- if (exists("fx_columna_ver", mode = "function"))
    fx_columna_ver(out$Importe, df[["aprox"]], df[["importe_aprox"]])
  else list(ver = out$Importe, aprox = rep("", nrow(out)), aprox_total = "")
  out$ImporteVer <- v$ver; out[["ImporteVer.aprox"]] <- v$aprox; out[["ImporteVer.aprox_total"]] <- v$aprox_total
  # Factory order: by unit (a group of company + date + counterpart inside
  # its currency and type, or a loose row), strongest tag first, then the
  # unit's amount without paid rows; inside a unit, tag then amount.
  peso <- vapply(etiqueta, function(e) if (nzchar(e)) HD_ETIQUETAS[[e]]$peso else 4L, integer(1), USE.NAMES = FALSE)
  unidad <- ifelse(nzchar(empresa), paste(moneda, ledger, empresa, out$Fecha, out$Parte, sep = "\u001f"),
                   paste0("__solo__", seq_len(nrow(out))))
  unidad[unidad %in% names(which(table(unidad) < 2))] <- paste0("__solo__", which(unidad %in% names(which(table(unidad) < 2))))
  libre_imp <- ifelse(confirmed, 0, out$Importe)
  u_peso <- ave(peso, unidad, FUN = min)
  u_suma <- ave(libre_imp, unidad, FUN = sum)
  out[order(u_peso, -u_suma, unidad, peso, -out$Importe), , drop = FALSE]
}

# Fill missing Empresa (D4).
# Rows from old snapshots or manual entries may lack Empresa; without it
# they cannot be staged (pagar_hoy_module filters per-empresa).
#   1. Look it up by Documento + Ledger among the rows that have it
#      (SAP rows always carry Empresa).
#   2. Fall back to empresa_sel when it narrows to exactly one company.
facturas_llenar_empresa <- function(df, shared) {
  if (is.null(df) || !nrow(df)) return(df)
  emp <- as.character(df[["Empresa"]] %||% rep(NA_character_, nrow(df)))
  blank <- !nzchar(emp, keepNA = FALSE)
  if (any(blank)) {
    llave <- paste(df[["Ledger"]], df[["Documento"]])
    conocidas <- tapply(emp[!blank], llave[!blank], `[`, 1)
    emp[blank] <- unname(conocidas[llave[blank]])
    blank <- !nzchar(emp, keepNA = FALSE)
    emp_now <- tryCatch(shared$empresa_sel(), error = function(e) character(0))
    if (any(blank) && length(emp_now) == 1L) emp[blank] <- emp_now[1L]
    emp[is.na(emp)] <- ""
    df[["Empresa"]] <- emp
  }
  df
}

# visibles: optional columns each table shows until the user hides them
# (the lupa shows Documento, as it always did; Vencidos doesn't).
facturas_columnas <- function(visibles = character()) {
  list(
    col_insignia("Tipo", "tablas.facturas.tipo", mapa = list(
      cobro = list(texto = "tablas.facturas.cobro", tono = "info"),
      pago  = list(texto = "tablas.facturas.pago",  tono = "exito"))),
    col_empresa("Empresa", "tablas.facturas.empresa"),
    col_fecha("Fecha", "tablas.facturas.fecha_venc"),
    col_texto("Parte", "tablas.facturas.parte"),
    col_texto("Referencia", "tablas.facturas.referencia"),
    col_texto("Documento", "tablas.facturas.documento", opcional = TRUE, visible = "Documento" %in% visibles, ancho = 80),
    col_texto("Origen", "tablas.facturas.origen", recorte = FALSE, opcional = TRUE, visible = FALSE),
    col_fecha("FechaOriginal", "tablas.facturas.venc_original", opcional = TRUE, visible = FALSE),
    col_dinero("ImporteVer", "tablas.facturas.importe", moneda = "Moneda"),   # Importe as shown (≈)
    col_texto("Moneda", "tablas.facturas.moneda", recorte = FALSE, opcional = TRUE, visible = FALSE),
    col_etiqueta("Etiqueta", "tablas.facturas.etiqueta")
  )
}

# Bar actions: stage to Agenda de Hoy (both confirm: "lo que va en bloque",
# in the words they always had), behind Editar the tags, moving and
# restoring the date, and deleting; and "Ver datos SAP", named as the lupa
# always named it.
facturas_acciones <- function() {
  list(
    list(accion = "agregar_todo", texto = "tablas.accion.agregar_todo", sin_seleccion = TRUE, confirmar = TRUE,
         confirmar_texto = "tablas.facturas.confirmar_agregar"),
    list(accion = "agregar_seleccion", texto = "tablas.accion.agregar_seleccion", confirmar = TRUE,
         confirmar_texto = "tablas.facturas.confirmar_agregar_sel"),
    # Each tag button in its tag's colour (HD_ETIQUETAS). Tagging unmarks
    # the rows when done (Luis: a click after it would add to the old ones);
    # moving, restoring and staging keep them (Dif5).
    list(accion = "etiqueta_a", texto = "tablas.accion.etiqueta_a", modo = "editar", tono = HD_ETIQUETAS$urgent$tono,
         limpiar_tras = TRUE),
    list(accion = "etiqueta_b", texto = "tablas.accion.etiqueta_b", modo = "editar", tono = HD_ETIQUETAS$both$tono,
         limpiar_tras = TRUE),
    list(accion = "etiqueta_c", texto = "tablas.accion.etiqueta_c", modo = "editar", tono = HD_ETIQUETAS$important$tono,
         limpiar_tras = TRUE),
    list(accion = "quitar_etiqueta", texto = "tablas.accion.quitar_etiqueta", modo = "editar", limpiar_tras = TRUE),
    list(accion = "mover", texto = "tablas.accion.mover", modo = "editar", campo = "fecha"),
    list(accion = "restaurar", texto = "tablas.accion.restaurar", modo = "editar"),
    list(accion = "eliminar", texto = "tablas.accion.eliminar", modo = "editar", confirmar = TRUE, peligro = TRUE,
         confirmar_texto = "tablas.facturas.confirmar_eliminar"),
    list(accion = "crudos", texto = "tablas.datos_sap.ver"))
}

# The table's action -> handle_invoice_action(), with the rows by id.
FACTURAS_ACCION <- c(
  agregar_todo = "stage_all", agregar_seleccion = "stage_all",
  etiqueta_a = "tag_urgent", etiqueta_b = "tag_both", etiqueta_c = "tag_important", quitar_etiqueta = "tag_clear",
  mover = "move", restaurar = "restore", eliminar = "delete"
)

# The row payload handle_invoice_action() has always taken (from the old
# venRowPayload() / getCheckedRows()), built from the data by id.
facturas_payload <- function(df, ids) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  filas <- match(ids, df$.id_tabla)
  filas <- filas[!is.na(filas)]
  txt <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
  lapply(filas, function(i) list(
    ledger       = txt(df$Ledger[i]),
    empresa      = txt(df$Empresa[i]),
    moneda       = txt(df$Moneda[i]),
    documento    = txt(df$Documento[i]),
    source       = txt(df$source[i] %||% SAP_B1_ERP_TYPE),
    inv_id       = txt(df$id[i] %||% ""),
    provision_id = txt(df$provision_id[i] %||% ""),
    parte        = txt(df$Parte[i]),
    codigo       = txt(df$Codigo[i] %||% ""),
    importe      = as.numeric(df$Importe[i]),
    fecha        = format(as.Date(df$Fecha[i]), "%d/%m/%Y"),
    tipo         = if (identical(df$Ledger[i], "AR")) "Cobro" else "Pago",
    # The invoice's identity for "confirmar siempre cierra" (its posting
    # date) and whether it's already confirmed: agenda_filas_factura().
    fecha_factura = if ("Fecha de contabilización" %in% names(df))
                      txt(format(as.Date(df[["Fecha de contabilización"]][i]))) else "",
    parcialidad  = if ("parcialidad" %in% names(df)) txt(format(as.Date(df$parcialidad[i]))) else "",
    confirmed    = isTRUE(as.logical(df$confirmed[i]))
  ))
}

# The invoices table, the same for Vencidos and the lupa. `datos` is the
# module's invoices (Ledger, Empresa, Fecha, Parte, Importe, ...); `crudos`
# runs on "Ver datos SAP" with the marked rows (maybe none); `despues`, if
# given, after each action reaches accion_factura (the lupa reloads its month).
facturas_tabla_server <- function(id, tabla, datos, shared, crudos, accion_factura = handle_invoice_action,
                                  vacio = NULL, textos = NULL, periodo = NULL, despues = NULL,
                                  visibles = character()) {
  moduleServer(id, function(input, output, session) {
    puede_convertir <- reactive(isTRUE(tryCatch(
      has_capability(shared$current_user(), "pasivos.convert_to_item"), error = function(e) FALSE)))
    base <- reactive({
      df <- datos()
      if (is.null(df) || !nrow(df)) return(NULL)
      df <- as.data.frame(df, stringsAsFactors = FALSE)
      df
    })
    tabla_df <- reactive({
      df <- base()
      out <- facturas_datos(df, tryCatch(shared$tags_db(), error = function(e) NULL),
                            tryCatch(shared$pagar_hoy_db(), error = function(e) NULL), puede_convertir(),
                            facturas = .facturas_abiertas(shared))
      out
    })
    t <- hd_table_server("t", tabla = tabla, datos = tabla_df, columnas = facturas_columnas(visibles),
                         # The client's base currency's section first (monedas
                         # fase 3, T37); the engine reads `orden` at each payload.
                         secciones = list(list(campo = "Moneda", orden = function()
                           tryCatch(shared$moneda_base_cliente()$moneda, error = function(e) NULL) %||%
                             MONEDA_BASE_OMISION), ".tipo"),
                         grupo = c("Empresa", "Fecha", "Parte"),
                         filtros = list(list(campo = "Clase", titulo = "tablas.facturas.tipo"),
                                        list(campo = "Etiqueta")),
                         acciones_fila = "provision",
                         acciones_barra = facturas_acciones(),
                         # Sending to the Agenda needs can_register_payments:
                         # without it, no Agregar buttons (handle_invoice_action
                         # checks it again).
                         acciones_ocultas = reactive(
                           if (isTRUE(tryCatch(puede(shared$usuario(), "can_register_payments"), error = function(e) FALSE)))
                             character(0) else c("agregar_todo", "agregar_seleccion")),
                         vacio = vacio, textos = textos, periodo = periodo)

    shiny::observeEvent(t$accion(), {
      a <- t$accion()
      df <- base()
      if (is.null(df)) return()
      df$.id_tabla <- facturas_ids(df)   # the table's ids, row by row
      if (identical(a$accion, "provision")) {
        fila <- df[df$.id_tabla %in% a$ids, , drop = FALSE]
        if (nrow(fila) && nzchar(fila$provision_id[1] %||% ""))
          session$sendCustomMessage("hdFacturasConvertir", as.character(fila$provision_id[1]))
        return()
      }
      if (identical(a$accion, "crudos")) { crudos(a$ids, df); return() }
      accion <- FACTURAS_ACCION[a$accion]
      if (is.na(accion)) return()
      payload <- list(action = unname(accion), rows = facturas_payload(df, a$ids), nonce = a$nonce)
      if (identical(a$accion, "mover")) payload$move_to <- a$valor
      accion_factura(payload, shared, session = session)
      if (is.function(despues)) despues()
    })
    t
  })
}

# The ⚡ of a provision opens the pasivos module's convert dialog: the
# server sends "hdFacturasConvertir" (once per page, whichever table shows
# first -- Vencidos, the lupa or the day modal).
facturas_convertir_js <- function() {
  htmltools::singleton(shiny::tags$script(shiny::HTML("
    (function registrar() {
      if (!(window.Shiny && Shiny.addCustomMessageHandler)) { setTimeout(registrar, 20); return; }
      Shiny.addCustomMessageHandler('hdFacturasConvertir', function (id) {
        Shiny.setInputValue('pasivos_convert_request', id, { priority: 'event' });
      });
    })();")))
}

# alto: the table's maximum height (a whole tab: what's left of the window).
facturas_tabla_ui <- function(id, alto = "auto") {
  shiny::tagList(hd_table_ui(shiny::NS(id)("t"), alto = alto), facturas_convertir_js())
}

# T89: the Vencidos bubble (the tab's badge, which the ☰ copies). How many
# invoices went overdue in the user's last `dias` days -- effective date
# from hoy - dias to yesterday -- and are still there (no new date, which
# would move them out of that window, and not confirmed), in the `libros`
# the tier sees. Above 99 it says "99+"; 0 hides it. The window is one
# constant (Luis may still ask for "today" or no bubble).
VENCIDOS_GLOBO_DIAS <- 7L
vencidos_globo <- function(df, hoy, libros = c("AR", "AP"), dias = VENCIDOS_GLOBO_DIAS) {
  n <- 0L
  if (!is.null(df) && is.data.frame(df) && nrow(df) && length(libros)) {
    f <- as.Date(df[["Fecha"]] %||% df[["FechaEff"]])
    confirmado <- if ("confirmed" %in% names(df)) df[["confirmed"]] %in% TRUE else rep(FALSE, nrow(df))
    libro <- if ("Ledger" %in% names(df)) df[["Ledger"]] else rep(NA_character_, nrow(df))
    n <- sum(!is.na(f) & f >= hoy - dias & f < hoy & !confirmado & libro %in% libros)
  }
  list(n = as.integer(n), texto = if (n > 99L) "99+" else as.character(n))
}

# Raw SAP rows behind the overdue invoices (due today or earlier), for
# "Ver datos SAP": all of them, as the lupa shows its whole month.
vencidos_crudos <- function(shared) {
  raw_list <- tryCatch(shared$sap_data(), error = function(e) NULL)
  emp <- tryCatch(shared$empresa_sel(), error = function(e) character(0))
  libro_sap_crudos(raw_list, c("AR", "AP"), emp, hasta = hoy_usuario())   # T131 B4: as the globo
}

# Libro completo (SAP) (Luis, 2026-12-21: «un lugar para ver la antigüedad de
# saldos completa tal como sale de SAP, para auditorías»): every raw row of
# the ledgers the tier sees, with no date filter, in the read-only SAP viewer.
# The global company filter still applies (what the app shows). hasta: due
# that day or earlier only (vencidos_crudos(), «Ver datos SAP»). Pure.
libro_sap_crudos <- function(raw_list, libros, empresas = character(0), hasta = NULL) {
  if (is.null(raw_list)) return(NULL)
  dplyr::bind_rows(lapply(intersect(c("AR", "AP"), libros), function(ldg) {
    r <- raw_list[[ldg]]
    if (is.null(r) || !is.data.frame(r) || !nrow(r)) return(NULL)
    date_col <- if ("Fecha de vencimiento" %in% names(r)) "Fecha de vencimiento"
                else if ("FechaEff" %in% names(r)) "FechaEff" else NULL
    if (!is.null(hasta) && !is.null(date_col)) r <- r[!is.na(r[[date_col]]) & as.Date(r[[date_col]]) <= hasta, , drop = FALSE]
    if (length(empresas) && "Empresa" %in% names(r)) r <- r[r[["Empresa"]] %in% empresas, , drop = FALSE]
    if (nrow(r)) { r[["Ledger"]] <- ldg; r } else NULL
  }))
}

# The modal's line: per ledger, its rows and the SAP snapshot's date and time
# (an auditor needs to know when it is from). info: shared$sap_snapshot_info().
libro_sap_encabezado <- function(datos, info, libros, zona = ZONA_OMISION) {
  n <- table(factor(if (is.data.frame(datos)) datos$Ledger, levels = c("AR", "AP")))
  partes <- vapply(intersect(c("AR", "AP"), libros), function(l) {
    ts <- info[[l]]$ts
    libro <- tr(paste0("tablas.escalera.libro.", tolower(l)))
    filas <- as.integer(n[[l]])   # tr() writes it with its thousands mark
    if (is.null(ts) || !length(ts) || is.na(ts[1])) tr("tablas.libro_sap.libro_sin_foto", libro = libro, n = filas)
    else tr("tablas.libro_sap.libro", libro = libro, n = filas, zona = zona,
            fecha = format(as.POSIXct(ts[1]), "%d/%m/%Y %H:%M", tz = zona))
  }, "")
  paste(c(partes, tr("tablas.libro_sap.solo_lectura")), collapse = " \u00b7 ")
}

# The Excel's name: client, ledgers and the newest snapshot's date.
libro_sap_nombre <- function(cliente, libros, info, zona = ZONA_OMISION) {
  ts <- unlist(lapply(intersect(c("AR", "AP"), libros), function(l) { x <- info[[l]]$ts; if (length(x)) as.numeric(as.POSIXct(x[1])) }))
  ts <- ts[!is.na(ts)]
  fecha <- if (length(ts)) format(as.POSIXct(max(ts), origin = "1970-01-01"), "%Y-%m-%d_%H%M", tz = zona) else format(hoy_en(zona))
  paste(c(cliente[nzchar(cliente %||% "")], tr("tablas.libro_sap.archivo"), paste(intersect(c("AR", "AP"), libros), collapse = "-"), fecha),
        collapse = "_")
}

# ── UI ────────────────────────────────────────────────────────────────────────

vencidosUI <- function(id) {
  ns <- NS(id)
  boton <- function(clave, ayuda = NULL) shiny::tags$span(tr(clave), title = if (!is.null(ayuda)) tr(ayuda))
  tagList(
    # T154: Facturas (the invoices table) or Escalera (the maturity ladder
    # by counterparty, R/escalera_vencimientos.R). The ladder's IC block is
    # the global filter's (Sin IC / Con IC / Solo IC): one control.
    div(class = "vencidos-barra d-flex flex-wrap gap-2 align-items-center px-3 pt-2",
      shinyWidgets::radioGroupButtons(ns("vista"), label = NULL, choiceValues = c("facturas", "escalera"),
        choiceNames = list(boton("tablas.escalera.vista.facturas"),
                           boton("tablas.escalera.vista.escalera", "tablas.escalera.vista.escalera_ayuda")),
        selected = "facturas", size = "sm", status = "outline-secondary"),
      shiny::actionButton(ns("libro_sap"), tr("tablas.libro_sap.boton"), icon = shiny::icon("book"),
                          class = "btn-sm btn-outline-secondary ms-auto", title = tr("tablas.libro_sap.ayuda"))),
    # The table is the whole tab: it fills what's left of the window below
    # it, footer included (alto = "ventana").
    shiny::conditionalPanel("input.vista != 'escalera'", ns = ns,
      div(class = "vencidos-wrap px-3 pt-1 pb-3", facturas_tabla_ui(ns("tabla"), alto = "ventana"))),
    # The ladder's notes go above it: the table fills the window down to its
    # bottom, so anything below it would be out of sight.
    shiny::conditionalPanel("input.vista == 'escalera'", ns = ns,
      div(class = "vencidos-wrap px-3 pt-1 pb-3",
          shiny::uiOutput(ns("escalera_pie")),
          hd_table_ui(ns("escalera"), alto = "ventana"))),
    # The tab's badge (count of open overdue invoices).
    tags$script(HTML("
      $(document).on('shiny:connected', function () {
        Shiny.addCustomMessageHandler('vencidosBadge', function (msg) {
          var el = document.getElementById('ven_tab_badge');
          if (!el) return;
          if (msg.count > 0) { el.textContent = msg.texto || msg.count; el.style.display = ''; }
          else el.style.display = 'none';
        });
      });"))
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

# accion_factura: what runs an edit or stage action; handle_invoice_action()
# in the app, a recorder in the tests (no S3).
vencidosServer <- function(id, shared, accion_factura = handle_invoice_action) {
  moduleServer(id, function(input, output, session) {

    # ── Build overdue data ─────────────────────────────────────────────────
    vencidos_df <- reactive({
      # Consume the same df_combined() the calendar uses — empresa filter,
      # papelera, confirmed marks, and provisions are already applied there.
      ic_reg     <- shared$interco_v2()
      tags       <- shared$tags_db()
      ic_mode_ar <- tryCatch(shared$ic_mode[["AR"]](), error = function(e) "exclude")
      ic_mode_ap <- tryCatch(shared$ic_mode[["AP"]](), error = function(e) "exclude")
      today      <- hoy_usuario()   # T131 B4

      build_one <- function(ledger_name, ic_mode_val = "exclude") {
        df <- tryCatch(
          if (ledger_name == "AR") shared$df_combined_AR() else shared$df_combined_AP(),
          error = function(e) NULL
        )
        if (is.null(df) || !nrow(df)) return(NULL)
        # ── IC filter: the one rule every screen uses (apply_ic_filter) ────
        codes    <- build_ic_fullcodes(ic_reg, ledger_name)
        ic_rfcs  <- unique(toupper(trimws(unname(ic_reg$rfcs %||% character()))))
        ic_rfcs  <- ic_rfcs[nzchar(ic_rfcs)]
        code_col <- if (ledger_name == "AR") "Código de cliente" else "Código de proveedor"
        df <- apply_ic_filter(df, mode = ic_mode_val, code_col = code_col, ic_codes = codes, ic_rfcs = ic_rfcs,
                              cmap = shared$company_map(), empresas = ic_empresas_de(shared))
        # T90: no second, name-only layer here any more. apply_ic_filter()
        # adds the companies' identity (T47) to the registry for every
        # screen, so Vencidos, the Calendar and Panorama call the same
        # invoices IC; and a third party's RFC is no longer overruled by a
        # name that happens to match a short name.
        if (is.null(df) || !nrow(df)) return(NULL)

        # Date filter: due today or overdue
        df <- df[!is.na(df[["FechaEff"]]) & as.Date(df[["FechaEff"]]) <= today, , drop = FALSE]
        if (!nrow(df)) return(NULL)

        df[["Ledger"]]        <- ledger_name
        df[["Tipo"]]          <- if (ledger_name == "AR") "Cobro" else "Pago"
        df[["Importe"]]       <- abs(tidyr::replace_na(df[["Saldo vencido"]], 0))
        df[["Fecha"]]         <- as.Date(df[["FechaEff"]])
        df[["FechaOriginal"]] <- if ("FechaVenc_Original" %in% names(df))
          as.Date(df[["FechaVenc_Original"]]) else as.Date(NA)
        df
      }

      ar <- tryCatch(build_one("AR", ic_mode_ar), error = function(e) { message("[VEN] AR error: ", e$message); NULL })
      ap <- tryCatch(build_one("AP", ic_mode_ap), error = function(e) { message("[VEN] AP error: ", e$message); NULL })
      # Papelera, empresa, and confirmed filters already applied in df_combined().
      dplyr::bind_rows(ar, ap)
    })

    # ── Badge ──────────────────────────────────────────────────────────────
    # Count only unconfirmed rows — confirmed SAP ghosts are shown but not
    # counted. Reuses the `confirmed` column df_combined() (ledger_module.R)
    # already computes from every confirmation source (bancos_confirmados,
    # pagar_hoy_db, legacy conciliacion, papelera), with proper
    # toupper(trimws(...)) normalization on Empresa+Documento+Moneda — do NOT
    # re-derive confirmed status here. This used to reimplement its own
    # independent (and weaker — no case/whitespace normalization, and the
    # bancos_confirmados key was missing Moneda entirely) version, which could
    # silently drift from what the calendar itself shows.
    # T89: not every open overdue invoice any more (2,393 at Networks: years
    # of book, never something to act on in a day) but what went overdue in
    # the user's last VENCIDOS_GLOBO_DIAS days and still has no new date nor
    # a confirmation, only of the ledgers the tier sees (vencidos_globo()).
    observe({
      tier <- if (is.function(shared$tier_efectivo)) tryCatch(shared$tier_efectivo(), error = function(e) NA_character_)
              else NULL   # a test app without tiers: both ledgers
      libros <- if (is.null(tier)) c("AR", "AP") else Filter(function(l) nivel_ve_libro(tier, l), c("AR", "AP"))
      g <- vencidos_globo(vencidos_df(), hoy_usuario(session), libros)
      session$sendCustomMessage("vencidosBadge", list(count = g$n, texto = g$texto))
    })

    # ── The table's data ───────────────────────────────────────────────────
    datos <- reactive(facturas_llenar_empresa(vencidos_df(), shared))

    ver_sap <- datos_sap_visor()

    # ── Libro completo (SAP) ───────────────────────────────────────────────
    libros_visibles <- function() {
      tier <- if (is.function(shared$tier_efectivo)) tryCatch(shared$tier_efectivo(), error = function(e) NA_character_)
      if (is.null(tier)) c("AR", "AP") else Filter(function(l) nivel_ve_libro(tier, l), c("AR", "AP"))
    }
    zona <- function() tryCatch(zona_navegador(session), error = function(e) ZONA_OMISION)
    info_sap <- function() tryCatch(shiny::isolate(shared$sap_snapshot_info()), error = function(e) NULL)
    ver_libro <- datos_sap_visor("libro_sap_t", nombre_excel = function()
      libro_sap_nombre(tryCatch(shiny::isolate(shared$effective_client_id()), error = function(e) ""),
                       libros_visibles(), info_sap(), zona()))
    observeEvent(input$libro_sap, {
      libros <- libros_visibles()
      emp <- tryCatch(shared$empresa_sel(), error = function(e) character(0))
      d <- libro_sap_crudos(tryCatch(shared$sap_data(), error = function(e) NULL), libros, emp)
      ver_libro(d, titulo = tr("tablas.libro_sap.boton"),
                encabezado = tags$small(class = "text-muted", libro_sap_encabezado(d, info_sap(), libros, zona())))
    })

    facturas_tabla_server(
      "tabla", tabla = "vencidos", datos = datos, shared = shared,
      crudos = function(ids, df) ver_sap(vencidos_crudos(shared)),
      accion_factura = accion_factura,
      vacio  = list(texto = "tablas.vencidos.vacio", tono = "exito"),
      # The counter, like the tab's badge, leaves paid rows out.
      textos = list(contador = "tablas.contador.vencidas", sin_bloqueadas = TRUE))

    # ── Escalera (T154) ────────────────────────────────────────────────────
    # The ledgers the user sees (nivel_ve_libro): without CxC, neither its
    # ladder nor the Neto row.
    esc_libros <- reactive({
      tier <- if (is.function(shared$tier_efectivo)) tryCatch(shared$tier_efectivo(), error = function(e) NA_character_)
              else NULL   # a test app without tiers: both ledgers
      if (is.null(tier)) c("AR", "AP") else Filter(function(l) nivel_ve_libro(tier, l), c("AR", "AP"))
    })
    # Every open, unconfirmed invoice of those ledgers (any date: the ladder
    # goes forward too), from the same df_combined() as the table above, with
    # what the invoices table needs and whether it is a third party's
    # (apply_ic_filter(mode = "exclude"), the rule every screen uses).
    esc_base <- reactive({
      ic_reg <- shared$interco_v2()
      partes <- lapply(esc_libros(), function(l) {
        df <- tryCatch(if (l == "AR") shared$df_combined_AR() else shared$df_combined_AP(), error = function(e) NULL)
        if (is.null(df) || !nrow(df)) return(NULL)
        df <- as.data.frame(df, stringsAsFactors = FALSE)
        conf <- if ("confirmed" %in% names(df)) !is.na(df$confirmed) & as.logical(df$confirmed) else rep(FALSE, nrow(df))
        df <- df[!conf, , drop = FALSE]
        if (!nrow(df)) return(NULL)
        df[["Ledger"]]        <- l
        df[["Tipo"]]          <- if (l == "AR") "Cobro" else "Pago"
        df[["Importe"]]       <- abs(tidyr::replace_na(as.numeric(df[["Saldo vencido"]]), 0))
        df[["Fecha"]]         <- as.Date(df[["FechaEff"]])
        df[["FechaOriginal"]] <- if ("FechaVenc_Original" %in% names(df)) as.Date(df[["FechaVenc_Original"]]) else as.Date(NA)
        df[[".fid"]]          <- paste(l, seq_len(nrow(df)), facturas_ids(df), sep = "|")
        codes    <- build_ic_fullcodes(ic_reg, l)
        ic_rfcs  <- unique(toupper(trimws(unname(ic_reg$rfcs %||% character()))))
        ic_rfcs  <- ic_rfcs[nzchar(ic_rfcs)]
        ter <- apply_ic_filter(df, mode = "exclude", code_col = if (l == "AR") "Código de cliente" else "Código de proveedor",
                               ic_codes = codes, ic_rfcs = ic_rfcs, cmap = shared$company_map(),
                               empresas = ic_empresas_de(shared))
        df[[".tercero"]] <- df[[".fid"]] %in% ter[[".fid"]]
        df
      })
      escalera_marcar(dplyr::bind_rows(partes), hoy_usuario(session))
    })
    # Each ledger's block from the global IC filter (shared$ic_mode, the
    # same one the invoices table follows); Grupo stays "not a third party"
    # (escalera_bloque()), never apply_ic_filter(mode = "only").
    esc_bloque <- reactive({
      b <- esc_base()
      if (is.null(b) || !nrow(b)) return(b)
      partes <- lapply(unique(b$Ledger), function(l) {
        modo <- tryCatch(shared$ic_mode[[l]](), error = function(e) "exclude")
        bl <- b[b$Ledger == l, , drop = FALSE]
        escalera_bloque(bl, bl$.fid[bl$.tercero], escalera_bloque_de_ic(modo))
      })
      dplyr::bind_rows(partes)
    })
    esc_tabla <- reactive(escalera_tabla(esc_bloque(), hoy_usuario(session), esc_libros()))
    t_esc <- hd_table_server("escalera", tabla = "escalera_vencimientos", datos = reactive(esc_tabla()$datos),
      columnas = reactive({
        cols <- esc_tabla()$columnas
        c(list(col_texto("Contraparte", "tablas.escalera.col.contraparte", fija = TRUE)),
          lapply(seq_len(nrow(cols)), function(j)
            col_dinero(cols$clave[j], cols$titulo[j], moneda = "Moneda", formato = "compacto", cero = "vacio",
                       accion = TRUE)),
          list(col_dinero("Total", "tablas.escalera.col.total", moneda = "Moneda", formato = "compacto", cero = "vacio")))
      }),
      piezas = c("sumas_columnas", "filas_resumen", "dinero_compacto", "accion_celda", "expandir"),
      accion_celda = list(clic = "ver_facturas"),
      # One block per currency (never added up), the base first; CxC and CxP
      # each a group with its sum, then the currency's Neto.
      secciones = list(list(campo = "Moneda", orden = function()
        tryCatch(shared$moneda_base_cliente()$moneda, error = function(e) NULL) %||% MONEDA_BASE_OMISION)),
      grupo = c("Moneda", "Tipo"),
      vacio = "tablas.escalera.vacio")

    # A click on a cell: its invoices, in the invoices table, in a modal.
    esc_sel <- reactiveVal(NULL)
    observeEvent(t_esc$accion(), {
      a <- t_esc$accion()
      if (!identical(a$accion, "ver_facturas") || is.null(a$celda)) return()
      f <- escalera_facturas_celda(esc_bloque(), a$celda)
      if (is.null(f) || !nrow(f)) return()
      esc_sel(f)
      p <- strsplit(a$celda, "||", fixed = TRUE)[[1]]
      cols <- esc_tabla()$columnas
      showModal(hd_modal(
        titulo = tr("tablas.escalera.modal_titulo", parte = sub("^[^|]*\\|[^|]*\\|", "", p[1]),
                    columna = cols$titulo[match(p[2], cols$clave)] %||% ""),
        facturas_tabla_ui(session$ns("esc_facturas"), alto = "auto")))
    })
    facturas_tabla_server(
      "esc_facturas", tabla = "escalera_facturas", shared = shared,
      datos = reactive({ d <- esc_sel(); req(!is.null(d)); facturas_llenar_empresa(d, shared) }),
      crudos = function(ids, df) ver_sap(vencidos_crudos(shared)),
      accion_factura = accion_factura,
      vacio = list(texto = "tablas.escalera.vacio", tono = "exito"))

    # What the numbers are: SAP's cut-off per ledger, since when they age,
    # and that HopDesk's new dates win.
    output$escalera_pie <- renderUI({
      corte <- escalera_corte(tryCatch(shared$sap_snapshot_info(), error = function(e) NULL), esc_libros(),
                              zona = tryCatch(zona_navegador(session), error = function(e) ZONA_OMISION))
      div(class = "text-muted small mb-1",
          paste(c(corte, tr("tablas.escalera.pie.antiguedad"), tr("tablas.escalera.pie.reprogramado")),
                collapse = " \u00b7 "))
    })
  })
}
