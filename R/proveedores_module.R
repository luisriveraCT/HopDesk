# =============================================================================
# R/proveedores_module.R
# Full Proveedores management module.
# Tabs: Catálogo activo | Importar Excel | Inactivos
# =============================================================================

# ── UI ────────────────────────────────────────────────────────────────────────
proveedoresUI <- function(id) {
  ns <- NS(id)
  # T147: the controls that write are born hidden (prov-escritura-pendiente
  # on the root) and the server shows them only when puede() says so. If the
  # server never answers -- ui_pintada lost, a JS error earlier in the page --
  # whoever may not write sees nothing that writes (it failed open: the
  # fixture showed ＋ Nuevo proveedor, Importar Excel and the bar).
  div(id = ns("prov_raiz"), class = "prov-escritura-pendiente",
    tags$style(HTML("
      .prov-conflict-card { border:1px solid var(--hd-borde); border-radius:8px; padding:16px; margin-bottom:12px; }
      /* Until the server says can_manage_proveedores: no ＋ Nuevo proveedor, no
         Importar Excel (tab and pane), no catalog bar (Inactivar selección). */
      .prov-escritura-pendiente .prov-escribe,
      .prov-escritura-pendiente .nav-link[data-value=\"importar\"],
      .prov-escritura-pendiente .tab-pane[data-value=\"importar\"],
      .prov-escritura-pendiente .prov-catalogo .hdt-acciones { display: none !important; }
    ")),
    # Each time this UI is drawn anew (Ajustes reopened, or back from another
    # section) the server drops an upload left from before: its review was
    # in the old DOM, and the same file chosen again changed nothing (T09b);
    # and it shows the controls that write again (T147). Drawn with the page,
    # before Shiny connects, setInputValue does not exist yet: it goes on
    # shiny:connected instead (T147: the static fixture never sent it).
    tags$script(HTML(sprintf(
      "(function () {
         var enviar = function () { Shiny.setInputValue('%s', Math.random(), {priority: 'event'}); };
         if (window.Shiny && Shiny.setInputValue && Shiny.shinyapp && Shiny.shinyapp.isConnected()) enviar();
         else $(document).one('shiny:connected', enviar);
       })();",
      ns("ui_pintada")))),
    tabsetPanel(id = ns("prov_tabs"),
      tabPanel(tr("tablas.proveedores.ui.tab_catalogo"), value = "catalogo",  .prov_catalogo_tab(ns)),
      tabPanel(tr("tablas.proveedores.ui.tab_importar"), value = "importar",  .prov_importar_tab(ns)),
      tabPanel(tr("tablas.proveedores.ui.tab_inactivos"), value = "inactivos", .prov_inactivos_tab(ns))
    )
  )
}

# ── Tab UIs ───────────────────────────────────────────────────────────────────

.prov_catalogo_tab <- function(ns) {
  div(class = "p-3 prov-catalogo", id = ns("catalogo_wrap"),
    # Search, filters, selection and "Inactivar selección" are the table's own.
    div(class = "d-flex align-items-center gap-2 mb-2",
      actionButton(ns("cat_new"), tagList(icon("plus"), " ", tr("tablas.proveedores.ui.nuevo")),
                   class = "btn btn-sm btn-outline-primary prov-escribe")
    ),
    hd_table_ui(ns("catalogo"), alto = "auto")
  )
}

.prov_importar_tab <- function(ns) {
  div(class = "p-2 prov-importar",
    # Stage 1 — Upload
    # During a review (.hd-importando) it folds into one line: the same
    # controls, without their labels and help (T09).
    div(id = ns("stage1_panel"), class = "prov-eleccion",
      tags$h6(class = "fw-semibold prov-solo-eleccion", tagList(icon("upload"), " ", tr("tablas.proveedores.ui.importar_titulo"))),
      div(class = "row g-3 align-items-end",
        div(class = "col-md-5 prov-archivo",
          fileInput(ns("excel_file"), tr("tablas.proveedores.ui.archivo"),
                    accept = c(".xlsx", ".xls"), width = "100%")
        ),
        div(class = "col-md-3",
          tags$label(tr("tablas.proveedores.ui.empresa"), class = "form-label small fw-semibold mb-1"),
          selectInput(ns("excel_empresa"), NULL,
                      # The session's companies are added by the observe() in proveedoresServer.
                      choices = stats::setNames("TODOS", tr("tablas.proveedores.ui.todas_empresas")),
                      selected = "TODOS",
                      width = "100%")
        ),
        div(class = "col-md-2",
          tags$label(tr("tablas.proveedores.ui.tipo"), class = "form-label small fw-semibold mb-1"),
          shinyWidgets::radioGroupButtons(
            ns("excel_tipo"), NULL,
            choices = stats::setNames(c("activos", "inactivos"), c(tr("tablas.proveedores.ui.activos"), tr("tablas.proveedores.ui.inactivos"))),
            selected = "activos", size = "sm", status = "outline-primary"
          )
        ),
        # Shown once a file without a Moneda column is read: the currency of
        # its new providers (never guessed from the account).
        shinyjs::hidden(div(id = ns("excel_moneda_wrap"), class = "col-md-2",
          tags$label(tr("tablas.proveedores.importar.moneda_archivo"), class = "form-label small fw-semibold mb-1"),
          # The whole catalog, the base and the providers' currencies first (T36).
          selectInput(ns("excel_moneda"), NULL, choices = character(0), width = "100%")
        ))
      ),
      # Shown once a file with a "Fecha de Registro" column is read (BanBajío's
      # export): only the accounts registered since that date are classified.
      shinyjs::hidden(div(id = ns("excel_desde_wrap"), class = "d-flex align-items-center gap-2 mb-2",
        checkboxInput(ns("excel_desde_on"), tr("tablas.proveedores.importar.desde"), value = FALSE),
        div(class = "prov-desde-fecha", style = "width: 160px;", dateInput(ns("excel_desde"), NULL, value = hoy_usuario(), language = "es")),
        tags$span(class = "small text-muted prov-solo-eleccion", tr("tablas.proveedores.importar.desde_ayuda"))
      )),
      # The template and the format help only matter to choose a file: they
      # step aside while an Excel is in review (.hd-importando, T09).
      div(class = "mb-2 prov-solo-eleccion",
        downloadButton(ns("descargar_plantilla"), tr("tablas.proveedores.importar.plantilla"),
                       class = "btn btn-sm btn-outline-secondary"),
        tags$span(class = "small text-muted ms-2", tr("tablas.proveedores.importar.plantilla_ayuda"))
      ),
      # Collapsed help panel
      div(class = "prov-solo-eleccion", shinyWidgets::panel(
        heading = tagList(icon("circle-question"), " ", tr("tablas.proveedores.ui.formato.titulo")),
        status  = "default",
        tags$p(class = "small text-muted mb-2",
          tags$strong(tr("tablas.proveedores.ui.formato.a")), " ",
          tr("tablas.proveedores.ui.formato.a_texto")
        ),
        tags$p(class = "small text-muted mb-2",
          tags$strong(tr("tablas.proveedores.ui.formato.b")), " ",
          tr("tablas.proveedores.ui.formato.b_texto")
        ),
        tags$table(class = "table table-sm table-bordered small mb-0",
          tags$thead(tags$tr(
            tags$th("Columna"), tags$th("Contenido"), tags$th("Notas")
          )),
          tags$tbody(
            tags$tr(tags$td("A"), tags$td("Nombre del proveedor"),   tags$td("Máx. 40 caracteres")),
            tags$tr(tags$td("B"), tags$td("Alias corto"),             tags$td("Máx. 15 caracteres")),
            tags$tr(tags$td("C"), tags$td("Banco"),                   tags$td("Ej: 012-BBVA BANCOMER")),
            tags$tr(tags$td("D"), tags$td("Tipo de cuenta"),          tags$td("40 = CLABE, 1 = cuenta BanBajío")),
            tags$tr(tags$td("E"), tags$td("No. de cuenta / CLABE"),   tags$td("18 dígitos (o 12 para cuentas BanBajío)")),
            tags$tr(tags$td("F"), tags$td("RFC"),                     tags$td("Opcional")),
            tags$tr(tags$td("G"), tags$td("Correo electrónico"),      tags$td("Separados por coma si son varios")),
            tags$tr(tags$td("H"), tags$td("Moneda"),                  tags$td("Opcional: Pesos / Dólar"))
          )
        )
      ))
    ),

    # Stage 2/3 — Review table (shown after parse). Static, not in a
    # renderUI: the table keeps its chip, sort and scroll while rows change.
    shinyjs::hidden(div(id = ns("revision_wrap"),
      # One line on top: the summary, the columns read (on a click) and,
      # since the review opens on what changes, the rest one click away.
      div(class = "prov-mapeo",
        uiOutput(ns("revision_mapeo")),
        actionLink(ns("revision_ver_todo"), "")),
      # The window's height (T09): the review fills down to the bottom.
      hd_table_ui(ns("revision"), alto = "ventana")
    )),

    # Stage 4 — Conflict resolution
    uiOutput(ns("stage4_ui")),

    # Stage 5 — Final summary + commit
    uiOutput(ns("stage5_ui"))
  )
}

.prov_inactivos_tab <- function(ns) {
  div(class = "p-3", hd_table_ui(ns("inactivos"), alto = "auto"))
}

# ── Server ────────────────────────────────────────────────────────────────────
# CM49: a vendor's currency as the catalog's ISO code. Vendors saved before
# 9baa492 (2026-11-17) hold the form's old words, "Pesos"/"Dólares": the
# table showed them raw and its currency filter split them from MXN/USD.
# ppl_moneda_palabra() reads the bank words (Pesos, Dólares, DLLS, M.N.)
# the PPL already reads; anything else goes through moneda_normalizar()
# (MXP/MXV -> MXN). Empty stays empty. Display only: nothing is rewritten.
.prov_moneda_mostrar <- function(x) {
  x <- as.character(x)
  vacia <- is.na(x) | !nzchar(trimws(x))
  palabra <- ppl_moneda_palabra(x)
  out <- ifelse(is.na(palabra), moneda_normalizar(x), palabra)
  out[vacia] <- ""
  out
}

# T142: whether a vendor can be paid by the BanBajío file, asked with the
# Agenda's own rules (ppl_cuenta_pagable() and ppl_banco_en_catalogo(),
# R/ppl_generator.R) on the account the Agenda reads, `clabe`:
#   incompleto     no name, or no account (empty, or all zeros: the file's own
#                  "sin cuenta" line, which ppl_cuenta_pagable() lets through)
#   falta_clabe    not BanBajío and not a CLABE of 18 digits (a card, another
#                  bank's account): the Agenda keeps it out of every file (EJD3)
#   banco_fuera    a CLABE whose bank is not in BanBajío's catalog (T94)
#   revisar_clabe  18 digits whose check digit doesn't hold: the Agenda lets
#                  it through and SPEI refuses it -- a warning, not a block
#   listo          everything else
# BanBajío is decided by bank or medio, never by tipo_cuenta, as the Agenda
# does. Computed for the tables, never stored.
.prov_estado_pago <- function(nombre, cuenta, banco, moneda) {
  cl  <- gsub("[[:space:]]", "", as.character(cuenta))
  cl[is.na(cl)] <- ""
  b   <- dplyr::coalesce(trimws(as.character(banco)), "")
  mon <- .prov_moneda_mostrar(moneda)
  medio <- ppl_medio_pago(mon, b, cl)   # the account too (T146): another bank's CLABE is never BanBajío
  sin_nombre <- is.na(nombre) | !nzchar(trimws(as.character(nombre)))
  bajio <- ppl_es_bajio(b, medio, cl)
  dplyr::case_when(
    sin_nombre | !nzchar(cl) | grepl("^0+$", cl)       ~ "incompleto",
    !ppl_cuenta_pagable(cl, b, medio)                   ~ "falta_clabe",
    !ppl_banco_en_catalogo(cl, b, mon)                  ~ "banco_fuera",
    !bajio & !prov_clabe_valida(cl)                     ~ "revisar_clabe",
    TRUE                                                ~ "listo")
}

# The tables' badge for .prov_estado_pago() (catalog, Inactivos).
PROV_ESTADO_PAGO <- list(
  listo         = list(texto = "tablas.proveedores.pago.listo",         tono = "exito"),
  revisar_clabe = list(texto = "tablas.proveedores.pago.revisar_clabe", tono = "aviso"),
  falta_clabe   = list(texto = "tablas.proveedores.pago.falta_clabe",   tono = "peligro"),
  banco_fuera   = list(texto = "tablas.proveedores.pago.banco_fuera",   tono = "peligro"),
  incompleto    = list(texto = "tablas.proveedores.incompleto",         tono = "neutro"))

# A bank key with who it is, "012 · BBVA"; anything else as stored.
.prov_banco_mostrar <- function(b) {
  b <- as.character(b)
  clave <- !is.na(b) & grepl("^[0-9]{3}$", b)
  b[clave] <- paste0(b[clave], " · ", prov_banco_nombre(b[clave]))
  b
}

# ── The payment form (T142 F2) ───────────────────────────────────────────────
# The account as typed, cleaned as the import cleans it: no spaces of any
# kind, no hyphens. "" when empty.
.prov_cuenta_limpia <- function(x) {
  v <- prov_limpiar_campo("no_cuenta", x)
  ifelse(is.na(v), "", v)
}

# The form's three kinds of account: "clabe" (another bank, 18 digits),
# "bb" (a BanBajío account) and "otra" (a card, an account with no CLABE).
# Where a stored vendor starts: BanBajío by its bank, as the Agenda decides;
# 18 digits or nothing yet, CLABE; anything else, otra.
.prov_tipo_inicial <- function(cuenta, banco) {
  cl <- .prov_cuenta_limpia(cuenta)
  b  <- dplyr::coalesce(trimws(as.character(banco)), "")
  # "BanBajío" with its accent is BanBajío (T146, ppl_banco_bajio); a bank
  # that says BAJIO over another bank's CLABE is not: it opens as CLABE.
  if (ppl_es_bajio(b, "", cl)) return("bb")
  if (!nzchar(cl) || grepl("^[0-9]{18}$", cl)) return("clabe")
  "otra"
}

# The bank key of the form's selector value ("BBVA Bancomer|012" -> "012").
.prov_banco_de_opcion <- function(x) {
  x <- trimws(x %||% "")
  if (grepl("\\|", x)) tail(strsplit(x, "|", fixed = TRUE)[[1]], 1L) else x
}

# What a vendor's payment saves, from the form's choices: the one place for
# the fields the Agenda and the PPL read (clabe, banco, medio_pago), the
# import's words for tipo_cuenta, the legacy copies (banco_destino) and the
# payment state. tipo: "clabe" | "bb" | "otra"; banco_otra: the selector's
# key, used only for "otra" (a CLABE says its bank; BanBajío is 030).
prov_fila_pago <- function(tipo, cuenta, banco_otra, moneda, nombre) {
  cl <- .prov_cuenta_limpia(cuenta)
  banco <- switch(tipo,
    clabe = if (grepl("^[0-9]{3}", cl)) substr(cl, 1L, 3L) else "",
    bb    = "030",
    trimws(banco_otra %||% ""))
  tipo_cuenta <- switch(tipo,
    clabe = "CLABE",
    bb    = "Cuenta BB",
    if (grepl("^[0-9]{16}$", cl)) "Tarjeta de Débito" else "Otra")
  list(no_cuenta = cl, clabe = cl, banco = banco, banco_destino = banco,
       medio_pago = ppl_medio_pago(.prov_moneda_mostrar(moneda), banco, cl), tipo_cuenta = tipo_cuenta,
       status = .prov_estado_pago(nombre, cl, banco, moneda))
}

# The line under the account while it is typed: list(tono = "ok" | "aviso" |
# "error" | "info", clave, datos (for tr()), sugerida = an account to offer
# with one click, or NA). NULL when nothing is typed. The rule is R's, in one
# place: no copy of it in JS.
.prov_cuenta_aviso <- function(tipo, cuenta, moneda) {
  cl <- .prov_cuenta_limpia(cuenta)
  if (!nzchar(cl)) return(NULL)
  # Dotted formals: a datum named like them (tr() has "clave") would land there.
  r <- function(.tono, .clave, ..., sugerida = NA_character_)
    list(tono = .tono, clave = paste0("tablas.proveedores.form.cuenta.", .clave), datos = list(...), sugerida = sugerida)
  n <- nchar(cl)
  # A valid CLABE typed as "Tarjeta u otra": say so, the file could pay it.
  if (tipo == "otra") return(if (grepl("^[0-9]{18}$", cl) && prov_clabe_valida(cl)) r("aviso", "otra_es_clabe") else r("info", "otra"))
  if (!grepl("^[0-9]+$", cl)) return(r("error", "solo_digitos"))
  if (tipo == "bb") {
    if (n == 12L) return(r("ok", "bb_ok"))
    if (n %in% 10:11) return(r("aviso", "bb_corta", n = n, sugerida = prov_cuenta_bb12(cl, TRUE)))
    return(r("aviso", "bb_largo", n = n))
  }
  if (n > 18L) return(r("error", "sobran", n = n))
  if (n < 18L) {
    con_ceros <- paste0(strrep("0", 18L - n), cl)
    if (n >= 16L && prov_clabe_valida(con_ceros)) return(r("aviso", "faltan_cero", n = n, sugerida = con_ceros))
    return(r("aviso", "faltan", n = n))
  }
  clave <- substr(cl, 1L, 3L)
  if (!ppl_banco_en_catalogo(cl, clave, .prov_moneda_mostrar(moneda)))
    return(r("error", "banco_fuera", codigo = clave))
  if (!prov_clabe_valida(cl)) return(r("aviso", "dv", banco = .prov_banco_mostrar(clave)))
  r("ok", "clabe_ok", banco = .prov_banco_mostrar(clave))
}

# How the file will pay it, in words (never the code): SPEI, SPID or a
# BanBajío transfer, by ppl_medio_pago() -- the same rule the save uses.
.prov_medio_texto <- function(moneda, banco, cuenta = NULL) {
  m <- ppl_medio_pago(.prov_moneda_mostrar(moneda), banco, cuenta)
  tr(paste0("tablas.proveedores.form.medio.", tolower(m)))
}

# The vendor that already has this account, other than `excluir_id`, in the
# active list or the inactive one: list(nombre, lista) or NULL. Compared as
# the import compares (prov_cuenta_existente(), a BanBajío account at its 12
# digits), so the same account with and without its leading 0 is one.
.prov_cuenta_duena <- function(cuenta, banco, activos, inactivos, excluir_id = NULL) {
  cl <- .prov_cuenta_limpia(cuenta)
  if (!nzchar(cl) || grepl("^0+$", cl)) return(NULL)
  llave <- prov_cuenta_bb12(cl, ppl_es_bajio(banco %||% "", "", cl))
  for (lista in c("activos", "inactivos")) {
    df <- if (lista == "activos") activos else inactivos
    if (is.null(df) || !nrow(df)) next
    b  <- if ("banco" %in% names(df)) dplyr::coalesce(as.character(df$banco), "") else rep("", nrow(df))
    cu <- prov_cuenta_existente(df)
    ll <- prov_cuenta_bb12(cu, ppl_es_bajio(b, "", cu))
    otro <- !is.na(ll) & ll == llave & !(as.character(df$id) %in% (excluir_id %||% character(0)))
    if (any(otro)) return(list(nombre = as.character(df$nombre[which(otro)[1]]), lista = lista))
  }
  NULL
}

proveedoresServer <- function(id, shared) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    observe({
      cmap <- shared$company_map()
      updateSelectInput(session, "excel_empresa",
                        choices = c(stats::setNames("TODOS", tr("tablas.proveedores.ui.todas_empresas")),
                                    setNames(names(cmap), unname(cmap))))
    })

    # ── Currency (T36) ─────────────────────────────────────────────────────
    # The selectors offer the whole catalog: the base first, then the
    # currencies the providers already use (a stored "Dólares" counts as USD).
    leer_base <- function() tryCatch(shared$moneda_base_cliente()$moneda, error = function(e) NULL) %||%
      MONEDA_BASE_OMISION
    monedas_de_provs <- function(base) {
      lee <- function(f) tryCatch(if (is.function(f)) as.character(f()$moneda), error = function(e) NULL)
      m <- c(lee(shared$proveedores_db), lee(shared$proveedores_inactivos_db))
      monedas_en_datos(if (length(m)) ppl_moneda_cuenta(m, base), base)
    }
    # For the modal, read without a dependency: saving Ajustes doesn't redraw
    # a half-filled modal.
    base_moneda     <- function() shiny::isolate(leer_base())
    monedas_primero <- function() shiny::isolate(monedas_de_provs(leer_base()))
    excel_monedas <- reactiveVal(NULL)
    observe({
      m <- monedas_de_provs(leer_base())
      if (!identical(m, isolate(excel_monedas()))) excel_monedas(m)
    })
    observeEvent(excel_monedas(), {
      m   <- excel_monedas()
      sel <- isolate(input$excel_moneda)
      updateSelectInput(session, "excel_moneda", choices = monedas_opciones(primero = m, idioma = hd_idioma()),
                        selected = if (!is.null(sel) && moneda_valida(sel)) sel else m[1])
    })

    # ── Helpers ────────────────────────────────────────────────────────────
    get_provs <- function() {
      tryCatch(
        if (!is.null(shared$proveedores_db)) shared$proveedores_db()
        else load_proveedores(client_id = shared$effective_client_id()),
        error = function(e) .schema_proveedores()
      )
    }

    get_inac <- function() {
      tryCatch(
        if (!is.null(shared$proveedores_inactivos_db)) shared$proveedores_inactivos_db()
        else load_proveedores_inactivos(client_id = shared$effective_client_id()),
        error = function(e) .schema_proveedores()
      )
    }

    # The catalog's alias and CLABE are where the PPL sends money, so every
    # action that changes it checks can_manage_proveedores on the server: the
    # panel being reachable is not a permission. Each write observer starts
    # with .puede_editar(); set_provs()/set_inac() refuse as a last line.
    .puede_editar <- function() puede_o_avisa(shared, "can_manage_proveedores", session)
    # Who can't write doesn't see the buttons that write: the rows' ✎ 🚫 ✕ 🔄
    # (.acciones), the bar's Inactivar selección and ＋ Nuevo proveedor. It
    # follows the session's user (ver como, a jump): a reactive, not a value
    # fixed when the tables were made. The server checks above stay as the lock.
    .puede_ver_escritura <- reactive(isTRUE(tryCatch(puede(shared$usuario(), "can_manage_proveedores"),
                                                     error = function(e) FALSE)))
    observe({
      # T112: only once this UI is in the page, and again each time it is
      # drawn anew (ui_pintada, sent by proveedoresUI()). The server runs with
      # Ajustes whether or not this section is open: before, show/hideTab went
      # to a tabset not yet there (staff at home: "There is no tabsetPanel ...
      # 'prov_mod-prov_tabs'" in the console) and, drawn later, the tab
      # Importar Excel stayed visible to whoever may not write.
      # T147: one mechanism, failing closed. The UI is born with
      # prov-escritura-pendiente (no ＋ Nuevo proveedor, no Importar Excel with
      # its template, no Inactivar selección); only can_manage_proveedores
      # takes it off. A redraw brings the class back until this runs again.
      req(input$ui_pintada)
      shinyjs::toggleClass("prov_raiz", "prov-escritura-pendiente", condition = !.puede_ver_escritura())
    })
    .exigir_permiso <- function() {
      if (!puede(isolate(shared$usuario()), "can_manage_proveedores"))
        stop("[proveedores] can_manage_proveedores required to save the catalog", call. = FALSE)
    }

    # The session copy is still what get_provs()/get_inac() return here (it
    # is replaced only after the save), and every caller built `df` from it:
    # passed as `base`, only this action's rows are applied on S3 (CM09).
    set_provs <- function(df) {
      .exigir_permiso()
      save_proveedores(df, client_id = shared$effective_client_id(), base = get_provs())
      bump_sync_version("proveedores_db", client_id = shared$effective_client_id())
      if (!is.null(shared$proveedores_db)) shared$proveedores_db(df)
    }

    # Every one-row write of the catalog (rule 8): a failed save is shown to
    # the user and logged, never silent. TRUE when everything was saved.
    .guardar <- function(accion, descripcion, target_id, escribir) {
      error <- tryCatch({ escribir(); NULL }, error = function(e) e)
      if (is.null(error)) return(TRUE)
      message("[PROV] ", accion, " failed: ", conditionMessage(error))
      showNotification(tr("tablas.proveedores.error_guardar"), type = "error", duration = 6)
      tryCatch(log_action(
        user        = tryCatch(shared$current_user(), error = function(e) "system"),
        module      = "proveedores",
        action      = paste0(accion, "_fallido"),
        description = paste0(descripcion, ": ", conditionMessage(error)),
        target_id   = target_id,
        client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
        viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
      ), error = function(e) NULL)
      FALSE
    }

    set_inac <- function(df) {
      .exigir_permiso()
      save_proveedores_inactivos(df, client_id = shared$effective_client_id(), base = get_inac())
      bump_sync_version("proveedores_inactivos_db", client_id = shared$effective_client_id())
      if (!is.null(shared$proveedores_inactivos_db)) shared$proveedores_inactivos_db(df)
    }

    # ── Active catalog (hd_table, class D) ──────────────────────────────────
    # Row buttons, the double click and the bar bring ids; the table refreshes
    # by itself from shared$proveedores_db() (keeping search, sort, scroll and
    # selection), so no action re-renders it.
    # A column of the catalog as character, NA where the table doesn't have
    # it -- never NULL. Before the catalog loads the fallback schema can be
    # the 9-column .schema_proveedores() pagar_hoy_module.R redefines (it is
    # sourced after persistence.R): no banco, no_cuenta, moneda... and a
    # missing column stopped the table's observer, closing the session (the
    # app hung at the loading screen, 14%).
    .prov_col <- function(df, n) {
      v <- df[[n]]
      if (is.null(v)) rep(NA_character_, nrow(df)) else as.character(v)
    }
    catalogo_datos <- reactive({
      provs <- get_provs()
      if (is.null(provs) || !is.data.frame(provs)) provs <- .schema_proveedores()
      activo <- provs[["activo"]]
      provs <- provs[!is.na(activo) & activo %in% TRUE, , drop = FALSE]
      col   <- function(n) .prov_col(provs, n)
      ah    <- col("activo_hasta")
      indef <- is.na(ah) | !nzchar(ah) | ah == "indefinido"
      fecha <- suppressWarnings(as.Date(ifelse(indef, NA_character_, ah), optional = TRUE))
      empresas <- col("empresas")
      emp_vieja <- col("Empresa")
      data.frame(
        id           = col("id"),
        nombre       = col("nombre"),
        alias        = col("alias"),
        banco        = .prov_banco_mostrar(col("banco")),
        no_cuenta    = col("no_cuenta"),
        tipo_cuenta  = prov_tipo_cuenta(col("tipo_cuenta")),
        rfc          = col("rfc"),
        moneda       = .prov_moneda_mostrar(col("moneda")),   # CM49
        empresas     = ifelse(!is.na(empresas) & nzchar(empresas), empresas, ifelse(is.na(emp_vieja), "", emp_vieja)),
        activo_hasta = ifelse(indef, tr("tablas.proveedores.indefinido"), ah),
        # Only an expired date shows a badge, as before ("EXPIRADO ...").
        vigencia     = ifelse(!is.na(fecha) & fecha < hoy_usuario(), "expirado", ""),
        # T142: whether it can be paid (the Agenda's rule), not the stored
        # "completo" (four fields filled: a card was "Completo").
        status       = .prov_estado_pago(col("nombre"), col("clabe"), col("banco"), col("moneda")),
        # Empty = no row button (the engine fails closed).
        .acciones    = rep(if (.puede_ver_escritura()) "editar,inactivar,eliminar" else "", nrow(provs)),
        stringsAsFactors = FALSE
      )
    })

    catalogo <- hd_table_server(
      "catalogo", tabla = "proveedores", datos = catalogo_datos,
      # RFC is an optional column, hidden until asked for: at Luis's window
      # (1293x632) the catalog scrolled sideways and cut the row buttons
      # (a36fcb45, T09b). Vigencia stays in sight (optional too): it is where
      # the red "Expirado" shows. T142 F1's Estado (65898e8f) made the catalog
      # 10 px too wide again at 1293x632, so Activo hasta is optional and
      # hidden too (T174): an expired vendor still shows red in Vigencia, and
      # the date is one click away in Columnas and in the vendor's form.
      piezas = c("sel_fila", "sel_rango", "sel_todos", "barra_acc", "columnas_opc"),
      columnas = list(
        col_texto("nombre",       "tablas.proveedores.nombre"),
        col_texto("alias",        "tablas.proveedores.alias"),
        col_texto("banco",        "tablas.proveedores.banco"),
        col_texto("no_cuenta",    "tablas.proveedores.no_cuenta", recorte = FALSE),
        col_texto("tipo_cuenta",  "tablas.proveedores.tipo_cuenta", recorte = FALSE, opcional = TRUE, visible = FALSE),
        col_texto("rfc",          "tablas.proveedores.rfc", recorte = FALSE, opcional = TRUE, visible = FALSE),
        col_texto("moneda",       "tablas.proveedores.moneda", recorte = FALSE),
        col_texto("empresas",     "tablas.proveedores.empresas", recorte = FALSE),
        col_texto("activo_hasta", "tablas.proveedores.activo_hasta", recorte = FALSE, opcional = TRUE, visible = FALSE),
        col_insignia("vigencia",  "tablas.proveedores.vigencia", opcional = TRUE, mapa = list(
          expirado = list(texto = "tablas.proveedores.expirado", tono = "rojo"))),
        col_insignia("status",    "tablas.proveedores.estado", mapa = PROV_ESTADO_PAGO)
      ),
      filtros = list(list(campo = "status"), list(campo = "moneda"), list(campo = "empresas")),
      acciones_fila  = c("editar", "inactivar", "eliminar"),
      # Without the engine's confirmation: the server opens today's modal,
      # which lists the names before moving them.
      acciones_barra = list(list(accion = "inactivar_sel", texto = "tablas.proveedores.inactivar_seleccion")),
      vacio = "tablas.proveedores.vacio_activos"
    )

    observeEvent(catalogo$accion(), {
      a  <- catalogo$accion()
      id <- a$ids[1]
      switch(a$accion,
        editar        = ,
        detalle       = .editar(id),
        inactivar     = .pedir_inactivar(id),
        eliminar      = .eliminar(id),
        inactivar_sel = .pedir_inactivar_bloque(a$ids),
        NULL)
    })

    # ── Edit/New modal ──────────────────────────────────────────────────────
    editing_id_cat <- reactiveVal(NULL)

    .show_edit_modal <- function(row = NULL) {
      is_new  <- is.null(row)
      nom_val <- if (!is_new) row$nombre      %||% "" else ""
      ali_val <- if (!is_new) row$alias       %||% "" else ""
      rfc_val <- if (!is_new) row$rfc         %||% "" else ""
      # The account where the import compares it: no_cuenta, else clabe (some
      # vendors only have clabe, and saving the empty field wiped it, T142).
      nc_val  <- if (!is_new) dplyr::coalesce(prov_cuenta_existente(row)[1], "") else ""
      # Normalize stored banco (3-digit clave or "Nombre|CLAVE") → matching choice value
      ban_raw <- if (!is_new) row$banco %||% "" else ""
      ban_val <- {
        if (!nzchar(ban_raw)) "" else {
          clave <- if (grepl("^[0-9]{3}$", trimws(ban_raw))) {
            trimws(ban_raw)
          } else if (grepl("\\|", ban_raw)) {
            tail(strsplit(ban_raw, "\\|")[[1]], 1)
          } else {
            m <- regmatches(ban_raw, regexpr("[0-9]{3}", ban_raw))
            if (length(m)) m[1] else ""
          }
          hit <- grep(paste0("\\|", trimws(clave), "$"), .BANCOS_MX_CHOICES, value = TRUE)
          if (length(hit)) hit[1] else ""
        }
      }
      cor_val <- if (!is_new) row$correo %||% "" else ""
      # Normalize stored moneda: a catalog code, a bank's words ("Pesos",
      # "Dólares") or, for a new provider or anything else, the base.
      base    <- base_moneda()
      mon_val <- ppl_moneda_cuenta(if (!is_new) row$moneda else NULL, base)
      tr_val  <- if (!is_new) row$tipo_relacion %||% "" else ""
      emp_val <- if (!is_new) {
        emps <- strsplit(row$empresas %||% row$Empresa %||% "", ",")[[1]]
        trimws(emps)
      } else character(0)

      # activo_hasta
      ah_val  <- if (!is_new) row$activo_hasta %||% "indefinido" else "indefinido"
      ah_sel  <- if (ah_val %in% c("48h","1s","1m","1a","indefinido")) ah_val
                 else if (nzchar(ah_val)) "personalizado" else "indefinido"

      # T142: the kind of account comes first; the bank only for "otra" (a
      # CLABE says its bank, BanBajío is 030).
      tipo_val <- if (is_new) "clabe" else .prov_tipo_inicial(nc_val, ban_raw)
      alias_original(if (is_new) NULL else toupper(trimws(ali_val)))
      etq <- function(clave, ...) tags$label(tr(paste0("tablas.proveedores.form.", clave)), class = "form-label small fw-semibold", ...)
      bloque <- function(clave) tags$h6(class = "fw-semibold mt-1 mb-2", tr(paste0("tablas.proveedores.form.", clave)))
      opciones_ah <- c("indefinido", "48h", "1s", "1m", "1a", "personalizado")

      showModal(modalDialog(
        title = if (is_new) tagList(icon("plus"), " ", tr("tablas.proveedores.form.titulo_nuevo"))
                else        tagList(icon("pencil"), " ", tr("tablas.proveedores.form.titulo_editar")),
        size = "l", easyClose = TRUE,
        footer = tagList(
          modalButton(tr("tablas.proveedores.form.cancelar")),
          actionButton(ns("prov_modal_save"),
                       tagList(icon("floppy-disk"), " ",
                               tr(if (is_new) "tablas.proveedores.form.agregar" else "tablas.proveedores.form.guardar")),
                       class = "btn btn-primary")
        ),
        # 1 · Who it is
        bloque("quien"),
        div(class = "row g-2 mb-2",
          div(class = "col-md-6",
            etq("nombre"),
            tagAppendAttributes(textInput(ns("prov_nombre"), NULL, value = nom_val, width = "100%"),
                                maxlength = 40, .cssSelector = "input")
          ),
          div(class = "col-md-3",
            etq("alias"),
            tagAppendAttributes(textInput(ns("prov_alias"), NULL, value = ali_val, width = "100%"),
                                maxlength = 15, style = "text-transform: uppercase;", .cssSelector = "input"),
            uiOutput(ns("prov_alias_info"))
          ),
          div(class = "col-md-3",
            etq("rfc"),
            textInput(ns("prov_rfc"), NULL, value = rfc_val, width = "100%")
          )
        ),
        # 2 · How it is paid
        bloque("como_paga"),
        shinyWidgets::radioGroupButtons(
          ns("prov_tipo_cuenta"), NULL,
          choices  = stats::setNames(c("clabe", "bb", "otra"),
                                     c(tr("tablas.proveedores.form.tipo.clabe"), tr("tablas.proveedores.form.tipo.bb"),
                                       tr("tablas.proveedores.form.tipo.otra"))),
          selected = tipo_val, size = "sm", status = "outline-primary"),
        div(class = "row g-2 mt-1",
          div(class = "col-md-4",
            etq("cuenta"),
            textInput(ns("prov_no_cuenta"), NULL, value = nc_val, width = "100%")
          ),
          (if (tipo_val == "otra") identity else shinyjs::hidden)(div(id = ns("prov_banco_wrap"), class = "col-md-4",
            etq("banco"),
            selectInput(ns("prov_banco"), NULL,
                        choices  = c(stats::setNames("", tr("tablas.proveedores.form.sin_banco")), .BANCOS_MX_CHOICES[-1]),
                        selected = ban_val, width = "100%")
          )),
          div(class = "col-md-4",   # "MXN — Peso mexicano" in one line at 1293
            etq("moneda"),
            selectInput(ns("prov_moneda"), NULL,
                        choices = monedas_opciones(primero = monedas_primero(), idioma = hd_idioma()),
                        selected = mon_val, width = "100%")
          )
        ),
        uiOutput(ns("prov_cuenta_info")),
        # 3 · Administration
        bloque("administracion"),
        div(class = "row g-2",
          div(class = "col-md-8",
            etq("correo"),
            textInput(ns("prov_correo"), NULL, value = cor_val, width = "100%")
          ),
          div(class = "col-md-4",
            etq("tipo_relacion"),
            textInput(ns("prov_tipo_relacion"), NULL, value = tr_val, width = "100%")
          ),
          div(class = "col-md-12",
            etq("empresas"),
            checkboxGroupInput(ns("prov_empresas"), NULL,
                               choices  = names(shared$company_map()),
                               selected = emp_val,
                               inline   = TRUE)
          ),
          div(class = "col-md-6",
            etq("activo_hasta"),
            selectInput(ns("prov_activo_hasta_sel"), NULL,
                        choices = stats::setNames(opciones_ah,
                                                  vapply(opciones_ah, function(k) tr(paste0("tablas.proveedores.form.ah.", k)), "")),
                        selected = ah_sel, width = "100%")
          ),
          div(class = "col-md-6",
            uiOutput(ns("prov_fecha_personalizada_ui"))
          )
        )
      ))
    }

    output$prov_fecha_personalizada_ui <- renderUI({
      if (input$prov_activo_hasta_sel %||% "indefinido" == "personalizado") {
        dateInput(ns("prov_activo_hasta_date"), tr("tablas.proveedores.form.fecha_personalizada"),
                  value = hoy_usuario() + 30, width = "100%")
      }
    })

    # ── The form while it is typed (T142 F2) ──
    # The alias the vendor had when the modal opened (NULL: a new one).
    alias_original <- reactiveVal(NULL)
    # The account offered with one click (the 0 Excel dropped), or NA.
    cuenta_sugerida <- reactiveVal(NA_character_)

    observe({
      tipo <- input$prov_tipo_cuenta
      req(tipo)
      shinyjs::toggle("prov_banco_wrap", condition = identical(tipo, "otra"))
    })

    cuenta_vivo <- debounce(reactive(list(
      tipo   = input$prov_tipo_cuenta %||% "clabe",
      cuenta = input$prov_no_cuenta   %||% "",
      moneda = input$prov_moneda      %||% "",
      banco  = .prov_banco_de_opcion(input$prov_banco))), 300)

    output$prov_cuenta_info <- renderUI({
      v <- cuenta_vivo()
      a <- .prov_cuenta_aviso(v$tipo, v$cuenta, v$moneda)
      cuenta_sugerida(if (is.null(a)) NA_character_ else a$sugerida)
      pago <- prov_fila_pago(v$tipo, v$cuenta, v$banco, v$moneda, "x")
      clase <- c(ok = "text-success", aviso = "text-warning-emphasis", error = "text-danger", info = "text-muted")
      div(class = "small mt-1 mb-2 prov-cuenta-info",
        if (!is.null(a))
          div(class = clase[[a$tono]], do.call(tr, c(list(a$clave), a$datos)),
              if (!is.na(a$sugerida))
                tagList(" ", actionLink(ns("prov_usar_sugerida"),
                                        tr("tablas.proveedores.form.usar_sugerida", cuenta = a$sugerida)))),
        if (v$tipo != "otra" && nzchar(pago$banco))
          div(class = "text-muted", .prov_medio_texto(v$moneda, pago$banco, pago$clabe)))
    })

    observeEvent(input$prov_usar_sugerida, {
      s <- cuenta_sugerida()
      if (!is.na(s)) updateTextInput(session, "prov_no_cuenta", value = s)
    }, ignoreInit = TRUE)

    # Under the alias: another vendor with the same one (the PPL's key), and,
    # when editing, the Partes linked to the old alias that would stop
    # finding it -- with the box that lets it change anyway.
    .vinculos_alias <- function(alias) {
      m <- .alias_mapa()
      if (is.null(alias) || !nzchar(alias) || is.null(m) || !nrow(m) || !"alias" %in% names(m)) return(0L)
      sum(toupper(trimws(as.character(m$alias))) %in% alias)
    }
    output$prov_alias_info <- renderUI({
      ali <- toupper(trimws(input$prov_alias %||% ""))
      req(nzchar(ali))
      orig  <- alias_original()
      provs <- get_provs()
      otros <- provs[toupper(trimws(dplyr::coalesce(as.character(provs$alias), ""))) == ali &
                       !(as.character(provs$id) %in% (editing_id_cat() %||% character(0))), , drop = FALSE]
      n_vinc <- if (!is.null(orig) && nzchar(orig) && !identical(ali, orig)) .vinculos_alias(orig) else 0L
      tagList(
        if (nrow(otros))
          div(class = "small text-warning-emphasis", tr("tablas.proveedores.form.alias_repetido", nombre = otros$nombre[1])),
        if (n_vinc > 0L)
          div(class = "small text-warning-emphasis",
              tr_n("tablas.proveedores.importar.alias_vinculos", n_vinc),
              checkboxInput(ns("prov_alias_confirmar"), tr("tablas.proveedores.form.alias_confirmar"), value = FALSE)))
    })

    observeEvent(input$cat_new, {
      if (!.puede_editar()) return()
      editing_id_cat(NULL)
      .show_edit_modal(NULL)
    }, ignoreInit = TRUE)

    # ✎ and the double click: the edit modal for that provider.
    .editar <- function(id) {
      if (!.puede_editar()) return()
      provs <- get_provs()
      row   <- provs[provs$id == id, ]
      if (!nrow(row)) return()
      editing_id_cat(row$id[1])
      .show_edit_modal(row[1, ])
    }

    # 🚫: asks in a modal; the confirm acts on the id kept here.
    inactivar_id_rv <- reactiveVal(NULL)

    .pedir_inactivar <- function(id) {
      if (!.puede_editar()) return()
      inactivar_id_rv(id)
      showModal(modalDialog(
        title = tagList(icon("ban"), " ", tr("tablas.proveedores.ui.inactivar.titulo")),
        size = "s", easyClose = TRUE,
        tr("tablas.proveedores.ui.inactivar.pregunta"),
        footer = tagList(
          modalButton(tr("comun.cancelar")),
          actionButton(ns("prov_confirm_inactivar"),
                       tagList(icon("ban"), " ", tr("tablas.proveedores.ui.inactivar.boton")),
                       class = "btn btn-warning")
        )
      ))
    }

    observeEvent(input$prov_confirm_inactivar, {
      if (!.puede_editar()) return()
      pid <- inactivar_id_rv()
      provs <- get_provs()
      row   <- provs[provs$id == pid, ]
      if (!nrow(row)) { removeModal(); return() }

      # Remove from active
      updated_provs <- provs[provs$id != pid, ]

      # Move to inactive
      inac <- get_inac()
      row$activo <- FALSE
      row$updated_at <- as.character(Sys.time())
      inac <- dplyr::bind_rows(inac, row)

      # Inactive list first, as the bulk version: if the second write fails
      # the provider is left in both lists rather than in neither.
      guardado <- .guardar("inactivar_proveedor", "Falló al inactivar el proveedor", pid,
                           function() { set_inac(inac); set_provs(updated_provs) })
      removeModal()
      if (!guardado) return()
      inactivar_id_rv(NULL)
      showNotification(tr("tablas.proveedores.aviso.movido_inactivos"), type = "message", duration = 2)
    }, ignoreInit = TRUE)

    # ✕ (already confirmed in the table's bar)
    .eliminar <- function(id) {
      if (!.puede_editar()) return()
      provs <- get_provs()
      updated <- provs[provs$id != id, ]
      if (!.guardar("eliminar_proveedor", "Falló al eliminar el proveedor", id,
                    function() set_provs(updated))) return()
      showNotification(tr("tablas.proveedores.aviso.eliminado"), type = "message", duration = 2)
    }

    # Bulk inactivar: the table's bar sends the marked ids (by id, never by
    # position); the modal lists their names and the confirm acts on exactly
    # these.
    bulk_inactivar_ids <- reactiveVal(character(0))

    .pedir_inactivar_bloque <- function(ids) {
      if (!.puede_editar()) return()
      provs <- get_provs()
      rows_to_move <- provs[provs$id %in% ids &
                              !is.na(provs$activo) & provs$activo == TRUE, , drop = FALSE]
      if (!nrow(rows_to_move)) return()
      bulk_inactivar_ids(as.character(rows_to_move$id))

      showModal(modalDialog(
        title = tagList(icon("ban"), " ", tr("tablas.proveedores.ui.inactivar.titulo_sel")),
        size = "s", easyClose = TRUE,
        tags$p(tr_n("tablas.proveedores.ui.inactivar.pregunta_sel", nrow(rows_to_move))),
        tags$ul(class = "small mb-0", style = "max-height:240px; overflow-y:auto;",
                lapply(rows_to_move$nombre, tags$li)),
        footer = tagList(
          modalButton(tr("comun.cancelar")),
          actionButton(ns("bulk_inactivar_confirm"),
                       tagList(icon("ban"), " ", tr("tablas.proveedores.ui.inactivar.boton")),
                       class = "btn btn-warning")
        )
      ))
    }
    observeEvent(input$bulk_inactivar_confirm, {
      if (!.puede_editar()) return()
      ids   <- bulk_inactivar_ids()
      provs <- get_provs()
      rows_to_move <- provs[provs$id %in% ids, , drop = FALSE]
      remaining    <- provs[!provs$id %in% ids, , drop = FALSE]
      if (!nrow(rows_to_move)) { removeModal(); return() }

      rows_to_move$activo     <- FALSE
      rows_to_move$updated_at <- as.character(Sys.time())

      inac <- dplyr::bind_rows(get_inac(), rows_to_move)
      # Inactive list first: if the second write fails the providers are
      # left in both lists rather than in neither.
      saved <- tryCatch({ set_inac(inac); set_provs(remaining); TRUE },
                        error = function(e) { message("[PROV] bulk inactivar failed: ", e$message); e })
      if (!isTRUE(saved)) {
        removeModal()
        showNotification(tr("tablas.proveedores.aviso.inactivar_error"),
                         type = "error", duration = 6)
        tryCatch(log_action(
          user        = tryCatch(shared$current_user(), error = function(e) "system"),
          module      = "proveedores",
          action      = "inactivar_proveedores_fallido",
          description = paste0("Falló al guardar la inactivación de ", nrow(rows_to_move),
                               " proveedor(es): ", conditionMessage(saved)),
          target_id   = paste(ids, collapse = ","),
          client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
          viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
        ), error = function(e) NULL)
        return()
      }
      bulk_inactivar_ids(character(0))
      removeModal()
      showNotification(tr("tablas.proveedores.aviso.inactivados", n = as.character(nrow(rows_to_move))),
                       type = "message", duration = 2)
    }, ignoreInit = TRUE)

    # Save modal
    observeEvent(input$prov_modal_save, {
      if (!.puede_editar()) return()
      nom  <- trimws(input$prov_nombre    %||% "")
      ali  <- toupper(trimws(input$prov_alias %||% ""))   # the PPL's key, as the file writes it
      rfc  <- trimws(input$prov_rfc       %||% "")
      cor  <- trimws(input$prov_correo    %||% "")
      mon  <- input$prov_moneda           %||% base_moneda()
      tipo <- input$prov_tipo_cuenta      %||% "clabe"
      if (!tipo %in% c("clabe", "bb", "otra")) tipo <- "clabe"
      # T142: the account, its bank, the medio, tipo_cuenta and the payment
      # state, in one place (the browser's limits are not the lock: this is).
      pago <- prov_fila_pago(tipo, input$prov_no_cuenta %||% "", .prov_banco_de_opcion(input$prov_banco),
                             mon, nom)
      tr   <- trimws(input$prov_tipo_relacion %||% "")
      emps <- paste(input$prov_empresas %||% character(0), collapse = ",")
      ah_sel <- input$prov_activo_hasta_sel %||% "indefinido"
      ah <- if (ah_sel == "personalizado") {
        as.character(input$prov_activo_hasta_date %||% hoy_usuario())
      } else {
        parse_activo_hasta(ah_sel, hoy_cliente(shared))   # T131 A6
      }

      if (!nzchar(nom)) {
        showNotification(tr("tablas.proveedores.aviso.nombre_obligatorio"), type = "warning"); return()
      }
      if (nchar(nom) > 40L) {
        showNotification(tr("tablas.proveedores.form.nombre_largo"), type = "warning"); return()
      }
      if (nchar(ali) > 15L) {
        showNotification(tr("tablas.proveedores.form.alias_largo"), type = "warning"); return()
      }

      eid   <- editing_id_cat()
      provs <- get_provs()
      now   <- as.character(Sys.time())

      # The same account on another vendor, active or inactive: two vendors
      # paying to one account is never what was meant.
      duena <- .prov_cuenta_duena(pago$no_cuenta, pago$banco, provs, get_inac(), excluir_id = eid)
      if (!is.null(duena)) {
        showNotification(tr(paste0("tablas.proveedores.form.cuenta_repetida_", duena$lista), nombre = duena$nombre),
                         type = "warning", duration = 8)
        return()
      }
      # A new alias breaks the Partes linked to the old one: only with the box.
      orig <- alias_original()
      if (!is.null(eid) && !is.null(orig) && nzchar(orig) && !identical(ali, orig) &&
          .vinculos_alias(orig) > 0L && !isTRUE(input$prov_alias_confirmar)) {
        showNotification(tr("tablas.proveedores.form.alias_sin_confirmar"), type = "warning", duration = 8)
        return()
      }

      new_row <- tibble::tibble(
        id            = if (is.null(eid)) uuid::UUIDgenerate() else eid,
        Empresa       = if (nzchar(emps)) strsplit(emps, ",")[[1]][1] else "",
        codigo        = "",
        nombre        = nom,
        alias         = ali,
        clabe         = pago$clabe,          # what the Agenda and the PPL read
        medio_pago    = pago$medio_pago,
        rfc           = rfc,
        tipo          = "012",
        banco_destino = pago$banco_destino,
        activo        = TRUE,
        no_cuenta     = pago$no_cuenta,
        banco         = pago$banco,
        tipo_cuenta   = pago$tipo_cuenta,
        correo        = cor,
        moneda        = mon,
        tipo_relacion = tr,
        empresas      = emps,
        status        = pago$status,
        fuente        = "manual",
        upload_batch  = NA_character_,
        activo_hasta  = ah,
        created_at    = if (is.null(eid)) now else {
          existing_created <- provs$created_at[provs$id == eid]
          if (length(existing_created) && !is.na(existing_created[1]) &&
              nzchar(existing_created[1])) existing_created[1] else now
        },
        updated_at    = now
      )

      if (is.null(eid)) {
        updated <- dplyr::bind_rows(provs, new_row)
      } else {
        updated <- provs |> dplyr::rows_update(new_row, by = "id", unmatched = "ignore")
      }

      # On failure the modal stays open, with what was typed.
      if (!.guardar(if (is.null(eid)) "crear_proveedor" else "editar_proveedor",
                    if (is.null(eid)) "Falló al agregar el proveedor" else "Falló al guardar el proveedor",
                    new_row$id, function() set_provs(updated))) return()
      editing_id_cat(NULL)
      removeModal()
      showNotification(
        if (is.null(eid)) tr("tablas.proveedores.aviso.agregado") else tr("tablas.proveedores.aviso.actualizado"),
        type = "message", duration = 2)
    }, ignoreInit = TRUE)

    # ==========================================================================
    # IMPORTAR EXCEL TAB
    # ==========================================================================
    # Reading, cleaning, classifying and applying are the pure functions of
    # R/proveedores_excel.R (T08); this part shows their result and saves it.

    # Reactive: parsed + classified upload data
    upload_data_rv         <- reactiveVal(NULL)
    conflict_decisions     <- reactiveVal(list())
    incluir_incompletos_rv <- reactiveVal(FALSE)
    incluir_duplicados_rv  <- reactiveVal(FALSE)
    cambiar_alias_rv       <- reactiveVal(FALSE)

    observeEvent(input$incluir_incompletos, {
      incluir_incompletos_rv(isTRUE(input$incluir_incompletos))
    }, ignoreInit = TRUE)

    observeEvent(input$incluir_duplicados, {
      incluir_duplicados_rv(isTRUE(input$incluir_duplicados))
    }, ignoreInit = TRUE)

    observeEvent(input$cambiar_alias, {
      cambiar_alias_rv(isTRUE(input$cambiar_alias))
    }, ignoreInit = TRUE)

    .catalogo_bancos <- function() if (exists(".BANCOS_MX_CHOICES")) .BANCOS_MX_CHOICES else character(0)
    .alias_mapa <- function() tryCatch(
      if (is.function(shared$parte_alias_map_db)) shared$parte_alias_map_db() else NULL,
      error = function(e) NULL)
    # Rows that touch a provider already in the catalog: they need a decision.
    .es_existente <- function(estado) estado %in% c("actualiza", "reactiva", "inactiva")

    # The round-trip template: the active catalog with every column the import
    # reads, accounts / RFC / bank as text cells.
    output$descargar_plantilla <- downloadHandler(
      filename = function() paste0("proveedores_", format(hoy_usuario(), "%Y%m%d"), ".xlsx"),   # T131 C
      content  = function(file) prov_plantilla_escribir(get_provs(), file, .catalogo_bancos())
    )

    # The date of the last Excel import for this company (or all), as the
    # catalog keeps it: the newest created_at of a provider that came from an
    # Excel. NA when there was none.
    .ultima_importacion <- function(empresa) {
      p <- dplyr::bind_rows(get_provs(), get_inac())
      if (!nrow(p) || !"fuente" %in% names(p)) return(as.Date(NA))
      p <- p[p$fuente %in% "excel", , drop = FALSE]
      if (nzchar(empresa %||% "")) p <- p[grepl(paste0("(^|,)", empresa, "(,|$)"), p$empresas %||% ""), , drop = FALSE]
      d <- suppressWarnings(as.Date(substr(as.character(p$created_at), 1, 10), optional = TRUE))
      if (!length(d) || all(is.na(d))) as.Date(NA) else max(d, na.rm = TRUE)
    }

    # Classifies what was read (again when the date filter changes).
    .clasificar_carga <- function(lectura, tipo, empresa) {
      desde <- if (isTRUE(input$excel_desde_on) && "fecha_registro" %in% names(lectura$columnas))
                 as.Date(input$excel_desde) else NULL
      rows <- prov_clasificar(lectura$filas, get_provs(), get_inac(), tipo = tipo,
                              catalogo = .catalogo_bancos(), alias_mapa = .alias_mapa(), desde = desde)
      rows$.clasificacion <- rows$.estado
      upload_data_rv(list(rows = rows, empresa = empresa, tipo = tipo, lectura = lectura, desde = desde))
      conflict_decisions(list())
      conflict_idx_rv(1L)
      mostrar_todo_rv(FALSE)
    }

    # Parse and classify uploaded Excel
    observeEvent(input$excel_file, {
      if (!.puede_editar()) return()
      req(input$excel_file)
      # A new file starts a new review: even the same file read again shows
      # (setting the same value again would invalidate nothing).
      .limpiar_carga()
      tryCatch({
        lectura <- prov_leer_excel(input$excel_file$datapath)
        if (is.null(lectura) || !nrow(lectura$filas)) {
          showNotification(tr("tablas.proveedores.importar.vacio"), type = "error")
          return()
        }
        tipo <- input$excel_tipo %||% "activos"
        emp_input <- input$excel_empresa %||% "TODOS"
        empresa <- if (emp_input == "TODOS") "" else emp_input
        # With a registration date in the file, the filter starts at the last
        # import (only what was registered since then), when there was one.
        if ("fecha_registro" %in% names(lectura$columnas)) {
          ultima <- .ultima_importacion(empresa)
          if (!is.na(ultima)) updateDateInput(session, "excel_desde", value = ultima)
          updateCheckboxInput(session, "excel_desde_on", value = !is.na(ultima))
          # The inputs change in the browser after this flush: classify with
          # the values the filter is about to have.
          desde <- if (!is.na(ultima)) ultima else NULL
          rows <- prov_clasificar(lectura$filas, get_provs(), get_inac(), tipo = tipo,
                                  catalogo = .catalogo_bancos(), alias_mapa = .alias_mapa(), desde = desde)
          rows$.clasificacion <- rows$.estado
          upload_data_rv(list(rows = rows, empresa = empresa, tipo = tipo, lectura = lectura, desde = desde))
          conflict_decisions(list()); conflict_idx_rv(1L); mostrar_todo_rv(FALSE)
        } else .clasificar_carga(lectura, tipo, empresa)
      }, error = function(e) {
        showNotification(paste(tr("tablas.proveedores.importar.error_leer"), conditionMessage(e)), type = "error")
      })
    }, ignoreInit = TRUE)

    # The date filter changed: classify the same file again.
    observeEvent(list(input$excel_desde_on, input$excel_desde), {
      ud <- upload_data_rv()
      if (is.null(ud) || !"fecha_registro" %in% names(ud$lectura$columnas)) return()
      nuevo <- if (isTRUE(input$excel_desde_on)) as.Date(input$excel_desde) else NULL
      if (identical(nuevo, ud$desde)) return()
      .clasificar_carga(ud$lectura, ud$tipo, ud$empresa)
    }, ignoreInit = TRUE)

    # No Moneda column in the file: the new providers take the one chosen here.
    observe(shinyjs::toggle("excel_moneda_wrap",
                            condition = "moneda" %in% (upload_data_rv()$lectura$faltan %||% character(0))))
    observe(shinyjs::toggle("excel_desde_wrap",
                            condition = "fecha_registro" %in% names(upload_data_rv()$lectura$columnas %||% list())))

    # Stage 2/3 — the review table (hd_table, class E). Each row's id is its
    # row number in the Excel (.row_num), the same key the ✕ removes by. It
    # opens on the rows that change something or need a look; "sin cambios"
    # and "fuera del rango" are one click away (Luis updates 10-15 out of
    # 451). Detalle starts with the reason, in plain words; the engine's
    # bubble shows it whole.
    observe(shinyjs::toggle("revision_wrap", condition = !is.null(upload_data_rv())))
    # While an Excel is in review on this tab, the window around it makes
    # room (.hd-importando hides what only serves to choose the file).
    observe({
      on <- !is.null(upload_data_rv()) && identical(input$prov_tabs, "importar")
      shinyjs::runjs(sprintf("$('#%s').closest('.modal-content, body').toggleClass('hd-importando', %s);",
                             ns("revision_wrap"), if (on) "true" else "false"))
    })
    mostrar_todo_rv <- reactiveVal(FALSE)
    .QUIETAS <- c("sin_cambios", "fuera_rango")
    observeEvent(input$revision_ver_todo, mostrar_todo_rv(!mostrar_todo_rv()))
    observe({
      ud <- upload_data_rv()
      n <- if (is.null(ud)) 0L else sum(ud$rows$.estado %in% .QUIETAS)
      updateActionLink(session, "revision_ver_todo",
                       label = if (!n) "" else if (mostrar_todo_rv()) tr("tablas.proveedores.importar.ocultar_quietas")
                               else tr_n("tablas.proveedores.importar.ver_quietas", n))
    })

    .campo_texto <- function(campo) tr(paste0("tablas.proveedores.", campo))
    # "012 · BBVA": the key and who it is.
    .banco_txt <- .prov_banco_mostrar
    .detalle <- function(rows) vapply(seq_len(nrow(rows)), function(i) {
      cl <- rows$.banco_clabe[i]
      datos <- list(cuenta = rows$no_cuenta[i] %||% "", banco = rows$.banco_archivo[i] %||% "",
                    clabe = cl %||% "", nombre_clabe = if (!is.na(cl)) prov_banco_nombre(cl) else "")
      partes <- character(0)
      if (!is.na(rows$.motivo[i])) partes <- c(partes, do.call(tr, c(list(rows$.motivo[i]), datos)))
      for (c in rows$.cambios[[i]])
        partes <- c(partes, tr("tablas.proveedores.importar.cambio", campo = .campo_texto(c$campo),
                               antes = c$antes %||% "—", despues = c$despues))
      if (rows$.alias_vinculos[i] > 0L)
        partes <- c(partes, tr_n("tablas.proveedores.importar.alias_vinculos", rows$.alias_vinculos[i]))
      if (!is.na(rows$.nota[i]))
        for (k in strsplit(rows$.nota[i], "|", fixed = TRUE)[[1]]) partes <- c(partes, do.call(tr, c(list(k), datos)))
      paste(partes, collapse = " · ")
    }, "")

    revision_datos <- reactive({
      ud <- upload_data_rv()
      req(!is.null(ud))
      rows <- ud$rows
      if (!mostrar_todo_rv()) rows <- rows[!rows$.estado %in% .QUIETAS, , drop = FALSE]
      data.frame(
        id        = as.character(rows$.row_num),
        estado    = rows$.estado,
        nombre    = rows$nombre,
        banco     = .banco_txt(rows$banco),
        no_cuenta = rows$no_cuenta,
        moneda    = rows$moneda,
        detalle   = .detalle(rows),
        alias     = rows$alias,
        rfc       = rows$rfc,
        correo    = rows$correo,
        tipo      = rows$tipo_cuenta,
        fila      = as.character(rows$.row_num),
        stringsAsFactors = FALSE
      )
    })

    PROV_ESTADOS <- list(
      listo       = list(texto = "tablas.proveedores.listo",       tono = "exito"),
      actualiza   = list(texto = "tablas.proveedores.actualiza",   tono = "info"),
      reactiva    = list(texto = "tablas.proveedores.reactiva",    tono = "morado"),
      inactiva    = list(texto = "tablas.proveedores.inactiva",    tono = "morado"),
      revisar     = list(texto = "tablas.proveedores.revisar",     tono = "rojo"),
      incompleto  = list(texto = "tablas.proveedores.incompleto",  tono = "aviso"),
      duplicado   = list(texto = "tablas.proveedores.duplicado",   tono = "peligro"),
      sin_cambios = list(texto = "tablas.proveedores.sin_cambios", tono = "neutro"),
      fuera_rango = list(texto = "tablas.proveedores.fuera_rango", tono = "neutro"))

    # Columns in the order of what matters (Luis): Estado, Nombre, Banco,
    # No. Cuenta, Moneda, Detalle. The rest are optional, hidden until asked
    # for (T09: no horizontal scroll).
    revision <- hd_table_server(
      "revision", tabla = "revision_excel_prov", datos = revision_datos,
      piezas = c("fichas", "ordenar", "acc_fila", "recorte", "buscar", "columnas_opc"),
      columnas = list(
        col_insignia("estado", "tablas.proveedores.estado", mapa = PROV_ESTADOS),
        col_texto("nombre",    "tablas.proveedores.nombre"),
        col_texto("banco",     "tablas.proveedores.banco", recorte = FALSE),
        col_texto("no_cuenta", "tablas.proveedores.no_cuenta", recorte = FALSE),
        col_texto("moneda",    "tablas.proveedores.moneda", recorte = FALSE),
        col_texto("detalle",   "tablas.proveedores.detalle"),
        col_texto("alias",     "tablas.proveedores.alias", opcional = TRUE, visible = FALSE),
        col_texto("rfc",       "tablas.proveedores.rfc", recorte = FALSE, opcional = TRUE, visible = FALSE),
        col_texto("correo",    "tablas.proveedores.correo", opcional = TRUE, visible = FALSE),
        col_texto("tipo",      "tablas.proveedores.tipo_cuenta", recorte = FALSE, opcional = TRUE, visible = FALSE),
        col_texto("fila",      "tablas.proveedores.fila", recorte = FALSE, opcional = TRUE, visible = FALSE)
      ),
      fichas        = list(campo = "estado", orden = names(PROV_ESTADOS)),
      acciones_fila = "eliminar",
      vacio         = "tablas.proveedores.revision_vacia"
    )

    # One sentence on top ("Encabezado en la fila 6 · 451 cuentas · 12 con
    # cambios · 0 por revisar"), then where each field came from.
    output$revision_mapeo <- renderUI({
      ud <- upload_data_rv()
      req(!is.null(ud))
      lectura <- ud$lectura; e <- ud$rows$.estado
      n_de <- function(est) sum(e %in% est)
      cambios <- n_de(c("listo", "actualiza", "reactiva", "inactiva"))
      piezas <- c(
        if (lectura$formato == "B")
          tr("tablas.proveedores.importar.resumen_encabezado", fila = lectura$fila_encabezado)
        else tr("tablas.proveedores.importar.resumen_sin_encabezado"),
        if (lectura$ignoradas_arriba > 0) tr_n("tablas.proveedores.importar.resumen_arriba", lectura$ignoradas_arriba),
        tr_n("tablas.proveedores.importar.resumen_cuentas", length(e)),
        tr_n("tablas.proveedores.importar.resumen_con_cambios", cambios),
        tr_n("tablas.proveedores.importar.resumen_por_revisar", n_de(c("revisar", "incompleto", "duplicado"))),
        if (n_de("sin_cambios")) tr_n("tablas.proveedores.importar.resumen_iguales", n_de("sin_cambios")),
        if (n_de("fuera_rango")) tr_n("tablas.proveedores.importar.resumen_fuera", n_de("fuera_rango"),
                                      desde = format(ud$desde, "%d/%m/%Y")))
      tomadas <- vapply(setdiff(names(lectura$columnas), c("estatus", "fecha_registro")), function(campo)
        tr("tablas.proveedores.importar.columna_tomada", campo = .campo_texto(campo),
           columna = lectura$columnas[[campo]]), "")
      faltan <- vapply(lectura$faltan, .campo_texto, "")
      tagList(
        tags$span(class = "fw-semibold", paste(piezas, collapse = " · ")),
        tags$details(class = "small text-muted",
          tags$summary(tr("tablas.proveedores.importar.columnas_ver")),
          tags$div(tr("tablas.proveedores.importar.columnas_tomadas"), " ", paste(tomadas, collapse = " · ")),
          if (length(lectura$no_usadas))
            tags$div(tr("tablas.proveedores.importar.columnas_no_usadas"), " ", paste(lectura$no_usadas, collapse = ", "))),
        # What's missing stays in sight: it changes what gets imported.
        if (length(faltan) || "moneda" %in% lectura$faltan)
          tags$div(class = "small text-muted prov-mapeo-falta",
            if (length(faltan)) tags$div(tr("tablas.proveedores.importar.columnas_faltan"), " ", paste(faltan, collapse = ", ")),
            if ("moneda" %in% lectura$faltan)
              tags$div(tr("tablas.proveedores.importar.moneda_selector", moneda = input$excel_moneda %||% base_moneda()))))
    })

    # ✕ (confirmed in the table's bar): the row leaves this upload only;
    # nothing is saved until Importar.
    observeEvent(revision$accion(), {
      a <- revision$accion()
      if (!identical(a$accion, "eliminar")) return()
      ud <- upload_data_rv()
      if (is.null(ud)) return()
      rows <- ud[["rows"]]
      rows <- rows[!as.character(rows$.row_num) %in% a$ids, , drop = FALSE]
      ud$rows <- rows                       # (modifyList would merge the data frames column by column)
      upload_data_rv(ud)
    })

    # Stage 4 — Conflict resolution: one existing provider at a time, with
    # what the file would change.
    conflict_idx_rv <- reactiveVal(1L)

    output$stage4_ui <- renderUI({
      ud <- upload_data_rv()
      if (is.null(ud)) return(NULL)
      rows    <- ud$rows
      conf    <- rows[.es_existente(rows$.estado), , drop = FALSE]
      if (!nrow(conf)) return(NULL)

      decisions <- conflict_decisions()
      n_resolved <- length(decisions)
      n_total    <- nrow(conf)

      idx <- conflict_idx_rv()
      if (idx > n_total) idx <- n_total
      conf_row <- conf[idx, ]
      nc       <- conf_row$no_cuenta
      cambios  <- conf_row$.cambios[[1]]

      tagList(
        tags$hr(),
        tags$h6(class = "fw-semibold", tagList(icon("triangle-exclamation"), " ",
                                                tr("tablas.proveedores.importar.resolver"))),
        tags$p(class = "small text-muted",
               tr("tablas.proveedores.importar.resueltos", n = n_resolved, total = n_total)),

        div(class = "prov-conflict-card",
          tags$strong(tr(paste0("tablas.proveedores.importar.conflicto_", conf_row$.estado),
                         nombre = conf_row$nombre %||% "", cuenta = nc)),
          tags$hr(class = "my-2"),
          if (length(cambios))
            tags$ul(class = "small mb-0", lapply(cambios, function(c)
              tags$li(tr("tablas.proveedores.importar.cambio", campo = .campo_texto(c$campo),
                         antes = c$antes %||% "—", despues = c$despues))))
          else tags$p(class = "small mb-0", tr("tablas.proveedores.importar.solo_mueve")),
          if (conf_row$.alias_vinculos > 0L)
            div(class = "alert alert-warning small mt-2 mb-0",
                tr_n("tablas.proveedores.importar.alias_vinculos", conf_row$.alias_vinculos)),
          tags$hr(class = "my-2"),
          div(class = "d-flex gap-2 flex-wrap",
            actionButton(ns("conf_conservar"),  tr("tablas.proveedores.importar.dejar"),
                         class = "btn btn-sm btn-outline-secondary"),
            actionButton(ns("conf_reemplazar"), tr("tablas.proveedores.importar.aplicar"),
                         class = "btn btn-sm btn-outline-primary"),
            actionButton(ns("conf_omitir"),     tr("tablas.proveedores.importar.omitir"),
                         class = "btn btn-sm btn-outline-danger"),
            actionButton(ns("conf_reemplazar_todos"), tr("tablas.proveedores.importar.aplicar_todos"),
                         class = "btn btn-sm btn-warning",
                         title = tr("tablas.proveedores.importar.aplicar_todos_ayuda"))
          )
        )
      )
    })

    .advance_conflict <- function(decision) {
      ud   <- upload_data_rv()
      conf <- ud$rows[.es_existente(ud$rows$.estado), , drop = FALSE]
      idx  <- conflict_idx_rv()
      if (idx > nrow(conf)) return()
      nc   <- conf$no_cuenta[idx]
      dec  <- conflict_decisions()
      dec[[nc]] <- decision
      conflict_decisions(dec)
      conflict_idx_rv(idx + 1L)
    }

    observeEvent(input$conf_conservar,  { .advance_conflict("conservar") },  ignoreInit = TRUE)
    observeEvent(input$conf_reemplazar, { .advance_conflict("reemplazar") }, ignoreInit = TRUE)
    observeEvent(input$conf_omitir,     { .advance_conflict("omitir") },     ignoreInit = TRUE)

    # Bulk-resolve all remaining unresolved conflicts as "reemplazar"
    observeEvent(input$conf_reemplazar_todos, {
      ud <- upload_data_rv()
      if (is.null(ud)) return()
      conf <- ud$rows[.es_existente(ud$rows$.estado), , drop = FALSE]
      if (!nrow(conf)) return()
      dec <- conflict_decisions()
      for (nc in conf$no_cuenta) if (is.null(dec[[nc]])) dec[[nc]] <- "reemplazar"
      conflict_decisions(dec)
      conflict_idx_rv(nrow(conf) + 1L)
      n_bulk <- sum(vapply(names(dec), function(k) dec[[k]] == "reemplazar", logical(1)))
      showNotification(tr("tablas.proveedores.importar.aplicar_todos_hecho", n = n_bulk),
                       type = "message", duration = 4)
    }, ignoreInit = TRUE)

    # Stage 5 — Final summary
    output$stage5_ui <- renderUI({
      ud <- upload_data_rv()
      if (is.null(ud)) return(NULL)
      rows <- ud$rows
      n_de <- function(e) sum(rows$.estado == e)
      n_listo <- n_de("listo"); n_incom <- n_de("incompleto"); n_dup <- n_de("duplicado")
      n_rev   <- n_de("revisar"); n_igual <- n_de("sin_cambios")
      exist   <- rows[.es_existente(rows$.estado), , drop = FALSE]
      dec     <- conflict_decisions()
      conf_pending <- sum(vapply(exist$no_cuenta, function(nc) is.null(dec[[nc]]), logical(1)))
      aplica  <- vapply(exist$no_cuenta, function(nc) identical(dec[[nc]], "reemplazar"), logical(1))
      n_alias <- sum(aplica & exist$.alias_vinculos > 0L)
      n_aplicar <- sum(aplica) - if (cambiar_alias_rv()) 0L else n_alias

      n_to_import <- n_listo +
        (if (incluir_incompletos_rv()) n_incom else 0L) +
        (if (incluir_duplicados_rv())  length(unique(rows$no_cuenta[rows$.estado == "duplicado"])) else 0L) +
        n_aplicar

      # One line under the review (T09): the counts, then Cancelar /
      # Importar at the right; the options below it. The note "nothing is
      # saved until Importar" is the title's bubble.
      div(class = "prov-resumen border-top pt-2 mt-1",
        div(class = "d-flex align-items-center column-gap-3",
         div(class = "d-flex flex-wrap align-items-center column-gap-3 flex-grow-1", style = "min-width: 0;",
          tags$strong(title = tr("tablas.proveedores.ui.resumen.nota"),
                      tagList(icon("check-circle"), " ", tr("tablas.proveedores.ui.resumen.titulo"), " ", icon("circle-info", class = "text-muted small"))),
          div(hd_icono("circle-check", "verde"), tr_n("tablas.proveedores.ui.resumen.listos", n_listo)),
          if (nrow(exist) > 0)
            div(hd_icono("circle", "oro"), tr("tablas.proveedores.importar.resumen_existentes", n = nrow(exist), resueltos = length(dec)))
          else NULL,
          if (n_igual > 0) div(hd_icono("circle-minus"), tr("tablas.proveedores.importar.resumen_sin_cambios", n = n_igual)) else NULL,
          if (n_rev > 0)
            div(class = "text-danger", hd_icono("ban", "rojo"), tr("tablas.proveedores.importar.resumen_revisar", n = n_rev))
          else NULL,
          if (n_incom > 0)
            div(hd_icono("triangle-exclamation", "ambar"), tr_n("tablas.proveedores.ui.resumen.incompletos", n_incom))
          else NULL,
          if (n_dup > 0)
            div(hd_icono("circle", "rojo"), tr_n("tablas.proveedores.ui.resumen.duplicados", n_dup))
          else NULL),
          div(class = "ms-auto d-flex gap-2 flex-shrink-0",
            actionButton(ns("cancelar_upload"), tr("comun.cancelar"),
                         class = "btn btn-sm btn-outline-secondary"),
            if (conf_pending == 0)
              actionButton(ns("confirmar_upload"),
                           tagList(icon("file-import"),
                                   " ", tr_n("tablas.proveedores.ui.resumen.importar", n_to_import)),
                           class = "btn btn-sm btn-primary")
            else NULL)
        ),
        div(class = "d-flex flex-wrap column-gap-4 prov-resumen-opciones",
        if (n_incom > 0)
          checkboxInput(ns("incluir_incompletos"), tr("tablas.proveedores.ui.resumen.incluir_incompletos"),
                        value = incluir_incompletos_rv())
        else NULL,
        if (n_dup > 0)
          checkboxInput(ns("incluir_duplicados"),
                        tr_n("tablas.proveedores.ui.resumen.incluir_duplicados", n_dup),
                        value = incluir_duplicados_rv())
        else NULL,
        if (n_alias > 0)
          checkboxInput(ns("cambiar_alias"), tr_n("tablas.proveedores.importar.cambiar_alias", n_alias),
                        value = cambiar_alias_rv())
        else NULL),
        if (conf_pending > 0)
          div(class = "alert alert-warning small mt-2 mb-1",
              tr_n("tablas.proveedores.ui.resumen.conflictos", conf_pending))
        else NULL
      )
    })

    .limpiar_carga <- function() {
      upload_data_rv(NULL)
      conflict_decisions(list())
      conflict_idx_rv(1L)
      incluir_incompletos_rv(FALSE)
      incluir_duplicados_rv(FALSE)
      cambiar_alias_rv(FALSE)
    }

    observeEvent(input$ui_pintada, .limpiar_carga(), ignoreInit = TRUE)

    observeEvent(input$cancelar_upload, {
      .limpiar_carga()
      shinyjs::reset(ns("excel_file"))
    }, ignoreInit = TRUE)

    observeEvent(input$confirmar_upload, {
      if (!.puede_editar()) return()
      ud   <- upload_data_rv()
      if (is.null(ud)) return()
      res <- prov_aplicar(ud$rows, get_provs(), get_inac(), decisiones = conflict_decisions(), opciones = list(
        tipo = ud$tipo, empresa = ud$empresa, moneda = input$excel_moneda %||% base_moneda(),
        incluir_incompletos = incluir_incompletos_rv(), incluir_duplicados = incluir_duplicados_rv(),
        cambiar_alias = cambiar_alias_rv(), lote = uuid::UUIDgenerate()))
      n_imp <- res$nuevos + res$actualizados + res$movidos
      if (n_imp == 0L) {
        showNotification(tr("tablas.proveedores.importar.nada"), type = "warning")
        return()
      }
      # The list that receives moved providers is written first: if the second
      # write fails they are left in both lists rather than in neither.
      orden <- if (ud$tipo == "activos") c("activos", "inactivos") else c("inactivos", "activos")
      saved <- tryCatch({
        for (lista in orden) if (isTRUE(res[[paste0("cambia_", lista)]]))
          if (lista == "activos") set_provs(res$activos) else set_inac(res$inactivos)
        TRUE
      }, error = function(e) { message("[PROV] import failed: ", conditionMessage(e)); e })
      resumen <- tr("tablas.proveedores.importar.hecho", nuevos = res$nuevos,
                    actualizados = res$actualizados, movidos = res$movidos)
      if (!isTRUE(saved)) {
        showNotification(tr("tablas.proveedores.importar.error_guardar"), type = "error", duration = 8)
        tryCatch(log_action(
          user        = tryCatch(shared$current_user(), error = function(e) "system"),
          module      = "proveedores",
          action      = "importar_proveedores_fallido",
          description = paste0("Falló al guardar la importación (", resumen, "): ", conditionMessage(saved)),
          client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
          viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
        ), error = function(e) NULL)
        return()
      }
      tryCatch(log_action(
        user        = tryCatch(shared$current_user(), error = function(e) "system"),
        module      = "proveedores",
        action      = "importar_proveedores",
        description = paste0("Importación de Excel: ", resumen),
        client_id             = tryCatch(shared$effective_client_id(), error = function(e) NULL),
        viewer_home_client_id = tryCatch(shared$home_client_id(),      error = function(e) NULL)
      ), error = function(e) NULL)
      .limpiar_carga()
      showNotification(resumen, type = "message", duration = 5)
    }, ignoreInit = TRUE)

    # ==========================================================================
    # INACTIVOS TAB
    # ==========================================================================
    reactivar_id_rv <- reactiveVal(NULL)

    # Inactive providers (hd_table, class D, without selection: nothing used
    # it). 🔄 opens today's "Activo por" modal; ✕ confirms in the bar.
    inactivos_datos <- reactive({
      inac <- get_inac()
      if (is.null(inac) || !is.data.frame(inac)) inac <- .schema_proveedores()
      activo <- inac[["activo"]]
      inac <- inac[!is.na(activo) & activo %in% FALSE, , drop = FALSE]
      col  <- function(n) .prov_col(inac, n)
      data.frame(
        id        = col("id"),
        nombre    = col("nombre"),
        alias     = col("alias"),
        banco     = .prov_banco_mostrar(col("banco")),
        no_cuenta = col("no_cuenta"),
        rfc       = col("rfc"),
        moneda    = .prov_moneda_mostrar(col("moneda")),   # CM49, missed here (T142)
        # T142: what reactivating it would bring back.
        status    = .prov_estado_pago(col("nombre"), col("clabe"), col("banco"), col("moneda")),
        .acciones = rep(if (.puede_ver_escritura()) "reactivar,eliminar" else "", nrow(inac)),
        stringsAsFactors = FALSE
      )
    })

    inactivos <- hd_table_server(
      "inactivos", tabla = "proveedores_inactivos", datos = inactivos_datos,
      columnas = list(
        col_texto("nombre",    "tablas.proveedores.nombre"),
        col_texto("alias",     "tablas.proveedores.alias"),
        col_texto("banco",     "tablas.proveedores.banco"),
        col_texto("no_cuenta", "tablas.proveedores.no_cuenta", recorte = FALSE),
        col_texto("rfc",       "tablas.proveedores.rfc", recorte = FALSE),
        col_texto("moneda",    "tablas.proveedores.moneda", recorte = FALSE),
        col_insignia("status", "tablas.proveedores.estado", mapa = PROV_ESTADO_PAGO)
      ),
      filtros       = list(list(campo = "status"), list(campo = "moneda")),
      acciones_fila = c("reactivar", "eliminar"),
      vacio         = "tablas.proveedores.vacio_inactivos"
    )

    observeEvent(inactivos$accion(), {
      a  <- inactivos$accion()
      id <- a$ids[1]
      switch(a$accion,
        reactivar = .pedir_reactivar(id),
        eliminar  = .eliminar_inactivo(id),
        NULL)
    })
    # 🔄: asks for "Activo por"; the confirm acts on the id kept here.
    .pedir_reactivar <- function(id) {
      if (!.puede_editar()) return()
      reactivar_id_rv(id)
      showModal(modalDialog(
        title = tagList(icon("rotate"), " ", tr("tablas.proveedores.ui.reactivar.titulo")),
        size = "s", easyClose = TRUE,
        footer = tagList(
          modalButton(tr("comun.cancelar")),
          actionButton(ns("prov_confirm_reactivar"),
                       tagList(icon("rotate"), " ", tr("tablas.proveedores.ui.reactivar.boton")),
                       class = "btn btn-success")
        ),
        tags$label(tr("tablas.proveedores.ui.reactivar.activo_por"), class = "form-label fw-semibold"),
        selectInput(ns("prov_reactivar_hasta"), NULL,
                    choices = stats::setNames(c("indefinido", "48h", "1s", "1m", "1a"),
                      c(tr("tablas.proveedores.ui.reactivar.indefinido"), tr("tablas.proveedores.ui.reactivar.48h"), tr("tablas.proveedores.ui.reactivar.1s"),
                        tr("tablas.proveedores.ui.reactivar.1m"), tr("tablas.proveedores.ui.reactivar.1a"))),
                    selected = "indefinido", width = "100%")
      ))
    }

    observeEvent(input$prov_confirm_reactivar, {
      if (!.puede_editar()) return()
      pid <- reactivar_id_rv()
      inac <- get_inac()
      row  <- inac[inac$id == pid, ]
      if (!nrow(row)) { removeModal(); return() }

      ah  <- parse_activo_hasta(input$prov_reactivar_hasta %||% "indefinido", hoy_cliente(shared))   # T131 A6
      row$activo       <- TRUE
      row$activo_hasta <- ah
      row$updated_at   <- as.character(Sys.time())

      updated_inac <- inac[inac$id != pid, ]
      current_provs <- get_provs()
      updated_provs <- dplyr::bind_rows(current_provs, row)

      # Active list first (the one that receives it): if the second write
      # fails the provider is left in both lists rather than in neither.
      guardado <- .guardar("reactivar_proveedor", "Falló al reactivar el proveedor", pid,
                           function() { set_provs(updated_provs); set_inac(updated_inac) })
      reactivar_id_rv(NULL)
      removeModal()
      if (!guardado) return()
      showNotification(tr("tablas.proveedores.aviso.reactivado"), type = "message", duration = 2)
    }, ignoreInit = TRUE)

    # ✕ on an inactive one (already confirmed in the table's bar).
    .eliminar_inactivo <- function(id) {
      if (!.puede_editar()) return()
      inac <- get_inac()
      updated <- inac[inac$id != id, ]
      if (!.guardar("eliminar_proveedor_inactivo", "Falló al eliminar el proveedor inactivo", id,
                    function() set_inac(updated))) return()
      showNotification(tr("tablas.proveedores.aviso.eliminado_permanente"), type = "message", duration = 2)
    }

  }) # end moduleServer
}
