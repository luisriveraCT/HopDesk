# =============================================================================
# R/visor_documentos.R  (T153)
# One document viewer for Requisiciones' evidence and Pasivos' documents, saved
# or still waiting to be saved: tapping a card opens it here instead of
# downloading it.
#   PDF     the browser's own viewer in an <iframe> (#view=FitH: zoom, search
#           and print come with it). The bytes go by a URL of THIS session
#           (session$registerDataObj, served inline as application/pdf): never
#           base64 over the websocket, never a file on a public path. Opening
#           another document or closing replaces the object, so one per viewer.
#   Image   the same URL in an <img> (stored images were re-encoded on upload).
#   XLSX    the first sheet (a selector when there are more), read with readxl
#           as plain cells, in hd_table "evidencia_excel": at most 500 rows x
#           30 columns, with a notice when it was cut.
#   DOCX    the text of the paragraphs (xml2, word/document.xml), as plain text
#           -- never the file's HTML or formatting -- capped.
#   Table   a pasted table (its cells), in the same hd_table.
#   Other   type, name and "Descargar".
# Always: "Descargar" (the caller's own download: an attachment, as before) and
# Esc / "← Volver" to close.
# Cost: S3 is read only when a document is opened, and kept per session for
# the last VISOR_CACHE documents (at most VISOR_CACHE_BYTES), like the
# thumbnails. No new packages: readxl (global.R) and xml2 (adjuntos_*) are
# already the app's. A part of an xlsx/docx that unzips to more than
# VISOR_MAX_PARTE is not previewed (zip bomb): "download it" instead.
# =============================================================================

VISOR_MAX_FILAS    <- 500L
VISOR_MAX_COLS     <- 30L
VISOR_MAX_PARRAFOS <- 2000L
VISOR_MAX_TEXTO    <- 100000L        # characters of a docx's text
VISOR_MAX_PARTE    <- 25 * 1024^2    # one xlsx/docx part, unzipped
VISOR_CACHE        <- 4L             # documents kept per viewer and session
VISOR_CACHE_BYTES  <- 20 * 1024^2

# A preview that cannot be made: its message key travels as the message.
.visor_error <- function(clave)
  stop(structure(class = c("visor_error", "error", "condition"), list(message = clave, call = NULL)))

# What the viewer does with a document: list(bytes, ext, nombre[, mime]) or a
# table list(clase = "tabla", celdas, encabezado, nombre).
visor_tipo <- function(doc) {
  if (identical(doc$clase, "tabla")) return("tabla")
  ext <- tolower(as.character(doc$ext %||% "")[1])
  if (is.na(ext)) ext <- ""
  if (ext == "pdf") "pdf" else if (ext %in% c("png", "jpg", "jpeg", "webp")) "imagen"
  else if (ext %in% c("xlsx", "docx")) ext else "otro"
}

# A zip's list of parts, or NULL. `tf`: the bytes already written to a file.
.visor_zip_lista <- function(tf) {
  l <- tryCatch(utils::unzip(tf, list = TRUE), error = function(e) NULL)
  if (is.data.frame(l) && nrow(l)) l else NULL
}

# One cell from readxl's col_types = "list", as the text to show.
.visor_celda <- function(v) {
  if (is.null(v) || !length(v) || (length(v) == 1L && is.na(v))) return("")
  if (inherits(v, "POSIXct")) {
    # The spreadsheet's own wall clock, as typed in the file: an XLSX cell
    # carries no zone (readxl hands it over as UTC), so it is shown as is,
    # never converted to anyone's zone -- not one of our times (CM27).
    lt <- as.POSIXlt(v, tz = "UTC")
    dia <- format(lt, "%Y-%m-%d")
    if (lt$hour == 0L && lt$min == 0L && lt$sec == 0) return(dia)
    return(sprintf("%s %02d:%02d", dia, lt$hour, lt$min))
  }
  if (is.numeric(v)) return(format(v, digits = 15, scientific = FALSE, trim = TRUE))
  as.character(v)[1]
}

# XLSX -> list(hojas, hoja, celdas = character matrix, numericas, mas_filas,
# mas_cols). `hoja`: a sheet name (the first when NULL or unknown).
visor_xlsx <- function(bytes, hoja = NULL) {
  if (!is.raw(bytes)) .visor_error("comun.visor.error_leer")
  tf <- tempfile(fileext = ".xlsx"); on.exit(unlink(tf), add = TRUE)
  writeBin(bytes, tf)
  lista <- .visor_zip_lista(tf)
  if (is.null(lista) || !"xl/workbook.xml" %in% lista$Name) .visor_error("comun.visor.error_leer")
  partes <- grepl("^xl/(worksheets/[^/]+\\.xml|sharedStrings\\.xml)$", lista$Name)
  if (any(!is.finite(lista$Length[partes]) | lista$Length[partes] > VISOR_MAX_PARTE)) .visor_error("comun.visor.muy_grande")
  hojas <- tryCatch(readxl::excel_sheets(tf), error = function(e) character())
  if (!length(hojas)) .visor_error("comun.visor.error_leer")
  if (is.null(hoja) || !hoja %in% hojas) hoja <- hojas[1]
  crudo <- tryCatch(suppressWarnings(suppressMessages(readxl::read_excel(tf, sheet = hoja, col_names = FALSE,
             col_types = "list", .name_repair = "minimal",
             range = readxl::cell_limits(c(1L, 1L), c(VISOR_MAX_FILAS + 1L, VISOR_MAX_COLS + 1L))))),
             error = function(e) NULL)
  if (is.null(crudo)) .visor_error("comun.visor.error_leer")
  nr <- nrow(crudo); nc <- ncol(crudo)
  m <- matrix("", nrow = nr, ncol = nc)
  num <- matrix(FALSE, nrow = nr, ncol = nc)
  for (j in seq_len(nc)) {
    col <- crudo[[j]]
    m[, j] <- vapply(col, .visor_celda, character(1))
    num[, j] <- vapply(col, function(v) is.numeric(v) && length(v) == 1L && !is.na(v), logical(1))
  }
  # readxl pads the range: drop the empty rows and columns around the data.
  nz <- nzchar(m); dim(nz) <- dim(m)   # nzchar() drops the dimensions
  llenas_f <- which(rowSums(nz) > 0L); llenas_c <- which(colSums(nz) > 0L)
  if (!length(llenas_f)) {
    m <- matrix("", 0L, 0L); num <- matrix(FALSE, 0L, 0L)
  } else {
    f <- seq(min(llenas_f), max(llenas_f)); cc <- seq(min(llenas_c), max(llenas_c))
    m <- m[f, cc, drop = FALSE]; num <- num[f, cc, drop = FALSE]
  }
  mas_f <- nrow(m) > VISOR_MAX_FILAS; mas_c <- ncol(m) > VISOR_MAX_COLS
  if (mas_f) { m <- m[seq_len(VISOR_MAX_FILAS), , drop = FALSE]; num <- num[seq_len(VISOR_MAX_FILAS), , drop = FALSE] }
  if (mas_c) { m <- m[, seq_len(VISOR_MAX_COLS), drop = FALSE]; num <- num[, seq_len(VISOR_MAX_COLS), drop = FALSE] }
  # A column is numeric when every filled cell below the first row is a number.
  numericas <- vapply(seq_len(ncol(m)), function(j) {
    cuerpo <- if (nrow(m) > 1L) 2:nrow(m) else integer()
    llenas <- cuerpo[nzchar(m[cuerpo, j])]
    length(llenas) > 0L && all(num[llenas, j])
  }, logical(1))
  list(hojas = hojas, hoja = hoja, celdas = m, numericas = numericas, mas_filas = mas_f, mas_cols = mas_c)
}

# DOCX -> list(parrafos = character, recortado). Only the runs' text: <w:t>,
# a tab or a line break inside a run; nothing else of the file is used.
visor_docx <- function(bytes) {
  if (!is.raw(bytes)) .visor_error("comun.visor.error_leer")
  tf <- tempfile(fileext = ".docx"); on.exit(unlink(tf), add = TRUE)
  writeBin(bytes, tf)
  lista <- .visor_zip_lista(tf)
  i <- if (is.null(lista)) integer() else which(lista$Name == "word/document.xml")
  if (length(i) != 1L) .visor_error("comun.visor.error_leer")
  if (!is.finite(lista$Length[i]) || lista$Length[i] > VISOR_MAX_PARTE) .visor_error("comun.visor.muy_grande")
  crudo <- tryCatch({
    con <- unz(tf, "word/document.xml", open = "rb")
    tryCatch(readBin(con, "raw", n = lista$Length[i] + 1L), finally = close(con))
  }, error = function(e) NULL)
  doc <- if (is.null(crudo)) NULL else tryCatch(xml2::read_xml(crudo, options = "NONET"), error = function(e) NULL)
  if (is.null(doc)) .visor_error("comun.visor.error_leer")
  # Paragraphs and, only inside a run, text / tab / break -- in document order
  # (a union of node sets comes sorted). A tab stop in a paragraph's
  # properties is not a run's tab, so it is not picked.
  nodos <- xml2::xml_find_all(doc, paste0("//*[local-name()='body']//*[local-name()='p'] | ",
    "//*[local-name()='body']//*[local-name()='r']/*[local-name()='t' or local-name()='tab' or local-name()='br' or local-name()='cr']"))
  if (!length(nodos)) return(list(parrafos = character(), recortado = FALSE))
  nom <- xml2::xml_name(nodos)
  pieza <- ifelse(nom == "t", xml2::xml_text(nodos), ifelse(nom == "tab", "\t", ifelse(nom %in% c("br", "cr"), "\n", "")))
  idx <- cumsum(nom == "p")
  keep <- idx > 0L
  parrafos <- vapply(split(pieza[keep], factor(idx[keep], levels = seq_len(max(idx)))), paste, character(1), collapse = "")
  parrafos <- unname(parrafos)
  # Runs of empty paragraphs become one; none at the start or the end.
  vacio <- !nzchar(trimws(parrafos))
  parrafos <- parrafos[!(vacio & c(TRUE, utils::head(vacio, -1L)))]
  while (length(parrafos) && !nzchar(trimws(parrafos[length(parrafos)]))) parrafos <- parrafos[-length(parrafos)]
  recortado <- FALSE
  if (length(parrafos) > VISOR_MAX_PARRAFOS) { parrafos <- parrafos[seq_len(VISOR_MAX_PARRAFOS)]; recortado <- TRUE }
  acum <- cumsum(nchar(parrafos))
  if (length(acum) && acum[length(acum)] > VISOR_MAX_TEXTO) {
    k <- which(acum > VISOR_MAX_TEXTO)[1]
    parrafos <- parrafos[seq_len(k)]
    parrafos[k] <- substr(parrafos[k], 1L, max(0L, nchar(parrafos[k]) - (acum[k] - VISOR_MAX_TEXTO)))
    recortado <- TRUE
  }
  list(parrafos = parrafos, recortado = recortado)
}

# The MIME the URL serves, judged by the bytes (never by the name), or NULL.
.visor_mime <- function(bytes, tipo) {
  if (!is.raw(bytes)) return(NULL)
  if (identical(tipo, "pdf")) return(if (.adj_empieza(bytes, charToRaw("%PDF-"))) "application/pdf" else NULL)
  t <- adjunto_tipo_por_bytes(bytes)
  if (identical(tipo, "imagen") && t %in% c("png", "jpg", "webp")) return(ADJ_TIPOS[[t]]$mime)
  NULL
}

# The URL's response (session$registerDataObj's filter): the bytes inline,
# with their MIME, never sniffed, never cached. No object: 404.
.visor_respuesta <- function(datos, req) {
  if (is.null(datos) || !is.raw(datos$bytes) || is.null(datos$mime))
    return(shiny::httpResponse(404L, "text/plain", "", headers = list("Cache-Control" = "no-store")))
  shiny::httpResponse(200L, datos$mime, datos$bytes, headers = list(
    "Content-Disposition" = sprintf('inline; filename="%s"', datos$archivo %||% "documento"),
    "X-Content-Type-Options" = "nosniff",
    "Cache-Control" = "no-store, private",
    "Referrer-Policy" = "no-referrer"))
}

# A file name safe for a header: ASCII letters, digits, . _ - only.
.visor_archivo <- function(doc) {
  n <- sub("\\.[A-Za-z0-9]+$", "", as.character(doc$nombre %||% "documento")[1])
  n <- gsub("[^A-Za-z0-9._-]+", "_", iconv(n, to = "ASCII//TRANSLIT", sub = "_") %||% "documento")
  if (is.na(n) || !nzchar(n)) n <- "documento"
  paste0(substr(n, 1L, 80L), ".", tolower(doc$ext %||% "bin"))
}

# Esc closes the open viewer (and only it: the modal under it stays). Once
# per page; HTML(): tags$script() would escape "&&".
.visor_js_esc <- htmltools::HTML(paste0(
  "if (!window.hdVisorEsc) { window.hdVisorEsc = true; document.addEventListener('keydown', function (e) {",
  " if (e.key !== 'Escape') return; var ps = document.querySelectorAll('.hdvis'), p = null;",
  " for (var i = ps.length - 1; i >= 0; i--) if (ps[i].offsetParent !== null) { p = ps[i]; break; }",
  " if (!p) return; var c = p.querySelector('.hdvis-cerrar'); if (!c) return;",
  " e.preventDefault(); e.stopPropagation(); c.click(); }, true); }"))

visor_documento_ui <- function(id) shiny::uiOutput(shiny::NS(id, "panel"))

# The viewer's server. Returns list(abrir, cerrar, actual).
#   abrir(clave, traer, descargable = TRUE): `traer()` gives the document
#     (S3 read, only when not in this session's cache; clave NULL = not
#     cached: a file waiting to be saved, already in memory).
#   descargar(doc): the caller's download (an attachment, as before).
#   registrar(nombre, datos, filtro): session$registerDataObj (tests pass theirs).
visor_documento_server <- function(id, descargar = NULL, registrar = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    reg <- registrar %||% function(nombre, datos, filtro) session$registerDataObj(nombre, datos, filtro)
    objeto <- ns("doc")   # one object per viewer: a new document replaces it
    cache <- new.env(parent = emptyenv()); orden <- character()
    actual <- shiny::reactiveVal(NULL)
    enc <- shiny::reactiveVal(TRUE)

    guardar <- function(clave, doc) {
      assign(clave, doc, envir = cache)
      orden <<- c(setdiff(orden, clave), clave)
      tam <- function() sum(vapply(orden, function(k) length(cache[[k]]$bytes %||% raw()), numeric(1)))
      while (length(orden) > 1L && (length(orden) > VISOR_CACHE || tam() > VISOR_CACHE_BYTES)) {
        rm(list = orden[1], envir = cache); orden <<- orden[-1]
      }
    }
    soltar <- function() tryCatch(reg(objeto, NULL, .visor_respuesta), error = function(e) NULL)

    preparar <- function(doc, hoja = NULL) {
      tipo <- visor_tipo(doc)
      est <- list(tipo = tipo, nombre = as.character(doc$nombre %||% "")[1], ext = doc$ext %||% "",
                  descargable = isTRUE(doc$descargable) && is.raw(doc$bytes))
      r <- tryCatch(switch(tipo,
        pdf = , imagen = {
          mime <- .visor_mime(doc$bytes, tipo)
          if (is.null(mime)) .visor_error("comun.visor.error_leer")
          list(url = reg(objeto, list(bytes = doc$bytes, mime = mime, archivo = .visor_archivo(doc)), .visor_respuesta))
        },
        xlsx = visor_xlsx(doc$bytes, hoja),
        docx = visor_docx(doc$bytes),
        tabla = {
          if (!is.matrix(doc$celdas)) .visor_error("comun.visor.error_leer")
          list(celdas = doc$celdas, encabezado = isTRUE(doc$encabezado), numericas = doc$numericas)
        },
        list()), error = function(e) {
          if (!inherits(e, "visor_error")) message("[visor] vista previa falló (", tipo, "): ", conditionMessage(e))
          list(error = if (inherits(e, "visor_error")) conditionMessage(e) else "comun.visor.error_leer")
        })
      if (!tipo %in% c("pdf", "imagen") || !is.null(r$error)) soltar()
      c(est, r)
    }

    abrir <- function(clave = NULL, traer, descargable = TRUE) {
      doc <- if (!is.null(clave) && exists(clave, envir = cache, inherits = FALSE)) cache[[clave]] else NULL
      if (is.null(doc)) {
        doc <- tryCatch(traer(), error = function(e) { message("[visor] no se pudo leer: ", conditionMessage(e)); NULL })
        if (is.null(doc)) { shiny::showNotification(tr("comun.visor.error_traer"), type = "error"); return(invisible(FALSE)) }
        if (!is.null(clave)) guardar(clave, doc)
      }
      doc$descargable <- isTRUE(descargable)
      est <- preparar(doc)
      enc(if (identical(est$tipo, "tabla")) isTRUE(est$encabezado) else TRUE)
      actual(c(est, list(doc = doc)))
      invisible(TRUE)
    }
    cerrar <- function() { if (!is.null(shiny::isolate(actual()))) { actual(NULL); soltar() }; invisible(TRUE) }

    shiny::observeEvent(input$cerrar, cerrar())
    shiny::observeEvent(input$hoja, {
      a <- actual()
      if (is.null(a) || !identical(a$tipo, "xlsx") || identical(input$hoja, a$hoja)) return()
      enc(TRUE)
      actual(c(preparar(a$doc, input$hoja), list(doc = a$doc)))
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$descargar, {
      a <- actual()
      if (is.null(a) || !isTRUE(a$descargable) || is.null(descargar)) return()
      descargar(a$doc)
    })

    con_tabla <- function(a) !is.null(a) && a$tipo %in% c("xlsx", "tabla") && is.null(a$error) && is.matrix(a$celdas) && nrow(a$celdas) > 0L
    t_vis <- hd_table_server("tabla", tabla = "evidencia_excel",
      datos = shiny::reactive({ a <- actual(); if (!con_tabla(a)) NULL else .reqm_pegada(a$celdas, enc(), a$numericas)$datos }),
      columnas = shiny::reactive({ a <- actual(); shiny::req(con_tabla(a)); .reqm_pegada(a$celdas, enc(), a$numericas)$columnas }),
      encabezado = enc,
      aviso = shiny::reactive({
        a <- actual()
        if (is.null(a) || !isTRUE(a$mas_filas) && !isTRUE(a$mas_cols)) return(NULL)
        tr("comun.visor.aviso_recorte", filas = VISOR_MAX_FILAS, columnas = VISOR_MAX_COLS)
      }))
    shiny::observeEvent(t_vis$accion(), {
      a <- t_vis$accion()
      if (identical(a$accion, "encabezado")) enc(identical(a$ids, "si"))
    })

    output$panel <- shiny::renderUI({
      a <- actual()
      if (is.null(a)) return(NULL)
      etiqueta <- if (identical(a$tipo, "tabla")) tr("comun.visor.tipo_tabla") else toupper(a$ext %||% "")
      cab <- htmltools::div(class = "hdvis-cab",
        htmltools::tags$span(class = "hdreq-ev-tipo", etiqueta),
        htmltools::tags$span(class = "hdvis-nombre", title = a$nombre, a$nombre),
        if (identical(a$tipo, "xlsx") && length(a$hojas) > 1L)
          shiny::selectInput(ns("hoja"), NULL, choices = a$hojas, selected = a$hoja, width = "170px", selectize = FALSE),
        if (isTRUE(a$descargable))
          shiny::actionButton(ns("descargar"), tr("comun.visor.descargar"), class = "btn btn-outline-secondary btn-sm"),
        shiny::actionLink(ns("cerrar"), paste("←", tr("comun.visor.volver")), class = "hdvis-cerrar"))
      cuerpo <- if (!is.null(a$error)) {
        htmltools::div(class = "alert alert-warning py-1 small mb-0", tr(a$error))
      } else switch(a$tipo,
        pdf = htmltools::tags$iframe(src = paste0(a$url %||% "", "#view=FitH"), class = "hdvis-pdf", title = a$nombre),
        imagen = htmltools::tags$img(src = a$url %||% "", class = "hdvis-img", alt = a$nombre),
        xlsx = , tabla = if (con_tabla(a)) hd_table_ui(ns("tabla"), alto = "420px")
                         else htmltools::div(class = "text-muted small", tr("comun.visor.hoja_vacia")),
        docx = if (!length(a$parrafos)) htmltools::div(class = "text-muted small", tr("comun.visor.sin_texto")) else
          htmltools::tagList(
            htmltools::div(class = "hdvis-texto", lapply(a$parrafos, function(p) htmltools::tags$p(p))),
            if (isTRUE(a$recortado)) htmltools::div(class = "text-muted small mt-1", tr("comun.visor.texto_recortado"))),
        htmltools::div(class = "hdvis-otro text-muted small", tr("comun.visor.sin_vista")))
      htmltools::div(class = "hdvis", role = "region", `aria-label` = a$nombre, cab, cuerpo,
        htmltools::tags$script(.visor_js_esc),
        htmltools::tags$script(htmltools::HTML(sprintf(
          "(function () { var el = document.getElementById('%s'); if (el && el.scrollIntoView) el.scrollIntoView({block: 'nearest'}); })();",
          ns("panel")))))
    })

    # Closed it is NULL: not suspending it costs nothing, and inside Pasivos'
    # <details> a suspended output would never wake up (T106).
    shiny::outputOptions(output, "panel", suspendWhenHidden = FALSE)

    list(abrir = abrir, cerrar = cerrar, actual = actual)
  })
}
