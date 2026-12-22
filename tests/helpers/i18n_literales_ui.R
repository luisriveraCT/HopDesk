# =============================================================================
# tests/helpers/i18n_literales_ui.R
# Cadenas que una persona lee y que NO pasan por tr()/tr_n() (I18N, paso 0:
# hopdesk_coord/tablas/tareas/I18N_barrido_paso0.md). Lo usan
# tests/test_i18n_guardian.R y el script del barrido (una sola definición).
#
# i18n_literales_ui(archivos) -> data.frame(archivo, linea, clase, llamada,
#   argumento, texto). Por cada constante de texto de los archivos (parser de
#   R), sube por sus padres y anota la llamada y el argumento con nombre que la
#   contienen. Se descarta lo que va en tr(), log_action(), message() & co.,
#   lo que está en un argumento técnico o de dato y lo que no parece prosa.
#   clase:
#     "ui"          dentro de un constructor de pantalla o de un argumento visible;
#     "dicc_propio" en un argumento es= / en= (un diccionario en el código);
#     "dudosa"      el resto (casi siempre dato: columnas del ERP, bancos...).
# i18n_js_espanol(archivos) -> data.frame(archivo, linea, texto): literales de
#   www/*.js con español fuera de hdT()/hdTn().
#
# Vectorizado: la tabla de padres, el nombre de cada llamada y el argumento de
# cada nodo se calculan una vez por archivo; luego se suben los ancestros de
# todas las cadenas a la vez.
# =============================================================================

I18N_NO_UI_LLAMADAS <- c("tr", "tr_n", "log_action", "message", "warning", "stop", "cat", "print",
  "stopifnot", "packageStartupMessage", "warn", "abort", "signalCondition", "simpleError",
  "simpleCondition", "structure", "Sys.setenv", "Sys.getenv", "library", "require",
  "requireNamespace", "source", "file.path", "readRDS", "saveRDS", "grepl", "grep", "sub", "gsub",
  "regexpr", "gregexpr", "regmatches", "startsWith", "endsWith", "strsplit", "format", "strftime",
  "as.Date", "as.POSIXct", "strptime", "match.arg", "switch", "identical", "%in%", "setdiff",
  "pasivos_log_audit", "writeLines", "sink", "runjs", "HTML", "includeScript",
  "singleton", "getOption", "options", "Sys.time", "trace", "exists", "get", "assign", "do.call",
  "on.exit", "tryCatch", "warning_msg", "escribir", ".log", "log_evento", "logger", "flog.info")
I18N_NO_UI_ARGUMENTOS <- c("description", "action", "module", "class", "style", "id", "inputId", "outputId",
  "onclick", "onchange", "type", "source", "source_method", "target_kind", "target_id", "metric",
  "key", "clave", "evento", "event", "selector", "href", "src", "width", "height", "icon", "lib",
  "fmt", "format", "pattern", "sep", "collapse", "envir", "value_class", "cls", "role",
  "`data-bs-toggle`", "`data-bs-target`", "for", "name", "accept", "column", "col", "align",
  "priority", "domain", "status", "estado", "moneda", "currency", "ledger", "tipo", "kind",
  "filter", "select", "orderby", "notas", "motivo", "border", "fontName", "numFmt", "halign", "by",
  "sel", "sans", "serif", "mono", "foco", "sombra", "campo")
I18N_UI_LLAMADAS <- c("div", "span", "p", "h1", "h2", "h3", "h4", "h5", "h6", "strong", "em", "small", "a", "li",
  "label", "button", "tagList", "actionButton", "actionLink", "textInput", "textAreaInput", "numericInput",
  "selectInput", "selectizeInput", "radioButtons", "checkboxInput", "checkboxGroupInput", "dateInput",
  "dateRangeInput", "fileInput", "passwordInput", "downloadButton", "downloadLink", "modalDialog",
  "showNotification", "showModal", "updateActionButton", "updateSelectInput", "updateSelectizeInput",
  "updateRadioButtons", "updateTextInput", "updateCheckboxInput", "renderText", "renderUI", "helpText",
  "tabPanel", "navbarPage", "navbarMenu", "nav_panel", "card_header", "card", "titlePanel", "column",
  "fluidRow", "wellPanel", "hd_numero_input", "hd_table", "hd_col", "hd_columna", "puede_o_avisa",
  "showToast", "toastr_success", "toastr_error", "sendSweetAlert", "confirmSweetAlert",
  "validate", "need", "hd_aviso", "aviso", "notificar", "renderPrint", "htmlOutput", "uiOutput")
I18N_UI_ARGUMENTOS <- c("label", "title", "placeholder", "choices", "choiceNames", "nombre", "titulo", "texto",
  "header", "footer", "aviso", "msg", "mensaje", "ayuda", "pista", "tooltip", "caption", "subtitulo")
I18N_DICC_ARGUMENTOS <- c("es", "en")
# hd_table's column builders (R/hd_columnas.R): the first argument is the data
# column's name, never shown (the header comes from the `titulo` key).
I18N_COLUMNAS <- c("col_texto", "col_dinero", "col_numero", "col_fecha", "col_fecha_hora", "col_insignia",
  "col_empresa", "col_opcion", "col_casilla", "col_etiqueta")

# Does a string look like text for a person (and not a key, id, CSS, regex...)?
i18n_parece_texto <- function(v) {
  v <- as.character(v)
  tiene  <- grepl("[[:alpha:]]", v)
  tecnico <-
    grepl("^[a-z0-9_.:/$-]+$", v) |
    grepl("^(tablas|comun|panorama|avisos|requisiciones|reporte|ajustes)\\.", v) |
    grepl("[;{}<>]|var\\(|function\\s*\\(|=>|document\\.|\\$\\(|\\bShiny\\.", v) |
    (grepl("^[%#^\\\\\\[(]|\\\\[dswb.]|\\[\\^?", v) & !grepl("[áéíóúñ¿]", v)) |
    grepl("^(btn|form-|text-|d-|col-|row|mb-|mt-|ms-|me-|py-|px-|p-|m-|fw-|small|badge|alert|bg-|fa-|hd-)", v) |
    grepl("^[A-Z0-9_]+$", v) |
    grepl("^https?://|\\.(rds|csv|xlsx|json|js|css|R|png|svg)$", v) |
    # A date format ("%d/%m/%Y", "%d de %B"): its % codes and no word of 3+
    # letters around them ("¿Mover %d proveedores?" is prose).
    (grepl("^%[A-Za-z]|%[YmdHMS]", v) & !grepl("[[:alpha:]]{3,}", gsub("%[A-Za-z]", "", v))) |
    grepl("^[^ ]*_[^ ]*$", v) | grepl("^[A-Za-z]+[a-z][A-Z][A-Za-z]*$", v) |
    grepl("[0-9](px|rem|em|%)\\b|rgba?\\(|^'|^\\.|system-ui", v)
  prosa <- grepl("[áéíóúñÁÉÍÓÚÑ¿¡]", v) | grepl("[[:alpha:]] +[[:alpha:]]", v) |
    grepl("^[A-ZÁÉÍÓÚÑ][a-záéíóúñ]{2,}", v)
  tiene & !tecnico & prosa
}

# The R files that don't parse, with the parser's error. A file that doesn't
# parse has no strings to the scanner, and --actualizar would take its debt as
# paid (TANDA111: a ☰ in a comment of R/ui_components.R): the guardian stops
# on any of these first, and the scanner itself refuses one.
i18n_archivos_rotos <- function(archivos = c("app.R", list.files("R", pattern = "\\.R$", recursive = TRUE, full.names = TRUE))) {
  err <- vapply(archivos, function(f) tryCatch({ parse(f, keep.source = FALSE, encoding = "UTF-8"); "" },
                                               error = function(e) conditionMessage(e)), "", USE.NAMES = FALSE)
  data.frame(archivo = archivos, error = err, stringsAsFactors = FALSE)[nzchar(err), , drop = FALSE]
}

.i18n_un_archivo <- function(f) {
  pd <- tryCatch(utils::getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8")),
                 error = function(e) stop(sprintf("%s no parsea: %s", f, conditionMessage(e)), call. = FALSE))
  if (is.null(pd) || !nrow(pd)) return(NULL)
  s_idx <- which(pd$token == "STR_CONST")
  if (!length(s_idx)) return(NULL)
  val <- vapply(pd$text[s_idx], function(t) tryCatch(as.character(eval(parse(text = t)))[1], error = function(e) ""), "",
                USE.NAMES = FALSE)
  keep <- i18n_parece_texto(trimws(val))   # " Limpiar" after an icon is text too
  if (!any(keep)) return(NULL)
  s_idx <- s_idx[keep]; val <- val[keep]

  n <- nrow(pd)
  pidx <- match(pd$parent, pd$id)                         # row of each node's parent (NA at the top)
  # The call's name: a call expr's first child is an expr holding SYMBOL_FUNCTION_CALL.
  fc <- which(pd$token == "SYMBOL_FUNCTION_CALL")
  llamada <- rep(NA_character_, n)
  f_row <- pidx[fc]                                       # the "function" expr
  c_row <- pidx[f_row]                                    # the call expr
  ok <- !is.na(c_row)
  llamada[c_row[ok]] <- pd$text[fc[ok]]
  # The argument's name of each node: its previous siblings are SYMBOL_SUB, EQ_SUB.
  o <- order(pd$parent, pd$line1, pd$col1)
  po <- pd$parent[o]; to <- pd$token[o]; xo <- pd$text[o]
  arg_o <- rep(NA_character_, n)
  if (n >= 3L) {
    k <- 3:n
    m <- po[k] == po[k - 1L] & po[k] == po[k - 2L] & to[k - 1L] == "EQ_SUB" & to[k - 2L] == "SYMBOL_SUB"
    arg_o[k[m]] <- xo[k[m] - 2L]
  }
  argumento_de <- rep(NA_character_, n); argumento_de[o] <- arg_o

  # Walk up every string at once.
  nodo <- s_idx
  primera <- rep(NA_character_, length(nodo)); arg <- rep(NA_character_, length(nodo))
  vetada <- rep(FALSE, length(nodo)); en_ui <- rep(FALSE, length(nodo))
  repeat {
    p <- pidx[nodo]                                       # NA: already at the top
    if (all(is.na(p))) break
    lp <- llamada[p]
    es_llamada <- !is.na(lp)
    nuevo_arg <- es_llamada & is.na(arg) & !is.na(argumento_de[nodo])
    arg[nuevo_arg] <- argumento_de[nodo][nuevo_arg]
    nueva <- es_llamada & is.na(primera)
    primera[nueva] <- lp[nueva]
    vetada <- vetada | (es_llamada & lp %in% I18N_NO_UI_LLAMADAS)
    en_ui  <- en_ui  | (es_llamada & lp %in% I18N_UI_LLAMADAS)
    nodo <- p
  }
  # A column's name: the string is the first positional argument of col_*().
  e <- pidx[s_idx]; cl <- pidx[e]
  cand <- which(!is.na(cl) & llamada[cl] %in% I18N_COLUMNAS & is.na(argumento_de[e]))
  for (i in cand) {
    hijos <- which(pd$parent == pd$id[cl[i]] & pd$token == "expr")
    hijos <- hijos[order(pd$line1[hijos], pd$col1[hijos])]
    if (length(hijos) >= 2L && hijos[2L] == e[i]) vetada[i] <- TRUE   # [1] is the function's name
  }
  arg[is.na(arg)] <- ""
  queda <- !vetada & !arg %in% I18N_NO_UI_ARGUMENTOS
  if (!any(queda)) return(NULL)
  clase <- ifelse(arg %in% I18N_DICC_ARGUMENTOS, "dicc_propio",
                  ifelse(arg %in% I18N_UI_ARGUMENTOS | en_ui, "ui", "dudosa"))
  data.frame(archivo = f, linea = pd$line1[s_idx], clase = clase, llamada = ifelse(is.na(primera), "", primera),
             argumento = arg, texto = trimws(gsub("\\s+", " ", val)), stringsAsFactors = FALSE)[queda, , drop = FALSE]
}

i18n_literales_ui <- function(archivos = c("app.R", list.files("R", pattern = "\\.R$", recursive = TRUE, full.names = TRUE))) {
  r <- do.call(rbind, lapply(archivos, .i18n_un_archivo))
  if (is.null(r)) data.frame(archivo = character(), linea = integer(), clase = character(), llamada = character(),
                             argumento = character(), texto = character(), stringsAsFactors = FALSE)
  else { rownames(r) <- NULL; r }
}

# www/*.js: a quoted literal with Spanish (accents, ¿ ¡ or common words) that
# is not a hdT()/hdTn() key and is not code. Comments are skipped.
i18n_js_espanol <- function(archivos = list.files("www", pattern = "\\.js$", full.names = TRUE)) {
  archivos <- archivos[!grepl("i18n|\\.min\\.js$", archivos)]
  esp <- "[áéíóúñÁÉÍÓÚÑ¿¡]|\\b(de|del|la|las|los|el|por|para|con|sin|que|una?|guardar|cancelar|cerrar|buscar|eliminar|editar|agregar|fecha|importe|empresa|cargando)\\b"
  out <- lapply(archivos, function(f) {
    x <- readLines(f, warn = FALSE, encoding = "UTF-8")
    x <- sub("\\s//.*$", "", x)                                   # trailing comment
    x[grepl("^\\s*(//|\\*|/\\*)", x)] <- ""                        # comment lines
    m <- gregexpr("(['\"`])((?:\\\\.|(?!\\1).){2,}?)\\1", x, perl = TRUE)
    filas <- lapply(seq_along(x), function(i) {
      if (m[[i]][1] < 0) return(NULL)
      lits <- regmatches(x[i], m[i])[[1]]
      ini <- m[[i]]
      t <- substr(lits, 2L, nchar(lits) - 1L)
      antes <- substring(x[i], pmax(1L, ini - 6L), ini - 1L)
      malo <- !grepl("hdTn?\\($", antes) & grepl(esp, t, perl = TRUE, ignore.case = TRUE) &
        !grepl("[{};<>]|px\\b|rgba|function|=>", t) &
        !grepl("^[a-z0-9 _-]+$", t) & !grepl("\\s\\+\\s|^\\s*\\+|\\+\\s*$", t) &   # class lists, the inside of a ' + x + ' 
        !(grepl("^[\\w.\\-:/#\\[\\]=$ ]*$", t, perl = TRUE) & !grepl("[A-Za-z]+ [a-z]+", t))
      if (!any(malo)) return(NULL)
      data.frame(archivo = f, linea = i, texto = t[malo], stringsAsFactors = FALSE)
    })
    do.call(rbind, filas)
  })
  r <- do.call(rbind, out)
  if (is.null(r)) data.frame(archivo = character(), linea = integer(), texto = character(), stringsAsFactors = FALSE) else r
}
