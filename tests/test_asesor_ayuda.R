# =============================================================================
# tests/test_asesor_ayuda.R -- the advisor's usage help (E3 ayuda paso 0):
# the written guide, the ayuda_hopdesk tool and the session's suggestion
#   1  the guide: each section is «general» or a tab that exists, every
#      {{clave}} is in es and en and has no {n}, no RFC, amounts, e-mails or
#      fixture data; es and en have the same sections (once en exists)
#   2  the sections each tier may ask about = «general» + its visible tabs
#      (menu_visible, the Grupo entries included); none without a user
#   3  the tool: offered with the data tools, its enum = those sections,
#      the text comes with the dictionary's names, it reads nothing of the
#      session (ctx NULL), a tab the user no longer sees is «no_disponible»,
#      a section that is not in the list is invalid input
#   4  the suggestions: each one's section exists, it has es and en text,
#      only those of visible sections; the panel draws the list and the first
# Run from project root:  Rscript tests/test_asesor_ayuda.R
# =============================================================================
cat("=== test_asesor_ayuda ===\n\n")
source("tests/helpers/asesor_base.R")
J <- function(x) jsonlite::fromJSON(x, simplifyVector = FALSE)
ES <- jsonlite::fromJSON("www/i18n/es.json", simplifyVector = FALSE)
EN <- jsonlite::fromJSON("www/i18n/en.json", simplifyVector = FALSE)
PESTANAS <- c(HD_PESTANAS_FINANCIERAS, setdiff(HD_MENU_GRUPO, "GRUPO"))
VACIA <- stats::setNames(list(), character())

cat("== 1. La guia ==\n")
guia <- asesor_guia("es")
ok("1.1 la guia en espanol existe y tiene secciones", is.list(guia) && length(guia) >= 2L)
ok("1.2 cada seccion es general o una pestana que existe", all(names(guia) %in% c("general", PESTANAS)),
   paste(setdiff(names(guia), c("general", PESTANAS)), collapse = ","))
ok("1.3 las secciones son las del registro, en su orden", identical(names(guia), names(ASESOR_AYUDA_SECCIONES)))
ok("1.4 ninguna seccion vacia", all(vapply(guia, function(t) nchar(t) > 200L, logical(1))))
todo <- paste(unlist(guia), collapse = "\n")
claves <- unique(gsub("[{}]", "", regmatches(todo, gregexpr("\\{\\{[^}]*\\}\\}", todo, perl = TRUE))[[1]]))
ok("1.5 cada {{clave}} existe en es", all(claves %in% names(ES)), paste(setdiff(claves, names(ES)), collapse = ","))
ok("1.6 cada {{clave}} existe en en", all(claves %in% names(EN)), paste(setdiff(claves, names(EN)), collapse = ","))
ok("1.7 ninguna clave lleva {n}: la guia no tiene con que llenarlo",
   !any(vapply(claves, function(k) grepl("{", ES[[k]] %||% "", fixed = TRUE), logical(1))))
ok("1.8 sin llaves sueltas ni comentarios en el texto", !grepl("{{", gsub("\\{\\{[A-Za-z0-9_.]+\\}\\}", "", todo), fixed = TRUE) &&
     !grepl("<!--", todo, fixed = TRUE))
ok("1.9 sin RFC, montos ni correos",
   !grepl("\\b[A-Z\u00d1&]{3,4}[0-9]{6}[A-Z0-9]{3}\\b", todo, perl = TRUE) &&
     !grepl("\\$ ?[0-9]|[0-9]{1,3}(,[0-9]{3})+", todo, perl = TRUE) &&
     !grepl("[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[a-z]{2,}", todo, perl = TRUE))
ok("1.10 nada de los datos de las pruebas (nombres, RFC, CLABE)", !length(datos_reales_en(jsonlite::toJSON(todo))))
if (file.exists(file.path(ASESOR_AYUDA_DIR, "guia_hopdesk.en.md"))) {
  ok("1.11 es y en tienen las mismas secciones", identical(names(asesor_guia("en")), names(guia)))
} else {
  ok("1.11 sin guia en ingles todavia: en usa la espanola", identical(names(asesor_guia("en")), names(guia)))
}
ok("1.12 sin archivo: NULL, y entonces ninguna seccion", is.null(asesor_guia("es", dir = tempfile())) &&
     !length(asesor_ayuda_pestanas(usuario_de("finance"), guia = NULL)))

cat("\n== 2. Secciones por nivel ==\n")
for (t in niveles_todos()) {
  u <- usuario_de(t, extra = "can_use_asesor")
  vis <- menu_visible(u, HD_PESTANAS_FINANCIERAS)
  esperadas <- names(ASESOR_AYUDA_SECCIONES)[names(ASESOR_AYUDA_SECCIONES) == "general" |
                                               names(ASESOR_AYUDA_SECCIONES) %in% names(vis)[vis]]
  ok(sprintf("2.%s general + pestanas visibles (%s)", t, paste(asesor_ayuda_pestanas(u), collapse = ",")),
     identical(asesor_ayuda_pestanas(u), esperadas))
}
uc <- usuario_de("compras", extra = "can_use_asesor")
ok("2.compras: general, PAN y REQ, nada de tesoreria", identical(asesor_ayuda_pestanas(uc), c("general", "PAN", "REQ")))
ok("2.sin Usuarios ni Empresas cuando el permiso no esta",
   !any(c("TIERS", "EMP") %in% asesor_ayuda_pestanas(usuario_de("finance", quita = c("can_view_tiers", "can_manage_empresas")))))
ok("2.sin usuario o nivel desconocido: nada", !length(asesor_ayuda_pestanas(NULL)) &&
     !length(asesor_ayuda_pestanas(list(user = "x", tier = "no_existe", permisos = list()))))

cat("\n== 3. La herramienta ==\n")
uf <- usuario_de("finance", extra = "can_use_asesor")
of <- asesor_herramientas_ofrecidas(uf)
ok("3.1 se ofrece junto con las de datos, al final", identical(tail(of, 1), ASESOR_AYUDA_ID) && length(of) > 1L)
ok("3.2 a compras: hoy y la guia", identical(asesor_herramientas_ofrecidas(uc), c("hoy", ASESOR_AYUDA_ID)))
ok("3.3 sin usuario: nada, ni la guia", !length(asesor_herramientas_ofrecidas(NULL)))
d <- J(asesor_json(asesor_definiciones(ASESOR_AYUDA_ID, asesor_ayuda_pestanas(uc))))[[1]]
ok("3.4 definicion estricta, una propiedad requerida, enum = las secciones del usuario",
   isTRUE(d$strict) && identical(unlist(d$input_schema$required), "pestana") && isFALSE(d$input_schema$additionalProperties) &&
     identical(unlist(d$input_schema$properties$pestana$enum), c("general", "PAN", "REQ")))
ok("3.5 la descripcion nombra solo esas secciones", grepl("REQ = ", d$description, fixed = TRUE) && !grepl("BNC = ", d$description, fixed = TRUE))
conv <- asesor_conversacion_nueva(asesor_herramientas_ofrecidas(uc), asesor_ayuda_pestanas(uc))
ok("3.6 la conversacion lleva la guia con el enum del usuario",
   identical(unlist(J(asesor_json(conv$definiciones))[[2]]$input_schema$properties$pestana$enum), c("general", "PAN", "REQ")))
ok("3.7 el sistema le dice cuando usarla", grepl("ayuda_hopdesk", ASESOR_SISTEMA, fixed = TRUE))
corre <- function(p, u = uf, ofrecidas = of) asesor_correr_herramienta(ASESOR_AYUDA_ID, list(pestana = p), ofrecidas, u, NULL, NULL)
r <- corre("PH"); x <- J(r$contenido)
ok("3.8 devuelve la seccion pedida", r$ok && identical(x$herramienta, ASESOR_AYUDA_ID) && identical(x$pestana, "PH"))
ok("3.9 con los nombres del diccionario y sin {{", grepl(tr("tablas.agenda.confirmar_pagos"), x$guia, fixed = TRUE) &&
     !grepl("{{", x$guia, fixed = TRUE))
ok("3.10 no lee la sesion: ctx y tabla NULL bastan", r$ok)
ok("3.11 solo campos de la lista blanca", all(asesor_campos(x) %in% ASESOR_CAMPOS_PERMITIDOS))
ok("3.12 cada seccion visible se puede pedir", all(vapply(asesor_ayuda_pestanas(uf), function(p) corre(p)$ok, logical(1))))
r <- corre("BNC", u = uc, ofrecidas = asesor_herramientas_ofrecidas(uc))
ok("3.13 una pestana que el usuario no ve: no disponible", r$ok && identical(J(r$contenido)$motivo, "pestana_no_visible"))
r <- corre("BORRAR")
ok("3.14 una seccion que no existe: entrada invalida", !r$ok && grepl("entrada_invalida:pestana", r$contenido))
r <- asesor_correr_herramienta(ASESOR_AYUDA_ID, list(pestana = "PH", otra = 1), of, uf, NULL, NULL)
ok("3.15 un campo de mas: entrada invalida", !r$ok && grepl("entrada_invalida:campos", r$contenido))
r <- asesor_correr_herramienta(ASESOR_AYUDA_ID, list(pestana = "PH"), setdiff(of, ASESOR_AYUDA_ID), uf, NULL, NULL)
ok("3.16 no ofrecida en la conversacion: error", !r$ok && grepl("herramienta_no_disponible", r$contenido))
ok("3.17 en ingles: el texto lleva los nombres en ingles",
   grepl(tr("tablas.agenda.confirmar_pagos", idioma = "en"), asesor_ayuda_texto("PH", idioma = "en"), fixed = TRUE))
ok("3.18 su etiqueta de progreso existe en es y en",
   !is.null(ES[[paste0("comun.asesor.herramienta.", ASESOR_AYUDA_ID)]]) && !is.null(EN[[paste0("comun.asesor.herramienta.", ASESOR_AYUDA_ID)]]))

cat("\n== 4. Sugerencias ==\n")
ok("4.1 cada sugerencia apunta a una seccion de la guia", all(ASESOR_SUGERENCIAS$pestana %in% names(ASESOR_AYUDA_SECCIONES)))
ok("4.2 ids unicos y con texto en es y en",
   !anyDuplicated(ASESOR_SUGERENCIAS$id) &&
     all(paste0("comun.asesor.sugerencia.", ASESOR_SUGERENCIAS$id) %in% names(ES)) &&
     all(paste0("comun.asesor.sugerencia.", ASESOR_SUGERENCIAS$id) %in% names(EN)))
ok("4.3 a compras solo las de general, PAN y REQ",
   setequal(asesor_sugerencias(uc), ASESOR_SUGERENCIAS$id[ASESOR_SUGERENCIAS$pestana %in% c("general", "PAN", "REQ")]))
ok("4.4 finance ve varias (entre 8 y 15)", length(asesor_sugerencias(uf)) >= 8L && length(asesor_sugerencias(uf)) <= 15L)
ok("4.5 sin usuario: ninguna, y no se dibuja nada", !length(asesor_sugerencias(NULL)) && is.null(asesor_sugerencia_ui(shiny::NS("ase"), character())))
h <- as.character(asesor_sugerencia_ui(shiny::NS("ase"), asesor_sugerencias(uc)))
lista <- J(gsub("&quot;", "\"", sub('.*data-hd-sugerencias="([^"]*)".*', "\\1", h)))
ok("4.6 el panel lleva la lista completa con sus textos",
   identical(vapply(lista, `[[`, "", "id"), asesor_sugerencias(uc)) &&
     identical(lista[[1]]$texto, tr(paste0("comun.asesor.sugerencia.", lista[[1]]$id))))
ok("4.7 sin JavaScript se ve la primera, con «Prueba:»", grepl(tr("comun.asesor.sugerencia.prueba"), h, fixed = TRUE) &&
     grepl(paste0(">", htmltools::htmlEscape(lista[[1]]$texto), "</button>"), h, fixed = TRUE))
ok("4.8 el clic usa hdAsesor.sugerir y el script la elige al dibujarse",
   grepl("hdAsesor.sugerir(&#39;ase-&#39;)", h, fixed = TRUE) && grepl("hdAsesor.sugerencia('ase-')", h, fixed = TRUE))

terminar_prueba("test_asesor_ayuda")
