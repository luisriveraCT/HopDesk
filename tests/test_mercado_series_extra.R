# =============================================================================
# tests/test_mercado_series_extra.R
# Piece 3 of the list without Yahoo: market series added by their code
# (R/mercado_series.R, mercado_extra_*; R/settings/settings_mercado_series.R).
# In-memory S3; the sources are simulated (.mercado_extra_pedir).
#   1  the code: its form per source, normalized, its id
#   2  what each source says: FRED (licence by its tag), Banxico, the ECB
#   3  the store: add, refuse a repeated one, deactivate, bring back; a
#      failed read writes nothing; mercado_catalogo() and mercado_filas()
#   4  the screen: the hub button and every writing observer behind the
#      permission; the table's rows; texts from the dictionary
#
# Run from project root:  Rscript tests/test_mercado_series_extra.R
# =============================================================================
cat("=== test_mercado_series_extra ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n") }
}
suppressPackageStartupMessages({ library(shiny) })
source("tests/helpers/s3_memoria.R")
for (f in c("R/catalogo_mercado.R", "R/i18n.R", "R/monedas.R", "R/zona.R", "R/policy_engine.R", "R/mercado.R",
            "R/fx_banxico.R", "R/forecasting_metric_registry.R", "R/mercado_datos.R", "R/forecasting_source_ecb.R",
            "R/mercado_series.R", "R/settings/settings_mercado_series.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
q <- function(expr) suppressWarnings(suppressMessages(expr))
FULL <- function() .s3_key(MERCADO_EXTRA_LLAVE, client_id = .HD_ADMIN_CID)
olvidar <- function() rm(list = ls(.MERCADO_CATALOGO_EXTRA), envir = .MERCADO_CATALOGO_EXTRA)

# The simulated sources: each answer by URL.
respuestas <- list(); pedidos <- list()
.mercado_extra_pedir <- function(url, query = list(), cabeceras = character(), tope = 20) {
  pedidos[[length(pedidos) + 1L]] <<- list(url = url, query = query)
  respuestas[[url]] %||% list(status = NA_integer_, texto = NULL)
}
FRED <- "https://api.stlouisfed.org/fred/series"
fred <- function(id = "DEXBZUS", frec = "D", lic = "public domain: citation requested", status = 200L) {
  respuestas[[FRED]] <<- list(status = status, texto = jsonlite::toJSON(list(seriess = data.frame(
    id = id, title = "Brazilian Reals to U.S. Dollar Spot Exchange Rate", frequency_short = frec,
    units = "Brazilian Reals to 1 U.S. Dollar", observation_end = "2026-12-18")), auto_unbox = TRUE))
  respuestas[[paste0(FRED, "/tags")]] <<- list(status = 200L, texto = jsonlite::toJSON(list(tags = data.frame(
    name = c("daily", lic, "exchange rate")))))
}
Sys.setenv(FRED_API_KEY = "prueba", BANXICO_TOKEN = "prueba")

cat("== 1. El codigo ==\n")
ok("1.1 se normaliza: mayusculas, sin espacios", identical(mercado_extra_normalizar("  dexbzus "), "DEXBZUS"))
ok("1.2 la forma de cada fuente",
   mercado_extra_codigo_valido("fred", "DEXBZUS") && mercado_extra_codigo_valido("banxico", "SF43718") &&
   mercado_extra_codigo_valido("ecb", "EXR/D.CHF.EUR.SP00.A") && !mercado_extra_codigo_valido("banxico", "DEXBZUS") &&
   !mercado_extra_codigo_valido("ecb", "EXR") && !mercado_extra_codigo_valido("fred", "DEX BZUS") &&
   !mercado_extra_codigo_valido("yahoo", "EURUSD=X") && !mercado_extra_codigo_valido("fred", ""))
ok("1.3 el id: fuente_codigo en minusculas", identical(mercado_extra_id("ecb", "EXR/D.CHF.EUR.SP00.A"), "ecb_exr_d_chf_eur_sp00_a") &&
   identical(mercado_extra_id("fred", "DEXBZUS"), "fred_dexbzus"))
n0 <- length(pedidos)
ok("1.4 un codigo sin la forma de su fuente: estado codigo, sin preguntar a nadie",
   identical(mercado_extra_revisar("banxico", "hola")$estado, "codigo") && length(pedidos) == n0)

cat("\n== 2. Lo que dice cada fuente ==\n")
fred()
r <- mercado_extra_revisar("fred", "dexbzus")
ok("2.1 FRED de dominio publico: ok, con titulo, frecuencia, unidad, ultimo dato y licencia",
   identical(r$estado, "ok") && identical(r$frecuencia, "diaria") && identical(r$ultimo, as.Date("2026-12-18")) &&
   identical(r$licencia, "public domain: citation requested") && grepl("Brazilian", r$titulo))
ok("2.2 la llave de FRED va en la consulta, nunca en la URL", !any(vapply(pedidos, function(p) grepl("prueba", p$url), logical(1))))
fred(lic = "copyrighted: pre-approval required")
r <- mercado_extra_revisar("fred", "SP500")
ok("2.3 FRED con derechos de su dueno: licencia, con su etiqueta", identical(r$estado, "licencia") &&
   identical(r$licencia, "copyrighted: pre-approval required"))
fred(lic = "nation")   # no licence tag at all
ok("2.4 FRED sin etiqueta de licencia: licencia (nunca se supone)", identical(mercado_extra_revisar("fred", "X1")$estado, "licencia"))
fred(frec = "Q")
ok("2.5 FRED trimestral: frecuencia", identical(mercado_extra_revisar("fred", "GDP")$estado, "frecuencia"))
fred(status = 400L)
ok("2.6 FRED no la tiene (HTTP 400): no_existe", identical(mercado_extra_revisar("fred", "NOEXISTE")$estado, "no_existe"))
respuestas[[FRED]] <- NULL
ok("2.7 FRED no responde: falla", identical(mercado_extra_revisar("fred", "DEXBZUS")$estado, "falla"))
Sys.setenv(FRED_API_KEY = "")
ok("2.8 sin la llave de FRED: sin_config", identical(mercado_extra_revisar("fred", "DEXBZUS")$estado, "sin_config"))
Sys.setenv(FRED_API_KEY = "prueba")
BX <- "https://www.banxico.org.mx/SieAPIRest/service/v1/series/SF43718"
respuestas[[BX]] <- list(status = 200L, texto = '{"bmx":{"series":[{"idSerie":"SF43718","titulo":"Tipo de cambio  FIX","fechaInicio":"12/11/1991","fechaFin":"23/12/2026","periodicidad":"Diaria","cifra":"Tipo de Cambio","unidad":"Pesos por Dólar","versionada":false}]}}')
r <- mercado_extra_revisar("banxico", "sf43718")
ok("2.9 Banxico: ok, con su fecha dd/mm/aaaa", identical(r$estado, "ok") && identical(r$ultimo, as.Date("2026-12-23")) &&
   identical(r$frecuencia, "diaria") && identical(r$titulo, "Tipo de cambio FIX"))
ok("2.10 el token de Banxico va en la cabecera", identical(unname(pedidos[[length(pedidos)]]$url), BX))
respuestas[["https://www.banxico.org.mx/SieAPIRest/service/v1/series/SF99999"]] <- list(status = 404L, texto = "")
ok("2.11 Banxico no la tiene: no_existe", identical(mercado_extra_revisar("banxico", "SF99999")$estado, "no_existe"))
EC <- "https://data-api.ecb.europa.eu/service/data/EXR/D.CHF.EUR.SP00.A"
respuestas[[EC]] <- list(status = 200L, texto = "KEY,FREQ,TITLE,UNIT,TIME_PERIOD,OBS_VALUE\nEXR.D.CHF.EUR.SP00.A,D,Swiss franc/Euro,CHF,2026-12-23,0.94\n")
r <- mercado_extra_revisar("ecb", "EXR/D.CHF.EUR.SP00.A")
ok("2.12 BCE: ok, con titulo, frecuencia y ultimo dato", identical(r$estado, "ok") && identical(r$titulo, "Swiss franc/Euro") &&
   identical(r$frecuencia, "diaria") && identical(r$ultimo, as.Date("2026-12-23")))
respuestas[[EC]] <- list(status = 404L, texto = "")
ok("2.13 BCE no la tiene: no_existe", identical(mercado_extra_revisar("ecb", "EXR/D.CHF.EUR.SP00.A")$estado, "no_existe"))

cat("\n== 3. El almacen ==\n")
s3_memoria_reset(); olvidar()
fred()
rv <- mercado_extra_revisar("fred", "DEXBZUS")
fila <- mercado_extra_fila("fred", "dexbzus", rv, por = "staff1", ahora = as.POSIXct("2026-12-24 08:00", tz = "UTC"))
ok("3.1 la fila: id, fuente, calendario de EE.UU., tope de una diaria, desde 2015", identical(fila$id, "fred_dexbzus") &&
   identical(fila$calendario, "US") && identical(fila$max_dias, 9L) && identical(fila$desde, MERCADO_EXTRA_DESDE) &&
   identical(fila$grupo, "agregada") && isTRUE(fila$activa))
n0 <- .mem_escrituras
q(modificar_mercado_extra_agregar(fila, evento = list(usuario = "staff1", modulo = "ajustes", accion = "mercado_serie_agregar")))
ok("3.2 se guarda (una escritura) y entra al catalogo vivo", .mem_escrituras == n0 + 1L &&
   "fred_dexbzus" %in% mercado_catalogo()$id && identical(mercado_filas("fred_dexbzus")$codigo, "DEXBZUS") &&
   identical(mercado_fetch_params("fred_dexbzus"), list(serie = "DEXBZUS")))
ok("3.3 el catalogo del codigo no cambia (lo que se deriva al cargar)", !"fred_dexbzus" %in% MERCADO_CATALOGO$id)
e <- tryCatch(q(modificar_mercado_extra_agregar(fila)), error = function(e) e)
ok("3.4 repetida: se rechaza con su clave, sin escribir", inherits(e, "mercado_error") &&
   identical(e$clave, "tablas.ajustes.mercado_series.error_repetida") && .mem_escrituras == n0 + 1L)
dgs <- mercado_extra_fila("fred", "DGS10", rv, por = "staff1")
e <- tryCatch(q(modificar_mercado_extra_agregar(dgs)), error = function(e) e)
ok("3.5 una que el catalogo del codigo ya trae (DGS10 = tesoro_10a): se rechaza", inherits(e, "mercado_error") && .mem_escrituras == n0 + 1L)
q(modificar_mercado_extra_desactivar("fred_dexbzus", evento = list(usuario = "staff1", modulo = "ajustes", accion = "mercado_serie_desactivar")))
t <- q(mercado_extra_leer())
ok("3.6 desactivar: sale del catalogo vivo, la fila se queda", !"fred_dexbzus" %in% mercado_catalogo()$id &&
   nrow(t) == 1L && identical(t$activa, FALSE))
e <- tryCatch(q(modificar_mercado_extra_desactivar("fred_dexbzus")), error = function(e) e)
ok("3.7 desactivar una inactiva: se rechaza", inherits(e, "mercado_error"))
q(modificar_mercado_extra_agregar(fila))
ok("3.8 agregarla otra vez la reactiva (una sola fila)", "fred_dexbzus" %in% mercado_catalogo()$id && nrow(q(mercado_extra_leer())) == 1L)
.mem_falla <- c(.mem_falla, FULL()); n1 <- .mem_escrituras
ok("3.9 lectura fallida: mercado_extra_leer se detiene (nunca «sin series»)", inherits(tryCatch(q(mercado_extra_leer()), error = function(e) e), "error"))
ok("3.10 lectura fallida: agregar no escribe", inherits(tryCatch(q(modificar_mercado_extra_agregar(mercado_extra_fila("fred", "DEXSZUS", rv, "s"))),
                                                                  error = function(e) e), "error") && .mem_escrituras == n1)
ok("3.11 lectura fallida: el catalogo vivo se queda como estaba", inherits(tryCatch(q(mercado_extra_refrescar()), error = function(e) e), "error") &&
   "fred_dexbzus" %in% mercado_catalogo()$id)
.mem_falla <- setdiff(.mem_falla, FULL())
ok("3.12 la serie agregada tiene su archivo de datos", identical(mercado_serie_llave("fred_dexbzus"), "mercado/series/fred_dexbzus.rds"))
# What the screen does when the history child ends: the catalog is read again
# (the table's refresh), then the child's rows are written for the new id.
q(mercado_extra_refrescar())
hijo <- data.frame(fecha = as.Date(c("2026-12-22", "2026-12-23")), valor = c(5.41, 5.43), fuente = "fred")
datos_hijo <- data.frame(fecha = hijo$fecha, valor = hijo$valor, fuente = hijo$fuente, obtenido_en = "2026-12-24T08:00:00Z")
n2 <- .mem_escrituras
n <- q(mercado_serie_agregar("fred_dexbzus", datos_hijo))
s <- q(mercado_serie("fred_dexbzus"))
ok("3.13 la historia del hijo se guarda para la serie agregada, tras releer el catalogo", identical(n, 2L) &&
   .mem_escrituras == n2 + 1L && nrow(s) == 2L && identical(s$valor, c(5.41, 5.43)))
olvidar()   # a series the saved catalog does not have (in Chrome, the harness cancels the catalog's write)
n3 <- .mem_escrituras
e <- tryCatch(q(mercado_serie_agregar("fred_dexbzus", datos_hijo)), error = function(e) e)
ok("3.14 una serie fuera del catalogo guardado: su historia no se escribe", inherits(e, "error") && .mem_escrituras == n3)
q(mercado_extra_refrescar())

cat("\n== 4. La pantalla ==\n")
puede <- function(usuario, permiso) isTRUE(usuario$permisos[[permiso]])
ok("4.1 el boton del hub solo con el permiso", is.null(mercado_series_boton_hub(list(permisos = list()))) &&
   !is.null(mercado_series_boton_hub(list(permisos = list(can_manage_market_series = TRUE)))))
ok("4.2 sin poder leer los permisos: sin boton", is.null(mercado_series_boton_hub(NULL)))
src <- paste(readLines("R/settings/settings_mercado_series.R", encoding = "UTF-8"), collapse = "\n")
bloques <- regmatches(src, gregexpr("observeEvent\\(input\\$mser_(revisar|agregar|desactivar)[^\n]*\n[^\n]*", src))[[1]]
ok("4.3 cada observador que consulta o escribe pregunta el permiso en su primera linea",
   length(bloques) == 3L && all(grepl("if \\(!\\.mser_puede\\(shared\\)\\) return\\(\\)", bloques)))
f <- mercado_series_filas(q(mercado_extra_leer()))
ok("4.4 la tabla: una fila por serie del codigo y las agregadas, con su origen",
   nrow(f) == length(unique(MERCADO_CATALOGO$id)) + 1L && identical(f$origen[f$id == "fred_dexbzus"], "agregada") &&
   all(f$origen[f$id %in% MERCADO_CATALOGO$id] == "codigo") && !anyDuplicated(f$id))
ok("4.5 sin poder leer las agregadas: solo las del codigo", nrow(mercado_series_filas(NULL)) == length(unique(MERCADO_CATALOGO$id)))
es <- jsonlite::fromJSON("www/i18n/es.json"); en <- jsonlite::fromJSON("www/i18n/en.json")
claves <- unique(regmatches(src, gregexpr("tablas\\.ajustes\\.mercado_series\\.[a-z_]+", src))[[1]])
dinamicas <- c(paste0("tablas.ajustes.mercado_series.estado_", c("codigo", "no_existe", "licencia", "frecuencia", "sin_config", "falla")),
               paste0("tablas.ajustes.mercado_series.fuente_", c(MERCADO_EXTRA_FUENTES, "nyfed", "bm")),
               paste0("tablas.ajustes.mercado_series.frecuencia_", c("diaria", "semanal", "mensual")),
               paste0("tablas.ajustes.mercado_series.licencia_", c("banxico", "ecb")),
               "tablas.ajustes.mercado_series.error_repetida", "tablas.ajustes.mercado_series.error_no_encontrada",
               "permisos.can_manage_market_series")
# Keys written whole, plus the ones built with paste0() (their prefix ends in "_").
faltan <- setdiff(c(claves[!grepl("_$", claves)], dinamicas), intersect(names(es), names(en)))
ok("4.6 cada texto esta en los dos diccionarios", !length(faltan), paste(faltan, collapse = ", "))
ok("4.7 la tabla esta registrada y es de su propio archivo",
   identical(get0("hd_registro", ifnotfound = list(mercado_series = list(archivo = "settings_mercado_series.R")))$mercado_series$archivo,
             "settings_mercado_series.R") && file.exists("R/settings/settings_mercado_series.R"))
ok("4.8 los archivos del proceso hijo existen", all(file.exists(.mercado_extra_archivos_hijo(normalizePath(".", winslash = "/")))))

cat(sprintf("\n=== %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0) quit(status = 1)
