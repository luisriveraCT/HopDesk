# =============================================================================
# tests/test_t95d_historial.R
# T95d: "Todo el historial" (T95c) reaches the archived years. The real
# panoramaHistorialServer over the T95c fixture (in-memory S3, aws.s3 never
# patched); avisos_historial_anios() is replaced by a counter that returns
# invented archived rows.
#   - a month inside the live window: the archive is never read;
#   - the first month at the window's start or before: read once; its rows
#     go through the same filter (another tier's never; a withdrawn one only
#     for its author); archived rows offer no action;
#   - a failed read: an error notice, nothing shown as empty, and it is
#     tried again on the next month change.
# Run from project root:  Rscript --vanilla tests/test_t95d_historial.R
# =============================================================================
cat("=== test_t95d_historial ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
invisible(source("tests/helpers/vencidos_fixture_app.R", local = FALSE))
.i18n_dir <- file.path(getwd(), "www", "i18n")
for (f in c("R/tier_registry.R", "R/permisos.R", "R/zona.R", "R/agenda_filas.R", "R/ui_components.R", "R/avisos.R",
            # Only what the app loads: NOT avisos_archivo.R nor avisos_umbrales.R (the
            # job's), so a hook that needs them fails here (app_sources lesson, T95d).
            "R/avisos_alertas_module.R", "R/panorama_datos.R",
            "R/panorama_historial_module.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
.mem <- new.env(); ESCRITURAS <- character()
.s3_read_with <- function(key, client_id = NULL) .mem[[paste0(client_id, "/", key)]]
.s3_leer_para_escribir <- function(key, client_id) .mem[[paste0(client_id, "/", key)]]
.s3_existe <- function(key, client_id) !is.null(.mem[[paste0(client_id, "/", key)]])
.s3_write <- function(obj, key, client_id = NULL, ...) { ESCRITURAS <<- c(ESCRITURAS, key); assign(paste0(client_id, "/", key), obj, envir = .mem) }
leer_tabla_para_escribir <- function(key, client_id, schema) .mem[[paste0(client_id, "/", key)]] %||% schema()
correo_vigia_avisos <- function(...) NULL
log_action <- function(...) invisible(NULL)
AVISOS_NOTIF <- character()
# The module calls shiny::showNotification(): recorded with a trace (removed at the end).
suppressMessages(trace("showNotification", where = asNamespace("shiny"), print = FALSE,
  tracer = quote(assign("AVISOS_NOTIF", c(get("AVISOS_NOTIF", envir = globalenv()), paste0(type, ": ", as.character(ui))),
                        envir = globalenv()))))
CID <- "cli"
usr <- function(user, tier) list(user = user, tier = tier, permisos = permisos_resueltos(tier))
NIV <- niveles_cliente()
# Tiers from the registry, never typed: T1 does NOT moderate Panorama (so a
# withdrawn aviso is hidden from beto), T2 is another tier.
modera <- function(t) isTRUE(puede(usr("x", t), "can_moderate_panorama"))
T1 <- NIV[!vapply(NIV, modera, logical(1))][1]; T2 <- setdiff(NIV, T1)[1]
stopifnot(!is.na(T1), !is.na(T2))
beto <- usr("beto", T1); ana <- usr("ana", T1)

# Live: one current notice.
avisos_agregar(CID, list(tipo = "publicado", clase = "comunicado", titulo = "Vivo", niveles = T1), por = "ana")
# Archived (invented): one for T1, one for another tier, one withdrawn by ana.
VIEJA <- as.POSIXct("2025-05-10 12:00", tz = "UTC")
arch <- avisos_leer(CID)[c(1, 1, 1), ]
arch$id <- c("h-1", "h-otro", "h-ret"); arch$titulo <- c("Archivado", "Archivado otro nivel", "Archivado retirado")
arch$creado <- VIEJA; arch$actualizado <- VIEJA; arch$vence <- VIEJA + 86400
arch$niveles <- as.character(c(jsonlite::toJSON(T1), jsonlite::toJSON(T2), jsonlite::toJSON(T1)))
arch$retirado <- c(FALSE, FALSE, TRUE); arch$retirado_por <- c(NA, NA, "ana"); arch$retirado_en <- as.POSIXct(c(NA, NA, "2025-05-10 12:00"), tz = "UTC")
arch$descartados <- c(as.character(jsonlite::toJSON("beto")), NA, NA)   # discarded by beto: archived, so no "Volver a mostrar"
LECTURAS <- 0L; FALLA <- FALSE; N_SIEMBRA <- length(ESCRITURAS)
avisos_historial_anios <- function(client_id, anios = NULL) {
  LECTURAS <<- LECTURAS + 1L
  if (FALLA) stop("lectura fallida")
  .normalizar(arch, .schema_avisos)
}
shared_de <- function(u) list(effective_client_id = function() CID, home_client_id = function() CID, usuario = function() u)
correr <- function(u, pasos) {
  out <- NULL
  suppressWarnings(suppressMessages(shiny::testServer(panoramaHistorialServer,
    args = list(shared = shared_de(u), abierta = shiny::reactive(TRUE), al_volver = function() NULL,
                desc_sesion = shiny::reactiveVal(character()), soy_staff = function() FALSE,
                visita = shiny::reactive(NULL), tz = shiny::reactive("UTC")), {
      session$flushReact()
      out <<- pasos(session, filas)
    })))
  out
}
mes_viejo <- "2025-05"
mes_vivo  <- format(Sys.Date(), "%Y-%m")
mes_previo <- format(seq(Sys.Date(), by = "-1 month", length.out = 2)[2], "%Y-%m")

r <- correr(beto, function(session, filas) {
  t0 <- filas()$titulo
  session$setInputs(`tabla-periodo` = mes_previo); session$flushReact()
  n_vivo <- LECTURAS; t1 <- filas()$titulo
  session$setInputs(`tabla-periodo` = mes_viejo); session$flushReact()
  n_viejo <- LECTURAS; f <- filas()
  session$setInputs(`tabla-periodo` = "2025-04"); session$flushReact()
  list(t0 = t0, t1 = t1, n_vivo = n_vivo, n_viejo = n_viejo, n_otra = LECTURAS, f = f)
})
ok("H1 dentro de la ventana viva: no lee el archivo y solo muestra lo vivo",
   r$n_vivo == 0L && identical(r$t0, "Vivo") && identical(r$t1, "Vivo"))
ok("H2 un mes anterior a la ventana: lee los años archivados UNA vez (y no otra al cambiar de mes)",
   r$n_viejo == 1L && r$n_otra == 1L)
ok("H3 lo archivado pasa por el mismo filtro: su nivel sí, otro nivel no, el retirado no para otro",
   setequal(r$f$titulo, c("Vivo", "Archivado")))
ok("H4 lo archivado no ofrece «Volver a mostrar» (aunque esté descartado); lo vivo igual que antes",
   identical(r$f$.acciones[r$f$titulo == "Archivado"], "") && identical(r$f$estado[r$f$titulo == "Archivado"], "descartado"))
LECTURAS <- 0L
r2 <- correr(ana, function(session, filas) {
  session$setInputs(`tabla-periodo` = mes_viejo); session$flushReact(); filas()$titulo })
ok("H5 su autora sí ve el retirado archivado", "Archivado retirado" %in% r2)
LECTURAS <- 0L; FALLA <- TRUE; AVISOS_NOTIF <- character()
r3 <- correr(beto, function(session, filas) {
  session$setInputs(`tabla-periodo` = mes_viejo); session$flushReact()
  t <- filas()$titulo; n1 <- LECTURAS
  FALLA <<- FALSE
  session$setInputs(`tabla-periodo` = "2025-04"); session$flushReact()
  list(t = t, n1 = n1, n2 = LECTURAS, t2 = filas()$titulo)
})
ok("H6 lectura fallida: avisa (error) y sigue mostrando lo vivo, no una tabla vacía",
   any(grepl("^error: ", AVISOS_NOTIF)) && identical(r3$t, "Vivo") && r3$n1 == 1L)
ok("H7 ...y se reintenta al cambiar de mes", r3$n2 == 2L && "Archivado" %in% r3$t2)
ok("H8 leer el historial no escribe nada (las escrituras son solo las de la siembra)", length(ESCRITURAS) == N_SIEMBRA)
suppressMessages(untrace("showNotification", where = asNamespace("shiny")))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
