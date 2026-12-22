# =============================================================================
# tests/test_pan_req_enlace.R
# Correo del usuario, part 5: a Panorama link opens the requisition it names,
# not only the Requisiciones tab (R/panorama_datos.R, R/panorama_module.R).
#   A. REQ:<id> (lower-case UUID) is a valid link; anything around it is not.
#   B. the requisition avisos carry it: the waiting ones (reqpend / reqrec)
#      and, in the feed, an automatic aviso whose enlace is only "REQ" and
#      whose clave names one requisition (requisiciones|<id>|..., req:<id>).
#      Other links stay as they are.
#   C. on the real panoramaServer (testServer): following REQ:<id> calls the
#      Requisiciones bridge shared$req_abrir_detalle(<id>) and no tab change
#      (the bridge changes tab itself); without the bridge, or if it fails or
#      does not take the id, the Requisiciones tab.
# Run from project root:  Rscript --vanilla tests/test_pan_req_enlace.R
# =============================================================================
cat("=== test_pan_req_enlace ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else           { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/s3_memoria.R")
invisible(source("tests/helpers/vencidos_fixture_app.R", local = FALSE))
s3_memoria_reinstalar()
.i18n_dir <- file.path(getwd(), "www", "i18n")
for (f in c("R/tier_registry.R", "R/permisos.R", "R/agenda_filas.R", "R/ui_components.R", "R/avisos.R",
            "R/avisos_alertas_module.R", "R/panorama_datos.R", "R/panorama_publicar_module.R", "R/panorama_module.R",
            "R/correos_pendientes.R"))
  suppressMessages(source(f))

ID  <- "3f2a9c1e-7b4d-4e8a-9c2f-1a2b3c4d5e6f"
ID2 <- "0a1b2c3d-4e5f-4a6b-8c7d-9e0f1a2b3c4d"
T0 <- as.POSIXct("2026-12-21 18:00:00", tz = "UTC")

# ── A. The link ──────────────────────────────────────────────────────────────
ok("A1: REQ:<id> es un vínculo válido y su id se lee",
   isTRUE(panorama_enlace_ok(paste0("REQ:", ID))) && identical(panorama_req_id(paste0("REQ:", ID)), ID))
ok("A2: el id en mayúsculas, incompleto o con algo de más no es vínculo",
   !isTRUE(panorama_enlace_ok(paste0("REQ:", toupper(ID)))) &&
     !isTRUE(panorama_enlace_ok("REQ:r1")) &&
     !isTRUE(panorama_enlace_ok(paste0("REQ:", ID, "')"))) &&
     !isTRUE(panorama_enlace_ok(paste0(" REQ:", ID))) && is.null(panorama_req_id("REQ")))
ok("A3: los vínculos de antes siguen valiendo",
   isTRUE(panorama_enlace_ok("REQ")) && isTRUE(panorama_enlace_ok("CAL_AR")) &&
     isTRUE(panorama_enlace_ok("NOTA:2026-12")) && isTRUE(panorama_enlace_ok("MI_CUENTA")))
ok("A4: el vínculo de una requisición: REQ:<id>, o la pestaña si el id no es uno",
   identical(panorama_req_enlace(c(ID, "r1", NA)), c(paste0("REQ:", ID), "REQ", "REQ")))

# ── B. The avisos carry it ───────────────────────────────────────────────────
pend <- tibble::tibble(id = c(ID, ID2, "r1"), folio = c("REQ-1", "REQ-2", "REQ-3"), titulo = "Compra",
                       empresa = "Networks Trucking", etapa = c("por_aprobar", "aprobada", "por_aprobar"),
                       creado = T0 - 86400)
rp <- requisiciones_pendientes_avisos(pend, ahora = T0)
ok("B1: una requisición en espera (condición o recordatorio) abre esa requisición",
   identical(rp$enlace[grepl(ID, rp$clave, fixed = TRUE)], paste0("REQ:", ID)) &&
     identical(rp$enlace[grepl(ID2, rp$clave, fixed = TRUE)], paste0("REQ:", ID2)))
ok("B2: con un id que no es uno, la pestaña", identical(rp$enlace[grepl("|r1|", rp$clave, fixed = TRUE)], "REQ"))

av <- function(clave, enlace) tibble::tibble(id = clave, tipo = "automatico", clase = NA_character_, titulo = "t",
  cuerpo = "", severidad = "info", niveles = NA_character_, usuarios = NA_character_, permiso = NA_character_,
  clave = clave, contador = 1L, enlace = enlace, creado_por = "sistema", creado = T0, actualizado = T0,
  vence = as.POSIXct(NA, tz = "UTC"), retirado = FALSE, retirado_por = NA_character_,
  retirado_en = as.POSIXct(NA, tz = "UTC"), hechos = "[]")
df <- dplyr::bind_rows(
  av(paste("requisiciones", ID, "por_aprobar", sep = "|"), "REQ"),
  av(paste0("req:", ID2), "REQ"),
  av(paste("aprobaciones", "a1", "1", sep = "|"), "REQ"),
  av(paste("requisiciones", ID, "por_aprobar", "x", sep = "|"), "VEN"),
  av(paste0("req:", ID, "x"), "REQ"))
fe <- panorama_feed(df, T0 + 60, usuario = "ana", nivel = niveles_cliente()[1], agrupar = FALSE)
en <- setNames(fe$enlace, fe$clave)
ok("B3: un aviso de requisición que solo nombra la pestaña abre la requisición de su clave",
   identical(unname(en[paste("requisiciones", ID, "por_aprobar", sep = "|")]), paste0("REQ:", ID)) &&
     identical(unname(en[paste0("req:", ID2)]), paste0("REQ:", ID2)))
ok("B4: si la clave no nombra una requisición, o el aviso ya tiene otro vínculo, se queda como está",
   identical(unname(en[paste("aprobaciones", "a1", "1", sep = "|")]), "REQ") &&
     identical(unname(en[paste("requisiciones", ID, "por_aprobar", "x", sep = "|")]), "VEN") &&
     identical(unname(en[paste0("req:", ID, "x")]), "REQ"))

# ── C. The real module ───────────────────────────────────────────────────────
s3_memoria_reset()
assignInNamespace("runjs", function(code) invisible(), "shinyjs")
ido <- character(); abiertos <- character()
seguir <- function(enlace, puente) {
  ido <<- character(); abiertos <<- character()
  shared <- list(interco_v2 = function() list(ar_prefix = "C", ap_prefix = "P", companies = list()),
    company_map = function() CMAP,
    ic_mode = list(AR = function() "exclude", AP = function() "exclude"),
    df_combined_AR = function() NULL, df_combined_AP = function() NULL, pagar_hoy_db = function() NULL,
    pasivos_provisions_db = function() NULL, sap_snapshot_info = function() list(),
    effective_client_id = function() "cli", usuario = function() list(user = "ana", tier = niveles_cliente()[1]),
    current_user_info = function() list(user = "ana", name = "Ana", is_staff = FALSE),
    tier_efectivo = function() niveles_cliente()[1], fx_fix = function() NULL,
    moneda_base_cliente = function() list(moneda = "MXN"),
    mi_correo = function() list(correo = "ana@x.mx", leido = TRUE), jump_client_id = function() NULL,
    req_abrir_detalle = puente)
  tryCatch(shiny::testServer(panoramaServer, args = list(shared = shared, activa = shiny::reactive(TRUE),
                                                         ir_a = function(tab) ido <<- c(ido, tab)), {
    session$flushReact()
    session$setInputs(ir = enlace); session$flushReact()
  }), error = function(e) message("  ERROR testServer: ", conditionMessage(e)))
}
puente <- function(id) { abiertos <<- c(abiertos, id); invisible(TRUE) }
seguir(paste0("REQ:", ID), puente)
ok("C1: REQ:<id> abre esa requisición por el puente y no cambia de pestaña por su cuenta",
   identical(abiertos, ID) && !length(ido))
seguir(paste0("REQ:", ID), NULL)
ok("C2: sin el puente, la pestaña Requisiciones", identical(ido, "REQ"))
seguir(paste0("REQ:", ID), function(id) stop("roto"))
ok("C3: si el puente falla, la pestaña Requisiciones", identical(ido, "REQ"))
seguir(paste0("REQ:", ID), function(id) { abiertos <<- c(abiertos, id); invisible(FALSE) })
ok("C4: si el puente no toma el id, la pestaña Requisiciones", identical(abiertos, ID) && identical(ido, "REQ"))
seguir("REQ", puente)
ok("C5: el vínculo a la pestaña sigue llevando a la pestaña, sin el puente", identical(ido, "REQ") && !length(abiertos))
seguir(paste0("REQ:", toupper(ID)), puente)
ok("C6: un REQ:<id> que no es válido no hace nada", !length(ido) && !length(abiertos))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail) quit(status = 1)
