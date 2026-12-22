# =============================================================================
# tests/test_t95b2_req_pendientes.R
# T95b2: Panorama's Pendiente also shows the requisitions waiting for THIS
# user. There is no approval flow nor an assignee (CM35), so "waiting for me"
# is the stage's next action when the user may do it: "sin_provision" for
# whoever can provision (can_view_requisiciones + can_edit_provisiones).
#   A. requisiciones_pendientes_de() (pure): which ones, for whom, in what
#      order; requisiciones_vista_en() keeps its stages (one rule,
#      requisiciones_etapas_en())
#   B. requisiciones_pendientes_avisos(): computed rows. Recordar
#      requisiciones (2026-12): a requisition to provision is a reminder
#      ("reqrec|<id>|<k>", every 30 days without a change of stage), new
#      once and then in «Antes», never discardable -- not a condition in
#      Pendiente any more (por_aprobar and devuelta still are)
#   C. the real panoramaServer: the row is in Pendiente; requisiciones.rds is
#      read once when Panorama opens -- NOT on the 60 s clock -- again only
#      when this process writes requisitions (req_version), never for a user
#      who cannot provision; nothing is written to avisos.rds; once the
#      requisition is provisioned the row leaves by itself
# Run from project root:  Rscript tests/test_t95b2_req_pendientes.R
# =============================================================================
cat("=== test_t95b2_req_pendientes ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
invisible(source("tests/helpers/vencidos_fixture_app.R", local = FALSE))
.i18n_dir <- file.path(getwd(), "www", "i18n")
for (f in c("R/tier_registry.R", "R/permisos.R", "R/agenda_filas.R", "R/ui_components.R", "R/avisos.R",
            "R/avisos_alertas_module.R", "R/panorama_datos.R", "R/panorama_publicar_module.R", "R/panorama_module.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
source("tests/helpers/ic_filtro_piezas.R")
for (e in parse("R/data_pipeline.R", keep.source = FALSE))
  if (is.call(e) && identical(as.character(e[[1]]), "<-") && identical(as.character(e[[2]]), "to_calendar_data"))
    eval(e, globalenv())
cargar <- function(archivo, nombres) {
  for (e in parse(archivo, keep.source = FALSE, encoding = "UTF-8"))
    if (is.call(e) && as.character(e[[1]]) %in% c("<-", "=") && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres)
      eval(e, envir = globalenv())
}
cargar("R/pasivos_persistence.R", c("etapa_de_provision_en", "PROVISION_PAGADA"))
cargar("R/persistence.R", "confirmaciones_vigentes")
cargar("R/requisiciones_persistence.R", c("REQ_KEYS", "REQ_ETAPAS", ".req_t0", ".schema_requisiciones",
                                          ".req_provisiones_en_agenda", ".req_confirmacion_viva",
                                          "requisiciones_etapas_en", "requisiciones_pendientes_de",
                                          # T138: Panorama reads the approvals and the switch with them
                                          ".schema_req_aprobaciones", ".req_t0", ".req_config", ".req_config_de",
                                          "REQ_DECISIONES", ".req_aprobacion_requerida", ".req_ultima_decision_i",
                                          "requisiciones_aprobacion_en"))
if (!exists("S3_KEYS")) S3_KEYS <- list(group_config = "group_config.rds")
if (!exists("PROVISION_PAGADA")) PROVISION_PAGADA <- "item_confirmed"

# In-memory S3, local to this test; every read of requisiciones.rds counted.
.mem <- new.env(); ESCRITURAS <- character(); LECTURAS_REQ <- 0L
.s3_read_with <- function(key, client_id = NULL) .mem[[paste0(client_id, "/", key)]]
.s3_leer_para_escribir <- function(key, client_id) .mem[[paste0(client_id, "/", key)]]
.s3_existe <- function(key, client_id) !is.null(.mem[[paste0(client_id, "/", key)]])
.s3_write <- function(obj, key, client_id = NULL, ...) { ESCRITURAS <<- c(ESCRITURAS, key); assign(paste0(client_id, "/", key), obj, envir = .mem) }
leer_tabla_para_escribir <- function(key, client_id, schema) {
  if (identical(key, REQ_KEYS$requisiciones)) LECTURAS_REQ <<- LECTURAS_REQ + 1L
  .mem[[paste0(client_id, "/", key)]] %||% schema()
}
correo_vigia_avisos <- function(...) NULL
log_action <- function(...) invisible(NULL)
CID <- "cli"; CMAP <- c(NTS = "Networks Trucking")
TIER <- niveles_cliente()[1]
AHORA <- Sys.time()
con_permisos <- function(cambios = list()) {
  p <- permisos_resueltos(TIER); for (k in names(cambios)) p[[k]] <- cambios[[k]]
  list(user = "ana", tier = TIER, permisos = p)
}
PUEDE  <- con_permisos(list(can_view_requisiciones = TRUE, can_edit_provisiones = TRUE))
# T138: a creator (their returned ones) and an approver may have something
# waiting too; "no puede provisionar" here is none of the three.
NO_PROV <- con_permisos(list(can_view_requisiciones = TRUE, can_edit_provisiones = FALSE,
                             can_create_requisiciones = FALSE, can_approve_requisiciones = FALSE))
NO_VER  <- con_permisos(list(can_view_requisiciones = FALSE, can_edit_provisiones = TRUE))

req <- function(id, folio, creado, provision_id = NA_character_, papelera = FALSE, prioridad = NA_integer_)
  tibble::tibble(id = id, folio = folio, titulo = paste("Compra", id), empresa = "Networks Trucking",
                 proveedor = "PROV", monto = 100, moneda = "MXN", notas = NA_character_, prioridad = as.integer(prioridad),
                 carpeta_id = NA_character_, creado_por = "luis", creado = as.POSIXct(creado, tz = "UTC"),
                 actualizado_por = NA_character_, actualizado = as.POSIXct(NA, tz = "UTC"),
                 provision_id = provision_id, ligada_por = NA_character_, ligada_en = as.POSIXct(NA, tz = "UTC"),
                 papelera_por = NA_character_, papelera_en = if (papelera) as.POSIXct(AHORA, tz = "UTC") else as.POSIXct(NA, tz = "UTC"))
REQS <- dplyr::bind_rows(
  req("r1", "REQ-2026-0001", "2026-11-20 10:00"),
  req("r2", "REQ-2026-0002", "2026-11-18 10:00", provision_id = "p2"),        # provisionada
  req("r3", "REQ-2026-0003", "2026-11-10 10:00", papelera = TRUE),            # Cancelada
  req("r4", "REQ-2026-0004", "2026-11-15 10:00", provision_id = "p-borrada"), # its provision was deleted
  req("r5", "REQ-2026-0005", "2026-11-20 10:00", prioridad = 9))              # same day as r1, higher priority
PROVS <- tibble::tibble(id = c("p2", "p-borrada", "p1"), estado = c("provisional", "deleted", "provisional"),
                        liability_id = NA_character_)
CONF <- NULL

cat("== A. requisiciones_pendientes_de() ==\n")
p <- requisiciones_pendientes_de(REQS, PROVS, CONF, PUEDE)
ok("A.1 quien puede provisionar: solo las abiertas (r4 perdió su provisión: vuelve a abierta)",
   setequal(p$id, c("r1", "r4", "r5")) && all(p$etapa == "sin_provision"))
ok("A.2 la más antigua primero; el mismo día, la de mayor prioridad", identical(p$id, c("r4", "r5", "r1")))
ok("A.3 sin can_edit_provisiones: ninguna", !nrow(requisiciones_pendientes_de(REQS, PROVS, CONF, NO_PROV)))
ok("A.4 sin can_view_requisiciones: ninguna", !nrow(requisiciones_pendientes_de(REQS, PROVS, CONF, NO_VER)))
ok("A.5 sin requisiciones o sin usuario: vacío, sin error",
   !nrow(requisiciones_pendientes_de(REQS[0, ], PROVS, CONF, PUEDE)) && !nrow(requisiciones_pendientes_de(REQS, PROVS, CONF, NULL)))
e <- requisiciones_etapas_en(REQS, PROVS, CONF)
ok("A.6 una sola regla de etapa: r1 abierta, r2 provisionada, r3 papelera, r4 abierta",
   identical(e$etapa, c("sin_provision", "provisionada", "papelera", "sin_provision", "sin_provision")))
R2 <- REQS; R2$provision_id[R2$id == "r1"] <- "p1"
ok("A.7 al ligarle su provisión, r1 sale de pendientes", !("r1" %in% requisiciones_pendientes_de(R2, PROVS, CONF, PUEDE)$id))

cat("== B. Filas calculadas y panorama_bloques() ==\n")
av <- requisiciones_pendientes_avisos(p, ahora = AHORA)
K <- floor(as.numeric(difftime(AHORA, as.POSIXct(p$creado, tz = "UTC"), units = "days")) / REQ_RECORDAR_DIAS_OMISION)
ok("B.1 una fila por requisición, clave reqrec|<id>|<k>, info, sin vencimiento, enlace REQ",
   nrow(av) == 3L && identical(av$clave, paste0("reqrec|", p$id, "|", K)) && all(av$severidad == "info") &&
     all(is.na(av$vence)) && all(av$enlace == "REQ") && all(av$tipo == "automatico"))
ok("B.2 el título lleva folio y título; el cuerpo la empresa",
   grepl("REQ-2026-0004", av$titulo[1], fixed = TRUE) && grepl("Compra r4", av$titulo[1], fixed = TRUE) &&
     grepl("Networks Trucking", av$cuerpo[1], fixed = TRUE) && !grepl("panorama.req_pendiente", av$titulo[1], fixed = TRUE))
vis <- avisos_visibles(CID, PUEDE, df = av)
ok("B.3 pasa avisos_visibles() para quien puede provisionar; no para quien no", nrow(vis) == 3L &&
     !nrow(avisos_visibles(CID, NO_PROV, df = av)))
antes_de <- format(min(av$creado) - 60, tz = "UTC", usetz = TRUE)
bl <- panorama_bloques(panorama_feed(vis, antes_de, usuario = "ana", nivel = TIER), "ana", antes_de, AHORA)
ok("B.4 sin ver: van a Nuevo (no a Pendiente) y no se pueden descartar",
   setequal(bl$nuevo$clave, av$clave) && !nrow(bl$pendiente) && !any(bl$nuevo$descartable %in% TRUE))
visto <- format(max(av$creado) + 60, tz = "UTC", usetz = TRUE)
bl <- panorama_bloques(panorama_feed(vis, visto, usuario = "ana", nivel = TIER), "ana", visto, max(av$creado) + 120)
ok("B.4b vistos: pasan a Antes, sin x", setequal(bl$antes$clave, av$clave) && !nrow(bl$nuevo) && !nrow(bl$pendiente) &&
     !any(bl$antes$descartable %in% TRUE))
ok("B.5 .pan_es_condicion: el correo y las requisiciones, nada más",
   identical(.pan_es_condicion(data.frame(clave = c("reqpend|x|sin_provision", "correo|W1|lunes", "requisiciones|h|creada|ana", NA))),
             c(TRUE, TRUE, FALSE, FALSE)))
sin_emp <- p[1, ]; sin_emp$empresa <- NA_character_
c6 <- requisiciones_pendientes_avisos(sin_emp, ahora = AHORA)$cuerpo
k6 <- floor(as.numeric(difftime(AHORA, as.POSIXct(sin_emp$creado, tz = "UTC"), units = "days")) / REQ_RECORDAR_DIAS_OMISION)
ok("B.6 sin empresa (es opcional): el cuerpo no empieza con '. ' (visto en Chrome, T95b2)",
   identical(c6, if (k6 == 0) tr("panorama.req_pendiente.cuerpo_sin_empresa")
                 else tr_n("panorama.req_recordar.cuerpo_sin_empresa", k6 * REQ_RECORDAR_DIAS_OMISION)) && !startsWith(c6, "."))

cat("== C. El panoramaServer real ==\n")
REV <- shiny::reactiveVal(0L); PROVS_RV <- shiny::reactiveVal(PROVS)
correr <- function(usuario, pasos) {
  shared <- list(interco_v2 = function() list(ar_prefix = "C", ap_prefix = "P", companies = list()),
    company_map = function() CMAP, ic_mode = list(AR = function() "exclude", AP = function() "exclude"),
    df_combined_AR = function() NULL, df_combined_AP = function() NULL, pagar_hoy_db = function() NULL,
    pasivos_provisions_db = PROVS_RV, pasivos_liabilities_db = function() NULL, bancos_confirmados = function() NULL,
    req_version = REV, sap_snapshot_info = function() list(),
    effective_client_id = function() CID, home_client_id = function() CID,
    usuario = function() usuario, current_user_info = function() list(user = "ana", name = "Ana", is_staff = FALSE),
    tier_efectivo = function() TIER, fx_fix = function() NULL, moneda_base_cliente = function() list(moneda = "MXN"))
  out <- list()
  suppressWarnings(suppressMessages(shiny::testServer(panoramaServer,
    args = list(shared = shared, activa = shiny::reactive(TRUE), tz = shiny::reactive("UTC")), {
      session$flushReact()
      out <<- pasos(session, function() bloques())
    })))
  out
}
rm(list = ls(.mem), envir = .mem); assign(paste0(CID, "/", REQ_KEYS$requisiciones), REQS, envir = .mem)
LECTURAS_REQ <- 0L; ESCRITURAS <- character()
r <- correr(PUEDE, function(session, bl) {
  todo <- function() { b <- bl(); c(b$pendiente$clave, b$nuevo$clave, b$antes$clave) }
  pend0 <- todo(); n_abrir <- LECTURAS_REQ
  for (k in 1:3) { session$elapse(PANORAMA_REFRESCO_MS + 1); session$flushReact() }
  n_reloj <- LECTURAS_REQ
  # This process links r1 to p1 (Requisiciones writes, req_version moves).
  assign(paste0(CID, "/", REQ_KEYS$requisiciones), R2, envir = .mem); REV(REV() + 1L); session$flushReact()
  list(pend0 = pend0, n_abrir = n_abrir, n_reloj = n_reloj, n_version = LECTURAS_REQ, pend1 = todo())
})
ok("C.1 el feed trae un recordatorio por cada requisición abierta",
   setequal(sub("[|][0-9]+$", "", grep("^reqrec[|]", r$pend0, value = TRUE)), paste0("reqrec|", c("r1", "r4", "r5"))))
ok("C.2 requisiciones.rds se lee una vez al abrir Panorama", r$n_abrir == 1L)
ok("C.3 tres vueltas del reloj de 60 s: ninguna lectura más", r$n_reloj == r$n_abrir)
ok("C.4 cuando este proceso escribe requisiciones (req_version), se lee una vez más", r$n_version == r$n_abrir + 1L)
ok("C.5 al ligarle su provisión, el recordatorio de r1 se va solo",
   !any(startsWith(r$pend1, "reqrec|r1|")) && sum(startsWith(r$pend1, "reqrec|")) == 2L)
ok("C.6 nada se escribe en avisos.rds (se calcula al leer)", !any(grepl("avisos", ESCRITURAS)))
LECTURAS_REQ <- 0L
r <- correr(NO_PROV, function(session, bl) {
  for (k in 1:2) { session$elapse(PANORAMA_REFRESCO_MS + 1); session$flushReact() }
  b <- bl(); list(n = LECTURAS_REQ, pend = c(b$pendiente$clave, b$nuevo$clave, b$antes$clave))
})
ok("C.7 quien no puede provisionar: ninguna lectura de requisiciones.rds y nada en Pendiente",
   r$n == 0L && !any(grepl("^req(pend|rec)[|]", r$pend %||% character())))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
