# =============================================================================
# tests/test_t95c_historial.R
# T95c: "Todo el historial" in Panorama.
#   A. avisos_visibles(historial = TRUE): what the user COULD see, expired
#      and discarded included; withdrawn only for its author or a moderator;
#      without the argument nothing changes (the counter-check).
#   B. panorama_historial() (pure): one state per row with its precedence,
#      "Volver a mostrar" only on discarded rows, the reader's day.
#   C. The real modules (in-memory S3; aws.s3 is never patched): Volver a
#      mostrar writes once for a client (restaurar_aviso), a forged id writes
#      nothing, staff only in the session; Panorama mounts the history
#      lazily and shows "Ver todo el historial (N)".
# Run from project root:  Rscript --vanilla tests/test_t95c_historial.R
# =============================================================================
cat("=== test_t95c_historial ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
invisible(source("tests/helpers/vencidos_fixture_app.R", local = FALSE))
.i18n_dir <- file.path(getwd(), "www", "i18n")
for (f in c("R/tier_registry.R", "R/permisos.R", "R/zona.R", "R/agenda_filas.R", "R/ui_components.R", "R/avisos.R",
            "R/avisos_alertas_module.R", "R/panorama_datos.R", "R/adjuntos_registro.R", "R/adjuntos_almacen.R", "R/panorama_publicar_module.R",
            "R/panorama_historial_module.R", "R/panorama_module.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
source("tests/helpers/ic_filtro_piezas.R")
for (e in parse("R/data_pipeline.R", keep.source = FALSE))
  if (is.call(e) && identical(as.character(e[[1]]), "<-") && identical(as.character(e[[2]]), "to_calendar_data"))
    eval(e, globalenv())
# In-memory S3, local to this test.
.mem <- new.env(); ESCRITURAS <- character(); EVENTOS <- list()
.s3_read_with <- function(key, client_id = NULL) .mem[[paste0(client_id, "/", key)]]
.s3_leer_para_escribir <- function(key, client_id) .mem[[paste0(client_id, "/", key)]]
.s3_existe <- function(key, client_id) !is.null(.mem[[paste0(client_id, "/", key)]])
.s3_write <- function(obj, key, client_id = NULL, ..., evento = NULL) {
  ESCRITURAS <<- c(ESCRITURAS, key); if (!is.null(evento)) EVENTOS[[length(EVENTOS) + 1L]] <<- evento
  assign(paste0(client_id, "/", key), obj, envir = .mem)
}
leer_tabla_para_escribir <- function(key, client_id, schema) .mem[[paste0(client_id, "/", key)]] %||% schema()
correo_vigia_avisos <- function(...) NULL
log_action <- function(...) invisible(NULL)
CID <- "cli"
AHORA <- Sys.time()
leer <- function() avisos_leer(CID)
reiniciar <- function() { rm(list = ls(.mem), envir = .mem); ESCRITURAS <<- character(); EVENTOS <<- list() }
# A tier with can_moderate_panorama and one without (from the registry, never typed).
usr <- function(user, tier) list(user = user, tier = tier, permisos = permisos_resueltos(tier))
NIV <- niveles_cliente()
modera <- function(t) isTRUE(puede(usr("x", t), "can_moderate_panorama"))
T_MOD <- NIV[vapply(NIV, modera, logical(1))][1]
T_NO  <- NIV[!vapply(NIV, modera, logical(1))][1]
cat("tiers: moderador =", T_MOD, "· sin moderar =", T_NO, "\n")
titulos <- function(u, ...) avisos_visibles(CID, u, ...)$titulo

cat("== A. avisos_visibles(historial = TRUE) ==\n")
sembrar <- function() {
  reiniciar()
  ids <- list()
  ids$vivo    <- avisos_agregar(CID, list(tipo = "publicado", clase = "comunicado", titulo = "Vivo", niveles = NIV), por = "ana")
  ids$vencido <- avisos_agregar(CID, list(tipo = "publicado", clase = "comunicado", titulo = "Vencido", niveles = NIV), por = "ana")
  ids$retirado <- avisos_agregar(CID, list(tipo = "publicado", clase = "comunicado", titulo = "Retirado", niveles = NIV), por = "ana")
  ids$otro_nivel <- avisos_agregar(CID, list(tipo = "publicado", clase = "comunicado", titulo = "Otro nivel",
                                             niveles = setdiff(NIV, c(T_MOD, T_NO))[1] %||% "nadie"), por = "ana")
  ids$ajeno <- avisos_personales(CID, "caro", list(tipo = "personal", clase = "solicitud", titulo = "Para caro",
                                                   cuerpo = "", clave = "sol:h1", autor = "ana"))
  ids$mio <- avisos_personales(CID, "beto", list(tipo = "personal", clase = "solicitud", titulo = "Para beto",
                                                 cuerpo = "", clave = "sol:h2", autor = "ana"))
  df <- leer()
  df$vence[df$id %in% ids$vencido] <- AHORA - 3600
  df$retirado[df$id %in% ids$retirado] <- TRUE
  df$retirado_por[df$id %in% ids$retirado] <- "ana"; df$retirado_en[df$id %in% ids$retirado] <- AHORA - 7200
  assign(paste0(CID, "/", .AVISOS_KEY), df, envir = .mem)
  ESCRITURAS <<- character(); EVENTOS <<- list()
  ids
}
ids <- sembrar()
beto <- usr("beto", T_NO); ana <- usr("ana", T_NO); mod <- usr("mod", T_MOD)
ok("A.0 counter-check: without the argument, nothing changes (no expired, no withdrawn) -- and = historial FALSE",
   setequal(titulos(beto), c("Vivo", "Para beto")) &&
     identical(avisos_visibles(CID, beto), avisos_visibles(CID, beto, historial = FALSE)))
ok("A.1 with historial: the expired one is there too", "Vencido" %in% titulos(beto, historial = TRUE))
ok("A.2 a withdrawn one: NOT for another user", !("Retirado" %in% titulos(beto, historial = TRUE)))
ok("A.3 ...yes for its author (propios) and for a moderator",
   "Retirado" %in% titulos(ana, propios = TRUE, historial = TRUE) && "Retirado" %in% titulos(mod, historial = TRUE))
ok("A.4 the audience still applies: another tier's notice and someone else's personal one never",
   !any(c("Otro nivel", "Para caro") %in% titulos(beto, historial = TRUE)))
ok("A.5 the author's solicitud comes once, grouped, also in the history",
   sum(titulos(ana, propios = TRUE, historial = TRUE) %in% "Para caro") == 1L)

cat("== B. panorama_historial (pure) ==\n")
avisos_descartar(CID, ids$vivo, "beto")
avisos_marcar_hecho(CID, ids$mio, "beto")
vis <- avisos_visibles(CID, beto, propios = TRUE, historial = TRUE)
h <- panorama_historial(vis, "beto", ultima_visita = format(AHORA - 86400, tz = "UTC", usetz = TRUE), tz = "UTC")
est <- stats::setNames(h$estado, h$titulo)
ok("B.1 states: discarded, done, expired", identical(unname(est[c("Vivo", "Para beto", "Vencido")]),
                                                  c("descartado", "hecho", "vencido")))
ok("B.2 Volver a mostrar only on the discarded row", identical(h$.acciones[h$titulo == "Vivo"], "reactivar") &&
     all(h$.acciones[h$titulo != "Vivo"] == ""))
h2 <- panorama_historial(avisos_visibles(CID, ana, propios = TRUE, historial = TRUE), "ana", tz = "UTC")
ok("B.3 withdrawn wins over everything, with 'Retirado por … · …'",
   identical(h2$estado[h2$titulo == "Retirado"], "retirado") && grepl("ana", h2$detalle[h2$titulo == "Retirado"]))
ok("B.4 the author's solicitud shows '0 de 1' and goes 'Para' its recipients",
   grepl("caro", h2$para[h2$titulo == "Para caro"]) && nzchar(h2$detalle[h2$titulo == "Para caro"]))
h3 <- panorama_historial(vis, "beto", descartados_sesion = ids$vencido, tz = "UTC")
ok("B.5 discarded in this session (staff) counts as discarded", identical(h3$estado[h3$titulo == "Vencido"], "descartado"))
ok("B.6 a plain row: new after the last visit, seen before it", {
  v2 <- vis[vis$titulo == "Vivo", , drop = FALSE]; v2$descartados <- NA_character_
  h4 <- panorama_historial(v2, "beto", ultima_visita = format(AHORA - 86400, tz = "UTC", usetz = TRUE), tz = "UTC")
  h5 <- panorama_historial(v2, "beto", ultima_visita = format(AHORA + 60, tz = "UTC", usetz = TRUE), tz = "UTC")
  identical(h4$estado, "nuevo") && identical(h5$estado, "visto") && identical(h4$.acciones, "") })
ok("B.7 the day is the reader's (dia = date in tz)", identical(h$dia, as.Date(h$cuando, tz = "UTC")))
ok("B.8 empty in, the table's columns out", identical(names(panorama_historial(NULL, "beto")), names(h)))
ok("B.9 done AND then discarded: discarded wins, so it can be shown again", {
  avisos_descartar(CID, ids$mio, "beto")
  h6 <- panorama_historial(avisos_visibles(CID, beto, propios = TRUE, historial = TRUE), "beto", tz = "UTC")
  identical(h6$estado[h6$titulo == "Para beto"], "descartado") && identical(h6$.acciones[h6$titulo == "Para beto"], "reactivar") })

cat("== C. the real modules ==\n")
shared_de <- function(u, staff = FALSE) list(
  interco_v2 = function() list(ar_prefix = "C", ap_prefix = "P", companies = list()),
  company_map = function() CMAP, ic_mode = list(AR = function() "exclude", AP = function() "exclude"),
  df_combined_AR = function() NULL, df_combined_AP = function() NULL, pagar_hoy_db = function() NULL,
  pasivos_provisions_db = function() NULL, sap_snapshot_info = function() list(),
  effective_client_id = function() CID, home_client_id = function() if (staff) "hd-casa" else CID,
  usuario = function() u, current_user_info = function() list(user = u$user, name = u$user, is_staff = staff),
  tier_efectivo = function() u$tier, fx_fix = function() NULL, moneda_base_cliente = function() list(moneda = "MXN"))
historial <- function(u, staff = FALSE, sesion = character(), pasos) {
  ds <- shiny::reactiveVal(sesion); out <- NULL
  suppressWarnings(suppressMessages(shiny::testServer(panoramaHistorialServer,
    args = list(shared = shared_de(u, staff), abierta = shiny::reactive(TRUE), al_volver = function() NULL,
                desc_sesion = ds, soy_staff = function() staff, visita = shiny::reactive(NULL),
                tz = shiny::reactive("UTC")), {
      session$flushReact()
      out <<- pasos(session, filas, ds)
    })))
  out
}
ids <- sembrar(); avisos_descartar(CID, ids$vivo, "beto"); ESCRITURAS <- character(); EVENTOS <- list()
r <- historial(beto, pasos = function(session, filas, ds) {
  e0 <- filas()$estado[filas()$titulo == "Vivo"]
  n0 <- length(ESCRITURAS)
  session$setInputs(`tabla-accion` = list(accion = "reactivar", ids = list(ids$vencido), nonce = 1))   # forged: not discarded
  n1 <- length(ESCRITURAS)
  session$setInputs(`tabla-accion` = list(accion = "reactivar", ids = list(ids$vivo), nonce = 2))
  session$flushReact()
  list(e0 = e0, n0 = n0, n1 = n1, n2 = length(ESCRITURAS), e1 = filas()$estado[filas()$titulo == "Vivo"])
})
ok("C.1 a forged id (not discarded) writes nothing", r$e0 == "descartado" && r$n1 == r$n0)
ok("C.2 Volver a mostrar (client): ONE write, logged restaurar_aviso; the row is no longer discarded",
   r$n2 - r$n1 == 1L && identical(EVENTOS[[length(EVENTOS)]]$accion, "restaurar_aviso") && r$e1 != "descartado")
ids <- sembrar(); avisos_descartar(CID, ids$vivo, "mod"); ESCRITURAS <- character(); EVENTOS <- list()
r2 <- historial(mod, staff = TRUE, sesion = ids$vencido, pasos = function(session, filas, ds) {
  e0 <- filas()$estado[filas()$titulo == "Vencido"]
  session$setInputs(`tabla-accion` = list(accion = "reactivar", ids = list(ids$vencido, ids$vivo), nonce = 1))
  session$flushReact()
  list(e0 = e0, ds = ds(), e1 = filas()$estado[filas()$titulo == "Vencido"], vivo = filas()$estado[filas()$titulo == "Vivo"])
})
ok("C.3 staff: Volver a mostrar only in the session (the session's id leaves desc_sesion)",
   r2$e0 == "descartado" && !length(r2$ds) && r2$e1 != "descartado")
ok("C.4 staff: NEVER a write in the client (not even for a row discarded in the client's data)",
   !length(ESCRITURAS) && r2$vivo == "descartado")

# Panorama: the link and the lazy mount.
MONTADOS <- 0L
.hist_real <- panoramaHistorialServer
panoramaHistorialServer <- function(...) { MONTADOS <<- MONTADOS + 1L; .hist_real(...) }
ids <- sembrar()
r3 <- NULL
suppressWarnings(suppressMessages(shiny::testServer(panoramaServer,
  args = list(shared = shared_de(beto), activa = shiny::reactive(TRUE), tz = shiny::reactive("UTC")), {
    session$flushReact()
    html <- as.character(output$feed$html)
    m0 <- MONTADOS
    session$setInputs(abrir_historial = 1); session$flushReact()
    m1 <- MONTADOS
    session$setInputs(abrir_historial = 2); session$flushReact()
    r3 <<- list(html = html, m0 = m0, m1 = m1, m2 = MONTADOS, modo = modo())
  })))
panoramaHistorialServer <- .hist_real
ok("C.5 the feed's foot: the 'Ver todo el historial' link (no count: it would cost a second read)",
   grepl(tr("panorama.historial.ver_todo"), r3$html, fixed = TRUE) && grepl("abrir_historial", r3$html, fixed = TRUE))
ok("C.6 mounted lazily: not before the first click, once after (a second click does not mount again)",
   r3$m0 == 0L && r3$m1 == 1L && r3$m2 == 1L && identical(r3$modo, "historial"))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
