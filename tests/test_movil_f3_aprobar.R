# =============================================================================
# tests/test_movil_f3_aprobar.R  (MÓVIL F3: approve and comment from the phone)
# Paso 0: hopdesk_coord/tablas/tareas/MOVIL_F3_aprobar_paso0.md
#   Parte 1 -- one tap to THAT requisition:
#     - the module's abrir_por_id(id) (R/requisiciones_module.R), over the real
#       module (shiny::testServer) and tests/helpers/requisiciones_fixture_app.R
#       (in-memory S3; aws.s3 is never patched): a good id opens its detail; an
#       id that is not a UUID, or a session without can_view_requisiciones,
#       takes nothing; with the tab closed (no list read) the id waits and
#       opens once the tab opens; an unknown UUID opens nothing;
#     - app.R: shared$req_abrir_detalle (the bridge Panorama's REQ:<id> calls,
#       E2) chooses the tab REQ only when the module took the id; ?req=<id> is
#       read once per session, signed in, with the permissions read;
#     - the requisition notices link REQ:<id> (tests/test_t62_req_avisos.R) and
#       the e-mail's button ?req=<id> (tests/test_t138_notif_job.R, 2b).
#   Parte 2 -- www/req_movil.css: only at 768 px or less, only the detail
#     window, colours by role, every var defined; app.R loads it once.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla tests/test_movil_f3_aprobar.R
# =============================================================================
cat("=== test_movil_f3_aprobar ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(r))
}
leer <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

# ── Parte 1: the module ──────────────────────────────────────────────────────
Sys.setenv(REQ_NIVEL = "", REQ_USUARIO = "", HD_ARRANQUE_NULL = "", REQ_FALLA_LECTURA = "", REQ_OVERRIDES = "",
           REQ_ABRIR_PROVISION = "", REQ_VACIO = "", REQ_APROBACION = "1", REQ_AUTO = "")
invisible(suppressMessages(source("tests/helpers/requisiciones_fixture_app.R")$value))
ver <- niveles_cliente()[vapply(niveles_cliente(), function(t) isTRUE(permisos_resueltos(t)[["can_view_requisiciones"]]), logical(1))][1]
sin <- niveles_cliente()[vapply(niveles_cliente(), function(t) !isTRUE(permisos_resueltos(t)[["can_view_requisiciones"]]), logical(1))][1]
todas <- requisiciones_vista(CID, usuario = "dani", incluir_pagadas = TRUE)
uno <- todas$id[todas$etapa != "papelera"][1]
compartido <- function(nivel) list(
  effective_client_id = reactive(CID),
  usuario = reactive(list(user = "dani", name = "dani", tier = nivel, is_staff = FALSE, permisos = permisos_resueltos(nivel))),
  company_map = reactive(c(NCS = "Networks Crossdocking Services", NTS = "Networks Trucking Services")),
  empresas_db = reactive(.req_fixture_empresas), empresa_sel = reactiveVal(c("Networks Crossdocking Services", "Networks Trucking Services")),
  currency_choices = list(AP = reactiveVal(c("MXN", "USD")), AR = reactiveVal(c("MXN", "USD"))),
  proveedores_db = reactiveVal(NULL))
ok(sprintf("the seed has requisitions to open (%d; a tier that sees them: %s, one that does not: %s)", nrow(todas), ver, sin),
   nrow(todas) > 0L && !is.na(ver) && !is.na(sin) && grepl("^[0-9a-f]{8}(-[0-9a-f]{4}){3}-[0-9a-f]{12}$", uno))

# The notices shown to the session are kept (the mock session is not locked).
avisos <- character()
abre <- function(nivel, activa_ini, pasos) {
  act <- reactiveVal(activa_ini); acc <- new.env(); acc$v <- list(); acc$avisos <- character()
  suppressWarnings(testServer(requisicionesServer, args = list(shared = compartido(nivel), activa = act), {
    raiz_s <- session$rootScope(); raiz_s$sendNotification <- function(type, message) acc$avisos <- c(acc$avisos, paste(unlist(message$html %||% message), collapse = " "))
    session$flushReact()
    for (p in pasos) acc$v[[length(acc$v) + 1L]] <- p(session, act)
  }))
  avisos <<- acc$avisos
  acc$v
}
es <- jsonlite::fromJSON("www/i18n/es.json"); en <- jsonlite::fromJSON("www/i18n/en.json")
NO_DISP <- es[["requisiciones.error.enlace_no_disponible"]]
det <- function() function(session, act) { r <- session$getReturned(); session$flushReact(); r$detalle_id() %||% NA_character_ }   # NA: none open
r <- abre(ver, TRUE, list(function(session, act) isTRUE(session$getReturned()$abrir_por_id(uno)), det()))
ok("a good id is taken and its detail opens (the tab open, its list read)", isTRUE(r[[1]]) && identical(r[[2]], uno))
r <- abre(ver, TRUE, list(function(session, act) isTRUE(session$getReturned()$abrir_por_id(toupper(uno))), det()))
ok("the same id in capitals opens the same one", isTRUE(r[[1]]) && identical(r[[2]], uno))
r <- abre(ver, TRUE, list(function(session, act) c(isTRUE(session$getReturned()$abrir_por_id("REQ-2026-0001")),
                                                   isTRUE(session$getReturned()$abrir_por_id("../x")),
                                                   isTRUE(session$getReturned()$abrir_por_id(NA)),
                                                   isTRUE(session$getReturned()$abrir_por_id(NULL))), det()))
ok("a folio, a path, NA or nothing is not an id: nothing taken, nothing opens", identical(r[[1]], rep(FALSE, 4L)) && is.na(r[[2]]))
r <- abre(sin, TRUE, list(function(session, act) isTRUE(session$getReturned()$abrir_por_id(uno)), det()))
ok("without can_view_requisiciones nothing is taken, nothing opens (checked on the server)", !isTRUE(r[[1]]) && is.na(r[[2]]))
r <- abre(ver, FALSE, list(function(session, act) isTRUE(session$getReturned()$abrir_por_id(uno)), det(),
                           function(session, act) { act(TRUE); session$flushReact(); session$getReturned()$detalle_id() %||% NA_character_ }))
ok("the tab closed: the id waits (no list read, nothing open), and opens once the tab opens",
   isTRUE(r[[1]]) && is.na(r[[2]]) && identical(r[[3]], uno) && !any(grepl(NO_DISP, avisos, fixed = TRUE)))
r <- abre(ver, TRUE, list(function(session, act) isTRUE(session$getReturned()$abrir_por_id("00000000-0000-4000-8000-000000000000")), det()))
ok(sprintf("an id not in the session's list (gone, or someone else's) opens nothing and says so: «%s»", paste(avisos, collapse = " | ")),
   isTRUE(r[[1]]) && is.na(r[[2]]) && any(grepl(NO_DISP, avisos, fixed = TRUE)))
r <- abre(ver, FALSE, list(function(session, act) isTRUE(session$getReturned()$abrir_por_id("00000000-0000-4000-8000-000000000000")), det(),
                           function(session, act) { act(TRUE); session$flushReact(); session$getReturned()$detalle_id() %||% NA_character_ }))
ok("the list not read yet and an id not in it: it waits, then says so once the list is read (never silent)",
   isTRUE(r[[1]]) && is.na(r[[2]]) && is.na(r[[3]]) && sum(grepl(NO_DISP, avisos, fixed = TRUE)) == 1L)
ok("the notice in both languages, from the dictionary",
   nzchar(NO_DISP %||% "") && nzchar(en[["requisiciones.error.enlace_no_disponible"]] %||% "") &&
     grepl("tr(\"requisiciones.error.enlace_no_disponible\")", leer("R/requisiciones_module.R"), fixed = TRUE))

# ── Parte 1: app.R ───────────────────────────────────────────────────────────
app <- leer("app.R")
ok("app.R: shared$req_abrir_detalle asks the module, and chooses REQ only when it took the id",
   grepl("req_abrir_detalle = function(id) {\n      f <- req_puente$abrir_detalle\n      if (!is.function(f) || !isTRUE(f(id))) return(invisible(FALSE))\n      updateNavbarPage(session, \"nav\", selected = \"REQ\")\n      invisible(TRUE)\n    },", app, fixed = TRUE) &&
     grepl("req_puente$abrir_detalle <- req_srv$abrir_por_id", app, fixed = TRUE))
ok("app.R: ?req=<id> read once per session, signed in and with its permissions read, never in the sign-in gate",
   grepl("if (isTRUE(req_enlace_visto()) || .es_puerta) return()", app, fixed = TRUE) &&
     grepl("identical(info$user, \"unknown\") || !isTRUE(.permisos_fuentes(info, tier_efectivo())$leidos)) return()", app, fixed = TRUE) &&
     grepl("req_enlace_visto(TRUE)\n", app, fixed = TRUE) &&
     grepl("parseQueryString(isolate(session$clientData$url_search) %||% \"\")$req", app, fixed = TRUE) &&
     grepl("isolate(shared$req_abrir_detalle(id))", app, fixed = TRUE))
ok("app.R: the bridge is in shared before anyone can call it (it reads req_puente, filled after the module starts)",
   regexpr("req_abrir_detalle = function", app) < regexpr("req_puente$abrir_detalle <- ", app, fixed = TRUE))

# ── Parte 2: www/req_movil.css ───────────────────────────────────────────────
css <- leer("www/req_movil.css")
sin_com <- gsub("(?s)/\\*.*?\\*/", "", css, perl = TRUE)
fuera <- gsub("(?s)@media \\(max-width: 768px\\) \\{.*\\}\\s*$", "", sin_com, perl = TRUE)
ok("req_movil.css: every rule inside @media (max-width: 768px)", !grepl("[{}]", fuera) && grepl("@media (max-width: 768px) {", sin_com, fixed = TRUE))
sel <- trimws(unlist(strsplit(gsub("(?s)\\{[^{}]*\\}", "\n", sub("(?s)^.*?@media \\(max-width: 768px\\) \\{", "", sin_com, perl = TRUE), perl = TRUE), "[\n,]")))
sel <- sel[nzchar(sel) & sel != "}"]
ok(sprintf("req_movil.css: only the detail window (%d selectors under .hdreq-det or the dialog that holds it)", length(sel)),
   length(sel) > 5L && all(grepl("^\\.modal-dialog:has\\(\\.hdreq-det\\)|^\\.hdreq-det ", sel)))
temas <- leer("www/hd_temas.css")
paleta_blk <- regmatches(temas, regexpr("(?s):root\\s*\\{[^}]*", temas, perl = TRUE))
paleta <- unique(regmatches(paleta_blk, gregexpr("--hd-[a-z0-9-]+(?=\\s*:)", paleta_blk, perl = TRUE))[[1]])
usadas <- unique(regmatches(sin_com, gregexpr("--hd-[a-z0-9-]+", sin_com))[[1]])
todo <- paste(temas, leer("R/ui_components.R"), leer("www/hd_clasico_legado.css"))
definidas <- unique(regmatches(todo, gregexpr("--hd-[a-z0-9-]+(?=\\s*:)", todo, perl = TRUE))[[1]])
ok(sprintf("req_movil.css: no hex, no palette name, every var defined (%s)", paste(usadas, collapse = ", ")),
   !grepl("#[0-9a-fA-F]{3,8}\\b", sin_com) && !any(usadas %in% setdiff(paleta, c("--hd-esp-2", "--hd-esp-3"))) && all(usadas %in% definidas))
ok("req_movil.css: the decision and comment buttons are whole-width, 44 px; the boxes 16 px (no zoom on touch)",
   grepl(".hdreq-det .hdreq-aprob-botones .btn, .hdreq-det .hdreq-aprob-confirmar .btn { width: 100%; min-height: 44px;", css, fixed = TRUE) &&
     grepl(".hdreq-det .hdreq-comentar .btn { width: 100%; min-height: 44px;", css, fixed = TRUE) &&
     grepl(".hdreq-det textarea, .hdreq-det input[type=\"text\"] { font-size: 16px; }", css, fixed = TRUE))
ok("app.R loads req_movil.css once, with ?v=",
   lengths(regmatches(app, gregexpr('href = "req_movil\\.css\\?v=[0-9]+"', app))) == 1L)
ok("the classes it styles exist in the module (.hdreq-det, -aprob-botones, -aprob-confirmar, -comentar, -det-barra, -det-acciones, -det-historial)", {
  m <- leer("R/requisiciones_module.R")
  all(vapply(c("hdreq-det ", "hdreq-aprob-botones", "hdreq-aprob-confirmar", "hdreq-comentar", "hdreq-det-barra",
               "hdreq-det-acciones", "hdreq-det-historial"), function(k) grepl(k, m, fixed = TRUE), logical(1))) })

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
