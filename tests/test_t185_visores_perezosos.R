# =============================================================================
# tests/test_t185_visores_perezosos.R
# T185 (1). Ajustes' Actividad (auditLogViewerServer, own_client) and Archivos
# de pago (pagosAuditViewerServer) are created in every session
# (tiers_module.R), and their observers read the whole log at every
# opening, Ajustes open or not: an observe / observeEvent is never
# suspended (~0.65 s of S3 in series, PERF11). Now fetch() waits for the first
# hdt_vista v = 1 of its own table (T102, .audit_visto()). On the real
# modules, the real hd_table (T102's gate, options(hdt.esperar_vista = TRUE)
# as app.R) and the in-memory S3, for each viewer:
#   1  the session opens: 0 reads, nothing sent to the table; the caller's
#      "just acted" signal (Actividad) or Actualizar (Archivos) before the
#      table is seen: still 0;
#   2  the table's container is there but hidden (v = 0): still 0;
#   3  the table is seen (v = 1): 1 read, and the table gets the log in ONE
#      send -- never an empty table first and then the rows (the gate runs
#      ahead of the table's own observer);
#   3b ... also where Shiny would run the table's observer first (context
#      ids on either side of a power of ten), with a control that shows the
#      sweep gets there: the same gate without its priority sends an empty
#      table first;
#   4  hidden and seen again: no other read (seen stays seen);
#   5  once seen, Actualizar reads again (1 more), as before;
#   6  without options(hdt.esperar_vista) (tests, fixtures): it reads at the
#      opening, as before.
# Mutants (scratchpad, by T185_VISOR_R / T185_PAGOS_R: another copy of the
# file): either gate gone; the gate behind the table's observer; "seen"
# that follows v; a gate that ignores the option -- each must fail somewhere.
# Run from project root:  Rscript --vanilla tests/test_t185_visores_perezosos.R
# =============================================================================
Sys.setenv(TZ = "UTC")
cat("=== test_t185_visores_perezosos ===\n\n")
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(tibble) })
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else { cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/s3_memoria.R")
source("tests/helpers/server_usuarios_archivos.R")
cargar_server_usuarios(reemplazos = c(
  "R/audit_log_viewer_module.R"   = Sys.getenv("T185_VISOR_R", "R/audit_log_viewer_module.R"),
  "R/pagos_audit_viewer_module.R" = Sys.getenv("T185_PAGOS_R", "R/pagos_audit_viewer_module.R")))
# In full, for the seed below: add_pago_generado() needs its constants
# (.MAX_PAGOS_ROWS), which the loader (definitions only) leaves out.
suppressMessages(source("R/pagos_generados_persistence.R"))

# Stand-ins, after the loader: who may see what is not this test's question.
.audit_viewer_resolve_perms <- function(shared) list(can_view_client_audit_logs = TRUE, can_view_staff_audit_log = FALSE)
.payment_audit_can_view <- function(shared) TRUE
.btr_servidor <- function(input, output, session, shared, al_terminar = function() NULL) invisible(NULL)

# What is counted: each read of a log, and each set of rows sent to a table.
G <- new.env()
.leer_actividad <- read_audit_log_scoped
read_audit_log_scoped <- function(...) { G$lecturas <- G$lecturas + 1L; .leer_actividad(...) }
.leer_pagos <- read_pagos_generados
read_pagos_generados <- function(...) { G$lecturas <- G$lecturas + 1L; .leer_pagos(...) }
.hd_filas <- hd_filas
hd_filas <- function(datos, columnas, id_col = "id") { G$envios <- c(G$envios, nrow(datos)); .hd_filas(datos, columnas, id_col) }

# ── The logs (in memory) ───────────────────────────────────────────────────
s3_memoria_reset()
ahora <- Sys.time()
for (k in 1:3) log_action(user = "ana", module = "pasivos", action = paste0("accion_", k), description = "d",
                          client_id = "networks", viewer_home_client_id = "networks")
p <- .audit_pending[["networks"]]; p$ts <- ahora - c(30, 20, 10) * 60; .audit_pending[["networks"]] <- p
invisible(.audit_flush_pending("networks"))
pago <- function(user) list(
  id = uuid::UUIDgenerate(), ts = ahora - 3600, user = user, client_id = "networks",
  empresa = "Networks Group", moneda = "MXN", cuenta_origen = "012180001234567890",
  banco_origen = NA_character_, n_pagos = 2L, total = 1500, beneficiarios = "[]",
  source = "individual", archivo = "pagos_t185.txt")
invisible(add_pago_generado(pago("tesoreria3"), client_id = "networks"))
invisible(add_pago_generado(pago("larm3"), client_id = "networks"))

shared_base <- function() list(
  current_user_info   = function() list(user = "ana", tier = "finance", client_id = "networks", is_staff = FALSE),
  home_client_id      = function() "networks",
  effective_client_id = function() "networks",
  usuario             = function() "ana",
  refresh_signal      = reactiveVal(0L))

VISORES <- list(
  actividad = list(server = auditLogViewerServer, args = function(sh) list(shared = sh, mode = "own_client"),
                   tabla = "audit_t", refrescar = "audit_refresh", filas = 3L),
  pagos     = list(server = pagosAuditViewerServer, args = function(sh) list(shared = sh),
                   tabla = "pagos_t", refrescar = "pagos_refresh", filas = 2L))

vista <- function(session, tabla, v) {
  x <- list(); x[[paste0(tabla, "-hdt_vista")]] <- list(v = as.integer(v), n = 1L)
  do.call(session$setInputs, x); session$flushReact()
}
pulsar <- function(session, id, n) { x <- list(); x[[id]] <- n; do.call(session$setInputs, x); session$flushReact() }
cuenta <- function() list(lecturas = G$lecturas, envios = G$envios)

# The whole story on one session; what it saw, by step, to R.
# ocultas: how many hidden reports (v = 0) come before the first v = 1.
historia <- function(vz, ocultas = 1L) {
  G$lecturas <- 0L; G$envios <- integer(); R <- new.env()
  sh <- shared_base()
  tryCatch(suppressWarnings(suppressMessages(testServer(vz$server, args = vz$args(sh), {
    session$flushReact()
    R$abre <- cuenta()                                                            # 1
    sh$refresh_signal(1L); session$flushReact()
    if (identical(vz$tabla, "pagos_t")) pulsar(session, vz$refrescar, 1L)
    R$senal <- cuenta()
    for (i in seq_len(ocultas)) vista(session, vz$tabla, 0L)
    R$oculta <- cuenta()                                                          # 2
    vista(session, vz$tabla, 1L)
    R$vista <- cuenta(); R$filas <- tryCatch(nrow(fetched()), error = function(e) NA_integer_)  # 3
    vista(session, vz$tabla, 0L); vista(session, vz$tabla, 1L)
    R$otra_vez <- cuenta()                                                        # 4
    pulsar(session, vz$refrescar, 2L)
    R$actualizar <- cuenta()                                                      # 5
  }))), error = function(e) message("  testServer: ", conditionMessage(e)))
  as.list(R)
}
sin_opcion <- function(vz) {
  G$lecturas <- 0L; G$envios <- integer(); R <- new.env()
  old <- options(hdt.esperar_vista = NULL); on.exit(options(old))
  tryCatch(suppressWarnings(suppressMessages(testServer(vz$server, args = vz$args(shared_base()), {
    session$flushReact()
    R$abre <- cuenta(); R$filas <- tryCatch(nrow(fetched()), error = function(e) NA_integer_)
  }))), error = function(e) message("  testServer: ", conditionMessage(e)))
  as.list(R)
}
# 3b: Shiny's context ids are moved (its internal counter; fails by name if
# it is gone) to just below 10^9 before the hidden report: 10 sessions, one
# per offset. The counter is set before each session too, so no id repeats
# one of the session's own.
.entorno_reactivo <- shiny:::.getReactiveEnvironment()
mover_ids <- function(a) {
  if (!is.integer(.entorno_reactivo$.nextId)) stop("shiny's .nextId is not there: rewrite 3b")
  .entorno_reactivo$.nextId <- as.integer(a)
}
barrido <- function(vz) lapply(1:10, function(antes) {
  G$lecturas <- 0L; G$envios <- integer(); R <- new.env()
  mover_ids(1e9 - 50000)
  tryCatch(suppressWarnings(suppressMessages(testServer(vz$server, args = vz$args(shared_base()), {
    session$flushReact()
    mover_ids(1e9 - antes)
    vista(session, vz$tabla, 0L); vista(session, vz$tabla, 1L)
    R$lecturas <- G$lecturas; R$envios <- G$envios
  }))), error = function(e) message("  testServer: ", conditionMessage(e)))
  as.list(R)
})
.audit_visto_sin_prioridad <- eval(parse(text = sub(", priority = 10)", ")", paste(deparse(.audit_visto), collapse = "\n"), fixed = TRUE)))
ver <- function(x) paste(names(x), vapply(x, function(e) paste(unlist(e), collapse = ","), ""), sep = "=", collapse = " | ")

options(hdt.esperar_vista = TRUE)   # as app.R (T102)
for (nombre in names(VISORES)) {
  vz <- VISORES[[nombre]]
  cat(sprintf("\n-- %s (%s) --\n", nombre, vz$tabla))
  r <- historia(vz)
  ok(sprintf("%s 1 the session opens: 0 reads, nothing sent to the table", nombre),
     identical(r$abre$lecturas, 0L) && !length(r$abre$envios), ver(r))
  ok(sprintf("%s 1 %s before the table is seen: still 0 reads", nombre,
             if (nombre == "actividad") "the caller's \"just acted\" signal" else "Actualizar"),
     identical(r$senal$lecturas, 0L), ver(r))
  ok(sprintf("%s 2 the container is there but hidden (v = 0): still 0 reads", nombre),
     identical(r$oculta$lecturas, 0L) && !length(r$oculta$envios), ver(r))
  ok(sprintf("%s 3 the table is seen (v = 1): 1 read, and fetch() has the log's %d rows", nombre, vz$filas),
     identical(r$vista$lecturas, 1L) && identical(r$filas, vz$filas), ver(r))
  ok(sprintf("%s 3 ... and the table gets them in one send (no empty table first)", nombre),
     identical(r$vista$envios, vz$filas), ver(r))
  ok(sprintf("%s 4 hidden and seen again: no other read", nombre),
     identical(r$otra_vez$lecturas, 1L), ver(r))
  ok(sprintf("%s 5 once seen, Actualizar reads again (1 more)", nombre),
     identical(r$actualizar$lecturas, 2L), ver(r))
  # 3b. Shiny invalidates an input's dependents in the TEXT order of their
  # context ids ("1000" before "999"): the gate, created first, runs first --
  # except when its id and the table's fall on either side of a power of ten.
  # There, without the priority, the table read fetch() first (NULL) and sent
  # an empty table, then the rows. The ids are moved to just below 10^9 (one
  # hidden report, then v = 1, at 10 offsets); the same gate WITHOUT the
  # priority is the control: it must send an empty table first at least
  # once, or this sweep no longer reaches that order (Shiny changed).
  b_real <- barrido(vz)
  b_ctrl <- local({ .real <- .audit_visto; on.exit(assign(".audit_visto", .real, envir = globalenv()))
    assign(".audit_visto", .audit_visto_sin_prioridad, envir = globalenv()); barrido(vz) })
  resumen <- function(b) paste(vapply(b, function(x) paste(x$envios, collapse = ","), ""), collapse = " | ")
  ok(sprintf("%s 3b control: without the priority, an empty table is sent first in some of the 10 orders", nombre),
     any(vapply(b_ctrl, function(x) length(x$envios) > 1L && x$envios[1] == 0L, TRUE)), resumen(b_ctrl))
  ok(sprintf("%s 3b with the gate: one read and one send in all 10", nombre),
     all(vapply(b_real, function(x) identical(x$lecturas, 1L) && identical(x$envios, vz$filas), TRUE)), resumen(b_real))
  s <- sin_opcion(vz)
  ok(sprintf("%s 6 without options(hdt.esperar_vista): it reads at the opening, as before", nombre),
     identical(s$abre$lecturas, 1L) && identical(s$filas, vz$filas), ver(s))
}

s3_memoria_restaurar()
cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
