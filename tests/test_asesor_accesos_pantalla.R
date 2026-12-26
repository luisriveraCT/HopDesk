# =============================================================================
# tests/test_asesor_accesos_pantalla.R -- Usuarios › Accesos with the
# temporary accesses to «Bitácora del asesor» (R/tiers_module.R over
# R/asesor_accesos.R; E2 paso 0 §2.4; paso 1, part 3b). In-memory S3,
# synthetic data.
#   1  the rows: the advisor's accesses after the visits, with Tipo and id
#      "asesor:<id>"; one without an expiry is not live; other staff sees
#      only its own
#   2  the table: the Tipo column; ⊘ names "asesor:<id>"; an unreadable
#      advisor table is the table's notice, never "no accesses"
#   3  giving (tiersServer's own handler): only with both keys; only a staff
#      account of the list, an active client and 1/8/24/72 h; never in
#      hop_grants
#   4  revoking: at once, with its summary; the visits' path is untouched;
#      not without both keys
#   5  opening the tab sends the summaries of expired accesses, once
# Run from project root:  Rscript tests/test_asesor_accesos_pantalla.R
# =============================================================================
cat("=== test_asesor_accesos_pantalla ===\n\n")
source("tests/helpers/asesor_base.R")
Sys.setenv(S3_BUCKET = "antiguedad-rds-dev")
AHORA <- Sys.time()
GRANTS_KEY <- .s3_key("hop_grants.rds", client_id = .HD_ADMIN_CID)
ACC_KEY <- .s3_key(ASESOR_ACCESOS_LLAVE, client_id = .HD_ADMIN_CID)
REG <- data.frame(client_id = c("networks", "inactivo", .HD_ADMIN_CID), display_name = c("Networks", "Inactivo", "HopDesk"),
                  status = c("active", "inactive", "active"), stringsAsFactors = FALSE)
STAFF <- data.frame(username = c("beto", "mouse"), display_name = c("Beto", "Mouse"), tier = c(nivel_ti(), nivel_tope()),
                    deleted = FALSE, stringsAsFactors = FALSE)
visita <- function(id, quien, cid, expira = NA)
  data.frame(id = id, request_id = "r", grantee = quien, client_id = cid, granted_by = "mouse", granted_at = AHORA - 60,
             expires_at = as.POSIXct(expira), revoked = FALSE, stringsAsFactors = FALSE)
acc <- function(id, quien, cid, expira, rev = FALSE)
  data.frame(id = id, grantee = quien, client_id = cid, expires_at = as.POSIXct(expira), revoked = rev, stringsAsFactors = FALSE)

cat("== 1. Filas ==\n")
G <- visita("g-1", "beto", "networks", AHORA + 3600)
A <- rbind(acc("a-1", "beto", "networks", AHORA + 7200), acc("a-2", "carla", "networks", AHORA + 7200),
           acc("a-3", "beto", "networks", NA), acc("a-4", "beto", "networks", AHORA + 60, rev = TRUE))
p <- .accesos_filas(G, REG, principal = TRUE, me = "mouse", ahora = AHORA, asesor = A)
s <- .accesos_filas(G, REG, principal = FALSE, me = "beto", ahora = AHORA, asesor = A)
ok("1.1 las visitas y despues los de la bitacora, con su tipo e id «asesor:»",
   identical(p$id, c("g-1", "asesor:a-1", "asesor:a-2")) && identical(p$tipo, c("visita", "bitacora", "bitacora")) &&
   identical(p$cliente, rep("Networks", 3)))
ok("1.2 uno sin vencimiento o revocado no esta vivo; otro staff ve solo los suyos",
   !"asesor:a-3" %in% p$id && !"asesor:a-4" %in% p$id && identical(s$id, c("g-1", "asesor:a-1")))
ok("1.3 sin accesos de la bitacora, igual que antes (con su tipo)",
   identical(.accesos_filas(G, REG, TRUE, "mouse", AHORA)$tipo, "visita") && !nrow(.accesos_filas(NULL, REG, TRUE, "x", AHORA, NULL)))

cat("\n== 2. La tabla ==\n")
sembrar <- function() {
  s3_memoria_reset()
  assign(GRANTS_KEY, G, envir = .mem)
  assign(.s3_key("client_registry.rds", client_id = .HD_ADMIN_CID), REG, envir = .mem)
}
tabla <- function(pasos) {
  avisos <- character(0); caja <- new.env(); caja$rev <- character(0)
  later::with_temp_loop(withCallingHandlers(shiny::testServer(tiers_accesos_server,
    args = list(permitido = shiny::reactive(TRUE), principal = shiny::reactive(TRUE), me = shiny::reactive("mouse"),
                puede_revocar = shiny::reactive(TRUE), refresh = shiny::reactiveVal(0L), accesos_asesor = asesor_accesos_leer), {
      shiny::observe({ r <- session$returned$revocar(); if (!is.null(r)) caja$rev <- c(caja$rev, r$id) })
      session$flushReact()
      caja$filas <- tryCatch(session$returned$datos(), error = function(e) paste("error:", conditionMessage(e)))
      pasos(session)
    }), message = function(m) { avisos <<- c(avisos, conditionMessage(m)); invokeRestart("muffleMessage") }))
  list(filas = caja$filas, rev = caja$rev, fallas = grep("the (datos|aviso) failed", avisos, value = TRUE))
}
sembrar(); id_a <- asesor_acceso_dar("beto", "networks", 8, "mouse")
r <- tabla(function(session) {
  session$setInputs(`tabla-accion` = list(accion = "revocar", ids = paste0("asesor:", id_a), nonce = 1)); session$flushReact()
})
ok("2.1 la tabla lista los dos tipos", is.data.frame(r$filas) && setequal(r$filas$tipo, c("visita", "bitacora")))
ok("2.2 ⊘ en uno de la bitacora lo nombra con su prefijo", identical(r$rev, paste0("asesor:", id_a)))
ok("2.3 la columna Tipo esta en la tabla", grepl("niveles.tablas.accesos.tipo", paste(deparse(body(tiers_accesos_server)), collapse = " "), fixed = TRUE))
sembrar(); invisible(asesor_acceso_dar("beto", "networks", 8, "mouse")); assign(".mem_falla", ACC_KEY, envir = globalenv())
r <- tabla(function(s) s$flushReact())
assign(".mem_falla", character(), envir = globalenv())
ok("2.4 si los accesos de la bitacora no se leen, la tabla avisa la falla (nunca «no hay accesos»)", length(r$fallas) > 0L)

cat("\n== 3-5. Los manejadores de tiersServer ==\n")
NOMBRES <- c("puede_dar_acceso_asesor", "resumir_accesos_asesor", "revocar_acceso_asesor", "accesos_t")
piezas <- list()
buscar <- function(x) {
  if (!is.call(x)) return(invisible())
  if (identical(x[[1]], as.name("<-")) && is.name(x[[2]]) && as.character(x[[2]]) %in% NOMBRES) {
    piezas[[length(piezas) + 1L]] <<- x; return(invisible()) }
  if (identical(x[[1]], as.name("observeEvent"))) {
    txt <- paste(deparse(x[[2]], width.cutoff = 500L), collapse = " ")
    cuerpo <- paste(deparse(x, width.cutoff = 500L), collapse = " ")
    if (txt %in% c("input$btn_abv_dar", "accesos_t$revocar()") ||
        (txt == "input$main_tab" && grepl("resumir_accesos_asesor", cuerpo, fixed = TRUE))) {
      piezas[[length(piezas) + 1L]] <<- x; return(invisible()) }
  }
  for (k in seq_along(as.list(x))) if (is.call(x[[k]])) buscar(x[[k]])
}
buscar(body(tiersServer))
ok("3.0 tiersServer tiene las piezas: permiso, resumen, revocar, la tabla y sus tres manejadores", length(piezas) == 7L)
AVISOS <- list()
servidor <- function(perms, pasos) {
  sembrar()
  later::with_temp_loop(suppressMessages(shiny::testServer(function(input, output, session) {
    current_tier <- shiny::reactive(nivel_tope()); is_principal <- shiny::reactive(TRUE)
    staff_perms <- shiny::reactive(perms)
    hop_refresh <- shiny::reactiveVal(0L); activity_refresh <- shiny::reactiveVal(0L)
    shared <- list(current_user = function() "mouse", home_client_id = function() .HD_ADMIN_CID,
                   current_user_info = shiny::reactive(list(is_staff = TRUE, user = "mouse")), hop_grants_db = shiny::reactiveVal(NULL))
    auth_load_usuarios <- function(...) STAFF
    bump_sync_version <- function(...) invisible(NULL)
    showNotification <- function(texto, ..., type = "default") { AVISOS[[length(AVISOS) + 1L]] <<- list(texto = texto, tipo = type); invisible("id") }
    for (x in piezas) eval(x)
    session$flushReact()
    pasos(session)
  }, {})))
}
AMBOS <- list(can_manage_hopdesk_perms = TRUE, can_read_asesor_bitacora = TRUE)
dar <- function(s, quien = "beto", cid = "networks", horas = "8", n = 1) {
  s$setInputs(abv_grantee = quien, abv_cliente = cid, abv_horas = horas); s$setInputs(btn_abv_dar = n) }
accesos <- function() tryCatch(asesor_accesos_leer(), error = function(e) NULL)
servidor(AMBOS, function(s) {
  dar(s)
  a <- accesos()
  ok("3.1 con las dos llaves: el acceso queda en su tabla, con la duracion elegida, y no en hop_grants",
     nrow(a) == 1L && a$grantee == "beto" && a$client_id == "networks" && a$granted_by == "mouse" &&
     as.numeric(difftime(a$expires_at, a$granted_at, units = "hours")) == 8 && nrow(get(GRANTS_KEY, envir = .mem)) == 1L)
  dar(s, quien = "mouse", n = 2); dar(s, quien = "zoe", n = 3); dar(s, cid = .HD_ADMIN_CID, n = 4)
  dar(s, cid = "inactivo", n = 5); dar(s, horas = "2", n = 6); dar(s, horas = "0", n = 7)
  ok("3.2 nada fuera de la lista: el nivel principal, alguien que no es staff, la bitacora interna, un cliente inactivo, 2 h o 0 h",
     nrow(accesos()) == 1L && identical(AVISOS[[length(AVISOS)]]$texto, tr("niveles.asesor_accesos.aviso.datos")))
})
servidor(list(can_manage_hopdesk_perms = TRUE), function(s) {
  dar(s)
  ok("3.3 sin can_read_asesor_bitacora no se da nada", !nrow(accesos()))
})
servidor(list(can_read_asesor_bitacora = TRUE), function(s) {
  dar(s)
  ok("3.4 sin can_manage_hopdesk_perms tampoco", !nrow(accesos()))
})
notifs <- function() tryCatch(leer_hd_admin("notifications.rds", .schema_notifications), error = function(e) NULL)
servidor(AMBOS, function(s) {
  dar(s); id <- accesos()$id
  s$setInputs(`accesos-tabla-accion` = list(accion = "revocar", ids = paste0("asesor:", id), nonce = 1)); s$flushReact()
  n <- notifs()
  ok("4.1 ⊘ revoca el acceso en el acto y manda su resumen", isTRUE(accesos()$revoked) && isTRUE(accesos()$resumen_enviado) &&
     is.data.frame(n) && any(n$type == "asesor_acceso_fin") && any(grepl("Networks", n$message, fixed = TRUE)))
  ok("4.2 la visita no se toca", !any(get(GRANTS_KEY, envir = .mem)$revoked %in% TRUE))
})
servidor(AMBOS, function(s) {
  dar(s); id <- accesos()$id
  s$setInputs(`accesos-tabla-accion` = list(accion = "revocar", ids = "g-1", nonce = 1)); s$flushReact()
  ok("4.3 ⊘ en una visita sigue su camino de siempre", isTRUE(get(GRANTS_KEY, envir = .mem)$revoked[1]) && !isTRUE(accesos()$revoked))
})
servidor(list(can_manage_hopdesk_perms = TRUE), function(s) {
  asesor_acceso_dar("beto", "networks", 1, "mouse"); id <- accesos()$id
  s$setInputs(`accesos-tabla-accion` = list(accion = "revocar", ids = paste0("asesor:", id), nonce = 1)); s$flushReact()
  ok("4.4 sin can_read_asesor_bitacora, ⊘ no revoca uno de la bitacora", !isTRUE(accesos()$revoked))
})
servidor(AMBOS, function(s) {
  asesor_acceso_dar("beto", "networks", 1, "mouse", ahora = AHORA - 7200)
  s$setInputs(main_tab = "usuarios"); s$setInputs(main_tab = "hop_perms")
  n1 <- notifs(); s$setInputs(main_tab = "usuarios"); s$setInputs(main_tab = "hop_perms")
  n2 <- notifs()
  ok("5.1 abrir Accesos manda el resumen de un acceso vencido, una sola vez",
     isTRUE(accesos()$resumen_enviado) && sum(n1$type == "asesor_acceso_fin") == 1L && sum(n2$type == "asesor_acceso_fin") == 1L &&
     any(grepl(tr("niveles.asesor_accesos.motivo.vencido"), n1$message, fixed = TRUE)))
})

terminar_prueba("test_asesor_accesos_pantalla")
