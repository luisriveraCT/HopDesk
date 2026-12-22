# =============================================================================
# tests/test_pan_clima_vinculos.R
# Luis (2026-12-18), Panorama:
#   A  the Clima is Treasury's state: only the CxC threshold alerts (umbral:)
#      are "alertas" with the CxC sentence, and a requisition waiting for this
#      user's approval (reqpend|...|por_aprobar) is its own cause with its own
#      sentence. The system's automatic avisos (T72's unlogged write -- 24 in
#      hd-admin --, repeated logins, the weekly-email and queue watchers) never
#      cloud it, not even urgent; what a person publishes urgent still does.
#   B  «nada se acumula»: live automatic avisos with the same clave are one
#      feed item, the newest, with contador = the sum and every id, so
#      discarding it takes the group (panorama_ids_de()); the history
#      (agrupar = FALSE) still shows each one.
#   C  links go to the exact place: an automatic aviso without its own link
#      opens what its origin is about (umbral -> VEN, reqpend -> REQ); the
#      Hoy cards go to the Calendar on Cobros (CAL_AR) or Pagos (CAL_AP)
#      through PANORAMA_DESTINOS, whose labels are in both dictionaries; the
#      module sends the ledger through the Calendar's own input.
# Must FAIL on origin/master 4c04646f.
# Run from project root:  Rscript --vanilla tests/test_pan_clima_vinculos.R
# =============================================================================
cat("=== test_pan_clima_vinculos ===\n\n")
suppressPackageStartupMessages(library(shiny))
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, det = NULL) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L; if (!is.null(det)) cat("   ", det, "\n") }
  invisible(isTRUE(result))
}
`%||%` <- function(a, b) if (is.null(a)) b else a
.i18n_dir <- file.path(getwd(), "www", "i18n")
for (f in c("R/i18n.R", "R/monedas.R", "R/ui_components.R", "R/tier_registry.R", "R/permisos.R", "R/avisos.R",
            "R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R", "R/hd_table.R",
            "R/avisos_alertas_module.R", "R/agenda_filas.R", "R/panorama_datos.R", "R/panorama_publicar_module.R",
            "R/panorama_module.R"))
  suppressMessages(source(f))

MX <- "America/Mexico_City"
AHORA <- as.POSIXct("2026-12-18 10:00", tz = MX)
SAP_OK <- list(viejo = FALSE)
k <- 0L
aviso <- function(clave = NA_character_, tipo = "automatico", severidad = "atencion", hace_h = 1, contador = 1L) {
  k <<- k + 1L
  t <- as.POSIXct(AHORA, tz = "UTC") - hace_h * 3600
  tibble::tibble(id = sprintf("id%03d", k), tipo = tipo, clase = if (tipo == "publicado") "comunicado" else NA_character_,
                 titulo = "t", cuerpo = "", severidad = severidad, niveles = "[]", usuarios = "[]",
                 permiso = NA_character_, clave = clave, contador = contador, enlace = NA_character_,
                 creado_por = "sistema", creado = t, actualizado = t, vence = as.POSIXct(NA, tz = "UTC"),
                 retirado = FALSE, retirado_por = NA_character_, retirado_en = as.POSIXct(NA, tz = "UTC"),
                 hechos = "[]", descartados = NA_character_)
}
t72 <- function(n) dplyr::bind_rows(lapply(seq_len(n), function(i) aviso("t72:sin_evento:networks", hace_h = i)))
feed <- function(...) panorama_feed(dplyr::bind_rows(...), usuario = "luis")
clima <- function(f, ...) panorama_clima(f, sap = SAP_OK, ahora = AHORA, tz = MX, ...)
porque <- function(cl) paste(panorama_clima_porque(cl, idioma = "es"), collapse = " ")
claves_razon <- function(cl) vapply(cl$razones, `[[`, "", "clave")

cat("== A. el Clima ==\n")
cl <- clima(feed(t72(24)))
ok("A1 los 24 avisos de T72 (guardado sin registro) no nublan: despejado, 0 alertas, sin la frase de CxC",
   identical(cl$clima, "despejado") && cl$alertas == 0L && !"panorama.clima.razon.alertas" %in% claves_razon(cl),
   paste(cl$clima, cl$alertas))
cl <- clima(feed(aviso("umbral:cxc_vencidos:sube:NTS:MXN:2026-W51")))
ok("A2 una alerta de umbral nubla a medio, con la razón y la frase de CxC",
   identical(cl$clima, "medio") && cl$alertas == 1L && "panorama.clima.razon.alertas" %in% claves_razon(cl) &&
     grepl("vencidos de CxC", porque(cl)), porque(cl))
cl <- clima(feed(aviso("reqpend|r1|por_aprobar"), aviso("reqpend|r2|por_aprobar")))
ok("A3 dos requisiciones por aprobar: medio, su propia causa y frase, nunca la de CxC",
   identical(cl$clima, "medio") && cl$requisiciones == 2L && cl$alertas == 0L &&
     startsWith(porque(cl), "Medio nublado porque tienes 2 requisiciones por aprobar.") &&
     !grepl("CxC", porque(cl)) && identical(claves_razon(cl)[1], "panorama.clima.razon.requisiciones"), porque(cl))
cl <- clima(feed(aviso("reqpend|r1|por_aprobar")))
ok("A3b una: singular", startsWith(porque(cl), "Medio nublado porque tienes 1 requisición por aprobar."), porque(cl))
cl <- clima(feed(aviso("reqpend|r3|devuelta"), aviso("reqpend|r4|aprobada"), aviso("reqpend|r5|sin_provision")))
ok("A4 las otras etapas de requisiciones no nublan (solo «por aprobar»)", identical(cl$clima, "despejado"), cl$clima)
cl <- clima(feed(aviso("t72:sin_evento:networks", severidad = "urgente"), aviso("login_repetido|ana", severidad = "urgente"),
                 aviso("t31:bloqueo:todo", severidad = "urgente")))
ok("A5 un aviso técnico urgente no nubla (ni nublado ni medio)", identical(cl$clima, "despejado") && cl$urgentes == 0L,
   paste(cl$clima, cl$urgentes))
cl <- clima(feed(aviso(tipo = "publicado", severidad = "urgente")))
ok("A6 lo que una persona publica urgente sí nubla", identical(cl$clima, "nublado") && cl$urgentes == 1L)
cl <- clima(feed(aviso("correo|2026-W51|lunes"), aviso("notif_vigia"), aviso("t72:log:networks"), t72(3)))
ok("A7 los vigías de correo y de la cola, y el rescate de la bitácora, tampoco nublan", identical(cl$clima, "despejado"))
cl <- clima(feed(t72(24), aviso("umbral:cxc_vencidos:sube:NCS:USD:2026-W51")))
ok("A8 con 24 técnicos y 1 de umbral, la frase dice 1 alerta (no 25)",
   cl$alertas == 1L && grepl("hay 1 alerta por un cambio", porque(cl)), porque(cl))
f <- feed(t72(2), aviso("umbral:cxc_vencidos:sube:NTS:MXN:1"))
ok("A9 los técnicos siguen en el feed como Alertas (tipo_feed ale), con su texto",
   sum(f$tipo_feed %in% "ale") == 2L)

cat("\n== B. nada se acumula ==\n")
v <- dplyr::bind_rows(t72(24), aviso("umbral:x"), aviso("umbral:y"), aviso(tipo = "publicado"), aviso(tipo = "publicado"))
f <- panorama_feed(v, usuario = "luis")
g <- f[f$clave %in% "t72:sin_evento:networks", , drop = FALSE]
ok("B1 los 24 iguales son 1 elemento con contador 24, el más reciente",
   nrow(g) == 1L && g$contador == 24L && g$actualizado == max(v$actualizado[v$clave %in% "t72:sin_evento:networks"]))
ok("B2 claves distintas y publicaciones no se juntan (5 elementos en total)", nrow(f) == 5L, nrow(f))
ok("B3 descartarlo toma los 24 ids (panorama_ids_de)",
   setequal(panorama_ids_de(f, g$id), v$id[v$clave %in% "t72:sin_evento:networks"]))
ok("B3b un elemento suelto es solo su id", identical(panorama_ids_de(f, f$id[f$clave %in% "umbral:x"]), f$id[f$clave %in% "umbral:x"]))
v2 <- dplyr::bind_rows(aviso("t72:sin_evento:a", contador = 3L), aviso("t72:sin_evento:a", contador = 2L))
ok("B4 el contador suma lo que cada uno ya traía (3 + 2 = 5)", panorama_feed(v2)$contador == 5L)
ok("B5 el historial no agrupa (agrupar = FALSE): los 24 siguen", nrow(panorama_feed(t72(24), agrupar = FALSE)) == 24L)
ok("B6 «24 veces» sale del diccionario", identical(tr("panorama.feed.veces", n = "24"), "24 veces"))

cat("\n== C. vínculos ==\n")
f <- feed(aviso("umbral:cxc_vencidos:sube:NTS:MXN:1"), aviso("reqpend|r1|por_aprobar"), aviso("t72:sin_evento:networks"))
ok("C1 sin enlace propio: el umbral abre Vencidos, la requisición Requisiciones, el técnico nada",
   identical(f$enlace[f$clave %in% "umbral:cxc_vencidos:sube:NTS:MXN:1"], "VEN") &&
     identical(f$enlace[f$clave %in% "reqpend|r1|por_aprobar"], "REQ") &&
     is.na(f$enlace[f$clave %in% "t72:sin_evento:networks"]))
a <- aviso("umbral:z"); a$enlace <- "CAL"
ok("C2 un enlace propio no se cambia", identical(feed(a)$enlace, "CAL"))
ok("C3 CAL_AR y CAL_AP son enlaces válidos; uno inventado no",
   panorama_enlace_ok("CAL_AR") && panorama_enlace_ok("CAL_AP") && !panorama_enlace_ok("CAL_XX") && panorama_enlace_ok("PH"))
ok("C4 el destino: CAL_AR = Calendario en Cobros, CAL_AP = en Pagos; una pestaña sola es ella misma",
   identical(panorama_destino("CAL_AR"), list(tab = "CAL", ledger = "AR")) &&
     identical(panorama_destino("CAL_AP"), list(tab = "CAL", ledger = "AP")) &&
     identical(panorama_destino("PSV"), list(tab = "PSV", ledger = NULL)))
ok("C5 cada destino es una pestaña de la app (o, sin pestaña, abre un diálogo: MI_CUENTA) y tiene su etiqueta en es y en",
   all(vapply(PANORAMA_DESTINOS, function(d) isTRUE(d$tab %in% c("PAN", "CAL", "VEN", "PH", "BNC", "IC", "PSV", "REQ", "FC", "RPT")) ||
                (is.na(d$tab) && is.character(d$abrir) && nzchar(d$abrir)), logical(1))) &&
     all(vapply(names(PANORAMA_DESTINOS), function(id) {
       cl <- paste0("panorama.destino.", tolower(id))
       !is.null(i18n_dict("es")[[cl]]) && !is.null(i18n_dict("en")[[cl]])
     }, logical(1))))
mod <- paste(readLines("R/panorama_module.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ok("C6 «Por cobrar hoy» va a CAL_AR y «Por pagar hoy» a CAL_AP",
   grepl('sum(cobros()$n)), "CAL_AR"', mod, fixed = TRUE) && grepl('sum(por_pagar()$n)), "CAL_AP"', mod, fixed = TRUE))

# The module: input$ir with a destino opens the tab, then sets the Calendar's ledger
# (seen working in Chrome: test_pan_vinculos_chromote).
ok("C7 el observador del módulo usa panorama_destino(): ir_a(d$tab) y luego cal_ledger_toggle con d$ledger",
   grepl("d <- panorama_destino(tab)", mod, fixed = TRUE) && grepl("ir_a(d$tab)", mod, fixed = TRUE) &&
     grepl("if (!is.null(d$ledger))\n", mod, fixed = TRUE) &&
     grepl("Shiny.setInputValue('cal_ledger_toggle', '%s', {priority: 'event'});\", d$ledger", mod, fixed = TRUE))
ok("C8 descartar y limpiar toman el grupo entero (panorama_ids_de en los dos)",
   lengths(regmatches(mod, gregexpr("panorama_ids_de(", mod, fixed = TRUE))) == 2L)

cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail))
quit(status = if (.fail) 1L else 0L, save = "no")
