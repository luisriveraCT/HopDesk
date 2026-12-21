# =============================================================================
# tests/test_t158_clima_porque.R
# T158: the Clima of Panorama says WHY it is what it is.
#   C. every cause, with the exact sentence (es): neblina with and without
#      date, nublado 1 and N, stale ledger CxC and CxP, alerts 1 and N,
#      reminder, solicitudes 1 and N, despejado;
#   K. the combinations: "Además" / "También", the context only when true,
#      an automatic urgent aviso named once, and the reason that sets the
#      clima first and marked -- the same one the first sentence names;
#   E. two cases in English; every template exists in both languages and
#      no case leaves a {param} or a raw key; no "¡";
#   M. the module (testServer): the row is a button with aria-describedby
#      to a hidden role=tooltip with the sentence, data-hd-espera="no", and
#      the marked reason first;
#   J. the bubble's JS in node (tests/helpers/t158_clima_node.js).
# Run from the repo root: Rscript tests/test_t158_clima_porque.R
# =============================================================================
cat("=== test_t158_clima_porque ===\n\n")
suppressPackageStartupMessages(library(shiny))
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
  invisible(isTRUE(result))
}
`%||%` <- function(a, b) if (is.null(a)) b else a
.i18n_dir <- file.path(getwd(), "www", "i18n")
source("R/i18n.R")
source("R/monedas.R")
source("R/ui_components.R")
source("R/tier_registry.R")
source("R/permisos.R")
source("R/avisos.R")
for (f in c("R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R", "R/hd_table.R",
            "R/avisos_alertas_module.R", "R/agenda_filas.R", "R/panorama_datos.R", "R/panorama_publicar_module.R",
            "R/panorama_module.R"))
  suppressMessages(source(f))

MX <- "America/Mexico_City"
mx <- function(x) as.POSIXct(x, tz = MX)
AHORA <- mx("2026-11-16 10:00")
FRESCO <- mx("2026-11-16 08:54")
VIEJO <- mx("2026-11-06 08:54")      # 10 days: stale
info <- function(ar, ap) list(AR = if (!is.null(ar)) list(ts = ar, is_live = FALSE),
                              AP = if (!is.null(ap)) list(ts = ap, is_live = FALSE))
# A feed: n rows of each kind.
feed <- function(urg_pub = 0L, urg_ale = 0L, ale = 0L, rec = 0L) {
  n <- urg_pub + urg_ale + ale + rec
  data.frame(severidad = c(rep("urgente", urg_pub + urg_ale), rep("atencion", ale), rep("info", rec)),
             tipo_feed = c(rep("pub", urg_pub), rep("ale", urg_ale + ale), rep("pub", rec)),
             clase_ok = c(rep(NA_character_, urg_pub + urg_ale + ale), rep("recordatorio", rec)),
             # 2026-12-18: an alert is a threshold alert (umbral:); what people publish is not automatic
             tipo = c(rep("publicado", urg_pub), rep("automatico", urg_ale + ale), rep("publicado", rec)),
             clave = c(rep(NA_character_, urg_pub), sprintf("umbral:cxc_vencidos:sube:NTS:MXN:%d", seq_len(urg_ale + ale)),
                       rep(NA_character_, rec)),
             vence = c(rep(as.POSIXct(NA, tz = MX), urg_pub + urg_ale + ale), rep(AHORA + 10 * 3600, rec)),
             stringsAsFactors = FALSE)[seq_len(n), , drop = FALSE]
}
FRESCOS <- panorama_sap_estado(info(FRESCO, FRESCO), AHORA, MX)
clima <- function(f = feed(), sol = 0L, sap = FRESCOS) panorama_clima(f, n_solicitudes = sol, sap = sap, ahora = AHORA, tz = MX)
porque <- function(cl, idioma = "es") paste(panorama_clima_porque(cl, idioma = idioma), collapse = " ")
fecha <- function(ts) sap_al_texto(ts, MX, idioma = "es", ahora = AHORA, solo_fecha = TRUE)
primera <- function(cl) cl$razones[[1]]
manda_ok <- function(cl, clave) isTRUE(primera(cl)$manda) && identical(primera(cl)$clave, clave) &&
  sum(vapply(cl$razones, function(r) isTRUE(r$manda), logical(1))) == 1L

# ── C. Every cause ───────────────────────────────────────────────────────────
cl <- clima(feed(ale = 6))
ok("C1 la captura de Luis: medio por 6 alertas, la frase exacta, y la viñeta de alertas va primero y marcada",
   identical(cl$clima, "medio") &&
     identical(porque(cl), paste("Medio nublado porque hay 6 alertas por cambios fuera de lo habitual en los vencidos de CxC.",
                                 "No hay avisos urgentes y SAP está al día. Revísalas en Alertas, dentro de Lo que ha pasado.")) &&
     manda_ok(cl, "panorama.clima.razon.alertas"))
ok("C2 una alerta: singular",
   identical(porque(clima(feed(ale = 1))), paste("Medio nublado porque hay 1 alerta por un cambio fuera de lo habitual en los vencidos de CxC.",
                                                 "No hay avisos urgentes y SAP está al día. Revísala en Alertas, dentro de Lo que ha pasado.")))
cl <- clima(feed(urg_pub = 1))
ok("C3 nublado con 1 urgente: la frase exacta y la viñeta de urgentes primero",
   identical(cl$clima, "nublado") &&
     identical(porque(cl), "Nublado porque hay 1 aviso urgente vigente. SAP está al día. Atiéndelo antes que lo demás; está en Lo que ha pasado.") &&
     manda_ok(cl, "panorama.clima.razon.urgentes"))
ok("C4 nublado con 2 urgentes: plural",
   identical(porque(clima(feed(urg_pub = 2))),
             "Nublado porque hay 2 avisos urgentes vigentes. SAP está al día. Atiéndelos antes que lo demás; están en Lo que ha pasado."))
cl <- clima(sap = list(viejo = TRUE))
ok("C5 neblina sin fecha: la frase exacta y la viñeta de SAP viejo primero",
   identical(cl$clima, "neblina") &&
     identical(porque(cl), "Neblina porque los datos de SAP no están actualizados. Las cifras pueden no incluir lo más reciente: refresca SAP antes de decidir pagos.") &&
     manda_ok(cl, "panorama.clima.razon.sap_viejo"))
viejos <- panorama_sap_estado(info(VIEJO, VIEJO), AHORA, MX)
ok("C6 neblina con fecha: la de SAP, como la muestra la línea de SAP",
   identical(porque(clima(sap = viejos)),
             sprintf("Neblina porque los datos de SAP no se actualizan desde el %s. Las cifras pueden no incluir lo más reciente: refresca SAP antes de decidir pagos.", fecha(VIEJO))))
cl <- clima(sap = panorama_sap_estado(info(FRESCO, VIEJO), AHORA, MX))
ok("C7 libro de pagos viejo: medio, la frase exacta con la fecha, y la viñeta del libro primero",
   identical(cl$clima, "medio") &&
     identical(porque(cl), sprintf("Medio nublado porque los datos de pagos de SAP no se actualizan desde el %s. No hay avisos urgentes. Lo que ves de CxP puede no estar al día: refresca SAP.", fecha(VIEJO))) &&
     manda_ok(cl, "panorama.sap.libro_viejo"))
ok("C8 libro de cobranza viejo",
   identical(porque(clima(sap = panorama_sap_estado(info(VIEJO, FRESCO), AHORA, MX))),
             sprintf("Medio nublado porque los datos de cobranza de SAP no se actualizan desde el %s. No hay avisos urgentes. Lo que ves de CxC puede no estar al día: refresca SAP.", fecha(VIEJO))))
cl <- clima(feed(rec = 1))
ok("C9 un recordatorio que vence: la frase exacta y su viñeta primero",
   identical(cl$clima, "medio") &&
     identical(porque(cl), "Medio nublado porque 1 recordatorio vence en menos de 36 horas. No hay avisos urgentes y SAP está al día. Está en Lo que ha pasado.") &&
     manda_ok(cl, "panorama.clima.razon.recordatorio"))
cl <- clima(sol = 2L)
ok("C10 dos solicitudes: plural, y su viñeta primero",
   identical(porque(cl), "Medio nublado porque tienes 2 solicitudes por atender. No hay avisos urgentes y SAP está al día. Están en Solicitudes.") &&
     manda_ok(cl, "panorama.clima.razon.solicitudes"))
ok("C11 una solicitud: singular",
   identical(porque(clima(sol = 1L)), "Medio nublado porque tienes 1 solicitud por atender. No hay avisos urgentes y SAP está al día. Está en Solicitudes."))
cl <- clima()
ok("C12 despejado: la frase exacta y ninguna viñeta marcada",
   identical(cl$clima, "despejado") &&
     identical(porque(cl), paste("Despejado: SAP está al día, no hay avisos urgentes ni alertas en los vencidos de CxC, y no tienes solicitudes, requisiciones por aprobar ni recordatorios por vencer.",
                                 "No hay nada que atender por ahora.")) &&
     !any(vapply(cl$razones, function(r) isTRUE(r$manda), logical(1))))

# ── K. Combinations ──────────────────────────────────────────────────────────
cl <- clima(feed(urg_pub = 2, ale = 3), sol = 2L)
ok("K1 nublado + alertas + solicitudes: «Además» y luego «También», en orden de precedencia",
   identical(porque(cl), paste("Nublado porque hay 2 avisos urgentes vigentes. Además, hay 3 alertas en los vencidos de CxC.",
                               "También tienes 2 solicitudes por atender. SAP está al día. Atiéndelos antes que lo demás; están en Lo que ha pasado.")) &&
     manda_ok(cl, "panorama.clima.razon.urgentes"))
cl <- clima(sol = 1L, sap = panorama_sap_estado(info(FRESCO, VIEJO), AHORA, MX))
ok("K2 libro viejo + una solicitud: el libro manda, sin «SAP está al día»",
   identical(porque(cl), sprintf("Medio nublado porque los datos de pagos de SAP no se actualizan desde el %s. Además, tienes 1 solicitud por atender. No hay avisos urgentes. Lo que ves de CxP puede no estar al día: refresca SAP.", fecha(VIEJO))))
cl <- clima(feed(urg_pub = 1), sap = viejos)
ok("K3 neblina + un urgente: neblina manda, el urgente va en «Además», sin contexto",
   identical(porque(cl), sprintf("Neblina porque los datos de SAP no se actualizan desde el %s. Además, hay 1 aviso urgente vigente. Las cifras pueden no incluir lo más reciente: refresca SAP antes de decidir pagos.", fecha(VIEJO))) &&
     manda_ok(cl, "panorama.clima.razon.sap_viejo"))
cl <- clima(feed(ale = 2, rec = 1), sol = 3L)
ok("K4 medio por alertas + recordatorio + solicitudes: alertas manda; «Además» el recordatorio, «También» las solicitudes",
   identical(porque(cl), paste("Medio nublado porque hay 2 alertas por cambios fuera de lo habitual en los vencidos de CxC.",
                               "Además, 1 recordatorio vence en menos de 36 horas. También tienes 3 solicitudes por atender.",
                               "No hay avisos urgentes y SAP está al día. Revísalas en Alertas, dentro de Lo que ha pasado.")))
cl <- clima(feed(urg_ale = 1))
ok("K5 una alerta automática URGENTE se nombra una vez, como urgente: «1 aviso urgente», sin «alerta», y la viñeta de alertas no la cuenta",
   identical(cl$clima, "nublado") && identical(cl$urgentes, 1L) && identical(cl$alertas, 0L) &&
     grepl("hay 1 aviso urgente vigente", porque(cl), fixed = TRUE) && !grepl("alerta", porque(cl), fixed = TRUE) &&
     !("panorama.clima.razon.alertas" %in% vapply(cl$razones, `[[`, "", "clave")))
cl <- clima(feed(urg_ale = 1, ale = 2))
ok("K6 una urgente automática y 2 de atención: «1 urgente… Además, hay 2 alertas» (nunca 3)",
   grepl("Nublado porque hay 1 aviso urgente vigente. Además, hay 2 alertas en los vencidos de CxC.", porque(cl), fixed = TRUE) &&
     identical(cl$alertas, 2L))
# Every combination: the context is true, the first sentence names the
# marked reason, and every sentence is a filled template.
combos <- expand.grid(urg = 0:1, ale = 0:1, rec = 0:1, sol = 0:1, sap = c("fresco", "ar", "ap", "neblina"),
                      stringsAsFactors = FALSE)
SAPS <- list(fresco = FRESCOS, ar = panorama_sap_estado(info(VIEJO, FRESCO), AHORA, MX),
             ap = panorama_sap_estado(info(FRESCO, VIEJO), AHORA, MX), neblina = viejos)
RAZON_DE <- c(neblina = "panorama.clima.razon.sap_viejo", urgentes = "panorama.clima.razon.urgentes",
              libro_ar = "panorama.sap.libro_viejo", libro_ap = "panorama.sap.libro_viejo",
              alertas = "panorama.clima.razon.alertas", recordatorio = "panorama.clima.razon.recordatorio",
              solicitudes = "panorama.clima.razon.solicitudes")
malos <- character(0)
for (i in seq_len(nrow(combos))) {
  k <- combos[i, ]
  cl <- clima(feed(urg_pub = k$urg, ale = k$ale, rec = k$rec), sol = k$sol, sap = SAPS[[k$sap]])
  t <- porque(cl)
  falla <- function(por) malos <<- c(malos, sprintf("%s (%s)", paste(unlist(k), collapse = "/"), por))
  if (k$sap != "fresco" && grepl("SAP está al día", t, fixed = TRUE)) falla("SAP al día con un libro viejo")
  if (k$urg > 0 && grepl("No hay avisos urgentes", t, fixed = TRUE)) falla("sin urgentes con uno vigente")
  if (grepl("{", t, fixed = TRUE) || grepl("panorama.", t, fixed = TRUE)) falla("plantilla sin llenar")
  if (length(cl$causas)) {
    if (!identical(primera(cl)$clave, RAZON_DE[[cl$causas[[1]]$id]]) || !isTRUE(primera(cl)$manda)) falla("la viñeta que manda no va primero")
  } else if (any(vapply(cl$razones, function(r) isTRUE(r$manda), logical(1)))) falla("despejado con viñeta marcada")
  if (length(cl$razones) > 3L) falla("más de 3 viñetas")
}
ok(sprintf("K7 en las %d combinaciones: el contexto solo dice lo cierto, la viñeta marcada es la de la causa y va primero, nada sin llenar%s",
           nrow(combos), if (length(malos)) paste0(" -- ", paste(utils::head(malos, 5), collapse = "; ")) else ""),
   !length(malos))

# ── E. English, and both dictionaries ────────────────────────────────────────
ok("E1 en: la captura de Luis",
   identical(porque(clima(feed(ale = 6)), "en"),
             "Partly cloudy because there are 6 alerts for unusual changes in past-due receivables. There are no urgent notices and SAP is up to date. Review them under Alerts, in What happened."))
ok("E2 en: nublado + alertas",
   identical(porque(clima(feed(urg_pub = 2, ale = 3)), "en"),
             "Cloudy because there are 2 urgent notices open. Also, there are 3 past-due receivables alerts. SAP is up to date. Handle them before anything else; they're in What happened."))
es <- jsonlite::fromJSON("www/i18n/es.json"); en <- jsonlite::fromJSON("www/i18n/en.json")
claves <- grep("^panorama\\.clima\\.porque\\.", names(es), value = TRUE)
ok(sprintf("E3 las %d plantillas existen en es y en en, con los mismos {params}", length(claves)),
   length(claves) >= 49L && all(claves %in% names(en)) &&
     all(vapply(claves, function(k) identical(sort(regmatches(es[[k]], gregexpr("\\{[a-z]+\\}", es[[k]]))[[1]]),
                                             sort(regmatches(en[[k]], gregexpr("\\{[a-z]+\\}", en[[k]]))[[1]])), logical(1))))
malos_en <- character(0)
for (i in seq_len(nrow(combos))) {
  k <- combos[i, ]
  t <- porque(clima(feed(urg_pub = k$urg, ale = k$ale, rec = k$rec), sol = k$sol, sap = SAPS[[k$sap]]), "en")
  if (grepl("{", t, fixed = TRUE) || grepl("panorama.", t, fixed = TRUE)) malos_en <- c(malos_en, paste(unlist(k), collapse = "/"))
}
ok("E4 en: ninguna combinación deja una plantilla sin llenar", !length(malos_en))
ok("E5 sin «¡» ni muletillas en ninguna plantilla",
   !any(grepl("¡|te ayudo|!", unlist(es[claves])) | grepl("!", unlist(en[claves]), fixed = TRUE)))

# ── M. The module ────────────────────────────────────────────────────────────
leer_tabla_para_escribir <- function(key, client_id, schema) .mem[[paste0(client_id, "/", key)]] %||% schema()
.mem <- new.env()
.s3_read_with <- function(key, client_id = NULL) .mem[[paste0(client_id, "/", key)]]
.s3_leer_para_escribir <- function(key, client_id) .mem[[paste0(client_id, "/", key)]]
.s3_write <- function(obj, key, client_id = NULL) assign(paste0(client_id, "/", key), obj, envir = .mem)
auth_load_usuarios <- function(client_id = NULL) data.frame(
  username = "ana", tier = nivel_ti(), deleted = FALSE, activo = TRUE, stringsAsFactors = FALSE)
usr <- function(user, tier) list(user = user, tier = tier, permisos = permisos_resueltos(tier))
pantalla <- function(sap_info, tier = nivel_ti()) {
  shared <- list(
    effective_client_id = function() "cliente_t158", usuario = function() usr("ana", tier),
    current_user_info = function() list(user = "ana", name = "Ana", is_staff = FALSE),
    tier_efectivo = function() tier, pagar_hoy_db = function() NULL,
    pasivos_provisions_db = function() NULL, sap_snapshot_info = function() sap_info,
    df_combined_AR = function() NULL, fx_fix = function() NULL)
  out <- NULL
  testServer(panoramaServer, args = list(shared = shared), {
    session$flushReact()
    out <<- list(html = output$clima$html %||% "", ns = session$ns(""))
  })
  out$doc <- xml2::read_html(paste0("<div>", out$html, "</div>"))
  out
}
ahora_real <- Sys.time()
m <- pantalla(info(ahora_real - 3600, ahora_real - 10 * 86400))
b <- xml2::xml_find_first(m$doc, "//button[contains(@class,'pan-clima-porque')]")
g <- xml2::xml_find_first(m$doc, "//div[contains(@class,'pan-clima-globo')]")
lis <- xml2::xml_find_all(m$doc, "//ul[contains(@class,'pan-clima-razones')]/li")
ok("M1 el renglón del clima es un botón con aria-describedby hacia el globo (role=tooltip, oculto), y data-hd-espera=\"no\"",
   !inherits(b, "xml_missing") && !inherits(g, "xml_missing") &&
     identical(xml2::xml_attr(b, "aria-describedby"), xml2::xml_attr(g, "id")) &&
     identical(xml2::xml_attr(g, "id"), paste0(m$ns, "clima_porque")) &&
     identical(xml2::xml_attr(b, "id"), paste0(m$ns, "clima_porque_btn")) &&
     identical(xml2::xml_attr(g, "role"), "tooltip") && xml2::xml_has_attr(g, "hidden") &&
     identical(xml2::xml_attr(b, "data-hd-espera"), "no") && identical(xml2::xml_attr(b, "type"), "button"))
ok("M2 el globo trae el enunciado del libro viejo, con el nombre, el ícono de info del set de la app y la cuenta dentro del botón",
   grepl("^Medio nublado porque los datos de pagos de SAP no se actualizan desde el ", xml2::xml_text(g)) &&
     grepl("Lo que ves de CxP puede no estar al día: refresca SAP.$", xml2::xml_text(g)) &&
     length(xml2::xml_find_all(b, ".//span[contains(@class,'pan-clima-info')]//i[contains(@class,'fa-circle-info')]")) == 1L &&
     length(xml2::xml_find_all(b, ".//span[contains(@class,'pan-clima-cuenta')]")) == 1L)
ok("M3 la primera viñeta es la que manda: marcada y con el prefijo oculto para lectores de pantalla",
   length(lis) >= 1L && grepl("pan-clima-razon--manda", xml2::xml_attr(lis[[1]], "class") %||% "") &&
     identical(xml2::xml_text(xml2::xml_find_first(lis[[1]], ".//span[@class='visually-hidden']")), "Causa del clima: ") &&
     sum(grepl("pan-clima-razon--manda", vapply(lis, function(x) xml2::xml_attr(x, "class") %||% "", ""))) == 1L)
m2 <- pantalla(info(ahora_real - 3600, ahora_real - 3600))
g2 <- xml2::xml_find_first(m2$doc, "//div[contains(@class,'pan-clima-globo')]")
ok("M4 despejado en el módulo: el enunciado de despejado y ninguna viñeta marcada",
   grepl("^Despejado: SAP está al día", xml2::xml_text(g2)) &&
     !length(xml2::xml_find_all(m2$doc, "//li[contains(@class,'pan-clima-razon--manda')]")))

# ── J. The bubble's JS, in node ──────────────────────────────────────────────
nodo <- Sys.which("node")
r <- if (nzchar(nodo)) tryCatch(jsonlite::fromJSON(paste(system2(nodo, c("tests/helpers/t158_clima_node.js", "www/panorama.js"),
                                                                stdout = TRUE), collapse = "")), error = function(e) NULL)
ok("J0 node carga www/panorama.js y expone hdClimaPorque", isTRUE(r$cargado))
ok("J1 un mouse real sobre el renglón abre a los 150 ms, no antes", isFALSE(r$n1_antes) && isTRUE(r$n1_despues))
ok("J2 el hover emulado de un toque nunca abre (pointerType)", isFALSE(r$n2))
ok("J3 un toque abre y el siguiente toque cierra", isTRUE(r$n3_abre) && isFALSE(r$n3_cierra))
ok("J4 un toque afuera cierra; uno dentro del globo no", isFALSE(r$n4) && isTRUE(r$n4_dentro))
ok("J5 el foco de teclado abre; Esc cierra y el foco se queda en el renglón",
   isTRUE(r$n5_foco) && isFALSE(r$n5_esc) && isTRUE(r$n5_foco_sigue))
ok("J6 un foco que no es de teclado no abre solo", isFALSE(r$n6))
ok("J7 salir al globo lo deja abierto; salir a la página cierra a los 200 ms",
   isTRUE(r$n7_globo) && isTRUE(r$n7_antes) && isFALSE(r$n7_despues))
ok("J8 abajo por omisión; arriba si no cabe abajo y sí arriba; abajo si tampoco cabe arriba",
   isTRUE(r$n8_abajo) && isTRUE(r$n8_arriba) && isTRUE(r$n8_sin_sitio))
ok("J9 Enter/Espacio alternan; el foco de teclado lo retiene al salir el mouse; perder el foco cierra",
   isTRUE(r$n9_abre) && isFALSE(r$n9_cierra) && isTRUE(r$foco_retiene) && isFALSE(r$focusout))
ok("J10 un scroll después de un toque cierra; con el mouse no; un clic del mouse no cierra lo abierto",
   isFALSE(r$n10_toque) && isTRUE(r$n10_raton) && isTRUE(r$raton_clic))
ok("J11 un Clima re-pintado nace cerrado; fuera de .hd-panorama no pasa nada", is.null(r$n11) && isFALSE(r$fuera))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
