# =============================================================================
# tests/helpers/asesor_base.R -- what the advisor's tests share
# (ASESOR_IA_paso1 §8). Source it from the project root, first thing.
#
#   - All of R/ on the in-memory S3 (tests/helpers/s3_memoria.R), with
#     aislar_global.R's lock: no network, no real bucket.
#   - ANTHROPIC_API_KEY is a FAKE value (ASESOR_LLAVE_FALSA). The real API is
#     never called: .asesor_pedir() is replaced by api_simulada(), which keeps
#     every request body and answers from a queue.
#   - Synthetic data only: invented counterparties, RFC, CLABE, emails and
#     UUIDs (REALES), and a ctx like asesor_contexto() builds.
#   - datos_reales_en(json): which of REALES appear in a request body (the
#     §5.5 guardian).
# =============================================================================
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(tibble) })
source("tests/helpers/s3_memoria.R")
source("tests/helpers/aislar_global.R")   # own instance lock, no network: before global.R loads
Sys.unsetenv("HOPDESK_PRODUCTION")
source("tests/helpers/cargar_r.R")
suppressWarnings(suppressMessages(cargar_r(".", renv = globalenv())))
stopifnot("global.R se cargó con red hacia AWS" = aislar_global_sin_red())
assign(".i18n_dir", file.path(getwd(), "www", "i18n"), envir = globalenv())

ASESOR_LLAVE_FALSA <- "sk-ant-PRUEBA-NO-REAL"
Sys.setenv(ANTHROPIC_API_KEY = ASESOR_LLAVE_FALSA)

# The client tabs, as app.R defines them (read from app.R, not copied).
local({
  ex <- parse("app.R", encoding = "UTF-8")
  for (e in ex) if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("HD_PESTANAS_FINANCIERAS")))
    assign("HD_PESTANAS_FINANCIERAS", eval(e[[3]], globalenv()), envir = globalenv())
})
stopifnot(exists("HD_PESTANAS_FINANCIERAS", envir = globalenv()))

.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n") }
}
q <- function(expr) suppressWarnings(suppressMessages(expr))
terminar_prueba <- function(nombre) {
  s3_memoria_restaurar()
  cat(sprintf("\n=== %s: %d pass, %d fail ===\n", nombre, .pass, .fail))
  if (.fail > 0L) quit(status = 1L)
}

usuario_de <- function(tier, extra = character(), quita = character(), user = "ana", is_staff = FALSE) {
  p <- as.list(permisos_resueltos(tier))
  for (k in extra) p[[k]] <- TRUE
  for (k in quita) p[[k]] <- FALSE
  list(user = user, name = user, tier = tier, tier_real = tier, is_staff = is_staff, permisos = p)
}

# ── Synthetic data ──────────────────────────────────────────────────────────
HOY <- as.Date("2026-12-23")   # a Wednesday; its Sunday is 12-27
CMAP <- c(NRS = "Norte Sintetico", PLS = "Puerto Logistica Sintetica")
CONTRAPARTES <- data.frame(
  nombre = c("Aceros Ficticios del Bajio SA de CV", "Transportes Inventados SAPI de CV", "Grupo Imaginario Delta",
             "Papeleria Ejemplo", "Cliente Prueba Uno SA", "Cliente Prueba Dos"),
  rfc    = c("AFB010101AB1", "TIN020202CD2", "GID030303EF3", "PEJ040404GH4", "CPU050505IJ5", "CPD060606KL6"),
  stringsAsFactors = FALSE)
EMPRESAS <- data.frame(initials = names(CMAP), razon_social = c("Norte Sintetico SA de CV", "Puerto Logistica Sintetica SA de CV"),
                       nombre_corto = unname(CMAP), rfc = c("NSI101010AA1", "PLS111111BB2"), deleted = FALSE,
                       stringsAsFactors = FALSE)
CLABE  <- "012180001234567897"
CORREO <- "pagos@ficticio-ejemplo.mx"
UUID   <- "1f0e2d3c-4b5a-6978-8a9b-0c1d2e3f4a5b"
NOMBRE_PASIVO <- "Credito Simple Banco Inventado"

fila <- function(parte, rfc, moneda, monto, fecha, empresa = "NRS")
  data.frame(Parte = parte, RFC = rfc, Moneda = moneda, `Saldo vencido` = monto, FechaEff = as.Date(fecha),
             Empresa = empresa, confirmed = FALSE, check.names = FALSE, stringsAsFactors = FALSE)
CP <- CONTRAPARTES
DF_AP <- rbind(
  fila(CP$nombre[1], CP$rfc[1], "MXN", -150000, "2026-12-24"),
  fila(CP$nombre[2], CP$rfc[2], "USD", -8000,   "2026-12-26", "PLS"),
  fila(CP$nombre[3], CP$rfc[3], "MXN", -42000,  "2026-12-10"),
  fila(CP$nombre[4], CP$rfc[4], "MXN", -3000,   "2026-12-23"),
  fila(CP$nombre[1], CP$rfc[1], "MXN", -20000,  "2027-01-08"),
  fila(CP$nombre[3], CP$rfc[3], "MXN", -9000,   "2026-09-15"))
DF_AR <- rbind(
  fila(CP$nombre[5], CP$rfc[5], "MXN", 210000, "2026-11-30"),
  fila(CP$nombre[6], CP$rfc[6], "USD", 12500,  "2026-12-23", "PLS"),
  fila(CP$nombre[5], CP$rfc[5], "MXN", 55000,  "2027-01-05"),
  fila(CP$nombre[6], CP$rfc[6], "MXN", 7000,   "2026-08-01"))
AGENDA <- data.frame(status = c("pending", "pending", "confirmed"), ledger = "AP", Moneda = c("MXN", "USD", "MXN"),
                     Importe = c(150000, 8000, 999), FechaVenc = as.Date(c("2026-12-20", "2026-12-26", "2026-12-23")),
                     Parte = CP$nombre[c(1, 2, 3)], stringsAsFactors = FALSE)
PASIVOS <- data.frame(id = c("L1", "L2"), nombre = c(NOMBRE_PASIVO, ""), parte = c("Banco Inventado", "Arrendadora Ficticia"),
                      empresa = "NRS", moneda_pago = c("MXN", "USD"), stringsAsFactors = FALSE)
PROVISIONES <- data.frame(id = c("p1", "p2", "p3", "p4"), liability_id = c("L1", "L2", "L1", "L2"),
                          estado = c("provisional", "provisional", "pagada", "provisional"),
                          fecha_efectiva = as.Date(c("2026-12-30", "2027-01-10", "2026-12-28", "2027-06-01")),
                          fecha_efectiva_override = as.Date(c(NA, "2027-01-05", NA, NA)),
                          amount_pago = c(85000, 3200, 85000, 3200), amount_pago_override = c(NA, NA, NA, NA),
                          moneda_pago = c("MXN", "USD", "MXN", "USD"), parte = c("Banco Inventado", "Arrendadora Ficticia", "Banco Inventado", "Arrendadora Ficticia"),
                          empresa = "NRS", stringsAsFactors = FALSE)
SALDOS <- list(NRS = list(MXN = 1234567.4, USD = 45000), PLS = list(MXN = 98000))

ctx_de <- function(tier = "finance", falla = character()) {
  fuente <- function(nombre, valor) function(...) if (nombre %in% falla) stop("fuente caida") else valor
  list(hoy = HOY, base = "MXN", tier = tier,
       filas = function(libro) if (paste0("filas_", libro) %in% falla) stop("fuente caida") else
         switch(libro, AR = DF_AR, AP = DF_AP),
       agenda = fuente("agenda", AGENDA), provisiones = fuente("provisiones", PROVISIONES),
       pasivos = fuente("pasivos", PASIVOS), saldos = fuente("saldos", SALDOS),
       cmap = fuente("cmap", CMAP), empresas = fuente("empresas", EMPRESAS))
}
CATALOGO <- list(contrapartes = CONTRAPARTES,
                 empresas = data.frame(nombre = c(EMPRESAS$razon_social, EMPRESAS$nombre_corto),
                                       iniciales = rep(EMPRESAS$initials, 2), rfc = rep(EMPRESAS$rfc, 2),
                                       stringsAsFactors = FALSE))

# Everything that identifies a third party, as it would appear in a body.
REALES <- unique(c(CONTRAPARTES$nombre, CONTRAPARTES$rfc, EMPRESAS$razon_social, EMPRESAS$rfc, CLABE, CORREO, UUID,
                   NOMBRE_PASIVO, PASIVOS$parte, "Aceros Ficticios", "Transportes Inventados", "Imaginario",
                   "Papeleria Ejemplo", "Cliente Prueba"))
datos_reales_en <- function(json) {
  # Bodies are JSON: non-ASCII may come escaped; compare on the decoded text too.
  txt <- paste(json, collapse = "\n")
  dec <- tryCatch(paste(unlist(jsonlite::fromJSON(txt, simplifyVector = FALSE)), collapse = "\n"), error = function(e) txt)
  dig <- gsub("[^0-9]", "", c(txt, dec))
  hay <- vapply(REALES, function(r) grepl(r, txt, fixed = TRUE) || grepl(r, dec, fixed = TRUE) ||
                  grepl(toupper(r), toupper(dec), fixed = TRUE), logical(1))
  c(REALES[hay], if (any(grepl(CLABE, dig, fixed = TRUE))) "CLABE (digitos)")
}

# ── The simulated API ───────────────────────────────────────────────────────
API <- new.env()
api_reiniciar <- function(cola = list()) { API$cola <- cola; API$cuerpos <- character(); API$llamadas <- 0L; invisible() }
api_reiniciar()
.asesor_pedir <- function(cuerpo_json) {
  API$llamadas <- API$llamadas + 1L
  API$cuerpos <- c(API$cuerpos, cuerpo_json)
  if (!length(API$cola)) stop("la API simulada no tiene respuesta en cola")
  r <- API$cola[[1]]; API$cola <- API$cola[-1]
  list(resultado = r)
}
assign(".asesor_pedir", .asesor_pedir, envir = globalenv())

USO <- function(entrada = 1200, salida = 300, escritura = 0, lectura = 0, h1 = 0)
  list(input_tokens = entrada, cache_creation_input_tokens = escritura,
       cache_creation = list(ephemeral_5m_input_tokens = escritura - h1, ephemeral_1h_input_tokens = h1),
       cache_read_input_tokens = lectura, output_tokens = salida)
respuesta <- function(content, stop_reason, model = ASESOR_MODELO, usage = USO(), estado = 200L, rid = "req_prueba") {
  cuerpo <- asesor_json(list(id = "msg_prueba", type = "message", role = "assistant", model = model,
                             content = content, stop_reason = stop_reason, usage = usage))
  list(estado = estado, cuerpo = cuerpo, request_id = rid, error = NULL)
}
bloque_pensar <- function() list(type = "thinking", thinking = "", signature = "firma-opaca-123")
bloque_texto <- function(t) list(type = "text", text = t)
bloque_tool <- function(id, name, input = stats::setNames(list(), character())) list(type = "tool_use", id = id, name = name, input = input)
resp_texto <- function(t, ...) respuesta(list(bloque_pensar(), bloque_texto(t)), "end_turn", ...)
resp_tools <- function(..., usage = USO()) respuesta(c(list(bloque_pensar()), list(...)), "tool_use", usage = usage)
resp_error <- function(estado, cuerpo = '{"type":"error","error":{"type":"api_error","message":"x"}}', rid = "req_err")
  list(estado = estado, cuerpo = cuerpo, request_id = rid, error = NULL)
