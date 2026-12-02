# =============================================================================
# tests/test_ejd3_agenda_cuenta.R
# EJD3 (A): in the Agenda, a supplier that is not BanBajío and whose account
# is not a CLABE (an account of another bank, a card, a 12-digit BanBajío
# account whose bank was never written) is "cuenta_no_clabe": it says so, it
# never goes in a payment file -- not in the _001, and not as "incluir sin
# cuenta" in the _002 either -- and the files of everyone else stay byte for
# byte what they were. On the real pagarHoyServer over the Agenda fixture
# (tests/helpers/agenda_fixture_app.R) and a fixed date.
#
# Run from project root:  Rscript tests/test_ejd3_agenda_cuenta.R
# =============================================================================
cat("=== test_ejd3_agenda_cuenta ===\n\n")
suppressPackageStartupMessages({ library(shiny); library(dplyr) })

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

invisible(capture.output(source("tests/helpers/agenda_fixture_app.R")))
Sys.Date <- function() as.Date("2026-11-05")
Sys.time <- function() as.POSIXct("2026-11-05 12:00:00", tz = "America/Mexico_City")
# The catalog and Agenda of test_descargar_pagos_incluir (its _001 reference)
# plus three suppliers this task is about.
catalogo_zip <- dplyr::bind_rows(catalogo, tibble::tibble(
  nombre = c("SERVICIOS BAJIO SA", "CUENTA CORTA SA", "SIN BANCO SA", "TARJETA SA", "BAJIO CORTA SA"),
  alias  = c("SERVBAJIO", "CORTA", "SINBANCO", "TARJETA", "BBCORTA"),
  clabe  = c("030180003333333333", "12345678901", "073543010201", "5579123412341234", "73543010201"),
  medio_pago = "SPEI", banco = c("030", "014", "", "014", "030"), Empresa = NA_character_))
agenda_zip <- dplyr::bind_rows(agenda0, pago("P7", "SERVICIOS BAJIO SA", "4007", 2500.75, "2026-11-04"))
malas <- dplyr::bind_rows(
  pago("M1", "CUENTA CORTA SA", "5001", 1000, "2026-11-04"),
  pago("M2", "SIN BANCO SA",    "5002", 2000, "2026-11-04"),
  pago("M3", "TARJETA SA",      "5003",  500, "2026-11-04", moneda = "USD"))
# The _001 reference of test_descargar_pagos_zip_bytes / _incluir.
REF_001 <- c(
  "pagos_Networks Trucking Services_MXN_05112026_001.txt" = "88ccbd2565271b0503d6a35c73f8a760",
  "pagos_Networks Trucking Services_USD_05112026_001.txt" = "036eb0e0f96d9cae12a60e1419848a58",
  "pagos_Otra Empresa SA_MXN_05112026_001.txt"            = "bc8470924a0986306a121970f843de4e")

LOGS <- list(); AVISOS <- character()
log_action <- function(user, module, action, description = "", ...) {
  LOGS[[length(LOGS) + 1L]] <<- list(user = user, action = action, args = list(...)); invisible(NULL)
}
showNotification <- function(ui, ...) { AVISOS <<- c(AVISOS, paste(as.character(ui), collapse = "")); invisible("id") }

correr <- function(antes = function(session, shared) NULL, agenda = dplyr::bind_rows(agenda_zip, malas)) {
  LOGS <<- list(); AVISOS <<- character()
  res <- list()
  shared <- list(
    company_map = reactiveVal(c(NTS = EMP, OTR = OTR)), proveedores_db = reactiveVal(catalogo_zip),
    parte_alias_map_db = reactiveVal(NULL), pagar_hoy_db = reactiveVal(agenda),
    sap_data = reactiveVal(list(AP = data.frame(Empresa = c("NTS", "NTS", "OTR"), Documento = c("4001", "4002", "4001"),
                                                Factura = c("F-4001", "F-4002", "F-OTRA"),
                                                Parte = c("ACEROS MONTERREY SA", "BODEGAS DEL NORTE SA", "OTRA EMPRESA"),
                                                check.names = FALSE))),
    sap_ov_db = reactiveVal(NULL), manual_inv = reactiveVal(NULL),
    bancos_confirmados = reactiveVal(tibble::tibble()), abonos_db = reactiveVal(NULL),
    effective_client_id = function() "dev", current_user = function() "luis",
    usuario = reactiveVal(list(user = "luis", permisos = list(can_register_payments = TRUE))), home_client_id = function() "dev")
  error <- tryCatch({
    invisible(capture.output(testServer(pagarHoyServer, args = list(shared = shared), {
      session$userData$anota <- function(...) invisible(NULL)
      session$flushReact()
      res$estado <<- {
        a <- .annotate_ap_cached(dplyr::filter(agenda, Empresa == EMP, ledger == "AP"), EMP)
        stats::setNames(a$ppl_status, a$id)
      }
      session$setInputs(preview_all = 1)
      antes(session, shared)
      res$vista <<- .descargar_vista()
      res$incluidos <<- .descargar_incluidos()
      dir <- tempfile(); dir.create(dir)
      utils::unzip(output$download_all, exdir = dir)
      a <- sort(list.files(dir))
      res$md5 <<- stats::setNames(unname(tools::md5sum(file.path(dir, a))), a)
      res$archivos <<- stats::setNames(lapply(file.path(dir, a), readLines, warn = FALSE), a)
    }))); NULL
  }, error = function(e) conditionMessage(e))
  if (!is.null(error)) message("  ", error)
  res$error <- error
  res
}
campo <- function(l, a, b) substr(l, a + 1L, b)   # 0-based [a:b) as in ppl_generator.R
todas_las_lineas <- function(r) unlist(lapply(r$archivos, function(x) grep("^02", x, value = TRUE)))

# ── A1. The status, and its precedence ───────────────────────────────────────
r <- correr()
ok("A1.1 the account of another bank (11 digits), the 12 digits without a bank and the card are cuenta_no_clabe",
   is.null(r$error) && all(r$estado[c("M1", "M2", "M3")] == "cuenta_no_clabe"))
ok("A1.2 the others keep theirs: ok (P1, P7), no_clabe (P2), no_match (P3)",
   identical(unname(r$estado[c("P1", "P7", "P2", "P3")]), c("ok", "ok", "no_clabe", "no_match")))

# ── A2. The ZIP's preview: said, and locked ──────────────────────────────────
v <- r$vista
fila <- function(id) v[sub("#.*$", "", v$id) == id, , drop = FALSE]
ok("A2.1 the three say cuenta_no_clabe and start in Omitir",
   all(vapply(c("M1", "M2", "M3"), function(i) identical(fila(i)$motivo, "cuenta_no_clabe") && identical(fila(i)$zip, "omitir"), logical(1))))
ok("A2.2 ... and are locked (no Incluir sin cuenta for them); a no_clabe one is not",
   all(vapply(c("M1", "M2", "M3"), function(i) isTRUE(fila(i)$.bloqueada), logical(1))) && !isTRUE(fila("P2")$.bloqueada))

# ── A3. The files: they are not there, and the others are byte for byte ──────
ok("A3.1 the _001 files are byte-identical to the reference (the three never went in)",
   all(names(REF_001) %in% names(r$md5)) && identical(unname(r$md5[names(REF_001)]), unname(REF_001)))
lin <- todas_las_lineas(r)
ok("A3.2 no line carries their accounts, padded or not",
   !any(campo(lin, 68, 86) %in% c("000000012345678901", "000000073543010201", "005579123412341234")) &&
     !any(campo(lin, 38, 53) %in% c("000000000100000", "000000000200000", "000000000050000")))

# ── A4. "Incluir" on them is refused by the server, not only by the lock ─────
r <- correr(function(session, shared)
  session$setInputs(`descargar_t-opciones` = list(ids = c("M1#1", "M2#1", "M3#1", "P2#1"), valores = rep("incluir", 4))))
f002 <- sprintf("pagos_%s_%s_05112026_002.txt", EMP, "MXN")
det <- grep("^02", r$archivos[[f002]] %||% character(), value = TRUE)
ok("A4.1 forced to Incluir, only P2 (sin CLABE) goes in the _002; the three never",
   is.null(r$error) && length(det) == 1L && campo(det, 38, 53) == "000000000820000" &&
     !any(names(r$archivos) == sprintf("pagos_%s_%s_05112026_002.txt", EMP, "USD")))
ok("A4.2 ... and the _001 stay byte-identical", identical(unname(r$md5[names(REF_001)]), unname(REF_001)))

# ── A5. BanBajío with an account that lost its 0 still pays (BCO, padded) ────
r <- correr(agenda = dplyr::bind_rows(agenda_zip, pago("B1", "BAJIO CORTA SA", "6001", 1500, "2026-11-04")))
lin <- todas_las_lineas(r)
b1 <- lin[campo(lin, 38, 53) == "000000000150000"]
ok("A5.1 a BanBajío account of 11 digits is ok and goes as BCO, its zeros back by the padding",
   is.null(r$error) && identical(unname(r$estado["B1"]), "ok") && length(b1) == 1L &&
     campo(b1, 61, 64) == "BCO" && campo(b1, 68, 86) == "000000073543010201")

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
