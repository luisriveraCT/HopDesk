# =============================================================================
# tests/test_ejd3_descargas_validar.R
# EJD3 (B): the three payment downloads (one company, the ZIP's _001, the
# ZIP's _002) ask the layout's check (validate_ppl(), through
# layout_llamar(lay, "validar")) BEFORE anything is logged, and
# generate_ppl() stops on an account it can't carry. A file that fails:
# nothing logged, its rows stay pending, the user told which rows and why;
# the ZIP leaves it out, names it, and is never an empty file that looks
# good. Triggered with a real case the Agenda lets through: an amount of 0
# (the account is good, so the row is "ok"). On the real pagarHoyServer over
# the Agenda fixture and a fixed date.
#
# Run from project root:  Rscript tests/test_ejd3_descargas_validar.R
# =============================================================================
cat("=== test_ejd3_descargas_validar ===\n\n")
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
catalogo_zip <- dplyr::bind_rows(catalogo, tibble::tibble(
  nombre = "SERVICIOS BAJIO SA", alias = "SERVBAJIO", clabe = "030180003333333333",
  medio_pago = "SPEI", banco = "030", Empresa = NA_character_))
agenda_zip <- dplyr::bind_rows(agenda0, pago("P7", "SERVICIOS BAJIO SA", "4007", 2500.75, "2026-11-04"))
cero <- pago("Z1", "ACEROS MONTERREY SA", "4099", 0, "2026-11-04")   # good account, amount 0
REF_001 <- c(
  "pagos_Networks Trucking Services_USD_05112026_001.txt" = "036eb0e0f96d9cae12a60e1419848a58",
  "pagos_Otra Empresa SA_MXN_05112026_001.txt"            = "bc8470924a0986306a121970f843de4e")

LOGS <- list(); AVISOS <- character(); PPL_LOG <- list()
log_action <- function(user, module, action, description = "", ...) {
  LOGS[[length(LOGS) + 1L]] <<- list(user = user, action = action, args = list(...)); invisible(NULL)
}
showNotification <- function(ui, ...) { AVISOS <<- c(AVISOS, paste(as.character(ui), collapse = "")); invisible("id") }
.log_pago_generado <- function(shared, emp, moneda, cuenta_origen, ppl_rows, fname, source_type, ...) {
  PPL_LOG[[length(PPL_LOG) + 1L]] <<- list(emp = emp, moneda = moneda, fname = fname, source = source_type,
                                           importes = ppl_rows$importe)
  invisible(NULL)
}
ACT <- character()
avisos_actividad <- function(cid, tipo, usuario, datos) { ACT <<- c(ACT, datos$cuerpo %||% ""); invisible(NULL) }

correr <- function(agenda, zip = TRUE, incluir = character()) {
  LOGS <<- list(); AVISOS <<- character(); PPL_LOG <<- list(); ACT <<- character()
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
      if (!zip) {
        session$setInputs(!!paste0("dl_preview_", EMP) := 1)
        res$archivo <<- readLines(output[[paste0("dl_ppl_", EMP)]], warn = FALSE)
      } else {
        session$setInputs(preview_all = 1)
        if (length(incluir)) {
          ids <- paste0(incluir, "#1")
          session$setInputs(`descargar_t-opciones` = list(ids = ids, valores = rep("incluir", length(ids))))
        }
        dir <- tempfile(); dir.create(dir)
        res$zip_error <<- tryCatch({ utils::unzip(output$download_all, exdir = dir); NULL },
                                   error = function(e) conditionMessage(e))
        a <- sort(list.files(dir))
        res$md5 <<- stats::setNames(unname(tools::md5sum(file.path(dir, a))), a)
      }
    }))); NULL
  }, error = function(e) conditionMessage(e))
  if (!is.null(error)) message("  ", error)
  res$error <- error
  res
}
texto_importe <- function(filas) tr("tablas.ppl.no_generado_importe", filas = filas)
acciones <- function() vapply(LOGS, function(l) l$action, "")

# ── B1. One company: nothing logged, the notice in the file and on screen ────
r <- correr(dplyr::bind_rows(agenda_zip, cero), zip = FALSE)
ok("B1.1 the file holds only the notice: not generated, ACEROS's amount is zero",
   is.null(r$error) && length(r$archivo) == 1L && startsWith(r$archivo, "#") &&
     grepl(tr("tablas.ppl.no_generado"), r$archivo, fixed = TRUE) && grepl(texto_importe("ACEROS"), r$archivo, fixed = TRUE))
ok("B1.2 the same text reaches the screen", any(grepl(texto_importe("ACEROS"), AVISOS, fixed = TRUE)))
ok("B1.3 nothing logged: no payment-file record, no activity", !length(PPL_LOG) && !length(ACT))
r <- correr(agenda_zip, zip = FALSE)
ok("B1.4 without the bad row the same download writes the file and logs it (the test is not blind)",
   is.null(r$error) && any(startsWith(r$archivo, "02")) && length(PPL_LOG) == 1L)

# ── B2. The ZIP, mixed: the good files go, the bad one is named, not logged ──
r <- correr(dplyr::bind_rows(agenda_zip, cero))
f_nts_mxn <- "pagos_Networks Trucking Services_MXN_05112026_001.txt"
ok("B2.1 NTS MXN (with the 0) is left out; NTS USD and OTR MXN go, byte for byte the reference",
   is.null(r$error) && is.null(r$zip_error) && !(f_nts_mxn %in% names(r$md5)) &&
     setequal(names(r$md5), names(REF_001)) && identical(unname(r$md5[names(REF_001)]), unname(REF_001)))
ok("B2.2 the notice names the company, the currency and the reason (not \"sin cuenta de origen\")",
   any(grepl(tr("tablas.pagos.omitidas_no_validos", lista = ""), AVISOS, fixed = TRUE) &
         grepl(paste0(EMP, " (MXN)"), AVISOS, fixed = TRUE) & grepl(texto_importe("ACEROS"), AVISOS, fixed = TRUE)) &&
     !any(grepl(tr("tablas.pagos.omitidas_sin_origen", lista = ""), AVISOS, fixed = TRUE)))
ok("B2.3 the left-out file is never logged; the two generated are",
   setequal(vapply(PPL_LOG, function(p) paste(p$emp, p$moneda), ""), c(paste(EMP, "USD"), paste(OTR, "MXN"))))
zlog <- Filter(function(l) identical(l$action, "generar_archivo_pago_zip"), LOGS)
ok("B2.4 the ZIP's summary and its activity count only what was generated (2 files)",
   length(zlog) == 1L && identical(as.integer(zlog[[1]]$args$metadata$n_archivos), 2L) &&
     length(ACT) == 1L && grepl("^2 ", ACT))

# ── B3. The ZIP, all bad: stops, no file, nothing logged ─────────────────────
solo_cero <- dplyr::filter(agenda_zip, ledger == "AR") |> dplyr::bind_rows(cero)
r <- correr(solo_cero)
ok("B3.1 nothing to send: it stops with the dictionary's text, and no file comes out",
   identical(r$zip_error, tr("tablas.pagos.nada_que_descargar")) && !length(r$md5))
ok("B3.2 ... nothing logged, and the reason was said", !length(PPL_LOG) && !length(ACT) &&
     !any(acciones() %in% c("generar_archivo_pago_zip", "incluir_sin_cuenta")) &&
     any(grepl(texto_importe("ACEROS"), AVISOS, fixed = TRUE)))

# ── B4. The _002: a no-account line with amount 0 is left out, not logged ────
sin_cuenta_cero <- pago("Z2", "BODEGAS DEL NORTE SA", "4098", 0, "2026-11-04")   # no CLABE, amount 0
r <- correr(dplyr::bind_rows(agenda_zip, sin_cuenta_cero), incluir = "Z2")
f002 <- "pagos_Networks Trucking Services_MXN_05112026_002.txt"
ok("B4.1 its _002 is not generated; the _001 files are",
   is.null(r$zip_error) && !(f002 %in% names(r$md5)) && length(r$md5) == 3L)
ok("B4.2 ... no _002 record and no incluir_sin_cuenta for it; the notice says why (by its concepto)",
   !any(vapply(PPL_LOG, function(p) identical(p$source, "zip_bulk_sin_cuenta"), logical(1))) &&
     !("incluir_sin_cuenta" %in% acciones()) &&
     any(grepl(paste0(EMP, " (MXN)"), AVISOS, fixed = TRUE) & grepl("4098", AVISOS, fixed = TRUE)))
r <- correr(agenda_zip, incluir = "P2")
ok("B4.3 a good no-account line (zeros, bank \"\") still passes and goes in its _002",
   is.null(r$zip_error) && f002 %in% names(r$md5) &&
     any(vapply(PPL_LOG, function(p) identical(p$source, "zip_bulk_sin_cuenta"), logical(1))))

# ── B5. generate_ppl(), the last net ─────────────────────────────────────────
mala <- data.frame(alias = "CORTA", clabe_dest = "12345678901", banco_dest = "014", medio_pago = "SPI",
                   importe = 100, concepto = "x", stringsAsFactors = FALSE)
e <- tryCatch({ generate_ppl(mala, "073543010201", as.Date("2026-11-05")); "" }, error = function(e) conditionMessage(e))
ok("B5.1 generate_ppl() stops on an account that is not a CLABE: nothing generated",
   grepl("not a CLABE", e, fixed = TRUE) && grepl("nothing was generated", e, fixed = TRUE))
mala$clabe_dest <- "73543010201"; mala$banco_dest <- "030"; mala$medio_pago <- "BCO"
ok("B5.2 ... and not on a BanBajío account that lost its 0",
   length(generate_ppl(mala, "073543010201", as.Date("2026-11-05"))) == 3L)

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
