# =============================================================================
# tests/test_demo_colibri.R
# DEMO «Grupo Colibrí» (scripts/demo_colibri_datos.R + scripts/demo_colibri.R).
#   A  reproducible: same seed and day -> identical client; another seed -> another
#   B  the snapshot has the shape the app reads (.parse_invoices() + Empresa)
#   C  interco: CSC bills its 4 sisters with their RFC, and they owe it
#   D  banks: running balance adds up from saldo_inicial and never goes below 0;
#      every CLABE passes prov_clabe_valida()
#   E  nothing real: no name or RFC of the demo appears in the repo's code or
#      fixtures (where the real catalogs' shapes live); RFCs carry homoclave XX0
#   F  the script: only DC_DEMOS may be touched, and reiniciar never deletes
#      users, companies, groups, Actividad or the registry
# Run from project root:  Rscript tests/test_demo_colibri.R
# =============================================================================
.pass <- 0L; .fail <- 0L
ok <- function(cond, label) {
  if (isTRUE(cond)) { cat("  PASS ", label, "\n"); .pass <<- .pass + 1L }
  else              { cat("  FAIL ", label, "\n"); .fail <<- .fail + 1L }
}
source("scripts/demo_colibri_datos.R")
HOY <- as.Date("2026-12-18")
x <- dc_cliente(HOY, 7L)

# ── A ─────────────────────────────────────────────────────────────────────────
ok(identical(x, dc_cliente(HOY, 7L)), "A1: same seed and day give the identical client (ids included)")
y <- dc_cliente(HOY, 8L)
ok(!identical(x$facturas$AR$`Saldo vencido`, y$facturas$AR$`Saldo vencido`), "A2: another seed gives another client")
z <- dc_cliente(HOY + 7, 7L)
ok(all(z$facturas$AR$`Fecha de vencimiento` - x$facturas$AR$`Fecha de vencimiento` == 7),
   "A3: another day moves every due date with it (the demo never ages)")

# ── B ─────────────────────────────────────────────────────────────────────────
COLS <- c("Documento", "Factura", "Código de cliente", "Código de proveedor", "Parte", "RFC",
          "Fecha de contabilización", "Fecha de vencimiento", "Moneda", "Saldo vencido", "Empresa")
for (l in c("AR", "AP")) {
  f <- x$facturas[[l]]
  ok(identical(names(f), COLS), sprintf("B1 %s: the columns .parse_invoices() gives, plus Empresa", l))
  ok(all(f$`Saldo vencido` > 0) && !anyNA(f$`Fecha de vencimiento`) && inherits(f$`Fecha de vencimiento`, "Date"),
     sprintf("B2 %s: what the parser keeps (balance > 0, a due date)", l))
  ok(all(f$Empresa %in% x$empresas$nombre_corto) && all(f$Moneda %in% c("MXN", "USD")),
     sprintf("B3 %s: Empresa is a company's nombre_corto (the company map), currency MXN/USD", l))
  ok(!anyDuplicated(paste(f$Empresa, f$Moneda, f$Documento)), sprintf("B4 %s: the invoice key (Empresa+Moneda+Documento) is unique", l))
}
ok(mean(x$facturas$AP$`Fecha de vencimiento` < HOY) < 0.6 && mean(x$facturas$AP$`Fecha de vencimiento` >= HOY) > 0.3,
   "B5: overdue and upcoming both present (a live calendar)")
ISO <- utils::read.csv("data/monedas_iso4217.csv", comment.char = "#", colClasses = "character")$codigo
ok(all(x$proveedores$moneda %in% c("MXN", "USD")) && all(x$bancos$ctas_cuentas$Moneda %in% ISO) &&
     all(x$bancos$bancos_cuentas$moneda %in% ISO),
   "B6: supplier and bank-account currencies are catalog ISO codes, never the old words (Pesos/Dólares)")

# ── C ─────────────────────────────────────────────────────────────────────────
emp <- x$empresas
csc <- x$facturas$AR[x$facturas$AR$Empresa == emp$nombre_corto[emp$initials == "CSC"], , drop = FALSE]
ok(setequal(unique(csc$RFC[csc$RFC %in% emp$rfc]), emp$rfc[emp$initials != "CSC"]),
   "C1: CSC bills each of its 4 sisters, with the sister's RFC")
ap_ic <- x$facturas$AP[x$facturas$AP$RFC %in% emp$rfc[emp$initials == "CSC"], , drop = FALSE]
ok(nrow(ap_ic) == sum(csc$RFC %in% emp$rfc) &&
     isTRUE(all.equal(sum(ap_ic$`Saldo vencido`), sum(csc$`Saldo vencido`[csc$RFC %in% emp$rfc]))),
   "C2: each sister owes CSC exactly what CSC bills")

# ── D ─────────────────────────────────────────────────────────────────────────
m <- x$bancos$movimientos; cu <- x$bancos$bancos_cuentas
cuadra <- vapply(cu$cuenta_id, function(id) {
  v <- m[m$cuenta_id == id, , drop = FALSE]
  isTRUE(all.equal(cu$saldo_inicial[cu$cuenta_id == id] + cumsum(v$abono - v$cargo), v$saldo_banco, tolerance = 1e-6))
}, logical(1))
ok(all(cuadra), "D1: every account's saldo_banco adds up from its saldo_inicial")
ok(min(m$saldo_banco) > 0, "D2: no account goes below zero")
source("R/proveedores_excel.R", local = (e <- new.env()))
valida <- get("prov_clabe_valida", envir = e)
us <- cu$banco %in% names(.DC_BANCOS_US)
ok(all(valida(x$proveedores$clabe)) && all(valida(cu$clabe[!us])) && all(is.na(cu$clabe[us])),
   "D3: every CLABE passes prov_clabe_valida(); a US bank's account has none")
ok(!anyDuplicated(m$id) && !anyDuplicated(x$proveedores$id) && !anyDuplicated(cu$cuenta_id), "D4: ids are unique")
ok(sum(us) >= 2 && sum(cu$moneda == "EUR") >= 2 && all(c("MXN", "USD", "EUR") %in% cu$moneda),
   "D5: banks at random -- at least two accounts at a US bank and two in EUR, with MXN, USD and EUR present")
cc <- x$bancos$ctas_cuentas
cb <- x$bancos$ctas_bancos
def <- cc[cc$is_ppl_default, , drop = FALSE]
ok(setequal(cc$id, cu$cuenta_id) && all(tapply(cc$is_ppl_default, cc$Empresa, sum) == 1L) &&
     all(def$Moneda == "MXN" & def$banco_id == "dc-banco-bajio") && !any(grepl("-[0-9]+$", def$id)) &&
     all(cc$banco_id %in% cb$id) && !anyDuplicated(cb$id) && all(is.na(cb$clave) == cb$nombre %in% names(.DC_BANCOS_US)),
   "D6: every account is in ctas_cuentas with its bank in the catalog; the default payer is BanBajío MXN, never an extra one")
ok(all(m$cuenta_id %in% cc$id), "D10: every movement points to a ctas_cuentas account (what Bancos reads)")
ok(all(nchar(cu$alias) <= 15L) && !anyDuplicated(cu$alias), "D7: account aliases are unique and fit 15 characters")
ok(!any(!is.na(m$clave_rastreo[m$cuenta_id %in% cu$cuenta_id[us]])) &&
     all(grepl("^WIRE TRANSFER", m$descripcion_raw[m$cuenta_id %in% cu$cuenta_id[us] & m$tipo %in% c("spei_in", "spei_out")])),
   "D8: a US bank's movements are wires, without a SPEI tracking key")
cu8 <- y$bancos$bancos_cuentas
ok(!identical(paste(cu$empresa, cu$banco, cu$moneda), paste(cu8$empresa, cu8$banco, cu8$moneda)),
   "D9: another seed draws other extra banks")

# ── E ─────────────────────────────────────────────────────────────────────────
ok(all(grepl("^[A-Z]{3}[0-9]{6}XX0$", c(emp$rfc, x$contrapartes$clientes$rfc, x$contrapartes$proveedores$rfc))),
   "E1: every RFC has the homoclave XX0, which the SAT never assigns")
codigo <- unlist(lapply(c("app.R", list.files(c("R", "tests"), "[.]R$", recursive = TRUE, full.names = TRUE)),
  function(f) if (!grepl("demo_colibri", f)) readLines(f, warn = FALSE, encoding = "UTF-8")))
# Line by line, perl: one 13 MB string made toupper() and the TRE regex take minutes (batería TANDA111, rc=124).
lineas <- toupper(codigo[grepl("\"", codigo, fixed = TRUE) | grepl("[0-9]{6}", codigo)])
nombres <- toupper(unique(c(x$contrapartes$clientes$nombre, x$contrapartes$proveedores$nombre, emp$razon_social)))
# Every string literal of the repo, once (one regex pass, not one search per name).
literales <- unique(gsub("^\"|\"$", "", unlist(regmatches(lineas, gregexpr("\"[^\"]{6,200}\"", lineas, perl = TRUE)))))
ok(!any(nombres %in% literales) && !any(vapply(x$empresas$nombre_corto, function(n) any(grepl(toupper(n), literales, fixed = TRUE)), logical(1))),
   "E2: no demo name is a string in the repo's code or fixtures")
rfc_repo <- unique(unlist(regmatches(lineas, gregexpr("\\b[A-Z&Ñ]{3}[0-9]{6}[A-Z0-9]{3}\\b", lineas, perl = TRUE))))
ok(!length(intersect(rfc_repo, c(emp$rfc, x$contrapartes$clientes$rfc, x$contrapartes$proveedores$rfc))),
   "E3: no demo RFC is one the repo knows")
ok(!any(emp$initials %in% c("NCS", "NTS", "NL", "NRS", "NG", "PL")), "E4: no company initials of the real group")

# ── F ─────────────────────────────────────────────────────────────────────────
for (e2 in parse("R/global.R"))
  if (is.call(e2) && identical(e2[[1]], as.name("<-")) && identical(as.character(e2[[2]]), "S3_KEYS")) eval(e2)
guion <- parse("scripts/demo_colibri.R")
for (e2 in guion)
  if (is.call(e2) && identical(e2[[1]], as.name("<-")) && as.character(e2[[2]])[1] %in% c("DC_DEMOS", "DC_LLAVES_DATOS", "DC_LLAVES_AVISOS", "dc_llaves_de")) eval(e2)
ok(identical(DC_DEMOS, "grupo-colibri") && identical(DC_CLIENTE, "grupo-colibri"), "F1: the white list is the demo alone")
prohibidas <- c("usuarios.rds", "empresas.rds", "grupos.rds", "app_audit.rds", "client_registry.rds",
                "username_index.rds", "erp_connections.rds", "contacts.rds", "group_config.rds")
ok(!any(DC_LLAVES_DATOS %in% prohibidas) && !any(grepl("/", DC_LLAVES_DATOS)),
   "F2: reiniciar never deletes identity, Actividad or anything outside the client's folder")
src <- paste(readLines("scripts/demo_colibri.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")
ok(grepl('!identical(Sys.getenv("DEMO_PROD"), "1")', src, fixed = TRUE) && !grepl("s3saveRDS(", src, fixed = TRUE) &&
     !grepl("put_object(", src, fixed = TRUE),
   "F3: a non-dev bucket needs DEMO_PROD=1, and no write goes around the app's writers")
# F4/F5: what a function calls, also through the script's own helpers.
defs <- list()
for (e2 in guion)
  if (is.call(e2) && identical(e2[[1]], as.name("<-")) && is.call(e2[[3]]) && identical(e2[[3]][[1]], as.name("function")))
    defs[[as.character(e2[[2]])]] <- e2[[3]]
llama <- function(f, visto = character()) {
  n <- all.names(defs[[f]])
  propias <- setdiff(intersect(n, names(defs)), c(visto, f))
  unique(c(n, unlist(lapply(propias, llama, visto = c(visto, f)))))
}
escritores <- c("modificar_tabla_completa", "modificar_tabla", "modificar_pasivos_liabilities", "modificar_client_registry",
                "save_sap_snapshot", "save_pasivos_provisions", "guardar_cuenta_nueva", "initialize_client_folder",
                "delete_object", "pasivos_log_audit_lote", "log_action", "evento_sistema", ".audit_flush_ahora", "EV")
ok(!length(intersect(llama("dc_seco"), escritores)),
   "F4: the dry run (DEMO_SECO=1) calls no writer, no delete and queues nothing for Actividad")
ok(!length(intersect(c(llama("dc_cliente_aprobado"), llama("dc_grupo_empresas")),
                     c("modificar_client_registry", "initialize_client_folder", "guardar_cuenta_nueva", "delete_object"))) &&
     "leer_hd_admin" %in% llama("dc_cliente_aprobado"),
   "F5: empresas reads the registry strictly and never touches the registry, the folder or users")

# F2b-F8 (fila 425, tareas/DEMO_colibri_refresco_paso0.md), with two mutants.
avisos_ok <- function(l) setequal(l, c("avisos/metricas.rds", "avisos/semana.rds", "avisos/semana_historial.rds",
                                        "avisos/semana_partidas.rds")) && all(startsWith(l, "avisos/")) &&
  !any(l %in% c("avisos/avisos.rds", "avisos/correos_enviados.rds"))
ok(avisos_ok(DC_LLAVES_AVISOS),
   "F2b: refrescar also clears the weekly-email history (4 files under avisos/), never avisos.rds nor correos_enviados.rds")
ok(!avisos_ok(c(DC_LLAVES_AVISOS, "avisos/avisos.rds")), "F2b mutante: avisos.rds in the list makes F2b fail")
reiniciar_estricto <- function(cuerpo) {
  txt <- paste(deparse(cuerpo, width.cutoff = 500L), collapse = "\n")
  grepl("s3_objeto_existe(", txt, fixed = TRUE) && grepl("is.na(existe)", txt, fixed = TRUE) &&
    # no direct object_exists (the old check turned an error into "missing")
    !grepl("object_exists(", txt, fixed = TRUE) &&
    # every check happens before the first delete
    regexpr("s3_objeto_existe(", txt, fixed = TRUE) < regexpr("delete_object(", txt, fixed = TRUE)
}
ok(reiniciar_estricto(defs[["dc_reiniciar"]]),
   "F6: reiniciar reads strictly: a key it cannot check stops the run before any delete")
mutante <- parse(text = sub("existe <- s3_objeto_existe(obj, B)",
  "existe <- isTRUE(tryCatch(aws.s3::object_exists(obj, B), error = function(e) FALSE))",
  paste(deparse(defs[["dc_reiniciar"]], width.cutoff = 500L), collapse = "\n"), fixed = TRUE))[[1]]
ok(!reiniciar_estricto(mutante), "F6 mutante: back to error-as-missing makes F6 fail")
ok(identical(dc_llaves_de("reiniciar"), unique(DC_LLAVES_DATOS)) &&
     setequal(dc_llaves_de("refrescar"), c(DC_LLAVES_DATOS, DC_LLAVES_AVISOS)) &&
     grepl("dc_reiniciar(dc_llaves_de(MODO))", src, fixed = TRUE),
   "F7: only refrescar deletes the weekly-email history; reiniciar alone keeps it")
ok(!length(intersect(llama("dc_seco"), escritores)) && ".s3_leer_para_escribir" %in% llama("dc_seco") &&
     ".dc_cuenta_filas" %in% llama("dc_seco"),
   "F8: the dry run counts the rows of each key it would delete, and still calls no writer")

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
