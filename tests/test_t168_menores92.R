# =============================================================================
# tests/test_t168_menores92.R
# T168 (two small ones, PENDIENTES 2026-12-11):
#   A. requisicion_intento_tope() (T156b, R/requisiciones_persistence.R) no
#      longer counts on its own: it calls intento_tope() (T167, R/permisos.R)
#      with Requisiciones' key ("" for an absent id, only its first element)
#      and its option hopdesk.req_intentos_tope. Same answers, same `vistos`,
#      as T156b's own counting (kept below as the oracle) in a random run.
#   B. The «Unknown or uninitialised column: `aprox`» warning in prod
#      ([DF_CALENDAR], R/data_pipeline.R): to_calendar_data() reads aprox and
#      importe_aprox with [[ ]], so a tibble without them warns nothing and
#      gives the same result as with them empty. Día (dia_datos) and
#      Vencidos/Lupa (facturas_datos) also use [[ ]]: they work on a
#      data.frame, where $ does not warn but takes a column that only starts
#      with the name (partial match). B.6: «aprox_algo» without «aprox» is
#      not the mark: the real amount, the same in the three screens.
# Mutants: A.1-A.4 kill «T156b's counting back in place»; B.1 kills «$ in
# to_calendar_data»; B.5 and B.6b kill «$ in dia_datos / facturas_datos».
#
# Run from project root:  Rscript tests/test_t168_menores92.R
# =============================================================================
cat("=== test_t168_menores92 ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(tibble); library(tidyr) })
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
tomar <- function(f, nombres) for (e in parse(f, keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% nombres) eval(e, globalenv())

# ── A. requisicion_intento_tope() calls intento_tope() ──────────────────────
tomar("R/permisos.R", "intento_tope")
tomar("R/requisiciones_persistence.R", "requisicion_intento_tope")

# T156b's own counting as it was in d093a11f: the oracle. Lives only here.
.t156b_antes <- function(estado, id, decision, n_max = getOption("hopdesk.req_intentos_tope", 20L)) {
  llave <- paste(if (length(id) && !is.na(id[1])) id[1] else "", decision, sep = "|")
  if (llave %in% estado$vistos) return("repetido")
  if (length(estado$vistos) >= n_max) {
    if (isTRUE(estado$tope_escrito)) return("omitir")
    estado$tope_escrito <- TRUE
    return("tope")
  }
  estado$vistos <- c(estado$vistos, llave)
  "escribir"
}
nuevo_estado <- function() { e <- new.env(parent = emptyenv()); e$vistos <- character(); e$tope_escrito <- FALSE; e }

# requisicion_intento_tope() with intento_tope() replaced by a spy that
# records what it got and answers "espia".
con_espia <- function(llamar) {
  vistas <- list()
  esp <- new.env(parent = globalenv())
  esp$intento_tope <- function(estado, llave, n_max = 20L) {
    vistas[[length(vistas) + 1L]] <<- list(llave = llave, n_max = n_max); "espia"
  }
  f <- requisicion_intento_tope; environment(f) <- esp
  r <- llamar(f)
  list(r = r, vistas = vistas)
}

s <- con_espia(function(f) f(nuevo_estado(), "r1", "aprobada", 2L))
ok("A.1 delega: la respuesta es la de intento_tope() y le llega la llave (id, decisión) y el tope",
   identical(s$r, "espia") && length(s$vistas) == 1L &&
     identical(s$vistas[[1]]$llave, c("r1", "aprobada")) && identical(s$vistas[[1]]$n_max, 2L))

s <- local({
  op <- options(hopdesk.req_intentos_tope = 3L); on.exit(options(op))
  con_espia(function(f) f(nuevo_estado(), "r1", "rechazada"))
})
s20 <- local({
  op <- options(hopdesk.req_intentos_tope = NULL); on.exit(options(op))
  con_espia(function(f) f(nuevo_estado(), "r1", "rechazada"))
})
ok("A.2 sin tope explícito usa la opción hopdesk.req_intentos_tope (3); sin opción, 20",
   identical(s$vistas[[1]]$n_max, 3L) && identical(s20$vistas[[1]]$n_max, 20L))

llave_de <- function(id) con_espia(function(f) f(nuevo_estado(), id, "aprobada", 5L))$vistas[[1]]$llave
ok("A.3 la llave de Requisiciones: id ausente (NA, NULL, vacío) = \"\"; solo el primer id; número y factor como texto",
   identical(llave_de(NA), c("", "aprobada")) && identical(llave_de(NA_character_), c("", "aprobada")) &&
     identical(llave_de(NULL), c("", "aprobada")) && identical(llave_de(character()), c("", "aprobada")) &&
     identical(llave_de(c("r1", "r9")), c("r1", "aprobada")) && identical(llave_de(7), c("7", "aprobada")) &&
     identical(llave_de(factor("r2")), c("r2", "aprobada")))

# A random run against the oracle: the same answers, `vistos` and
# tope_escrito, for several caps, ids that include every absent form.
IDS <- list("r1", "r2", "r3", "", NA, NA_character_, NULL, character(), c("r1", "r9"), 7, factor("r2"))
DECS <- c("aprobada", "devuelta", "rechazada", "reenviada")
set.seed(168)
iguales <- vapply(c(1L, 3L, 5L, 50L), function(n) {
  e_viejo <- nuevo_estado(); e_nuevo <- nuevo_estado()
  r_viejo <- r_nuevo <- character()
  for (k in seq_len(300)) {
    id <- IDS[[sample.int(length(IDS), 1L)]]; dec <- sample(DECS, 1L)
    r_viejo <- c(r_viejo, .t156b_antes(e_viejo, id, dec, n))
    r_nuevo <- c(r_nuevo, requisicion_intento_tope(e_nuevo, id, dec, n))
  }
  identical(r_nuevo, r_viejo) && identical(e_nuevo$vistos, e_viejo$vistos) &&
    identical(e_nuevo$tope_escrito, e_viejo$tope_escrito) && all(c("escribir", "repetido") %in% r_nuevo)
}, logical(1))
ok("A.4 300 intentos al azar con tope 1, 3, 5 y 50: mismas respuestas, mismos vistos y tope_escrito que la T156b",
   all(iguales))

e <- nuevo_estado()
ok("A.5 intento_tope() (T167) no cambió: escribir, repetido, tope, omitir; vistos con \"|\"",
   identical(intento_tope(e, c("a", "x"), 2L), "escribir") && identical(intento_tope(e, c("a", "x"), 2L), "repetido") &&
     identical(intento_tope(e, c("b", "x"), 2L), "escribir") && identical(intento_tope(e, c("c", "x"), 2L), "tope") &&
     identical(intento_tope(e, c("d", "x"), 2L), "omitir") && identical(e$vistos, c("a|x", "b|x")))

# ── B. aprox / importe_aprox read with [[ ]] ────────────────────────────────
for (f in c("R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/monedas.R", "R/hd_columnas.R", "R/hd_table.R",
            "R/vencidos_module.R", "R/dia_module.R", "R/fx_banxico.R", "R/pasivos_schemas.R",
            "R/zona.R")) suppressMessages(source(f))
SAP_B1_ERP_TYPE <- "sap_b1_service_layer"
tomar("R/global.R", "is_erp_sourced")
tomar("R/data_pipeline.R", "to_calendar_data")
has_capability <- function(...) TRUE

FIX1 <- list(valor = 18.00, fecha = as.Date("2026-11-12"))
DIA  <- as.Date("2026-11-20")
con_fix <- function(fx, expr) { orig <- .fx_para_mostrar; on.exit(assign(".fx_para_mostrar", orig, envir = globalenv()))
  assign(".fx_para_mostrar", function() fx, envir = globalenv()); force(expr) }
# The value and every warning it raised (muffled).
avisos <- function(expr) {
  w <- character()
  v <- withCallingHandlers(expr, warning = function(c) { w <<- c(w, conditionMessage(c)); invokeRestart("muffleWarning") })
  list(valor = v, avisos = w)
}

# An SAP invoice as the ledger reaches the Calendar: a tibble, and without
# aprox / importe_aprox (no provision bridge row in it).
sap <- tibble::tibble(Empresa = "NTS", Parte = "ACEROS", Moneda = "MXN", Documento = "3001", Factura = "F-1",
                      Importe = 22000, `Saldo vencido` = 22000, FechaEff = DIA, `Fecha de vencimiento` = DIA,
                      FechaVenc_Original = DIA, source = SAP_B1_ERP_TYPE, confirmed = FALSE,
                      has_sap_override = FALSE, Movida = "Falso", Tipo = "AP")
sap_vacias <- sap; sap_vacias$aprox <- NA; sap_vacias$importe_aprox <- NA_real_
cal <- function(df) con_fix(FIX1, suppressMessages(to_calendar_data(df, "Saldo vencido")))

c_sin <- avisos(cal(sap))
ok("B.1 Calendario: un tibble sin aprox ni importe_aprox no deja ninguna advertencia",
   length(c_sin$avisos) == 0L)
if (length(c_sin$avisos)) cat("   advertencias:", paste(unique(c_sin$avisos), collapse = " | "), "\n")
ok("B.2 …y da lo mismo que con las dos columnas vacías (22000, sin aprox)",
   identical(c_sin$valor, cal(sap_vacias)) && identical(c_sin$valor$Importe, 22000) && identical(c_sin$valor$aprox, FALSE))

prov <- tibble::tibble(Empresa = "NTS", Parte = "RENTA USD", Moneda = "MXN", Documento = "PROV_P1", Factura = "",
                       Importe = NA_real_, `Saldo vencido` = NA_real_, FechaEff = DIA, `Fecha de vencimiento` = DIA,
                       FechaVenc_Original = DIA, source = "provision", confirmed = FALSE,
                       has_sap_override = FALSE, Movida = "Falso", Tipo = "AP", aprox = TRUE, importe_aprox = 18000)
c_con <- avisos(cal(dplyr::bind_rows(sap, prov)))
ok("B.3 Calendario: un tibble CON las columnas sigue convirtiendo (la provisión suma 18000 y dice aprox)",
   length(c_con$avisos) == 0L && identical(c_con$valor$Importe[c_con$valor$Parte == "RENTA USD"], 18000) &&
     isTRUE(c_con$valor$aprox[c_con$valor$Parte == "RENTA USD"]) &&
     identical(c_con$valor$aprox[c_con$valor$Parte == "ACEROS"], FALSE))

fact <- function(f) { f$Ledger <- "AP"; f$Fecha <- as.Date(f$FechaEff); f$FechaOriginal <- DIA; f$Referencia <- f$Factura; f }
d_sin <- avisos(con_fix(FIX1, dia_datos(sap, "AP", NULL)))
v_sin <- avisos(con_fix(FIX1, facturas_datos(fact(sap), NULL)))
ok("B.4 Día y Vencidos/Lupa: un tibble sin las columnas no deja advertencias y muestra el monto real",
   length(d_sin$avisos) == 0L && length(v_sin$avisos) == 0L &&
     identical(d_sin$valor$ImporteVer, 22000) && identical(d_sin$valor[["ImporteVer.aprox"]], "") &&
     identical(v_sin$valor$ImporteVer, 22000) && identical(v_sin$valor[["ImporteVer.aprox"]], ""))

# A column that only STARTS with the name: on a data.frame, d$aprox would
# take «aproximado» and d$importe_aprox «importe_aproximado» (partial match)
# and show 999 marked "≈". [[ ]] takes only the exact name.
parcial <- sap; parcial$aproximado <- TRUE; parcial$importe_aproximado <- 999
d_par <- con_fix(FIX1, dia_datos(parcial, "AP", NULL))
v_par <- con_fix(FIX1, facturas_datos(fact(parcial), NULL))
ok("B.5 Día y Vencidos/Lupa: una columna que solo empieza con «aprox» no se toma por aprox",
   identical(d_par$ImporteVer, 22000) && identical(d_par[["ImporteVer.aprox"]], "") &&
     identical(v_par$ImporteVer, 22000) && identical(v_par[["ImporteVer.aprox"]], ""))

# «aprox_algo» without «aprox» (coordinator, 2026-12-11). Only the provision
# bridge writes the mark, by its exact name and always with importe_aprox
# (pasivos_provisions_as_ledger_rows, R/pasivos_calendar_glue.R); a column
# that only starts with "aprox" is not the mark. Correct: the real amount,
# no "≈", and the same in Día, Vencidos/Lupa and the Calendar (a tibble,
# where $ never matched partially either). Alone, aprox_algo changes nothing
# even with $ (no importe_aprox to show); with importe_aprox present, $ on
# Día's / Vencidos' data.frame took it as the mark and showed 999 "≈".
algo <- sap; algo$aprox_algo <- TRUE
algo_imp <- algo; algo_imp$importe_aprox <- 999
pantallas <- function(df) list(
  dia = con_fix(FIX1, dia_datos(df, "AP", NULL)),
  ven = con_fix(FIX1, facturas_datos(fact(df), NULL)),
  cal = avisos(cal(df)))
real <- function(p) identical(p$dia$ImporteVer, 22000) && identical(p$dia[["ImporteVer.aprox"]], "") &&
  identical(p$ven$ImporteVer, 22000) && identical(p$ven[["ImporteVer.aprox"]], "") &&
  identical(p$cal$valor$Importe, 22000) && identical(p$cal$valor$aprox, FALSE) && length(p$cal$avisos) == 0L
ok("B.6a «aprox_algo» sin «aprox»: el monto real, sin ≈, en Día, Vencidos/Lupa y Calendario",
   real(pantallas(algo)))
ok("B.6b …también con importe_aprox (999) presente: aprox_algo no es la marca, en las tres pantallas igual",
   real(pantallas(algo_imp)))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
