# =============================================================================
# scripts/demo_colibri_datos.R
# DEMO «Grupo Colibrí»: the synthetic client, as data -- no S3, no app state.
# Every function is pure: the same seed and the same `hoy` give the same
# tables (ids included), so a demo can be rebuilt or compared at will.
# Nothing here comes from a real client: names are built from the word lists
# below, RFCs carry the homoclave "XX0" (never assigned by the SAT) and the
# amounts are drawn at random.
#
#   dc_empresas()                          the 5 companies (empresas.rds rows)
#   dc_contrapartes(seed)                  customers and suppliers
#   dc_facturas(emp, cp, hoy, seed)        list(AR, AP): the ERP snapshot rows
#   dc_proveedores(cp, hoy)                proveedores.rds rows
#   dc_bancos(emp, fact, hoy, seed)        list(ctas_bancos, ctas_cuentas,
#                                          bancos_cuentas, movimientos)
#   dc_pasivos_borradores(hoy)             the wizard drafts of the liabilities
#   dc_cliente(hoy, seed)                  all of the above in one list
# Used by scripts/demo_colibri.R (writes) and tests/test_demo_colibri.R.
# =============================================================================

DC_CLIENTE <- "grupo-colibri"   # the client id Luis requested in prod (2026-12-18)

# Ids are built from stable parts (dc-<table>-<key>), never uuid::UUIDgenerate(),
# which the seed does not fix.
.dc_uno <- function(x) x[[sample.int(length(x), 1L)]]

dc_empresas <- function() {
  e <- data.frame(
    initials     = c("CLG", "CTR", "CAL", "CCE", "CSC"),
    razon_social = c("Colibrí Logística S.A. de C.V.", "Colibrí Transportes S.A. de C.V.",
                     "Colibrí Almacenes S.A. de C.V.", "Colibrí Comercio Exterior S.A. de C.V.",
                     "Colibrí Servicios Corporativos S.C."),
    nombre_corto = c("Colibrí Logística", "Colibrí Transportes", "Colibrí Almacenes",
                     "Colibrí Comercio Exterior", "Colibrí Servicios"),
    rfc          = c("CLO150310XX0", "CTR160822XX0", "CAL170405XX0", "CCE180917XX0", "CSC190201XX0"),
    stringsAsFactors = FALSE)
  e$id <- sprintf("dc-emp-%s", tolower(e$initials))
  e$account_code <- sprintf("E%04d", seq_len(nrow(e)))
  e$nombres_alt <- "[]"; e$activa <- TRUE; e$deleted <- FALSE; e$deleted_at <- NA_character_
  e$created_at <- "2026-01-05T15:00:00Z"; e$updated_at <- e$created_at
  e$group_id <- "dc-grupo-colibri"; e$iniciales_anteriores <- "[]"
  e
}

# Word lists for counterparties: generic Spanish trade words and place-like
# names, combined; no list comes from a client's catalog.
.DC_GIRO_CLI <- c("Comercializadora", "Distribuidora", "Industrias", "Manufacturas", "Grupo", "Corporativo",
                  "Alimentos", "Farmacéutica", "Textiles", "Autopartes", "Plásticos", "Electrónica")
.DC_GIRO_PRO <- c("Refacciones", "Combustibles", "Llantas", "Servicios", "Mantenimiento", "Seguridad",
                  "Papelería", "Fletes", "Montacargas", "Tarimas", "Limpieza", "Sistemas", "Asesoría")
.DC_NOMBRE <- c("Alba", "Tecali", "Cenzontle", "Arrayán", "Huasteca", "Mezquite", "Nopalera", "Tule",
                "Jacarandá", "Ocotal", "Amate", "Ceiba", "Tlacuache", "Zacatal", "Cardonal", "Tepozán",
                "Ahuehuete", "Chapulín", "Encinar", "Sauce", "Palmar", "Pedregal", "Tezontle", "Magueyal",
                "Cuitlacoche", "Garambullo", "Huizache", "Jarilla", "Mirasol", "Pitahaya")
.DC_SOC <- c("S.A. de C.V.", "S. de R.L. de C.V.", "S.A.P.I. de C.V.")
.DC_BANCOS <- c("002" = "BANAMEX", "012" = "BBVA MEXICO", "014" = "SANTANDER", "021" = "HSBC",
                "072" = "BANORTE", "030" = "BAJIO", "036" = "INBURSA")
# Extra treasury accounts (dc_bancos): Mexican banks other than BanBajío, and
# US banks (no CLABE). The value is the short tag that goes in the alias.
.DC_BANCOS_MX_EXTRA <- c("002" = "BNMX", "012" = "BBVA", "014" = "SANT", "021" = "HSBC", "072" = "BNTE", "036" = "INBU")
.DC_BANCOS_US <- c("Bank of America" = "BOFA", "JPMorgan Chase" = "CHASE", "Wells Fargo" = "WELLS",
                   "Citibank N.A." = "CITI", "U.S. Bank" = "USB")
.DC_FACTOR <- c(MXN = 1, USD = 1 / 18, EUR = 1 / 20)   # rough size of an amount, in each currency

.dc_rfc <- function(nombre, n) {
  letras <- toupper(gsub("[^A-Za-z]", "", iconv(nombre, to = "ASCII//TRANSLIT")))
  letras <- substr(paste0(letras, "XXX"), 1L, 3L)
  fecha <- format(as.Date("1995-01-01") + sample.int(9000L, n, replace = TRUE), "%y%m%d")
  paste0(letras, fecha, "XX0")
}

# CLABE: bank (3) + plaza (3) + account (11) + check digit, as prov_clabe_valida() checks it.
.dc_clabe <- function(banco) {
  vapply(banco, function(b) {
    d <- c(as.integer(strsplit(b, "")[[1]]), sample(0:9, 14L, replace = TRUE))
    dv <- (10L - sum((d * rep(c(3L, 7L, 1L), 6L)[1:17]) %% 10L) %% 10L) %% 10L
    paste0(paste(d, collapse = ""), dv)
  }, character(1), USE.NAMES = FALSE)
}

dc_contrapartes <- function(seed = 1L, n_cli = 120L, n_pro = 200L) {
  set.seed(seed)
  hacer <- function(n, giros, pref) {
    nombres <- character()
    while (length(nombres) < n) {
      k <- paste(.dc_uno(giros), .dc_uno(.DC_NOMBRE))
      if (runif(1) < 0.3) k <- paste(k, .dc_uno(c("del Norte", "del Centro", "del Golfo", "del Pacífico", "del Bajío")))
      k <- paste(k, .dc_uno(.DC_SOC))
      if (!k %in% nombres) nombres <- c(nombres, k)
    }
    data.frame(codigo = sprintf("%s%04d", pref, seq_len(n)), nombre = nombres, rfc = .dc_rfc(nombres, n),
               peso = rexp(n), stringsAsFactors = FALSE)
  }
  cli <- hacer(n_cli, .DC_GIRO_CLI, "C")
  pro <- hacer(n_pro, .DC_GIRO_PRO, "P")
  pro$banco <- sample(names(.DC_BANCOS), n_pro, replace = TRUE, prob = c(.15, .25, .15, .1, .15, .15, .05))
  pro$clabe <- .dc_clabe(pro$banco)
  pro$usd <- runif(n_pro) < 0.12
  list(clientes = cli, proveedores = pro)
}

# Open AR/AP invoices of each company, in the shape .parse_invoices() gives
# (R/sap_api.R) plus Empresa = nombre_corto. Due dates from -60 to +75 days
# around `hoy`; posted 30-60 days before. ~25 % USD (CCE mostly USD). CSC
# bills the 4 others (intercompany, with their RFC) and they owe it.
dc_facturas <- function(emp, cp, hoy, seed = 1L) {
  set.seed(seed + 101L)
  hoy <- as.Date(hoy)
  perfil <- list(CLG = c(170, 230, .15), CTR = c(120, 260, .10), CAL = c(140, 200, .30),
                 CCE = c(110, 160, .80), CSC = c(25, 60, .05))
  una <- function(ini, ledger, n, p_usd, partes) {
    i <- sample.int(nrow(partes), n, replace = TRUE, prob = partes$peso)
    usd <- runif(n) < p_usd
    venc <- hoy + round(runif(n, -60, 75))
    base <- if (ledger == "AR") 9.6 else 9.3
    monto <- round(exp(rnorm(n, base, 1.1)), 2)
    monto[usd] <- round(monto[usd] / 18, 2)
    num0 <- if (ledger == "AR") 100000L else 500000L
    data.frame(
      Documento = as.character(num0 + match(ini, emp$initials) * 10000L + seq_len(n)),
      Factura = if (ledger == "AR") sprintf("%s-%05d", substr(ini, 1, 2), 1000L + seq_len(n))
                else sprintf("F%06d", sample.int(999999L, n)),
      `Código de cliente` = if (ledger == "AR") partes$codigo[i] else NA_character_,
      `Código de proveedor` = if (ledger == "AP") partes$codigo[i] else NA_character_,
      Parte = partes$nombre[i], RFC = partes$rfc[i],
      `Fecha de contabilización` = venc - sample(c(15L, 30L, 45L, 60L), n, replace = TRUE),
      `Fecha de vencimiento` = venc,
      Moneda = ifelse(usd, "USD", "MXN"),
      `Saldo vencido` = monto,
      Empresa = emp$nombre_corto[emp$initials == ini],
      check.names = FALSE, stringsAsFactors = FALSE)
  }
  ar <- list(); ap <- list()
  for (ini in emp$initials) {
    p <- perfil[[ini]]
    ar[[ini]] <- una(ini, "AR", p[1], p[3], cp$clientes)
    ap[[ini]] <- una(ini, "AP", p[2], p[3], cp$proveedores)
  }
  # Intercompany: CSC bills each sister monthly; each sister owes it.
  hermanas <- emp[emp$initials != "CSC", , drop = FALSE]
  ic_ar <- list(); ic_ap <- list()
  for (k in seq_len(nrow(hermanas))) {
    meses <- 4L
    venc <- seq(hoy - 75, by = 30, length.out = meses)
    monto <- round(runif(meses, 150000, 600000), 2)
    docs <- as.character(190000L + k * 100L + seq_len(meses))
    ic_ar[[k]] <- data.frame(Documento = docs, Factura = sprintf("CS-IC%03d", k * 10L + seq_len(meses)),
      `Código de cliente` = sprintf("CIC%02d", k), `Código de proveedor` = NA_character_,
      Parte = hermanas$razon_social[k], RFC = hermanas$rfc[k],
      `Fecha de contabilización` = venc - 30, `Fecha de vencimiento` = venc, Moneda = "MXN",
      `Saldo vencido` = monto, Empresa = emp$nombre_corto[emp$initials == "CSC"],
      check.names = FALSE, stringsAsFactors = FALSE)
    ic_ap[[k]] <- data.frame(Documento = as.character(590000L + k * 100L + seq_len(meses)),
      Factura = sprintf("CS-IC%03d", k * 10L + seq_len(meses)),
      `Código de cliente` = NA_character_, `Código de proveedor` = "PIC01",
      Parte = emp$razon_social[emp$initials == "CSC"], RFC = emp$rfc[emp$initials == "CSC"],
      `Fecha de contabilización` = venc - 30, `Fecha de vencimiento` = venc, Moneda = "MXN",
      `Saldo vencido` = monto, Empresa = hermanas$nombre_corto[k],
      check.names = FALSE, stringsAsFactors = FALSE)
  }
  list(AR = do.call(rbind, c(unname(ar), ic_ar)), AP = do.call(rbind, c(unname(ap), ic_ap)))
}

dc_proveedores <- function(cp, hoy) {
  p <- cp$proveedores
  ts <- format(as.POSIXct(as.Date(hoy) - 120), "%Y-%m-%d %H:%M:%S")
  data.frame(
    id = sprintf("dc-prov-%s", tolower(p$codigo)), Empresa = "", codigo = p$codigo,
    nombre = substr(p$nombre, 1L, 40L),
    alias = substr(toupper(gsub("[^A-Za-z ]", "", iconv(sub(" (S\\.|S\\. de).*$", "", p$nombre), to = "ASCII//TRANSLIT"))), 1L, 15L),
    clabe = p$clabe, medio_pago = ifelse(p$banco == "030", "BCO", ifelse(p$usd, "SPD", "SPI")),
    rfc = p$rfc, tipo = NA_character_, banco_destino = NA_character_, activo = TRUE,
    no_cuenta = NA_character_, banco = paste0(p$banco, "-", .DC_BANCOS[p$banco]), tipo_cuenta = "40",
    correo = NA_character_, moneda = ifelse(p$usd, "USD", "MXN"), tipo_relacion = "Proveedor",
    empresas = "", status = "completo", fuente = "manual", upload_batch = "dc-demo",
    activo_hasta = "indefinido", created_at = ts, updated_at = ts, stringsAsFactors = FALSE)
}

# Extra accounts of the companies, chosen at random by `seed`: one or two per
# company, at a Mexican bank (MXN, USD or EUR) or a US bank (USD or EUR, no
# CLABE). At least two at a US bank and two in EUR, whatever the draw.
.dc_cuentas_extra <- function(emp, inicio) {
  filas <- list(); k <- 0L
  for (ini in emp$initials) for (n in seq_len(sample(1:2, 1L))) {
    k <- k + 1L
    us <- runif(1) < 0.4
    if (us) { banco <- .dc_uno(names(.DC_BANCOS_US)); tag <- .DC_BANCOS_US[[banco]]; clave <- NA_character_
              mon <- sample(c("USD", "EUR"), 1L, prob = c(.7, .3)) }
    else    { clave <- .dc_uno(names(.DC_BANCOS_MX_EXTRA)); banco <- .DC_BANCOS[[clave]]; tag <- .DC_BANCOS_MX_EXTRA[[clave]]
              mon <- sample(c("MXN", "USD", "EUR"), 1L, prob = c(.5, .3, .2)) }
    filas[[k]] <- data.frame(empresa = ini, banco = banco, clave = clave, tag = tag, moneda = mon, us = us,
                             stringsAsFactors = FALSE)
  }
  x <- do.call(rbind, filas)
  # The guarantees, on the first rows that don't meet them yet.
  for (i in seq_len(max(0L, 2L - sum(x$us)))) {
    j <- which(!x$us)[1]; b <- names(.DC_BANCOS_US)[i]
    x[j, c("banco", "clave", "tag")] <- list(b, NA_character_, .DC_BANCOS_US[[b]]); x$us[j] <- TRUE
    if (x$moneda[j] == "MXN") x$moneda[j] <- "USD"
  }
  for (i in seq_len(max(0L, 2L - sum(x$moneda == "EUR")))) x$moneda[which(x$moneda != "EUR")[i]] <- "EUR"
  sal <- .DC_FACTOR[x$moneda] * runif(nrow(x), 5e5, 3e6)
  alias <- paste(x$empresa, x$moneda, x$tag)
  rep_ <- ave(seq_along(alias), alias, FUN = seq_along)
  alias <- ifelse(rep_ > 1L, paste(alias, rep_), alias)
  data.frame(
    cuenta_id = sprintf("dc-cta-%s-%s-%d", tolower(x$empresa), tolower(x$moneda), seq_len(nrow(x))),
    empresa = x$empresa, banco = x$banco, moneda = x$moneda,
    numero_cuenta = ifelse(x$us, sprintf("%010d", sample.int(999999999L, nrow(x))), sprintf("%011d", sample.int(99999999L, nrow(x)))),
    clabe = ifelse(x$us, NA_character_, .dc_clabe(ifelse(is.na(x$clave), "002", x$clave))),
    alias = alias,
    saldo_inicial = round(sal, 2), fecha_inicio = inicio, tarjetas_retenido = 0, activa = TRUE,
    .extra = TRUE, .us = x$us, stringsAsFactors = FALSE)
}

# Bank catalog, the companies' accounts, and 6 months of movements whose
# running balance (saldo_banco) adds up from saldo_inicial. Every account is
# in ctas_cuentas, the extra ones never as the default payer: every payment
# file is BanBajío's PPL today (R/pagos_layouts.R).
dc_bancos <- function(emp, fact, hoy, seed = 1L) {
  set.seed(seed + 202L)
  hoy <- as.Date(hoy); inicio <- hoy - 180
  filas <- list()
  for (ini in emp$initials) {
    mon <- if (ini %in% c("CAL", "CCE")) c("MXN", "USD") else "MXN"
    for (m in mon) filas[[length(filas) + 1]] <- data.frame(
      cuenta_id = sprintf("dc-cta-%s-%s", tolower(ini), tolower(m)), empresa = ini,
      banco = if (m == "USD") "BBVA MEXICO" else "BAJIO", moneda = m,
      numero_cuenta = sprintf("%011d", sample.int(99999999L, 1L)),
      clabe = .dc_clabe(if (m == "USD") "012" else "030"),
      alias = paste(ini, if (m == "MXN") "MXP" else "USD"),
      saldo_inicial = round(if (m == "USD") runif(1, 8e4, 4e5) else runif(1, 2e6, 9e6), 2),
      fecha_inicio = inicio, tarjetas_retenido = 0, activa = TRUE, .extra = FALSE, .us = FALSE,
      stringsAsFactors = FALSE)
  }
  cuentas <- rbind(do.call(rbind, filas), .dc_cuentas_extra(emp, inicio))
  # The app's single source of accounts is ctas_cuentas (Ajustes > Cuentas de
  # Empresa; Bancos reads it, not bancos_cuentas.rds): a movement's cuenta_id
  # is a ctas_cuentas id, or the Libro shows it with no company or currency
  # and leaves it out of the balance.
  cuentas$cuenta_id <- sub("^dc-cta", "dc-ppl", cuentas$cuenta_id)
  ctas_bancos <- unique(data.frame(nombre = cuentas$banco, stringsAsFactors = FALSE))
  ctas_bancos$id <- ifelse(ctas_bancos$nombre == "BAJIO", "dc-banco-bajio", ifelse(ctas_bancos$nombre == "BBVA MEXICO", "dc-banco-bbva",
                     paste0("dc-banco-", gsub("^-|-$", "", gsub("[^a-z]+", "-", tolower(ctas_bancos$nombre))))))
  ctas_bancos$clave <- unname(c(stats::setNames(names(.DC_BANCOS), .DC_BANCOS))[ctas_bancos$nombre])   # NA: a US bank
  ctas_bancos <- ctas_bancos[, c("id", "nombre", "clave")]
  ctas_cuentas <- data.frame(
    id = cuentas$cuenta_id,
    banco_id = ctas_bancos$id[match(cuentas$banco, ctas_bancos$nombre)],
    Empresa = cuentas$empresa, razon_social = emp$razon_social[match(cuentas$empresa, emp$initials)],
    rfc = emp$rfc[match(cuentas$empresa, emp$initials)], Moneda = cuentas$moneda,
    alias = cuentas$alias, cuenta = cuentas$numero_cuenta, clabe_interbancaria = cuentas$clabe,
    # The default payer stays BanBajío MXN (BBVA USD for dollars, the only
    # other): an extra account can be chosen in the Agenda, never preselected.
    is_ppl_default = !cuentas$.extra & cuentas$moneda == "MXN", saldo_inicial = cuentas$saldo_inicial, activa = TRUE,
    stringsAsFactors = FALSE)
  # Movements: collections and payments of invoices already paid (not in the
  # open snapshot), payroll every 15th and last day, rent, taxes on the 17th.
  movs <- list()
  dias <- seq(inicio, hoy - 1, by = "day")
  dias <- dias[!format(dias, "%u") %in% c("6", "7")]
  for (r in seq_len(nrow(cuentas))) {
    c_ <- cuentas[r, ]; usd <- c_$moneda != "MXN"; f <- .DC_FACTOR[[c_$moneda]]
    n_in <- if (c_$empresa == "CSC") 70L else 460L; n_out <- if (c_$empresa == "CSC") 60L else 380L
    if (usd) { n_in <- n_in %/% 3L; n_out <- n_out %/% 3L }
    if (c_$.extra) { n_in <- max(12L, n_in %/% 4L); n_out <- max(10L, n_out %/% 4L) }
    cli <- fact$AR[fact$AR$Empresa == emp$nombre_corto[emp$initials == c_$empresa], , drop = FALSE]
    pro <- fact$AP[fact$AP$Empresa == emp$nombre_corto[emp$initials == c_$empresa], , drop = FALSE]
    ent <- data.frame(fecha = sort(sample(dias, n_in, replace = TRUE)), tipo = "spei_in",
                      parte = sample(cli$Parte, n_in, replace = TRUE), cargo = 0,
                      abono = round(exp(rnorm(n_in, 10.3, 0.9)) * f, 2))
    sal <- data.frame(fecha = sort(sample(dias, n_out, replace = TRUE)), tipo = "spei_out",
                      parte = sample(pro$Parte, n_out, replace = TRUE),
                      cargo = round(exp(rnorm(n_out, 9.6, 1.0)) * f, 2), abono = 0)
    fijos <- if (usd || c_$.extra) NULL else {
      q <- dias[format(dias, "%d") %in% c("15", "30") | (format(dias, "%m") == "02" & format(dias, "%d") == "28")]
      im <- dias[format(dias, "%d") == "17"]
      rbind(data.frame(fecha = q, tipo = "nomina", parte = "Nómina", cargo = round(runif(length(q), 4e5, 9e5) / (if (c_$empresa == "CSC") 2 else 1), 2), abono = 0),
            data.frame(fecha = im, tipo = "otro", parte = "SAT", cargo = round(runif(length(im), 2e5, 7e5), 2), abono = 0),
            data.frame(fecha = im, tipo = "comision", parte = "Comisiones bancarias", cargo = round(runif(length(im), 800, 3500), 2), abono = 0))
    }
    m <- rbind(ent, sal, fijos)
    m <- m[order(m$fecha, -m$abono), , drop = FALSE]
    # Keep the balance positive: if a payment would overdraw, it is halved until it fits.
    saldo <- c_$saldo_inicial; sb <- numeric(nrow(m))
    for (k in seq_len(nrow(m))) {
      while (m$cargo[k] > 0 && saldo - m$cargo[k] < saldo * 0.05) m$cargo[k] <- round(m$cargo[k] / 2, 2)
      saldo <- round(saldo + m$abono[k] - m$cargo[k], 2); sb[k] <- saldo
    }
    n <- nrow(m)
    movs[[r]] <- data.frame(
      id = sprintf("%s-%05d", sub("^dc-ppl", "dc-mov", c_$cuenta_id), seq_len(n)),
      cuenta_id = c_$cuenta_id, fecha = m$fecha,
      hora = sprintf("%02d:%02d:%02d", sample(8:18, n, TRUE), sample(0:59, n, TRUE), sample(0:59, n, TRUE)),
      recibo = sprintf("%08d", seq_len(n) + r * 100000L),
      descripcion_raw = ifelse(m$tipo == "spei_in", paste(if (c_$.us) "WIRE TRANSFER IN" else "SPEI RECIBIDO", toupper(m$parte)),
                        ifelse(m$tipo == "spei_out", paste(if (c_$.us) "WIRE TRANSFER OUT" else "SPEI ENVIADO", toupper(m$parte)), toupper(m$parte))),
      tipo = m$tipo, parte = m$parte, rfc = NA_character_, referencia = sprintf("%07d", sample.int(9999999L, n, TRUE)),
      clave_rastreo = ifelse(m$tipo %in% c("spei_in", "spei_out") & !c_$.us, sprintf("DEMO%016d", seq_len(n) + r * 1e6), NA_character_),
      concepto = ifelse(m$tipo == "nomina", "PAGO DE NOMINA", ifelse(m$tipo == "spei_in", "PAGO FACTURA", "PAGO")),
      cargo = m$cargo, abono = m$abono, saldo_banco = sb, conciliado = m$fecha < hoy - 20,
      doc_vinculado = NA_character_, agenda_id = NA_character_,
      importado_at = as.POSIXct(m$fecha + 1, tz = "UTC") + 9 * 3600, fuente = "txt", eliminado = FALSE,
      eliminado_por = NA_character_, eliminado_at = as.POSIXct(NA), notas = NA_character_,
      stringsAsFactors = FALSE)
  }
  list(ctas_bancos = ctas_bancos, ctas_cuentas = ctas_cuentas,
       bancos_cuentas = cuentas[, setdiff(names(cuentas), c(".extra", ".us")), drop = FALSE],
       movimientos = do.call(rbind, movs))
}

# The liabilities, as the wizard's drafts (pasivos_wizard_draft_to_liability()
# builds the rows, as the app does). Fixed rates only: the demo does not
# depend on a market rate being loaded.
dc_pasivos_borradores <- function(hoy) {
  hoy <- as.Date(hoy)
  fin <- function(nombre, empresa, parte, principal, tasa, plazo, inicio, dia = 5L, mon = "MXN", met = "francesa")
    list(categoria = "financiero", flavor = "credito_simple", nombre = nombre, empresa = empresa, parte = parte,
         moneda_pago = mon, principal_original = principal, tasa_tipo = "fija", tasa_actual = tasa, tasa_spread = 0,
         plazo_meses = plazo, frecuencia_pago = "mensual", dia_pago = dia, fecha_inicio = inicio,
         metodo_amortizacion = met, periodo_gracia = 0L, referencia_default = "", documento_template = "",
         cotizado_en = "")
  reg <- function(nombre, empresa, parte, monto, dia, inicio, mon = "MXN")
    list(categoria = "regular", nombre = nombre, empresa = empresa, parte = parte, moneda_pago = mon,
         recurrence_type = "monthly_day", recurrence_params = list(day = dia), fecha_inicio = inicio,
         amount_default = monto)
  list(
    fin("Crédito simple flotilla", "CTR", "Banco Demo", 18e6, 13.2, 48L, hoy - 420),
    fin("Crédito revolvente capital de trabajo", "CLG", "Banco Demo", 12e6, 12.4, 24L, hoy - 200, dia = 15L),
    fin("Arrendamiento montacargas", "CAL", "Arrendadora Demo", 4.2e6, 14.8, 36L, hoy - 300, dia = 10L),
    fin("Crédito equipo de cómputo", "CSC", "Banco Demo", 1.5e6, 15.5, 18L, hoy - 150, dia = 20L, met = "alemana"),
    fin("Crédito comercio exterior USD", "CCE", "Banco Demo", 6e5, 8.9, 24L, hoy - 240, mon = "USD"),
    reg("Renta bodega Querétaro", "CAL", "Inmobiliaria Demo", 385000, 1L, hoy - 700),
    reg("Renta oficinas corporativas", "CSC", "Inmobiliaria Demo", 142000, 1L, hoy - 900),
    reg("Póliza de seguro de flotilla", "CTR", "Aseguradora Demo", 96500, 25L, hoy - 365),
    reg("Licencias de software", "CSC", "Software Demo", 2350, 12L, hoy - 500, mon = "USD"),
    reg("Mantenimiento de montacargas", "CAL", "Servicios Demo", 48700, 20L, hoy - 260))
}

dc_cliente <- function(hoy, seed = 1L) {
  emp <- dc_empresas()
  cp <- dc_contrapartes(seed)
  fact <- dc_facturas(emp, cp, hoy, seed)
  list(empresas = emp, contrapartes = cp, facturas = fact, proveedores = dc_proveedores(cp, hoy),
       bancos = dc_bancos(emp, fact, hoy, seed), pasivos = dc_pasivos_borradores(hoy))
}
