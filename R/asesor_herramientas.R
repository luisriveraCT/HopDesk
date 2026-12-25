# =============================================================================
# R/asesor_herramientas.R -- the advisor's tools (ASESOR_IA_paso0 §1-§3,
# ASESOR_IA_paso1 §2 and §5.3)
#
# Seven fixed tools, one per starting question. Each reads what this session
# already holds (the same reactives and filters as its screen) through `ctx`
# and returns a SMALL summary: totals per currency and the ten largest. Only
# codes (C/R/P), company initials, currencies, dates, rounded amounts and
# counts go in a summary -- each tool has its allowed fields, and a test fails
# on any other. Names, RFC, accounts, folios, descriptions and notes never.
#
# A tool is offered to the model only when its tab is visible to this user
# (menu_visible(), the same function that draws the menu) and, with a
# ledger, when the tier sees that ledger (nivel_ve_libro()). It is checked
# again when it runs.
#
# `ctx` (built by asesor_contexto() in R/asesor_module.R):
#   hoy, base, tier       the user's day, the client's base currency, the
#                         effective tier
#   filas(libro)          the ledger's rows as the Calendar counts them
#                         (panorama_filas_vigentes()); NULL = not readable
#   agenda()              pagar_hoy rows; provisiones(), pasivos()
#   saldos()              .tm_bank_balances(): list(ini = list(moneda = n))
#   cmap()                shared$company_map() (initials -> name)
# A source that returns NULL or fails is "no_disponible", never 0.
# =============================================================================

ASESOR_HERRAMIENTAS <- data.frame(
  id      = c("pagos_semana", "hoy", "saldos_bancos", "pasivos_proximos", "cartera_vencida",
              "cuentas_por_pagar", "flujo_semanas"),
  pestana = c("CAL", "PAN", "BNC", "PSV", "VEN", "VEN", "FC"),
  libro   = c("AP", NA, NA, NA, "AR", "AP", NA),
  stringsAsFactors = FALSE)

ASESOR_TOP_N <- 10L
ASESOR_PASIVOS_N <- 20L
ASESOR_FLUJO_SEMANAS <- 6L
ASESOR_DIAS_PASIVOS <- c(7L, 15L, 30L, 60L, 90L)

# Fields a summary may carry, at any depth (§5.3). Anything else fails the
# guardian test.
ASESOR_CAMPOS_PERMITIDOS <- c(
  "herramienta", "estado", "motivo", "moneda", "total", "n", "monto", "fecha", "desde", "hasta", "dias",
  "contraparte", "rfc", "empresa", "pasivo", "saldo", "totales", "mayores", "atrasados", "en_agenda",
  "secciones", "agenda_pagos", "agenda_vencidos", "agenda_anticipados", "por_cobrar_hoy", "cobros_atrasados",
  "por_pagar_hoy", "pagos_atrasados", "cuentas", "proximos", "primera_fecha", "escalera", "vencido",
  "vencido_1_30", "vencido_31_60", "vencido_61_90", "vencido_mas_90", "por_vencer", "semanas", "semana",
  "cobros", "pagos", "neto", "libro", "filtro")

.asesor_pestanas <- function() get0("HD_PESTANAS_FINANCIERAS", envir = globalenv(),
                                    ifnotfound = unique(ASESOR_HERRAMIENTAS$pestana))

# The tools `u` (usuario_sesion()) may be offered, in the registry's order.
asesor_herramientas_ofrecidas <- function(u) {
  vis <- tryCatch(menu_visible(u, .asesor_pestanas()), error = function(e) NULL)
  if (is.null(vis)) return(character())
  ok <- vapply(seq_len(nrow(ASESOR_HERRAMIENTAS)), function(i) {
    p <- ASESOR_HERRAMIENTAS$pestana[i]; l <- ASESOR_HERRAMIENTAS$libro[i]
    isTRUE(vis[p]) && (is.na(l) || isTRUE(nivel_ve_libro(u$tier, l)))
  }, logical(1))
  ASESOR_HERRAMIENTAS$id[ok]
}

asesor_herramienta_pestana <- function(id) ASESOR_HERRAMIENTAS$pestana[match(id, ASESOR_HERRAMIENTAS$id)]

# ── The definitions the API receives (strict: additionalProperties false,
#    every property required; no numeric or string constraints, which strict
#    tool use does not take: they are validated here) ─────────────────────────

.asesor_esquema <- function(props = list()) {
  list(type = "object", properties = if (length(props)) props else stats::setNames(list(), character()),
       required = I(names(props) %||% character()), additionalProperties = FALSE)
}
.asesor_prop_contraparte <- list(type = "string",
  description = "Codigo de una contraparte (C0001) o de su RFC (R0001) para ver solo esa; cadena vacia para todas.")

asesor_definiciones <- function(ids) {
  d <- list(
    pagos_semana = list(
      description = paste("Pagos a proveedores de esta semana (de hoy al domingo): totales por moneda, los 10 mayores",
                          "y lo atrasado, mas lo que esta en la Agenda para pagar. Usala para preguntas sobre que hay",
                          "que pagar esta semana."),
      input_schema = .asesor_esquema()),
    hoy = list(
      description = paste("Lo de hoy, como las tarjetas de Panorama: lo programado para pagar en la Agenda (con lo",
                          "vencido y lo anticipado), lo que vence hoy por cobrar y por pagar, y lo atrasado sin fecha",
                          "nueva. Usala para preguntas sobre que se cobra, que se paga o que quedo atrasado hoy."),
      input_schema = .asesor_esquema()),
    saldos_bancos = list(
      description = paste("Saldo en bancos por empresa y moneda (saldo inicial mas abonos menos cargos), sin sumar",
                          "monedas. Usala para preguntas sobre cuanto dinero hay en bancos."),
      input_schema = .asesor_esquema()),
    pasivos_proximos = list(
      description = paste("Pasivos (creditos, arrendamientos, tarjetas, pagos recurrentes) que vencen en los",
                          "proximos dias: totales por moneda y la lista por fecha. Usala para preguntas sobre pasivos",
                          "o deuda por pagar."),
      input_schema = .asesor_esquema(list(dias = list(type = "integer", enum = I(ASESOR_DIAS_PASIVOS),
        description = "Plazo en dias desde hoy; usa 30 si no te piden otro.")))),
    cartera_vencida = list(
      description = paste("Cartera de clientes (cuentas por cobrar): vencido por antiguedad (1-30, 31-60, 61-90,",
                          "mas de 90 dias), por vencer y total, por moneda, y los 10 clientes con mas vencido.",
                          "Usala para preguntas sobre cartera vencida o sobre lo que debe un cliente."),
      input_schema = .asesor_esquema(list(contraparte = .asesor_prop_contraparte))),
    cuentas_por_pagar = list(
      description = paste("Cuentas por pagar a proveedores: vencido por antiguedad, por vencer y total, por moneda,",
                          "y los 10 proveedores con mas vencido. Usala para preguntas sobre a quien se le debe y",
                          "desde cuando."),
      input_schema = .asesor_esquema(list(contraparte = .asesor_prop_contraparte))),
    flujo_semanas = list(
      description = paste("Flujo de las proximas 6 semanas por moneda: cobros, pagos y neto por semana (lunes a",
                          "domingo), mas lo atrasado. Usala para preguntas sobre como viene el flujo."),
      input_schema = .asesor_esquema()))
  lapply(ids, function(id) c(list(name = id), d[[id]], list(strict = TRUE)))
}

# Validates a tool call's input against its schema; NULL when it is fine,
# else the reason.
asesor_validar_entrada <- function(id, entrada) {
  if (!is.list(entrada)) return("entrada")
  esperadas <- names(asesor_definiciones(id)[[1]]$input_schema$properties)
  if (!setequal(names(entrada) %||% character(), esperadas)) return("campos")
  if (identical(id, "pasivos_proximos")) {
    d <- entrada$dias
    if (!is.numeric(d) || length(d) != 1L || !d %in% ASESOR_DIAS_PASIVOS) return("dias")
  }
  if (id %in% c("cartera_vencida", "cuentas_por_pagar")) {
    c <- entrada$contraparte
    if (!is.character(c) || length(c) != 1L || is.na(c)) return("contraparte")
    if (nzchar(c) && !grepl("^[CR][0-9]{4}$", c)) return("contraparte")
  }
  NULL
}

# ── Pieces ───────────────────────────────────────────────────────────────────

.ase_num <- function(x) { v <- suppressWarnings(as.numeric(x)); v[is.na(v)] <- 0; v }
.ase_redondo <- function(x) round(.ase_num(x))
.ase_no_disponible <- function(id, motivo = "no_disponible") list(herramienta = id, estado = "no_disponible", motivo = motivo)

# Totals per currency (base first), rounded to the unit.
.ase_totales <- function(moneda, monto, base) {
  t <- .pan_por_moneda(moneda, monto, base)
  if (!nrow(t)) return(list())
  lapply(seq_len(nrow(t)), function(i) list(moneda = t$moneda[i], total = round(t$total[i]), n = t$n[i]))
}

# A source of ctx, NULL when it fails or is not there.
.ase_leer <- function(f, ...) tryCatch(if (is.function(f)) f(...) else NULL, error = function(e) NULL)

# The initials of an Empresa value (initials or a company's name), else NA.
.ase_iniciales <- function(emp, cmap) {
  emp <- trimws(as.character(emp))
  out <- rep(NA_character_, length(emp))
  if (!length(cmap)) return(out)
  out[emp %in% names(cmap)] <- emp[emp %in% names(cmap)]
  k <- is.na(out) & emp %in% unname(cmap)
  out[k] <- names(cmap)[match(emp[k], unname(cmap))]
  out
}

# The RFC of each row (column RFC when the ledger carries it).
.ase_rfc <- function(df) if ("RFC" %in% names(df)) toupper(trimws(as.character(df$RFC))) else rep(NA_character_, nrow(df))

# A ledger's open rows with the amount the screens use (abs Saldo vencido).
.ase_filas <- function(ctx, libro) {
  df <- .ase_leer(ctx$filas, libro)
  if (is.null(df) || !is.data.frame(df)) return(NULL)
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  if (!nrow(df)) return(df)
  df$Ledger <- libro
  df$Importe <- abs(.ase_num(if ("Saldo vencido" %in% names(df)) df[["Saldo vencido"]] else df$Importe))
  df$FechaEff <- as.Date(df$FechaEff)
  df
}

# ── The seven tools ──────────────────────────────────────────────────────────

.ase_pagos_semana <- function(ctx, tabla, entrada) {
  id <- "pagos_semana"
  df <- .ase_filas(ctx, "AP")
  if (is.null(df)) return(.ase_no_disponible(id))
  hoy <- ctx$hoy; domingo <- hoy + (7L - as.integer(format(hoy, "%u")))
  cmap <- .ase_leer(ctx$cmap) %||% character()
  semana <- df[!is.na(df$FechaEff) & df$FechaEff >= hoy & df$FechaEff <= domingo, , drop = FALSE]
  atras  <- df[!is.na(df$FechaEff) & df$FechaEff < hoy, , drop = FALSE]
  top <- semana[order(-semana$Importe), , drop = FALSE][seq_len(min(ASESOR_TOP_N, nrow(semana))), , drop = FALSE]
  rfc <- .ase_rfc(top)
  mayores <- lapply(seq_len(nrow(top)), function(i) list(
    contraparte = asesor_codigo(tabla, "C", top$Parte[i]), rfc = asesor_codigo(tabla, "R", rfc[i]),
    empresa = .ase_iniciales(top$Empresa[i] %||% NA, cmap), moneda = toupper(trimws(top$Moneda[i])),
    monto = .ase_redondo(top$Importe[i]), fecha = format(top$FechaEff[i])))
  ag <- agenda_pendientes(.ase_leer(ctx$agenda), "AP")
  list(herramienta = id, desde = format(hoy), hasta = format(domingo),
       totales = .ase_totales(semana$Moneda, semana$Importe, ctx$base), mayores = mayores,
       atrasados = .ase_totales(atras$Moneda, atras$Importe, ctx$base),
       en_agenda = if (is.null(ag)) list(estado = "no_disponible") else .ase_totales(ag$Moneda, .ase_num(ag$Importe), ctx$base))
}

.ase_hoy <- function(ctx, tabla, entrada) {
  id <- "hoy"; hoy <- ctx$hoy; base <- ctx$base
  tot <- function(t) if (is.null(t) || !nrow(t)) list() else
    lapply(seq_len(nrow(t)), function(i) list(moneda = t$moneda[i], total = round(t$total[i]), n = t$n[i]))
  nd <- list(estado = "no_disponible")
  ph <- .ase_leer(ctx$agenda)
  s <- list()
  if (is.null(ph)) { s$agenda_pagos <- nd } else {
    s$agenda_pagos <- tot(panorama_pagos_hoy(ph, hoy, base = base))
    d <- panorama_pagos_desglose(ph, hoy, base = base)
    s$agenda_vencidos <- tot(d$vencidos); s$agenda_anticipados <- tot(d$anticipados)
  }
  if (isTRUE(nivel_ve_libro(ctx$tier, "AR"))) {
    ar <- .ase_leer(ctx$filas, "AR")
    if (is.null(ar)) s$por_cobrar_hoy <- s$cobros_atrasados <- nd
    else { s$por_cobrar_hoy <- tot(panorama_cobros_hoy(ar, hoy, base = base))
           s$cobros_atrasados <- tot(panorama_cobros_atrasados(ar, hoy, base = base)) }
  }
  if (isTRUE(nivel_ve_libro(ctx$tier, "AP"))) {
    ap <- .ase_leer(ctx$filas, "AP")
    if (is.null(ap)) s$por_pagar_hoy <- s$pagos_atrasados <- nd
    else { s$por_pagar_hoy <- tot(panorama_cobros_hoy(ap, hoy, base = base))
           s$pagos_atrasados <- tot(panorama_cobros_atrasados(ap, hoy, base = base)) }
  }
  list(herramienta = id, fecha = format(hoy), secciones = s)
}

.ase_saldos_bancos <- function(ctx, tabla, entrada) {
  id <- "saldos_bancos"
  s <- .ase_leer(ctx$saldos)
  if (is.null(s) || !is.list(s)) return(.ase_no_disponible(id))
  cuentas <- list()
  for (ini in sort(names(s))) for (mo in names(s[[ini]])) {
    v <- s[[ini]][[mo]]
    if (is.null(v) || is.na(v)) next
    cuentas[[length(cuentas) + 1L]] <- list(empresa = ini, moneda = mo, saldo = round(v))
  }
  mon <- vapply(cuentas, `[[`, "", "moneda"); sal <- vapply(cuentas, `[[`, 0, "saldo")
  list(herramienta = id, cuentas = cuentas, totales = .ase_totales(mon, sal, ctx$base))
}

.ase_pasivos_proximos <- function(ctx, tabla, entrada) {
  id <- "pasivos_proximos"
  dias <- as.integer(entrada$dias %||% 30L)
  provs <- .ase_leer(ctx$provisiones)
  if (is.null(provs) || !is.data.frame(provs)) return(.ase_no_disponible(id))
  liabs <- .ase_leer(ctx$pasivos)
  cmap <- .ase_leer(ctx$cmap) %||% character()
  hoy <- ctx$hoy
  vacio <- list(herramienta = id, dias = dias, totales = list(), proximos = list())
  if (!nrow(provs)) return(vacio)
  fecha <- as.Date(provs$fecha_efectiva_override %||% rep(NA, nrow(provs)))
  fecha[is.na(fecha)] <- as.Date(provs$fecha_efectiva[is.na(fecha)])
  monto <- suppressWarnings(as.numeric(provs$amount_pago_override %||% rep(NA, nrow(provs))))
  monto[is.na(monto)] <- .ase_num(provs$amount_pago[is.na(monto)])
  k <- provs$estado %in% "provisional" & !is.na(fecha) & fecha >= hoy & fecha <= hoy + dias
  if (!any(k)) return(vacio)
  p <- provs[k, , drop = FALSE]; f <- fecha[k]; m <- monto[k]
  o <- order(f, -m); o <- o[seq_len(min(ASESOR_PASIVOS_N, length(o)))]
  nombre_de <- function(lid) {
    if (is.null(liabs) || !nrow(liabs) || is.na(lid)) return(NA_character_)
    n <- liabs$nombre[match(lid, liabs$id)]
    if (length(n) && !is.na(n) && nzchar(trimws(n))) n else NA_character_
  }
  proximos <- lapply(o, function(i) {
    lid <- p$liability_id[i]
    clave <- if (!is.na(lid) && nzchar(lid)) lid else paste0("prov:", p$id[i])
    list(pasivo = asesor_codigo(tabla, "P", clave, ver = nombre_de(lid) %|NA|% tr("comun.asesor.pasivo_sin_nombre")),
         contraparte = asesor_codigo(tabla, "C", p$parte[i]),
         empresa = .ase_iniciales(p$empresa[i], cmap), moneda = toupper(trimws(p$moneda_pago[i])),
         monto = round(m[i]), fecha = format(f[i]))
  })
  list(herramienta = id, dias = dias, primera_fecha = format(min(f)),
       totales = .ase_totales(p$moneda_pago, m, ctx$base), proximos = proximos)
}

`%|NA|%` <- function(a, b) if (is.null(a) || !length(a) || is.na(a[1])) b else a

# Cartera / cuentas por pagar: the ladder of Vencidos (escalera_tabla()).
.ase_escalera <- function(ctx, tabla, entrada, libro, id) {
  df <- .ase_filas(ctx, libro)
  if (is.null(df)) return(.ase_no_disponible(id))
  filtro <- entrada$contraparte %||% ""
  if (nzchar(filtro)) {
    real <- asesor_valor(tabla, filtro, "orig")
    if (is.null(real)) return(list(herramienta = id, estado = "error", motivo = "codigo_desconocido"))
    keep <- if (startsWith(filtro, "R")) .ase_rfc(df) %in% toupper(real)
            else asesor_llave_nombre(df$Parte) %in% asesor_llave_nombre(real)
    df <- df[keep, , drop = FALSE]
  }
  base <- list(herramienta = id, libro = libro, filtro = if (nzchar(filtro)) filtro else NULL)
  if (!nrow(df)) return(c(base, list(escalera = list(), mayores = list())))
  esc <- escalera_tabla(df, ctx$hoy, libro)$datos
  esc <- esc[esc$.resumen %in% "", , drop = FALSE]
  vcol <- intersect(ESCALERA_VENCIDO$clave, names(esc))
  venc <- if (length(vcol)) rowSums(as.matrix(esc[, vcol, drop = FALSE]), na.rm = TRUE) else rep(0, nrow(esc))
  esc$.venc <- venc
  col <- function(k) if (k %in% names(esc)) .ase_num(esc[[k]]) else rep(0, nrow(esc))
  escalera <- lapply(sort(unique(esc$Moneda)), function(mo) {
    k <- esc$Moneda == mo
    list(moneda = mo, vencido_1_30 = round(sum(col("v1")[k])), vencido_31_60 = round(sum(col("v2")[k])),
         vencido_61_90 = round(sum(col("v3")[k])), vencido_mas_90 = round(sum(col("v4")[k])),
         vencido = round(sum(venc[k])), por_vencer = round(sum(esc$Total[k]) - sum(venc[k])),
         total = round(sum(esc$Total[k])), n = sum(df$Moneda == mo, na.rm = TRUE))
  })
  rfc_parte <- tapply(.ase_rfc(df), df$Parte, function(x) { x <- x[!is.na(x) & nzchar(x)]; if (length(x)) x[1] else NA_character_ })
  o <- order(-esc$.venc, -esc$Total); o <- o[seq_len(min(ASESOR_TOP_N, length(o)))]
  mayores <- lapply(o, function(i) {
    parte <- esc$Contraparte[i]
    list(contraparte = asesor_codigo(tabla, "C", parte),
         rfc = asesor_codigo(tabla, "R", if (parte %in% names(rfc_parte)) rfc_parte[[parte]] else NA_character_),
         moneda = esc$Moneda[i], vencido = round(esc$.venc[i]), por_vencer = round(esc$Total[i] - esc$.venc[i]),
         total = round(esc$Total[i]))
  })
  c(base, list(escalera = escalera, mayores = mayores))
}

.ase_flujo_semanas <- function(ctx, tabla, entrada) {
  id <- "flujo_semanas"; hoy <- ctx$hoy
  libros <- Filter(function(l) isTRUE(nivel_ve_libro(ctx$tier, l)), c("AR", "AP"))
  filas <- lapply(stats::setNames(libros, libros), function(l) .ase_filas(ctx, l))
  if (any(vapply(filas, is.null, logical(1)))) return(.ase_no_disponible(id))
  domingo <- hoy + (7L - as.integer(format(hoy, "%u")))
  hasta <- domingo + 7L * (seq_len(ASESOR_FLUJO_SEMANAS) - 1L)
  desde <- c(hoy, hasta[-ASESOR_FLUJO_SEMANAS] + 1L)
  todas <- do.call(rbind, c(list(data.frame(Ledger = character(), Moneda = character(), Importe = numeric(),
                                            FechaEff = as.Date(character()), stringsAsFactors = FALSE)),
                            lapply(filas, function(d) if (nrow(d)) d[, c("Ledger", "Moneda", "Importe", "FechaEff")] else NULL)))
  monedas <- if (nrow(todas)) .pan_por_moneda(todas$Moneda, todas$Importe, ctx$base)$moneda else character()
  mo_txt <- as.character(todas$Moneda)
  todas$Moneda <- toupper(trimws(ifelse(is.na(mo_txt) | !nzchar(trimws(mo_txt)), ctx$base, mo_txt)))
  suma <- function(l, mo, k) round(sum(todas$Importe[todas$Ledger == l & todas$Moneda == mo & k], na.rm = TRUE))
  semanas <- lapply(seq_len(ASESOR_FLUJO_SEMANAS), function(j) {
    k <- !is.na(todas$FechaEff) & todas$FechaEff >= desde[j] & todas$FechaEff <= hasta[j]
    list(semana = j, desde = format(desde[j]), hasta = format(hasta[j]),
         totales = lapply(monedas, function(mo) {
           cb <- if ("AR" %in% libros) suma("AR", mo, k) else NULL
           pg <- if ("AP" %in% libros) suma("AP", mo, k) else NULL
           list(moneda = mo, cobros = cb, pagos = pg, neto = if (length(libros) == 2L) cb - pg else NULL)
         }))
  })
  k_at <- !is.na(todas$FechaEff) & todas$FechaEff < hoy
  atrasados <- lapply(monedas, function(mo) list(
    moneda = mo, cobros = if ("AR" %in% libros) suma("AR", mo, k_at) else NULL,
    pagos = if ("AP" %in% libros) suma("AP", mo, k_at) else NULL))
  list(herramienta = id, semanas = semanas, atrasados = atrasados)
}

ASESOR_FUNCIONES <- list(
  pagos_semana      = .ase_pagos_semana,
  hoy               = .ase_hoy,
  saldos_bancos     = .ase_saldos_bancos,
  pasivos_proximos  = .ase_pasivos_proximos,
  cartera_vencida   = function(ctx, tabla, entrada) .ase_escalera(ctx, tabla, entrada, "AR", "cartera_vencida"),
  cuentas_por_pagar = function(ctx, tabla, entrada) .ase_escalera(ctx, tabla, entrada, "AP", "cuentas_por_pagar"),
  flujo_semanas     = .ase_flujo_semanas)

# Runs one tool call. `ofrecidas`: the tools offered when the conversation
# opened; `u`: the user NOW (the permission is checked again). Returns
# list(ok, contenido): contenido is the JSON text that goes back as the
# tool_result (is_error when !ok).
asesor_correr_herramienta <- function(id, entrada, ofrecidas, u, ctx, tabla) {
  err <- function(m) list(ok = FALSE, contenido = as.character(jsonlite::toJSON(list(estado = "error", motivo = m), auto_unbox = TRUE)))
  if (!is.character(id) || length(id) != 1L || !id %in% ofrecidas || !id %in% names(ASESOR_FUNCIONES))
    return(err("herramienta_no_disponible"))
  if (!id %in% asesor_herramientas_ofrecidas(u)) return(err("herramienta_no_disponible"))
  m <- asesor_validar_entrada(id, entrada)
  if (!is.null(m)) return(err(paste0("entrada_invalida:", m)))
  r <- tryCatch(ASESOR_FUNCIONES[[id]](ctx, tabla, entrada), error = function(e) {
    message("[asesor] herramienta ", id, " fallo: ", conditionMessage(e))
    .ase_no_disponible(id, "error_interno")
  })
  if (identical(r$estado, "error")) return(err(r$motivo %||% "error"))
  list(ok = TRUE, contenido = as.character(jsonlite::toJSON(r, auto_unbox = TRUE, null = "null", na = "null", digits = NA)))
}

# Every field name of a summary, at any depth (for the guardian test).
asesor_campos <- function(x) {
  if (!is.list(x)) return(character())
  unique(c(names(x)[nzchar(names(x) %||% "")], unlist(lapply(x, asesor_campos))))
}
