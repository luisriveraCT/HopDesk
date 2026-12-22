# hd_table engine, R side (no browser): pieces, columns, row payload.
# Run from the repo root: Rscript tests/test_hd_table_r.R
suppressPackageStartupMessages(library(testthat))
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L || (length(x) == 1L && is.na(x))) y else x
}
source("R/i18n.R")
source("R/hd_registro.R")
source("R/hd_piezas.R")
source("R/monedas.R"); source("R/hd_columnas.R")
source("R/hd_table.R")

# ── Pieces ──────────────────────────────────────────────────────────────────
test_that("every registered table resolves to valid pieces: siempre - quitar + agregar", {
  for (tabla in names(hd_registro)) {
    def <- hd_registro[[tabla]]
    cl  <- hd_clases[[def$clase]]
    p   <- hd_piezas_de(tabla)
    expect_true(all(p %in% HD_PIEZAS_VALIDAS), info = tabla)
    expect_setequal(p, union(setdiff(cl$siempre, def$quitar), def$agregar))
    expect_false(any(def$quitar %in% p), info = tabla)
    expect_false(anyDuplicated(p) > 0, info = tabla)
  }
})

test_that("a caller can turn on optional pieces of the class", {
  expect_true("densidad" %in% hd_piezas_de("vencidos", "densidad"))
  expect_true("casillas" %in% hd_piezas_de("vencidos", c("densidad", "casillas")))
  # already on: allowed, no duplicate
  expect_identical(hd_piezas_de("vencidos", "buscar"), hd_piezas_de("vencidos"))
})

test_that("unknown tables and pieces stop with a clear message", {
  expect_error(hd_piezas_de("no_existe"), "unknown table 'no_existe'")
  expect_error(hd_piezas_de("vencidos", "volar"), "unknown piece\\(s\\): volar")
  # multilinea exists but class A neither has it nor may turn it on
  expect_error(hd_piezas_de("vencidos", "multilinea"),
               "class A.*multilinea are not optional")
})

test_that("a piece the table removes can't be turned back on by the caller", {
  quitan <- Filter(function(d) length(d$quitar) > 0, hd_registro)
  skip_if(!length(quitan), "no table removes pieces")
  tabla <- names(quitan)[1]
  pieza <- quitan[[1]]$quitar[1]
  expect_false(pieza %in% hd_piezas_de(tabla))
  expect_error(hd_piezas_de(tabla, pieza), "not optional")
})

test_that("pieces not built yet are dropped with one message per table", {
  # Class C still has pieces for later (carga_bloques, multilinea); class F's
  # were the last ones before (semaforo, columna_fija), built in T17a/T17b.
  p <- hd_piezas_de("libro_banco")
  expect_message(m <- hd_piezas_motor("libro_banco", p), "not built yet")
  expect_true(all(m %in% HD_PIEZAS_MOTOR))
  expect_silent(hd_piezas_motor("libro_banco", p))
  expect_silent(hd_piezas_motor("pasivos_tabla", hd_piezas_de("pasivos_tabla")))
  # Since T03c every piece Vencidos uses is built.
  expect_silent(hd_piezas_motor("vencidos", hd_piezas_de("vencidos")))
})

test_that("core rules exist and aren't pieces", {
  expect_true(length(HD_REGLAS_NUCLEO) >= 5)
  expect_false(any(names(HD_REGLAS_NUCLEO) %in% HD_PIEZAS_VALIDAS))
})

test_that("counter noun: class default, per-table exception, key exists", {
  expect_identical(hd_contador_clave("vencidos"), "tablas.contador.facturas")
  expect_identical(hd_contador_clave("libro_banco"), "tablas.contador.movimientos")
  expect_identical(hd_contador_clave("proveedores"), "tablas.contador.registros")
  for (tabla in names(hd_registro))
    expect_false(identical(tr_n(hd_contador_clave(tabla), 2), paste0(hd_contador_clave(tabla), ".otros")),
                 info = tabla)
})

# ── Columns: the three values of every cell ─────────────────────────────────
test_that("col_dinero: shown in Spanish money format, sorted by number, copied raw", {
  v <- col_dinero("Importe")$valores(c(1234.5, -0.5, 1000, NA, 1e6))
  expect_identical(v$mostrar, c("1,234.50", "−0.50", "1,000.00", "", "1,000,000.00"))
  expect_identical(v$orden, c(1234.5, -0.5, 1000, NA, 1e6))
  expect_identical(v$copiar, c("1234.5", "-0.5", "1000", "", "1000000"))
})

test_that("col_dinero: near-zero amounts never show or copy a minus sign", {
  v <- col_dinero("Importe")$valores(c(-0.001, 0.004, -0.005, -0.006))
  expect_identical(v$mostrar[1:2], c("0.00", "0.00"))
  expect_identical(v$copiar[1:2], c("0", "0"))
  expect_false(any(v$mostrar %in% c("−0.00", "-0")) || any(v$copiar %in% c("-0", "-0.00")))
  expect_identical(v$mostrar[4], "−0.01")
})

test_that("col_fecha: a POSIXct keeps its own time zone's date", {
  x <- as.POSIXct("2026-10-29 20:00", tz = "America/Mexico_City")
  v <- col_fecha("f")$valores(x)
  expect_identical(v$copiar, "2026-10-29")
  expect_identical(v$mostrar, "29 oct 2026")
  y <- as.POSIXct("2026-10-30 01:30", tz = "UTC")
  expect_identical(col_fecha("f")$valores(y)$copiar, "2026-10-30")
})

test_that("col_fecha: Date, POSIXct and ISO text; shown short, sorted and copied ISO", {
  v <- col_fecha("Vence")$valores(as.Date(c("2026-10-29", NA, "2026-01-05")))
  expect_identical(v$mostrar, c("29 oct 2026", "", "5 ene 2026"))
  expect_identical(v$orden, c("2026-10-29", NA, "2026-01-05"))
  expect_identical(v$copiar, c("2026-10-29", "", "2026-01-05"))
  expect_identical(col_fecha("f")$valores("2026-12-01")$mostrar, "1 dic 2026")
  expect_identical(col_fecha("f")$valores(as.POSIXct("2026-03-02 15:00", tz = "UTC"))$copiar, "2026-03-02")
  expect_identical(col_fecha("f")$valores("no es fecha")$mostrar, "")
})

test_that("col_fecha follows the language's date template", {
  old <- options(hopdesk.idioma = "en"); on.exit(options(old))
  expect_identical(col_fecha("f")$valores(as.Date("2026-10-29"))$mostrar, "Oct 29, 2026")
})

test_that("col_texto keeps text literal (escaping happens when painting) and sorts accent-free", {
  evil <- '<b>Renta</b> & "Bodega"'
  v <- col_texto("Parte")$valores(c(evil, "Árbol", NA))
  expect_identical(v$mostrar, c(evil, "Árbol", ""))
  expect_identical(v$copiar,  c(evil, "Árbol", ""))
  expect_identical(v$orden[2], "arbol")
  expect_true(col_texto("x")$recorte)
  expect_false(col_texto("x", recorte = FALSE)$recorte)
})

test_that("col_insignia: label from the map, sorted by the map's order, tone per value", {
  col <- col_insignia("Estado", "Estado", mapa = list(
    pendiente  = list(texto = "Pendiente",  tono = "aviso"),
    confirmada = list(texto = "Confirmada", tono = "exito")))
  v <- col$valores(c("confirmada", "pendiente", "otro"))
  expect_identical(v$mostrar, c("Confirmada", "Pendiente", "otro"))
  expect_identical(v$orden, c(2L, 1L, 3L))
  expect_identical(v$copiar, c("confirmada", "pendiente", "otro"))
  expect_identical(v$tono, c("exito", "aviso", "neutro"))
  expect_error(col_insignia("x", mapa = list("sin nombre")), "named list")
})

test_that("col_empresa and col_etiqueta are typed text columns", {
  expect_identical(col_empresa()$campo, "Empresa")
  expect_identical(col_empresa()$tipo, "empresa")
  # Untagged rows last; text that isn't a known tag sorts after A, B, C.
  v <- col_etiqueta("Etiqueta")$valores(c("Urgente", "", "both"))
  expect_identical(v$orden, c("1urgente", NA, "02"))
})

test_that("tags outside the engine read HD_ETIQUETAS: key, A/B/C, pill, DT background", {
  expect_identical(hd_etiqueta_clave(c("important", "urgent")), "both")
  expect_identical(hd_etiqueta_clave("urgent"), "urgent")
  expect_identical(hd_etiqueta_clave(character(0)), "")
  # tag_label() (R/persistence.R) is these two together.
  e <- new.env(); local({
    ex <- parse("R/persistence.R", keep.source = FALSE)
    for (x in ex) if (is.call(x) && identical(as.character(x[[2]]), "tag_label")) eval(x, e)
  })
  expect_identical(vapply(list("urgent", c("urgent", "important"), "important", character(0)), e$tag_label, ""),
                   c("A", "B", "C", ""))
  p <- as.character(hd_etiqueta_pastilla("urgent"))
  # TEMA 5b: the tags paint with the etq-a/b/c-* commons; under Clásico they
  # are the old #b42318 / #ffe1de / #fff0f0 ... exactly.
  expect_match(p, "color:var(--hd-etq-a-texto);background:var(--hd-etq-a-pastilla);", fixed = TRUE)
  reg <- new.env(); sys.source("R/tema_registro.R", envir = reg)
  expect_identical(vapply(c("etq-a-texto", "etq-a-pastilla", "etq-a-fila", "etq-b-fila", "etq-c-fila"),
                          reg$tema_color, "", tema = "clasico", USE.NAMES = FALSE),
                   c("#B42318", "#FFE1DE", "#FFF0F0", "#FFF3E6", "#FFFBE6"))
  expect_match(p, ">A</span>", fixed = TRUE)
  expect_identical(as.character(hd_etiqueta_pastilla("B")), as.character(hd_etiqueta_pastilla("both")))
  expect_null(hd_etiqueta_pastilla(""))
  dt <- hd_etiquetas_dt()
  expect_identical(dt$etiquetas, c("A", "B", "C", ""))
  expect_identical(dt$fondos, c("var(--hd-etq-a-fila)", "var(--hd-etq-b-fila)", "var(--hd-etq-c-fila)", "transparent"))
})

test_that("titles: dictionary key or plain text", {
  meta <- hd_columnas_meta(list(col_texto("a", "tablas.buscar"), col_texto("b", "Proveedor"),
                                col_texto("c")))
  expect_identical(vapply(meta, `[[`, "", "titulo"), c("Buscar", "Proveedor", "c"))
})

# ── Row payload ─────────────────────────────────────────────────────────────
cols <- list(col_empresa(), col_texto("Parte", "Proveedor"),
             col_dinero("Importe", "Importe"), col_fecha("Vence", "Vence"))
df <- data.frame(
  id = c("a", "b", "c"), Empresa = "NTS",
  Parte = c('<b>Renta</b> & "Bodega"', "Beta", "Gamma"),
  Importe = c(10, 20.5, 30), Vence = as.Date("2026-10-29") + 0:2,
  Moneda = c("MXN", "USD", "MXN"), stringsAsFactors = FALSE)

test_that("ids: missing column, empty or repeated ids stop with a clear message", {
  expect_error(hd_filas(df, cols, id_col = "folio"), "id column 'folio' is not in the data")
  d2 <- df; d2$id[2] <- NA
  expect_error(hd_filas(d2, cols), "1 empty value")
  d3 <- df; d3$id[3] <- "a"
  expect_error(hd_filas(d3, cols), "repeats: a")
  expect_error(hd_filas(df, list(col_texto("NoHay"))), "not in the data: NoHay")
  expect_error(hd_filas(df, list()), "non-empty list")
})

test_that("payload is column by column, with control columns and defaults", {
  f <- hd_filas(df, cols)
  expect_identical(unclass(f$ids), c("a", "b", "c"))
  expect_identical(unclass(f$bloqueada), c(FALSE, FALSE, FALSE))
  expect_identical(unclass(f$moneda), c("MXN", "USD", "MXN"))     # from col_dinero's `moneda`
  expect_true(all(is.na(f$tipo)))
  expect_length(f$celdas, 4)
  expect_identical(unclass(f$celdas[[3]]$mostrar), c("10.00", "20.50", "30.00"))

  d2 <- df; d2$.bloqueada <- c(NA, TRUE, FALSE); d2$.moneda <- "EUR"
  d2$.tipo <- c("cobro", "pago", "otro")
  f2 <- hd_filas(d2, cols)
  expect_identical(unclass(f2$bloqueada), c(FALSE, TRUE, FALSE))
  expect_identical(unclass(f2$moneda), rep("EUR", 3))
  expect_identical(unclass(f2$tipo), c("cobro", "pago", NA))
})

# What the browser receives: Shiny's own serializer (auto_unbox = TRUE).
.json <- function(x) as.character(shiny:::toJSON(x))

test_that("<b> travels to the browser as literal text, never as markup", {
  json <- .json(hd_filas(df, cols))
  back <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  expect_identical(back$celdas[[2]]$mostrar[[1]], '<b>Renta</b> & "Bodega"')
  expect_false(grepl("&lt;", json, fixed = TRUE))   # not pre-escaped: the JS uses textContent
})

test_that("with 1 row every per-row value is still an array in the JSON", {
  back <- jsonlite::fromJSON(.json(hd_filas(df[1, ], cols)), simplifyVector = FALSE)
  for (k in c("ids", "bloqueada", "moneda", "tipo"))
    expect_true(is.list(back[[k]]) && length(back[[k]]) == 1L, info = k)
  for (j in seq_along(back$celdas))
    for (k in c("mostrar", "orden", "copiar"))
      expect_true(is.list(back$celdas[[j]][[k]]) && length(back$celdas[[j]][[k]]) == 1L,
                  info = paste(j, k))
  expect_match(.json(hd_filas(df[1, ], cols)), '"ids":["a"]', fixed = TRUE)
})

test_that("with 0 rows every per-row value is an empty array in the JSON", {
  json <- .json(hd_filas(df[0, ], cols))
  back <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  for (k in c("ids", "bloqueada", "moneda", "tipo"))
    expect_identical(back[[k]], list(), info = k)
  expect_length(back$celdas, 4)
  for (j in seq_along(back$celdas))
    expect_identical(back$celdas[[j]]$mostrar, list(), info = j)
  expect_match(json, '"ids":[]', fixed = TRUE)
})

test_that("5,000 rows build linearly (against 500) and never hang", {
  hacer <- function(n) data.frame(id = sprintf("r%05d", 1:n), Empresa = "NTS", Parte = paste("Proveedor", 1:n),
                                  Importe = round(runif(n, -1e5, 1e6), 2), Vence = Sys.Date() + (1:n %% 90),
                                  Moneda = sample(c("MXN", "USD"), n, TRUE), stringsAsFactors = FALSE)
  chico <- hacer(500); big <- hacer(5000)
  # T114: the RATIO of two sizes measured in the same run, not seconds: on this
  # laptop neither the wall clock nor CPU time is stable (other batteries, and
  # the CPU slowing down when idle: 0.54 s of CPU at 83% load, 1.3 s idle),
  # but both sizes suffer the same, so the ratio cancels it. The small case is
  # repeated until it weighs >= 0.1 s of CPU (never noise), and the ratio is
  # the median of 3 pairs.
  cpu <- function(f, k = 1L) { st <- system.time(for (i in seq_len(k)) f()); (st[["user.self"]] + st[["sys.self"]]) / k }
  razon_de <- function(chico, grande) {
    invisible(chico()); invisible(grande())                        # warm-up
    k <- 1L
    while (cpu(chico, k) * k < 0.1 && k < 256L) k <- k * 2L
    pares <- vapply(1:3, function(i) c(cpu(chico, k), cpu(grande)), numeric(2))
    list(razon = stats::median(pares[2, ] / pares[1, ]), grande = max(pares[2, ]), k = k)
  }
  m <- razon_de(function() hd_filas(chico, cols), function() hd_filas(big, cols))
  cat(sprintf("\n  hd_filas(5,000) contra hd_filas(500): razón %.1f (chico x%d; grande %.3f s de CPU)\n", m$razon, m$k, m$grande))
  # 10x the rows: linear work gives ~10 (measured 8.0-8.7: a fixed cost per call keeps it under 10); a quadratic one
  # ~100. 30 leaves room for noise and still catches that by ~3x.
  expect_lt(m$razon, 30)
  expect_lt(m$grande, 10)                                         # only a guard against something hung
  expect_length(hd_filas(big, cols)$ids, 5000)
})


# ── T03a: arguments, control columns, export ───────────────────────────────
test_that("row actions: catalog order, crear_provision first and as text, unknown names stop", {
  expect_identical(hd_acciones_fila_validar(c("eliminar", "editar", "crear_provision")),
                   c("crear_provision", "editar", "eliminar"))
  expect_identical(names(HD_ACCIONES_FILA)[1], "crear_provision")
  expect_identical(HD_ACCIONES_FILA$crear_provision$estilo, "texto")
  expect_true(all(vapply(HD_ACCIONES_FILA[-1], function(a) identical(a$estilo, "icono"), logical(1))))
  expect_identical(HD_ACCIONES_FILA$provision$icono, "fa:bolt:oro")
  expect_true(HD_ACCIONES_FILA$eliminar$confirmar)
  expect_error(hd_acciones_fila_validar(c("editar", "volar")), "unknown row action\\(s\\): volar")
  expect_error(hd_acciones_fila_validar(character(0)), "character vector")
  expect_identical(hd_acciones_fila_meta("crear_provision")[[1]]$titulo, tr("tablas.accion.crear_provision"))
})

test_that("row actions for the Agenda (T06) and the catalogs (T07): titled, desactivar confirms", {
  nuevas <- c("cambiar_cuenta", "buscar", "inactivar", "reactivar", "erp", "desactivar")
  expect_true(all(nuevas %in% names(HD_ACCIONES_FILA)))
  meta <- hd_acciones_fila_meta(hd_acciones_fila_validar(nuevas))
  expect_true(all(vapply(meta, function(m) nzchar(m$titulo) && !startsWith(m$titulo, "tablas."), logical(1))))
  expect_true(HD_ACCIONES_FILA$desactivar$confirmar && HD_ACCIONES_FILA$desactivar$peligro)
  expect_false(any(vapply(HD_ACCIONES_FILA[c("inactivar", "reactivar", "erp", "cambiar_cuenta", "buscar")],
                          function(a) isTRUE(a$confirmar), logical(1))))   # each opens its own modal
  # catalog order keeps the destructive ones last
  expect_identical(tail(names(HD_ACCIONES_FILA), 2), c("desactivar", "eliminar"))
})

test_that("deshacer confirms (Bancos, T12 P5: one click put a paid item back in the calendar)", {
  expect_true(isTRUE(HD_ACCIONES_FILA$deshacer$confirmar))
  expect_false(isTRUE(HD_ACCIONES_FILA$deshacer$peligro))
  expect_true(hd_acciones_fila_meta("deshacer")[[1]]$confirmar)
})

test_that("row actions for Administración (T28): contactos, desbloquear, reintentar, revocar", {
  nuevas <- c("contactos", "desbloquear", "reintentar", "revocar")
  expect_true(all(nuevas %in% names(HD_ACCIONES_FILA)))
  # Font Awesome, never an emoji (Luis, 2026-12-21; tests/test_sin_emojis.R).
  expect_identical(HD_ACCIONES_FILA$contactos$icono,   "fa:address-card")
  expect_identical(HD_ACCIONES_FILA$desbloquear$icono, "fa:lock-open")
  expect_identical(utf8ToInt(HD_ACCIONES_FILA$reintentar$icono),  0x21bbL)    # ↻
  expect_identical(utf8ToInt(HD_ACCIONES_FILA$revocar$icono),     0x2298L)    # ⊘
  # revocar takes access away: it confirms, like eliminar (Luis, T28 P2);
  # the other three don't
  expect_true(HD_ACCIONES_FILA$revocar$confirmar && HD_ACCIONES_FILA$revocar$peligro)
  expect_false(any(vapply(HD_ACCIONES_FILA[c("contactos", "desbloquear", "reintentar")],
                          function(a) isTRUE(a$confirmar) || isTRUE(a$peligro), logical(1))))
  # titled in both languages, from the dictionary
  for (a in nuevas) {
    clave <- HD_ACCIONES_FILA[[a]]$clave
    expect_identical(clave, paste0("tablas.accion.", a))
    expect_true(nzchar(i18n_dict("es")[[clave]] %||% ""), info = a)
    expect_true(nzchar(i18n_dict("en")[[clave]] %||% ""), info = a)
  }
  # Clientes: ✎ then 📇; the destructive ones stay last
  expect_identical(hd_acciones_fila_validar(c("contactos", "editar")), c("editar", "contactos"))
  expect_identical(tail(names(HD_ACCIONES_FILA), 3), c("revocar", "desactivar", "eliminar"))
})

test_that("sin_confirmar: a row action that asks in the module's own modal skips the bar", {
  meta <- hd_acciones_fila_meta(c("deshacer", "eliminar"))
  conf <- function(m) setNames(vapply(m, `[[`, logical(1), "confirmar"), vapply(m, `[[`, character(1), "accion"))
  expect_identical(conf(hd_acciones_fila_sin_confirmar(meta, "eliminar")), c(deshacer = TRUE, eliminar = FALSE))
  expect_identical(conf(hd_acciones_fila_sin_confirmar(meta, NULL)), c(deshacer = TRUE, eliminar = TRUE))
  expect_error(hd_acciones_fila_sin_confirmar(hd_acciones_fila_meta("deshacer"), "eliminar", "historial_conf"),
               "sin_confirmar` must name row actions")
  # the server sends this meta (acciones_fila) to the browser
  expect_true(any(grepl("acc_fila_meta <- hd_acciones_fila_sin_confirmar(acc_fila_meta, sin_confirmar, tabla)",
                        readLines("R/hd_table.R", warn = FALSE), fixed = TRUE)))
})

test_that("icons in R/hd_table.R are written as escapes, not raw characters", {
  txt <- readLines("R/hd_table.R", encoding = "UTF-8", warn = FALSE)
  lineas <- grep("icono = \"", txt, value = TRUE)
  expect_true(length(lineas) >= 6)
  expect_false(any(vapply(lineas, function(l) any(utf8ToInt(l) > 127L), logical(1))))
})

test_that("fichas: shape validated, field must exist, labels from the col_insignia map", {
  expect_error(hd_fichas_validar(list(orden = "a")), "fichas` must be list")
  expect_error(hd_fichas_validar(list(campo = "x", ordne = "a")), "unknown `fichas` field\\(s\\): ordne")
  expect_error(hd_fichas_validar(list(campo = "x", mostrar = "suma")), "conteo")
  f <- hd_fichas_validar(list(campo = "Estado", orden = c("b", "a")))
  d <- data.frame(id = c("1", "2", "3"), Estado = c("a", "c", NA), Importe = 1:3, stringsAsFactors = FALSE)
  expect_error(hd_fichas_payload(hd_fichas_validar(list(campo = "Nope")), d, list(col_texto("Estado"))),
               "fichas\\$campo 'Nope' is not in the data")
  expect_error(hd_fichas_payload(hd_fichas_validar(list(campo = "Estado", mostrar = "monto")), d,
                                 list(col_texto("Estado"))), "needs a col_dinero")
  cols_f <- list(col_insignia("Estado", mapa = list(a = list(texto = "Alfa"))))
  pl <- hd_fichas_payload(f, d, cols_f)
  expect_identical(vapply(pl$opciones, `[[`, "", "valor"), c("b", "a", "c"))
  expect_identical(vapply(pl$opciones, `[[`, "", "texto"), c("b", "Alfa", "c"))
  expect_identical(unclass(pl$valores), c("a", "c", ""))
  expect_null(pl$inicial)
})

test_that("fichas$inicial (T09): one chip value the table opens on; one not offered is ignored", {
  expect_error(hd_fichas_validar(list(campo = "Estado", inicial = c("a", "b"))), "fichas\\$inicial must be one value")
  expect_error(hd_fichas_validar(list(campo = "Estado", inicial = "")), "fichas\\$inicial must be one value")
  d <- data.frame(id = c("1", "2"), Estado = c("a", "c"), stringsAsFactors = FALSE)
  cols <- list(col_texto("Estado"))
  expect_identical(hd_fichas_payload(hd_fichas_validar(list(campo = "Estado", inicial = "c")), d, cols)$inicial, "c")
  # A value in `orden` with no rows yet is still a chip, so it can open on it.
  expect_identical(hd_fichas_payload(hd_fichas_validar(list(campo = "Estado", orden = "z", inicial = "z")), d, cols)$inicial, "z")
  expect_null(hd_fichas_payload(hd_fichas_validar(list(campo = "Estado", inicial = "nope")), d, cols)$inicial)
})

test_that("bar actions: validated, unique, 'detalle' reserved", {
  ok <- hd_acciones_barra_validar(list(list(accion = "x", texto = "tablas.accion.papelera", confirmar = TRUE)))
  expect_true(ok[[1]]$confirmar)
  expect_false(ok[[1]]$sin_seleccion)
  expect_error(hd_acciones_barra_validar(list(list(texto = "t"))), "needs `accion`")
  expect_error(hd_acciones_barra_validar(list(list(accion = "x"))), "needs `texto`")
  expect_error(hd_acciones_barra_validar(list(list(accion = "x", texto = "t", color = 1))), "unknown field\\(s\\) color")
  expect_error(hd_acciones_barra_validar(list(list(accion = "x", texto = "t"), list(accion = "x", texto = "u"))),
               "repeats 'x'")
  expect_error(hd_acciones_barra_validar(list(list(accion = "detalle", texto = "t"))), "reserved")
  expect_identical(hd_acciones_barra_meta(ok)[[1]]$texto, tr("tablas.accion.papelera"))
})

test_that("bar actions: tono is one of the tags' tones", {
  ok <- hd_acciones_barra_validar(list(list(accion = "x", texto = "t", tono = "rojo")))
  expect_identical(ok[[1]]$tono, "rojo")
  expect_null(hd_acciones_barra_validar(list(list(accion = "x", texto = "t")))[[1]]$tono)
  expect_error(hd_acciones_barra_validar(list(list(accion = "x", texto = "t", tono = "azul"))), "tono must be one of rojo, naranja, amarillo")
})

test_that("bar actions: campo_inicial, a date or a reactive evaluated when data goes out", {
  ok <- hd_acciones_barra_validar(list(list(accion = "m", texto = "t", campo = "fecha", campo_inicial = as.Date("2026-11-02"))))
  expect_identical(hd_acciones_barra_meta(ok)[[1]]$campo_inicial, "2026-11-02")
  dia <- as.Date("2026-11-05")
  r <- hd_acciones_barra_validar(list(list(accion = "m", texto = "t", campo = "fecha", campo_inicial = function() dia + 1)))
  expect_identical(hd_acciones_barra_meta(r)[[1]]$campo_inicial, "2026-11-06")
  dia <- as.Date("2026-12-01")
  expect_identical(hd_acciones_barra_meta(r)[[1]]$campo_inicial, "2026-12-02")
  expect_null(hd_acciones_barra_meta(hd_acciones_barra_validar(list(list(accion = "m", texto = "t", campo = "fecha"))))[[1]]$campo_inicial)
  expect_error(hd_acciones_barra_validar(list(list(accion = "m", texto = "t", campo_inicial = Sys.Date()))), "campo_inicial needs campo")
  expect_error(hd_acciones_barra_validar(list(list(accion = "m", texto = "t", campo = "fecha", campo_inicial = "mañana"))),
               "campo_inicial needs campo")
})

test_that("bar actions: limpiar_tras, off unless asked", {
  expect_true(hd_acciones_barra_validar(list(list(accion = "x", texto = "t", limpiar_tras = TRUE)))[[1]]$limpiar_tras)
  expect_false(hd_acciones_barra_validar(list(list(accion = "x", texto = "t")))[[1]]$limpiar_tras)
})

test_that("alto = \"ventana\": automatic height that fills the window", {
  h <- as.character(hd_table_ui("v", alto = "ventana"))
  expect_match(h, 'class="hdt hdt-auto hdt-llenar"', fixed = TRUE)
  expect_false(grepl("--hdt-alto", h, fixed = TRUE))
  expect_match(as.character(hd_table_ui("a")), 'class="hdt hdt-auto"', fixed = TRUE)
})

test_that("bar actions: confirmar_texto is a plural key, only with confirmar", {
  ok <- hd_acciones_barra_validar(list(list(accion = "x", texto = "t", confirmar = TRUE,
                                            confirmar_texto = "tablas.facturas.confirmar_eliminar")))
  expect_identical(ok[[1]]$confirmar_texto, "tablas.facturas.confirmar_eliminar")
  expect_null(hd_acciones_barra_validar(list(list(accion = "x", texto = "t")))[[1]]$confirmar_texto)
  expect_error(hd_acciones_barra_validar(list(list(accion = "x", texto = "t",
                                                   confirmar_texto = "tablas.facturas.confirmar_eliminar"))),
               "confirmar_texto needs confirmar = TRUE")
  expect_error(hd_acciones_barra_validar(list(list(accion = "x", texto = "t", confirmar = TRUE,
                                                   confirmar_texto = "tablas.accion.eliminar"))),
               "\\.uno/\\.otros")
})

test_that("asking for confirmation on a table without the confirmar piece stops", {
  reg <- hd_registro
  on.exit(assign("hd_registro", reg, envir = globalenv()))
  hd_registro$sin_conf <<- list(nombre = "x", clase = "A", archivo = "x", agregar = character(),
                                quitar = "confirmar", notas = character())
  cols1 <- list(col_texto("Parte"))
  expect_error(hd_table_server("t", "sin_conf", shiny::reactive(NULL), cols1, acciones_fila = "eliminar"),
               "row action 'eliminar' asks for confirmation")
  expect_error(hd_table_server("t", "sin_conf", shiny::reactive(NULL), cols1,
                               acciones_barra = list(list(accion = "borrar", texto = "t", confirmar = TRUE))),
               "bar action 'borrar' asks for confirmation")
})

test_that(".acciones (list or comma text, fails closed) and .provision travel per row", {
  d <- data.frame(id = c("a", "b", "c", "d"), Parte = "p", stringsAsFactors = FALSE)
  d$.acciones <- list(c("editar", "detalle"), character(0), NA, "agregar, eliminar")
  d$.provision <- c(TRUE, NA, FALSE, TRUE)
  f <- hd_filas(d, list(col_texto("Parte")))
  expect_identical(unclass(f$acciones), c("editar,detalle", "", "", "agregar,eliminar"))
  expect_identical(unclass(f$provision), c(TRUE, FALSE, FALSE, TRUE))
  expect_null(hd_filas(d[, c("id", "Parte")], list(col_texto("Parte")))$acciones)
  expect_match(.json(hd_filas(d[1, ], list(col_texto("Parte")))), '"acciones":["editar,detalle"]', fixed = TRUE)
})

test_that("neutralize: text a spreadsheet would run as a formula gets an apostrophe", {
  tab <- intToUtf8(9L); cr <- intToUtf8(13L)
  expect_identical(hd_neutralizar(c("=1+1", "+52", "-3", "@x", paste0(tab, "A"), paste0(cr, "B"), "ok", NA)),
                   c("'=1+1", "'+52", "'-3", "'@x", paste0("'", tab, "A"), paste0("'", cr, "B"), "ok", NA))
})

xl_cols <- list(col_texto("Parte", "Proveedor"), col_dinero("Importe", "Importe"), col_fecha("Vence", "Vence"),
                col_insignia("Etapa", "Etapa", mapa = list(a = list(texto = "Aprobada"))))
xl_df <- function(n) data.frame(id = sprintf("R%03d", seq_len(n)),
                                Parte = c("=1+1", sprintf("P%d", seq_len(n)))[seq_len(n)],
                                Importe = seq_len(n) * 1.5, Vence = as.Date("2026-10-01") + seq_len(n) - 1,
                                Etapa = rep("a", n), stringsAsFactors = FALSE)
leer <- function(f) openxlsx::read.xlsx(f, detectDates = TRUE)

test_that("Excel, 300 rows: only the view's rows, in the view's order, typed, formulas neutralized", {
  d <- xl_df(300)
  vista <- rev(d$id[seq(1, 300, 3)])          # a filter and a reversed sort
  f <- tempfile(fileext = ".xlsx"); on.exit(unlink(f))
  hd_excel_escribir(d, xl_cols, vista, "id", f)
  x <- leer(f)
  expect_identical(nrow(x), length(vista))
  expect_identical(names(x), c("Proveedor", "Importe", "Vence", "Etapa"))
  esperado <- d[match(vista, d$id), ]
  expect_identical(x$Proveedor, hd_neutralizar(esperado$Parte))
  expect_true(is.numeric(x$Importe))
  expect_equal(x$Importe, esperado$Importe)
  expect_s3_class(x$Vence, "Date")
  expect_identical(x$Vence, esperado$Vence)
  expect_identical(x$Etapa, rep("Aprobada", nrow(x)))              # T110: the label the user sees, never the raw value
  expect_true("'=1+1" %in% x$Proveedor)                            # written as text
})

test_that("Excel with 1 and with 0 rows opens", {
  d <- xl_df(5)
  f1 <- tempfile(fileext = ".xlsx"); f0 <- tempfile(fileext = ".xlsx"); on.exit(unlink(c(f1, f0)))
  hd_excel_escribir(d, xl_cols, "R002", "id", f1)
  x1 <- leer(f1)
  expect_identical(nrow(x1), 1L)
  expect_identical(x1$Proveedor, "P1")   # R002 is the 2nd row: "P1"
  hd_excel_escribir(d, xl_cols, character(0), "id", f0)
  x0 <- openxlsx::read.xlsx(f0)
  expect_identical(names(x0), c("Proveedor", "Importe", "Vence", "Etapa"))
})

test_that("filtros: shape validated, field must exist, options from the data with the col_insignia map", {
  expect_error(hd_filtros_validar(list(campo = "Moneda")), "filtros` must be a list of list")
  expect_error(hd_filtros_validar(list(list(titulo = "x"))), "filtros[[1]] needs `campo`", fixed = TRUE)
  expect_error(hd_filtros_validar(list(list(campo = "Moneda", orden = "a"))), "filtro 'Moneda': unknown field(s) orden", fixed = TRUE)
  expect_error(hd_filtros_validar(list(list(campo = "Moneda", titulo = 3))), "`titulo` must be")
  expect_error(hd_filtros_validar(list(list(campo = "Moneda"), list(campo = "Moneda"))), "repeats 'Moneda'")
  f <- hd_filtros_validar(list(list(campo = "Estado"), list(campo = "Moneda", titulo = "Divisa"),
                               list(campo = "Empresa")))
  d <- data.frame(id = as.character(1:5), Estado = c("c", "a", NA, "b", "a"),
                  Moneda = c("USD", "MXN", "MXN", "eur", "USD"), Empresa = "NTS", stringsAsFactors = FALSE)
  cols_f <- list(col_insignia("Estado", "Etapa", mapa = list(b = list(texto = "Beta"), a = list(texto = "Alfa"))),
                 col_texto("Moneda"))
  expect_error(hd_filtros_payload(hd_filtros_validar(list(list(campo = "Nope"))), d, cols_f),
               "filtro 'Nope' is not a column in the data")
  pl <- hd_filtros_payload(f, d, cols_f)
  # Map order and labels first, then the rest; "(Sin valor)" last when a row has none.
  expect_identical(vapply(pl[[1]]$opciones, `[[`, "", "valor"), c("b", "a", "c", ""))
  expect_identical(vapply(pl[[1]]$opciones, `[[`, "", "texto"), c("Beta", "Alfa", "c", tr("tablas.filtros.vacio")))
  expect_identical(unclass(pl[[1]]$valores), c("c", "a", "", "b", "a"))
  # Without a map: alphabetical, case- and accent-free.
  expect_identical(vapply(pl[[2]]$opciones, `[[`, "", "valor"), c("eur", "MXN", "USD"))
  # Title: the filter's own, else its column's, else the field.
  expect_identical(vapply(pl, `[[`, "", "titulo"), c("Etapa", "Divisa", "Empresa"))
  # One value, one row: still arrays in the JSON.
  j <- .json(hd_filtros_payload(f[3], d[1, ], cols_f))
  expect_match(j, '"valores":["NTS"]', fixed = TRUE)
  expect_match(j, '"opciones":[{"valor":"NTS","texto":"NTS"}]', fixed = TRUE)
})

test_that("filtros on a table without the piece are ignored with a message", {
  reg <- hd_registro
  on.exit(assign("hd_registro", reg, envir = globalenv()))
  hd_registro$sin_filtros <<- list(nombre = "x", clase = "A", archivo = "x", agregar = character(),
                                   quitar = "filtros", notas = character())
  f <- hd_filtros_validar(list(list(campo = "Parte")))
  expect_message(x <- .hd_sin_pieza("sin_filtros", "filtros", "filtros", f, hd_piezas_de("sin_filtros")),
                 "`filtros` ignored, the table doesn't have the 'filtros' piece")
  expect_null(x)
  expect_identical(.hd_sin_pieza("vencidos", "filtros", "filtros", f, hd_piezas_de("vencidos")), f)
})

test_that("periodo: needs a date field, starts at the month of `inicial`", {
  cols <- list(col_texto("Parte"), col_fecha("fecha"))
  expect_error(hd_periodo_validar(list(), cols), "`periodo` must be list(campo", fixed = TRUE)
  expect_error(hd_periodo_validar(list(inicial = Sys.Date()), cols), "`periodo` must be list(campo", fixed = TRUE)
  expect_error(hd_periodo_validar(list(campo = "fecha", mes = 1), cols), "unknown `periodo` field(s): mes", fixed = TRUE)
  expect_error(hd_periodo_validar(list(campo = "Parte"), cols), "periodo$campo 'Parte' is shown as a texto column",
               fixed = TRUE)
  expect_error(hd_periodo_validar(list(campo = "fecha", inicial = "octubre"), cols), "periodo$inicial must be",
               fixed = TRUE)
  expect_identical(hd_periodo_validar(list(campo = "fecha", inicial = as.Date("2026-10-30")), cols)$inicial, "2026-10")
  expect_identical(hd_periodo_validar(list(campo = "fecha", inicial = "2026-03"), cols)$inicial, "2026-03")
  expect_identical(hd_periodo_validar(list(campo = "fecha"), cols)$inicial, format(Sys.Date(), "%Y-%m"))
  # A field that isn't shown is fine, as long as the data holds dates.
  expect_identical(hd_periodo_validar(list(campo = "otra", inicial = "2026-10"), cols)$campo, "otra")
})

test_that("periodo payload: each row's month, empty without a date; a non-date field stops", {
  p <- hd_periodo_validar(list(campo = "fecha", inicial = "2026-10"), list())
  d <- data.frame(id = 1:4, fecha = as.Date(c("2026-10-01", NA, "2026-09-30", "2027-01-15")))
  pl <- hd_periodo_payload(p, d)
  expect_identical(unclass(pl$meses), c("2026-10", "", "2026-09", "2027-01"))
  expect_identical(pl$inicial, "2026-10")
  # ISO text and POSIXct (in its own time zone) work too.
  d2 <- data.frame(id = 1:3, fecha = c("2026-10-05", "", NA), stringsAsFactors = FALSE)
  expect_identical(unclass(hd_periodo_payload(p, d2)$meses), c("2026-10", "", ""))
  d3 <- data.frame(id = 1, fecha = as.POSIXct("2026-10-31 20:00", tz = "America/Mexico_City"))
  expect_identical(unclass(hd_periodo_payload(p, d3)$meses), "2026-10")
  expect_error(hd_periodo_payload(p, data.frame(id = 1, fecha = "01/02")), "not a date column (e.g. \"01/02\")",
               fixed = TRUE)
  expect_error(hd_periodo_payload(p, data.frame(id = 1, otra = 1)), "periodo$campo 'fecha' is not in the data",
               fixed = TRUE)
  # One row: still an array in the JSON.
  expect_match(.json(hd_periodo_payload(p, d[1, , drop = FALSE])), '"meses":["2026-10"]', fixed = TRUE)
})

test_that(".fijar travels per row (NA is FALSE; without the column, all FALSE)", {
  d <- data.frame(id = c("a", "b", "c"), Parte = "p", .fijar = c(TRUE, NA, FALSE), stringsAsFactors = FALSE)
  expect_identical(unclass(hd_filas(d, list(col_texto("Parte")))$fijar), c(TRUE, FALSE, FALSE))
  expect_identical(unclass(hd_filas(d[, 1:2], list(col_texto("Parte")))$fijar), c(FALSE, FALSE, FALSE))
})

# ── evidencia_excel (class E) ───────────────────────────────────────────────
test_that("copiar_tabla: optional in class E, always on in evidencia_excel, drawn by the engine", {
  expect_true("copiar_tabla" %in% hd_clases$E$opcional)
  expect_true("copiar_tabla" %in% HD_PIEZAS_MOTOR)
  expect_true("copiar_tabla" %in% hd_piezas_de("evidencia_excel"))
  expect_true("copiar_tabla" %in% hd_piezas_de("importar_txt", "copiar_tabla"))
  expect_false("copiar_tabla" %in% hd_piezas_de("importar_txt"))
})

test_that("the pasted table counts its size: rows and columns, each with its plural", {
  expect_identical(hd_contador_clave("evidencia_excel"), "tablas.contador.tamano")
  # The other previews still count records.
  expect_identical(hd_contador_clave("conflictos_pasivo"), "tablas.contador.registros")
  cols <- tr_n("tablas.contador.columnas", 8)
  expect_identical(tr_n("tablas.contador.tamano", 200, columnas = cols), "200 filas × 8 columnas")
  expect_identical(tr_n("tablas.contador.tamano", 1, columnas = tr_n("tablas.contador.columnas", 1)),
                   "1 fila × 1 columna")
})

test_that("aviso and encabezado must be reactives", {
  cols <- list(col_texto("Parte"))
  expect_error(hd_table_server("t", "evidencia_excel", shiny::reactive(NULL), cols, aviso = "texto"),
               "`aviso` must be a reactive", fixed = TRUE)
  expect_error(hd_table_server("t", "evidencia_excel", shiny::reactive(NULL), cols, encabezado = TRUE),
               "`encabezado` must be a reactive", fixed = TRUE)
})

# ── T03c ────────────────────────────────────────────────────────────────────
test_that("secciones: field names or list(campo, orden); validated; options in order", {
  expect_error(hd_secciones_validar(character(0)), "`secciones` must be field names")
  expect_error(hd_secciones_validar(list(list(orden = "a"))), "secciones[[1]] must be a field name", fixed = TRUE)
  expect_error(hd_secciones_validar(list(list(campo = "M", ord = "a"))), "seccion 'M': unknown field(s) ord", fixed = TRUE)
  expect_error(hd_secciones_validar(c("M", "M")), "repeats 'M'")
  s <- hd_secciones_validar(list(list(campo = "Moneda", orden = "MXN"), ".tipo"))
  d <- data.frame(id = as.character(1:6), Moneda = c("USD", "eur", "MXN", NA, "USD", "MXN"),
                  .tipo = c("pago", "cobro", "pago", "cobro", "x", "cobro"), stringsAsFactors = FALSE)
  expect_error(hd_secciones_payload(hd_secciones_validar("Nope"), d, list()), "seccion 'Nope' is not a column")
  pl <- hd_secciones_payload(s, d, list())
  # orden first, then alphabetical, "(Sin valor)" last.
  expect_identical(vapply(pl[[1]]$opciones, `[[`, "", "valor"), c("MXN", "eur", "USD", ""))
  expect_identical(pl[[1]]$opciones[[4]]$texto, tr("tablas.filtros.vacio"))
  # .tipo: Cobros then Pagos; anything else has no type.
  expect_identical(vapply(pl[[2]]$opciones, `[[`, "", "valor"), c("cobro", "pago", ""))
  expect_identical(vapply(pl[[2]]$opciones, `[[`, "", "texto")[1:2], c(tr("tablas.cobros"), tr("tablas.pagos")))
  expect_identical(unclass(pl[[2]]$valores), c("pago", "cobro", "pago", "cobro", "", "cobro"))
  # A col_insignia map gives the order and the labels.
  cols <- list(col_insignia("Moneda", mapa = list(USD = list(texto = "Dólares"), MXN = list(texto = "Pesos"))))
  pl2 <- hd_secciones_payload(hd_secciones_validar("Moneda"), d, cols)
  expect_identical(vapply(pl2[[1]]$opciones, `[[`, "", "texto")[1:3], c("Dólares", "Pesos", "eur"))
})

test_that("grupo: field names; one key per row (empty if a field is); the column that shows it", {
  expect_error(hd_grupo_validar(character(0)), "`grupo` must be the field names")
  expect_error(hd_grupo_validar(c("Parte", "")), "`grupo` must be the field names")
  expect_error(hd_grupo_validar(c("Parte", "Parte")), "repeats 'Parte'")
  g <- hd_grupo_validar(c("Empresa", "Fecha", "Parte"))
  d <- data.frame(id = as.character(1:4), Empresa = c("NTS", "NTS", NA, "NCS"),
                  Fecha = as.Date(c("2026-10-01", "2026-10-01", "2026-10-01", "2026-10-02")),
                  Parte = c("Aceros", "Aceros", "Aceros", ""), stringsAsFactors = FALSE)
  expect_error(hd_grupo_payload(hd_grupo_validar("Nope"), d, list()), "grupo field(s) not in the data: Nope", fixed = TRUE)
  cols <- list(col_empresa("Empresa"), col_texto("Parte"), col_fecha("Fecha"))
  pl <- hd_grupo_payload(g, d, cols)
  k <- unclass(pl$claves)
  expect_identical(k[1], k[2])
  expect_identical(k[3:4], c("", ""))           # an empty field: no group
  expect_identical(pl$columna, 1L)              # Parte: the last field that's shown (0-based)
  expect_identical(hd_grupo_payload(g, d, list(col_empresa("Empresa")))$columna, 0L)
  expect_match(.json(hd_grupo_payload(g, d[1, ], cols)), '"claves":[', fixed = TRUE)
})

test_that("optional columns: every col_*() takes opcional/visible; only an optional one starts hidden", {
  m <- hd_columnas_meta(list(col_texto("a"), col_dinero("b", opcional = TRUE), col_fecha("c", opcional = TRUE, visible = FALSE),
                             col_insignia("d", opcional = TRUE), col_empresa("E", opcional = TRUE, visible = FALSE),
                             col_etiqueta("f", opcional = TRUE)))
  expect_identical(vapply(m, `[[`, TRUE, "opcional"), c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE))
  expect_identical(vapply(m, `[[`, TRUE, "visible"), c(TRUE, TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_error(col_texto("a", visible = FALSE), "only an optional column can start hidden")
  expect_error(col_texto("a", opcional = NA), "must be TRUE or FALSE")
})

test_that("Excel writes only the columns shown, in their order", {
  d <- xl_df(3)
  f <- tempfile(fileext = ".xlsx"); on.exit(unlink(f))
  hd_excel_escribir(d, xl_cols, d$id, "id", f, campos = c("Parte", "Importe"))
  expect_identical(names(openxlsx::read.xlsx(f)), c("Proveedor", "Importe"))
})

test_that("tags: one map (A red, B orange, C yellow) gives label, tone and order; stored values stay", {
  expect_identical(names(HD_ETIQUETAS), c("urgent", "both", "important"))
  v <- col_etiqueta("E")$valores(c("important", "urgent", "", "both"))
  expect_identical(v$mostrar, c("C", "A", "", "B"))
  expect_identical(v$tono, c("amarillo", "rojo", "neutro", "naranja"))
  expect_identical(order(v$orden, na.last = TRUE), c(2L, 4L, 1L, 3L))
  # Filters and sections over a tag column get the same labels, in A-B-C order.
  d <- data.frame(id = 1:3, E = c("important", "urgent", ""), stringsAsFactors = FALSE)
  pl <- hd_filtros_payload(hd_filtros_validar(list(list(campo = "E"))), d, list(col_etiqueta("E")))
  expect_identical(vapply(pl[[1]]$opciones, `[[`, "", "texto"), c("A", "C", tr("tablas.filtros.vacio")))
})

test_that("bar actions: modo = \"editar\" and campo = \"fecha\" only; edit actions need modo_editar", {
  ok <- hd_acciones_barra_validar(list(list(accion = "mover", texto = "t", modo = "editar", campo = "fecha")))
  expect_identical(ok[[1]]$modo, "editar")
  expect_identical(ok[[1]]$campo, "fecha")
  expect_error(hd_acciones_barra_validar(list(list(accion = "x", texto = "t", modo = "ver"))), "modo must be")
  expect_error(hd_acciones_barra_validar(list(list(accion = "x", texto = "t", campo = "texto"))), "campo must be")
  reg <- hd_registro
  on.exit(assign("hd_registro", reg, envir = globalenv()))
  hd_registro$sin_editar <<- list(nombre = "x", clase = "A", archivo = "x", agregar = character(),
                                  quitar = "modo_editar", notas = character())
  expect_error(hd_table_server("t", "sin_editar", shiny::reactive(NULL), list(col_texto("Parte")),
                               acciones_barra = list(list(accion = "mover", texto = "t", modo = "editar"))),
               "doesn't have the 'modo_editar' piece")
})

test_that(".agregado and .adjuntos travel per row (NA is FALSE / 0; without the column, none)", {
  d <- data.frame(id = c("a", "b", "c"), Parte = "p", .agregado = c(TRUE, NA, FALSE), .adjuntos = c(2, NA, -1),
                  stringsAsFactors = FALSE)
  f <- hd_filas(d, list(col_texto("Parte")))
  expect_identical(unclass(f$agregado), c(TRUE, FALSE, FALSE))
  expect_identical(unclass(f$adjuntos), c(2L, 0L, 0L))
  f0 <- hd_filas(d[, 1:2], list(col_texto("Parte")))
  expect_identical(unclass(f0$adjuntos), c(0L, 0L, 0L))
})

test_that("crudos: its own action, usable with nothing marked; the calling table can name it", {
  p <- c("crudos", "modo_editar")
  def <- hd_crudos_meta(NULL, p)
  expect_identical(def[[1]]$texto, tr("tablas.accion.crudos"))
  expect_true(def[[1]]$vacias)
  expect_identical(def[[1]]$modo, "editar")
  expect_null(hd_crudos_meta(NULL, "crudos")[[1]]$modo)          # no edit bar: always shown
  propias <- hd_acciones_barra_meta(hd_acciones_barra_validar(list(
    list(accion = "mover", texto = "t", modo = "editar"), list(accion = "crudos", texto = "Ver datos SAP"))))
  m <- hd_crudos_meta(propias, p)
  expect_identical(vapply(m, `[[`, "", "accion"), c("mover", "crudos"))   # once, last
  expect_identical(m[[2]]$texto, "Ver datos SAP")
  expect_identical(hd_crudos_meta(propias, "modo_editar"), propias)       # without the piece: as given
})

test_that("textos: the table's own counter key (with plural), optionally without locked rows", {
  cols <- list(col_texto("Parte"))
  expect_error(hd_table_server("t", "vencidos", shiny::reactive(NULL), cols, textos = list(contador = "tablas.no_existe")),
               "`textos` must be")
  expect_error(hd_table_server("t", "vencidos", shiny::reactive(NULL), cols, textos = list(otra = TRUE)),
               "`textos` must be")
  expect_identical(tr_n("tablas.contador.vencidas", 13), "13 facturas vencidas o con vencimiento hoy")
})

test_that("vacio: key or text, or list(texto, tono); fijar_titulo: key or text", {
  cols <- list(col_texto("Parte"))
  expect_error(hd_table_server("t", "vencidos", shiny::reactive(NULL), cols, vacio = 3), "`vacio` must be")
  expect_error(hd_table_server("t", "vencidos", shiny::reactive(NULL), cols, vacio = list(texto = "x", tono = "rojo")),
               "`vacio` must be")
  expect_error(hd_periodo_validar(list(campo = "f", fijar_titulo = 1), list()), "fijar_titulo must be")
  p <- hd_periodo_validar(list(campo = "f", inicial = "2026-10", fijar_titulo = "Siempre arriba: {n}"), list())
  d <- data.frame(id = 1, f = as.Date("2026-10-01"))
  expect_identical(hd_periodo_payload(p, d)$fijar_titulo, "Siempre arriba: {n}")
  # A plural key goes as is: the browser picks .uno / .otros with {n}.
  p2 <- hd_periodo_validar(list(campo = "f", inicial = "2026-10", fijar_titulo = "tablas.contador.registros"), list())
  expect_identical(hd_periodo_payload(p2, d)$fijar_titulo, "tablas.contador.registros")
})

test_that("pasted text is never reinterpreted: 01/02, 007 and =SUMA(A1) stay as typed", {
  d <- data.frame(id = c("1", "2", "3"), A = c("01/02", "007", "=SUMA(A1)"), stringsAsFactors = FALSE)
  v <- hd_filas(d, list(col_texto("A")))$celdas[[1]]
  expect_identical(unclass(v$mostrar), c("01/02", "007", "=SUMA(A1)"))
  expect_identical(unclass(v$copiar), c("01/02", "007", "=SUMA(A1)"))
  expect_identical(hd_neutralizar(v$copiar), c("01/02", "007", "'=SUMA(A1)"))
})

test_that("col_fecha_hora: shows date + hh:mm, sorts by the instant, exports a real datetime", {
  x <- c("2026-11-02 08:40:54", "2026-10-31 23:05:00", "", NA, "no es fecha")
  v <- col_fecha_hora("F")$valores(x)
  expect_identical(v$mostrar[1], paste(col_fecha("F")$valores("2026-11-02")$mostrar, "08:40"))
  expect_identical(col_fecha_hora("F", segundos = TRUE)$valores(x)$mostrar[1],
                   paste(col_fecha("F")$valores("2026-11-02")$mostrar, "08:40:54"))
  expect_identical(v$orden[1:2], c("2026-11-02 08:40:54", "2026-10-31 23:05:00"))
  expect_true(all(is.na(v$orden[3:5])) && all(v$mostrar[3:5] == ""))
  expect_identical(order(v$orden[1:2]), c(2L, 1L))   # the instant, not dd/mm text
  p <- as.POSIXct("2026-11-02 20:30:00", tz = "America/Mexico_City")
  expect_identical(col_fecha_hora("F")$valores(p)$orden, "2026-11-02 20:30:00")   # its own zone, not UTC
  f <- tempfile(fileext = ".xlsx")
  hd_excel_escribir(data.frame(id = "a", F = "2026-11-02 08:40:54"), list(col_fecha_hora("F")), "a", "id", f)
  w <- openxlsx::read.xlsx(f, detectDates = FALSE)
  expect_true(is.numeric(w[[1]]))   # a real Excel datetime, not text
})

test_that("col_numero: thousands commas, sorts by value, no currency, exports a number", {
  v <- col_numero("N")$valores(c(9, 10, 1234567, NA, "x", -0.2))
  expect_identical(v$mostrar, c("9", "10", "1,234,567", "", "", "0"))
  expect_identical(order(v$orden[1:3]), 1:3)          # 9 before 10, unlike text
  expect_identical(col_numero("N", decimales = 1)$valores(1234.56)$mostrar, "1,234.6")
  expect_error(col_numero("N", decimales = -1), "decimales")
  expect_identical(col_numero("N")$alinear, "derecha")
  f <- tempfile(fileext = ".xlsx")
  hd_excel_escribir(data.frame(id = "a", N = 1234), list(col_numero("N")), "a", "id", f)
  expect_identical(openxlsx::read.xlsx(f)[[1]], 1234)
})
