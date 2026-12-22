# =============================================================================
# tests/test_i18n_guardian.R
# Cero omisiones de i18n (Luis, 2026-12-18): todo texto que una persona lee
# sale del diccionario (tr() en R, hdT() en JS). Lo que hoy sigue escrito a
# mano está congelado en tests/i18n_deuda.tsv y SOLO PUEDE BAJAR:
#   1. ninguna cadena nueva a mano: cada (archivo, texto) que el escáner
#      (tests/helpers/i18n_literales_ui.R) encuentra está en la deuda (a lo más
#      tantas veces como allí dice) o en tests/i18n_datos.tsv (un dato que no
#      se traduce, con su motivo: crecer esa lista pide el OK del Coordinador);
#   2. ninguna deuda ya pagada en la lista: si un texto se fue de su archivo,
#      su línea se baja en el mismo commit (así el total nunca esconde huecos);
#   3. ninguna cadena en español en www/*.js fuera de hdT()/hdTn().
# Imprime la deuda por archivo, para verla bajar tanda a tanda.
#
# Al traducir un archivo:  Rscript --vanilla tests/test_i18n_guardian.R --actualizar
#   reescribe la deuda con lo que queda, y nunca sube un número ni agrega una
#   línea (una cadena nueva sigue fallando en 1).
# Paso 0: hopdesk_coord/tablas/tareas/I18N_barrido_paso0.md
# Run from the project root: Rscript --vanilla tests/test_i18n_guardian.R
# =============================================================================
cat("=== test_i18n_guardian ===\n\n")
suppressPackageStartupMessages(library(testthat))   # so tests/_run_testthat.R (CI) runs it too
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/i18n_literales_ui.R")
DEUDA <- "tests/i18n_deuda.tsv"; DATOS <- "tests/i18n_datos.tsv"
leer <- function(f) utils::read.delim(f, quote = "", comment.char = "", stringsAsFactors = FALSE, encoding = "UTF-8",
                                      colClasses = "character")
llave <- function(a, t) paste(a, t, sep = "\t")

# ── 0. Todo R/ y app.R parsea ────────────────────────────────────────────────
# Un archivo que no parsea no tiene cadenas para el escáner: --actualizar
# tomaría su deuda como pagada (TANDA111, R/ui_components.R). Rojo y alto aquí,
# antes de leer o escribir la deuda.
rotos <- i18n_archivos_rotos()
for (i in seq_len(nrow(rotos))) cat(sprintf("    %s no parsea: %s\n", rotos$archivo[i], gsub("\\s+", " ", rotos$error[i])))
ok(sprintf("0 R/ y app.R parsean (%d rotos)", nrow(rotos)), !nrow(rotos))
# Su mutante: un archivo roto lo detectan el paso 0 y el escáner.
roto <- tempfile(fileext = ".R"); writeLines(c("x <- function() {", "  'Texto visible'"), roto)
ok("0 mutante: un archivo roto sale en la lista y el escáner se niega a leerlo",
   nrow(i18n_archivos_rotos(c("app.R", roto))) == 1L &&
     inherits(tryCatch(i18n_literales_ui(roto), error = function(e) e), "error"))
unlink(roto)
if (nrow(rotos)) {
  cat("  La deuda no se lee ni se actualiza con archivos que no parsean.\n")
  cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail)); quit(status = 1L)
}

ahora <- i18n_literales_ui()
cuenta <- table(llave(ahora$archivo, ahora$texto))
deuda <- leer(DEUDA); deuda$veces <- as.integer(deuda$veces)
datos <- leer(DATOS)
congelado <- stats::setNames(deuda$veces, llave(deuda$archivo, deuda$texto))
es_dato <- llave(datos$archivo, datos$texto)

# ── 1. Nada nuevo ────────────────────────────────────────────────────────────
tope <- congelado[names(cuenta)]; tope[is.na(tope)] <- 0L
nuevas <- names(cuenta)[as.integer(cuenta) > tope & !names(cuenta) %in% es_dato]
if (length(nuevas)) {
  cat("  Cadenas nuevas escritas a mano (pásalas a tr(); si es un dato, va a", DATOS, "con su motivo):\n")
  for (k in nuevas) {
    p <- strsplit(k, "\t", fixed = TRUE)[[1]]
    l <- ahora$linea[ahora$archivo == p[1] & ahora$texto == p[2]]
    cat(sprintf("    %s:%s  «%s»\n", p[1], paste(l, collapse = ","), p[2]))
  }
}
ok(sprintf("1 ninguna cadena nueva escrita a mano (%d)", length(nuevas)), !length(nuevas))

# ── 2. Nada pagado en la lista ───────────────────────────────────────────────
hoy <- as.integer(cuenta[names(congelado)]); hoy[is.na(hoy)] <- 0L
pagadas <- names(congelado)[hoy < congelado]
if ("--actualizar" %in% commandArgs(TRUE)) {
  # Lowers only: what is left, never more than it was, never a new line.
  deuda$veces <- pmin(deuda$veces, hoy)
  deuda <- deuda[deuda$veces > 0L, , drop = FALSE]
  utils::write.table(deuda, DEUDA, sep = "\t", quote = FALSE, row.names = FALSE, fileEncoding = "UTF-8")
  cat(sprintf("  %s actualizada: %d cadenas en %d archivos\n", DEUDA, sum(deuda$veces), length(unique(deuda$archivo))))
  pagadas <- character()
} else if (length(pagadas)) {
  cat("  Deuda ya pagada que sigue en la lista (bájala en este commit: Rscript tests/test_i18n_guardian.R --actualizar):\n")
  for (k in head(pagadas, 30)) cat("    ", sub("\t", "  «", k, fixed = TRUE), "»\n", sep = "")
}
ok(sprintf("2 la deuda no guarda cadenas ya traducidas (%d)", length(pagadas)), !length(pagadas))

# ── 3. JavaScript ────────────────────────────────────────────────────────────
js <- i18n_js_espanol()
if (nrow(js)) for (i in seq_len(nrow(js))) cat(sprintf("    %s:%d  «%s»\n", js$archivo[i], js$linea[i], js$texto[i]))
ok(sprintf("3 www/*.js: ningún texto en español fuera de hdT() (%d)", nrow(js)), !nrow(js))

# ── La deuda, por archivo ────────────────────────────────────────────────────
por <- sort(tapply(deuda$veces, deuda$archivo, sum), decreasing = TRUE)
cat(sprintf("\n  Deuda de i18n: %d cadenas en %d archivos. Las más grandes:\n", sum(deuda$veces), length(por)))
for (k in head(names(por), 10)) cat(sprintf("    %5d  %s\n", por[[k]], k))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
