# =============================================================================
# tests/test_i18n_en_guardian.R
# El inglés no se queda en español (Coordinador, 2026-12-22). Un valor de
# www/i18n/en.json es sospechoso si:
#   - es idéntico al de es.json,
#   - lleva acentos, ñ, ¿ o ¡, o
#   - lleva una palabra frecuente del español (de, la, cuenta, pago, hoy...),
#     sin contar los {marcadores}.
# Cada sospechoso debe estar en tests/i18n_en_permitidos.tsv con su motivo:
#   nombre propio | sigla | formato | igual en inglés | dato: ... | dudoso: ...
# La lista SOLO PUEDE BAJAR: una clave que ya no es sospechosa (se tradujo o
# se borró) sale de la lista en el mismo commit. Los «dudoso» son el
# trinquete de lo que falta decidir: su número no sube.
# La paridad de claves es/en la cuida tests/test_i18n.R.
# Run from the project root: Rscript --vanilla tests/test_i18n_en_guardian.R
# =============================================================================
cat("=== test_i18n_en_guardian ===\n\n")
suppressPackageStartupMessages(library(testthat))   # so tests/_run_testthat.R (CI) runs it too
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
DUDOSOS_MAX <- 1L   # baja con cada dudoso que se decide; nunca sube

leer_dic <- function(f) jsonlite::fromJSON(f, simplifyVector = FALSE)
PALABRAS_ES <- paste0("\\b(de|del|la|las|los|el|que|una|uno|para|con|por|sin|cuenta|cuentas|empresa|empresas|",
                      "pago|pagos|factura|facturas|fecha|hoy|guardar|cancelar|cerrar|nuevo|nueva|ver|todos|todas|",
                      "esta|este|monto|moneda|proveedor|cliente|usuario|nivel|ajustes|configuracion|semana|mes|dia|y)\\b")
en_sospechosas <- function(en, es) {
  ks <- names(en)
  ks[vapply(ks, function(k) {
    v <- as.character(en[[k]]); sin_marca <- gsub("\\{[^}]*\\}", "", v)
    identical(v, as.character(es[[k]] %||% NA_character_)) ||
      grepl("[áéíóúñÁÉÍÓÚÑ¿¡]", v) ||
      grepl(PALABRAS_ES, sin_marca, ignore.case = TRUE, perl = TRUE)
  }, logical(1))]
}
`%||%` <- function(a, b) if (is.null(a)) b else a

# ── 1. el detector ve lo que debe (casos sembrados) ──────────────────────────
es0 <- list(a = "Guardar", b = "Total", c = "Agrégala en Configuración", d = "{n} pts", e = "Pagos de hoy")
en0 <- list(a = "Save",    b = "Total", c = "Add it in Configuración",   d = "{n} pts", e = "Today's pagos de hoy")
ok("1a el detector marca igual-al-español, acentos y palabras sueltas, y no lo traducido",
   identical(sort(en_sospechosas(en0, es0)), c("b", "c", "d", "e")))
ok("1b un {marcador} con palabra en español no cuenta",
   !length(en_sospechosas(list(x = "Due {fecha}"), list(x = "Vence {fecha}"))))

# ── 2. el diccionario real contra la lista ───────────────────────────────────
en <- leer_dic("www/i18n/en.json"); es <- leer_dic("www/i18n/es.json")
lista <- utils::read.delim("tests/i18n_en_permitidos.tsv", quote = "", comment.char = "", stringsAsFactors = FALSE,
                           encoding = "UTF-8", colClasses = "character")
hoy <- en_sospechosas(en, es)
nuevas <- setdiff(hoy, lista$clave)
viejas <- setdiff(lista$clave, hoy)
if (length(nuevas)) cat("  en inglés parece español (tradúcela o agrégala con su motivo):\n",
                        paste0("    ", nuevas, " = ", vapply(nuevas, function(k) en[[k]], ""), "\n"), sep = "")
if (length(viejas)) cat("  ya no son sospechosas (sácalas de tests/i18n_en_permitidos.tsv):\n",
                        paste0("    ", viejas, "\n"), sep = "")
ok(sprintf("2a todo valor sospechoso de en.json está en la lista con motivo (%d nuevos)", length(nuevas)), !length(nuevas))
ok(sprintf("2b la lista solo baja: cada clave sigue siendo sospechosa (%d de sobra)", length(viejas)), !length(viejas))
ok("2c sin claves repetidas en la lista", !anyDuplicated(lista$clave))
motivo_ok <- grepl("^(nombre propio|sigla|formato|igual en inglés)(:|$)|^(dato|dudoso): .+", lista$motivo)
if (any(!motivo_ok)) cat("  motivo no reconocido:\n", paste0("    ", lista$clave[!motivo_ok], "\n"), sep = "")
ok("2d cada motivo es uno de los conocidos (dato y dudoso dicen por qué)", all(motivo_ok))
n_dud <- sum(startsWith(lista$motivo, "dudoso"))
ok(sprintf("2e los dudosos no suben (%d, tope %d)", n_dud, DUDOSOS_MAX), n_dud <= DUDOSOS_MAX)
cat(sprintf("\n  en.json: %d claves; %d en la lista (%d dudosos)\n", length(en), nrow(lista), n_dud))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0) stop("Tests FAILED.")
