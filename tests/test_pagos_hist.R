# =============================================================================
# tests/test_pagos_hist.R
# pagos-hist (2026-12-04): the trail of generated payment files
# (pagos_generados*.rds, "never edited once written") could lose its history:
#   - add_pago_generado() read the current chunk with an error -> NULL
#     reader and took NULL for "no chunk yet": one transient S3 error wrote
#     the chunk back with ONLY the new row;
#   - rotate_pagos_if_needed() took a failed listing for "no archives yet"
#     and wrote the next archive as _001 -- over the real _001.
# Over S3 in memory (tests/helpers/s3_memoria.R), never dev nor prod:
#   P1 a new client's first row creates the chunk;
#   P2 a read that always fails: nothing written, the chunk keeps its rows,
#      the call reports failure;
#   P3 a read that fails once: the retry appends to the REAL chunk;
#   P4 a 403 is not "no chunk yet";
#   P5 rotation with a failed listing: _001 untouched, the row still kept;
#   P6 rotation with a good listing: _002, _001 untouched;
#   P7 an archive chunk never goes over an existing one (If-None-Match);
#   P8 an archive key S3 does not confirm free (HEAD fails): no rotation.
# Counter-proof: on 3f4632d5 P2-P5, P7 and P8 fail. The rotation has three
# layers (listing, HEAD of the next key, If-None-Match): P5 is the outcome,
# P7 and P8 each one layer.
# Run from the repo root: Rscript --vanilla tests/test_pagos_hist.R
# =============================================================================
cat("=== test_pagos_hist ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/s3_memoria.R")
suppressMessages(source("R/pagos_generados_persistence.R"))

CID <- "acme"
CUR <- paste0(CID, "/pagos_generados.rds")
fila <- function(i) tibble::tibble(id = sprintf("p-%03d", i), ts = as.POSIXct("2026-12-01 10:00:00", tz = "UTC") + i,
                                   user = "u", client_id = CID, empresa = "E", moneda = "MXN",
                                   cuenta_origen = NA_character_, banco_origen = NA_character_, n_pagos = 1L,
                                   total = 1, beneficiarios = NA_character_, source = "individual",
                                   archivo = sprintf("f%03d.txt", i), tipo = "pago_ppl", detalle = NA_character_)
filas <- function(ii) dplyr::bind_rows(lapply(ii, fila))
pon <- function(key, df) assign(key, df, envir = .mem)
lee <- function(key) get0(key, envir = .mem, inherits = FALSE)
agrega <- function(i) suppressMessages(add_pago_generado(as.list(fila(i)), client_id = CID, max_attempts = 3, retry_delay = 0.01))

# ── P1 ────────────────────────────────────────────────────────────────────────
s3_memoria_reset()
r <- agrega(1)
ok("P1 cliente nuevo: el primer registro crea el bloque con 1 fila", isTRUE(r$ok) && identical(nrow(lee(CUR)), 1L))

# ── P2 ────────────────────────────────────────────────────────────────────────
s3_memoria_reset(); pon(CUR, filas(1:5)); .mem_falla <- CUR; n0 <- .mem_escrituras
r <- agrega(6)
.mem_falla <- character()
ok("P2 lectura que siempre falla: no se escribe nada", identical(.mem_escrituras, n0))
ok("P2 el bloque conserva sus 5 filas", identical(lee(CUR)$id, sprintf("p-%03d", 1:5)))
ok("P2 la llamada avisa que falló (no un ok silencioso)", identical(r$ok, FALSE))

# ── P3 ────────────────────────────────────────────────────────────────────────
s3_memoria_reset(); pon(CUR, filas(1:5))
lecturas <- 0L
leer_real <- .mem_falsos$s3readRDS
utils::assignInNamespace("s3readRDS", function(object, bucket, ...) {
  if (identical(object, CUR)) { lecturas <<- lecturas + 1L; if (lecturas == 1L) stop("simulated S3 timeout") }
  leer_real(object, bucket, ...)
}, "aws.s3")
r <- agrega(6)
s3_memoria_reinstalar()
ok("P3 lectura que falla una vez: el reintento agrega al bloque REAL (6 filas)",
   isTRUE(r$ok) && identical(lee(CUR)$id, sprintf("p-%03d", 1:6)))

# ── P4 ────────────────────────────────────────────────────────────────────────
s3_memoria_reset(); pon(CUR, filas(1:5)); .mem_prohibido <- CUR; n0 <- .mem_escrituras
r <- agrega(6)
.mem_prohibido <- character()
ok("P4 un 403 no es «todavía no hay bloque»: nada escrito, las 5 filas intactas",
   identical(r$ok, FALSE) && identical(.mem_escrituras, n0) && identical(nrow(lee(CUR)), 5L))

# ── P5 / P6: rotation ─────────────────────────────────────────────────────────
real_max <- .MAX_PAGOS_ROWS
.MAX_PAGOS_ROWS <- 3L
A1 <- paste0(CID, "/pagos_generados_001.rds"); A2 <- paste0(CID, "/pagos_generados_002.rds")

s3_memoria_reset(); pon(A1, filas(101:103)); pon(CUR, filas(1:3))
.mem_falla_lista <- paste0(CID, "/pagos_generados_")
r <- agrega(4)
.mem_falla_lista <- character()
ok("P5 rotación con listado fallido: _001 queda intacto", identical(lee(A1)$id, sprintf("p-%03d", 101:103)))
ok("P5 y el registro nuevo no se pierde (el bloque actual sigue creciendo)",
   isTRUE(r$ok) && identical(lee(CUR)$id, sprintf("p-%03d", 1:4)))

s3_memoria_reset(); pon(A1, filas(101:103)); pon(CUR, filas(1:3))
r <- agrega(4)
ok("P6 rotación normal: las 3 filas van a _002 y _001 no se toca",
   identical(lee(A2)$id, sprintf("p-%03d", 1:3)) && identical(lee(A1)$id, sprintf("p-%03d", 101:103)))
ok("P6 el bloque actual queda solo con el registro nuevo", isTRUE(r$ok) && identical(lee(CUR)$id, "p-004"))
.MAX_PAGOS_ROWS <- real_max

# ── P7 ────────────────────────────────────────────────────────────────────────
s3_memoria_reset(); pon(A1, filas(101:103))
w <- tryCatch(.pagos_write_chunk(filas(1:3), A1, nuevo = TRUE), error = function(e) e)
ok("P7 un archivo histórico nunca va encima de otro (If-None-Match: 412)",
   inherits(w, "http_412") && identical(lee(A1)$id, sprintf("p-%03d", 101:103)))

# ── P8 ────────────────────────────────────────────────────────────────────────
# The listing works but S3 cannot confirm the next archive key is free (its
# HEAD fails like the network): no rotation, nothing written there.
.MAX_PAGOS_ROWS <- 3L
s3_memoria_reset(); pon(A1, filas(101:103)); pon(CUR, filas(1:3)); .mem_falla_cabeza <- A2
r <- agrega(4)
.mem_falla_cabeza <- character()
ok("P8 si S3 no confirma que _002 está libre, no rota: _002 no se escribe y el registro queda en el bloque actual",
   is.null(lee(A2)) && isTRUE(r$ok) && identical(lee(CUR)$id, sprintf("p-%03d", 1:4)))
.MAX_PAGOS_ROWS <- real_max

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
