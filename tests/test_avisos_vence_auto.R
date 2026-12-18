# =============================================================================
# tests/test_avisos_vence_auto.R
# Luis (2026-12-18, «nada se acumula»): an automatic aviso raised without its
# own vence expires AVISOS_VENCE_AUTO_DIAS (7) days after it was last raised.
# Before, T72's sin_evento alarm (ventana_min = 60, no vence) started a new
# row every hour and none ever expired: 24 live in hd-admin.
#   1  a new automatic aviso without vence gets now + 7 days
#   2  one with its own vence keeps it; a published one or a solicitud without
#      vence keeps NA (the default is only for automatic ones)
#   3  raised again inside its window: contador + 1 and the 7 days run from now
#   4  rows stored before (automatic, vence NA) read as expiring 7 days after
#      they were last raised: after that they leave avisos_visibles(); the
#      file itself is not rewritten by a read
#   5  T72's hourly alarm: after 8 days of one per hour, at most 7 days' worth
#      are live, never all of them
# Must FAIL on origin/master 4c04646f.
# Run from project root:  Rscript --vanilla tests/test_avisos_vence_auto.R
# =============================================================================
cat("=== test_avisos_vence_auto ===\n\n")
suppressPackageStartupMessages(library(shiny))
`%||%` <- function(a, b) if (is.null(a)) b else a
source("R/i18n.R")
source("R/tier_registry.R")
source("R/permisos.R")
source("R/avisos.R")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, det = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (r) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L; if (!is.null(det)) cat("   ", det, "\n") }
}

# In-memory S3, local to this test (as tests/test_avisos.R).
.mem <- new.env()
.s3_preload_cache <- new.env(); .s3_missing_cache <- new.env()
.s3_key <- function(key, client_id = NULL) paste0(client_id, "/", key)
.s3_read_with <- function(key, client_id = NULL) .mem[[paste0(client_id, "/", key)]]
.s3_leer_para_escribir <- function(key, client_id) .mem[[paste0(client_id, "/", key)]]
.s3_write <- function(obj, key, client_id = NULL) assign(paste0(client_id, "/", key), obj, envir = .mem)
crudo <- function(cid) .mem[[paste0(cid, "/", .AVISOS_KEY)]]

# A clock the test moves.
RELOJ <- as.POSIXct("2026-12-18 10:00:00", tz = "UTC")
.ahora <- function() RELOJ
DIA <- 86400
staff <- list(user = "luis", tier = niveles_staff()[1], permisos = permisos_resueltos(niveles_staff()[1]))

ok("0 la omisión es de 7 días", identical(AVISOS_VENCE_AUTO_DIAS, 7L))

CID <- "c1"
id <- avisos_agregar(CID, list(tipo = "automatico", titulo = "x", niveles = niveles_staff(), clave = "t72:sin_evento:a"))
r <- crudo(CID)
ok("1 un automático sin vence nace con ahora + 7 días", isTRUE(all.equal(as.numeric(r$vence[r$id == id]), as.numeric(RELOJ + 7 * DIA))),
   format(r$vence[r$id == id]))
propio <- RELOJ + 2 * DIA
id2 <- avisos_agregar(CID, list(tipo = "automatico", titulo = "y", niveles = niveles_staff(), clave = "umbral:z", vence = propio))
id3 <- avisos_agregar(CID, list(tipo = "publicado", titulo = "p", niveles = niveles_staff()), por = "ana")
r <- crudo(CID)
ok("2 uno con vence propio lo conserva; uno publicado sin vence sigue sin vence",
   isTRUE(all.equal(as.numeric(r$vence[r$id == id2]), as.numeric(propio))) && is.na(r$vence[r$id == id3]))

RELOJ <- RELOJ + 30 * 60
invisible(avisos_agregar(CID, list(tipo = "automatico", titulo = "x", niveles = niveles_staff(), clave = "t72:sin_evento:a", ventana_min = 60)))
r <- crudo(CID); f <- r[r$id == id, ]
ok("3 levantado otra vez dentro de su ventana: contador 2 y los 7 días corren desde ahora",
   f$contador == 2L && isTRUE(all.equal(as.numeric(f$vence), as.numeric(RELOJ + 7 * DIA))), paste(f$contador, format(f$vence)))

# 4: rows stored before this change (no vence).
CID2 <- "c2"
viejo <- .normalizar(data.frame(id = c("v1", "v2", "v3"), tipo = c("automatico", "automatico", "publicado"),
                                titulo = "t", severidad = "atencion", niveles = .json(niveles_staff()),
                                clave = c("t72:sin_evento:a", "t72:sin_evento:b", NA), contador = 1L, creado_por = "sistema",
                                creado = RELOJ - c(10, 2, 30) * DIA, actualizado = RELOJ - c(10, 2, 30) * DIA,
                                vence = as.POSIXct(NA, tz = "UTC"), retirado = FALSE, hechos = "[]",
                                stringsAsFactors = FALSE), .schema_avisos)
assign(paste0(CID2, "/", .AVISOS_KEY), viejo, envir = .mem)
vis <- avisos_visibles(CID2, staff)
ok("4 guardados sin vence: el automático de hace 10 días ya no se ve, el de hace 2 sí, el publicado de hace 30 sí",
   setequal(vis$id, c("v2", "v3")), paste(vis$id, collapse = ","))
ok("4b leer no reescribe el archivo (sigue sin vence)", all(is.na(crudo(CID2)$vence)))
ok("4c avisos_leer da el vence efectivo: actualizado + 7 días",
   isTRUE(all.equal(as.numeric(avisos_leer(CID2)$vence[2]), as.numeric(RELOJ - 2 * DIA + 7 * DIA))))

# 5: T72's alarm, one per hour for 8 days (a new row after each 60-minute window).
CID3 <- "c3"
RELOJ <- as.POSIXct("2026-12-01 00:00:00", tz = "UTC")
for (h in 0:(8 * 24 - 1)) {
  RELOJ <- as.POSIXct("2026-12-01 00:00:00", tz = "UTC") + h * 61 * 60   # 61 minutes apart: past each window
  avisos_agregar(CID3, list(tipo = "automatico", titulo = "Actividad: un guardado sin registro", niveles = niveles_staff(),
                            severidad = "atencion", clave = "t72:sin_evento:networks", ventana_min = 60))
}
n_vivos <- nrow(avisos_visibles(CID3, staff)); n_total <- nrow(crudo(CID3))
ok(sprintf("5 la alarma de T72, una por hora durante 8 días (%d filas): vivas solo las de los últimos 7 días (%d)", n_total, n_vivos),
   n_total == 8L * 24L && n_vivos <= ceiling(7 * 24 * 60 / 61) + 1L && n_vivos < n_total)

cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail))
quit(status = if (.fail) 1L else 0L, save = "no")
