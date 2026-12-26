# =============================================================================
# tests/test_asesor_contexto.R -- the advisor's context notes
# (R/asesor_contexto.R, E2_asesor_contexto_bitacora_paso0.md §1). In-memory S3.
#   1  the text check: terms at the start of a word, accents and case; "sin
#      embargo" is not legal; emails, RFC, accounts and fiscal folios
#   2  proposing: permission, empty, too long, a flagged text, no
#      counterparty, a bad frequency; a second draft of one counterparty (its
#      legal form written another way) is a new version of the same note
#   3  approving: another person only (case and spaces ignored), permission,
#      12 months in force, the previous approved one replaced, the cap of 30
#   4  rejecting, withdrawing, deleting (every version's text emptied)
#   5  the notes in force: expired and withdrawn ones out, general first
#   6  the advisor's block: coded (no real name), categories from outside,
#      the cap leaves notes out and counts them
#   7  S3: <cid>/asesor/contexto.rds, strict read, no note text anywhere else
#   8  the permissions' default tiers
# Run from project root:  Rscript tests/test_asesor_contexto.R
# =============================================================================
cat("=== test_asesor_contexto ===\n\n")
source("tests/helpers/asesor_base.R")

T0 <- as.POSIXct("2026-12-25 18:00", tz = "UTC")
ANA  <- usuario_de("finance", user = "ana")                          # writes, does not approve
BETO <- usuario_de("admin", user = "beto")                           # writes and approves
COMPRAS <- usuario_de("compras", user = "carla")
VACIA <- .schema_asesor_contexto()
err <- function(expr) tryCatch({ expr; NA_character_ }, asesor_contexto_error = function(e) conditionMessage(e))
CAT <- list(contrapartes = CONTRAPARTES, empresas = data.frame(nombre = character(), iniciales = character(), rfc = character()))

cat("== 1. Revision del texto ==\n")
R <- function(x) asesor_contexto_revisar(x)$tipo
ok("1.1 texto de operacion: sin hallazgos", !length(R("Se paga los martes; el diesel se provisiona el lunes.")))
ok("1.2 'morosos' es un juicio (inicio de palabra)", identical(R("Son morosos desde marzo"), "juicio"))
ok("1.3 acentos y mayusculas: 'LITIGIÓ' es legal", identical(R("La empresa LITIGIÓ con otro"), "legal"))
ok("1.4 'sin embargo' no es legal", !length(R("Sin embargo, se paga el lunes.")))
ok("1.5 ingles: 'unreliable' es juicio", identical(R("Supplier is unreliable"), "juicio"))
ok("1.6 correo, RFC, CLABE y folio fiscal", setequal(R(paste(CORREO, "AFB010101AB1", CLABE, UUID)), c("correo", "rfc", "numero", "folio")))
ok("1.7 un termino dentro de otra palabra no cuenta ('diamantes' no es 'amante')", !length(R("Compra de diamantes industriales")))
m <- asesor_contexto_revisar_texto(asesor_contexto_revisar("Es moroso"))
ok("1.8 el mensaje nombra el termino", grepl("moros", m) && nzchar(m))

cat("\n== 2. Proponer ==\n")
ok("2.1 sin permiso: error", !is.na(err(asesor_contexto_proponer(VACIA, COMPRAS, "general", "Pagos los martes", ahora = T0))))
ok("2.2 vacia: error", identical(err(asesor_contexto_proponer(VACIA, ANA, "general", "   ", ahora = T0)), tr("comun.asesor.contexto.error.vacia")))
ok("2.3 nota de 501: error; general de 1500: bien",
   !is.na(err(asesor_contexto_proponer(VACIA, ANA, "contraparte", strrep("a", 501), contraparte = CP$nombre[1], ahora = T0))) &&
   is.na(err(asesor_contexto_proponer(VACIA, ANA, "general", strrep("a", 1500), ahora = T0))))
e <- err(asesor_contexto_proponer(VACIA, ANA, "contraparte", "Es mal pagador", contraparte = CP$nombre[1], ahora = T0))
ok("2.4 texto marcado: error que nombra el termino", !is.na(e) && grepl("mal pagador", e))
ok("2.5 sin contraparte: error", !is.na(err(asesor_contexto_proponer(VACIA, ANA, "contraparte", "Factura cada semana", ahora = T0))))
ok("2.6 frecuencia que no existe: error",
   !is.na(err(asesor_contexto_proponer(VACIA, ANA, "contraparte", "Factura", contraparte = CP$nombre[1], frecuencia = "diaria", ahora = T0))))
d1 <- asesor_contexto_proponer(VACIA, ANA, "contraparte", "  Factura el diesel cada semana.  ", contraparte = CP$nombre[1],
                               frecuencia = "semanal", ahora = T0)
ok("2.7 borrador: texto recortado, llave del asesor, autor y hora",
   nrow(d1) == 1L && d1$estado == "borrador" && d1$texto == "Factura el diesel cada semana." &&
   d1$contraparte_llave == asesor_llave_nombre(CP$nombre[1]) && d1$autor == "ana" && d1$version == 1L &&
   identical(as.numeric(d1$creada_en), as.numeric(T0)))
d2 <- asesor_contexto_proponer(d1, ANA, "contraparte", "Factura cada semana.", contraparte = "Aceros Ficticios del Bajio S.A. de C.V.", ahora = T0)
ok("2.8 la misma contraparte con su razon social escrita distinto: misma nota, version 2; el borrador previo se reemplaza",
   nrow(d2) == 2L && length(unique(d2$nota_id)) == 1L && d2$version[2] == 2L && d2$estado[1] == "reemplazada" && d2$estado[2] == "borrador")

cat("\n== 3. Aprobar ==\n")
id2 <- d2$id[2]
ok("3.1 el autor no aprueba (mayusculas y espacios no cuentan)",
   identical(err(asesor_contexto_aprobar(d2, id2, usuario_de("admin", user = " ANA "), ahora = T0)), tr("comun.asesor.contexto.error.mismo_autor")))
ok("3.2 sin permiso de aprobar: error", !is.na(err(asesor_contexto_aprobar(d2, id2, usuario_de("finance", user = "otro"), ahora = T0))))
a2 <- asesor_contexto_aprobar(d2, id2, BETO, ahora = T0)
ok("3.3 aprobada por otra persona: vigente 12 meses",
   a2$estado[2] == "aprobada" && a2$aprobador[2] == "beto" &&
   abs(as.numeric(difftime(a2$vigente_hasta[2], T0, units = "days")) - 365) < 1e-9)
d3 <- asesor_contexto_proponer(a2, ANA, "contraparte", "Factura cada semana; se provisiona el lunes.", contraparte = CP$nombre[1], ahora = T0 + 60)
ok("3.4 editar no quita la aprobada hasta aprobar la nueva", sum(d3$estado == "aprobada") == 1L && d3$version[3] == 3L)
a3 <- asesor_contexto_aprobar(d3, d3$id[3], BETO, ahora = T0 + 120)
ok("3.5 al aprobar la nueva, la anterior queda reemplazada", identical(a3$estado, c("reemplazada", "reemplazada", "aprobada")))
ok("3.6 una que ya no es borrador no se aprueba", !is.na(err(asesor_contexto_aprobar(a3, a3$id[3], BETO, ahora = T0))))
muchas <- VACIA
for (k in seq_len(ASESOR_CONTEXTO_MAX_VIGENTES)) {
  muchas <- asesor_contexto_proponer(muchas, ANA, "contraparte", "Factura mensual.", contraparte = paste("Proveedor Inventado", k), ahora = T0)
  muchas <- asesor_contexto_aprobar(muchas, muchas$id[nrow(muchas)], BETO, ahora = T0)
}
m31 <- asesor_contexto_proponer(muchas, ANA, "contraparte", "Factura mensual.", contraparte = "Proveedor Inventado 31", ahora = T0)
ok("3.7 con 30 vigentes, la 31 no se aprueba", !is.na(err(asesor_contexto_aprobar(m31, m31$id[nrow(m31)], BETO, ahora = T0))))
m30 <- asesor_contexto_proponer(muchas, ANA, "contraparte", "Factura quincenal.", contraparte = "Proveedor Inventado 3", ahora = T0)
ok("3.8 una version nueva de una de las 30 si se aprueba", is.na(err(asesor_contexto_aprobar(m30, m30$id[nrow(m30)], BETO, ahora = T0))))

cat("\n== 4. Rechazar, retirar, borrar ==\n")
r <- asesor_contexto_rechazar(d1, d1$id, BETO, motivo = "Falta la fecha", ahora = T0)
ok("4.1 rechazar: estado, quien y motivo", r$estado == "rechazada" && r$retirada_por == "beto" && r$motivo == "Falta la fecha")
ok("4.2 rechazar pide permiso de aprobar", !is.na(err(asesor_contexto_rechazar(d1, d1$id, ANA, ahora = T0))))
w <- asesor_contexto_retirar(a3, a3$nota_id[1], ANA, ahora = T0)
ok("4.3 retirar: deja de estar vigente y conserva el texto", !nrow(asesor_contexto_vigentes(w, T0)) && all(nzchar(w$texto)))
b <- asesor_contexto_borrar(a3, a3$nota_id[1], BETO, ahora = T0)
ok("4.4 borrar: el texto de TODAS las versiones queda vacio; quien y cuando quedan",
   all(b$texto == "") && all(b$estado == "borrada") && all(b$retirada_por == "beto"))
ok("4.5 borrar pide permiso de aprobar", !is.na(err(asesor_contexto_borrar(a3, a3$nota_id[1], ANA, ahora = T0))))
ok("4.6 una nota nueva de la misma contraparte despues de borrar empieza otra nota",
   { n <- asesor_contexto_proponer(b, ANA, "contraparte", "Factura cada semana.", contraparte = CP$nombre[1], ahora = T0)
     n$nota_id[nrow(n)] != a3$nota_id[1] })

cat("\n== 5. Vigentes ==\n")
g <- asesor_contexto_proponer(a3, ANA, "general", "Los pagos a proveedores se programan martes y jueves.", ahora = T0)
g <- asesor_contexto_aprobar(g, g$id[nrow(g)], BETO, ahora = T0 + 300)
v <- asesor_contexto_vigentes(g, T0 + 400)
ok("5.1 la general primero", identical(v$tipo, c("general", "contraparte")))
ok("5.2 vencida a los 12 meses", !nrow(asesor_contexto_vigentes(g, T0 + 366 * 86400)))

cat("\n== 6. Bloque del asesor ==\n")
tabla <- asesor_tabla_nueva()
ok("6.1 sin notas: NULL", is.null(asesor_contexto_bloque(VACIA, T0, tabla, CAT)))
g2 <- asesor_contexto_proponer(g, ANA, "contraparte", paste("Se paga junto con", CP$nombre[2], "el mismo dia."), contraparte = CP$nombre[3], ahora = T0)
g2 <- asesor_contexto_aprobar(g2, g2$id[nrow(g2)], BETO, ahora = T0 + 500)
blq <- asesor_contexto_bloque(g2, T0 + 600, tabla, CAT, categorias_de = function(ll) if (ll == asesor_llave_nombre(CP$nombre[1])) "Combustible" else character())
ok("6.2 ningun nombre real de contraparte sale", !any(vapply(CP$nombre[1:3], function(n) grepl(asesor_llave_nombre(n), asesor_normalizar(blq$texto), fixed = TRUE), TRUE)),
   blq$texto)
ok("6.3 cada nota con su codigo, el mismo de la tabla de la conversacion",
   grepl(asesor_codigo(tabla, "C", CP$nombre[1]), blq$texto, fixed = TRUE) &&
   grepl(asesor_codigo(tabla, "C", CP$nombre[3]), blq$texto, fixed = TRUE) &&
   grepl(asesor_codigo(tabla, "C", CP$nombre[2]), blq$texto, fixed = TRUE))
ok("6.4 encabezado, general y categorias del catalogo",
   startsWith(blq$texto, ASESOR_CONTEXTO_ENCABEZADO) && grepl("martes y jueves", blq$texto) &&
   grepl("categorias: Combustible", blq$texto, fixed = TRUE) && length(blq$incluidas) == 3L && blq$omitidas == 0L)
ok("6.5 'Por contraparte' una sola vez", lengths(regmatches(blq$texto, gregexpr("Por contraparte", blq$texto))) == 1L)
corto <- asesor_contexto_bloque(g2, T0 + 600, asesor_tabla_nueva(), CAT, tope = nchar(ASESOR_CONTEXTO_ENCABEZADO) + 80L)
ok("6.6 con tope chico: la general entra, las demas se cuentan como omitidas",
   length(corto$incluidas) == 1L && corto$omitidas == 2L && nchar(corto$texto) <= nchar(ASESOR_CONTEXTO_ENCABEZADO) + 80L)

cat("\n== 7. S3 ==\n")
CID <- "cliente-prueba"
FULL <- .s3_key(ASESOR_CONTEXTO_LLAVE, client_id = CID)
ok("7.1 sin archivo: tabla vacia (no error)", nrow(q(asesor_contexto_leer(CID))) == 0L)
TXT <- "Las cuotas se pagan el dia cinco de cada mes."
EV <- NULL
.w_orig <- .s3_write
.s3_write <- function(...) { a <- list(...); EV <<- a$evento; .w_orig(...) }
invisible(q(asesor_contexto_guardar(CID, ANA, "asesor_contexto_proponer", function(df)
  asesor_contexto_proponer(df, ANA, "contraparte", TXT, contraparte = CP$nombre[4], ahora = T0))))
.s3_write <- .w_orig
x <- q(asesor_contexto_leer(CID))
ok("7.2 se guarda en <cliente>/asesor/contexto.rds", grepl("^cliente-prueba/asesor/contexto\\.rds$", FULL) &&
   !is.null(get0(FULL, envir = .mem, inherits = FALSE)) && nrow(x) == 1L && x$texto == TXT)
ok("7.3 la escritura lleva su evento (usuario, accion) y el registro no copia el texto de la nota",
   identical(EV$usuario, "ana") && identical(EV$accion, "asesor_contexto_proponer") && identical(EV$modulo, "asesor") &&
   !grepl(TXT, paste(utils::capture.output(str(EV, nchar.max = 1e5)), collapse = " "), fixed = TRUE))
assign(".mem_falla", c(.mem_falla, FULL), envir = globalenv())
ok("7.4 lectura fallida: error, nunca tabla vacia", inherits(tryCatch(q(asesor_contexto_leer(CID)), error = function(e) e), "error"))
assign(".mem_falla", setdiff(.mem_falla, FULL), envir = globalenv())
ok("7.5 sin client_id: error", inherits(tryCatch(asesor_contexto_leer(""), error = function(e) e), "error"))

cat("\n== 8. Permisos por nivel ==\n")
P <- function(t, k) puede(usuario_de(t), k)
ok("8.1 escribir: finance, admin, dev, hopdesk; no analysis ni compras",
   all(vapply(c("finance", "admin", "dev", "hopdesk"), P, TRUE, k = "can_edit_asesor_contexto")) &&
   !any(vapply(c("analysis", "compras"), P, TRUE, k = "can_edit_asesor_contexto")))
ok("8.2 aprobar: admin, dev, hopdesk; no finance",
   all(vapply(c("admin", "dev", "hopdesk"), P, TRUE, k = "can_approve_asesor_contexto")) && !P("finance", "can_approve_asesor_contexto"))

terminar_prueba("test_asesor_contexto")
