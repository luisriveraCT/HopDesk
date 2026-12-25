# =============================================================================
# tests/test_asesor_codigos.R -- the advisor's conversation codes
# (R/asesor_codigos.R, ASESOR_IA_paso1 §5.1-§5.3). Synthetic data only.
#   1  codes: in order of first sight, stable, one per normalized name;
#      NA/empty is NA; P keys are not normalized; asesor_valor()
#   2  the question: a known name to its code (longest first, legal suffix
#      taken along), a company of the client to its initials, a known RFC to
#      its code, an unknown RFC / a CLABE / an email / a UUID hidden; short
#      names never match; nothing real left (mutant: without the coding the
#      check fails)
#   3  translation back: known codes to the real value, unknown codes stay
#   4  the HTML: escaped, only bold and line breaks
# Run from project root:  Rscript tests/test_asesor_codigos.R
# =============================================================================
cat("=== test_asesor_codigos ===\n\n")
source("tests/helpers/asesor_base.R")

cat("== 1. Codigos ==\n")
t <- asesor_tabla_nueva()
a <- asesor_codigo(t, "C", "Aceros Ficticios del Bajio SA de CV")
b <- asesor_codigo(t, "C", "Transportes Inventados SAPI de CV")
ok("1.1 en orden de primera vista", identical(c(a, b), c("C0001", "C0002")))
ok("1.2 el mismo nombre (otra escritura, con o sin razon social) da el mismo codigo",
   identical(asesor_codigo(t, "C", c("  aceros ficticios del bajío, s.a. de c.v. ", "ACEROS FICTICIOS DEL BAJIO")), c("C0001", "C0001")))
ok("1.3 NA y vacio dan NA y no gastan codigo",
   identical(asesor_codigo(t, "C", c(NA, "", "  ")), rep(NA_character_, 3)) && identical(asesor_codigo(t, "C", "Otro"), "C0003"))
ok("1.4 RFC con su propia serie", identical(asesor_codigo(t, "R", "afb010101ab1"), "R0001"))
ok("1.5 P: la llave no se normaliza y se ve el nombre dado",
   identical(asesor_codigo(t, "P", "L1", ver = NOMBRE_PASIVO), "P001") && identical(asesor_codigo(t, "P", "l1"), "P002") &&
   identical(asesor_valor(t, "P001"), NOMBRE_PASIVO) && identical(asesor_valor(t, "P001", "orig"), "L1"))
ok("1.6 asesor_valor: ver y orig; desconocido o mal formado es NULL",
   identical(asesor_valor(t, "C0001"), "Aceros Ficticios del Bajio SA de CV") && identical(asesor_valor(t, "R0001", "orig"), "afb010101ab1") &&
   is.null(asesor_valor(t, "C0099")) && is.null(asesor_valor(t, "X0001")) && is.null(asesor_valor(t, NULL)))

cat("\n== 2. La pregunta ==\n")
t <- asesor_tabla_nueva()
cod <- function(x) asesor_codificar_pregunta(x, t, CATALOGO)$texto
r1 <- cod("¿Cuánto le debo a Aceros Ficticios del Bajio S.A. de C.V. y a Transportes Inventados?")
ok("2.1 nombres conocidos a codigo, con el sufijo de razon social", grepl("C0001", r1) && grepl("C0002", r1) &&
     !grepl("Aceros|Transportes|S\\.A\\.|C\\.V\\.", r1), r1)
ok("2.2 el texto alrededor queda igual", startsWith(r1, "¿Cuánto le debo a C0001") && endsWith(r1, "C0002?"), r1)
r2 <- cod("Saldo de Norte Sintetico y de Puerto Logistica Sintetica SA de CV")
ok("2.3 empresa del cliente a sus iniciales", grepl("NRS", r2) && grepl("PLS", r2) && !grepl("Sintetic", r2), r2)
r3 <- cod("RFC AFB010101AB1 y el desconocido XYZ991231ZZ9")
ok("2.4 RFC conocido a codigo R, desconocido tapado",
   grepl("R0001", r3) && grepl(tr("comun.asesor.tapado.rfc"), r3, fixed = TRUE) && !grepl("XYZ991231ZZ9|AFB010101AB1", r3), r3)
r4 <- cod(paste("La CLABE", CLABE, "y la cuenta 0123 4567 8901, correo", CORREO, "folio", UUID))
ok("2.5 CLABE, cuenta con espacios, correo y UUID tapados",
   !length(datos_reales_en(r4)) && !grepl("[0-9]{10}", gsub("[ -]", "", r4)) &&
   grepl(tr("comun.asesor.tapado.correo"), r4, fixed = TRUE) && grepl(tr("comun.asesor.tapado.folio"), r4, fixed = TRUE), r4)
r5 <- cod("Grupo Imaginario Delta y Grupo Imaginario")
ok("2.6 el nombre mas largo gana; el pedazo suelto no es ese nombre", grepl("^C0003", r5) && grepl("Grupo Imaginario$", r5), r5)
ok("2.7 montos y fechas no se tocan", identical(cod("Pagos de 150,000 MXN el 2026-12-24"), "Pagos de 150,000 MXN el 2026-12-24"))
cat2 <- list(contrapartes = data.frame(nombre = c("AB", "Uno"), rfc = NA_character_, stringsAsFactors = FALSE),
             empresas = CATALOGO$empresas[0, ])
ok("2.8 nombres de menos de 3 letras nunca se buscan",
   identical(asesor_codificar_pregunta("AB y Uno", asesor_tabla_nueva(), cat2)$texto, "AB y C0001"))
ok("2.9 palabra completa: un nombre dentro de otra palabra no cuenta",
   identical(asesor_codificar_pregunta("Unos dias", asesor_tabla_nueva(), cat2)$texto, "Unos dias"))
todas <- paste(CONTRAPARTES$nombre, CONTRAPARTES$rfc, CLABE, CORREO, UUID, collapse = " ; ")
ok("2.10 guardian: ningun dato real sobrevive a la codificacion", !length(datos_reales_en(cod(todas))),
   paste(datos_reales_en(cod(todas)), collapse = ", "))
ok("2.11 mutante: sin codificar, el guardian SI encuentra datos reales", length(datos_reales_en(todas)) >= 5L)
ok("2.12 vacio o NA no truena", identical(cod(""), "") && identical(cod(NA), ""))

cat("\n== 3. Traducir de regreso ==\n")
ok("3.1 codigos conocidos al dato real; desconocidos se quedan",
   identical(asesor_traducir("C0001 debe; C0099 no existe; R0001.", t),
             paste0(CONTRAPARTES$nombre[1], " debe; C0099 no existe; AFB010101AB1.")))
ok("3.2 texto sin codigos igual", identical(asesor_traducir("Sin nada", t), "Sin nada"))

cat("\n== 4. HTML ==\n")
h <- as.character(asesor_texto_html("<script>x</script> **1,000 MXN**\nlinea 2"))
ok("4.1 escapa, negritas y saltos", grepl("&lt;script&gt;", h, fixed = TRUE) && !grepl("<script>", h, fixed = TRUE) &&
     grepl("<strong>1,000 MXN</strong>", h, fixed = TRUE) && grepl("<br>linea 2", h, fixed = TRUE))

terminar_prueba("test_asesor_codigos")
