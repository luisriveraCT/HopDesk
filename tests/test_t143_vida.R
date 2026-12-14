# =============================================================================
# tests/test_t143_vida.R
# T143 F1: the Pasivos suppliers' life in Políticas de pago
# (R/pasivos_proveedores.R).
#   A  the read rule (pure): the key is Políticas' partner key; live
#      (active/paused, an overdue one not closed included); 30 days after the
#      last live day; the fallback by updated_at; permanent by the Proveedores
#      catalog (alias, código or name; inactive or expired does not count)
#   B  the hook in modificar_pasivos_liabilities() on S3 in memory: records
#      after a write that worked, never when nothing changed, a failure never
#      takes the liability down (and says no data), rename, two sessions, the
#      table only grows, without the file loaded (fixtures, the emails job)
#   C  the app loads it: global.R (which app.R always sources) and all of R/
#      at once (tests/helpers/cargar_r.R, what shiny's autoload did before
#      R/_disable_autoload.R) both define pasivos_proveedores_registrar --
#      get0() in the hook cannot hide a file that is not loaded
#   D  under a simulated clock (correr_con_reloj(), T123): day 29 and 30 stay,
#      day 31 leaves, a supplier in Proveedores stays on day 200
#   E  the table is written by the tier that writes the liabilities
# Run from project root:  Rscript --vanilla tests/test_t143_vida.R
# =============================================================================
cat("=== test_t143_vida ===\n\n")
source("tests/helpers/t143_base.R")
source("tests/helpers/reloj_simulado.R")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, det = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (r) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L; if (!is.null(det)) cat(det, sep = "\n") }
}
UTC <- function(x) as.POSIXct(x, tz = "UTC")
L <- function(...) .normalize(tibble::tibble(...), .schema_pasivos_liability)
TB <- function(clave, last) tibble::tibble(id = clave, parte_clave = clave, parte = clave, codigo_parte = "",
                                          first_seen = as.Date(last), last_seen = as.Date(last))
fila <- function(v, k) v[v$parte_clave == k, , drop = FALSE]

cat("== A. la regla ==\n")
x <- c("  Banco Uno ", "BANCO UNO", "Dell México", "Dell Mexico", "Dos  espacios", NA, "")
ok("A1 la llave es la de socio de Políticas: tolower(trimws()) (mayúsculas y orillas no cuentan; acentos y espacios internos sí, como allá)",
   identical(pasivos_proveedores_clave(x), tolower(trimws(ifelse(is.na(x), "", x)))) &&
     pasivos_proveedores_clave(x[1]) == pasivos_proveedores_clave(x[2]) &&
     pasivos_proveedores_clave(x[3]) != pasivos_proveedores_clave(x[4]))
ok("A1b la llave vale lo mismo que la unión de policy_engine.R (tolower(trimws(Parte)))",
   any(grepl("tolower(trimws(.data$Parte))", readLines("R/policy_engine.R", warn = FALSE), fixed = TRUE)) &&
     any(grepl("tolower(trimws(.data$parte))", readLines("R/policy_engine.R", warn = FALSE), fixed = TRUE)))

hoy <- as.Date("2027-01-15")
liabs <- L(id = c("v1", "v2", "v3", "c1", "s1"),
           parte = c("Banco Uno", "banco uno ", "Pausado SA", "Cerrado SA", ""),
           codigo_parte = c("BUNO", "", "", "", ""),
           estado = c("active", "active", "paused", "closed", "active"),
           fecha_vence = as.Date(c("2026-06-01", NA, NA, NA, NA)),
           updated_at = UTC(c("2026-10-01 12:00", "2026-11-01 12:00", "2026-10-01 12:00", "2026-12-20 12:00", "2026-10-01 12:00")))
v <- pasivos_proveedores_visibles(liabs, NULL, NULL, hoy)
ok("A2 vivo = active o paused; un vencido sin cerrar sigue vivo; dos filas con la misma llave cuentan 2",
   all(c("banco uno", "pausado sa") %in% v$parte_clave) && fila(v, "banco uno")$n_vivos == 2L &&
     fila(v, "banco uno")$estado == "con_pasivos" && is.na(fila(v, "banco uno")$sale_el))
ok("A3 un pasivo vivo sin parte no aparece", !"" %in% v$parte_clave)
ok("A4 respaldo por updated_at sin fila en la tabla: cerrado el 20/12 (en México), a 26 días sigue y sale el 20/01",
   "cerrado sa" %in% v$parte_clave && identical(fila(v, "cerrado sa")$sale_el, as.Date("2027-01-20")) &&
     fila(v, "cerrado sa")$estado == "saliendo")
ok("A4b el mismo, a 31 días, ya no está", !"cerrado sa" %in% pasivos_proveedores_visibles(liabs, NULL, NULL, as.Date("2027-01-20"))$parte_clave)
ok("A4c un updated_at a las 20:00 de México (02:00 UTC del día siguiente) cuenta el día de México",
   identical(.pasivos_proveedores_dia(UTC("2026-12-21 02:00")), as.Date("2026-12-20")))
tb <- TB("viejo sa", "2026-12-16")
for (d in list(c(29L, TRUE), c(30L, TRUE), c(31L, FALSE))) {
  vv <- pasivos_proveedores_visibles(NULL, tb, NULL, as.Date("2026-12-16") + d[1])
  ok(sprintf("A5 solo en la tabla, last_seen 16/12: día %d %s", d[1], if (d[2]) "sigue" else "sale"),
     ("viejo sa" %in% vv$parte_clave) == as.logical(d[2]))
}
ok("A6 la tabla y el respaldo: manda el más reciente (tabla 01/12, cierre 20/12 -> sale el 20/01)",
   identical(fila(pasivos_proveedores_visibles(liabs, TB("cerrado sa", "2026-12-01"), NULL, hoy), "cerrado sa")$sale_el, as.Date("2027-01-20")))
viejo <- L(id = "p1", parte = "Perma SA", codigo_parte = "PERM", estado = "closed", updated_at = UTC("2025-01-01 12:00"))
prov <- function(...) tibble::tibble(nombre = "x", alias = "", codigo = "", activo = TRUE, activo_hasta = "indefinido")[0, ] |>
  dplyr::bind_rows(tibble::tibble(...))
es_perma <- function(p) { r <- fila(pasivos_proveedores_visibles(viejo, NULL, p, hoy), "perma sa"); nrow(r) == 1L && r$estado == "permanente" }
ok("A7 permanente por alias (sin distinguir mayúsculas)", es_perma(prov(nombre = "Otro", alias = "perm", activo = TRUE)))
ok("A7b permanente por código", es_perma(prov(nombre = "Otro", codigo = "PERM", activo = TRUE)))
ok("A7c permanente por nombre (la misma llave)", es_perma(prov(nombre = "  PERMA SA", activo = TRUE)))
ok("A7d inactivo en Proveedores: no es permanente (y a 2 años, no aparece)",
   !"perma sa" %in% pasivos_proveedores_visibles(viejo, NULL, prov(nombre = "Perma SA", activo = FALSE), hoy)$parte_clave)
ok("A7e con activo_hasta vencido: no es permanente",
   !"perma sa" %in% pasivos_proveedores_visibles(viejo, NULL, prov(nombre = "Perma SA", activo = TRUE, activo_hasta = "2026-12-31"), hoy)$parte_clave)
ok("A7f un proveedor del catálogo que nunca tuvo pasivo no entra a esta lista",
   !"nadie sa" %in% pasivos_proveedores_visibles(viejo, NULL, prov(nombre = "Nadie SA", activo = TRUE), hoy)$parte_clave)
v0 <- pasivos_proveedores_visibles(NULL, NULL, NULL, hoy)
ok("A8 sin nada: tabla vacía con sus columnas",
   is.data.frame(v0) && !nrow(v0) && all(c("parte_clave", "parte", "n_vivos", "permanente", "last_seen", "sale_el", "estado") %in% names(v0)))

cat("== B. el gancho en modificar_pasivos_liabilities ==\n")
LLAVE <- "acme/pasivos_proveedores.rds"
t143_reset()
t143_sembrar(L(id = "l1", parte = "Banco Uno", codigo_parte = "BUNO", estado = "active", updated_at = UTC("2026-11-01 12:00")))
quieto(modificar_pasivos_liabilities("acme", function(f) { f$notas[1] <- "a"; f }))
t <- load_pasivos_proveedores("acme")
ok("B1 un guardado registra la parte viva: first_seen = last_seen = hoy, id = llave",
   nrow(t) == 1L && t$parte_clave == "banco uno" && t$id == "banco uno" && t$parte == "Banco Uno" &&
     t$codigo_parte == "BUNO" && identical(t$last_seen, hoy_en()) && identical(t$first_seen, hoy_en()))
n0 <- .mem_escrituras
quieto(modificar_pasivos_liabilities("acme", function(f) f))
ok("B2 si nada cambió en los pasivos, no se escribe nada (ni la tabla)", .mem_escrituras == n0)
quieto(modificar_pasivos_liabilities("acme", function(f) { f$notas[1] <- "b"; f }))
ok("B2b otro guardado el mismo día: la tabla no cambia (no se reescribe)",
   .mem_escrituras == n0 + 1L)
quieto(modificar_pasivos_liabilities("acme", function(f) { f$parte[1] <- "Banco Nuevo"; f }))
t <- load_pasivos_proveedores("acme")
ok("B3 renombrar la parte: el nombre viejo conserva su fila (last_seen hoy) y el nuevo nace",
   all(c("banco uno", "banco nuevo") %in% t$parte_clave) && all(t$last_seen == hoy_en()))
quieto(modificar_pasivos_liabilities("acme", function(f) { f$estado[1] <- "closed"; f }))
t <- load_pasivos_proveedores("acme")
ok("B4 cerrar el último pasivo: la fila se queda con last_seen = hoy (su último día vivo)",
   identical(t$last_seen[t$parte_clave == "banco nuevo"], hoy_en()))
# A failed write of the table: the liability is saved anyway, said without data.
.mem_falla_escritura <- LLAVE
avisos <- character()
r <- withCallingHandlers(
  tryCatch(capture.output(modificar_pasivos_liabilities("acme", function(f) { f$estado[1] <- "active"; f$parte[1] <- "Banco Tres"; f })), error = function(e) e),
  message = function(m) { avisos <<- c(avisos, conditionMessage(m)); invokeRestart("muffleMessage") })
.mem_falla_escritura <- character()
ok("B5 si la tabla no se puede escribir (parte nueva: sí había que escribirla), el pasivo SÍ se guarda y no hay error",
   !inherits(r, "error") && t143_liabs()$estado[1] == "active" && t143_liabs()$parte[1] == "Banco Tres" &&
     !"banco tres" %in% load_pasivos_proveedores("acme")$parte_clave)
aviso <- grep("[T143]", avisos, fixed = TRUE, value = TRUE)
ok("B5b deja un message de una línea, sin datos (sin la llave ni el texto del error)",
   length(aviso) == 1L && !grepl("acme|pasivos_proveedores.rds|simulated", aviso))
# Two sessions: each one's registrar() rebases on S3 as it is now.
t143_reset()
a <- L(id = "a1", parte = "Uno SA", estado = "active", updated_at = UTC("2026-11-01 12:00"))
b <- L(id = "b1", parte = "Dos SA", estado = "active", updated_at = UTC("2026-11-01 12:00"))
quieto(pasivos_proveedores_registrar("acme", antes = a[0, ], despues = a, hoy = as.Date("2026-12-01")))   # session A
quieto(pasivos_proveedores_registrar("acme", antes = b[0, ], despues = b, hoy = as.Date("2026-12-02")))   # session B, its own copy
quieto(pasivos_proveedores_registrar("acme", antes = a, despues = a, hoy = as.Date("2026-11-30")))       # A late, an older day
t <- load_pasivos_proveedores("acme")
ok("B6 dos sesiones: las dos filas quedan; la de A no baja a un día anterior",
   nrow(t) == 2L && identical(t$last_seen[t$parte_clave == "uno sa"], as.Date("2026-12-01")) &&
     identical(t$last_seen[t$parte_clave == "dos sa"], as.Date("2026-12-02")))
ok("B7 la tabla solo crece: está en .S3_SOLO_CRECEN", "pasivos_proveedores.rds" %in% .S3_SOLO_CRECEN())
# Without R/pasivos_proveedores.R (fixtures by pieces, the emails job):
guarda <- pasivos_proveedores_registrar
rm("pasivos_proveedores_registrar", envir = globalenv())
t143_reset()
t143_sembrar(L(id = "l1", parte = "Banco Uno", estado = "active", updated_at = UTC("2026-11-01 12:00")))
r <- tryCatch(quieto(modificar_pasivos_liabilities("acme", function(f) { f$notas[1] <- "a"; f })), error = function(e) e)
assign("pasivos_proveedores_registrar", guarda, envir = globalenv())
ok("B8 sin el archivo cargado, guardar un pasivo funciona igual y no escribe la tabla",
   !inherits(r, "error") && !exists(LLAVE, envir = .mem, inherits = FALSE) && t143_liabs()$notas[1] == "a")
job <- readLines("scripts/avisos_job.R", warn = FALSE)
ok("B8b el job de avisos carga pasivos_persistence.R (el caso de B8 es real)",
   any(grepl("R/pasivos_persistence.R", job, fixed = TRUE)))

cat("== C. la app lo carga ==\n")
g <- readLines("R/global.R", warn = FALSE)
i_per <- grep('^source\\("R/pasivos_persistence.R"\\)', g); i_pro <- grep('^source\\("R/pasivos_proveedores.R"\\)', g)
ok("C1 global.R carga R/pasivos_proveedores.R (después de pasivos_persistence.R) y su llave está en S3_KEYS",
   length(i_pro) == 1L && length(i_per) == 1L && i_pro > i_per && any(grepl('pasivos_proveedores += "pasivos_proveedores.rds"', g)))
ok("C2 app.R siempre carga global.R", any(grepl('source\\("R/global.R"', readLines("app.R", warn = FALSE))))
source("tests/helpers/aislar_global.R")
r <- callr::r(function(raiz) {
  Sys.unsetenv("HOPDESK_PRODUCTION"); options(hopdesk.sin_s3 = TRUE)
  tryCatch({
    env <- new.env(parent = globalenv())
    source(file.path(raiz, "tests/helpers/cargar_r.R"), local = TRUE)   # PERF19: all of R/, as loadSupport() did
    suppressMessages(suppressWarnings(cargar_r(raiz, renv = env)))
    c(registrar = exists("pasivos_proveedores_registrar", envir = env, mode = "function"),
      visibles = exists("pasivos_proveedores_visibles", envir = env, mode = "function"),
      modificar = exists("modificar_pasivos_liabilities", envir = env, mode = "function"),
      llave = identical(get("S3_KEYS", envir = env)$pasivos_proveedores, "pasivos_proveedores.rds"))
  }, error = function(e) conditionMessage(e))
}, args = list(raiz = normalizePath(".", winslash = "/")))
ok("C3 con todo R/ cargado de una vez (cargar_r): la función del gancho, la regla y la llave existen",
   is.logical(r) && all(r), det = paste(r, collapse = " "))

cat("== D. con el reloj simulado ==\n")
for (caso in list(list("2026-12-30 10:00", "0", "día 29"), list("2026-12-31 23:30", "0", "día 30 (23:30 de México)"),
                  list("2027-01-01 07:00", "0", "día 31"), list("2027-06-19 10:00", "1", "día 200, dado de alta"))) {
  Sys.setenv(T143_ALTA = caso[[2]])
  r <- correr_con_reloj("tests/helpers/t143_vida_reloj.R", caso[[1]])
  ok(sprintf("D %s: R1-R3 pasan en su proceso", caso[[3]]), r$estado == 0L && any(grepl("3 passed, 0 failed", r$salida)),
     det = grep("PASS|FAIL|reloj:|ERROR", r$salida, value = TRUE))
}
Sys.unsetenv("T143_ALTA")

cat("== E. quién la escribe ==\n")
tr <- parse("R/tier_registry.R", keep.source = FALSE)
for (e in tr) if (is.call(e) && identical(as.character(e[[1]]), "<-") && identical(as.character(e[[2]]), "HD_ARCHIVOS_TESORERIA")) eval(e)
ok("E1 la escribe el mismo nivel que escribe los pasivos (HD_ARCHIVOS_TESORERIA)",
   identical(unname(HD_ARCHIVOS_TESORERIA["pasivos_proveedores.rds"]), unname(HD_ARCHIVOS_TESORERIA["pasivos_liabilities.rds"])))

cat("== F. sin tocar S3 si ya está al día (Velocidad) ==\n")
# Counts the reads and writes of THIS table that reach the store.
lecturas <- 0L; escrituras <- 0L
.mem_leer_orig <- .mem_leer; .mem_escribir_orig <- .mem_escribir
.mem_leer <- function(object) { if (identical(object, LLAVE)) lecturas <<- lecturas + 1L; .mem_leer_orig(object) }
.mem_escribir <- function(object, valor) { if (identical(object, LLAVE)) escrituras <<- escrituras + 1L; .mem_escribir_orig(object, valor) }
cuenta <- function(expr) { l0 <- lecturas; e0 <- escrituras; force(expr); c(lee = lecturas - l0, escribe = escrituras - e0) }
guardar <- function(f) quieto(modificar_pasivos_liabilities("acme", f))
t143_reset()
t143_sembrar(L(id = "l1", parte = "Banco Uno", codigo_parte = "BUNO", estado = "active", updated_at = UTC("2026-11-01 12:00")))
c1 <- cuenta(guardar(function(f) { f$notas[1] <- "a"; f }))
c2 <- cuenta(guardar(function(f) { f$notas[1] <- "b"; f }))
ok("F1 al día: el segundo guardado del día no lee ni escribe la tabla (el primero sí la escribió)",
   c1[["escribe"]] == 1L && c1[["lee"]] >= 1L && all(c2 == 0L) && t143_liabs()$notas[1] == "b",
   det = paste("primero", paste(c1, collapse = "/"), "segundo", paste(c2, collapse = "/")))
t143_olvidar()
c3 <- cuenta(guardar(function(f) { f$notas[1] <- "c"; f }))
ok("F1b sin el salto (memoria vacía) el mismo guardado lee la tabla 1 vez y no escribe: el salto ahorra 1 lectura por guardado",
   c3[["lee"]] == 1L && c3[["escribe"]] == 0L, det = paste(c3, collapse = "/"))
c4 <- cuenta(quieto(pasivos_proveedores_registrar("acme", antes = t143_liabs()[0, ], despues = t143_liabs(), hoy = hoy_en() + 1L)))
ok("F2 memoria vieja (otro día): lee y escribe; last_seen pasa al día nuevo",
   c4[["lee"]] == 1L && c4[["escribe"]] == 1L &&
     identical(load_pasivos_proveedores("acme")$last_seen[1], hoy_en() + 1L), det = paste(c4, collapse = "/"))
t143_sembrar(L(id = "l2", parte = "Nuevo SA", estado = "active", updated_at = UTC("2026-11-01 12:00")), agregar = TRUE)
c5 <- cuenta(guardar(function(f) { f$notas[f$id == "l2"] <- "n"; f }))
ok("F2b una parte nueva el mismo día: lee y escribe, y nace su fila",
   c5[["lee"]] == 1L && c5[["escribe"]] == 1L && "nuevo sa" %in% load_pasivos_proveedores("acme")$parte_clave,
   det = paste(c5, collapse = "/"))
c6 <- cuenta(guardar(function(f) { f$codigo_parte[f$id == "l1"] <- "BUNO2"; f }))
t <- load_pasivos_proveedores("acme")
ok("F3 cambio de código el mismo día: escribe el código nuevo",
   c6[["escribe"]] == 1L && t$codigo_parte[t$parte_clave == "banco uno"] == "BUNO2", det = paste(c6, collapse = "/"))
c7 <- cuenta(guardar(function(f) { f$parte[f$id == "l1"] <- "BANCO UNO"; f }))
t <- load_pasivos_proveedores("acme")
ok("F3b cambio de parte con la misma llave el mismo día: escribe el nombre nuevo",
   c7[["escribe"]] == 1L && t$parte[t$parte_clave == "banco uno"] == "BANCO UNO", det = paste(c7, collapse = "/"))
# The session-start preload (app.R) after a process restart: memory empty.
t143_olvidar()
assign(LLAVE, quieto(.s3_leer_para_escribir(S3_KEYS$pasivos_proveedores, "acme")), envir = .s3_preload_cache)
c8 <- cuenta(guardar(function(f) { f$notas[1] <- "d"; f }))
ok("F4 proceso nuevo con la tabla precargada al día: el guardado no lee ni escribe la tabla",
   all(c8 == 0L), det = paste(c8, collapse = "/"))
t143_olvidar()
pre <- load_pasivos_proveedores("acme"); pre$last_seen <- hoy_en() - 1L
assign(LLAVE, pre, envir = .s3_preload_cache)
c9 <- cuenta(guardar(function(f) { f$notas[1] <- "e"; f }))
ok("F4b precarga vieja (last_seen de ayer): sí lee (la escritura estricta de siempre)",
   c9[["lee"]] == 1L, det = paste(c9, collapse = "/"))
guarda_mem <- .pasivos_proveedores_memoria
rm(".pasivos_proveedores_memoria", envir = globalenv())
c10 <- cuenta(guardar(function(f) { f$notas[1] <- "g"; f }))
c11 <- cuenta(guardar(function(f) { f$notas[1] <- "h"; f }))
assign(".pasivos_proveedores_memoria", guarda_mem, envir = globalenv())
ok("F5 sin la memoria cargada (fixtures por piezas): cada guardado lee, como antes, y no truena",
   c10[["lee"]] == 1L && c11[["lee"]] == 1L && t143_liabs()$notas[1] == "h", det = paste(c10, c11, collapse = "/"))
.mem_leer <- .mem_leer_orig; .mem_escribir <- .mem_escribir_orig
ok("F6 la zona del día es la de omisión del proyecto (CM27), no un texto fijo",
   identical(formals(.pasivos_proveedores_dia)$zona, quote(ZONA_OMISION)))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
