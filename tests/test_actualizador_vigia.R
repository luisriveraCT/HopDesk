# =============================================================================
# tests/test_actualizador_vigia.R
# El vigía del actualizador (tareas/ACTUALIZADOR_fase2_aviso2h_paso0.md):
# R/actualizador.R (actualizador_vigia_*) y scripts/actualizador_vigia_job.R,
# con S3 en memoria (tests/helpers/s3_memoria.R, que restaura aws.s3 al salir).
#   V   las reglas: quién está callado, cuándo se avisa, se repite o se retira
#   J   el job: lectura estricta, modo prueba, marker, registro público,
#       conflicto en el estado
#   H   la huella cambiada: _negados/ de la puerta, el aviso y su precedencia
#   W   el paso de notificaciones.yml
# Mutantes al final: cada uno debe hacer fallar al menos un caso.
# Desde la raíz del repo: Rscript --vanilla tests/test_actualizador_vigia.R
# =============================================================================
cat("=== test_actualizador_vigia ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

source("tests/helpers/s3_memoria.R")
source("scripts/actualizador_vigia_job.R")   # cargado: su bloque principal no corre
suppressMessages(vigia_cargar())

EQ1 <- "eq_00000000000000a1"   # la VPS
EQ2 <- "eq_00000000000000b2"   # una laptop (modo usuario)
EQ3 <- "eq_00000000000000c3"   # otra VPS de otro usuario
T0  <- as.POSIXct("2026-12-23 12:00:00", tz = "UTC")
hrs <- function(h) T0 + h * 3600
iso <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
corrida <- function(t, s = "ab12cd") paste0(format(t, "%Y%m%dT%H%M%SZ", tz = "UTC"), "_", s)
poner_json <- function(key, x)
  assign(key, .mem_bytes(charToRaw(enc2utf8(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"))))), envir = .mem)
ficha <- function(cid, eq, usuario = "ana", alta = hrs(-48))
  poner_json(sprintf("%s/erp_entrante/_equipos/%s.json", cid, eq),
             list(id_equipo = eq, cliente = cid, usuario = usuario, alta = iso(alta)))
reporte <- function(cid, eq, t, modo = "servidor", estados = "ok", nombre = "VPS-NRS", s = "ab12cd")
  poner_json(sprintf("%s/erp_entrante/%s/%s_reporte.json", cid, eq, corrida(t, s)),
             list(version = 1, cliente = cid, id_equipo = eq, corrida = corrida(t, s), inicio = iso(t - 10), fin = iso(t),
                  huella = list(nombre_equipo = nombre, usuario_windows = "svc-hopdesk"),
                  version_actualizador = "1.1.0", modo_tarea = modo,
                  objetivos = lapply(estados, function(e) list(id_conexion = "c_1", empresa = "NG", estado = e,
                                                               filas = list(AR = 1, AP = 1), seg = 1, error = NULL)),
                  subida_datos = "ok"))
revocar <- function(cid, equipos = character(), usuarios = character())
  poner_json(paste0(cid, "/actualizador/revocados.json"), list(version = 1, equipos = I(equipos), usuarios = I(usuarios)))
plantar <- function() {
  s3_memoria_reset()
  assign("hd-admin/client_registry.rds",
         data.frame(client_id = c("alfa", "beta"), status = c("active", "active"), stringsAsFactors = FALSE), envir = .mem)
  revocar("alfa"); revocar("beta")
  ficha("alfa", EQ1)
}
correr <- function(ahora, prueba = FALSE) invisible(vigia_correr(ahora = ahora, prueba = prueba))
cuenta <- function(l, ev) as.integer(sub(".*=", "", grep(paste0("^", ev, "="), l, value = TRUE)))
avisos <- function(cid) get0(paste0(cid, "/avisos/avisos.rds"), envir = .mem, inherits = FALSE)
de_vigia <- function(cid) { a <- avisos(cid); if (is.null(a)) a else a[grepl("^actualizador_sin_datos\\|", a$clave), , drop = FALSE] }
estado <- function(cid = "alfa") get0(paste0(cid, "/", ACTUALIZADOR_VIGIA_KEY), envir = .mem, inherits = FALSE)
# La fila de un equipo en el estado (el estado también guarda la marca de _negados/).
fila_eq <- function(cid = "alfa", eq = EQ1) { e <- estado(cid); if (is.null(e)) e else e[e$id_equipo == eq, , drop = FALSE] }
vivos <- function(cid) { a <- de_vigia(cid); if (is.null(a)) 0L else sum(!(a$retirado %in% TRUE)) }

# ── V. Las reglas ────────────────────────────────────────────────────────────
cat("== V. Las reglas ==\n")
plantar(); reporte("alfa", EQ1, hrs(-0.5))
l <- correr(T0)
ok("V1 VPS con un ok hace 30 min: ni aviso ni retiro, y su estado queda anotado",
   cuenta(l, "callados") == 0L && !NROW(de_vigia("alfa")) && cuenta(l, "vigilados") == 1L &&
     identical(fila_eq()$modo, "servidor") && identical(fila_eq()$ultimo_estado, "ok"))

plantar(); reporte("alfa", EQ1, hrs(-2 - 5 / 60))
l <- correr(T0)
a_c <- de_vigia("alfa"); a_s <- de_vigia("hd-admin")
ok("V2 VPS con su último ok hace 2 h 05 min: un aviso al cliente (permiso can_download_updater, a Usuarios) y uno al staff",
   cuenta(l, "callados") == 1L && cuenta(l, "aviso_escrito") == 1L &&
     NROW(a_c) == 1L && identical(a_c$permiso, "can_download_updater") && identical(a_c$enlace, "TIERS") &&
     NROW(a_s) == 1L && setequal(jsonlite::fromJSON(a_s$niveles), niveles_staff()) &&
     identical(a_c$clave, a_s$clave) && grepl(iso(hrs(-2 - 5 / 60)), a_c$clave, fixed = TRUE))
ok("V2b el texto nombra el equipo y cuánto hace (sin hora formateada), sin el id ni el usuario de Windows",
   grepl("VPS-NRS", a_c$titulo, fixed = TRUE) && grepl("desde hace 2 h.", a_c$cuerpo, fixed = TRUE) &&
     !grepl("[0-9]{1,2}:[0-9]{2}", a_c$cuerpo) &&
     grepl("no ha corrido", a_c$cuerpo, fixed = TRUE) && !grepl("svc-hopdesk|eq_", paste(a_c$titulo, a_c$cuerpo)) &&
     grepl("alfa", a_s$titulo, fixed = TRUE))
ok("V2c «hace N h» en horas enteras; menos de 1 h dice «hace menos de 1 h»",
   identical(.act_vigia_hace(T0 - 30 * 60, T0), "hace menos de 1 h") &&
     identical(.act_vigia_hace(T0 - 26.9 * 3600, T0), "hace 26 h") &&
     identical(.act_vigia_hace(as.POSIXct(NA, tz = "UTC"), T0), "hace menos de 1 h"))

l <- correr(T0 + 15 * 60)
ok("V3 la vuelta siguiente, todavía callado: ningún aviso nuevo, contador en 1 y nada marcado como nuevo",
   cuenta(l, "callados") == 0L && cuenta(l, "aviso_escrito") == 0L &&
     NROW(de_vigia("alfa")) == 1L && identical(de_vigia("alfa")$contador, 1L) &&
     identical(de_vigia("alfa")$actualizado, a_c$actualizado) && NROW(de_vigia("hd-admin")) == 1L)

reporte("alfa", EQ1, T0 + 20 * 60, s = "cd34ef")
l <- correr(T0 + 30 * 60)
ok("V4 vuelve un ok: se retiran los dos avisos y el estado queda sin aviso",
   cuenta(l, "aviso_retirado") == 1L && vivos("alfa") == 0L && vivos("hd-admin") == 0L &&
     isTRUE(de_vigia("alfa")$retirado) && is.na(fila_eq()$clave_aviso))
l <- correr(T0 + 20 * 60 + (2 + 5 / 60) * 3600)
ok("V4b un silencio posterior es otro episodio: un aviso nuevo con OTRA clave",
   cuenta(l, "aviso_escrito") == 1L && NROW(de_vigia("alfa")) == 2L && vivos("alfa") == 1L &&
     length(unique(de_vigia("alfa")$clave)) == 2L)

plantar(); ficha("alfa", EQ2, usuario = "beto"); reporte("alfa", EQ2, hrs(-5), modo = "usuario", nombre = "LAPTOP")
reporte("alfa", EQ1, hrs(-0.2))
l <- correr(T0)
ok("V5 una laptop (modo usuario) callada 5 h: nada", cuenta(l, "callados") == 0L && !NROW(de_vigia("alfa")) &&
     cuenta(l, "vigilados") == 1L && cuenta(l, "equipos") == 2L)

plantar(); ficha("alfa", EQ3, usuario = "eva"); reporte("alfa", EQ1, hrs(-3)); reporte("alfa", EQ3, hrs(-3), nombre = "VPS-2")
revocar("alfa", equipos = EQ1, usuarios = "eva")
l <- correr(T0)
ok("V6 revocados por equipo y por usuario, callados: nada", cuenta(l, "callados") == 0L && !NROW(de_vigia("alfa")) &&
     cuenta(l, "vigilados") == 0L)
plantar(); reporte("alfa", EQ1, hrs(-3)); correr(T0)
revocar("alfa", equipos = EQ1); l <- correr(T0 + 15 * 60)
ok("V6b revocado con un aviso vivo: se retira", vivos("alfa") == 0L && cuenta(l, "aviso_retirado") == 1L)

plantar(); reporte("alfa", EQ1, hrs(-3))
for (m in c(150, 120, 90, 60, 30)) reporte("alfa", EQ1, T0 - m * 60, estados = c("sin_acceso", "sin_acceso"), s = sprintf("s%05d", m))
l <- correr(T0)
a <- de_vigia("alfa")
ok("V7 reportes que llegan, todos sin_acceso: el aviso dice que corre pero no trae datos, con el estado traducido",
   NROW(a) == 1L && grepl("corre el actualizador, pero no trae datos", a$cuerpo, fixed = TRUE) &&
     grepl("sin acceso al ERP", a$cuerpo, fixed = TRUE) && !grepl("sin_acceso", a$cuerpo, fixed = TRUE))

plantar(); reporte("alfa", EQ1, hrs(-3))
reporte("alfa", EQ1, T0 - 600, estados = "error_login", s = "zz9999")
poner_json(sprintf("alfa/erp_entrante/%s/%s_datos.json", EQ1, corrida(T0 - 600, "zz9999")),
           list(version = 1, cliente = "alfa", id_equipo = EQ1, generado = iso(hrs(-3)), objetivos = list()))
l <- correr(T0)
ok("V8 un _datos.json reciente de un pendiente reenviado, sin ok en su reporte: sigue callado",
   cuenta(l, "callados") == 1L && grepl("rechazó la credencial", de_vigia("alfa")$cuerpo, fixed = TRUE))

plantar(); ficha("alfa", EQ1, alta = hrs(-1)); reporte("alfa", EQ1, hrs(-0.5), estados = "sin_credencial")
l1 <- correr(T0)
l2 <- correr(hrs(-1) + (2 + 5 / 60) * 3600)
ok("V9 VPS activada hace 1 h sin ningún ok: nada; a las 2 h 05 min de su alta: aviso «desde que se activó»",
   cuenta(l1, "callados") == 0L && cuenta(l2, "callados") == 1L &&
     grepl("que se activó", de_vigia("alfa")$cuerpo, fixed = TRUE) && grepl("\\|nunca$", de_vigia("alfa")$clave))

plantar(); reporte("alfa", EQ1, hrs(-30))
l <- correr(T0)
ok("V10 primera vuelta sin reportes en las últimas 26 h: modo desconocido, sin aviso, y el reporte viejo no se lee",
   cuenta(l, "reportes_leidos") == 0L && cuenta(l, "callados") == 0L && is.na(fila_eq()$modo))

f <- actualizador_vigia_fila_nueva("alfa", EQ1, list(alta = iso(hrs(-48))), T0)
f$modo <- "servidor"; f$ultimo_ok <- T0
ok("V11 en el borde: 1 h 59 min no avisa; 2 h 01 min sí",
   actualizador_vigia_decidir(f, FALSE, T0 + (2 * 60 - 1) * 60) == "nada" &&
     actualizador_vigia_decidir(f, FALSE, T0 + (2 * 60 + 1) * 60) == "avisar")
f2 <- f; f2$ultimo_ok <- as.POSIXct(NA, tz = "UTC"); f2$alta <- as.POSIXct(NA, tz = "UTC")
ok("V11b exactamente 2 h tampoco avisa (más de 2 h, no 2 h o más)", actualizador_vigia_decidir(f, FALSE, T0 + 2 * 3600) == "nada")
ok("V12 sin ok ni alta no hay con qué medir: nada (nunca un aviso por un dato que falta)",
   actualizador_vigia_decidir(f2, FALSE, T0 + 99 * 3600) == "nada")

# ── J. El job ────────────────────────────────────────────────────────────────
cat("== J. El job ==\n")
plantar(); reporte("alfa", EQ1, hrs(-3)); ficha("beta", EQ3, usuario = "gus"); reporte("beta", EQ3, hrs(-3))
.mem_falla_lista <- paste0("alfa/erp_entrante/", EQ1, "/")
e0 <- .mem_escrituras
l <- correr(T0)
.mem_falla_lista <- character()
ok("J1 el listado de un equipo falla: ese equipo no se avisa ni se anota, cuenta omitido_lectura, y el otro cliente sigue",
   cuenta(l, "omitido_lectura") == 1L && !NROW(de_vigia("alfa")) && !NROW(fila_eq()) &&
     NROW(de_vigia("beta")) == 1L)

plantar(); reporte("alfa", EQ1, hrs(-3)); reporte("alfa", EQ1, hrs(-0.5), s = "ok0001")
.mem_falla <- sprintf("alfa/erp_entrante/%s/%s_reporte.json", EQ1, corrida(hrs(-0.5), "ok0001"))
l <- correr(T0)
.mem_falla <- character()
ok("J1b un _reporte.json que no se pudo leer no cuenta como «sin datos»: se omite, sin aviso ni estado",
   cuenta(l, "omitido_lectura") == 1L && cuenta(l, "callados") == 0L && !NROW(de_vigia("alfa")) && !NROW(fila_eq()))
l <- correr(T0)
ok("J1c ...y en la vuelta siguiente se lee: estaba al día, nada que avisar", cuenta(l, "omitido_lectura") == 0L &&
     cuenta(l, "reportes_leidos") == 2L && !NROW(de_vigia("alfa")) && identical(fila_eq()$ultimo_estado, "ok"))

plantar(); reporte("alfa", EQ1, hrs(-3)); correr(T0 - 15 * 60)
n_av <- NROW(avisos("alfa"))
.mem_falla <- paste0("alfa/", ACTUALIZADOR_VIGIA_KEY)
e0 <- .mem_escrituras
l <- correr(T0)
.mem_falla <- character()
ok("J1d el estado no se pudo leer: el cliente se salta entero, sin escribir nada",
   cuenta(l, "omitido_lectura") == 1L && .mem_escrituras == e0 && NROW(avisos("alfa")) == n_av)

plantar(); reporte("alfa", EQ1, hrs(-3))
.mem_falla <- "alfa/actualizador/revocados.json"
l <- correr(T0)
.mem_falla <- character()
ok("J1e revocados.json no se pudo leer: nadie se avisa (podría estar revocado)",
   cuenta(l, "omitido_lectura") == 1L && !NROW(de_vigia("alfa")))

plantar(); reporte("alfa", EQ1, hrs(-3)); e0 <- .mem_escrituras; s0 <- .mem_subidas
l <- correr(T0, prueba = TRUE)
ok("J2 modo prueba: lee todo y no escribe nada", .mem_escrituras == e0 && .mem_subidas == s0 &&
     cuenta(l, "callados") == 1L && cuenta(l, "prueba_no_escrito") >= 1L && is.null(estado()))

plantar(); reporte("alfa", EQ1, hrs(-1))
l1 <- correr(T0); l2 <- correr(T0 + 15 * 60)
ok("J3 la marca avanza: la segunda vuelta sin llaves nuevas lee 0 reportes", cuenta(l1, "reportes_leidos") == 1L &&
     cuenta(l2, "reportes_leidos") == 0L)

plantar(); reporte("alfa", EQ1, hrs(-3)); ficha("beta", EQ3, usuario = "gus"); reporte("beta", EQ3, hrs(-0.1), nombre = "SRV-BETA")
impreso <- utils::capture.output(l <- correr(T0), type = "output")
impreso_msg <- utils::capture.output(l <- correr(T0 + 900), type = "message")
NOMBRES <- c("alfa", "beta", "ana", "gus", EQ1, EQ3, "VPS-NRS", "SRV-BETA", "svc-hopdesk")
ok("J4 el registro es solo «evento=<n>» de VIGIA_EVENTOS, sin clientes, equipos ni usuarios; nada más se imprime",
   !length(impreso) && !length(impreso_msg) && all(grepl("^[a-z_]+=[0-9]+$", l)) &&
     identical(sub("=.*", "", l), VIGIA_EVENTOS) && !any(vapply(NOMBRES, function(n) any(grepl(n, l, fixed = TRUE)), logical(1))))
salida <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e",
  shQuote("source('tests/helpers/s3_memoria.R'); source('scripts/actualizador_vigia_job.R'); cat('fin\\n')")),
  stdout = TRUE, stderr = TRUE)
ok("J4b cargar el script no corre nada ni imprime (su bloque principal solo corre con Rscript sobre él)",
   identical(tail(salida, 1), "fin") && !any(grepl("=", salida)))

plantar(); reporte("alfa", EQ1, hrs(-3)); correr(T0)
a <- avisos("alfa"); a$retirado[grepl("^actualizador_sin_datos", a$clave)] <- TRUE
assign("alfa/avisos/avisos.rds", a, envir = .mem)
l <- correr(T0 + 15 * 60)
ok("J5 el staff retiró el aviso a mano y el equipo sigue callado: no vuelve en ese episodio",
   cuenta(l, "aviso_escrito") == 0L && vivos("alfa") == 0L && NROW(de_vigia("alfa")) == 1L)

# J6: otro escritor cambia el estado entre la lectura y el PUT (If-Match -> 412).
plantar(); reporte("alfa", EQ1, hrs(-0.5)); correr(T0 - 900)
reporte("alfa", EQ1, hrs(-0.1), s = "nuevo1")
FULL <- paste0("alfa/", ACTUALIZADOR_VIGIA_KEY); otro <- 0L
.mem_antes_de_escribir <- function(object) if (identical(object, FULL) && otro == 0L) {
  otro <<- 1L; x <- get(FULL, envir = .mem)
  x <- dplyr::bind_rows(x, tibble::tibble(id_equipo = "eq_ffffffffffffffff", modo = "usuario"))
  s3_memoria_escribir_otro(FULL, x) }
l <- correr(T0)
.mem_antes_de_escribir <- NULL
st <- estado()
ok("J6 conflicto en el estado: relee y escribe encima de lo del otro, sin perderlo (If-Match + relectura)",
   otro == 1L && cuenta(l, "estado_escrito") == 1L && setequal(st$id_equipo, c(EQ1, "eq_ffffffffffffffff", ACTUALIZADOR_VIGIA_NEGADOS)) &&
     grepl("nuevo1_reporte", st$ultima_clave[st$id_equipo == EQ1], fixed = TRUE))

plantar(); reporte("alfa", EQ1, hrs(-3))
.mem_falla_escritura <- "hd-admin/avisos/avisos.rds"
l1 <- correr(T0)
.mem_falla_escritura <- character()
l2 <- correr(T0 + 900)
ok("J7 un aviso que no se pudo escribir no queda anotado: la vuelta siguiente lo completa sin duplicar el otro",
   cuenta(l1, "aviso_fallido") == 1L && cuenta(l2, "aviso_escrito") == 1L &&
     NROW(de_vigia("alfa")) == 1L && NROW(de_vigia("hd-admin")) == 1L)

plantar()
assign("hd-admin/client_registry.rds", NULL, envir = .mem); rm(list = "hd-admin/client_registry.rds", envir = .mem)
l <- correr(T0)
ok("J8 sin registro de clientes: lectura fallida, no «cero clientes»", cuenta(l, "omitido_lectura") == 1L)

# ── H. Huella cambiada (CONTRATO §5.3) ───────────────────────────────────────
cat("== H. Huella cambiada ==\n")
HUELLA_REG <- list(machine_guid = "aaaa1111-2222-3333-4444-555566667777", uuid = "UUID-0001", sid = "S-1-5-21-1001",
                   nombre_equipo = "VPS-NRS", usuario_windows = "svc-hopdesk", mac = "00:11:22:33:44:55", windows = "Windows Server 2019")
negar <- function(cid, eq, t, motivo = "huella_cambiada", usuario = "ana", cambia = "machine_guid", nombre_nuevo = "VPS-NUEVA", s = "ng0001") {
  nueva <- HUELLA_REG
  for (k in cambia) nueva[[k]] <- paste0(nueva[[k]], "-X")
  nueva$nombre_equipo <- nombre_nuevo
  poner_json(sprintf("%s/erp_entrante/_negados/%s.json", cid, corrida(t, s)),
             list(id_equipo = eq, usuario = usuario, motivo = motivo, huella = nueva, huella_registrada = HUELLA_REG, fecha = iso(t)))
}
de_huella <- function(cid) { a <- avisos(cid); if (is.null(a)) a else a[grepl("^actualizador_huella\\|", a$clave), , drop = FALSE] }
SECRETOS_HUELLA <- c("aaaa1111", "UUID-0001", "S-1-5-21-1001", "svc-hopdesk", "00:11:22:33:44:55")

plantar(); reporte("alfa", EQ1, hrs(-3)); negar("alfa", EQ1, hrs(-1))
l <- correr(T0)
h_c <- de_huella("alfa"); h_s <- de_huella("hd-admin")
ok("H1 VPS negada por huella: un aviso al Dev (can_download_updater) y uno al staff, y NO el de 2 h aunque lleve 3 h sin datos",
   cuenta(l, "aviso_huella_escrito") == 1L && NROW(h_c) == 1L && identical(h_c$permiso, "can_download_updater") &&
     NROW(h_s) == 1L && setequal(jsonlite::fromJSON(h_s$niveles), niveles_staff()) &&
     !NROW(de_vigia("alfa")) && cuenta(l, "callados") == 0L)
ok("H1b el texto: qué cambió, el nombre nuevo y solo 8 caracteres de la huella, sin sus campos ni el hash completo",
   grepl("la identidad de Windows de la máquina", h_c$cuerpo, fixed = TRUE) && grepl("VPS-NUEVA", h_c$cuerpo, fixed = TRUE) &&
     grepl("al equipo VPS-NRS hace 1 h porque", h_c$cuerpo, fixed = TRUE) && !grepl("[0-9]{1,2}:[0-9]{2}", h_c$cuerpo) &&
     grepl("VPS-NRS", h_c$titulo, fixed = TRUE) && grepl("huella [0-9a-f]{8}…", h_c$cuerpo) &&
     !grepl("[0-9a-f]{9,}", h_c$cuerpo) &&
     !any(vapply(SECRETOS_HUELLA, function(s) grepl(s, paste(h_c$titulo, h_c$cuerpo, h_s$titulo, h_s$cuerpo), fixed = TRUE), logical(1))))
ok("H1c el registro no nombra el equipo nuevo ni la huella",
   all(grepl("^[a-z_]+=[0-9]+$", l)) && !any(vapply(c(SECRETOS_HUELLA, "VPS-NUEVA", EQ1), function(s) any(grepl(s, l, fixed = TRUE)), logical(1))))

l <- correr(T0 + 900)
ok("H2 la vuelta siguiente: ni otro aviso de huella ni el de 2 h, y la negación no se vuelve a leer",
   NROW(de_huella("alfa")) == 1L && identical(de_huella("alfa")$contador, 1L) && !NROW(de_vigia("alfa")) &&
     cuenta(l, "negaciones_leidas") == 0L)

plantar(); reporte("alfa", EQ1, hrs(-0.5)); negar("alfa", EQ1, hrs(-0.2), motivo = "revocado")
l <- correr(T0)
ok("H3 una negación por «revocado» no avisa", !NROW(de_huella("alfa")) && cuenta(l, "huella_cambiada") == 0L &&
     cuenta(l, "negaciones_leidas") == 1L)

plantar(); reporte("alfa", EQ1, hrs(-0.5)); negar("alfa", EQ1, hrs(-0.2)); revocar("alfa", equipos = EQ1)
l <- correr(T0)
ok("H4 equipo ya revocado por el Dev, con huella negada: no avisa", !NROW(de_huella("alfa")) && cuenta(l, "huella_cambiada") == 0L)

plantar(); ficha("alfa", EQ2, usuario = "beto"); reporte("alfa", EQ2, hrs(-1), modo = "usuario", nombre = "LAPTOP")
negar("alfa", EQ2, hrs(-0.5), usuario = "beto", cambia = "sid", nombre_nuevo = "LAPTOP")
reporte("alfa", EQ1, hrs(-0.2))
l <- correr(T0)
ok("H5 una laptop (modo usuario) también avisa, y el cambio de cuenta se nombra",
   NROW(de_huella("alfa")) == 1L && grepl("la cuenta de Windows", de_huella("alfa")$cuerpo, fixed = TRUE))

plantar(); reporte("alfa", EQ1, hrs(-3)); correr(T0 - 900)
ok("H6 (antes) el de 2 h está vivo", vivos("alfa") == 1L)
negar("alfa", EQ1, T0 - 600)
l <- correr(T0)
ok("H6 llega la huella negada con el de 2 h vivo: se retira el de 2 h y sale el de huella",
   cuenta(l, "aviso_retirado") == 1L && vivos("alfa") == 0L && NROW(de_huella("alfa")) == 1L &&
     NROW(de_vigia("hd-admin")) == 1L && isTRUE(de_vigia("hd-admin")$retirado))

plantar(); reporte("alfa", EQ1, hrs(-3)); negar("alfa", EQ1, hrs(-1))
.mem_falla <- sprintf("alfa/erp_entrante/_negados/%s.json", corrida(hrs(-1), "ng0001"))
l <- correr(T0)
.mem_falla <- character()
ok("H7 una negación ilegible: el cliente se salta entero (ni huella ni 2 h), omitido_lectura",
   cuenta(l, "omitido_lectura") == 1L && !NROW(de_huella("alfa")) && !NROW(de_vigia("alfa")) && is.null(estado()))
l <- correr(T0 + 900)
ok("H7b ...y la vuelta siguiente la lee y avisa la huella", NROW(de_huella("alfa")) == 1L && !NROW(de_vigia("alfa")))

plantar(); reporte("alfa", EQ1, hrs(-0.5)); negar("alfa", EQ1, hrs(-0.2))
.mem_falla_escritura <- "hd-admin/avisos/avisos.rds"
l1 <- correr(T0)
.mem_falla_escritura <- character()
l2 <- correr(T0 + 900)
ok("H8 el aviso del staff no se pudo escribir: la marca de _negados/ no avanza y la vuelta siguiente lo completa sin duplicar",
   cuenta(l1, "aviso_huella_fallido") == 1L && cuenta(l2, "negaciones_leidas") == 1L && cuenta(l2, "aviso_huella_escrito") == 1L &&
     NROW(de_huella("alfa")) == 1L && NROW(de_huella("hd-admin")) == 1L)

plantar(); reporte("alfa", EQ1, hrs(-0.5)); negar("alfa", EQ1, hrs(-0.2), cambia = c("uuid", "sid"))
correr(T0)
ok("H9 dos campos del núcleo cambiaron: los nombra los dos",
   grepl("el identificador del hardware, la cuenta de Windows", de_huella("alfa")$cuerpo, fixed = TRUE))

plantar(); reporte("alfa", EQ1, hrs(-0.5)); negar("alfa", EQ1, hrs(-0.2)); negar("alfa", EQ1, hrs(-0.1), s = "ng0002")
correr(T0)
ok("H10 dos negaciones nuevas del mismo equipo: un solo aviso, el de la más nueva",
   NROW(de_huella("alfa")) == 1L && grepl("ng0002$", de_huella("alfa")$clave))

# ── W. El paso del workflow ──────────────────────────────────────────────────
cat("== W. El workflow ==\n")
wf <- yaml::read_yaml(".github/workflows/notificaciones.yml")
pasos <- wf$jobs$notificaciones$steps
i <- which(vapply(pasos, function(s) identical(s$run, "Rscript --vanilla scripts/actualizador_vigia_job.R"), logical(1)))
p <- if (length(i) == 1L) pasos[[i]] else list()
ok("W1 un solo paso corre el vigía, después del job de notificaciones, con continue-on-error y 5 min",
   length(i) == 1L && isTRUE(p$`continue-on-error`) && identical(as.integer(p$`timeout-minutes`), 5L) &&
     i > which(vapply(pasos, function(s) identical(s$run, "Rscript --vanilla scripts/notificaciones_job.R"), logical(1))))
ok("W2 su env: el bucket de producción, prueba como el job de arriba y ningún secreto",
   identical(p$env$S3_BUCKET, "antiguedad-rds-prod") &&
     identical(p$env$NOTIF_PRUEBA, "${{ github.event_name == 'schedule' && 'false' || inputs.prueba }}") &&
     !any(grepl("secrets\\.", unlist(p$env))))

# ── Mutantes ─────────────────────────────────────────────────────────────────
cat("== Mutantes ==\n")
mutar <- function(nombre, nueva, prueba) {
  vieja <- get(nombre, envir = globalenv()); assign(nombre, nueva, envir = globalenv())
  on.exit(assign(nombre, vieja, envir = globalenv()))
  isTRUE(tryCatch(prueba(), error = function(e) TRUE))
}
dec <- actualizador_vigia_decidir
ok("M1 sin la condición de modo servidor, la laptop de V5 se avisaría",
   mutar("actualizador_vigia_decidir", function(fila, revocado, ahora, umbral_h = 2) { fila$modo <- "servidor"; dec(fila, revocado, ahora, umbral_h) },
         function() { plantar(); ficha("alfa", EQ2, usuario = "beto"); reporte("alfa", EQ2, hrs(-5), modo = "usuario")
                      reporte("alfa", EQ1, hrs(-0.2)); cuenta(correr(T0), "callados") > 0L }))
ok("M2 si un aviso vivo no detuviera el aviso, V3 avisaría otra vez",
   mutar("actualizador_vigia_decidir", function(fila, revocado, ahora, umbral_h = 2) { fila$clave_aviso <- NA_character_; dec(fila, revocado, ahora, umbral_h) },
         function() { plantar(); reporte("alfa", EQ1, hrs(-3)); correr(T0); cuenta(correr(T0 + 900), "callados") > 0L }))
av <- actualizador_vigia_avanzar
ok("M3 si cualquier reporte contara como dato (no solo el ok), V8 no avisaría",
   mutar("actualizador_vigia_avanzar", function(fila, reportes) {
           for (j in seq_along(reportes)) reportes[[j]]$r$objetivos <- list(list(estado = "ok")); av(fila, reportes) },
         function() { plantar(); reporte("alfa", EQ1, hrs(-3)); reporte("alfa", EQ1, T0 - 600, estados = "error_login", s = "zz9999")
                      cuenta(correr(T0), "callados") == 0L }))
ve <- .vigia_equipo
ok("M4 si un reporte ilegible se saltara como «sin datos», J1b avisaría",
   mutar(".vigia_equipo", function(almacen, cid, id, fila) {
           al <- almacen; al$leer <- function(k) { r <- tryCatch(almacen$leer(k), error = function(e) list(estado = NA)); if (!isTRUE(r$estado)) list(estado = TRUE, texto = "{}", etag = NA) else r }
           ve(al, cid, id, fila) },
         function() { plantar(); reporte("alfa", EQ1, hrs(-3)); reporte("alfa", EQ1, hrs(-0.5), s = "ok0001")
                      .mem_falla <<- sprintf("alfa/erp_entrante/%s/%s_reporte.json", EQ1, corrida(hrs(-0.5), "ok0001"))
                      on.exit(.mem_falla <<- character()); cuenta(correr(T0), "callados") > 0L }))
ok("M5 con >= en el umbral, V11b avisaría",
   mutar("actualizador_vigia_decidir", function(fila, revocado, ahora, umbral_h = 2) dec(fila, revocado, ahora + 1, umbral_h),
         function() actualizador_vigia_decidir(f, FALSE, T0 + 2 * 3600) == "avisar"))

ok("M6 sin la regla «la huella gana», H1 dejaría también el aviso de 2 h",
   mutar("actualizador_vigia_decidir", function(fila, revocado, ahora, umbral_h = 2) { fila$huella_negada <- as.POSIXct(NA, tz = "UTC"); dec(fila, revocado, ahora, umbral_h) },
         function() { plantar(); reporte("alfa", EQ1, hrs(-3)); negar("alfa", EQ1, hrs(-1)); correr(T0); NROW(de_vigia("alfa")) > 0L }))
hu <- actualizador_vigia_huellas
ok("M7 sin el filtro de motivo, la negación por «revocado» de H3 avisaría",
   mutar("actualizador_vigia_huellas", function(negados) { for (j in seq_along(negados)) negados[[j]]$n$motivo <- "huella_cambiada"; hu(negados) },
         function() { plantar(); reporte("alfa", EQ1, hrs(-0.5)); negar("alfa", EQ1, hrs(-0.2), motivo = "revocado"); correr(T0)
                      NROW(de_huella("alfa")) > 0L }))
ok("M8 con la huella completa en el texto, H1b fallaría",
   mutar(".act_vigia_h8", function(h) paste(vapply(ACTUALIZADOR_HUELLA_NUCLEO, function(k) as.character(h[[k]]), ""), collapse = "|"),
         function() { plantar(); reporte("alfa", EQ1, hrs(-3)); negar("alfa", EQ1, hrs(-1)); correr(T0)
                      grepl("aaaa1111", de_huella("alfa")$cuerpo, fixed = TRUE) }))
vn <- .vigia_negados
ok("M9 si una negación ilegible se tomara como «ninguna», H7 dejaría el aviso de 2 h",
   mutar(".vigia_negados", function(almacen, cid, fila) vn(almacen, cid, fila) %||% list(claves = character(), leidos = list()),
         function() { plantar(); reporte("alfa", EQ1, hrs(-3)); negar("alfa", EQ1, hrs(-1))
                      .mem_falla <<- sprintf("alfa/erp_entrante/_negados/%s.json", corrida(hrs(-1), "ng0001"))
                      on.exit(.mem_falla <<- character()); correr(T0); NROW(de_vigia("alfa")) > 0L }))

s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
