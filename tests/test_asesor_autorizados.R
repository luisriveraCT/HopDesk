# =============================================================================
# tests/test_asesor_autorizados.R -- the client's authorized person for the
# advisor's exports (R/asesor_autorizados.R and the «Persona autorizada» tab
# of R/settings/settings_asesor_contexto.R; E2_asesor_exportacion_paso0.md
# §1 and §5; export paso 1, part 1). In-memory S3, synthetic data.
#   1  the rules: a designation is checked field by field, nothing is cut;
#      at most two in force; one e-mail once
#   2  writing: If-Match on the client's folder; the e-mail to the person
#      and the copy to whoever registered them go out when it is applied;
#      a retry writes and sends nothing more; a failed read writes nothing;
#      revoking is at once
#   3  multifirma: the applier and its summary; the fingerprint moves when
#      the designations in force move; the change survives its JSON
#   4  the permission: a client one, by tier IT and the other "firmas" tier
#   5  the screen: registering with multifirma off, refused without the
#      permission or outside the client's own session; with multifirma on it
#      waits for the signatures and nobody is written to before they apply;
#      revoking; a failed read said on screen
# Run from project root:  Rscript tests/test_asesor_autorizados.R
# =============================================================================
cat("=== test_asesor_autorizados ===\n\n")
source("tests/helpers/asesor_base.R")
suppressMessages(sys.source("R/settings/settings_asesor_contexto.R", envir = globalenv()))
Sys.setenv(S3_BUCKET = "antiguedad-rds-dev")
q <- function(expr) invisible(suppressWarnings(suppressMessages(expr)))
CID <- "networks"
KEY <- .s3_key(.asesor_autorizados_llave(), client_id = CID)
T0 <- as.POSIXct("2026-12-20 10:00:00", tz = "UTC")

CORREOS <- list()
assign("send_email", function(to, subject, html, queue_on_fail = TRUE) {
  CORREOS[[length(CORREOS) + 1L]] <<- list(to = to, asunto = subject, html = html); TRUE }, envir = globalenv())
assign("read_client_registry", function() data.frame(client_id = CID, display_name = "Networks SA", stringsAsFactors = FALSE),
       envir = globalenv())
USUARIOS <- data.frame(username = c("ana", "beto", "caro", "dani"), display_name = c("Ana", "Beto", "Caro", "Dani"),
                       tier = nivel_ti(), permisos = "{}", email = paste0(c("ana", "beto", "caro", "dani"), "@cliente.test"),
                       password_changed_at = "2026-01-01T00:00:00Z", activo = TRUE, deleted = FALSE,
                       account_code = sprintf("U%04d", 1:4), stringsAsFactors = FALSE)
assign("auth_load_usuarios", function(client_id = NULL) USUARIOS, envir = globalenv())
AVISOS <- character()
assign("showNotification", function(ui, ...) { AVISOS <<- c(AVISOS, paste(as.character(ui), collapse = "")); invisible("id") },
       envir = globalenv())
EVENTOS <- list()
.w_orig <- .s3_write
assign(".s3_write", function(...) { a <- list(...); EVENTOS[[length(EVENTOS) + 1L]] <<- a$evento; .w_orig(...) }, envir = globalenv())
reiniciar <- function() { s3_memoria_reset(); CORREOS <<- list(); AVISOS <<- character(); EVENTOS <<- list() }
tabla <- function() get0(KEY, envir = .mem, inherits = FALSE)
nueva <- function(nombre = "Laura Gómez", correo = "laura@cliente.test", por = "ana", id = uuid::UUIDgenerate())
  asesor_autorizado_fila(nombre, "Directora de Finanzas", correo, "+52 55 1234 5678", por, ahora = T0, id = id)$fila

cat("== 1. Reglas ==\n")
r <- asesor_autorizado_fila("  Laura   Gómez ", "Directora", "  Laura@Cliente.TEST ", "(55) 1234-5678", "ana", ahora = T0)
ok("1.1 una designacion valida: limpia los espacios y el correo en minusculas", is.null(r$error) &&
   r$fila$nombre == "Laura Gómez" && r$fila$correo == "laura@cliente.test" && r$fila$designada_por == "ana" &&
   is.na(r$fila$revocada_en))
err <- function(...) asesor_autorizado_fila(...)$error
ok("1.2 cada campo dice su error", identical(err("Lu", "Directora", "a@b.mx", "5512345678", "ana"), "nombre") &&
   identical(err("Laura Gómez", "", "a@b.mx", "5512345678", "ana"), "cargo") &&
   identical(err("Laura Gómez", "Directora", "laura@", "5512345678", "ana"), "correo") &&
   identical(err("Laura Gómez", "Directora", "a@b.mx", "55-ABC-1234", "ana"), "telefono") &&
   identical(err("Laura Gómez", "Directora", "a@b.mx", "12345", "ana"), "telefono") &&
   identical(err("Laura Gómez", "Directora", "a@b.mx", "5512345678", ""), "sin_autor"))
ok("1.3 nada se corta para caber: un nombre de 121 caracteres es un error",
   identical(err(strrep("a", 121), "Directora", "a@b.mx", "5512345678", "ana"), "nombre"))
v2 <- rbind(nueva(correo = "a@x.test"), nueva(correo = "b@x.test"))
ok("1.4 a lo mas dos vigentes; un correo ya vigente se repite aunque cambien las mayusculas",
   identical(asesor_autorizado_cabe(v2, nueva()), "tope") &&
   identical(asesor_autorizado_cabe(v2[1, ], nueva(correo = "A@X.test")), "repetida") &&
   is.null(asesor_autorizado_cabe(v2[1, ], nueva())))

cat("\n== 2. Escribir ==\n")
reiniciar()
f1 <- nueva(nombre = "Laura <b>Gómez</b>")
ok("2.1 se guarda en la carpeta del cliente", isTRUE(q(modificar_asesor_autorizado_agregar(CID, f1))) && nrow(tabla()) == 1L &&
   tabla()$correo == "laura@cliente.test")
ok("2.2 el correo a la persona y la copia a quien la registro, con el nombre escapado",
   length(CORREOS) == 2L && CORREOS[[1]]$to == "laura@cliente.test" && CORREOS[[2]]$to == "ana@cliente.test" &&
   grepl("Networks SA", CORREOS[[1]]$asunto, fixed = TRUE) && grepl("&lt;b&gt;", CORREOS[[2]]$html, fixed = TRUE) &&
   !grepl("<b>Gómez", CORREOS[[2]]$html, fixed = TRUE))
ok("2.3 la misma designacion otra vez (un reintento): nada nuevo, ningun correo",
   identical(q(modificar_asesor_autorizado_agregar(CID, f1)), FALSE) && nrow(tabla()) == 1L && length(CORREOS) == 2L)
q(modificar_asesor_autorizado_agregar(CID, nueva(correo = "pedro@cliente.test")))
choca <- function(fila) tryCatch({ q(modificar_asesor_autorizado_agregar(CID, fila)); "escribio" },
                                 asesor_autorizado_error = function(e) conditionMessage(e))
n_c <- length(CORREOS)
ok("2.4 una tercera: «tope», sin escribir ni avisar", identical(choca(nueva(correo = "otra@cliente.test")), "tope") &&
   nrow(tabla()) == 2L && length(CORREOS) == n_c)
ok("2.5 una designacion mal formada no llega a escribirse", identical(choca(nueva(correo = "sin-arroba")), "correo"))
assign(".mem_falla", KEY, envir = globalenv())
fallo <- tryCatch({ q(modificar_asesor_autorizado_agregar(CID, nueva(correo = "x@cliente.test"))); FALSE }, error = function(e) TRUE)
assign(".mem_falla", character(), envir = globalenv())
ok("2.6 lectura fallida: error, nada escrito, ningun correo", fallo && nrow(tabla()) == 2L && length(CORREOS) == n_c)
ok("2.7 la lectura estricta no toma una falla por «nadie»", {
  assign(".mem_falla", KEY, envir = globalenv())
  x <- tryCatch(asesor_autorizados_leer(CID), error = function(e) "error")
  assign(".mem_falla", character(), envir = globalenv()); identical(x, "error") })
rv <- q(modificar_asesor_autorizado_revocar(CID, f1$id, "beto", ahora = T0 + 60))
ok("2.8 revocar: al momento, con quien y cuando; queda una vigente",
   identical(rv$revocada_por, "beto") && nrow(asesor_autorizados_vigentes(tabla())) == 1L)
ok("2.9 revocar otra vez: «no_vigente»", identical(tryCatch(q(modificar_asesor_autorizado_revocar(CID, f1$id, "beto")),
   asesor_autorizado_error = function(e) conditionMessage(e)), "no_vigente"))
ok("2.10 con una revocada, cabe otra (y el mismo correo de la revocada vuelve a caber)",
   isTRUE(q(modificar_asesor_autorizado_agregar(CID, nueva(nombre = "Laura Gómez")))) && nrow(asesor_autorizados_vigentes(tabla())) == 2L)

cat("\n== 3. Multifirma ==\n")
ok("3.1 es una accion de la multifirma y dar su permiso se firma",
   "asesor_autorizado" %in% MULTIFIRMA_ACCIONES && "can_designate_asesor_receptor" %in% MULTIFIRMA_PERMISOS_CRITICOS)
reiniciar()
ap <- multifirma_aplicador_asesor_autorizado()
h0 <- ap$objetivo_sha256(CID, "n1")
q(modificar_asesor_autorizado_agregar(CID, nueva()))
h1 <- ap$objetivo_sha256(CID, "n1")
ok("3.2 la huella cambia si cambian las vigentes (y con el objetivo)", !identical(h0, h1) && !identical(h1, ap$objetivo_sha256(CID, "n2")))
fn <- nueva(nombre = "Pedro Ruiz", correo = "pedro@cliente.test", por = "beto")
cambio <- jsonlite::fromJSON(as.character(jsonlite::toJSON(asesor_autorizado_cambio(fn), auto_unbox = TRUE, digits = NA,
                                                           na = "null", null = "null")), simplifyVector = TRUE)
vuelta <- .aut_fila_de_cambio(cambio)
ok("3.3 el cambio sobrevive a su JSON", identical(vuelta$id, fn$id) && identical(vuelta$correo, fn$correo) &&
   identical(vuelta$designada_por, "beto") && identical(as.numeric(vuelta$designada_en), as.numeric(fn$designada_en)))
ok("3.4 el resumen dice a quien, su cargo y su correo",
   identical(multifirma_resumen_asesor_autorizado(cambio, fn$id),
             tr("tablas.ajustes.multifirma.resumen.asesor_autorizado", nombre = "Pedro Ruiz", cargo = "Directora de Finanzas",
                correo = "pedro@cliente.test")))
CORREOS <- list()
q(ap$aplicar(CID, cambio, evento = list(usuario = "caro", modulo = "multifirma", accion = "multifirma_aplicar")))
ok("3.5 aplicar la escribe y entonces avisa (a la persona y a quien la propuso)",
   fn$id %in% tabla()$id && length(CORREOS) == 2L && CORREOS[[1]]$to == "pedro@cliente.test" && CORREOS[[2]]$to == "beto@cliente.test")

cat("\n== 4. El permiso ==\n")
P <- "can_designate_asesor_receptor"
con <- niveles_cliente()[vapply(niveles_cliente(), function(t) isTRUE(permisos_resueltos(t)[[P]]), logical(1))]
ok("4.1 permiso del cliente (no interno), con nombre en los dos idiomas",
   !is.null(PERMISOS[[P]]) && !isTRUE(PERMISOS[[P]]$interno) &&
   !identical(tr(paste0("permisos.", P), idioma = "es"), paste0("permisos.", P)) &&
   !identical(tr(paste0("permisos.", P), idioma = "en"), paste0("permisos.", P)))
ok("4.2 de inicio: el nivel de TI y el otro nivel que firma, nadie mas",
   nivel_ti() %in% con && length(con) == 2L && all(vapply(con, nivel_pide_firmas, logical(1))))
ok("4.3 la tabla viaja con la tarjeta", isTRUE(nivel_tabla_permitida_usuario(usuario_de(nivel_ti()), "asesor_autorizados")) &&
   !isTRUE(nivel_tabla_permitida_usuario(usuario_de("analysis"), "asesor_autorizados")))
ok("4.4 son datos personales: la tabla no exporta a Excel ni copia celdas",
   !any(c("excel", "copiar_celda") %in% hd_piezas_de("asesor_autorizados")) &&
   inherits(tryCatch(hd_piezas_de("asesor_autorizados", "excel"), error = function(e) e), "error"))

cat("\n== 5. La pantalla ==\n")
# The fresh credential (R/sesion_pase.R) is the real one: by default the
# session was verified just now; fresca = FALSE makes it 13 h old and
# PEDIDOS keeps what the window was asked for (action, input, value).
PEDIDOS <- list()
correr <- function(u, pasos, casa = CID, staff = FALSE, fresca = TRUE) {
  usuario <- reactiveVal(u)
  shared <- list(usuario = usuario, effective_client_id = function() CID, home_client_id = function() casa,
                 current_user = function() u$user, jump_client_id = function() NULL,
                 current_user_info = function() list(user = u$user, tier = u$tier, is_staff = staff))
  later::with_temp_loop(
    testServer(function(input, output, session) settings_asesor_contexto_observer(input, output, session, shared), {
      session$userData$hd_credencial_at <- Sys.time() - if (fresca) 0 else 13 * 3600
      session$userData$hd_cf_pedir <- function(accion, id, valor) PEDIDOS[[length(PEDIDOS) + 1L]] <<- list(accion = accion, id = id, valor = valor)
      session$flushReact()
      pasos(session)
    }))
}
registrar <- function(s, nombre = "Laura Gómez", correo = "laura@cliente.test", n = 1) {
  s$setInputs(stg_btn_asesor_contexto = n); s$setInputs(aut_nueva = n)
  s$setInputs(aut_nombre = nombre, aut_cargo = "Directora de Finanzas", aut_correo = correo, aut_telefono = "55 1234 5678")
  s$setInputs(aut_guardar = n)
}
TI_U <- usuario_de(nivel_ti(), user = "dani")
reiniciar()
q(correr(TI_U, function(s) registrar(s)))
ev <- Filter(function(e) identical(e$accion, "asesor_autorizado_designar"), EVENTOS)
ok("5.1 sin multifirma: queda registrada, por quien la registro, con su evento y sus dos correos",
   nrow(tabla()) == 1L && tabla()$designada_por == "dani" && length(ev) == 1L && identical(ev[[1]]$home, CID) &&
   length(CORREOS) == 2L && CORREOS[[2]]$to == "dani@cliente.test")
reiniciar()
q(correr(usuario_de("finance", user = "ana"), function(s) registrar(s)))
ok("5.2 sin el permiso, aunque llegue el clic a mano: nada", is.null(tabla()) && !length(CORREOS))
reiniciar(); PEDIDOS <- list()
q(correr(usuario_de("finance", user = "ana"), function(s) registrar(s), fresca = FALSE))
ok("5.2b sin el permiso no se llega a pedir la huella", !length(PEDIDOS) && is.null(tabla()))
reiniciar(); PEDIDOS <- list()
q(correr(TI_U, function(s) {
  registrar(s)
  ok("5.12 con la credencial de hace 13 h: pide la huella y no escribe ni avisa",
     length(PEDIDOS) == 1L && identical(PEDIDOS[[1]]$accion, "designar_receptor_asesor") &&
     identical(PEDIDOS[[1]]$id, s$ns("aut_guardar")) && is.null(tabla()) && !length(CORREOS))
  s$userData$hd_credencial_at <- Sys.time()     # the window confirmed it
  s$setInputs(aut_guardar = PEDIDOS[[1]]$valor + 1)  # ... and fires the input again
}, fresca = FALSE))
ok("5.13 confirmada la huella, el mismo formulario queda registrado", NROW(tabla()) == 1L && length(CORREOS) == 2L)
reiniciar()
q(correr(usuario_de(nivel_tope(), user = "mouse", is_staff = TRUE), function(s) registrar(s), casa = .HD_ADMIN_CID, staff = TRUE))
ok("5.3 HopDesk en una visita, con todos los permisos: nada, y lo dice",
   is.null(tabla()) && any(AVISOS == tr("tablas.ajustes.asesor_autorizado.error.solo_cliente")))
reiniciar()
q(correr(TI_U, function(s) registrar(s, correo = "malo")))
ok("5.4 un correo mal escrito: el error en pantalla, nada escrito",
   is.null(tabla()) && any(AVISOS == tr("tablas.ajustes.asesor_autorizado.error.correo")))

# Multifirma on, protecting this action: ana, beto and caro sign, 2 of 3.
encender <- function() {
  c0 <- multifirma_config_apagada()
  c0$estado <- "encendida"; c0$m <- 2L; c0$acciones <- MULTIFIRMA_ACCIONES; c0$quien_cambia <- "firmantes"
  c0$firmantes <- data.frame(usuario = c("ana", "beto", "caro"), obligatorio = FALSE, acepto_en = "2026-01-02T00:00:00Z",
                             suspendido_en = NA_character_, stringsAsFactors = FALSE)
  q(modificar_multifirma_config(CID, function(cfg, df) .mf_config_a_fila(c0)))
}
reiniciar(); encender()
q(correr(TI_U, function(s) registrar(s)))
p <- multifirma_propuestas_leer(CID)
ok("5.5 con multifirma: queda propuesta, nada escrito, y a la persona todavia no se le escribe",
   nrow(p) == 1L && identical(p$accion, "asesor_autorizado") && is.null(tabla()) &&
   !any(vapply(CORREOS, function(m) m$to == "laura@cliente.test", logical(1))))
for (u in c("ana", "beto")) q(modificar_multifirma_firmar(CID, p$id, u, "contrasena", "2026-01-01T00:00:00Z"))
res <- q(modificar_multifirma_aplicar_lista(CID, p$id, p$accion, p$objetivo,
         evento = list(usuario = "beto", modulo = "multifirma", accion = "multifirma_aplicar", descripcion = "x")))
ok("5.6 con las dos firmas se aplica: registrada, y entonces se le escribe",
   isTRUE(res$ok) && nrow(tabla()) == 1L && tabla()$id == p$objetivo &&
   any(vapply(CORREOS, function(m) m$to == "laura@cliente.test", logical(1))))
reiniciar(); encender()
q(correr(TI_U, function(s) registrar(s)))
p <- multifirma_propuestas_leer(CID)
q(modificar_asesor_autorizado_agregar(CID, nueva(nombre = "Otra Persona", correo = "otra@cliente.test")))
for (u in c("ana", "beto")) q(modificar_multifirma_firmar(CID, p$id, u, "contrasena", "2026-01-01T00:00:00Z"))
res <- q(modificar_multifirma_aplicar_lista(CID, p$id, p$accion, p$objetivo,
         evento = list(usuario = "beto", modulo = "multifirma", accion = "multifirma_aplicar", descripcion = "x")))
ok("5.7 si las vigentes cambiaron mientras se firmaba, la propuesta caduca y no se aplica",
   !isTRUE(res$ok) && identical(res$motivo, "caducada") && !p$objetivo %in% tabla()$id)

reiniciar()
q(modificar_asesor_autorizado_agregar(CID, nueva(correo = "a@cliente.test"))); q(modificar_asesor_autorizado_agregar(CID, nueva(correo = "b@cliente.test")))
q(correr(TI_U, function(s) registrar(s, correo = "c@cliente.test")))
ok("5.8 con dos vigentes: «tope» en pantalla y no se propone ni escribe nada",
   nrow(tabla()) == 2L && any(AVISOS == tr("tablas.ajustes.asesor_autorizado.error.tope")))
id_a <- tabla()$id[1]
q(correr(TI_U, function(s) {
  s$setInputs(stg_btn_asesor_contexto = 1); s$setInputs(`asesor_autorizados_t-sel` = id_a)
  s$setInputs(aut_revocar = 1)
  ok("5.9 revocar pide confirmar: sin confirmar sigue vigente", is.na(tabla()$revocada_en[1]))
  s$setInputs(aut_revocar_si = 1)
}))
ev <- Filter(function(e) identical(e$accion, "asesor_autorizado_revocar"), EVENTOS)
ok("5.10 confirmado: revocada al momento, con su evento", !is.na(tabla()$revocada_en[1]) && tabla()$revocada_por[1] == "dani" &&
   length(ev) == 1L)
id_b <- tabla()$id[2]; PEDIDOS <- list()
q(correr(TI_U, function(s) {
  s$setInputs(stg_btn_asesor_contexto = 1); s$setInputs(`asesor_autorizados_t-sel` = id_b)
  s$setInputs(aut_revocar = 1); s$setInputs(aut_revocar_si = 1)
  ok("5.14 revocar con la credencial de hace 13 h: pide la huella y sigue vigente",
     length(PEDIDOS) == 1L && identical(PEDIDOS[[1]]$accion, "designar_receptor_asesor") &&
     identical(PEDIDOS[[1]]$id, s$ns("aut_revocar_si")) && is.na(tabla()$revocada_en[2]))
  s$userData$hd_credencial_at <- Sys.time(); s$setInputs(aut_revocar_si = 2)
  ok("5.15 confirmada la huella, la confirmacion seguia abierta y se revoca", !is.na(tabla()$revocada_en[2]))
}, fresca = FALSE))
assign(".mem_falla", KEY, envir = globalenv())
q(correr(TI_U, function(s) {
  s$setInputs(stg_btn_asesor_contexto = 1)
  ok("5.11 lectura fallida: lo dice, sin tabla ni boton de registrar",
     grepl(tr("tablas.ajustes.asesor_autorizado.lectura_fallida"), paste(unlist(s$output$aut_estado$html), collapse = ""), fixed = TRUE) &&
     !grepl("aut_nueva", paste(unlist(s$output$aut_acciones$html), collapse = ""), fixed = TRUE))
}))
assign(".mem_falla", character(), envir = globalenv())

assign(".s3_write", .w_orig, envir = globalenv())
terminar_prueba("test_asesor_autorizados")
