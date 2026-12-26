# =============================================================================
# tests/test_asesor_staff_module.R -- the Staff advisor's panel and loop
# (R/asesor_staff_module.R; VEL_asesor_staff_paso0 §2, §4, §5, §6). In-memory
# S3, simulated API, fake keys, synthetic data; log_action() is captured.
#   1  who gets it: staff + can_use_asesor_staff + pilot bucket; a client, a
#      staff member without the permission or another bucket get no HTML;
#      without its key: «no configurado» and a forged send calls nothing
#   2  the panel only hides (cerrar = FALSE) and lives in app.R's main UI
#   3  a question outside a jump: the Staff key BY NAME, its own system
#      prompt, Staff tools (and the guide) but no client tool, the Staff
#      tool runs with its own ctx, the Staff consumption file under
#      hd-admin, one class-S row in hd-admin, the conversation log under
#      hd-admin with perfil «staff»
#   4  a jump: a new conversation with its line, the client's tools and
#      notes (of the jumped client), the opening line naming its K, the
#      «Resumen» button only inside a jump and only on a click; the jumped
#      client gets no log row; leaving the jump starts another conversation
#   5  the brake: 45 USD stops it (one asesor_staff_tope row) and leaves the
#      client advisor's alone; the daily limit of 40; a failed read
#   6  guardians: no jump assignment, no client key, no Sys.getenv, the new
#      actions classified S
#   7  client names and client_ids typed by hand go out as K (the jumped
#      client keeps its K001) and come back as names; without the registry
#      nothing is sent; the Staff tools get the person who asks
# Run from project root:  Rscript tests/test_asesor_staff_module.R
# =============================================================================
cat("=== test_asesor_staff_module ===\n\n")
source("tests/helpers/asesor_base.R")
DEV <- "antiguedad-rds-dev"
Sys.setenv(S3_BUCKET = DEV)
LLAVE_STAFF <- "sk-ant-STAFF-PRUEBA-NO-REAL"
Sys.setenv(ANTHROPIC_API_KEY_STAFF = LLAVE_STAFF)
CONS_STAFF   <- .s3_key(ASESOR_STAFF_CONSUMO_LLAVE, client_id = .HD_ADMIN_CID)
CONS_CLIENTE <- .s3_key(ASESOR_CONSUMO_LLAVE, client_id = .HD_ADMIN_CID)
lee <- function(k) get0(k, envir = .mem, inherits = FALSE)

# The simulated API also records the key's NAME each call asked for.
API$vars <- character()
.asesor_pedir <- function(cuerpo_json, var_llave = "ANTHROPIC_API_KEY") {
  API$llamadas <- API$llamadas + 1L
  API$cuerpos <- c(API$cuerpos, cuerpo_json)
  API$vars <- c(API$vars, var_llave)
  if (!length(API$cola)) stop("la API simulada no tiene respuesta en cola")
  r <- API$cola[[1]]; API$cola <- API$cola[-1]
  list(resultado = r)
}
assign(".asesor_pedir", .asesor_pedir, envir = globalenv())
reiniciar <- function(cola = list()) { api_reiniciar(cola); API$vars <- character(); LOG <<- list() }

LOG <- list()
log_action <- function(user, module, action, description, ..., metadata = NULL, client_id = NULL, viewer_home_client_id = NULL)
  LOG[[length(LOG) + 1L]] <<- list(user = user, module = module, action = action, metadata = metadata,
                                   client_id = client_id, casa = viewer_home_client_id)
assign("log_action", log_action, envir = globalenv())
de_accion <- function(a) Filter(function(l) identical(l$action, a), LOG)

# A Staff tool that reads nothing: it records the ctx it was given.
CTX_VISTO <- list()
ASESOR_STAFF_FUNCIONES$staff_pendientes <- function(ctx, tabla, entrada) {
  CTX_VISTO[[length(CTX_VISTO) + 1L]] <<- ctx
  list(herramienta = "staff_pendientes", estado = "ok", solicitudes_cliente = 2L)
}
# The notes of a jump: which client they were asked for.
NOTAS_DE <- character()
asesor_contexto_para_conversacion <- function(conv, cid, catalogo, ahora = Sys.time(), categorias_de = function(llave) character()) {
  NOTAS_DE <<- c(NOTAS_DE, cid); conv$notas_estado <- "sin_notas"; conv$notas_incluidas <- character(); "sin_notas"
}

STAFF <- usuario_de(nivel_tope(), user = "mouse", is_staff = TRUE)
r_ <- function(x) shiny::reactive(x)
SALTO <- NULL
shared_de <- function(u = STAFF, salto = NULL) {
  SALTO <<- shiny::reactiveVal(salto)
  list(usuario = r_(u), current_user_info = r_(list(user = u$user, name = u$user, tier = u$tier_real %||% u$tier,
                                                    is_staff = u$is_staff, allowed_clients = "[]", client_id = "hd-staff")),
       effective_client_id = shiny::reactive(SALTO() %||% "hd-staff"),
       home_client_id = r_("hd-staff"), jump_client_id = SALTO, tier_efectivo = r_(u$tier),
       moneda_base_cliente = r_(list(moneda = "MXN")), company_map = r_(CMAP), empresas_db = r_(EMPRESAS),
       df_combined_AR = r_(DF_AR), df_combined_AP = r_(DF_AP), pagar_hoy_db = r_(AGENDA),
       pasivos_provisions_db = r_(PROVISIONES), pasivos_liabilities_db = r_(PASIVOS),
       ctas_cuentas = r_(NULL), bancos_movimientos = r_(NULL),
       ic_mode = list(AR = r_("exclude"), AP = r_("exclude")), interco_v2 = r_(NULL))
}
correr_modulo <- function(expr, shared = shared_de()) {
  args <- list(shared = shared, tz = shiny::reactive("America/Mexico_City"))
  eval(bquote(later::with_temp_loop(shiny::testServer(asesorStaffServer, args = args, { session$flushReact(); .(substitute(expr)) }))))
}
html <- function(x) paste(unlist(x), collapse = "")
vacio <- function(x) is.null(x$html) || !nzchar(html(x$html))
# The log is saved by later::later(): run the loop until `k` exists (5 s at most).
esperar <- function(k) { t0 <- Sys.time()
  while (is.null(lee(k)) && as.numeric(difftime(Sys.time(), t0, units = "secs")) < 5) later::run_now(0.2)
  lee(k) }
cuerpo <- function(i) jsonlite::fromJSON(API$cuerpos[i], simplifyVector = FALSE)
nombres_tools <- function(i) vapply(cuerpo(i)$tools, function(t) t$name, "")

cat("== 1. Quién lo recibe ==\n")
s3_memoria_reset(); reiniciar()
correr_modulo({
  ok("1.1 staff con el permiso en dev: el panel se dibuja", grepl(tr("comun.asesor_staff.titulo"), html(output$ui$html), fixed = TRUE))
})
correr_modulo({
  ok("1.2 un cliente no recibe su HTML", vacio(output$ui) && vacio(output$panel))
  session$setInputs(enviar_txt = list(texto = "x", n = 1))
  ok("1.3 ni un envío forjado llama", API$llamadas == 0L)
}, shared = shared_de(u = usuario_de(nivel_tope(), user = "cli", is_staff = FALSE)))
correr_modulo({
  ok("1.4 staff sin can_use_asesor_staff: nada", vacio(output$ui))
}, shared = shared_de(u = usuario_de("hopdesk", is_staff = TRUE)))
Sys.setenv(S3_BUCKET = "otro-bucket")
correr_modulo({ ok("1.5 fuera del bucket del piloto: nada", vacio(output$ui)) })
Sys.setenv(S3_BUCKET = DEV)
Sys.unsetenv("ANTHROPIC_API_KEY_STAFF")
correr_modulo({
  ok("1.6 sin su llave: dice «no configurado» y no cae en la del cliente",
     grepl(tr("comun.asesor_staff.no_configurado"), html(output$panel$html), fixed = TRUE) &&
       nzchar(Sys.getenv("ANTHROPIC_API_KEY")))
  session$setInputs(enviar_txt = list(texto = "x", n = 1))
  ok("1.7 y un envío no llama", API$llamadas == 0L)
})
Sys.setenv(ANTHROPIC_API_KEY_STAFF = LLAVE_STAFF)

cat("\n== 2. El panel solo se oculta ==\n")
correr_modulo({
  h <- html(output$ui$html)
  ok("2.1 sin «Cerrar»: data-cerrable=0 y empieza oculto", grepl("data-cerrable=\"0\"", h, fixed = TRUE) &&
       grepl("data-estado=\"oculto\"", h, fixed = TRUE) && !grepl(tr("comun.panel.cerrar"), h, fixed = TRUE))
  ok("2.2 la línea de la bitácora en el pie", grepl(tr("comun.asesor_staff.bitacora"), html(output$panel$html), fixed = TRUE))
})
APP <- paste(readLines("app.R", encoding = "UTF-8"), collapse = "\n")
ok("2.3 app.R: lo carga, lo pone en la UI principal y arranca su servidor, una vez cada uno",
   lengths(regmatches(APP, gregexpr('source("R/asesor_staff_module.R")', APP, fixed = TRUE))) == 1L &&
     lengths(regmatches(APP, gregexpr('asesorStaffUI("ase_staff")', APP, fixed = TRUE))) == 1L &&
     lengths(regmatches(APP, gregexpr('asesorStaffServer("ase_staff", shared)', APP, fixed = TRUE))) == 1L)

cat("\n== 3. Una pregunta fuera de un salto ==\n")
s3_memoria_reset(); reiniciar(list(resp_tools(bloque_tool("s1", "staff_pendientes")), resp_texto("Hay **2** solicitudes.")))
CTX_VISTO <- list()
correr_modulo({
  output$panel
  session$setInputs(enviar_txt = list(texto = "¿Qué hay pendiente?", n = 1))
  conv <- session$returned$conversacion()
  ok("3.1 dos llamadas, las dos con el NOMBRE de la llave de Staff", API$llamadas == 2L &&
       identical(API$vars, rep("ANTHROPIC_API_KEY_STAFF", 2)) && !any(grepl(LLAVE_STAFF, API$cuerpos, fixed = TRUE)))
  b <- cuerpo(1)
  ok("3.2 su propio system, fijo", identical(b$system[[1]]$text, ASESOR_STAFF_SISTEMA) && length(b$system) == 1L)
  tl <- nombres_tools(1)
  ok("3.3 herramientas de Staff y la guía; ninguna del cliente fuera de un salto",
     all(names(ASESOR_STAFF_HERRAMIENTAS) %in% tl) && "ayuda_hopdesk" %in% tl && !any(setdiff(ASESOR_HERRAMIENTAS$id, "ayuda_hopdesk") %in% tl),
     paste(tl, collapse = ","))
  ok("3.4 la herramienta de Staff corrió una vez con su ctx (el usuario de la sesión)",
     length(CTX_VISTO) == 1L && identical(CTX_VISTO[[1]]$usuario, "mouse") && identical(conv$pregunta, NULL) &&
       identical(conv$pantalla[[2]]$rol, "asesor"))
  ok("3.5 la primera pregunta no lleva línea de salto", !grepl("Estas dentro del cliente", API$cuerpos[1], fixed = TRUE))
  d <- lee(CONS_STAFF)
  ok("3.6 consumo en el archivo de Staff (hd-admin, 1 pregunta, 2 llamadas); el del cliente intacto",
     is.data.frame(d) && nrow(d) == 1L && identical(d$client_id, .HD_ADMIN_CID) && identical(d$user, "mouse") &&
       d$preguntas == 1 && d$llamadas == 2 && is.null(lee(CONS_CLIENTE)))
  lg <- de_accion("asesor_staff_pregunta")
  ok("3.7 una fila S en hd-admin, con cifras y sin el texto", length(lg) == 1L && identical(lg[[1]]$client_id, .HD_ADMIN_CID) &&
       identical(lg[[1]]$casa, .T87_CASA_STAFF) && identical(lg[[1]]$metadata$resultado, "ok") &&
       identical(lg[[1]]$metadata$herramientas, "staff_pendientes") && identical(lg[[1]]$metadata$cliente_salto, "") &&
       !grepl("hay pendiente", asesor_json(lg), fixed = TRUE) && !length(de_accion("asesor_pregunta")),
     asesor_json(lapply(LOG, function(l) l[c("action", "client_id")])))
  idx <- esperar(.s3_key(asesor_bitacora_indice_llave(conv$bitacora_mes), client_id = .HD_ADMIN_CID))
  ok("3.8 la bitácora de la conversación, en hd-admin con perfil staff", is.data.frame(idx) && nrow(idx) == 1L &&
       identical(idx$perfil, "staff") && identical(idx$cliente_salto, "") && identical(idx$usuario, "mouse"),
     if (is.data.frame(idx)) asesor_json(idx[, intersect(c("perfil", "cliente_salto", "usuario"), names(idx)), drop = FALSE]) else "sin indice")
  ok("3.9 el pie muestra el gasto contra el tope de 50", grepl("50 USD", html(output$pie_estado$html), fixed = TRUE))
  ok("3.10 fuera de un salto no hay «Resumen de este cliente»", vacio(output$resumen))
})

cat("\n== 4. Saltos ==\n")
s3_memoria_reset(); reiniciar(list(resp_texto("Va bien."), resp_texto("Resumen."), resp_texto("Otra.")))
NOTAS_DE <- character()
correr_modulo({
  output$panel
  c0 <- session$returned$conversacion()
  SALTO("networks"); session$flushReact()
  c1 <- session$returned$conversacion()
  ok("4.1 entrar a un salto abre otra conversación y lo dice", !identical(c0, c1) &&
       identical(c1$pantalla[[1]]$texto, tr("comun.asesor_staff.cambio_cliente")) && identical(c1$salto, "networks") &&
       identical(c1$salto_k, "K001"))
  ok("4.2 dentro: «Resumen de este cliente»", grepl(tr("comun.asesor_staff.resumen"), html(output$resumen$html), fixed = TRUE))
  session$setInputs(enviar_txt = list(texto = "¿Cómo va?", n = 1))
  tl <- nombres_tools(1)
  ok("4.3 se ofrecen las herramientas del cliente y las de Staff", all(names(ASESOR_STAFF_HERRAMIENTAS) %in% tl) &&
       all(asesor_herramientas_ofrecidas(STAFF) %in% tl) && length(asesor_herramientas_ofrecidas(STAFF)) > 0L)
  m <- cuerpo(1)$messages[[1]]$content[[1]]$text
  ok("4.4 la pregunta abre con el K del cliente, nunca con su client_id", grepl("Estas dentro del cliente K001.", m, fixed = TRUE) &&
       !grepl("networks", API$cuerpos[1], fixed = TRUE))
  ok("4.5 las notas se piden una vez, para el cliente del salto", identical(NOTAS_DE, "networks"))
  ok("4.6 el resumen no se mandó solo al saltar", API$llamadas == 1L)
  session$setInputs(resumen_clic = 1)
  ok("4.7 con el clic manda la pregunta fija", API$llamadas == 2L &&
       identical(c1$pantalla[[length(c1$pantalla) - 1L]]$texto, tr("comun.asesor_staff.resumen_pregunta")) &&
       identical(NOTAS_DE, "networks"))
  lg <- de_accion("asesor_staff_pregunta")
  ok("4.8 el cliente del salto no recibe ninguna fila; la de hd-admin lo nombra",
     length(lg) == 2L && all(vapply(LOG, function(l) identical(l$client_id, .HD_ADMIN_CID), logical(1))) &&
       identical(lg[[1]]$metadata$cliente_salto, "networks"))
  idx <- esperar(.s3_key(asesor_bitacora_indice_llave(c1$bitacora_mes), client_id = .HD_ADMIN_CID))
  later::run_now(0.5)
  ok("4.9 bitácora en hd-admin con cliente_salto; nada en la carpeta del cliente",
     is.data.frame(idx) && all(idx$cliente_salto == "networks") &&
       is.null(lee(.s3_key(asesor_bitacora_indice_llave(c1$bitacora_mes), client_id = "networks"))))
  SALTO(NULL); session$flushReact()
  c2 <- session$returned$conversacion()
  ok("4.10 salir del salto: otra conversación, sin herramientas del cliente ni «Resumen»",
     !identical(c1, c2) && identical(c2$salto, "") && identical(c2$herramientas, "ayuda_hopdesk") && vacio(output$resumen))
  session$setInputs(enviar_txt = list(texto = "¿Y ahora?", n = 1))
  ok("4.11 fuera otra vez: sin línea de salto y sin pedir notas", !grepl("Estas dentro", API$cuerpos[3], fixed = TRUE) &&
       identical(NOTAS_DE, "networks"))
})

cat("\n== 5. Frenos ==\n")
mes <- asesor_mes_utc(); dia <- format(hoy_en("America/Mexico_City"))
STF <- asesor_perfil("staff")
semilla <- function(usd = 0, preguntas = 0L) {
  s3_memoria_reset()
  q(asesor_consumo_sumar(.HD_ADMIN_CID, "mouse", dia, list(entrada = 0, cache_escritura = 0, lectura = 0, salida = 0), usd, perfil = STF))
  if (preguntas) { d <- lee(CONS_STAFF); d$preguntas <- preguntas; s3_memoria_escribir_otro(CONS_STAFF, d) }
}
semilla(usd = 44.99); reiniciar()
correr_modulo({
  output$panel
  session$setInputs(enviar_txt = list(texto = "x", n = 1))
  session$setInputs(enviar_txt = list(texto = "y", n = 2))
  ok("5.1 45 USD: no llama, estado tope, el gasto a la vista", API$llamadas == 0L && identical(session$returned$estado(), "tope") &&
       grepl("44.99 USD", html(output$pie_estado$html), fixed = TRUE))
  ok("5.2 una sola fila asesor_staff_tope en hd-admin", length(de_accion("asesor_staff_tope")) == 1L &&
       identical(de_accion("asesor_staff_tope")[[1]]$client_id, .HD_ADMIN_CID))
  ok("5.3 el freno del cliente sigue abierto", isTRUE(asesor_freno(0.01)$ok))
})
semilla(preguntas = ASESOR_STAFF_MAX_PREGUNTAS_DIA); reiniciar()
correr_modulo({
  output$panel
  session$setInputs(enviar_txt = list(texto = "x", n = 1))
  ok("5.4 límite diario de 40: no llama", ASESOR_STAFF_MAX_PREGUNTAS_DIA == 40L && API$llamadas == 0L &&
       identical(session$returned$estado(), "limite_diario"))
})
semilla(preguntas = 35L); reiniciar(list(resp_texto("ok")))
correr_modulo({
  output$panel
  session$setInputs(enviar_txt = list(texto = "x", n = 1))
  ok("5.4b con 35 preguntas hoy (más que las 30 del cliente) todavía pregunta", API$llamadas == 1L &&
       identical(session$returned$estado(), "listo"))
})
semilla(usd = 1); .mem_falla <- CONS_STAFF; reiniciar()
correr_modulo({
  output$panel
  q(session$setInputs(enviar_txt = list(texto = "x", n = 1)))
  ok("5.5 consumo de Staff ilegible: no llama, no disponible", API$llamadas == 0L &&
       identical(session$returned$estado(), "no_disponible"))
})
.mem_falla <- character()

cat("\n== 6. Guardianes ==\n")
src <- paste(readLines("R/asesor_staff_module.R", encoding = "UTF-8"), collapse = "\n")
ex <- parse("R/asesor_staff_module.R", keep.source = FALSE)
llamadas <- function(e) { if (is.call(e)) c(deparse(e[[1]])[1], unlist(lapply(as.list(e)[-1], llamadas))) else character() }
todas <- unlist(lapply(ex, llamadas))
ok("6.1 no asigna jump_client_id ni llama a S3, saltos o accesos de visita",
   !grepl("jump_client_id\\s*\\(", gsub("shared\\$jump_client_id\\(\\)", "", src)) &&
     !any(grepl("^(aws\\.s3::|\\.s3_|s3_|modificar_hd_admin|leer_hd_admin|hop_grant|\\.hop_)", todas)))
ok("6.2 nunca nombra la llave del cliente ni lee variables de entorno",
   !grepl("ANTHROPIC_API_KEY\"", src, fixed = TRUE) && !grepl("Sys.getenv", src, fixed = TRUE) &&
     grepl(".asesor_pedir(json, var_llave = perfil$var_llave)", src, fixed = TRUE))
ok("6.3 las acciones nuevas son de clase S", identical(ACCIONES_STAFF$asesor_staff_pregunta$clase, "S") &&
     identical(ACCIONES_STAFF$asesor_staff_tope$clase, "S"))
ok("6.4 el system de Staff no lleva fecha, usuario ni cliente", !grepl("[0-9]{4}-[0-9]{2}", ASESOR_STAFF_SISTEMA) &&
     !grepl("networks|mouse|hd-admin", ASESOR_STAFF_SISTEMA))
ok("6.5 el system del cliente no cambió", identical(asesor_sistema_bloques(asesor_conversacion_nueva(character()))[[1]]$text, ASESOR_SISTEMA))

cat("\n== 7. Nombres de cliente escritos a mano ==\n")
REG_K <- data.frame(client_id = c("networks", "norteficticio", "puertoinventado"),
                    display_name = c("Networks Ficticia SA", "Transportes Norte Ficticio", "Puerto Inventado Logistica"),
                    status = "active", stringsAsFactors = FALSE)
s3_memoria_reset(); assign("hd-admin/client_registry.rds", REG_K, envir = .mem)
reiniciar(list(resp_texto("K002 va mejor que K003."), resp_texto("Listo.")))
correr_modulo({
  output$panel
  SALTO("networks"); session$flushReact()
  session$setInputs(enviar_txt = list(texto = "¿Cómo va transportes norte ficticio contra PuertoInventado y Networks?", n = 1))
  m <- cuerpo(1)$messages[[1]]$content[[1]]$text
  ok("7.1 los nombres y client_ids escritos salen como K; el del salto sigue siendo K001",
     grepl("K002 contra K003 y K001?", m, fixed = TRUE) && grepl("Estas dentro del cliente K001.", m, fixed = TRUE), m)
  ok("7.2 ningún nombre ni client_id en lo que se mandó",
     !any(grepl("norte ficticio|puertoinventado|networks|puerto inventado", API$cuerpos[1], ignore.case = TRUE)))
  ok("7.3 la persona sigue viendo lo que escribió", grepl("transportes norte ficticio contra PuertoInventado", html(output$mensajes$html), fixed = TRUE))
  ok("7.4 la respuesta vuelve con los nombres", grepl("Transportes Norte Ficticio va mejor que Puerto Inventado Logistica",
                                                      html(output$mensajes$html), fixed = TRUE))
})
# A failed registry read (never memoized): a fresh session where it fails.
s3_memoria_reset(); assign("hd-admin/client_registry.rds", REG_K, envir = .mem)
assign(".mem_falla", c(.mem_falla, "hd-admin/client_registry.rds"), envir = globalenv())
reiniciar(list(resp_texto("No debió llamarse.")))
correr_modulo({
  output$panel
  SALTO("networks"); session$flushReact()
  n0 <- API$llamadas
  session$setInputs(enviar_txt = list(texto = "¿Y Networks?", n = 2))
  ok("7.5 sin poder leer el registro: no se manda y lo dice", API$llamadas == n0 &&
       grepl(tr("comun.asesor_staff.sin_registro"), html(output$mensajes$html), fixed = TRUE) &&
       identical(session$returned$conversacion()$pantalla[[length(session$returned$conversacion()$pantalla)]]$rol, "aviso"))
  session$setInputs(resumen_clic = 1)
  ok("7.6 tampoco con el botón de resumen, y el aviso se ve otra vez", API$llamadas == n0 &&
       lengths(regmatches(html(output$mensajes$html), gregexpr(tr("comun.asesor_staff.sin_registro"), html(output$mensajes$html), fixed = TRUE))) == 2L)
  assign(".mem_falla", setdiff(.mem_falla, "hd-admin/client_registry.rds"), envir = globalenv())
})
s3_memoria_reset(); reiniciar(list(resp_tools(bloque_tool("s1", "staff_pendientes")), resp_texto("Ok.")))
CTX_VISTO <- list()
correr_modulo({
  output$panel
  session$setInputs(enviar_txt = list(texto = "¿Pendientes?", n = 1))
  ok("7.7 la herramienta de Staff recibe a quien pregunta, con su nivel real (principal: ve todo)",
     length(CTX_VISTO) == 1L && identical(CTX_VISTO[[1]]$usuario, "mouse") && is.function(CTX_VISTO[[1]]$visible) &&
       isTRUE(CTX_VISTO[[1]]$visible("cualquiera")))
})
cod <- function(texto, reg) { tb <- asesor_tabla_nueva(); list(t = asesor_staff_codificar_clientes(texto, tb, reg), tb = tb) }
REG_X <- data.frame(client_id = c("norte", "nortesur", "ab", "puntos"),
                    display_name = c("Norte", "Norte Sur SA", "AB", "P.U. (Ficticia) \\E SA"), stringsAsFactors = FALSE)
x1 <- cod("Norte Sur SA y Norte, nortesur; nortes, subnorte y norteño no; AB tampoco", REG_X)
ok("7.9 lo más largo primero, palabra completa, sin mayúsculas; menos de 3 letras se queda",
   identical(x1$t, "K001 y K002, K001; nortes, subnorte y norteño no; AB tampoco"), x1$t)
ok("7.10 el código guarda el nombre: la respuesta lo traduce", identical(asesor_traducir("K001 y K002", x1$tb), "Norte Sur SA y Norte"))
x2 <- cod("¿Y P.U. (Ficticia) \\E SA? ¿y PxU?", REG_X)
ok("7.11 los signos del nombre se buscan tal cual", identical(x2$t, "¿Y K001? ¿y PxU?"), x2$t)
ok("7.12 sin registro, vacío o texto vacío: el texto igual", identical(cod("Norte", NULL)$t, "Norte") &&
     identical(cod("Norte", REG_X[0, ])$t, "Norte") && identical(cod("", REG_X)$t, ""))
SIN_PERM <- usuario_de("hopdesk", extra = "can_use_asesor_staff", user = "luis", is_staff = TRUE)
s3_memoria_reset(); assign("hd-admin/client_registry.rds", REG_K, envir = .mem)
reiniciar(list(resp_tools(bloque_tool("s1", "staff_pendientes")), resp_texto("Ok.")))
CTX_VISTO <- list()
correr_modulo({
  output$panel
  session$setInputs(enviar_txt = list(texto = "¿Pendientes?", n = 1))
  ok("7.8 otro nivel de Staff sin clientes permitidos: su ctx no ve ninguno",
     length(CTX_VISTO) == 1L && identical(CTX_VISTO[[1]]$usuario, "luis") && !CTX_VISTO[[1]]$visible("networks") &&
       nrow(CTX_VISTO[[1]]$registro()) == 0L)
}, shared = shared_de(u = SIN_PERM))

terminar_prueba("test_asesor_staff_module")
