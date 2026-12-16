# =============================================================================
# tests/test_t188_permisos_lectura.R
# T188: the session's permissions (app.R, usuario_sesion()) came from two
# reads it did itself, each under tryCatch -> NULL. A FAILED read of the
# client's tiers_config.rds was "never configured": the registry's defaults,
# which can be MORE than the client set (an Admin whose payment confirmation
# the client switched off had it back). A failed usuarios.rds dropped the
# user's own overrides the same way. Silently, for the whole session. Now
# .permisos_leer() reads both strictly, as an opening table (the T171/T175
# mark, notice and retry), and a source that is not read gives
# permisos_minimos(): every key OFF but the tier's locked ones.
#
#   A  permisos_minimos() and permisos_fuente_vigente() (R/permisos.R).
#   B  The REAL server pieces of app.R, by parse (no copy): .permisos_*,
#      ver_como_rv, tier_efectivo, permisos_version, usuario_sesion. In
#      testServer over the in-memory S3 (tests/helpers/s3_memoria.R) with
#      the real R/persistence.R, R/apertura_lecturas.R and auth_load_usuarios():
#        B1  both read: the client's config and the user's overrides apply
#        B2  tiers_config fails: nothing the client switched off comes back
#        B3  usuarios.rds fails: the user's own "off" does not come back
#        B4  the notice of the opening names it; the retry gives the
#            configured permissions back (and a second failure keeps them closed)
#        B5  staff jump into a client whose config fails: closed, not the
#            IT tier's defaults
#        B6  jumps: each client's own config, never the previous client's
#        B7  a save in Usuarios (permisos_version) reads again; a failure
#            gets its notice there
#        B8  before sign-in: the same closed state as before T188
#        B9  staff at home: no client config is read
#   C  The wiring in app.R (AST): the reader's priority (after the read-ahead,
#      before everything else), the jump observer's re-read after
#      apertura_salto(), no S3 inside usuario_sesion(), the dictionaries.
# Counter-test: on 8a41d25d, A and C error, and B2, B3 and B5 give the
# escalation (the switched-off key comes back ON).
# No tier is written by hand: they come from the registry.
# Run from the repo root: Rscript --vanilla tests/test_t188_permisos_lectura.R
# =============================================================================
cat("=== test_t188_permisos_lectura ===\n\n")
source("tests/helpers/s3_memoria.R")
suppressPackageStartupMessages(library(shiny))
.i18n_dir <- file.path(getwd(), "www", "i18n")
for (f in c("R/i18n.R", "R/tier_registry.R", "R/permisos.R", "R/apertura_lecturas.R"))
  suppressMessages(source(f))
# auth_load_usuarios() and its strict reader, from R/auth.R (the rest reaches
# shinymanager and the credentials); its backfills never fire (every row has
# account_code and client_id) and the password migration is not this test's.
for (e in parse("R/auth.R", keep.source = FALSE))
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]]) %in% c("auth_load_usuarios", ".usuarios_leer_estricto", ".usuarios_existe"))
    eval(e, globalenv())
.migrate_legacy_passwords   <- function(raw, cid) raw
auth_invalidate_credentials <- function(client_id = NULL) invisible(NULL)

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

# ── The tiers and keys, from the registry ────────────────────────────────────
CID <- "acme"; CID_B <- "beta"; CID_HQ <- "hq"
NIV   <- niveles_cliente(); TI <- nivel_ti()
STAFF <- Filter(is_staff_tier, names(TIER_REGISTRY))[1]
.simples <- function(t) setdiff(permisos_claves(), c(permisos_bloqueados(t), permisos_internos(),
                                                     names(PERMISOS_DEDUCIDOS), unname(PERMISOS_DEDUCIDOS)))
# A client tier with a key its registry default has ON (what a client switches
# off) and one OFF (what it switches on).
.cand <- Filter(function(t) { d <- permisos_por_defecto(t); any(d[.simples(t)]) && any(!d[.simples(t)]) }, NIV)
T_ESC <- .cand[1]
.d    <- permisos_por_defecto(T_ESC)
K_ESC <- .simples(T_ESC)[.d[.simples(T_ESC)]][1]
K_ON  <- .simples(T_ESC)[!.d[.simples(T_ESC)]][1]
.dti  <- permisos_por_defecto(TI)
K_TI  <- .simples(TI)[.dti[.simples(TI)]][1]    # two keys the IT tier has ON by default
K_TI2 <- .simples(TI)[.dti[.simples(TI)]][2]
cat(sprintf("  tiers: client %s (key ON by default %s, OFF %s), IT %s (%s, %s), staff %s\n\n",
            T_ESC, K_ESC, K_ON, TI, K_TI, K_TI2, STAFF))
ok("0 the registry gives the cases this test needs",
   length(T_ESC) == 1L && !is.na(K_ESC) && !is.na(K_ON) && !is.na(K_TI) && !is.na(K_TI2) && !is.na(STAFF))

# ── A. R/permisos.R ──────────────────────────────────────────────────────────
cat("\n== A. permisos_minimos() y permisos_fuente_vigente() ==\n")
ok("A1 permisos_minimos(): every key, all OFF but the tier's locked ones", {
  m <- permisos_minimos(TI)
  identical(names(m), permisos_claves()) && all(m[permisos_bloqueados(TI)]) &&
    !any(m[setdiff(permisos_claves(), permisos_bloqueados(TI))])
})
ok("A2 permisos_minimos() of a client tier has none of its defaults that are not locked",
   !any(permisos_minimos(T_ESC)[.simples(T_ESC)]) && !permisos_minimos(T_ESC)[[K_ESC]])
ok("A3 an unknown tier: all OFF, exactly what permisos_resueltos() gives it (the closed state before sign-in)",
   identical(permisos_minimos(""), permisos_resueltos("")) && !any(permisos_minimos("")) &&
     identical(permisos_minimos(NA_character_), permisos_resueltos("")))
ok("A4 permisos_fuente_vigente(): read for this client (and user), yes", {
  permisos_fuente_vigente(list(ok = TRUE, cid = CID, valor = NULL), CID) &&
    permisos_fuente_vigente(list(ok = TRUE, cid = CID, user = "ana", valor = "{}"), CID, "ana")
})
ok("A5 permisos_fuente_vigente(): failed, another client, another user, nothing yet or no client: no", {
  !permisos_fuente_vigente(list(ok = FALSE, cid = CID), CID) &&
    !permisos_fuente_vigente(list(ok = TRUE, cid = CID_B, valor = list()), CID) &&
    !permisos_fuente_vigente(list(ok = TRUE, cid = CID, user = "bea", valor = "{}"), CID, "ana") &&
    !permisos_fuente_vigente(NULL, CID) && !permisos_fuente_vigente(list(ok = TRUE, cid = CID), NULL) &&
    !permisos_fuente_vigente(list(ok = NA, cid = CID), CID)
})

# ── B. The real server pieces ────────────────────────────────────────────────
cat("\n== B. las piezas reales de app.R (por parse) en testServer ==\n")
srv <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("server")),
              parse("app.R", keep.source = FALSE, encoding = "UTF-8"))
cuerpo   <- as.list(srv[[1]][[3]][[3]])[-1]
nombre_de <- function(e) if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]])) as.character(e[[2]]) else ""
PIEZAS <- c("ver_como_rv", "tier_efectivo", "permisos_version", ".permisos_cfg_rv", ".permisos_ov_rv",
            ".permisos_leer", ".permisos_fuentes", ".permisos_obs", ".permisos_releer_obs", "usuario_sesion")
elegidos <- Filter(function(e) nombre_de(e) %in% PIEZAS, cuerpo)
hallados <- vapply(elegidos, nombre_de, "")
ok("B0 app.R trae cada pieza una vez", all(vapply(PIEZAS, function(n) sum(hallados == n) == 1L, TRUE)))

servidor <- function(input, output, session) {
  info_rv <- reactiveVal(list(user = "unknown", name = "unknown", tier = "", client_id = CID, is_staff = FALSE))
  current_user_info   <- reactive(info_rv())
  home_client_id      <- reactiveVal(NULL)
  jump_client_id      <- reactiveVal(NULL)
  effective_client_id <- reactive({ jump_client_id() %||% home_client_id() })
  for (st in elegidos) eval(st)   # in this function's environment, in app.R's order
}

# The notices the session gets (R/apertura_lecturas.R calls this one).
AVISOS <- list()
.apertura_avisar <- function(session, texto, tipo = "warning", duracion = 15)
  AVISOS[[length(AVISOS) + 1L]] <<- list(texto = texto, tipo = tipo)

LLAVE_CFG <- function(cid) paste0(cid, "/tiers_config.rds")
LLAVE_USR <- function(cid) paste0(cid, "/usuarios.rds")
fila <- function(user, tier, cid, permisos = "{}") data.frame(
  id = paste0("id-", user), account_code = "U0001", username = user, password_hash = "x",
  display_name = user, tier = tier, client_id = cid, permisos = permisos, group_ids = "[]",
  allowed_clients = "[]", email = NA_character_, deleted = FALSE, activo = TRUE, stringsAsFactors = FALSE)
poner <- function(llave, valor) .mem_escribir(llave, valor)
limpiar <- function() {
  s3_memoria_reset(); AVISOS <<- list()
  for (env in list(.s3_missing_cache, .s3_preload_cache)) rm(list = ls(env, all.names = TRUE), envir = env)
}
correr <- function(guion) {
  caja <- new.env()   # expr assigns in testServer's own mask, not here
  # An error is that case's failure (its checks get NULL), never the end of the run.
  tryCatch(suppressWarnings(suppressMessages(testServer(servidor, {
    session$flushReact()
    g <- guion; environment(g) <- environment()   # sees the server's objects
    caja$out <- g(session)
  }))), error = function(e) message("  ERROR (testServer): ", conditionMessage(e)))
  caja$out
}
# Inside a guion: sign in, and the permissions as they are now.
entrar <- quote({
  info_rv(list(user = USUARIO, name = USUARIO, tier = NIVEL, client_id = CASA, is_staff = is_staff_tier(NIVEL)))
  home_client_id(CASA)
  session$flushReact()
})
p <- quote(isolate(usuario_sesion())$permisos)
CFG <- stats::setNames(list(stats::setNames(list(FALSE, TRUE), c(K_ESC, K_ON))), T_ESC)

# B1 -- both read.
limpiar()
poner(LLAVE_CFG(CID), CFG); poner(LLAVE_USR(CID), fila("ana", T_ESC, CID))
USUARIO <- "ana"; NIVEL <- T_ESC; CASA <- CID
r <- correr(function(session) { eval(entrar); list(p = eval(p), marcas = apertura_no_leidas(session)) })
ok("B1 leído: lo que el cliente apagó queda apagado y lo que prendió, prendido",
   identical(r$p[[K_ESC]], FALSE) && identical(r$p[[K_ON]], TRUE))
ok("B1b leído: exactamente permisos_resueltos() con su configuración, y sin marcas",
   identical(r$p, permisos_resueltos(T_ESC, "{}", CFG)) && !length(r$marcas))

# B2 -- tiers_config fails (the escalation in the base).
limpiar()
poner(LLAVE_CFG(CID), CFG); poner(LLAVE_USR(CID), fila("ana", T_ESC, CID))
.mem_falla <- LLAVE_CFG(CID)
r <- correr(function(session) { eval(entrar); list(p = eval(p), marcas = apertura_no_leidas(session)) })
ok(sprintf("B2 tiers_config no se leyó: %s (que el cliente apagó) NO vuelve a encenderse", K_ESC),
   identical(r$p[[K_ESC]], FALSE))
ok("B2b tiers_config no se leyó: permisos_minimos() del nivel, nunca los del registro",
   identical(r$p, permisos_minimos(T_ESC)))
ok("B2c tiers_config queda marcada en la sesión (la marca de T171)", "tiers_config" %in% r$marcas)

# B3 -- usuarios.rds fails: the user's own "off".
limpiar()
poner(LLAVE_USR(CID), fila("ana", T_ESC, CID, permisos = sprintf('{"%s": false}', K_ESC)))
r_ok <- correr(function(session) { eval(entrar); eval(p) })
.mem_falla <- LLAVE_USR(CID)
r <- correr(function(session) { eval(entrar); list(p = eval(p), marcas = apertura_no_leidas(session)) })
ok("B3 leído: el permiso que el usuario tiene apagado sale apagado", identical(r_ok[[K_ESC]], FALSE))
ok(sprintf("B3b usuarios.rds no se leyó: %s NO vuelve a encenderse (permisos_minimos)", K_ESC),
   identical(r$p[[K_ESC]], FALSE) && identical(r$p, permisos_minimos(T_ESC)))
ok("B3c permisos_usuario queda marcada en la sesión", "permisos_usuario" %in% r$marcas)

# B4 -- the opening's notice and its retry.
limpiar()
poner(LLAVE_CFG(CID), CFG); poner(LLAVE_USR(CID), fila("ana", T_ESC, CID))
.mem_falla <- LLAVE_CFG(CID)
r <- correr(function(session) {
  eval(entrar)
  prog <- NULL
  apertura_fin_fase2(session, programar = function(f, s) prog <<- f)   # the end of Phase 2
  aviso <- AVISOS[[length(AVISOS)]]
  .mem_falla <<- character()                                           # S3 answers again
  prog(); session$flushReact()
  list(aviso = aviso, despues = eval(p), marcas = apertura_no_leidas(session), ya = AVISOS[[length(AVISOS)]])
})
ok("B4 el aviso de la apertura nombra la configuración de niveles",
   grepl(tr("comun.carga.tabla.tiers_config"), r$aviso$texto, fixed = TRUE) && identical(r$aviso$tipo, "warning"))
ok("B4b el reintento lee y la sesión recupera sus permisos configurados, sola",
   identical(r$despues, permisos_resueltos(T_ESC, "{}", CFG)) && !"tiers_config" %in% r$marcas)
ok("B4c y avisa que ya se leyó", grepl(tr("comun.carga.tabla.tiers_config"), r$ya$texto, fixed = TRUE) &&
     identical(r$ya$tipo, "message"))
limpiar()
poner(LLAVE_CFG(CID), CFG); poner(LLAVE_USR(CID), fila("ana", T_ESC, CID))
.mem_falla <- LLAVE_CFG(CID)
r <- correr(function(session) {
  eval(entrar)
  prog <- NULL
  apertura_fin_fase2(session, programar = function(f, s) prog <<- f)
  prog(); session$flushReact()                                         # fails again
  list(p = eval(p), aviso = AVISOS[[length(AVISOS)]])
})
ok("B4d el reintento vuelve a fallar: siguen cerrados y el aviso pide recargar",
   identical(r$p, permisos_minimos(T_ESC)) && identical(r$aviso$tipo, "error") &&
     grepl(tr("comun.carga.tabla.tiers_config"), r$aviso$texto, fixed = TRUE))

# B5 -- a staff session jumps into a client whose config fails.
CFG_TI <- stats::setNames(list(stats::setNames(list(FALSE), K_TI)), TI)    # client A switched K_TI off for IT
CFG_TI_B <- stats::setNames(list(stats::setNames(list(FALSE), K_TI2)), TI) # client B, K_TI2
limpiar()
poner(LLAVE_USR(CID_HQ), fila("eva", STAFF, CID_HQ)); poner(LLAVE_CFG(CID_B), CFG_TI)
.mem_falla <- LLAVE_CFG(CID_B)
USUARIO <- "eva"; NIVEL <- STAFF; CASA <- CID_HQ
r <- correr(function(session) {
  eval(entrar)
  jump_client_id(CID_B); session$flushReact()
  list(tier = isolate(tier_efectivo()), p = eval(p), marcas = apertura_no_leidas(session))
})
ok("B5 staff dentro de un cliente: su nivel efectivo es el de TI", identical(r$tier, TI))
ok(sprintf("B5b la configuración del cliente no se leyó: %s (que el cliente apagó a TI) NO se enciende", K_TI),
   identical(r$p[[K_TI]], FALSE))
ok("B5c ... y es permisos_minimos() de TI: solo sus bloqueados", identical(r$p, permisos_minimos(TI)))
ok("B5d la lectura del cliente queda marcada", "tiers_config" %in% r$marcas)

# B6 -- jumps: each client's own config, never the previous one's.
CID_G <- "gamma"   # a client with no config saved
limpiar()
poner(LLAVE_USR(CID_HQ), fila("eva", STAFF, CID_HQ))
poner(LLAVE_CFG(CID), CFG_TI); poner(LLAVE_CFG(CID_B), CFG_TI_B)
r <- correr(function(session) {
  eval(entrar)
  jump_client_id(CID); session$flushReact();   en_a <- eval(p)
  jump_client_id(CID_G); session$flushReact(); en_g <- eval(p)
  jump_client_id(CID_B); session$flushReact(); en_b <- eval(p)
  jump_client_id(CID); session$flushReact();   otra_a <- eval(p)
  .mem_falla <<- LLAVE_CFG(CID_B)
  jump_client_id(CID_B); session$flushReact(); b_falla <- eval(p)
  list(en_a = en_a, en_g = en_g, en_b = en_b, otra_a = otra_a, b_falla = b_falla)
})
ok("B6 en el cliente A: su configuración (TI sin la llave que A le apagó)",
   identical(r$en_a, permisos_resueltos(TI, "{}", CFG_TI)) && identical(r$en_a[[K_TI]], FALSE) &&
     identical(r$en_a[[K_TI2]], TRUE))
ok("B6b en un cliente sin configuración: los valores del registro, nunca los de A",
   identical(r$en_g, permisos_resueltos(TI, "{}", NULL)) && identical(r$en_g[[K_TI]], TRUE))
ok("B6c en B: la de B (su llave apagada; la que A apagó, encendida)",
   identical(r$en_b, permisos_resueltos(TI, "{}", CFG_TI_B)) && identical(r$en_b[[K_TI]], TRUE) &&
     identical(r$en_b[[K_TI2]], FALSE))
ok("B6d de vuelta en A: otra vez la de A", identical(r$otra_a, r$en_a))
ok("B6e de A a un B que no se lee: cerrados, nunca la configuración de A",
   identical(r$b_falla, permisos_minimos(TI)) && identical(r$b_falla[[K_TI2]], FALSE))

# B7 -- a save in Usuarios (permisos_version) reads again.
limpiar()
poner(LLAVE_CFG(CID), CFG); poner(LLAVE_USR(CID), fila("ana", T_ESC, CID))
USUARIO <- "ana"; NIVEL <- T_ESC; CASA <- CID
CFG2 <- stats::setNames(list(stats::setNames(list(TRUE, FALSE), c(K_ESC, K_ON))), T_ESC)
r <- correr(function(session) {
  eval(entrar); antes <- eval(p)
  poner(LLAVE_CFG(CID), CFG2)                         # someone saved the tier config
  permisos_version(permisos_version() + 1L); session$flushReact(); nuevo <- eval(p)
  n_avisos <- length(AVISOS)
  .mem_falla <<- LLAVE_CFG(CID)
  permisos_version(permisos_version() + 1L); session$flushReact()
  list(antes = antes, nuevo = nuevo, falla = eval(p), avisos = AVISOS[seq_along(AVISOS) > n_avisos])   # (never x[-seq_len(0)]: that is empty)
})
ok("B7 tras guardar en Usuarios, la sesión lee la configuración nueva",
   identical(r$antes[[K_ESC]], FALSE) && identical(r$nuevo, permisos_resueltos(T_ESC, "{}", CFG2)))
ok("B7b si esa relectura falla: cerrados (nunca la copia anterior ni el registro)",
   identical(r$falla, permisos_minimos(T_ESC)))
ok("B7c ... con su aviso en ese momento",
   length(r$avisos) == 1L && grepl(tr("comun.carga.tabla.tiers_config"), r$avisos[[1]]$texto, fixed = TRUE))

# B8 -- before sign-in.
limpiar()
r <- correr(function(session) list(p = eval(p), marcas = apertura_no_leidas(session)))
ok("B8 antes de entrar: todo apagado, como antes de la T188, y sin leer nada",
   identical(r$p, permisos_resueltos("")) && !length(r$marcas) && .mem_escrituras == 0L)

# B9 -- staff at home: no client config read.
limpiar()
poner(LLAVE_USR(CID_HQ), fila("eva", STAFF, CID_HQ)); poner(LLAVE_CFG(CID_HQ), CFG)
.mem_falla <- LLAVE_CFG(CID_HQ)   # would mark it if it were read
USUARIO <- "eva"; NIVEL <- STAFF; CASA <- CID_HQ
r <- correr(function(session) { eval(entrar); list(p = eval(p), marcas = apertura_no_leidas(session)) })
ok("B9 staff en casa: sus permisos de staff, sin leer tiers_config",
   identical(r$p, permisos_resueltos(STAFF, "{}", NULL)) && !length(r$marcas))

# ── C. The wiring in app.R ───────────────────────────────────────────────────
cat("\n== C. el cableado en app.R ==\n")
texto_de <- function(e) paste(deparse(e, width.cutoff = 500L), collapse = "\n")
prioridades <- list()
recorrer <- function(e, nombre = "") {
  if (!is.call(e)) return(invisible())
  cab <- if (is.name(e[[1]])) as.character(e[[1]]) else ""
  v <- if (cab %in% c("observe", "observeEvent") && !is.null(e$priority))
    tryCatch(eval(e$priority, baseenv()), error = function(err) NULL) else NULL   # -1 is a call
  if (is.numeric(v) && length(v) == 1L) prioridades[[length(prioridades) + 1L]] <<- list(nombre = nombre, p = v)
  for (i in seq_along(e)[-1]) tryCatch({ x <- e[[i]]; if (!is.null(x) && is.call(x)) recorrer(x) }, error = function(err) NULL)
}
for (e in cuerpo) if (nzchar(nombre_de(e))) recorrer(e[[3]], nombre_de(e)) else recorrer(e)
pr   <- vapply(prioridades, function(x) as.numeric(x$p), 0); nom <- vapply(prioridades, `[[`, "", "nombre")
p_lee <- pr[nom == ".permisos_obs"]
otras <- pr[!nom %in% c(".permisos_obs", ".permisos_releer_obs")]
ok("C1 .permisos_obs lee después de la prelectura (la única de prioridad mayor) y antes de todo lo demás",
   length(p_lee) == 1L && sum(otras > p_lee) == 1L && max(otras) == 100 && all(otras[otras != 100] < p_lee))
salto <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("observeEvent")) &&
                  identical(texto_de(e[[2]]), "jump_client_id()") && grepl("apertura_salto(session)", texto_de(e), fixed = TRUE),
                cuerpo)
lineas <- if (length(salto) == 1L) vapply(as.list(salto[[1]][[3]])[-1], texto_de, "") else character()
i_salto <- which(lineas == "apertura_salto(session)")
i_perm  <- grep(".permisos_leer()", lineas, fixed = TRUE)
i_carga <- grep("^\\.ctx_load\\(", lineas)
ok("C2 el salto vuelve a leer los permisos que no se leyeron, justo tras apertura_salto() y antes de sus cargas",
   length(i_salto) == 1L && length(i_perm) == 1L && i_perm == i_salto + 1L && length(i_carga) && i_perm < min(i_carga) &&
     grepl("!isTRUE(.permisos_fuentes(current_user_info(), tier_efectivo())$leidos)", lineas[i_perm], fixed = TRUE))
pieza_txt <- function(n) { x <- Filter(function(e) nombre_de(e) == n, cuerpo); if (length(x)) texto_de(x[[1]]) else "" }
us <- pieza_txt("usuario_sesion")
ok("C3 usuario_sesion() no lee S3: ni .s3_read_with, ni .s3_leer_para_escribir, ni auth_load_usuarios",
   !grepl(".s3_read_with|.s3_leer_para_escribir|auth_load_usuarios|tryCatch", us) &&
     grepl("permisos_minimos(tier)", us, fixed = TRUE))
re <- pieza_txt(".permisos_releer_obs")
ok("C4 la relectura tras guardar en Usuarios avisa con apertura_fin_permisos()",
   grepl("apertura_fin_permisos(session)", re, fixed = TRUE) && grepl("permisos_version()", re, fixed = TRUE))
es <- jsonlite::fromJSON("www/i18n/es.json"); en <- jsonlite::fromJSON("www/i18n/en.json")
ok("C5 los dos nombres del aviso están en los dos diccionarios",
   all(c("comun.carga.tabla.tiers_config", "comun.carga.tabla.permisos_usuario") %in% intersect(names(es), names(en))))

s3_memoria_restaurar()
cat(sprintf("\n=== %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
