# =============================================================================
# tests/test_multifirma_nucleo.R
# The multi-signature core (R/multifirma.R), with S3 in memory
# (tests/helpers/s3_memoria.R, which restores aws.s3 on exit).
#   A  validation: 3-5 signers, 2 <= M <= N - 1, one mandatory, eligible accounts
#   B  arming: apagada -> armando -> encendida; 7 days; cancel
#   C  which actions are protected; a failed read is "error", never "libre"
#   D  propose, sign, apply: counts, lapsed target, single apply
#   E  nobody signs about themselves; one signature each; 48 h after a password change
#   F  reject, expire, the mandatory signer, suspension
#   G  the configuration itself: "nadie", turning it off, lapsing
#   H  a tampered change, a failed apply, a live claim
# Mutants at the end: each must make at least one case fail.
# From the repo root: Rscript --vanilla tests/test_multifirma_nucleo.R
# =============================================================================
cat("=== test_multifirma_nucleo ===\n\n")
.pass <- 0L; .fail <- 0L; .callado <- FALSE
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { if (!.callado) cat("  ERROR:", conditionMessage(e), "\n"); FALSE })
  if (isTRUE(result)) { if (!.callado) cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { if (!.callado) cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

source("tests/helpers/s3_memoria.R")
source("R/i18n.R")
source("R/tier_registry.R")
source("R/multifirma.R")

CID <- "cli_mf"
T0  <- as.POSIXct("2026-12-26 12:00:00", tz = "UTC")
hrs <- function(h) T0 + h * 3600
STAFF <- niveles_staff()[1]
CLI   <- niveles_cliente()
USUARIOS <- data.frame(
  username = c("ana", "beto", "caro", "dani", "eli", "hop"),
  tier     = c(nivel_ti(), CLI[2], CLI[3], CLI[2], CLI[2], STAFF),
  activo   = c(TRUE, TRUE, TRUE, TRUE, FALSE, TRUE),
  deleted  = FALSE, stringsAsFactors = FALSE)

cfg_de <- function(firmantes, m, obligatorio = character(), estado = "encendida", quien = "firmantes",
                   acciones = setdiff(MULTIFIRMA_ACCIONES, "multifirma")) {
  c0 <- multifirma_config_apagada()
  c0$estado <- estado; c0$m <- as.integer(m); c0$acciones <- acciones; c0$quien_cambia <- quien
  c0$firmantes <- data.frame(usuario = firmantes, obligatorio = firmantes %in% obligatorio,
                             acepto_en = "2026-12-01T00:00:00Z", suspendido_en = NA_character_, stringsAsFactors = FALSE)
  c0
}
poner_cfg <- function(cfg) assign(paste0(CID, "/", MULTIFIRMA_KEY), .mf_config_a_fila(cfg), envir = .mem)
encendida <- function(...) { s3_memoria_reset(); poner_cfg(cfg_de(c("ana", "beto", "caro"), 2, ...)) }
leer_props <- function() multifirma_propuestas_leer(CID, ahora = T0)
prop_banco <- function(sha = "sha-cuenta-1", cambio = list(cuenta = "1234", banco = "BBVA", clabe = "012345678901234567"), por = "dani")
  modificar_multifirma_proponer(CID, "cuentas_bancarias", "cta-1", cambio, objetivo_sha256 = sha, por = por, ahora = T0)

casos <- function() {
  # ── A ──
  ok("A1 3 firmantes, M = 2: válida", length(multifirma_validar(cfg_de(c("ana", "beto", "caro"), 2), USUARIOS)) == 0)
  ok("A2 M = N es inválida (M <= N - 1)", "m_invalido" %in% multifirma_validar(cfg_de(c("ana", "beto", "caro"), 3)))
  ok("A3 M = 1 es inválida", "m_invalido" %in% multifirma_validar(cfg_de(c("ana", "beto", "caro"), 1)))
  ok("A4 2 firmantes: pocos (no hay M válida)", all(c("firmantes_pocos", "m_invalido") %in% multifirma_validar(cfg_de(c("ana", "beto"), 2))))
  ok("A5 6 firmantes: muchos", "firmantes_muchos" %in% multifirma_validar(cfg_de(letters[1:6], 3)))
  ok("A6 dos obligatorios", "obligatorio_varios" %in% multifirma_validar(cfg_de(c("ana", "beto", "caro"), 2, obligatorio = c("ana", "beto"))))
  ok("A7 firmante repetido", "firmante_repetido" %in% multifirma_validar(cfg_de(c("ana", "ana", "caro"), 2)))
  ok("A8 una cuenta de staff no firma", "firmante_no_elegible" %in% multifirma_validar(cfg_de(c("ana", "beto", "hop"), 2), USUARIOS))
  ok("A9 una cuenta desactivada no firma", "firmante_no_elegible" %in% multifirma_validar(cfg_de(c("ana", "beto", "eli"), 2), USUARIOS))
  ok("A10 quien_cambia desconocido", "quien_cambia" %in% multifirma_validar(cfg_de(c("ana", "beto", "caro"), 2, quien = "todos")))

  # ── B ──
  s3_memoria_reset()
  r <- modificar_multifirma_armar(CID, c("Ana", "beto", "caro"), 2, obligatorio = "ana", por = "dani", usuarios = USUARIOS, ahora = T0)
  cfg <- multifirma_leer(CID)
  ok("B1 armar: queda en armando, sin aceptaciones", isTRUE(r$ok) && identical(cfg$estado, "armando") && all(is.na(cfg$firmantes$acepto_en)))
  ok("B2 armar valida (M = 3 de 3 se niega)", {
    s3_memoria_reset(); r2 <- modificar_multifirma_armar(CID, c("ana", "beto", "caro"), 3, por = "dani", usuarios = USUARIOS, ahora = T0)
    !isTRUE(r2$ok) && "m_invalido" %in% r2$detalle && identical(multifirma_leer(CID)$estado, "apagada")
  })
  s3_memoria_reset()
  modificar_multifirma_armar(CID, c("ana", "beto", "caro"), 2, por = "dani", usuarios = USUARIOS, ahora = T0)
  ok("B3 armar dos veces: no_apagada", identical(modificar_multifirma_armar(CID, c("ana", "beto", "caro"), 2, por = "dani", usuarios = USUARIOS, ahora = T0)$motivo, "no_apagada"))
  ok("B4 aceptar con contraseña cambiada hace 10 h: no", identical(modificar_multifirma_aceptar(CID, "ana", "contrasena", hrs(-10), ahora = T0)$motivo, "contrasena_reciente"))
  ok("B5 aceptar con contraseña cambiada hace 49 h: sí", isTRUE(modificar_multifirma_aceptar(CID, "ana", "contrasena", hrs(-49), ahora = T0)$ok))
  ok("B6 aceptar dos veces: ya_firmo", identical(modificar_multifirma_aceptar(CID, "ana", "huella", ahora = T0)$motivo, "ya_firmo"))
  ok("B7 alguien que no es firmante no acepta", identical(modificar_multifirma_aceptar(CID, "dani", "huella", ahora = T0)$motivo, "no_firmante"))
  modificar_multifirma_aceptar(CID, "beto", "huella", ahora = hrs(1))
  ok("B8 faltando uno, sigue armando", identical(multifirma_leer(CID)$estado, "armando"))
  r <- modificar_multifirma_aceptar(CID, "caro", "huella", ahora = hrs(2))
  ok("B9 al aceptar todos, encendida", isTRUE(r$encendida) && identical(multifirma_leer(CID)$estado, "encendida"))
  s3_memoria_reset()
  modificar_multifirma_armar(CID, c("ana", "beto", "caro"), 2, por = "dani", usuarios = USUARIOS, ahora = T0)
  r <- modificar_multifirma_aceptar(CID, "ana", "huella", ahora = T0 + 7 * 86400)
  ok("B10 a los 7 días se cancela y vuelve a apagada", identical(r$motivo, "armado_vencido") && identical(multifirma_leer(CID)$estado, "apagada"))
  s3_memoria_reset()
  modificar_multifirma_armar(CID, c("ana", "beto", "caro"), 2, por = "dani", usuarios = USUARIOS, ahora = T0)
  ok("B11 cancelar el armado (cierra, sin firmas)", isTRUE(modificar_multifirma_cancelar_armado(CID, "dani", ahora = T0)$ok) && identical(multifirma_leer(CID)$estado, "apagada"))

  # ── C ──
  s3_memoria_reset()
  ok("C1 apagada: nada se protege", identical(multifirma_estado_accion(CID, "cuentas_bancarias"), "libre"))
  encendida(acciones = c("cuentas_bancarias", "usuarios"))
  ok("C2 encendida: una acción de la lista se protege", identical(multifirma_estado_accion(CID, "cuentas_bancarias"), "protegida"))
  ok("C3 una acción apagada por el cliente no se protege", identical(multifirma_estado_accion(CID, "asesor_autorizado"), "libre"))
  ok("C4 la multifirma misma siempre se protege", identical(multifirma_estado_accion(CID, "multifirma"), "protegida"))
  .mem_falla <<- paste0(CID, "/", MULTIFIRMA_KEY)
  ok("C5 lectura fallida = error, nunca libre", identical(multifirma_estado_accion(CID, "cuentas_bancarias"), "error"))
  .mem_falla <<- character()
  ok("C6 una acción fuera de la lista detiene", inherits(tryCatch(multifirma_estado_accion(CID, "pagos"), error = function(e) e), "error"))
  ok("C7 sin client_id detiene", inherits(tryCatch(multifirma_leer(""), error = function(e) e), "error"))

  # ── D ──
  encendida()
  ok("D1 proponer sin multifirma encendida: no_protegida", {
    s3_memoria_reset(); identical(prop_banco()$motivo, "no_protegida")
  })
  encendida()
  p <- prop_banco()
  pr <- leer_props()
  ok("D2 la propuesta queda pendiente, con vencimiento a 72 h y el sha del cambio", isTRUE(p$ok) && nrow(pr) == 1 &&
       identical(pr$estado, "pendiente") && pr$vence_en == hrs(72) && identical(pr$cambio_sha256, .mf_sha_texto(pr$cambio)))
  ok("D3 quien no es firmante no firma", identical(modificar_multifirma_firmar(CID, p$id, "dani", "huella", ahora = T0)$motivo, "no_firmante"))
  f1 <- modificar_multifirma_firmar(CID, p$id, "ana", "huella", ahora = hrs(1))
  ok("D4 una firma de dos: no está lista", isTRUE(f1$ok) && !isTRUE(f1$lista) && f1$faltan == 1)
  llamadas <- list()
  aplicar <- function(cambio, evento = NULL) llamadas[[length(llamadas) + 1L]] <<- cambio
  ok("D5 aplicar sin las firmas: faltan_firmas", identical(modificar_multifirma_aplicar(CID, p$id, "sha-cuenta-1", aplicar, ahora = hrs(1))$motivo, "faltan_firmas") && !length(llamadas))
  f2 <- modificar_multifirma_firmar(CID, p$id, "beto", "contrasena", hrs(-100), ahora = hrs(2))
  ok("D6 la segunda firma la deja lista", isTRUE(f2$lista))
  r <- modificar_multifirma_aplicar(CID, p$id, "sha-cuenta-OTRO", aplicar, ahora = hrs(2))
  ok("D7 si el objeto cambió, caduca y no aplica nada", identical(r$motivo, "caducada") && !length(llamadas) && identical(leer_props()$estado, "caducada"))
  p <- prop_banco()
  modificar_multifirma_firmar(CID, p$id, "ana", "huella", ahora = hrs(1)); modificar_multifirma_firmar(CID, p$id, "caro", "huella", ahora = hrs(1))
  r <- modificar_multifirma_aplicar(CID, p$id, "sha-cuenta-1", aplicar, ahora = hrs(3))
  pr <- leer_props(); pr <- pr[pr$id == p$id, ]
  ok("D8 aplica una vez, con el cambio tal como se firmó", isTRUE(r$ok) && length(llamadas) == 1 &&
       identical(llamadas[[1]]$clabe, "012345678901234567") && identical(pr$estado, "aplicada"))
  ok("D9 aplicar otra vez: no_pendiente, sin segunda llamada", identical(modificar_multifirma_aplicar(CID, p$id, "sha-cuenta-1", aplicar, ahora = hrs(4))$motivo, "no_pendiente") && length(llamadas) == 1)
  ok("D10 firmar una aplicada: no_pendiente", identical(modificar_multifirma_firmar(CID, p$id, "beto", "huella", ahora = hrs(4))$motivo, "no_pendiente"))
  ok("D11 proponer sin huella del objeto: sin_objetivo", identical(prop_banco(sha = NA_character_)$motivo, "sin_objetivo"))

  # ── E ──
  encendida()
  p <- modificar_multifirma_proponer(CID, "usuarios", "beto", list(usuario = "beto", tier = nivel_ti()), objetivo_sha256 = "sha-beto", por = "ana", ahora = T0)
  ok("E1 nadie firma una propuesta sobre sí mismo", identical(modificar_multifirma_firmar(CID, p$id, "beto", "huella", ahora = T0)$motivo, "es_objetivo"))
  modificar_multifirma_firmar(CID, p$id, "ana", "huella", ahora = T0)
  ok("E2 una sola firma por persona", identical(modificar_multifirma_firmar(CID, p$id, "ANA ", "huella", ahora = T0)$motivo, "ya_firmo"))
  ok("E3 contraseña cambiada hace 47 h: no firma", identical(modificar_multifirma_firmar(CID, p$id, "caro", "contrasena", hrs(-47), ahora = T0)$motivo, "contrasena_reciente"))
  ok("E4 la huella sí firma aunque la contraseña sea reciente", isTRUE(modificar_multifirma_firmar(CID, p$id, "caro", "huella", hrs(-1), ahora = T0)$ok))
  ok("E5 un método desconocido no firma", identical(modificar_multifirma_firmar(CID, prop_banco()$id, "caro", "credencial_12h", ahora = T0)$motivo, "metodo"))

  # ── F ──
  encendida()
  p <- prop_banco()
  ok("F1 rechazar: la propuesta muere", isTRUE(modificar_multifirma_rechazar(CID, p$id, "caro", "no la conozco", ahora = hrs(1))$ok) &&
       identical(leer_props()$estado, "rechazada"))
  ok("F2 firmar una rechazada: no_pendiente", identical(modificar_multifirma_firmar(CID, p$id, "ana", "huella", ahora = hrs(1))$motivo, "no_pendiente"))
  ok("F3 otra propuesta sigue viva tras el rechazo", isTRUE(modificar_multifirma_firmar(CID, prop_banco()$id, "ana", "huella", ahora = hrs(1))$ok))
  ok("F4 quien no es firmante no rechaza", identical(modificar_multifirma_rechazar(CID, prop_banco()$id, "dani", ahora = hrs(1))$motivo, "no_firmante"))
  encendida()
  p <- prop_banco()
  ok("F5 a las 72 h vence (y se ve vencida al leer)", identical(modificar_multifirma_firmar(CID, p$id, "ana", "huella", ahora = hrs(72))$motivo, "vencida") &&
       identical(multifirma_propuestas_leer(CID, ahora = hrs(72))$estado, "vencida"))
  encendida(obligatorio = "ana")
  p <- prop_banco()
  modificar_multifirma_firmar(CID, p$id, "beto", "huella", ahora = T0)
  f <- modificar_multifirma_firmar(CID, p$id, "caro", "huella", ahora = T0)
  ok("F6 sin el obligatorio no está lista", !isTRUE(f$lista) && isTRUE(f$falta_obligatorio))
  ok("F7 con el obligatorio, lista", isTRUE(modificar_multifirma_firmar(CID, p$id, "ana", "huella", ahora = T0)$lista))
  encendida()
  p <- prop_banco()
  modificar_multifirma_firmar(CID, p$id, "ana", "huella", ahora = T0)
  s <- modificar_multifirma_suspender_firma(CID, "ana", ahora = hrs(1))
  ok("F8 suspender la propia firma: inmediato, aún alcanzable con 2 de 2", isTRUE(s$ok) && isTRUE(s$alcanzable))
  ok("F9 un suspendido no firma", identical(modificar_multifirma_firmar(CID, prop_banco()$id, "ana", "huella", ahora = hrs(1))$motivo, "suspendido"))
  ok("F10 la firma previa de un suspendido no cuenta", !isTRUE(modificar_multifirma_firmar(CID, p$id, "beto", "huella", ahora = hrs(1))$lista))
  s <- modificar_multifirma_suspender_firma(CID, "beto", ahora = hrs(2))
  ok("F11 con dos suspendidos ya no se alcanza M", isTRUE(s$ok) && !isTRUE(s$alcanzable) && !multifirma_alcanzable(multifirma_leer(CID)))

  # ── G ──
  encendida()
  base <- multifirma_leer(CID)
  nadie <- base; nadie$quien_cambia <- "nadie"
  p <- modificar_multifirma_proponer(CID, "multifirma", NA, list(config = nadie[c("estado", "m", "acciones", "quien_cambia", "firmantes")]), por = "ana", usuarios = USUARIOS, ahora = T0)
  modificar_multifirma_firmar(CID, p$id, "ana", "huella", ahora = T0); modificar_multifirma_firmar(CID, p$id, "beto", "huella", ahora = T0)
  r <- modificar_multifirma_aplicar(CID, p$id, ahora = hrs(1))
  ok("G1 «nadie» se pone con M firmas", isTRUE(r$ok) && identical(multifirma_leer(CID)$quien_cambia, "nadie"))
  ok("G2 con «nadie», ninguna propuesta cambia la configuración", identical(
    modificar_multifirma_proponer(CID, "multifirma", NA, list(config = base[c("estado", "m", "acciones", "quien_cambia", "firmantes")]), por = "ana", ahora = hrs(1))$motivo, "nadie"))
  ok("G3 con «nadie», las acciones protegidas siguen", isTRUE(prop_banco()$ok))
  encendida()
  base <- multifirma_leer(CID)
  mala <- base; mala$m <- 3L
  ok("G4 una configuración nueva inválida no se propone", identical(
    modificar_multifirma_proponer(CID, "multifirma", NA, list(config = mala[c("estado", "m", "acciones", "quien_cambia", "firmantes")]), por = "ana", usuarios = USUARIOS, ahora = T0)$motivo, "config_invalida"))
  off <- base; off$estado <- "apagada"
  p <- modificar_multifirma_proponer(CID, "multifirma", NA, list(config = off[c("estado", "m", "acciones", "quien_cambia", "firmantes")]), por = "ana", ahora = T0)
  modificar_multifirma_firmar(CID, p$id, "ana", "huella", ahora = T0); modificar_multifirma_firmar(CID, p$id, "caro", "huella", ahora = T0)
  modificar_multifirma_suspender_firma(CID, "beto", ahora = hrs(1))
  r <- modificar_multifirma_aplicar(CID, p$id, ahora = hrs(2))
  ok("G5 si la configuración cambió mientras se firmaba, caduca", identical(r$motivo, "caducada") && identical(multifirma_leer(CID)$estado, "encendida"))
  encendida()
  base <- multifirma_leer(CID); off <- base; off$estado <- "apagada"
  p <- modificar_multifirma_proponer(CID, "multifirma", NA, list(config = off[c("estado", "m", "acciones", "quien_cambia", "firmantes")]), por = "ana", ahora = T0)
  modificar_multifirma_firmar(CID, p$id, "ana", "huella", ahora = T0); modificar_multifirma_firmar(CID, p$id, "caro", "huella", ahora = T0)
  ok("G6 apagarla con firmas la deja apagada", isTRUE(modificar_multifirma_aplicar(CID, p$id, ahora = hrs(1))$ok) && identical(multifirma_leer(CID)$estado, "apagada"))

  # ── H ──
  encendida()
  p <- prop_banco()
  modificar_multifirma_firmar(CID, p$id, "ana", "huella", ahora = T0); modificar_multifirma_firmar(CID, p$id, "beto", "huella", ahora = T0)
  k <- paste0(CID, "/", MULTIFIRMA_PROPUESTAS_KEY)
  x <- get(k, envir = .mem); x$cambio <- sub("012345678901234567", "999999999999999999", x$cambio); assign(k, x, envir = .mem)
  llamadas <- list()
  r <- modificar_multifirma_aplicar(CID, p$id, "sha-cuenta-1", aplicar, ahora = hrs(1))
  ok("H1 un cambio alterado después de firmar no se aplica", identical(r$motivo, "cambio_alterado") && !length(llamadas))
  encendida()
  p <- prop_banco()
  modificar_multifirma_firmar(CID, p$id, "ana", "huella", ahora = T0); modificar_multifirma_firmar(CID, p$id, "beto", "huella", ahora = T0)
  r <- suppressMessages(modificar_multifirma_aplicar(CID, p$id, "sha-cuenta-1", function(cambio, evento = NULL) stop("S3 caído"), ahora = hrs(1)))
  ok("H2 si aplicar falla, la propuesta vuelve a pendiente", identical(r$motivo, "error_aplicar") && identical(leer_props()$estado, "pendiente"))
  x <- get(k, envir = .mem); x$estado <- "aplicando"; x$cerrada_en <- hrs(1); assign(k, x, envir = .mem)
  ok("H3 un reclamo vivo de otra sesión: no_pendiente", identical(modificar_multifirma_aplicar(CID, p$id, "sha-cuenta-1", aplicar, ahora = hrs(1) + 60)$motivo, "no_pendiente") && !length(llamadas))
  ok("H4 un reclamo de hace 16 min se puede retomar", isTRUE(modificar_multifirma_aplicar(CID, p$id, "sha-cuenta-1", aplicar, ahora = hrs(1) + 16 * 60)$ok) && length(llamadas) == 1)
}

suppressMessages(casos())   # the S3 layer's [S3_WRITE] lines

# ── Mutants ──────────────────────────────────────────────────────────────────
ORIGINAL <- readLines("R/multifirma.R", encoding = "UTF-8")
MUTANTES <- list(
  "M <= N - 1 quitado"                 = c("m > n - 1L", "m > n"),
  "firmarse a sí mismo"                = c('identical(u, .mf_usuario(prop$objetivo))', "FALSE"),
  "contraseña reciente aceptada"       = c("< MULTIFIRMA_REGLAS$espera_contrasena_horas", "< 0"),
  "aplicar sin revisar el objeto"      = c("!identical(as.character(actual), df$objetivo_sha256[i])", "FALSE"),
  "«nadie» ignorado"                   = c('identical(cfg$quien_cambia, "nadie")', "FALSE"),
  "cambio alterado aceptado"           = c("!identical(.mf_sha_texto(df$cambio[i]), df$cambio_sha256[i])", "FALSE"),
  "firmar dos veces"                   = c('if (u %in% .mf_usuario(firmas$usuario)) return("ya_firmo")', ""),
  "suspendidos cuentan"                = c("validas <- intersect(quienes, .mf_vigentes(cfg))", "validas <- intersect(quienes, .mf_usuario(cfg$firmantes$usuario))"),
  "lectura fallida = libre"            = c('if (is.null(cfg)) return("error")', 'if (is.null(cfg)) return("libre")'),
  "obligatorio ignorado"               = c("lista <- length(validas) >= as.integer(cfg$m) && all(oblig %in% validas)", "lista <- length(validas) >= as.integer(cfg$m)"),
  "nunca vence"                        = c('if (!is.na(prop$vence_en) && .mf_utc(ahora) >= .mf_utc(prop$vence_en)) return("vencida")', ""),
  "aplicar sin reclamo"                = c('marcar(df, i, "aplicando")', "df")
)
# With the app's %||% (R/global.R), which treats an empty vector and a lone NA
# as NULL: the rest of this file runs with base R's, which does not. Found by
# tests/test_multifirma_chromote.R: no mandatory signer read as one NA signer,
# so no proposal was ever ready.
cat("\n--- con el %||% de la app ---\n")
local({
  ex <- parse("R/global.R", encoding = "UTF-8")
  i <- which(vapply(ex, function(e) is.call(e) && identical(as.character(e[[1]]), "<-") && identical(as.character(e[[2]]), "%||%"), logical(1)))
  ok("A.0 R/global.R define su %||%", length(i) == 1L)
  previo <- get0("%||%", envir = globalenv(), inherits = FALSE)
  assign("%||%", eval(ex[[i[1]]][[3]], baseenv()), envir = globalenv())
  on.exit(if (is.null(previo)) rm("%||%", envir = globalenv()) else assign("%||%", previo, envir = globalenv()))
  cfg <- cfg_de(c("ana", "beto", "caro"), 2)
  cu <- multifirma_conteo(cfg, data.frame(usuario = c("ana", "beto"), en = "x", metodo = "contrasena"))
  ok("A.1 sin obligatorio, 2 de 3 firmas: lista, sin obligatorio que falte", isTRUE(cu$lista) && identical(cu$faltan, 0L) && !isTRUE(cu$falta_obligatorio))
  ok("A.2 sin obligatorio: alcanzable", isTRUE(multifirma_alcanzable(cfg)))
  cu2 <- multifirma_conteo(cfg_de(c("ana", "beto", "caro"), 2, obligatorio = "caro"), data.frame(usuario = c("ana", "beto"), en = "x", metodo = "contrasena"))
  ok("A.3 con obligatorio que no firmó: no lista", !isTRUE(cu2$lista) && isTRUE(cu2$falta_obligatorio))
  ok("A.4 un usuario NULL sigue siendo NA", identical(.mf_usuario(NULL), NA_character_) && identical(.mf_usuario(character()), character()))
})
cat("\n--- mutantes ---\n")
for (nm in names(MUTANTES)) {
  par <- MUTANTES[[nm]]
  txt <- paste(ORIGINAL, collapse = "\n")
  if (!grepl(par[1], txt, fixed = TRUE)) { ok(paste("mutante aplicable:", nm), FALSE); next }
  eval(parse(text = sub(par[1], par[2], txt, fixed = TRUE), encoding = "UTF-8"), globalenv())
  antes <- .fail; p0 <- .pass; .callado <- TRUE
  invisible(capture.output(suppressMessages(casos())))
  .callado <- FALSE
  atrapado <- .fail > antes
  .fail <- antes; .pass <- p0
  ok(paste("mutante atrapado:", nm), atrapado)
}
source("R/multifirma.R")

s3_memoria_restaurar()
cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail))
if (.fail > 0) quit(status = 1)
