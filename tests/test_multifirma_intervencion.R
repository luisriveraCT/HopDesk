# =============================================================================
# tests/test_multifirma_intervencion.R
# The HopDesk intervention in a multifirma (R/multifirma_intervencion.R and
# the internal action "intervencion" of R/multifirma.R), with S3 in memory
# (tests/helpers/s3_memoria.R). One case per row of the table in section 3 of
# INT_multifirma_paso0b.md, and the rules of section 2:
#   A  case A: under "nadie", M signers sign the request; it becomes the
#      request (pedida), with their signatures; the configuration waits
#   B  the top tier: three different people, the staff list, 48 h after a
#      password change; deny with a reason; one open request per client
#   C  the 72 h notice: applying before it ends fails; after it, once
#   D  objecting: case A cancels; case B pauses until resumed (with a
#      reason, the notice starts again) or revoked; any signer, suspended too;
#      not after the notice
#   E  expiries: the key 48 h after the notice; a request after 30 days
#   F  applying checks the key's holder, its state, the change's hash and the
#      configuration's hash (If-Match): a moved configuration cancels
#   G  the guardian: no reader of hop_grants.rds reads this file
# Mutants at the end: each must make at least one case fail.
# From the repo root: Rscript --vanilla tests/test_multifirma_intervencion.R
# =============================================================================
cat("=== test_multifirma_intervencion ===\n\n")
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
source("R/multifirma_intervencion.R")
.logs <- list()
log_action <- function(user, module, action, description, target_id = NA_character_, s3_key = NA_character_, metadata = NULL,
                       client_id = NULL, viewer_home_client_id = NULL) {
  .logs[[length(.logs) + 1L]] <<- list(user = user, action = action, metadata = metadata, client_id = client_id); invisible(TRUE) }
vencer_en <- function() vapply(Filter(function(l) identical(l$action, "multifirma_intervencion_vencer"), .logs), `[[`, character(1), "client_id")

CID <- "cli_mf"
T0  <- as.POSIXct("2026-12-26 12:00:00", tz = "UTC")
hrs <- function(h) T0 + h * 3600
STAFF_OK <- c("hop", "hop2")          # who may receive the key
PRINCIPAL <- "mouse"
cfg_de <- function(firmantes, m, quien = "nadie", suspendidos = character()) {
  c0 <- multifirma_config_apagada()
  c0$estado <- "encendida"; c0$m <- as.integer(m); c0$acciones <- "cuentas_bancarias"; c0$quien_cambia <- quien
  c0$firmantes <- data.frame(usuario = firmantes, obligatorio = FALSE, acepto_en = "2026-12-01T00:00:00Z",
                             suspendido_en = ifelse(firmantes %in% suspendidos, "2026-12-20T00:00:00Z", NA_character_),
                             stringsAsFactors = FALSE)
  c0
}
poner_cfg <- function(cfg) assign(paste0(CID, "/", MULTIFIRMA_KEY), .mf_config_a_fila(cfg), envir = .mem)
inicio <- function(...) { s3_memoria_reset(); poner_cfg(cfg_de(c("ana", "beto", "caro"), 2, ...)) }
# The change asked for: back to "los firmantes", same signers.
volver <- function() { n <- cfg_de(c("ana", "beto", "caro"), 2, quien = "firmantes"); list(config = n) }
inter <- function(ahora = T0) multifirma_intervenciones_leer(ahora)
una <- function(id, ahora = T0) { d <- inter(ahora); d[d$id %in% id, , drop = FALSE] }
SHA_PDF <- paste(rep("ab", 32), collapse = "")
# Case A, whole: ana proposes, ana and beto sign, the signed proposal becomes the request.
pedir_a <- function(ahora = T0) {
  p <- modificar_multifirma_proponer(CID, "intervencion", NA, volver(), por = "ana", ahora = ahora)
  if (!isTRUE(p$ok)) return(p)
  modificar_multifirma_firmar(CID, p$id, "ana", "contrasena", ahora = ahora)
  modificar_multifirma_firmar(CID, p$id, "beto", "huella", ahora = ahora)
  a <- modificar_multifirma_aplicar(CID, p$id, ahora = ahora)
  d <- inter(ahora); d <- d[d$client_id == CID, , drop = FALSE]
  list(ok = isTRUE(a$ok), prop = p, id = if (nrow(d)) d$id[nrow(d)] else NA_character_)
}
pedir_b <- function(ahora = T0, por = "hop2")
  modificar_multifirma_intervencion_pedir_b(CID, volver(), SHA_PDF, "RL-0042", por = por, ahora = ahora)
autorizar <- function(id, grantee = "hop", por = PRINCIPAL, ahora = T0, cambiada = NA)
  modificar_multifirma_intervencion_autorizar(id, por, grantee, STAFF_OK, "contrasena", cambiada, ahora = ahora)
aplicar <- function(id, por = "hop", ahora = hrs(73)) modificar_multifirma_intervencion_aplicar(id, por, "huella", ahora = ahora)

# ── The guardian (G): who reads hop_grants.rds never reads this file ─────────
# On the code's string constants and symbols (comments do not count).
.g_simbolos <- function(texto) {
  pd <- utils::getParseData(parse(text = texto, keep.source = TRUE))
  pd$text[pd$token %in% c("STR_CONST", "SYMBOL", "SYMBOL_FUNCTION_CALL")]
}
guardian_ok <- function(archivos) {
  malos <- character()
  for (f in names(archivos)) {
    s <- .g_simbolos(archivos[[f]])
    lee_grants <- any(grepl("hop_grants", s, fixed = TRUE))
    lee_inter  <- any(grepl("multifirma_intervenciones|MULTIFIRMA_INTERVENCION_KEY|multifirma_intervenciones_leer", s))
    if (lee_grants && lee_inter) malos <- c(malos, f)
  }
  structure(!length(malos), malos = malos)
}

casos <- function() {
  # ── A: case A ──
  inicio()
  r <- pedir_a()
  i <- una(r$id)
  ok("A1 con «nadie», M firmas sobre la solicitud la crean: pedida, caso A, folio MF-cli_mf-1",
     isTRUE(r$ok) && nrow(i) == 1L && identical(i$estado, "pedida") && identical(i$caso, "A") && identical(i$folio, "MF-cli_mf-1"))
  ok("A2 la solicitud guarda el mismo cambio y la misma huella que firmaron",
     identical(i$cambio_sha256, r$prop$cambio_sha256) && identical(.mf_sha_texto(i$cambio), i$cambio_sha256))
  ok("A3 ... y las dos firmas como respaldo",
     { f <- jsonlite::fromJSON(i$respaldo)$firmas; is.data.frame(f) && setequal(f$usuario, c("ana", "beto")) })
  ok("A4 la configuración no cambió (sigue «nadie»)", identical(multifirma_leer(CID)$quien_cambia, "nadie"))
  ok("A5 con «nadie», una propuesta de configuración normal se niega",
     identical(modificar_multifirma_proponer(CID, "multifirma", NA, volver(), por = "ana", ahora = T0)$motivo, "nadie"))
  ok("A6 con «los firmantes», la intervención no se propone (se usa la propuesta normal)", {
    inicio(quien = "firmantes")
    identical(modificar_multifirma_proponer(CID, "intervencion", NA, volver(), por = "ana", ahora = T0)$motivo, "no_nadie")
  })

  # ── B: the top tier ──
  inicio(); r <- pedir_a()
  ok("B1 una sola solicitud abierta por cliente", identical(pedir_b()$motivo, "ya_hay_una"))
  ok("B2 quien la pidió no la autoriza", identical(autorizar(r$id, por = "ana")$motivo, "misma_persona"))
  ok("B3 quien autoriza no se la da a sí mismo", identical(autorizar(r$id, grantee = PRINCIPAL)$motivo, "staff_no_valido") ||
       identical(autorizar(r$id, grantee = PRINCIPAL)$motivo, "misma_persona"))
  ok("B4 ... ni aunque esté en la lista del Staff", {
    x <- modificar_multifirma_intervencion_autorizar(r$id, "hop2", "hop2", STAFF_OK, "huella", ahora = T0)
    identical(x$motivo, "misma_persona")
  })
  ok("B5 solo alguien de la lista del Staff recibe la llave", identical(autorizar(r$id, grantee = "dani")$motivo, "staff_no_valido"))
  ok("B6 una contraseña cambiada hace menos de 48 h no autoriza",
     identical(autorizar(r$id, cambiada = hrs(-10))$motivo, "contrasena_reciente"))
  a <- autorizar(r$id)
  i <- una(r$id)
  ok("B7 autorizar: autorizada, con quien aplica, 72 h de aviso y 48 h más de llave",
     isTRUE(a$ok) && identical(i$estado, "autorizada") && identical(i$grantee, "hop") && identical(i$decidida_por, PRINCIPAL) &&
       identical(as.numeric(i$aviso_hasta), as.numeric(hrs(72))) && identical(as.numeric(i$expires_at), as.numeric(hrs(120))))
  ok("B8 autorizar dos veces se niega", identical(autorizar(r$id)$motivo, "no_pendiente"))
  inicio(); r <- pedir_a()
  ok("B9 negar pide un motivo", identical(modificar_multifirma_intervencion_negar(r$id, PRINCIPAL, "")$motivo, "sin_motivo"))
  n <- modificar_multifirma_intervencion_negar(r$id, PRINCIPAL, "no hay acuerdo", ahora = T0)
  ok("B10 negar: negada, con su motivo, y ya se puede pedir otra",
     isTRUE(n$ok) && identical(una(r$id)$estado, "negada") && identical(una(r$id)$motivo, "no hay acuerdo") && isTRUE(pedir_b()$ok))

  # ── C: the notice and applying ──
  inicio(); r <- pedir_a(); autorizar(r$id)
  ok("C1 antes de que terminen las 72 h no se aplica", identical(aplicar(r$id, ahora = hrs(71))$motivo, "en_aviso"))
  ok("C2 otro miembro del Staff no aplica (la llave es de uno)", identical(aplicar(r$id, por = "hop2")$motivo, "sin_llave"))
  ok("C3 el nivel principal tampoco", identical(aplicar(r$id, por = PRINCIPAL)$motivo, "sin_llave"))
  ok("C4 una contraseña cambiada hace menos de 48 h no aplica",
     identical(modificar_multifirma_intervencion_aplicar(r$id, "hop", "contrasena", hrs(60), ahora = hrs(73))$motivo, "contrasena_reciente"))
  x <- aplicar(r$id)
  cfg <- multifirma_leer(CID)
  ok("C5 después del aviso, quien tiene la llave aplica: la configuración cambia a «los firmantes»",
     isTRUE(x$ok) && identical(cfg$quien_cambia, "firmantes") && identical(cfg$cambiada_por, "hop"))
  ok("C6 ... la intervención queda aplicada y la llave usada", { i <- una(r$id, hrs(73)); identical(i$estado, "aplicada") && !is.na(i$usada_at) })
  ok("C7 la llave es de un solo uso", identical(aplicar(r$id, ahora = hrs(74))$motivo, "llave_no_vigente"))
  ok("C8 mientras otra aplicación ya reclamó la llave (usada_at, aún autorizada), una segunda no entra", {
    inicio(); r3 <- pedir_a(); autorizar(r3$id)
    k <- paste0("hd-admin/", MULTIFIRMA_INTERVENCION_KEY); d <- get(k, envir = .mem)
    d$usada_at[d$id == r3$id] <- hrs(73); assign(k, d, envir = .mem)
    identical(aplicar(r3$id, ahora = hrs(73.5))$motivo, "llave_no_vigente") && identical(multifirma_leer(CID)$quien_cambia, "nadie")
  })

  # ── D: objecting ──
  inicio(); r <- pedir_a(); autorizar(r$id)
  ok("D1 alguien que no es firmante no objeta", identical(modificar_multifirma_intervencion_objetar(CID, r$id, "dani", ahora = hrs(10))$motivo, "no_firmante"))
  o <- modificar_multifirma_intervencion_objetar(CID, r$id, "caro", ahora = hrs(10))
  ok("D2 caso A: una objeción la cancela", isTRUE(o$ok) && identical(una(r$id, hrs(10))$estado, "cancelada") && identical(una(r$id, hrs(10))$objetada_por, "caro"))
  ok("D3 ... y ya no se aplica", identical(aplicar(r$id)$motivo, "llave_no_vigente"))
  inicio(suspendidos = "caro"); b <- pedir_b(); autorizar(b$id)
  o <- modificar_multifirma_intervencion_objetar(CID, b$id, "caro", ahora = hrs(10))
  ok("D4 caso B: un firmante suspendido también objeta, y queda en pausa", isTRUE(o$ok) && identical(una(b$id, hrs(10))$estado, "objetada"))
  ok("D5 en pausa no se aplica", identical(aplicar(b$id)$motivo, "llave_no_vigente"))
  ok("D6 reanudar pide un motivo", identical(modificar_multifirma_intervencion_reanudar(b$id, PRINCIPAL, " ", ahora = hrs(20))$motivo, "sin_motivo"))
  re <- modificar_multifirma_intervencion_reanudar(b$id, PRINCIPAL, "el representante legal lo confirmó", ahora = hrs(20))
  i <- una(b$id, hrs(20))
  ok("D7 reanudar: autorizada otra vez, con el aviso de 72 h desde ahora y el motivo guardado",
     isTRUE(re$ok) && identical(i$estado, "autorizada") && identical(as.numeric(i$aviso_hasta), as.numeric(hrs(92))) &&
       identical(i$motivo, "el representante legal lo confirmó"))
  ok("D8 ... y se aplica cuando termina ese aviso, no antes",
     identical(aplicar(b$id, ahora = hrs(80))$motivo, "en_aviso") && isTRUE(aplicar(b$id, ahora = hrs(93))$ok))
  inicio(); r <- pedir_a(); autorizar(r$id)
  ok("D9 después del aviso ya no se objeta", identical(modificar_multifirma_intervencion_objetar(CID, r$id, "beto", ahora = hrs(73))$motivo, "fuera_de_aviso"))
  ok("D10 revocar una llave: revocada, y ya no se aplica",
     isTRUE(modificar_multifirma_intervencion_revocar(r$id, PRINCIPAL, ahora = hrs(73))$ok) && identical(aplicar(r$id, ahora = hrs(74))$motivo, "llave_no_vigente"))
  ok("D11 el caso A objetado no se reanuda", {
    inicio(); r2 <- pedir_a(); autorizar(r2$id); modificar_multifirma_intervencion_objetar(CID, r2$id, "beto", ahora = hrs(5))
    identical(modificar_multifirma_intervencion_reanudar(r2$id, PRINCIPAL, "x", ahora = hrs(6))$motivo, "no_pendiente")
  })

  # ── E: expiries ──
  inicio(); r <- pedir_a(); autorizar(r$id)
  ok("E1 la llave vence 48 h después del aviso: se lee vencida y no se aplica",
     identical(una(r$id, hrs(121))$estado, "vencida") && identical(aplicar(r$id, ahora = hrs(121))$motivo, "llave_no_vigente"))
  inicio(); b <- pedir_b(); .logs <<- list()
  ok("E2 una solicitud sin atender vence a los 30 días y ya no se autoriza",
     identical(una(b$id, T0 + 30 * 86400)$estado, "vencida") && identical(autorizar(b$id, ahora = T0 + 30 * 86400)$motivo, "no_pendiente"))
  ok("E2b la escritura que deja escrito el vencimiento lo registra una vez, en hd-admin y en el cliente",
     setequal(vencer_en(), c("hd-admin", CID)) && length(vencer_en()) == 2L)
  ok("E3 ... y el cliente puede volver a pedirla", isTRUE(pedir_b(ahora = T0 + 31 * 86400)$ok))
  ok("E3b un vencimiento ya escrito no se registra otra vez", length(vencer_en()) == 2L)

  # ── F: applying checks ──
  inicio(); b <- pedir_b(); autorizar(b$id)
  cfg <- multifirma_leer(CID); cfg$m <- 2L; cfg$firmantes$obligatorio[1] <- TRUE; poner_cfg(cfg)   # the configuration moved
  x <- aplicar(b$id)
  ok("F1 si la configuración cambió desde la solicitud, se cancela y no se toca nada",
     identical(x$motivo, "config_cambio") && identical(una(b$id, hrs(73))$estado, "cancelada") && isTRUE(multifirma_leer(CID)$firmantes$obligatorio[1]))
  inicio(); b <- pedir_b(); autorizar(b$id)
  k <- paste0("hd-admin/", MULTIFIRMA_INTERVENCION_KEY); d <- get(k, envir = .mem)
  d$cambio[d$id == b$id] <- sub('"firmantes"', '"nadie"', d$cambio[d$id == b$id], fixed = TRUE); assign(k, d, envir = .mem)
  ok("F2 un cambio alterado (otra huella) no se aplica", identical(aplicar(b$id)$motivo, "cambio_alterado") && identical(multifirma_leer(CID)$quien_cambia, "nadie"))
  ok("F3 caso B: el PDF sin huella válida no se sube", identical(modificar_multifirma_intervencion_pedir_b(CID, volver(), "x", "RL-1", "hop2", ahora = T0)$motivo, "sin_pdf"))
  ok("F4 ... ni sin folio", identical(modificar_multifirma_intervencion_pedir_b(CID, volver(), SHA_PDF, " ", "hop2", ahora = T0)$motivo, "sin_folio"))
  ok("F5 caso B: quien subió el PDF no recibe la llave", { inicio(); b <- pedir_b(); identical(autorizar(b$id, grantee = "hop2")$motivo, "misma_persona") })
  ok("F6 un cambio inválido no se pide (M = N)", {
    inicio(); n <- volver(); n$config$m <- 3L
    identical(modificar_multifirma_intervencion_pedir_b(CID, n, SHA_PDF, "RL-1", "hop2", ahora = T0)$motivo, "config_invalida")
  })
  ok("F7 los folios cuentan por cliente", {
    inicio(); b1 <- pedir_b(); modificar_multifirma_intervencion_negar(b1$id, PRINCIPAL, "x", ahora = T0)
    b2 <- pedir_b(); identical(c(b1$folio, b2$folio), c("MF-cli_mf-1", "MF-cli_mf-2"))
  })

  # ── G: the guardian ──
  archivos <- stats::setNames(lapply(list.files("R", pattern = "[.]R$", recursive = TRUE, full.names = TRUE),
                                     function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")),
                              list.files("R", pattern = "[.]R$", recursive = TRUE, full.names = TRUE))
  g <- guardian_ok(archivos)
  if (!isTRUE(g) && !.callado) cat("    lo leen juntos:", paste(attr(g, "malos"), collapse = ", "), "\n")
  ok("G1 ningún archivo de R/ lee hop_grants.rds y las intervenciones a la vez", isTRUE(g))
  ok("G2 el guardián atrapa uno que sí", !isTRUE(guardian_ok(list(x = 'a <- leer_hd_admin("hop_grants.rds", f); b <- multifirma_intervenciones_leer()'))))
  ok("G3 R/multifirma_intervencion.R no nombra hop_grants en su código",
     !any(grepl("hop_grants", .g_simbolos(archivos[["R/multifirma_intervencion.R"]]), fixed = TRUE)))
}

casos()

# ── Mutants ──────────────────────────────────────────────────────────────────
ORIG <- list(core = readLines("R/multifirma.R", encoding = "UTF-8"), inter = readLines("R/multifirma_intervencion.R", encoding = "UTF-8"))
MUTANTES <- list(
  "«nadie» acepta una propuesta de configuración" = c("core", 'if (identical(accion, "multifirma") && identical(cfg$quien_cambia, "nadie")) return(.mf_res(FALSE, "nadie"))', ""),
  "autorizarse a sí mismo"                 = c("inter", 'if (grantee %in% c(por, df$pedida_por[i])) { res <<- .mfi_res(FALSE, "misma_persona"); return(df) }', ""),
  "quien pidió autoriza"                   = c("inter", 'if (identical(por, df$pedida_por[i])) { res <<- .mfi_res(FALSE, "misma_persona"); return(df) }', ""),
  "aplicar sin llave"                      = c("inter", 'if (!identical(df$grantee[i], por)) { res <<- .mfi_res(FALSE, "sin_llave"); return(df) }', ""),
  "llave usada otra vez"                   = c("inter", '|| !is.na(df$usada_at[i])) { res <<- .mfi_res(FALSE, "llave_no_vigente")', ') { res <<- .mfi_res(FALSE, "llave_no_vigente")'),
  "llave vencida sirve"                    = c("inter", "v <- sin_atender | llave_vieja", "v <- sin_atender"),
  "llave en pausa sirve"                   = c("inter", 'if (!identical(df$estado[i], "autorizada") || !is.na(df$usada_at[i]))', 'if (!df$estado[i] %in% c("autorizada", "objetada") || !is.na(df$usada_at[i]))'),
  "aplicar otro SHA-256"                   = c("inter", "if (!identical(.mf_sha_texto(df$cambio[i]), df$cambio_sha256[i])) {", "if (FALSE) {"),
  "aplicar antes de las 72 h"              = c("inter", 'if (.mf_utc(ahora) < .mf_utc(df$aviso_hasta[i])) { res <<- .mfi_res(FALSE, "en_aviso"); return(df) }', ""),
  "aplicar sobre otra configuración"       = c("inter", 'if (!identical(multifirma_config_sha256(cfg), fila$objetivo_sha256)) stop("config_cambio", call. = FALSE)', ""),
  "caso A objetado solo se pausa"          = c("inter", 'if (identical(df$caso[i], "A")) { df$estado[i] <- "cancelada"; df$cerrada_en[i] <- .mf_utc(ahora) }', 'if (FALSE) {}'),
  "dos solicitudes abiertas"               = c("inter", "if (any(df$client_id %in% fila$client_id & df$estado %in% MULTIFIRMA_INTERVENCION_ABIERTAS)) {", "if (FALSE) {"),
  "objetar después del aviso"              = c("inter", '|| .mf_utc(ahora) >= .mf_utc(df$aviso_hasta[i])) {', ') {'),
  "vencer sin registro"                    = c("inter", "if (is.data.frame(vencidas) && nrow(vencidas)) .mfi_registrar_vencidas(vencidas)", "")
)
cat("\n--- mutantes ---\n")
for (nm in names(MUTANTES)) {
  par <- MUTANTES[[nm]]
  txt <- paste(ORIG[[par[1]]], collapse = "\n")
  if (!grepl(par[2], txt, fixed = TRUE)) { ok(paste("mutante aplicable:", nm), FALSE); next }
  eval(parse(text = sub(par[2], par[3], txt, fixed = TRUE), encoding = "UTF-8"), globalenv())
  antes <- .fail; p0 <- .pass; .callado <- TRUE
  invisible(capture.output(suppressMessages(tryCatch(casos(), error = function(e) .fail <<- .fail + 1L))))
  .callado <- FALSE
  atrapado <- .fail > antes
  .fail <- antes; .pass <- p0
  source("R/multifirma.R"); source("R/multifirma_intervencion.R")
  ok(paste("mutante atrapado:", nm), atrapado)
}

s3_memoria_restaurar()
cat(sprintf("\n%d PASS, %d FAIL\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
