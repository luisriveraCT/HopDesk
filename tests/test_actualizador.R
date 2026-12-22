# =============================================================================
# tests/test_actualizador.R
# R/actualizador.R (FASE 1 del actualizador local por VPN): URL de la puerta,
# plan sin secretos, código de un solo uso, revocados, el .cmd y la promoción
# de lo que suben los equipos al snapshot. Sin AWS: almacén en memoria; nunca
# se parcha aws.s3.
# Run from project root:  Rscript tests/test_actualizador.R
# =============================================================================
cat("=== test_actualizador ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
falla <- function(expr) inherits(tryCatch({ force(expr); NULL }, error = function(e) e), "error")

suppressPackageStartupMessages({ library(dplyr); library(tibble) })
`%||%` <- function(a, b) if (is.null(a)) b else a
source("R/sap_api.R")
source("R/data_pipeline.R")
source("R/monedas.R")
source("R/erp_connector_registry.R")
source("R/actualizador.R")

almacen_memoria <- function() {
  m <- new.env(parent = emptyenv())
  list(m = m,
       get = function(k) if (exists(k, envir = m, inherits = FALSE)) get(k, envir = m) else NULL,
       put = function(k, t) { assign(k, t, envir = m); invisible(TRUE) },
       listar = function(p, despues_de = NULL) {
         k <- sort(ls(m, all.names = TRUE)); k <- k[startsWith(k, p)]
         if (!is.null(despues_de)) k <- k[k > despues_de]
         k
       })
}
leer <- function(al, k) jsonlite::fromJSON(al$get(k), simplifyVector = FALSE)

# ── A. URL de la puerta ──────────────────────────────────────────────────────
ok("A1 https con / final se acepta sin la /",
   identical(actualizador_url("https://abc.lambda-url.us-east-1.on.aws/"), "https://abc.lambda-url.us-east-1.on.aws"))
ok("A2 http solo a 127.0.0.1", identical(actualizador_url("http://127.0.0.1:8790"), "http://127.0.0.1:8790") &&
     is.na(actualizador_url("http://ejemplo.com")))
ok("A3 vacía, con ruta o con comillas -> NA",
   is.na(actualizador_url("")) && is.na(actualizador_url("https://a.com/x")) && is.na(actualizador_url("https://a.com\"&calc")))

# ── B. plan sin secretos ─────────────────────────────────────────────────────
conexiones <- tibble(
  id = c("c_1", "c_2", "c_3", "c_4"), client_id = "networks", label = "SAP",
  erp_type = c(SAP_B1_ERP_TYPE, SAP_B1_ERP_TYPE, SAP_B1_ERP_TYPE, "otro_erp"),
  company_initials = c('["NG","nl"]', '["XX"]', '["YY"]', '["ZZ"]'),
  config = c('{"url":"https://10.0.0.5:50000/b1s/v1","company":"NG_PROD","ssl_verify":"false","password":"no-debe-salir"}',
             '{"url":"https://x","company":"X"}', '{"url":"https://y","company":"Y"}', '{"url":"https://z"}'),
  secrets_encrypted = "CIFRADO-SECRETO", active = c(TRUE, FALSE, TRUE, TRUE), deleted = c(FALSE, FALSE, TRUE, FALSE))
plan <- actualizador_plan_construir(conexiones)
ok("B1 una conexión activa con 2 empresas -> 2 objetivos (en mayúsculas)",
   length(plan$objetivos) == 2L && identical(vapply(plan$objetivos, `[[`, "", "empresa"), c("NG", "NL")))
ok("B2 inactiva, borrada y tipo sin extraccion quedan fuera",
   all(vapply(plan$objetivos, `[[`, "", "id_conexion") == "c_1"))
ok("B3 la config solo lleva los campos del registro (sin password)",
   setequal(names(plan$objetivos[[1]]$config), c("url", "company", "ssl_verify")))
txt_plan <- .act_json(plan)
ok("B4 nada secreto en el plan publicado",
   !grepl("no-debe-salir|CIFRADO-SECRETO|secrets", txt_plan))
ok("B5 ssl_verify \"false\" -> false", identical(plan$objetivos[[1]]$config$ssl_verify, FALSE))
ok("B6 la extracción es la misma consulta de fetch_ar/fetch_ap",
   identical(plan$objetivos[[1]]$extraccion$libros$AR$campos, .SAP_AR_SELECT) &&
   identical(plan$objetivos[[1]]$extraccion$libros$AP$ruta, "/PurchaseInvoices") &&
   plan$cada_min == 30L)

# ── C. código de activación ──────────────────────────────────────────────────
al <- almacen_memoria()
t0 <- as.POSIXct("2026-12-22 18:00:00", tz = "UTC")
cod <- actualizador_emitir_codigo("networks", "ana.perez", "ana.perez", almacen = al, ahora = t0)
k_cod <- paste0("networks/actualizador/codigos/", as.character(openssl::sha256(cod)), ".json")
ok("C1 el código es base64url de 32 caracteres", grepl("^[A-Za-z0-9_-]{32}$", cod))
ok("C2 en S3 queda solo su hash, con vigencia de 24 h",
   !is.null(al$get(k_cod)) && identical(leer(al, k_cod)$vence, "2026-12-23T18:00:00Z") &&
   !any(grepl(cod, unlist(mget(ls(al$m), envir = al$m)), fixed = TRUE)))
ok("C3 dos códigos nunca se repiten", !identical(actualizador_codigo_nuevo(), actualizador_codigo_nuevo()))
ok("C4 cliente con ../ o usuario con | se rechazan",
   falla(actualizador_emitir_codigo("../hd-admin", "ana", "ana", almacen = al)) &&
   falla(actualizador_emitir_codigo("networks", "ana|x", "ana", almacen = al)))

# ── D. plan publicado y revocados ────────────────────────────────────────────
actualizador_publicar_plan("networks", conexiones, almacen = al)
ok("D1 publica plan.json y crea revocados.json vacío",
   length(leer(al, "networks/actualizador/plan.json")$objetivos) == 2L &&
   identical(leer(al, "networks/actualizador/revocados.json"), list(equipos = list(), usuarios = list())))
actualizador_revocar("networks", id_equipo = "eq_0000000000000001", almacen = al)
actualizador_publicar_plan("networks", conexiones, almacen = al)
ok("D2 publicar otra vez no borra los revocados",
   identical(actualizador_revocados("networks", al)$equipos, "eq_0000000000000001"))
actualizador_revocar("networks", usuario = "luis", almacen = al)
actualizador_revocar("networks", id_equipo = "eq_0000000000000001", almacen = al)
r <- actualizador_revocados("networks", al)
ok("D3 revocar acumula y no repite",
   identical(r$equipos, "eq_0000000000000001") && identical(r$usuarios, "luis"))

# ── E. equipos ───────────────────────────────────────────────────────────────
reg_equipo <- function(id, usuario) al$put(paste0("networks/erp_entrante/_equipos/", id, ".json"), .act_json(list(
  id_equipo = id, usuario = usuario, alta = "2026-12-22T18:00:00Z",
  huella = list(nombre_equipo = "LAPTOP", usuario_windows = "ana"))))
reg_equipo("eq_0000000000000001", "ana.perez"); reg_equipo("eq_00000000000000aa", "luis")
reg_equipo("eq_00000000000000bb", "beto")
eqs <- actualizador_equipos("networks", al)
ok("E1 lista los equipos y marca revocado por equipo y por usuario",
   nrow(eqs) == 3L && identical(eqs$revocado[match(c("eq_0000000000000001", "eq_00000000000000aa", "eq_00000000000000bb"), eqs$id_equipo)],
                                c(TRUE, TRUE, FALSE)))

# ── F. el .cmd ───────────────────────────────────────────────────────────────
plantilla <- "@echo off\r\nset URL={{PUERTA_URL}}\r\nset C={{CLIENTE}}\r\nset U={{USUARIO}}\r\nset K={{CODIGO}}\r\n#HOPDESK-PS1-INICIO#\r\n{{ACTUALIZADOR_PS1}}"
ps1 <- "# texto del ps1 que menciona {{CODIGO}} y {{CLIENTE}}\r\nWrite-Host 'hola'"
cmd <- actualizador_cmd_rellenar(plantilla, "https://abc.lambda-url.us-east-1.on.aws", "networks", "ana.perez", cod, ps1)
ok("F1 rellena los cuatro valores", grepl(paste0("set K=", cod), cmd, fixed = TRUE) &&
     grepl("set U=ana.perez", cmd, fixed = TRUE) && grepl("set C=networks", cmd, fixed = TRUE))
ok("F2 el texto del .ps1 entra tal cual (sus {{…}} no se sustituyen)",
   grepl("menciona {{CODIGO}} y {{CLIENTE}}", cmd, fixed = TRUE))
ok("F3 valores que romperían el .cmd se rechazan",
   falla(actualizador_cmd_rellenar(plantilla, "https://a.com", "networks", "ana\"&calc", cod, ps1)) &&
   falla(actualizador_cmd_rellenar(plantilla, "https://a.com", "networks", "ana", "abc%PATH%defghijklmnopqrstu", ps1)) &&
   falla(actualizador_cmd_rellenar(plantilla, "http://evil.com", "networks", "ana", cod, ps1)) &&
   falla(actualizador_cmd_rellenar(plantilla, "https://a.com", "Net works", "ana", cod, ps1)))
ok("F4 una plantilla sin un marcador se rechaza",
   falla(actualizador_cmd_rellenar(sub("{{CODIGO}}", "", plantilla, fixed = TRUE), "https://a.com", "networks", "ana", cod, ps1)))

cmd_real <- actualizador_cmd_desde_archivos("https://abc.lambda-url.us-east-1.on.aws", "networks", "ana.perez", cod)
ps1_real <- rawToChar(readBin(file.path(ACTUALIZADOR_DIR, ACTUALIZADOR_PS1), "raw", 1e7)); Encoding(ps1_real) <- "UTF-8"
marca <- "#HOPDESK-PS1-INICIO#"
extraido <- sub("^\ufeff", "", trimws(substring(cmd_real, regexpr(marca, cmd_real, fixed = TRUE) + nchar(marca)), "left"))
ok("F5 con los archivos reales: empieza con @echo off (sin BOM), todo en CRLF",
   startsWith(cmd_real, "@echo off\r\n") && !grepl("(?<!\r)\n", cmd_real, perl = TRUE) &&
   !grepl("{{", substring(cmd_real, 1, regexpr(marca, cmd_real, fixed = TRUE)), fixed = TRUE))
ok("F6 el .ps1 que extrae el .cmd es idéntico al del repo",
   identical(extraido, sub("^\ufeff", "", ps1_real)))

# ── G. promoción ─────────────────────────────────────────────────────────────
homologar_falso <- function(df, ledger) tibble(Documento = as.character(df$DocNum), Importe = as.numeric(df$DocTotal), Libro = ledger)
registro_falso <- list(sap_b1_service_layer = list(homologate_fn = "homologar_falso"))
cmap <- c(NG = "Networks Global", NL = "Networks Log")

nuevo_almacen_g <- function() {
  a <- almacen_memoria()
  a$put("networks/erp_entrante/_equipos/eq_00000000000000e1.json",
        .act_json(list(id_equipo = "eq_00000000000000e1", usuario = "ana.perez")))
  a
}
paquete <- function(a, corrida, generado, objetivos, cliente = "networks", eq = "eq_00000000000000e1") {
  a$put(sprintf("networks/erp_entrante/%s/%s_datos.json", eq, corrida), .act_json(list(
    version = 1, cliente = cliente, id_equipo = eq, corrida = corrida, generado = generado, objetivos = objetivos)))
}
reporte <- function(a, corrida, eq = "eq_00000000000000e1") {
  a$put(sprintf("networks/erp_entrante/%s/%s_reporte.json", eq, corrida), .act_json(list(
    version = 1, corrida = corrida, duracion_seg = 4.2, huella = list(nombre_equipo = "LAPTOP-ANA"),
    objetivos = list(list(empresa = "NG", estado = "ok", filas = list(AR = 2, AP = 1))))))
}
obj <- function(emp, ar, ap = list(), estado = "ok")
  list(id_conexion = "c_1", erp_type = SAP_B1_ERP_TYPE, empresa = emp, estado = estado,
       libros = list(AR = ar, AP = ap))
fila <- function(n, total) list(DocNum = n, DocTotal = total, NumAtCard = NULL)

deps_falsos <- function() {
  e <- new.env()
  e$snap <- list(AR = tibble(Documento = c("viejo-ng", "viejo-nl"), Importe = c(1, 2), Libro = "AR",
                             Empresa = c("Networks Global", "Networks Log")),
                 AP = tibble(Documento = "ap-nl", Importe = 3, Libro = "AP", Empresa = "Networks Log"))
  e$estado <- tibble(id = character(), valor = character())
  e$logs <- list(); e$guardados <- 0L
  e$deps <- list(
    estado = function() e$estado,
    guardar_estado = function(c) {
      for (i in seq_len(nrow(c))) {
        j <- which(e$estado$id == c$id[i])
        if (length(j)) { if (c$valor[i] > e$estado$valor[j]) e$estado$valor[j] <- c$valor[i] }
        else e$estado <- add_row(e$estado, id = c$id[i], valor = c$valor[i])
      }
    },
    cargar_snapshot = function(lib) e$snap[[lib]],
    guardar_snapshot = function(df, lib) { e$snap[[lib]] <- df; e$guardados <- e$guardados + 1L },
    log = function(u, a, d, id, m) e$logs[[length(e$logs) + 1L]] <- list(u = u, a = a, d = d, id = id))
  e
}

a <- nuevo_almacen_g(); e <- deps_falsos()
paquete(a, "20261222T180000Z_aaaaaa", "2026-12-22T18:00:05Z",
        list(obj("NG", list(fila(10, 100), fila(11, 110)), list(fila(12, 5))), obj("ZZ", list(fila(1, 1)))))
reporte(a, "20261222T180000Z_aaaaaa")
r <- actualizador_promover("networks", cmap, a, e$deps, registro = registro_falso)
ok("G1 reemplaza solo la empresa que trajo la corrida (NG) y deja NL",
   setequal(e$snap$AR$Documento, c("10", "11", "viejo-nl")) && all(e$snap$AR$Empresa[e$snap$AR$Documento %in% c("10", "11")] == "Networks Global"))
ok("G2 en AP también: entra la de NG, se queda la de NL", setequal(e$snap$AP$Documento, c("12", "ap-nl")))
ok("G3 una empresa que no está en el mapa del cliente (ZZ) se ignora",
   !any(e$snap$AR$Documento == "1") && identical(r$empresas, "NG"))
ok("G4 el reporte queda en la bitácora una vez, con el equipo y las filas",
   length(e$logs) == 1L && e$logs[[1]]$a == "corrida" && e$logs[[1]]$u == "ana.perez" &&
   grepl("LAPTOP-ANA", e$logs[[1]]$d) && grepl("NG:ok AR=2 AP=1", e$logs[[1]]$d, fixed = TRUE))

g_antes <- e$guardados
r2 <- actualizador_promover("networks", cmap, a, e$deps, registro = registro_falso)
ok("G5 una segunda vuelta no reprocesa nada", r2$paquetes == 0L && r2$reportes == 0L && e$guardados == g_antes)

paquete(a, "20261222T183000Z_bbbbbb", "2026-12-22T17:00:00Z", list(obj("NG", list(fila(99, 9)))))
r3 <- actualizador_promover("networks", cmap, a, e$deps, registro = registro_falso)
ok("G6 un paquete con datos MÁS VIEJOS (pendiente reenviado) no pisa los nuevos",
   !any(e$snap$AR$Documento == "99") && r3$paquetes == 1L && !length(r3$empresas))

paquete(a, "20261222T190000Z_cccccc", "2026-12-22T19:00:00Z", list(obj("NG", list(fila(20, 1)))), cliente = "otro")
r4 <- actualizador_promover("networks", cmap, a, e$deps, registro = registro_falso)
ok("G7 un paquete que dice ser de otro cliente se rechaza", r4$rechazados == 1L && !any(e$snap$AR$Documento == "20"))

paquete(a, "20261222T193000Z_dddddd", "2026-12-22T19:30:00Z",
        list(obj("NG", list(), estado = "sin_acceso"), obj("NL", list(fila(30, 3)))))
r5 <- actualizador_promover("networks", cmap, a, e$deps, registro = registro_falso)
ok("G8 sin acceso a NG: NG se queda como estaba; NL se actualiza",
   setequal(e$snap$AR$Documento, c("10", "11", "30")) && identical(r5$empresas, "NL"))

paquete(a, "20261222T200000Z_eeeeee", "2026-12-22T20:00:00Z", list(obj("NG", list(), list())))
invisible(actualizador_promover("networks", cmap, a, e$deps, registro = registro_falso))
ok("G9 NG respondió con 0 facturas: sale del snapshot (como hoy fetch_all_companies)",
   setequal(e$snap$AR$Documento, "30"))

paquete(a, "20261222T203000Z_gggggg", "2026-12-22T20:30:00Z", list(obj("NL", list(fila(40, 1), fila(41, 2)))))
homologar_falso_vacio <- function(df, ledger) homologar_falso(df, ledger)[0, ]
r12 <- actualizador_promover("networks", cmap, a, e$deps,
                             registro = list(sap_b1_service_layer = list(homologate_fn = "homologar_falso_vacio")))
ok("G12 llegan facturas y la conversión no deja ninguna: se rechaza y NL conserva lo que tenía",
   r12$rechazados == 1L && setequal(e$snap$AR$Documento, "30") && !length(r12$empresas))

# Las marcas solo avanzan.
e$deps$guardar_estado(tibble(id = "empresa:NG", valor = "2000-01-01T00:00:00Z"))
ok("G10 las marcas de estado nunca retroceden",
   identical(e$estado$valor[e$estado$id == "empresa:NG"], "2026-12-22T20:00:00Z"))

# Con la homologación real de SAP: lo que sube el equipo (JSON crudo de Service
# Layer) se convierte igual que lo que trae fetch_ar().
a2 <- nuevo_almacen_g(); e2 <- deps_falsos()
sap_fila <- function(n) list(DocNum = n, NumAtCard = paste0("F-", n), CardCode = "C001", CardName = "Cliente Uno",
                             FederalTaxID = "AAA010101AAA", DocDate = "2026-12-01", DocDueDate = "2026-12-31",
                             DocCurrency = "MXP", DocTotal = 116, DocTotalFc = 0, PaidToDate = 16)
paquete(a2, "20261222T180000Z_ffffff", "2026-12-22T18:00:00Z", list(obj("NG", list(sap_fila(501), sap_fila(502)))))
rr <- tryCatch(actualizador_promover("networks", cmap, a2, e2$deps), error = function(e) { message("  ", conditionMessage(e)); NULL })
directo <- tryCatch(.parse_invoices(jsonlite::fromJSON(.act_json(list(sap_fila(501), sap_fila(502)))), "AR"), error = function(e) NULL)
ok("G11 con .parse_invoices real: mismas filas que la conversión directa, con su Empresa",
   !is.null(rr) && identical(rr$empresas, "NG") && !is.null(directo) &&
   nrow(dplyr::filter(e2$snap$AR, Empresa == "Networks Global")) == nrow(directo) &&
   all(names(directo) %in% names(e2$snap$AR)))

# ── H. un fallo de S3 nunca detiene la sesión ni llena el log ────────────────
mensajes <- character()
corre <- function(f) withCallingHandlers(actualizador_promover_seguro("h1", cmap, cada_seg = 0, promover = f),
                                          message = function(m) { mensajes <<- c(mensajes, conditionMessage(m)); invokeRestart("muffleMessage") })
roto <- function() stop("S3 LIST timeout")
res <- lapply(1:5, function(i) corre(roto))
ok("H1 cinco fallos seguidos: ninguno sale como error y devuelven NULL", all(vapply(res, is.null, logical(1))))
ok("H2 al log solo va el primero", sum(grepl("falló para h1", mensajes)) == 1L)
for (i in 6:ACTUALIZADOR_FALLOS_CADA) corre(roto)
ok("H3 y luego uno de cada ACTUALIZADOR_FALLOS_CADA", sum(grepl("falló para h1", mensajes)) == 2L)
mensajes <- character()
r_ok <- corre(function() list(paquetes = 0L, reportes = 0L, empresas = character(), rechazados = 0L))
ok("H4 al volver a funcionar, una línea con cuántos fallos hubo, y el contador vuelve a 0",
   sum(grepl("funciona otra vez.*60 fallos", mensajes)) == 1L && identical(.act_fallos[["h1"]], 0L))
mensajes <- character(); corre(roto)
ok("H5 un fallo nuevo después de recuperarse se anota otra vez", sum(grepl("\\(1 seguidos\\)", mensajes)) == 1L)
mensajes <- character()
actualizador_promover_seguro("h2", cmap, cada_seg = 60, promover = roto)
llamada <- FALSE
actualizador_promover_seguro("h2", cmap, cada_seg = 60, promover = function() { llamada <<- TRUE; stop("x") })
ok("H6 dentro del minuto no vuelve a intentar", !llamada)

cat(sprintf("\n%d passed, %d failed\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
