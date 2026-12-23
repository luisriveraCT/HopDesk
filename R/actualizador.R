# =============================================================================
# R/actualizador.R
# Actualizador local para clientes cuyo ERP solo se alcanza por VPN (FASE 1).
#
# Diseño: hopdesk_coord/tablas/tareas/ACTUALIZADOR_paso0.md
# Contrato equipo <-> puerta: actualizador/CONTRATO.md
# Puerta (Lambda): actualizador/lambda/index.mjs
#
# Lo que hace la app (este archivo):
#   1. Emite el código de activación de un solo uso y arma el .cmd que se
#      descarga desde Usuarios (permiso can_download_updater).
#   2. Publica para la puerta, en JSON, en <cliente>/actualizador/:
#        codigos/<sha256(codigo)>.json   el código pendiente (24 h)
#        plan.json                       las conexiones activas SIN secretos
#        revocados.json                  equipos y usuarios revocados
#   3. Promueve lo que suben los equipos (<cliente>/erp_entrante/<eq>/…) al
#      snapshot del ERP: pasa las filas crudas por la homologate_fn del
#      registro, reemplaza SOLO las empresas que trajo la corrida (y solo si
#      su dato es más nuevo) y deja cada corrida en la bitácora (log_action).
#
# FASE 2 (tareas/ACTUALIZADOR_fase2_paso1.md): la casilla «VPS» de la conexión
# (config.vps, llega al equipo dentro de cada objetivo), el plan que se vuelve
# a publicar al guardar una conexión, y la tabla de equipos con «Revocar».
# El vigía (4b, tareas/ACTUALIZADOR_fase2_aviso2h_paso0.md): las reglas puras
# del aviso por un equipo VPS sin datos y del aviso por huella cambiada; lo corre
# scripts/actualizador_vigia_job.R.
#
# Lo que nunca hace: mandar secretos del ERP al equipo, ni llaves de AWS.
# Las piezas que tocan S3 reciben un `almacen` (get/put/listar), así las
# pruebas usan uno en memoria y nunca parchan aws.s3.
# =============================================================================

ACTUALIZADOR_CADA_MIN       <- 30L
ACTUALIZADOR_CODIGO_HORAS   <- 24
ACTUALIZADOR_ESTADO_KEY     <- "actualizador_estado.rds"
ACTUALIZADOR_VERSION_PLAN   <- 1L
# Tope de cada llamada a S3 de la promoción: corre dentro de la sesión y una
# llamada colgada no debe frenarla.
ACTUALIZADOR_S3_SEG         <- 8
# Fallos seguidos de la promoción por cliente: se anota el primero y luego uno
# de cada N (≈ una vez por hora a una vuelta por minuto); al volver a
# funcionar, una línea con cuántos hubo.
ACTUALIZADOR_FALLOS_CADA    <- 60L

# La URL de la puerta (HOPDESK_ACTUALIZADOR_URL), o NA si no está puesta o
# no tiene forma de URL. https siempre; http solo a 127.0.0.1 (puerta local de
# pruebas, actualizador/lambda/servidor_local.mjs).
actualizador_url <- function(u = Sys.getenv("HOPDESK_ACTUALIZADOR_URL")) {
  u <- sub("/+$", "", trimws(u %||% ""))
  if (grepl("^https://[A-Za-z0-9.-]+(:[0-9]{1,5})?$", u) ||
      grepl("^http://127\\.0\\.0\\.1:[0-9]{1,5}$", u)) u else NA_character_
}

# ── almacén ──────────────────────────────────────────────────────────────────
# get(clave) -> texto, o NULL SOLO cuando S3 dice que no existe (una lectura
# fallida detiene: nunca se toma como vacío); put(clave, texto); listar(prefijo,
# despues_de) -> claves en orden. Las claves son completas (<cliente>/…).
# FASE 2, para lo que se relee y se escribe con condición (revocados.json):
#   existe(clave) -> TRUE / FALSE (S3 dijo 404) / NA (no se sabe)
#   leer(clave)   -> list(estado = TRUE|FALSE|NA, texto, etag): el ETag con un
#                    HEAD ANTES del GET (como la AWS1: después podría ser más
#                    nuevo que lo leído)
#   put_si(clave, texto, etag) -> If-Match: etag, o If-None-Match: * con etag
#                    NA; si alguien escribió en medio, un error "s3_conflicto"
#                    y nada se escribió.
.act_conflicto <- function(clave) stop(structure(class = c("s3_conflicto", "error", "condition"),
  list(message = paste0("actualizador: alguien escribió ", clave, " en medio"), call = NULL, tabla = clave)))
.act_almacen_s3 <- function(bucket = .s3_bucket()) {
  list(
    existe = function(clave) s3_objeto_existe(clave, bucket),
    leer = function(clave) {
      cab <- .s3_cabeza_etag(clave, bucket)
      if (!isTRUE(cab$estado)) return(list(estado = cab$estado, texto = NULL, etag = NA_character_))
      r <- NULL
      utils::capture.output(r <- httr::with_config(httr::timeout(ACTUALIZADOR_S3_SEG), aws.s3::get_object(clave, bucket = bucket)), type = "output")
      txt <- rawToChar(r); Encoding(txt) <- "UTF-8"
      list(estado = TRUE, texto = txt, etag = cab$etag)
    },
    put_si = function(clave, texto, etag) {
      cabeceras <- c(list(`Content-Type` = "application/json"),
                     if (is.na(etag)) list(`If-None-Match` = "*") else list(`If-Match` = etag))
      tryCatch(utils::capture.output(aws.s3::put_object(
          what = charToRaw(enc2utf8(texto)), object = clave, bucket = bucket, headers = cabeceras), type = "output"),
        error = function(e) if (isTRUE(s3_es_412(e, cabeceras))) .act_conflicto(clave) else stop(e))
      invisible(TRUE)
    },
    get = function(clave) {
      if (identical(s3_objeto_existe(clave, bucket), FALSE)) return(NULL)
      r <- NULL
      utils::capture.output(r <- httr::with_config(httr::timeout(ACTUALIZADOR_S3_SEG), aws.s3::get_object(clave, bucket = bucket)), type = "output")
      txt <- rawToChar(r); Encoding(txt) <- "UTF-8"; txt
    },
    put = function(clave, texto) {
      utils::capture.output(aws.s3::put_object(
        what = charToRaw(enc2utf8(texto)), object = clave, bucket = bucket,
        headers = list(`Content-Type` = "application/json")), type = "output")
      invisible(TRUE)
    },
    listar = function(prefijo, despues_de = NULL) {
      r <- NULL
      # El tope va con with_config: los argumentos extra de get_bucket() terminan en la consulta.
      utils::capture.output(r <- httr::with_config(httr::timeout(ACTUALIZADOR_S3_SEG),
        aws.s3::get_bucket(bucket = bucket, prefix = prefijo, max = Inf, marker = despues_de %||% NULL)), type = "output")
      claves <- vapply(r, function(o) o$Key %||% NA_character_, character(1))
      sort(claves[!is.na(claves)])
    }
  )
}

.act_clave <- function(cid, rel) {
  cid <- tolower(trimws(cid %||% ""))
  if (!grepl("^[a-z0-9][a-z0-9_-]{0,39}$", cid))
    stop("actualizador: client_id inválido", call. = FALSE)
  paste0(cid, "/", rel)
}
.act_json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null",
                                                       na = "null", digits = NA))
.act_leer_json <- function(almacen, clave) {
  t <- almacen$get(clave)
  if (is.null(t)) return(NULL)
  jsonlite::fromJSON(sub("^﻿", "", t), simplifyVector = FALSE)
}
.act_iso <- function(t) format(as.POSIXct(t, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
.act_sha256 <- function(s) as.character(openssl::sha256(enc2utf8(s)))

# ── 1. código de activación ──────────────────────────────────────────────────
# Base64url de 24 bytes al azar (32 caracteres). Solo su hash queda en S3.
actualizador_codigo_nuevo <- function() {
  b <- openssl::base64_encode(openssl::rand_bytes(24))
  chartr("+/", "-_", gsub("=+$", "", b))
}

actualizador_emitir_codigo <- function(cid, usuario, emitido_por, almacen = .act_almacen_s3(),
                                        ahora = Sys.time(), codigo = actualizador_codigo_nuevo()) {
  if (!is.character(usuario) || length(usuario) != 1L || !grepl("^[^\\s|/\\\\]{1,120}$", usuario, perl = TRUE))
    stop("actualizador: usuario inválido", call. = FALSE)
  reg <- list(cliente = tolower(cid), usuario = usuario, emitido_por = emitido_por,
              emitido = .act_iso(ahora), vence = .act_iso(ahora + ACTUALIZADOR_CODIGO_HORAS * 3600))
  almacen$put(.act_clave(cid, paste0("actualizador/codigos/", .act_sha256(codigo), ".json")), .act_json(reg))
  codigo
}

# ── 2. plan y revocados ──────────────────────────────────────────────────────
# Del registro de conectores (ERP_CONNECTOR_REGISTRY) sale qué consultar; de
# las conexiones del cliente (erp_connections.rds), a dónde y para qué
# empresas. Solo los campos de configuración declarados por el tipo, nunca
# `secrets_encrypted`. Un tipo sin `extraccion` no se puede correr desde un
# equipo y se omite.
actualizador_plan_construir <- function(conexiones, registro = ERP_CONNECTOR_REGISTRY,
                                         cada_min = ACTUALIZADOR_CADA_MIN) {
  objetivos <- list()
  if (is.data.frame(conexiones) && nrow(conexiones)) {
    for (i in seq_len(nrow(conexiones))) {
      fila <- conexiones[i, , drop = FALSE]
      activa <- isTRUE(as.logical(fila$active[[1]])) &&
                !isTRUE(as.logical(fila[["deleted"]][[1]] %||% FALSE))
      tipo <- as.character(fila$erp_type[[1]])
      ent  <- registro[[tipo]]
      if (!activa || is.null(ent) || is.null(ent$extraccion)) next
      cfg_todo <- tryCatch(jsonlite::fromJSON(fila$config[[1]], simplifyVector = TRUE), error = function(e) NULL)
      if (!is.list(cfg_todo)) next
      nombres <- vapply(ent$config_fields, function(f) f$name, character(1))
      cfg <- cfg_todo[intersect(names(cfg_todo), nombres)]
      if ("ssl_verify" %in% names(cfg))
        cfg$ssl_verify <- isTRUE(cfg$ssl_verify) || identical(tolower(as.character(cfg$ssl_verify)), "true")
      empresas <- tryCatch(as.character(unlist(jsonlite::fromJSON(fila$company_initials[[1]]))),
                           error = function(e) character(0))
      for (emp in unique(toupper(empresas[nzchar(empresas)]))) {
        objetivos[[length(objetivos) + 1L]] <- list(
          id_conexion = as.character(fila$id[[1]]), erp_type = tipo, empresa = emp,
          config = cfg, extraccion = ent$extraccion)
      }
    }
  }
  list(version = ACTUALIZADOR_VERSION_PLAN, cada_min = as.integer(cada_min), objetivos = objetivos)
}

actualizador_publicar_plan <- function(cid, conexiones, almacen = .act_almacen_s3(), ahora = Sys.time()) {
  plan <- actualizador_plan_construir(conexiones)
  plan$generado <- .act_iso(ahora)
  almacen$put(.act_clave(cid, "actualizador/plan.json"), .act_json(plan))
  # La puerta cierra sin revocados.json: se crea vacío la primera vez, con
  # If-None-Match: si alguien lo creó en medio (con una revocación), se queda.
  clave_rev <- .act_clave(cid, "actualizador/revocados.json")
  if (is.null(almacen$get(clave_rev)))
    tryCatch(almacen$put_si(clave_rev, .act_json(list(equipos = I(character(0)), usuarios = I(character(0)))), NA_character_),
             s3_conflicto = function(e) message("[ACT] revocados.json apareció en medio: se queda como está"))
  invisible(plan)
}

# FASE 2: guardar una conexión en Empresas vuelve a publicar el plan, SOLO si
# el cliente ya usa el actualizador (S3 dice que plan.json existe). Con un 404
# no publica (un cliente que nunca lo descargó no gana archivos); con NA o
# cualquier error tampoco, y deja la línea [ACT]. Nunca corta el guardado de
# la conexión, que ya se hizo. Devuelve "publicado", "sin_actualizador" (404)
# o "fallo" (NA o un error: quien guardó debe saberlo).
actualizador_plan_tras_guardar <- function(cid, conexiones, almacen = .act_almacen_s3()) {
  tryCatch({
    existe <- almacen$existe(.act_clave(cid, "actualizador/plan.json"))
    if (identical(existe, FALSE)) return("sin_actualizador")
    if (!isTRUE(existe)) {
      message("[ACT] plan de ", cid, " no publicado tras guardar: S3 no dijo si plan.json existe")
      return("fallo")
    }
    actualizador_publicar_plan(cid, conexiones, almacen = almacen)
    "publicado"
  }, error = function(e) {
    message("[ACT] plan de ", cid, " no publicado tras guardar: ", conditionMessage(e))
    "fallo"
  })
}

# Revoca un equipo o un usuario (todos sus equipos). Lectura estricta y
# escritura con If-Match (FASE 2): si alguien escribió en medio, vuelve a leer
# y aplica el cambio encima, hasta `intentos` veces; una lectura que falla no
# escribe nada.
actualizador_revocar <- function(cid, id_equipo = NULL, usuario = NULL, almacen = .act_almacen_s3(), intentos = 3L) {
  clave <- .act_clave(cid, "actualizador/revocados.json")
  for (i in seq_len(intentos)) {
    v <- almacen$leer(clave)
    if (is.na(v$estado)) stop("actualizador: no se pudo leer revocados.json; no se revocó nada", call. = FALSE)
    r <- if (isTRUE(v$estado)) jsonlite::fromJSON(sub("^\ufeff", "", v$texto), simplifyVector = FALSE) else list()
    eq <- unique(c(as.character(unlist(r$equipos)), id_equipo))
    us <- unique(c(as.character(unlist(r$usuarios)), usuario))
    hecho <- tryCatch({
      almacen$put_si(clave, .act_json(list(equipos = I(eq), usuarios = I(us))), if (isTRUE(v$estado)) v$etag else NA_character_)
      TRUE
    }, s3_conflicto = function(e) {
      message(sprintf("[ACT] revocados.json de %s cambió en medio: se lee otra vez (%d/%d)", cid, i, intentos))
      FALSE
    })
    if (hecho) return(invisible(list(equipos = eq, usuarios = us)))
  }
  stop("actualizador: revocados.json cambió ", intentos, " veces seguidas; no se revocó", call. = FALSE)
}

# La acción «Revocar» de la tabla de equipos (Usuarios). El permiso se pregunta
# aquí, en el servidor; el equipo debe ser de este cliente. Si algo falta, no
# escribe nada. log(desc, id) deja la línea en Actividad.
actualizador_revocar_equipo <- function(usuario, cid, id_equipo, almacen = .act_almacen_s3(), log = function(desc, id) NULL) {
  if (!isTRUE(puede(usuario, "can_download_updater")))
    stop("actualizador: sin permiso para revocar equipos", call. = FALSE)
  eqs <- actualizador_equipos(cid, almacen)
  if (!is.character(id_equipo) || length(id_equipo) != 1L || !id_equipo %in% eqs$id_equipo)
    stop("actualizador: ese equipo no es de este cliente", call. = FALSE)
  actualizador_revocar(cid, id_equipo = id_equipo, almacen = almacen)
  fila <- eqs[eqs$id_equipo == id_equipo, , drop = FALSE]
  log(sprintf("%s (%s, %s)", id_equipo, fila$nombre_equipo[1] %||% "?", fila$usuario[1] %||% "?"), id_equipo)
  invisible(TRUE)
}

actualizador_revocados <- function(cid, almacen = .act_almacen_s3()) {
  r <- .act_leer_json(almacen, .act_clave(cid, "actualizador/revocados.json")) %||% list()
  list(equipos = as.character(unlist(r$equipos)), usuarios = as.character(unlist(r$usuarios)))
}

# Los equipos activados del cliente, uno por fila. `modo` (FASE 2): el
# modo_tarea del último reporte del equipo ("usuario" | "servidor"); NA si
# no hay reporte o el equipo es de la versión 1.0.0, que no lo manda.
actualizador_equipos <- function(cid, almacen = .act_almacen_s3()) {
  claves <- almacen$listar(.act_clave(cid, "erp_entrante/_equipos/"))
  rev <- actualizador_revocados(cid, almacen)
  filas <- lapply(claves, function(k) {
    e <- tryCatch(.act_leer_json(almacen, k), error = function(e) NULL)
    if (!is.list(e) || is.null(e$id_equipo)) return(NULL)
    data.frame(id_equipo = e$id_equipo, usuario = e$usuario %||% NA_character_,
               nombre_equipo = e$huella$nombre_equipo %||% NA_character_,
               usuario_windows = e$huella$usuario_windows %||% NA_character_,
               alta = e$alta %||% NA_character_,
               modo = .act_modo_ultimo(cid, e$id_equipo, almacen),
               revocado = e$id_equipo %in% rev$equipos || (e$usuario %||% "") %in% rev$usuarios,
               stringsAsFactors = FALSE)
  })
  filas <- Filter(Negate(is.null), filas)
  if (!length(filas)) return(data.frame(id_equipo = character(), usuario = character(),
                                        nombre_equipo = character(), usuario_windows = character(),
                                        alta = character(), modo = character(), revocado = logical()))
  do.call(rbind, filas)
}

# modo_tarea del reporte más reciente del equipo (las claves llevan la corrida,
# que empieza con la hora: el orden de las claves es el de las corridas).
.act_modo_ultimo <- function(cid, id_equipo, almacen) {
  if (!grepl("^[A-Za-z0-9_-]{1,80}$", id_equipo %||% "")) return(NA_character_)
  ks <- tryCatch(almacen$listar(.act_clave(cid, paste0("erp_entrante/", id_equipo, "/"))), error = function(e) character())
  ks <- ks[grepl("_reporte\\.json$", ks)]
  if (!length(ks)) return(NA_character_)
  r <- tryCatch(.act_leer_json(almacen, ks[length(ks)]), error = function(e) NULL)
  m <- if (is.list(r)) r$modo_tarea else NULL
  if (is.character(m) && length(m) == 1L && m %in% c("usuario", "servidor")) m else NA_character_
}

# ── 3. el .cmd ───────────────────────────────────────────────────────────────
# Rellena la plantilla de actualizador/equipo/ (marcadores del contrato, §8).
# Cada valor se valida ANTES de entrar al .cmd: nada que pueda romper la
# línea de un .cmd (comillas, %, ^, &, saltos) llega a escribirse.
actualizador_cmd_rellenar <- function(plantilla, url, cid, usuario, codigo, ps1) {
  url <- actualizador_url(url)
  if (is.na(url)) stop("actualizador: URL de la puerta inválida", call. = FALSE)
  if (!grepl("^[a-z0-9][a-z0-9_-]{0,39}$", cid)) stop("actualizador: cliente inválido", call. = FALSE)
  if (!grepl("^[A-Za-z0-9._@-]{1,120}$", usuario)) stop("actualizador: usuario inválido", call. = FALSE)
  if (!grepl("^[A-Za-z0-9_-]{20,100}$", codigo)) stop("actualizador: código inválido", call. = FALSE)
  marcas <- c("{{PUERTA_URL}}", "{{CLIENTE}}", "{{USUARIO}}", "{{CODIGO}}", "{{ACTUALIZADOR_PS1}}")
  faltan <- marcas[!vapply(marcas, grepl, logical(1), x = plantilla, fixed = TRUE)]
  if (length(faltan)) stop("actualizador: a la plantilla le faltan ", paste(faltan, collapse = ", "), call. = FALSE)
  x <- plantilla
  for (par in list(c("{{PUERTA_URL}}", url), c("{{CLIENTE}}", cid), c("{{USUARIO}}", usuario),
                   c("{{CODIGO}}", codigo)))
    x <- gsub(par[1], par[2], x, fixed = TRUE)
  # El .ps1 va al final (después de #HOPDESK-PS1-INICIO#), sustituido al último
  # para que su propio texto nunca se lea como marcador.
  gsub("{{ACTUALIZADOR_PS1}}", ps1, x, fixed = TRUE)
}

# ── 4. promoción al snapshot ─────────────────────────────────────────────────
.schema_actualizador_estado <- function() tibble::tibble(
  id    = character(),   # "equipo:<id_equipo>" | "empresa:<INICIALES>"
  valor = character()    # equipo: última clave procesada; empresa: `generado` ISO
)

# Las filas crudas de un libro -> filas canónicas con la homologate_fn del tipo.
.act_homologar <- function(filas, ledger, erp_type, registro = ERP_CONNECTOR_REGISTRY) {
  fn_nombre <- registro[[erp_type]]$homologate_fn
  if (is.null(fn_nombre) || !exists(fn_nombre, mode = "function"))
    stop("actualizador: tipo de ERP sin homologate_fn: ", erp_type, call. = FALSE)
  if (!length(filas)) return(NULL)
  df <- jsonlite::fromJSON(.act_json(filas), simplifyDataFrame = TRUE)
  get(fn_nombre, mode = "function")(df, ledger)
}

# Une el snapshot actual con lo que trajo el equipo: quita las filas de las
# empresas cubiertas y pone las nuevas. Las demás empresas quedan intactas.
actualizador_combinar <- function(actual, nuevas, empresas_cubiertas) {
  quedan <- if (is.data.frame(actual) && nrow(actual) && "Empresa" %in% names(actual))
    actual[!actual$Empresa %in% empresas_cubiertas, , drop = FALSE] else NULL
  dplyr::bind_rows(quedan, nuevas)
}

# deps: listar/leer (almacén), cargar_snapshot(ledger), guardar_snapshot(df, ledger),
# estado() -> tibble, guardar_estado(cambios tibble), log(usuario, accion, desc, id, meta).
# Devuelve un resumen: paquetes, empresas actualizadas, reportes registrados.
actualizador_promover <- function(cid, cmap, almacen, deps, registro = ERP_CONNECTOR_REGISTRY) {
  estado <- deps$estado()
  val <- function(id) { v <- estado$valor[estado$id == id]; if (length(v)) v[[1]] else NA_character_ }
  marca_emp <- list()
  marcas <- list()
  nuevas <- list(AR = list(), AP = list())
  cubiertas <- list(AR = character(), AP = character())
  resumen <- list(paquetes = 0L, empresas = character(), reportes = 0L, rechazados = 0L)

  equipos <- almacen$listar(.act_clave(cid, "erp_entrante/_equipos/"))
  ids <- sub("\\.json$", "", basename(equipos))
  ids <- ids[grepl("^eq_[0-9a-f]{16}$", ids)]
  dueno <- list()
  for (k in equipos) {
    e <- tryCatch(.act_leer_json(almacen, k), error = function(e) NULL)
    if (is.list(e) && !is.null(e$id_equipo)) dueno[[e$id_equipo]] <- e$usuario %||% NA_character_
  }

  for (eq in ids) {
    pref <- .act_clave(cid, paste0("erp_entrante/", eq, "/"))
    ultima <- val(paste0("equipo:", eq))
    claves <- almacen$listar(pref, if (is.na(ultima)) NULL else ultima)
    if (!is.na(ultima)) claves <- claves[claves > ultima]
    if (!length(claves)) next
    for (k in claves) {
      paquete <- tryCatch(.act_leer_json(almacen, k), error = function(e) NULL)
      if (grepl("_reporte\\.json$", k) && is.list(paquete)) {
        objs <- paquete$objetivos %||% list()
        desc <- paste(vapply(objs, function(o) sprintf("%s:%s AR=%s AP=%s%s",
                  o$empresa %||% "?", o$estado %||% "?", o$filas$AR %||% 0, o$filas$AP %||% 0,
                  if (!is.null(o$error) && nzchar(o$error %||% "")) paste0(" (", substr(o$error, 1, 120), ")") else ""),
                  character(1)), collapse = "; ")
        deps$log(dueno[[eq]] %||% NA_character_, "corrida",
                 sprintf("%s · %s · %ss · %s", paquete$huella$nombre_equipo %||% eq,
                         paquete$corrida %||% "", paquete$duracion_seg %||% "?", desc),
                 eq, list(equipo = paquete$huella$nombre_equipo, usuario_windows = paquete$huella$usuario_windows,
                          corrida = paquete$corrida, duracion_seg = paquete$duracion_seg,
                          version = paquete$version_actualizador, subida_datos = paquete$subida_datos,
                          objetivos = objs))
        resumen$reportes <- resumen$reportes + 1L
      } else if (grepl("_datos\\.json$", k)) {
        ok_paquete <- is.list(paquete) && identical(paquete$cliente, tolower(cid)) &&
                      identical(paquete$id_equipo, eq) && is.list(paquete$objetivos)
        if (!ok_paquete) { resumen$rechazados <- resumen$rechazados + 1L; next }
        gen <- paquete$generado %||% ""
        for (o in paquete$objetivos) {
          emp <- toupper(o$empresa %||% "")
          nombre <- if (nzchar(emp) && emp %in% names(cmap)) unname(as.character(cmap[emp])) else NA_character_
          if (!identical(o$estado, "ok") || is.na(nombre)) next
          previa <- marca_emp[[emp]] %||% val(paste0("empresa:", emp))
          if (!is.na(previa) && !(gen > previa)) next   # nunca un dato más viejo
          filas_emp <- list()
          bien <- TRUE
          crudas <- 0L; quedan <- 0L
          for (lib in c("AR", "AP")) {
            filas <- o$libros[[lib]] %||% list()
            df <- tryCatch(.act_homologar(filas, lib, o$erp_type, registro),
                           error = function(e) { message("[ACT] ", emp, " ", lib, " no homologa: ", conditionMessage(e)); bien <<- FALSE; NULL })
            if (!is.null(df) && nrow(df)) df$Empresa <- nombre
            filas_emp[[lib]] <- df
            crudas <- crudas + length(filas); quedan <- quedan + if (is.null(df)) 0L else nrow(df)
          }
          # El ERP mandó facturas y la conversión no dejó ninguna: algo cambió en
          # el formato (fechas, montos). Se conserva lo que había, nunca se vacía
          # la empresa. 0 facturas que llegan como 0 sí la vacían (todo pagado).
          if (bien && crudas > 0L && quedan == 0L) {
            message(sprintf("[ACT] %s: %d filas del ERP y ninguna pasó la conversión; se conserva el snapshot", emp, crudas))
            bien <- FALSE
          }
          if (!bien) { resumen$rechazados <- resumen$rechazados + 1L; next }
          for (lib in c("AR", "AP")) {
            # Si un paquete más nuevo de la misma empresa ya llegó en esta vuelta, gana.
            nuevas[[lib]] <- Filter(function(x) !identical(x$emp, emp), nuevas[[lib]])
            nuevas[[lib]][[length(nuevas[[lib]]) + 1L]] <- list(emp = emp, df = filas_emp[[lib]])
            cubiertas[[lib]] <- union(cubiertas[[lib]], nombre)
          }
          marca_emp[[emp]] <- gen
        }
        resumen$paquetes <- resumen$paquetes + 1L
      }
      marcas[[paste0("equipo:", eq)]] <- k
    }
  }

  for (lib in c("AR", "AP")) {
    if (!length(cubiertas[[lib]])) next
    actual <- deps$cargar_snapshot(lib)
    df_nuevas <- dplyr::bind_rows(lapply(nuevas[[lib]], `[[`, "df"))
    deps$guardar_snapshot(actualizador_combinar(actual, df_nuevas, cubiertas[[lib]]), lib)
  }
  for (emp in names(marca_emp)) marcas[[paste0("empresa:", emp)]] <- marca_emp[[emp]]
  if (length(marcas))
    deps$guardar_estado(tibble::tibble(id = names(marcas), valor = unname(vapply(marcas, as.character, character(1)))))
  resumen$empresas <- names(marca_emp)
  resumen
}

# La versión con S3 de verdad, para la carga de la sesión. Corre como trabajo
# del sistema (sin dominio de sesión: no es una escritura del usuario que
# abrió la app) y nunca más de una vez por minuto y cliente en este proceso.
# Un fallo se anota y no detiene la carga: la app sigue con el snapshot que hay.
.act_ultima_revision <- new.env(parent = emptyenv())
.act_fallos <- new.env(parent = emptyenv())
actualizador_promover_seguro <- function(cid, cmap, cada_seg = 60, promover = NULL) {
  cid <- tolower(trimws(cid %||% ""))
  if (!nzchar(cid) || !length(cmap)) return(invisible(NULL))
  ult <- .act_ultima_revision[[cid]]
  if (!is.null(ult) && difftime(Sys.time(), ult, units = "secs") < cada_seg) return(invisible(NULL))
  assign(cid, Sys.time(), envir = .act_ultima_revision)
  promover <- promover %||% function() {
    almacen <- .act_almacen_s3()
    deps <- list(
      estado = function() leer_tabla_para_escribir(ACTUALIZADOR_ESTADO_KEY, cid, .schema_actualizador_estado),
      guardar_estado = function(cambios) modificar_tabla(
        ACTUALIZADOR_ESTADO_KEY, cid, .schema_actualizador_estado,
        function(t) {
          for (i in seq_len(nrow(cambios))) {
            j <- which(t$id == cambios$id[i])
            # Las marcas solo avanzan (otra sesión pudo promover lo mismo).
            if (length(j)) { if (cambios$valor[i] > t$valor[j[1]]) t$valor[j[1]] <- cambios$valor[i] }
            else t <- tibble::add_row(t, id = cambios$id[i], valor = cambios$valor[i])
          }
          t
        },
        evento = evento_sistema("actualizador", "promover", sprintf("%d marcas", nrow(cambios)))),
      cargar_snapshot = function(lib) load_sap_snapshot(lib, client_id = cid)$data,
      guardar_snapshot = function(df, lib) save_sap_snapshot(df, lib, client_id = cid),
      log = function(usuario, accion, desc, id, meta) log_action(
        user = paste0("actualizador:", usuario %||% "?"), module = "actualizador", action = accion,
        description = desc, target_id = id, metadata = meta, client_id = cid, viewer_home_client_id = cid)
    )
    actualizador_promover(cid, cmap, almacen, deps)
  }
  shiny::withReactiveDomain(NULL, tryCatch({
    r <- promover()
    n <- .act_fallos[[cid]] %||% 0L
    if (n > 0L) message(sprintf("[ACT] promoción de %s funciona otra vez, después de %d fallos seguidos", cid, n))
    assign(cid, 0L, envir = .act_fallos)
    if (r$paquetes || r$reportes)
      message(sprintf("[ACT] %s: %d paquetes, %d reportes, empresas=%s, rechazados=%d",
                      cid, r$paquetes, r$reportes, paste(r$empresas, collapse = ","), r$rechazados))
    r
  }, error = function(e) {
    # Nunca detiene la sesión: la app sigue con el snapshot que hay. Al log,
    # el primer fallo y luego uno de cada ACTUALIZADOR_FALLOS_CADA.
    n <- (.act_fallos[[cid]] %||% 0L) + 1L
    assign(cid, n, envir = .act_fallos)
    if (n == 1L || n %% ACTUALIZADOR_FALLOS_CADA == 0L)
      message(sprintf("[ACT] promoción falló para %s (%d seguidos): %s", cid, n, conditionMessage(e)))
    NULL
  }))
}

# ── 4b. El vigía: equipos VPS sin datos (tareas/ACTUALIZADOR_fase2_aviso2h_paso0.md) ─
# Lo corre scripts/actualizador_vigia_job.R, un paso de notificaciones.yml
# (AWS lo dispara cada 15 minutos), fuera de toda sesión. El último dato de un
# equipo es el `fin` de su reporte más nuevo con al menos un objetivo en «ok»:
# la promoción no sirve (solo avanza con la app abierta) ni la llave de
# _datos.json (un pendiente reenviado llega con la corrida nueva y datos
# viejos, CONTRATO §7.3). Solo se vigilan los equipos en modo servidor: una
# computadora con VPN se apaga de noche por diseño.
# El estado vive en <cliente>/avisos/ porque el rol del job solo escribe ahí.
ACTUALIZADOR_VIGIA_HORAS     <- 2
ACTUALIZADOR_VIGIA_ARRANQUE_H <- 26   # primera vez: solo los reportes de estas horas
ACTUALIZADOR_VIGIA_KEY       <- "avisos/actualizador_vigia.rds"
ACTUALIZADOR_VIGIA_ESTADOS   <- c("sin_acceso", "error_login", "sin_credencial", "error")

.schema_actualizador_vigia <- function() tibble::tibble(
  id_equipo      = character(),
  modo           = character(),   # el último modo_tarea visto: servidor | usuario | NA
  nombre         = character(),   # nombre_equipo del último reporte
  alta           = as.POSIXct(character(), tz = "UTC"),
  ultima_clave   = character(),   # la última llave vista: el marker de la siguiente vuelta
  ultimo_ok      = as.POSIXct(character(), tz = "UTC"),   # NA = nunca
  ultimo_reporte = as.POSIXct(character(), tz = "UTC"),
  ultimo_estado  = character(),   # ok o el estado del último reporte sin ok
  clave_aviso    = character(),   # NA = sin aviso vivo en este episodio
  aviso_cliente  = character(),
  aviso_staff    = character(),
  huella_negada  = as.POSIXct(character(), tz = "UTC"),   # la última negación por huella_cambiada
  clave_huella   = character())   # la clave del último aviso de huella que salió
# La fila del estado que guarda hasta dónde se leyó <cliente>/erp_entrante/_negados/.
ACTUALIZADOR_VIGIA_NEGADOS <- "_negados"

.act_vigia_hora <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(as.character(x[1]))) return(as.POSIXct(NA, tz = "UTC"))
  as.POSIXct(as.character(x[1]), format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
}
.act_vigia_iso <- function(t) if (is.na(t)) "nunca" else .act_iso(t)

# La fila de un equipo que el vigía ve por primera vez: empieza a leer los
# reportes de las últimas ACTUALIZADOR_VIGIA_ARRANQUE_H horas, no todo su
# historial (las llaves empiezan con la hora UTC de la corrida).
actualizador_vigia_fila_nueva <- function(cid, id_equipo, equipo, ahora) {
  desde <- format(as.POSIXct(ahora, tz = "UTC") - ACTUALIZADOR_VIGIA_ARRANQUE_H * 3600, "%Y%m%dT%H%M%SZ", tz = "UTC")
  tibble::tibble(id_equipo = id_equipo, modo = NA_character_, nombre = NA_character_,
                 alta = .act_vigia_hora(equipo$alta), ultima_clave = .act_clave(cid, paste0("erp_entrante/", id_equipo, "/", desde)),
                 ultimo_ok = as.POSIXct(NA, tz = "UTC"), ultimo_reporte = as.POSIXct(NA, tz = "UTC"),
                 ultimo_estado = NA_character_, clave_aviso = NA_character_,
                 aviso_cliente = NA_character_, aviso_staff = NA_character_,
                 huella_negada = as.POSIXct(NA, tz = "UTC"), clave_huella = NA_character_)
}

# Pasa los reportes nuevos (lista de list(clave, r), en orden de llave) por la
# fila del equipo. Pura.
actualizador_vigia_avanzar <- function(fila, reportes) {
  for (x in reportes) {
    r <- x$r
    if (!is.list(r)) next
    m <- r$modo_tarea
    if (is.character(m) && length(m) == 1L && m %in% c("servidor", "usuario")) fila$modo <- m
    nom <- r$huella$nombre_equipo
    if (is.character(nom) && length(nom) == 1L && nzchar(nom)) fila$nombre <- nom
    fin <- .act_vigia_hora(r$fin %||% r$inicio)
    estados <- vapply(r$objetivos %||% list(), function(o) as.character(o$estado %||% NA_character_)[1], character(1))
    if (any(estados %in% "ok")) {
      if (!is.na(fin) && (is.na(fila$ultimo_ok) || fin > fila$ultimo_ok)) fila$ultimo_ok <- fin
      fila$ultimo_estado <- "ok"
    } else {
      e <- estados[estados %in% ACTUALIZADOR_VIGIA_ESTADOS]
      fila$ultimo_estado <- if (length(e)) e[1] else "error"
    }
    if (!is.na(fin) && (is.na(fila$ultimo_reporte) || fin > fila$ultimo_reporte)) fila$ultimo_reporte <- fin
  }
  fila
}

# "avisar", "retirar" o "nada" para la fila de un equipo. Callado: un equipo
# en modo servidor, no revocado, cuyo último ok (o su alta, si nunca trajo
# datos) tiene MÁS de `umbral_h` horas. Un aviso vivo de este episodio
# (clave_aviso) no se repite; se retira cuando el equipo vuelve a traer datos,
# deja de vigilarse (revocado, modo usuario) o no tiene con qué medirse.
actualizador_vigia_decidir <- function(fila, revocado, ahora, umbral_h = ACTUALIZADOR_VIGIA_HORAS) {
  vivo <- !is.na(fila$clave_aviso)
  # Una huella negada después del último dato gana: ese equipo ya tiene el
  # aviso más preciso (actualizador_vigia_huella_avisos) y no corre más.
  hn <- fila$huella_negada %||% as.POSIXct(NA, tz = "UTC")
  huella <- !is.na(hn) && (is.na(fila$ultimo_ok) || hn > fila$ultimo_ok)
  vigilado <- identical(fila$modo, "servidor") && !isTRUE(revocado) && !huella
  ref <- if (!is.na(fila$ultimo_ok)) fila$ultimo_ok else fila$alta
  callado <- vigilado && !is.na(ref) &&
    as.numeric(difftime(as.POSIXct(ahora, tz = "UTC"), ref, units = "secs")) > umbral_h * 3600
  if (callado && !vivo) "avisar" else if (!callado && vivo) "retirar" else "nada"
}

actualizador_vigia_clave <- function(fila) paste("actualizador_sin_datos", fila$id_equipo, .act_vigia_iso(fila$ultimo_ok), sep = "|")

# Los dos avisos de un equipo callado: el del cliente (solo quien puede
# descargar el actualizador) y el del staff en hd-admin. El texto, del
# diccionario. Sin hora formateada: el job no tiene navegador que ponga la
# zona, así que el texto dice cuánto hace (en horas enteras, contadas a la
# hora del aviso, que la pantalla ya muestra con la zona del navegador).
.act_vigia_hace <- function(t, ahora, idioma = "es") {
  h <- floor(as.numeric(difftime(as.POSIXct(ahora, tz = "UTC"), t, units = "hours")))
  if (!length(h) || is.na(h) || h < 1) tr("niveles.actualizador.vigia.hace_menos", idioma = idioma)
  else tr("niveles.actualizador.vigia.hace", idioma = idioma, horas = h)
}
actualizador_vigia_avisos <- function(cid, fila, ahora, idioma = "es") {
  desde <- if (!is.na(fila$ultimo_ok))
             tr("niveles.actualizador.vigia.desde_ok", idioma = idioma, hace = .act_vigia_hace(fila$ultimo_ok, ahora, idioma))
           else tr("niveles.actualizador.vigia.desde_alta", idioma = idioma, hace = .act_vigia_hace(fila$alta, ahora, idioma))
  equipo <- if (!is.na(fila$nombre) && nzchar(fila$nombre)) fila$nombre else fila$id_equipo
  corre <- !is.na(fila$ultimo_reporte) &&
    as.numeric(difftime(as.POSIXct(ahora, tz = "UTC"), fila$ultimo_reporte, units = "secs")) <= ACTUALIZADOR_VIGIA_HORAS * 3600
  estado <- if (fila$ultimo_estado %in% ACTUALIZADOR_VIGIA_ESTADOS) fila$ultimo_estado else "error"
  cuerpo <- if (corre)
    tr("niveles.actualizador.vigia.cuerpo_sin_datos", idioma = idioma, equipo = equipo, desde = desde,
       estado = tr(paste0("niveles.actualizador.vigia.estado.", estado), idioma = idioma))
  else tr("niveles.actualizador.vigia.cuerpo_sin_corrida", idioma = idioma, equipo = equipo, desde = desde)
  clave <- actualizador_vigia_clave(fila)
  comun <- list(tipo = "automatico", severidad = "atencion", cuerpo = cuerpo, clave = clave,
                repetir = FALSE)
  list(
    cliente = c(comun, list(titulo = tr("niveles.actualizador.vigia.titulo", idioma = idioma, equipo = equipo),
                            permiso = "can_download_updater", enlace = "TIERS")),
    staff = c(comun, list(titulo = tr("niveles.actualizador.vigia.titulo_staff", idioma = idioma, equipo = equipo, cliente = cid),
                          niveles = niveles_staff())))
}

# La huella cambiada (CONTRATO §5.3, paso 0 de la FASE 2 §2.3): la puerta niega
# la corrida, deja <cliente>/erp_entrante/_negados/<corrida>.json y el equipo
# borra su tarea; HopDesk avisa al Dev y al staff, en cualquier modo. Una
# negación por «revocado» no avisa: la pidió el Dev. El texto nombra los campos
# del núcleo que cambiaron y solo los primeros 8 caracteres de la huella nueva.
ACTUALIZADOR_HUELLA_NUCLEO <- c("machine_guid", "uuid", "sid")
.act_vigia_h8 <- function(h) {
  v <- vapply(ACTUALIZADOR_HUELLA_NUCLEO, function(k) tolower(trimws(as.character(h[[k]] %||% "")[1])), character(1))
  substr(as.character(openssl::sha256(paste(v, collapse = "|"))), 1L, 8L)
}
.act_vigia_huella_cambios <- function(nueva, registrada, idioma = "es") {
  if (!is.list(registrada) || !is.list(nueva))
    return(tr("niveles.actualizador.vigia.huella.campo.desconocido", idioma = idioma))
  dif <- ACTUALIZADOR_HUELLA_NUCLEO[vapply(ACTUALIZADOR_HUELLA_NUCLEO, function(k)
    !identical(tolower(trimws(as.character(nueva[[k]] %||% "")[1])), tolower(trimws(as.character(registrada[[k]] %||% "")[1]))), logical(1))]
  if (!length(dif)) return(tr("niveles.actualizador.vigia.huella.campo.desconocido", idioma = idioma))
  paste(vapply(dif, function(k) tr(paste0("niveles.actualizador.vigia.huella.campo.", k), idioma = idioma), character(1)),
        collapse = ", ")
}
# La negación vigente de cada equipo: list(id_equipo -> list(clave, n)), la
# más nueva de motivo huella_cambiada entre `negados` (lista de list(clave, n)).
actualizador_vigia_huellas <- function(negados) {
  out <- list()
  for (x in negados) {
    n <- x$n
    if (!is.list(n) || !identical(n$motivo, "huella_cambiada")) next
    id <- as.character(n$id_equipo %||% "")[1]
    if (!grepl("^eq_[0-9a-f]{16}$", id)) next
    if (is.null(out[[id]]) || x$clave > out[[id]]$clave) out[[id]] <- x
  }
  out
}
actualizador_vigia_huella_clave <- function(id_equipo, clave_negado)
  paste("actualizador_huella", id_equipo, sub("\\.json$", "", basename(clave_negado)), sep = "|")
actualizador_vigia_huella_avisos <- function(cid, id_equipo, x, ahora, idioma = "es") {
  n <- x$n
  equipo <- as.character(n$huella_registrada$nombre_equipo %||% id_equipo)[1]
  if (is.na(equipo) || !nzchar(equipo)) equipo <- id_equipo
  nuevo <- as.character(n$huella$nombre_equipo %||% "?")[1]
  cuerpo <- tr("niveles.actualizador.vigia.huella.cuerpo", idioma = idioma, equipo = equipo,
               hace = .act_vigia_hace(.act_vigia_hora(n$fecha), ahora, idioma),
               cambios = .act_vigia_huella_cambios(n$huella, n$huella_registrada, idioma),
               nuevo = nuevo, h8 = .act_vigia_h8(n$huella))
  comun <- list(tipo = "automatico", severidad = "atencion", cuerpo = cuerpo,
                clave = actualizador_vigia_huella_clave(id_equipo, x$clave), repetir = FALSE)
  list(
    cliente = c(comun, list(titulo = tr("niveles.actualizador.vigia.huella.titulo", idioma = idioma, equipo = equipo),
                            permiso = "can_download_updater", enlace = "TIERS")),
    staff = c(comun, list(titulo = tr("niveles.actualizador.vigia.huella.titulo_staff", idioma = idioma, equipo = equipo, cliente = cid),
                          niveles = niveles_staff())))
}

# ── 5. Usuarios: la tarjeta «Actualizador local» ─────────────────────────────
# Solo se dibuja para quien tiene can_download_updater; la descarga lo vuelve
# a preguntar en el servidor (la tarjeta escondida no es la protección).
ACTUALIZADOR_DIR <- "actualizador/equipo"
ACTUALIZADOR_PLANTILLA <- "Activar-Actualizador-HopDesk.plantilla.cmd"
ACTUALIZADOR_PS1 <- "actualizador.ps1"

# El .cmd con la plantilla y el .ps1 del repo. CRLF en todo el archivo y con
# el salto final: el .ps1 que extrae el .cmd sale idéntico al del repo (el .cmd
# quita el BOM del .ps1 y lo vuelve a poner al escribirlo). Sin BOM al inicio:
# cmd.exe leería mal la primera línea.
actualizador_cmd_desde_archivos <- function(url, cid, usuario, codigo, dir = ACTUALIZADOR_DIR) {
  # La plantilla termina en {{ACTUALIZADOR_PS1}}: su salto final lo pone el .ps1.
  leer <- function(f) paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\r\n")
  actualizador_cmd_rellenar(leer(file.path(dir, ACTUALIZADOR_PLANTILLA)), url, cid, usuario, codigo,
                            paste0(leer(file.path(dir, ACTUALIZADOR_PS1)), "\r\n"))
}

# Las filas de la tabla de equipos (Usuarios). Un equipo revocado ya no lleva
# el botón «Revocar» (.acciones vacía); el servidor lo vuelve a revisar.
actualizador_equipos_filas <- function(eqs) {
  modo <- ifelse(is.na(eqs$modo), "\u2014", ifelse(eqs$modo == "servidor",
                 tr("niveles.actualizador.equipos.modo_servidor"), tr("niveles.actualizador.equipos.modo_usuario")))
  data.frame(id = eqs$id_equipo,
             equipo = ifelse(is.na(eqs$nombre_equipo), eqs$id_equipo, eqs$nombre_equipo),
             usuario = eqs$usuario, usuario_windows = eqs$usuario_windows,
             alta = as.Date(substr(eqs$alta, 1, 10)),
             modo = modo,
             estado = ifelse(eqs$revocado, tr("niveles.actualizador.equipos.revocado"), tr("niveles.actualizador.equipos.activo")),
             .acciones = ifelse(eqs$revocado, "", "revocar"),
             stringsAsFactors = FALSE, check.names = FALSE)
}

actualizador_ui <- function(id) shiny::uiOutput(shiny::NS(id, "tarjeta"))

# almacen: NULL = S3 (la app); una prueba pasa uno en memoria (nunca parcha aws.s3).
actualizador_server <- function(id, shared, client_id, almacen = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    alm <- function() almacen %||% .act_almacen_s3()
    ns <- session$ns
    usuario <- shiny::reactive(tryCatch(shared$usuario(), error = function(e) NULL))
    permitido <- shiny::reactive(isTRUE(puede(usuario(), "can_download_updater")))

    output$tarjeta <- shiny::renderUI({
      if (!permitido()) return(NULL)
      disponible <- !is.na(actualizador_url())
      shiny::div(
        class = "card border-0 shadow-sm mt-3",
        shiny::div(class = "card-header bg-white py-2",
                   shiny::tags$span(class = "fw-semibold",
                                    shiny::tagList(hd_icono("download"), " ", tr("niveles.actualizador.titulo")))),
        shiny::div(
          class = "card-body",
          shiny::tags$p(class = "small mb-2", tr("niveles.actualizador.descripcion")),
          if (disponible) shiny::tagList(
            shiny::downloadButton(ns("descargar"), tr("niveles.actualizador.descargar"),
                                  class = "btn btn-primary btn-sm", icon = hd_icono("download")),
            shiny::tags$small(class = "text-muted d-block mt-2", tr("niveles.actualizador.vence")))
          else shiny::tags$small(class = "text-muted", tr("niveles.actualizador.no_configurado")),
          # FASE 2: los equipos activados del cliente, con «Revocar».
          shiny::tags$div(class = "fw-semibold small mt-3 mb-1", tr("niveles.actualizador.equipos.titulo")),
          hd_table_ui(ns("equipos"), alto = "auto")
        )
      )
    })

    # ── FASE 2: la tabla de equipos ──────────────────────────────────────────
    refresco <- shiny::reactiveVal(0L)
    equipos_datos <- shiny::reactive({
      if (!permitido()) return(NULL)
      refresco()
      cid <- tolower(client_id() %||% "")
      eqs <- tryCatch(actualizador_equipos(cid, alm()), error = function(e) {
        message("[ACT] equipos de ", cid, " no leídos: ", conditionMessage(e)); NULL })
      if (is.null(eqs)) return(NULL)
      actualizador_equipos_filas(eqs)
    })
    t_equipos <- hd_table_server("equipos", tabla = "equipos_actualizador", datos = equipos_datos,
      columnas = list(col_texto("equipo", "niveles.actualizador.equipos.equipo"),
                      col_texto("usuario", "niveles.actualizador.equipos.usuario"),
                      col_texto("usuario_windows", "niveles.actualizador.equipos.usuario_windows"),
                      col_fecha("alta", "niveles.actualizador.equipos.alta"),
                      col_texto("modo", "niveles.actualizador.equipos.modo"),
                      col_texto("estado", "niveles.actualizador.equipos.estado")),
      acciones_fila = "revocar",
      vacio = "niveles.actualizador.equipos.vacio")
    shiny::observeEvent(t_equipos$accion(), {
      a <- t_equipos$accion()
      if (is.null(a) || !identical(a$accion, "revocar") || !length(a$ids)) return()
      u <- usuario()
      cid <- tolower(client_id() %||% "")
      hecho <- tryCatch({
        actualizador_revocar_equipo(u, cid, a$ids[1], almacen = alm(), log = function(desc, id) tryCatch(log_action(
          user = u$user, module = "actualizador", action = "revocar", description = desc, target_id = id,
          client_id = cid, viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) cid)),
          error = function(e) message("[ACT] revocación no registrada: ", conditionMessage(e))))
        TRUE
      }, error = function(e) { message("[ACT] no se revocó ", a$ids[1], ": ", conditionMessage(e)); FALSE })
      shiny::showNotification(tr(if (hecho) "niveles.actualizador.equipos.revocado_ok" else "niveles.actualizador.equipos.revocado_error"),
                              type = if (hecho) "message" else "error", duration = 8)
      refresco(refresco() + 1L)
    }, ignoreInit = TRUE)

    output$descargar <- shiny::downloadHandler(
      filename = function() "Activar-Actualizador-HopDesk.cmd",
      content = function(file) {
        u <- usuario()
        avisar <- function(clave) { shiny::showNotification(tr(clave), type = "warning", duration = 8); stop(clave, call. = FALSE) }
        if (!isTRUE(puede(u, "can_download_updater"))) avisar("niveles.actualizador.sin_permiso")
        cid <- tolower(client_id())
        url <- actualizador_url()
        if (is.na(url)) avisar("niveles.actualizador.no_configurado")
        plantilla_f <- file.path(ACTUALIZADOR_DIR, ACTUALIZADOR_PLANTILLA)
        ps1_f <- file.path(ACTUALIZADOR_DIR, ACTUALIZADOR_PS1)
        if (!file.exists(plantilla_f) || !file.exists(ps1_f)) avisar("niveles.actualizador.error")
        conexiones <- tryCatch(load_erp_connections(cid), error = function(e) NULL)
        if (is.null(conexiones)) avisar("niveles.actualizador.error")
        plan <- tryCatch(actualizador_publicar_plan(cid, conexiones), error = function(e) {
          message("[ACT] plan no publicado: ", conditionMessage(e)); NULL })
        if (is.null(plan)) avisar("niveles.actualizador.error")
        if (!length(plan$objetivos)) avisar("niveles.actualizador.sin_conexion")
        codigo <- tryCatch(actualizador_emitir_codigo(cid, u$user, emitido_por = u$user),
                           error = function(e) { message("[ACT] código no emitido: ", conditionMessage(e)); NULL })
        if (is.null(codigo)) avisar("niveles.actualizador.error")
        txt <- actualizador_cmd_desde_archivos(url, cid, u$user, codigo)
        writeBin(charToRaw(enc2utf8(txt)), file)
        tryCatch(log_action(user = u$user, module = "actualizador", action = "descargar",
                            description = sprintf("%d objetivos en el plan", length(plan$objetivos)),
                            client_id = cid,
                            viewer_home_client_id = tryCatch(shared$home_client_id(), error = function(e) cid)),
                 error = function(e) message("[ACT] descarga no registrada: ", conditionMessage(e)))
      }
    )
  })
}
