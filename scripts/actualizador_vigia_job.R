# =============================================================================
# scripts/actualizador_vigia_job.R -- el vigía del actualizador local
# (tareas/ACTUALIZADOR_fase2_aviso2h_paso0.md)
#
#   Rscript --vanilla scripts/actualizador_vigia_job.R      (desde la raíz del repo)
#
# Entorno (un paso de .github/workflows/notificaciones.yml, que AWS dispara
# cada 15 minutos): S3_BUCKET, AWS_REGION y las credenciales del rol;
# NOTIF_PRUEBA, como el job de notificaciones: todo lo que no sea "false" es
# prueba (lee todo y no escribe nada).
#
# Para cada cliente activo con equipos del actualizador: lee los reportes que
# llegaron desde la vuelta anterior (<cliente>/erp_entrante/<eq>/*_reporte.json,
# listados con marker), y para cada equipo en modo servidor que lleva más de
# ACTUALIZADOR_VIGIA_HORAS sin un objetivo en «ok» deja UN aviso en el Centro
# de avisos del cliente (permiso can_download_updater) y otro para el staff en
# hd-admin. No lo repite mientras siga callado; lo retira cuando vuelven los
# datos. Las reglas, puras, están en R/actualizador.R (actualizador_vigia_*).
#
# Lectura estricta: un listado, un reporte, la ficha del equipo, revocados.json
# o el estado que no se pudo leer NO es «sin datos»: ese equipo (o el cliente
# entero) se salta en esta vuelta, cuenta omitido_lectura y no se avisa.
# Huella cambiada (CONTRATO §5.3): cada negación nueva por huella_cambiada
# (<cliente>/erp_entrante/_negados/) de un equipo no revocado, en cualquier
# modo, deja un aviso al Dev y otro al staff; ese equipo ya no lleva el aviso
# de 2 h. Las negaciones por «revocado» no avisan.
# El estado (<cliente>/avisos/actualizador_vigia.rds) se escribe con
# modificar_tabla(): relee y escribe con If-Match, y ante un conflicto vuelve a
# leer y a aplicar el cambio. Escribe solo bajo */avisos/ (el rol no permite más).
#
# EL REGISTRO ES PÚBLICO (el de Actions de un repo público). Solo imprime
# líneas "evento=<n>" de VIGIA_EVENTOS: nunca un cliente, un equipo, un
# usuario ni un mensaje de error. tests/test_actualizador_vigia.R lo comprueba.
# =============================================================================

# El cargador y los ayudantes del job semanal (job_cargar, job_clientes):
# cargarlo los define y no corre nada.
source("scripts/avisos_job.R")
VIGIA_JOB_ARCHIVOS <- c("R/actualizador.R")

VIGIA_EVENTOS <- c(
  "clientes", "clientes_con_equipos", "omitido_lectura", "error_cliente",
  "equipos", "vigilados", "reportes_leidos", "callados",
  "aviso_escrito", "aviso_fallido", "aviso_retirado", "retiro_fallido",
  "estado_escrito", "estado_fallido", "prueba_no_escrito",
  "negaciones_leidas", "huella_cambiada", "aviso_huella_escrito", "aviso_huella_fallido")

.vigia <- new.env(parent = emptyenv())
vigia_reiniciar <- function() .vigia$cuenta <- stats::setNames(integer(length(VIGIA_EVENTOS)), VIGIA_EVENTOS)
vigia_contar <- function(evento, n = 1L) {
  if (!evento %in% VIGIA_EVENTOS) stop("evento de log desconocido", call. = FALSE)
  .vigia$cuenta[[evento]] <- .vigia$cuenta[[evento]] + as.integer(n)
  invisible(NULL)
}
vigia_log <- function() sprintf("%s=%d", names(.vigia$cuenta), as.integer(.vigia$cuenta))

vigia_cargar <- function() {
  job_cargar()
  for (f in VIGIA_JOB_ARCHIVOS) sys.source(f, envir = globalenv())
  invisible(TRUE)
}

.VIGIA_HD_ADMIN <- "hd-admin"

# Un JSON leído estricto: el texto parseado, o stop() si no se pudo leer (NA)
# o no existe (FALSE): quien llama decide qué significa que falte.
.vigia_json <- function(almacen, clave) {
  r <- almacen$leer(clave)
  if (!isTRUE(r$estado)) stop(if (identical(r$estado, FALSE)) "no existe" else "lectura fallida", call. = FALSE)
  jsonlite::fromJSON(r$texto, simplifyVector = FALSE)
}

# Revocados del cliente: list(equipos, usuarios). Sin el archivo (FALSE), nadie
# está revocado (la puerta tampoco deja correr a nadie); una lectura fallida, stop().
.vigia_revocados <- function(almacen, cid) {
  r <- almacen$leer(.act_clave(cid, "actualizador/revocados.json"))
  if (identical(r$estado, FALSE)) return(list(equipos = character(), usuarios = character()))
  if (!isTRUE(r$estado)) stop("lectura fallida", call. = FALSE)
  x <- jsonlite::fromJSON(r$texto, simplifyVector = FALSE)
  list(equipos = as.character(unlist(x$equipos)), usuarios = as.character(unlist(x$usuarios)))
}

# Un equipo: lee sus reportes nuevos y devuelve su fila al día, o NULL si algo
# no se pudo leer (el equipo se salta en esta vuelta).
.vigia_equipo <- function(almacen, cid, id, fila) {
  pref <- .act_clave(cid, paste0("erp_entrante/", id, "/"))
  claves <- tryCatch(almacen$listar(pref, fila$ultima_clave), error = function(e) NULL)
  if (is.null(claves)) return(NULL)
  claves <- sort(claves[claves > fila$ultima_clave])
  reps <- claves[grepl("_reporte\\.json$", claves)]
  leidos <- list()
  for (k in reps) {
    r <- tryCatch(.vigia_json(almacen, k), error = function(e) NULL)
    if (!is.list(r)) return(NULL)
    leidos[[length(leidos) + 1L]] <- list(clave = k, r = r)
  }
  vigia_contar("reportes_leidos", length(leidos))
  fila <- actualizador_vigia_avanzar(fila, leidos)
  if (length(claves)) fila$ultima_clave <- max(c(fila$ultima_clave, claves))
  fila
}

# Las negaciones nuevas del cliente (<cliente>/erp_entrante/_negados/, las
# escribe la puerta): list(claves, leidos), o NULL si algo no se pudo leer.
.vigia_negados <- function(almacen, cid, fila) {
  claves <- tryCatch(almacen$listar(.act_clave(cid, "erp_entrante/_negados/"), fila$ultima_clave), error = function(e) NULL)
  if (is.null(claves)) return(NULL)
  claves <- sort(claves[claves > fila$ultima_clave & grepl("\\.json$", claves)])
  leidos <- list()
  for (k in claves) {
    n <- tryCatch(.vigia_json(almacen, k), error = function(e) NULL)
    if (!is.list(n)) return(NULL)
    leidos[[length(leidos) + 1L]] <- list(clave = k, n = n)
  }
  vigia_contar("negaciones_leidas", length(leidos))
  list(claves = claves, leidos = leidos)
}

# Un cliente entero. Devuelve TRUE si se revisó, FALSE si se saltó.
vigia_cliente <- function(cid, ahora, prueba, almacen) {
  fichas <- tryCatch(almacen$listar(.act_clave(cid, "erp_entrante/_equipos/")), error = function(e) NULL)
  if (is.null(fichas)) { vigia_contar("omitido_lectura"); return(FALSE) }
  ids <- sub("\\.json$", "", basename(fichas))
  ids <- ids[grepl("^eq_[0-9a-f]{16}$", ids)]
  if (!length(ids)) return(TRUE)
  vigia_contar("clientes_con_equipos")
  estado <- tryCatch(leer_tabla_para_escribir(ACTUALIZADOR_VIGIA_KEY, cid, .schema_actualizador_vigia),
                     error = function(e) NULL)
  rev <- tryCatch(.vigia_revocados(almacen, cid), error = function(e) NULL)
  if (is.null(estado) || is.null(rev)) { vigia_contar("omitido_lectura"); return(FALSE) }
  # Huella cambiada: sin leer las negaciones no se avisa nada (podría ser el
  # aviso equivocado: el de 2 h en lugar del de la huella).
  fn <- which(estado$id_equipo == ACTUALIZADOR_VIGIA_NEGADOS)
  neg_antes <- if (length(fn)) estado[fn[1], , drop = FALSE]
               else actualizador_vigia_fila_nueva(cid, ACTUALIZADOR_VIGIA_NEGADOS, list(), ahora)
  negs <- .vigia_negados(almacen, cid, neg_antes)
  if (is.null(negs)) { vigia_contar("omitido_lectura"); return(FALSE) }
  huellas <- actualizador_vigia_huellas(negs$leidos)
  # Las que faltan por avisar en esta vuelta: si alguna queda (un aviso que no
  # se escribió, un equipo que no se pudo leer), la marca de _negados/ no avanza.
  pendientes <- intersect(names(huellas), ids)

  cambios <- list()
  for (id in ids) {
    vigia_contar("equipos")
    ficha <- tryCatch(.vigia_json(almacen, .act_clave(cid, paste0("erp_entrante/_equipos/", id, ".json"))),
                      error = function(e) NULL)
    if (!is.list(ficha)) { vigia_contar("omitido_lectura"); next }
    i <- which(estado$id_equipo == id)
    antes <- if (length(i)) estado[i[1], , drop = FALSE] else actualizador_vigia_fila_nueva(cid, id, ficha, ahora)
    fila <- .vigia_equipo(almacen, cid, id, antes)
    if (is.null(fila)) { vigia_contar("omitido_lectura"); next }
    revocado <- id %in% rev$equipos || isTRUE((ficha$usuario %||% "") %in% rev$usuarios)
    h <- huellas[[id]]
    if (!is.null(h)) {
      fh <- .act_vigia_hora(h$n$fecha)
      if (!is.na(fh) && (is.na(fila$huella_negada) || fh > fila$huella_negada)) fila$huella_negada <- fh
    }
    if (identical(fila$modo, "servidor") && !revocado) vigia_contar("vigilados")
    decision <- actualizador_vigia_decidir(fila, revocado, ahora)
    if (decision == "avisar") {
      vigia_contar("callados")
      if (prueba) vigia_contar("prueba_no_escrito")
      else {
        a <- actualizador_vigia_avisos(cid, fila, ahora)
        # Los dos, o ninguno queda anotado: con repetir = FALSE y la misma
        # clave, volver a llamar en la vuelta siguiente no duplica el que sí salió.
        idc <- tryCatch(avisos_agregar(cid, a$cliente, por = "sistema"), error = function(e) NULL)
        ids_ <- tryCatch(avisos_agregar(.VIGIA_HD_ADMIN, a$staff, por = "sistema"), error = function(e) NULL)
        if (!is.null(idc) && !is.null(ids_)) {
          fila$clave_aviso <- a$cliente$clave; fila$aviso_cliente <- idc; fila$aviso_staff <- ids_
          vigia_contar("aviso_escrito")
        } else vigia_contar("aviso_fallido")
      }
    } else if (decision == "retirar") {
      if (prueba) vigia_contar("prueba_no_escrito")
      else {
        okr <- tryCatch({
          if (!is.na(fila$aviso_cliente)) avisos_retirar(cid, fila$aviso_cliente, por = "sistema")
          if (!is.na(fila$aviso_staff)) avisos_retirar(.VIGIA_HD_ADMIN, fila$aviso_staff, por = "sistema")
          TRUE
        }, error = function(e) FALSE)
        if (okr) {
          fila$clave_aviso <- NA_character_; fila$aviso_cliente <- NA_character_; fila$aviso_staff <- NA_character_
          vigia_contar("aviso_retirado")
        } else vigia_contar("retiro_fallido")
      }
    }
    if (!is.null(h)) {
      clave_h <- actualizador_vigia_huella_clave(id, h$clave)
      if (revocado || identical(fila$clave_huella, clave_h)) pendientes <- setdiff(pendientes, id)
      else {
        vigia_contar("huella_cambiada")
        if (prueba) vigia_contar("prueba_no_escrito")
        else {
          a <- actualizador_vigia_huella_avisos(cid, id, h, ahora)
          idc <- tryCatch(avisos_agregar(cid, a$cliente, por = "sistema"), error = function(e) NULL)
          ids_ <- tryCatch(avisos_agregar(.VIGIA_HD_ADMIN, a$staff, por = "sistema"), error = function(e) NULL)
          if (!is.null(idc) && !is.null(ids_)) {
            fila$clave_huella <- clave_h; pendientes <- setdiff(pendientes, id)
            vigia_contar("aviso_huella_escrito")
          } else vigia_contar("aviso_huella_fallido")
        }
      }
    }
    if (!isTRUE(all.equal(as.list(fila), as.list(antes), check.attributes = FALSE)) || !length(i))
      cambios[[id]] <- fila
  }
  if (length(negs$claves) && !length(pendientes) && !prueba) {
    neg_antes$ultima_clave <- max(c(neg_antes$ultima_clave, negs$claves))
    cambios[[ACTUALIZADOR_VIGIA_NEGADOS]] <- neg_antes
  } else if (!length(fn) && !prueba && !length(pendientes)) cambios[[ACTUALIZADOR_VIGIA_NEGADOS]] <- neg_antes

  if (length(cambios)) {
    if (prueba) vigia_contar("prueba_no_escrito")
    else {
      nuevas <- dplyr::bind_rows(cambios)
      ok <- tryCatch({
        modificar_tabla(ACTUALIZADOR_VIGIA_KEY, cid, .schema_actualizador_vigia, function(t) {
          for (j in seq_len(nrow(nuevas))) {
            k <- which(t$id_equipo == nuevas$id_equipo[j])
            n <- nuevas[j, , drop = FALSE]
            if (length(k)) {
              # La marca de lectura solo avanza (otra vuelta pudo leer más).
              if (!is.na(t$ultima_clave[k[1]]) && t$ultima_clave[k[1]] > n$ultima_clave) n$ultima_clave <- t$ultima_clave[k[1]]
              t[k[1], ] <- n
            } else t <- dplyr::bind_rows(t, n)
          }
          t
        }, evento = evento_sistema("actualizador", "vigia", sprintf("%d equipos", nrow(nuevas))))
        TRUE
      }, error = function(e) FALSE)
      vigia_contar(if (ok) "estado_escrito" else "estado_fallido")
    }
  }
  TRUE
}

vigia_correr <- function(ahora = Sys.time(), prueba = !identical(tolower(Sys.getenv("NOTIF_PRUEBA", "true")), "false"),
                         almacen = NULL) {
  vigia_reiniciar()
  callar <- function(expr) withCallingHandlers(expr,
    message = function(m) invokeRestart("muffleMessage"),
    warning = function(w) invokeRestart("muffleWarning"))
  utils::capture.output(callar({
    alm <- almacen %||% .act_almacen_s3()
    # Sin el registro de clientes no hay a quién revisar: lectura fallida, no «cero clientes».
    clientes <- tryCatch(job_clientes(), error = function(e) NULL)
    if (is.null(clientes)) vigia_contar("omitido_lectura")
    vigia_contar("clientes", length(clientes))
    for (cid in clientes)
      tryCatch(vigia_cliente(cid, ahora, prueba, alm), error = function(e) vigia_contar("error_cliente"))
  }), type = "output")
  vigia_log()
}

# La carga va dentro del mismo resguardo: un library() o sys.source() fallido
# imprimiría su error al registro.
if (sys.nframe() == 0L) {
  lineas <- tryCatch(suppressWarnings(suppressMessages({ vigia_cargar(); vigia_correr() })),
                     error = function(e) { cat("job_no_arranco=1\n"); quit(status = 1L) })
  cat(lineas, sep = "\n")
  if (.vigia$cuenta[["error_cliente"]] > 0L || .vigia$cuenta[["estado_fallido"]] > 0L) quit(status = 1L)
}
