# T143 · Proveedores que vienen de Pasivos.
#
# Políticas de pago lista a los proveedores de los pasivos (con una marca)
# para aplicarles políticas. Uno aparece mientras tenga un pasivo vivo
# (estado active/paused; un vencido sin cerrar sigue vivo), para siempre si
# está dado de alta en Proveedores, y 30 días después de su último día vivo.
#
# La tabla pasivos_proveedores.rds (por cliente) guarda, por parte, el último
# día que se le vio un pasivo vivo (last_seen). La escribe SOLO
# pasivos_proveedores_registrar(), que modificar_pasivos_liabilities() llama
# después de una escritura de pasivos que salió bien; nunca se escribe al
# leer. «Permanente» no se guarda: se calcula al leer contra el catálogo de
# Proveedores, así que darlo de alta o de baja surte efecto solo.
#
# Todo lo de nivel superior aquí son funciones (las fixtures cargan piezas
# sueltas: una constante de nivel superior truena ahí).

.schema_pasivos_proveedores <- function() tibble::tibble(
  id           = character(),          # = parte_clave (the T72-B diff goes by id)
  parte_clave  = character(),          # pasivos_proveedores_clave(parte)
  parte        = character(),          # as it was last written
  codigo_parte = character(),
  first_seen   = as.Date(character()),
  last_seen    = as.Date(character())  # last day it had a live liability
)

pasivos_proveedores_dias <- function() 30L

# The key of a parte: THE SAME as Políticas' partner key (tolower(trimws()),
# policy_engine.R's join and settings_companies.R), so a parte here is the
# parte partner_policies and the invoices' engine see. Accents and inner
# spaces count, as they do there. "" for an empty one.
pasivos_proveedores_clave <- function(parte) {
  p <- as.character(parte); p[is.na(p)] <- ""
  tolower(trimws(p))
}

pasivos_vivo <- function(estado) as.character(estado) %in% c("active", "paused")

# The client's day of a POSIXct (as.Date() would take UTC's).
.pasivos_proveedores_dia <- function(x, zona = ZONA_OMISION) {
  if (!length(x)) return(as.Date(character()))
  if (inherits(x, "Date")) return(x)
  if (!inherits(x, "POSIXct")) x <- suppressWarnings(as.POSIXct(x, tz = "UTC"))
  as.Date(format(x, "%Y-%m-%d", tz = zona))
}

# The live partes of a liabilities table: clave -> (parte, codigo_parte) of
# its most recently updated live row.
.pasivos_proveedores_vivas <- function(liabs) {
  vacio <- data.frame(parte_clave = character(), parte = character(), codigo_parte = character(),
                      n_vivos = integer(), stringsAsFactors = FALSE)
  if (!is.data.frame(liabs) || !nrow(liabs) || !all(c("parte", "estado") %in% names(liabs))) return(vacio)
  clave <- pasivos_proveedores_clave(liabs$parte)
  v <- pasivos_vivo(liabs$estado) & nzchar(clave)
  if (!any(v)) return(vacio)
  d <- liabs[v, , drop = FALSE]; k <- clave[v]
  upd <- if ("updated_at" %in% names(d)) suppressWarnings(as.numeric(as.POSIXct(d$updated_at))) else rep(NA_real_, nrow(d))
  upd[is.na(upd)] <- -Inf
  cod <- if ("codigo_parte" %in% names(d)) as.character(d$codigo_parte) else rep(NA_character_, nrow(d))
  claves <- unique(k)
  i_ult <- vapply(claves, function(cl) { ii <- which(k == cl); ii[which.max(upd[ii])] }, integer(1))
  data.frame(parte_clave = claves, parte = trimws(as.character(d$parte[i_ult])),
             codigo_parte = trimws(ifelse(is.na(cod[i_ult]), "", cod[i_ult])),
             n_vivos = as.integer(tabulate(match(k, claves), length(claves))),
             stringsAsFactors = FALSE, row.names = NULL)
}

# Lectura para mostrar (con caché). Una lectura fallida da NULL, nunca una
# tabla vacía: la regla de lectura tiene su respaldo (updated_at).
load_pasivos_proveedores <- function(client_id) {
  x <- tryCatch(.s3_read_with(S3_KEYS$pasivos_proveedores, client_id = client_id), error = function(e) e)
  if (inherits(x, "error")) return(NULL)
  .normalize(x, .schema_pasivos_proveedores)
}

# Called by modificar_pasivos_liabilities() after a liabilities write that
# worked (antes = what it read, despues = what it wrote). Every parte live in
# `despues` gets last_seen = hoy; every parte live in `antes` and not in
# `despues` (it just lost its last live liability, or was renamed) also gets
# last_seen = hoy: its last live day. A rebased write (modificar_tabla); a
# write only when something changed. Errors propagate: the caller wraps it.
# Without touching S3 when it is already known to be up to date (see
# .pasivos_proveedores_al_dia()): a liability saved again the same day costs
# no S3 read for this table.
pasivos_proveedores_registrar <- function(client_id, antes, despues, hoy = hoy_en()) {
  v_d <- .pasivos_proveedores_vivas(despues)
  v_a <- .pasivos_proveedores_vivas(antes)
  sueltas <- v_a[!v_a$parte_clave %in% v_d$parte_clave, , drop = FALSE]
  tocar <- rbind(v_d[, c("parte_clave", "parte", "codigo_parte")],
                 sueltas[, c("parte_clave", "parte", "codigo_parte")])
  if (!nrow(tocar)) return(invisible(NULL))
  hoy <- as.Date(hoy)
  if (.pasivos_proveedores_al_dia(client_id, tocar, hoy)) return(invisible(NULL))
  cambio <- function(fresco) {
    for (i in seq_len(nrow(tocar))) {
      k <- tocar$parte_clave[i]
      j <- which(fresco$parte_clave == k)
      if (length(j)) {
        j <- j[1]
        if (is.na(fresco$last_seen[j]) || fresco$last_seen[j] < hoy) fresco$last_seen[j] <- hoy
        if (nzchar(tocar$parte[i])) fresco$parte[j] <- tocar$parte[i]
        if (nzchar(tocar$codigo_parte[i])) fresco$codigo_parte[j] <- tocar$codigo_parte[i]
      } else {
        fresco <- dplyr::bind_rows(fresco, tibble::tibble(
          id = k, parte_clave = k, parte = tocar$parte[i], codigo_parte = tocar$codigo_parte[i],
          first_seen = hoy, last_seen = hoy))
      }
    }
    fresco
  }
  r <- modificar_tabla(S3_KEYS$pasivos_proveedores, client_id, .schema_pasivos_proveedores, cambio,
                       evento = evento_sistema("pasivos_proveedores", "pasivos_proveedores_last_seen"))
  .pasivos_proveedores_recordar(client_id, tocar, hoy)   # only reached if the write (or its no-op) worked
  invisible(r)
}

# What this R process already knows is in S3: per client and parte_clave, the
# day (last_seen >= dia), parte and codigo_parte it made sure of. True facts
# stay true -- the table only grows (.S3_SOLO_CRECEN) and last_seen never goes
# down --, so the memory is shared by every session of the process. A closure,
# not a top-level env: fixtures that load loose functions just get no memory
# (get0() below) and always go to S3, as before T143's skip.
.pasivos_proveedores_memoria <- local({
  e <- new.env(parent = emptyenv())
  function() e
})
.pasivos_proveedores_memo_llave <- function(client_id, clave) paste0(tolower(client_id), "/", clave)

.pasivos_proveedores_recordar <- function(client_id, tocar, hoy) {
  mem <- get0(".pasivos_proveedores_memoria", mode = "function")
  if (is.null(mem)) return(invisible(FALSE))
  e <- mem()
  for (i in seq_len(nrow(tocar))) {
    k <- .pasivos_proveedores_memo_llave(client_id, tocar$parte_clave[i])
    prev <- get0(k, envir = e, inherits = FALSE)
    if (!is.null(prev) && prev$dia > hoy) next   # never step back (a late session's older day)
    assign(k, list(dia = hoy, parte = tocar$parte[i], codigo_parte = tocar$codigo_parte[i]), envir = e)
  }
  invisible(TRUE)
}

# TRUE when every parte of `tocar` is already in S3 with last_seen >= hoy and
# the same parte / codigo_parte registrar() would write (an empty one in
# `tocar` is never written, so it does not count). It looks, without any S3
# call, in (1) this process's memory and (2) the session-start preload cache
# (app.R preloads every unsynced S3_KEYS table). Either can only be OLDER
# than S3 (the table only grows), so "up to date" there is up to date in S3.
# Anything unknown or different -> FALSE -> the strict rebased write, as before.
# Known limit (Integrador): "only older" holds for last_seen, not for parte /
# codigo_parte. With two R processes, A writes "Acme SA", B writes "ACME SA"
# (same key), A saves "Acme SA" again and skips: S3 keeps "ACME SA" until the
# next day. Only the shown name, only that day; accepted.
.pasivos_proveedores_al_dia <- function(client_id, tocar, hoy) {
  mem <- get0(".pasivos_proveedores_memoria", mode = "function")
  e <- if (is.null(mem)) NULL else mem()
  igual <- function(nuevo, guardado) !nzchar(nuevo) || identical(nuevo, as.character(guardado))
  faltan <- vapply(seq_len(nrow(tocar)), function(i) {
    if (is.null(e)) return(TRUE)
    m <- get0(.pasivos_proveedores_memo_llave(client_id, tocar$parte_clave[i]), envir = e, inherits = FALSE)
    !(!is.null(m) && m$dia >= hoy && igual(tocar$parte[i], m$parte) && igual(tocar$codigo_parte[i], m$codigo_parte))
  }, logical(1))
  if (!any(faltan)) return(TRUE)
  full_key <- tryCatch(.s3_key(S3_KEYS$pasivos_proveedores, client_id = client_id), error = function(e) NA_character_)
  pre <- if (!is.na(full_key) && exists(".s3_preload_cache") &&
             exists(full_key, envir = .s3_preload_cache, inherits = FALSE)) .s3_preload_cache[[full_key]] else NULL
  if (!is.data.frame(pre) || !nrow(pre)) return(FALSE)
  pre <- tryCatch(.normalize(pre, .schema_pasivos_proveedores), error = function(e) NULL)
  if (is.null(pre)) return(FALSE)
  ok <- vapply(which(faltan), function(i) {
    j <- which(pre$parte_clave == tocar$parte_clave[i])
    length(j) >= 1L && !is.na(pre$last_seen[j[1]]) && pre$last_seen[j[1]] >= hoy &&
      igual(tocar$parte[i], pre$parte[j[1]]) && igual(tocar$codigo_parte[i], pre$codigo_parte[j[1]])
  }, logical(1))
  if (!all(ok)) return(FALSE)
  .pasivos_proveedores_recordar(client_id, tocar[faltan, , drop = FALSE], hoy)
  TRUE
}

# The partes catalog says are suppliers: active (activo not FALSE and its
# activo_hasta not past), by code (codigo_parte = alias or codigo, any case)
# or by .norm_razon(nombre).
.pasivos_proveedores_permanentes <- function(claves, codigos, proveedores, hoy) {
  out <- rep(FALSE, length(claves))
  if (!is.data.frame(proveedores) || !nrow(proveedores) || !length(claves)) return(out)
  txt <- function(cl) { x <- if (cl %in% names(proveedores)) as.character(proveedores[[cl]]) else rep("", nrow(proveedores)); x[is.na(x)] <- ""; trimws(x) }
  activo <- !(proveedores$activo %in% FALSE)
  hasta <- txt("activo_hasta")
  vence <- suppressWarnings(as.Date(ifelse(hasta %in% c("", "indefinido"), NA_character_, hasta)))
  activo <- activo & (is.na(vence) | vence >= as.Date(hoy))
  if (!any(activo)) return(out)
  cods <- toupper(unique(c(txt("alias")[activo], txt("codigo")[activo])))
  cods <- cods[nzchar(cods)]
  noms <- txt("nombre")[activo]
  noms <- unique(pasivos_proveedores_clave(noms[nzchar(noms)]))
  cc <- toupper(as.character(codigos)); cc[is.na(cc)] <- ""
  (nzchar(cc) & cc %in% cods) | (claves %in% noms)
}

# PURE: who Políticas de pago lists, with why. One row per parte_clave:
# parte, codigo_parte, n_vivos, permanente, last_seen (NA while live),
# sale_el (the first day it is no longer listed; NA if live or permanent) and
# estado = "con_pasivos" | "permanente" | "saliendo". Listed: live now, or
# permanent, or hoy - last_seen <= dias. last_seen = the latest of the
# table's and the updated_at day of its closed/deleted liabilities (a table
# write that failed, or a liability closed by a script, is covered).
pasivos_proveedores_visibles <- function(liabs, tabla, proveedores, hoy = hoy_en(),
                                         dias = pasivos_proveedores_dias()) {
  hoy <- as.Date(hoy)
  vivas <- .pasivos_proveedores_vivas(liabs)
  # From the table.
  t <- if (is.data.frame(tabla) && nrow(tabla)) tabla else .schema_pasivos_proveedores()
  t_k <- as.character(t$parte_clave)
  # From the liabilities that are not live: their last updated_at day.
  m_k <- character(); m_d <- as.Date(character()); m_p <- character(); m_c <- character()
  if (is.data.frame(liabs) && nrow(liabs) && all(c("parte", "estado") %in% names(liabs))) {
    k <- pasivos_proveedores_clave(liabs$parte)
    nv <- !pasivos_vivo(liabs$estado) & nzchar(k)
    if (any(nv)) {
      dd <- if ("updated_at" %in% names(liabs)) .pasivos_proveedores_dia(liabs$updated_at[nv]) else rep(as.Date(NA), sum(nv))
      m_k <- k[nv]; m_d <- dd
      m_p <- trimws(as.character(liabs$parte[nv]))
      m_c <- if ("codigo_parte" %in% names(liabs)) as.character(liabs$codigo_parte[nv]) else rep("", sum(nv))
    }
  }
  claves <- unique(c(vivas$parte_clave, t_k, m_k))
  claves <- claves[!is.na(claves) & nzchar(claves)]
  vacio <- data.frame(parte_clave = character(), parte = character(), codigo_parte = character(),
                      n_vivos = integer(), permanente = logical(), last_seen = as.Date(character()),
                      sale_el = as.Date(character()), estado = character(), stringsAsFactors = FALSE)
  if (!length(claves)) return(vacio)
  iv <- match(claves, vivas$parte_clave); it <- match(claves, t_k)
  n_vivos <- ifelse(is.na(iv), 0L, vivas$n_vivos[iv])
  parte <- ifelse(!is.na(iv), vivas$parte[iv], ifelse(!is.na(it), as.character(t$parte[it]), NA_character_))
  codigo <- ifelse(!is.na(iv), vivas$codigo_parte[iv], ifelse(!is.na(it), as.character(t$codigo_parte[it]), NA_character_))
  # A parte only known from its dead liabilities: its name and code from them.
  sin <- is.na(parte)
  if (any(sin)) {
    im <- match(claves[sin], m_k)
    parte[sin] <- m_p[im]; codigo[sin] <- ifelse(is.na(codigo[sin]), m_c[im], codigo[sin])
  }
  codigo[is.na(codigo)] <- ""
  ult_t <- if (length(it)) as.Date(ifelse(is.na(it), NA, as.numeric(t$last_seen[it])), origin = "1970-01-01") else as.Date(rep(NA, length(claves)))
  ult_m <- vapply(claves, function(cl) {
    d <- m_d[m_k == cl]; if (!length(d) || all(is.na(d))) NA_real_ else as.numeric(max(d, na.rm = TRUE))
  }, numeric(1))
  last_seen <- as.Date(pmax(as.numeric(ult_t), unname(ult_m), na.rm = TRUE), origin = "1970-01-01")
  permanente <- .pasivos_proveedores_permanentes(claves, codigo, proveedores, hoy)
  vivo <- n_vivos > 0L
  reciente <- !is.na(last_seen) & as.numeric(hoy - last_seen) <= dias
  entra <- vivo | permanente | reciente
  out <- data.frame(parte_clave = claves, parte = parte, codigo_parte = codigo,
                    n_vivos = as.integer(n_vivos), permanente = permanente,
                    last_seen = as.Date(ifelse(vivo, NA, as.numeric(last_seen)), origin = "1970-01-01"),
                    sale_el = as.Date(ifelse(vivo | permanente, NA, as.numeric(last_seen) + dias + 1), origin = "1970-01-01"),
                    estado = ifelse(vivo, "con_pasivos", ifelse(permanente, "permanente", "saliendo")),
                    stringsAsFactors = FALSE, row.names = NULL)
  out <- out[entra, , drop = FALSE]
  out[order(tolower(out$parte)), , drop = FALSE]
}
