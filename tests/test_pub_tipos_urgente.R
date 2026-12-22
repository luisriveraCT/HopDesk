# =============================================================================
# tests/test_pub_tipos_urgente.R
# Three asks of Luis on Publicar (2026-12-22):
#   T  images and tables in EVERY kind (Comunicado, Recordatorio, Solicitud,
#      Reconocimiento, Urgente): attached when publishing and when editing,
#      and shown to who receives it (the feed's clip opens them)
#   U  an Urgente looks urgent to everyone, its author too: copper tone and
#      the «Urgente» tag in its Destacado (first), in the feed and first in
#      the Cinta, and the Clima clouded. Cause: it is stored as a comunicado
#      with severity urgente, and the screen chose by the clase alone.
#   V  the full text: a person's publication opens its detail from its title
#      (and from a discreet «Ver más» the browser shows only when the line was
#      cut), with or without attachments
# In-memory S3 (tests/helpers/s3_memoria.R); invented data only.
# Run from project root:  Rscript tests/test_pub_tipos_urgente.R
# =============================================================================
library(testthat)
suppressPackageStartupMessages({ library(shiny); library(dplyr); library(tibble) })
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x
source("tests/helpers/s3_memoria.R")
Sys.setenv(CLIENT_ID = "cliente_a")
for (f in c("R/i18n.R", "R/monedas.R", "R/ui_components.R", "R/tier_registry.R", "R/permisos.R", "R/avisos.R",
            "R/hd_registro.R", "R/hd_piezas.R", "R/hd_columnas.R", "R/hd_table.R", "R/avisos_alertas_module.R",
            "R/agenda_filas.R", "R/panorama_datos.R", "R/panorama_publicar_module.R",
            "R/adjuntos_s3.R", "R/adjuntos_registro.R", "R/adjuntos_almacen.R", "R/adjuntos_documentos.R",
            "R/adjuntos_cfdi.R", "R/visor_documentos.R", "R/panorama_module.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
for (e in parse("R/requisiciones_module.R", encoding = "UTF-8"))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(as.character(e[[2]]), ".reqm_pegada")) eval(e, globalenv())
assign(".i18n_dir", file.path(getwd(), "www", "i18n"), envir = globalenv())
s3_memoria_reinstalar()
q <- function(expr) invisible(suppressWarnings(suppressMessages(expr)))

A <- "cliente_a"; NIV <- niveles_cliente()
USUARIOS <- data.frame(username = c("autora", "beto"), display_name = c("Autora", "Beto"), tier = NIV[1],
                       deleted = FALSE, activo = TRUE, stringsAsFactors = FALSE)
auth_load_usuarios <- function(...) USUARIOS
log_action <- function(...) invisible(NULL)
usuario <- function(user, extra = list(can_publish_panorama = TRUE)) {
  p <- permisos_resueltos(NIV[1]); if (length(extra)) p[names(extra)] <- extra
  list(user = user, tier = NIV[1], permisos = p)
}
compartido <- function(u) list(
  effective_client_id = function() A, home_client_id = function() A, usuario = function() u,
  current_user = function() u$user,
  current_user_info = function() list(user = u$user, tier = u$tier, is_staff = FALSE),
  tier_efectivo = function() u$tier, pagar_hoy_db = function() NULL, moneda_base_cliente = function() list(moneda = "MXN"),
  pasivos_provisions_db = function() NULL, sap_snapshot_info = function() list(),
  df_combined_AR = function() NULL, fx_fix = function() NULL)
TABLA <- "Concepto\tMonto\nRenta\t100"
TIPOS <- PANORAMA_TIPOS_PUBLICAR

# Publishes one of each kind, each with a pasted table, from the real form.
publicar_tipo <- function(t, titulo) {
  q(testServer(panoramaPublicarServer, args = list(shared = compartido(usuario("autora"))), {
    session$flushReact()
    session$setInputs(tipo = t); session$flushReact()
    session$setInputs(adj_pegado_texto = list(texto = TABLA, t = 1)); session$flushReact()
    session$setInputs(adj_pegado_titulo = paste("Tabla de", t), adj_pegado_agregar = 1); session$flushReact()
    session$setInputs(titulo = titulo, mensaje = "Texto ficticio", vence = Sys.Date() + 3, enlace = "",
                      responsables = "beto")
    session$setInputs(publicar = 1); session$flushReact()
  }))
}

# ── T ─────────────────────────────────────────────────────────────────────────
test_that("T: los cinco tipos aceptan una tabla (o imagen) al publicar, guardada bajo su publicación", {
  expect_setequal(TIPOS, c("comunicado", "recordatorio", "solicitud", "reconocimiento", "urgente"))
  s3_memoria_reset()
  for (t in TIPOS) publicar_tipo(t, paste("Pub", t))
  av <- avisos_leer(A)
  for (t in TIPOS) {
    fila <- av[av$titulo == paste("Pub", t), , drop = FALSE]
    expect_gt(nrow(fila), 0L, label = t)
    pid <- adj_publicacion_id(fila$id[1], fila$clave[1])
    docs <- documentos_de(A, "publicacion", pid)
    expect_equal(nrow(docs), 1L, label = t)
    expect_identical(docs$titulo, paste("Tabla de", t), label = t)
  }
})

test_that("T: y quien la recibe la ve: el clip en el feed abre su detalle, de cada tipo", {
  q(testServer(panoramaServer, args = list(shared = compartido(usuario("beto", extra = NULL))), {
    session$flushReact()
    h <- output$feed$html %||% ""
    v <- visibles()
    for (t in TIPOS) {
      fila <- v[v$titulo == paste("Pub", t), , drop = FALSE]
      expect_gt(nrow(fila), 0L, label = t)
      pid <- adj_publicacion_id(fila$id[1], fila$clave[1])
      expect_true(grepl(pid, h, fixed = TRUE), label = t)
      session$setInputs(pub_abrir = pid); session$flushReact()
      expect_identical(pub_abierta(), pid, label = t)
    }
    expect_equal(lengths(regmatches(h, gregexpr('class="pan-pub-clip"', h, fixed = TRUE))), length(TIPOS))
  }))
})

test_that("T: al editar, cualquier tipo acepta otra tabla y quita la que tenía", {
  for (t in TIPOS) {
    av <- avisos_leer(A); fila <- av[av$titulo == paste("Pub", t), , drop = FALSE]
    pid <- adj_publicacion_id(fila$id[1], fila$clave[1])
    viejo <- documentos_de(A, "publicacion", pid)$id
    q(testServer(panoramaPublicarServer, args = list(shared = compartido(usuario("autora"))), {
      session$flushReact()
      p <- publicadas(); pf <- p[p$titulo == paste("Pub", t), , drop = FALSE]
      .abrir_edicion(pf[1, , drop = FALSE], A, usuario("autora")); session$flushReact()
      expect_identical(editando()$pub_id, pid, label = t)
      session$setInputs(adj_quitar_exist = viejo); session$flushReact()
      session$setInputs(adj_pegado_texto = list(texto = TABLA, t = 2)); session$flushReact()
      session$setInputs(adj_pegado_titulo = "Nueva", adj_pegado_agregar = 2); session$flushReact()
      # testServer does not carry sendInputMessage() into input: the form's text as the browser would have it.
      session$setInputs(titulo = paste("Pub", t), mensaje = "Texto ficticio", vence = Sys.Date() + 3)
      session$setInputs(publicar = 2); session$flushReact()
    }))
    docs <- documentos_de(A, "publicacion", pid)
    expect_identical(docs$titulo, "Nueva", label = t)                       # the old one in the trash, the new one live
  }
})

# ── U ─────────────────────────────────────────────────────────────────────────
test_that("U: la causa -- un Urgente se guarda como comunicado con severidad urgente; la pantalla lo ve urgente", {
  p <- panorama_publicacion("urgente", "Corte de luz", "Hoy a las 15:00", niveles = NIV)
  expect_identical(p$aviso$clase, "comunicado"); expect_identical(p$aviso$severidad, "urgente")
  df <- tibble::tibble(tipo = c("publicado", "publicado", "automatico", "personal", "publicado", "automatico"),
                       clase = c("comunicado", "comunicado", NA, "solicitud", "reconocimiento", "comunicado"),
                       severidad = c("urgente", "info", "urgente", "info", "info", "urgente"))
  # an automatic aviso keeps its own look even when urgent: only a PERSON's publication becomes «Urgente»
  expect_identical(panorama_clase_vista(df), c("urgente", "comunicado", NA, "solicitud", "reconocimiento", "comunicado"))
})

test_that("U: para su autora y para todos: cobre y «Urgente» en Destacados (primero), feed y Cinta; Clima nublado", {
  s3_memoria_reset()
  q(avisos_agregar(A, list(tipo = "publicado", clase = "comunicado", titulo = "Un comunicado", cuerpo = "x",
                           niveles = NIV), por = "autora"))
  Sys.sleep(1.1)
  publicar_tipo("comunicado", "Otro comunicado")
  urg <- panorama_publicacion("urgente", "Corte de luz", "Hoy a las 15:00", niveles = NIV)$aviso
  q(avisos_agregar(A, urg, por = "autora"))
  for (quien in c("autora", "beto")) {
    q(testServer(panoramaServer, args = list(shared = compartido(usuario(quien, extra = NULL))), {
      session$flushReact()
      d <- output$destacados$html %||% ""
      primera <- regmatches(d, regexpr("<article[^>]*>", d))
      expect_true(grepl("pan-tono-urgente", primera), label = quien)          # first, and copper
      expect_true(grepl(tr("panorama.clase.urgente"), d, fixed = TRUE), label = quien)
      f <- output$feed$html %||% ""
      expect_true(grepl("pan-item--urgente", f, fixed = TRUE), label = quien)
      expect_true(grepl(paste0(tr("panorama.clase.urgente"), " ·"), f, fixed = TRUE) ||
                    grepl(paste0(tr("panorama.clase.urgente")), f, fixed = TRUE), label = quien)
      ci <- output$cinta$html %||% ""
      expect_true(grepl(paste0('pan-cinta-badge--fuerte">', tr("panorama.clase.urgente")), ci, fixed = TRUE), label = quien)
      expect_identical(regmatches(ci, regexpr("pan-cinta-badge[^>]*>[^<]*", ci)),
                       paste0('pan-cinta-badge pan-cinta-badge--fuerte">', tr("panorama.clase.urgente")), label = quien)
      n_urg <- lengths(regmatches(ci, gregexpr(paste0('pan-cinta-badge--fuerte">', tr("panorama.clase.urgente")), ci, fixed = TRUE)))
      expect_identical(lengths(regmatches(ci, gregexpr("Corte de luz", ci, fixed = TRUE))), n_urg, label = quien)  # only as the Urgente, never again as the comunicado (the cinta repeats itself to loop)
      expect_true(grepl("pan-clima--nublado", output$clima$html %||% "", fixed = TRUE), label = quien)
    }))
  }
})

# ── V ─────────────────────────────────────────────────────────────────────────
test_that("V: el título de una publicación abre su detalle con el texto completo, aunque no tenga adjuntos", {
  s3_memoria_reset()
  largo <- paste(rep("Texto largo de un comunicado que no cabe en una línea.", 6), collapse = " ")
  pid0 <- q(avisos_agregar(A, list(tipo = "publicado", clase = "comunicado", titulo = "Sin adjuntos", cuerpo = largo,
                                 niveles = NIV), por = "autora"))
  q(avisos_agregar(A, list(tipo = "automatico", titulo = "Aviso del sistema", niveles = NIV), por = "sistema"))
  q(testServer(panoramaServer, args = list(shared = compartido(usuario("beto", extra = NULL))), {
    session$flushReact()
    f <- output$feed$html %||% ""
    li <- regmatches(f, regexpr("(?s)<li[^>]*>(?:(?!</li>).)*Sin adjuntos(?:(?!</li>).)*</li>", f, perl = TRUE))
    expect_true(grepl('pan-item-titulo pan-enlace" onclick="[^"]*pub_abrir', li))   # the title opens it
    expect_true(grepl("pan-pub-vermas", li, fixed = TRUE))                    # and its discreet "Ver más"
    sis <- regmatches(f, regexpr("(?s)<li[^>]*>(?:(?!</li>).)*Aviso del sistema(?:(?!</li>).)*</li>", f, perl = TRUE))
    expect_false(grepl("pub_abrir", sis, fixed = TRUE))                       # a system aviso: no detail
    session$setInputs(pub_abrir = pid0); session$flushReact()
    expect_identical(pub_abierta(), pid0)
  }))
  h <- as.character(pub_panel(list(titulo = "Sin adjuntos", cuerpo = largo, tipo = "publicado", clase = "comunicado",
                                   severidad = "info"), NULL, function(x) x, shiny::NS("pan")))
  expect_true(grepl(largo, h, fixed = TRUE))
  expect_false(grepl(tr("panorama.pub.detalle.adjuntos"), h, fixed = TRUE))   # nothing to list: no empty section
  he <- as.character(pub_panel(list(titulo = "T", cuerpo = "x", tipo = "publicado", clase = "comunicado",
                                    severidad = "urgente"), "error", function(x) x, shiny::NS("pan")))
  expect_true(grepl(tr("comun.adjuntos.error_leer_lista"), he, fixed = TRUE))  # a failed read says so; the text still opens
  expect_true(grepl("pan-tono-urgente", he, fixed = TRUE))
})

test_that("U: la vista previa de Publicar muestra el Urgente en cobre, como lo verá Panorama", {
  s3_memoria_reset()
  q(testServer(panoramaPublicarServer, args = list(shared = compartido(usuario("autora"))), {
    session$flushReact()
    session$setInputs(tipo = "urgente", titulo = "Corte de luz", mensaje = "Hoy"); session$flushReact()
    v <- output$vista$html %||% ""
    expect_true(grepl("pan-tono-urgente", v, fixed = TRUE))
    expect_false(grepl("pan-tono-ambar", v, fixed = TRUE))
  }))
})

test_that("V: si la lista de adjuntos no se pudo leer, el detalle abre igual con el texto y lo dice", {
  s3_memoria_reset()
  pid1 <- q(avisos_agregar(A, list(tipo = "publicado", clase = "comunicado", titulo = "Lectura fallida", cuerpo = "Texto completo",
                                   niveles = NIV), por = "autora"))
  leer_orig <- panorama_pub_docs_leer
  assign("panorama_pub_docs_leer", function(client_id) list(ok = FALSE, error = "simulado"), envir = globalenv())
  on.exit(assign("panorama_pub_docs_leer", leer_orig, envir = globalenv()), add = TRUE)
  modal <- NULL
  testthat::local_mocked_bindings(showModal = function(ui, ...) modal <<- as.character(ui), .package = "shiny")
  q(testServer(panoramaServer, args = list(shared = compartido(usuario("beto", extra = NULL))), {
    session$flushReact()
    session$setInputs(pub_abrir = pid1); session$flushReact()
    expect_identical(pub_abierta(), pid1)
  }))
  expect_true(grepl("Texto completo", modal, fixed = TRUE))
  expect_true(grepl(tr("comun.adjuntos.error_leer_lista"), modal, fixed = TRUE))
})
