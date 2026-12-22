# =============================================================================
# tests/test_pub_imagenes.R
# Panorama › Publicar con imágenes y tablas (Luis 2026-12-22): a publication's
# documents in the attachments layer (T106), entity "publicacion".
#   A  adj_publicacion_id(): the aviso's id, or a solicitud's group uuid
#   B  the registry: it exists only for a real publication of this client;
#      XML/Word refused; its limits
#   C  Panorama's data: one read; only the documents of the visible
#      publications, live ones; a failed read is never "none"
#   D  the image URLs: unguessable, one per document, and at every request
#      the client and the visibility checked again (404 otherwise)
#   E  the screens: Destacado (first image, "Ver adjuntos"), the feed's clip,
#      the detail panel; no emoji
#   S  the servers (testServer): Publicar saves a pasted table after the aviso;
#      Panorama opens the detail only for a publication the session sees
# In-memory S3 (tests/helpers/s3_memoria.R); invented data only.
# Run from project root:  Rscript tests/test_pub_imagenes.R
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
if (!exists(".reqm_pegada", mode = "function")) {   # Requisiciones' pasted-table columns (front E), as the app has them
  ex <- parse("R/requisiciones_module.R", encoding = "UTF-8")
  for (e in ex) if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(as.character(e[[2]]), ".reqm_pegada")) eval(e, globalenv())
}
assign(".i18n_dir", file.path(getwd(), "www", "i18n"), envir = globalenv())
s3_memoria_reinstalar()
q <- function(expr) invisible(suppressWarnings(suppressMessages(expr)))

A <- "cliente_a"; B <- "cliente_b"
NIV <- niveles_cliente()
usuario <- function(tier, user = "prueba", extra = NULL) {
  p <- permisos_resueltos(tier); if (length(extra)) p[names(extra)] <- extra
  list(user = user, tier = tier, permisos = p)
}
png <- local({ f <- tempfile(fileext = ".png"); magick::image_write(magick::image_blank(30, 20, "navy"), f, format = "png")
               readBin(f, "raw", file.info(f)$size) })
archivo <- function(bytes, ext) { f <- tempfile(fileext = paste0(".", ext)); writeBin(bytes, f); f }
prep <- function(bytes, ext, nombre = paste0("ficticio.", ext)) q(adjdoc_preparar(archivo(bytes, ext), nombre, "archivo"))
txt <- function(s) charToRaw(enc2utf8(s))
pdf <- txt("%PDF-1.4\n1 0 obj << /Type /Catalog >> endobj\ntrailer << >>\n%%EOF\n")
publicar <- function(cid, titulo, niveles = NIV, clase = "comunicado")
  q(avisos_agregar(cid, list(tipo = "publicado", clase = clase, titulo = titulo, cuerpo = "Texto ficticio",
                             niveles = niveles), por = "autora"))

# ── A ─────────────────────────────────────────────────────────────────────────
test_that("A: el id de una publicación es el del aviso, o el grupo de la solicitud", {
  u1 <- "11111111-2222-3333-4444-555555555555"; u2 <- "aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee"
  expect_identical(adj_publicacion_id(u1, NA), u1)
  expect_identical(adj_publicacion_id(u1, paste0("sol:", u2, "|beto")), u2)   # a recipient's row
  expect_identical(adj_publicacion_id(u1, paste0("sol:", u2)), u2)
  expect_identical(adj_publicacion_id(c(u1, u1), c(NA, paste0("sol:", u2, "|caro"))), c(u1, u2))
  expect_true(is.na(adj_publicacion_id("obs:algo", NA)))                       # not an aviso id
  expect_true(is.na(adj_publicacion_id("../../x", NA)))                        # never a path
  expect_identical(adj_publicacion_id(u1, "nota|2026-12"), u1)                 # another clave: the aviso's id
})

# ── B ─────────────────────────────────────────────────────────────────────────
s3_memoria_reset()
P1 <- publicar(A, "Anuncio con imagen")
P_B <- publicar(B, "Del otro cliente")
test_that("B: solo una publicación real de este cliente lleva documentos", {
  expect_true(.adj_publicacion_existe(A, P1))
  expect_false(.adj_publicacion_existe(A, P_B))                                # another client's
  expect_false(.adj_publicacion_existe("cliente_vacio", P1))                   # no avisos yet
  d <- q(documento_adjuntar(A, "publicacion", P1, prep(png, "png"), "otro", "autora"))
  fila <- documentos_de(A, "publicacion", P1)
  expect_equal(nrow(fila), 1L)
  expect_true(startsWith(fila$llave, paste0(A, "/adjuntos/publicacion/", P1, "/")))
  expect_error(q(documento_adjuntar(A, "publicacion", P_B, prep(png, "png"), "otro", "autora")),
               class = "adjdoc_error")                                        # not this client's
  expect_equal(nrow(documentos_de(B, "publicacion", P_B)), 0L)
})

test_that("B: XML y Word no van en una publicación; tope de archivos y tablas", {
  P2 <- publicar(A, "Topes")
  xml <- prep(txt('<?xml version="1.0"?><x>hola</x>'), "xml")
  expect_error(q(documento_adjuntar(A, "publicacion", P2, xml, "otro", "autora")), class = "adjdoc_error")
  e <- adj_entidad("publicacion")
  expect_true(all(c("xml", "docx") %in% e$rechaza_ext))
  for (i in seq_len(e$max_vivos)) q(documento_adjuntar(A, "publicacion", P2, prep(pdf, "pdf"), "otro", "autora"))
  expect_error(q(documento_adjuntar(A, "publicacion", P2, prep(pdf, "pdf"), "otro", "autora")), class = "adjdoc_error")
  tabla <- tabla_pegada_preparar("Concepto\tMonto\nRenta\t100")
  for (i in seq_len(e$max_tablas)) q(documento_tabla_agregar(A, "publicacion", P2, tabla, "T", TRUE, "otro", "autora"))
  expect_error(q(documento_tabla_agregar(A, "publicacion", P2, tabla, "T", TRUE, "otro", "autora")), class = "adjdoc_error")
})

# ── C ─────────────────────────────────────────────────────────────────────────
test_that("C: solo los documentos vivos de las publicaciones visibles; una lectura fallida no es 'ninguno'", {
  s3_memoria_reset()
  p1 <- publicar(A, "Visible"); p2 <- publicar(A, "Solo staff", niveles = setdiff(niveles_todos(), NIV)[1])
  d1 <- q(documento_adjuntar(A, "publicacion", p1, prep(png, "png"), "otro", "autora"))
  d2 <- q(documento_adjuntar(A, "publicacion", p1, prep(pdf, "pdf"), "otro", "autora"))
  d3 <- q(documento_adjuntar(A, "publicacion", p2, prep(png, "png"), "otro", "autora"))
  q(documento_papelera(A, d2, "autora"))
  vis <- avisos_visibles(A, usuario(NIV[length(NIV)]))
  expect_true(panorama_pub_hay(vis))
  r <- panorama_pub_docs_leer(A)
  expect_true(r$ok)
  docs <- panorama_pub_docs(r$tabla, vis)
  expect_identical(docs$id, d1)                                    # not the trashed one, not the hidden aviso's
  expect_true(all(panorama_pub_es_imagen(docs)))
  expect_false(panorama_pub_hay(vis[0, ]))
  ajena <- r$tabla[r$tabla$id == d1, ]; ajena$id <- "doc-de-otra-entidad"; ajena$entidad <- "pasivo"
  expect_identical(panorama_pub_docs(dplyr::bind_rows(r$tabla, ajena), vis)$id, d1)   # same id, another entity: not shown
  expect_true(panorama_pub_docs_leer("sin_archivo")$ok)            # no file yet: ok, no rows
  expect_equal(nrow(panorama_pub_docs_leer("sin_archivo")$tabla), 0L)
  llave <- paste0(A, "/", ADJDOC_KEY)
  assign(".mem_falla", c(.mem_falla, llave), envir = globalenv())
  f <- panorama_pub_docs_leer(A)
  expect_false(f$ok); expect_true(nzchar(f$error))
  assign(".mem_falla", setdiff(.mem_falla, llave), envir = globalenv())
})

# ── D ─────────────────────────────────────────────────────────────────────────
test_that("D: la URL de una imagen no se adivina, y el servidor revisa cliente y visibilidad en cada pedido", {
  reg <- new.env(); n_leidas <- 0L
  registrar <- function(nombre, datos, filtro) { assign(nombre, list(datos = datos, filtro = filtro), envir = reg)
                                                 paste0("session/tok/dataobj/", nombre) }
  cliente <- A; permitidos <- c("doc-aaaa-0001", "doc-aaaa-0002")
  leer <- function(cid, doc_id) { n_leidas <<- n_leidas + 1L
    if (doc_id == "doc-aaaa-0002") list(bytes = pdf, nombre = "x", ext = "png") else list(bytes = png, nombre = "x", ext = "png") }
  s <- panorama_pub_imagenes(registrar, function() cliente, function() permitidos, leer = leer)
  u1 <- s$url(A, "doc-aaaa-0001")
  expect_false(grepl("doc-aaaa-0001", u1, fixed = TRUE))                     # the id is never in the URL
  expect_true(nchar(sub(".*pubimg_", "", u1)) >= 32L)                        # 128 random bits
  expect_identical(s$url(A, "doc-aaaa-0001"), u1)                            # one URL per document and session
  expect_false(identical(s$url(A, "doc-aaaa-0002"), u1))
  pedir <- function(u) { o <- reg[[sub(".*dataobj/", "", u)]]; o$filtro(o$datos, list()) }
  r <- pedir(u1)
  expect_equal(r$status, 200L); expect_identical(r$content_type, "image/png"); expect_identical(r$content, png)
  pedir(u1); expect_equal(n_leidas, 1L)                                      # read once (a document never changes)
  expect_equal(pedir(s$url(A, "doc-aaaa-0002"))$status, 404L)                # not an image: never served
  cliente <- B
  expect_equal(pedir(u1)$status, 404L)                                       # the session moved to another client
  cliente <- A; permitidos <- "doc-aaaa-0002"
  expect_equal(pedir(u1)$status, 404L)                                       # no longer visible
  expect_equal(s$filtro(NULL, list())$status, 404L)
})

# ── E ─────────────────────────────────────────────────────────────────────────
s3_memoria_reset()
PE <- publicar(A, "Anuncio ficticio")
DE1 <- q(documento_adjuntar(A, "publicacion", PE, prep(png, "png", "foto ficticia.png"), "otro", "autora"))
DE2 <- q(documento_tabla_agregar(A, "publicacion", PE, tabla_pegada_preparar("Concepto\tMonto\nRenta\t100"), "Rentas", TRUE, "otro", "autora"))
test_that("E: Destacado con la primera imagen y 'Ver adjuntos'; el clip del feed; el detalle", {
  vis <- avisos_visibles(A, usuario(NIV[1]))
  a <- panorama_destacados(vis)[1, ]
  pd <- list(ok = TRUE, docs = panorama_pub_docs(panorama_pub_docs_leer(A)$tabla, vis), cid = A,
             url = function(id) paste0("session/tok/dataobj/pubimg_x", id))
  ns <- shiny::NS("pan")
  h <- as.character(.pan_pub_destacado(a, pd, ns))
  expect_true(grepl("<img", h, fixed = TRUE)); expect_true(grepl('loading="lazy"', h, fixed = TRUE))
  expect_true(grepl(tr("panorama.pub.ver_adjuntos", n = "2"), h, fixed = TRUE))
  expect_true(grepl("pan-pub_abrir", h, fixed = TRUE)); expect_true(grepl(PE, h, fixed = TRUE))
  expect_true(grepl("fa-paperclip", h, fixed = TRUE))
  hf <- as.character(.pan_pub_feed_boton(a, pd, ns))
  expect_true(grepl("pan-pub-clip", hf, fixed = TRUE)); expect_true(grepl("aria-label", hf, fixed = TRUE))
  expect_null(.pan_pub_destacado(a, list(ok = FALSE), ns))                   # a failed read adds nothing
  expect_null(.pan_pub_feed_boton(a, NULL, ns))
  otro <- a; otro$id <- "99999999-0000-0000-0000-000000000000"
  expect_null(.pan_pub_destacado(otro, pd, ns))                              # no documents: nothing
  hp <- as.character(pub_panel(a, pd$docs, pd$url, ns, autor_txt = "de autora"))
  expect_true(grepl("pan-pub-imagen-grande", hp, fixed = TRUE)); expect_true(grepl("Rentas", hp, fixed = TRUE))
  expect_true(grepl("pan-pub_doc", hp, fixed = TRUE)); expect_true(grepl("pan-pub_visor-panel", hp, fixed = TRUE))
  emoji <- "[\U0001F300-\U0001FAFF\U00002600-\U000027BF]"
  for (x in c(h, hf, hp)) expect_false(grepl(emoji, x, perl = TRUE))
})

# ── S ─────────────────────────────────────────────────────────────────────────
compartido <- function(u, cid) list(
  effective_client_id = function() cid, home_client_id = function() cid, usuario = function() u,
  current_user = function() u$user,
  current_user_info = function() list(user = u$user, tier = u$tier, is_staff = FALSE),
  tier_efectivo = function() u$tier, pagar_hoy_db = function() NULL,
  pasivos_provisions_db = function() NULL, sap_snapshot_info = function() list(),
  df_combined_AR = function() NULL, fx_fix = function() NULL)

test_that("S: Publicar guarda una tabla pegada después del aviso, bajo esa publicación", {
  s3_memoria_reset()
  u <- usuario(NIV[1], user = "autora", extra = list(can_publish_panorama = TRUE))
  log_action <- function(...) invisible(NULL)
  q(testServer(panoramaPublicarServer, args = list(shared = compartido(u, A)), {
    session$flushReact()
    session$setInputs(adj_pegado_texto = list(texto = "Concepto\tMonto\nRenta\t100", t = 1)); session$flushReact()
    expect_false(is.null(adj_pegado()))
    session$setInputs(adj_pegado_titulo = "Rentas de enero", adj_pegado_agregar = 1); session$flushReact()
    expect_equal(length(adj_pend()), 1L); expect_null(adj_pegado())
    expect_equal(nrow(leer_tabla_para_escribir(ADJDOC_KEY, A, .schema_adjuntos_documentos)), 0L)   # nothing written yet
    session$setInputs(titulo = "Con tabla", mensaje = "Ver la tabla", nivel = 1L, vence = Sys.Date() + 3, enlace = "")
    session$setInputs(publicar = 1); session$flushReact()
    av <- avisos_leer(A)
    expect_equal(nrow(av), 1L)
    docs <- documentos_de(A, "publicacion", av$id[1])
    expect_equal(nrow(docs), 1L); expect_identical(docs$clase, "tabla"); expect_identical(docs$titulo, "Rentas de enero")
    expect_equal(length(adj_pend()), 0L)
  }))
})

test_that("S: Panorama abre el detalle solo de una publicación que la sesión ve", {
  s3_memoria_reset()
  p_ok <- publicar(A, "Para todos")
  p_no <- publicar(A, "Solo staff", niveles = setdiff(niveles_todos(), NIV)[1])
  q(documento_tabla_agregar(A, "publicacion", p_ok, tabla_pegada_preparar("a\tb\n1\t2"), "T1", TRUE, "otro", "autora"))
  q(documento_tabla_agregar(A, "publicacion", p_no, tabla_pegada_preparar("a\tb\n1\t2"), "T2", TRUE, "otro", "autora"))
  p_2 <- publicar(A, "Otra para todos")
  d_2 <- q(documento_adjuntar(A, "publicacion", p_2, prep(pdf, "pdf", "otra.pdf"), "otro", "autora"))
  u <- usuario(NIV[length(NIV)])
  q(testServer(panoramaServer, args = list(shared = compartido(u, A)), {
    session$flushReact()
    expect_true(isTRUE(pub_datos()$ok)); expect_equal(nrow(pub_datos()$docs), 2L)
    expect_true(grepl("pan-pub-clip", output$feed$html %||% "", fixed = TRUE))
    session$setInputs(pub_abrir = p_no); session$flushReact()
    expect_null(pub_abierta())                                                   # not visible: refused
    session$setInputs(pub_abrir = p_ok); session$flushReact()
    expect_identical(pub_abierta(), p_ok)
    expect_identical(pub_vis()$actual()$tipo, "tabla")                           # no image: its table opens itself
    session$setInputs(pub_doc = d_2); session$flushReact()
    expect_identical(pub_vis()$actual()$tipo, "tabla")                           # another publication's document: not opened here
  }))
})
