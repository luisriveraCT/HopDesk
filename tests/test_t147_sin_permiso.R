# =============================================================================
# tests/test_t147_sin_permiso.R
# T147: the server's lock on Proveedores, input by input. The catalog's alias
# and CLABE are where the PPL sends money; hiding the buttons is not the
# lock. The real proveedoresServer (testServer, tests/helpers/
# proveedores_testserver.R), every input that writes:
#   A  without can_manage_proveedores from the start: nothing opens, no
#      Excel is read (its review shows the file's accounts), nothing is
#      saved, and each one is refused as "sin_permiso";
#   B  the permission lost between the first step and the confirmation (ver
#      como, a jump): the confirmation saves nothing;
#   C  with the permission, the same sequences DO save (the test is not
#      passing on empty).
#
# Run from project root:  Rscript tests/test_t147_sin_permiso.R
# =============================================================================
cat("=== test_t147_sin_permiso ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/proveedores_testserver.R")

# The permission, switchable mid-run; puede_o_avisa() logs the refusal as
# the app's does ("sin_permiso <permiso>").
PERMISO <- new.env(); PERMISO$si <- TRUE
RECHAZOS <- character()
assign("puede", function(usuario, permiso, ...) isTRUE(PERMISO$si), envir = globalenv())
assign("puede_o_avisa", function(shared, permiso, session = NULL) {
  if (isTRUE(PERMISO$si)) return(TRUE)
  RECHAZOS <<- c(RECHAZOS, permiso)
  FALSE
}, envir = globalenv())
MODALES <- 0L
assign("showModal", function(ui, ...) { MODALES <<- MODALES + 1L; invisible(NULL) }, envir = globalenv())
assign("removeModal", function(...) invisible(NULL), envir = globalenv())
assign("showNotification", function(...) invisible(NULL), envir = globalenv())

clabe <- function(d17) {
  d <- as.integer(strsplit(d17, "")[[1]])
  paste0(d17, (10L - sum((d * rep(c(3L, 7L, 1L), 6L)[1:17]) %% 10L) %% 10L) %% 10L)
}
a1 <- prov_fila("p-1", "ACEROS SA", clabe("01218000111111111"), alias = "ACEROS")
a2 <- prov_fila("p-2", "FLETES SA", clabe("07218000222222222"), banco = "072", alias = "FLETES")
i1 <- prov_fila("p-9", "VIEJO SA", clabe("01418000333333333"), banco = "014", activo = FALSE, alias = "VIEJO")
EXCEL <- "tests/fixtures/proveedores_excel/01_reemplazo.xlsx"

.nonce <- 0L
accion <- function(session, tabla, que, ids) {
  .nonce <<- .nonce + 1L
  do.call(session$setInputs, setNames(list(list(accion = que, ids = as.list(ids), nonce = .nonce)), paste0(tabla, "-accion")))
}
# Runs `pasos(session)`; `permiso`: at the start; `quitar`: the steps after
# which the permission goes. Returns what was saved, the refusals, the modals.
correr <- function(pasos, permiso = TRUE) {
  rm(list = ls(.prov_guardado), envir = .prov_guardado)
  PERMISO$si <- permiso; RECHAZOS <<- character(); MODALES <<- 0L
  shared <- list(proveedores_db = reactiveVal(rbind(a1, a2)), proveedores_inactivos_db = reactiveVal(i1),
                 company_map = reactive(c(NTS = "Networks Trucking")), effective_client_id = function() "prueba",
                 home_client_id = function() "prueba", current_user = function() "prueba", usuario = function() "prueba",
                 parte_alias_map_db = reactiveVal(NULL))
  subido <- FALSE
  suppressWarnings(suppressMessages(shiny::testServer(proveedoresServer, args = list(shared = shared), {
    session$flushReact()
    pasos(session)
    subido <<- !is.null(upload_data_rv())
  })))
  list(guardado = ls(.prov_guardado), rechazos = RECHAZOS, modales = MODALES, subido = subido)
}
sin <- function(session) { PERMISO$si <- FALSE; session$flushReact() }
nuevo <- function(session) {
  session$setInputs(cat_new = 1)
  session$setInputs(prov_nombre = "NUEVO SA", prov_alias = "NUEVO", prov_rfc = "", prov_tipo_cuenta = "clabe",
                    prov_no_cuenta = clabe("00218000444444444"), prov_banco = "", prov_moneda = "MXN", prov_correo = "",
                    prov_tipo_relacion = "", prov_empresas = "NTS", prov_activo_hasta_sel = "indefinido")
}
subir <- function(session) {
  session$setInputs(excel_tipo = "activos", excel_empresa = "TODOS")
  session$setInputs(excel_file = data.frame(name = basename(EXCEL), size = file.size(EXCEL), type = "",
                                            datapath = normalizePath(EXCEL), stringsAsFactors = FALSE))
}

# Each write: its first step (s1) and its confirmation (s2, NULL when the
# first step already writes).
ESCRITURAS <- list(
  "＋ Nuevo proveedor → Guardar" = list(s1 = nuevo, s2 = function(s) s$setInputs(prov_modal_save = 1)),
  "✎ Editar → Guardar" = list(s1 = function(s) { accion(s, "catalogo", "editar", "p-1")
                                                  s$setInputs(prov_nombre = "ACEROS SA", prov_alias = "ACEROS", prov_tipo_cuenta = "clabe",
                                                              prov_no_cuenta = a1$no_cuenta, prov_moneda = "MXN") },
                             s2 = function(s) s$setInputs(prov_modal_save = 1)),
  "🚫 Inactivar → Confirmar" = list(s1 = function(s) accion(s, "catalogo", "inactivar", "p-1"),
                                     s2 = function(s) s$setInputs(prov_confirm_inactivar = 1)),
  "Inactivar selección → Confirmar" = list(s1 = function(s) accion(s, "catalogo", "inactivar_sel", c("p-1", "p-2")),
                                            s2 = function(s) s$setInputs(bulk_inactivar_confirm = 1)),
  "✕ Eliminar (activo)" = list(s1 = function(s) accion(s, "catalogo", "eliminar", "p-2"), s2 = NULL),
  "🔄 Reactivar → Confirmar" = list(s1 = function(s) accion(s, "inactivos", "reactivar", "p-9"),
                                     s2 = function(s) s$setInputs(prov_reactivar_hasta = "indefinido", prov_confirm_reactivar = 1)),
  "✕ Eliminar (inactivo)" = list(s1 = function(s) accion(s, "inactivos", "eliminar", "p-9"), s2 = NULL),
  "Importar Excel → Importar" = list(s1 = subir, s2 = function(s) { s$setInputs(conf_reemplazar_todos = 1); s$setInputs(confirmar_upload = 1) })
)

for (n in names(ESCRITURAS)) {
  e <- ESCRITURAS[[n]]
  todo <- function(s) { e$s1(s); if (!is.null(e$s2)) e$s2(s) }
  con <- correr(todo, permiso = TRUE)
  ok(sprintf("C %s: with the permission it saves (%s)", n, paste(con$guardado, collapse = ",")), length(con$guardado) > 0L)
  a <- correr(todo, permiso = FALSE)
  ok(sprintf("A %s: without it nothing opens, no file is read, nothing is saved, refused as sin_permiso", n),
     !length(a$guardado) && a$modales == 0L && !a$subido && length(a$rechazos) >= 1L &&
       all(a$rechazos == "can_manage_proveedores"))
  if (!is.null(e$s2)) {
    b <- correr(function(s) { e$s1(s); sin(s); e$s2(s) }, permiso = TRUE)
    ok(sprintf("B %s: the permission lost before confirming, the confirmation saves nothing", n),
       !length(b$guardado) && length(b$rechazos) >= 1L)
  }
}

cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
quit(status = if (.fail) 1L else 0L)
