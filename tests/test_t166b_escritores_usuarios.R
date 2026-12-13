# =============================================================================
# tests/test_t166b_escritores_usuarios.R
# T166b (tareas/T166b_paso0.md §4): the static guardian of who writes
# <cliente>/usuarios.rds. The shared sign-in is routed by the user-name index,
# and the rule that keeps the index in step lives in auth_save_usuarios().
# Every OTHER function that writes usuarios.rds bypasses it, so each one is
# listed here, frozen, with its reason.
#
# A function (or a script's top-level code) is a candidate when it mentions
# usuarios.rds (the literal, S3_KEYS$usuarios or S3_KEYS[["usuarios"]]) AND
# calls a writer (s3saveRDS, put_object, s3write_using, s3_write_as, .s3_write,
# .s3_write_with, modificar_tabla, modificar_tabla_completa, modificar_hd_admin,
# .s3_modificar). Comments do not count (the code is parsed). Each candidate
# must be in ESCRITORES_USUARIOS; that includes the false positives (a function
# that reads usuarios.rds and writes something else). A new candidate fails
# the test: add it to the list only after checking it adds, removes and
# renames no account, or route it through auth_save_usuarios(). An entry no
# longer found fails too, so the list only goes down.
# The counter-test: a seeded function that writes usuarios.rds directly is
# caught.
#
# Run from project root:  Rscript --vanilla tests/test_t166b_escritores_usuarios.R
# =============================================================================
cat("=== test_t166b_escritores_usuarios ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

ESCRITORES <- c("s3saveRDS", "put_object", "s3write_using", "s3_write_as", ".s3_write", ".s3_write_with",
                "modificar_tabla", "modificar_tabla_completa", "modificar_hd_admin", ".s3_modificar")
MENCIONA <- 'usuarios\\.rds|S3_KEYS\\$usuarios|S3_KEYS\\[\\["usuarios"\\]\\]'

# "<file>::<function>" (or "<file>::<top>" for a script's code outside
# functions) -> why it may write usuarios.rds outside auth_save_usuarios().
ESCRITORES_USUARIOS <- c(
  "R/auth.R::auth_save_usuarios" =
    "EL escritor: la regla del índice vive aquí (alta reservada, baja liberada, sin cambios de nombre).",
  "R/auth.R::.migrate_legacy_passwords" =
    "#8 del inventario: solo cambia password_hash de filas que ya están; misma tabla, mismos nombres.",
  "R/auth.R::auth_load_usuarios" =
    "#9 y #10: rellenos de account_code y client_id sobre la tabla fresca; mismos nombres.",
  "R/persistence.R::initialize_client_folder" =
    "#11: crea usuarios.rds vacío (If-None-Match) para un cliente nuevo; ningún nombre.",
  "scripts/add_bunny.R::<top>" =
    "#13: agrega bunny a hd-admin tras nombre_libre_para_hd_admin() y la registra en el índice justo después.",
  "scripts/recover_mouse.R::<top>" =
    "#14: revive mouse en hd-admin tras nombre_libre_para_hd_admin() y la registra en el índice justo después.",
  "R/global.R::.hopdesk_sync_dev_users_from_prod" =
    "Copia de prod a DEV al arrancar en local: los usuarios.rds de prod junto con su username_index.rds; solo al bucket de desarrollo.",
  "R/tiers_module.R::tiersServer" =
    "Falso positivo: nombra usuarios.rds como s3_key de un log_action y escribe tiers_config; sus cuentas van por auth_save_usuarios().",
  "scripts/t166_relleno_indice.R::<top>" =
    "Falso positivo: lee los usuarios.rds y escribe solo el índice (modificar_hd_admin); un escudo bloquea toda otra escritura."
)

# Every named function (outermost) and each file's top-level code.
.es_asignacion <- function(e) is.call(e) && length(e) == 3L &&
  (identical(e[[1]], as.name("<-")) || identical(e[[1]], as.name("=")) || identical(e[[1]], as.name("<<-")))
.es_funcion <- function(e) is.call(e) && identical(e[[1]], as.name("function"))
unidades <- function(path, exprs = parse(path, keep.source = FALSE)) {
  out <- list(); top <- list()
  visitar <- function(e) {
    if (.es_asignacion(e) && .es_funcion(e[[3]])) {
      out[[paste0(path, "::", paste(deparse(e[[2]]), collapse = ""))]] <<- e[[3]]
    } else if (is.call(e) && (identical(e[[1]], as.name("local")) || identical(e[[1]], as.name("{")) ||
                              identical(e[[1]], as.name("if")))) {
      for (i in seq_along(e)[-1]) if (!identical(e[[i]], quote(expr = ))) visitar(e[[i]])
    } else top[[length(top) + 1L]] <<- e
  }
  for (e in exprs) visitar(e)
  if (length(top)) out[[paste0(path, "::<top>")]] <- as.call(c(as.name("{"), top))
  out
}
llamadas <- function(e) {
  if (is.call(e)) {
    f <- e[[1]]
    nombre <- if (is.name(f)) as.character(f)
              else if (is.call(f) && length(f) == 3L && as.character(f[[1]]) %in% c("::", ":::")) as.character(f[[3]])
              else character()
    c(nombre, unlist(lapply(as.list(e), llamadas)))
  } else character()
}
es_candidato <- function(cuerpo)
  any(grepl(MENCIONA, deparse(cuerpo, width.cutoff = 500L))) && any(llamadas(cuerpo) %in% ESCRITORES)

archivos <- c("app.R", list.files("R", pattern = "\\.R$", full.names = TRUE),
              list.files("scripts", pattern = "\\.R$", full.names = TRUE, recursive = TRUE))
todas <- unlist(lapply(archivos, unidades), recursive = FALSE)
encontrados <- names(todas)[vapply(todas, es_candidato, logical(1))]

nuevos <- setdiff(encontrados, names(ESCRITORES_USUARIOS))
if (length(nuevos)) message("  nuevos: ", paste(nuevos, collapse = ", "))
ok("G1 cada función que escribe usuarios.rds está en la lista congelada, con su razón", !length(nuevos))
viejos <- setdiff(names(ESCRITORES_USUARIOS), encontrados)
if (length(viejos)) message("  ya no están: ", paste(viejos, collapse = ", "))
ok("G2 cada entrada de la lista sigue existiendo (la lista solo baja)", !length(viejos))
ok("G3 cada entrada tiene su razón", all(nzchar(ESCRITORES_USUARIOS)))

# ── Counter-tests ────────────────────────────────────────────────────────────
sembrada <- parse(text = c(
  'crear_cuenta_atajo <- function(df, cid) aws.s3::s3saveRDS(df, object = paste0(cid, "/usuarios.rds"), bucket = "b")',
  'otra_ruta <- function(df) { k <- S3_KEYS$usuarios; .s3_write(df, k, client_id = "x") }',
  'solo_lee <- function(cid) aws.s3::s3readRDS(paste0(cid, "/usuarios.rds"), bucket = "b")',
  '# usuarios.rds en un comentario no cuenta',
  'escribe_otra <- function(df) .s3_write(df, "empresas.rds", client_id = "x")'), keep.source = FALSE)
u <- unidades("sembrado.R", sembrada)
cand <- names(u)[vapply(u, es_candidato, logical(1))]
ok("G4 contraprueba: una función sembrada que escribe usuarios.rds directo (o por S3_KEYS$usuarios) se detecta",
   setequal(cand, c("sembrado.R::crear_cuenta_atajo", "sembrado.R::otra_ruta")))
ok("G5 ...y una que solo lee, o que escribe otra tabla, no", !any(c("sembrado.R::solo_lee", "sembrado.R::escribe_otra") %in% cand))
u2 <- unidades("guion.R", parse(text = c('x <- readRDS("a")', 'aws.s3::s3saveRDS(x, object = "hd-admin/usuarios.rds", bucket = "b")'),
                               keep.source = FALSE))
ok("G6 el código suelto de un script también cuenta", isTRUE(es_candidato(u2[["guion.R::<top>"]])))

cat(sprintf("\nT166b escritores de usuarios.rds: %d PASS / %d FAIL\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
