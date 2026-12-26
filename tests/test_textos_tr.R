# tests/test_textos_tr.R
# Texts that were written by hand now come from the dictionary (tr()):
#   - Usuarios › Config. de Tiers: the help line, «Tier», «Haz clic en
#     «Editar configuración»…», «Guardar» and the drawing error;
#   - Reporte: the «HTML» and «PDF» buttons;
#   - Empresas: the «RFC» label of the new and the edit forms.
# 1. None of those literals is left in its file.
# 2. Each key exists in es.json and en.json, and in Spanish it says what the
#    screen said before (nothing changes for a Spanish user).
# Run from the repo root:  Rscript tests/test_textos_tr.R
n_ok <- 0L; n_fail <- 0L
ok <- function(msg, cond) {
  if (isTRUE(cond)) { n_ok <<- n_ok + 1L; cat(" PASS:", msg, "\n") }
  else              { n_fail <<- n_fail + 1L; cat(" FAIL:", msg, "\n") }
}
leer <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
es <- jsonlite::fromJSON("www/i18n/es.json"); en <- jsonlite::fromJSON("www/i18n/en.json")

cat("== 1. No literal left ==\n")
LITERALES <- list(
  "R/tiers_module.R"   = c("Aquí defines los permisos que cada tier tiene", '"por defecto"',
                           "Haz clic en «Editar configuración»", '" Guardar"',
                           "Error al renderizar la configuración de tiers", "Intenta recargar la página"),
  "R/reporte_module.R" = c('" HTML"', '" PDF"'),
  "R/empresas_module.R" = c('textInput(ns("new_rfc"), "RFC"', 'textInput(ns("edit_rfc"), "RFC"'))
for (f in names(LITERALES)) {
  src <- leer(f)
  for (t in LITERALES[[f]]) ok(sprintf("1 %s: no «%s»", f, t), !grepl(t, src, fixed = TRUE))
}
ok("1 tiers_module.R: «Tier» on the config card comes from niveles.usuarios.nivel",
   grepl('tr("niveles.usuarios.nivel")', leer("R/tiers_module.R"), fixed = TRUE))

cat("== 2. The keys, in both languages; Spanish as before ==\n")
ANTES <- c(
  "niveles.config.ayuda.inicio"        = "Aquí defines los permisos que cada tier tiene",
  "niveles.config.ayuda.por_defecto"   = "por defecto",
  "niveles.config.ayuda.fin"           = ". Los overrides individuales por usuario se aplican encima.",
  "niveles.config.ayuda_bloqueada"     = "Haz clic en «{boton}» para habilitar cambios.",
  "niveles.config.error_dibujar"       = "Error al renderizar la configuración de tiers:",
  "niveles.config.error_dibujar_ayuda" = "Intenta recargar la página. Si persiste, puede haber un problema con tiers_config.rds en S3.",
  "tablas.reporte.formato.html"        = "HTML",
  "tablas.reporte.formato.pdf"         = "PDF",
  "niveles.config.editar"              = "Editar configuración",
  "niveles.usuarios.nivel"             = "Tier",
  "comun.guardar"                      = "Guardar",
  "tablas.empresas.rfc"                = "RFC")
for (k in names(ANTES)) {
  ok(sprintf("2 %s: Spanish says «%s»", k, ANTES[[k]]), identical(es[[k]], ANTES[[k]]))
  ok(sprintf("2 %s: has an English text", k), is.character(en[[k]]) && nzchar(en[[k]]))
}

cat(sprintf("\n=== results: %d passed, %d failed ===\n", n_ok, n_fail))
if (n_fail > 0L) quit(status = 1L)
