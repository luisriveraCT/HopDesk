# =============================================================================
# tests/test_aviso_sesion_cerrada.R
# A session closed by T133 (password changed after its login) lands on the
# sign-in page with a notice that says why. shinymanager's logout clears the
# URL and reloads, so app.R leaves the reason in the tab's sessionStorage
# (hd_login_motivo) right before the logout, and www/login_guardia.js shows
# it once above the form.
#   A  the page (node, tests/helpers/motivo_login_dom.js): with the reason, one
#      notice above the form, with its text and role, and the key removed;
#      without it or with an unknown value, nothing (an unknown one is removed
#      too); a form that arrives late still gets it
#   B  app.R: the password branch of the T133 check writes the reason before
#      the logout, in the same script; T189's branch (revoked token) does not
#   C  the text exists in es and en
# Run from project root:  Rscript tests/test_aviso_sesion_cerrada.R
# =============================================================================
cat("=== test_aviso_sesion_cerrada ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
GUARDIA <- Sys.getenv("MOTIVO_GUARDIA", "www/login_guardia.js")

# ── A. The page (node) ────────────────────────────────────────────────────────
nodo <- Sys.which("node")
pagina <- function(motivo, cuando = "ahora") {
  out <- system2(nodo, c("tests/helpers/motivo_login_dom.js", GUARDIA, motivo, cuando), stdout = TRUE, stderr = TRUE)
  jsonlite::fromJSON(paste(out, collapse = ""))
}
if (nzchar(nodo)) {
  r <- pagina("contrasena")
  ok("A1 con el motivo: un aviso, arriba del formulario",
     identical(r$avisos, 1L) && isTRUE(r$primero))
  ok("A2 el aviso lleva el texto del diccionario y role=status",
     identical(r$texto, "Tu contraseña cambió, así que cerramos esta sesión.") && identical(r$rol, "status"))
  ok("A3 la clave se borra: al recargar otra vez ya no sale", isFALSE(r$queda))
  r <- pagina("-")
  ok("A4 sin motivo: ningún aviso", identical(r$avisos, 0L))
  r <- pagina("otro")
  ok("A5 un motivo desconocido: ningún aviso, y se borra", identical(r$avisos, 0L) && isFALSE(r$queda))
  r <- pagina("contrasena", "tarde")
  ok("A6 el formulario llega 300 ms después: el aviso sale igual, una vez",
     identical(r$avisos, 1L) && isTRUE(r$primero))
} else cat(" SKIP: node no está instalado\n")

# ── B. app.R ──────────────────────────────────────────────────────────────────
app <- readLines("app.R", warn = FALSE, encoding = "UTF-8")
ini <- grep("T133: sessions opened before the account's last password change", app, fixed = TRUE)
fin <- grep("First-login password change gate", app, fixed = TRUE)
bloque <- if (length(ini) == 1L && length(fin) == 1L && fin > ini) app[ini:fin] else character()
runjs <- grep("shinymanager_logout", bloque, value = TRUE)
ok("B0 el bloque de la T133 tiene sus dos salidas", length(runjs) == 2L)
i_rev <- grep("Session closed: token revoked", bloque, fixed = TRUE)
i_pwd <- grep("Session closed: password changed", bloque, fixed = TRUE)
salida <- function(desde) { j <- grep("shinymanager_logout", bloque); j <- j[j > desde]; if (length(j)) bloque[j[1]] else "" }
s_pwd <- salida(i_pwd); s_rev <- salida(i_rev)
ok("B1 la rama de contraseña guarda el motivo antes del logout, en el mismo script",
   length(i_pwd) == 1L &&
     grepl("sessionStorage.setItem('hd_login_motivo', 'contrasena')", s_pwd, fixed = TRUE) &&
     regexpr("hd_login_motivo", s_pwd, fixed = TRUE) < regexpr("shinymanager_logout", s_pwd, fixed = TRUE))
ok("B2 la rama de la T189 (token revocado) no guarda motivo",
   length(i_rev) == 1L && nzchar(s_rev) && !grepl("hd_login_motivo", s_rev, fixed = TRUE))
ok("B3 el login carga la versión nueva de login_guardia.js",
   any(grepl("login_guardia.js?v=3", app, fixed = TRUE)))

# ── C. The text, in both languages ────────────────────────────────────────────
k <- "cuentas.entrar.sesion_cerrada_contrasena"
es <- jsonlite::fromJSON("www/i18n/es.json"); en <- jsonlite::fromJSON("www/i18n/en.json")
ok("C1 el texto existe en es y en, y son distintos",
   nzchar(es[[k]] %||% "") && nzchar(en[[k]] %||% "") && !identical(es[[k]], en[[k]]))
ok("C2 el texto no trae marcadores sin llenar", !grepl("\\{", es[[k]]) && !grepl("\\{", en[[k]]))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
