# =============================================================================
# tests/test_correos_alta.R
# Luis 2026-12-21: celebratory mails to the CLIENT and to the STAFF when a new
# client is proposed and when it is approved.
#   1  email_cliente_alta_html(): both kinds, the client's name, the theme
#      painter takes it (no error), escaping of the name
#   2  avisar_cliente_alta(): one mail to the contact and one log line; no
#      valid contact: nothing sent, the line says so; a failed send: FALSE;
#      never throws
#   3  the staff mails keep working with the new words (the painter)
#   4  guardian: no mail text that goes into the HTML carries a character
#      above U+FFFF (an emoji broke the painter: «rol desconocido»); subjects
#      may (plain text)
# Counter-test: on bc56afdf email_cliente_alta_html() does not exist.
# Run from project root:  Rscript --vanilla tests/test_correos_alta.R
# =============================================================================
cat("=== test_correos_alta ===\n\n")
source("tests/helpers/s3_memoria.R")
suppressPackageStartupMessages(library(shiny))
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
source("tests/helpers/server_usuarios_archivos.R")
cargar_server_usuarios()
Sys.setenv(HOPDESK_APP_URL = "https://hopdesk.ejemplo.test/app/")
logs <- list(); correos <- list(); ENVIA <- TRUE
log_action <- function(...) { logs[[length(logs) + 1L]] <<- list(...); invisible(NULL) }
send_email <- function(to, subject, html, queue_on_fail = TRUE) {
  if (identical(ENVIA, "error")) stop("smtp caído")
  correos[[length(correos) + 1L]] <<- list(to = to, subject = subject, html = html); ENVIA }
limpiar <- function() { logs <<- list(); correos <<- list() }

cat("== 1. the template ==\n")
h1 <- email_cliente_alta_html("solicitud", "Grupo <Uno>")
h2 <- email_cliente_alta_html("aprobado", "Grupo Dos")
quita <- function(x) gsub("<[^>]+>|\\*\\*", "", x)
ok("1.1 both kinds paint (theme roles resolved), with their words and the client's name",
   is.character(h1) && is.character(h2) && !grepl("{{", h1, fixed = TRUE) && !grepl("{{", h2, fixed = TRUE) &&
     grepl(quita(tr("niveles.correo.cliente_alta.aprobado.cierre")), h2, fixed = TRUE) && grepl("Grupo Dos", h2, fixed = TRUE))
ok("1.2 the client's name is escaped", grepl("Grupo &lt;Uno&gt;", h1, fixed = TRUE) && !grepl("<Uno>", h1, fixed = TRUE))
ok("1.3 an unknown kind is refused", inherits(tryCatch(email_cliente_alta_html("otro", "X"), error = function(e) e), "error"))

cat("== 2. avisar_cliente_alta ==\n")
limpiar()
r <- avisar_cliente_alta("aprobado", "Grupo Dos", "grupo-dos", " Contacto@Grupo.MX ", quien = "luis", casa = "hd-admin")
ok("2.1 one mail to the contact (normalised), its celebratory subject, one log line enviado",
   isTRUE(r) && length(correos) == 1L && identical(correos[[1]]$to, "contacto@grupo.mx") &&
     identical(correos[[1]]$subject, tr("niveles.correo.cliente_alta.aprobado.asunto", cliente = "Grupo Dos")) &&
     length(logs) == 1L && identical(logs[[1]]$action, "aviso_cliente_correo") &&
     isTRUE(logs[[1]]$metadata$enviado) && identical(logs[[1]]$client_id, "hd-admin"))
limpiar()
r <- avisar_cliente_alta("solicitud", "Grupo Tres", "grupo-tres", "", quien = "luis")
r2 <- avisar_cliente_alta("solicitud", "Grupo Tres", "grupo-tres", NA, quien = "luis")
ok("2.2 no valid contact: nothing sent, FALSE, the line says con_correo FALSE",
   identical(r, FALSE) && identical(r2, FALSE) && !length(correos) && length(logs) == 2L &&
     identical(logs[[1]]$metadata$con_correo, FALSE))
limpiar(); ENVIA <- FALSE
r <- avisar_cliente_alta("solicitud", "G", "g", "a@b.mx")
ENVIA <- "error"
r2 <- tryCatch(avisar_cliente_alta("solicitud", "G", "g", "a@b.mx"), error = function(e) "lanzó")
ENVIA <- TRUE
ok("2.3 a failed or broken send: FALSE, never throws, logged as not sent",
   identical(r, FALSE) && identical(r2, FALSE) && identical(logs[[1]]$metadata$enviado, FALSE))

cat("== 3. the staff mails ==\n")
hs <- tryCatch(email_staff_alta_html("solicitud", list(cliente = "X")), error = function(e) conditionMessage(e))
ha <- tryCatch(email_staff_alta_html("aprobado", list(cliente = "X")), error = function(e) conditionMessage(e))
# [CAMBIA ICONOS] the celebration is the mail's star icon (&#9733; in a gold
# circle), no longer the party emoji (Luis, 2026-12-21: no emojis).
ok("3.1 both staff mails paint with the celebratory words and the star icon",
   !grepl("rol desconocido", paste(hs, ha)) && grepl("&#9733;", hs, fixed = TRUE) && grepl("&#9733;", ha, fixed = TRUE) &&
     !grepl("&#127881;", paste(hs, ha), fixed = TRUE))

cat("== 4. guardian: no character above U+FFFF in mail HTML texts ==\n")
for (lang in c("es", "en")) {
  d <- jsonlite::fromJSON(sprintf("www/i18n/%s.json", lang))
  k <- grep("^niveles\\.correo\\.", names(d), value = TRUE)
  k <- k[!grepl("\\.asunto$", k)]
  malas <- k[vapply(d[k], function(v) any(utf8ToInt(enc2utf8(v)) > 0xFFFF), logical(1))]
  ok(sprintf("4 %s: none (an emoji in the HTML breaks the painter; use &#NNNNNN;)%s", lang,
             if (length(malas)) paste0(": ", paste(malas, collapse = ", ")) else ""), !length(malas))
}

cat(sprintf("\n=== %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0) quit(status = 1)
