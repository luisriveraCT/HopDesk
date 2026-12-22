# =============================================================================
# tests/test_correo_marco.R
# El marco único de los correos de cuentas (Luis, 2026-12-21: CORREO_paso0).
# Todos los correos de R/email_service.R, en Clásico, Marca y Navidad, en
# español e inglés:
#   1  sin <img>, sin <svg>, sin <style>, sin {{rol}} sin pintar;
#   2  el marco: encabezado con la marca de texto (&#10022;), la etiqueta del
#      tipo de correo y un título en serif; el ancho de 600 px;
#   3  los estilos van en línea: ningún atributo class=;
#   4  en inglés no queda español fijo (las claves nuevas existen en los dos);
#   5  los avisos de capacidad llevan el medidor y las cifras, y conservan la
#      línea de la cuenta Dev incluida;
#   6  contrastes: cada par de texto y fondo del marco llega a 4.5:1 en los
#      tres temas;
#   7  el medidor no se rompe con un límite 0 ni con más usuarios que lugares.
#   Rscript --vanilla tests/test_correo_marco.R
# Contraprueba: en af22fa8e (antes del marco) fallan 2 y 5 (el aviso no trae
# marco ni medidor).
# =============================================================================
cat("=== test_correo_marco ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(a, b) if (is.null(a)) b else a
for (f in c("R/i18n.R", "R/tema_registro.R", "R/email_service.R")) sys.source(f, envir = globalenv())
app_public_url <- function(...) "https://app.example/"

TEMAS <- c("clasico", "marca", "navidad")
correos <- function(tema, idioma) list(
  invitacion  = email_invite_html("Ana", "Acme", "https://x/?invite=1", inviter_name = "Luis",
                                  nota = "invitacion.dev_incluida", tema = tema, idioma = idioma),
  bienvenida  = email_welcome_html("Ana", "ana", "Acme", "https://x/", tema = tema, idioma = idioma),
  contrasena  = email_password_reset_html("Ana", "https://x/?reset=1", tema = tema, idioma = idioma),
  aviso       = email_user_limit_warning_html("Acme", 9L, 10L, tema = tema, idioma = idioma),
  tope        = email_user_limit_reached_html("Acme", 10L, 10L, tema = tema, idioma = idioma),
  solicitud   = email_user_request_html("Acme", 10L, 10L, "ti@acme.mx", tema = tema, idioma = idioma),
  sube        = email_limit_change_html("Acme", 10L, 15L, "Luis", tema = tema, idioma = idioma),
  baja        = email_limit_change_html("Acme", 15L, 10L, "Luis", c("ana", "beto"), tema = tema, idioma = idioma),
  staff_sol   = email_staff_alta_html("solicitud", list(cliente = "Acme", contacto = "a@b.mx"), tema = tema, idioma = idioma),
  staff_cta   = email_staff_alta_html("cuenta", list(cliente = "Acme", usuario = "ana"), tema = tema, idioma = idioma),
  cliente_sol = email_cliente_alta_html("solicitud", "Acme", tema = tema, idioma = idioma),
  cliente_apr = email_cliente_alta_html("aprobado", "Acme", tema = tema, idioma = idioma))

todos <- list()
for (t in TEMAS) for (i in c("es", "en")) todos[[paste(t, i)]] <- correos(t, i)
planos <- unlist(todos)

ok("1 los 12 correos x 3 temas x 2 idiomas se arman", length(planos) == 72L && all(nzchar(planos)))
ok("1 sin <img>, <svg> ni <style>", !any(grepl("<img|<svg|<style", planos, ignore.case = TRUE)))
ok("1 nada queda sin pintar ({{...}})", !any(grepl("{{", planos, fixed = TRUE)))

ok("2 todos llevan la marca de texto (la estrella, sin imagen) arriba y en el pie",
   all(vapply(planos, function(h) length(gregexpr("&#10022;", h, fixed = TRUE)[[1]]) == 2L, logical(1))))
ok("2 todos llevan etiqueta (mayúsculas, pastilla) y título en serif",
   all(grepl("border-radius:999px", planos, fixed = TRUE)) && all(grepl("<h1 style=\"[^\"]*Georgia", planos)))
ok("2 el marco mide 600 px y el encabezado lleva el color del tema",
   all(grepl("max-width:600px", planos, fixed = TRUE)) &&
   all(vapply(TEMAS, function(t) all(grepl(sprintf('bgcolor="%s"', tema_color("leg-encabezado-07090d", t)),
                                           unlist(todos[paste(t, c("es", "en"))]), fixed = TRUE)), logical(1))))
ok("3 los estilos van en línea: ningún class=", !any(grepl(" class=", planos, fixed = TRUE)))

ESPANOL <- c("Hola", "contraseña", "Contraseña", "usuarios", "Usuarios", "Límite", "límite", "Mensaje automático",
             "lugares", "Lugares", "Invitación", "Bienvenida", "Solicitud", "Aviso", "Cliente nuevo", "Equipo HopDesk",
             "ocupados", "pide más", "llegó")
en <- unlist(todos[paste(TEMAS, "en")])
ok("4 en inglés no queda español fijo",
   !any(vapply(en, function(h) any(vapply(ESPANOL, grepl, logical(1), x = h, fixed = TRUE)), logical(1))))
es <- todos[["clasico es"]]
ok("4 en español los títulos dicen el hecho",
   grepl("A Acme le queda 1 lugar", es$aviso, fixed = TRUE) && grepl("Acme llegó a su límite", es$tope, fixed = TRUE) &&
   grepl("9 de 10 lugares ocupados", es$aviso, fixed = TRUE))

ok("5 el aviso, el tope y la solicitud llevan el medidor; aviso y tope, la cuenta Dev incluida",
   all(grepl("lugares ocupados", c(es$aviso, es$tope, es$solicitud), fixed = TRUE)) &&
   all(grepl(tr("niveles.correo.limite.dev_incluida", idioma = "es"), c(es$aviso, es$tope), fixed = TRUE)) &&
   grepl(tr("niveles.correo.invitacion.dev_incluida", idioma = "es"), es$invitacion, fixed = TRUE))
ok("5 el aviso usa aviso-texto (legible), no el relleno aviso",
   grepl(tema_color("aviso-texto", "marca"), todos[["marca es"]]$aviso, fixed = TRUE) &&
   !grepl(tema_color("aviso", "marca"), todos[["marca es"]]$aviso, fixed = TRUE))
ok("5 un nombre con marcas sale escapado en el título",
   !grepl("<b>", email_user_limit_warning_html("<b>X</b>", 9L, 10L), fixed = TRUE) &&
   !grepl("<b>", email_user_limit_reached_html("<b>X</b>", 10L, 10L), fixed = TRUE))

# 6 contrastes (WCAG): texto sobre fondo en cada tema.
lum <- function(hex) {
  v <- strtoi(substring(sub("#", "", hex), c(1, 3, 5), c(2, 4, 6)), 16L) / 255
  v <- ifelse(v <= 0.03928, v / 12.92, ((v + 0.055) / 1.055)^2.4)
  sum(c(0.2126, 0.7152, 0.0722) * v)
}
contraste <- function(a, b) { la <- lum(a); lb <- lum(b); (max(la, lb) + 0.05) / (min(la, lb) + 0.05) }
PARES <- list(
  c("oscuro-texto", "leg-encabezado-07090d"),       # «HopDesk»
  c("leg-oscuro-texto-2-6b8299", "leg-encabezado-07090d"), # lema
  c("acento", "leg-encabezado-07090d"),             # la estrella
  c("leg-texto-23303d", "superficie"),              # cuerpo
  c("leg-encabezado-07090d", "superficie"),         # título
  c("texto-2", "superficie"), c("texto-2", "superficie-2"),  # notas y pie
  c("leg-texto-07090d", "acento"),                  # botón de la invitación
  c("oscuro-texto", "leg-encabezado-07090d"),       # botón de los avisos
  c("acento-texto", "superficie"), c("exito-texto", "exito-suave"),
  c("primario", "primario-suave"), c("aviso-texto", "aviso-suave"),
  c("peligro-texto", "peligro-suave"),                    # etiquetas
  c("aviso-texto", "superficie"), c("peligro-texto", "superficie"), c("exito-texto", "superficie"),
  c("primario", "superficie"))                      # cifras y enlaces
for (t in TEMAS) {
  r <- vapply(PARES, function(p) contraste(tema_color(p[1], t), tema_color(p[2], t)), numeric(1))
  bajos <- vapply(PARES[r < 4.5], paste, "", collapse = " / ")
  ok(sprintf("6 %s: cada par llega a 4.5:1 (mínimo %.2f)%s", t, min(r),
             if (length(bajos)) paste0(" — bajos: ", paste(bajos, collapse = "; ")) else ""), all(r >= 4.5))
}

ok("7 el medidor aguanta un límite 0 y más usuarios que lugares",
   grepl('width="100%"', .email_medidor(3L, 0L, "peligro"), fixed = TRUE) &&
   grepl('width="100%"', .email_medidor(12L, 10L, "peligro"), fixed = TRUE) &&
   !grepl('width="0%"', .email_medidor(0L, 10L, "peligro"), fixed = TRUE))

# 8 [ICONOS] no emoji anywhere: each mail has its icon (a coloured circle with
# a white typographic glyph), and white reads on every icon colour.
emoji <- function(h) {
  cp <- utf8ToInt(h)
  ent <- as.integer(regmatches(h, gregexpr("(?<=&#)[0-9]+(?=;)", h, perl = TRUE))[[1]])
  cp <- c(cp, ent)
  any(cp >= 0x1F000 | cp == 0xFE0F | (cp >= 0x2600 & cp <= 0x27BF & !cp %in% c(0x2713, 0x2726, 0x2605)))
}
ok("8 ningún correo lleva emoji (ni en texto ni como entidad)", !any(vapply(planos, emoji, logical(1))))
ok("8 cada correo lleva su ícono: un círculo icono-* con glifo en icono-texto",
   all(vapply(planos, function(h) grepl(sprintf("color:%s;\">", tema_color("icono-texto", "marca")), h, fixed = TRUE) &&
                                     grepl("width=\"44\" height=\"44\"", h, fixed = TRUE), logical(1))))
ok("8 asuntos sin emoji (es/en)",
   !any(vapply(c("es", "en"), function(i) emoji(paste(tr("niveles.correo.cliente_alta.aprobado.asunto", cliente = "X", idioma = i),
                                                      tr("niveles.correo.cliente_alta.solicitud.asunto", cliente = "X", idioma = i))), logical(1))))
roles_ic <- unique(vapply(EMAIL_ICONOS, `[[`, "", "rol"))
for (t in TEMAS) ok(sprintf("8 %s: icono-texto sobre cada color de ícono >= 4.5", t),
   all(vapply(roles_ic, function(r) contraste(tema_color("icono-texto", t), tema_color(r, t)) >= 4.5, logical(1))))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
