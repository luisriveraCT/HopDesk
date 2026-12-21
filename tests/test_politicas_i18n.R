# Políticas de pago (R/settings/settings_policies.R): cero textos escritos a
# mano (Luis, 2026-12-18). Cada pieza del panel se dibuja en es y en; del
# HTML se saca lo que una persona lee (nodos de texto, title, placeholder,
# también el de selectize) y en inglés no puede quedar español:
#   1. ningún texto en en lleva acentos, ¿ ¡ ni palabras españolas comunes
#   2. ningún texto de 3 letras o más sale igual en es y en (salvo datos)
#   3. el aviso de asignar socios, en los dos idiomas y con plural
#   4. la bitácora (log_action) conserva su texto en español: es un dato
#   5. la plantilla con negritas (.tr_con_marcas) pone la marca en su lugar
# Contra-prueba: en 75aa1d8c fallan 1, 2, 3 y 5.
# Run from the repo root: Rscript tests/test_politicas_i18n.R
cat("=== test_politicas_i18n ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, r) {
  r <- tryCatch(r, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(r)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
suppressPackageStartupMessages({ library(shiny) })
`%||%` <- function(a, b) if (!is.null(a) && !all(is.na(a))) a else b
source("R/i18n.R"); source("R/monedas.R"); source("R/zona.R")
hd_numero_input <- function(id, label, ...) shiny::textInput(id, label)
suppressMessages(source("R/settings/settings_policies.R", encoding = "UTF-8"))
.puede_politicas <- function() TRUE   # every button drawn

# Datos de la prueba: lo único que puede salir igual en los dos idiomas.
DATOS <- c("Pol-1", "ACME", "BETA")
TIPOS <- c("weekdays", "skip_holidays", "last_day", "month_days", "offset_days")
pol <- list(name = "Pol-1", type = "weekdays", roll_direction = "backward", params = list(days = 1:5))
catalogo <- data.frame(id = c("p1", "p2"), name = c("Pol-1", "Pol-1"), type = c("offset_days", "skip_holidays"),
                       roll_direction = c("forward", "backward"), stringsAsFactors = FALSE)
piezas <- function() {
  h <- function(x) paste(as.character(x), collapse = "")
  c(panel_reglas  = h(.policies_merged_panel_ui("reglas")),
    panel_socios  = h(.policies_merged_panel_ui("socios")),
    lista_vacia   = h(.policies_list_render(NULL)),
    lista         = h(.policies_list_render(catalogo)),
    borrar_1      = h(.policy_delete_confirm_modal("Pol-1", "ACME")),
    borrar_2      = h(.policy_delete_confirm_modal("Pol-1", c("ACME", "BETA"))),
    borrar_0      = h(.policy_delete_confirm_modal("Pol-1")),
    editor_nuevo  = h(.policy_editor_form()),
    editor_editar = h(.policy_editor_form(pol, FALSE)),
    stats::setNames(vapply(TIPOS, function(t) h(.policy_params_ui(t)), ""), paste0("params_", TIPOS)),
    vista_previa  = h(.policy_cal_preview_render("weekdays", list(days = 1:5), "forward", list(), 0L, "2026-12-03")),
    revertir      = h(.cmp_revert_modal(c("ACME", "BETA"))),
    asignar       = h(.policies_assign_form("p1", "Pol-1", "weekdays", "ACME", c("ACME", "BETA"))),
    asignar_vacio = h(.policies_assign_form("p1", "Pol-1", "weekdays", character(), character())))
}
en_idioma <- function(idioma, expr) { old <- options(hopdesk.idioma = idioma); on.exit(options(old)); force(expr) }
# What a person reads: text nodes, title and placeholder (HTML and selectize's JSON).
textos <- function(html) {
  html <- gsub("(?s)<script(?![^>]*application/json)[^>]*>.*?</script>", "", html, perl = TRUE)
  a <- regmatches(html, gregexpr('(title|placeholder)="[^"]*"', html))[[1]]
  b <- regmatches(html, gregexpr('"placeholder":"[^"]*"', html))[[1]]
  n <- regmatches(html, gregexpr(">[^<>]+<", html))[[1]]
  n <- n[!grepl("^>\\s*[\\[{]", n)]   # the JSON blob itself (its placeholder is taken above)
  t <- c(sub('^[a-z]+="(.*)"$', "\\1", a), sub('^"placeholder":"(.*)"$', "\\1", b), substr(n, 2L, nchar(n) - 1L))
  t <- trimws(gsub("&#39;|&quot;|&amp;", " ", t))
  t <- t[nzchar(t) & grepl("[[:alpha:]]", t) & !t %in% DATOS]
  unique(t)
}
es <- en_idioma("es", piezas()); en <- en_idioma("en", piezas())
t_es <- unique(unlist(lapply(es, textos))); t_en <- lapply(en, textos)

# ── 1. Nada de español en inglés ─────────────────────────────────────────────
ESPANOL <- "[áéíóúñÁÉÍÓÚÑ¿¡]|\\b(de|del|la|las|el|los|por|para|con|que|sin|socios?|pol[ií]tica|guardar|cancelar|eliminar|editar|agregar|limpiar|buscar|nombre|tipo|d[ií]as?|mes|festivos|pagar|cobrar|ambas|revertir|asignar)\\b"
for (k in names(t_en)) {
  malos <- grep(ESPANOL, t_en[[k]], value = TRUE, ignore.case = TRUE)
  ok(sprintf("1 %s: sin español en inglés%s", k, if (length(malos)) paste0(" -> ", paste(malos, collapse = " | ")) else ""),
     !length(malos))
}
# ── 2. Ningún texto igual en los dos idiomas ─────────────────────────────────
iguales <- unique(unlist(lapply(t_en, function(t) t[nchar(t) >= 3L & t %in% t_es])))
ok(sprintf("2 ningún texto de 3 letras o más sale igual en es y en%s",
           if (length(iguales)) paste0(" -> ", paste(iguales, collapse = " | ")) else ""), !length(iguales))
ok("2.1 la prueba sí ve los textos (español en es)", any(grepl("Nueva política", t_es, fixed = TRUE)) &&
     any(grepl("Socios con fechas calculadas", t_es, fixed = TRUE)))

# ── 3. El aviso de asignar socios ────────────────────────────────────────────
ok("3.1 es: «+2 asignados, -1 removido.» y «Sin cambios.»",
   identical(en_idioma("es", .politicas_msg_asignacion(2L, 1L)), "+2 asignados, -1 removido.") &&
     identical(en_idioma("es", .politicas_msg_asignacion(0L, 0L)), "Sin cambios."))
ok("3.2 en: «+1 assigned, -3 removed.» y «No changes.»",
   identical(en_idioma("en", .politicas_msg_asignacion(1L, 3L)), "+1 assigned, -3 removed.") &&
     identical(en_idioma("en", .politicas_msg_asignacion(0L, 0L)), "No changes."))

# ── 4. La bitácora conserva su texto ─────────────────────────────────────────
src <- paste(readLines("R/settings/settings_policies.R", encoding = "UTF-8"), collapse = "\n")
ok("4 log_action: «Política creada/editada/eliminada», «Asignación de política» con su texto en español",
   all(vapply(c('"Política creada: "', '"Política editada: "', '"Política eliminada: "',
                'paste0("Asignación de política ", pol_id, ": ", msg_bitacora)', 'sprintf("+%d asignado%s"'),
              grepl, logical(1), x = src, fixed = TRUE)))

# ── 5. La plantilla con negritas ─────────────────────────────────────────────
x <- en_idioma("es", paste(as.character(.tr_con_marcas("tablas.ajustes.politicas.borrar_pregunta", politica = strong("Pol-1"))), collapse = ""))
y <- en_idioma("en", paste(as.character(.tr_con_marcas("tablas.ajustes.politicas.asignar_ayuda",
       marcados = strong("M"), demarquen = strong("D"))), collapse = ""))
ok("5.1 es: «¿Eliminar la política <strong>Pol-1</strong>?»", identical(x, "¿Eliminar la política <strong>Pol-1</strong>?"))
ok("5.2 en: la marca va donde la pone la frase inglesa (al inicio)", startsWith(y, "<strong>M</strong> partners") &&
     grepl("Those <strong>D</strong> will lose it", y, fixed = TRUE))

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
