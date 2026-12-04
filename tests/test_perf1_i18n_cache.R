# =============================================================================
# tests/test_perf1_i18n_cache.R
# PERF1: the browser's dictionary (R/i18n.R) is built once per language and
# per process, not ~20 times while the UI is built nor on every table's data
# send. What reaches the browser does not change by a byte.
#   a. identical() to 795e6004's R/i18n.R (evaluated apart, with its own
#      cache), in es, en and an unknown language: i18n_head(), the whole
#      hd_table_deps(), i18n_head_parcial(), i18n_textos_navegador() with
#      several bases (empty, NA, NULL, repeated, plural, internal, unknown);
#   b. the data the "es needs no merge" shortcut stands on: no NULL value, no
#      repeated name, modifyList(es, es) is es;
#   c. valid by source: replacing an entry of .i18n_cache (as
#      test_overlay_textos.R does) shows in the next call, and restoring it
#      gives back the same output;
#   d. time as a ratio in the same run (never seconds): 20 hd_table_deps()
#      from a cold cache, alternating es/en, and 50 data sends cost >= 3x less than the base's.
#      Counter-test: this file run on 795e6004 fails both ratios (x~1).
# Run from project root:  Rscript --vanilla tests/test_perf1_i18n_cache.R
# =============================================================================
cat("=== test_perf1_i18n_cache ===\n\n")
suppressPackageStartupMessages(library(shiny))
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
for (f in c("R/i18n.R", "R/hd_registro.R", "R/hd_piezas.R", "R/monedas.R", "R/hd_columnas.R", "R/hd_table.R"))
  suppressMessages(source(f, encoding = "UTF-8"))
# The internal keys (permissions, staff tiers) come from these registries:
# loaded when they load alone, so the "internal" cases mean something.
for (f in c("R/tier_registry.R", "R/permisos.R"))
  tryCatch(suppressMessages(source(f, encoding = "UTF-8")), error = function(e) NULL)
.pass <- 0L; .fail <- 0L
ok <- function(label, cond) {
  cond <- tryCatch(cond, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(cond)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

BASE <- "795e6004"
src_viejo <- tryCatch(suppressWarnings(system2("git", c("show", paste0(BASE, ":R/i18n.R")), stdout = TRUE, stderr = FALSE)),
                      error = function(e) character())
ok(sprintf("the base's R/i18n.R (%s) is readable", BASE), length(src_viejo) > 100L)
viejo <- new.env(parent = globalenv())
eval(parse(text = src_viejo, keep.source = FALSE, encoding = "UTF-8"), viejo)
viejo$.i18n_dir <- .i18n_dir
# The base's hd_table_deps(): the same function, asking the base's i18n_head().
deps_viejo <- hd_table_deps; environment(deps_viejo) <- viejo

cat("\n== a. identical to the base ==\n")
es <- i18n_dict("es")
plural <- sub("[.]uno$", "", grep("[.]uno$", names(es), value = TRUE)[1])
interna <- i18n_claves_internas()[1]
cat("  (plural base:", plural, "· internal key:", interna %||% "none loaded", ")\n")
BASES <- list(character(), NA, list(NULL, "tablas.buscar"), c("tablas.buscar", "tablas.buscar"),
              plural, c(plural, "no.existe.nunca"), if (!is.na(interna %||% NA)) interna,
              names(es)[1:50])
for (idi in c("es", "en", "fr")) {
  for (vez in 1:2) {   # the second call is the cached one
    ok(sprintf("i18n_head('%s') call %d: identical HTML and object", idi, vez),
       identical(as.character(i18n_head(idi)), as.character(viejo$i18n_head(idi))) &&
         identical(i18n_head(idi), viejo$i18n_head(idi)))
  }
  ok(sprintf("i18n_head_parcial(): identical for 3 prefixes in '%s'", idi),
     all(vapply(c("cuentas.carga.", "comun.", "tablas."), function(p)
       identical(as.character(i18n_head_parcial(p, idi)), as.character(viejo$i18n_head_parcial(p, idi))), NA)))
  ok(sprintf("i18n_textos_navegador(): identical for %d bases in '%s', twice", length(BASES), idi),
     all(vapply(c(BASES, BASES), function(b)
       identical(i18n_textos_navegador(b, idi), viejo$i18n_textos_navegador(b, idi)), NA)))
}
op <- options(hopdesk.idioma = "en")
ok("hd_table_deps(): identical with the session in English (default argument)",
   identical(as.character(hd_table_deps()), as.character(deps_viejo())))
options(op)
ok("hd_table_deps(): identical in Spanish", identical(as.character(hd_table_deps()), as.character(deps_viejo())))
if (!is.na(interna %||% NA))
  ok("an internal key never travels with a table's data", length(i18n_textos_navegador(interna, "en")) == 0L)

cat("\n== b. the data behind 'es needs no merge' ==\n")
for (idi in c("es", "en")) {
  d <- i18n_dict(idi)
  ok(sprintf("%s.json: every value one string (no NULL, no list), no repeated name", idi),
     all(vapply(d, function(v) is.character(v) && length(v) == 1L, NA)) && !anyDuplicated(names(d)))
}
ok("modifyList(es, es) is es", identical(utils::modifyList(es, es), es))

cat("\n== c. valid by source ==\n")
real_es <- .i18n_cache[["es"]]; real_en <- .i18n_cache[["en"]]; real_nav <- .i18n_cache$.navegador
antes_es <- as.character(i18n_head("es")); antes_en <- as.character(i18n_head("en"))
.i18n_cache[["es"]] <- c(real_es, list(comun.prueba.perf1 = "nuevo</script>"))
.i18n_cache$.navegador <- c(real_nav, "comun.prueba.perf1")
ok("a key added to es shows in i18n_head('es'), escaped",
   grepl("nuevo<\\/script>", as.character(i18n_head("es")), fixed = TRUE))
ok("... and in i18n_head('en') (Spanish under English)",
   grepl("nuevo<\\/script>", as.character(i18n_head("en")), fixed = TRUE))
ok("... and in a table's data, in English",
   identical(i18n_textos_navegador("comun.prueba.perf1", "en"), list(comun.prueba.perf1 = "nuevo</script>")))
.i18n_cache[["en"]] <- utils::modifyList(real_en, list(tablas.buscar = "Find (perf1)"))
ok("a text changed in en shows in the next English send",
   identical(i18n_textos_navegador("tablas.buscar", "en")[["tablas.buscar"]], "Find (perf1)"))
.i18n_cache[["es"]] <- real_es; .i18n_cache[["en"]] <- real_en; .i18n_cache$.navegador <- real_nav
ok("restored: the same HTML as before, es and en",
   identical(as.character(i18n_head("es")), antes_es) && identical(as.character(i18n_head("en")), antes_en))
ok("restored: identical to the base again",
   identical(as.character(i18n_head("en")), as.character(viejo$i18n_head("en"))) &&
     identical(i18n_textos_navegador("tablas.buscar", "en"), viejo$i18n_textos_navegador("tablas.buscar", "en")))

cat("\n== d. time, as a ratio ==\n")
frio <- function() for (k in grep("^[.](fusion|head)[.]", ls(.i18n_cache, all.names = TRUE), value = TRUE))
  rm(list = k, envir = .i18n_cache)
mejor <- function(f, veces = 3L) min(vapply(seq_len(veces), function(i) system.time(f())[["elapsed"]], 0)) + 1e-3
# One process serves sessions in both languages: alternate them, so a cache
# keyed without the language (rebuilt at every switch) fails here.
uis <- function(deps) function() { if (identical(deps, hd_table_deps)) frio()
  for (i in 1:20) { options(hopdesk.idioma = c("es", "en")[i %% 2L + 1L]); deps() } }
envios <- function(fn) function() { if (identical(fn, i18n_textos_navegador)) frio()
  for (i in 1:50) fn(c("tablas.buscar", plural), "en") }
op <- options(hopdesk.idioma = "en")
invisible(hd_table_deps()); invisible(deps_viejo())   # dictionaries and key list loaded on both sides
t_ui_v <- mejor(uis(deps_viejo)); t_ui_n <- mejor(uis(hd_table_deps))
t_tx_v <- mejor(envios(viejo$i18n_textos_navegador)); t_tx_n <- mejor(envios(i18n_textos_navegador))
options(op)
cat(sprintf("  20 hd_table_deps(): base %.2f s, now %.3f s (x%.1f) · 50 sends: base %.2f s, now %.3f s (x%.1f)\n",
            t_ui_v, t_ui_n, t_ui_v / t_ui_n, t_tx_v, t_tx_n, t_tx_v / t_tx_n))
ok("20 hd_table_deps() from a cold cache: >= 3x less than the base", t_ui_v / t_ui_n >= 3)
ok("50 data sends: >= 3x less than the base", t_tx_v / t_tx_n >= 3)

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
