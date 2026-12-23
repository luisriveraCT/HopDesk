# =============================================================================
# tests/test_perf7_seed_una_vez.R
# PERF7: forecasting_seed_if_empty() (R/forecasting_metric_registry.R) runs
# once per process and client, with fewer reads -- and seeds exactly what it
# seeded before. In-memory S3 (tests/helpers/s3_memoria.R) that counts every
# GET by key.
#   1  the same tables on S3 as 3f4632d5's seed (evaluated apart), in five
#      cases: empty client, a client without PRIME, a client still on Yahoo
#      with the old sources, the old sources with a complete client, all
#      complete (nothing written); random ids and creation times aside
#   2  one system event per real write, its reasons joined (T72-C)
#   3  reads: 5 GET on the first call of a complete client (3f4632d5: 7);
#      0 GET and 0 writes on the second call of the same client; another
#      client: only its own 3
#   4  the mark goes when its client's versions (sync_version) of its metrics or
#      subscriptions move -- and NOT when another client's move (T163)
#   5  a run with an error leaves no mark (the next one tries again)
#   6  time as a ratio in the same run (a fixed delay per GET): the second
#      session >= 3x faster than 3f4632d5's. Counter-test: this file on
#      3f4632d5 fails 3 and 6.
# Run from project root:  Rscript --vanilla tests/test_perf7_seed_una_vez.R
# =============================================================================
cat("=== test_perf7_seed_una_vez ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr, detalle = NULL) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  error: ", conditionMessage(e)); FALSE })
  if (r) { .pass <<- .pass + 1L; cat(" PASS:", label, "\n") }
  else   { .fail <<- .fail + 1L; cat(" FAIL:", label, "\n"); if (!is.null(detalle)) cat("       ", detalle, "\n") }
}
source("tests/helpers/s3_memoria.R")
for (f in c("R/forecasting_schemas.R", "R/forecasting_persistence.R", "R/catalogo_mercado.R", "R/forecasting_metric_registry.R",
            "R/forecasting_sources.R"))
  suppressMessages(sys.source(f, envir = globalenv()))
# T163: the seed asks the bus for its client's versions (sync_version()); only
# the readers -- without bump_sync_version() the saves here bump nothing, as before.
local({ bus <- new.env(parent = globalenv()); suppressMessages(sys.source("R/sync_bus.R", envir = bus))
  for (fn in c(".sync_cid", ".sync_versiones_de", ".sync_versiones_poner", "sync_version"))
    assign(fn, get(fn, envir = bus), envir = globalenv()) })
q <- function(expr) suppressWarnings(suppressMessages(expr))
CID <- "cli-perf7"; OTRO <- "cli-perf7-b"
if (!requireNamespace("uuid", quietly = TRUE)) { cat(" (sin el paquete uuid: no se puede sembrar)\n"); quit(status = 1L) }

# Every GET counted by key, with an optional fixed delay (section 6).
GETS <- new.env(); GETS$n <- list(); GETS$demora <- 0
local({
  leer <- .mem_falsos$s3readRDS
  .mem_falsos$s3readRDS <<- function(object, bucket, ...) {
    GETS$n[[object]] <- (GETS$n[[object]] %||% 0L) + 1L
    if (GETS$demora > 0) Sys.sleep(GETS$demora)
    leer(object, bucket, ...)
  }
})
s3_memoria_reinstalar()
gets <- function() sum(unlist(GETS$n))
contar <- function(expr) { GETS$n <- list(); w0 <- .mem_escrituras; force(expr); list(gets = gets(), escrituras = .mem_escrituras - w0) }
olvidar <- function() if (exists(".fcs_sembrado_olvidar", mode = "function")) .fcs_sembrado_olvidar()

# System events, as test_t116_f3_yahoo section 6 catches them.
L <- new.env(); L$x <- list()
log_action <- function(user, module, action, description, target_id = NA_character_, s3_key = NA_character_,
                       metadata = NULL, client_id = NULL, viewer_home_client_id = NULL) {
  L$x[[length(L$x) + 1L]] <- list(user = user, action = action, description = description)
  invisible(TRUE)
}
descripciones <- function() vapply(L$x, `[[`, "", "description")

# The seed as it was (3f4632d5), apart: its own functions, the same store.
BASE <- "3f4632d5"
src <- tryCatch(suppressWarnings(system2("git", c("show", paste0(BASE, ":R/forecasting_metric_registry.R")), stdout = TRUE, stderr = FALSE)),
                error = function(e) character())
ok(sprintf("the base's registry (%s) is readable", BASE), length(src) > 100L)
viejo <- new.env(parent = globalenv())
eval(parse(text = src, keep.source = FALSE, encoding = "UTF-8"), viejo)
# The one deliberate change to the seed since 3f4632d5 (2026-12-23, licence):
# SOFR from the New York Fed first, FRED as the fallback. Everything else as
# 3f4632d5 seeded it.
i_sofr <- which(vapply(viejo$.FCS_METRICAS_SEMILLA, `[[`, "", 1) == "sofr")
ok("the base's seed has sofr on FRED with the New York Fed as fallback (before the change)",
   length(i_sofr) == 1L && identical(viejo$.FCS_METRICAS_SEMILLA[[i_sofr]][[6]], "fred") &&
     identical(viejo$.FCS_METRICAS_SEMILLA[[i_sofr]][[7]], list("nyfed")))
viejo$.FCS_METRICAS_SEMILLA[[i_sofr]][[6]] <- "nyfed"
viejo$.FCS_METRICAS_SEMILLA[[i_sofr]][[7]] <- list("fred")

# The cases: what S3 holds before the seed.
fuentes_viejas <- function() {
  s <- .seed_forecasting_sources(); s <- s[!s$source_id %in% c("ecb", "nyfed"), ]
  s$active[s$source_id == "yahoo"] <- TRUE; s$notes[s$source_id == "yahoo"] <- NA_character_
  s
}
TICKERS <- c(eur_usd = "EURUSD=X", eur_mxn = "EURMXN=X", gbp_usd = "GBPUSD=X",
             gbp_mxn = "GBPMXN=X", jpy_mxn = "JPYMXN=X", cad_mxn = "CADMXN=X")
metricas_viejas <- function() {
  m <- .seed_forecasting_metrics(); m <- m[!m$metric_id %in% c("fed_funds", "estr", "cetes28"), ]
  for (id in names(TICKERS)) {
    i <- which(m$metric_id == id)
    m$primary_source_id[i] <- "yahoo"; m$fallback_source_ids[i] <- list(list())
    m$fetch_params[i] <- list(list(ticker = TICKERS[[id]]))
  }
  m
}
sin_prime <- function() { m <- .seed_forecasting_metrics(); m[m$metric_id != "prime", , drop = FALSE] }
completo <- function(cid = CID, metricas = .seed_forecasting_metrics(), fuentes = .seed_forecasting_sources()) {
  q(save_forecasting_sources(fuentes)); q(save_forecasting_methods(.seed_forecasting_methods()))
  q(save_forecasting_metrics(metricas, client_id = cid))
  q(save_forecasting_subscriptions(.seed_forecasting_global_subscriptions(metricas), client_id = cid))
}
CASOS <- list(
  vacio        = function() NULL,
  sin_prime    = function() completo(metricas = sin_prime()),
  yahoo        = function() completo(metricas = metricas_viejas(), fuentes = fuentes_viejas()),
  fuentes_viejas = function() completo(fuentes = fuentes_viejas()),
  completo     = function() completo()
)
# What S3 holds after, comparable: random ids and creation times aside.
foto <- function() {
  m <- q(load_forecasting_metrics(client_id = CID)); m$created_at <- NULL
  s <- q(load_forecasting_subscriptions(client_id = CID)); s$subscription_id <- NULL; s$created_at <- NULL; s$updated_at <- NULL
  list(metricas = as.data.frame(m), suscripciones = as.data.frame(s),
       fuentes = as.data.frame(q(load_forecasting_sources())), metodos = as.data.frame(q(load_forecasting_methods())))
}
correr <- function(caso, sembrar) {
  s3_memoria_reset(); olvidar(); fcs_flush_caches(); CASOS[[caso]]()
  L$x <- list(); w0 <- .mem_escrituras
  q(sembrar(client_id = CID))
  list(foto = foto(), escrituras = .mem_escrituras - w0, eventos = descripciones())
}

cat("== 1-2. lo sembrado, igual que en la base ==\n")
for (caso in names(CASOS)) {
  a <- correr(caso, viejo$forecasting_seed_if_empty)
  b <- correr(caso, forecasting_seed_if_empty)
  dif <- names(a$foto)[!vapply(names(a$foto), function(t) identical(a$foto[[t]], b$foto[[t]]), NA)]
  ok(sprintf("1 %s: the same metrics, subscriptions, sources and methods on S3", caso), !length(dif),
     paste("differ:", paste(dif, collapse = ", ")))
  ok(sprintf("2 %s: every event a sistema:forecasting sembrar_catalogo, none without a write (%d writes, %d events; base %d/%d)",
             caso, b$escrituras, length(b$eventos), a$escrituras, length(a$eventos)),
     all(vapply(L$x, function(e) identical(e$user, "sistema:forecasting") && identical(e$action, "sembrar_catalogo"), NA)) &&
       length(b$eventos) <= b$escrituras && b$escrituras <= a$escrituras)
  if (caso == "completo") ok("1 completo: nothing written, nothing logged", b$escrituras == 0L && !length(b$eventos))
  if (caso == "yahoo") {
    ok("2 yahoo: the metrics' one write says both reasons, joined",
       "Catálogo de pronósticos: se agregaron métricas nuevas de la siembra; métricas de Yahoo pasan a Banxico o al BCE" %in% b$eventos,
       paste(b$eventos, collapse = " / "))
    ok("2 yahoo: the sources keep their own text", "Catálogo de fuentes: BCE y Fed de NY agregadas, Yahoo retirada" %in% b$eventos)
  }
  if (caso == "vacio")
    ok("2 vacio: the four initial texts, as before",
       setequal(b$eventos, paste("Catálogo de pronósticos:", c("métricas", "fuentes", "métodos", "suscripciones"), "iniciales")),
       paste(b$eventos, collapse = " / "))
}

cat("\n== 3. lecturas ==\n")
s3_memoria_reset(); olvidar(); completo(); completo(cid = OTRO)
v1 <- contar(q(viejo$forecasting_seed_if_empty(client_id = CID)))
v2 <- contar(q(viejo$forecasting_seed_if_empty(client_id = CID)))
n1 <- contar(q(forecasting_seed_if_empty(client_id = CID)))
n2 <- contar(q(forecasting_seed_if_empty(client_id = CID)))
n3 <- contar(q(forecasting_seed_if_empty(client_id = OTRO)))
cat(sprintf("  base: %d and %d GET · now: %d, then %d; another client %d\n", v1$gets, v2$gets, n1$gets, n2$gets, n3$gets))
ok("3 first call of a complete client: 5 GET (the base: 7), nothing written",
   n1$gets == 5L && v1$gets == 7L && n1$escrituras == 0L)
ok("3 second call, same client and process: 0 GET, 0 writes", n2$gets == 0L && n2$escrituras == 0L)
ok("3 another client: only its own 3 GET (the deployment's sources and methods already checked)", n3$gets == 3L)

cat("\n== 4. la marca se va con las versiones de SU cliente (sync_version) ==\n")
subir <- function(cid, k) {   # what the bus poll does when S3's stamp of that client moved
  v <- .sync_versiones_de(.sync_cid(cid)); v[[k]] <- sync_version(k, cid) + 1L
  .sync_versiones_poner(.sync_cid(cid), v)
}
for (k in c("forecasting_subscriptions_db", "forecasting_metrics_db")) {
  subir(CID, k)
  n4 <- contar(q(forecasting_seed_if_empty(client_id = CID)))
  n5 <- contar(q(forecasting_seed_if_empty(client_id = CID)))
  ok(sprintf("4 %s moved: the next call checks again (%d GET), the one after does not (%d)", k, n4$gets, n5$gets),
     n4$gets == 3L && n5$gets == 0L)
}
# T163: before, one list for the whole process -- another client's bump took this one's mark too.
subir(OTRO, "forecasting_metrics_db")
n4b <- contar(q(forecasting_seed_if_empty(client_id = CID)))
ok(sprintf("4 another client's version moved: this client's mark stays (%d GET)", n4b$gets), n4b$gets == 0L)

cat("\n== 5. una corrida con error no deja marca ==\n")
s3_memoria_reset(); olvidar(); completo()
.mem_falla <- .s3_key(S3_KEYS$forecasting_sources)
n6 <- contar(q(forecasting_seed_if_empty(client_id = CID)))
.mem_falla <- character()
n7 <- contar(q(forecasting_seed_if_empty(client_id = CID)))
ok(sprintf("5 the sources read failed: nothing written, no mark -- the next call reads again (%d GET)", n7$gets),
   n6$escrituras == 0L && n7$gets == 5L)
s3_memoria_reset(); olvidar(); completo()
.mem_falla <- .s3_key(S3_KEYS$forecasting_subscriptions, client_id = CID)
err <- tryCatch({ q(forecasting_seed_if_empty(client_id = CID)); NULL }, error = function(e) e)
.mem_falla <- character()
n8 <- contar(q(forecasting_seed_if_empty(client_id = CID)))
ok("5 the subscriptions read failed: the error reaches the caller (T26), no mark", inherits(err, "error") && n8$gets > 0L)

cat("\n== 7. cambio() puro (AWS1 lo reintenta ante un 412) ==\n")
# Every modificar_*() runs its cambio() twice on the same fresh table, as a
# retry would: both answers identical, and what is written and logged the
# same as with one call.
unica <- lapply(names(CASOS), function(caso) correr(caso, forecasting_seed_if_empty)); names(unica) <- names(CASOS)
PUREZA <- new.env(); PUREZA$ok <- logical()
doble <- function(cambio) function(x) { r1 <- cambio(x); r2 <- cambio(x); PUREZA$ok <- c(PUREZA$ok, identical(r1, r2)); r2 }
.real_metricas <- modificar_forecasting_metrics; .real_fuentes <- modificar_forecasting_sources
.real_subs <- modificar_forecasting_subscriptions
# Same signatures (AWS1b: `revisar` too); `evento` passed on unevaluated (a promise), as the real ones get it.
modificar_forecasting_metrics <- function(client_id, cambio, evento = NULL, revisar = FALSE) .real_metricas(client_id, doble(cambio), evento, revisar = revisar)
modificar_forecasting_sources <- function(cambio, evento = NULL, revisar = FALSE) .real_fuentes(doble(cambio), evento, revisar = revisar)
modificar_forecasting_subscriptions <- function(client_id, cambio, evento = NULL, revisar = FALSE) .real_subs(client_id, doble(cambio), evento, revisar = revisar)
dobles <- lapply(names(CASOS), function(caso) correr(caso, forecasting_seed_if_empty)); names(dobles) <- names(CASOS)
# The functions T63 / T116 call alone too, on the cases that change something.
sueltas <- function() {
  s3_memoria_reset(); CASOS$yahoo(); L$x <- list()
  r <- list(q(forecasting_completar_catalogo(CID)), q(forecasting_completar_fuentes()), q(forecasting_migrar_yahoo(CID)))
  list(r = r, foto = foto(), eventos = descripciones())
}
s_doble <- sueltas()
modificar_forecasting_metrics <- .real_metricas; modificar_forecasting_sources <- .real_fuentes   # the real ones back
modificar_forecasting_subscriptions <- .real_subs
s_unica <- sueltas()
ok(sprintf("7 every cambio() called twice gave the same table both times (%d calls)", length(PUREZA$ok)),
   length(PUREZA$ok) >= 10L && all(PUREZA$ok))
for (caso in names(CASOS))
  ok(sprintf("7 %s: twice-called cambio() writes and logs the same as once", caso),
     identical(dobles[[caso]]$foto, unica[[caso]]$foto) && identical(dobles[[caso]]$eventos, unica[[caso]]$eventos) &&
       identical(dobles[[caso]]$escrituras, unica[[caso]]$escrituras),
     paste(dobles[[caso]]$eventos, collapse = " / "))
ok("7 completar_catalogo / completar_fuentes / migrar_yahoo alone: the same answer, tables and events",
   identical(s_doble$r, s_unica$r) && identical(s_doble$foto, s_unica$foto) && identical(s_doble$eventos, s_unica$eventos))

cat("\n== 6. tiempo, como razón ==\n")
s3_memoria_reset(); olvidar(); completo()
GETS$demora <- 0.02
q(forecasting_seed_if_empty(client_id = CID)); q(viejo$forecasting_seed_if_empty(client_id = CID))
mejor <- function(f) min(vapply(1:3, function(i) system.time(f())[["elapsed"]], 0)) + 1e-3
t_v <- mejor(function() q(viejo$forecasting_seed_if_empty(client_id = CID)))
t_n <- mejor(function() q(forecasting_seed_if_empty(client_id = CID)))
GETS$demora <- 0
cat(sprintf("  second session: base %.3f s, now %.3f s (x%.1f)\n", t_v, t_n, t_v / t_n))
ok("6 second session of a client: >= 3x faster than the base", t_v / t_n >= 3)

rm(log_action)
s3_memoria_restaurar()
cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
