# =============================================================================
# tests/test_saas_log_action_scoping.R
# Stage 4 (extended, 2026-07-16): static regression guard against the bug
# class found while manually testing — a log_action() call missing
# client_id= silently defaults to Sys.getenv("CLIENT_ID"), which is always
# "hd-admin" in this shared deployment, misfiling the entry into Hopdesk's
# own folder instead of the acting client's. Missing viewer_home_client_id=
# similarly breaks the dual-write's "is this actor outside their own home"
# check (see R/app_audit.R's log_action() doc comment).
#
# T159 (2026-12-09): it finds the files itself -- every .R under R/
# (recursive) and app.R -- on the PARSE TREE, not a hand-written list (the
# list had left out R/requisiciones_persistence.R and 13 more files, and
# R/hd_table.R's one call had neither argument). The rule is the same: every
# call passes client_id= and viewer_home_client_id= (any value; an explicit
# NULL counts, as before), now read from that call's own arguments.
#   - a call:  token SYMBOL_FUNCTION_CALL "log_action"; a comment or a
#     string saying "log_action(" does not count;
#   - log_info = list(...): the arguments of a deferred log_action (ledger's
#     do.call), same rule;
#   - any other reference to log_action that is not a call (do.call, passing
#     it around) fails unless it is in .LOG_ACTION_EXCLUSIONES with its reason;
#   - a file that does not parse fails (nothing drops out unseen).
# A module of tests/_run_saas.R; alone it keeps its own count.
# =============================================================================

cat("── log_action() call-site scoping (static) ────────────────────────────\n")

.sola <- !exists(".pass") || !exists(".fail")
if (.sola) { .pass <- 0L; .fail <- 0L }

.chk <- function(actual, expected, label) {
  ok <- isTRUE(all.equal(actual, expected, check.attributes = FALSE))
  if (ok) { cat(sprintf("  PASS  %s\n", label)); .pass <<- .pass + 1L }
  else {
    cat(sprintf("  FAIL  %s\n        expected: %s\n        got:      %s\n",
                label, deparse(expected), deparse(actual)))
    .fail <<- .fail + 1L
  }
}

# "file:top-level function" = reason, one line each. An entry without a
# reason, or one that no longer matches a reference in the code, fails.
.LOG_ACTION_EXCLUSIONES <- c(
  "R/ledger_module.R:.save_moves_deferred" =
    "do.call(log_action, info): its arguments come from the log_info = list(...) that this guardian checks"
)

# Every .R under <raiz>/R (recursive) and <raiz>/app.R, as repo-relative paths.
.la_archivos <- function(raiz) {
  r <- list.files(file.path(raiz, "R"), pattern = "\\.R$", recursive = TRUE)
  c(if (length(r)) file.path("R", r), if (file.exists(file.path(raiz, "app.R"))) "app.R")
}

# Every log_action site of every file under `raiz`: one row per call,
# log_info = list(...) and bare reference (que = "llamada" / "log_info" /
# "referencia"), or "no_parsea".
.la_revisar <- function(raiz) {
  filas <- list()
  add <- function(...) filas[[length(filas) + 1L]] <<- data.frame(..., stringsAsFactors = FALSE)
  for (f in .la_archivos(raiz)) {
    ex <- tryCatch(parse(file.path(raiz, f), keep.source = TRUE, encoding = "UTF-8"), error = function(e) NULL)
    if (is.null(ex)) { add(archivo = f, linea = NA_integer_, que = "no_parsea", client_id = FALSE, viewer = FALSE, funcion = ""); next }
    pd <- utils::getParseData(ex)
    if (is.null(pd) || !nrow(pd)) next
    padre <- function(id) pd$parent[match(id, pd$id)]
    # the top-level function a node sits in ("name <- function" at the top), for the exclusions
    de_nivel <- function(id) {
      while (!is.na(id) && padre(id) > 0) id <- padre(id)
      if (is.na(id)) return("")
      hijos <- pd[pd$parent == id, ]
      hijos <- hijos[order(hijos$line1, hijos$col1), ]
      if (any(hijos$token %in% c("LEFT_ASSIGN", "EQ_ASSIGN")) && nrow(hijos) && hijos$token[1] == "expr") {
        s <- pd[pd$parent == hijos$id[1] & pd$token == "SYMBOL", "text"]
        if (length(s)) return(s[1])
      }
      ""
    }
    nombres <- function(id) {
      e <- tryCatch(str2lang(utils::getParseText(pd, id)), error = function(err) NULL)
      n <- if (is.call(e)) names(as.list(e))[-1] else NULL
      if (is.null(n)) character(0) else n
    }
    # calls
    for (s in pd$id[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text == "log_action"]) {
      llamada <- padre(padre(s)); n <- nombres(llamada)
      add(archivo = f, linea = pd$line1[match(llamada, pd$id)], que = "llamada",
          client_id = "client_id" %in% n, viewer = "viewer_home_client_id" %in% n, funcion = de_nivel(llamada))
    }
    # log_info = list(...)
    for (s in pd$id[pd$token == "SYMBOL_SUB" & pd$text == "log_info"]) {
      herm <- pd[pd$parent == padre(s), ]; herm <- herm[order(herm$line1, herm$col1), ]
      k <- match(s, herm$id)
      if (is.na(k) || k + 2L > nrow(herm) || herm$token[k + 1L] != "EQ_SUB" || herm$token[k + 2L] != "expr") next
      v <- herm$id[k + 2L]
      cab <- pd[pd$parent == v & pd$token == "expr", ]
      cab <- cab[order(cab$line1, cab$col1), ]
      es_list <- nrow(cab) && any(pd$parent == cab$id[1] & pd$token == "SYMBOL_FUNCTION_CALL" & pd$text == "list")
      if (!es_list) next
      n <- nombres(v)
      add(archivo = f, linea = pd$line1[match(v, pd$id)], que = "log_info",
          client_id = "client_id" %in% n, viewer = "viewer_home_client_id" %in% n, funcion = de_nivel(v))
    }
    # bare references (not a call, not the definition "log_action <- function")
    for (s in pd$id[pd$token == "SYMBOL" & pd$text == "log_action"]) {
      ex_id <- padre(s); asig <- padre(ex_id)
      herm <- pd[pd$parent == asig, ]; herm <- herm[order(herm$line1, herm$col1), ]
      definicion <- nrow(herm) >= 2L && herm$id[1] == ex_id && herm$token[2] %in% c("LEFT_ASSIGN", "EQ_ASSIGN")
      if (definicion) next
      add(archivo = f, linea = pd$line1[match(s, pd$id)], que = "referencia", client_id = NA, viewer = NA,
          funcion = de_nivel(s))
    }
  }
  if (!length(filas)) return(data.frame(archivo = character(), linea = integer(), que = character(),
                                        client_id = logical(), viewer = logical(), funcion = character()))
  do.call(rbind, filas)
}

# Turns the sites into checks; returns the failures (labels) for the counter-proofs.
.la_fallas <- function(d, excl) {
  m <- character(0)
  for (i in seq_len(nrow(d))) {
    r <- d[i, ]; loc <- sprintf("%s:%s", r$archivo, r$linea)
    if (r$que == "no_parsea") m <- c(m, sprintf("%s: does not parse", r$archivo))
    else if (r$que == "referencia") {
      if (!(sprintf("%s:%s", r$archivo, r$funcion) %in% names(excl)))
        m <- c(m, sprintf("%s: log_action used without calling it (not in the exclusions)", loc))
    } else {
      if (!isTRUE(r$client_id)) m <- c(m, sprintf("%s: %s without client_id=", loc, r$que))
      if (!isTRUE(r$viewer)) m <- c(m, sprintf("%s: %s without viewer_home_client_id=", loc, r$que))
    }
  }
  sin_motivo <- names(excl)[!nzchar(trimws(excl))]
  if (length(sin_motivo)) m <- c(m, sprintf("exclusion without a reason: %s", sin_motivo))
  refs <- d[d$que == "referencia", ]
  viejas <- setdiff(names(excl), sprintf("%s:%s", refs$archivo, refs$funcion))
  if (length(viejas)) m <- c(m, sprintf("exclusion that matches nothing: %s", viejas))
  m
}

# ── The code ─────────────────────────────────────────────────────────────────
.d <- .la_revisar(".")
for (i in seq_len(nrow(.d))) {
  r <- .d[i, ]; loc <- sprintf("%s:%s", r$archivo, r$linea)
  if (r$que == "no_parsea") .chk(FALSE, TRUE, sprintf("%s parses (else its log_action calls go unseen)", r$archivo))
  else if (r$que == "referencia")
    .chk(sprintf("%s:%s", r$archivo, r$funcion) %in% names(.LOG_ACTION_EXCLUSIONES), TRUE,
         sprintf("%s: log_action used without calling it is a listed exclusion", loc))
  else {
    que <- if (r$que == "llamada") "log_action() call" else "log_info = list(...)"
    .chk(isTRUE(r$client_id), TRUE, sprintf("%s: %s passes client_id=", loc, que))
    .chk(isTRUE(r$viewer), TRUE, sprintf("%s: %s passes viewer_home_client_id=", loc, que))
  }
}
.chk(all(nzchar(trimws(.LOG_ACTION_EXCLUSIONES))) &&
       all(names(.LOG_ACTION_EXCLUSIONES) %in% sprintf("%s:%s", .d$archivo[.d$que == "referencia"], .d$funcion[.d$que == "referencia"])),
     TRUE, "every exclusion has its reason and still matches a reference in the code")
.chk(sum(.d$que == "llamada") >= 100L && "R/requisiciones_persistence.R" %in% .d$archivo, TRUE,
     sprintf("not blind: %d calls found across %d files, R/requisiciones_persistence.R among them",
             sum(.d$que == "llamada"), length(unique(.d$archivo))))

# ── Counter-proofs, on a tree of their own ───────────────────────────────────
.arbol <- function(archivos) {
  r <- tempfile("t159_"); dir.create(file.path(r, "R", "settings"), recursive = TRUE)
  for (n in names(archivos)) writeLines(archivos[[n]], file.path(r, n), useBytes = TRUE)
  r
}
.BIEN <- 'f <- function(s) log_action(user = "a", module = "m", action = "x", description = "d", client_id = s$c, viewer_home_client_id = s$h)'
.cp <- .arbol(list("app.R" = .BIEN,
                   "R/nuevo.R" = c("g <- function(s) {", "  x <- 1",
                                   '  log_action(user = "a", module = "m", action = "x", description = "d", client_id = s$c)', "}"),
                   "R/settings/sub.R" = c("# log_action(user = 1) in a comment", 'h <- function() cat("log_action(user = 2)")'),
                   "R/dc.R" = c("k <- function(info) do.call(log_action, info)"),
                   "R/li.R" = c('w <- function(s) guardar(x, log_info = list(user = "a", action = "y", viewer_home_client_id = s$h))'),
                   "R/def.R" = c("log_action <- function(user, ...) invisible(NULL)")))
.f <- .la_fallas(.la_revisar(.cp), .LOG_ACTION_EXCLUSIONES[0])
.chk(any(grepl("^R/nuevo.R:3: llamada without viewer_home_client_id=$", .f)), TRUE,
     "counter-proof: a NEW file in R/ with log_action( without viewer_home_client_id fails, naming file and line")
.chk(!any(grepl("settings/sub.R", .f, fixed = TRUE)) && !any(grepl("def.R", .f, fixed = TRUE)) && !any(grepl("^app.R", .f)), TRUE,
     "counter-proof: a comment or a string saying log_action( does not count, nor the definition, nor a good call")
.chk(any(grepl("^R/dc.R:1: log_action used without calling it", .f)), TRUE,
     "counter-proof: a new do.call(log_action, x) not in the exclusions fails")
.chk(any(grepl("^R/li.R:1: log_info without client_id=$", .f)), TRUE,
     "counter-proof: a log_info = list(...) without client_id= fails")
.chk(any(grepl("exclusion without a reason: R/dc.R:k", .la_fallas(.la_revisar(.cp), c("R/dc.R:k" = " ")), fixed = TRUE)), TRUE,
     "counter-proof: an exclusion without a reason fails")
.chk(any(grepl("exclusion that matches nothing", .la_fallas(.la_revisar(.cp), c("R/dc.R:k" = "ok", "R/x.R:y" = "gone")), fixed = TRUE)), TRUE,
     "counter-proof: an exclusion that matches nothing in the code fails")
writeLines("f <- function( {", file.path(.cp, "R", "roto.R"))
.chk(any(grepl("R/roto.R: does not parse", .la_fallas(.la_revisar(.cp), .LOG_ACTION_EXCLUSIONES[0]), fixed = TRUE)), TRUE,
     "counter-proof: a file that does not parse fails")
unlink(.cp, recursive = TRUE)

cat("\n")
if (.sola) {
  cat(sprintf("=== results: %d passed, %d failed ===\n", .pass, .fail))
  quit(status = if (.fail) 1L else 0L)
}
