# =============================================================================
# tests/test_vigilante.R  (VEL)
# Guardian for .github/workflows/vigilante.yml and scripts/vigilante/. The
# workflow's log is public and it touches production (it opens the sign-in
# page), so this fails when
#   - it starts by anything but its crons and workflow_dispatch, or a cron
#     sits on the busy :00/:30 minutes;
#   - it asks for more than contents: read + actions: write (the relay), or
#     uses AWS, an environment or a secret other than VIGILANTE_URL; the
#     job's token enters only as VIGILANTE_TOKEN and only crearApi reads it;
#   - a secret or expression is pasted into a command line, or anything is
#     echoed (the URL must arrive only through env);
#   - a concurrency group comes back (a queued relay leaves a gap and the
#     process dies) or a job may run past 6 h;
#   - the relay loses its hard stops: TOPE_RELEVOS = 4 a day and the window
#     check (also tested with a fake API in test_sostener.mjs);
#   - the script prints anything but "evento=" lines, an evento() call
#     carries anything but a fixed name and a count, or it types a user
#     name, a password or a login;
#   - the window, the plan, who yields or the relay are wrong
#     (scripts/vigilante/test_sostener.mjs, with node; skipped with a notice
#     if node is not installed).
# Run from project root:  Rscript tests/test_vigilante.R
# =============================================================================
cat("=== test_vigilante ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

F_WF <- ".github/workflows/vigilante.yml"
F_JS <- "scripts/vigilante/sostener.mjs"
wf <- readLines(F_WF, warn = FALSE)
js <- readLines(F_JS, warn = FALSE)
wf_sin <- sub("#.*$", "", wf)                       # without comments
js_sin <- js[!grepl("^\\s*//", js)]

# -- how it starts -------------------------------------------------------------
on_bloque <- wf_sin[seq(grep("^on:", wf_sin), grep("^permissions:", wf_sin) - 1L)]
ok("solo se arranca con schedule y workflow_dispatch",
   !any(grepl("^\\s+(push|pull_request|pull_request_target|workflow_run|repository_dispatch|issues|issue_comment):", on_bloque)) &&
   any(grepl("^\\s+schedule:", on_bloque)) && any(grepl("^\\s+workflow_dispatch:", on_bloque)))
crons <- sub('.*cron:\\s*"([^"]+)".*', "\\1", grep("cron:", wf_sin, value = TRUE))
minutos <- unlist(strsplit(sub("\\s.*$", "", crons), ","))
ok("los crons no caen en :00 ni :30", length(crons) >= 1 && !any(minutos %in% c("0", "00", "30", "*")))
ok("solo de lunes a viernes (hora de México) en los crons",
   all(grepl("\\* \\* (1-5|2-6)$", crons)))

# -- permissions and secrets ---------------------------------------------------
perm <- wf_sin[seq(grep("^permissions:", wf_sin), grep("^jobs:", wf_sin) - 1L)]
ok("permisos: solo contents: read y actions: write",
   identical(trimws(perm[nzchar(trimws(perm))]), c("permissions:", "contents: read", "actions: write")))
ok("sin AWS ni environment",
   !any(grepl("aws|id-token|environment:|role-to-assume", wf_sin, ignore.case = TRUE)))
sec <- unique(regmatches(wf_sin, regexpr("secrets\\.[A-Za-z_]+", wf_sin)))
ok("un solo secreto, VIGILANTE_URL", identical(sec, "secrets.VIGILANTE_URL"))
run_lin <- grep("^\\s+run:", wf_sin, value = TRUE)
ok("ninguna expresión ${{ }} pegada en un run:", !any(grepl("\\$\\{\\{", run_lin)))
ok("nada de echo/printf/cat/env en el workflow", !any(grepl("\\b(echo|printf|cat|env\\s*$|set -x)\\b", run_lin)))
ok("el run es solo el script del vigilante", identical(trimws(run_lin), "run: node scripts/vigilante/sostener.mjs"))
ok("la URL entra por env desde el secreto",
   any(grepl("^\\s+VIGILANTE_URL: \\$\\{\\{ secrets\\.VIGILANTE_URL \\}\\}\\s*$", wf_sin)))
ok("checkout sin credenciales guardadas", any(grepl("persist-credentials: false", wf_sin)))
ok("el token del job entra solo como VIGILANTE_TOKEN",
   sum(grepl("github\\.token|GITHUB_TOKEN", wf_sin)) == 1L &&
   any(grepl("^\\s+VIGILANTE_TOKEN: \\$\\{\\{ github\\.token \\}\\}\\s*$", wf_sin)))
ok("en el script, solo crearApi lee el token",
   sum(grepl("VIGILANTE_TOKEN", js_sin)) == 1L &&
   grepl("env\\.VIGILANTE_TOKEN", grep("VIGILANTE_TOKEN", js_sin, value = TRUE)) &&
   !any(grepl("GITHUB_TOKEN|GH_TOKEN", js_sin)))

# -- the chain -----------------------------------------------------------------
ok("sin concurrency (el relevo necesita traslape, no fila)",
   !any(grepl("concurrency", wf_sin)))
ok("tope duro: 4 relevos por día y nunca fuera de la ventana",
   any(grepl("TOPE_RELEVOS = 4\\b", js)) &&
   any(grepl("if (despachosHoy >= TOPE_RELEVOS) return 'tope'", js, fixed = TRUE)) &&
   any(grepl("if (ventana <= TRASLAPE + 5) return 'fuera'", js, fixed = TRUE)))
tm <- as.integer(sub(".*timeout-minutes:\\s*", "", grep("timeout-minutes:", wf_sin, value = TRUE)))
ok("el job no pasa de 6 h y el script se va antes", length(tm) == 1 && tm < 360 &&
   any(grepl("MAX_MIN = 340", js)) && 340 < tm)

# -- the script's public log ---------------------------------------------------
salidas <- grep("console\\.(log|error|warn|info)|process\\.(stdout|stderr)", js_sin, value = TRUE)
ok("el script imprime solo por evento()",
   length(salidas) == 1 && grepl("const evento = ", salidas) && grepl("`evento=\\$\\{e\\}", salidas))
llamadas <- unlist(regmatches(js_sin, gregexpr("\\bevento\\([^)]*\\)", js_sin)))
llamadas <- llamadas[llamadas != "evento(e, n)"]          # its own definition
ok("cada evento() lleva un nombre fijo y, a lo más, un conteo",
   length(llamadas) >= 10 &&
   all(grepl("^evento\\(('[a-z_]+'|inicio\\.evento|rel\\.evento)(, (vueltas|recargas|plan\\.(espera|sostener)|inicio\\.n|rel\\.n))?\\)$", llamadas)))
ok("los catch no imprimen el mensaje del error",
   !any(grepl("evento\\([^)]*(\\.message|\\b(e|err|x)\\s*[,)])", js_sin)))
ok("ni usuario, ni contraseña, ni login en el script",
   !any(grepl("password|contrase|usuario|user_id|login|Input.insertText|\\.value\\s*=[^=]", js_sin, ignore.case = TRUE)))
ok("apagado si no hay URL https", any(grepl("evento\\('apagado'\\)", js)))

# -- the office-hours window (node) --------------------------------------------
node <- Sys.which("node")
if (!nzchar(node)) {
  cat(" NOTA: sin node; la ventana de horario se salta aquí\n")
} else {
  sal <- suppressWarnings(system2(node, "scripts/vigilante/test_sostener.mjs", stdout = TRUE, stderr = TRUE))
  res <- regmatches(sal, regexpr("[0-9]+ passed, [0-9]+ failed", sal))
  ok("ventana, plan, desempate y relevo (node test_sostener.mjs)",
     is.null(attr(sal, "status")) && length(res) == 1L &&
     grepl(" 0 failed$", res) && as.integer(sub(" passed.*", "", res)) >= 51L)
}

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
