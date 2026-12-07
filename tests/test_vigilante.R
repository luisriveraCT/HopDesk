# =============================================================================
# tests/test_vigilante.R  (VEL)
# Guardian for .github/workflows/vigilante.yml and scripts/vigilante/. The
# workflow's log is public and it touches production (it opens the sign-in
# page), so this fails when
#   - it starts by anything but its crons and workflow_dispatch, or a cron
#     sits on the busy :00/:30 minutes;
#   - it asks for more than contents: read, or uses AWS, an environment or
#     a secret other than VIGILANTE_URL;
#   - a secret or expression is pasted into a command line, or anything is
#     echoed (the URL must arrive only through env);
#   - the concurrency group "vigilante" without cancelling is missing (the
#     chain depends on it) or a job may run past 6 h;
#   - the script prints anything but "evento=" lines, or types a user name,
#     a password or a login;
#   - the office-hours window is wrong (scripts/vigilante/test_sostener.mjs,
#     with node; skipped with a notice if node is not installed).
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
perm <- wf_sin[seq(grep("^permissions:", wf_sin), grep("^concurrency:", wf_sin) - 1L)]
ok("permisos: solo contents: read",
   identical(trimws(perm[nzchar(trimws(perm))]), c("permissions:", "contents: read")))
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

# -- the chain -----------------------------------------------------------------
ok("concurrency vigilante sin cancelar (la cadena depende de eso)",
   any(grepl("^\\s+group: vigilante\\s*$", wf_sin)) && any(grepl("^\\s+cancel-in-progress: false\\s*$", wf_sin)))
tm <- as.integer(sub(".*timeout-minutes:\\s*", "", grep("timeout-minutes:", wf_sin, value = TRUE)))
ok("el job no pasa de 6 h y el script se va antes", length(tm) == 1 && tm < 360 &&
   any(grepl("MAX_MIN = 340", js)) && 340 < tm)

# -- the script's public log ---------------------------------------------------
salidas <- grep("console\\.(log|error|warn|info)|process\\.(stdout|stderr)", js_sin, value = TRUE)
ok("el script imprime solo por evento()",
   length(salidas) == 1 && grepl("const evento = ", salidas) && grepl("`evento=\\$\\{e\\}", salidas))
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
  ok("ventana de horario (node test_sostener.mjs)",
     is.null(attr(sal, "status")) && any(grepl("10 passed, 0 failed", sal)))
}

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
