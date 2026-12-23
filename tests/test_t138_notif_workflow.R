# =============================================================================
# tests/test_t138_notif_workflow.R
# Guardian for .github/workflows/notificaciones.yml (T138 F3). Its log is
# public and it reaches production, so it fails when the workflow
#   - starts by anything but workflow_dispatch and its one backup cron (every
#     15 minutes, off the busy :00/:30 minutes); no push, no pull_request;
#   - a scheduled run is not a real send, or a manual run does not default
#     to test mode;
#   - the run's name does not say real/prueba the way the job's env does
#     (the AWS trigger reads it);
#   - asks for more permissions than id-token: write and contents: read;
#   - reaches AWS by anything but the OIDC role (stored AWS keys);
#   - echoes or prints a variable, or pastes an input or secret into a
#     command line (they must arrive through env);
#   - shares the weekly email's concurrency (it must not hold it up) or runs
#     outside the produccion environment;
#   - runs anything but scripts/notificaciones_job.R and, as its last step,
#     the daily index check (T176, guarded by tests/test_t166b_conciliacion.R).
# Run from project root:  Rscript tests/test_t138_notif_workflow.R
# =============================================================================
cat("=== test_t138_notif_workflow ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
`%||%` <- function(a, b) if (is.null(a)) b else a
F_WF <- ".github/workflows/notificaciones.yml"
txt <- readLines(F_WF, warn = FALSE, encoding = "UTF-8")
codigo <- txt[!grepl("^\\s*#", txt)]
wf <- yaml::read_yaml(F_WF)
on <- wf[["on"]] %||% wf[["TRUE"]]
pasos <- wf$jobs$notificaciones$steps
env_job <- Filter(function(s) identical(s$run, "Rscript --vanilla scripts/notificaciones_job.R"), pasos)[[1]]$env
CRON <- "7,22,37,52 * * * *"

ok("se arranca por su cron de respaldo o a mano; sin push ni pull_request",
   setequal(names(on), c("schedule", "workflow_dispatch")) &&
     identical(vapply(on$schedule, function(x) x$cron, ""), CRON))
ok("el cron del encabezado es el del horario", any(grepl(CRON, txt[grepl("^#", txt)], fixed = TRUE)))
ok("cada 15 minutos y nunca en el minuto 0 o 30",
   { m <- as.integer(strsplit(sub(" .*", "", CRON), ",")[[1]]); length(m) == 4L && all(diff(m) == 15L) && !any(m %in% c(0L, 30L)) })
ok("por horario envía de verdad (prueba false); a mano, lo que diga el input",
   identical(env_job$NOTIF_PRUEBA, "${{ github.event_name == 'schedule' && 'false' || inputs.prueba }}"))
ok("el nombre de la corrida dice 'real' o 'prueba' igual que el env",
   identical(wf[["run-name"]], "notificaciones ${{ (github.event_name == 'schedule' || inputs.prueba == false) && 'real' || 'prueba' }}"))
ok("a mano, modo prueba por defecto, y prueba es el único input",
   identical(names(on$workflow_dispatch$inputs), "prueba") && isTRUE(on$workflow_dispatch$inputs$prueba$default) &&
     identical(on$workflow_dispatch$inputs$prueba$type, "boolean"))
ok("permisos: id-token write y contents read, nada más", {
  p <- wf$permissions
  setequal(names(p), c("id-token", "contents")) && identical(p[["id-token"]], "write") && identical(p$contents, "read") &&
    is.null(wf$jobs$notificaciones$permissions) })
ok("una corrida a la vez, con su propio grupo (no frena el correo semanal)",
   identical(wf$concurrency$group, "notificaciones") && identical(wf$concurrency$`cancel-in-progress`, FALSE))
ok("corre en el environment produccion", identical(wf$jobs$notificaciones$environment, "produccion"))
ok("AWS solo por el rol OIDC de avisos, sin llaves guardadas", {
  aws <- Filter(function(s) grepl("configure-aws-credentials", s$uses %||% ""), pasos)
  length(aws) == 1L && identical(aws[[1]]$with$`role-to-assume`, "arn:aws:iam::496973234684:role/hopdesk-avisos-github") &&
    !any(grepl("aws-access-key-id|aws-secret-access-key|AWS_ACCESS_KEY_ID|AWS_SECRET_ACCESS_KEY|AWS_SESSION_TOKEN", codigo)) })
runs <- unlist(lapply(pasos, function(s) s$run %||% character()))
ok("ningún echo, printf, set -x ni impresión de variables", !any(grepl("\\b(echo|printf|set -x|env\\b|printenv|cat )", runs)))
ok("ningún input ni secreto pegado en una línea de comando (llegan por env)", !any(grepl("\\$\\{\\{", runs)))
ok("los secretos solo en el env del paso del job", {
  con <- Filter(function(s) any(grepl("secrets\\.", unlist(s$env %||% list()))) || any(grepl("secrets\\.", unlist(s$with %||% list()))), pasos)
  length(con) == 1L && identical(con[[1]]$run, "Rscript --vanilla scripts/notificaciones_job.R") })
ok("corre scripts/notificaciones_job.R, el vigía del actualizador y, al final, la revisión diaria del índice (T176)",
   identical(runs[1], "Rscript --vanilla scripts/notificaciones_job.R") && length(runs) == 3L &&
     identical(runs[2], "Rscript --vanilla scripts/actualizador_vigia_job.R") &&
     endsWith(trimws(runs[3]), "\nRscript --vanilla scripts/conciliacion_indice_job.R"))
ok("el bucket es el de producción y llega por env", identical(env_job$S3_BUCKET, "antiguedad-rds-prod"))
ok("los paquetes son los del workflow semanal (el job carga los mismos archivos)", {
  av <- yaml::read_yaml(".github/workflows/avisos.yml")
  paq <- function(w, j) Filter(function(s) grepl("setup-r-dependencies", s$uses %||% ""), w$jobs[[j]]$steps)[[1]]$with$packages
  identical(paq(wf, "notificaciones"), paq(av, "avisos")) })

cat(sprintf("\n%d passed, %d failed\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
