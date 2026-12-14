# =============================================================================
# tests/test_t166b_conciliacion.R
# T166b (tareas/T166b_paso0.md §3, daily by the Coordinador's adjustment of
# 2026-12-13): scripts/conciliacion_indice_job.R and the step that runs it.
#   K  the check: a live account with no active index row for its folder
#      ("fuera"), an active index row whose folder has no such live account
#      ("sin_cuenta"); a deleted account is not live, a deactivated one is;
#      a client folder's staff tiers do not count (the sign-in leaves them
#      out); a suspended client is not checked; a folder that cannot be read
#      makes the result "incompleto", never "0 missing";
#   A  the aviso: one to hd-admin's staff, clave indice_incompleto|<fecha>,
#      once per day, with the names and folders (inside S3 only); none when
#      all is well;
#   L  THE LOG IS PUBLIC: only "evento=<integer>" lines from CONC_EVENTOS, no
#      name of a user or a client; run as Rscript with no S3 it prints only
#      "job_no_arranco=1";
#   W  where it runs (T176): the last step of notificaciones.yml, which AWS
#      starts every 15 minutes; no workflow of its own. Only from 06:00 to
#      06:59 in Mexico City; continue-on-error and its own timeout, so it
#      cannot fail the notifications; the prod bucket, the avisos role, no
#      secret, and every package the script loads.
#
# S3 is tests/helpers/s3_memoria.R. Run from project root:
#   Rscript --vanilla tests/test_t166b_conciliacion.R
# =============================================================================
cat("=== test_t166b_conciliacion ===\n\n")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

source("tests/helpers/s3_memoria.R")
source("scripts/conciliacion_indice_job.R")   # sourced: its main block does not run
suppressMessages(conc_cargar())
Sys.setenv(CLIENT_ID = "hd-admin")

STAFF <- niveles_staff()[1]; CLIENTE <- niveles_cliente()[1]
cuentas <- function(users, cid, tier = CLIENTE, borrado = FALSE, activo = TRUE) data.frame(
  id = paste0(cid, "-", users), username = users, password_hash = "x", tier = tier, client_id = cid,
  activo = activo, deleted = borrado, stringsAsFactors = FALSE)
indice <- function(u, casa, activo = TRUE) data.frame(
  username = u, home_folder = casa, account_code = "U0001", created_at = "2026-12-13", active = activo,
  stringsAsFactors = FALSE)
poner <- function(key, valor) assign(key, valor, envir = .mem)
plantar <- function() {
  s3_memoria_reset()
  poner("hd-admin/usuarios.rds", cuentas("mouse", "hd-admin", STAFF))
  poner("hd-admin/client_registry.rds",
        data.frame(client_id = c("alfa", "beta", "gamma"), status = c("active", "active", "suspended"), stringsAsFactors = FALSE))
  poner("hd-admin/username_index.rds",
        indice(c("mouse", "ana", "eva", "beto", "gus"), c("hd-admin", "alfa", "alfa", "beta", "gamma")))
  poner("alfa/usuarios.rds", rbind(cuentas("ana", "alfa"), cuentas("eva", "alfa", activo = FALSE),
                                   cuentas("borrada", "alfa", borrado = TRUE), cuentas("intruso", "alfa", tier = STAFF)))
  poner("beta/usuarios.rds", cuentas("beto", "beta"))
  # gamma (suspended) has no usuarios.rds at all: it is not read.
}
cuenta <- function(lineas, evento) as.integer(sub(".*=", "", grep(paste0("^", evento, "="), lineas, value = TRUE)))
avisos <- function() if (exists("hd-admin/avisos/avisos.rds", envir = .mem)) get("hd-admin/avisos/avisos.rds", envir = .mem) else NULL
NOMBRES <- c("mouse", "ana", "eva", "beto", "gus", "borrada", "intruso", "nueva", "fantasma", "alfa", "beta", "gamma")

# ── K. The check ─────────────────────────────────────────────────────────────
plantar()
l <- conc_correr(hoy = "2026-12-14")
ok("K1 todo en orden: 0 fuera, 0 sin cuenta, completo, y ningún aviso",
   cuenta(l, "fuera") == 0L && cuenta(l, "sin_cuenta") == 0L && cuenta(l, "incompleto") == 0L &&
     cuenta(l, "aviso_escrito") == 0L && is.null(avisos()))
ok("K2 cuenta lo que leyó: 2 clientes activos, 3 carpetas, 4 cuentas vivas (una desactivada sí; borrada y staff de cliente no)",
   cuenta(l, "clientes") == 2L && cuenta(l, "carpetas_leidas") == 3L && cuenta(l, "cuentas_vivas") == 4L &&
     cuenta(l, "indice_activas") == 5L)

plantar()
poner("beta/usuarios.rds", rbind(cuentas("beto", "beta"), cuentas("nueva", "beta")))
l <- conc_correr(hoy = "2026-12-14")
ok("K3 una cuenta viva fuera del índice: fuera = 1 y un aviso", cuenta(l, "fuera") == 1L && cuenta(l, "aviso_escrito") == 1L)
r <- conc_revisar()
ok("K4 ...es esa cuenta, en su carpeta", identical(r$fuera$usuario, "nueva") && identical(r$fuera$carpeta, "beta"))

plantar()
poner("hd-admin/username_index.rds", rbind(get("hd-admin/username_index.rds", envir = .mem), indice("fantasma", "beta")))
r <- conc_revisar()
ok("K5 una fila activa del índice sin cuenta en su carpeta: sin_cuenta = 1",
   nrow(r$sin_cuenta) == 1L && r$sin_cuenta$usuario == "fantasma" && !nrow(r$fuera))
ok("K6 la fila de un cliente suspendido (gus en gamma) no cuenta", !"gus" %in% r$sin_cuenta$usuario)

plantar()
poner("hd-admin/username_index.rds", indice(c("mouse", "ana", "eva", "beto", "gus"), c("hd-admin", "beta", "alfa", "beta", "gamma")))
r <- conc_revisar()
ok("K7 un nombre activo en el índice bajo OTRA carpeta: fuera (en la suya) y sin cuenta (en la otra)",
   any(r$fuera$usuario == "ana" & r$fuera$carpeta == "alfa") && any(r$sin_cuenta$usuario == "ana" & r$sin_cuenta$carpeta == "beta"))

plantar(); .mem_falla <- "beta/usuarios.rds"
l <- conc_correr(hoy = "2026-12-14")
ok("K8 una carpeta que no se lee: incompleto, nunca «0 faltantes» a secas, y un aviso que lo dice",
   cuenta(l, "incompleto") == 1L && cuenta(l, "carpetas_fallidas") == 1L && cuenta(l, "aviso_escrito") == 1L &&
     grepl("beta", avisos()$cuerpo[1], fixed = TRUE))
ok("K9 ...y la fila del índice de esa carpeta no se cuenta como «sin cuenta»", cuenta(l, "sin_cuenta") == 0L)

plantar(); .mem_falla <- "hd-admin/username_index.rds"
ok("K10 el índice ilegible detiene la revisión (no hay contra qué comparar)",
   inherits(tryCatch(suppressMessages(conc_revisar()), error = function(e) e), "error"))
plantar(); .mem_falla <- "hd-admin/client_registry.rds"
ok("K11 el registro ilegible también", inherits(tryCatch(suppressMessages(conc_revisar()), error = function(e) e), "error"))
.mem_falla <- character()

# A limit change keeps the name of the accounts it deletes (T166b,
# desactivada_por_limite): their active row is not «sin cuenta». A plain
# deletion (Usuarios) frees the name, so an active row left for it is.
plantar()
alfa <- get("alfa/usuarios.rds", envir = .mem); alfa$desactivada_por_limite <- FALSE
lim <- cuentas("limitada", "alfa", borrado = TRUE, activo = FALSE); lim$desactivada_por_limite <- TRUE
poner("alfa/usuarios.rds", rbind(alfa, lim))
poner("hd-admin/username_index.rds", rbind(get("hd-admin/username_index.rds", envir = .mem),
                                           indice(c("limitada", "borrada"), c("alfa", "alfa"))))
r <- conc_revisar()
ok("K12 una cuenta borrada por el límite con su fila activa: ni sin_cuenta ni fuera, y no cuenta como viva",
   !"limitada" %in% r$sin_cuenta$usuario && !"limitada" %in% r$fuera$usuario && r$vivas == 4L)
ok("K13 una cuenta borrada a secas con su fila activa: sin_cuenta (su nombre se debió liberar)",
   identical(r$sin_cuenta$usuario, "borrada") && identical(r$sin_cuenta$carpeta, "alfa"))

# ── A. The aviso ─────────────────────────────────────────────────────────────
plantar()
poner("beta/usuarios.rds", rbind(cuentas("beto", "beta"), cuentas("nueva", "beta")))
conc_correr(hoy = "2026-12-14"); conc_correr(hoy = "2026-12-14")
a <- avisos()
ok("A1 un aviso a hd-admin para el staff, con su clave del día, aunque corra dos veces",
   is.data.frame(a) && sum(a$clave %in% "indice_incompleto|2026-12-14") == 1L &&
     setequal(jsonlite::fromJSON(a$niveles[a$clave %in% "indice_incompleto|2026-12-14"]), niveles_staff()))
ok("A2 ...con los nombres y las carpetas dentro (en S3, no en el registro)",
   grepl("nueva (beta)", a$cuerpo[a$clave %in% "indice_incompleto|2026-12-14"], fixed = TRUE))
conc_correr(hoy = "2026-12-15")
ok("A3 otro día, otro aviso", sum(grepl("^indice_incompleto\\|", avisos()$clave)) == 2L)
ok("A4 solo se escribe hd-admin/avisos/avisos.rds (el rol solo deja */avisos/*)",
   all(grepl("^hd-admin/avisos/", setdiff(ls(.mem), c("hd-admin/usuarios.rds", "hd-admin/client_registry.rds",
                                                      "hd-admin/username_index.rds", "alfa/usuarios.rds", "beta/usuarios.rds")))))

# ── L. The public log ────────────────────────────────────────────────────────
plantar()
poner("beta/usuarios.rds", rbind(cuentas("beto", "beta"), cuentas("nueva", "beta")))
.mem_falla <- "alfa/usuarios.rds"
salida <- utils::capture.output(l <- conc_correr(hoy = "2026-12-14"), type = "output")
mensajes <- utils::capture.output(conc_correr(hoy = "2026-12-14"), type = "message")
ok("L1 la corrida no imprime nada (ni mensajes): solo devuelve el registro", !length(salida) && !length(mensajes))
ok("L2 el registro: solo «evento=entero», de CONC_EVENTOS, en orden fijo",
   all(grepl("^[a-z_]+=[0-9]+$", l)) && identical(sub("=.*", "", l), CONC_EVENTOS))
ok("L3 ...sin un solo nombre de usuario ni de cliente",
   !any(vapply(NOMBRES, function(n) any(grepl(n, l, fixed = TRUE)), logical(1))))
codigo <- function(f) { x <- readLines(f, warn = FALSE, encoding = "UTF-8"); x[!grepl("^\\s*#", x)] }
IMPRIME <- "\\b(cat|print|message|writeLines|warning|printf|str|show)\\s*\\("
job <- codigo("scripts/conciliacion_indice_job.R")
ok("L4 el script solo imprime el registro y job_no_arranco=1",
   setequal(trimws(job[grepl(IMPRIME, job)]),
            c('error = function(e) { cat("job_no_arranco=1\\n"); quit(status = 1L) })', 'cat(lineas, sep = "\\n")')))

rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
muerto <- "http://127.0.0.1:9"
env <- c(S3_BUCKET = "hopdesk-prueba-no-existe", AWS_ACCESS_KEY_ID = "", AWS_SECRET_ACCESS_KEY = "",
         AWS_SESSION_TOKEN = "", AWS_DEFAULT_REGION = "us-east-1",
         http_proxy = muerto, https_proxy = muerto, HTTP_PROXY = muerto, HTTPS_PROXY = muerto)
viejo <- Sys.getenv(names(env), unset = NA); do.call(Sys.setenv, as.list(env))
salida <- suppressWarnings(system2(rscript, c("--vanilla", "scripts/conciliacion_indice_job.R"), stdout = TRUE, stderr = TRUE))
for (k in names(viejo)) if (is.na(viejo[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, stats::setNames(list(viejo[[k]]), k))
ok(sprintf("L5 como Rscript sin S3: solo job_no_arranco=1 y estado 1 (%s)", paste(salida, collapse = " | ")),
   identical(as.character(salida), "job_no_arranco=1") && identical(attr(salida, "status"), 1L))

# ── W. Where it runs: the last step of notificaciones.yml (T176) ────────────
# GitHub's daily cron of the old conciliacion_indice.yml came late or not at
# all; AWS starts notificaciones.yml every 15 minutes (infra/avisos_disparo/).
wf <- yaml::read_yaml(".github/workflows/notificaciones.yml")
pasos <- wf$jobs$notificaciones$steps
runs <- vapply(pasos, function(s) s$run %||% "", "")
i_conc <- grep("scripts/conciliacion_indice_job.R", runs, fixed = TRUE)
i_notif <- grep("scripts/notificaciones_job.R", runs, fixed = TRUE)
conc <- if (length(i_conc) == 1L) pasos[[i_conc]] else list()
ok("W1 sin workflow propio: es el último paso de notificaciones.yml, después de las notificaciones",
   !file.exists(".github/workflows/conciliacion_indice.yml") && length(i_conc) == 1L &&
     length(i_notif) == 1L && i_conc == length(pasos) && i_conc > i_notif)
ok("W2 no puede tumbar las notificaciones: continue-on-error y su propio tiempo, menor que el del job",
   isTRUE(conc[["continue-on-error"]]) && is.numeric(conc[["timeout-minutes"]]) &&
     conc[["timeout-minutes"]] < wf$jobs$notificaciones[["timeout-minutes"]])
# The step is two lines: the hour gate (exit 0 outside the window) and the script.
lineas <- trimws(strsplit(conc$run %||% "", "\n", fixed = TRUE)[[1]]); lineas <- lineas[nzchar(lineas)]
puerta <- regmatches(lineas[1], regexec('^\\[ "\\$\\(TZ=([A-Za-z_/]+) date \\+%H\\)" = "([0-9]{2})" \\] \\|\\| exit 0$', lineas[1]))[[1]]
en_ventana <- function(utc) length(puerta) == 3L &&
  identical(suppressWarnings(format(as.POSIXct(utc, tz = "UTC"), tz = puerta[2], "%H")), puerta[3])
ok("W3 solo de 06:00 a 06:59 en México (12:00 a 12:59 UTC, sin horario de verano); fuera, sale con 0 sin correr",
   length(lineas) == 2L && identical(lineas[2], "Rscript --vanilla scripts/conciliacion_indice_job.R") &&
     identical(puerta[2], "America/Mexico_City") &&
     en_ventana("2026-12-14 12:00:00") && en_ventana("2026-12-14 12:59:59") && en_ventana("2026-07-14 12:30:00") &&
     !en_ventana("2026-12-14 11:59:59") && !en_ventana("2026-12-14 13:00:00") && !en_ventana("2026-12-14 06:30:00"))
ok("W4 el bucket de prod por env, ningún secreto en el paso y el único rol OIDC es el de avisos",
   identical(conc$env$S3_BUCKET, "antiguedad-rds-prod") && !any(grepl("secrets\\.", unlist(conc$env %||% list()))) &&
     { aws <- Filter(function(s) grepl("configure-aws-credentials", s$uses %||% ""), pasos)
       length(aws) == 1L && grepl(":role/hopdesk-avisos-github$", aws[[1]]$with$`role-to-assume`) })
# continue-on-error would hide a step that always fails for a missing package.
paq <- Filter(function(s) grepl("setup-r-dependencies", s$uses %||% ""), pasos)[[1]]$with$packages
ok("W5 el job instala cada paquete que carga el script",
   all(paste0("any::", c("dplyr", "tibble", "jsonlite", "aws.s3", "httr", "uuid", "digest", "openssl")) %in%
         trimws(strsplit(paq, "\n", fixed = TRUE)[[1]])))

s3_memoria_restaurar()
cat(sprintf("\nT166b conciliación: %d PASS / %d FAIL\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
