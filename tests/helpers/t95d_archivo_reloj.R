# =============================================================================
# tests/helpers/t95d_archivo_reloj.R
# T95d: the Saturday archive under a simulated clock. Run by
# tests/test_t95d_archivo_anual.R through correr_con_reloj() at
# 2028-02-10 07:00 Mexico time: the job's "archivo" mode takes the time from
# Sys.time() (no `ahora` passed), as in the real cron. The live window then
# starts 2027-01-10 00:00 Mexico.
# Prints PASS/FAIL lines; exits 1 on a failure.
# =============================================================================
source("tests/helpers/avisos_job_fixture.R")
.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  r <- tryCatch(isTRUE(expr), error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (r) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L } else { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
MX <- function(x) as.POSIXct(x, tz = "America/Mexico_City")
AV <- "acme/avisos/avisos.rds"
H  <- function(a) paste0("acme/avisos/historial/", a, ".rds")
titulos <- function(k) if (exists(k, envir = .mem)) sort(get(k, envir = .mem)$titulo) else character()
fx_reset()
for (x in list(
  list("a-dic26",      vence = MX("2026-12-15 12:00")),
  list("b-fin-de-anio", vence = MX("2026-12-31 23:30")),   # 2027-01-01 05:30 UTC: Mexico's year is 2026
  list("c-ene27",      vence = MX("2027-01-05 12:00")),
  list("d-mar27",      vence = MX("2027-03-01 12:00")),   # inside the window: stays
  list("f-sin-fin",    vence = NA)))                      # a live publication with no end: never
  avisos_agregar("acme", list(tipo = "automatico", titulo = x[[1]], vence = x$vence))
d <- get(AV, envir = .mem)
ret <- d[rep(which(d$titulo == "f-sin-fin"), 2L), , drop = FALSE]   # two withdrawn ones, no vence
ret$id <- c("e-ret", "g-ret"); ret$titulo <- c("e-retirado-nov26", "g-retirado-jun27"); ret$retirado <- TRUE
ret$retirado_en <- as.POSIXct(c("2026-11-01 12:00", "2027-06-01 12:00"), tz = "UTC")
d <- dplyr::bind_rows(d, ret)
assign(AV, d, envir = .mem)
total0 <- nrow(d)
cat("reloj:", format(Sys.time(), "%Y-%m-%d %H:%M %Z", tz = "America/Mexico_City"), "\n")

l <- job_correr("archivo", FALSE)
ok("R1 el modo archivo con el reloj simulado archiva 4: lo cerrado hace más de 13 meses", fx_cuenta(l, "archivados") == 4L)
ok("R2 historial/2026.rds: lo de dic-2026, el del 31/12 a las 23:30 de México y el retirado de nov-2026",
   identical(titulos(H("2026")), c("a-dic26", "b-fin-de-anio", "e-retirado-nov26")))
ok("R3 historial/2027.rds: lo de enero de 2027 (antes del inicio de la ventana)", identical(titulos(H("2027")), "c-ene27"))
ok("R4 se quedan vivos: el de marzo de 2027, la publicación sin fin y el retirado de junio de 2027",
   identical(titulos(AV), c("d-mar27", "f-sin-fin", "g-retirado-jun27")))
ok("R5 nada se pierde: vivo + historial = lo de antes", nrow(get(AV, envir = .mem)) +
     nrow(get(H("2026"), envir = .mem)) + nrow(get(H("2027"), envir = .mem)) == total0)
ok("R6 no escribe avisos/archivo/ (la regla vieja)", !any(grepl("^acme/avisos/archivo/", ls(.mem))))
l2 <- job_correr("archivo", FALSE)
ok("R7 la segunda corrida no archiva ni duplica nada",
   fx_cuenta(l2, "archivados") == 0L && nrow(get(H("2026"), envir = .mem)) == 3L)
ok("R8 avisos_historial_anios(): los dos años, sin repetir", {
  h <- avisos_historial_anios("acme"); nrow(h) == 4L && !anyDuplicated(h$id) &&
    identical(avisos_historial_anios_lista("acme"), c("2027", "2026"))
})
cat(sprintf("=== results: %d passed, %d failed ===\n", .pass, .fail))
quit(status = if (.fail > 0L) 1L else 0L)
