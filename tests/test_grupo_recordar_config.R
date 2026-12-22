# =============================================================================
# tests/test_grupo_recordar_config.R
# Panorama «recordar requisiciones»: two group_config.rds fields,
# req_recordar_dias (every how many days a stalled requisition comes back)
# and panorama_antes_max (how many seen items «Antes» shows). Pinned:
#   1  the empty schema carries both, NA = the default;
#   2  an older file (without them) is completed with NA;
#   3  .group_config_rebase(): one session's change to each survives another
#      session's change to the group name, and an unchanged field stays S3's.
# Run from project root:  Rscript tests/test_grupo_recordar_config.R
# =============================================================================
cat("=== test_grupo_recordar_config ===\n\n")
source("tests/helpers/s3_memoria.R")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

CID <- "acme"
KEY <- paste0(CID, "/", S3_KEYS$group_config)
leer <- function() get(KEY, envir = .mem)
guardar <- function(nuevo, base)
  suppressMessages(modificar_group_config(function(fresco) .group_config_rebase(nuevo, base, fresco), CID))

# 1. schema
s <- .schema_group_config()
ok("1a schema has req_recordar_dias = NA_integer_", identical(s[["req_recordar_dias"]], NA_integer_))
ok("1b schema has panorama_antes_max = NA_integer_", identical(s[["panorama_antes_max"]], NA_integer_))

# 1c. cfg$x matches partially: no field of the schema may be a prefix of
# another (cfg$tema would read opciones_tema's sibling, cfg$req_recordar a
# later req_recordar_dias_x...). Watched for the whole schema.
nm <- names(s)
pref <- unlist(lapply(nm, function(a) { o <- setdiff(nm, a); o[startsWith(o, a)] }))
# The one pair that predates this guard (T138): req_aprobacion is always
# there (.group_config_completar), so cfg$req_aprobacion is exact. Nothing new.
pref <- setdiff(pref, "req_aprobacion_desde")
ok("1c no field of group_config is a prefix of another (save T138's pair)", !length(pref))
if (length(pref)) cat("   prefijos:", pref, "\n")

# 2. an older file
viejo <- list(group_name = "Grupo Acme", moneda_base = "MXN")
c2 <- .group_config_completar(viejo)
ok("2a older file completed: req_recordar_dias NA", identical(c2[["req_recordar_dias"]], NA_integer_))
ok("2b older file completed: panorama_antes_max NA", identical(c2[["panorama_antes_max"]], NA_integer_))

# 3. rebase: three sessions from the same copy
s3_memoria_reset()
assign(KEY, viejo, envir = .mem)
base <- .group_config_completar(viejo)
a <- base; a$req_recordar_dias <- 15L
b <- base; b$panorama_antes_max <- 8L
c <- base; c$group_name <- "Acme Nuevo"
guardar(a, base); guardar(b, base); guardar(c, base)
f <- leer()
ok("3a req_recordar_dias survives the other saves", identical(f[["req_recordar_dias"]], 15L))
ok("3b panorama_antes_max survives the other saves", identical(f[["panorama_antes_max"]], 8L))
ok("3c group name survives too", identical(f[["group_name"]], "Acme Nuevo"))
# a session that did not touch them leaves S3's value
d <- .group_config_completar(f); d$moneda_base <- "USD"
guardar(d, .group_config_completar(viejo))
ok("3d untouched field keeps S3's value", identical(leer()[["req_recordar_dias"]], 15L))
# back to the default
e0 <- .group_config_completar(leer()); e <- e0; e$panorama_antes_max <- NA_integer_
guardar(e, e0)
ok("3e NA (default) is saved", identical(leer()[["panorama_antes_max"]], NA_integer_))

cat(sprintf("\n=== %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
