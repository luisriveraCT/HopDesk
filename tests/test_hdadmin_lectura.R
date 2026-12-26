# =============================================================================
# tests/test_hdadmin_lectura.R
# CM13 (2026-11-04): the hd-admin control-plane tables (client registry,
# client requests, hop requests and grants, invites, staff notifications,
# emergency locks) were read with an empty-table fallback and saved with
# aws.s3::s3saveRDS() over that copy, outside the .s3_write net. Approving a
# client request with S3 unreachable left the registry with that one client.
# Now every change runs through modificar_hd_admin(): strict read, the change
# on S3's current table, .s3_write (net included).
# For each table: a failed read writes nothing; two sessions lose no rows.
#
# Run from project root:  Rscript tests/test_hdadmin_lectura.R
# =============================================================================
cat("=== test_hdadmin_lectura ===\n\n")
source("tests/helpers/s3_memoria.R")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", e$message); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}
falla <- function(expr) inherits(tryCatch({ force(expr); NULL }, error = function(e) e), "error")
fuente <- function(f) { x <- readLines(f, warn = FALSE); x[!grepl("^\\s*#", x)] }

# ── 1. Client registry ────────────────────────────────────────────────────────
k_reg <- "hd-admin/client_registry.rds"
cliente <- function(cid, users = 0L)
  data.frame(client_id = cid, display_name = toupper(cid), max_users = 5L, current_users = users,
             contact_email = NA_character_, status = "active", created_at = "2026-01-01",
             created_by = "t", stringsAsFactors = FALSE)
registro <- function(...) do.call(rbind, lapply(c(...), cliente))

# 1a. A failed read writes nothing (it wrote a one-client registry)
s3_memoria_reset()
assign(k_reg, registro("networks", "hopdesk", "tesoreria"), envir = .mem)
.mem_falla <- k_reg
ok("registry, failed read: modificar stops",
   falla(modificar_client_registry(function(r) rbind(r, cliente("nuevo")))))
ok("registry, failed read: nothing written", .mem_escrituras == 0L)
ok("registry, failed read: strict read stops too",
   falla(leer_hd_admin("client_registry.rds", .schema_client_registry)))

# 1b. Two sessions: the change runs on S3's table, not on a stale copy
s3_memoria_reset()
assign(k_reg, registro("networks", "hopdesk"), envir = .mem)
viejo <- read_client_registry()                       # session A reads
modificar_client_registry(function(r) rbind(r, cliente("tesoreria")))   # session B adds
modificar_client_registry(function(r) rbind(r, cliente("acme")))        # A adds on fresh
r <- get(k_reg, envir = .mem)
ok("registry, two sessions: both new clients kept",
   identical(sort(r$client_id), c("acme", "hopdesk", "networks", "tesoreria")))

# 1c. The registry only grows: a write that drops clients is refused
ok("registry is in .S3_SOLO_CRECEN", "client_registry.rds" %in% .S3_SOLO_CRECEN())
n0 <- .mem_escrituras
ok("registry, dropping a client is refused",
   falla(modificar_client_registry(function(r) r[r$client_id != "acme", , drop = FALSE])))
ok("... and nothing written", .mem_escrituras == n0 && nrow(get(k_reg, envir = .mem)) == 4L)

# 1d. Columns the schema does not list survive a change
s3_memoria_reset()
extra <- registro("networks"); extra$erp <- "sap"
assign(k_reg, extra, envir = .mem)
modificar_client_registry(function(r) { r$max_users <- 9L; r })
ok("registry, a column outside the schema is kept", identical(get(k_reg, envir = .mem)$erp, "sap"))

# 1e. update_client_user_count(): failed registry read -> nothing written
s3_memoria_reset()
assign(k_reg, registro("networks", "hopdesk"), envir = .mem)
assign("networks/usuarios.rds", data.frame(username = c("a", "b"), deleted = FALSE), envir = .mem)
.mem_falla <- k_reg
r <- update_client_user_count("networks")
ok("user count, failed read: FALSE and nothing written", identical(r, FALSE) && .mem_escrituras == 0L)
.mem_falla <- character()
r <- update_client_user_count("networks")
reg <- get(k_reg, envir = .mem)
ok("user count: updates the client on S3, keeps the other",
   isTRUE(r) && reg$current_users[reg$client_id == "networks"] == 2L && nrow(reg) == 2L)

# 1f. Nothing writes the registry outside modificar_client_registry()
codigo <- unlist(lapply(c("app.R", list.files("R", "\\.R$", recursive = TRUE, full.names = TRUE)), fuente))
ok("no write_client_registry() left", !any(grepl("write_client_registry(", codigo, fixed = TRUE)))
ok("no direct s3saveRDS on hd-admin/client_registry.rds outside the dev-bucket copy",
   sum(grepl("s3saveRDS\\(.*hd-admin/client_registry\\.rds", codigo)) <= 1L)

# ── 2. Hop grants (accesos de salto) ──────────────────────────────────────────
k_hg <- "hd-admin/hop_grants.rds"
acceso <- function(id, cid = "networks", revoked = FALSE)
  data.frame(id = id, request_id = NA_character_, grantee = "bunny", client_id = cid,
             granted_by = "luis", granted_at = as.POSIXct("2026-11-01", tz = "UTC"),
             expires_at = as.POSIXct("2026-11-09", tz = "UTC"), revoked = revoked,
             stringsAsFactors = FALSE)

# 2a. A failed read writes nothing, and the caller sees the error (it was a
#     warning, so "Acceso concedido" showed for a grant never saved)
s3_memoria_reset()
assign(k_hg, rbind(acceso("g1"), acceso("g2")), envir = .mem)
.mem_falla <- k_hg
ok("grants, failed read: modificar stops (no silent warning)",
   falla(modificar_hop_grants(function(g) rbind(g, acceso("g3")))))
ok("grants, failed read: nothing written", .mem_escrituras == 0L)

# 2b. Two sessions: a revoke and a new grant from a stale copy both land
s3_memoria_reset()
assign(k_hg, rbind(acceso("g1"), acceso("g2")), envir = .mem)
modificar_hop_grants(function(g) rbind(g, acceso("g3", "hopdesk")))       # session B grants
modificar_hop_grants(function(g) { g$revoked[g$id == "g1"] <- TRUE; g })  # A revokes
g <- get(k_hg, envir = .mem)
ok("grants, two sessions: B's new grant kept", "g3" %in% g$id && nrow(g) == 3L)
ok("grants, two sessions: A's revoke applied", isTRUE(g$revoked[g$id == "g1"]))
ok("grants only grow", "hop_grants.rds" %in% .S3_SOLO_CRECEN() &&
   falla(modificar_hop_grants(function(g) g[g$id != "g2", , drop = FALSE])))
ok("no save_hop_grants() left", !any(grepl("save_hop_grants(", codigo, fixed = TRUE)))

# ── 3. Client requests and hop requests ───────────────────────────────────────
k_cr <- "hd-admin/client_requests.rds"
solicitud <- function(id, cid, status = "pending")
  data.frame(id = id, requested_by = "t", client_id_proposed = cid, display_name = cid,
             contact_email = NA_character_, max_users = 5L, notes = "", status = status,
             requested_at = "2026-11-01", reviewed_by = NA_character_, reviewed_at = NA_character_,
             rejection_reason = NA_character_, stringsAsFactors = FALSE)
s3_memoria_reset()
assign(k_cr, rbind(solicitud("r1", "acme"), solicitud("r2", "beta")), envir = .mem)
.mem_falla <- k_cr
ok("client requests, failed read: nothing written",
   falla(modificar_client_requests(function(r) rbind(r, solicitud("r3", "gama")))) && .mem_escrituras == 0L)
.mem_falla <- character()
modificar_client_requests(function(r) rbind(r, solicitud("r3", "gama")))           # B adds
modificar_client_requests(function(r) { r$status[r$id == "r1"] <- "rejected"; r }) # A rejects
r <- get(k_cr, envir = .mem)
ok("client requests, two sessions: B's request and A's rejection both kept",
   nrow(r) == 3L && identical(r$status[r$id == "r1"], "rejected"))

k_hr <- "hd-admin/hop_requests.rds"
pedido <- data.frame(id = "h1", requester = "bunny", requester_name = "Bunny",
                     clients_json = '["networks","hopdesk"]',
                     decisions_json = '{"networks":"pending","hopdesk":"pending"}',
                     message = "", requested_at = as.POSIXct("2026-11-01", tz = "UTC"),
                     status = "pending", stringsAsFactors = FALSE)
s3_memoria_reset()
assign(k_hr, pedido, envir = .mem)
.mem_falla <- k_hr
ok("hop requests, failed read: nothing written",
   falla(modificar_hop_requests(function(r) hop_request_decidir(r, "h1", "networks",
                                 c("networks", "hopdesk"), "approved")$requests)) && .mem_escrituras == 0L)
.mem_falla <- character()
# Two principals decide the two clients of one request from the same stale
# copy: each decision is applied to S3's current request, so both stay.
cl <- c("networks", "hopdesk")
d1 <- NULL; d2 <- NULL
modificar_hop_requests(function(r) { x <- hop_request_decidir(r, "h1", "networks", cl, "approved"); d1 <<- x; x$requests })
modificar_hop_requests(function(r) { x <- hop_request_decidir(r, "h1", "hopdesk", cl, "denied");  d2 <<- x; x$requests })
h <- get(k_hr, envir = .mem)
dec <- jsonlite::fromJSON(h$decisions_json)
ok("hop requests, two principals: both decisions kept",
   identical(dec$networks, "approved") && identical(dec$hopdesk, "denied"))
ok("hop requests: resolved only once all clients are decided",
   !d1$all_done && d2$all_done && identical(h$status, "resolved"))
ok("no write_client_requests()/save_hop_requests() left",
   !any(grepl("write_client_requests\\(|save_hop_requests\\(", codigo)))

# ── 4. Pending invites ────────────────────────────────────────────────────────
k_inv <- "hd-admin/pending_invites.rds"
invitacion <- function(tok, status = "pending", exp = "2099-01-01T00:00:00Z")
  data.frame(token = tok, email = paste0(tok, "@x.mx"), display_name = tok, client_id = "networks",
             tier = "finance", invited_by = "luis", created_at = "2026-11-01T00:00:00Z",
             expires_at = exp, accepted_at = NA_character_, status = status, multifirma = NA_character_,
             stringsAsFactors = FALSE)
s3_memoria_reset()
assign(k_inv, rbind(invitacion("t1"), invitacion("t2")), envir = .mem)
.mem_falla <- k_inv
ok("invites, failed read: create_invite writes nothing",
   falla(create_invite("n@x.mx", "Nuevo", "networks", "finance", "luis")) && .mem_escrituras == 0L)
ok("invites, failed read: accept_invite writes nothing",
   falla(accept_invite("t1")) && .mem_escrituras == 0L)
.mem_falla <- character()
viejo <- read_pending_invites()                       # session A's copy
tok <- create_invite("n@x.mx", "Nuevo", "networks", "finance", "luis")   # session B
accept_invite("t1")                                   # A accepts on fresh
inv <- get(k_inv, envir = .mem)
ok("invites, two sessions: B's new invite and A's acceptance both kept",
   nrow(inv) == 3L && tok %in% inv$token && identical(inv$status[inv$token == "t1"], "accepted"))
ok("accept_invite: FALSE for an unknown token, nothing written",
   { n0 <- .mem_escrituras; identical(accept_invite("nope"), FALSE) && .mem_escrituras == n0 })
assign(k_inv, rbind(get(k_inv, envir = .mem), invitacion("t9", exp = "2020-01-01T00:00:00Z")), envir = .mem)
s3_memoria_reset_caches <- function()
  for (env in list(.s3_preload_cache, .s3_missing_cache)) rm(list = ls(env), envir = env)
s3_memoria_reset_caches()
ok("resolve_invite: an expired invite is marked expired on S3, others kept",
   is.null(resolve_invite("t9")) &&
   identical(get(k_inv, envir = .mem)$status[get(k_inv, envir = .mem)$token == "t9"], "expired") &&
   nrow(get(k_inv, envir = .mem)) == 4L)
ok("no write_pending_invites() left", !any(grepl("write_pending_invites(", codigo, fixed = TRUE)))

# ── 5. Staff notifications ────────────────────────────────────────────────────
k_nt <- "hd-admin/notifications.rds"
aviso <- function(id, read_by = "[]")
  data.frame(id = id, type = "hop_request", client_id = "hd-admin", message = id,
             created_at = "2026-11-01", read_by = read_by, metadata = "{}", stringsAsFactors = FALSE)
s3_memoria_reset()
assign(k_nt, rbind(aviso("n1"), aviso("n2")), envir = .mem)
.mem_falla <- k_nt
ok("notifications, failed read: append writes nothing (and says FALSE)",
   identical(append_hd_notification("x", "hd-admin", "m"), FALSE) && .mem_escrituras == 0L)
.mem_falla <- character()
append_hd_notification("x", "hd-admin", "nueva")                                       # B
modificar_hd_notifications(function(n) hd_notifications_marcar_leidas(n, "luis", "n1"))  # A
n <- get(k_nt, envir = .mem)
ok("notifications, two sessions: B's new one and A's read mark both kept",
   nrow(n) == 3L && "luis" %in% jsonlite::fromJSON(n$read_by[n$id == "n1"]))
modificar_hd_notifications(function(n) hd_notifications_marcar_leidas(n, "luis"))
n <- get(k_nt, envir = .mem)
ok("mark all read: every notification, no duplicate reader",
   all(vapply(n$read_by, function(x) sum(jsonlite::fromJSON(x) == "luis") == 1L, logical(1))))
ok("no write_hd_notifications() left", !any(grepl("write_hd_notifications(", codigo, fixed = TRUE)))

# ── 6. Emergency locks ────────────────────────────────────────────────────────
k_lk <- "hd-admin/emergency_lock.rds"
candado <- function(u) data.frame(username = u, locked_at = as.POSIXct("2026-11-01", tz = "UTC"),
                                  locked_by = "luis", reason = "r", stringsAsFactors = FALSE)
s3_memoria_reset()
assign(k_lk, rbind(candado("ana"), candado("beto")), envir = .mem)
.mem_falla <- k_lk
ok("locks, failed read: an unlock writes nothing (it could drop every other lock)",
   falla(modificar_emergency_lock(function(l) l[l$username != "ana", , drop = FALSE])) &&
   .mem_escrituras == 0L)
.mem_falla <- character()
modificar_emergency_lock(function(l) rbind(l, candado("caro")))                  # B locks
modificar_emergency_lock(function(l) l[l$username != "ana", , drop = FALSE])     # A unlocks
l <- get(k_lk, envir = .mem)
ok("locks, two sessions: B's lock kept, only A's user unlocked",
   identical(sort(l$username), c("beto", "caro")))
modificar_emergency_lock(function(l) l[0, , drop = FALSE])
ok("locks: unlocking the last one is allowed (outside the net, by design)",
   nrow(get(k_lk, envir = .mem)) == 0L)
ok("no write_emergency_lock() left", !any(grepl("write_emergency_lock(", codigo, fixed = TRUE)))

# ── 7. Appending rows the way the module builds them ─────────────────────────
# The module's new rows carry <json> values (jsonlite::toJSON) and S3's
# table may have columns they do not: dplyr::bind_rows refused both.
s3_memoria_reset()
assign(k_hr, pedido, envir = .mem)
nuevo_hr <- data.frame(id = "h2", requester = "bunny", requester_name = "Bunny",
                       clients_json = jsonlite::toJSON(c("networks"), auto_unbox = FALSE),
                       decisions_json = jsonlite::toJSON(list(networks = "pending"), auto_unbox = TRUE),
                       message = "", requested_at = Sys.time(), status = "pending", stringsAsFactors = FALSE)
ok("hop request with <json> values appends",
   !falla(modificar_hop_requests(function(r) .hd_admin_agregar(r, nuevo_hr))) &&
   nrow(get(k_hr, envir = .mem)) == 2L && is.character(get(k_hr, envir = .mem)$clients_json))
extra <- registro("networks"); extra$erp <- "sap"
assign(k_reg, extra, envir = .mem)
ok("a new client appends to a registry with an extra column",
   !falla(modificar_client_registry(function(r) .hd_admin_agregar(r, cliente("acme")))) &&
   identical(get(k_reg, envir = .mem)$erp, c("sap", NA)))

# ── 8. No direct s3saveRDS on any hd-admin table but the dev-bucket copy ──────
directos <- grep("s3saveRDS\\(.*hd-admin/(client_registry|client_requests|notifications|pending_invites|emergency_lock|hop_)",
                 codigo, value = TRUE)
ok("only global.R's dev-bucket copy still writes an hd-admin table directly", length(directos) <= 1L)

s3_memoria_restaurar()
cat("\n=== results:", .pass, "passed,", .fail, "failed ===\n")
if (.fail > 0L) quit(status = 1L)
