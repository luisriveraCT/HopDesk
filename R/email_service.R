# =============================================================================
# R/email_service.R
# Thin wrapper around the Resend API for transactional email.
#
# Never throws — all failures are queued to hd-admin/email_queue.rds for
# manual retry via the "Cola de emails" panel in tiers_module.R.
#
# Environment variables:
#   RESEND_API_KEY    — a real key starts with "re_". The literal "sandbox"
#                       skips delivery and reports success (dev mode). An
#                       EMPTY or malformed value is NOT sandbox: it is a
#                       misconfiguration, and send_email() now reports
#                       failure so the caller can say so out loud instead of
#                       silently dropping real invitations on the floor.
#   RESEND_FROM_EMAIL — sender address on a domain verified in Resend,
#                       e.g. noreply@send.hopdesk.mx
#
# See docs/EMAIL_SERVICE_RUNBOOK.md for the full enable/pay/verify procedure.
# =============================================================================

.RESEND_ENDPOINT <- "https://api.resend.com/emails"
# Resend refuses an e-mail over 40 MB, attachments counted after their Base64
# encoding: the JSON body is measured before it is posted.
.RESEND_MAX_BYTES <- 40 * 1024^2

# ── Configuration status ──────────────────────────────────────────────────────
# Single source of truth for "is email actually live?". Used by send_email()
# and by the status badge in the Invitaciones tab so an operator can see the
# mode BEFORE sending an invitation rather than discovering it afterwards.
email_service_status <- function() {
  api_key   <- trimws(Sys.getenv("RESEND_API_KEY"))
  from_addr <- trimws(Sys.getenv("RESEND_FROM_EMAIL"))
  if (!nzchar(from_addr)) from_addr <- "noreply@mail.hopdesk.app"

  # Gmail shows the local part of the address as the sender name when the From
  # header carries no display name -- the 2026-10-27 test landed in the inbox
  # as a bare "onboarding". A display name makes the invitation read as coming
  # from HopDesk, which is also what keeps people from reporting it as phishing.
  from_name <- trimws(Sys.getenv("RESEND_FROM_NAME"))
  if (!nzchar(from_name)) from_name <- "HopDesk"

  # NO Reply-To header, by decision (2026-10-28). Not an oversight, and not a
  # knob left at its default -- the mechanism is gone on purpose, so don't
  # "restore" it:
  #
  #   * hopdesk.app has no MX record at all (checked against 1.1.1.1), so no
  #     address on the domain can receive anything.
  #   * Pointing replies at a corporate mailbox exposes that mailbox to every
  #     invitee, which is what got reported.
  #   * Pointing them at the inviter publishes a staff address to people who
  #     are not users yet. These invitations go to employees who are being
  #     given controlled access; the mail already names who invited them, and
  #     they can reach that person through the channels they already use.
  #
  # If a reply address is ever wanted, it needs a mailbox that exists first:
  # Porkbun forwarding (MX fwd1/fwd2.porkbun.com at the apex) or Resend
  # inbound. See docs/EMAIL_SERVICE_RUNBOOK.md.

  mode <- if (!nzchar(api_key)) {
    "unconfigured"
  } else if (tolower(api_key) == "sandbox") {
    "sandbox"
  } else if (!grepl("^re_", api_key)) {
    "invalid"
  } else {
    "live"
  }

  list(
    mode        = mode,
    live        = identical(mode, "live"),
    from        = from_addr,
    from_name   = from_name,
    # RFC 5322 display-name form, which is what actually goes on the wire.
    from_header = sprintf('%s <%s>', from_name, from_addr),
    label   = tr(paste0("niveles.correo.estado.", mode)),
    detail  = tr(paste0("niveles.correo.estado.", mode, ".detalle"), nombre = from_name, correo = from_addr)
  )
}

# ── Schema ───────────────────────────────────────────────────────────────────
.schema_email_queue <- function() {
  data.frame(
    id          = character(),
    to          = character(),
    subject     = character(),
    html        = character(),
    queued_at   = character(),
    last_tried  = character(),
    attempts    = integer(),
    last_error  = character(),
    status      = character(),   # "pending", "sent", "failed"
    stringsAsFactors = FALSE
  )
}

# ── Queue helpers ─────────────────────────────────────────────────────────────
# Strict (CM18): a failed read stop()s. It used to come back empty and the
# next save (s3saveRDS, outside the net) left a queue holding only its own
# row: every other pending invitation was lost.
read_email_queue <- function() leer_hd_admin("email_queue.rds", .schema_email_queue)

# cambio(queue) -> queue, on S3's current queue; a failed read or write stop()s.
modificar_email_queue <- function(cambio) modificar_hd_admin("email_queue.rds", .schema_email_queue, cambio)

# Applies `cambios` (list of list(id, status, last_error)) to the queue rows
# with those ids, on S3's current queue, one more attempt each.
.email_queue_marcar <- function(cambios, now) {
  modificar_email_queue(function(q) {
    for (x in cambios) {
      i <- which(q$id == x$id)
      if (!length(i)) next
      q$last_tried[i] <- now
      q$attempts[i]   <- ifelse(is.na(q$attempts[i]), 0L, q$attempts[i]) + 1L
      q$status[i]     <- x$status
      q$last_error[i] <- x$last_error
    }
    q
  })
}

.enqueue_email <- function(to, subject, html, error = NA_character_) {
  now <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  new_row <- data.frame(
    id         = paste0("eq_", format(Sys.time(), "%Y%m%d%H%M%S"), "_",
                        substr(digest::digest(paste(to, subject, now)), 1, 6)),
    to         = to,
    subject    = subject,
    html       = html,
    queued_at  = now,
    last_tried = NA_character_,
    attempts   = 0L,
    last_error = error %||% NA_character_,
    status     = "pending",
    stringsAsFactors = FALSE
  )
  # The send already failed and the caller says so; a queue that can't be
  # saved is only logged (this function never throws).
  guardado <- tryCatch({ modificar_email_queue(function(q) .hd_admin_agregar(q, new_row)); TRUE },
                       error = function(e) { message("[EMAIL] Could not persist queue: ", e$message); FALSE })
  if (guardado) message("[EMAIL] Queued (", to, "): ", subject)
}

# ── Payload ──────────────────────────────────────────────────────────────────
# Builds the JSON body Resend expects. Split out of send_email() so it can be
# asserted in tests WITHOUT hitting the network -- the bug below was invisible
# to the whole suite precisely because sandbox mode never serialises anything.
#
# `to = list(to)` produced {"to":[["x@y.com"]]} -- a nested array -- because
# with auto_unbox = FALSE the inner length-1 character vector ALREADY becomes
# an array, and list() wrapped it a second time. Resend answers
# 422 "The `to` field must be a `string`" and NOTHING would have been
# delivered in production. I() marks the vector as-is, giving {"to":["x@y.com"]},
# which is what the API documents (string or array of strings).
# `adjuntos`: NULL, or a list of list(nombre, bytes = raw), sent as Base64.
.resend_body <- function(from_header, to, subject, html, adjuntos = NULL) {
  payload <- list(
    from    = jsonlite::unbox(from_header),
    to      = I(to),
    subject = jsonlite::unbox(subject),
    html    = jsonlite::unbox(html),
    # HTML-only messages score worse with spam filters than multipart ones,
    # and some corporate clients render the plain part only. Derived from the
    # HTML so the two can never drift apart.
    text    = jsonlite::unbox(.html_to_text(html))
  )
  if (length(adjuntos))
    payload$attachments <- lapply(adjuntos, function(a)
      list(filename = jsonlite::unbox(a$nombre), content = jsonlite::unbox(openssl::base64_encode(a$bytes))))
  # No reply_to key: see email_service_status() for why there is no Reply-To.
  jsonlite::toJSON(payload, auto_unbox = FALSE)
}

# ── HTML → texto plano ────────────────────────────────────────────────────────
# Deliberately small: these are our own four templates, not arbitrary HTML.
# The one thing it must not do is lose the link -- an invitation whose plain
# part has no URL is useless to anyone reading the text alternative.
.html_to_text <- function(html) {
  x <- html %||% ""
  # Surface each anchor's href next to its label before the tags are stripped.
  # (?s) is load-bearing: our templates put the href and the link label on
  # separate lines, and without it `.` stops at the newline, the match fails,
  # and the <a> tag is later stripped WITH the URL inside it -- a plain-text
  # invitation with no link at all.
  x <- gsub('(?s)<a[^>]*href="([^"]*)"[^>]*>(.*?)</a>', '\\2: \\1', x, perl = TRUE)
  # The captured label keeps the newlines the template indents it with, which
  # would otherwise orphan the URL on its own line under a stray colon:
  #   Activar mi cuenta
  #   : https://...
  x <- gsub('[[:space:]]*\n[[:space:]]*:[ \t]*', ': ', x, perl = TRUE)
  x <- gsub("<br[^>]*>|</p>|</div>|</tr>|</h[1-6]>", "\n", x, perl = TRUE)
  x <- gsub("</td>", " ", x, perl = TRUE)
  x <- gsub("<[^>]+>", "", x, perl = TRUE)
  # Entities our templates actually emit, plus the always-present ampersand.
  ents <- c("&nbsp;" = " ", "&aacute;" = "a", "&eacute;" = "e", "&iacute;" = "i",
            "&oacute;" = "o", "&uacute;" = "u", "&ntilde;" = "n", "&Aacute;" = "A",
            "&quot;" = '"', "&#39;" = "'", "&lt;" = "<", "&gt;" = ">", "&amp;" = "&")
  for (e in names(ents)) x <- gsub(e, ents[[e]], x, fixed = TRUE)
  # Drop the numeric entities used for the emoji/warning glyphs in the headers.
  x <- gsub("&#[0-9]+;", "", x, perl = TRUE)
  x <- gsub("[ \t]+", " ", x, perl = TRUE)
  x <- gsub(" *\n[ \n]*", "\n", x, perl = TRUE)
  trimws(x)
}

# ── Core send ────────────────────────────────────────────────────────────────
# Returns TRUE on success, or FALSE carrying an "error" attribute on failure.
# Never throws. On failure, queues for retry.
#
# Callers that report to a human MUST branch on the return value. Before
# 2026-09-30 an empty RESEND_API_KEY was silently treated as sandbox, so the
# Invitaciones tab said "Invitación enviada" for a mail that was never sent
# and never queued. Only the literal "sandbox" claims success now.
#
# `adjuntos` (list(nombre, bytes) each): an e-mail with files is NEVER queued
# (the queue lives in S3, and a file must not), and one over Resend's 40 MB
# is refused before it is posted.
send_email <- function(to, subject, html, queue_on_fail = TRUE, adjuntos = NULL) {
  if (length(adjuntos)) queue_on_fail <- FALSE
  status    <- email_service_status()
  api_key   <- trimws(Sys.getenv("RESEND_API_KEY"))

  # T124: `to` may be several addresses of ONE person (the weekly email to a
  # user's main and other e-mails): still ONE message (all in "To"), ONE
  # result. A queued row keeps them comma-joined, read back here on retry.
  # An invalid one is dropped (logged); none valid = refused, as before.
  to <- unique(tolower(trimws(unlist(strsplit(as.character(to %||% ""), ",", fixed = TRUE)))))
  if (!length(to)) to <- ""
  valido <- grepl("^[^@[:space:]]+@[^@[:space:]]+\\.[^@[:space:]]+$", to)
  for (x in to[!valido]) message("[EMAIL] Refused: invalid recipient '", x, "'")
  if (!any(valido))
    return(structure(FALSE, error = tr("niveles.correo.error.destinatario", correo = to[1])))
  to <- to[valido]
  para <- paste(to, collapse = ",")

  # Sandbox mode: log and return success without hitting the API
  if (identical(status$mode, "sandbox")) {
    message("[EMAIL][SANDBOX] To: ", para, " | Subject: ", subject,
            if (length(adjuntos)) paste0(" | ", length(adjuntos), " adjunto(s)") else "")
    return(TRUE)
  }

  # Not configured / malformed key: do NOT pretend. Queue so nothing is lost
  # and the operator can retry from the "Cola de emails" panel once the key
  # is in place.
  if (!identical(status$mode, "live")) {
    message("[EMAIL] Not sent (", status$mode, "): ", status$detail)
    if (queue_on_fail) .enqueue_email(para, subject, html, error = status$detail)
    return(structure(FALSE, error = status$detail))
  }

  body <- .resend_body(status$from_header, to, subject, html, adjuntos)
  if (nchar(body, type = "bytes") > .RESEND_MAX_BYTES) {
    message("[EMAIL] Refused: over Resend's size limit: ", subject)
    return(structure(FALSE, error = tr("niveles.correo.error.grande")))
  }

  result <- tryCatch({
    resp <- httr::POST(
      url    = .RESEND_ENDPOINT,
      httr::add_headers(
        Authorization  = paste("Bearer", api_key),
        `Content-Type` = "application/json"
      ),
      body   = body,
      encode = "raw"
    )
    # NOT named `status` — that would clobber the email_service_status() list
    # in this frame, since tryCatch evaluates its expr in the caller's env.
    http_status <- httr::status_code(resp)
    if (http_status %in% c(200L, 201L)) {
      # Resend devuelve un id por mensaje. Es la ÚNICA forma de correlacionar
      # "la app dice que lo mandó" con lo que el panel de Resend reporta como
      # entregado o rebotado: un 200 significa "lo acepté", no "llegó".
      # Sin esto, un "no me llegó nada" no se puede investigar.
      sent_id <- tryCatch(
        jsonlite::fromJSON(httr::content(resp, as = "text", encoding = "UTF-8"))$id,
        error = function(e) NULL
      )
      message("[EMAIL] Sent to ", para, " (id ", sent_id %||% "?", "): ", subject)
      structure(TRUE, resend_id = sent_id)
    } else {
      msg <- tryCatch(httr::content(resp, as = "text", encoding = "UTF-8"),
                      error = function(e) as.character(http_status))
      message("[EMAIL] API error (", http_status, "): ", msg)
      list(ok = FALSE, error = paste0("HTTP ", http_status, ": ", msg))
    }
  }, error = function(e) {
    message("[EMAIL] Network error: ", e$message)
    list(ok = FALSE, error = e$message)
  })

  # `result`, no TRUE: devolverlo pelón tiraba el atributo resend_id.
  if (isTRUE(result)) return(result)

  err_msg <- if (is.list(result)) result$error else tr("niveles.correo.error.desconocido")
  if (queue_on_fail) .enqueue_email(para, subject, html, error = err_msg)
  structure(FALSE, error = err_msg)
}

# Human-readable reason for the last failure of a send_email() call.
email_error_of <- function(x) {
  e <- attr(x, "error", exact = TRUE)
  if (is.null(e) || !nzchar(e %||% "")) tr("niveles.correo.error.desconocido") else e
}

# ── Retry a queued email by id ────────────────────────────────────────────────
retry_queued_email <- function(queue_id) {
  q <- read_email_queue()
  idx <- which(q$id == queue_id)
  if (!length(idx)) return(FALSE)

  row <- q[idx[1], ]
  now <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  ok <- send_email(row$to, row$subject, row$html, queue_on_fail = FALSE)

  # The mail went out (or not) whatever happens to this save: a failed save is
  # logged, and the result is still the send's, so it is never re-sent as if
  # it had failed.
  tryCatch(.email_queue_marcar(list(list(
    id = queue_id, status = if (isTRUE(ok)) "sent" else "failed",
    last_error = if (isTRUE(ok)) NA_character_ else email_error_of(ok))), now),
    error = function(e) message("[EMAIL] Could not persist queue: ", e$message))
  isTRUE(ok)
}

# ── Retry every pending/failed email in the queue ─────────────────────────────
# Used by the "Reintentar todo" button after the API key is first installed:
# everything that piled up while email was unconfigured goes out in one go.
# Returns list(sent = <int>, failed = <int>).
retry_all_queued_emails <- function(max_attempts = 5L) {
  q <- read_email_queue()
  idx <- which(!is.na(q$status) & q$status %in% c("pending", "failed") &
               (is.na(q$attempts) | q$attempts < max_attempts))
  if (!length(idx)) return(list(sent = 0L, failed = 0L))

  now <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  sent <- 0L; failed <- 0L; cambios <- list()
  for (i in idx) {
    res <- send_email(q$to[i], q$subject[i], q$html[i], queue_on_fail = FALSE)
    if (isTRUE(res)) sent <- sent + 1L else failed <- failed + 1L
    cambios[[length(cambios) + 1L]] <- list(
      id = q$id[i], status = if (isTRUE(res)) "sent" else "failed",
      last_error = if (isTRUE(res)) NA_character_ else email_error_of(res))
  }
  # On S3's current queue: mail queued by another session meanwhile stays.
  tryCatch(.email_queue_marcar(cambios, now),
           error = function(e) message("[EMAIL] Could not persist queue: ", e$message))
  list(sent = sent, failed = failed)
}

# ── Public app URL ────────────────────────────────────────────────────────────
# Where a link that LEAVES the app must point.
#
# This used to be built, at both call sites, straight from the sender's own
# session$clientData. That is the wrong source: shinyapps.io hands every
# session a per-worker path segment (/Hopdesk/_w_<hex>/) and shinymanager
# appends ?token=/?language= to the address bar. A link assembled from that
# is a link into somebody else's worker, carrying somebody else's auth token
# -- it cannot be mailed to an invitee.
#
# HOPDESK_APP_URL pins the canonical address. It belongs in .Renviron, which
# IS bundled into the shinyapps.io deploy (unlike .Renviron.local). The
# session-derived value stays only as a fallback, now scrubbed.
.normalize_app_url <- function(url) {
  url <- trimws(url %||% "")
  if (!nzchar(url)) return("")
  url <- sub("[?#].*$", "", url)                 # drop query / fragment
  url <- gsub("/_w_[0-9a-fA-F]+(?=/|$)", "", url, perl = TRUE)  # drop worker segment
  sub("/+$", "", url)                            # callers append "/?invite=..."
}

app_public_url <- function(session = NULL) {
  raw <- trimws(Sys.getenv("HOPDESK_APP_URL"))
  # "auto" = derive from this session. It has to be a real word, not an empty
  # value: readRenviron() SKIPS a bare `NAME=` line, so .Renviron.local could
  # not blank out what .Renviron set -- verified 2026-10-27, the production
  # URL leaked into a local run exactly that way. Any override in that file
  # that means "undo this" needs a sentinel, never emptiness.
  pinned <- if (identical(tolower(raw), "auto")) "" else .normalize_app_url(raw)
  if (nzchar(pinned)) return(pinned)
  if (is.null(session)) return("")
  derived <- tryCatch({
    prot <- session$clientData$url_protocol
    host <- session$clientData$url_hostname
    port <- session$clientData$url_port
    path <- session$clientData$url_pathname
    if (!nzchar(host %||% "")) return("")
    if (nzchar(port %||% "") && !port %in% c("80", "443"))
      sprintf("%s//%s:%s%s", prot, host, port, path)
    else
      sprintf("%s//%s%s", prot, host, path)
  }, error = function(e) "")
  .normalize_app_url(derived)
}

# The address an invitee opens. Kept here, beside app_public_url(), so the
# activation page and the mail that advertises it cannot drift apart.
invite_activation_url <- function(token, session = NULL) {
  base <- app_public_url(session)
  if (!nzchar(base)) return("")
  paste0(base, "/?invite=", utils::URLencode(token, reserved = TRUE))
}

# ── Template helpers ──────────────────────────────────────────────────────────
#
# Design constraints these templates are built around, all of them learned the
# hard way by people who ship email:
#
#   * No <style> block, no classes. Several clients strip the <head> entirely
#     (Gmail's webmail keeps it, the Gmail mobile apps historically have not),
#     so every rule is an inline attribute on the element it styles.
#   * No <svg>. Gmail removes SVG outright, so the astrolabe from the login
#     screen cannot travel. It is NOT replaced by a hosted PNG either: images
#     are blocked by default in most clients, so an image-based logo renders
#     as a grey placeholder box on first open -- the worst possible first
#     impression for a message asking you to click a link and type a password.
#     The wordmark is live text, which always renders.
#   * Tables for layout. `display:flex` is not reliable in Outlook's Word
#     rendering engine, and neither is the `font:` shorthand, which is why
#     font-family/size/weight are always written out separately.
#   * Colours are theme roles: every colour is a {{rol}} marker that
#     .email_pintar() resolves with the registry (R/tema_registro.R) when the
#     mail is built -- mail clients do not understand var(). Under Clásico they
#     are today's near-black and gold, so the invitee who lands on the
#     activation page seconds after clicking sees one product, not two. (The
#     login's tagline colour is deliberately dim against that page's grid; at
#     email sizes it is illegible, so the mail's is lighter.)

# htmltools would do this, but these templates are also exercised by tests that
# source R/ without shiny attached, and an invitee's display name is attacker-
# adjacent input: it comes from a form, and whatever it contains is mailed from
# a domain the recipient's provider has been taught to trust.
.email_esc <- function(x) {
  x <- as.character(x %||% "")
  x <- gsub("&", "&amp;",  x, fixed = TRUE)   # first, or it double-escapes
  x <- gsub("<", "&lt;",   x, fixed = TRUE)
  x <- gsub(">", "&gt;",   x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

.EMAIL_SANS <- "font-family:Helvetica,Arial,sans-serif;"

# Turns every {{rol}} marker of a finished mail into the theme's hex (mail
# clients do not understand var(), so the colour is resolved here, in R).
# `tema` NULL is the default theme: mail follows the CLIENT's theme, never a
# user's preference, and until clients have one (TEMA stage 5) that is Clásico.
# The one copy of that lives in the registry: tema_pintar().
.email_pintar <- function(html, tema = NULL) tema_pintar(html, tema)

# Dictionary text for a mail (niveles.correo.*): the values are escaped before
# they go in, so a name can never inject markup, and **this** is set in bold.
# `idioma` NULL is the active language (hd_idioma()); a caller that knows the
# recipient's language passes it.
.email_t <- function(clave, idioma = NULL, ...) {
  vars <- lapply(list(...), function(v) if (is.character(v)) .email_esc(v) else v)
  txt <- do.call(tr, c(list(paste0("niveles.correo.", clave)), vars, list(idioma = idioma %||% hd_idioma())))
  gsub("\\*\\*([^*]+)\\*\\*", "<strong>\\1</strong>", txt)
}

# A call to action. bgcolor= as well as background: because Outlook ignores the
# CSS one; the padding lives on the <a> so the whole block is clickable.
# fondo / texto are theme roles: the gold of the invitation (its one action,
# the brand's) by default; the notices pass the header's navy.
.email_button <- function(url, label, fondo = "acento", texto = "leg-texto-07090d") {
  sprintf(
    '<table role="presentation" cellpadding="0" cellspacing="0" border="0" style="margin:26px 0 18px;">
      <tr><td align="center" bgcolor="{{%s}}" style="background:{{%s}};border-radius:8px;">
        <a href="%s" style="display:inline-block;padding:13px 28px;%sfont-size:14px;font-weight:bold;letter-spacing:0.04em;color:{{%s}};text-decoration:none;border-radius:8px;">%s</a>
      </td></tr>
    </table>',
    fondo, fondo, .email_esc(url), .EMAIL_SANS, texto, .email_esc(label))
}

# The brand mark, made of text: a navy circle with a gold hairline and the
# four-point star (&#10022;) inside. No image on purpose (see above): it always
# renders; Outlook for Windows ignores border-radius and shows it square.
.email_marca <- function(tam = 40L, estrella = 20L) {
  sprintf(
    '<table role="presentation" cellpadding="0" cellspacing="0" border="0" style="border-collapse:separate;"><tr><td align="center" valign="middle" width="%d" height="%d" bgcolor="{{leg-encabezado-07090d}}" style="width:%dpx;height:%dpx;background:{{leg-encabezado-07090d}};border:1px solid {{acento}};border-radius:50%%;font-family:Georgia,serif;font-size:%dpx;line-height:%dpx;color:{{acento}};">&#10022;</td></tr></table>',
    tam, tam, tam, tam, estrella, tam)
}

# The kind of mail (Invitación, Aviso, Límite alcanzado...) as a small pill in
# its state colour, over its soft tint. Roles, never hex.
.email_etiqueta <- function(texto, tono, tono_suave) {
  sprintf(
    '<table role="presentation" cellpadding="0" cellspacing="0" border="0" style="margin:0 0 14px;"><tr><td bgcolor="{{%s}}" style="background:{{%s}};border:1px solid {{%s}};border-radius:999px;padding:4px 10px;%sfont-size:11px;font-weight:bold;letter-spacing:0.14em;text-transform:uppercase;color:{{%s}};">%s</td></tr></table>',
    tono_suave, tono_suave, tono, .EMAIL_SANS, tono, texto)
}

# A mail's icon (Luis, 2026-12-21: no emojis -- an Android emoji looks
# unprofessional): a coloured circle with a white typographic glyph. Only
# glyphs that no mail client turns into an emoji picture (none has the Emoji
# property: no U+FE0F needed, none added), in Arial/Helvetica, which every
# client has. Colours: the icono-* roles (the same vivid set in every theme).
EMAIL_ICONOS <- list(
  invitacion = c(glifo = "+",                     rol = "icono-violeta"),
  bienvenida = c(glifo = "&#10003;",              rol = "icono-verde"),   # check mark
  contrasena = c(glifo = "&#8226;&#8226;&#8226;", rol = "icono-azul"),    # a password's dots
  aviso      = c(glifo = "!",                     rol = "icono-ambar"),
  tope       = c(glifo = "&#215;",                rol = "icono-rojo"),    # multiplication sign
  solicitud  = c(glifo = "&#8593;",               rol = "icono-azul"),    # up arrow: more seats
  sube       = c(glifo = "&#8593;",               rol = "icono-verde"),
  baja       = c(glifo = "&#8595;",               rol = "icono-rojo"),
  fiesta     = c(glifo = "&#9733;",               rol = "icono-oro"),     # black star: a celebration
  cuenta     = c(glifo = "+",                     rol = "icono-violeta"))

.email_icono <- function(clave) {
  ic <- EMAIL_ICONOS[[clave]]
  stopifnot(!is.null(ic))
  # Measured in Chrome (CORREO_paso2): a plain "+" and the dots read small at
  # the size of the other glyphs, so they go larger.
  tam <- if (grepl("8226", ic[["glifo"]], fixed = TRUE)) 19L else if (identical(ic[["glifo"]], "+")) 30L else 22L
  sprintf(
    '<table role="presentation" cellpadding="0" cellspacing="0" border="0" style="border-collapse:separate;"><tr><td align="center" valign="middle" width="44" height="44" bgcolor="{{%s}}" style="width:44px;height:44px;background:{{%s}};border-radius:50%%;font-family:Arial,Helvetica,sans-serif;font-size:%dpx;font-weight:bold;line-height:44px;color:{{icono-texto}};">%s</td></tr></table>',
    ic[["rol"]], ic[["rol"]], tam, ic[["glifo"]])
}

# A seat meter: one bar, the used share in the state colour. Proportional (not
# one cell per seat) so a limit of 200 draws as well as one of 5.
.email_medidor <- function(usados, total, tono, idioma = NULL) {
  usados <- as.integer(usados); total <- as.integer(total)
  pct <- if (is.na(total) || total <= 0L) 100L else as.integer(round(100 * min(max(usados, 0L), total) / total))
  lleno <- if (pct > 0L) sprintf('<td width="%d%%" bgcolor="{{%s}}" style="width:%d%%;background:{{%s}};height:10px;line-height:10px;font-size:0;">&nbsp;</td>', pct, tono, pct, tono) else ""
  vacio <- if (pct < 100L) sprintf('<td bgcolor="{{superficie-2}}" style="background:{{superficie-2}};height:10px;line-height:10px;font-size:0;">&nbsp;</td>') else ""
  sprintf(
    '<table role="presentation" width="100%%" cellpadding="0" cellspacing="0" border="0" style="border-collapse:collapse;margin:18px 0 6px;border:1px solid {{borde}};"><tr>%s%s</tr></table>
     <p style="margin:0 0 4px;font-size:13px;color:{{texto-2}};">%s</p>',
    lleno, vacio, .email_t("medidor", idioma, usados = usados, total = total))
}

# Big figures in tiles: a list of c(label, value, role of the value).
.email_cifras <- function(items) {
  tds <- vapply(items, function(it) sprintf(
    '<td width="%d%%" valign="top" bgcolor="{{superficie}}" style="background:{{superficie}};border:1px solid {{borde}};border-radius:10px;padding:12px 14px;">
       <div style="%sfont-size:11px;letter-spacing:0.1em;text-transform:uppercase;color:{{texto-2}};">%s</div>
       <div style="font-family:Georgia,\'Times New Roman\',serif;font-size:28px;line-height:1.2;color:{{%s}};padding-top:2px;">%s</div>
     </td>', as.integer(floor(100 / length(items))), .EMAIL_SANS, it[[1]], it[[3]], .email_esc(it[[2]])), "")
  sprintf('<table role="presentation" width="100%%" cellpadding="0" cellspacing="8" border="0" style="border-collapse:separate;margin:10px 0 4px;"><tr>%s</tr></table>',
          paste(tds, collapse = ""))
}

# The button alone is not enough for an activation link: corporate gateways
# rewrite or strip anchors, and some clients render the table flat. The bare
# URL below it is plain text on purpose -- Gmail auto-links it, and leaving it
# un-anchored keeps .html_to_text() from emitting "url: url" twice.
.email_fallback_url <- function(url, idioma = NULL) {
  sprintf(
    '<p style="margin:0 0 4px;%sfont-size:12px;color:{{texto-2}};">%s</p>
     <p style="margin:0 0 8px;%sfont-size:12px;color:{{leg-texto-2-4a5b6b}};word-break:break-all;">%s</p>',
    .EMAIL_SANS, .email_t("boton_falla", idioma), .EMAIL_SANS, .email_esc(url))
}

# The one frame of every account mail (Luis, 2026-12-21: CORREO_paso0): the
# navy header with the text mark and «HopDesk» in serif, a gold edge, a white
# card whose left edge and kind-pill take the mail's state colour, a serif
# title that says the fact, and a footer with the small mark.
# `preheader` is the grey line the inbox list shows next to the subject. Left
# out, the client grabs the first words of the body instead.
# etiqueta: the kind of mail (already dictionary text) or NULL; titulo: the
# heading (dictionary text, escaped) or NULL; tono / tono_suave: theme roles of
# the state colour and its tint.
.email_shell <- function(body, preheader = "", footer = "", tema = NULL, idioma = NULL,
                         etiqueta = NULL, titulo = NULL,
                         tono = "acento-texto", tono_suave = "superficie", icono = NULL) {
  cabeza <- paste0(
    if (!is.null(etiqueta)) .email_etiqueta(etiqueta, tono, tono_suave) else "",
    if (!is.null(titulo)) sprintf(
      '<h1 style="margin:0 0 14px;font-family:Georgia,\'Times New Roman\',serif;font-size:25px;line-height:1.25;font-weight:normal;color:{{leg-encabezado-07090d}};">%s</h1>',
      titulo) else "")
  # icono: a key of EMAIL_ICONOS, its circle to the left of the pill and title.
  if (!is.null(icono)) cabeza <- sprintf(
    '<table role="presentation" width="100%%" cellpadding="0" cellspacing="0" border="0" style="border-collapse:collapse;"><tr><td width="60" valign="top" style="width:60px;padding:2px 16px 0 0;">%s</td><td valign="top">%s</td></tr></table>',
    .email_icono(icono), cabeza)
  .email_pintar(sprintf(
    '<div style="margin:0;padding:0;background:{{fondo}};">
  <div style="display:none;max-height:0;overflow:hidden;font-size:1px;line-height:1px;color:{{fondo}};">%s</div>
  <table role="presentation" width="100%%" cellpadding="0" cellspacing="0" border="0" style="background:{{fondo}};">
    <tr><td align="center" style="padding:28px 12px;">
      <table role="presentation" width="100%%" cellpadding="0" cellspacing="0" border="0" style="max-width:600px;margin:0 auto;border-collapse:collapse;">

        <tr><td bgcolor="{{leg-encabezado-07090d}}" style="background:{{leg-encabezado-07090d}};padding:24px 32px 22px;border-radius:14px 14px 0 0;">
          <table role="presentation" cellpadding="0" cellspacing="0" border="0" style="border-collapse:collapse;"><tr>
            <td valign="middle" style="padding-right:14px;">%s</td>
            <td valign="middle">
              <div style="font-family:Georgia,\'Times New Roman\',serif;font-size:26px;line-height:1.1;color:{{oscuro-texto}};">HopDesk</div>
              <div style="%sfont-size:10px;letter-spacing:0.24em;color:{{leg-oscuro-texto-2-6b8299}};text-transform:uppercase;padding-top:5px;">%s</div>
            </td>
          </tr></table>
        </td></tr>

        <tr><td bgcolor="{{acento}}" style="background:{{acento}};height:3px;line-height:3px;font-size:0;">&nbsp;</td></tr>

        <tr><td bgcolor="{{superficie}}" style="background:{{superficie}};border-left:4px solid {{%s}};padding:30px 32px 26px;%sfont-size:15px;line-height:1.6;color:{{leg-texto-23303d}};">%s%s</td></tr>

        <tr><td bgcolor="{{superficie-2}}" style="background:{{superficie-2}};border-top:1px solid {{borde}};border-radius:0 0 14px 14px;padding:16px 32px;">
          <table role="presentation" cellpadding="0" cellspacing="0" border="0" style="border-collapse:collapse;"><tr>
            <td valign="middle" style="padding-right:12px;">%s</td>
            <td valign="middle" style="%sfont-size:12px;line-height:1.7;color:{{texto-2}};">%s</td>
          </tr></table>
        </td></tr>

      </table>
    </td></tr>
  </table>
</div>',
    .email_esc(preheader), .email_marca(40L, 20L), .EMAIL_SANS, .email_t("lema", idioma),
    tono, .EMAIL_SANS, cabeza, body,
    .email_marca(20L, 10L), .EMAIL_SANS, footer), tema)
}

.email_footer_default <- function(extra = "", idioma = NULL) {
  paste0(extra, if (nzchar(extra)) "<br>" else "",
         .email_t("pie", idioma, anio = format(Sys.Date(), "%Y")))
}

# `inviter_name` is the person who pressed Enviar, not a department. An
# invitation that says who sent it is the difference between "I'll click this"
# and "I'll ask someone first" -- and it is the honest answer to "who is
# emailing me". Empty when the inviter could not be resolved, in which case
# the sentence simply drops the name instead of inventing one.
# nota: an extra dictionary line under the explanation (a key of
# niveles.correo.*, e.g. "invitacion.dev_incluida"), or NULL.
email_invite_html <- function(display_name, client_name, invite_url,
                              expires_hours = 48, inviter_name = "", tema = NULL, idioma = NULL,
                              nota = NULL) {
  who <- trimws(inviter_name %||% "")
  opening <- if (nzchar(who))
    .email_t("invitacion.abre_con", idioma, quien = who, cliente = client_name)
  else
    .email_t("invitacion.abre_sin", idioma, cliente = client_name)
  horas <- as.integer(expires_hours)

  body <- sprintf(
    '<p style="margin:0 0 14px;">%s</p>
     <p style="margin:0 0 14px;">%s</p>%s
     <p style="margin:0 0 4px;">%s</p>
     %s
     %s
     <p style="margin:18px 0 0;font-size:13px;color:{{texto-2}};">%s</p>',
    opening,
    .email_t("invitacion.que_es", idioma, cliente = client_name),
    if (is.null(nota)) "" else sprintf('\n     <p style="margin:0 0 14px;color:{{texto-2}};">%s</p>', .email_t(nota, idioma)),
    .email_t("invitacion.entrar", idioma),
    .email_button(invite_url, tr("niveles.correo.invitacion.boton", idioma = idioma %||% hd_idioma())),
    .email_fallback_url(invite_url, idioma),
    .email_t("caduca", idioma, horas = horas))

  .email_shell(
    body,
    tema = tema,
    idioma = idioma,
    etiqueta = .email_t("etiqueta.invitacion", idioma), icono = "invitacion",
    titulo = .email_t("saludo", idioma, nombre = display_name),
    preheader = tr("niveles.correo.invitacion.preheader", horas = horas, idioma = idioma %||% hd_idioma()),
    footer = .email_footer_default(.email_t("invitacion.pie", idioma), idioma))
}

# Sent once the invitee sets their password. The username is DERIVED from the
# display name at activation time (app.R), so the invitee has no way to know
# it in advance — without this mail it only ever appeared in a transient
# showNotification that vanishes after 6 seconds.
email_welcome_html <- function(display_name, username, client_name, app_url, tema = NULL, idioma = NULL) {
  body <- sprintf(
    '<p style="margin:0 0 18px;">%s</p>
     <table role="presentation" width="100%%" cellpadding="0" cellspacing="0" border="0" style="border-collapse:collapse;margin:0 0 6px;">
       <tr>
         <td bgcolor="{{superficie-2}}" style="background:{{superficie-2}};border:1px solid {{borde}};padding:12px 14px;%sfont-size:11px;letter-spacing:0.1em;text-transform:uppercase;color:{{texto-2}};width:38%%;">%s</td>
         <td bgcolor="{{superficie-2}}" style="background:{{superficie-2}};border:1px solid {{borde}};padding:12px 14px;font-family:Consolas,Menlo,monospace;font-size:16px;font-weight:bold;letter-spacing:0.04em;color:{{leg-texto-07090d}};">%s</td>
       </tr>
       <tr>
         <td style="border:1px solid {{borde}};padding:12px 14px;%sfont-size:11px;letter-spacing:0.1em;text-transform:uppercase;color:{{texto-2}};">%s</td>
         <td style="border:1px solid {{borde}};padding:12px 14px;%sfont-size:14px;color:{{leg-texto-2-4a5b6b}};">%s</td>
       </tr>
     </table>
     <p style="margin:0;font-size:13px;color:{{leg-texto-2-4a5b6b}};">%s</p>
     %s',
    .email_t("bienvenida.intro", idioma, cliente = client_name),
    .EMAIL_SANS, .email_t("bienvenida.usuario", idioma), .email_esc(username),
    .EMAIL_SANS, .email_t("bienvenida.contrasena", idioma),
    .EMAIL_SANS, .email_t("bienvenida.contrasena_valor", idioma),
    .email_t("bienvenida.nota", idioma),
    .email_button(app_url, tr("niveles.correo.bienvenida.boton", idioma = idioma %||% hd_idioma()),
                  fondo = "leg-encabezado-07090d", texto = "oscuro-texto"))

  .email_shell(
    body,
    tema = tema,
    idioma = idioma,
    etiqueta = .email_t("etiqueta.bienvenida", idioma), icono = "bienvenida",
    titulo = .email_t("bienvenida.titulo", idioma, nombre = display_name),
    tono = "exito-texto", tono_suave = "exito-suave",
    preheader = tr("niveles.correo.bienvenida.preheader", usuario = username, idioma = idioma %||% hd_idioma()),
    footer = .email_footer_default(idioma = idioma))
}

email_password_reset_html <- function(display_name, reset_url, expires_hours = 2, tema = NULL, idioma = NULL) {
  horas <- as.integer(expires_hours)
  body <- sprintf(
    '<p style="margin:0 0 6px;">%s</p>
     %s
     %s
     <p style="margin:18px 0 0;font-size:13px;color:{{texto-2}};">%s</p>',
    .email_t("contrasena.intro", idioma),
    .email_button(reset_url, tr("niveles.correo.contrasena.boton", idioma = idioma %||% hd_idioma()),
                  fondo = "leg-encabezado-07090d", texto = "oscuro-texto"),
    .email_fallback_url(reset_url, idioma),
    .email_t("caduca", idioma, horas = horas))

  .email_shell(
    body,
    tema = tema,
    idioma = idioma,
    etiqueta = .email_t("etiqueta.contrasena", idioma), icono = "contrasena",
    titulo = .email_t("saludo", idioma, nombre = display_name),
    tono = "primario", tono_suave = "primario-suave",
    preheader = tr("niveles.correo.contrasena.preheader", horas = horas, idioma = idioma %||% hd_idioma()),
    footer = .email_footer_default(.email_t("contrasena.pie", idioma), idioma))
}

# The capacity mails go to the client's admins and to HopDesk's staff. Their
# old titles («Aviso de capacidad — HopDesk»...) are now the preheader; the
# heading says the fact. A button only where a route exists (TIERS_DESTINOS):
# none here, the next step is in words.
.email_nota <- function(txt) sprintf('<p style="margin:14px 0 0;font-size:13px;color:{{texto-2}};">%s</p>', txt)

email_user_limit_warning_html <- function(client_name, current_users, max_users, tema = NULL, idioma = NULL) {
  current_users <- as.integer(current_users); max_users <- as.integer(max_users)
  remaining <- max_users - current_users
  body <- paste0(
    sprintf('<p style="margin:0;">%s</p>', .email_t("aviso.texto", idioma, cliente = client_name)),
    .email_medidor(current_users, max_users, "leg-encabezado-07090d", idioma),
    .email_cifras(list(
      list(.email_t("limite.activos", idioma), current_users, "leg-encabezado-07090d"),
      list(.email_t("limite.limite", idioma), max_users, "leg-encabezado-07090d"),
      list(.email_t("limite.disponibles", idioma), remaining, "aviso-texto"))),
    .email_nota(paste0(.email_t("limite.dev_incluida", idioma), "<br>", .email_t("aviso.nota", idioma))))
  .email_shell(body, tema = tema, idioma = idioma,
               etiqueta = .email_t("etiqueta.aviso", idioma), icono = "aviso",
               titulo = tr_n("niveles.correo.aviso.hecho", remaining, cliente = .email_esc(client_name),
                             idioma = idioma %||% hd_idioma()),
               tono = "aviso-texto", tono_suave = "aviso-suave",
               preheader = tr("niveles.correo.aviso.titulo", idioma = idioma %||% hd_idioma()),
               footer = .email_footer_default(idioma = idioma))
}

email_user_limit_reached_html <- function(client_name, current_users, max_users, tema = NULL, idioma = NULL) {
  current_users <- as.integer(current_users); max_users <- as.integer(max_users)
  body <- paste0(
    sprintf('<p style="margin:0;">%s</p>', .email_t("tope.texto", idioma, cliente = client_name)),
    .email_medidor(current_users, max_users, "peligro", idioma),
    .email_cifras(list(
      list(.email_t("limite.activos", idioma), current_users, "peligro-texto"),
      list(.email_t("limite.limite", idioma), max_users, "leg-encabezado-07090d"))),
    sprintf('<p style="margin:14px 0 0;">%s</p>', .email_t("tope.bloqueo", idioma)),
    .email_nota(paste0(.email_t("limite.dev_incluida", idioma), "<br>", .email_t("tope.nota", idioma))))
  .email_shell(body, tema = tema, idioma = idioma,
               etiqueta = .email_t("etiqueta.tope", idioma), icono = "tope",
               titulo = .email_t("tope.hecho", idioma, cliente = client_name),
               tono = "peligro-texto", tono_suave = "peligro-suave",
               preheader = tr("niveles.correo.tope.titulo", idioma = idioma %||% hd_idioma()),
               footer = .email_footer_default(idioma = idioma))
}

email_user_request_html <- function(client_name, current_users, max_users, contact_email, tema = NULL, idioma = NULL) {
  current_users <- as.integer(current_users); max_users <- as.integer(max_users)
  correo <- .email_esc(contact_email)
  body <- paste0(
    sprintf('<p style="margin:0;">%s</p>', .email_t("solicitud.texto", idioma, cliente = client_name)),
    .email_medidor(current_users, max_users, "primario", idioma),
    sprintf(
      '<table role="presentation" width="100%%" cellpadding="0" cellspacing="0" border="0" style="border-collapse:collapse;margin:12px 0 4px;"><tr>
         <td bgcolor="{{superficie-2}}" style="background:{{superficie-2}};border:1px solid {{borde}};padding:11px 14px;%sfont-size:11px;letter-spacing:0.1em;text-transform:uppercase;color:{{texto-2}};width:38%%;">%s</td>
         <td style="border:1px solid {{borde}};padding:11px 14px;"><a href="mailto:%s" style="color:{{primario}};">%s</a></td>
       </tr></table>',
      .EMAIL_SANS, .email_t("solicitud.contacto", idioma), correo, correo),
    .email_nota(.email_t("solicitud.nota", idioma)))
  .email_shell(body, tema = tema, idioma = idioma,
               etiqueta = .email_t("etiqueta.solicitud", idioma), icono = "solicitud",
               titulo = .email_t("solicitud.hecho", idioma, cliente = client_name),
               tono = "primario", tono_suave = "primario-suave",
               preheader = tr("niveles.correo.solicitud.titulo", idioma = idioma %||% hd_idioma()),
               footer = .email_footer_default(idioma = idioma))
}

# ── notify_user_limit() ───────────────────────────────────────────────────────
# Called after every user create/delete. Checks if the new count enters a
# warning zone and, if so, fires an in-app notification + emails.
# Fire-and-forget — never throws.

notify_user_limit <- function(client_id) {
  tryCatch({
    registry <- read_client_registry()
    row      <- registry[registry$client_id == client_id, , drop = FALSE]
    if (!nrow(row)) return(invisible(FALSE))

    cur  <- as.integer(row$current_users[1])
    max  <- as.integer(row$max_users[1])
    rem  <- max - cur
    dname <- row$display_name[1]

    if (rem > 2) return(invisible(FALSE))  # no alert needed

    type <- if (rem <= 0) "user_limit_reached" else "user_limit_warning"
    msg  <- if (rem <= 0)
      tr("niveles.correo.notif.tope", cliente = dname, actuales = cur, tope = max)
    else
      tr_n("niveles.correo.notif.aviso", rem, cliente = dname, actuales = cur, tope = max)

    append_hd_notification(type = type, client_id = client_id, message_text = msg,
                           metadata = list(current_users = cur, max_users = max))

    recipients <- tryCatch(get_limit_alert_recipients(client_id), error = function(e) character(0))
    if (!length(recipients)) return(invisible(TRUE))

    html_fn <- if (rem <= 0) email_user_limit_reached_html else email_user_limit_warning_html
    tema_c  <- correo_tema(client_id)   # TEMA 6-9: the client's theme
    html    <- if (rem <= 0)
      email_user_limit_reached_html(dname, cur, max, tema = tema_c)
    else
      email_user_limit_warning_html(dname, cur, max, tema = tema_c)

    subject <- if (rem <= 0)
      tr("niveles.correo.asunto.tope", cliente = dname)
    else
      tr_n("niveles.correo.asunto.aviso", rem, cliente = dname)

    for (addr in recipients) send_email(addr, subject, html)
    invisible(TRUE)
  }, error = function(e) {
    message("[LIMIT] notify_user_limit failed for '", client_id, "': ", e$message)
    invisible(FALSE)
  })
}

email_limit_change_html <- function(client_name, old_limit, new_limit,
                                    changed_by, deactivated = character(0), tema = NULL, idioma = NULL) {
  sube  <- new_limit > old_limit
  tono  <- if (sube) "exito-texto" else "peligro-texto"
  deact_section <- if (length(deactivated)) {
    paste0(
      '<p style="margin:16px 0 4px;"><strong>', .email_t("cambio.desactivadas", idioma), '</strong></p>',
      '<ul style="margin:0;padding-left:20px;color:{{texto-2}};font-size:13px;">',
      paste0('<li>', .email_esc(deactivated), '</li>', collapse = ""),
      '</ul>'
    )
  } else ""
  body <- paste0(
    sprintf('<p style="margin:0;">%s</p>',
            .email_t(if (sube) "cambio.texto.sube" else "cambio.texto.baja", idioma, cliente = client_name)),
    .email_cifras(list(
      list(.email_t("cambio.anterior", idioma), as.integer(old_limit), "texto-2"),
      list(.email_t("cambio.nuevo", idioma), as.integer(new_limit), tono))),
    sprintf('<p style="margin:6px 0 0;font-size:13px;color:{{texto-2}};">%s: <strong style="color:{{leg-texto-23303d}};">%s</strong></p>',
            .email_t("cambio.por", idioma), .email_esc(changed_by)),
    deact_section,
    .email_nota(.email_t("cambio.nota", idioma)))
  .email_shell(body, tema = tema, idioma = idioma,
               etiqueta = .email_t("etiqueta.cambio", idioma), icono = if (sube) "sube" else "baja",
               titulo = .email_t("cambio.hecho", idioma, cliente = client_name,
                                 antes = as.integer(old_limit), despues = as.integer(new_limit)),
               tono = tono, tono_suave = if (sube) "exito-suave" else "peligro-suave",
               preheader = tr("niveles.correo.cambio.titulo", idioma = idioma %||% hd_idioma()),
               footer = .email_footer_default(idioma = idioma))
}

# ── notify_limit_change_to_principals() ───────────────────────────────────────
# Called after a max_users change is confirmed. Notifies all principal-tier
# accounts in hd-admin via in-app notification + email.

notify_limit_change_to_principals <- function(client_id, client_name,
                                               old_limit, new_limit,
                                               changed_by,
                                               deactivated = character(0)) {
  tryCatch({
    msg <- tr("niveles.correo.notif.cambio", cliente = client_name, antes = as.integer(old_limit),
              despues = as.integer(new_limit), quien = changed_by)
    append_hd_notification(
      type         = "limit_change",
      client_id    = client_id,
      message_text = msg,
      metadata     = list(old_limit = old_limit, new_limit = new_limit,
                          changed_by = changed_by,
                          deactivated_count = length(deactivated))
    )

    hd_staff   <- tryCatch(auth_load_usuarios(client_id = "hd-admin"), error = function(e) NULL)
    if (is.null(hd_staff) || !nrow(hd_staff)) return(invisible(FALSE))
    principals <- hd_staff[
      (is.na(hd_staff$deleted) | hd_staff$deleted != TRUE) &
      hd_staff$tier == nivel_tope() &
      !is.na(hd_staff$email) & nzchar(hd_staff$email %||% ""),
    , drop = FALSE]
    if (!nrow(principals)) return(invisible(FALSE))

    html <- email_limit_change_html(client_name, old_limit, new_limit,
                                    changed_by, deactivated,
                                    tema = correo_tema(client_id))   # TEMA 6-9: about that client
    subj <- tr("niveles.correo.asunto.cambio", cliente = client_name,
               antes = as.integer(old_limit), despues = as.integer(new_limit))
    for (addr in principals$email) send_email(addr, subj, html)
    invisible(TRUE)
  }, error = function(e) {
    message("[LIMIT] notify_limit_change_to_principals failed: ", e$message)
    invisible(FALSE)
  })
}

# ── Avisos al personal de HopDesk: altas de clientes y de cuentas ────────────
# Luis, 2026-12-18: una solicitud de cliente nueva, un cliente aprobado (su
# carpeta creada) y una cuenta nueva en cualquier cliente avisan por correo a
# quien tiene can_manage_invites (como «Solicitar usuarios»). Nunca detienen
# la acción que avisan: un envío fallido queda en la cola de correos
# (send_email) y la bitácora de hd-admin guarda una línea con el resultado.
# tipo: "solicitud", "aprobado" o "cuenta". datos: lista con nombre de los
# campos a mostrar (cliente, nombre, id, contacto, limite, usuario, nivel,
# por, via); los vacíos no salen.
STAFF_ALTA_TIPOS   <- c("solicitud", "aprobado", "cuenta")
STAFF_ALTA_CAMPOS  <- c("cliente", "nombre", "id", "contacto", "limite", "usuario", "nivel", "por", "via")

email_staff_alta_html <- function(tipo, datos, tema = NULL, idioma = NULL) {
  stopifnot(tipo %in% STAFF_ALTA_TIPOS, all(names(datos) %in% STAFF_ALTA_CAMPOS))
  datos <- Filter(function(v) length(v) && !is.na(v[1]) && nzchar(as.character(v[1])), datos)
  filas <- vapply(names(datos), function(k) sprintf(
    '<tr><td style="padding:7px 10px;border:1px solid {{borde}};color:{{texto-2}};white-space:nowrap;">%s</td><td style="padding:7px 10px;border:1px solid {{borde}};">%s</td></tr>',
    .email_t(paste0("staff_alta.campo.", k), idioma), .email_esc(as.character(datos[[k]][1]))), "")
  cuerpo <- sprintf(
    '<p style="margin:0 0 18px;">%s</p><table role="presentation" cellpadding="0" cellspacing="0" border="0" style="border-collapse:collapse;width:100%%;">%s</table>',
    .email_t(paste0("staff_alta.", tipo, ".texto"), idioma, cliente = as.character(datos$cliente %||% "")),
    paste(filas, collapse = ""))
  # A request, or a client just approved: a button straight to Usuarios >
  # Clientes (?ir=solicitudes, tiers_ir_a()). Without the app's address, none.
  if (tipo %in% c("solicitud", "aprobado")) {
    base <- tryCatch(app_public_url(NULL), error = function(e) "")
    if (nzchar(base %||% "")) {
      url <- paste0(sub("/?$", "/", base), "?ir=solicitudes")
      cuerpo <- paste0(cuerpo, .email_button(url, tr("niveles.correo.staff_alta.boton", idioma = idioma %||% hd_idioma()),
                                             fondo = "leg-encabezado-07090d", texto = "oscuro-texto"),
                       .email_fallback_url(url, idioma))
    }
  }
  .email_shell(cuerpo, preheader = tr(paste0("niveles.correo.staff_alta.", tipo, ".titulo"), idioma = idioma %||% hd_idioma()),
               footer = .email_footer_default(idioma = idioma), tema = tema, idioma = idioma,
               etiqueta = .email_t("etiqueta.staff_alta", idioma), icono = if (tipo == "cuenta") "cuenta" else "fiesta",
               titulo = .email_t(paste0("staff_alta.", tipo, ".titulo"), idioma),
               tono = if (tipo == "cuenta") "primario" else "exito-texto",
               tono_suave = if (tipo == "cuenta") "primario-suave" else "exito-suave")
}

# ── The client hears it too (Luis, 2026-12-21) ────────────────────────────────
# A celebratory mail to the request's contact e-mail: when its client is
# proposed ("solicitud") and when it is approved ("aprobado"; the Dev
# invitation goes apart, with its link). Words in niveles.correo.cliente_alta.*.
CLIENTE_ALTA_TIPOS <- c("solicitud", "aprobado")

email_cliente_alta_html <- function(tipo, cliente, tema = NULL, idioma = NULL) {
  stopifnot(tipo %in% CLIENTE_ALTA_TIPOS)
  cuerpo <- sprintf(
    '<p style="margin:0 0 14px;">%s</p><p style="margin:0;">%s</p>',
    .email_t(paste0("cliente_alta.", tipo, ".texto"), idioma, cliente = cliente),
    .email_t(paste0("cliente_alta.", tipo, ".cierre"), idioma))
  .email_shell(cuerpo, preheader = tr(paste0("niveles.correo.cliente_alta.", tipo, ".preheader"), cliente = cliente,
                                      idioma = idioma %||% hd_idioma()),
               footer = .email_footer_default(idioma = idioma), tema = tema, idioma = idioma,
               etiqueta = .email_t("etiqueta.cliente_alta", idioma), icono = "fiesta",
               titulo = .email_t(paste0("cliente_alta.", tipo, ".titulo"), idioma, cliente = cliente),
               tono = "exito-texto", tono_suave = "exito-suave")
}

# Sends it and leaves ONE line in hd-admin's log (aviso_cliente_correo). No
# valid contact e-mail: nothing sent, the line says so. Never throws; TRUE
# when it went out. tema: the client's theme once its folder exists.
avisar_cliente_alta <- function(tipo, cliente, cliente_id, correo, quien = "sistema", casa = NULL, tema = NULL) {
  tryCatch({
    correo <- tolower(trimws(as.character(correo %||% "")))
    valido <- length(correo) == 1L && !is.na(correo) && grepl("^[^@[:space:]]+@[^@[:space:]]+\\.[^@[:space:]]+$", correo)
    enviado <- if (valido) isTRUE(tryCatch(send_email(
      correo, tr(paste0("niveles.correo.cliente_alta.", tipo, ".asunto"), cliente = as.character(cliente)),
      email_cliente_alta_html(tipo, as.character(cliente), tema = tema)), error = function(e) FALSE)) else FALSE
    if (exists("log_action", mode = "function"))
      log_action(user = quien, module = "clientes", action = "aviso_cliente_correo",
                 description = sprintf("Aviso al cliente (%s) de '%s': %s", tipo, as.character(cliente),
                                       if (!valido) "sin correo de contacto" else if (enviado) "enviado" else "fallido"),
                 target_id = as.character(cliente_id %||% NA_character_),
                 metadata = list(tipo = tipo, enviado = enviado, con_correo = valido),
                 client_id = "hd-admin", viewer_home_client_id = casa)
    invisible(enviado)
  }, error = function(e) {
    message("[CLIENTS] aviso al cliente '", tipo, "' falló: ", conditionMessage(e))
    invisible(FALSE)
  })
}

# Sends the notice and leaves ONE line in hd-admin's log (aviso_staff_correo:
# how many were sent, how many failed). Never throws; returns the number sent.
# quien / casa: the account behind the action and its home, for the log line.
avisar_staff_alta <- function(tipo, datos, quien = "sistema", casa = NULL) {
  tryCatch({
    destinos <- hd_staff_emails_with_perm("can_manage_invites")
    if (!length(destinos)) {
      message("[CLIENTS] aviso al staff '", tipo, "': nadie con can_manage_invites y correo")
    }
    asunto <- tr(paste0("niveles.correo.staff_alta.", tipo, ".asunto"), cliente = as.character(datos$cliente %||% ""))
    html   <- if (length(destinos)) email_staff_alta_html(tipo, datos) else ""
    res    <- lapply(destinos, function(a) tryCatch(send_email(a, asunto, html), error = function(e) structure(FALSE, error = conditionMessage(e))))
    ok     <- vapply(res, isTRUE, logical(1))
    errores <- unique(vapply(res[!ok], email_error_of, ""))
    if (exists("log_action", mode = "function"))
      log_action(user = quien, module = "clientes", action = "aviso_staff_correo",
                 description = sprintf("Aviso al staff (%s) de '%s': %d enviado(s), %d fallido(s)",
                                       tipo, as.character(datos$cliente %||% ""), sum(ok), sum(!ok)),
                 target_id = as.character(datos$cliente %||% NA_character_),
                 metadata = list(tipo = tipo, destinatarios = length(destinos), enviados = sum(ok),
                                 fallidos = sum(!ok), errores = if (length(errores)) errores else NULL),
                 client_id = "hd-admin", viewer_home_client_id = casa)
    invisible(sum(ok))
  }, error = function(e) {
    message("[CLIENTS] aviso al staff '", tipo, "' falló: ", conditionMessage(e))
    invisible(0L)
  })
}
