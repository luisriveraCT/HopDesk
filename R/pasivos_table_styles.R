# =============================================================================
# R/pasivos_table_styles.R
# Stage 3: the CSS the Pasivos module still uses, and its currency-badge colours.
# Pure functions — no I/O, no reactives.
# =============================================================================

# ── pasivos_table_css ─────────────────────────────────────────────────────────
# Returns a <style> tag with the CSS the Pasivos module still uses.
# Called once from pasivos_table_module_ui() or appended to app_styles().
pasivos_table_css <- function() {
  shiny::tags$style(shiny::HTML("
/* The Pasivos grid is drawn by hd_table (T17b); the old table's rules are
   gone (TEMA-P1). Only the window buttons (Antes / Después) remain. */
.pasivos-extend-btn {
  font-size: 12px;
  padding: 2px 8px;
}
"))
}

# The currency badges' colours: moneda_color() (R/monedas.R, T136), by the
# client's one order -- the same as Bancos, the Calendario and the Reporte.

