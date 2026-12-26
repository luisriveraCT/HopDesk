# =============================================================================
# tests/helpers/credencial_fresca_prueba.R
# For a test of a module that is NOT about the fresh credential (R/sesion_pase.R,
# Luis 2026-12-25): its session counts as freshly verified, so the action runs
# as it did before that check existed. Sourced AFTER the module files, like the
# other stand-ins (puede_o_avisa, ...). The check itself -- the window, the
# password and the fingerprint, the re-fire, fail closed -- is tested in
# tests/test_sesion_pase.R §10 and tests/test_sesion_fresca_chromote.R.
# =============================================================================
assign("credencial_fresca", function(session, accion, input_id, ahora = Sys.time()) TRUE, envir = globalenv())
assign("credencial_fresca_vigente", function(session, ahora = Sys.time()) TRUE, envir = globalenv())
