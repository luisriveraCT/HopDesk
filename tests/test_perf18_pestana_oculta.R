# =============================================================================
# tests/test_perf18_pestana_oculta.R  (PERF18)
# An opening with the tab hidden. Chrome slows a hidden tab's timers to once a
# second, and to once a minute after a while, and draws no frame at all:
# before PERF18 the loading overlay waited for two frames (it stayed until the
# 120 s cap) and section T of www/hd_diagnostico.js marked and sent from its
# 250 ms poll (prod 2026-12-11, s=7: datos=165.6 s with the data in at ~32 s).
# The browser side in node (tests/helpers/perf18_node.js), fake clock, timers
# and frames:
#   T  section T WITHOUT its poll: the events alone (socket message, the tab
#      shown or hidden, 'hld:soltada') mark d/e/f; ready while hidden -> one
#      progress, section S ends, the final waits for the return (vuelta) or
#      the 5 min limit
#   O  www/overlay_init.js: the way out decided from Shiny's events, never
#      from the watcher; hidden -> the cover goes at once ('directa');
#      showing -> two frames ('cuadros'); the 120 s cap -> 'tope'
# The line itself (oculta_s, vuelta, soltada) is tested in tests/test_vel_tiempo.R (H).
# Run from project root:  Rscript tests/test_perf18_pestana_oculta.R
# =============================================================================
cat("=== test_perf18_pestana_oculta ===\n\n")

.pass <- 0L; .fail <- 0L
ok <- function(label, expr) {
  result <- tryCatch(expr, error = function(e) { message("  ERROR: ", conditionMessage(e)); FALSE })
  if (isTRUE(result)) { cat(" PASS:", label, "\n"); .pass <<- .pass + 1L }
  else                { cat(" FAIL:", label, "\n"); .fail <<- .fail + 1L }
}

node <- Sys.which("node")
if (!nzchar(node)) {
  cat(" SKIP: no node in PATH (the browser side goes to Chrome)\n")
} else {
  out <- tryCatch(system2(node, c(normalizePath("tests/helpers/perf18_node.js"), normalizePath("www/hd_diagnostico.js"),
                                  normalizePath("www/overlay_init.js")), stdout = TRUE, stderr = TRUE),
                  error = function(e) "")
  r <- tryCatch(jsonlite::fromJSON(paste(out, collapse = ""), simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(r)) { cat(paste(out, collapse = "\n"), "\n"); r <- list() }

  # ── T ──
  ok("T1a the prod case: the data under the cover mark nothing (no d, no e)", isTRUE(r$t1_tapada_sin_marcas))
  ok("T1b the cover goes ('hld:soltada'): d and e at that moment, with no poll at all", isTRUE(r$t1_d_e))
  ok("T1c f from the late look that event set (1.5 s of silence), the data ready", isTRUE(r$t1_listo))
  ok("T1d ready while hidden: one progress with everything (datos 32.3, oculta_s 30.6, soltada=directa, no vuelta)",
     isTRUE(r$t1_avance))
  ok("T1e ... section S ends there (its window is the opening, not the absence)", isTRUE(r$t1_s_termina))
  ok("T1f ... and no final while the tab stays hidden, whatever comes", isTRUE(r$t1_sin_final_oculta) && isTRUE(r$t1_sigue_esperando))
  ok("T1g back at 200 s: the final waits for the first frame", isTRUE(r$t1_espera_cuadro))
  ok("T1h the final: vuelta = the first frame after the return (0.3 s), datos and oculta_s as when ready",
     isTRUE(r$t1_final))
  ok("T1i section S ended once; the socket, visibilitychange and hld:soltada hooks removed", isTRUE(r$t1_s_una_vez) && isTRUE(r$t1_soltado))
  ok("T1j nothing more after the final", isTRUE(r$t1_nada_despues))
  ok("T2  hidden and never back: the final at the 5 min limit, vuelta null, datos as when ready",
     isTRUE(r$t2_avance) && isTRUE(r$t2_limite))
  ok("T3  hidden from the page's start, back BEFORE the data: vuelta = return -> data on screen (30 s); final at once",
     isTRUE(r$t3_oculta_desde_el_inicio) && isTRUE(r$t3_final))
  ok("T4  never hidden: vuelta null, oculta_s 0, the final as soon as the data are ready", isTRUE(r$t4_visible))
  ok("T5  a new message inside the silence moves the late look (the old one cancelled); busy never gets f",
     isTRUE(r$t5_rearmado) && isTRUE(r$t5_ocupada_sin_f))
  ok("T6  hidden after the data showed, back later: waits, then vuelta = the first frame (0.1 s)",
     isTRUE(r$t6_espera) && isTRUE(r$t6_final))

  # ── O ──
  ok("O1a hidden: the theme, the 100 % and Shiny's idle each set a look (50 ms, 1550 ms)",
     isTRUE(r$o1_cubierta) && isTRUE(r$o1_armado))
  ok("O1b ... and the look (never the watcher) lets the cover go at once, no frame asked: soltada=directa",
     isTRUE(r$o1_directa))
  ok("O1c ... telling section T ('hld:soltada')", isTRUE(r$o1_evento))
  ok("O2  showing: the same decision, then two frames: soltada=cuadros", isTRUE(r$o2_espera_cuadros) && isTRUE(r$o2_cuadros))
  ok("O3  decided while showing, hidden before the frames: the cover goes then; the frames later change nothing",
     isTRUE(r$o3_al_ocultar) && isTRUE(r$o3_cuadros_despues))
  ok("O4  shown again: one look at once, without waiting for the watcher", isTRUE(r$o4_antes) && isTRUE(r$o4_mirada))
  ok("O5  no 100 % ever: the 120 s cap, soltada=tope (motivo tope_carga)", isTRUE(r$o5_tope))
  ok("O6  PERF25: an empty busy/idle pair inside the silence does not start it over: the first look lets go",
     isTRUE(r$o6_vacio_sale))
  ok("O6b content inside the silence starts it over: the first look waits, the next one lets it go",
     isTRUE(r$o6_espera) && isTRUE(r$o6_sale))
}

cat(sprintf("\n=== results: %d passed, %d failed ===\n", .pass, .fail))
if (.fail > 0L) quit(status = 1L)
