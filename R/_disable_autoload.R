# =============================================================================
# R/_disable_autoload.R -- PERF19 (2026-12-14), the switch PERF6 designed.
# NO CODE: its presence is the switch. shiny::loadSupport() looks for this
# file and, when it is here, does not source R/*.R by itself.
#
# Why: shinyapps.io (and Connect Cloud, and Shiny Server) start the app with
# shiny::shinyAppDir, which loaded every R/*.R alphabetically into a shared
# environment AND THEN ran app.R, whose source() calls load global.R and the
# rest a second time into globalenv: two copies of everything, and global.R's
# start-up work twice per process (prod's log: two "[ENV] TZ" lines and two
# sign-in preloads at every start, tablas/reportes/PERF19_paso0.md). The
# tests never had the first copy: T15 (tests/helpers/arranque_app.R) and every
# source("app.R") load R/ once, through app.R -- prod now starts the same way.
#
# app.R is the only loader: a file in R/ the app uses needs its source() there
# (tests/test_app_sources_guardian.R). Tests that want "all of R/" at once use
# tests/helpers/cargar_r.R. tests/test_arranque_como_shinyapps.R checks the
# start. To go back to shiny's autoload: delete this file.
# =============================================================================
