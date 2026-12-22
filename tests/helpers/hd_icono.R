# tests/helpers/hd_icono.R -- hd_icono() and its colours from R/ui_components.R,
# for tests that source R/pagar_hoy_module.R alone (its Vaciar agenda and
# Descargar buttons carry an hd_icono since 93b41666). Only those two names
# are evaluated; the rest of ui_components.R is not loaded.
for (.e in parse("R/ui_components.R", keep.source = FALSE, encoding = "UTF-8"))
  if (is.call(.e) && as.character(.e[[1]]) %in% c("<-", "=") && is.name(.e[[2]]) &&
      as.character(.e[[2]]) %in% c("HD_ICONO_COLORES", "hd_icono"))
    eval(.e, envir = globalenv())
rm(.e)
