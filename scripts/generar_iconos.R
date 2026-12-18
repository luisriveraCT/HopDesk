# =============================================================================
# scripts/generar_iconos.R
# The browser and phone icons, from the emblem (hd_emblema()) and the brand
# colours of the registry (R/tema_registro.R, theme Marca: the bar's navy and
# the emblem's gold). An icon is shown before anyone is known, so it is the
# brand's in every theme, like the access pages. Run it after changing the
# emblem or those colours, and commit the four files:
#   www/favicon.svg           the Rosa (simple) on navy, rounded corners
#   www/favicon-32.png        the same, 32 px  (browsers without SVG icons)
#   www/favicon-16.png        the same, 16 px
#   www/apple-touch-icon.png  the full Rosa on navy, 180 px, square (iOS rounds it)
# The PNGs are screenshots of the SVG in headless Chrome (chromote): needs a
# Chrome turn (rule 28). Nothing is read from or written to S3.
#   "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" --vanilla scripts/generar_iconos.R
# =============================================================================
if (!file.exists("R/tema_registro.R")) stop("Run from the repo root.")
e <- new.env()
sys.source("R/tema_registro.R", envir = e)

icono_svg <- e$hd_icono_svg
escribir <- function(texto, destino) {
  con <- file(destino, open = "wb"); writeLines(texto, con, sep = "\n", useBytes = TRUE); close(con)
  cat("Escrito:", destino, "\n")
}

escribir(icono_svg(32, TRUE, 0.25), "www/favicon.svg")

if (!identical(Sys.getenv("ICONOS_SOLO_SVG"), "1")) {
  suppressPackageStartupMessages(library(chromote))
  # One fresh tab per icon, a 200 px viewport and a clip at the icon's size:
  # a 16 px viewport, or a second navigation in the same tab, detaches Chrome.
  png <- function(svg, tam, destino) {
    b <- ChromoteSession$new()
    on.exit(try(b$close(), silent = TRUE), add = TRUE)
    invisible(b$Emulation$setDefaultBackgroundColorOverride(color = list(r = 0, g = 0, b = 0, a = 0)))
    invisible(b$Emulation$setDeviceMetricsOverride(width = 200L, height = 200L, deviceScaleFactor = 1, mobile = FALSE))
    html <- paste0('<!DOCTYPE html><html><body style="margin:0;background:transparent">', svg, '</body></html>')
    invisible(b$Page$navigate(paste0("data:text/html;base64,", jsonlite::base64_enc(charToRaw(html))), wait_ = TRUE))
    r <- b$Page$captureScreenshot(format = "png", clip = list(x = 0, y = 0, width = tam, height = tam, scale = 1))
    writeBin(jsonlite::base64_dec(r$data), destino)
    cat("Escrito:", destino, "\n")
  }
  png(icono_svg(32, TRUE, 0.25),  32L,  "www/favicon-32.png")
  png(icono_svg(16, TRUE, 0.25),  16L,  "www/favicon-16.png")
  png(icono_svg(180, FALSE, 0),   180L, "www/apple-touch-icon.png")
}
