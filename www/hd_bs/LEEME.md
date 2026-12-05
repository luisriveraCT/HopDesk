# www/hd_bs · el tema de Bootstrap ya compilado (PERF5)

**No se edita a mano.** Lo escribe `scripts/generar_bootstrap_css.R` a partir de `hd_bs_theme()` (R/tema_registro.R).

- Son las 5 dependencias que una sesión compila con el tema (`HD_BS_TEMATICAS`): `bootstrap`, `bslib-component-css`, `selectize`, `bootstrap-datepicker` y `shiny-sass`. Están capturadas byte a byte de una sesión viva, y cada una lleva su versión + «.1» para ganarle a la que se compila en ejecución.
- `manifiesto.json` guarda las versiones de bslib, sass, shiny, shinyWidgets y htmltools, la huella del tema y el md5 de cada archivo. `dependencias.rds` guarda los objetos `htmlDependency`.
- **Hay que regenerar** al cambiar `hd_bs_theme()` o al actualizar cualquiera de esos 5 paquetes (también al actualizar rsconnect, si cambia alguno). Si no se regenera:
  - `tests/test_perf5_bootstrap_precompilado.R` falla;
  - la app vuelve al Sass de antes (más lenta, nunca distinta) y escribe en el log la línea `[PERF5] AVISO: SE USA SASS`.

## Fuentes

`bootstrap-*/fonts/*.woff2` y `font.css` son **Lato** (Łukasz Dziedzic), las que el tema flatly descarga de Google Fonts. Su licencia es la SIL Open Font License 1.1; el texto completo está en `OFL-Lato.txt`, junto a ellas. Las glyphicons (`fonts/bootstrap/`) vienen de la capa de compatibilidad con Bootstrap 3 de bslib.
