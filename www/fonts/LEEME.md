# Fuentes guardadas dentro de la app

| Archivo | Fuente | Cubre |
|---|---|---|
| `fraunces-latin.woff2` | Fraunces (variable, 400–600) | Latín básico: español e inglés, acentos y ñ |
| `fraunces-latin-ext.woff2` | Fraunces (variable, 400–600) | Latín extendido |
| `lato-400-latin.woff2` | Lato 400 | Latín básico (U+0000–00FF, € y comillas) |
| `lato-700-latin.woff2` | Lato 700 | Latín básico |
| `lato-400-italic-latin.woff2` | Lato 400 itálica | Latín básico |

- **Origen:** los mismos archivos que usa el lienzo de Design de Panorama (`hopdesk_coord/requisiciones/referencia/`), que son los cortes de Google Fonts.
- **Licencia:** Fraunces es de The Fraunces Project Authors (https://github.com/undercasetype/Fraunces) y se distribuye con la **SIL Open Font License 1.1** (https://openfontlicense.org). La licencia permite guardarla y servirla dentro de la app. No se vende sola, y conserva su nombre y su aviso de copyright.
- **Dónde se usa:** `www/hd_marca.css` declara la fuente. La usa cualquier elemento dentro de la clase `.hd-marca`.
- **Por qué va dentro de la app:** así no depende de un servicio externo al cargar la página.
- **Lato** (T136): la pantalla la recibe con el tema de la app (bslib, flatly). Estos tres cortes son para los **PDF** que imprime Chrome en el servidor (reporte financiero, Flujo, Actividad y Archivos de pago): `documento_fuentes_css()` (`R/tema_registro.R`) los incrusta en el HTML, así que el PDF nunca depende de la red. Origen: los mismos cortes de Google Fonts que trae bslib (`bslib/fonts/`). Licencia: Lato es de Łukasz Dziedzic y se distribuye con la **SIL Open Font License 1.1** (https://openfontlicense.org), con las mismas condiciones que Fraunces.
