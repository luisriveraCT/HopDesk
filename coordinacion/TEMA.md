# TEMA: solicitudes a otros frentes

## 2026-12-21 · Íconos en lugar de emojis

Luis pidió quitar los emojis de toda la interfaz y de los correos y poner
íconos en su lugar («siempre»). En la app el ícono es `hd_icono(nombre, color)`,
que está en `R/ui_components.R`. Pinta un ícono de Font Awesome, el mismo
juego que ya carga la app, y le pone uno de los colores `icono-*`: violeta,
verde, azul, ambar, rojo, oro o turquesa. El color es opcional.

El guardián `tests/test_sin_emojis.R` falla si entra un emoji nuevo. Los
archivos de esta lista quedan en un trinquete con su cuenta actual: cada
dueño baja el número en el guardián al quitar los suyos y, cuando llega a 0,
borra la línea.

### T: `R/hd_table.R`, `R/hd_columnas.R`, `R/hd_registro.R`, `www/hdtable.js`

Las acciones de fila y los botones de celda pintan su `icono` como texto.
Siete son emojis:

| Acción | Emoji actual | Ícono que propongo |
|---|---|---|
| buscar | 🔍 | `magnifying-glass` |
| contactos | 📇 | `address-card` |
| provision | ⚡ (también en `HD_CELDA_BOTONES`) | `bolt`, color oro |
| inactivar | 🚫 | `ban`, color rojo |
| reactivar | 🔄 | `rotate`, color verde |
| desbloquear | 🔓 | `lock-open` |
| erp | 🔌 | `plug` |

Cómo propongo hacerlo:

1. Que `icono` acepte la forma `"fa:<nombre>"` o `"fa:<nombre>:<color>"`.
2. Que `hdtable.js` cree con eso
   `<i class="fa-solid fa-<nombre> hd-ic hd-ic-<color>" aria-hidden="true"></i>`
   en lugar del nodo de texto. Son los sitios donde hoy pone `a.icono` y
   `cfg.botones[bo].icono`.
3. Los glifos tipográficos (✎ ↩ ⇕ ＋ ↶ ✓) pueden quedarse como están.

En `R/hd_registro.R` hay un ⚡ en las `notas` de dos tablas (líneas 65 y 254).
Basta con escribir «Convertir provisión».

### Integrador: `R/global.R`, `R/pagar_hoy_module.R`

- `R/global.R:1072`, la píldora de días preparados del calendario:
  `'<span class="cal-badge cal-badge--staged">⏳ '` cambia a
  `'<span class="cal-badge cal-badge--staged"><i class="fa-solid fa-hourglass-half hd-ic" aria-hidden="true"></i>'`.
- `R/pagar_hoy_module.R:135`:
  `actionButton(ns("clear_all"), "\U0001f5d1 Vaciar agenda",` cambia a
  `actionButton(ns("clear_all"), "Vaciar agenda", icon = hd_icono("trash"),`.
  De paso, ese texto debería salir del diccionario.
- `R/pagar_hoy_module.R:1912`:
  `paste0("⬇ Descargar (", nrow(ok), " pagos)")` cambia a
  `tagList(hd_icono("download"), paste0("Descargar (", nrow(ok), " pagos)"))`.
  Ese texto también debería salir del diccionario.

### E: `R/requisiciones_module.R`

- Línea 845: `htmltools::span("⚠")` cambia a
  `hd_icono("triangle-exclamation", "ambar")`.

### Diccionario (claves `tablas.*` de T y `niveles.correo.*` del integrador)

Ya se hizo en la rama `tema/iconos`. Se quitaron los emojis de 21 valores
`tablas.*` en es y en en. Ahora el ícono, cuando hace falta, lo pone el código
que pinta el texto. También se quitaron los 🎉 de `niveles.correo.*`: los
correos llevan su ícono en un círculo de color.
