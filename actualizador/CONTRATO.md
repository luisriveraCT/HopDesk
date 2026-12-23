# Actualizador local — contrato entre el equipo y la puerta de entrada

Versión 1.3. Lo mantiene el INTEGRADOR. Diseño completo: `hopdesk_coord/tablas/tareas/ACTUALIZADOR_paso0.md`; FASE 2 (modo servidor): `ACTUALIZADOR_fase2_paso1.md`.

**Cambios de la 1.3 (FASE 2, script 1.1.0):** `config.vps` en el plan (§6), `modo_tarea` en el reporte (§7.2) y la tarea en modo servidor (§8). Los dos campos son opcionales: un equipo 1.0.0 los ignora y sigue igual. La Lambda no cambia: reenvía `plan.objetivos` tal como están, `config` incluida.

Este contrato describe cómo se hablan:
- el script del equipo: `actualizador/equipo/actualizador.ps1`, más el `.cmd` de activación;
- la función Lambda: `actualizador/lambda/index.mjs`, que es la puerta de entrada.

Todo viaja por HTTPS, como JSON en UTF-8, con POST a la URL de la función más la ruta.

## 1. Lo que trae el `.cmd` descargado

La app escribe estos valores en el `.cmd` al generarlo:

| Valor | Ejemplo | Nota |
|---|---|---|
| `PuertaUrl` | `https://xxxx.lambda-url.us-east-1.on.aws` | Sin `/` final |
| `Cliente` | `networks` | El client_id, en minúsculas |
| `Usuario` | `ana.perez` | El usuario de HopDesk que descargó el `.cmd` |
| `Codigo` | Base64url. La app genera 32 caracteres; el equipo acepta de 16 a 64 | Sirve una sola vez y vence en 24 h |

El `.cmd` no trae llaves de AWS, ni credenciales del ERP, ni nombres de empresas.

## 2. Lo que guarda el equipo

Todo se guarda en `%LOCALAPPDATA%\HopDesk\Actualizador\`.

| Archivo | Contenido | Protección |
|---|---|---|
| `actualizador.ps1` | El script | Ninguna (es legible) |
| `config.json` | `PuertaUrl`, `Cliente`, `Usuario`, `IdEquipo` | Ninguna (no tiene secretos) |
| `llave.bin` | La llave privada RSA de 2048 bits, en XML de `ToXmlString($true)` | DPAPI `CurrentUser` |
| `erp_<id_conexion>.bin` | `{"user":"…","password":"…"}` de cada conexión | DPAPI `CurrentUser` |
| `estado.json` | `desfase_seg`, `fallos_firma`, `cada_min` vigente, `huella_activacion` | Ninguna (no tiene secretos) |
| `pendientes\` | Hasta 3 paquetes que no se pudieron subir | Ninguna |
| `actualizador.log` | El registro local. Al pasar 1 MB se renombra a `.log.1` | Ninguna |

La credencial del ERP se le pide al usuario **una sola vez por conexión**, en la activación, o cuando el plan trae una conexión que no tiene `erp_<id>.bin`. Nunca se manda a HopDesk.

## 3. La huella

Son siete campos, todos como texto:

| Campo | De dónde sale | ¿Es núcleo? |
|---|---|---|
| `machine_guid` | `HKLM:\SOFTWARE\Microsoft\Cryptography` → `MachineGuid` | Sí |
| `uuid` | `(Get-CimInstance Win32_ComputerSystemProduct).UUID` | Sí |
| `sid` | `[Security.Principal.WindowsIdentity]::GetCurrent().User.Value` | Sí |
| `nombre_equipo` | `$env:COMPUTERNAME` | No |
| `usuario_windows` | `$env:USERNAME` | No |
| `mac` | La MAC de la tarjeta que sale a internet | No |
| `windows` | `[Environment]::OSVersion.VersionString` | No |

`huella_hash` es el SHA-256 en hexadecimal y minúsculas de `machine_guid|uuid|sid`, con los tres valores en minúsculas y sin espacios alrededor.

Si cambia un campo del núcleo, la corrida se niega. Si cambia otro campo, solo se anota.

## 4. La firma

- Es RSA PKCS#1 v1.5 con SHA-256 (`$rsa.SignData($bytes, 'SHA256')`), sobre los bytes UTF-8 de una cadena con campos separados por `|`.
- La firma viaja en base64 estándar, en el campo `firma`.
- La llave pública viaja como `{"n": "<módulo base64url>", "e": "<exponente base64url>"}`, tomada de `ExportParameters($false)`. Base64url significa sin `=` y con `-` y `_`.

`ts` es la hora UTC en ISO-8601 con `Z`, por ejemplo `2026-12-22T17:30:00Z`. Se le suma `desfase_seg`, que el equipo guarda de la última respuesta (ver 5.3).

## 5. Rutas

### 5.1 `POST /activar`

La llama el `.cmd` una sola vez, al instalar.

Cuerpo:

```json
{ "cliente": "networks", "usuario": "ana.perez", "codigo": "<Codigo>",
  "pub": { "n": "…", "e": "AQAB" }, "huella": { …los 7 campos… },
  "ts": "2026-12-22T17:30:00Z", "version": "1.0.0", "firma": "…" }
```

La firma se calcula sobre `activar|<cliente>|<usuario>|<sha256hex(codigo)>|<ts>|<huella_hash>`.

Respuesta 200:

```json
{ "ok": true, "id_equipo": "eq_0123456789abcdef", "hora_servidor": "2026-12-22T17:30:01Z" }
```

### 5.2 `POST /corrida`

La llama `actualizador.ps1` cada 30 minutos.

Cuerpo:

```json
{ "cliente": "networks", "id_equipo": "eq_…", "ts": "…", "nonce": "<16 hex al azar>",
  "huella": { …los 7 campos… }, "version": "1.0.0", "firma": "…" }
```

La firma se calcula sobre `corrida|<cliente>|<id_equipo>|<ts>|<nonce>|<huella_hash>`.

Respuesta 200:

```json
{ "ok": true, "hora_servidor": "…", "corrida": "20261222T173000Z_ab12cd",
  "cada_min": 30,
  "plan": { "objetivos": [
      { "id_conexion": "c_…", "erp_type": "sap_b1_service_layer", "empresa": "NG",
        "config": { "url": "https://10.0.0.5:50000/b1s/v1", "company": "NG_PROD", "ssl_verify": false },
        "extraccion": { …ver 6… } } ] },
  "urls": { "datos": "https://…prefirmada…", "reporte": "https://…prefirmada…" } }
```

Las dos URLs se suben con `PUT`, con el encabezado `Content-Type: application/json`, y vencen en 10 minutos.

### 5.3 Errores

Todos los errores tienen la forma `{ "ok": false, "error": "<clave>", "hora_servidor": "…" }`.

| HTTP | `error` | Qué hace el equipo |
|---|---|---|
| 400 | `solicitud_invalida` | Lo registra y no reintenta hasta la siguiente repetición |
| 401 | `firma_invalida` | Lo registra. Si se repite 3 veces seguidas, borra la tarea y deja el motivo en el log. El contador vive en `estado.json` |
| 401 | `reloj` | Calcula `desfase_seg = hora_servidor - ahora`, lo guarda y reintenta una vez de inmediato |
| 403 | `codigo_invalido`, `codigo_vencido`, `codigo_usado` | Solo en `/activar`. Avisa al usuario: «Descarga un actualizador nuevo desde HopDesk» |
| 403 | `equipo_desconocido`, `revocado` | Se detiene: borra la tarea programada y deja el motivo en el registro |
| 403 | `huella_cambiada` | Igual que el anterior. HopDesk avisa al Dev |
| 503 | `no_configurado` | Al cliente le falta `plan.json` o `revocados.json`. Reintenta en la siguiente repetición |
| 5xx | (otros) | Reintenta en la siguiente repetición |

## 6. `extraccion` para `sap_b1_service_layer`

```json
{ "familia": "http_odata",
  "login": { "ruta": "/Login", "cuerpo": { "CompanyDB": "{company}", "UserName": "{user}", "Password": "{password}" },
             "cookie": "B1SESSION" },
  "logout": { "ruta": "/Logout" },
  "libros": {
    "AR": { "ruta": "/Invoices", "filtro": "DocumentStatus eq 'bost_Open'",
            "campos": ["DocNum","NumAtCard","CardCode","CardName","FederalTaxID","DocDate","DocDueDate","DocCurrency","DocTotal","DocTotalFc","PaidToDate"] },
    "AP": { "ruta": "/PurchaseInvoices", "filtro": "DocumentStatus eq 'bost_Open'", "campos": [ …los mismos… ] } },
  "pagina": 500, "conexion_seg": 3, "pagina_seg": 8 }
```

El ejecutor `http_odata` sigue estos pasos:

1. Hace `POST {url}{login.ruta}` con el cuerpo, sustituyendo los valores entre `{}` con `config` y la credencial local. Toma la cookie `B1SESSION`.
2. Para cada libro, hace `GET {url}{ruta}?$filter=…&$select=campos&$top=pagina&$skip=n`, con la cookie, `B1S-CaseInsensitive: true` y `Prefer: odata.maxpagesize=<pagina>`. Sin este último, SAP entrega solo 20 filas por página.
   - Toma `value` de cada respuesta.
   - Sigue mientras haya `@odata.nextLink` o la página venga llena, con el tamaño de la primera página como referencia, porque SAP puede limitarlo a 20.
   - Si una página falla con HTTP 401, vuelve a hacer el login una vez.
3. Al terminar, hace `POST {url}{logout.ruta}`.
4. Si `ssl_verify` es `false`, acepta el certificado del servidor del ERP, como hace la app hoy. Esa excepción aplica solo a esa URL.
5. **Prueba de VPN:** antes del login abre una conexión TCP al host y puerto de `url`, con espera de `conexion_seg`. Si falla, no intenta nada más con ese objetivo, ni con otro que tenga el mismo host, y marca `sin_acceso`.

El equipo **no transforma** las filas: sube `value` tal como llega. La conversión al formato de HopDesk ocurre en el servidor.

**`config.vps` (1.3, opcional).** Es la casilla «El actualizador corre en un servidor del cliente (VPS)» de la conexión, en Empresas. Si **algún** objetivo del plan trae `vps = true`, el equipo corre en modo servidor (§8). Si falta, o vale `false`, el equipo corre como siempre: una computadora con VPN. La app vuelve a publicar `plan.json` cada vez que alguien guarda una conexión, pero solo para un cliente que ya tiene uno (S3 dice que existe).

## 7. Lo que se sube

### 7.1 `datos.json`

Solo se sube si al menos un objetivo trajo datos.

```json
{ "version": 1, "cliente": "networks", "id_equipo": "eq_…", "corrida": "…",
  "generado": "…", "objetivos": [
    { "id_conexion": "c_…", "erp_type": "sap_b1_service_layer", "empresa": "NG",
      "estado": "ok", "libros": { "AR": [ {…fila cruda…} ], "AP": [ … ] } } ] }
```

`estado` toma uno de estos valores:

| Estado | Cuándo |
|---|---|
| `ok` | El objetivo trajo datos |
| `sin_acceso` | No había VPN |
| `error_login` | El ERP rechazó la credencial |
| `error` | Cualquier otro fallo |
| `sin_credencial` | El equipo no tiene guardada la credencial de esa conexión |

Solo los objetivos con estado `ok` llevan `libros`. Un libro que responde con 0 filas va como `[]`.

### 7.2 `reporte.json`

Se sube **siempre**, aunque no haya habido VPN.

```json
{ "version": 1, "cliente": "…", "id_equipo": "…", "corrida": "…", "inicio": "…", "fin": "…",
  "duracion_seg": 12.4, "huella": { …los 7 campos… }, "version_actualizador": "1.1.0",
  "modo_tarea": "usuario",
  "objetivos": [ { "id_conexion": "…", "empresa": "NG", "estado": "ok",
                   "filas": { "AR": 412, "AP": 380 }, "seg": 6.1, "error": null } ],
  "subida_datos": "ok" }
```

`subida_datos` vale `ok`, `fallo` o `no_aplica`.

El vigía del servidor (`scripts/actualizador_vigia_job.R`, cada 15 minutos) lee del reporte `modo_tarea`, el `estado` de cada objetivo, `fin` y `huella.nombre_equipo`: un equipo en modo `servidor` que lleva más de 2 h sin un objetivo en `ok` deja un aviso al Dev del cliente y al staff. Un cambio de formato del reporte debe conservar esos campos. El mismo vigía lee `<cliente>/erp_entrante/_negados/`: cada negación por `huella_cambiada` de un equipo no revocado, en cualquier modo, deja un aviso al Dev y al staff con los campos del núcleo que cambiaron y solo los primeros 8 caracteres de la huella nueva (es el «HopDesk avisa al Dev» de §5.3). Una negación por `revocado` no avisa.

`modo_tarea` (1.3) vale `usuario` o `servidor`: el modo con el que quedó registrada la tarea. En la corrida de la activación, antes de registrarla, es el modo que pide el plan. Un equipo 1.0.0 no lo manda. La tabla de equipos de Usuarios lo muestra como «Computadora (VPN)», «Servidor (VPS)» o «—».

### 7.3 Paquetes pendientes

- Si una corrida trae datos, esos datos sustituyen a los pendientes.
- Si una corrida no trae datos (por ejemplo, sin VPN), el equipo sube el pendiente más nuevo a la URL `datos` de esa corrida.
- El paquete subido conserva adentro su `corrida` y su `generado` originales. El servidor promueve por `generado` y por empresa, y nunca reemplaza un dato más nuevo con uno más viejo.
- Se guardan como máximo 3 pendientes; el más viejo se descarta.
- Si `/corrida` falla, no hay URL de reporte. En ese caso solo queda el log local.

## 8. La tarea programada

- Es una tarea por usuario, oculta y sin permisos de administrador.
- Se llama `HopDesk Actualizador`.
- Corre `conhost.exe --headless powershell.exe -NoProfile -NonInteractive -ExecutionPolicy Bypass -File "%LOCALAPPDATA%\HopDesk\Actualizador\actualizador.ps1"`.
- Empieza un minuto después de instalarse y se repite cada `cada_min` minutos (por ahora 30). Si el plan trae otro valor, el script vuelve a registrar la tarea.
- Usa `-StartWhenAvailable -AllowStartIfOnBatteries -DontStopIfGoingOnBatteries -MultipleInstances IgnoreNew -Hidden -ExecutionTimeLimit 00:15:00`.
- **Modo servidor (1.3)**, cuando el plan lo pide (§6):
  - la tarea corre con «ejecutar aunque el usuario no haya iniciado sesión», con la cuenta de Windows que activó (la cuenta propia de HopDesk en la VPS, sin permisos de administrador y con el derecho «Iniciar sesión como proceso por lotes»);
  - la contraseña de esa cuenta se pide **una vez**, en la activación, con un formulario propio. Si Windows no la acepta, se pide otra vez, hasta 3 veces. Solo la guarda la tarea programada (Windows la cifra): nunca va al registro local, a `estado.json`, a `config.json`, a un reporte ni a HopDesk;
  - corre `powershell.exe -NoProfile -NonInteractive -WindowStyle Hidden -ExecutionPolicy Bypass -File "…\actualizador.ps1"`, sin `conhost` (Windows Server 2016 puede no tener `conhost --headless`);
  - la llave del equipo y la credencial del ERP siguen con DPAPI de esa cuenta: con la contraseña guardada, Windows abre su sesión completa en cada corrida;
  - **`cada_min`:** una tarea con contraseña guardada no se puede cambiar sin ella. Si el plan trae otro `cada_min`, la corrida lo anota en el registro local y el cambio se aplica al activar otra vez;
  - si el plan cambia de modo después de la activación (se marca o desmarca la casilla), la corrida lo anota en el registro local y sigue con la tarea que tiene. Para cambiar de modo hay que descargar un actualizador nuevo y activarlo otra vez;
  - la VPS necesita salida por HTTPS (443) a la puerta (`*.lambda-url.us-east-1.on.aws`) y al bucket por su dirección regional (`<bucket>.s3.us-east-1.amazonaws.com`);
  - se necesita Windows PowerShell 5.1 o posterior. Con una versión menor, la activación avisa y no instala nada.
- `actualizador.ps1 -Quitar` borra la tarea y toda la carpeta. No avisa al servidor: para dar de baja el equipo en HopDesk se usa «Revocar» en Usuarios.
- `-Instalar` sigue este orden:
  1. llama a `/activar`;
  2. corre `/corrida` en modo interactivo, que pide con un formulario propio en español (WinForms, siempre al frente, con la empresa y la base) la credencial de cada `id_conexion` que no tenga `erp_<id>.bin`, corre y sube;
  3. registra la tarea.

  En la tarea oculta, una conexión sin credencial queda como `sin_credencial`. `-Ahora` sí pregunta.
- La plantilla del `.cmd` trae el `.ps1` adentro, en el marcador `{{ACTUALIZADOR_PS1}}`, después de la línea `#HOPDESK-PS1-INICIO#`. La app valida los otros 4 marcadores con regex antes de rellenarlos, y el `.ps1` los vuelve a validar.
- **Paginación:** el equipo avanza `$skip` con las filas recibidas y no sigue el texto de `nextLink`. Se detiene con una página vacía, o cuando no hay `nextLink` y la página llega incompleta. El tope es de 2000 páginas por libro.
- `actualizador.ps1 -Ahora` corre una vez en primer plano, para diagnóstico.
- Hay tres variables solo para pruebas, que nunca se usan en un equipo real:
  - `HOPDESK_ACTUALIZADOR_DIR`: otra carpeta en lugar de `%LOCALAPPDATA%\HopDesk\Actualizador`. El `.cmd` también la respeta;
  - `HOPDESK_ACTUALIZADOR_SIN_TAREA=1`: no registra la tarea programada;
  - `HOPDESK_ACTUALIZADOR_SIN_VENTANAS=1`: no muestra ventanas ni avisos.
- El archivo `.cmd` lo escribe la app en UTF-8 sin BOM, con CRLF en todo el archivo. El `.ps1` que se extrae de él es idéntico al del repositorio y se escribe con BOM, para que PowerShell 5.1 lea bien los acentos.
