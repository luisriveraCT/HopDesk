# Pruebas del actualizador del equipo, sin AWS ni SAP (PowerShell 5.1 + Node).
#   powershell -NoProfile -ExecutionPolicy Bypass -File actualizador\equipo\pruebas\probar_actualizador.ps1
# Levanta servidor_pruebas.mjs (la puerta real de la Lambda con S3 en memoria + un SAP falso) y corre
# actualizador.ps1 de verdad: activar -> corrida -> subida, y los errores del contrato.
# Trabaja en carpetas temporales (HOPDESK_ACTUALIZADOR_DIR) y no registra la tarea programada.
$ErrorActionPreference = 'Stop'
$aqui = Split-Path -Parent $MyInvocation.MyCommand.Path
$script = (Resolve-Path (Join-Path $aqui '..\actualizador.ps1')).Path
$PP = 18790; $PS = 18791
$PUERTA = "http://127.0.0.1:$PP"
$global:pasan = 0; $global:fallan = 0
function Ok([string]$Nombre, [bool]$Cond, [string]$Detalle = '') {
  if ($Cond) { $global:pasan++; Write-Host " PASS: $Nombre" }
  else { $global:fallan++; Write-Host " FAIL: $Nombre $Detalle" -ForegroundColor Red }
}
function Get-J([string]$Ruta) { Invoke-RestMethod -Uri "$PUERTA$Ruta" -TimeoutSec 10 }
function Post-J([string]$Ruta) { Invoke-RestMethod -Method Post -Uri "$PUERTA$Ruta" -TimeoutSec 10 }
function Subidos([string]$Patron) { return ,@((Get-J '/_estado') | Where-Object { $_.clave -like $Patron } | ForEach-Object { $_.clave }) }
function Leer-Subido([string]$Clave) { Get-J ('/s3/' + [Uri]::EscapeDataString($Clave)) }
function Correr-Act([string]$DirAct, [string[]]$Argumentos) {
  $env:HOPDESK_ACTUALIZADOR_DIR = $DirAct
  & powershell.exe -NoProfile -ExecutionPolicy Bypass -File $script @Argumentos | Out-Null
  return $LASTEXITCODE
}
function Nuevo-Dir([string]$n) { $d = Join-Path $env:TEMP ("hd_act_prueba_{0}_{1}" -f $n, [Guid]::NewGuid().ToString('N').Substring(0, 6)); New-Item -ItemType Directory -Path $d | Out-Null; $d }
function Ultimo([string[]]$Claves) { @($Claves)[-1] }   # /_estado lista en orden de llegada

$env:HOPDESK_ACTUALIZADOR_SIN_TAREA = '1'
$env:HOPDESK_ACTUALIZADOR_SIN_VENTANAS = '1'
$carpetas = @()
$nodo = Start-Process -FilePath node -ArgumentList @((Join-Path $aqui 'servidor_pruebas.mjs'), $PP, $PS) -PassThru -WindowStyle Hidden
try {
  $listo = $false
  for ($i = 0; $i -lt 40 -and -not $listo; $i++) { Start-Sleep -Milliseconds 250; try { [void](Get-J '/_estado'); $listo = $true } catch { } }
  Ok '0 el servidor de pruebas arranca' $listo
  if (-not $listo) { throw 'sin servidor' }

  # ---------------------------------------------------------------- unidades
  Write-Host '== 1. Huella, llave y firma =='
  $d1 = Nuevo-Dir 'unidad'; $carpetas += $d1
  $env:HOPDESK_ACTUALIZADOR_DIR = $d1
  . $script -SoloFunciones
  $h = [ordered]@{ machine_guid = ' ABC-1 '; uuid = 'Uu-2'; sid = 'S-1-5-21' }
  $esperado = (& node -e "console.log(require('crypto').createHash('sha256').update('abc-1|uu-2|s-1-5-21','utf8').digest('hex'))").Trim()
  Ok '1a huella_hash = sha256 de machine_guid|uuid|sid, en minusculas y sin espacios (igual que Node)' ((Huella-Hash $h) -eq $esperado)
  $hu = Obtener-Huella
  Ok '1b la huella trae los 7 campos y el nucleo no esta vacio' ((@($hu.Keys) -join ',') -eq 'machine_guid,uuid,sid,nombre_equipo,usuario_windows,mac,windows' -and $hu.machine_guid -and $hu.uuid -and $hu.sid)
  $rsa = Obtener-Llave
  $pub = Llave-Publica $rsa
  Ok '1c la llave es RSA 2048 con exponente AQAB en base64url' ($rsa.KeySize -eq 2048 -and $pub.e -eq 'AQAB' -and $pub.n -notmatch '[+/=]')
  $rsa2 = Obtener-Llave
  Ok '1d la llave guardada (DPAPI) es la misma al volver a leerla' ((Llave-Publica $rsa2).n -eq $pub.n)
  $bytes = [IO.File]::ReadAllBytes((Join-Path $d1 'llave.bin'))
  Ok '1e llave.bin no es el XML en claro' (-not ([Text.Encoding]::UTF8.GetString($bytes) -match 'RSAKeyValue|Modulus'))
  $texto = 'corrida|prueba|eq_x|2026-12-22T17:30:00Z|0123456789abcdef|' + ('a' * 64) + '|ñ'
  $tmp = Join-Path $d1 'firma.json'
  [IO.File]::WriteAllText($tmp, (A-Json @{ texto = $texto; firma = (Firmar $rsa $texto); n = $pub.n; e = $pub.e }))
  Ok '1f Node verifica la firma (crypto.verify sha256 con JWK n/e)' ((& node (Join-Path $aqui 'verificar_firma.mjs') $tmp).Trim() -eq 'true')
  [IO.File]::WriteAllText($tmp, (A-Json @{ texto = $texto + 'x'; firma = (Firmar $rsa $texto); n = $pub.n; e = $pub.e }))
  Ok '1g Node rechaza la firma si cambia el texto' ((& node (Join-Path $aqui 'verificar_firma.mjs') $tmp).Trim() -eq 'false')
  Guardar-Credencial 'c_x' 'usuario' 'clave con ñ y "comillas"'
  $c = Leer-Credencial 'c_x'
  Ok '1h la credencial del ERP se guarda con DPAPI y se lee igual' ($c.user -eq 'usuario' -and $c.password -eq 'clave con ñ y "comillas"' -and -not ([IO.File]::ReadAllText((Join-Path $d1 'erp_c_x.bin')) -match 'usuario'))
  Ok '1i Hora-Ts: ISO-8601 UTC con Z y aplica el desfase' ((Hora-Ts 0) -match '^\d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ$' -and ((Leer-HoraUtc (Hora-Ts 3600)) - [DateTime]::UtcNow).TotalSeconds -gt 3500)

  $g = Leer-Galletas 'B1SESSION=abc-1; path=/b1s/v1; HttpOnly; Secure,ROUTEID=.node4; path=/b1s; expires=Wed, 23 Dec 2026 10:00:00 GMT'
  Ok '1j las galletas de SAP se leen a mano: B1SESSION y ROUTEID, aunque la fecha traiga coma' ($g.Count -eq 2 -and $g['B1SESSION'] -eq 'abc-1' -and $g['ROUTEID'] -eq '.node4')
  Ok '1k el mensaje de error de SAP va corto y sin saltos' ((Mensaje-Erp '{"error":{"code":-304,"message":{"lang":"en-us","value":"Fail to get DB\nCredentials"}}}') -eq ' (-304 Fail to get DB Credentials)')

  # ---------------------------------------------------------------- de punta a punta
  Write-Host '== 2. Activar -> corrida -> subida =='
  $d2 = Nuevo-Dir 'e2e'; $carpetas += $d2
  $env:HOPDESK_ACTUALIZADOR_DIR = $d2
  . $script -SoloFunciones
  Guardar-Credencial 'c_prueba' 'manager' 'clave-sap-buena'
  [void](Post-J '/_sap?tope=20&ar=45&ap=0&nextlink=1&expira=0')
  $rc = Correr-Act $d2 @('-Instalar', '-PuertaUrl', $PUERTA, '-Cliente', 'prueba', '-Usuario', 'ana.perez', '-Codigo', 'codigo-de-prueba-0123456789abcdef')
  $cfg = Get-Content (Join-Path $d2 'config.json') -Raw | ConvertFrom-Json
  Ok '2a -Instalar activa: sale 0 y config.json trae IdEquipo' ($rc -eq 0 -and $cfg.IdEquipo -match '^eq_') "rc=$rc"
  $eq = $cfg.IdEquipo
  Ok '2b config.json no trae secretos' (-not ((Get-Content (Join-Path $d2 'config.json') -Raw) -match 'codigo|password|clave'))
  $est = Get-Content (Join-Path $d2 'estado.json') -Raw | ConvertFrom-Json
  Ok '2c estado.json guarda huella_activacion y cada_min 30' ($est.huella_activacion -match '^[0-9a-f]{64}$' -and $est.cada_min -eq 30)
  $dat = Subidos "prueba/erp_entrante/$eq/*_datos.json"; $rep = Subidos "prueba/erp_entrante/$eq/*_reporte.json"
  Ok '2d la corrida de la activacion subio datos.json y reporte.json' ($dat.Count -eq 1 -and $rep.Count -eq 1)
  $D = Leer-Subido $dat[0]; $R = Leer-Subido $rep[0]
  $o = $D.objetivos[0]
  Ok '2e datos.json: 45 filas de AR en 3 paginas de 20 (tope de SAP), AP vacio como []' ($o.estado -eq 'ok' -and @($o.libros.AR).Count -eq 45 -and $o.libros.AP.Count -eq 0 -and ((Invoke-WebRequest -UseBasicParsing "$PUERTA/s3/$([Uri]::EscapeDataString($dat[0]))").Content -match '"AP":\[\]'))
  Ok '2f las filas van crudas, con sus valores (DocNum 1000..1044, DocTotal 1000 y 1037.25)' ($o.libros.AR[0].DocNum -eq 1000 -and $o.libros.AR[44].DocNum -eq 1044 -and $o.libros.AR[0].DocTotal -eq 1000 -and $o.libros.AR[1].DocTotal -eq 1037.25)
  Ok '2g datos.json trae version, cliente, id_equipo, corrida y generado' ($D.version -eq 1 -and $D.cliente -eq 'prueba' -and $D.id_equipo -eq $eq -and $D.corrida -and $D.generado -match 'Z$')
  $ro = $R.objetivos[0]
  Ok '2h reporte.json: ok, filas AR 45 y AP 0, error null, subida ok, huella de 7 campos' ($ro.estado -eq 'ok' -and $ro.filas.AR -eq 45 -and $ro.filas.AP -eq 0 -and $null -eq $ro.error -and $R.subida_datos -eq 'ok' -and @($R.huella.PSObject.Properties).Count -eq 7 -and $R.version_actualizador -eq '1.1.0' -and $R.modo_tarea -eq 'usuario')
  $cu = Get-J '/_sap_cuentas'
  Ok '2i un login y un logout en SAP' ($cu.login -eq 1 -and $cu.logout -eq 1) "login=$($cu.login) logout=$($cu.logout)"

  $rc = Correr-Act $d2 @('-Instalar', '-PuertaUrl', $PUERTA, '-Cliente', 'prueba', '-Usuario', 'ana.perez', '-Codigo', 'codigo-de-prueba-0123456789abcdef')
  Ok '2j el mismo codigo otra vez no activa (codigo_usado) y sale 1' ($rc -eq 1 -and (Get-Content (Join-Path $d2 'actualizador.log') -Raw) -match 'codigo_usado|ya no sirve')

  Write-Host '== 3. Corridas de la tarea =='
  [void](Post-J '/_sap?tope=20&ar=45&ap=7&nextlink=0&expira=0')
  $rc = Correr-Act $d2 @()
  $dat = Subidos "prueba/erp_entrante/$eq/*_datos.json"
  $o = (Leer-Subido (Ultimo $dat)).objetivos[0]
  Ok '3a sin nextLink pagina por pagina llena: 45 AR y 7 AP' ($rc -eq 0 -and $dat.Count -eq 2 -and @($o.libros.AR).Count -eq 45 -and @($o.libros.AP).Count -eq 7)

  [void](Post-J '/_sap?tope=20&ar=45&ap=0&nextlink=1&expira=1')
  $rc = Correr-Act $d2 @()
  $o = (Leer-Subido (Ultimo (Subidos "prueba/erp_entrante/$eq/*_datos.json"))).objetivos[0]
  $cu = Get-J '/_sap_cuentas'
  Ok '3b la sesion de SAP vence a media pagina: rehace el login una vez y trae las 45' ($rc -eq 0 -and @($o.libros.AR).Count -eq 45 -and $cu.login -eq 2) "login=$($cu.login)"

  . $script -SoloFunciones
  Guardar-Credencial 'c_prueba' 'manager' 'clave-mala'
  [void](Post-J '/_sap?tope=20&ar=45&ap=0&nextlink=1&expira=0')
  $antes = (Subidos "prueba/erp_entrante/$eq/*_datos.json").Count
  $rc = Correr-Act $d2 @()
  $R = Leer-Subido (Ultimo (Subidos "prueba/erp_entrante/$eq/*_reporte.json"))
  Ok '3c credencial rechazada: error_login en el reporte, sin datos.json (no_aplica)' ($R.objetivos[0].estado -eq 'error_login' -and $R.subida_datos -eq 'no_aplica' -and (Subidos "prueba/erp_entrante/$eq/*_datos.json").Count -eq $antes)
  Remove-Item (Join-Path $d2 'erp_c_prueba.bin')
  $rc = Correr-Act $d2 @()
  $R = Leer-Subido (Ultimo (Subidos "prueba/erp_entrante/$eq/*_reporte.json"))
  Ok '3d sin credencial guardada (tarea oculta): sin_credencial, sin ventanas' ($rc -eq 0 -and $R.objetivos[0].estado -eq 'sin_credencial')
  Guardar-Credencial 'c_prueba' 'manager' 'clave-sap-buena'

  [void](Post-J '/_plan?sap=http://127.0.0.1:18799/b1s/v1')
  $t0 = Get-Date; $rc = Correr-Act $d2 @(); $seg = ((Get-Date) - $t0).TotalSeconds
  $R = Leer-Subido (Ultimo (Subidos "prueba/erp_entrante/$eq/*_reporte.json"))
  Ok '3e sin VPN: sin_acceso, el reporte se sube igual (no_aplica) y no tarda' ($rc -eq 0 -and $R.objetivos[0].estado -eq 'sin_acceso' -and $R.subida_datos -eq 'no_aplica' -and $seg -lt 30) "seg=$seg"

  Write-Host '== 4. Paquetes pendientes =='
  [void](Post-J "/_plan?sap=http://127.0.0.1:$PS/b1s/v1")
  [void](Post-J '/_s3falla?datos=1')
  $rc = Correr-Act $d2 @()
  $pend = @(Get-ChildItem (Join-Path $d2 'pendientes') -Filter 'pendiente_*.json')
  $R = Leer-Subido (Ultimo (Subidos "prueba/erp_entrante/$eq/*_reporte.json"))
  Ok '4a la subida de datos falla: queda 1 pendiente y el reporte dice fallo' ($pend.Count -eq 1 -and $R.subida_datos -eq 'fallo')
  $orig = Get-Content $pend[0].FullName -Raw | ConvertFrom-Json
  for ($i = 0; $i -lt 3; $i++) { [void](Correr-Act $d2 @()) }
  Ok '4b nunca mas de 3 pendientes' (@(Get-ChildItem (Join-Path $d2 'pendientes') -Filter 'pendiente_*.json').Count -eq 3)
  $ultimoPend = Get-Content (@(Get-ChildItem (Join-Path $d2 'pendientes') -Filter 'pendiente_*.json' | Sort-Object Name)[-1].FullName) -Raw | ConvertFrom-Json
  [void](Post-J '/_s3falla?datos=0')
  [void](Post-J '/_plan?sap=http://127.0.0.1:18799/b1s/v1')
  $rc = Correr-Act $d2 @()
  $ult = Ultimo (Subidos "prueba/erp_entrante/$eq/*_datos.json")
  $D = Leer-Subido $ult
  $R = Leer-Subido (Ultimo (Subidos "prueba/erp_entrante/$eq/*_reporte.json"))
  Ok '4c sin VPN se sube el pendiente mas nuevo con su corrida y generado originales' ($D.corrida -eq $ultimoPend.corrida -and $D.generado -eq $ultimoPend.generado -and $ult -notlike "*$($D.corrida)*" -and $R.subida_datos -eq 'ok')
  Ok '4d y la carpeta de pendientes queda vacia' (@(Get-ChildItem (Join-Path $d2 'pendientes') -Filter 'pendiente_*.json').Count -eq 0)
  [void](Post-J "/_plan?sap=http://127.0.0.1:$PS/b1s/v1")

  Write-Host '== 5. Reloj y errores que detienen =='
  $e = Get-Content (Join-Path $d2 'estado.json') -Raw | ConvertFrom-Json
  $e.desfase_seg = -7200
  [IO.File]::WriteAllText((Join-Path $d2 'estado.json'), ($e | ConvertTo-Json -Compress))
  $rc = Correr-Act $d2 @()
  $e = Get-Content (Join-Path $d2 'estado.json') -Raw | ConvertFrom-Json
  Ok '5a reloj: corrige desfase_seg con hora_servidor y repite una vez' ($rc -eq 0 -and [Math]::Abs($e.desfase_seg) -lt 60 -and (Get-Content (Join-Path $d2 'actualizador.log') -Raw) -match 'desfase guardado') "desfase=$($e.desfase_seg)"

  [void](Post-J "/_huella?equipo=$eq")
  $rc = Correr-Act $d2 @()
  $e = Get-Content (Join-Path $d2 'estado.json') -Raw | ConvertFrom-Json
  Ok '5b huella_cambiada: se detiene y deja el motivo' ($rc -eq 1 -and $e.detenido -match 'huella_cambiada')

  $d3 = Nuevo-Dir 'revocar'; $carpetas += $d3
  [void](Post-J '/_codigo?c=codigo-de-prueba-revocar-00000001')
  $rc = Correr-Act $d3 @('-Instalar', '-PuertaUrl', $PUERTA, '-Cliente', 'prueba', '-Usuario', 'ana.perez', '-Codigo', 'codigo-de-prueba-revocar-00000001')
  $eq3 = (Get-Content (Join-Path $d3 'config.json') -Raw | ConvertFrom-Json).IdEquipo
  $R = Leer-Subido (Ultimo (Subidos "prueba/erp_entrante/$eq3/*_reporte.json"))
  Ok '5c otra activacion sin credencial: queda instalada, sin_credencial en el reporte' ($rc -eq 0 -and $R.objetivos[0].estado -eq 'sin_credencial')
  [void](Post-J "/_revocar?equipo=$eq3")
  $rc = Correr-Act $d3 @()
  $e = Get-Content (Join-Path $d3 'estado.json') -Raw | ConvertFrom-Json
  Ok '5d revocado: se detiene y deja el motivo' ($rc -eq 1 -and $e.detenido -match 'revocado')

  $d4 = Nuevo-Dir 'firma'; $carpetas += $d4
  [void](Post-J '/_codigo?c=codigo-de-prueba-firma-0000000001')
  $rc = Correr-Act $d4 @('-Instalar', '-PuertaUrl', $PUERTA, '-Cliente', 'prueba', '-Usuario', 'ana.perez', '-Codigo', 'codigo-de-prueba-firma-0000000001')
  Remove-Item (Join-Path $d4 'llave.bin')     # otra llave: el servidor no la conoce
  $env:HOPDESK_ACTUALIZADOR_DIR = $d4
  $rcs = @(); for ($i = 0; $i -lt 3; $i++) { $rcs += Correr-Act $d4 @() }
  $e = Get-Content (Join-Path $d4 'estado.json') -Raw | ConvertFrom-Json
  Ok '5e firma_invalida: cuenta 1, 2 y a la tercera se detiene' ($rc -eq 0 -and $e.fallos_firma -eq 3 -and $e.detenido -match 'firma_invalida') "fallos=$($e.fallos_firma) detenido=$($e.detenido)"

  Write-Host '== 6. Registro local =='
  $log = (Get-ChildItem $carpetas -Recurse -Filter 'actualizador.log*' | ForEach-Object { Get-Content $_.FullName -Raw }) -join "`n"
  Ok '6a ningun registro trae la contrasena del ERP ni el codigo de activacion' (-not ($log -match 'clave-sap-buena|clave-mala|codigo-de-prueba'))
  Ok '6b el registro dice cada corrida' ($log -match 'corrida .*: 1 objetivo\(s\), datos ok, reporte ok')
  $env:HOPDESK_ACTUALIZADOR_DIR = $d1
  . $script -SoloFunciones
  [IO.File]::WriteAllText($RutaLog, ('x' * 1100000))
  Escribir-Log 'despues de rotar'
  Ok '6c el registro rota al pasar 1 MB' ((Test-Path "$RutaLog.1") -and (Get-Item $RutaLog).Length -lt 1000)

  Write-Host '== 8. El .cmd de activacion =='
  $d5 = Nuevo-Dir 'cmd'; $carpetas += $d5
  Remove-Item $d5
  [void](Post-J '/_codigo?c=codigo-de-prueba-cmd-000000000001')
  $plantilla = [IO.File]::ReadAllText((Join-Path $aqui '..\Activar-Actualizador-HopDesk.plantilla.cmd'))
  Ok '8a la plantilla es ASCII con CRLF y trae los 5 marcadores' (($plantilla -notmatch '[^\x00-\x7F]') -and ($plantilla -notmatch "[^\r]`n") -and (@('{{PUERTA_URL}}', '{{CLIENTE}}', '{{USUARIO}}', '{{CODIGO}}', '{{ACTUALIZADOR_PS1}}') | Where-Object { $plantilla.Contains($_) }).Count -eq 5)
  $cmd = $plantilla.Replace('{{PUERTA_URL}}', $PUERTA).Replace('{{CLIENTE}}', 'prueba').Replace('{{USUARIO}}', 'ana.perez').Replace('{{CODIGO}}', 'codigo-de-prueba-cmd-000000000001').Replace('{{ACTUALIZADOR_PS1}}', [IO.File]::ReadAllText($script))
  $rutaCmd = Join-Path $env:TEMP ('Activar-Actualizador-HopDesk_{0}.cmd' -f [Guid]::NewGuid().ToString('N').Substring(0, 6))
  [IO.File]::WriteAllText($rutaCmd, $cmd, (New-Object Text.UTF8Encoding $false))
  $env:HOPDESK_ACTUALIZADOR_DIR = $d5
  $t0 = Get-Date
  & cmd.exe /c "`"$rutaCmd`"" | Out-Null
  $cfgCmd = $null
  while (((Get-Date) - $t0).TotalSeconds -lt 90 -and -not $cfgCmd) { Start-Sleep -Milliseconds 500; $cfgCmd = Leer-Json (Join-Path $d5 'config.json'); if ($cfgCmd -and -not (Test-Path (Join-Path $d5 'estado.json'))) { $cfgCmd = $null } }
  Start-Sleep -Seconds 3
  Ok '8b el .cmd se relanza oculto, copia el .ps1 (con BOM, sin BOM doble) y activa' ($cfgCmd.IdEquipo -match '^eq_' -and [IO.File]::ReadAllBytes((Join-Path $d5 'actualizador.ps1'))[0..3] -join ',' -eq '239,187,191,35')
  Ok '8c el .ps1 copiado es identico al original' (([IO.File]::ReadAllText((Join-Path $d5 'actualizador.ps1'))).TrimEnd() -eq ([IO.File]::ReadAllText($script)).TrimEnd())
  Remove-Item $rutaCmd -ErrorAction SilentlyContinue

  Write-Host '== 9. Modo servidor (VPS) =='
  $CLAVE_W = 'clave-windows-inventada-9f3k'   # texto inventado; nunca una contrasena real
  # Cuantas lineas, en todos los archivos de una carpeta y en un texto de consola, traen $Texto.
  function Contar-Texto([string]$Carpeta, [string]$Consola, [string]$Texto) {
    $n = @(Get-ChildItem $Carpeta -Recurse -File | ForEach-Object { [IO.File]::ReadAllLines($_.FullName) } | Where-Object { $_.Contains($Texto) }).Count
    return $n + @(($Consola -split "`n") | Where-Object { $_.Contains($Texto) }).Count
  }
  $env:HOPDESK_ACTUALIZADOR_DIR = $d1
  . $script -SoloFunciones
  $tu = Definir-Tarea 30 $false
  Ok '9a (S1) modo usuario: conhost --headless y sin cuenta, como antes' ($tu.ejecutable -like '*\conhost.exe' -and $tu.argumentos -like '--headless powershell.exe *' -and $null -eq $tu.usuario -and $tu.modo -eq 'usuario')
  $s2 = { param($t) $t.ejecutable -like '*\WindowsPowerShell\v1.0\powershell.exe' -and $t.argumentos -match '-WindowStyle Hidden' -and $t.argumentos -notmatch 'headless' -and $t.usuario -eq "$env:USERDOMAIN\$env:USERNAME" -and $t.modo -eq 'servidor' }
  Ok '9b (S2) modo servidor: powershell.exe directo y oculto, sin conhost, con la cuenta actual' (& $s2 (Definir-Tarea 30 $true))
  $m2 = & $s2 (Definir-Tarea 30 $false)   # mutante: Definir-Tarea que ignora -Servidor
  Write-Host "   mutante S2 (ignora -Servidor): $(if ($m2) { 'S2 pasa' } else { 'S2 FALLA' })"
  Ok '9b mutante: ignorar -Servidor hace fallar S2' (-not $m2)

  $env:HOPDESK_ACTUALIZADOR_PRUEBA_CLAVE_WINDOWS = $CLAVE_W
  $env:HOPDESK_ACTUALIZADOR_SIN_TAREA = $null
  $sinTarea = Obtener-ContrasenaWindows 'X\y'
  function Mut-Contrasena { if ($env:HOPDESK_ACTUALIZADOR_PRUEBA_CLAVE_WINDOWS) { return $env:HOPDESK_ACTUALIZADOR_PRUEBA_CLAVE_WINDOWS } return $null }
  $m6 = $null -eq (Mut-Contrasena)
  $env:HOPDESK_ACTUALIZADOR_SIN_TAREA = '1'
  $conTarea = Obtener-ContrasenaWindows 'X\y'
  Ok '9c (S6) la clave de prueba solo vale con SIN_TAREA y SIN_VENTANAS a la vez' ($null -eq $sinTarea -and $conTarea -eq $CLAVE_W)
  Write-Host "   mutante S6 (usarla siempre): $(if ($m6) { 'S6 pasa' } else { 'S6 FALLA' })"
  Ok '9c mutante: usar siempre la variable de prueba hace fallar S6' (-not $m6)

  [void](Post-J '/_plan?vps=1')
  $d6 = Nuevo-Dir 'servidor'; $carpetas += $d6
  [void](Post-J '/_codigo?c=codigo-de-prueba-servidor-000000001')
  $env:HOPDESK_ACTUALIZADOR_DIR = $d6
  . $script -SoloFunciones
  Guardar-Credencial 'c_prueba' 'manager' 'clave-sap-buena'
  $salida = (& powershell.exe -NoProfile -ExecutionPolicy Bypass -File $script -Instalar -PuertaUrl $PUERTA -Cliente prueba -Usuario ana.perez -Codigo 'codigo-de-prueba-servidor-000000001' 2>&1 | Out-String)
  $rc = $LASTEXITCODE
  $e6 = Get-Content (Join-Path $d6 'estado.json') -Raw | ConvertFrom-Json
  $eq6 = (Get-Content (Join-Path $d6 'config.json') -Raw | ConvertFrom-Json).IdEquipo
  $R6 = Leer-Subido (Ultimo (Subidos "prueba/erp_entrante/$eq6/*_reporte.json"))
  $log6 = Get-Content (Join-Path $d6 'actualizador.log') -Raw
  Ok '9d (S3) plan con vps: activa en modo servidor (estado y reporte lo dicen, y el registro tambien)' ($rc -eq 0 -and $e6.servidor -eq $true -and $e6.modo_tarea -eq 'servidor' -and $R6.modo_tarea -eq 'servidor' -and $log6 -match 'modo servidor') "rc=$rc"
  $n4 = Contar-Texto $d6 $salida $CLAVE_W
  Write-Host "   S4: la contrasena de Windows de prueba aparece en $n4 lineas (archivos de la carpeta y consola)"
  Ok '9e (S4) la contrasena de Windows no esta en ningun archivo ni en la consola: 0 lineas' ($n4 -eq 0)
  $d6m = Nuevo-Dir 'servidor_mutante'; $carpetas += $d6m
  Copy-Item (Join-Path $d6 '*') $d6m -Recurse
  [IO.File]::AppendAllText((Join-Path $d6m 'actualizador.log'), "registrada con clave $CLAVE_W`r`n")
  $m4 = Contar-Texto $d6m $salida $CLAVE_W
  Write-Host "   mutante S4 (una linea de registro con la contrasena): $m4 linea(s) -> $(if ($m4 -eq 0) { 'S4 pasa' } else { 'S4 FALLA' })"
  Ok '9e mutante: una linea de registro con la contrasena la detecta S4' ($m4 -ge 1)

  $d7 = Nuevo-Dir 'usuario_cada'; $carpetas += $d7
  [void](Post-J '/_plan?vps=0')
  [void](Post-J '/_codigo?c=codigo-de-prueba-usuario-0000000001')
  $rc7 = Correr-Act $d7 @('-Instalar', '-PuertaUrl', $PUERTA, '-Cliente', 'prueba', '-Usuario', 'ana.perez', '-Codigo', 'codigo-de-prueba-usuario-0000000001')
  $cuenta = { param($d) @([IO.File]::ReadAllLines((Join-Path $d 'actualizador.log')) | Where-Object { $_ -match '\(pruebas\) tarea no registrada' }).Count }
  [void](Post-J '/_plan?vps=1&cada=15')
  $a6 = & $cuenta $d6; [void](Correr-Act $d6 @()); $b6 = & $cuenta $d6
  [void](Post-J '/_plan?vps=0&cada=15')
  $a7 = & $cuenta $d7; [void](Correr-Act $d7 @()); $b7 = & $cuenta $d7
  $log6 = Get-Content (Join-Path $d6 'actualizador.log') -Raw
  Ok '9f (S5) modo servidor y otro cada_min: no vuelve a registrar la tarea y lo anota' ($b6 -eq $a6 -and $log6 -match 'en modo servidor se aplica al activar otra vez') "antes=$a6 despues=$b6"
  Write-Host "   contraste S5 (modo usuario, el que si vuelve a registrar): $a7 -> $b7"
  Ok '9f contraste: en modo usuario el mismo cambio si vuelve a registrar (lo que S5 detectaria en modo servidor)' ($rc7 -eq 0 -and $b7 -eq ($a7 + 1))
  [void](Post-J '/_plan?vps=0&cada=30')
  $env:HOPDESK_ACTUALIZADOR_PRUEBA_CLAVE_WINDOWS = $null

  Write-Host '== 7. Quitar =='
  $rc = Correr-Act $d2 @('-Quitar')
  Ok '7a -Quitar borra toda la carpeta' ($rc -eq 0 -and -not (Test-Path $d2))
} finally {
  if ($nodo -and -not $nodo.HasExited) { Stop-Process -Id $nodo.Id -Force }
  foreach ($c in $carpetas) { if (Test-Path $c) { Remove-Item -Recurse -Force $c -ErrorAction SilentlyContinue } }
}
Write-Host ''
Write-Host "=== resultados: $global:pasan pasan, $global:fallan fallan ==="
exit $(if ($global:fallan) { 1 } else { 0 })
