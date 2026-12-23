# HopDesk - actualizador local (Windows, PowerShell 5.1)
#
# Que hace: cada 30 minutos pide su plan a HopDesk, consulta el ERP de la empresa por la VPN que
# ya tiene este equipo y sube la respuesta tal como llega, con direcciones de subida que vencen en
# 10 minutos. No guarda llaves de AWS. La contrasena del ERP no sale de este equipo: se guarda
# cifrada para este usuario de Windows (DPAPI) y solo la usa este script.
#
# Donde vive:   %LOCALAPPDATA%\HopDesk\Actualizador\actualizador.ps1   (se puede abrir con el Bloc de notas)
# Su registro:  %LOCALAPPDATA%\HopDesk\Actualizador\actualizador.log
# Correr ya:    powershell -ExecutionPolicy Bypass -File "%LOCALAPPDATA%\HopDesk\Actualizador\actualizador.ps1" -Ahora
# Quitarlo:     powershell -ExecutionPolicy Bypass -File "%LOCALAPPDATA%\HopDesk\Actualizador\actualizador.ps1" -Quitar
#
# Se instala una vez con Activar-Actualizador-HopDesk.cmd, descargado desde Usuarios en HopDesk.
# No instala programas, no necesita permisos de administrador y no descarga ni ejecuta codigo.
# Modo servidor (VPS, version 1.1.0): cuando el plan trae config.vps = true, la tarea corre aunque nadie
# haya iniciado sesion, con la cuenta de Windows de HopDesk y su contrasena, que guarda solo Windows
# (la tarea programada). Esa contrasena nunca va al registro, a estado.json, a config.json ni a HopDesk.
# Contrato con el servidor: actualizador/CONTRATO.md (version 1.3).
param(
  [switch]$Instalar,
  [switch]$Quitar,
  [switch]$Ahora,
  [string]$PuertaUrl,
  [string]$Cliente,
  [string]$Usuario,
  [string]$Codigo,
  # Solo para las pruebas: carga las funciones y no hace nada mas.
  [switch]$SoloFunciones
)

$VersionActualizador = '1.1.0'
$NombreTarea = 'HopDesk Actualizador'

# Carpeta de trabajo. HOPDESK_ACTUALIZADOR_DIR solo la usan las pruebas, para no tocar la real.
$Dir = if ($env:HOPDESK_ACTUALIZADOR_DIR) { $env:HOPDESK_ACTUALIZADOR_DIR } else { Join-Path $env:LOCALAPPDATA 'HopDesk\Actualizador' }
$RutaScript     = Join-Path $Dir 'actualizador.ps1'
$RutaConfig     = Join-Path $Dir 'config.json'
$RutaEstado     = Join-Path $Dir 'estado.json'
$RutaLlave      = Join-Path $Dir 'llave.bin'
$RutaLog        = Join-Path $Dir 'actualizador.log'
$DirPendientes  = Join-Path $Dir 'pendientes'
$MaxPendientes  = 3
$MaxPaginas     = 2000      # tope por libro, contra un ERP que nunca deja de paginar

$script:Interactivo = $false

Add-Type -AssemblyName System.Security
[Net.ServicePointManager]::SecurityProtocol = [Net.ServicePointManager]::SecurityProtocol -bor [Net.SecurityProtocolType]::Tls12

# Aceptar el certificado del ERP cuando su conexion dice ssl_verify = false. Se pone en cada peticion
# a ese ERP, nunca en todo el proceso: la puerta de HopDesk y las subidas siempre se verifican.
if (-not ('HdActualizadorTls' -as [type])) {
  Add-Type -TypeDefinition @'
using System.Net.Security;
using System.Security.Cryptography.X509Certificates;
public static class HdActualizadorTls {
  static bool Aceptar(object s, X509Certificate c, X509Chain ch, SslPolicyErrors e) { return true; }
  public static RemoteCertificateValidationCallback SinVerificar { get { return Aceptar; } }
}
'@
}

# ============================================================================
# Registro local, archivos y utilidades
# ============================================================================

function Escribir-Log([string]$Texto) {
  try {
    if (-not (Test-Path $Dir)) { return }
    if ((Test-Path $RutaLog) -and (Get-Item $RutaLog).Length -gt 1MB) { Move-Item $RutaLog "$RutaLog.1" -Force }
    $linea = '{0} {1}' -f (Get-Date -Format 'yyyy-MM-dd HH:mm:ss'), $Texto
    [IO.File]::AppendAllText($RutaLog, $linea + "`r`n", (New-Object Text.UTF8Encoding $false))
    if ($script:Interactivo) { Write-Host $Texto }
  } catch { }
}

function A-Json($Objeto) { return (ConvertTo-Json -InputObject $Objeto -Depth 30 -Compress) }

function Guardar-Json([string]$Ruta, $Objeto) {
  [IO.File]::WriteAllText($Ruta, (A-Json $Objeto), (New-Object Text.UTF8Encoding $false))
}

function Leer-Json([string]$Ruta) {
  if (-not (Test-Path $Ruta)) { return $null }
  try { return ([IO.File]::ReadAllText($Ruta, [Text.Encoding]::UTF8) | ConvertFrom-Json) } catch { return $null }
}

# estado.json: lo que el equipo recuerda entre corridas. No lleva secretos.
function Leer-Estado {
  $e = @{ desfase_seg = 0; fallos_firma = 0; cada_min = 30; huella_activacion = $null; detenido = $null; servidor = $false; modo_tarea = $null }
  $j = Leer-Json $RutaEstado
  if ($j) { foreach ($p in $j.PSObject.Properties) { $e[$p.Name] = $p.Value } }
  return $e
}
function Guardar-Estado($Estado) { Guardar-Json $RutaEstado $Estado }

function Proteger([byte[]]$Bytes) {
  return [Security.Cryptography.ProtectedData]::Protect($Bytes, $null, [Security.Cryptography.DataProtectionScope]::CurrentUser)
}
function Desproteger([byte[]]$Bytes) {
  return [Security.Cryptography.ProtectedData]::Unprotect($Bytes, $null, [Security.Cryptography.DataProtectionScope]::CurrentUser)
}

function A-B64Url([byte[]]$Bytes) {
  return [Convert]::ToBase64String($Bytes).TrimEnd('=').Replace('+', '-').Replace('/', '_')
}

function Sha256Hex([string]$Texto) {
  $sha = [Security.Cryptography.SHA256]::Create()
  try { $h = $sha.ComputeHash([Text.Encoding]::UTF8.GetBytes($Texto)) } finally { $sha.Dispose() }
  return (-join ($h | ForEach-Object { $_.ToString('x2') }))
}

function Hex-AlAzar([int]$Bytes) {
  $b = New-Object byte[] $Bytes
  $rng = [Security.Cryptography.RandomNumberGenerator]::Create()
  try { $rng.GetBytes($b) } finally { $rng.Dispose() }
  return (-join ($b | ForEach-Object { $_.ToString('x2') }))
}

# Hora UTC en ISO-8601 con Z, corregida con el desfase que dio el servidor (contrato 4).
function Hora-Ts([double]$DesfaseSeg = 0) {
  return [DateTime]::UtcNow.AddSeconds($DesfaseSeg).ToString('yyyy-MM-ddTHH:mm:ssZ', [Globalization.CultureInfo]::InvariantCulture)
}

function Leer-HoraUtc($Valor) {
  if ($Valor -is [DateTime]) { return $Valor.ToUniversalTime() }
  return [DateTime]::Parse([string]$Valor, [Globalization.CultureInfo]::InvariantCulture,
    [Globalization.DateTimeStyles]::AdjustToUniversal -bor [Globalization.DateTimeStyles]::AssumeUniversal)
}

# ============================================================================
# La llave del equipo y la firma (contrato 2 y 4)
# ============================================================================

function Obtener-Llave {
  if (Test-Path $RutaLlave) {
    $xml = [Text.Encoding]::UTF8.GetString((Desproteger ([IO.File]::ReadAllBytes($RutaLlave))))
    $rsa = New-Object Security.Cryptography.RSACryptoServiceProvider
    $rsa.PersistKeyInCsp = $false
    $rsa.FromXmlString($xml)
    return $rsa
  }
  $rsa = New-Object Security.Cryptography.RSACryptoServiceProvider 2048
  $rsa.PersistKeyInCsp = $false
  [IO.File]::WriteAllBytes($RutaLlave, (Proteger ([Text.Encoding]::UTF8.GetBytes($rsa.ToXmlString($true)))))
  Escribir-Log 'llave del equipo creada (RSA 2048, protegida para este usuario de Windows)'
  return $rsa
}

function Llave-Publica($Rsa) {
  $p = $Rsa.ExportParameters($false)
  return [ordered]@{ n = (A-B64Url $p.Modulus); e = (A-B64Url $p.Exponent) }
}

function Firmar($Rsa, [string]$Texto) {
  return [Convert]::ToBase64String($Rsa.SignData([Text.Encoding]::UTF8.GetBytes($Texto), 'SHA256'))
}

# ============================================================================
# La huella (contrato 3)
# ============================================================================

function Obtener-Mac {
  # La tarjeta que Windows usaria para salir a internet: la que tiene la IP local de esa salida.
  try {
    $u = New-Object Net.Sockets.UdpClient
    $u.Connect('1.1.1.1', 53)
    $ip = $u.Client.LocalEndPoint.Address
    $u.Close()
    foreach ($nic in [Net.NetworkInformation.NetworkInterface]::GetAllNetworkInterfaces()) {
      foreach ($dir in $nic.GetIPProperties().UnicastAddresses) {
        if ($dir.Address.Equals($ip)) {
          $b = $nic.GetPhysicalAddress().GetAddressBytes()
          if ($b.Length) { return (($b | ForEach-Object { $_.ToString('X2') }) -join '-') }
        }
      }
    }
  } catch { }
  return ''
}

function Obtener-Huella {
  $guid = ''
  try { $guid = [string](Get-ItemProperty -Path 'HKLM:\SOFTWARE\Microsoft\Cryptography' -Name MachineGuid -ErrorAction Stop).MachineGuid } catch { }
  $uuid = ''
  try { $uuid = [string](Get-CimInstance Win32_ComputerSystemProduct -ErrorAction Stop).UUID } catch { }
  return [ordered]@{
    machine_guid    = $guid
    uuid            = $uuid
    sid             = [string][Security.Principal.WindowsIdentity]::GetCurrent().User.Value
    nombre_equipo   = [string]$env:COMPUTERNAME
    usuario_windows = [string]$env:USERNAME
    mac             = [string](Obtener-Mac)
    windows         = [string][Environment]::OSVersion.VersionString
  }
}

function Huella-Hash($Huella) {
  $nucleo = @($Huella.machine_guid, $Huella.uuid, $Huella.sid) | ForEach-Object { ([string]$_).Trim().ToLowerInvariant() }
  return (Sha256Hex ($nucleo -join '|'))
}

# ============================================================================
# HTTP: una sola funcion para la puerta, el ERP y las subidas. Nunca lanza: devuelve el codigo.
# ============================================================================

function Enviar-Http {
  param(
    [string]$Metodo, [string]$Url, [byte[]]$Cuerpo = $null, [string]$TipoContenido = 'application/json',
    [hashtable]$Cabeceras = @{}, [int]$EsperaSeg = 30, [string]$Galleta = $null, [switch]$SinVerificarCert
  )
  $r = @{ estado = 0; texto = $null; error = $null; galletas = @{} }
  try {
    $req = [Net.HttpWebRequest]::Create($Url)
    $req.Method = $Metodo
    $req.Timeout = $EsperaSeg * 1000
    $req.ReadWriteTimeout = $EsperaSeg * 1000
    $req.UserAgent = "HopDesk-Actualizador/$VersionActualizador"
    $req.ServicePoint.Expect100Continue = $false
    # Las galletas del ERP van a mano (como httr en la app): CookieContainer de .NET no guardaba la
    # B1SESSION que manda SAP B1 real.
    if ($Galleta) { $req.Headers['Cookie'] = $Galleta }
    if ($SinVerificarCert) { $req.ServerCertificateValidationCallback = [HdActualizadorTls]::SinVerificar }
    foreach ($k in $Cabeceras.Keys) { $req.Headers[$k] = [string]$Cabeceras[$k] }
    if ($null -ne $Cuerpo) {
      $req.ContentType = $TipoContenido
      $req.ContentLength = $Cuerpo.Length
      $s = $req.GetRequestStream(); $s.Write($Cuerpo, 0, $Cuerpo.Length); $s.Close()
    }
    $resp = $null
    try { $resp = $req.GetResponse() }
    catch {
      $we = $_.Exception
      while ($we -and -not ($we -is [Net.WebException])) { $we = $we.InnerException }
      if ($we -and $we.Response) { $resp = $we.Response } else { throw }
    }
    try {
      $r.estado = [int]$resp.StatusCode
      $r.galletas = Leer-Galletas ([string]$resp.Headers['Set-Cookie'])
      $lector = New-Object IO.StreamReader($resp.GetResponseStream(), [Text.Encoding]::UTF8)
      $r.texto = $lector.ReadToEnd(); $lector.Close()
    } finally { $resp.Close() }
  } catch {
    $e = $_.Exception; while ($e.InnerException) { $e = $e.InnerException }
    $r.error = $e.Message
  }
  return $r
}

# El mensaje de error que manda el ERP (SAP: {"error":{"code":…,"message":{"value":…}}}), corto y en una
# linea, para el registro. Nunca lleva el cuerpo que se envio.
function Mensaje-Erp($Texto) {
  if (-not $Texto) { return '' }
  $j = $null; try { $j = $Texto | ConvertFrom-Json } catch { }
  $m = ''
  if ($j -and $j.error) {
    $v = if ($j.error.message.value) { $j.error.message.value } elseif ($j.error.message) { $j.error.message } else { '' }
    $m = ("{0} {1}" -f $j.error.code, $v).Trim()
  } else { $m = [string]$Texto }
  $m = ($m -replace '\s+', ' ').Trim()
  if ($m.Length -gt 160) { $m = $m.Substring(0, 160) + '...' }
  if ($m) { return " ($m)" } else { return '' }
}

# Set-Cookie (varias vienen unidas por comas) -> @{ nombre = valor }. Solo el primer par de cada galleta.
function Leer-Galletas([string]$Cabecera) {
  $g = @{}
  if (-not $Cabecera) { return $g }
  foreach ($parte in [regex]::Split($Cabecera, ',(?=\s*[A-Za-z0-9_.-]+=)')) {
    $m = [regex]::Match($parte, '^\s*([A-Za-z0-9_.-]+)=([^;]*)')
    if ($m.Success) { $g[$m.Groups[1].Value] = $m.Groups[2].Value.Trim() }
  }
  return $g
}

function Json-De($Texto) {
  if (-not $Texto) { return $null }
  try { return ($Texto | ConvertFrom-Json) } catch { return $null }
}

# ============================================================================
# La puerta de entrada (contrato 5)
# ============================================================================

function Llamar-Puerta([string]$Url, [string]$Ruta, $Cuerpo) {
  $bytes = [Text.Encoding]::UTF8.GetBytes((A-Json $Cuerpo))
  $r = Enviar-Http -Metodo 'POST' -Url ($Url + $Ruta) -Cuerpo $bytes -EsperaSeg 30
  $j = Json-De $r.texto
  $clave = if ($j -and $j.error) { [string]$j.error } elseif ($r.error) { 'red' } else { '' }
  return @{ estado = $r.estado; json = $j; error = $clave; detalle = $r.error }
}

function Desfase-De($Json) {
  if (-not $Json -or -not $Json.hora_servidor) { return $null }
  try { return [Math]::Round(((Leer-HoraUtc $Json.hora_servidor) - [DateTime]::UtcNow).TotalSeconds) } catch { return $null }
}

# Llama a /activar o /corrida. Si el servidor dice «reloj», corrige el desfase y repite una vez.
function Llamar-Firmado([string]$Url, [string]$Ruta, $Rsa, $Estado, [scriptblock]$Armar) {
  for ($intento = 1; $intento -le 2; $intento++) {
    $cuerpo = & $Armar ([double]$Estado.desfase_seg)
    $r = Llamar-Puerta $Url $Ruta $cuerpo
    if ($r.estado -eq 401 -and $r.error -eq 'reloj' -and $intento -eq 1) {
      $d = Desfase-De $r.json
      if ($null -eq $d) { return $r }
      $Estado.desfase_seg = $d
      Guardar-Estado $Estado
      Escribir-Log "el reloj de este equipo difiere del servidor; desfase guardado: $d s; se repite"
      continue
    }
    return $r
  }
}

# Lo que se registra, sin registrarlo (contrato 8). Modo usuario: conhost --headless, solo mientras el
# usuario tiene la sesion abierta (la laptop con VPN). Modo servidor: powershell.exe directo (Windows
# Server 2016 puede no tener conhost --headless), con la cuenta actual y "aunque no haya sesion".
function Definir-Tarea([int]$CadaMin, [bool]$Servidor) {
  $args1 = "-NoProfile -NonInteractive -ExecutionPolicy Bypass -File `"$RutaScript`""
  if ($Servidor) {
    $ejecutable = Join-Path $env:SystemRoot 'System32\WindowsPowerShell\v1.0\powershell.exe'
    $argumentos = "-NoProfile -NonInteractive -WindowStyle Hidden -ExecutionPolicy Bypass -File `"$RutaScript`""
    $usuario = "$env:USERDOMAIN\$env:USERNAME"
  } else {
    $ejecutable = Join-Path $env:SystemRoot 'System32\conhost.exe'
    $argumentos = "--headless powershell.exe $args1"
    $usuario = $null
  }
  return [ordered]@{ ejecutable = $ejecutable; argumentos = $argumentos; usuario = $usuario; cada_min = $CadaMin
    servidor = $Servidor; modo = $(if ($Servidor) { 'servidor' } else { 'usuario' }) }
}

function Registrar-Tarea([int]$CadaMin, [bool]$Servidor = $false, [string]$Contrasena = $null) {
  $def = Definir-Tarea $CadaMin $Servidor
  if ($env:HOPDESK_ACTUALIZADOR_SIN_TAREA -eq '1') { Escribir-Log "(pruebas) tarea no registrada; cada $CadaMin min; modo $($def.modo)"; return }
  $accion = New-ScheduledTaskAction -Execute $def.ejecutable -Argument $def.argumentos
  $disparo = New-ScheduledTaskTrigger -Once -At (Get-Date).AddMinutes(1) -RepetitionInterval (New-TimeSpan -Minutes $CadaMin)
  $ajustes = New-ScheduledTaskSettingsSet -StartWhenAvailable -AllowStartIfOnBatteries -DontStopIfGoingOnBatteries `
    -MultipleInstances IgnoreNew -Hidden -ExecutionTimeLimit (New-TimeSpan -Minutes 15)
  if ($Servidor) {
    if (-not $Contrasena) { throw 'falta la contrasena de la cuenta de Windows' }
    Register-ScheduledTask -TaskName $NombreTarea -Action $accion -Trigger $disparo -Settings $ajustes -User $def.usuario `
      -Password $Contrasena -RunLevel Limited `
      -Description 'HopDesk: trae las facturas del ERP de la empresa desde este servidor y las sube a HopDesk.' -Force | Out-Null
  } else {
    Register-ScheduledTask -TaskName $NombreTarea -Action $accion -Trigger $disparo -Settings $ajustes `
      -Description 'HopDesk: trae las facturas del ERP de la empresa por la VPN y las sube a HopDesk.' -Force | Out-Null
  }
  Escribir-Log "tarea '$NombreTarea' registrada: cada $CadaMin min; modo $($def.modo)"
}

function Quitar-Tarea {
  if ($env:HOPDESK_ACTUALIZADOR_SIN_TAREA -eq '1') { return }
  Unregister-ScheduledTask -TaskName $NombreTarea -Confirm:$false -ErrorAction SilentlyContinue
}

# El servidor dijo que este equipo ya no debe correr: se borra la tarea y se deja el motivo.
function Detener([string]$Motivo, $Estado) {
  Quitar-Tarea
  $Estado.detenido = $Motivo
  Guardar-Estado $Estado
  Escribir-Log "DETENIDO: $Motivo. La tarea programada se borro. Para volver a activarlo hay que descargar un actualizador nuevo desde HopDesk."
}

# Atiende los errores del contrato 5.3. Devuelve $true si el equipo se detuvo.
function Atender-Error([string]$Ruta, $R, $Estado) {
  $clave = $R.error
  switch -Regex ($clave) {
    '^firma_invalida$' {
      $Estado.fallos_firma = [int]$Estado.fallos_firma + 1
      Guardar-Estado $Estado
      Escribir-Log "$Ruta : firma_invalida ($($Estado.fallos_firma) seguidas)"
      if ($Estado.fallos_firma -ge 3) { Detener 'firma_invalida tres veces seguidas' $Estado; return $true }
      return $false
    }
    '^(equipo_desconocido|revocado|huella_cambiada)$' { Detener "el servidor respondio $clave (HTTP $($R.estado))" $Estado; return $true }
    '^(codigo_invalido|codigo_vencido|codigo_usado)$' {
      Escribir-Log "$Ruta : $clave. Descarga un actualizador nuevo desde HopDesk."
      return $true
    }
    '^red$' { Escribir-Log "$Ruta : no se pudo hablar con HopDesk ($($R.detalle)); se reintenta en la siguiente repeticion"; return $false }
    default {
      $txt = if ($clave) { $clave } else { 'sin clave de error' }
      Escribir-Log "$Ruta : HTTP $($R.estado) $txt; se reintenta en la siguiente repeticion"
      return $false
    }
  }
}

# ============================================================================
# Credenciales del ERP (contrato 2): una por conexion, cifradas con DPAPI
# ============================================================================

function Ruta-Credencial([string]$IdConexion) { return (Join-Path $Dir ("erp_{0}.bin" -f $IdConexion)) }

function Leer-Credencial([string]$IdConexion) {
  $ruta = Ruta-Credencial $IdConexion
  if (-not (Test-Path $ruta)) { return $null }
  try { return ([Text.Encoding]::UTF8.GetString((Desproteger ([IO.File]::ReadAllBytes($ruta)))) | ConvertFrom-Json) }
  catch { Escribir-Log "la credencial guardada de $IdConexion no se pudo leer en este equipo"; return $null }
}

function Guardar-Credencial([string]$IdConexion, [string]$Usuario, [string]$Contrasena) {
  $json = A-Json ([ordered]@{ user = $Usuario; password = $Contrasena })
  [IO.File]::WriteAllBytes((Ruta-Credencial $IdConexion), (Proteger ([Text.Encoding]::UTF8.GetBytes($json))))
}

# Ventanas (solo en la activacion o con -Ahora), con los colores de HopDesk: marino y oro.
function Nueva-Ventana([string]$Titulo, [int]$Alto) {
  Add-Type -AssemblyName System.Windows.Forms
  Add-Type -AssemblyName System.Drawing
  [Windows.Forms.Application]::EnableVisualStyles()
  $f = New-Object Windows.Forms.Form
  $f.Text = "HopDesk - $Titulo"
  $f.TopMost = $true; $f.StartPosition = 'CenterScreen'; $f.FormBorderStyle = 'FixedDialog'
  $f.MaximizeBox = $false; $f.MinimizeBox = $false; $f.ShowInTaskbar = $true
  $f.BackColor = [Drawing.Color]::White
  $f.Font = New-Object Drawing.Font('Segoe UI', 10)
  $f.AutoScaleMode = 'Dpi'
  $f.ClientSize = New-Object Drawing.Size(440, $Alto)
  $banda = New-Object Windows.Forms.Panel
  $banda.BackColor = [Drawing.ColorTranslator]::FromHtml('#13213A'); $banda.SetBounds(0, 0, 440, 52)
  $marca = New-Object Windows.Forms.Label
  $marca.Text = 'HopDesk'; $marca.ForeColor = [Drawing.ColorTranslator]::FromHtml('#C9AE6E')
  $marca.Font = New-Object Drawing.Font('Segoe UI Semibold', 14); $marca.AutoSize = $true; $marca.Location = New-Object Drawing.Point(18, 12)
  $sub = New-Object Windows.Forms.Label
  $sub.Text = $Titulo; $sub.ForeColor = [Drawing.ColorTranslator]::FromHtml('#E4CF9B'); $sub.AutoSize = $true
  $sub.Location = New-Object Drawing.Point(120, 18)
  $banda.Controls.AddRange(@($marca, $sub))
  $f.Controls.Add($banda)
  return $f
}

function Nuevo-Boton([string]$Texto, [bool]$Principal, [int]$X, [int]$Y) {
  $b = New-Object Windows.Forms.Button
  $b.Text = $Texto; $b.SetBounds($X, $Y, 100, 32); $b.FlatStyle = 'Flat'; $b.Cursor = 'Hand'
  if ($Principal) {
    $b.BackColor = [Drawing.ColorTranslator]::FromHtml('#13213A'); $b.ForeColor = [Drawing.Color]::White
    $b.FlatAppearance.BorderColor = [Drawing.ColorTranslator]::FromHtml('#13213A')
  } else {
    $b.BackColor = [Drawing.Color]::White; $b.ForeColor = [Drawing.ColorTranslator]::FromHtml('#13213A')
    $b.FlatAppearance.BorderColor = [Drawing.ColorTranslator]::FromHtml('#B0924F')
  }
  return $b
}

# Pide la credencial de una conexion. Devuelve @{user; password} o $null si la omiten.
function Pedir-Credencial($Objetivo) {
  $f = Nueva-Ventana 'acceso al ERP' 292
  $l = New-Object Windows.Forms.Label
  $l.Text = ("Escribe el usuario y la contraseña del ERP para la empresa {0} ({1}).`nSe guardan cifrados solo en este equipo y no se envían a HopDesk." -f $Objetivo.empresa, $Objetivo.config.company)
  $l.SetBounds(18, 64, 404, 70)
  $lu = New-Object Windows.Forms.Label; $lu.Text = 'Usuario'; $lu.SetBounds(18, 150, 100, 22)
  $tu = New-Object Windows.Forms.TextBox; $tu.SetBounds(124, 147, 298, 26); $tu.AccessibleName = 'Usuario'
  $lp = New-Object Windows.Forms.Label; $lp.Text = 'Contraseña'; $lp.SetBounds(18, 188, 100, 22)
  $tp = New-Object Windows.Forms.TextBox; $tp.UseSystemPasswordChar = $true; $tp.SetBounds(124, 185, 298, 26); $tp.AccessibleName = 'Contraseña'
  $ok = Nuevo-Boton 'Guardar' $true 214 242; $ok.DialogResult = 'OK'
  $no = Nuevo-Boton 'Omitir' $false 322 242; $no.DialogResult = 'Cancel'
  $f.AcceptButton = $ok; $f.CancelButton = $no
  $f.Controls.AddRange(@($l, $lu, $tu, $lp, $tp, $ok, $no))
  $f.Add_Shown({ $f.Activate(); $tu.Focus() })
  $res = $f.ShowDialog()
  $out = $null
  if ($res -eq 'OK' -and $tu.Text -and $tp.Text) { $out = @{ user = $tu.Text; password = $tp.Text } }
  $f.Dispose()
  return $out
}

# Modo servidor: la contrasena de la cuenta de Windows con la que corre la tarea. Solo la guarda la
# tarea programada (Windows la cifra). Devuelve el texto o $null si la omiten.
function Pedir-ContrasenaWindows([string]$Cuenta) {
  $f = Nueva-Ventana 'tarea en el servidor' 262
  $l = New-Object Windows.Forms.Label
  $l.Text = ("Para que el actualizador corra aunque nadie haya iniciado sesion en este servidor, escribe la contrasena de la cuenta de Windows {0}.`nLa guarda solo Windows, en la tarea programada; no se envia a HopDesk." -f $Cuenta)
  $l.SetBounds(18, 64, 404, 92)
  $lp = New-Object Windows.Forms.Label; $lp.Text = 'Contraseña'; $lp.SetBounds(18, 166, 100, 22)
  $tp = New-Object Windows.Forms.TextBox; $tp.UseSystemPasswordChar = $true; $tp.SetBounds(124, 163, 298, 26); $tp.AccessibleName = 'Contraseña'
  $ok = Nuevo-Boton 'Guardar' $true 214 212; $ok.DialogResult = 'OK'
  $no = Nuevo-Boton 'Cancelar' $false 322 212; $no.DialogResult = 'Cancel'
  $f.AcceptButton = $ok; $f.CancelButton = $no
  $f.Controls.AddRange(@($l, $lp, $tp, $ok, $no))
  $f.Add_Shown({ $f.Activate(); $tp.Focus() })
  $res = $f.ShowDialog()
  $out = $null
  if ($res -eq 'OK' -and $tp.Text) { $out = $tp.Text }
  $f.Dispose()
  return $out
}

# La ventana de arriba, o para las pruebas (SIN_TAREA y SIN_VENTANAS a la vez, nunca una sola) un texto
# inventado de HOPDESK_ACTUALIZADOR_PRUEBA_CLAVE_WINDOWS. Sin ventanas y fuera de pruebas: $null.
function Obtener-ContrasenaWindows([string]$Cuenta) {
  $sinVentanas = $env:HOPDESK_ACTUALIZADOR_SIN_VENTANAS -eq '1'
  if ($sinVentanas -and $env:HOPDESK_ACTUALIZADOR_SIN_TAREA -eq '1') {
    if ($env:HOPDESK_ACTUALIZADOR_PRUEBA_CLAVE_WINDOWS) { return $env:HOPDESK_ACTUALIZADOR_PRUEBA_CLAVE_WINDOWS } else { return $null }
  }
  if ($sinVentanas -or -not $script:Interactivo) { return $null }
  return (Pedir-ContrasenaWindows $Cuenta)
}

# El plan pide modo servidor si alguno de sus objetivos trae config.vps = true (contrato 6).
function Plan-EsServidor($Objetivos) {
  foreach ($o in @($Objetivos | Where-Object { $null -ne $_ })) {
    if ($o.config -and ($o.config.vps -eq $true -or [string]$o.config.vps -eq 'true')) { return $true }
  }
  return $false
}

function Avisar([string]$Texto) {
  Escribir-Log $Texto
  if (-not $script:Interactivo -or $env:HOPDESK_ACTUALIZADOR_SIN_VENTANAS -eq '1') { return }
  try {
    $f = Nueva-Ventana 'actualizador' 196
    $l = New-Object Windows.Forms.Label
    $l.Text = $Texto; $l.SetBounds(18, 68, 404, 72)
    $ok = Nuevo-Boton 'Aceptar' $true 322 148; $ok.DialogResult = 'OK'
    $f.AcceptButton = $ok; $f.CancelButton = $ok
    $f.Controls.AddRange(@($l, $ok))
    $f.Add_Shown({ $f.Activate() })
    [void]$f.ShowDialog(); $f.Dispose()
  } catch { }
}

# ============================================================================
# El ejecutor http_odata (contrato 6)
# ============================================================================

function Probar-Tcp([string]$Servidor, [int]$Puerto, [int]$EsperaSeg) {
  $c = New-Object Net.Sockets.TcpClient
  try {
    $a = $c.BeginConnect($Servidor, $Puerto, $null, $null)
    if (-not $a.AsyncWaitHandle.WaitOne($EsperaSeg * 1000)) { return $false }
    $c.EndConnect($a)
    return $c.Connected
  } catch { return $false } finally { $c.Close() }
}

function Sustituir([string]$Texto, [hashtable]$Valores) {
  return [regex]::Replace($Texto, '\{([A-Za-z0-9_]+)\}', {
      param($m) if ($Valores.ContainsKey($m.Groups[1].Value)) { [string]$Valores[$m.Groups[1].Value] } else { $m.Value } })
}

# Trae un libro completo. Devuelve @{ok; filas; error; necesita_login}.
function Traer-Libro($Base, $Libro, [int]$Pagina, [int]$PaginaSeg, [string]$Galleta, [bool]$SinVerificar) {
  $filas = New-Object Collections.ArrayList
  $partes = @()
  if ($Libro.filtro) { $partes += ('$filter=' + [Uri]::EscapeDataString([string]$Libro.filtro)) }
  if ($Libro.campos) { $partes += ('$select=' + [Uri]::EscapeDataString((@($Libro.campos) -join ','))) }
  $cab = @{ 'B1S-CaseInsensitive' = 'true'; 'Prefer' = "odata.maxpagesize=$Pagina" }
  $skip = 0; $referencia = 0
  for ($n = 0; $n -lt $MaxPaginas; $n++) {
    $url = $Base + $Libro.ruta + '?' + (($partes + @("`$top=$Pagina", "`$skip=$skip")) -join '&')
    $r = Enviar-Http -Metodo 'GET' -Url $url -Cabeceras $cab -EsperaSeg $PaginaSeg -Galleta $Galleta -SinVerificarCert:$SinVerificar
    if ($r.estado -eq 401) { return @{ ok = $false; necesita_login = $true; error = 'HTTP 401' } }
    if ($r.estado -ne 200) {
      $msg = if ($r.error) { $r.error } else { "HTTP $($r.estado)$(Mensaje-Erp $r.texto)" }
      return @{ ok = $false; error = "$($Libro.ruta): $msg" }
    }
    $j = Json-De $r.texto
    if ($null -eq $j) { return @{ ok = $false; error = "$($Libro.ruta): respuesta que no es JSON" } }
    $valor = @($j.value | Where-Object { $null -ne $_ })
    foreach ($f in $valor) { [void]$filas.Add($f) }
    if ($valor.Count -eq 0) { break }
    if ($referencia -eq 0) { $referencia = $valor.Count }
    $hay_mas = [bool]$j.'@odata.nextLink' -or ($valor.Count -ge $referencia)
    if (-not $hay_mas) { break }
    $skip += $valor.Count
  }
  return @{ ok = $true; filas = $filas }
}

function Ejecutar-HttpOdata($Objetivo, $Credencial) {
  $cfg = $Objetivo.config
  $ex = $Objetivo.extraccion
  $base = ([string]$cfg.url).TrimEnd('/')
  $sinVerificar = ($cfg.ssl_verify -eq $false)
  $pagina = if ($ex.pagina) { [int]$ex.pagina } else { 500 }
  $paginaSeg = if ($ex.pagina_seg) { [int]$ex.pagina_seg } else { 8 }
  $nombreGalleta = if ($ex.login.cookie) { [string]$ex.login.cookie } else { 'B1SESSION' }

  $valores = @{}
  foreach ($p in $cfg.PSObject.Properties) { $valores[$p.Name] = $p.Value }
  $valores['user'] = $Credencial.user
  $valores['password'] = $Credencial.password
  $cuerpoLogin = [ordered]@{}
  foreach ($p in $ex.login.cuerpo.PSObject.Properties) {
    $cuerpoLogin[$p.Name] = if ($p.Value -is [string]) { Sustituir $p.Value $valores } else { $p.Value }
  }
  $bytesLogin = [Text.Encoding]::UTF8.GetBytes((A-Json $cuerpoLogin))
  $valores = $null; $cuerpoLogin = $null

  $galletas = $null
  $entrar = {
    $script:_g = $null
    $r = Enviar-Http -Metodo 'POST' -Url ($base + $ex.login.ruta) -Cuerpo $bytesLogin -EsperaSeg $paginaSeg -SinVerificarCert:$sinVerificar
    if ($r.estado -eq 200 -and $r.galletas.ContainsKey($nombreGalleta)) {
      $script:_g = (@($r.galletas.Keys | ForEach-Object { "$_=$($r.galletas[$_])" })) -join '; '
      return @{ ok = $true }
    }
    if ($r.estado -eq 401 -or $r.estado -eq 400 -or $r.estado -eq 403) { return @{ ok = $false; estado = 'error_login'; error = "login: HTTP $($r.estado)$(Mensaje-Erp $r.texto)" } }
    $msg = if ($r.error) { $r.error } elseif ($r.estado -eq 200) { "login sin la galleta $nombreGalleta" } else { "HTTP $($r.estado)$(Mensaje-Erp $r.texto)" }
    return @{ ok = $false; estado = 'error'; error = "login: $msg" }
  }

  $l = & $entrar
  if (-not $l.ok) { return @{ estado = $l.estado; error = $l.error } }
  $galletas = $script:_g
  $libros = [ordered]@{}
  $resultado = $null
  $reintento = $false
  try {
    foreach ($p in $ex.libros.PSObject.Properties) {
      $t = Traer-Libro $base $p.Value $pagina $paginaSeg $galletas $sinVerificar
      if (-not $t.ok -and $t.necesita_login -and -not $reintento) {
        $reintento = $true
        $l = & $entrar
        if (-not $l.ok) { $resultado = @{ estado = $l.estado; error = $l.error }; break }
        $galletas = $script:_g
        $t = Traer-Libro $base $p.Value $pagina $paginaSeg $galletas $sinVerificar
      }
      if (-not $t.ok) { $resultado = @{ estado = 'error'; error = $t.error }; break }
      $libros[$p.Name] = $t.filas
    }
  } finally {
    if ($ex.logout -and $ex.logout.ruta) {
      [void](Enviar-Http -Metodo 'POST' -Url ($base + $ex.logout.ruta) -Cuerpo ([byte[]]@()) -EsperaSeg $paginaSeg -Galleta $galletas -SinVerificarCert:$sinVerificar)
    }
  }
  if ($resultado) { return $resultado }
  return @{ estado = 'ok'; libros = $libros }
}

# ============================================================================
# Una corrida (contrato 5.2 y 7)
# ============================================================================

function Subir([string]$Url, $Objeto) {
  $bytes = [Text.Encoding]::UTF8.GetBytes((A-Json $Objeto))
  $r = Enviar-Http -Metodo 'PUT' -Url $Url -Cuerpo $bytes -TipoContenido 'application/json' -EsperaSeg 120
  return ($r.estado -ge 200 -and $r.estado -lt 300)
}

function Guardar-Pendiente($Datos) {
  New-Item -ItemType Directory -Force -Path $DirPendientes | Out-Null
  $nombre = 'pendiente_{0}.json' -f [DateTime]::UtcNow.ToString('yyyyMMddTHHmmssfff')
  Guardar-Json (Join-Path $DirPendientes $nombre) $Datos
  $todos = @(Get-ChildItem $DirPendientes -Filter 'pendiente_*.json' | Sort-Object Name)
  if ($todos.Count -gt $MaxPendientes) { $todos[0..($todos.Count - $MaxPendientes - 1)] | Remove-Item -Force }
}

function Pendientes { if (-not (Test-Path $DirPendientes)) { return @() }; return @(Get-ChildItem $DirPendientes -Filter 'pendiente_*.json' | Sort-Object Name) }

function Correr {
  $inicio = [DateTime]::UtcNow
  $cfg = Leer-Json $RutaConfig
  if (-not $cfg -or -not $cfg.IdEquipo) { Escribir-Log 'no hay activacion en este equipo (config.json sin IdEquipo); descarga un actualizador nuevo desde HopDesk'; return 1 }
  $estado = Leer-Estado
  $rsa = Obtener-Llave
  $huella = Obtener-Huella
  $hh = Huella-Hash $huella
  if ($estado.huella_activacion -and $estado.huella_activacion -ne $hh) { Escribir-Log 'la huella de este equipo cambio desde la activacion; el servidor decide' }

  $r = Llamar-Firmado $cfg.PuertaUrl '/corrida' $rsa $estado {
    param($desfase)
    $ts = Hora-Ts $desfase; $nonce = Hex-AlAzar 8
    [ordered]@{ cliente = $cfg.Cliente; id_equipo = $cfg.IdEquipo; ts = $ts; nonce = $nonce; huella = $huella
      version = $VersionActualizador; firma = (Firmar $rsa ("corrida|{0}|{1}|{2}|{3}|{4}" -f $cfg.Cliente, $cfg.IdEquipo, $ts, $nonce, $hh)) }
  }
  if ($r.estado -ne 200 -or -not $r.json -or -not $r.json.ok) { [void](Atender-Error '/corrida' $r $estado); return 1 }
  $estado.fallos_firma = 0
  $estado.detenido = $null
  $resp = $r.json
  $corrida = [string]$resp.corrida
  $cadaMin = if ($resp.cada_min) { [int]$resp.cada_min } else { 30 }
  $servidor = Plan-EsServidor $resp.plan.objetivos
  $estado.servidor = $servidor
  $modoPlan = if ($servidor) { 'servidor' } else { 'usuario' }
  if ($estado.modo_tarea -and $estado.modo_tarea -ne $modoPlan) {
    Escribir-Log "el plan pide modo $modoPlan y la tarea de este equipo es modo $($estado.modo_tarea); descarga un actualizador nuevo desde HopDesk y activalo otra vez"
  }
  if ($cadaMin -ne [int]$estado.cada_min) {
    if ($estado.modo_tarea -eq 'servidor') {
      # Una tarea con contrasena guardada no se puede cambiar sin ella (contrato 8): se aplica al activar otra vez.
      Escribir-Log "el plan pide correr cada $cadaMin min; en modo servidor se aplica al activar otra vez (sigue cada $($estado.cada_min) min)"
    } else {
      $estado.cada_min = $cadaMin
      if (-not $Instalar) { try { Registrar-Tarea $cadaMin } catch { Escribir-Log "no se pudo volver a registrar la tarea: $($_.Exception.Message)" } }
    }
  }
  Guardar-Estado $estado

  $objetivosDatos = New-Object Collections.ArrayList
  $objetivosRep = New-Object Collections.ArrayList
  $sinAcceso = @{}
  foreach ($o in @($resp.plan.objetivos | Where-Object { $null -ne $_ })) {
    $t0 = [DateTime]::UtcNow
    $res = $null
    try {
      if ([string]$o.id_conexion -notmatch '^[A-Za-z0-9_-]{1,80}$') { $res = @{ estado = 'error'; error = 'id_conexion no valido' } }
      elseif ($o.extraccion.familia -ne 'http_odata') { $res = @{ estado = 'error'; error = "familia no soportada: $($o.extraccion.familia)" } }
      else {
        $u = [Uri]([string]$o.config.url)
        $llaveHost = $u.Host.ToLowerInvariant()
        $espera = if ($o.extraccion.conexion_seg) { [int]$o.extraccion.conexion_seg } else { 3 }
        if ($sinAcceso.ContainsKey($llaveHost)) { $res = @{ estado = 'sin_acceso'; error = "sin acceso a $($u.Host):$($u.Port)" } }
        elseif (-not (Probar-Tcp $u.Host $u.Port $espera)) { $sinAcceso[$llaveHost] = $true; $res = @{ estado = 'sin_acceso'; error = "sin acceso a $($u.Host):$($u.Port)" } }
        else {
          $cred = Leer-Credencial $o.id_conexion
          if (-not $cred -and $script:Interactivo -and $env:HOPDESK_ACTUALIZADOR_SIN_VENTANAS -ne '1') {
            $p = Pedir-Credencial $o
            if ($p) { Guardar-Credencial $o.id_conexion $p.user $p.password; $p = $null; $cred = Leer-Credencial $o.id_conexion; Escribir-Log "credencial guardada para $($o.id_conexion) ($($o.empresa))" }
          }
          if (-not $cred) { $res = @{ estado = 'sin_credencial'; error = 'este equipo no tiene guardada la credencial de esta conexion' } }
          else { $res = Ejecutar-HttpOdata $o $cred; $cred = $null }
        }
      }
    } catch { $res = @{ estado = 'error'; error = $_.Exception.Message } }
    $seg = [Math]::Round(([DateTime]::UtcNow - $t0).TotalSeconds, 1)
    $filas = [ordered]@{}
    if ($res.estado -eq 'ok') {
      $lb = [ordered]@{}
      foreach ($k in $res.libros.Keys) { $filas[$k] = $res.libros[$k].Count; $lb[$k] = [object[]]@($res.libros[$k]) }
      [void]$objetivosDatos.Add([ordered]@{ id_conexion = $o.id_conexion; erp_type = $o.erp_type; empresa = $o.empresa; estado = 'ok'
          libros = $lb })
    }
    $err = if ($res.estado -eq 'ok') { $null } else { [string]$res.error }
    [void]$objetivosRep.Add([ordered]@{ id_conexion = $o.id_conexion; empresa = $o.empresa; estado = $res.estado; filas = $filas; seg = $seg; error = $err })
    $txtFilas = ($filas.Keys | ForEach-Object { "$_ $($filas[$_])" }) -join ', '
    Escribir-Log ("{0} ({1}): {2}{3}{4}" -f $o.empresa, $o.id_conexion, $res.estado, $(if ($txtFilas) { " - $txtFilas" } else { '' }), $(if ($err) { " - $err" } else { '' }))
  }

  # datos.json: solo si algun objetivo trajo datos. Si no, se intenta un paquete pendiente.
  $subida = 'no_aplica'
  if ($objetivosDatos.Count -gt 0) {
    $datos = [ordered]@{ version = 1; cliente = $cfg.Cliente; id_equipo = $cfg.IdEquipo; corrida = $corrida
      generado = (Hora-Ts $estado.desfase_seg); objetivos = [object[]]$objetivosDatos }
    if (Subir $resp.urls.datos $datos) { $subida = 'ok'; Pendientes | Remove-Item -Force }
    else { $subida = 'fallo'; Guardar-Pendiente $datos; Escribir-Log 'no se pudo subir datos.json; queda pendiente para la siguiente corrida' }
  } else {
    $p = @(Pendientes)
    if ($p.Count -gt 0) {
      $ultimo = $p[-1]
      $bytes = [IO.File]::ReadAllBytes($ultimo.FullName)
      $rr = Enviar-Http -Metodo 'PUT' -Url $resp.urls.datos -Cuerpo $bytes -TipoContenido 'application/json' -EsperaSeg 120
      if ($rr.estado -ge 200 -and $rr.estado -lt 300) { $subida = 'ok'; $p | Remove-Item -Force; Escribir-Log "se subio el paquete pendiente $($ultimo.Name)" }
      else { $subida = 'fallo'; Escribir-Log "el paquete pendiente $($ultimo.Name) tampoco se pudo subir" }
    }
  }

  $fin = [DateTime]::UtcNow
  $reporte = [ordered]@{ version = 1; cliente = $cfg.Cliente; id_equipo = $cfg.IdEquipo; corrida = $corrida
    inicio = $inicio.AddSeconds($estado.desfase_seg).ToString('yyyy-MM-ddTHH:mm:ssZ', [Globalization.CultureInfo]::InvariantCulture)
    fin = $fin.AddSeconds($estado.desfase_seg).ToString('yyyy-MM-ddTHH:mm:ssZ', [Globalization.CultureInfo]::InvariantCulture)
    duracion_seg = [Math]::Round(($fin - $inicio).TotalSeconds, 1); huella = $huella; version_actualizador = $VersionActualizador
    modo_tarea = $(if ($estado.modo_tarea) { [string]$estado.modo_tarea } else { $modoPlan })
    objetivos = [object[]]$objetivosRep; subida_datos = $subida }
  $okRep = Subir $resp.urls.reporte $reporte
  Escribir-Log ("corrida {0}: {1} objetivo(s), datos {2}, reporte {3}" -f $corrida, $objetivosRep.Count, $subida, $(if ($okRep) { 'ok' } else { 'fallo' }))
  return 0
}

# ============================================================================
# Activacion (contrato 5.1)
# ============================================================================

function Validar-Activacion {
  $esLocal = $PuertaUrl -match '^http://(127\.0\.0\.1|localhost)(:\d+)?$'
  if (-not ($PuertaUrl -match '^https://[A-Za-z0-9.-]+(:\d+)?$' -or $esLocal)) { return 'PuertaUrl no valida' }
  if ($Cliente -notmatch '^[a-z0-9_-]{1,64}$') { return 'Cliente no valido' }
  if ($Usuario -notmatch '^[A-Za-z0-9._@-]{1,128}$') { return 'Usuario no valido' }
  if ($Codigo -notmatch '^[A-Za-z0-9_-]{16,64}$') { return 'Codigo no valido' }
  return $null
}

function Activar {
  if ($PSVersionTable.PSVersion.Major -lt 5) { Avisar 'Este equipo necesita Windows PowerShell 5.1 para el actualizador de HopDesk. Pide a sistemas que lo instale (WMF 5.1).'; return 1 }
  $malo = Validar-Activacion
  if ($malo) { Avisar "El archivo de activación está dañado ($malo). Descarga un actualizador nuevo desde HopDesk."; return 1 }
  New-Item -ItemType Directory -Force -Path $Dir | Out-Null
  if ($PSCommandPath -and (Test-Path $PSCommandPath) -and ((Resolve-Path $PSCommandPath).Path -ne $RutaScript)) {
    $texto = [IO.File]::ReadAllText($PSCommandPath)
    [IO.File]::WriteAllText($RutaScript, $texto, (New-Object Text.UTF8Encoding $true))
  }
  $estado = Leer-Estado
  $estado.detenido = $null
  $rsa = Obtener-Llave
  $huella = Obtener-Huella
  $hh = Huella-Hash $huella
  $hashCodigo = Sha256Hex $Codigo
  $pub = Llave-Publica $rsa
  $r = Llamar-Firmado $PuertaUrl '/activar' $rsa $estado {
    param($desfase)
    $ts = Hora-Ts $desfase
    [ordered]@{ cliente = $Cliente; usuario = $Usuario; codigo = $Codigo; pub = $pub; huella = $huella; ts = $ts
      version = $VersionActualizador; firma = (Firmar $rsa ("activar|{0}|{1}|{2}|{3}|{4}" -f $Cliente, $Usuario, $hashCodigo, $ts, $hh)) }
  }
  if ($r.estado -ne 200 -or -not $r.json -or -not $r.json.ok -or -not $r.json.id_equipo) {
    if ($r.error -match '^codigo_') { Avisar 'Este archivo de activación ya no sirve. Descarga un actualizador nuevo desde HopDesk.' }
    else {
      [void](Atender-Error '/activar' $r $estado)
      Avisar "No se pudo activar el actualizador ($(if ($r.error) { $r.error } else { "HTTP $($r.estado)" })). Revisa tu conexión a internet e inténtalo otra vez."
    }
    return 1
  }
  if ([string]$r.json.id_equipo -notmatch '^[A-Za-z0-9_-]{1,80}$') { Avisar 'HopDesk respondió con un identificador de equipo no válido.'; return 1 }
  $d = Desfase-De $r.json
  if ($null -ne $d -and [Math]::Abs($d) -gt 60) { $estado.desfase_seg = $d }
  $estado.huella_activacion = $hh
  $estado.fallos_firma = 0
  Guardar-Estado $estado
  Guardar-Json $RutaConfig ([ordered]@{ PuertaUrl = $PuertaUrl; Cliente = $Cliente; Usuario = $Usuario; IdEquipo = [string]$r.json.id_equipo })
  Escribir-Log "activado: equipo $($r.json.id_equipo), cliente $Cliente, usuario $Usuario"

  [void](Correr)
  $estado = Leer-Estado
  if ($estado.detenido) { Avisar "El actualizador se detuvo: $($estado.detenido)."; return 1 }
  if ([bool]$estado.servidor) {
    $cuenta = "$env:USERDOMAIN\$env:USERNAME"
    $hecho = $false
    for ($i = 1; $i -le 3 -and -not $hecho; $i++) {
      $clave = Obtener-ContrasenaWindows $cuenta
      if (-not $clave) { Avisar "Para el modo servidor se necesita la contraseña de la cuenta de Windows $cuenta. La tarea no quedó programada; vuelve a abrir el archivo de activación."; return 1 }
      try { Registrar-Tarea ([int]$estado.cada_min) $true $clave; $hecho = $true }
      catch { Avisar "Windows no aceptó la contraseña de $cuenta, o la cuenta no tiene el derecho «Iniciar sesión como proceso por lotes» ($($_.Exception.Message))." }
      finally { $clave = $null }
    }
    if (-not $hecho) { return 1 }
    $estado = Leer-Estado; $estado.modo_tarea = 'servidor'; Guardar-Estado $estado
    Avisar "El actualizador de HopDesk quedó instalado en modo servidor. Va a traer las facturas del ERP cada $($estado.cada_min) minutos, aunque nadie haya iniciado sesión en este servidor."
    return 0
  }
  try { Registrar-Tarea ([int]$estado.cada_min) } catch { Avisar "No se pudo programar la tarea: $($_.Exception.Message)"; return 1 }
  $estado = Leer-Estado; $estado.modo_tarea = 'usuario'; Guardar-Estado $estado
  Avisar "El actualizador de HopDesk quedó instalado. Va a traer las facturas del ERP cada $($estado.cada_min) minutos mientras este equipo tenga la VPN conectada."
  return 0
}

# ============================================================================
# Entrada
# ============================================================================

if ($SoloFunciones) { return }

if ($Quitar) {
  Quitar-Tarea
  if (Test-Path $Dir) { Remove-Item -Recurse -Force $Dir -ErrorAction SilentlyContinue }
  Write-Host 'HopDesk: el actualizador se quitó de este equipo (tarea, llave, credenciales y registro).'
  exit 0
}

New-Item -ItemType Directory -Force -Path $Dir | Out-Null

if ($Instalar) {
  $script:Interactivo = $true
  exit (Activar)
}

$script:Interactivo = [bool]$Ahora
try { exit (Correr) }
catch { Escribir-Log "error inesperado: $($_.Exception.Message)"; exit 1 }
