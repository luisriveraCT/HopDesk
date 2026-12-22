@echo off
rem HopDesk - activa el actualizador local en este equipo (una sola vez).
rem Copia actualizador.ps1 (el texto que va al final de este archivo) a %LOCALAPPDATA%\HopDesk\Actualizador,
rem lo activa con HopDesk, pide la credencial del ERP de cada conexion y programa la tarea oculta.
rem No necesita permisos de administrador, no instala programas y no descarga nada.
rem Lo genera HopDesk (Usuarios > Descargar actualizador). El codigo sirve una sola vez y vence en 24 h.
if /i not "%~1"=="--oculto" (
  start "" "%SystemRoot%\System32\conhost.exe" --headless "%ComSpec%" /c ""%~f0" --oculto"
  exit /b 0
)
setlocal
set "HDSELF=%~f0"
if not defined HOPDESK_ACTUALIZADOR_DIR set "HOPDESK_ACTUALIZADOR_DIR=%LOCALAPPDATA%\HopDesk\Actualizador"
powershell -NoProfile -ExecutionPolicy Bypass -Command "$d = $env:HOPDESK_ACTUALIZADOR_DIR; New-Item -ItemType Directory -Force -Path $d | Out-Null; $t = [IO.File]::ReadAllText($env:HDSELF); $m = '#HOPDESK-' + 'PS1-INICIO#'; $i = $t.LastIndexOf($m); [IO.File]::WriteAllText((Join-Path $d 'actualizador.ps1'), $t.Substring($i + $m.Length).TrimStart().TrimStart([char]0xFEFF), (New-Object Text.UTF8Encoding $true))"
powershell -NoProfile -ExecutionPolicy Bypass -File "%HOPDESK_ACTUALIZADOR_DIR%\actualizador.ps1" -Instalar -PuertaUrl "{{PUERTA_URL}}" -Cliente "{{CLIENTE}}" -Usuario "{{USUARIO}}" -Codigo "{{CODIGO}}"
exit /b %errorlevel%
#HOPDESK-PS1-INICIO#
{{ACTUALIZADOR_PS1}}
