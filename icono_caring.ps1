# Icono de los ficheros .caring en el Explorador de Windows (solo para el usuario actual,
# sin permisos de administrador).
#
#   Poner:   powershell -ExecutionPolicy Bypass -File icono_caring.ps1
#   Quitar:  powershell -ExecutionPolicy Bypass -File icono_caring.ps1 -Quitar
#
# Necesita caring-icono.ico junto al script o en inst\app\www\img.
param([switch]$Quitar)
$ErrorActionPreference = "Stop"

$tipo      = "caring2.proyecto"
$claveExt  = "HKCU:\Software\Classes\.caring"
$claveTipo = "HKCU:\Software\Classes\$tipo"
$carpeta   = Join-Path $env:LOCALAPPDATA "caring2"
$destino   = Join-Path $carpeta "caring-icono.ico"

$actual = if (Test-Path $claveExt) { (Get-Item $claveExt).GetValue("") }

if ($Quitar) {
  if ($actual -eq $tipo) {
    Remove-ItemProperty -Path $claveExt -Name "(default)"
    $k = Get-Item $claveExt
    if ($k.SubKeyCount -eq 0 -and $k.ValueCount -eq 0) { Remove-Item $claveExt }
  }
  if (Test-Path $claveTipo) { Remove-Item $claveTipo -Recurse }
  if (Test-Path $destino) { Remove-Item $destino }
  $mensaje = "Icono de .caring quitado."
} else {
  if ($actual -and $actual -ne $tipo) {
    throw "La extension .caring ya esta asociada a '$actual'. No se ha cambiado nada."
  }
  $origen = @((Join-Path $PSScriptRoot "caring-icono.ico"),
              (Join-Path $PSScriptRoot "inst\app\www\img\caring-icono.ico")) |
            Where-Object { Test-Path $_ } | Select-Object -First 1
  if (-not $origen) { throw "No encuentro caring-icono.ico." }
  # Se copia a una carpeta fija: el icono sigue aunque se mueva o borre caring2.
  New-Item -ItemType Directory -Path $carpeta -Force | Out-Null
  Copy-Item $origen $destino -Force
  New-Item -Path "$claveTipo\DefaultIcon" -Force | Out-Null
  Set-Item -Path $claveTipo -Value "Proyecto de caring2"
  Set-Item -Path "$claveTipo\DefaultIcon" -Value "`"$destino`",0"
  if (-not (Test-Path $claveExt)) { New-Item -Path $claveExt | Out-Null }
  Set-Item -Path $claveExt -Value $tipo
  $mensaje = "Los ficheros .caring ya tienen el icono de caring2."
}

# Avisa al Explorador de que han cambiado las asociaciones
Add-Type -Namespace Caring -Name Shell -MemberDefinition '[DllImport("shell32.dll")] public static extern void SHChangeNotify(int e, uint f, IntPtr a, IntPtr b);'
[Caring.Shell]::SHChangeNotify(0x08000000, 0, [IntPtr]::Zero, [IntPtr]::Zero)
Write-Host $mensaje
