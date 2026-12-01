param(
  [switch]$NoLaunch
)

$ErrorActionPreference = "Stop"
$Repo = "DKutzen22/pharos"

function Find-Rscript {
  $cmd = Get-Command Rscript.exe -ErrorAction SilentlyContinue
  if ($cmd) { return $cmd.Source }
  $candidates = Get-ChildItem "C:\Program Files\R\R-*\bin\Rscript.exe" -ErrorAction SilentlyContinue |
    Sort-Object FullName -Descending
  if ($candidates -and $candidates.Count -gt 0) {
    return $candidates[0].FullName
  }
  return $null
}

$Rscript = Find-Rscript
if (-not $Rscript) {
  Write-Host "[Pharos] Rscript.exe not found. Installing R via winget..."
  if (-not (Get-Command winget.exe -ErrorAction SilentlyContinue)) {
    throw "winget.exe not found. Please install R (>= 4.2.0) from https://cran.r-project.org/bin/windows/base/"
  }
  winget.exe install -e --id RProject.R --accept-package-agreements --accept-source-agreements
  $Rscript = Find-Rscript
  if (-not $Rscript) {
    throw "R installation completed, but Rscript.exe was not found. Restart PowerShell and re-run."
  }
}

Write-Host "[Pharos] Using Rscript: $Rscript"

$InstallExpr = @"
if (!requireNamespace("pak", quietly = TRUE)) {
  install.packages("pak", repos = "https://cloud.r-project.org")
}
tryCatch(
  pak::pak("$Repo@*release", upgrade = FALSE, ask = FALSE),
  error = function(e) pak::pak("$Repo", upgrade = FALSE, ask = FALSE)
)
"@
& $Rscript -e $InstallExpr

# Create Windows Desktop .lnk shortcut
$IconPath = (& $Rscript -e 'cat(system.file("app/www/pharos.ico", package = "pharos"))' 2>$null | Out-String).Trim()
$Desktop = [Environment]::GetFolderPath("Desktop")
$ShortcutPath = Join-Path $Desktop "Pharos.lnk"
$WshShell = New-Object -ComObject WScript.Shell
$Shortcut = $WshShell.CreateShortcut($ShortcutPath)
$Shortcut.TargetPath = $Rscript
$Shortcut.Arguments = "-e `"pharos::run_pharos_app(launch.browser = TRUE)`""
$Shortcut.WorkingDirectory = $env:USERPROFILE
$Shortcut.Description = "Pharos Phage Genome Analytics Hub"
if ($IconPath -and (Test-Path $IconPath)) {
  $Shortcut.IconLocation = "$IconPath,0"
}
$Shortcut.Save()
Write-Host "[Pharos] Created Windows Desktop shortcut at $ShortcutPath"

if (-not $NoLaunch) {
  Write-Host "[Pharos] Launching Pharos..."
  & $Rscript -e "pharos::run_pharos_app(launch.browser = TRUE)"
}
