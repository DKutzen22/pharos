param(
  [switch]$NoLaunch
)

$ErrorActionPreference = "Stop"
$Repo = "DKutzen22/pharos"

if ($env:PHAROS_NO_LAUNCH -eq "1") {
  $NoLaunch = $true
}

# Ensure TLS 1.2 for PowerShell 5.1 downloads on older Windows 10 / Server builds
try {
  [Net.ServicePointManager]::SecurityProtocol = [Net.ServicePointManager]::SecurityProtocol -bor [Net.SecurityProtocolType]::Tls12
} catch {}

function Refresh-SessionPath {
  $machinePath = [Environment]::GetEnvironmentVariable("Path", "Machine")
  $userPath = [Environment]::GetEnvironmentVariable("Path", "User")
  $combined = @($machinePath, $userPath) | Where-Object { $_ -and $_.Trim().Length -gt 0 }
  if ($combined.Count -gt 0) {
    $env:PATH = ($combined -join ";")
  }
}

function Find-Rscript {
  $searchRoots = @(
    $env:ProgramFiles,
    ${env:ProgramFiles(x86)},
    (Join-Path $env:LOCALAPPDATA "Programs")
  ) | Where-Object { $_ -and (Test-Path $_) }

  $candidates = @()
  foreach ($root in $searchRoots) {
    $rBase = Join-Path $root "R"
    if (Test-Path $rBase) {
      $candidates += Get-ChildItem (Join-Path $rBase "R-*\bin\Rscript.exe") -ErrorAction SilentlyContinue
      $candidates += Get-ChildItem (Join-Path $rBase "R-*\bin\x64\Rscript.exe") -ErrorAction SilentlyContinue
    }
  }

  foreach ($regKey in @("HKLM:\SOFTWARE\R-core\R", "HKCU:\SOFTWARE\R-core\R")) {
    if (Test-Path $regKey) {
      try {
        $instPath = (Get-ItemProperty -Path $regKey -ErrorAction SilentlyContinue).InstallPath
        if ($instPath) {
          $exe = Join-Path $instPath "bin\Rscript.exe"
          if (Test-Path $exe) { $candidates += Get-Item $exe }
        }
      } catch {}
    }
  }

  if ($candidates.Count -gt 0) {
    $sorted = $candidates | Sort-Object {
      if ($_.FullName -match 'R-(\d+\.\d+\.\d+)') { [version]$Matches[1] } else { [version]'0.0.0' }
    } -Descending
    return $sorted[0].FullName
  }

  # Fallback to PATH, warning if Conda/Pixi R is picked up
  $cmd = Get-Command Rscript.exe -ErrorAction SilentlyContinue
  if ($cmd) {
    if ($cmd.Source -match 'conda|miniforge|anaconda|pixi') {
      Write-Warning "[Pharos] Found Conda/Pixi Rscript at $($cmd.Source); standard CRAN R is recommended on Windows."
    }
    return $cmd.Source
  }
  return $null
}

try {
  if ($env:PROCESSOR_ARCHITECTURE -eq "ARM64") {
    Write-Host "[Pharos] Note: Windows ARM64 detected. CRAN R runs reliably under x64 emulation if native ARM64 binaries are unavailable." -ForegroundColor Yellow
  }

  $Rscript = Find-Rscript
  if (-not $Rscript) {
    Write-Host "[Pharos] Rscript.exe not found. Installing R..."
    $wingetOk = $false
    if (Get-Command winget.exe -ErrorAction SilentlyContinue) {
      winget.exe install -e --id RProject.R --accept-package-agreements --accept-source-agreements
      if ($LASTEXITCODE -eq 0) {
        $wingetOk = $true
      } else {
        Write-Warning "[Pharos] Machine-wide winget install exited with $LASTEXITCODE; retrying with --scope user..."
        winget.exe install -e --id RProject.R --scope user --accept-package-agreements --accept-source-agreements
        if ($LASTEXITCODE -eq 0) { $wingetOk = $true }
      }
      Refresh-SessionPath
      $Rscript = Find-Rscript
    }

    if (-not $Rscript) {
      Write-Host "[Pharos] Falling back to official CRAN Windows R installer..."
      $cranBase = "https://cran.r-project.org/bin/windows/base/"
      $page = Invoke-WebRequest -Uri $cranBase -UseBasicParsing
      $exeMatch = [regex]::Match($page.Content, 'href="(R-[0-9\.]+-win\.exe)"')
      if (-not $exeMatch.Success) {
        throw "Could not resolve CRAN R Windows installer URL. Install R (>= 4.2.0) manually from $cranBase"
      }
      $exeUrl = $cranBase + $exeMatch.Groups[1].Value
      $exePath = Join-Path $env:TEMP $exeMatch.Groups[1].Value
      Invoke-WebRequest -Uri $exeUrl -OutFile $exePath -UseBasicParsing
      $proc = Start-Process -FilePath $exePath -ArgumentList "/VERYSILENT", "/NORESTART", "/CURRENTUSER" -Wait -PassThru
      Remove-Item -Path $exePath -Force -ErrorAction SilentlyContinue
      if ($proc.ExitCode -ne 0) {
        throw "CRAN R installer failed (exit code $($proc.ExitCode)). Install R (>= 4.2.0) manually from $cranBase"
      }
      Refresh-SessionPath
      $Rscript = Find-Rscript
    }

    if (-not $Rscript) {
      throw "R installation completed, but Rscript.exe was not found. Restart PowerShell and re-run."
    }
  }

  Write-Host "[Pharos] Using Rscript: $Rscript"

  # Warn if running R sessions may lock DLLs during pak::pak()
  $runningR = Get-Process -Name "R", "Rscript", "rsession", "rsession-utf8" -ErrorAction SilentlyContinue
  if ($runningR) {
    Write-Warning "[Pharos] Active R processes detected. Close R/Positron/Pharos if package DLL replacement fails."
  }

  # Avoid OneDrive or UNC paths for R_LIBS_USER
  $currRLibs = $env:R_LIBS_USER
  if ($currRLibs -and ($currRLibs -match 'OneDrive' -or $currRLibs.StartsWith('\\'))) {
    $rVerShort = (& $Rscript --vanilla -e 'cat(paste0(R.version$major, ".", strsplit(R.version$minor, "\\.")[[1]][1]))' 2>$null | Out-String).Trim()
    if ($rVerShort) {
      $safeLib = Join-Path $env:LOCALAPPDATA "R\win-library\$rVerShort"
      $env:R_LIBS_USER = $safeLib
      Write-Host "[Pharos] Using local R_LIBS_USER: $safeLib"
    }
  }

  $InstallExpr = @"
user_lib <- Sys.getenv("R_LIBS_USER")
if (nzchar(user_lib)) {
  if (!dir.exists(user_lib)) dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)
  if (dir.exists(user_lib)) .libPaths(unique(c(user_lib, .libPaths())))
}
if (!requireNamespace("pak", quietly = TRUE)) {
  install.packages("pak", lib = .libPaths()[1], repos = "https://cloud.r-project.org")
}
tryCatch(
  pak::pak("$Repo@*release", upgrade = FALSE, ask = FALSE),
  error = function(e) {
    msg <- conditionMessage(e)
    if (grepl("Can't find any release|No release|not found|404", msg, ignore.case = TRUE)) {
      pak::pak("$Repo", upgrade = FALSE, ask = FALSE)
    } else {
      stop(e)
    }
  }
)
"@

  $tmpScript = [IO.Path]::ChangeExtension([IO.Path]::GetTempFileName(), ".R")
  try {
    [IO.File]::WriteAllText($tmpScript, $InstallExpr, [Text.UTF8Encoding]::new($false))
    & $Rscript --vanilla $tmpScript
    if ($LASTEXITCODE -ne 0) {
      throw "Pharos R package installation failed (exit code $LASTEXITCODE)."
    }
  } finally {
    if (Test-Path $tmpScript) { Remove-Item -Path $tmpScript -Force -ErrorAction SilentlyContinue }
  }

  # Resolve pharos.ico safely (PS 5.1 treats 2>$null stderr under Stop as terminating)
  $prevEAP = $ErrorActionPreference
  $ErrorActionPreference = "Continue"
  $IconPath = (& $Rscript --vanilla -e 'cat(system.file("app/www/pharos.ico", package = "pharos"))' 2>$null | Out-String).Trim()
  $ErrorActionPreference = $prevEAP

  # Resolve Desktop safely (supports OneDrive Known Folder Move)
  $Desktop = [Environment]::GetFolderPath("Desktop")
  if (-not $Desktop -or -not (Test-Path $Desktop)) {
    foreach ($candidate in @("$env:OneDrive\Desktop", "$env:OneDriveCommercial\Desktop", "$env:USERPROFILE\Desktop")) {
      if ($candidate -and (Test-Path $candidate)) { $Desktop = $candidate; break }
    }
  }

  if ($Desktop -and (Test-Path $Desktop)) {
    $ShortcutPath = Join-Path $Desktop "Pharos.lnk"
    $UserHome = [Environment]::GetFolderPath("UserProfile")
    if (-not $UserHome) { $UserHome = $env:USERPROFILE }
    $WshShell = New-Object -ComObject WScript.Shell
    $Shortcut = $WshShell.CreateShortcut($ShortcutPath)
    $Shortcut.TargetPath = $Rscript
    $Shortcut.Arguments = "-e `"tryCatch(pharos::run_pharos_app(launch.browser = TRUE), error = function(e) { message(conditionMessage(e)); readline('Press Enter to close...') })`""
    $Shortcut.WorkingDirectory = $UserHome
    $Shortcut.Description = "Pharos Phage Genome Analytics Hub"
    if ($IconPath -and (Test-Path $IconPath)) {
      $Shortcut.IconLocation = "$IconPath,0"
    }
    $Shortcut.Save()
    Write-Host "[Pharos] Created Windows Desktop shortcut at $ShortcutPath"
  } else {
    Write-Warning "[Pharos] Could not locate Desktop folder; skipping shortcut creation."
  }

  if (-not $NoLaunch) {
    Write-Host "[Pharos] Launching Pharos..."
    & $Rscript -e "pharos::run_pharos_app(launch.browser = TRUE)"
    if ($LASTEXITCODE -ne 0) {
      throw "Pharos exited with code $LASTEXITCODE."
    }
  }
} catch {
  Write-Host "[Pharos] ERROR: $_" -ForegroundColor Red
  if ($Host.Name -eq "ConsoleHost") {
    Read-Host "Press Enter to exit"
  }
  throw
}
