---
title: Installation
description: Install Pharos on macOS, Linux, or Windows via the quick installer, R package manager, or Docker, and configure PHANTOM reference databases.
sidebar:
  label: Installation
  order: 1
---

Pharos requires **R (>= 4.2.0)**. You can install it using the cross-platform installer scripts (which also create desktop/app launchers), directly as an R package via `pak`, or inside Docker.

:::tip[New to the command line? How to open Terminal or PowerShell]
- **macOS:** Press `Cmd + Space`, type `Terminal`, and press `Enter` (or open **Applications → Utilities → Terminal**).
- **Linux:** Press `Ctrl + Alt + T` or open **Terminal** from your application menu.
- **Windows:** Press `Win + X` (or open the Start menu), type `PowerShell`, and open **Windows PowerShell** (or **Windows Terminal**).
:::

## Quick Installer (Recommended)

### macOS & Linux

Run the cross-platform installer script (`scripts/install_pharos.sh`):

```bash
curl -fsSL https://raw.githubusercontent.com/DKutzen22/pharos/main/scripts/install_pharos.sh | bash
```

Pass `--no-launch` if you want to install without immediately opening Pharos:

```bash
curl -fsSL https://raw.githubusercontent.com/DKutzen22/pharos/main/scripts/install_pharos.sh | bash -s -- --no-launch
```

:::caution[Do not run with `sudo` on macOS]
`install_pharos.sh` explicitly rejects `sudo` (`EUID == 0`) on macOS (`Darwin`) because running as root creates root-owned files in `~/Applications/Pharos.app` and `~/Library/Logs`. Always run it as your normal user.
:::

What the script does on each platform:

- **macOS (`Darwin`):**
  1. Checks for `Rscript` (installing `r` via **Homebrew** if missing; requires Homebrew or a manual CRAN R install). Homebrew is a free macOS package manager (`brew.sh`) that installs command-line software, and some R packages also rely on Apple's **Xcode Command Line Tools** (`xcode-select --install`), which provide the C/C++ compilers needed to build packages from source.
  2. Installs `pak` and `DKutzen22/pharos@*release` (falling back to `DKutzen22/pharos` if no release tag is matched).
  3. Builds a signed `~/Applications/Pharos.app` bundle using `osacompile` with `Contents/Resources/launch_pharos.sh`, sets `CFBundleIdentifier` to `org.kutzen.pharos` and `LSUIElement` to `true`, strips `com.apple.quarantine`, ad-hoc codesigns the bundle, and registers it with LaunchServices (`lsregister`).
  4. Launches `Pharos.app` on `http://127.0.0.1:3838` (configurable via `PHAROS_PORT`) with `auto_shutdown = TRUE`.
- **Linux:**
  1. Installs `r-base`, `r-base-dev`, `pandoc`, `libcurl4-openssl-dev`, `libssl-dev`, and `libxml2-dev` via `apt-get` (or `R`, `pandoc`, `libcurl-devel`, `openssl-devel`, `libxml2-devel` via `dnf`) if `Rscript` is absent.
  2. Installs `pharos` via `pak`.
  3. Writes a desktop launcher at `~/.local/share/applications/pharos.desktop`.
- **Windows (Git Bash / MSYS / Cygwin):**
  1. Installs `RProject.R` via `winget.exe` if `Rscript` is missing.
  2. Installs `pharos` via `pak` and creates `Pharos.bat` on the Windows Desktop.

### Windows (PowerShell)

Run `scripts/install_pharos.ps1` in PowerShell:

```powershell
irm https://raw.githubusercontent.com/DKutzen22/pharos/main/scripts/install_pharos.ps1 | iex
```

Pass `-NoLaunch` if you do not want to launch immediately. The script locates `Rscript.exe` (or installs `RProject.R` via `winget.exe`), installs `pharos` via `pak`, and creates a `Pharos.lnk` shortcut on your Desktop.

## R Package Installation

To install Pharos into an existing R (>= 4.2.0) environment:

```r
if (!requireNamespace("pak", quietly = TRUE)) {
  install.packages("pak", repos = "https://cloud.r-project.org")
}
pak::pak("DKutzen22/pharos@*release")
```

To run from a local Git checkout without reinstalling:

```r
shiny::runApp()
# or
pharos::run_pharos_app(port = 3838, host = "127.0.0.1")
```

## Docker

Build and run the container, persisting `/data` for the SQLite database:

```bash
docker build -t pharos .
docker run -p 3838:3838 -v pharos_data:/data pharos
```

Once the container is running, open your web browser and go to **`http://127.0.0.1:3838`** (or `http://localhost:3838`).

## PHANTOM & Reference Databases

If you plan to run the **PHANTOM** annotation pipeline from within Pharos (rather than only importing existing GenBank/PHANTOM outputs), Pharos will auto-detect a local, WSL2, Docker, or SSH PHANTOM installation.

- **Install PHANTOM from GitHub:** In **Import & Pipelines → PHANTOM Pipeline → Run Pipeline**, Pharos displays an installation banner (`install_phantom_from_github()`) if no local PHANTOM installation is detected. It installs PHANTOM into `~/.local/share/pharos/phantom` on macOS/Linux (or `tools::R_user_dir("pharos", "data")/phantom` on Windows). If you installed PHANTOM standalone with `install_phantom.sh`, Pharos also auto-detects `~/.local/share/phantom`.
- **Reference Databases:** Local PHANTOM runs require the `pharokka`, `phold`, and `phynteny` databases (`check_phantom_databases()`), stored under `<phantom_root>/workflow/databases/v1.0.0/`. If any are missing, Pharos prompts you with an **Install Reference DBs** banner (`start_phantom_db_install()`), which runs `phantom db install` asynchronously in the background and logs progress to `~/.local/share/pharos/phantom_db_install.log` (on Unix).
- **SQLite Database:** Post-installation, Pharos stores its SQLite database at `tools::R_user_dir("pharos", "data")/pharos.sqlite` (override with `PHAROS_DB_PATH`).
