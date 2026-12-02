#!/usr/bin/env bash
set -euo pipefail

# Pharos Cross-Platform Installer & Launcher (macOS, Linux, Windows Git Bash)
# Usage: bash scripts/install_pharos.sh [--no-launch]

REPO="DKutzen22/pharos"
NO_LAUNCH=0
for arg in "$@"; do
  case "$arg" in
    --no-launch) NO_LAUNCH=1 ;;
  esac
done

OS_NAME="$(uname -s)"

mac_notify() {
  local msg="$1"
  if [ "${OS_NAME}" = "Darwin" ] && command -v osascript >/dev/null 2>&1; then
    osascript -e "display notification \"${msg}\" with title \"Pharos Installer\"" >/dev/null 2>&1 || true
  fi
}

mac_alert() {
  local msg="$1"
  if [ "${OS_NAME}" = "Darwin" ] && command -v osascript >/dev/null 2>&1; then
    osascript -e "display alert \"Pharos Installer\" message \"${msg}\" as critical" >/dev/null 2>&1 || true
  fi
}

if [ "${OS_NAME}" = "Darwin" ]; then
  LOG_DIR="${HOME}/Library/Logs"
  LOG_FILE="${LOG_DIR}/pharos-install.log"
  mkdir -p "${LOG_DIR}"
  exec >"${LOG_FILE}" 2>&1
  trap 'mac_alert "Installation failed. See ${LOG_FILE} for details."' ERR
  mac_notify "Step 1/4: Checking R installation..."
else
  echo "[Pharos] Detected OS: ${OS_NAME}"
fi

# 1. Ensure R / Rscript is installed
if ! command -v Rscript >/dev/null 2>&1; then
  echo "[Pharos] Rscript not found. Installing R..."
  case "${OS_NAME}" in
    Darwin)
      if ! command -v brew >/dev/null 2>&1; then
        mac_alert "Homebrew is required to install R automatically, or install R from https://cran.r-project.org/bin/macosx/"
        echo "[Pharos] Error: Homebrew is required on macOS to install R automatically."
        echo "Install Homebrew from https://brew.sh or R from https://cran.r-project.org/bin/macosx/"
        exit 1
      fi
      mac_notify "Step 1/4: Installing R via Homebrew..."
      brew install r || brew install --cask r
      ;;
    Linux)
      if command -v apt-get >/dev/null 2>&1; then
        sudo apt-get update
        sudo apt-get install -y r-base r-base-dev pandoc libcurl4-openssl-dev libssl-dev libxml2-dev
      elif command -v dnf >/dev/null 2>&1; then
        sudo dnf install -y R pandoc libcurl-devel openssl-devel libxml2-devel
      else
        echo "[Pharos] Error: Unsupported Linux package manager. Please install R >= 4.2.0 manually."
        exit 1
      fi
      ;;
    MINGW*|MSYS*|CYGWIN*)
      if command -v winget.exe >/dev/null 2>&1; then
        winget.exe install -e --id RProject.R --accept-package-agreements --accept-source-agreements
      else
        echo "[Pharos] Error: winget not found. Please install R from https://cran.r-project.org/bin/windows/base/"
        exit 1
      fi
      ;;
    *)
      echo "[Pharos] Error: Unsupported OS '${OS_NAME}'. Please install R >= 4.2.0 manually."
      exit 1
      ;;
  esac
fi

RSCRIPT_BIN="$(command -v Rscript)"
echo "[Pharos] Using Rscript: ${RSCRIPT_BIN}"

# 2. Install pak & Pharos (CRAN + Bioconductor + GitHub Remotes)
mac_notify "Step 2/4: Installing Pharos and R dependencies..."
"${RSCRIPT_BIN}" -e '
  if (!requireNamespace("pak", quietly = TRUE)) {
    install.packages("pak", repos = "https://cloud.r-project.org")
  }
  tryCatch(
    pak::pak("'"${REPO}"'@*release", upgrade = FALSE, ask = FALSE),
    error = function(e) pak::pak("'"${REPO}"'", upgrade = FALSE, ask = FALSE)
  )
'

# 3. Create OS launch shortcuts
case "${OS_NAME}" in
  Darwin)
    mac_notify "Step 3/4: Creating Pharos.app launcher..."
    APP_DIR="${HOME}/Applications/Pharos.app"
    mkdir -p "${APP_DIR}/Contents/MacOS" "${APP_DIR}/Contents/Resources"
    cat > "${APP_DIR}/Contents/MacOS/Pharos" <<EOF
#!/usr/bin/env bash
mkdir -p "\${HOME}/Library/Logs"
if command -v osascript >/dev/null 2>&1; then
  osascript -e 'display notification "Starting Pharos in your browser..." with title "Pharos"' >/dev/null 2>&1 || true
fi
exec "${RSCRIPT_BIN}" -e 'pharos::run_pharos_app(launch.browser = TRUE)' >"\${HOME}/Library/Logs/pharos-app.log" 2>&1
EOF
    chmod +x "${APP_DIR}/Contents/MacOS/Pharos"

    ICNS_SRC="$("${RSCRIPT_BIN}" -e 'cat(system.file("app/www/pharos.icns", package = "pharos"))' 2>/dev/null || true)"
    ICON_PLIST_ENTRY=""
    if [ -n "${ICNS_SRC}" ] && [ -f "${ICNS_SRC}" ]; then
      cp "${ICNS_SRC}" "${APP_DIR}/Contents/Resources/Pharos.icns"
      ICON_PLIST_ENTRY="  <key>CFBundleIconFile</key><string>Pharos</string>"
    fi

    cat > "${APP_DIR}/Contents/Info.plist" <<EOF
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>CFBundleName</key><string>Pharos</string>
  <key>CFBundleIdentifier</key><string>org.kutzen.pharos</string>
  <key>CFBundleExecutable</key><string>Pharos</string>
  <key>CFBundlePackageType</key><string>APPL</string>
  <key>LSUIElement</key><true/>
${ICON_PLIST_ENTRY}
</dict>
</plist>
EOF
    touch "${APP_DIR}"
    /System/Library/Frameworks/CoreServices.framework/Frameworks/LaunchServices.framework/Support/lsregister -f "${APP_DIR}" >/dev/null 2>&1 || true
    echo "[Pharos] Created macOS app launcher at ${APP_DIR}"
    ;;
  Linux)
    DESKTOP_DIR="${HOME}/.local/share/applications"
    mkdir -p "${DESKTOP_DIR}"
    cat > "${DESKTOP_DIR}/pharos.desktop" <<EOF
[Desktop Entry]
Name=Pharos
Comment=Phage Genome Analytics Hub
Exec=${RSCRIPT_BIN} -e "pharos::run_pharos_app(launch.browser = TRUE)"
Terminal=true
Type=Application
Categories=Science;Biology;
EOF
    chmod +x "${DESKTOP_DIR}/pharos.desktop"
    echo "[Pharos] Created Linux desktop entry at ${DESKTOP_DIR}/pharos.desktop"
    ;;
  MINGW*|MSYS*|CYGWIN*)
    WIN_DESKTOP="$(cygpath -u "${USERPROFILE}/Desktop")"
    BAT_PATH="${WIN_DESKTOP}/Pharos.bat"
    WIN_RSCRIPT="$(cygpath -w "${RSCRIPT_BIN}")"
    cat > "${BAT_PATH}" <<EOF
@echo off
"${WIN_RSCRIPT}" -e "pharos::run_pharos_app(launch.browser = TRUE)"
pause
EOF
    echo "[Pharos] Created Windows Desktop launcher at ${BAT_PATH}"
    ;;
esac

# 4. Launch Pharos
if [ "${NO_LAUNCH}" -eq 0 ]; then
  mac_notify "Step 4/4: Installation complete. Launching Pharos..."
  echo "[Pharos] Launching Pharos..."
  exec "${RSCRIPT_BIN}" -e 'pharos::run_pharos_app(launch.browser = TRUE)'
else
  mac_notify "Step 4/4: Pharos installation complete."
fi
