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

if [[ "${OS_NAME}" == "Darwin" && "${EUID}" -eq 0 ]]; then
  echo "[Pharos] Error: Do not run this installer with sudo on macOS." >&2
  echo "Running as root creates root-owned files in ~/Applications/Pharos.app and ~/Library/Logs." >&2
  echo "Please re-run without sudo: bash scripts/install_pharos.sh" >&2
  exit 1
fi

if [ "${OS_NAME}" = "Darwin" ]; then
  export PATH="/opt/homebrew/bin:/usr/local/bin:/Library/Frameworks/R.framework/Resources/bin:${PATH:-}"
fi

CURRENT_STEP="Initializing"

run_with_tty() {
  if [ ! -t 0 ] && [ -r /dev/tty ]; then
    "$@" </dev/tty
  else
    "$@"
  fi
}

mac_notify() {
  local msg="$1"
  if [ "${OS_NAME}" = "Darwin" ] && command -v osascript >/dev/null 2>&1; then
    osascript -e "display notification \"${msg}\" with title \"Pharos Installer\"" >/dev/null 2>&1 || true
  fi
}

mac_alert() {
  local msg="$1"
  local safe_msg
  safe_msg="$(printf '%s' "${msg}" | tr '\n' ' ' | sed 's/\\/\\\\/g; s/"/\\"/g')"
  if [ "${OS_NAME}" = "Darwin" ] && command -v osascript >/dev/null 2>&1; then
    osascript -e "display alert \"Pharos Installer\" message \"${safe_msg}\" as critical" >/dev/null 2>&1 || true
  fi
}

on_err() {
  local rc=$?
  local tail_msg=""
  if [ -n "${LOG_FILE:-}" ] && [ -f "${LOG_FILE}" ]; then
    tail_msg="$(tail -n 6 "${LOG_FILE}" 2>/dev/null || true)"
  fi
  echo "[Pharos] Error during '${CURRENT_STEP}' (exit ${rc})." >&2
  if [ "${OS_NAME}" = "Darwin" ]; then
    mac_alert "Failed during ${CURRENT_STEP} (exit ${rc}). See ${LOG_FILE} for details. ${tail_msg}"
  fi
  exit "${rc}"
}

if [ "${OS_NAME}" = "Darwin" ]; then
  LOG_DIR="${HOME}/Library/Logs"
  LOG_FILE="${LOG_DIR}/pharos-install.log"
  mkdir -p "${LOG_DIR}"
  : > "${LOG_FILE}"
  exec > >(tee -a "${LOG_FILE}") 2>&1
  trap on_err ERR
  CURRENT_STEP="Step 1/4: Checking R installation"
  mac_notify "${CURRENT_STEP}..."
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
      run_with_tty brew install r || run_with_tty brew install --cask r
      ;;
    Linux)
      if command -v apt-get >/dev/null 2>&1; then
        run_with_tty sudo apt-get update
        run_with_tty sudo apt-get install -y r-base r-base-dev pandoc libcurl4-openssl-dev libssl-dev libxml2-dev
      elif command -v dnf >/dev/null 2>&1; then
        run_with_tty sudo dnf install -y R pandoc libcurl-devel openssl-devel libxml2-devel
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
CURRENT_STEP="Step 2/4: Installing Pharos and R dependencies"
mac_notify "${CURRENT_STEP}..."
if [ "${OS_NAME}" = "Darwin" ] && ! xcode-select -p >/dev/null 2>&1; then
  echo "[Pharos] Warning: Xcode Command Line Tools not detected (xcode-select -p failed)."
  echo "[Pharos] If any R package requires compilation from source, run: xcode-select --install"
fi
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
CURRENT_STEP="Step 3/4: Creating Pharos launcher"
case "${OS_NAME}" in
  Darwin)
    mac_notify "Step 3/4: Creating Pharos.app launcher..."
    APP_DIR="${HOME}/Applications/Pharos.app"
    PHAROS_PORT="${PHAROS_PORT:-3838}"
    mkdir -p "${HOME}/Applications"
    rm -rf "${APP_DIR}"
    mkdir -p "${APP_DIR}/Contents/MacOS" "${APP_DIR}/Contents/Resources"

    cat > "${APP_DIR}/Contents/MacOS/Pharos" <<'EOF'
#!/usr/bin/env bash
exec "$(cd "$(dirname "$0")/../Resources" && pwd)/launch_pharos.sh" "$@"
EOF
    chmod +x "${APP_DIR}/Contents/MacOS/Pharos"

    cat > "${APP_DIR}/Contents/Resources/launch_pharos.sh" <<EOF
#!/usr/bin/env bash
set -u

export PATH="/opt/homebrew/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin:\${PATH:-}"
PHAROS_PORT="\${PHAROS_PORT:-${PHAROS_PORT}}"
LOG_DIR="\${HOME}/Library/Logs"
LOG_FILE="\${LOG_DIR}/pharos-app.log"
mkdir -p "\${LOG_DIR}"
cd "\${HOME}"

# Reuse an already-running Pharos instance on the pinned port
if curl -sf --max-time 1 "http://127.0.0.1:\${PHAROS_PORT}" 2>/dev/null | grep -q "Pharos"; then
  open "http://127.0.0.1:\${PHAROS_PORT}"
  exit 0
fi

PORT_IN_USE_BY_OTHER=0
if nc -z 127.0.0.1 "\${PHAROS_PORT}" >/dev/null 2>&1; then
  PORT_IN_USE_BY_OTHER=1
  echo "[Pharos] Port \${PHAROS_PORT} is occupied by another service; Pharos will bind a fallback port." >>"\${LOG_FILE}"
fi

if command -v osascript >/dev/null 2>&1; then
  osascript -e 'display notification "Starting Pharos in your browser..." with title "Pharos"' >/dev/null 2>&1 || true
fi

PID_FILE="\$(mktemp /tmp/pharos_pid.XXXXXX)"
trap 'rm -f "\${PID_FILE}"' EXIT

( nohup "${RSCRIPT_BIN}" -e "pharos::run_pharos_app(port = \${PHAROS_PORT}L, launch.browser = TRUE, auto_shutdown = TRUE)" >"\${LOG_FILE}" 2>&1 </dev/null & echo \$! > "\${PID_FILE}" )
PID="\$(cat "\${PID_FILE}" 2>/dev/null || true)"

# Poll up to ~8s to catch cold-start crashes while exiting early once Pharos responds
for _ in \$(seq 1 80); do
  if [ "\${PORT_IN_USE_BY_OTHER}" -eq 0 ] && curl -sf --max-time 1 "http://127.0.0.1:\${PHAROS_PORT}" 2>/dev/null | grep -q "Pharos"; then
    exit 0
  fi
  if [ -n "\${PID}" ] && ! kill -0 "\${PID}" 2>/dev/null; then
    if command -v osascript >/dev/null 2>&1; then
      osascript -e "display alert \"Pharos failed to start\" message \"See \${LOG_FILE} for details.\" as critical" >/dev/null 2>&1 || true
    fi
    exit 1
  fi
  sleep 0.1
done

exit 0
EOF
    chmod +x "${APP_DIR}/Contents/Resources/launch_pharos.sh"

    PLIST="${APP_DIR}/Contents/Info.plist"
    cat > "${PLIST}" <<'EOF'
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>CFBundleExecutable</key>
  <string>Pharos</string>
  <key>CFBundlePackageType</key>
  <string>APPL</string>
  <key>CFBundleName</key>
  <string>Pharos</string>
  <key>CFBundleDisplayName</key>
  <string>Pharos</string>
  <key>CFBundleIdentifier</key>
  <string>org.kutzen.pharos</string>
  <key>LSUIElement</key>
  <true/>
</dict>
</plist>
EOF

    ICNS_SRC="$("${RSCRIPT_BIN}" --vanilla --slave -e 'cat(system.file("app/www/pharos.icns", package = "pharos"))' 2>/dev/null || true)"
    if [ -n "${ICNS_SRC}" ] && [ -f "${ICNS_SRC}" ]; then
      cp "${ICNS_SRC}" "${APP_DIR}/Contents/Resources/Pharos.icns"
      /usr/libexec/PlistBuddy -c "Add :CFBundleIconFile string Pharos" "${PLIST}" 2>/dev/null || /usr/libexec/PlistBuddy -c "Set :CFBundleIconFile Pharos" "${PLIST}"
    else
      echo "[Pharos] Warning: pharos.icns not found; using default app icon."
    fi

    xattr -dr com.apple.quarantine "${APP_DIR}" >/dev/null 2>&1 || true
    codesign --force --deep --sign - "${APP_DIR}"
    touch "${APP_DIR}"
    /System/Library/Frameworks/CoreServices.framework/Frameworks/LaunchServices.framework/Support/lsregister -f "${APP_DIR}" >/dev/null 2>&1 || true
    echo "[Pharos] Created signed macOS app launcher at ${APP_DIR}"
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
CURRENT_STEP="Step 4/4: Launching Pharos"
if [ "${NO_LAUNCH}" -eq 0 ]; then
  mac_notify "Step 4/4: Installation complete. Launching Pharos..."
  echo "[Pharos] Launching Pharos..."
  if [ "${OS_NAME}" = "Darwin" ]; then
    open "${APP_DIR}"
  else
    exec "${RSCRIPT_BIN}" -e 'pharos::run_pharos_app(launch.browser = TRUE)'
  fi
else
  mac_notify "Step 4/4: Pharos installation complete."
fi
