#!/usr/bin/env bash
if [ -z "${BASH_VERSION:-}" ]; then
  echo "[Pharos] Error: Please run this installer with bash (not sh)." >&2
  exit 1
fi
set -euo pipefail

# Pharos Cross-Platform Installer & Launcher (macOS, Linux, Windows Git Bash)
# Usage: bash scripts/install_pharos.sh [--no-launch]

REPO="DKutzen22/pharos"
NO_LAUNCH=0
for arg in "$@"; do
  case "$arg" in
    --no-launch) NO_LAUNCH=1 ;;
    -h|--help)
      echo "Usage: bash scripts/install_pharos.sh [--no-launch]"
      exit 0
      ;;
  esac
done

OS_NAME="$(uname -s)"
ARCH_NAME="$(uname -m)"

if [[ "${OS_NAME}" == "Darwin" && "${EUID}" -eq 0 ]]; then
  echo "[Pharos] Error: Do not run this installer with sudo on macOS." >&2
  echo "Running as root creates root-owned files in ~/Applications/Pharos.app and ~/Library/Logs." >&2
  echo "Please re-run without sudo: bash scripts/install_pharos.sh" >&2
  exit 1
fi

# On macOS, add Homebrew and CRAN R.framework paths as fallbacks without shadowing active Conda/Pixi/rig R
if [ "${OS_NAME}" = "Darwin" ]; then
  if [ "${ARCH_NAME}" = "arm64" ]; then
    FALLBACK_PATH="/opt/homebrew/bin:/usr/local/bin:/Library/Frameworks/R.framework/Resources/bin"
  else
    FALLBACK_PATH="/usr/local/bin:/opt/homebrew/bin:/Library/Frameworks/R.framework/Resources/bin"
  fi
  if [ -n "${CONDA_PREFIX:-}" ] || command -v Rscript >/dev/null 2>&1; then
    export PATH="${PATH:-}:${FALLBACK_PATH}"
  else
    export PATH="${FALLBACK_PATH}:${PATH:-}"
  fi
fi

CURRENT_STEP="Initializing"

has_controlling_tty() {
  [ -r /dev/tty ] && ( : </dev/tty ) 2>/dev/null
}

run_with_tty() {
  if [ ! -t 0 ] && has_controlling_tty; then
    "$@" </dev/tty
  else
    "$@"
  fi
}

run_sudo() {
  if [ "${EUID}" -eq 0 ]; then
    "$@"
  elif command -v sudo >/dev/null 2>&1; then
    if [ -t 0 ] || has_controlling_tty; then
      run_with_tty sudo "$@"
    elif sudo -n true 2>/dev/null; then
      sudo -n "$@"
    else
      echo "[Pharos] Error: Elevated privileges required for '$*' in a non-interactive shell." >&2
      exit 1
    fi
  else
    echo "[Pharos] Error: 'sudo' is not installed and current user is not root; cannot run '$*'." >&2
    exit 1
  fi
}

find_win_rscript() {
  command -v Rscript 2>/dev/null && return 0
  local base found
  for base in \
    "/c/Program Files/R" \
    "/c/Program Files (x86)/R" \
    "${LOCALAPPDATA:+$(cygpath -u "$LOCALAPPDATA" 2>/dev/null)/Programs/R}"; do
    [ -n "${base}" ] && [ -d "${base}" ] || continue
    found="$(ls -1d "${base}"/R-*/bin/Rscript.exe "${base}"/R-*/bin/x64/Rscript.exe 2>/dev/null | sort -V | tail -n 1 || true)"
    if [ -n "${found}" ] && [ -x "${found}" ]; then
      echo "${found}"
      return 0
    fi
  done
  if command -v reg.exe >/dev/null 2>&1; then
    local reg_path
    reg_path="$(reg.exe query "HKLM\\SOFTWARE\\R-core\\R" /v InstallPath 2>/dev/null | awk '/InstallPath/{sub(/^.*REG_SZ[[:space:]]+/, ""); print}' | tr -d '\r' | tail -n 1 || true)"
    if [ -n "${reg_path}" ]; then
      local u_path
      u_path="$(cygpath -u "${reg_path}" 2>/dev/null || true)"
      if [ -x "${u_path}/bin/Rscript.exe" ]; then
        echo "${u_path}/bin/Rscript.exe"
        return 0
      fi
    fi
  fi
  return 1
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
    sleep 0.2 || true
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
elif [ "${OS_NAME}" = "Linux" ]; then
  LOG_DIR="${XDG_STATE_HOME:-${HOME}/.local/state}"
  LOG_FILE="${LOG_DIR}/pharos-install.log"
  mkdir -p "${LOG_DIR}"
  : > "${LOG_FILE}"
  exec > >(tee -a "${LOG_FILE}") 2>&1
  trap on_err ERR
  echo "[Pharos] Detected OS: ${OS_NAME} (${ARCH_NAME})"
else
  trap on_err ERR
  echo "[Pharos] Detected OS: ${OS_NAME} (${ARCH_NAME})"
fi

# 1. Ensure Linux system build libraries & R (>= 4.2.0) are installed
if [ "${OS_NAME}" = "Linux" ]; then
  CURRENT_STEP="Step 1/4: Checking Linux system libraries and R"
  if command -v apt-get >/dev/null 2>&1; then
    run_sudo apt-get update
    run_sudo apt-get install -y \
      r-base r-base-dev pandoc git build-essential \
      libcurl4-openssl-dev libssl-dev libxml2-dev \
      libfontconfig1-dev libharfbuzz-dev libfribidi-dev \
      libfreetype6-dev libpng-dev libjpeg-dev libsqlite3-dev libgit2-dev zlib1g-dev
    run_sudo apt-get install -y libtiff-dev || run_sudo apt-get install -y libtiff5-dev || true
  elif command -v dnf >/dev/null 2>&1; then
    run_sudo dnf install -y \
      R pandoc git gcc-c++ make \
      libcurl-devel openssl-devel libxml2-devel \
      fontconfig-devel harfbuzz-devel fribidi-devel \
      freetype-devel libpng-devel libtiff-devel libjpeg-turbo-devel sqlite-devel libgit2-devel zlib-devel
  elif command -v pacman >/dev/null 2>&1; then
    run_sudo pacman -S --noconfirm --needed \
      r pandoc git base-devel curl openssl libxml2 \
      fontconfig harfbuzz fribidi freetype2 libpng libtiff libjpeg-turbo sqlite libgit2 zlib
  elif ! command -v Rscript >/dev/null 2>&1; then
    echo "[Pharos] Error: Unsupported Linux package manager. Please install R >= 4.2.0 manually." >&2
    exit 1
  fi
fi

RSCRIPT_BIN=""
if [[ "${OS_NAME}" =~ ^(MINGW|MSYS|CYGWIN) ]]; then
  RSCRIPT_BIN="$(find_win_rscript || true)"
else
  RSCRIPT_BIN="$(command -v Rscript || true)"
fi

if [ -z "${RSCRIPT_BIN}" ]; then
  echo "[Pharos] Rscript not found. Installing R..."
  case "${OS_NAME}" in
    Darwin)
      if ! command -v brew >/dev/null 2>&1; then
        mac_alert "Homebrew is required to install R automatically, or install R from https://cran.r-project.org/bin/macosx/"
        echo "[Pharos] Error: Homebrew is required on macOS to install R automatically." >&2
        echo "Install Homebrew from https://brew.sh or R from https://cran.r-project.org/bin/macosx/" >&2
        exit 1
      fi
      mac_notify "Step 1/4: Installing R via Homebrew..."
      # Prefer official CRAN R.framework cask for precompiled macOS binaries
      run_with_tty brew install --cask r || run_with_tty brew install r
      export PATH="/Library/Frameworks/R.framework/Resources/bin:${PATH}"
      RSCRIPT_BIN="$(command -v Rscript || true)"
      ;;
    MINGW*|MSYS*|CYGWIN*)
      if command -v winget.exe >/dev/null 2>&1; then
        winget.exe install -e --id RProject.R --accept-package-agreements --accept-source-agreements
        RSCRIPT_BIN="$(find_win_rscript || true)"
      else
        echo "[Pharos] Error: winget not found. Please install R (>= 4.2.0) from https://cran.r-project.org/bin/windows/base/" >&2
        exit 1
      fi
      ;;
  esac
fi

if [ -z "${RSCRIPT_BIN}" ] || [ ! -x "${RSCRIPT_BIN}" ]; then
  echo "[Pharos] Error: Rscript was not found after installation." >&2
  exit 1
fi
echo "[Pharos] Using Rscript: ${RSCRIPT_BIN}"

if ! "${RSCRIPT_BIN}" --vanilla -e 'stopifnot(getRversion() >= "4.2.0")' >/dev/null 2>&1; then
  echo "[Pharos] Error: R >= 4.2.0 is required. Please upgrade R and re-run." >&2
  exit 1
fi

# 2. Install pak & Pharos (CRAN + Bioconductor + GitHub Remotes)
CURRENT_STEP="Step 2/4: Installing Pharos and R dependencies"
mac_notify "${CURRENT_STEP}..."
if [ "${OS_NAME}" = "Darwin" ] && { ! xcode-select -p >/dev/null 2>&1 || ! xcrun --show-sdk-path >/dev/null 2>&1; }; then
  echo "[Pharos] Warning: Xcode Command Line Tools SDK not detected."
  echo "[Pharos] If any R package requires compilation from source, run: xcode-select --install"
fi

if [[ "${OS_NAME}" =~ ^(MINGW|MSYS|CYGWIN) ]]; then
  if ! ls -d /c/rtools4* >/dev/null 2>&1 && ! command -v gcc >/dev/null 2>&1; then
    echo "[Pharos] Note: Rtools not detected; if any package needs source compilation, install Rtools via: winget install RProject.Rtools"
  fi
fi

"${RSCRIPT_BIN}" --vanilla -e '
  ulib <- Sys.getenv("R_LIBS_USER")
  if (nzchar(ulib) && !dir.exists(ulib)) {
    dir.create(ulib, recursive = TRUE, showWarnings = FALSE)
  }
  if (nzchar(ulib) && dir.exists(ulib)) {
    .libPaths(unique(c(ulib, .libPaths())))
  }
  if (!requireNamespace("pak", quietly = TRUE)) {
    pak_repo <- sprintf(
      "https://r-lib.github.io/p/pak/stable/%s/%s/%s",
      .Platform$pkgType, R.Version()$os, R.Version()$arch
    )
    tryCatch(
      install.packages("pak", lib = .libPaths()[1], repos = pak_repo),
      error = function(e) install.packages("pak", lib = .libPaths()[1], repos = "https://cloud.r-project.org")
    )
  }
  tryCatch(
    pak::pak("'"${REPO}"'@*release", upgrade = FALSE, ask = FALSE),
    error = function(e) {
      msg <- conditionMessage(e)
      if (grepl("Can.t find any release|No release|not found|404", msg, ignore.case = TRUE)) {
        pak::pak("'"${REPO}"'", upgrade = FALSE, ask = FALSE)
      } else {
        stop(e)
      }
    }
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

    AS_TMP="$(mktemp /tmp/pharos_launcher.XXXXXX.applescript)"
    cat > "${AS_TMP}" <<'ASEOF'
set appPath to POSIX path of (path to me)
set launchScript to appPath & "Contents/Resources/launch_pharos.sh"
do shell script "/bin/bash " & quoted form of launchScript
ASEOF
    osacompile -o "${APP_DIR}" "${AS_TMP}"
    rm -f "${AS_TMP}"

    cat > "${APP_DIR}/Contents/Resources/launch_pharos.sh" <<EOF
#!/usr/bin/env bash
set -u

export PATH="/opt/homebrew/bin:/usr/local/bin:/Library/Frameworks/R.framework/Resources/bin:/usr/bin:/bin:/usr/sbin:/sbin:\${PATH:-}"
RSCRIPT_EXEC="${RSCRIPT_BIN}"
if [ ! -x "\${RSCRIPT_EXEC}" ]; then
  RSCRIPT_EXEC="\$(command -v Rscript || true)"
fi
PHAROS_PORT="\${PHAROS_PORT:-${PHAROS_PORT}}"
LOG_DIR="\${HOME}/Library/Logs"
LOG_FILE="\${LOG_DIR}/pharos-app.log"
mkdir -p "\${LOG_DIR}"
cd "\${HOME}"

if [ -z "\${RSCRIPT_EXEC}" ] || [ ! -x "\${RSCRIPT_EXEC}" ]; then
  if command -v osascript >/dev/null 2>&1; then
    osascript -e 'display alert "Pharos failed to start" message "Rscript was not found. Re-run install_pharos.sh." as critical' >/dev/null 2>&1 || true
  fi
  exit 1
fi

# Reuse an already-running Pharos instance on the pinned port
if curl -sf --max-time 1 "http://127.0.0.1:\${PHAROS_PORT}" 2>/dev/null | grep -q "Pharos"; then
  open "http://127.0.0.1:\${PHAROS_PORT}"
  exit 0
fi

BIND_PORT="\${PHAROS_PORT}"
PORT_IN_USE_BY_OTHER=0
if nc -z 127.0.0.1 "\${PHAROS_PORT}" >/dev/null 2>&1; then
  PORT_IN_USE_BY_OTHER=1
  BIND_PORT="0"
  echo "[Pharos] Port \${PHAROS_PORT} is occupied by another service; Pharos will bind an ephemeral port." >>"\${LOG_FILE}"
fi

if command -v osascript >/dev/null 2>&1; then
  osascript -e 'display notification "Starting Pharos in your browser..." with title "Pharos"' >/dev/null 2>&1 || true
fi

"\${RSCRIPT_EXEC}" -e "pharos::run_pharos_app(port = \${BIND_PORT}L, launch.browser = TRUE, auto_shutdown = TRUE)" >"\${LOG_FILE}" 2>&1 </dev/null &
PID=\$!

# Poll up to ~15s to catch cold-start crashes while exiting early once Pharos responds
for _ in \$(seq 1 150); do
  if [ "\${PORT_IN_USE_BY_OTHER}" -eq 0 ] && curl -sf --max-time 1 "http://127.0.0.1:\${PHAROS_PORT}" 2>/dev/null | grep -q "Pharos"; then
    exit 0
  fi
  if ! kill -0 "\${PID}" 2>/dev/null; then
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

    ICNS_SRC="$("${RSCRIPT_BIN}" --vanilla --no-echo -e 'cat(system.file("app/www/pharos.icns", package = "pharos"))' 2>/dev/null || true)"
    PHAROS_VER="$("${RSCRIPT_BIN}" --vanilla --no-echo -e 'cat(as.character(utils::packageVersion("pharos")))' 2>/dev/null || echo "1.0.0")"
    PLIST="${APP_DIR}/Contents/Info.plist"
    if [ -n "${ICNS_SRC}" ] && [ -f "${ICNS_SRC}" ]; then
      rm -f "${APP_DIR}/Contents/Resources/applet.icns" "${APP_DIR}/Contents/Resources/Assets.car"
      cp "${ICNS_SRC}" "${APP_DIR}/Contents/Resources/Pharos.icns"
      /usr/libexec/PlistBuddy -c "Delete :CFBundleIconName" "${PLIST}" 2>/dev/null || true
      /usr/libexec/PlistBuddy -c "Set :CFBundleIconFile Pharos" "${PLIST}" 2>/dev/null || /usr/libexec/PlistBuddy -c "Add :CFBundleIconFile string Pharos" "${PLIST}"
    else
      echo "[Pharos] Warning: pharos.icns not found; using default applet icon."
    fi

    /usr/libexec/PlistBuddy -c "Set :CFBundleName Pharos" "${PLIST}" 2>/dev/null || /usr/libexec/PlistBuddy -c "Add :CFBundleName string Pharos" "${PLIST}"
    /usr/libexec/PlistBuddy -c "Set :CFBundleDisplayName Pharos" "${PLIST}" 2>/dev/null || /usr/libexec/PlistBuddy -c "Add :CFBundleDisplayName string Pharos" "${PLIST}"
    /usr/libexec/PlistBuddy -c "Set :CFBundleIdentifier org.kutzen.pharos" "${PLIST}" 2>/dev/null || /usr/libexec/PlistBuddy -c "Add :CFBundleIdentifier string org.kutzen.pharos" "${PLIST}"
    /usr/libexec/PlistBuddy -c "Set :CFBundleShortVersionString ${PHAROS_VER}" "${PLIST}" 2>/dev/null || /usr/libexec/PlistBuddy -c "Add :CFBundleShortVersionString string ${PHAROS_VER}" "${PLIST}"
    /usr/libexec/PlistBuddy -c "Set :CFBundleVersion ${PHAROS_VER}" "${PLIST}" 2>/dev/null || /usr/libexec/PlistBuddy -c "Add :CFBundleVersion string ${PHAROS_VER}" "${PLIST}"
    /usr/libexec/PlistBuddy -c "Set :NSHighResolutionCapable true" "${PLIST}" 2>/dev/null || /usr/libexec/PlistBuddy -c "Add :NSHighResolutionCapable bool true" "${PLIST}"
    /usr/libexec/PlistBuddy -c "Set :LSUIElement true" "${PLIST}" 2>/dev/null || /usr/libexec/PlistBuddy -c "Add :LSUIElement bool true" "${PLIST}"

    xattr -dr com.apple.quarantine "${APP_DIR}" >/dev/null 2>&1 || true
    codesign --force --sign - "${APP_DIR}"
    touch "${APP_DIR}"
    LSREG="/System/Library/Frameworks/CoreServices.framework/Frameworks/LaunchServices.framework/Support/lsregister"
    "${LSREG}" -u "${APP_DIR}" >/dev/null 2>&1 || true
    "${LSREG}" -f "${APP_DIR}" >/dev/null 2>&1 || true
    echo "[Pharos] Created signed macOS app launcher at ${APP_DIR}"
    ;;
  Linux)
    DESKTOP_DIR="${HOME}/.local/share/applications"
    mkdir -p "${DESKTOP_DIR}"
    ICON_PNG="$("${RSCRIPT_BIN}" --vanilla --no-echo -e 'cat(system.file("app/www/pharos.png", package = "pharos"))' 2>/dev/null || true)"
    cat > "${DESKTOP_DIR}/pharos.desktop" <<EOF
[Desktop Entry]
Name=Pharos
Comment=Phage Genome Analytics Hub
Exec="${RSCRIPT_BIN}" -e "pharos::run_pharos_app(launch.browser = TRUE)"
Terminal=true
Type=Application
Categories=Science;Biology;
EOF
    if [ -n "${ICON_PNG}" ] && [ -f "${ICON_PNG}" ]; then
      echo "Icon=${ICON_PNG}" >> "${DESKTOP_DIR}/pharos.desktop"
    fi
    chmod +x "${DESKTOP_DIR}/pharos.desktop"
    echo "[Pharos] Created Linux desktop entry at ${DESKTOP_DIR}/pharos.desktop"
    ;;
  MINGW*|MSYS*|CYGWIN*)
    RAW_DESKTOP="$(powershell.exe -NoProfile -Command '[Environment]::GetFolderPath("Desktop")' 2>/dev/null | tr -d '\r' || true)"
    WIN_DESKTOP="$(cygpath -u "${RAW_DESKTOP:-${USERPROFILE:-$HOME}/Desktop}")"
    mkdir -p "${WIN_DESKTOP}"
    BAT_PATH="${WIN_DESKTOP}/Pharos.bat"
    WIN_RSCRIPT="$(cygpath -w "${RSCRIPT_BIN}")"
    printf '@echo off\r\n"%s" -e "pharos::run_pharos_app(launch.browser = TRUE)"\r\npause\r\n' "${WIN_RSCRIPT}" > "${BAT_PATH}"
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
  elif [ "${OS_NAME}" = "Linux" ] && { [ -n "${SSH_CONNECTION:-}" ] || [ -f /.dockerenv ] || [ -z "${DISPLAY:-}${WAYLAND_DISPLAY:-}" ]; }; then
    echo "[Pharos] Headless/SSH environment detected. Start Pharos manually with:"
    echo "  \"${RSCRIPT_BIN}\" -e 'pharos::run_pharos_app(port = 3838L, launch.browser = FALSE)'"
  else
    exec "${RSCRIPT_BIN}" -e 'pharos::run_pharos_app(launch.browser = TRUE)'
  fi
else
  mac_notify "Step 4/4: Pharos installation complete."
fi
