#!/usr/bin/env bash
# fetch-ada-tools.sh — populate tools/ada_language_server/ with ALS.
#
# Downloads the pinned Ada Language Server (ALS) release for Linux and Windows,
# verifies its SHA-256, and extracts only the server binary needed by Eglot on
# the offline target.  The debug symbol file shipped in the release is skipped.
#
# Usage: ./fetch-ada-tools.sh [options]
#   --no-windows         Skip the Windows ada_language_server.exe
#   --force              Re-download/extract even when the output exists
#   -h, --help           Show this help
#
# Requirements: curl, tar.  Run this on the online build machine, not the
# target.  The resulting tools/ada_language_server/ is picked up by
# build-toolkit.sh --tools and installed under ~/.emacs.d/bin/ by setup.sh.
#
# ALS is dynamically linked against libgmp, libm, libgcc_s and libc on Linux;
# those are present on normal glibc-based distributions.

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
TOOLS_DIR="${SCRIPT_DIR}/tools"

ALS_VERSION="2026.3.202607051"
# Published GitHub release asset digests for the version above.
ALS_LINUX_SHA256="9dfa29af05418913ff445be0c6875f7a51ebad5fc781f3446d3e2c3903d09787"
ALS_WINDOWS_SHA256="7285d044f261d9b7e06816196b60cdc08a099ac22f2175e9109f4749b71f71fb"

WINDOWS=1
FORCE=0

usage() {
  sed -n 's/^# \{0,1\}//p' "$0" | awk '/^fetch-ada-tools/{flag=1} flag{print} /^-h, --help/{exit}'
}

while [[ $# -gt 0 ]]; do
  case "$1" in
    --no-windows) WINDOWS=0; shift ;;
    --force)      FORCE=1; shift ;;
    -h|--help)    usage; exit 0 ;;
    *) echo "Unknown option: $1" >&2; usage; exit 1 ;;
  esac
done

command -v curl >/dev/null 2>&1 || { echo "curl is required" >&2; exit 1; }
command -v tar  >/dev/null 2>&1 || { echo "tar is required" >&2; exit 1; }

TMP="$(mktemp -d "${TMPDIR:-/tmp}/ada-tools-XXXXXX")"
trap 'rm -rf "$TMP"' EXIT

download() {
  local url="$1" dest="$2"
  echo ">> Downloading $(basename "$dest")"
  curl -fL --progress-bar --connect-timeout 30 --retry 3 "$url" -o "$dest"
}

verify_sha256() {
  local file="$1" expected="$2"
  local actual
  actual="$(sha256sum "$file" | awk '{print $1}')"
  [[ "$expected" == "$actual" ]] || {
    echo "!! Checksum mismatch for $(basename "$file")" >&2
    echo "   expected: $expected" >&2
    echo "   actual:   $actual" >&2
    return 1
  }
}

# --- Ada Language Server: Linux x86_64 ----------------------------------
install_als_linux() {
  local dir="${TOOLS_DIR}/ada_language_server/bin"
  local out="${dir}/ada_language_server"
  if [[ -x "$out" && "$FORCE" -eq 0 ]]; then
    echo ">> tools/ada_language_server/bin/ada_language_server already present (use --force to replace)"
    return 0
  fi

  local asset="als-${ALS_VERSION}-linux-x64.tar.gz"
  local url="https://github.com/AdaCore/ada_language_server/releases/download/${ALS_VERSION}/${asset}"
  download "$url" "${TMP}/${asset}"
  verify_sha256 "${TMP}/${asset}" "$ALS_LINUX_SHA256"

  local unpack="${TMP}/als-linux"
  mkdir -p "$unpack"
  tar -xzf "${TMP}/${asset}" -C "$unpack"
  local bin
  bin="$(find "$unpack" -type f -name ada_language_server -print -quit)"
  [[ -n "$bin" ]] || { echo "!! ada_language_server not found in ${asset}" >&2; exit 1; }

  mkdir -p "$dir"
  install -m 0755 "$bin" "$out"
  echo ">> Installed tools/ada_language_server/bin/ada_language_server ($("$out" --version))"
}

# --- Ada Language Server: Windows x86_64 --------------------------------
install_als_windows() {
  local dir="${TOOLS_DIR}/ada_language_server/bin"
  local out="${dir}/ada_language_server.exe"
  if [[ -f "$out" && "$FORCE" -eq 0 ]]; then
    echo ">> tools/ada_language_server/bin/ada_language_server.exe already present (use --force to replace)"
    return 0
  fi

  local asset="als-${ALS_VERSION}-win32-x64.tar.gz"
  local url="https://github.com/AdaCore/ada_language_server/releases/download/${ALS_VERSION}/${asset}"
  download "$url" "${TMP}/${asset}"
  verify_sha256 "${TMP}/${asset}" "$ALS_WINDOWS_SHA256"

  local unpack="${TMP}/als-win"
  mkdir -p "$unpack"
  tar -xzf "${TMP}/${asset}" -C "$unpack"
  local bin
  bin="$(find "$unpack" -type f -name ada_language_server.exe -print -quit)"
  [[ -n "$bin" ]] || { echo "!! ada_language_server.exe not found in ${asset}" >&2; exit 1; }

  mkdir -p "$dir"
  install -m 0644 "$bin" "$out"
  echo ">> Installed tools/ada_language_server/bin/ada_language_server.exe"
}

mkdir -p "$TOOLS_DIR"
install_als_linux
[[ "$WINDOWS" -eq 1 ]] && install_als_windows

echo
echo ">> Ada Language Server ready under ${TOOLS_DIR}/ada_language_server:"
find "${TOOLS_DIR}/ada_language_server" -maxdepth 2 -type f \
  -printf '   %p (%s bytes)\n' 2>/dev/null || true
