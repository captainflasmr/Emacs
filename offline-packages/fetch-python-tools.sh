#!/usr/bin/env bash
# fetch-python-tools.sh — populate tools/ with the Python editing stack.
#
# Downloads Ruff (formatter/linter and fallback language server), Node.js, and
# Pyright (the full Python language server used by eglot) for Linux and
# Windows, and builds the tree-sitter Python grammar for python-ts-mode on this
# machine.  The resulting tools/ tree is picked up by build-toolkit.sh --tools
# and installed under ~/.emacs.d/bin/ on the target.
#
# Usage: ./fetch-python-tools.sh [options]
#   --version VER        Ruff release to fetch (default: 0.17.6)
#   --pyright-version V  Pyright npm version to fetch (default: 1.1.414)
#   --node-version V     Node.js release to fetch (default: 24.22.3)
#   --no-windows         Skip the Windows ruff.exe and node.exe
#   --no-node            Skip Node.js (target must provide it for Pyright)
#   --no-pyright         Skip Pyright
#   --no-tree-sitter     Skip the tree-sitter Python grammar
#   --force              Re-download/re-build even when the output exists
#   -h, --help           Show this help
#
# Requirements: curl, tar; cc (for the grammar), optionally emacs (to verify
# the grammar loads).  Run this on the online build machine, not the target.
# Pyright itself is pure JavaScript; the bundled Node.js means the offline
# target does not need Node.js or npm installed.

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
TOOLS_DIR="${SCRIPT_DIR}/tools"
RUFF_VERSION="0.17.6"
PYRIGHT_VERSION="1.1.414"
NODE_VERSION="24.22.3"
WINDOWS=1
NODE=1
PYRIGHT=1
TREE_SITTER=1
FORCE=0

# tree-sitter-python release whose parser ABI Emacs 29+ accepts.
TS_PYTHON_VERSION="0.25.0"
TS_PYTHON_URL="https://github.com/tree-sitter/tree-sitter-python/archive/refs/tags/v${TS_PYTHON_VERSION}.tar.gz"

usage() {
  sed -n 's/^# \{0,1\}//p' "$0" | awk '/^fetch-python-tools/{flag=1} flag{print} /^-h, --help/{exit}'
}

while [[ $# -gt 0 ]]; do
  case "$1" in
    --version)         RUFF_VERSION="$2"; shift 2 ;;
    --pyright-version) PYRIGHT_VERSION="$2"; shift 2 ;;
    --node-version)    NODE_VERSION="$2"; shift 2 ;;
    --no-windows)      WINDOWS=0; shift ;;
    --no-node)         NODE=0; shift ;;
    --no-pyright)      PYRIGHT=0; shift ;;
    --no-tree-sitter)  TREE_SITTER=0; shift ;;
    --force)          FORCE=1; shift ;;
    -h|--help)        usage; exit 0 ;;
    *) echo "Unknown option: $1" >&2; usage; exit 1 ;;
  esac
done

command -v curl >/dev/null 2>&1 || { echo "curl is required" >&2; exit 1; }
command -v tar  >/dev/null 2>&1 || { echo "tar is required" >&2; exit 1; }

TMP="$(mktemp -d "${TMPDIR:-/tmp}/python-tools-XXXXXX")"
trap 'rm -rf "$TMP"' EXIT

download() {
  local url="$1" dest="$2"
  echo ">> Downloading $(basename "$dest")"
  curl -fL --progress-bar --connect-timeout 30 --retry 3 "$url" -o "$dest"
}

verify_sha256() {
  local file="$1" sha_file="$2"
  local expected actual
  expected="$(awk '{print $1}' "$sha_file")"
  actual="$(sha256sum "$file" | awk '{print $1}')"
  [[ "$expected" == "$actual" ]] || {
    echo "!! Checksum mismatch for $(basename "$file")" >&2
    return 1
  }
}

# --- Ruff: Linux x86_64 -------------------------------------------------
install_ruff_linux() {
  local dir="${TOOLS_DIR}/ruff"
  local out="${dir}/ruff"
  if [[ -x "$out" && "$FORCE" -eq 0 ]]; then
    echo ">> tools/ruff/ruff already present (use --force to replace)"
    return 0
  fi

  local asset="ruff-x86_64-unknown-linux-gnu.tar.gz"
  local url="https://github.com/astral-sh/ruff/releases/download/${RUFF_VERSION}/${asset}"
  download "$url" "${TMP}/${asset}"
  download "${url}.sha256" "${TMP}/${asset}.sha256"
  verify_sha256 "${TMP}/${asset}" "${TMP}/${asset}.sha256"

  mkdir -p "$dir"
  tar -xzf "${TMP}/${asset}" -C "$TMP"
  local bin
  bin="$(find "$TMP" -type f -name ruff -perm -u+x -print -quit)"
  [[ -n "$bin" ]] || { echo "!! ruff binary not found in ${asset}" >&2; exit 1; }
  install -m 0755 "$bin" "$out"
  echo ">> Installed tools/ruff/ruff ($("$out" --version))"
}

# --- Ruff: Windows x86_64 ----------------------------------------------
install_ruff_windows() {
  local dir="${TOOLS_DIR}/ruff"
  local out="${dir}/ruff.exe"
  if [[ -f "$out" && "$FORCE" -eq 0 ]]; then
    echo ">> tools/ruff/ruff.exe already present (use --force to replace)"
    return 0
  fi

  local asset="ruff-x86_64-pc-windows-msvc.zip"
  local url="https://github.com/astral-sh/ruff/releases/download/${RUFF_VERSION}/${asset}"
  download "$url" "${TMP}/${asset}"
  download "${url}.sha256" "${TMP}/${asset}.sha256"
  verify_sha256 "${TMP}/${asset}" "${TMP}/${asset}.sha256"

  mkdir -p "$dir"
  local unpack="${TMP}/ruff-win"
  mkdir -p "$unpack"
  unzip -q "${TMP}/${asset}" -d "$unpack" 2>/dev/null \
    || tar -xf "${TMP}/${asset}" -C "$unpack"
  local bin
  bin="$(find "$unpack" -type f -name ruff.exe -print -quit)"
  [[ -n "$bin" ]] || { echo "!! ruff.exe not found in ${asset}" >&2; exit 1; }
  install -m 0644 "$bin" "$out"
  echo ">> Installed tools/ruff/ruff.exe"
}

# --- Node.js: Linux x86_64 ---------------------------------------------
install_node_linux() {
  local dir="${TOOLS_DIR}/node"
  local out="${dir}/node"
  if [[ -x "$out" && "$FORCE" -eq 0 ]]; then
    echo ">> tools/node/node already present (use --force to replace)"
    return 0
  fi

  local base="https://nodejs.org/dist/v${NODE_VERSION}"
  local asset="node-v${NODE_VERSION}-linux-x64.tar.xz"
  local sums="${TMP}/node-SHASUMS256.txt"
  download "${base}/${asset}" "${TMP}/${asset}"
  download "${base}/SHASUMS256.txt" "$sums"
  grep -E "[[:space:]]${asset}$" "$sums" > "${TMP}/node-${asset}.sha256"
  [[ -s "${TMP}/node-${asset}.sha256" ]] \
    || { echo "!! ${asset} missing from Node.js SHASUMS256.txt" >&2; exit 1; }
  verify_sha256 "${TMP}/${asset}" "${TMP}/node-${asset}.sha256"

  local unpack="${TMP}/node-linux"
  mkdir -p "$unpack"
  tar -xJf "${TMP}/${asset}" -C "$unpack"
  local bin
  bin="$(find "$unpack" -type f -path '*/bin/node' -print -quit)"
  [[ -n "$bin" ]] || { echo "!! node binary not found in ${asset}" >&2; exit 1; }

  mkdir -p "$dir"
  install -m 0755 "$bin" "$out"
  local lic
  lic="$(find "$unpack" -maxdepth 2 -type f -name LICENSE -print -quit)"
  [[ -n "$lic" ]] && install -m 0644 "$lic" "${dir}/LICENSE"
  echo ">> Installed tools/node/node ($("$out" --version))"
}

# --- Node.js: Windows x86_64 --------------------------------------------
install_node_windows() {
  local dir="${TOOLS_DIR}/node"
  local out="${dir}/node.exe"
  if [[ -f "$out" && "$FORCE" -eq 0 ]]; then
    echo ">> tools/node/node.exe already present (use --force to replace)"
    return 0
  fi

  local base="https://nodejs.org/dist/v${NODE_VERSION}"
  local asset="node-v${NODE_VERSION}-win-x64.zip"
  local sums="${TMP}/node-SHASUMS256.txt"
  download "${base}/${asset}" "${TMP}/${asset}"
  [[ -f "$sums" ]] || download "${base}/SHASUMS256.txt" "$sums"
  grep -E "[[:space:]]${asset}$" "$sums" > "${TMP}/node-${asset}.sha256"
  [[ -s "${TMP}/node-${asset}.sha256" ]] \
    || { echo "!! ${asset} missing from Node.js SHASUMS256.txt" >&2; exit 1; }
  verify_sha256 "${TMP}/${asset}" "${TMP}/node-${asset}.sha256"

  local unpack="${TMP}/node-win"
  mkdir -p "$unpack"
  unzip -q "${TMP}/${asset}" -d "$unpack" 2>/dev/null \
    || tar -xf "${TMP}/${asset}" -C "$unpack"
  local bin
  bin="$(find "$unpack" -type f -name node.exe -print -quit)"
  [[ -n "$bin" ]] || { echo "!! node.exe not found in ${asset}" >&2; exit 1; }

  mkdir -p "$dir"
  install -m 0644 "$bin" "$out"
  echo ">> Installed tools/node/node.exe"
}

# --- Pyright: platform-independent npm package --------------------------
install_pyright() {
  local dir="${TOOLS_DIR}/pyright"
  local out="${dir}/langserver.index.js"
  if [[ -f "$out" && "$FORCE" -eq 0 ]]; then
    echo ">> tools/pyright already present (use --force to replace)"
    return 0
  fi

  local asset="pyright-${PYRIGHT_VERSION}.tgz"
  local url="https://registry.npmjs.org/pyright/-/pyright-${PYRIGHT_VERSION}.tgz"
  download "$url" "${TMP}/${asset}"

  rm -rf "$dir"
  mkdir -p "$dir"
  tar -xzf "${TMP}/${asset}" -C "$dir" --strip-components=1
  [[ -f "$out" ]] || { echo "!! pyright langserver.index.js not found" >&2; exit 1; }

  local node_bin="${TOOLS_DIR}/node/node"
  if [[ -x "$node_bin" ]]; then
    echo ">> Installed tools/pyright ($("$node_bin" "${dir}/index.js" --version))"
  elif command -v node >/dev/null 2>&1; then
    echo ">> Installed tools/pyright ($(node "${dir}/index.js" --version))"
  else
    echo ">> Installed tools/pyright (Node.js not available to verify)"
  fi
}

# --- tree-sitter Python grammar (Linux .so) -----------------------------
install_tree_sitter() {
  local dir="${TOOLS_DIR}/tree-sitter"
  local out="${dir}/libtree-sitter-python.so"
  if [[ -f "$out" && "$FORCE" -eq 0 ]]; then
    echo ">> tools/tree-sitter/libtree-sitter-python.so already present (use --force to rebuild)"
    return 0
  fi

  local cc="${CC:-cc}"
  command -v "$cc" >/dev/null 2>&1 || {
    echo "!! ${cc} not found; skipping tree-sitter grammar" >&2
    return 0
  }

  download "$TS_PYTHON_URL" "${TMP}/tree-sitter-python.tar.gz"
  tar -xzf "${TMP}/tree-sitter-python.tar.gz" -C "$TMP"
  local src="${TMP}/tree-sitter-python-${TS_PYTHON_VERSION}"
  [[ -d "$src" ]] || { echo "!! tree-sitter-python source not found" >&2; exit 1; }

  mkdir -p "$dir"
  # The grammar vendors tree_sitter/parser.h, so no tree-sitter source tree
  # is needed to build it.
  "$cc" -shared -fPIC -O2 -I "${src}/src" \
    "${src}/src/parser.c" "${src}/src/scanner.c" \
    -o "$out"
  echo ">> Built tools/tree-sitter/libtree-sitter-python.so ($(du -h "$out" | cut -f1))"

  # Verify against this machine's Emacs when available; a grammar built for
  # a newer ABI is worse than no grammar at all, so fail loudly.
  if command -v emacs >/dev/null 2>&1; then
    if emacs -Q --batch --eval \
      "(progn (require 'treesit) \
              (setq treesit-extra-load-path '(\"${dir}\")) \
              (unless (treesit-language-available-p 'python) (kill-emacs 1)))" \
      >/dev/null 2>&1; then
      echo ">> Verified grammar with $(emacs --version | head -n1)"
    else
      echo "!! Grammar failed to load in $(emacs --version | head -n1); removing" >&2
      rm -f "$out"
      return 1
    fi
  fi
}

mkdir -p "$TOOLS_DIR"
install_ruff_linux
[[ "$WINDOWS" -eq 1 ]] && install_ruff_windows
[[ "$NODE" -eq 1 ]] && install_node_linux
[[ "$WINDOWS" -eq 1 && "$NODE" -eq 1 ]] && install_node_windows
[[ "$PYRIGHT" -eq 1 ]] && install_pyright
[[ "$TREE_SITTER" -eq 1 ]] && install_tree_sitter

echo
echo ">> Python tools ready under ${TOOLS_DIR}:"
find "${TOOLS_DIR}/node" "${TOOLS_DIR}/ruff" "${TOOLS_DIR}/pyright" \
  "${TOOLS_DIR}/tree-sitter" \
  -maxdepth 1 -type f -printf '   %p (%s bytes)\n' 2>/dev/null || true
