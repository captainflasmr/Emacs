#!/usr/bin/env bash
# fetch-spelling-tools.sh — build the jinx Enchant module for offline targets.
#
# jinx compiles jinx-mod.c on first use, which needs a C compiler,
# pkg-config and the Enchant headers ON THE TARGET.  Air-gapped targets
# rarely have those, so this script compiles the module here on the
# online build machine and drops it into local-packages/: the toolkit's
# rendered init.el puts ~/.emacs.d/local-packages on `load-path', and
# jinx resolves its module via (locate-library "jinx-mod.so"), so the
# prebuilt module is used as-is — no compilation on the target.
#
# Usage: ./fetch-spelling-tools.sh [options]
#   --force            Rebuild even when local-packages/jinx-mod.so exists
#   -h, --help         Show this help
#
# Requirements: the jinx package installed for this Emacs (M-x
# package-install RET jinx RET), a C compiler, pkg-config and the
# enchant-2 headers.  Override the Emacs binary with $EMACS (default:
# emacs).  Run on the online machine, not the target.
#
# Target runtime requirements (NOT bundled): libenchant-2.so.2 (Enchant
# SONAME is stable across 2.x) and hunspell en_GB dictionaries.  The
# module is architecture-matched to this machine.  On targets without
# them — and on Windows — the spelling menu in the bundled Emacs-DIYer
# falls back to flyspell + hunspell automatically.

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
LOCAL_PKG_DIR="${SCRIPT_DIR}/local-packages"
OUT_SO="${LOCAL_PKG_DIR}/jinx-mod.so"
OUT_INFO="${LOCAL_PKG_DIR}/jinx-module.txt"
EMACS="${EMACS:-emacs}"
FORCE=0

usage() {
  sed -n 's/^# \{0,1\}//p' "$0" | awk '/^fetch-spelling-tools/{flag=1} flag{print} /^  -h, --help/{exit}'
}

while [[ $# -gt 0 ]]; do
  case "$1" in
    --force)    FORCE=1; shift ;;
    -h|--help)  usage; exit 0 ;;
    *) echo "Unknown option: $1" >&2; usage; exit 1 ;;
  esac
done

if [[ -f "$OUT_SO" && "$FORCE" -eq 0 ]]; then
  echo ">> ${OUT_SO} already exists (use --force to rebuild)"
  exit 0
fi

command -v "$EMACS" >/dev/null 2>&1 || { echo "Emacs not found: ${EMACS}" >&2; exit 1; }
command -v pkg-config >/dev/null 2>&1 || { echo "pkg-config is required" >&2; exit 1; }
pkg-config --exists enchant-2 \
  || { echo "pkg-config cannot find enchant-2 (need the Enchant headers)" >&2; exit 1; }

echo ">> Compiling jinx-mod via ${EMACS} (jinx's own build step)..."
"$EMACS" --batch \
  --eval "(require 'package)" \
  --eval "(package-initialize)" \
  --eval "(unless (package-installed-p 'jinx)
            (error \"jinx is not installed for this Emacs; M-x package-install RET jinx RET first\"))" \
  --eval "(require 'jinx)" \
  --eval "(jinx--load-module)" \
  --eval "(let ((src (locate-library \"jinx-mod.so\" t)))
            (unless src (error \"jinx-mod.so not found after module load\"))
            (make-directory \"${LOCAL_PKG_DIR}\" t)
            (copy-file src \"${OUT_SO}\" t)
            (message \"copied %s -> %s\" src \"${OUT_SO}\"))"

# Provenance, in the toolkit's MANIFEST style.
{
  echo "Built:       $(date -Iseconds)"
  echo "Host:        $(hostname) ($(uname -srm))"
  echo "Emacs:       $("$EMACS" --batch --eval '(princ emacs-version)' 2>/dev/null | tail -n1)"
  echo "Enchant:     $(pkg-config --modversion enchant-2)"
  echo "Module:      jinx-mod.so ($(uname -m), $(du -h "$OUT_SO" | cut -f1))"
  echo "Runtime needs on the target: libenchant-2.so.2 + hunspell en_GB"
} > "$OUT_INFO"

echo
echo "Done: ${OUT_SO}"
echo "      ${OUT_INFO}"
echo "Rebuild toolkits (build-toolkit.sh) to ship it; mirrors are unaffected."
