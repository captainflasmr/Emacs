;; One package name per line. Comments start with ';'. Blank lines ignored.
;; Packages that fail to install (e.g. require a newer Emacs) are logged
;; and skipped, not fatal.

async
chess
use-package
cmake-mode
corfu
csv-mode
diff-hl
doom-themes
dumb-jump
;; Eglot is built in on Emacs 29+, but the stock SLES 15 SP4 Emacs is
;; 27.2.  Install it from the mirror so the coding starter can drive the
;; bundled Pyright (or the Ruff server fallback).
eglot
emeld
gnuplot
gruvbox-theme
highlight-indent-guides
htmlize
i3wm-config-mode
;; jinx needs Emacs 29.1+; on this target the spelling menu falls
;; back to flyspell + hunspell automatically (see Emacs-DIYer).
kotlin-mode
powershell
magit
markdown-mode
outline-indent
plantuml-mode
protobuf-mode
selected-window-accent-mode
simply-annotate
timu-caribbean-theme
timu-rouge-theme
timu-spacegrey-theme
typescript-mode
vlf
web-mode
yaml-mode
zig-mode
