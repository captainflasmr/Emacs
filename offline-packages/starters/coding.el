;; -*- lexical-binding: t; -*-
;;
;; coding.el — language-agnostic coding companion.
;;
;; Distilled from docs/setting-up-emacs-for-coding/README.org (Part 15).
;; Optional, not auto-loaded. To try it, append to ~/.emacs.d/init.el:
;;   (load (expand-file-name "init-starter-coding" user-emacs-directory) t t)
;;
;; Built-in stack targeted: eglot (built in on 29+, installed from the
;; mirror on 27.2/28.x), eldoc, xref, project.el.  The flymake
;; block is kept commented out as an opt-in example, like indent guides.
;; External packages from the mirror: corfu, dape, cmake-mode, typescript-mode,
;; protobuf-mode, kotlin-mode, powershell.  The diff-hl and
;; highlight-indent-guides blocks are kept commented out as opt-in examples.
;; Also wires the emeld package (project file-tree sidebar, installed from
;; MELPA) and the Python stack: Pyright (full LSP), Ruff
;; (formatter/linter/Flymake), python-ts-mode and a project-local virtualenv
;; for the REPL.
;;
;; Version-gated: blocks that need Emacs >= 29 are guarded by `fboundp'
;; checks so loading under 27.x/28.x degrades to no-ops rather than erroring.
;; `use-package' is assumed available (built-in on 29+, installed from the
;; mirror on 27.2/28.x).

(require 'use-package)
(setq use-package-always-ensure nil)

;;
;; -> windows PATH — Emacs needs explicit help finding external tools
;;
(when (eq system-type 'windows-nt)
  (let* ((bin (expand-file-name "bin" user-emacs-directory))
         (sys (getenv "SystemRoot"))
         (xPaths
          `(,bin
            ,(concat bin "/PortableGit/bin")
            ,(concat bin "/PortableGit/usr/bin")
            ,(concat bin "/netcoredbg")
            ,(concat bin "/csharp-ls/tools/net10.0/any")
            ,(concat bin "/hunspell/bin")
            ,(concat bin "/find")
            ,(concat bin "/clang/bin")
            ,(concat bin "/cmake/bin")
            ,(concat bin "/protoc")
            ,(concat bin "/ada_language_server/bin")
            ,(concat bin "/buf/bin")
            ,(concat bin "/kotlin-language-server/bin")
            ,(concat bin "/svn/bin")
            ,(concat bin "/omnisharp")
            ,(concat bin "/exiftool")
            ,(concat bin "/jdtls/bin")
            ,(concat bin "/ImageMagick-7.1.2-27-portable-Q16-x64")
            ,(concat bin "/ffmpeg-7.1.1-essentials_build/bin")
            ,(concat sys "/System32")
            ,(concat sys "/System32/Wbem")
            ,(concat sys "/System32/WindowsPowerShell/v1.0/")
            ,(concat sys "/System32/OpenSSH/")))
         (sysPath (getenv "PATH")))
    (setenv "PATH" (concat (mapconcat #'identity xPaths ";") ";" sysPath))
    (setq exec-path (append xPaths (split-string sysPath ";") (list "." exec-directory)))))

;;
;; -> linux PATH — mirror the Windows block above so bundled tools under
;; ~/.emacs.d/bin/ (populated from offline-packages/tools/) are discoverable
;; by `executable-find' on GNU/Linux too (e.g. exiftool for transmute, which
;; treats it as a hard dependency with no fallback).
;;
(when (eq system-type 'gnu/linux)
  (let ((bin (expand-file-name "bin" user-emacs-directory)))
    (dolist (sub '("exiftool" "jdtls/bin" "netcoredbg"
                   "ada_language_server/bin" "buf/bin"
                   "kotlin-language-server/bin" "csharp-ls" "omnisharp"
                   "ruff" "node"))
      (let ((p (expand-file-name sub bin)))
        (when (file-directory-p p)
          (setenv "PATH" (concat p path-separator (getenv "PATH")))
          (add-to-list 'exec-path p))))))

;;
;; -> python — Pyright LSP plus Ruff formatting/linting
;;
;; Pyright supplies completion, definitions, references, rename, document
;; symbols and type diagnostics through eglot.  Ruff remains the formatter,
;; linter and fast fixer through its CLI, and contributes Flymake diagnostics
;; alongside Pyright.  Node.js, Pyright and Ruff are installed under
;; ~/.emacs.d/bin/; system-wide `node', `pyright-langserver' and `ruff' on
;; PATH work too.  The bundled Node.js is preferred, so the target does not
;; need Node installed.  If Pyright is absent,
;; eglot falls back to `ruff server', which covers diagnostics, formatting
;; and code actions but not navigation/completion.
;;

;; Put the bundled grammar where treesit can find it and prefer
;; python-ts-mode only when the grammar actually loads.
(when (require 'treesit nil t)
  (when (boundp 'treesit-extra-load-path)
    (dolist (dir (list (expand-file-name "tree-sitter" user-emacs-directory)
                       (expand-file-name "bin/tree-sitter" user-emacs-directory)))
      (when (file-directory-p dir)
        (add-to-list 'treesit-extra-load-path dir))))
  (when (and (fboundp 'python-ts-mode)
             (boundp 'major-mode-remap-alist)
             (fboundp 'treesit-language-available-p)
             (treesit-language-available-p 'python))
    (add-to-list 'major-mode-remap-alist '(python-mode . python-ts-mode))))

(defun my/python-ruff-executable ()
  "Return the Ruff executable, preferring the bundled copy."
  (let* ((bin (expand-file-name "bin" user-emacs-directory))
         (bundled (expand-file-name
                   (if (eq system-type 'windows-nt) "ruff.exe" "ruff")
                   (expand-file-name "ruff" bin))))
    (cond ((file-executable-p bundled) bundled)
          ((executable-find "ruff")))))

(defun my/python-pyright-command ()
  "Return the Pyright language-server command, or nil.
Prefers the bundled npm package under ~/.emacs.d/bin/pyright/,
using the bundled Node.js under ~/.emacs.d/bin/node/ when present,
then a system pyright-langserver."
  (let* ((bin (expand-file-name "bin" user-emacs-directory))
         (bundled (expand-file-name "pyright/langserver.index.js" bin))
         (bundled-node
          (expand-file-name
           (if (eq system-type 'windows-nt) "node/node.exe" "node/node")
           bin))
         (node (cond ((file-executable-p bundled-node) bundled-node)
                     ((executable-find "node")))))
    (cond ((and node (file-readable-p bundled))
           (list node bundled "--stdio"))
          ((executable-find "pyright-langserver")
           (list (executable-find "pyright-langserver") "--stdio")))))

(defun my/python-lsp-command ()
  "Return the preferred Python LSP command: Pyright, else Ruff."
  (or (my/python-pyright-command)
      (let ((ruff (my/python-ruff-executable)))
        (when ruff (list ruff "server")))))

(defun my/python-project-root ()
  "Return the current project root, or nil."
  (let ((project (project-current)))
    (when project
      (cond ((fboundp 'project-root) (project-root project))
            ((fboundp 'project-roots) (car (project-roots project)))
            (t nil)))))

(defun my/python-eglot-capable-p (capability)
  "Return non-nil when the current Eglot server advertises CAPABILITY."
  (and (fboundp 'eglot-current-server)
       (eglot-current-server)
       (fboundp 'eglot-server-capable)
       (eglot-server-capable capability)))

(defun my/python-xref-backend ()
  "Use dumb-jump when Eglot cannot provide definitions.
Ruff's language server has no `:definitionProvider', so Eglot's
xref backend would otherwise signal an unsupported-capability
error.  Returning `dumb-jump' here lets `M-.' fall back to the
grep/ripgrep backend instead."
  (when (and (derived-mode-p 'python-mode 'python-ts-mode)
             (not (my/python-eglot-capable-p :definitionProvider))
             (require 'dumb-jump nil t)
             (fboundp 'dumb-jump-xref-activate))
    (dumb-jump-xref-activate)))

(defun my/python-interpreter ()
  "Return the Python interpreter for the current buffer."
  (let* ((venv (and (boundp 'python-shell-virtualenv-root)
                    python-shell-virtualenv-root))
         (venv-exe (and venv
                        (expand-file-name
                         (if (eq system-type 'windows-nt)
                             "Scripts/python.exe" "bin/python")
                         venv)))
         (configured (and (boundp 'python-shell-interpreter)
                          python-shell-interpreter)))
    (cond ((and venv-exe (file-executable-p venv-exe)) venv-exe)
          ((and configured (executable-find configured)) configured)
          ((executable-find "python3") "python3")
          (t "python"))))

(defun my/python-find-virtualenv (root)
  "Return a virtualenv directory under ROOT, or nil."
  (let (found)
    (dolist (name '(".venv" "venv" "env"))
      (let ((dir (expand-file-name name root)))
        (when (and (not found) (file-directory-p dir))
          (setq found dir))))
    found))

(require 'json)

(defun my/python--line-column-to-point (line column)
  "Return the buffer position for 1-based LINE and COLUMN."
  (save-excursion
    (goto-char (point-min))
    (forward-line (max 0 (1- line)))
    (goto-char (min (+ (line-beginning-position)
                       (max 0 (1- column)))
                    (line-end-position)))
    (point)))

(defun my/python-ruff-flymake-diagnostics (diagnostics source)
  "Convert Ruff JSON DIAGNOSTICS to Flymake diagnostics for SOURCE."
  (let (result)
    (dolist (item diagnostics)
      (let* ((location (alist-get 'location item))
             (end (alist-get 'end_location item))
             (row (alist-get 'row location))
             (column (alist-get 'column location))
             (end-row (alist-get 'row end))
             (end-column (alist-get 'column end))
             (code (alist-get 'code item))
             (text (alist-get 'message item)))
        (when (and row column)
          (with-current-buffer source
            (let ((beg (my/python--line-column-to-point row column))
                  (finish (if (and end-row end-column)
                              (my/python--line-column-to-point
                               end-row end-column)
                            (my/python--line-column-to-point row column))))
              (when (<= finish beg)
                (setq finish (min (point-max) (1+ beg))))
              (push (flymake-make-diagnostic
                     source beg finish :warning
                     (if code (format "%s: %s" code text) text))
                    result))))))
    (nreverse result)))

(defvar-local my/python-ruff-flymake-process nil
  "Current Ruff Flymake process for this buffer.")

(defun my/python-ruff-flymake (report-fn &rest _args)
  "Flymake backend running `ruff check' on the current buffer."
  (let ((ruff (my/python-ruff-executable))
        (source (current-buffer))
        (file (or buffer-file-name "stdin.py"))
        (out (generate-new-buffer " *ruff-flymake-out*"))
        (err (generate-new-buffer " *ruff-flymake-err*")))
    (when (process-live-p my/python-ruff-flymake-process)
      (let ((old my/python-ruff-flymake-process))
        (setq my/python-ruff-flymake-process nil)
        (delete-process old)))
    (if (not ruff)
        (progn
          (funcall report-fn :panic :explanation "Ruff is not installed")
          (kill-buffer out)
          (kill-buffer err))
      (let ((proc (make-process
                   :name "ruff-flymake"
                   :noquery t
                   :connection-type 'pipe
                   :coding 'utf-8-unix
                   :buffer out
                   :stderr err
                   :command (list ruff "check" "--output-format=json"
                                  "--stdin-filename" file "-")
                   :sentinel
                   (lambda (proc _event)
                     (when (memq (process-status proc) '(exit signal))
                       (unwind-protect
                           (when (and (buffer-live-p source)
                                      (with-current-buffer source
                                        (eq proc my/python-ruff-flymake-process)))
                             (with-current-buffer source
                               (setq my/python-ruff-flymake-process nil))
                             (let ((diagnostics
                                    (with-current-buffer out
                                      (goto-char (point-min))
                                      (let ((json-object-type 'alist)
                                            (json-array-type 'list)
                                            (json-key-type 'symbol))
                                        (condition-case nil
                                            (json-read)
                                          (error nil))))))
                               (if (buffer-live-p source)
                                   (with-current-buffer source
                                     (funcall report-fn
                                              (my/python-ruff-flymake-diagnostics
                                               diagnostics source)))
                                 (funcall report-fn
                                          :panic :explanation
                                          "Source buffer is gone"))))
                         (when (buffer-live-p out) (kill-buffer out))
                         (when (buffer-live-p err) (kill-buffer err))))))))
        (if (process-live-p proc)
            (progn
              (setq my/python-ruff-flymake-process proc)
              (process-send-string
               proc
               (with-current-buffer source
                 (buffer-substring-no-properties (point-min) (point-max))))
              (process-send-eof proc))
          (funcall report-fn :panic :explanation "Could not start Ruff")
          (kill-buffer out)
          (kill-buffer err))))))

(defun my/python-ruff-apply (args &optional label)
  "Run Ruff with ARGS on the current buffer and replace its contents.
ARGS excludes `--stdin-filename' and the trailing `-'.  LABEL is
used in the success message."
  (let ((ruff (my/python-ruff-executable))
        (file (or buffer-file-name "stdin.py"))
        (source (current-buffer))
        (out (generate-new-buffer " *ruff-output*")))
    (if (not ruff)
        (progn
          (kill-buffer out)
          (user-error "Ruff is not installed"))
      (unwind-protect
          (let ((status
                 (with-temp-buffer
                   (insert-buffer-substring source)
                   (apply #'call-process-region
                          (point-min) (point-max)
                          ruff nil (list out nil) nil
                          (append args
                                  (list "--stdin-filename" file "-"))))))
            (if (and (integerp status) (<= status 1))
                (let ((new (with-current-buffer out (buffer-string))))
                  (if (string= new
                               (with-current-buffer source
                                 (buffer-substring-no-properties
                                  (point-min) (point-max))))
                      (message "Ruff: no changes")
                    (with-current-buffer source
                      (let ((tmp (generate-new-buffer " *ruff-temp*")))
                        (unwind-protect
                            (progn
                              (with-current-buffer tmp (insert new))
                              (if (fboundp 'replace-region-contents)
                                  (replace-region-contents
                                   (point-min) (point-max) tmp)
                                (with-no-warnings
                                  (replace-buffer-contents tmp))))
                          (kill-buffer tmp))))
                    (message "Ruff: %s"
                             (or label
                                 (mapconcat #'identity args " ")))))
              (user-error "Ruff failed (exit %s)" status)))
        (kill-buffer out)))))

(defvar my/python-lsp-warned nil
  "Non-nil once the missing-Python-LSP warning has been shown.")

(defun my/python-lsp-warn (text)
  "Show TEXT about the Python LSP once per Emacs session."
  (unless my/python-lsp-warned
    (setq my/python-lsp-warned t)
    (display-warning 'my/python text :warning)))

(defun my/python-lsp-status ()
  "Report the Python language-server setup for the current buffer."
  (interactive)
  (let ((command (my/python-lsp-command))
        (server (and (fboundp 'eglot-current-server)
                     (eglot-current-server))))
    (message "Python LSP: eglot=%s command=%s server=%s"
             (if (fboundp 'eglot-ensure) "available" "missing")
             (if command (mapconcat #'identity command " ") "missing")
             (if server "connected" "not connected"))))

(defun my/xref-backend-name ()
  "Return the active xref backend symbol for the current buffer."
  (when (fboundp 'xref-find-backend)
    (condition-case nil
        (xref-find-backend)
      (error nil))))

(defun my/eglot-capability (capability)
  "Return non-nil when the current Eglot server supports CAPABILITY."
  (and (fboundp 'eglot-current-server)
       (eglot-current-server)
       (fboundp 'eglot-server-capable)
       (condition-case nil
           (and (eglot-server-capable capability) t)
         (error nil))))

(defun my/eglot-status ()
  "Display a detailed Eglot/xref report for the current buffer."
  (interactive)
  (let* ((file (or buffer-file-name "(no file)"))
         (mode major-mode)
         (project (or (my/python-project-root) default-directory))
         (server (and (fboundp 'eglot-current-server)
                      (eglot-current-server)))
         (managed (and (fboundp 'eglot-managed-p)
                       (eglot-managed-p)))
         (command (and server
                       (fboundp 'jsonrpc--process)
                       (ignore-errors
                         (process-command (jsonrpc--process server)))))
         (events (and server
                      (fboundp 'jsonrpc-events-buffer)
                      (ignore-errors (jsonrpc-events-buffer server))))
         (stderr (and server
                      (fboundp 'jsonrpc-stderr-buffer)
                      (ignore-errors (jsonrpc-stderr-buffer server))))
         (backend (my/xref-backend-name))
         (xref-functions (and (boundp 'xref-backend-functions)
                              xref-backend-functions))
         (capacities (mapcar (lambda (cap)
                               (cons cap (my/eglot-capability cap)))
                             '(:definitionProvider :declarationProvider
                               :typeDefinitionProvider :implementationProvider
                               :referencesProvider :renameProvider
                               :documentSymbolProvider :workspaceSymbolProvider
                               :hoverProvider :completionProvider
                               :codeActionProvider :documentFormattingProvider))))
    (with-current-buffer (get-buffer-create "*Eglot status*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "Eglot / xref status\n===================\n\n")
        (insert (format "Buffer:        %s\n" file))
        (insert (format "Major mode:    %s\n" mode))
        (insert (format "Project:       %s\n" project))
        (insert (format "Eglot managed: %s\n" (if managed "yes" "no")))
        (insert (format "Server:        %s\n"
                        (if server
                            (if (fboundp 'eglot--server-name)
                                (eglot--server-name server)
                              "connected")
                          "none")))
        (insert (format "Command:       %s\n"
                        (if command (mapconcat #'identity command " ") "(none)")))
        (insert (format "Events buffer: %s\n"
                        (if events (buffer-name events) "(none)")))
        (insert (format "Stderr buffer: %s\n"
                        (if stderr (buffer-name stderr) "(none)")))
        (insert "\nServer capabilities (xref-relevant)\n")
        (insert "-----------------------------------\n")
        (dolist (cell capacities)
          (insert (format "  %-30s %s\n" (car cell)
                          (if (cdr cell) "yes" "no"))))
        (insert "\nXref\n----\n")
        (insert (format "  active backend:           %s\n" (or backend "none")))
        (insert (format "  xref-backend-functions:   %S\n" xref-functions))
        (insert (format "  Python LSP command:       %S\n"
                        (ignore-errors (my/python-lsp-command))))
        (insert (format "  Eglot events buffer size: %S\n"
                        (and (boundp 'eglot-events-buffer-config)
                             (plist-get eglot-events-buffer-config :size))))
        (goto-char (point-min))
        (special-mode))
      (display-buffer (current-buffer)))))

(defun my/eglot-mode-line ()
  "Return a compact Eglot/xref indicator for the mode line."
  (when (or (derived-mode-p 'python-mode 'python-ts-mode)
            (and (fboundp 'eglot-managed-p) (eglot-managed-p)))
    (let* ((server (and (fboundp 'eglot-current-server)
                        (eglot-current-server)))
           (managed (and (fboundp 'eglot-managed-p) (eglot-managed-p)))
           (backend (or (my/xref-backend-name) "none"))
           (state (cond ((not (fboundp 'eglot-ensure)) "?")
                        (server "on")
                        (managed "..")
                        (t "off"))))
      (propertize (format " [E:%s X:%s] " state backend)
                  'face (if server 'success 'warning)
                  'help-echo (format "Eglot %s; xref backend %s"
                                     (cond (server "connected")
                                           (managed "starting")
                                           (t "not connected"))
                                     backend)))))

(add-to-list 'mode-line-misc-info '(:eval (my/eglot-mode-line)) t)

(defun my/python-setup ()
  "Set up a Python buffer: virtualenv, Pyright/Ruff and key bindings."
  (when (boundp 'python-shell-virtualenv-root)
    (let ((root (my/python-project-root)))
      (when root
        (let ((venv (my/python-find-virtualenv root)))
          (when (and venv (not python-shell-virtualenv-root))
            (setq-local python-shell-virtualenv-root venv))))))
  ;; Keep the fallback ahead of Eglot's own xref backend for this buffer.
  (add-hook 'xref-backend-functions #'my/python-xref-backend -10 t)
  ;; Ruff diagnostics stay available alongside Pyright's Flymake backend.
  (when (my/python-ruff-executable)
    ;; python-mode's stock backend cannot find pyflakes; use Ruff instead.
    (setq-local flymake-diagnostic-functions
                (delq 'python-flymake flymake-diagnostic-functions))
    (add-hook 'flymake-diagnostic-functions #'my/python-ruff-flymake nil t)
    (when (fboundp 'flymake-mode)
      (flymake-mode 1)
      (when (fboundp 'flymake-start) (flymake-start))))
  (cond
   ((not (fboundp 'eglot-ensure))
    (my/python-lsp-warn
     (concat "Python LSP unavailable: Eglot is not installed.  "
             "Install the `eglot' package (in the 27.2/28.x mirrors) "
             "or upgrade to Emacs 29+.")))
   ((not (my/python-lsp-command))
    (my/python-lsp-warn
     (concat "Python LSP unavailable: no Pyright or Ruff executable "
             "was found.  Install the toolkit with --tools, or put "
             "node/pyright/ruff on PATH.")))
   (t (eglot-ensure))))

(defun my/python-eglot-managed ()
  "Keep the Ruff Flymake backend after Eglot installs its own."
  (when (and (derived-mode-p 'python-mode 'python-ts-mode)
             (fboundp 'eglot-current-server)
             (eglot-current-server))
    (add-hook 'flymake-diagnostic-functions #'my/python-ruff-flymake nil t)
    (when (fboundp 'flymake-start) (flymake-start))))

(add-hook 'eglot-managed-mode-hook #'my/python-eglot-managed)

(defun my/python-format-buffer ()
  "Format the current Python buffer with `ruff format'."
  (interactive)
  (my/python-ruff-apply '("format" "--quiet") "formatted"))

(defun my/python-code-actions ()
  "Ask Eglot for code actions at point."
  (interactive)
  (unless (and (require 'eglot nil t) (eglot-current-server))
    (user-error "No Eglot server is running"))
  (call-interactively #'eglot-code-actions))

(defun my/python-fix-all ()
  "Apply Ruff's safe fixes to the whole buffer."
  (interactive)
  (my/python-ruff-apply '("check" "--fix" "--quiet") "fixed"))

(defun my/python-organize-imports ()
  "Organize imports in the whole buffer with Ruff."
  (interactive)
  (my/python-ruff-apply '("check" "--select" "I" "--fix" "--quiet")
                        "organized imports"))

(defun my/python-show-diagnostics ()
  "Show Flymake diagnostics for the current buffer."
  (interactive)
  (cond ((fboundp 'flymake-show-buffer-diagnostics)
         (call-interactively #'flymake-show-buffer-diagnostics))
        ((fboundp 'flymake-show-diagnostics-buffer)
         (call-interactively #'flymake-show-diagnostics-buffer))
        (t (user-error "Flymake is not available"))))

(defun my/python-rename ()
  "Rename the symbol at point through Eglot/Ruff."
  (interactive)
  (unless (and (require 'eglot nil t) (eglot-current-server))
    (user-error "No Eglot server is running"))
  (unless (eglot-server-capable :renameProvider)
    (user-error "The current LSP server does not support rename"))
  (call-interactively #'eglot-rename))

(defun my/python-ruff-check ()
  "Run `ruff check' on the current file."
  (interactive)
  (let ((ruff (my/python-ruff-executable))
        (file (buffer-file-name)))
    (unless ruff (user-error "Ruff is not installed"))
    (unless file (user-error "Buffer is not visiting a file"))
    (compile (mapconcat #'shell-quote-argument
                        (list ruff "check" "--output-format=concise" file)
                        " "))))

(defun my/python-ruff-check-project ()
  "Run `ruff check' on the current project."
  (interactive)
  (let ((ruff (my/python-ruff-executable))
        (default-directory (or (my/python-project-root) default-directory)))
    (unless ruff (user-error "Ruff is not installed"))
    (compile (mapconcat #'shell-quote-argument
                        (list ruff "check" "--output-format=concise" ".")
                        " "))))

(defun my/python-run-buffer ()
  "Run the current Python file with the buffer's interpreter."
  (interactive)
  (let ((file (buffer-file-name)))
    (unless file (user-error "Buffer is not visiting a file"))
    (compile (mapconcat #'shell-quote-argument
                        (list (my/python-interpreter) file)
                        " "))))

(defun my/python-run-module (module)
  "Run Python MODULE with the buffer's interpreter."
  (interactive "sPython module: ")
  (let ((default-directory (or (my/python-project-root) default-directory)))
    (compile (mapconcat #'shell-quote-argument
                        (list (my/python-interpreter) "-m" module)
                        " "))))

(defun my/python-run-tests ()
  "Run `pytest' for the current project."
  (interactive)
  (let ((default-directory (or (my/python-project-root) default-directory)))
    (compile (concat (shell-quote-argument (my/python-interpreter))
                     " -m pytest"))))

(defun my/python-set-virtualenv (dir)
  "Use DIR as the Python virtualenv for the current buffer."
  (interactive "DVirtualenv root: ")
  (unless (boundp 'python-shell-virtualenv-root)
    (user-error "This Emacs has no `python-shell-virtualenv-root'"))
  (setq-local python-shell-virtualenv-root
              (directory-file-name (expand-file-name dir)))
  (message "Python virtualenv: %s" python-shell-virtualenv-root))

(defun my/python-unset-virtualenv ()
  "Clear the buffer-local Python virtualenv."
  (interactive)
  (unless (boundp 'python-shell-virtualenv-root)
    (user-error "This Emacs has no `python-shell-virtualenv-root'"))
  (kill-local-variable 'python-shell-virtualenv-root)
  (message "Python virtualenv: %s" (or python-shell-virtualenv-root "none")))

(defun my/python-restart-repl ()
  "Restart the inferior Python process."
  (interactive)
  (if (fboundp 'python-shell-restart)
      (python-shell-restart)
    (run-python (python-shell-parse-command) t)))

(defun my/python-restart-lsp ()
  "Restart the Eglot server for the current Python buffer."
  (interactive)
  (unless (require 'eglot nil t)
    (user-error "Eglot is not available"))
  (let ((server (eglot-current-server)))
    (if server
        (eglot-reconnect server)
      (eglot-ensure))))

;; The transient menu is the preferred entry point.  On older targets where
;; transient is unavailable, keep the plain prefix keymap as a fallback.
(eval-and-compile
  (require 'transient nil t))

(when (fboundp 'transient-define-prefix)
  (transient-define-prefix my/python-menu ()
    "Python: Ruff, Eglot, REPL, tests and virtualenv."
    :transient-non-suffix #'transient--do-stay
    [["Format / lint"
      ("f" "Format buffer"        my/python-format-buffer)
      ("F" "Fix all (Ruff)"       my/python-fix-all)
      ("o" "Organize imports"     my/python-organize-imports)
      ("c" "Ruff check file"      my/python-ruff-check)
      ("C" "Ruff check project"   my/python-ruff-check-project)
      ("a" "Code actions…"        my/python-code-actions)
      ("d" "Diagnostics"          my/python-show-diagnostics)]
     ["Run / test"
      ("r" "Run file"             my/python-run-buffer)
      ("m" "Run module…"          my/python-run-module)
      ("t" "Run pytest"           my/python-run-tests)]
     ["REPL"
      ("s" "Start / switch REPL"  run-python)
      ("b" "Send buffer"          python-shell-send-buffer)
      ("e" "Send defun"           python-shell-send-defun)
      ("S" "Restart REPL"         my/python-restart-repl)]
     ["Navigate / edit"
      ("g" "Definition"           xref-find-definitions)
      ("G" "References"           xref-find-references)
      ("i" "Imenu"                imenu)
      ("n" "Rename (LSP)"         my/python-rename)]
     ["Environment / LSP"
      ("v" "Set virtualenv…"      my/python-set-virtualenv)
      ("V" "Unset virtualenv"     my/python-unset-virtualenv)
      ("l" "LSP / xref status"    my/eglot-status)
      ("L" "Restart LSP"          my/python-restart-lsp)]]))

(defvar my/python-tools-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "f") #'my/python-format-buffer)
    (define-key map (kbd "c") #'my/python-ruff-check)
    (define-key map (kbd "a") #'my/python-code-actions)
    (define-key map (kbd "d") #'my/python-show-diagnostics)
    (define-key map (kbd "r") #'my/python-run-buffer)
    (define-key map (kbd "t") #'my/python-run-tests)
    (define-key map (kbd "s") #'run-python)
    (define-key map (kbd "l") #'my/eglot-status)
    (define-key map (kbd "L") #'my/python-restart-lsp)
    map)
  "Fallback keymap for Python buffers when transient is unavailable.")

(add-hook 'python-mode-hook #'my/python-setup)
(add-hook 'python-ts-mode-hook #'my/python-setup)

(with-eval-after-load 'python
  (when (and (eq system-type 'gnu/linux)
             (string= python-shell-interpreter "python")
             (executable-find "python3"))
    (setq python-shell-interpreter "python3"))
  (let ((binding (if (fboundp 'my/python-menu)
                     #'my/python-menu
                   my/python-tools-map)))
    (define-key python-mode-map (kbd "C-c p") binding)
    (when (boundp 'python-ts-mode-map)
      (define-key python-ts-mode-map (kbd "C-c p") binding))))

;;
;; -> performance — LSP servers emit lots of stdout
;;
(setq read-process-output-max (* 1024 1024))      ; 1 MB, up from 4 KB default

;;
;; -> eglot — built-in LSP client on Emacs 29.1+, package on 27.2/28.x
;;
(defun my/eglot-ignore-file-watch-errors (orig server method id &rest params)
  "Ignore file-watch registration failures.
On VMware shared folders, NFS and very large trees Emacs may be unable
to set up the dynamic `workspace/didChangeWatchedFiles' registration.
Pyright treats the resulting LSP error as fatal and exits with code 1.
Catch the error, warn once, and report success so the server keeps
running without file-watch notifications."
  (if (eq method 'workspace/didChangeWatchedFiles)
      (condition-case err
          (apply orig server method id params)
        (error
         (eglot--warn "Ignoring file-watch registration failure: %s"
                      (error-message-string err))
         nil))
    (apply orig server method id params)))

(when (fboundp 'eglot-ensure)
  (use-package eglot
    :hook ((c-mode          . eglot-ensure)
           (c++-mode        . eglot-ensure)
           (java-mode       . eglot-ensure)
           (csharp-mode     . eglot-ensure)
           (typescript-mode . eglot-ensure)
           (protobuf-mode   . eglot-ensure)
           (kotlin-mode     . eglot-ensure))
    :config
    ;; Server entries live alongside the rest of the user's config so
    ;; ~/.emacs.d/bin/ (populated from offline-packages/tools/) stays the
    ;; single source of truth for language-server binaries.
    (let* ((bin   (expand-file-name "bin" user-emacs-directory))
           (jdtls (expand-file-name "jdtls/bin/jdtls" bin))
           ;; java-debug bundle jar — version varies; glob picks what's present.
           (jdbg  (car (file-expand-wildcards
                        (expand-file-name "jdtls/com.microsoft.java.debug.plugin-*.jar" bin))))
           (als   (expand-file-name "ada_language_server/bin/ada_language_server" bin))
           (buf   (expand-file-name "buf/bin/buf" bin))
           (csls  (expand-file-name "csharp-ls/csharp-ls" bin))
           (kls   (expand-file-name "kotlin-language-server/bin/kotlin-language-server" bin))
           ;; Windows-specific: csharp-ls is a .NET tool, launched via dotnet + DLL
            (csls-dll (car (file-expand-wildcards
                            (expand-file-name "csharp-ls/tools/*/any/CSharpLanguageServer.dll" bin)))))
      (when (file-executable-p jdtls)
        (add-to-list 'eglot-server-programs
                     `((java-mode java-ts-mode) .
                       (,jdtls
                        ,@(when jdbg
                            `(:initializationOptions (:bundles [,jdbg])))))))
      (when (file-executable-p als)
        (add-to-list 'eglot-server-programs
                     `((ada-mode ada-ts-mode) . (,als)))
        (add-hook 'ada-mode-hook #'my/ada-eglot-setup)
        (add-hook 'ada-mode-hook #'eglot-ensure))
      (when (file-executable-p buf)
        (add-to-list 'eglot-server-programs
                     `(protobuf-mode . (,buf "lsp" "serve"))))
      (when (file-executable-p csls)
        (add-to-list 'eglot-server-programs
                     `((csharp-mode csharp-ts-mode) . (,csls))))
      ;; Windows: csharp-ls launched via dotnet + DLL path
      (when (and (eq system-type 'windows-nt) csls-dll (file-exists-p csls-dll))
        (add-to-list 'eglot-server-programs
                     `((csharp-mode csharp-ts-mode) . ("dotnet" ,csls-dll))))
      ;; Windows: omnisharp as alternative C# LSP
      (let ((omnisharp (expand-file-name "bin/omnisharp/OmniSharp.exe" user-emacs-directory))
            (omnisharp-linux (expand-file-name "bin/omnisharp/run" user-emacs-directory)))
        (when (file-executable-p omnisharp)
          (add-to-list 'eglot-server-programs
                       `((csharp-mode csharp-ts-mode) . (,omnisharp "-lsp"))))
        (when (file-executable-p omnisharp-linux)
          (add-to-list 'eglot-server-programs
                       `((csharp-mode csharp-ts-mode) . (,omnisharp-linux "--lsp")))))
      (when (file-executable-p kls)
        (add-to-list 'eglot-server-programs
                     `(kotlin-mode . (,kls))))
      (let ((server (my/python-lsp-command)))
        (when server
          (add-to-list 'eglot-server-programs
                       `((python-mode python-ts-mode) . ,server)))))
    (advice-add 'eglot-register-capability :around
                #'my/eglot-ignore-file-watch-errors)
    (setq eglot-autoshutdown t
          eglot-sync-connect 0)
    ;; Keep a bounded JSON-RPC history.  A zero-size events buffer hides the
    ;; last messages from a server that exits during startup.
    (cond ((boundp 'eglot-events-buffer-config)         ; Emacs 30+ / eglot 1.16+
           (setq eglot-events-buffer-config '(:size 1000000 :format full)))
          ((boundp 'eglot-events-buffer-size)           ; Emacs 29.x
           (setq eglot-events-buffer-size 1000000)))))

;;
;; -> dumb-jump — grep/ripgrep-based xref backend used as a fallback when
;; eglot is not active (or still connecting). Eglot adds its backend buffer-
;; locally and therefore still wins when a server is attached; dumb-jump is
;; prepended globally so it beats the default etags backend (which otherwise
;; hijacks `M-.' with a TAGS-table prompt).
;;
(use-package dumb-jump
  :after xref
  :custom
  (dumb-jump-force-searcher 'rg)
  (dumb-jump-prefer-searcher 'rg)
  (dumb-jump-selector 'completing-read)
  :config
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))

;; Minibuffer picker for M-. when multiple definitions match; keep the
;; `*xref*' buffer for M-? / reference browsing (better for bulk review).
;; -- commented out: Emacs-vanilla/xref-core sets
;; `my/xref-show-definitions-remember' which wraps
;; `xref-show-definitions-completing-read' with memoization + preview.
;; (setq xref-show-definitions-function #'xref-show-definitions-completing-read
;;       xref-show-xrefs-function       #'xref-show-definitions-buffer)

;; Ada support for dumb-jump (not built-in). Case-sensitive: works when the
;; codebase is consistent about casing. Covers subprograms, types, packages
;; and variable/constant declarations in .ads / .adb / .ada files.
(with-eval-after-load 'dumb-jump
  (dolist (ext '("ads" "adb" "ada"))
    (add-to-list 'dumb-jump-language-file-exts
                 `(:language "ada" :ext ,ext :agtype nil :rgtype nil)))

  (add-to-list 'dumb-jump-find-rules
               '(:type "function" :supports ("rg" "ag" "grep" "git-grep")
                       :language "ada"
                       :regex "\\s*(procedure|function)\\s+JJJ\\b"))

  (add-to-list 'dumb-jump-find-rules
               '(:type "type" :supports ("rg" "ag" "grep" "git-grep")
                       :language "ada"
                       :regex "\\s*(type|subtype)\\s+JJJ\\b"))

  (add-to-list 'dumb-jump-find-rules
               '(:type "module" :supports ("rg" "ag" "grep" "git-grep")
                       :language "ada"
                       :regex "\\s*package(\\s+body)?\\s+JJJ\\b"))

  (add-to-list 'dumb-jump-find-rules
               '(:type "variable" :supports ("rg" "ag" "grep" "git-grep")
                       :language "ada"
                       :regex "\\s*JJJ\\s*:\\s*(constant\\s+)?[A-Za-z_][A-Za-z0-9_.]*")))

;;
;; -> flymake — diagnostics, built-in. M-n/M-p to jump between errors.
;;
;; Kept here commented out: flymake is opt-in, not enabled by default.
;; Uncomment this block to turn on on-the-fly diagnostics in prog-mode.
;;
;; (use-package flymake
;;   :hook (prog-mode . flymake-mode)
;;   :bind (:map flymake-mode-map
;;               ("M-n" . flymake-goto-next-error)
;;               ("M-p" . flymake-goto-prev-error)))

;;
;; -> diff-hl — inline VCS indicators in fringe (or margin in TTY)
;;
;; Kept here commented out: diff-hl is opt-in, not enabled by default.
;; Uncomment this block to enable inline VCS change indicators.
;;
;; (use-package diff-hl
;;   :config
;;   (global-diff-hl-mode 1)
;;   (diff-hl-flydiff-mode 1)
;;   (unless (display-graphic-p)
;;     (diff-hl-margin-mode 1)))

;;
;; -> magit — porcelain Git interface
;;
(use-package magit
  :bind ("C-x g" . magit-status)
  :config
  (setq magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  (setq magit-refresh-status-buffer t)
  (setq magit-section-initial-visibility-alist
        '((untracked . show)
          (stashes . hide)))
  (setq magit-diff-refine-hunk 'all)
  ;; Magit's M-n/M-p are section/hunk movement.  Magit modes derive from
  ;; `magit-mode', not `diff-mode', so make the global window bindings
  ;; stand aside in every Magit buffer.
  (add-to-list 'my/window-nav-passthrough-modes 'magit-mode)
  (define-key magit-status-mode-map (kbd "C-w") nil))

;;
;; -> eldoc — documentation in a regular right-hand window
;;
;; ElDoc displays in a normal window split to the right of the current
;; window; the echo area is not used for documentation.  A regular window
;; is used instead of a side window so ElDoc does not compete with
;; diff-minimap's right-hand sidebar.  The buffer opens automatically when
;; documentation is available and keeps updating as point moves.
;;
(add-to-list 'display-buffer-alist
             '("\\` ?\\*eldoc.*\\*\\'"
               (display-buffer-in-direction)
               (direction . right)
               (window-width . 0.35)
               (preserve-size . (t . nil))
               (inhibit-same-window . t)))

(require 'eldoc)
(global-eldoc-mode -1)

(defvar-local my/eldoc-explicitly-enabled nil
  "Non-nil when ElDoc was enabled manually in this buffer.")

(defun my/eldoc-show-buffer ()
  "Ensure the ElDoc documentation buffer is visible."
  (let ((buffer (if (and (boundp 'eldoc--doc-buffer)
                         (buffer-live-p eldoc--doc-buffer))
                    eldoc--doc-buffer
                  (setq eldoc--doc-buffer
                        (get-buffer-create " *eldoc*")))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'special-mode)
        (special-mode))
      (when (= (point-min) (point-max))
        (let ((inhibit-read-only t))
          (insert "No documentation at point.")
          (goto-char (point-min)))))
    (display-buffer buffer)))

(defun my/eldoc-enable ()
  "Turn on `eldoc-mode' in the current buffer.
Also make sure the ElDoc window is visible immediately."
  (interactive)
  (setq my/eldoc-explicitly-enabled t)
  (eldoc-mode 1)
  (when (fboundp 'eldoc-print-current-symbol-info)
    (condition-case nil
        (eldoc-print-current-symbol-info t)
      (error nil)))
  (my/eldoc-show-buffer))

(defun my/eldoc-close-buffer ()
  "Close ElDoc's documentation buffer and its window."
  (when (and (boundp 'eldoc--doc-buffer)
             (buffer-live-p eldoc--doc-buffer))
    (let ((buffer eldoc--doc-buffer))
      (dolist (window (get-buffer-window-list buffer nil t))
        (when (window-live-p window)
          (condition-case nil
              (delete-window window)
            (error (quit-window nil window)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (setq eldoc--doc-buffer nil))))

(defun my/eldoc-toggle ()
  "Toggle `eldoc-mode' in the current buffer.
Enabling this way opts the buffer in, so Eglot and
`prog-mode-hook' leave it enabled.  Toggling off also closes
ElDoc's documentation buffer and window."
  (interactive)
  (if (bound-and-true-p eldoc-mode)
      (progn
        (setq my/eldoc-explicitly-enabled nil)
        (eldoc-mode -1)
        (my/eldoc-close-buffer)
        (message "ElDoc disabled"))
    (my/eldoc-enable)
    (message "ElDoc enabled")))

(global-set-key (kbd "C-h .") #'my/eldoc-toggle)

(defun my/eldoc-keep-off ()
  "Keep ElDoc disabled unless it was enabled explicitly.
Used from `prog-mode-hook' and `eglot-managed-mode-hook'."
  (unless my/eldoc-explicitly-enabled
    (when (bound-and-true-p eldoc-mode)
      (eldoc-mode -1))))

(add-hook 'prog-mode-hook #'my/eldoc-keep-off)
(add-hook 'eglot-managed-mode-hook #'my/eldoc-keep-off)

(defun my/eldoc-display-in-right-buffer (docs _interactive)
  "Display ElDoc DOCS in a regular window on the right.
Do not rearrange windows while the minibuffer is active."
  (eldoc-display-in-buffer
   docs (not (or (active-minibuffer-window) (minibufferp)))))

(defun my/eldoc--skip-while-minibuffer (orig &rest args)
  "Skip ElDoc work while the minibuffer is in use.
ElDoc timers and post-command hooks still fire while `M-x',
`C-x C-f' and friends are reading input; running documentation
functions there can interfere with minibuffer completion."
  (unless (active-minibuffer-window)
    (apply orig args)))

(when (fboundp 'eldoc--invoke-strategy)
  (unless (advice-member-p #'my/eldoc--skip-while-minibuffer
                           'eldoc--invoke-strategy)
    (advice-add 'eldoc--invoke-strategy :around
                #'my/eldoc--skip-while-minibuffer)))

(defun my/eldoc-show-doc-buffer ()
  "Display and select the ElDoc documentation buffer."
  (interactive)
  (require 'eldoc)
  (unless (fboundp 'eldoc-doc-buffer)
    (user-error "This Emacs has no `eldoc-doc-buffer'"))
  (let ((window (display-buffer (eldoc-doc-buffer))))
    (when window (select-window window))))

(use-package eldoc
  :bind ("C-c h" . my/eldoc-show-doc-buffer)
  :config
  (when (and (boundp 'eldoc-display-functions)
             (fboundp 'eldoc-display-in-buffer))
    (setq eldoc-display-functions '(my/eldoc-display-in-right-buffer))))

;;
;; -> corfu — in-buffer completion UI. Manual trigger keeps the echo area
;; free for eldoc; bind TAB if you prefer tab-to-complete.
;;
(use-package corfu
  :custom
  (corfu-auto nil)
  (corfu-cycle t)
  (corfu-preselect 'first)
  :init
  (when (fboundp 'global-corfu-mode) (global-corfu-mode 1)))

;;
;; -> dape — Debug Adapter Protocol client (gdb, lldb, netcoredbg, jdtls...).
;; F5 run, F9 toggle breakpoint, F10/F11 step.
;;
(use-package dape
  :bind (("<f5>"    . dape)
         ("<S-f5>"  . dape-kill)
         ("<C-f5>"  . dape-restart)
         ("<f9>"    . dape-breakpoint-toggle)
         ("<f10>"   . dape-next)
         ("<f11>"   . dape-step-in)
         ("<S-f11>" . dape-step-out))
  :config
  (setq dape-request-timeout 30)
  ;; Windows path normalization — dape defaults to Unix-style paths which
  ;; breaks debug adapters expecting Windows drive-letter paths.
  (when (eq system-type 'windows-nt)
    (setq dape-normalize-path-separator 'windows))
  ;; netcoredbg — register if the bundled binary is present. The config is
  ;; a template; override :program / :cwd per project via `M-x dape' prompt.
  (let* ((ncdbg   (expand-file-name "bin/netcoredbg/netcoredbg" user-emacs-directory))
         (ncdbg-win (expand-file-name "bin/netcoredbg/netcoredbg.exe" user-emacs-directory))
         (ncdbg-path (or (and (file-executable-p ncdbg) ncdbg)
                         (and (file-executable-p ncdbg-win) ncdbg-win))))
    (when ncdbg-path
      (add-to-list 'dape-configs
                   `(netcoredbg-launch
                     modes (csharp-mode csharp-ts-mode)
                     command ,ncdbg-path
                     command-args ("--interpreter=vscode")
                     :type "coreclr"
                     :request "launch"
                     :console "internalConsole"
                     :stopAtEntry nil)))))

;;
;; -> language mode hints — file-extension associations only; no heavy config.
;;
(use-package cmake-mode
  :mode (("CMakeLists\\.txt\\'" . cmake-mode)
         ("\\.cmake\\'"         . cmake-mode)))

(use-package typescript-mode
  :mode (("\\.ts\\'"  . typescript-mode)
         ("\\.tsx\\'" . typescript-mode)))

(use-package protobuf-mode
  :mode "\\.proto\\'")

(use-package kotlin-mode
  :mode "\\.kts\\'")

(use-package powershell
  :mode (("\\.ps1\\'"  . powershell-mode)
         ("\\.psm1\\'" . powershell-mode)
         ("\\.psd1\\'" . powershell-mode)))

;; Kept here commented out: indent guides are opt-in, not enabled by default.
;; Uncomment this block to turn them on for prog-mode and yaml-mode buffers.
;;
;; (use-package highlight-indent-guides
;;   :hook ((prog-mode yaml-mode) . highlight-indent-guides-mode)
;;   :custom
;;   (highlight-indent-guides-method 'character)
;;   (highlight-indent-guides-responsive 'top))

;;
;; -> GUD/GDB fallback keys — overridden by dape when a dape session is live
;; because dape's keymap is buffer-local to its debuggee.
;;
(setq gdb-display-io-nopopup 1
      gdb-many-windows t)

;;
;; -> old-ada-mode loaded from local-packages/ if present (see coding guide
;; Part 12). Silent no-op otherwise.
;;
(let ((old-ada (expand-file-name "local-packages/old-ada-mode" user-emacs-directory)))
  (when (file-directory-p old-ada)
    (add-to-list 'load-path old-ada)
    (use-package ada-mode
      :mode ("\\.gpr\\'" "\\.ada\\'" "\\.ads\\'" "\\.adb\\'"))))

;;
;; -> Ada project file helpers — ada_language_server needs a .gpr to work
;; properly; these functions find existing ones or create a basic template.
;;
(defun my/ada-find-gpr-file (&optional dir)
  "Find the nearest .gpr file upward from DIR (defaults to `default-directory')."
  (let* ((dir (or dir default-directory))
         (root (locate-dominating-file
                dir
                (lambda (d) (car (directory-files d t "\\.gpr\\'"))))))
    (when root
      (car (directory-files root t "\\.gpr\\'")))))

(defun my/ada-eglot-setup ()
  "Point Eglot/ALS at the nearest .gpr project file."
  (when-let ((gpr (my/ada-find-gpr-file)))
    (setq-local eglot-workspace-configuration
                `((ada . (:projectFile ,gpr))))))

(defun my/ada-create-gpr (project-name &optional main-file)
  "Create PROJECT-NAME.gpr with an optional MAIN-FILE entry point."
  (interactive "sProject name: \nsMain Ada file (e.g. main.adb): ")
  (let ((gpr-file (concat project-name ".gpr")))
    (with-current-buffer (find-file gpr-file)
      (erase-buffer)
      (insert (format "project %s is\n" project-name)
              "\n"
              "   for Source_Dirs use (\"**\");\n"
              "   for Object_Dir use \"build\";\n"
              "   for Exec_Dir use \".\";\n"
              (when (and main-file (not (string-empty-p main-file)))
                (format "   for Main use (\"%s\");\n" main-file))
              "\n"
              (format "end %s;\n" project-name))
      (goto-char (point-min))
      (when (called-interactively-p 'interactive)
        (message "Created %s" gpr-file))
      gpr-file)))

(defun my/ada-ensure-gpr (&optional dir)
  "Find a .gpr file in DIR or interactively create one.
Returns the absolute path to the .gpr file, or nil if cancelled."
  (let ((dir (or dir default-directory)))
    (or (my/ada-find-gpr-file dir)
        (when (y-or-n-p "No .gpr file found.  Create one? ")
          (call-interactively #'my/ada-create-gpr)))))

(defun my/ada-setup-project (&optional dir)
  "Set up ada_language_server project for the current Ada buffer.
Finds or creates a .gpr file and restarts eglot so ALS picks it up."
  (interactive)
  (unless (derived-mode-p 'ada-mode)
    (user-error "Not in an Ada buffer"))
  (let* ((dir (or dir default-directory))
         (gpr (my/ada-ensure-gpr dir)))
    (if gpr
        (let* ((gpr-dir (file-name-directory gpr))
               (gpr-file (file-name-nondirectory gpr)))
          ;; Tell ALS which project file to use via eglot workspace config
          (setq-local eglot-workspace-configuration
                      `((ada . ((projectFile . ,gpr)))))
          ;; If eglot is already running, restart it so ALS re-reads config
          (when (eglot-current-server)
            (eglot-shutdown (eglot-current-server))
            ;; Re-open the project root so eglot picks the right root
            (let ((default-directory gpr-dir))
              (eglot-ensure))))
      (user-error "No .gpr file; ada_language_server needs a project file"))))

;;
;; -> emeld-sidebar — project file-tree sidebar that follows the active file
;;
;; A docked sidebar that highlights and reveals the active file as you switch
;; buffers; `C-x m' toggles it open/closed, rooted at the current file's
;; project.  Current-line overlay and follow behaviour are built in.  Installed
;; from MELPA via the per-version package lists.
;;
;; `C-c z' is the emeld compare namespace: d diff-dwim, l reopen a recent
;; comparison; a marks the current dired directory as comparison side A,
;; c compares it with the directory being browsed.
(use-package emeld
  :commands (emeld-diff-dwim emeld-recent)
  :bind (("C-x m"   . emeld-sidebar)
         ("C-c z d" . emeld-diff-dwim)
         ("C-c z l" . emeld-recent)
         ("C-c z a" . emeld-mark-dir-a)
         ("C-c z c" . emeld-compare-marked-dirs))
  ;; emeld's n/p section navigation and inline peeks own the movement keys:
  ;; `emeld-mode' is in `my/window-nav-passthrough-modes', so the global
  ;; window bindings stand aside there.
  :init
  (add-to-list 'my/window-nav-passthrough-modes 'emeld-mode)
  :config
  ;; (setq emeld-benchmark t)
  ;; (setq emeld-dir-prefix "📁 ")
  )

;; Fold indicators — uncomment one set to customise the sidebar arrows.
;;
;; 1. Classic solid triangles — medium (U+25BA / U+25BC)
;; (setq emeld-fold-collapsed-indicator "► "
;;       emeld-fold-expanded-indicator  "▼ ")
;;
;; 2. "Media" triangles — noticeably larger/bolder (U+23F5 / U+23F7)
;; (setq emeld-fold-collapsed-indicator "⏵ "
;;       emeld-fold-expanded-indicator  "⏷ ")
;;
;; 3. Centred medium triangles (U+2BC8 / U+2BC6)
;; (setq emeld-fold-collapsed-indicator "⯈ "
;;       emeld-fold-expanded-indicator  "⯆ ")

;;
;; -> project-overview — dashboard table of git projects with status + actions
;;
;; `C-x p O' opens a sortable table with one row per auto-discovered git
;; project, showing the latest CHANGELOG.org version/date, open/total BUGS.org
;; count, and git branch/dirty/ahead-behind state.  Single keys act on the
;; project under point (switch, find-file, magit, dired, open CHANGELOG/BUGS).
;; Ships in this toolkit under local-packages/project-overview.  Needs the
;; Emacs 28+ project.el commands, so it is skipped on 27.x.
;;
;; In the dashboard: RET/o switch (project-switch menu) · m magit · D dired ·
;; w browse remote · C changelog · R README · b BUGS · i/P GitHub
;; issues/PRs · / filter · V cycle view · g refresh ·
;; ? all actions (incl. cache/pull).  Every option below has a sensible default,
;; so the whole `:custom' block is optional reference; see example-init.el in
;; the package directory for the full annotated list.
(when (fboundp 'project-switch-project)
  (use-package project-overview
    :load-path "~/.emacs.d/offline-packages/local-packages/project-overview"
    :commands (project-overview)
    :bind (:map project-prefix-map ("O" . project-overview))
    :custom
    ;; Roots scanned for git projects (each checked directly and one level
    ;; deep for .git subdirs).  Adjust to wherever you keep your repos.
    (project-overview-search-roots
     (list (expand-file-name "~/source/repos")
           (expand-file-name "~/.emacs.d")))
    ;; Also list the projects Emacs already knows (`project-switch-project').
    (project-overview-include-known-projects t)
    ;; Hide project directories whose name matches this regexp.
    (project-overview-exclude-regexp "\\`linux-")
    ;; Column layout on open (full/minimal/status/remote); remember `V' choice.
    (project-overview-default-view 'full)
    (project-overview-remember-view t)
    ;; Fetch open issue/PR counts for GitHub repos (async; needs the
    ;; authenticated "gh" CLI).  Set to nil to skip all network calls.
    (project-overview-show-github t)
    ;; Fall back to fetching the MELPA list from melpa.org when package.el
    ;; has no local archive contents (once per session).
    (project-overview-melpa-fallback t)
    ;; Persist MELPA list + GitHub counts between sessions; refresh after TTL.
    (project-overview-cache-file
     (locate-user-emacs-file "project-overview-cache.el"))
    (project-overview-cache-ttl 86400)
    ;; -- Personal, off by default; uncomment and adapt --
    ;; Your GitHub user: summarises owned repos' issue/PR totals in the
    ;; header line and enables the "owned by me" filter (/ o).
    ;; (project-overview-github-user "your-github-username")
    ;; Always open remotes in Firefox regardless of the system default.
    ;; (project-overview-browse-url-function #'browse-url-firefox)
    ))

;;
;; -> vc-shuttle — override vc-git-push/pull for air-gapped VM workflow
;; (calls local scripts on the VM guest that copy repo data to/from a
;; shared folder on the host machine, since there's no remote to push to).
;;
(defun my/vc-git-push-shuttle (_file-list &rest _args)
  "Override vc-push to run a local sync script instead of git push."
  (interactive)
  (let ((script-path "/home/jdyer/bin/out"))
    (if (file-executable-p script-path)
        (progn
          (message "Syncing source TO shared folder...")
          (async-shell-command script-path "*out*"))
      (error "Sync script not found or not executable at %s"
             script-path))))

(defun my/vc-git-pull-shuttle (_file-list &rest _args)
  "Override vc-pull to run a local sync script instead of git pull."
  (interactive)
  (let ((script-path "/home/jdyer/bin/in"))
    (if (file-executable-p script-path)
        (progn
          (message "Syncing source FROM shared folder...")
          (async-shell-command script-path "*in*"))
      (error "Sync script not found or not executable at %s"
             script-path))))

(advice-add 'vc-git-push :override #'my/vc-git-push-shuttle)
(advice-add 'vc-git-pull :override #'my/vc-git-pull-shuttle)

;;
;; -> outline-indent — indentation-based folding for structured files
;; (XML/FOM, web-mode, YAML, JSON, Dockerfiles, Python, conf).  Keeps the
;; major mode intact (e.g. nxml schema validation) while adding outline
;; folding, narrow-to-subtree, subtree reindent/move, and an outline-aware
;; imenu with live preview (XML elements in nxml-mode; `C-c o i' elsewhere).
;; A `transient' menu on `C-c o' surfaces every command for discovery;
;; `C-c C-f' toggles the fold at point in any outline-indent buffer
;; (web-mode muscle memory).
;; Guarded with `locate-library' so it no-ops where the package is absent
;; (e.g. older Emacs where it failed to install from the mirror).
;;
(defvar-local my/outline-imenu-heading-function nil
  "Function used to label outline headings in the imenu index.
Called with point on a heading; return a string, or nil to omit
the heading.  When nil, use the trimmed heading line.")

(defcustom my/outline-imenu-preview-delay 0.1
  "Idle seconds before previewing the highlighted outline section.
Set to 0 to preview on every minibuffer command."
  :type 'number
  :group 'imenu)

(when (locate-library "outline-indent")
  (use-package outline-indent
    :ensure t
    :commands outline-indent-minor-mode
    :custom
    (outline-indent-ellipsis " ▼")
    :hook
    ((nxml-mode
      mhtml-mode
      prog-mode
      web-mode
      yaml-mode
      yaml-ts-mode
      json-mode
      json-ts-mode
      js-json-mode
      dockerfile-mode
      python-mode
      python-ts-mode
      conf-mode) . outline-indent-minor-mode))

  ;; (add-hook 'outline-indent-minor-mode-hook
  ;;           (lambda ()
  ;;             (when (derived-mode-p 'nxml-mode)
  ;;               (outline-indent-close-level 2))))

  (defun my/outline-hide-sublevels-prompt ()
    "Hide buffer to a given level, prompting for the level number."
    (interactive)
    (outline-hide-sublevels (read-number "Levels to hide: ")))

  (defun my/outline-toggle-recursive ()
    "Toggle fold: close if open, open recursively if closed."
    (interactive)
    (if (outline-indent-folded-p)
        (outline-indent-open-fold-rec)
      (outline-indent-close-fold)))

  ;; Outline-aware imenu: XML buffers index elements instead of every
  ;; physical line; `C-c o i' uses outline headings in any other buffer.
  (defun my/outline-imenu-default-heading ()
    "Return the trimmed text of the heading line at point."
    (string-trim (buffer-substring-no-properties
                  (line-beginning-position)
                  (line-end-position))))

  (defun my/nxml-outline-imenu-tag-text ()
    "Return the complete XML start tag at point, possibly spanning lines."
    (save-excursion
      (skip-chars-forward " \t")
      (when (eq (char-after) ?<)
        (let ((start (point))
              (limit (min (point-max) (+ (point) 4096)))
              end)
          (while (and (not end) (< (point) limit))
            (if (search-forward ">" (line-end-position) t)
                (setq end (point))
              (forward-line 1)))
          (when end
            (buffer-substring-no-properties start end))))))

  (defun my/nxml-outline-imenu-heading ()
    "Return an imenu label for the XML element at point.
Return nil for closing tags, comments, declarations, attribute
continuation lines, and text-only lines, so the index follows the
element structure instead of every physical line."
    (let ((line (string-trim (buffer-substring-no-properties
                              (line-beginning-position)
                              (line-end-position)))))
      (when (and (not (nth 4 (syntax-ppss)))
                 (string-match "\\`<\\([[:alpha:]_][^[:space:]/>]*\\)" line))
        (let ((tag (match-string 1 line)))
          (cond
           ;; Complete element on one line (text or self-closing): keep
           ;; the whole line so attribute values and text stay visible.
           ((or (string-match "/>[[:space:]]*\\'" line)
                (string-match ">[^<]*</[^>]+>[[:space:]]*\\'" line))
            line)
           ;; First line of a multi-line start tag: include an
           ;; identifying attribute even when it is on a later line.
           (t
            (let ((tag-text (if (string-match ">" line)
                                line
                              (or (my/nxml-outline-imenu-tag-text) line))))
              (if (string-match "[[:space:]]\\(?:id\\|name\\)=\"[^\"]*\""
                                tag-text)
                  (format "<%s%s>" tag (match-string 0 tag-text))
                (format "<%s>" tag)))))))))

  (defun my/outline-imenu-create-index ()
    "Create a flat imenu index from the buffer's outline headings.
Names include ancestor headings so every heading, including
parents, is directly jumpable."
    (let ((heading-function (or my/outline-imenu-heading-function
                                #'my/outline-imenu-default-heading))
          (index nil)
          (stack nil))
      (save-excursion
        (goto-char (point-min))
        (let ((collect
               (lambda ()
                 (let ((level (funcall outline-level))
                       (marker (point-marker))
                       (label (funcall heading-function)))
                   (when label
                     (while (and stack (>= (caar stack) level))
                       (pop stack))
                     (push (cons (if stack
                                     (concat (mapconcat #'cdr (reverse stack)
                                                        imenu-level-separator)
                                             imenu-level-separator
                                             label)
                                   label)
                                 marker)
                           index)
                     (push (cons level label) stack))))))
          (when (outline-on-heading-p) (funcall collect))
          (while (outline-next-heading) (funcall collect))))
      (nreverse index)))

  ;; Live preview state, dynamically bound around `completing-read' so the
  ;; minibuffer post-command hook can see it.
  (defvar my/outline-imenu--preview-items nil
    "Alist of (display-name . marker) for the active preview session.")
  (defvar my/outline-imenu--preview-origin nil
    "List (WINDOW BUFFER POINT WINDOW-START) captured before the prompt.")
  (defvar my/outline-imenu--preview-last nil
    "Last marker previewed; used to skip redundant redraws.")
  (defvar my/outline-imenu--preview-timer nil
    "Pending idle timer for the next preview update.")
  (defvar my/outline-imenu--preview-folds nil
    "Outline overlays captured before previewing, as (START . END) pairs.")

  (defun my/outline-imenu--snapshot-folds (buffer)
    "Return a list of (START . END) outline overlays in BUFFER."
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (delq nil
              (mapcar (lambda (overlay)
                        (when (eq (overlay-get overlay 'invisible) 'outline)
                          (cons (overlay-start overlay) (overlay-end overlay))))
                      (overlays-in (point-min) (point-max)))))))

  (defun my/outline-imenu--restore-folds (buffer folds)
    "Restore outline FOLDS in BUFFER."
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (save-restriction
          (widen)
          (remove-overlays (point-min) (point-max) 'invisible 'outline)
          (dolist (range folds)
            (let ((overlay (make-overlay (car range) (cdr range)
                                         nil 'front-advance)))
              (overlay-put overlay 'evaporate t)
              (overlay-put overlay 'invisible 'outline)
              (overlay-put overlay 'isearch-open-invisible
                           (or (bound-and-true-p outline-isearch-open-invisible-function)
                               #'outline-isearch-open-invisible))))))))

  (defun my/outline-imenu--preview-candidate ()
    "Return the completion candidate currently highlighted in the minibuffer."
    (or (and (boundp 'completion-all-sorted-completions)
             (bound-and-true-p icomplete-mode)
             completion-all-sorted-completions
             (car completion-all-sorted-completions))
        (and (minibufferp) (minibuffer-contents-no-properties))))

  (defun my/outline-imenu--preview-update ()
    "Show the highlighted outline section in the origin window."
    (when (and (minibufferp)
               my/outline-imenu--preview-items
               my/outline-imenu--preview-origin)
      (let* ((candidate (ignore-errors (my/outline-imenu--preview-candidate)))
             (marker (and candidate
                          (cdr (assoc candidate my/outline-imenu--preview-items)))))
        (when (and (markerp marker)
                   (not (equal marker my/outline-imenu--preview-last))
                   (window-live-p (car my/outline-imenu--preview-origin)))
          (setq my/outline-imenu--preview-last marker)
          (with-selected-window (car my/outline-imenu--preview-origin)
            (let ((buffer (marker-buffer marker)))
              (when (buffer-live-p buffer)
                (switch-to-buffer buffer t t)
                (goto-char marker)
                (when (outline-on-heading-p t)
                  (outline-show-entry))
                (recenter))))))))

  (defun my/outline-imenu--preview-schedule ()
    "Schedule a preview after `my/outline-imenu-preview-delay' idle seconds."
    (when (timerp my/outline-imenu--preview-timer)
      (cancel-timer my/outline-imenu--preview-timer))
    (setq my/outline-imenu--preview-timer
          (run-with-idle-timer my/outline-imenu-preview-delay nil
                               #'my/outline-imenu--preview-update)))

  (defun my/outline-imenu--preview-cleanup ()
    "Cancel any pending preview and restore the origin window state."
    (when (timerp my/outline-imenu--preview-timer)
      (cancel-timer my/outline-imenu--preview-timer)
      (setq my/outline-imenu--preview-timer nil))
    (pcase my/outline-imenu--preview-origin
      (`(,win ,buf ,pt ,start)
       (when (and (window-live-p win) (buffer-live-p buf))
         (my/outline-imenu--restore-folds buf my/outline-imenu--preview-folds)
         (with-selected-window win
           (switch-to-buffer buf t t)
           (goto-char pt)
           (set-window-start win start))))))

  (defun my/outline-imenu--choose (index-alist &optional prompt)
    "Read an outline index entry from INDEX-ALIST with live preview.
PROMPT is the minibuffer prompt.  Return the chosen cons cell, or nil."
    (let* ((win (selected-window))
           (my/outline-imenu--preview-items index-alist)
           (my/outline-imenu--preview-origin
            (list win (window-buffer win) (window-point win) (window-start win)))
           (my/outline-imenu--preview-last nil)
           (my/outline-imenu--preview-folds
            (my/outline-imenu--snapshot-folds (window-buffer win)))
           (imenu-space-replacement nil)
           (choice nil))
      (minibuffer-with-setup-hook
          (lambda ()
            (add-hook 'post-command-hook #'my/outline-imenu--preview-schedule nil t)
            (add-hook 'minibuffer-exit-hook #'my/outline-imenu--preview-cleanup nil t)
            (my/outline-imenu--preview-schedule))
        (setq choice
              (completing-read
               (or prompt "Outline section: ")
               (lambda (string pred action)
                 (if (eq action 'metadata)
                     '(metadata (category . imenu))
                   (complete-with-action action index-alist string pred)))
               nil t nil 'imenu--history-list)))
      (if (stringp choice)
          (assoc choice index-alist)
        choice)))

  (defun my/outline-imenu--completion-buffer (orig index-alist &optional prompt)
    "Use `my/outline-imenu--choose' for outline-based imenu indexes."
    (if (eq imenu-create-index-function #'my/outline-imenu-create-index)
        (my/outline-imenu--choose index-alist prompt)
      (funcall orig index-alist prompt)))

  (require 'imenu)
  (unless (advice-member-p #'my/outline-imenu--completion-buffer
                           'imenu--completion-buffer)
    (advice-add 'imenu--completion-buffer :around
                #'my/outline-imenu--completion-buffer))

  (defun my/outline-imenu ()
    "Jump to a heading using the current outline structure.
The highlighted candidate is previewed in the source window
before the jump."
    (interactive)
    (let ((imenu-create-index-function #'my/outline-imenu-create-index)
          (imenu-generic-expression nil)
          (imenu--index-alist nil)
          (imenu-auto-rescan t)
          (imenu-max-item-length nil)
          (imenu-space-replacement nil))
      (call-interactively #'imenu)))

  (defun my/outline-imenu-setup ()
    "Use outline headings for `imenu' in XML buffers.
Other modes keep their native imenu index; `my/outline-imenu' is
available everywhere for an outline-based index."
    (if outline-indent-minor-mode
        (when (derived-mode-p 'nxml-mode)
          (setq-local my/outline-imenu-heading-function
                      #'my/nxml-outline-imenu-heading)
          (setq-local imenu-create-index-function
                      #'my/outline-imenu-create-index)
          (setq-local imenu-auto-rescan t)
          (setq-local imenu-max-item-length nil)
          (setq-local imenu-space-replacement nil))
      (when (and (boundp 'imenu-create-index-function)
                 (eq imenu-create-index-function #'my/outline-imenu-create-index))
        (kill-local-variable 'imenu-create-index-function)
        (kill-local-variable 'imenu-auto-rescan)
        (kill-local-variable 'imenu-max-item-length)
        (kill-local-variable 'imenu-space-replacement)
        (kill-local-variable 'my/outline-imenu-heading-function))))

  (defun my/outline-imenu-reveal-heading ()
    "Reveal the outline heading at point after an imenu jump."
    (when (and (bound-and-true-p outline-indent-minor-mode)
               (outline-on-heading-p t))
      (outline-show-entry)
      (recenter)))

  (add-hook 'imenu-after-jump-hook #'my/outline-imenu-reveal-heading)
  (add-hook 'outline-indent-minor-mode-hook #'my/outline-imenu-setup)

  ;; `transient' is only needed for the menu; 27.2/28.x mirrors without
  ;; magit may not carry it.  Keep the plain fold/navigation bindings.
  (when (require 'transient nil t)
    (transient-define-prefix outline-indent-transient ()
      "Outline / outline-indent folding, navigation, and structure commands."
      :transient-non-suffix #'transient--do-stay
      [["Fold at point"
        ("TAB" "Toggle level"         outline-indent-toggle-level-at-point)
        ("o"   "Toggle recursive"     my/outline-toggle-recursive)
        ("h"   "Close fold"           outline-indent-close-fold)
        ("s"   "Show subtree"         outline-show-subtree)]
       ["Whole buffer"
        ("a"   "Open all folds"       outline-indent-open-folds)
        ("m"   "Close all folds"      outline-indent-close-folds)
        ("l"   "Hide to N levels"     my/outline-hide-sublevels-prompt)
        ("k"   "Isolate (hide other)" outline-hide-other)]
       ["Navigate"
        ("n"   "Next heading"         outline-next-visible-heading)
        ("p"   "Prev heading"         outline-previous-visible-heading)
        ("f"   "Fwd same level"       outline-indent-forward-same-level)
        ("b"   "Back same level"      outline-indent-backward-same-level)
        ("u"   "Up heading"           outline-up-heading)
        ("i"   "Jump to section"      my/outline-imenu)]
       ["Structure / Isolate"
        (">"   "Shift right"          outline-indent-shift-right)
        ("<"   "Shift left"           outline-indent-shift-left)
        ("v"   "Select block"         outline-indent-select)
        ("N"   "Narrow to block"      outline-indent-narrow)
        ("w"   "Widen"                widen)]
       ]))

  (with-eval-after-load 'outline-indent
    (when (fboundp 'outline-indent-transient)
      (define-key outline-indent-minor-mode-map (kbd "C-c o") #'outline-indent-transient))
    ;; Global fold/unfold across every outline-indent buffer (web-mode muscle memory).
    (define-key outline-indent-minor-mode-map (kbd "C-c C-f") #'outline-cycle)
    ;; TAB (C-i in GUI) toggles fold at point, same as C-c C-f.
    (define-key outline-indent-minor-mode-map (kbd "C-i") #'outline-cycle))
  )
