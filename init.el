;; -*- lexical-binding: t; -*-

;;
;; -> core-configuration
;;
(load-file "~/.emacs.d/Emacs-vanilla/init.el")
(load-file "~/.emacs.d/Emacs-DIYer/init.el")

;;
;; -> vanilla-personal-bridges
;;
;; Emacs-vanilla stays built-in-only.  These bindings and hooks connect
;; its keymaps to commands defined in Emacs-DIYer.  Keep in sync with the
;; personal-bridges block in offline-packages/init.el.in.
(define-key my-win-keymap (kbd "l") #'my/sync-ui-accent-color)
(define-key my-win-keymap (kbd "o") #'my/center-buffer-mode)
(define-key my-win-keymap (kbd "r") #'my/rainbow-mode)
(global-set-key (kbd "C-c f") #'my/find-file)
(global-set-key (kbd "C-c L") #'my/find-file-locate)
(global-set-key (kbd "C-c g") #'my/grep)
(define-key my-overrides-mode-map (kbd "M-/") #'my/quick-window-jump)
(define-key my-jump-keymap (kbd "y")
            (lambda () (interactive) (find-file "~/.emacs.d/Emacs-DIYer")))
;; M-l l opens ~/.emacs.d/notes at the end.  For another base notes file,
;; bind a lambda like this (or set `my/notes-file'):
;; (define-key my-jump-keymap (kbd "L")
;;   (lambda () (interactive) (my/open-notes "~/base-notes.org")))
(add-hook 'prog-mode-hook #'my/rainbow-mode)
(add-hook 'org-mode-hook #'my/rainbow-mode)
(add-hook 'conf-space-mode-hook #'my/rainbow-mode)

;;
;; -> eldoc — documentation in a regular right-hand window
;;
;; ElDoc displays in a normal window split to the right of the current
;; window; the echo area is not used for documentation.  A regular window
;; is used instead of a side window so ElDoc does not compete with
;; diff-minimap's right-hand sidebar.  The buffer opens automatically when
;; documentation is available and keeps updating as point moves.  `C-c h'
;; displays and focuses it.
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
  (let ((window (display-buffer (eldoc-doc-buffer))))
    (when window (select-window window))))

(setq eldoc-display-functions '(my/eldoc-display-in-right-buffer))
(global-set-key (kbd "C-c h") #'my/eldoc-show-doc-buffer)

;;
;; -> linux-specific
;;
;; Machine-specific Linux paths and desktop bindings; Emacs-vanilla keeps
;; only the generic keymaps.
(when (eq system-type 'gnu/linux)
  (define-key my-jump-keymap (kbd "a") (lambda () (interactive) (find-file "~/DCIM/content/emacs.org")))
  (define-key my-jump-keymap (kbd "c") (lambda () (interactive) (find-file "~/DCIM/content/aaa--calendar.org")))
  (define-key my-jump-keymap (kbd "f") (lambda () (interactive) (find-file "~/nas")))
  (define-key my-jump-keymap (kbd "m") (lambda () (interactive) (find-file "~/DCIM/Camera")))
  (define-key my-jump-keymap (kbd "j") (lambda () (interactive) (find-file "~/DCIM/content/aaa--todo.org")))
  (define-key my-jump-keymap (kbd "n") (lambda () (interactive) (find-file "~/DCIM/Screenshots")))
  (define-key my-jump-keymap (kbd "w") (lambda () (interactive) (find-file "~/DCIM/content/")))
  ;; Sway/Waybar stores its config as JSON with comments.
  (add-to-list 'auto-mode-alist '("waybar.*/config\\'" . js-json-mode)))

;;
;; -> neomacs-effects
;;
;; Neomacs-only visual options; absent from GNU Emacs, hence the guard.
(when (fboundp 'neomacs-effect-names)
  (require 'neomacs-effects)
  ;; No fading tail behind the moving cursor; 0.0 draws none (default 0.7).
  (setopt neomacs-cursor-motion-trail-size 0.0))

;;
;; -> package-archives
;;

(require 'package)

(when (eq system-type 'gnu/linux)
  (setq package-archives '(("melpa" . "https://melpa.org/packages/")
                           ("elpa" . "https://elpa.gnu.org/packages/")
                           ("nongnu" . "https://elpa.nongnu.org/nongnu/"))))

(setq url-queue-timeout 3)

(unless (package-installed-p 'use-package)
  (package-install 'use-package))
(setq use-package-verbose t)
(setq use-package-always-ensure t)
(require 'use-package)
(setq load-prefer-newer t)

;;
;; -> selected-window-accent-mode
;;

(use-package selected-window-accent-mode
  :load-path "~/source/repos/selected-window-accent-mode"
  :config (selected-window-accent-mode 1)
  :custom
  (selected-window-accent-fringe-minimum 10)
  (selected-window-accent-fringe-thickness 10)
  (selected-window-accent-mode-style 'default)
  (selected-window-accent-tab-accent t)
  (selected-window-accent-use-pywal t)
  (selected-window-accent-smart-borders nil))

(define-key my-overrides-mode-map (kbd "C-c w") selected-window-accent-map)

;;
;; -> org-agenda
;;
;; Machine-specific agenda files and diary path; Emacs-vanilla keeps
;; only the generic agenda defaults.
(setq org-agenda-files
      '("~/DCIM/content/aaa--calendar.org"
        "~/DCIM/content/aab--repeat.org"
        "~/DCIM/content/aab--meds.org"
        "~/DCIM/content/aaa--todo.org"
        "~/DCIM/content/aac--emacs-todo.org"))
(setq diary-file "~/DCIM/content/diary.org")

;;
;; -> org-wild-notifier
;;
;; Desktop reminders for timed agenda entries.  Alert goes through D-Bus,
;; which dunst handles under Sway; the default `message' style would only
;; flash the echo area.
(use-package alert
  :custom
  (alert-default-style 'notifications))

(use-package org-wild-notifier
  :after (org alert)
  :custom
  (org-wild-notifier-alert-time '(10 30))
  (org-wild-notifier-notification-title "Org Agenda")
  :config
  (org-wild-notifier-mode 1))

;;
;; -> org-capture
;;
(defun my-capture-top-level ()
  "Function to capture a new entry at the top level of the given file."
  (goto-char (point-min))
  (or (outline-next-heading)
      (goto-char (point-max)))
  (unless (bolp) (insert "\n")))

(setq org-capture-templates
      '(
        ("b" "Blog" plain
         (file+function
          "~/DCIM/content/blog.org"
          my-capture-top-level)
         "* TODO %^{title} :%(format-time-string \"%Y\"):
:PROPERTIES:
:EXPORT_FILE_NAME: %<%Y%m%d%H%M%S>-blog--%\\1
:EXPORT_HUGO_SECTION: blog
:EXPORT_HUGO_LASTMOD: <%<%Y-%m-%d %H:%M>>
:EXPORT_HUGO_CUSTOM_FRONT_MATTER+: :thumbnail /blog/%<%Y%m%d%H%M%S>-blog--%\\1.jpg
:END:
%?
" :prepend t :jump-to-captured t)

        ("e" "Emacs" plain
         (file+function
          "~/DCIM/content/emacs.org"
          my-capture-top-level)
         "* TODO %^{title} :emacs:%(format-time-string \"%Y\"):
:PROPERTIES:
:EXPORT_FILE_NAME: %<%Y%m%d%H%M%S>-emacs--%\\1
:EXPORT_HUGO_SECTION: emacs
:EXPORT_HUGO_LASTMOD: <%<%Y-%m-%d %H:%M>>
:EXPORT_HUGO_CUSTOM_FRONT_MATTER+: :thumbnail /emacs/%<%Y%m%d%H%M%S>-emacs--%\\1.jpg
:END:
%?
" :prepend t :jump-to-captured t)

        ("l" "Linux" plain
         (file+function
          "~/DCIM/content/linux.org"
          my-capture-top-level)
         "* TODO %^{title} :%(format-time-string \"%Y\"):
:PROPERTIES:
:EXPORT_FILE_NAME: %<%Y%m%d%H%M%S>-linux--%\\1
:EXPORT_HUGO_SECTION: linux
:EXPORT_HUGO_LASTMOD: <%<%Y-%m-%d %H:%M>>
:EXPORT_HUGO_CUSTOM_FRONT_MATTER+: :thumbnail /linux/%<%Y%m%d%H%M%S>-linux--%\\1.jpg
:END:
%?
" :prepend t :jump-to-captured t)

        ("a" "Art")

        ("av" "Art Videos" plain
         (file+function
          "~/DCIM/content/art.org"
          my-capture-top-level)
         "* TODO %^{title} :videos:painter:krita:artrage:%(format-time-string \"%Y\"):
:PROPERTIES:
:EXPORT_FILE_NAME: %<%Y%m%d%H%M%S>--%\\1-%\\2
:EXPORT_HUGO_SECTION: art--videos
:EXPORT_HUGO_LASTMOD: <%<%Y-%m-%d %H:%M>>
:EXPORT_HUGO_CUSTOM_FRONT_MATTER+: :thumbnail /art--videos/%<%Y%m%d%H%M%S>--%\\1-%\\2.jpg
:VIDEO:
:END:
#+begin_export md
{{< youtube %^{youtube} >}}
#+end_export
%?
" :prepend t :jump-to-captured t)

        ("aa" "Art" plain
         (file+function
          "~/DCIM/content/art.org"
          my-capture-top-level)
         "* TODO %^{title} :painter:krita:artrage:%(format-time-string \"%Y\"):
:PROPERTIES:
:EXPORT_FILE_NAME: %\\1
:EXPORT_HUGO_SECTION: art--all
:EXPORT_HUGO_LASTMOD: <%<%Y-%m-%d %H:%M>>
:EXPORT_HUGO_CUSTOM_FRONT_MATTER+: :thumbnail /art--all/%\\1.jpg
:VIDEO:
:END:
#+attr_org: :width 300px
#+attr_html: :width 100%
#+begin_export md
#+end_export
%?
" :prepend t :jump-to-captured t)

        ("m" "Medication pickup")
        ("mk" "kate" entry
         (file+headline "~/DCIM/content/aab--meds.org" "kate")
         "* %U %^{Medication(s)}\n%?"
         :prepend t :empty-lines 1 :jump-to-captured t)
        ("mj" "james" entry
         (file+headline "~/DCIM/content/aab--meds.org" "james")
         "* %U %^{Medication(s)}\n%?"
         :prepend t :empty-lines 1 :jump-to-captured t)))

;;
;; -> org-table-fit
;;
;; org 9.7 removed the org-table-map prefix keymap (C-c | is now a
;; direct binding), so these live on the free C-c t prefix.

(use-package org-table-fit
  :load-path "~/.emacs.d/offline-packages/local-packages/org-table-fit"
  :hook (org-mode . org-table-fit-overlay-mode)
  :bind (:map org-mode-map
              ("C-c t i" . org-table-fit-window)
              ("C-c t t" . org-table-fit-overlay-mode)
              ("C-c t u" . org-table-fit-unwrap)
              ("C-c t r" . org-table-fit-toggle-reveal-on-point))
  :config
  (setq org-table-fit-overlay-reveal-on-point nil))

;;
;; -> org-ibullets
;;
;; Display Org heading stars as UTF-8 bullets.  Installed from source with
;; the built-in `:vc' backend; `:commands' keeps it lazy until an Org buffer
;; is opened.  Disabling font-cache compaction keeps the composed bullets
;; fast (see the package README).

(use-package org-ibullets
  :vc (:url "https://github.com/jamescherti/org-ibullets.el"
            :rev :newest)
  :commands org-ibullets-mode
  :init
  (setq my/org-ibullets-configured t)
  :hook (org-mode . org-ibullets-mode))

(setq inhibit-compacting-font-caches t)

;;
;; -> org-slides
;;
;; Present an Org file directly from the buffer: each top-level heading is
;; one slide.  `C-c P' starts the presentation; `n'/`SPC'/right move
;; forward, `p'/`S-SPC'/left move back, and `q' quits.  The package handles
;; the text scale, inline images, read-only mode, and cursor hiding itself.
;; `C-c s' is the global spelling-menu prefix, so use capital `P' for slides.
;; The source is vendored in offline-packages/local-packages/org-slides, so
;; this needs no package archive; `:ensure nil' keeps startup offline-safe.
;; Experimental: set `org-slides-page-style' to `split' to narrow each page
;; to only that page's content and show "SLIDE.PAGE / TOTALS" in the mode line.
;; SPC/f reveals the next Org list item; S-SPC (or b/S-TAB/Backspace)
;; re-shadows the previous one.
;; The indicator is shown on every slide by default; set
;; `org-slides-page-indicator' to `split' for only multi-page slides, or
;; nil to disable it.  The title page is slide 0 and top-level headings are
;; numbered 1, 2, ...
;;

(use-package org-slides
  :ensure nil
  :load-path ("offline-packages/local-packages/org-slides"
              "local-packages/org-slides")
  :commands (org-slides-start org-slides-timed-macro-toggle)
  :bind (("C-c T" . org-slides-timed-macro-toggle)
         :map org-mode-map
         ("C-c P" . org-slides-start))
  :init
  ;; (setq my/org-slides-configured t)
  (with-eval-after-load 'org
    (define-key org-mode-map (kbd "C-c P") #'org-slides-start))
  :config
  (setq org-slides-page-style 'split)
  (setq org-slides-text-scale 3)
  (setq org-slides-hide-stars-in-headings nil)
  ;; (setq org-slides-hide-cursor-on-start nil)
  ;; Refit displayed tables after org-slides narrows to a slide.  The
  ;; text-scale refresh can run while the title page is current, and slide
  ;; navigation does not otherwise retrigger it, so wide tables can keep
  ;; their old layout until the window is resized.
  (add-hook 'org-slides-after-navigate-functions
            (lambda (&rest _)
              (when (and (bound-and-true-p org-table-fit-overlay-mode)
                         (fboundp 'org-table-fit-refresh-overlays))
                (org-table-fit-refresh-overlays)))))

;;
;; -> calfw
;;
;; Month calendar backed by the Org agenda files.  `C-c D' opens the
;; calendar; `M'/`W'/`D' switch between month, week, and day views, `SPC'
;; opens the Org agenda for the selected day, and `RET' visits the selected
;; item.  Set `calfw-org-overwrite-default-keybinding' to t for
;; Org-Agenda-style `v m'/`v w'/`v d' view keys.  `calfw-org' reads
;; `org-agenda-files', so no separate file list is needed.
(use-package calfw
  :ensure t
  :init
  ;; Hide calendar holidays such as "Birth of the Báb"; only Org events
  ;; should appear in the calendar.
  (setq calfw-display-calendar-holidays nil))

(use-package calfw-org
  :ensure t
  :after calfw
  :bind ("C-c D" . calfw-org-open-calendar)
  :config
  ;; Include plain timestamps as well as SCHEDULED/DEADLINE entries.
  (setq calfw-org-agenda-schedule-args '(:timestamp :scheduled :deadline)))

;;
;; -> use-package
;;
(use-package async
  :defer t)
(use-package i3wm-config-mode
  :defer t)
(use-package xkb-mode
  :ensure nil
  :load-path "~/source/repos/xkb-mode"
  :mode "\\.xkb\\'")
(use-package yaml-mode
  :mode ("\\.yml\\'" "\\.yaml\\'"))

;;
;; -> plantuml
;;
(use-package plantuml-mode
  :mode ("\\.puml\\'" "\\.plantuml\\'" "\\.iuml\\'")
  :custom
  (plantuml-jar-path "~/.emacs.d/plantuml.jar")
  (plantuml-default-exec-mode 'jar)
  (plantuml-output-type "png"))

(use-package ox-plantuml-gantt
  :load-path "~/.emacs.d/offline-packages/local-packages/ox-plantuml-gantt"
  :after org)

;;
;; -> keys-navigation
;;

;;
;; -> themes
;;
(use-package doom-themes)
(use-package ef-themes
  :defer t)
(use-package gruvbox-theme
  :defer t)
(use-package timu-caribbean-theme
  :defer t)

(use-package timu-spacegrey-theme
  :defer t
  :custom
  ;; (setq timu-spacegrey-flavour "light")
  (timu-spacegrey-scale-org-document-title 1.8)
  (timu-spacegrey-scale-org-document-info 1.4)
  (timu-spacegrey-scale-org-level-1 1.8)
  (timu-spacegrey-scale-org-level-2 1.4)
  (timu-spacegrey-scale-org-level-3 1.2))

(use-package timu-rouge-theme
  :defer t
  :custom
  ;; (setq timu-rouge-org-intense-colors t)
  (timu-rouge-mode-line-border t)
  (timu-rouge-scale-org-document-title 1.8)
  (timu-rouge-scale-org-document-info 1.4)
  (timu-rouge-scale-org-level-1 1.8)
  (timu-rouge-scale-org-level-2 1.4)
  (timu-rouge-scale-org-level-3 1.2))

;;
;; -> auto-mode-alist
;;
(add-to-list 'auto-mode-alist '("\\.yml\\'" . yaml-mode))
(add-to-list 'auto-mode-alist '("/sway/.*config.*/" . i3wm-config-mode))
(add-to-list 'auto-mode-alist '("/sway/config\\'" . i3wm-config-mode))
;; (cl-loop for ext in '("\\.gpr$" "\\.ada$" "\\.ads$" "\\.adb$")
;; do (add-to-list 'auto-mode-alist (cons ext 'ada-light-mode)))

;;
;; -> custom-settings
;;

;;
;; -> emacs-30.1
;;

(use-package csv-mode
  :mode "\\.csv\\'")
(use-package package-lint
  :commands (package-lint-current-buffer
             package-lint-batch-and-exit))

(use-package bank-buddy
  :load-path "~/source/repos/bank-buddy"
  :custom
  (bank-buddy-core-top-spending-categories 20)
  (bank-buddy-core-top-merchants 20)
  (bank-buddy-core-large-txn-threshold 1200)
  (bank-buddy-core-monthly-spending-bar-width 160)
  (bank-buddy-core-monthly-spending-max-bar-categories 20)
  (bank-buddy-core-cat-list-defines
   '(("katherine\\|james\\|kate" "prs") ("carpet" "hse") ("railw\\|railway\\|train" "trn") ("paypal" "pay") ("electric\\|energy\\|water" "utl") ("racing" "bet") ("pension" "pen") ("savings\\|saver" "sav") ("uber" "txi") ("magazine\\|news" "rdg") ("claude\\|reddit\\|mobile\\|backmarket\\|openai\\|web" "web") ("notemachine\\|withdrawal" "atm") ("finance" "fin") ("youtube\\|netflix" "str") ("card" "crd") ("top-up\\|phone" "phn") ("amaz\\|amz" "amz") ("pets\\|pet" "pet") ("dentist" "dnt") ("residential\\|rent\\|mortgage" "hse") ("lidl" "fod") ("co\\-op" "fod") ("deliveroo\\|just.*eat" "fod") ("PIPINGROCK" "shp") ("ebay\\|apple\\|itunes" "shp") ("law" "law") ("anyvan" "hmv") ("CHANNEL-4" "str") ("GOOGLE-\\*Google-Play" "web") ("NOW-" "str") ("SALISBURY-CAFE-LOCAL" "fod") ("SAVE-THE-PENNIES" "sav") ("SOUTHAMPTON-GENERAL" "fod") ("TO-Evie" "sav") ("WH-Smith-Princess-Anne" "fod") ("SP-WAXMELTSBYNIC" "shp") ("THORTFUL" "shp") ("SCOTTISH-WIDOWS" "pen") ("WM-MORRISONS" "fod") ("H3G-REFERENCE" "phn") ("DOMINO" "fod") ("Prime-Video" "str") ("PRIVILEGE" "utl") ("PCC-COLLECTION" "utl") ("MORRISON" "fod") ("BT-GROUP" "web") ("ANTHROPIC" "web") ("INSURE" "utl")  ("WWW\\.SSE" "utl") ("GAS" "utl") ("GOOGLE-Google-Play" "web") ("GILLETT-COPNOR-RD" "fod") ("TV-LICENCE" "utl") ("SAINSBURYS" "fod") ("OCADO" "fod") ("TESCO" "fod") ("Vinted" "shp") ("PUMPKIN-CAFE" "fod") ("SP-CHAMPO" "shp") ("THE-RANGE" "shp") ("UNIVERSITY-HOSPITA" "fod") ("VIRGIN-MEDIA" "utl") ("GOLDBOUTIQUE" "shp") ("Surveyors" "law") ("Surveyors" "hse") ("INTERFLORA" "shp") ("INSURANCE" "utl") ("LUCINDA-ELLERY" "shp") ("MARKS&SPENCER" "fod") ("SW-PLC-STAKEHOLDE" "pen") ("JUST-MOVE" "hse") ("B&M" "shp") ("PASSPORT-OFFICE" "hse") ("PHARMACY" "shp") ("ONLINE-REDIRECTIONS" "hse") ("SERENATA-FLOWERS" "shp") ("SNAPPER-DESIGN" "shp") ("LOVEFORSLEEP" "shp") ("TJ-WASTE" "hse") ("M-&-S" "fod") ("MARDIN" "fod") ("MOVEWITHUS" "hse") ("STARBUCKS" "fod") ("CD-2515" "shp") ("DEBIT-INTEREST-ARRANGED" "atm") ("ME-GROUP-INTERNATIONAL" "shp") ("COSTA" "fod") ("NYX" "shp") ("NATWEST-BANK-REFERENCE" "hse") ("Streamline" "shp") ("BETHANIE-YEONG" "hse") ("Roofoods" "fod") ("Wayfair" "shp") ("WHSmith" "shp") ("The-Hut" "shp") ("Sky-Betting" "bet") ("NextLtd" "shp") ("NEW-LOOK-RETAILERS" "shp") ("Marks-and-Spencer" "fod") ("DisneyPlus" "str") ("DAZN-LIMITED" "str") ("Astrid-&-Miyu" "shp") ("ASOS\\.COM-Ltd" "shp") ("Cartridge-Tech-Ltd" "shp") ("Dplay-Entertainment-Ltd" "str") ("DeviantArt" "web") ("Dunelm" "shp") ("Asda-Stores" "shp") ("Argos" "shp") ("IKEA-Limited" "shp") ("Lisa-Angel-Limited" "shp") ("Matalan-Retail-Ltd" "shp") ("Royal-Mail-Group-Limited" "utl") ("SCHOTT-PACKAGING" "hse") ("Samsung-Electronics" "shp") ("Boohoo\\.com" "shp") ("Bizzy-Balloons-LLP" "shp") ("BRANDS-IN-BLOOM-LTD" "shp") ("Highland-and-Honey" "shp") ("Homebaked-Limited" "shp") ("Little-Crafts-London-LTD" "shp") ("Lush-Retail-Ltd" "shp") ("Mamas-&-Papas" "shp") ("Mi-Baby" "shp") ("NEOM-Ltd" "shp") ("Oliver-Bonas-Limited" "shp") ("Pandora-Jewellery-UK-Ltd" "shp") ("Papier" "shp") ("Peggy's-Difference" "shp") ("PlanetArt-Ltd" "shp") ("Pretty-Pastels" "shp") ("Royal-Mail-Group-Ltd" "hse") ("SAINSBURY" "fod") ("Sofology" "shp") ("Sostrene-Grenes" "shp") ("Their-Nibs" "shp") ("melodymaison" "shp") ("AO-Retail-Ltd" "shp") ("Abbott-Lyon" "shp") ("Bellaboo" "shp") ("Devon-wick-Candle-Co\\.-Ltd" "shp") ("Hugo-&-Me-Ltd" "shp") ("Lick-Home-Ltd" "shp") ("Mabel-&-Fox" "shp") ("THE-KID-COLLECTIVE-LTD" "shp") ("TruffleShuffle-Retail-Ltd" "shp") ("UM-Fashion" "shp") ("littledaisydream" "shp") ("Coconut-Lane" "shp") ("Eleanor-Bowmer" "shp") ("Emma-Matratzen" "shp") ("SharkNinja" "shp") ("lookfantastic" "shp") ("cleverbridge" "web") ("Select-Specs" "shp") ("Green-Sheep-Group-Limited" "shp") ("FastSpring-Limited" "shp") ("Hair-Solutions" "har") ("URBN-UK-LIMITED" "shp") ("Semantical-Ltd" "shp") ("United-Arts" "shp") (".*" "o"))))

(with-eval-after-load 'bank-buddy
  (add-hook 'org-mode-hook #'bank-buddy-cat-maybe-enable))

;;
;; -> ollama-buddy
;;

(use-package ollama-buddy
  :load-path "~/source/repos/ollama-buddy"
  :bind
  ("C-c R" . ollama-buddy-role-transient-menu)
  ("C-c O" . ollama-buddy-transient-menu)
  :config
  ;; Opencode
  (setq ollama-buddy-default-model "n:deepseek-v4.1-flash")
  ;; (setq ollama-buddy-default-model "o:qwen2.5:3b")
  (require 'ollama-buddy-opencode)
  (setq ollama-buddy-opencode-api-key
        (auth-source-pick-first-password
         :host "opencode-go" :user "apikey"))

  (setq ollama-buddy-tools-enabled t)
  (setq ollama-buddy-tools-auto-execute t)
  ;; (setq ollama-buddy-airplane-mode t)
  ;; Opt-in offline reference tool; requires kiwix-serve on port 8080.
  ;; List the served ZIMs to search them together as reference_search.
  (setq ollama-buddy-kiwix-books
        '("wikipedia_en_all_nopic"
          "devdocs_en_git"
          "devdocs_en_python"
          "devdocs_en_javascript"
          "devdocs_en_cpp"
          "devdocs_en_rust"
          "developer.mozilla.org_en_all"
          "archlinux_en_all"
          "www.mankier.com_en_all"
          "softwareengineering.stackexchange.com_en_all"
          "unix.stackexchange.com_en_all"
          "devops.stackexchange.com_en_all"))
  (require 'ollama-buddy-kiwix)

  ;; Local model assignments for the default custom menu.
  ;; These are remembered and reapplied after switching roles.
  ;; Models were pulled with:
  (ollama-buddy-update-menu-entry 'refactor-code :model "o:qwen2.5-coder:3b")
  (ollama-buddy-update-menu-entry 'describe-code :model "o:qwen2.5-coder:3b")
  ;; (ollama-buddy-update-menu-entry 'git-commit :model "o:qwen2.5-coder:3b")
  (ollama-buddy-update-menu-entry 'git-commit :model "n:deepseek-v4.1-flash")
  (ollama-buddy-update-menu-entry 'proofread :model "o:qwen2.5:3b")
  (ollama-buddy-update-menu-entry 'dictionary-lookup :model "o:qwen2.5:3b")
  (ollama-buddy-update-menu-entry 'synonym :model "o:qwen2.5:3b")

  ;; ;; cloud / web-search keys
  ;; (setq ollama-buddy-cloud-api-key
  ;;       (auth-source-pick-first-password
  ;;        :host "ollama-buddy-cloud" :user "apikey"))
  (setq ollama-buddy-web-search-api-key
        (auth-source-pick-first-password
         :host "ollama-buddy-web-search" :user "apikey"))

  ;; GitHub Copilot — local PR #28 normalization test branch.
  ;; Authenticate once with `M-x ollama-buddy-copilot-login' (or the
  ;; Authentication menu), then choose a `p:' model (e.g. `p:gpt-4o')
  ;; from the Model menu.  Uncomment the next line to make Copilot the
  ;; startup default while testing.
  (require 'ollama-buddy-copilot)
  ;; (setq ollama-buddy-default-model "p:gpt-4o")

  ;; enable completion
  (require 'ollama-buddy-completion)
  (setq ollama-buddy-completion-model "n:deepseek-v4.1-flash"))

;;
;; -> other
;;
(tiny-diminish 'cursor-heatmap-mode)
;; (tiny-diminish 'simply-annotate-mode)
(tiny-diminish 'simple-autosuggest-mode)
(tiny-diminish 'org-indent-mode)

(use-package org-social
  :config
  (setq org-social-file "https://host.org-social.org/vfile?token=31841933dc6ee63665fdd874eb60088a21b1ef066939f2b73dea8b51d8ce268d&ts=1764570277&sig=c7a678e4123f8ae5608de3d527fb507029325bce560556cb6465732f481e6de6")
  (setq org-social-relay "https://relay.org-social.org/")
  (setq org-social-my-public-url "https://host.org-social.org/captainflasmr/social.org"))

(use-package dired-video-thumbnail
  :load-path "/home/jdyer/source/repos/dired-video-thumbnail"
  :bind (:map dired-mode-map
              ("v" . dired-video-thumbnail)  ; v for video thumbnails
              ("C-t v" . dired-video-thumbnail))
  :custom
  (dired-video-thumbnail-size 250)
  (dired-video-thumbnail-display-height 150)
  (dired-video-thumbnail-columns 8)
  (dired-video-thumbnail-timestamp "00:00:02")
  (dired-video-thumbnail-video-player "mpv")
  (dired-video-thumbnail-mark-border-width 5)
  :custom-face
  (dired-video-thumbnail-mark ((t (:foreground "orange")))))

;; (use-package web-mode
;;   :mode "\\.cshtml?\\'"
;;   :hook (html-mode . web-mode)
;;   :bind (:map web-mode-map ("M-;" . nil)))

;; (use-package dape
;;   :init
;;   ;; Set key prefix BEFORE loading dape
;;   (setq dape-key-prefix (kbd "C-c d"))
;;   :config
;;   ;; Define common configuration
;;   (defvar mimesis-netcoredbg-path "d:/source/emacs-30.1/bin/netcoredbg/netcoredbg.exe"
;;     "Path to netcoredbg executable.")
;;   (defvar mimesis-netcoredbg-log "d:/source/emacs-30.1/bin/netcoredbg/netcoredbg.log"
;;     "Path to netcoredbg log file.")
;;   (defvar mimesis-project-root "d:/source/MIMESIS-OVC"
;;     "Root directory of MIMESIS-OVC project.")
;;   (defvar mimesis-build-config "Debug"
;;     "Build configuration (Debug or Release).")
;;   (defvar mimesis-target-arch "x64"
;;     "Target architecture (x64, x86, or AnyCPU).")
;;   (defvar mimesis-vsdbg-path "C:/Users/vm.j.dyer/.vscode/extensions/ms-dotnettools.csharp-2.80.16-win32-x64/.debugger/x86_64/vsdbg.exe"
;;     "Path to vsdbg from VSCode installation.")

;;   ;; Helper function to create component configs
;;   (defun mimesis-dape-config (component-name dll-name &optional stop-at-entry)
;;     "Create a dape configuration for a component.
;; COMPONENT-NAME is the component directory name
;; DLL-NAME is the DLL filename without extension.
;; STOP-AT-ENTRY if non-nil, stops at program entry point."
;;     (let* ((component-dir (format "%s/%s" mimesis-project-root component-name))
;;            (bin-path (format "%s/bin/%s/%s/net9.0"
;;                              component-dir
;;                              mimesis-target-arch
;;                              mimesis-build-config))
;;            (dll-path (format "%s/%s.dll" bin-path dll-name))
;;            (config-name (intern (format "netcoredbg-launch-%s" 
;;                                         (downcase component-name)))))
;;       `(,config-name
;;         modes (csharp-mode csharp-ts-mode)
;;         command ,mimesis-netcoredbg-path
;;         command-args (,(format "--interpreter=vscode")
;;                       ,(format "--engineLogging=%s" mimesis-netcoredbg-log))
;;         normalize-path-separator 'windows
;;         :type "coreclr"
;;         :request "launch"
;;         :program ,dll-path
;;         :cwd ,component-dir
;;         :console "externalTerminal"
;;         :internalConsoleOptions "neverOpen"
;;         :suppressJITOptimizations t
;;         :requireExactSource nil
;;         :justMyCode t
;;         :stopAtEntry ,(if stop-at-entry t :json-false))))

;;   ;; Register all component configurations
;;   (dolist (config (list
;;                    (mimesis-dape-config "IGC" "MIMESIS.IGC" t)
;;                    (mimesis-dape-config "MSS" "MIMESIS.MSS" t)
;;                    (mimesis-dape-config "IGM" "MIMESIS.IGM" t)
;;                    (mimesis-dape-config "VDS" "VDS.MSS" t)
;;                    (mimesis-dape-config "DM" "DM.MSS" t)
;;                    (mimesis-dape-config "Demo" "Demo.MSS" t)
;;                    (mimesis-dape-config "Test_001" "Test" t)))
;;     (add-to-list 'dape-configs config))

;;   ;; Set buffer arrangement and other options
;;   (setq dape-buffer-window-arrangement 'gud)
;;   (setq dape-debug t)
;;   (setq dape-repl-echo-shell-output t))

(use-package dired-image-thumbnail
  :load-path "/home/jdyer/.emacs.d/offline-packages/local-packages/dired-image-thumbnail"
  :config
  (setq dired-image-thumbnail-auto-accept t)
  (setq dired-image-thumbnail-sort-by 'date)
  (setq dired-image-thumbnail-sort-order 'descending)
  :bind
  (:map dired-mode-map
        ("r" . dired-image-thumbnail)  ; r for render/reveal thumbnails
        ("C-t s" . dired-image-thumbnail-insert-image-subdirs)  ; s for smart subdirs
        ("C-t z" . dired-image-thumbnail-insert-subdir-recursive)  ; z for all (last letter)
        ("C-t k" . dired-image-thumbnail-kill-all-subdirs)))  ; k for kill

;;
;; -> doc-view-follow — page-aware follow mode for PDFs
;;
;; Built-in `follow-mode' only scrolls text; doc-view stores each window's
;; page in a per-window overlay, so follow-mode cannot keep pages paired.
;; Let doc-view-follow handle document buffers, including M-x follow-mode.
;;
(require 'seq)

(defvar doc-view-follow-mode)
(defvar doc-view-follow--sync-in-progress)

(declare-function doc-view-follow-get-page "doc-view-follow" (mode))
(declare-function doc-view-follow-get-page-count "doc-view-follow" (mode))
(declare-function doc-view-follow-set-page "doc-view-follow" (page mode))
(declare-function follow-all-followers "follow" (&optional win))

(defun my/doc-view-follow--sync-pages (&rest _)
  "Synchronize document pages, stopping at the last page.
This replaces `doc-view-follow-sync-pages' from doc-view-follow 0.3.2.
That function clamps each window's page independently, which repeats the
final page in every window at the end of a document.  Clamping the first
page in the chain instead keeps the final page in the last window and
makes forward navigation stop there."
  (when (and doc-view-follow-mode (not doc-view-follow--sync-in-progress))
    (let ((doc-view-follow--sync-in-progress t)
          (windows (follow-all-followers)))
      (when (> (length windows) 1)
        (let* ((selected (selected-window))
               (selected-page (doc-view-follow-get-page major-mode))
               (idx (or (seq-position windows selected) 0))
               (last (- (doc-view-follow-get-page-count major-mode)
                        (1- (length windows))))
               (page (max 1 (min (- selected-page idx) last))))
          (dolist (win windows)
            (unless (and (eq win selected) (= page selected-page))
              (with-selected-window win
                (doc-view-follow-set-page page major-mode)))
            (setq page (1+ page))))))))

(defun my/doc-view-follow-fix-enable ()
  "Make `doc-view-follow' stop at the final page.
Installs `my/doc-view-follow--sync-pages' as an override for
`doc-view-follow-sync-pages'.  Call after loading doc-view-follow; it is
safe to call more than once."
  (unless (advice-member-p #'my/doc-view-follow--sync-pages
                           'doc-view-follow-sync-pages)
    (advice-add 'doc-view-follow-sync-pages :override
                #'my/doc-view-follow--sync-pages)))

(use-package doc-view-follow
  :if (version<= "29.1" emacs-version)
  :config
  (setopt doc-view-follow-hijack t)
  (global-doc-view-follow-mode 1)
  ;; 0.3.2 repeats the final page in every window at the end of a document.
  (my/doc-view-follow-fix-enable))

;;
;; -> mu4e
;;
(add-to-list 'load-path "/usr/share/emacs/site-lisp/mu4e")
(when (locate-library "mu4e")
  ;; mu4e pulls in gnus/message and friends (~0.5s): load it on first
  ;; use via C-c m or M-x mu4e rather than at startup.
  (autoload 'mu4e "mu4e" "Start mu4e." t)
  (define-key my-overrides-mode-map (kbd "C-c m") #'mu4e)

  (with-eval-after-load 'mu4e
    (setq mu4e-maildir "~/Maildir"
          mu4e-attachment-dir "~/Downloads"
          mu4e-change-filenames-when-moving t
          mu4e-update-interval 120
          mu4e-get-mail-command "mbsync -a"
          mu4e-headers-auto-update t
          mu4e-view-show-images t
          mu4e-view-show-addresses t
          mu4e-split-view 'vertical
          mu4e-context-policy 'pick-first
          mu4e-compose-context-policy 'ask
          mu4e-search-results-limit 2000
          ;; Suppress "[mu4e] Retrieving mail...done" and
          ;; "[mu4e] Indexing completed; ..." minibuffer messages.
          ;; Progress is shown in the header-line instead (below).
          mu4e-hide-index-messages t
          message-send-mail-function 'smtpmail-send-it)

    ;; This format gives you "YYYY-MM-DD HH:MM" (e.g., 2026-05-21 08:53)
    (setq mu4e-headers-date-format "%Y-%m-%d %H:%M")

    (setq mu4e-headers-fields
          '((:date    . 17)    ; Date of the message
            ;; (:flags   .  6)    ; Message flags (U, R, F, etc.)
            (:from    . 22)    ; Sender name/email
            (:subject . nil))) ; Subject line (nil tells it to use all remaining space)


    (setq mu4e-contexts
          `(,(make-mu4e-context
              :name "james"
              :enter-func (lambda () (mu4e-message "Switch to james"))
              :leave-func (lambda () (mu4e-message "Leave james"))
              :match-func (lambda (msg)
                            (when msg
                              (string-prefix-p "/james" (mu4e-message-field msg :maildir))))
              :vars `((user-mail-address . "james@dyerdwelling.family")
                      (user-full-name . "james dyer")
                      (mu4e-sent-folder . "/james/Sent")
                      (mu4e-drafts-folder . "/james/Drafts")
                      (mu4e-trash-folder . "/james/Trash")
                      (mu4e-refile-folder . "/james/Archive")
                      (smtpmail-smtp-user . "james@dyerdwelling.family")
                      (smtpmail-smtp-server . "smtp.migadu.com")
                      (smtpmail-smtp-service . 587)
                      (smtpmail-stream-type . starttls)))
            ,(make-mu4e-context
              :name "jimbob"
              :enter-func (lambda () (mu4e-message "Switch to jimbob"))
              :leave-func (lambda () (mu4e-message "Leave jimbob"))
              :match-func (lambda (msg)
                            (when msg
                              (string-prefix-p "/jimbob" (mu4e-message-field msg :maildir))))
              :vars `((user-mail-address . "jimbob@dyerdwelling.family")
                      (user-full-name . "james dyer")
                      (mu4e-sent-folder . "/jimbob/Sent")
                      (mu4e-drafts-folder . "/jimbob/Drafts")
                      (mu4e-trash-folder . "/jimbob/Trash")
                      (mu4e-refile-folder . "/jimbob/Archive")
                      (smtpmail-smtp-user . "jimbob@dyerdwelling.family")
                      (smtpmail-smtp-server . "smtp.migadu.com")
                      (smtpmail-smtp-service . 587)
                      (smtpmail-stream-type . starttls)))
            ,(make-mu4e-context
              :name "captainflasmr"
              :enter-func (lambda () (mu4e-message "Switch to Gmail"))
              :leave-func (lambda () (mu4e-message "Leave Gmail"))
              :match-func (lambda (msg)
                            (when msg
                              (string-prefix-p "/captainflasmr" (mu4e-message-field msg :maildir))))
              :vars `((user-mail-address . "captainflasmr@gmail.com")
                      (user-full-name . "james dyer")
                      (mu4e-sent-folder . "/captainflasmr/[Gmail]/Sent Mail")
                      (mu4e-drafts-folder . "/captainflasmr/[Gmail]/Drafts")
                      (mu4e-trash-folder . "/captainflasmr/[Gmail]/Trash")
                      (mu4e-refile-folder . "/captainflasmr/[Gmail]/All Mail")
                      (smtpmail-smtp-user . "captainflasmr@gmail.com")
                      (smtpmail-smtp-server . "smtp.gmail.com")
                      (smtpmail-smtp-service . 587)
                      (smtpmail-stream-type . starttls)))))

    (setq mu4e-maildir-shortcuts
          '(("/jimbob/INBOX" . ?j)
            ("/james/INBOX" . ?m)
            ("/captainflasmr/INBOX" . ?g)))

    (defconst my/mu4e-inbox-query
      "(maildir:/jimbob/INBOX OR maildir:/james/INBOX OR maildir:/captainflasmr/INBOX)"
      "Query matching the INBOX of all three accounts.")

    ;; Label a message `ignored' (in mu4e headers: `l', then +ignored)
    ;; to hide it from the bookmarks below.  The "Ignored messages"
    ;; bookmark shows them again so they can be reviewed or unignored.
    (defconst my/mu4e-ignore-label "ignored"
      "Label marking messages to hide from the main bookmarks.")

    (defun my/mu4e-hide-ignored (query)
      "Return QUERY with messages labeled `my/mu4e-ignore-label' excluded."
      (concat "(" query ") AND NOT label:" my/mu4e-ignore-label))

    (setq mu4e-bookmarks
          `((:name "Unified Inbox"
                   :query ,(my/mu4e-hide-ignored my/mu4e-inbox-query)
                   :key ?b)
            (:name "Unified Archive"
                   :query "(maildir:/jimbob/Archive OR maildir:/james/Archive OR maildir:\"/captainflasmr/[Gmail]/All Mail\")"
                   :key ?a)
            (:name "Unified Sent"
                   :query "(maildir:/jimbob/Sent OR maildir:/james/Sent OR maildir:\"/captainflasmr/[Gmail]/Sent Mail\")"
                   :key ?s)
            (:name "Unified Trash"
                   :query "(maildir:/jimbob/Trash OR maildir:/james/Trash OR maildir:\"/captainflasmr/[Gmail]/Trash\")"
                   :key ?t)
            (:name "Unified Spam"
                   :query "(maildir:/jimbob/Junk OR maildir:/james/Junk OR maildir:\"/captainflasmr/[Gmail]/Spam\")"
                   :key ?p)
            (:name "Unread messages"
                   :query ,(my/mu4e-hide-ignored
                            "flag:unread AND NOT flag:trashed")
                   :key ?u)
            (:name "Today's messages"
                   :query ,(my/mu4e-hide-ignored "date:today..now")
                   :key ?d)
            (:name "Ignored messages"
                   :query ,(concat "label:" my/mu4e-ignore-label)
                   :key ?i)
            ;; High-volume, low-signal senders, for bulk cleanup.  In a
            ;; bookmark's results, `O f' sorts by sender.
            (:name "Vinted"
                   :query ,(my/mu4e-hide-ignored
                            (concat my/mu4e-inbox-query " AND from:vinted*"))
                   :key ?v)
            (:name "Google Play"
                   :query ,(my/mu4e-hide-ignored
                            (concat my/mu4e-inbox-query " AND from:googleplay*"))
                   :key ?g)
            (:name "PayPal"
                   :query ,(my/mu4e-hide-ignored
                            (concat my/mu4e-inbox-query " AND from:paypal*"))
                   :key ?y)
            (:name "Amazon"
                   :query ,(my/mu4e-hide-ignored
                            (concat my/mu4e-inbox-query
                                    " AND (from:amazon* OR subject:amazon*)"))
                   :key ?c)
            (:name "Noisy senders"
                   :query ,(my/mu4e-hide-ignored
                            (concat my/mu4e-inbox-query
                                    " AND (from:vinted* OR from:googleplay*"
                                    " OR from:paypal* OR from:amazon*)"))
                   :key ?N)))

    (setq shr-use-colors nil
          shr-use-fonts nil
          mm-text-html-renderer 'shr)

    (remove-hook 'mu4e-view-rendered-hook 'mu4e-resize-linked-headers-window)
    (add-hook 'mu4e-view-rendered-hook
              (defun my/mu4e-balance-views ()
		        (when (and (eq mu4e-split-view 'vertical)
                           (mu4e-current-buffer-type-p 'view))
                  (when-let* ((win (get-buffer-window (current-buffer) t)))
                    (let ((target (floor (/ (frame-width) 2))))
                      (window-resize win (- target (window-total-width win)) t nil t))))))

    (defvar my/mu4e--focus-window nil)

    (advice-add 'mu4e-headers-view-message :before
		        (defun my/mu4e-save-focus-window (&rest _)
                  (setq my/mu4e--focus-window (selected-window))))

    (advice-add 'mu4e-view :after
		        (defun my/mu4e-restore-focus-window (&rest _)
                  (when (window-live-p my/mu4e--focus-window)
                    (select-window my/mu4e--focus-window 'norecord)
                    (setq my/mu4e--focus-window nil))))

    (define-key mu4e-headers-mode-map (kbd "f") #'mu4e-headers-view-message)

    (advice-add 'mu4e-message :around
		        (defun my/mu4e-suppress-indexing (orig-fn &rest args)
                  "Suppress distracting indexing/retrieval progress messages from minibuffer."
                  (unless (and (stringp (car args))
                               (string-match-p
				                "\\`\\(?:Indexing\\|Retrieving mail\\)" (car args)))
                    (apply orig-fn args))))

    ;;
    ;; -> mu4e-update-indicator
    ;;
    ;; Show retrieval/indexing progress in the header-line of mu4e buffers.
    ;; mu4e's own progress messages are suppressed (see
    ;; `mu4e-hide-index-messages' above and `my/mu4e-suppress-indexing'),
    ;; so this is the main feedback
    ;; during mail updates: retrieve progress comes from mbsync's status
    ;; line, indexing progress from `mu4e-index-message' calls.
    (defvar my/mu4e--updating nil
      "Non-nil while mu4e is retrieving or indexing mail.")
    (defvar my/mu4e-update-timer nil
      "Timer for refreshing the mu4e update header-line.")
    (defvar my/mu4e--index-progress nil
      "Latest indexing progress, e.g. \"checked 2588 · updated 3\".")
    (defvar-local my/mu4e--saved-header-line-format nil
      "Value of `header-line-format' to restore after an update.")

    (defun my/mu4e--update-buffer-p ()
      "Return non-nil if the mu4e retrieval process is alive."
      (and (boundp 'mu4e--update-buffer)
           (buffer-live-p mu4e--update-buffer)
           (process-live-p (get-buffer-process mu4e--update-buffer))))

    (defun my/mu4e--buffer-is-mu4e-p ()
      "Return non-nil if current buffer is in a mu4e mode."
      (memq major-mode
            '(mu4e-main-mode mu4e-headers-mode
                             mu4e-view-mode mu4e-raw-view-mode)))

    (defun my/mu4e--indicator-p (value)
      "Return non-nil if VALUE is one of our update indicator strings."
      (and (stringp value)
           (get-text-property 0 'my/mu4e-indicator value)))

    (defun my/mu4e--format-mbsync-status (status)
      "Render an mbsync status line STATUS compactly; nil if unrecognized.
STATUS looks like this, with the counts changing as mail is moved:
\"C: 1/3  B: 11/12  F: +0/0 *0/0 #0/0 -0/0  N: +210/337 *0/0 #0/0 -0/0\"."
      (when (and status
                 (string-match
                  (concat "\\`C: \\([0-9]+\\)/\\([0-9]+\\)"
                          " +B: \\([0-9]+\\)/\\([0-9]+\\)"
                          ".* N: \\([+*#-]\\)\\([0-9]+\\)/\\([0-9]+\\)")
                  status))
        (let ((parts (list (format "%s/%s accounts"
                                   (match-string 1 status)
                                   (match-string 2 status)))))
          ;; Box count is 0/0 until the first mailbox of a channel is known.
          (unless (string= (match-string 4 status) "0")
            (setq parts (append parts (list (format "%s/%s mailboxes"
                                                    (match-string 3 status)
                                                    (match-string 4 status))))))
          ;; Only count transferred ("+") messages, when there are any.
          (when (and (string= (match-string 5 status) "+")
                     (not (string= (match-string 7 status) "0")))
            (setq parts (append parts (list (format "%s/%s new"
                                                    (match-string 6 status)
                                                    (match-string 7 status))))))
          (mapconcat #'identity parts " · "))))

    (defun my/mu4e--retrieval-progress ()
      "Describe the current mail retrieval progress.
Prefer the latest mbsync status line from `mu4e--update-buffer'; fall
back to its last non-empty line.  Return nil when nothing is known."
      (when (and (boundp 'mu4e--update-buffer)
                 (buffer-live-p mu4e--update-buffer))
        (with-current-buffer mu4e--update-buffer
          (let* ((tail (buffer-substring-no-properties
                        (max (point-min) (- (point-max) 2000))
                        (point-max)))
                 ;; Foreground updates rewrite the status line in place,
                 ;; background ones accumulate them separated by CRs.
                 (lines (split-string tail "[\r\n]+" t))
                 (status (car (last (seq-filter
                                     (lambda (line) (string-match-p "\\`C: " line))
                                     lines)))))
            (or (my/mu4e--format-mbsync-status status)
                (when-let* ((line (car (last (seq-filter
                                              (lambda (l)
                                                (not (string-empty-p (string-trim l))))
                                              lines)))))
                  (truncate-string-to-width
                   (replace-regexp-in-string
                    "%" "%%" ;; escape for use in `header-line-format'
                    (string-trim (replace-regexp-in-string "[ \t]+" " " line)))
                   60 nil nil "…")))))))

    (defun my/mu4e--record-index-progress (frm &rest args)
      "Record indexing progress from a `mu4e-index-message' FRM call.
Also starts showing the indicator for indexing started outside of a
mail retrieval (e.g. \\[mu4e-update-index])."
      (let ((msg (ignore-errors (apply #'format frm args))))
        (cond
         ((and (stringp msg)
               (string-match
                (concat "\\`Indexing\\.\\.\\. checked \\([0-9]+\\), "
                        "updated \\([0-9]+\\)")
                msg))
          (unless my/mu4e-update-timer
            (my/mu4e-update-header-start))
          (setq my/mu4e--index-progress
                (format "checked %s · updated %s"
                        (match-string 1 msg) (match-string 2 msg))))
         ((and (stringp msg)
               (string-match "\\`\\(?:Lazy indexing\\|Indexing\\) completed" msg))
          (setq my/mu4e--index-progress nil)))))

    (defun my/mu4e-update-header-refresh ()
      "Refresh the header-line in mu4e buffers to show update status.
Shows the current mail retrieval or indexing progress and restores
mu4e's own header-line content once the update is done."
      (let* ((retrieving (my/mu4e--update-buffer-p))
             (indicator
              (cond
               (retrieving
                (propertize (format " ⟳ mu4e retrieving: %s "
                                    (or (my/mu4e--retrieval-progress) "connecting…"))
                            'face 'mode-line-highlight
                            'my/mu4e-indicator t))
               (my/mu4e--updating
                (propertize (if my/mu4e--index-progress
                                (format " ⟳ mu4e indexing: %s " my/mu4e--index-progress)
                              " ⟳ mu4e updating… ")
                            'face 'mode-line-highlight
                            'my/mu4e-indicator t)))))
        (dolist (buf (buffer-list))
          (when (buffer-live-p buf)
            (with-current-buffer buf
              (when (my/mu4e--buffer-is-mu4e-p)
                (if indicator
                    (progn ;; remember mu4e's own header-line for restoration
                      (unless (my/mu4e--indicator-p header-line-format)
                        (setq-local my/mu4e--saved-header-line-format
                                    header-line-format))
                      (setq-local header-line-format indicator))
                  (when (my/mu4e--indicator-p header-line-format)
                    (setq-local header-line-format
                                my/mu4e--saved-header-line-format)))))))
        (force-mode-line-update t)
        (unless indicator
          (setq my/mu4e--updating nil
                my/mu4e--index-progress nil)
          (when my/mu4e-update-timer
            (cancel-timer my/mu4e-update-timer)
            (setq my/mu4e-update-timer nil)))))

    (defun my/mu4e-update-header-start ()
      "Start the mu4e update header-line timer."
      (setq my/mu4e--updating t
            my/mu4e--index-progress nil)
      (my/mu4e-update-header-refresh)
      (unless my/mu4e-update-timer
        (setq my/mu4e-update-timer
              (run-at-time 0.5 0.5 #'my/mu4e-update-header-refresh))))

    (defun my/mu4e-update-header-stop ()
      "Mark mu4e update as done and clear header-lines."
      (setq my/mu4e--updating nil)
      (my/mu4e-update-header-refresh))

    (advice-add 'mu4e-index-message :before #'my/mu4e--record-index-progress)
    (add-hook 'mu4e-update-pre-hook #'my/mu4e-update-header-start)
    (add-hook 'mu4e-index-updated-hook #'my/mu4e-update-header-stop)
    )) ;; end (with-eval-after-load 'mu4e) and (when (locate-library "mu4e"))

;;
;; -> magit
;;
(use-package magit
  :bind ("C-x g" . magit-status)
  :init
  ;; Repos for `magit-list-repositories' (each root, one level deep).
  ;; Set in :init so the variable exists even when that command loads
  ;; `magit-repos' without the full `magit' feature.
  (setq magit-repository-directories
        '(("~/.emacs.d" . 1)
          ("~/.emacs.d/offline-packages" . 1)
          ("~/.emacs.d/offline-packages/local-packages" . 1)
          ("~/source/repos" . 1)
          ("~/source" . 1)
          ("~/.config/sway" . 1)
          ("~/bin" . 1)))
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

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(package-selected-packages
   '(agent-shell async csv-mode dape diff-hl dired-sidebar
                 doom-themes dumb-jump ef-themes elpa-mirror
                 forge gruvbox-theme htmlize i3wm-config-mode
                 kotlin-mode magit opencode org-social ox-hugo package-lint
                 protobuf-mode timu-caribbean-theme timu-rouge-theme
                 timu-spacegrey-theme typescript-mode web-mode yaml-mode)))

;;
;; -> typescript-support
;;

;; web-mode is an HTML/template mode: it only fontifies JS/TS inside <script>
;; blocks, so a bare .ts/.tsx buffer stays unhighlighted.  typescript-mode is a
;; real TS mode and autoloads a "\\.tsx?\\'" mapping for both extensions.
(use-package typescript-mode
  :ensure t
  :mode (("\\.ts\\'"  . typescript-mode)
         ("\\.tsx\\'" . typescript-mode)))

(use-package agent-shell
  :ensure t
  :config
  ;; Make OpenCode the default agent
  (require 'agent-shell-opencode)
  (setq agent-shell-opencode-authentication
        (agent-shell-opencode-make-authentication :none t))
  (setq agent-shell-preferred-agent-config
        (agent-shell-opencode-make-agent-config))

  ;; Show usage info at end of each turn
  (setq agent-shell-show-usage-at-turn-end t)

  (setq agent-shell-prefer-session-resume t)
  (setq agent-shell-show-session-id t)
  (setq agent-shell-session-strategy 'prompt)

  :bind (:map agent-shell-mode-map
              ;; Match ollama-buddy: RET for newline, C-c RET to send
              ("RET"     . newline)
              ("C-c m" . agent-shell-set-session-model)
              ("C-c RET" . shell-maker-submit)
              ("C-c C-c" . shell-maker-submit)          ; ollama-buddy also uses C-c C-c
              ("C-c C-k" . agent-shell-interrupt)        ; same as ollama-buddy cancel
              ;; History navigation (same as ollama-buddy M-p/M-n)
              ("M-p"     . comint-previous-input)
              ("M-n"     . comint-next-input)))

;;
;; -> opencode.el
;;
;; Emacs frontend to OpenCode v2, installed from MELPA.  Requires Emacs
;; 31.1 and the markdown/markdown-inline tree-sitter grammars; install the
;; grammars with `M-x markdown-ts-mode-install-parsers` (Emacs prompts on
;; the first chat session).  The package starts a private `opencode serve'
;; process automatically and keeps sessions as ordinary comint buffers.
;;
;; Keys follow the package README's `M-g' prefix, except where those clash
;; with existing bindings here: `M-g i' stays `imenu', `M-g o' stays
;; `org-goto', and stock `M-g n'/`M-g p' stay next-error/previous-error.
;; The opencode equivalents live on `M-g j' (visit-last-idle), `M-g O'
;; (opencode), `M-g N' (new-session), and `M-g P' (select-project).
;; `M-g A' shows all sessions across projects in a session-control table,
;; `M-g a' selects one via completion
;; `M-g' is extended via a child keymap of `goto-map' so all existing
;; goto-map keys keep working.
;;
(defvar my-opencode-keymap (make-sparse-keymap)
  "Global keymap for opencode.el commands, attached to the `M-g' prefix.")
(set-keymap-parent my-opencode-keymap goto-map)
(define-key my-overrides-mode-map (kbd "M-g") my-opencode-keymap)

;; OpenCode sessions are comint buffers: let their built-in M-n/M-p input
;; history stepping win over the global M-n/M-p window navigation.
(add-to-list 'my/window-nav-passthrough-modes 'opencode-session-mode)

(defun my/opencode--fold-beginning ()
  "Move to the start of the foldable block containing point, if any.
Safe version of `opencode--fold-beginning' that avoids signaling
`args-out-of-range' when point is at `point-max'."
  (when-let* ((start (previous-single-property-change
                      (min (1+ (point)) (point-max)) 'opencode-fold))
              (start (if (get-text-property start 'opencode-fold)
                         start
                       (previous-single-property-change start 'opencode-fold)))
              ((>= (get-text-property start 'opencode-fold) (point))))
    (goto-char start)))

(defun my/opencode-select-session-all-projects ()
  "Select and open an OpenCode session from any project.
Queries the server's sessions endpoint without a project filter, so
sessions from all projects are offered for completion."
  (interactive)
  (require 'opencode)
  (opencode-autoconnect
   (lambda ()
     (opencode-api--fetch-all-pages
      "/api/session?archived=false&parentID=null&limit=200&order=desc"
      (lambda (sessions)
        (if (not sessions)
            (message "No sessions")
          (opencode-open-session
           (opencode--annotated-completion
            "Session (all projects): "
            (cl-loop for session in sessions
                     for updated = (opencode--time-ago session 'updated)
                     collect (list (opencode--session-title session)
                                   session
                                   (concat
                                    (abbreviate-file-name
                                     (opencode--session-project-root session))
                                    " · "
                                    (opencode--format-time-ago updated))
                                   updated))
            :state (when (require 'consult nil t)
                     (opencode--session-preview-state))
            :preview-key "C-SPC"))))
      (lambda (error-msg)
        (message "%s" error-msg))))))

(defvar-local my/opencode-session-control-all-projects nil
  "Non-nil in the session control buffer showing all projects.")

(defun my/opencode--session-project-label (session)
  "Return a project directory label for SESSION."
  (condition-case nil
      (abbreviate-file-name
       (directory-file-name (opencode--session-project-root session)))
    (error "?")))

(defun my/opencode-session-control-all-projects-redisplay ()
  "Fetch and display all OpenCode sessions across projects."
  (when my/opencode-session-control-all-projects
    (opencode-api--fetch-all-pages
     (format "/api/session?limit=200%s%s&order=desc"
             (if opencode-session-control-show-archived "" "&archived=false")
             (if opencode-session-control-verbose "" "&parentID=null"))
     (lambda (sessions)
       (opencode-api-sessions-active
        active
        (opencode--session-control-display
         (mapcar (lambda (session)
                   (if (assq (intern (alist-get 'id session)) active)
                       (cons '(active . t) session)
                     session))
                 sessions))))
     (lambda (error-msg)
       (message "OpenCode sessions: %s" error-msg)))))

(defun my/opencode-sessions-redisplay-all-projects (orig)
  "Use all-projects redisplay when in the all-projects session buffer."
  (if (bound-and-true-p my/opencode-session-control-all-projects)
      (my/opencode-session-control-all-projects-redisplay)
    (funcall orig)))

(defun my/opencode-session-control-all-projects ()
  "Show all OpenCode sessions across all projects in a table."
  (interactive)
  (require 'opencode)
  (opencode-autoconnect
   #'my/opencode--session-control-all-projects-open))

(define-key my-opencode-keymap (kbd "a")
            #'my/opencode-session-control-all-projects)
(define-key my-opencode-keymap (kbd "A")
            #'my/opencode-session-control-all-projects)
(define-key my-opencode-keymap (kbd "a")
            #'my/opencode-select-session-all-projects)

(use-package opencode
  :ensure t
  :bind
  (:map my-opencode-keymap
        ("f" . opencode-add-file-dwim)
        ("F" . opencode-consult-sessions)
        ("r" . opencode-add-region)
        ("d" . opencode-add-defun)
        ("b" . opencode-add-buffer-dwim)
        ("N" . opencode-new-session)
        ("O" . opencode)
        ("P" . opencode-select-project)
        ("w" . opencode-new-worktree)
        ("s" . opencode-select-session)
        ("S" . opencode-select-open-session)
        ("l" . opencode-visit-last-session)
        ("j" . opencode-visit-last-idle)
        ("I" . opencode-select-idle))
  :config
  ;; Quieter transcript than the package default: fold edit/patch diffs and
  ;; question answers, keeping failed shell output and errors expanded.
  ;; `C-c @' opens the folding transient; there `t' (`hs-toggle-hiding')
  ;; opens a folded block.
  (setq opencode-shown-outputs '(shell-non-zero error)
        opencode-show-input-markup nil)
  ;; Move `opencode-respond' off `C-c C-p' so the standard comint prompt
  ;; navigation keys (`C-c C-p'/`C-c C-n') are available in sessions.
  (define-key opencode-session-mode-map (kbd "C-c C-q") #'opencode-respond)
  (define-key opencode-session-mode-map (kbd "C-c C-p") #'comint-previous-prompt)
  (define-key opencode-session-mode-map (kbd "C-c C-n") #'comint-next-prompt)
  ;; Hideshow commands invoked from the prompt at the end of a session buffer
  ;; call `opencode--fold-beginning' at `point-max', which errors out.
  (unless (advice-member-p #'my/opencode--fold-beginning
                           'opencode--fold-beginning)
    (advice-add 'opencode--fold-beginning :override
                #'my/opencode--fold-beginning))
  ;; Keep the definition quoted so `push' is not expanded before
  ;; `opencode-connection' has registered its struct setf expander.
  (eval
   '(defun my/opencode--session-control-all-projects-open ()
      "Create or show the all-projects session control buffer."
      (let ((connection (opencode--conn)))
        (with-current-buffer
            (get-buffer-create
             (format "*OpenCode Sessions%s: all projects*"
                     (opencode--server-tag connection)))
          (unless (derived-mode-p 'opencode-session-control-mode)
            (opencode-session-control-mode)
            (push (current-buffer)
                  (opencode-connection-session-control-buffers connection)))
          (setq opencode-buffer-connection connection)
          (setq-local my/opencode-session-control-all-projects t)
          (setq-local opencode-session-control-project-id nil)
          (setq-local opencode-session-control-table-columns
                      '(:required (title project branch last-update)
                        :optional (created-at cost tokens cache)))
          (my/opencode-session-control-all-projects-redisplay)
          (opencode--switch-to-buffer (current-buffer)))))
   t)
  ;; Add a Project column for the all-projects session control table, and
  ;; redirect its redisplay (toggle archived/verbose, `r', event updates).
  (unless (assq 'project opencode--session-control-columns)
    (setq opencode--session-control-columns
          (cons (list 'project
                      '(:name "Project" :max-width "35%")
                      #'my/opencode--session-project-label)
                opencode--session-control-columns)))
  (unless (advice-member-p #'my/opencode-sessions-redisplay-all-projects
                           'opencode-sessions-redisplay)
    (advice-add 'opencode-sessions-redisplay :around
                #'my/opencode-sessions-redisplay-all-projects)))

(with-eval-after-load 'ert
  (define-key ert-results-mode-map (kbd "o") #'opencode-fix-ert))

;;
;; -> qvm
;;
(use-package qemu-manager
  :load-path "/home/jdyer/.emacs.d/offline-packages/local-packages/qemu-manager"
  :bind ("C-c q" . qemu-manager-list))

(defun my/eglot-ignore-file-watch-errors (orig server method id &rest params)
  "Ignore file-watch registration failures.
On VMware shared folders, NFS and very large trees Emacs may be unable
to set up the dynamic `workspace/didChangeWatchedFiles' registration.
Pyright treats the resulting LSP error as fatal and exits with code 1.
Catch the error, warn, and report success so the server keeps running."
  (if (eq method 'workspace/didChangeWatchedFiles)
      (condition-case err
          (apply orig server method id params)
        (error
         (eglot--warn "Ignoring file-watch registration failure: %s"
                      (error-message-string err))
         nil))
    (apply orig server method id params)))

(use-package eglot
  :ensure t
  :hook (nxml-mode . eglot-ensure)
  :config
  (advice-add 'eglot-register-capability :around
              #'my/eglot-ignore-file-watch-errors)
  (add-to-list 'eglot-server-programs
               `(java-mode . ("/home/jdyer/.emacs.d/bin/jdtls/bin/jdtls"
                              :initializationOptions
                              (:bundles ["/home/jdyer/.emacs.d/bin/jdtls/com.microsoft.java.debug.plugin-0.53.2.jar"]))))

  (add-to-list 'eglot-server-programs
               '(nxml-mode . ("java" "-jar"
                              "/home/jdyer/Downloads/org.eclipse.lemminx-uber.jar")))

  ;; No capabilities are disabled here: the list below is a commented
  ;; template.  The "Unsupported or ignored LSP capability" error comes
  ;; from the server, not this config — Ruff does not advertise
  ;; :definitionProvider, :referencesProvider or :renameProvider.
  (setq eglot-ignored-server-capabilities
        '(
          ;; :hoverProvider                    ; Documentation on hover
          ;; :completionProvider               ; Code completion
          ;; :signatureHelpProvider            ; Function signature help
          ;; :definitionProvider               ; Go to definition
          ;; :typeDefinitionProvider           ; Go to type definition
          ;; :implementationProvider           ; Go to implementation
          ;; :declarationProvider              ; Go to declaration
          ;; :referencesProvider               ; Find references
          ;; :documentHighlightProvider        ; Highlight symbols automatically
          ;; :documentSymbolProvider           ; List symbols in buffer
          ;; :workspaceSymbolProvider          ; List symbols in workspace
          ;; :codeActionProvider               ; Execute code actions
          ;; :codeLensProvider                 ; Code lens
          ;; :documentFormattingProvider       ; Format buffer
          ;; :documentRangeFormattingProvider  ; Format portion of buffer
          ;; :documentOnTypeFormattingProvider ; On-type formatting
          ;; :renameProvider                   ; Rename symbol
          ;; :documentLinkProvider             ; Highlight links in document
          ;; :colorProvider                    ; Decorate color references
          ;; :foldingRangeProvider             ; Fold regions of buffer
          ;; :executeCommandProvider           ; Execute custom commands
          ;; :inlayHintProvider                ; Inlay hints
          )))

;; Create .dir-locals.el for Eglot's Ada project file.
(defun my/eglot-dir-locals ()
  "Create .dir-locals.el file for eglot ada-mode using the selected DIRED path."
  (interactive)
  (add-dir-local-variable
   'ada-mode
   'eglot-workspace-configuration
   `((ada . (:projectFile ,(dired-get-filename))))))

;;
;; -> ada — old-ada-mode plus the Ada Language Server
;;
(let ((old-ada (seq-find
                #'file-directory-p
                (list (expand-file-name "local-packages/old-ada-mode"
                                        user-emacs-directory)
                      (expand-file-name
                       "offline-packages/local-packages/old-ada-mode"
                       user-emacs-directory)))))
  (when old-ada
    (add-to-list 'load-path old-ada)
    (use-package ada-mode
      :ensure nil
      :mode ("\\.gpr\\'" "\\.ada\\'" "\\.ads\\'" "\\.adb\\'"))))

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

(with-eval-after-load 'eglot
  (let ((als (expand-file-name
              "bin/ada_language_server/bin/ada_language_server"
              user-emacs-directory)))
    (when (file-executable-p als)
      (add-to-list 'eglot-server-programs
                   `((ada-mode ada-ts-mode) . (,als)))
      (add-hook 'ada-mode-hook #'my/ada-eglot-setup)
      (add-hook 'ada-mode-hook #'eglot-ensure))))

(setq-default eglot-workspace-configuration
              '((java . (:import (:gradle (:offline (:enabled t)
                                                    :checksums (:verify :json-false)
                                                    :arguments "--offline")
                                          :autobuild (:enabled :json-false))))))
(setq jsonrpc-default-request-timeout 120)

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

;; Make the bundled Node.js, Ruff and tree-sitter grammar visible to Emacs.
;; The offline toolkit installs them under ~/.emacs.d/bin/.
(let* ((bin (expand-file-name "bin" user-emacs-directory))
       (node-dir (expand-file-name "node" bin))
       (ruff-dir (expand-file-name "ruff" bin))
       (ts-dir (expand-file-name "tree-sitter" bin)))
  (dolist (dir (list node-dir ruff-dir))
    (when (file-directory-p dir)
      (add-to-list 'exec-path dir)
      (setenv "PATH" (concat dir path-separator (getenv "PATH")))))
  (when (require 'treesit nil t)
    (when (boundp 'treesit-extra-load-path)
      (dolist (dir (list (expand-file-name "tree-sitter" user-emacs-directory)
                         ts-dir))
        (when (file-directory-p dir)
          (add-to-list 'treesit-extra-load-path dir))))
    (when (and (fboundp 'python-ts-mode)
               (boundp 'major-mode-remap-alist)
               (fboundp 'treesit-language-available-p)
               (treesit-language-available-p 'python))
      (add-to-list 'major-mode-remap-alist '(python-mode . python-ts-mode)))))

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

(defun my/python-project-root ()
  "Return the current project root, or nil."
  (let ((project (project-current)))
    (when project (project-root project))))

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
          (funcall report-fn :error "Ruff is not installed")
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
                                 (funcall report-fn :interrupt))))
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
          (funcall report-fn :error "Could not start Ruff")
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
  (unless my/eldoc-explicitly-enabled
    (eldoc-mode -1))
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
             "Install the `eglot' package or upgrade to Emacs 29+.")))
   ((not (my/python-lsp-command))
    (my/python-lsp-warn
     (concat "Python LSP unavailable: no Pyright or Ruff executable "
             "was found.  Put node/pyright/ruff on PATH or configure "
             "`my/python-lsp-command' for this host.")))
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

(require 'transient)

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
    ("L" "Restart LSP"          my/python-restart-lsp)]])

(add-hook 'python-mode-hook #'my/python-setup)
(add-hook 'python-ts-mode-hook #'my/python-setup)

(with-eval-after-load 'python
  (when (and (string= python-shell-interpreter "python")
             (executable-find "python3"))
    (setq python-shell-interpreter "python3"))
  (define-key python-mode-map (kbd "C-c p") #'my/python-menu)
  (when (boundp 'python-ts-mode-map)
    (define-key python-ts-mode-map (kbd "C-c p") #'my/python-menu)))

(with-eval-after-load 'eglot
  (let ((server (my/python-lsp-command)))
    (when server
      (add-to-list 'eglot-server-programs
                   `((python-mode python-ts-mode) . ,server)))))

(use-package dumb-jump
  :ensure t
  :after xref
  :custom
  (dumb-jump-force-searcher 'rg)
  (dumb-jump-prefer-searcher 'rg)
  (dumb-jump-selector 'completing-read)
  :config
  ;; Prepend globally so dumb-jump beats the default etags backend.
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate 100))


;; Ada support for dumb-jump (not built-in).
;; Case-sensitive: works when the codebase is consistent about casing.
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

;; Configure Eglot to use the TypeScript server for web-mode buffers.
;; We add this to eglot-server-programs so Eglot knows what command to run.
;; (with-eval-after-load 'eglot
;;   (add-to-list 'eglot-server-programs
;;                '(web-mode . ("typescript-language-server" "--stdio")))
;;   (add-to-list 'eglot-server-programs
;;                `(java-mode . ("/home/jdyer/.emacs.d/bin/jdtls/bin/jdtls"))))

(defun dape--jdtls-start-debug-session (config)
  "Resolve classpath via JDTLS, start a debug session, and configure dape."
  (let ((server (eglot-current-server)))
    (unless server
      (user-error "Eglot is not active, run M-x eglot first"))
    (let* ((main-class (plist-get config :mainClass))
           (project-name (plist-get config :projectName))
           ;; Ask JDTLS to resolve classpath for the main class
           (classpath-result (eglot-execute-command
                              server "vscode.java.resolveClasspath"
                              (vector main-class project-name)))
           ;; Keep as vectors so they serialize to JSON arrays (not null)
           (module-paths (aref classpath-result 0))
           (class-paths (aref classpath-result 1))
           ;; Start the debug adapter session inside JDTLS
           (port (eglot-execute-command
                  server "vscode.java.startDebugSession" nil)))
      (setq config (plist-put config 'port port))
      (setq config (plist-put config 'host "localhost"))
      (setq config (plist-put config :modulePaths module-paths))
      (setq config (plist-put config :classPaths class-paths))
      config)))

(use-package dape
  :ensure t
  :bind
  (("<f5>"    . dape)                       ; Start/continue debugging
   ("<S-f5>"  . dape-kill)                  ; Stop debugging
   ("<f9>"    . dape-breakpoint-toggle)     ; Toggle breakpoint
   ("<f10>"   . dape-next)                  ; Step over
   ("<f11>"   . dape-step-in)              ; Step into
   ("<S-f11>" . dape-step-out)             ; Step out
   ("<C-f5>"  . dape-restart))            ; Restart session
  :config
  ;; Java VM startup can be slow; increase from the default 10 seconds
  (setq dape-request-timeout 30)

  ;; FedProClient: HLA 4 Chat sample
  (add-to-list 'dape-configs
               '(fedpro-sample
                 modes (java-mode java-ts-mode)
                 fn dape--jdtls-start-debug-session
                 :type "java"
                 :request "launch"
                 :mainClass "se.pitch.oss.chat1516_4.Chat"
                 :projectName "sample"
                 :cwd "/home/jdyer/source/FedProClient-main/java"
                 :console "internalConsole"
                 :stopAtEntry t))

  ;; FedProClient: HLA Evolved Chat sample
  (add-to-list 'dape-configs
               '(fedpro-sample-evolved
                 modes (java-mode java-ts-mode)
                 fn dape--jdtls-start-debug-session
                 :type "java"
                 :request "launch"
                 :mainClass "se.pitch.oss.chat1516e.Chat"
                 :projectName "sample_evolved"
                 :cwd "/home/jdyer/source/FedProClient-main/java"
                 :console "internalConsole"
                 :stopAtEntry t))

  ;; FedProClient: CUIS Server
  (add-to-list 'dape-configs
               '(fedpro-cuis-server
                 modes (java-mode java-ts-mode)
                 fn dape--jdtls-start-debug-session
                 :type "java"
                 :request "launch"
                 :mainClass "se.pitch.oss.fedpro.cuis.server.CuisMain"
                 :projectName "cuis-server"
                 :cwd "/home/jdyer/source/FedProClient-main/java"
                 :console "internalConsole"
                 :stopAtEntry t))

  ;; FedProClient: CUIS Demo/Test
  (add-to-list 'dape-configs
               '(fedpro-cuis-demo
                 modes (java-mode java-ts-mode)
                 fn dape--jdtls-start-debug-session
                 :type "java"
                 :request "launch"
                 :mainClass "se.pitch.oss.fedpro.cuis.test.demo.CuisDemo"
                 :projectName "cuis-test"
                 :cwd "/home/jdyer/source/FedProClient-main/java"
                 :console "internalConsole"
                 :stopAtEntry t))

  ;; FedProClient: Attach to Gradle --debug-jvm (port 5005)
  (add-to-list 'dape-configs
               '(fedpro-attach
                 modes (java-mode java-ts-mode)
                 host "localhost"
                 port 5005
                 :type "java"
                 :request "attach"
                 :hostName "localhost"
                 :port 5005)))

(use-package protobuf-mode
  :mode "\\.proto\\'")

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(protobuf-mode . ("buf" "lsp" "serve"))))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(kotlin-mode . ("kotlin-language-server"))))

(use-package kotlin-mode
  :mode "\\.kts\\'")

(use-package powershell
  :mode (("\\.ps1\\'"  . powershell-mode)
         ("\\.psm1\\'" . powershell-mode)
         ("\\.psd1\\'" . powershell-mode)))

(load (expand-file-name "obp-config" user-emacs-directory))

(dolist (entry org-bootstrap-publish-sites)
  (let ((name (car entry)))
    (defalias (intern (format "my/obp-serve-%s" name))
      (lambda ()
        (interactive)
        (org-bootstrap-publish-serve-site name))
      (format "Stop any running obp server, switch to the `%s' site, then serve it."
              name))
    (defalias (intern (format "my/obp-preview-%s" name))
      (lambda ()
        (interactive)
        (org-bootstrap-publish-serve-site-preview name))
      (format "Stop any running obp server, switch to the `%s' site, then preview-serve it."
              name))))

(unless noninteractive
  (require 'transient)

  (defun my/obp-clear-cache ()
    "Delete the local build cache for the current site."
    (interactive)
    (when-let ((dir (and org-bootstrap-publish-cache-dir
                         (expand-file-name
                          (secure-hash 'sha1
                                       (expand-file-name org-bootstrap-publish-output-dir))
                          org-bootstrap-publish-cache-dir))))
      (delete-directory dir t)
      (message "org-bootstrap-publish: cache cleared (%s)" dir)))

  (transient-define-prefix my/obp-menu ()
    "org-bootstrap-publish — site selector, serve, deploy."
    [[:description (lambda () (format "Active site: %s"
                                      (or org-bootstrap-publish-cloudflare-project
                                          org-bootstrap-publish-site-title
                                          "none")))
                   ("d" "dyerdwelling" my/obp-serve-dyerdwelling)
                   ("a" "art"          my/obp-serve-art)
                   ("k" "katieboo85"   my/obp-serve-katieboo85)
                   ("e" "emacs"        my/obp-serve-emacs)
                   ("S" "stop server"  org-bootstrap-publish-stop)]
     [:description "Preview"
                   ("M-d" "dyerdwelling" my/obp-preview-dyerdwelling)
                   ("M-a" "art"          my/obp-preview-art)
                   ("M-k" "katieboo85"   my/obp-preview-katieboo85)
                   ("M-e" "emacs"        my/obp-preview-emacs)]
     [:description "Deploy"
                   ("P" "publish"      org-bootstrap-publish-publish)
                   ("A" "publish all"  org-bootstrap-publish-publish-all)
                   ("X" "abort"        org-bootstrap-publish-publish-abort)
                   ("m" "menu"         org-bootstrap-publish-menu)]
     [:description "Cache"
                   ("C" "clear build cache" my/obp-clear-cache)]
     [:description "Cloudflare"
                   ("c" "clean site…"  org-bootstrap-publish-clean-site)
                   ("f" "flush cache…" org-bootstrap-publish-flush-site)]])

  (define-key my-overrides-mode-map (kbd "C-c W") #'my/obp-menu))

(org-bootstrap-publish-use-site 'emacs)

;; -> obp-site-profiles-end

(use-package htmlize
  :demand t)

(use-package transmute
  :load-path "~/.emacs.d/offline-packages/local-packages/transmute"
  ;; Load eagerly: otherwise the first C-c I has to interpret the whole
  ;; 3k-line package before the menu appears.  Startup cost is ~0.1s.
  :demand t
  :bind (:map my-overrides-mode-map
              ("C-c I" . transmute-menu))
  :config
  (with-eval-after-load 'image-dired
    (transmute-setup-thumbnail-keys)))

;;
;; -> diff-hl + diff-minimap — VC diff indicators and minimap
;;
;; diff-hl supplies the fringe indicators and the VC backends (Git, SVN,
;; Mercurial, Bazaar); diff-minimap draws the sidebar from its overlays.
;; Toggle with `C-z m' (see `my-win-keymap' below), not `C-x v m':
;; that is stock `vc-merge' and prompts for a branch merge in VC buffers.
;; `F7'/`Shift-F7' and `M-n'/`M-p' (also `M-F5'/`M-S-F5') step between
;; hunks from diff-minimap; diff-hl keeps its own C-x v hunk navigation.
;; Inline previews are off by default; `C-c e' toggles an inline hunk in
;; Git buffers or shows diff-hl's hunk popup in SVN/other VC buffers.
;; `C-c E' toggles all inline hunks (Git only).  `C-c r' reverts the hunk
;; at point in place (Git only); `C-x u' undoes it.  The sidebar only
;; appears for files with local changes.
;;
(use-package diff-hl
  :ensure t
  :config
  (global-diff-hl-mode 1)
  (diff-hl-flydiff-mode 1)
  (unless (display-graphic-p)
    (diff-hl-margin-mode 1)))

(use-package diff-minimap
  :load-path "~/.emacs.d/offline-packages/local-packages/diff-minimap"
  :commands (diff-minimap-toggle diff-minimap-mode diff-minimap-turn-on)
  :init
  ;; Start the minimap automatically in programming and Org buffers.
  (add-hook 'prog-mode-hook #'diff-minimap-turn-on)
  (add-hook 'org-mode-hook #'diff-minimap-turn-on)
  ;; Use diff-hl for every VC backend it supports (Git, SVN, Mercurial,
  ;; Bazaar); set this to 'vc to use the standalone git backend instead.
  (setq diff-minimap-diff-backend 'diff-hl)
  ;; diff-hl already draws fringe indicators; avoid drawing a second set.
  (setq diff-minimap-fringe-indicators nil)
  ;; Match the minimap rows to diff-hl's fringe colours.
  (setq diff-minimap-diff-hl-colours t)
  ;; Thin sidebar.
  (setq diff-minimap-width 2)
  ;; Let the minimap keep M-n/M-p for hunk navigation in file buffers.
  (add-to-list 'my/window-nav-passthrough-minor-modes 'diff-minimap-mode)
  ;; (add-hook 'ediff-startup-hook #'diff-minimap-ediff-setup)
  ;;
  ;; Optional appearance settings:
  ;; (setq diff-minimap-stipple-pattern 'dots-sparse)
  ;; (setq diff-minimap-font-scale 0.2)
  )


;;
;; -> project-overview — central table of git projects with status + actions
;;
;; `project-overview' (bound to M-l p) opens a tabulated-list dashboard with
;; one row per auto-discovered git project, showing the latest CHANGELOG.org
;; version/date, open/total BUGS.org count, and git branch/dirty/ahead-behind.
;; Single keys act on the project under point — see `project-overview-mode-map'.
;; `project-overview-bugs-agenda-all' (A in the dashboard) collects every
;; project's BUGS.org into one TODO agenda, replacing the old `my/bugs'.
;;

(use-package project-overview
  :ensure nil
  :load-path "~/.emacs.d/offline-packages/local-packages/project-overview"
  :commands (project-overview)
  :init
  (define-key my-jump-keymap (kbd "p") #'project-overview)
  ;; Show the dashboard instead of the splash screen at startup.
  ;; (setq initial-buffer-choice
  ;;       (lambda ()
  ;;         (project-overview)
  ;;         (get-buffer project-overview-buffer-name)))
  :config
  ;; Roots scanned for git projects (and their BUGS.org / CHANGELOG.org).
  (setq project-overview-search-roots
        (list (expand-file-name "~/.emacs.d")
              (expand-file-name "~/.emacs.d/Emacs-DIYer")
              (expand-file-name "~/.emacs.d/Emacs-vanilla")
              (expand-file-name "~/.emacs.d/offline-packages")
              (expand-file-name "~/.emacs.d/offline-packages/local-packages")
              (expand-file-name "~/source/repos")
              ;; The dotfiles repo itself (hidden, so it is not found by
              ;; scanning a parent one level deep).
              (expand-file-name "~/.config")
              (expand-file-name "~/.config/sway")
              (expand-file-name "~/source")
              (expand-file-name "~/bin")))
  ;; Hide kernel trees and FedProClient-main_* checkouts.
  (setq project-overview-exclude-regexp "\\`\\(?:linux-\\|FedProClient-main_\\)")
  ;; My GitHub user (summarised in the header line, used by the "owned" filter).
  (setq project-overview-github-user "captainflasmr")
  ;; Open remotes in Firefox regardless of the system default browser.
  (setq project-overview-browse-url-function #'browse-url-firefox))

(use-package markdown-mode
  :mode ("\\.md\\'" "\\.markdown\\'"))

;; emeld-sidebar: a project file-tree sidebar that follows and highlights the
;; active file (current-line overlay + follow are built in).  `C-x m' toggles
;; it open/closed, rooted at the current file's project.
;;
;; `C-c z' is the emeld compare namespace: d diff-dwim, j reopen a recent
;; comparison; a marks the current dired directory as comparison side A,
;; c compares it with the directory being browsed.
(use-package emeld
  :load-path "/home/jdyer/source/repos/emeld"
  :commands (emeld-diff-dwim emeld-recent)
  :bind (("C-x m"   . emeld-sidebar)
         ("C-c z d" . emeld-diff-dwim)
         ("C-c z l" . emeld-recent)
         ("C-c z a" . emeld-mark-dir-a)
         ("C-c z c" . emeld-compare-marked-dirs))
  ;; M-n / M-p keep emeld's own change navigation (next/previous changed
  ;; file) and M-N / M-P step through its hunks: `emeld-mode' is in
  ;; `my/window-nav-passthrough-modes', so the global window bindings
  ;; stand aside there.
  :config
  ;; (setq emeld-benchmark t)
  ;; (setq emeld-dir-prefix "📁 ")
  )

;; 1. Classic solid triangles — medium (U+25BA / U+25BC)
;; (setq emeld-fold-collapsed-indicator "► "
;; emeld-fold-expanded-indicator  "▼ ")

;; 2. "Media" triangles — noticeably larger/bolder (U+23F5 / U+23F7)
;; (setq emeld-fold-collapsed-indicator "⏵ "
;; emeld-fold-expanded-indicator  "⏷ ")

;; 3. Centred medium triangles (U+2BC8 / U+2BC6)
;; (setq emeld-fold-collapsed-indicator "⯈ "
;; emeld-fold-expanded-indicator  "⯆ ")

;; $ emacs --batch --eval '(progn (find-file "/home/jdyer/source/repos/emeld/emeld.el") (goto-char (point-min)) (condition-case nil (while (not (eobp)) (forward-sexp)) (error (message "Unbalanced at pos %d, line %d, col %d" (point) (line-number-at-pos) (current-column)))))' 2>&1
;; Unbalanced at pos 31818, line 693, col 62

;; Allow a project .dir-locals.el to set Org duration units.
(put 'org-duration-units 'safe-local-variable
     (lambda (value)
       (and (listp value)
            (integerp (cdr (assoc "d" value)))
            (integerp (cdr (assoc "w" value))))))
;; `org-duration-units' ships with a setter that only updates the global
;; default.  Teach it to support buffer-local values so dir-locals and
;; `setopt-local' do not warn, while preserving the global behaviour.
(require 'org-duration)
(put 'org-duration-units 'custom-set
     (lambda (variable value &optional buffer-local)
       (if buffer-local
           (set (make-local-variable variable) value)
         (set-default-toplevel-value variable value))
       (when (featurep 'org-duration)
         (org-duration-set-regexps))))

(use-package simply-kanban
  :load-path "~/.emacs.d/offline-packages/local-packages/simply-kanban"
  :commands (simply-kanban-show-card)
  :bind
  ("C-c K" . simply-kanban)
  ("C-c A" . simply-kanban-agenda))

(autoload 'org-dblock-write:simply-kanban-sprint-summary "simply-kanban"
  "Write a Simply Kanban sprint summary table." nil)

(define-key org-mode-map (kbd "C-c ;") #'simply-kanban-show-card)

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
(defvar-local my/outline-imenu-heading-function nil
  "Function used to label outline headings in the imenu index.
Called with point on a heading; return a string, or nil to omit
the heading.  When nil, use the trimmed heading line.")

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

(defcustom my/outline-imenu-preview-delay 0.1
  "Idle seconds before previewing the highlighted outline section.
Set to 0 to preview on every minibuffer command."
  :type 'number
  :group 'imenu)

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

(require 'transient)

(defun my/hs-hide-level-prompt ()
  "Prompt for a level count and hide hideshow blocks below it."
  (interactive)
  (hs-hide-level (read-number "Hide levels below: " 1)))

(defun my/outline-indent-transient-outline-p ()
  "Return non-nil when outline-indent commands apply in this buffer."
  (bound-and-true-p outline-indent-minor-mode))

(defun my/outline-indent-transient-hideshow-p ()
  "Return non-nil when hideshow commands apply in this buffer."
  (bound-and-true-p hs-minor-mode))

(transient-define-prefix outline-indent-transient ()
  "Outline / outline-indent and hideshow folding and navigation commands."
  :transient-non-suffix #'transient--do-stay
  [["Fold at point"
    :if my/outline-indent-transient-outline-p
    ("TAB" "Toggle level"         outline-indent-toggle-level-at-point)
    ("o"   "Toggle recursive"     my/outline-toggle-recursive)
    ("h"   "Close fold"           outline-indent-close-fold)
    ("s"   "Show subtree"         outline-show-subtree)]
   ["Whole buffer"
    :if my/outline-indent-transient-outline-p
    ("a"   "Open all folds"       outline-indent-open-folds)
    ("m"   "Close all folds"      outline-indent-close-folds)
    ("l"   "Hide to N levels"     my/outline-hide-sublevels-prompt)
    ("k"   "Isolate (hide other)" outline-hide-other)]
   ["Navigate"
    :if my/outline-indent-transient-outline-p
    ("n"   "Next heading"         outline-next-visible-heading)
    ("p"   "Prev heading"         outline-previous-visible-heading)
    ("f"   "Fwd same level"       outline-indent-forward-same-level)
    ("b"   "Back same level"      outline-indent-backward-same-level)
    ("u"   "Up heading"           outline-up-heading)
    ("i"   "Jump to section"      my/outline-imenu)]
   ["Structure / Isolate"
    :if my/outline-indent-transient-outline-p
    (">"   "Shift right"          outline-indent-shift-right)
    ("<"   "Shift left"           outline-indent-shift-left)
    ("v"   "Select block"         outline-indent-select)
    ("N"   "Narrow to block"      outline-indent-narrow)
    ("w"   "Widen"                widen)]
   ["Hideshow"
    :if my/outline-indent-transient-hideshow-p
    ("t"   "Toggle block"         hs-toggle-hiding)
    ("c"   "Cycle block"          hs-cycle)
    ("H"   "Hide block"           hs-hide-block)
    ("S"   "Show block"           hs-show-block)
    ("T"   "Toggle all blocks"    hs-toggle-all)
    ("A"   "Show all blocks"      hs-show-all)
    ("M"   "Hide all blocks"      hs-hide-all)
    ("L"   "Hide levels below..." my/hs-hide-level-prompt)
    ("I"   "Hide initial comment" hs-hide-initial-comment-block)]])

(define-key my-overrides-mode-map (kbd "C-c @") #'outline-indent-transient)

(with-eval-after-load 'outline-indent
  (define-key outline-indent-minor-mode-map (kbd "C-c o") #'outline-indent-transient)
  (define-key outline-indent-minor-mode-map (kbd "C-c @") #'outline-indent-transient)
  ;; Global fold/unfold across every outline-indent buffer (web-mode muscle memory).
  ;; TAB keeps its standard indentation command in those buffers; folding is
  ;; available here and on `C-c o'.
  (define-key outline-indent-minor-mode-map (kbd "C-c C-f") #'outline-cycle))

;; Use the unified folding transient in hideshow buffers (e.g. opencode
;; sessions), in place of hideshow's `C-c @' prefix map.
(with-eval-after-load 'hideshow
  (define-key hs-minor-mode-map (kbd "C-c @") #'outline-indent-transient))

(defun my/elisp-outline-level ()
  "Outline level of the heading at point.
Section headers (\";; -> ...\" and \";;; ...\") are level 1,
definitions and top-level forms are level 2."
  (if (looking-at "^(def\\|^(cl-def\\|^(use-package\\|^(with-eval-after-load")
      2
    1))

(defun my/elisp-outline-fold-setup ()
  "Make section headers and top-level forms foldable in elisp buffers.
`outline-indent' derives heading levels from indentation alone, so in a
flat elisp file every non-blank line is a level-1 heading: the subtree
of a comment header ends at the very next line and has nothing to hide.
Fall back to regexp-driven headings instead: \";; -> ...\" and \";;;\"
comment headers fold their section, definitions fold to the next one."
  (setq-local outline-regexp
              "^;;;\\|^;; +-> \\|^(def\\|^(cl-def\\|^(use-package\\|^(with-eval-after-load")
  (kill-local-variable 'outline-search-function)
  (setq-local outline-level #'my/elisp-outline-level))

(add-hook 'emacs-lisp-mode-hook #'my/elisp-outline-fold-setup)
(add-hook 'outline-indent-minor-mode-hook
          (lambda ()
            (when (and outline-indent-minor-mode
                       (derived-mode-p 'emacs-lisp-mode))
              (my/elisp-outline-fold-setup))))

(use-package simply-annotate
  :load-path "~/source/repos/simply-annotate"
  :demand t
  :hook (find-file-hook . simply-annotate-mode)
  :config
  ;; Make simply-annotate's command map fall through to the stock search
  ;; map, so M-s o, M-s . and the like keep working.
  (set-keymap-parent simply-annotate-command-map search-map)
  (let ((my-ms-map (make-sparse-keymap)))
    (set-keymap-parent my-ms-map simply-annotate-command-map)
    (define-key my-ms-map (kbd "u")
                (lambda () (interactive) (my/tab-bar-push-window -1)))
    (define-key my-ms-map (kbd "i")
                (lambda () (interactive) (my/tab-bar-push-window 1)))
    (define-key my-overrides-mode-map (kbd "M-s") my-ms-map))
  (define-key simply-annotate-mode-map (kbd "M-N") #'simply-annotate-next)
  (define-key simply-annotate-mode-map (kbd "M-P") #'simply-annotate-previous)
  (defun my/simply-annotate-next-or-flymake ()
    "Go to the next annotation, or the next flymake error when not annotating."
    (interactive)
    (if (bound-and-true-p simply-annotate-mode)
        (simply-annotate-next)
      (call-interactively #'flymake-goto-next-error)))
  (defun my/simply-annotate-previous-or-flymake ()
    "Go to the previous annotation, or the previous flymake error when not annotating."
    (interactive)
    (if (bound-and-true-p simply-annotate-mode)
        (simply-annotate-previous)
      (call-interactively #'flymake-goto-prev-error)))
  (with-eval-after-load 'flymake
    (define-key flymake-mode-map (kbd "M-N") #'my/simply-annotate-next-or-flymake)
    (define-key flymake-mode-map (kbd "M-P") #'my/simply-annotate-previous-or-flymake))
  ;; `posframe' is optional; load it when the package is present.
  (when (locate-library "posframe")
    (require 'posframe))
  (setq simply-annotate-inline-position 'margin-right)
  (setq simply-annotate-tint-amount 50)
  (setq simply-annotate-hide-done-statuses '("resolved" "closed"))
  ;; (setq simply-annotate-hide-done-style 'full)
  (setq simply-annotate-hide-done-style 'indicator)

  ;; (setq simply-annotate-thread-statuses '("inbox" "doing" "done" "closed"))
  
  ;; ;; Heavy L-bracket
  (setq simply-annotate-inline-pointer-above "┗━▶")
  (setq simply-annotate-inline-pointer-after "┏━▶")
  ;; (setq simply-annotate-inline-pointer-after "▲")
  ;; (setq simply-annotate-inline-pointer-above "▼")
  (setq simply-annotate-author-list '("John Doe" "Jane Smith" "James Dyer"))
  (setq simply-annotate-prompt-for-author 'threads-only)  ; Prompt only for replies
  (setq simply-annotate-database-strategy 'both)
  ;; Project roots can be read-only.  Fall back to the writable global
  ;; database when the project-local database cannot be written, instead
  ;; of silently failing to persist annotations.
  (defun my/simply-annotate--database-path (orig)
    "Use the project database when writable, else the global database."
    (let ((path (funcall orig)))
      (if (file-writable-p path)
          path
        (expand-file-name simply-annotate-file))))
  (unless (advice-member-p #'my/simply-annotate--database-path
                           'simply-annotate--database-path)
    (advice-add 'simply-annotate--database-path :around
                #'my/simply-annotate--database-path))
  (setq simply-annotate-display-style '(bracket))
  ;; (setq simply-annotate-inline-default t)
  )

(with-eval-after-load 'simply-annotate
  (add-hook 'dired-mode-hook #'simply-annotate-dired-mode))

(use-package chess
  :defer t)

(setq chess-images-separate-frame nil)
(setq chess-images-default-size 64)

(use-package gnuplot
  :defer t)

(use-package zig-mode
  :mode "\\.zig\\'")

;;
;; -> favourite-themes
;;
;; Pick one at a time; the others stay commented so they are easy to
;; swap.  `gruvbox-dark-hard' comes from `gruvbox-theme' and
;; `ef-trio-dark' from `ef-themes'.
;;
;; (load-theme 'gruvbox-dark-hard t)
(load-theme 'doom-old-hope t)
;; (load-theme 'doom-lantern t)
;; (load-theme 'doom-miramare t)
;; (load-theme 'doom-nord t)
;; (load-theme 'doom-snazzy t)
;; (load-theme 'doom-tokyo-night t)
;; (load-theme 'doom-material-dark t)
;; (load-theme 'doom-outrun-electric t)
;; (load-theme 'doom-manegarm t)
;; (load-theme 'ef-trio-dark t)

(define-key my-win-keymap (kbd "m") #'diff-minimap-toggle)

;;
;; -> vlf — view very large files (e.g. SVN dumps) in batches
;;
;; Usage:
;;   M-x vlf <file>  — open any file in ~1 MiB chunks (works on multi-GB files)
;;   V in dired      — open the file at point with VLF (wired up by vlf-setup)
;;   C-c V           — open with VLF from anywhere (binding below)
;; In a VLF buffer: n/p next/prev chunk, [/] first/last chunk, +/- resize
;; chunk, s/r search forward/back over the whole file, o occur, l go to
;; line, C-c C-v prefix for all VLF keys. Scrolling past the buffer limits
;; auto-advances to the next/previous chunk.
;;
(use-package vlf
  :ensure t
  :custom
  ;; Offer VLF when a file exceeds `large-file-warning-threshold'
  ;; (default 10 MiB). Change to 'dont-ask to jump straight into VLF.
  (vlf-application 'ask)
  ;; Chunk size for local files. Auto-tuned at runtime (vlf-tune-enabled).
  ;; 1 MiB is a good balance for line-oriented ASCII like SVN dumps.
  (vlf-batch-size 1048576)
  (vlf-tune-enabled t)
  :config
  ;; Hooks VLF into `abort-if-file-too-large' and defines `dired-vlf'.
  (require 'vlf-setup)
  ;; SVN dumps / generic dumps: keep them in fundamental-mode so no slow
  ;; major-mode or font-lock runs over the chunk.
  (add-to-list 'auto-mode-alist '("\\.svndump\\'" . fundamental-mode))
  (add-to-list 'auto-mode-alist '("\\.dump\\'" . fundamental-mode))
  ;; Safety net for very long single lines inside a chunk.
  (when (fboundp 'global-so-long-mode)
    (global-so-long-mode 1))
  (define-key my-overrides-mode-map (kbd "C-c V") #'vlf)
  (with-eval-after-load 'dired
    (define-key dired-mode-map (kbd "V") #'dired-vlf)))

;; (use-package completion-preview
;;   :ensure nil
;;   :demand t
;;   :bind
;;   (:map completion-preview-active-mode-map
;;         ("M-i" . completion-preview-insert-word)
;;         ("M-n" . completion-preview-next-candidate)
;;         ("M-p" . completion-preview-prev-candidate)
;;         ("M-<return>" . completion-preview-insert)
;;         ;; With TAB we effectively defer to the *Completions* buffer to
;;         ;; show more completion candidates at once.
;;         ("<tab>" . completion-preview-complete))
;;   :config
;;   (setq completion-preview-minimum-symbol-length 2)
;;   (global-completion-preview-mode 1))

;; Slight transparency on the frame background. Harmless in TTY/Wayland
;; environments that don't support it.
(set-frame-parameter nil 'alpha-background 80)
(add-to-list 'default-frame-alist '(alpha-background . 80))

;;
;; -> fonts
;;
;; Emacs-vanilla/init.el owns the default font sizes.  Override them here
;; per machine without editing that module.  `default' and
;; `variable-pitch' are in 1/10pt; `fixed-pitch' and `mode-line' are
;; relative to `default'.  Uncomment and adjust for the current display.
;;
(my/set-font-size-overrides
 '((default . 110)
   (variable-pitch . 120)
   (mode-line . 1.0)))
