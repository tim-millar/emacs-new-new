;; -*- lexical-binding: t; -*-

;; Startup & UI
;; ==============================

;; The default is 800 kilobytes.  Measured in bytes.
(setq gc-cons-threshold (* 50 1000 1000))

;; Profile emacs startup
(add-hook 'emacs-startup-hook
    (lambda ()
      (message "*** Emacs loaded in %s seconds with %d garbage collections."
         (emacs-init-time "%.2f")
         gcs-done)))

(setq inhibit-splash-screen t)

(tool-bar-mode -1)
(menu-bar-mode -1)
(scroll-bar-mode -1)

(show-paren-mode t)
(blink-cursor-mode -1)
(global-hl-line-mode t)
(winner-mode t)

;; Disabled while experimenting with nano
;; (set-face-attribute 'default nil :font "Fira Code-14")

(set-face-attribute 'default nil
                    :family "Roboto Mono"
                    :height 140
                    :weight 'light)

(setq column-number-mode t
      sentence-end-double-space nil
      fill-column 80
      ispell-program-name "aspell")

(defalias 'list-buffers 'ibuffer)

(defun tm/setup-line-numbers ()
  "Setup line numbers."
  (progn
    (display-line-numbers-mode t)
    (setq display-line-numbers-type t
          display-line-numbers-current-absolute t
          display-line-numbers-width 3)))

(add-hook 'prog-mode-hook 'tm/setup-line-numbers)

;; file backups
(setq backup-directory-alist
      '(("." . "~/.emacs.d/backups"))
      auto-save-file-name-transforms
      `((".*" "~/.emacs.d/auto-save-list/" t))
      backup-by-copying t)

;; Globally disable tabs for indentation
(setq-default indent-tabs-mode nil)

;; Set default tab width and indentation level to 2 spaces
(setq-default tab-width 2)
(setq-default standard-indent 2)

;; Ensure all programming modes use 2-space indentation
(add-hook 'prog-mode-hook
          (lambda ()
            (setq-local indent-tabs-mode nil)
            (setq-local tab-width 2)))

(setq js-indent-level 2)

;; Bootstrap straight.el
;; ==============================
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name
        "straight/repos/straight.el/bootstrap.el"
        (or (bound-and-true-p straight-base-dir)
            user-emacs-directory)))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

;; Org must be put on load-path before anything can load built-in Org.
(straight-use-package 'org)

(setq package-enable-at-startup nil)

(require 'json)

;; Use straight.el by default in use-package
(setq straight-use-package-by-default t)

;; Install use-package via straight.el
(straight-use-package 'use-package)

(setq straight-cache-autoloads t)

(use-package exec-path-from-shell
  :config
  (dolist (var '("~/.rvm" "~/.nvm" "~/.pyenv"))
    (add-to-list 'exec-path-from-shell-variables var))
  (when (memq window-system '(mac ns x))
    (exec-path-from-shell-initialize)))

(setq auth-sources '("~/.authinfo"))

(setq tab-bar-new-tab-choice "*scratch*")

;; General setup
;; ==============================

(fset 'yes-or-no-p 'y-or-n-p)
(add-hook 'kill-emacs-query-functions
    (lambda () (y-or-n-p "Do you really want to exit Emacs? "))
    'append)

(setq byte-compile-warnings '(not docstrings))

(use-package diminish
  :hook (after-init . (lambda ()
                        (mapc #'diminish minor-mode-list))))

(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))

;; Set general keybindings
;; ==============================

(use-package general
  :init
  (setq general-override-states '(insert
          emacs
          hybrid
          normal
          visual
          motion
          operator
          replace))
  :config
  (general-create-definer tyrant-def
   :states '(normal visual insert emacs)
   :prefix "SPC"
   :non-normal-prefix "C-SPC"
   )

  (tyrant-def
    ""     nil
    "c"   (general-simulate-key "C-c" :which-key "C-c")
    "g"   goto-map
    "h"   help-map
    "s"   search-map
    "t"   tab-bar-map
    "u"   'universal-argument
    "x"   (general-simulate-key "C-x" :which-key "C-x")

   "SPC" '(execute-extended-command :which-key "M-x")
   "TAB" 'next-buffer
   "DEL" 'previous-buffer

   "b" '(:ignore t :which-key "buffers")
   "bb" 'consult-buffer
   "bi" 'ibuffer
   "bk" 'kill-current-buffer
   "bK" 'kill-buffer-and-window
   "bs" 'save-buffer
   "bS" 'save-some-buffer
   "b-" 'split-window-vertically
   "b/" 'split-window-horizontally
   "bd" 'dired-jump
   "br" 'my/rubocop-autocorrect
   "by" 'my/copy-file-path-relative-to-project
   "bY" 'my/copy-file-path-with-line
   "be" 'my/eshell-here
   "bf" 'fill-region

   "f" '(:ignore t :which-key "files")
   "ff" 'find-file
   "fo" 'find-file-other-window
   "fr" 'consult-recent-file

   "a" '(:ignore t :which-key "completion")
   "ap" 'completion-at-point
   "at" 'complete-tag   ; etags
   "ad" 'cape-dabbrev   ; basically `dabbrev-completion'
   "af" 'cape-file
   "ak" 'cape-keyword
   "as" 'cape-symbol
   "aa" 'cape-abbrev
   "ai" 'cape-ispell
   "al" 'cape-line
   "aw" 'cape-dict
   "a^" 'cape-tex
   "a&" 'cape-sgml
   "ar" 'cape-rfc1345

   "p" '(:keymap project-prefix-map :which-key "project")

   ;; "gg" 'dumb-jump-go
   ;; "gG" 'dumb-jump-back
  )

(tyrant-def
  ;; Org main entry points
  "oa" '(org-agenda :which-key "org-agenda")
  "oc" '(org-capture :which-key "org-capture")

  ;; Org-QL (keep it available, but not in your face)
  "oq" '(:ignore t :which-key "org-ql")
  "oqq" '(org-ql-search :which-key "search")
  "oqv" '(org-ql-view :which-key "views")
  ;; keep your custom QL functions if you want:
  "oqn" '(my/org-ql-ai-notes :which-key "ai notes")
  "oqN" '(my/org-ql-general-notes :which-key "notes")
  "oqj" '(my/org-ql-journal-entries :which-key "journal")
  "oqt" '(my/org-ql-outstanding-todos :which-key "todos")
  "oqg" '(org-tags-view :which-key "tags view")

  ;; Org Roam under "or" (unchanged)
  "or" '(:ignore t :which-key "org-roam")
  "orc" '(org-roam-capture :which-key "capture")
  "orf" '(consult-org-roam-file-find :which-key "file find")
  "ori" '(org-roam-node-insert :which-key "insert")
  "ort" '(org-roam-buffer-toggle :which-key "buffer")
  "orb" '(consult-org-roam-backlinks :which-key "backlinks")
  "orB" '(consult-org-roam-backlinks-recursive :which-key "backlinks recursive")
  "orl" '(consult-org-roam-forward-links :which-key "forward links")
  "orr" '(consult-org-roam-search :which-key "search"))

  (general-define-key
   :keymaps 'tab-prefix-map
   "t" 'tab-switch
   "k" 'tab-bar-close-tab
   "x" 'other-tab-prefix
   "<tab>" 'tab-next
   "<backspace>" 'tab-previous
   )
  )

;; Themes and appearance
;; ==============================

;;;; NANO experiment layer
;;;; Visual-only: no keybindings, no completion behaviour changes.

(defvar my/theme-dark-theme 'nano-dark)
(defvar my/theme-light-theme 'nano-light)

(defvar my/theme-default-gui 'dark
  "Default theme for graphical Emacs frames.")

(defvar my/theme-default-terminal 'light
  "Default theme for terminal Emacs frames.")

(defun my/theme-current-default ()
  "Return the preferred default theme style for the current frame."
  (if (display-graphic-p)
      my/theme-default-gui
    my/theme-default-terminal))

(defun my/apply-ui-basics ()
  "Small modern UI defaults that do not change editing behaviour."
  ;; Frame chrome
  (setq inhibit-startup-screen t
        use-dialog-box nil
        use-file-dialog nil
        visible-bell nil
        ring-bell-function #'ignore)

  ;; Cleaner visual surface
  (menu-bar-mode -1)
  (tool-bar-mode -1)
  (scroll-bar-mode -1)
  (blink-cursor-mode -1)

  ;; Comfortable spacing. Adjust to taste.
  (setq-default line-spacing 0.12)

  ;; Fringes help the NANO look breathe a bit.
  (when (display-graphic-p)
    (set-fringe-mode 10))

  ;; Pixel scrolling, purely visual/navigation polish.
  (when (fboundp 'pixel-scroll-precision-mode)
    (pixel-scroll-precision-mode 1)))

(defun my/apply-nano-legibility-fixes ()
  "Improve legibility for faces that are too dim in nano-dark."

  ;; General syntax faces that show up in many modes.
  (set-face-attribute 'font-lock-variable-name-face nil
                      :foreground "#D8DEE9"
                      :weight 'normal)

  (set-face-attribute 'font-lock-variable-use-face nil
                      :foreground "#D8DEE9"
                      :weight 'normal)

  (set-face-attribute 'font-lock-string-face nil
                      :foreground "#A3BE8C"
                      :weight 'normal)

  (set-face-attribute 'font-lock-constant-face nil
                      :foreground "#81A1C1"
                      :weight 'normal)

  (set-face-attribute 'font-lock-builtin-face nil
                      :foreground "#88C0D0"
                      :weight 'normal)

  (set-face-attribute 'font-lock-property-name-face nil
                      :foreground "#D8DEE9"
                      :weight 'normal)

  (set-face-attribute 'font-lock-property-use-face nil
                      :foreground "#D8DEE9"
                      :weight 'normal)

  ;; Shell-script specific faces.
  (with-eval-after-load 'sh-script
    (dolist (face '(sh-heredoc
                    sh-quoted-exec
                    sh-variable
                    sh-escaped-newline))
      (when (facep face)
        (set-face-attribute face nil
                            :foreground "#D8DEE9"
                            :background 'unspecified
                            :weight 'normal))))

  ;; YAML mode faces. Some depend on which YAML mode/tree-sitter mode is active.
  (dolist (face '(yaml-tab-face
                  yaml-ts-mode-error-face
                  yaml-mode-line-face
                  yaml-font-lock-key-face
                  yaml-font-lock-value-face
                  yaml-font-lock-string-face
                  yaml-font-lock-number-face
                  yaml-font-lock-constant-face))
    (when (facep face)
      (set-face-attribute face nil
                          :foreground "#D8DEE9"
                          :background 'unspecified
                          :weight 'normal)))

  ;; Prefer more visible YAML keys if the face exists.
  (when (facep 'yaml-font-lock-key-face)
    (set-face-attribute 'yaml-font-lock-key-face nil
                        :foreground "#88C0D0"
                        :weight 'normal))

  ;; Tree-sitter tends to use these in newer Emacs modes.
  (dolist (face '(font-lock-property-name-face
                  font-lock-variable-name-face
                  font-lock-variable-use-face))
    (when (facep face)
      (set-face-attribute face nil
                          :foreground "#D8DEE9"
                          :weight 'normal))))

(defun my/apply-theme-tweaks ()
  "Face tweaks that should persist across NANO theme switches."

  ;; Comments: a bit brighter than stock dark-mode comments.
  ;; These colours are Nord-ish and still work acceptably in nano-dark.
  ;; For nano-light, we override them below.
  (if (member my/theme-light-theme custom-enabled-themes)
      (progn
        (set-face-attribute 'font-lock-comment-face nil
                            :foreground "#78909C")
        (set-face-attribute 'font-lock-comment-delimiter-face nil
                            :foreground "#78909C")
        (set-face-attribute 'shadow nil
                            :foreground "#90A4AE"))
    (set-face-attribute 'font-lock-comment-face nil
                        :foreground "#9CAEC5")
    (set-face-attribute 'font-lock-comment-delimiter-face nil
                        :foreground "#9CAEC5")
    (set-face-attribute 'shadow nil
                        :foreground "#8C9BAA"))

  ;; Consult metadata.
  (when (facep 'consult-annotation)
    (set-face-attribute 'consult-annotation nil :foreground "#88C0D0"))
  (when (facep 'consult-line-number)
    (set-face-attribute 'consult-line-number nil :foreground "#616E88"))
  (when (facep 'consult-file)
    (set-face-attribute 'consult-file nil :foreground "#81A1C1"))

  ;; Marginalia.
  (when (facep 'marginalia-documentation)
    (set-face-attribute 'marginalia-documentation nil :foreground "#8FBCBB"))

  ;; Marginalia metadata: readable, but secondary.
  ;; (dolist (face '(marginalia-file-owner
  ;;                 marginalia-file-modes
  ;;                 marginalia-file-size
  ;;                 marginalia-date
  ;;                 marginalia-type
  ;;                 marginalia-mode))
  ;;   (when (facep face)
  ;;     (set-face-attribute face nil
  ;;                         :foreground "#6F7F99"
  ;;                         :weight 'normal)))

  ;; (when (facep 'marginalia-documentation)
  ;;   (set-face-attribute 'marginalia-documentation nil
  ;;                       :foreground "#8FBCBB"
  ;;                       :weight 'normal
  ;;                       :slant 'normal))

  ;; (when (facep 'marginalia-file-name)
  ;;   (set-face-attribute 'marginalia-file-name nil
  ;;                       :foreground "#81A1C1"
  ;;                       :weight 'normal))

  ;; Vertico group headings in minibuffer.
  (when (facep 'vertico-group-title)
    (set-face-attribute 'vertico-group-title nil
                        :foreground "#81A1C1"
                        :weight 'semi-bold
                        :slant 'italic))
  (when (facep 'vertico-group-separator)
    (set-face-attribute 'vertico-group-separator nil
                        :foreground "#5E81AC"))
  (my/apply-nano-legibility-fixes))

(defun my/load-theme-clean (theme)
  "Disable current themes, load THEME, then reapply visual tweaks."
  (mapc #'disable-theme custom-enabled-themes)
  (load-theme theme t)
  (my/apply-theme-tweaks))

(defun my/theme-dark ()
  "Switch to NANO dark."
  (interactive)
  (my/load-theme-clean my/theme-dark-theme))

(defun my/theme-light ()
  "Switch to NANO light."
  (interactive)
  (my/load-theme-clean my/theme-light-theme))

(defun my/theme-default ()
  "Load dark in GUI Emacs, light in terminal Emacs."
  (interactive)
  (pcase (my/theme-current-default)
    ('light (my/theme-light))
    (_      (my/theme-dark))))

(defun my/toggle-theme ()
  "Toggle between NANO dark and NANO light."
  (interactive)
  (if (member my/theme-dark-theme custom-enabled-themes)
      (my/theme-light)
    (my/theme-dark)))

(defun my/reapply-theme-tweaks ()
  "Reapply custom face tweaks."
  (interactive)
  (my/apply-theme-tweaks))

;; Optional: convenient key.
;; (global-set-key (kbd "<f6>") #'my/toggle-theme)


;;;; NANO theme

(use-package nano-theme
  :straight (:type git :host github :repo "rougier/nano-theme")
  :init
  (my/apply-ui-basics)
  :config
  ;; Load GUI dark / terminal light by default.
  (my/theme-default)

  ;; Optional: this applies more of the official NANO visual style.
  ;; It may be slightly more opinionated than just loading the theme.
  ;; Enable after trying the basic theme first.
  ;;
  ;; (when (fboundp 'nano-mode)
  ;;   (nano-mode))
  )


;;;; NANO modeline
;;;; Replace doom-modeline while experimenting.

(use-package nano-modeline
  :straight (:type git :host github :repo "rougier/nano-modeline")
  :after nano-theme
  :config
  (when (bound-and-true-p doom-modeline-mode)
    (doom-modeline-mode -1))

  (setq nano-modeline-position #'nano-modeline-footer)

  (add-hook 'prog-mode-hook #'nano-modeline-prog-mode)
  (add-hook 'text-mode-hook #'nano-modeline-text-mode)
  (add-hook 'org-mode-hook  #'nano-modeline-org-mode)

  (nano-modeline-text-mode t))


;;;; NANO Vertico adapter
;;;; Purely visual; keeps your Vertico/Consult setup intact.

(use-package nano-vertico
  :straight (:type git :host github :repo "rougier/nano-vertico")
  :after vertico
  :config
  ;; nano-vertico's default glyphs may expect a Nerd Font.
  ;; Enable first; if glyphs look wrong in your font, customise
  ;; `nano-vertico-symbols`.
  (nano-vertico-mode 1))

;; Shell heredocs: avoid loud string/heredoc highlighting.
(with-eval-after-load 'sh-script
  (when (facep 'sh-heredoc)
    (set-face-attribute 'sh-heredoc nil
                        :foreground "#D8DEE9"
                        :background 'unspecified
                        :weight 'normal))
  (when (facep 'sh-quoted-exec)
    (set-face-attribute 'sh-quoted-exec nil
                        :foreground "#EBCB8B"
                        :background 'unspecified
                        :weight 'normal)))

;; ==============================
;; Themes and appearance OLD
;; ==============================

;;;; Theme switching (doom-nord <-> doom-nord-light) + consistent tweaks

;; (defvar my/theme-dark 'doom-nord)
;; (defvar my/theme-light 'doom-nord-light)

;; (defun my/apply-theme-tweaks ()
;;   "Face tweaks that should persist across theme switches."
;;   ;; Comments (brighter)
;;   (set-face-attribute 'font-lock-comment-face nil :foreground "#9CAEC5")
;;   (set-face-attribute 'font-lock-comment-delimiter-face nil :foreground "#9CAEC5")

;;   ;; De-emphasized text (general)
;;   (set-face-attribute 'shadow nil :foreground "#8C9BAA")

;;   ;; Consult metadata (guarded: some faces vary by version)
;;   (when (facep 'consult-annotation)
;;     (set-face-attribute 'consult-annotation nil :foreground "#88C0D0"))
;;   (when (facep 'consult-line-number)
;;     (set-face-attribute 'consult-line-number nil :foreground "#616E88"))
;;   (when (facep 'consult-file)
;;     (set-face-attribute 'consult-file nil :foreground "#81A1C1"))

;;   ;; Marginalia
;;   (when (facep 'marginalia-documentation)
;;     (set-face-attribute 'marginalia-documentation nil :foreground "#8FBCBB"))

;;   ;; Vertico group headings in minibuffer (this is your consult-ripgrep "file headings")
;;   (when (facep 'vertico-group-title)
;;     (set-face-attribute 'vertico-group-title nil
;;                         :foreground "#81A1C1"
;;                         :weight 'semi-bold
;;                         :slant 'italic))
;;   (when (facep 'vertico-group-separator)
;;     (set-face-attribute 'vertico-group-separator nil :foreground "#5E81AC")))

;; (defun my/load-theme-clean (theme)
;;   "Disable current themes, load THEME, then reapply my tweaks."
;;   (mapc #'disable-theme custom-enabled-themes)
;;   (load-theme theme t)
;;   (my/apply-theme-tweaks))

;; (defun my/theme-dark ()
;;   (interactive)
;;   (my/load-theme-clean my/theme-dark))

;; (defun my/theme-light ()
;;   (interactive)
;;   (my/load-theme-clean my/theme-light))

;; (defun my/toggle-theme ()
;;   (interactive)
;;   (if (member my/theme-dark custom-enabled-themes)
;;       (my/theme-light)
;;     (my/theme-dark)))

;; (defun my/reapply-theme-tweaks ()
;;   (interactive)
;;   (my/apply-theme-tweaks))

;; ;; Optional: convenient key
;; ;; (global-set-key (kbd "<f6>") #'my/toggle-theme)

;; (use-package doom-themes
;;   :config
;;   (doom-themes-visual-bell-config)
;;   (doom-themes-org-config)
;;   (my/theme-dark))

;; (use-package doom-modeline
;;   :defer t
;;   :init
;;   (doom-modeline-mode 1)
;;   :config
;;   (setq doom-modeline-height 30)
;;   (setq doom-modeline-buffer-file-name-style 'relative-to-project))

(use-package all-the-icons
  :init
  (setq all-the-icons-color-icons t))

(use-package all-the-icons-dired
  :diminish all-the-icons-dired
  :config
  (add-hook 'dired-mode-hook 'all-the-icons-dired-mode))

;; Temporarily disable while testing nano-vertico alignment.
;;
;; (use-package all-the-icons-completion
;;   :after (all-the-icons marginalia)
;;   :config
;;   (add-hook 'marginalia-mode-hook #'all-the-icons-completion-marginalia-setup)
;;   (all-the-icons-completion-mode))

(use-package which-key
  :diminish which-key-mode
  :init
  (which-key-mode)
  :bind
  (("<f5>" . which-key-show-top-level))
  :config
  (which-key-setup-side-window-bottom)
  (setq which-key-sort-order 'which-key-key-order-alpha
  which-key-side-window-max-width 0.33
  which-key-idle-delay 0.75))

;; evil config
;; ==============================

(use-package evil
  :init
  (setq evil-want-keybinding nil)
  (setq evil-disable-insert-state-bindings t)
  (setq evil-undo-system 'undo-redo
        evil-want-fine-undo t)
  (setq evil-want-integration t)
  ;; (setq evil-want-C-u-scroll t)
  (setq evil-want-C-i-jump nil)
  (setq evil-want-minibuffer nil)
  :config
  (define-key evil-insert-state-map (kbd "C-g") 'evil-normal-state)
  (evil-set-initial-state 'eshell-mode 'emacs)
  (evil-set-initial-state 'inf-ruby-mode 'emacs)
  ;; (evil-set-initial-state 'commint-mode 'normal)
  (evil-set-initial-state 'messages-buffer-mode 'normal)
  (evil-set-initial-state 'term-mode 'emacs)
  (evil-set-initial-state 'erc-mode 'emacs)
  (evil-set-initial-state 'custom-mode 'emacs)
  (evil-global-set-key 'motion "j" 'evil-next-visual-line)
  (evil-global-set-key 'motion "k" 'evil-previous-visual-line)
  (evil-mode 1))

(use-package evil-escape
  :diminish evil-escape-mode
  :config
  (evil-escape-mode 1))

(use-package evil-collection
  :after evil
  :config
  (evil-collection-init)
  (with-eval-after-load 'compilation
    (evil-define-key 'normal compilation-mode-map "q" 'quit-window)))

(use-package evil-nerd-commenter
  :commands (evilnc-comment-operator)
  :after evil
  :config
  (evilnc-default-hotkeys))

(use-package evil-surround
  :after evil
  :config
  (global-evil-surround-mode 1))

;; Visual undo tree
;; ==============================

(use-package vundo
  :straight (:host github :repo "casouri/vundo")
  :commands (vundo)
  :init
  ;; Optional, but makes the graph a bit more readable.
  ;; Requires a font that can display these glyphs; Fira Code should be fine.
  (setq vundo-glyph-alist vundo-unicode-symbols)

  :config
  ;; Evil users usually want vundo buffers to behave like special transient UI.
  (when (bound-and-true-p evil-mode)
    (evil-set-initial-state 'vundo-mode 'normal))

  ;; Movement inside the vundo graph.
  ;; These are deliberately local to `vundo-mode', so they do not affect
  ;; Vertico, Consult, Corfu, or your normal Evil bindings.
  (general-define-key
   :keymaps 'vundo-mode-map
   :states '(normal motion emacs)
   "h" #'vundo-backward
   "j" #'vundo-next
   "k" #'vundo-previous
   "l" #'vundo-forward
   "q" #'vundo-quit
   "RET" #'vundo-confirm
   "C-g" #'vundo-quit)

  ;; Leader key entry point.
  (tyrant-def
    "bu" '(vundo :which-key "vundo")))

;; ==============================
;; vertico, consult etc
;; ==============================

;; Enable vertico
(use-package vertico
  :init
  (vertico-mode)

  ;; Configure Vertico behavior
  (setq vertico-resize t          ; Grow and shrink minibuffer
  vertico-cycle t)          ; Enable cycling through candidates

  ;; Workaround for `tramp` hostname completions
  (defun kb/basic-remote-try-completion (string table pred point)
    (and (vertico--remote-p string)
   (completion-basic-try-completion string table pred point)))
  (defun kb/basic-remote-all-completions (string table pred point)
    (and (vertico--remote-p string)
   (completion-basic-all-completions string table pred point)))
  (defun kb/vertico-quick-embark (&optional arg)
    "Embark on candidate using quick keys."
    (interactive)
    (when (vertico-quick-jump)
      (embark-act arg)))
  (add-to-list 'completion-styles-alist
         '(basic-remote kb/basic-remote-try-completion kb/basic-remote-all-completions nil))

  :bind
  (("C-c c" . vertico-repeat)
   :map vertico-map
   ("C-j" . vertico-next)
   ("C-k" . vertico-previous)
   ("<tab>" . vertico-insert)
   ("C-M-n" . vertico-next-group)
   ("C-M-p" . vertico-previous-group)
   ("RET" . vertico-directory-enter)
   ("C-i" . vertico-quick-insert)
   ("C-o" . vertico-quick-exit)
   ("C-w" . vertico-directory-delete-word)
   ("M-o" . kb/vertico-quick-embark))  ; Use quick keys with embark

  :hook
  (minibuffer-setup . vertico-repeat-save)  ; Save state for repeat
  (rfn-eshadow-update-overlay . vertico-directory-tidy) ; Tidy up file paths

  :config
  ;; Enable multiform mode for flexible layouts
  (vertico-multiform-mode)
  (setq vertico-multiform-categories
        '((org-roam-node reverse indexed))
        vertico-multiform-commands
        '((consult-yank-pop indexed) (org-refile grid reverse))))

;; Use vertico-directory for file navigation
(use-package vertico-directory
  :straight nil  ; Part of vertico, no need to install separately
  :after vertico
  :bind (:map vertico-map
        ("<backspace>" . vertico-directory-delete-char)
        ("C-w" . vertico-directory-delete-word)
        ("RET" . vertico-directory-enter))
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))

;; Persist history over Emacs restarts. Vertico sorts by history position.
(use-package savehist
  :init
  (savehist-mode))

;; A few more useful configurations...
(use-package emacs
  :init
  ;; Add prompt indicator to `completing-read-multiple'.
  ;; We display [CRM<separator>], e.g., [CRM,] if the separator is a comma.
  (defun crm-indicator (args)
    (cons (format "[CRM%s] %s"
      (replace-regexp-in-string
       "\\`\\[.*?]\\*\\|\\[.*?]\\*\\'" ""
       crm-separator)
      (car args))
    (cdr args)))
  (advice-add #'completing-read-multiple :filter-args #'crm-indicator)

  ;; Do not allow the cursor in the minibuffer prompt
  (setq minibuffer-prompt-properties
  '(read-only t cursor-intangible t face minibuffer-prompt))
  (add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

  ;; Emacs 28: Hide commands in M-x which do not work in the current mode.
  ;; Vertico commands are hidden in normal buffers.
  ;; (setq read-extended-command-predicate
  ;;       #'command-completion-default-include-p)

  ;; Enable recursive minibuffers
  (setq enable-recursive-minibuffers t))

;; Optionally use the `orderless' completion style.
(use-package orderless
  :init
  ;; Configure a custom style dispatcher (see the Consult wiki)
  ;; (setq orderless-style-dispatchers '(+orderless-consult-dispatch orderless-affix-dispatch)
  ;;       orderless-component-separator #'orderless-escapable-split-on-space)
  (setq completion-styles '(orderless basic)
  completion-category-defaults nil
  completion-category-overrides '((file (styles partial-completion))))

  (defun orderless--strict-*-initialism (component &optional anchored)
    "Match a COMPONENT as a strict initialism, optionally ANCHORED.
The characters in COMPONENT must occur in the candidate in that
order at the beginning of subsequent words comprised of letters.
Only non-letters can be in between the words that start with the
initials.

If ANCHORED is `start' require that the first initial appear in
the first word of the candidate.  If ANCHORED is `both' require
that the first and last initials appear in the first and last
words of the candidate, respectively."
    (orderless--separated-by
  '(seq (zero-or-more alpha) word-end (zero-or-more (not alpha)))
      (cl-loop for char across component collect `(seq word-start ,char))
      (when anchored '(seq (group buffer-start) (zero-or-more (not alpha))))
      (when (eq anchored 'both)
  '(seq (zero-or-more alpha) word-end (zero-or-more (not alpha)) eol))))

  (defun orderless-strict-initialism (component)
    "Match a COMPONENT as a strict initialism.
This means the characters in COMPONENT must occur in the
candidate in that order at the beginning of subsequent words
comprised of letters.  Only non-letters can be in between the
words that start with the initials."
    (orderless--strict-*-initialism component))

  (defun prot-orderless-literal-dispatcher (pattern _index _total)
    "Literal style dispatcher using the equals sign as a suffix.
It matches PATTERN _INDEX and _TOTAL according to how Orderless
parses its input."
    (when (string-suffix-p "=" pattern)
      `(orderless-literal . ,(substring pattern 0 -1))))

  (defun prot-orderless-strict-initialism-dispatcher (pattern _index _total)
    "Leading initialism  dispatcher using the comma suffix.
It matches PATTERN _INDEX and _TOTAL according to how Orderless
parses its input."
    (when (string-suffix-p "," pattern)
      `(orderless-strict-initialism . ,(substring pattern 0 -1))))

  (defun prot-orderless-flex-dispatcher (pattern _index _total)
    "Flex  dispatcher using the tilde suffix.
It matches PATTERN _INDEX and _TOTAL according to how Orderless
parses its input."
    (when (string-suffix-p "." pattern)
      `(orderless-flex . ,(substring pattern 0 -1))))

  :custom
  (orderless-component-separator 'orderless-escapable-split-on-space)
  (orderless-matching-styles
   '(orderless-literal
     orderless-prefixes
     orderless-initialism
     orderless-regexp
     ;; orderless-flex
     ;; orderless-strict-leading-initialism
     ;; orderless-strict-initialism
     ;; orderless-strict-full-initialism
     ;; orderless-without-literal          ; Recommended for dispatches instead
     ))
  (orderless-style-dispatchers
   '(prot-orderless-literal-dispatcher
     prot-orderless-strict-initialism-dispatcher
     prot-orderless-flex-dispatcher
     ))
  )

;; Example configuration for Consult
(use-package consult
  ;; Replace bindings. Lazily loaded due by `use-package'.
  :bind (;; C-c bindings in `mode-specific-map'
   ("C-c M-x" . consult-mode-command)
   ("C-c h" . consult-history)
   ("C-c k" . consult-kmacro)
   ("C-c m" . consult-man)
   ("C-c i" . consult-info)
   ([remap Info-search] . consult-info)
   ;; C-x bindings in `ctl-x-map'
   ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
   ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
   ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
   ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
   ("C-x t b" . consult-buffer-other-tab)    ;; orig. switch-to-buffer-other-tab
   ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
   ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
   ;; Custom M-# bindings for fast register access
   ("M-#" . consult-register-load)
   ("M-'" . consult-register-store)          ;; orig. abbrev-prefix-mark (unrelated)
   ("C-M-#" . consult-register)
   ;; Other custom bindings
   ("M-y" . consult-yank-pop)                ;; orig. yank-pop
   ("C-c y" . consult-yank-from-kill-ring)
   ;; M-g bindings in `goto-map'
   ("M-g e" . consult-compile-error)
   ("M-g f" . consult-flymake)               ;; Alternative: consult-flycheck
   ("M-g l" . consult-goto-line)             ;; orig. goto-line
   ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
   ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
   ("M-g m" . consult-mark)
   ("M-g k" . consult-global-mark)
   ("M-g i" . consult-imenu)
   ("M-g I" . consult-imenu-multi)
   ;; M-s bindings in `search-map'
   ("M-s d" . consult-find)                  ;; Alternative: consult-fd
   ("M-s c" . consult-locate)
   ("M-s f" . consult-fd)
   ("M-s G" . consult-grep)
   ("M-s g" . consult-git-grep)
   ("M-s s" . consult-ripgrep)
   ("M-s l" . consult-line)
   ("M-s L" . consult-line-multi)
   ("M-s k" . consult-keep-lines)
   ("M-s u" . consult-focus-lines)
   ;; Isearch integration
   ("M-s e" . consult-isearch-history)
   :map isearch-mode-map
   ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
   ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
   ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
   ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
   ;; Minibuffer history
   :map minibuffer-local-map
   ("M-i" . my/consult-insert-word-at-point)
   ("M-s" . consult-history)                 ;; orig. next-matching-history-element
   ("M-r" . consult-history))                ;; orig. previous-matching-history-element

  ;; Enable automatic preview at point in the *Completions* buffer. This is
  ;; relevant when you use the default completion UI.
  :hook (completion-list-mode . consult-preview-at-point-mode)

  ;; The :init configuration is always executed (Not lazy)
  :init

  ;; Optionally configure the register formatting. This improves the register
  ;; preview for `consult-register', `consult-register-load',
  ;; `consult-register-store' and the Emacs built-ins.
  (setq register-preview-delay 0.5
        register-preview-function #'consult-register-format)

  ;; Optionally tweak the register preview window.
  ;; This adds thin lines, sorting and hides the mode line of the window.
  (advice-add #'register-preview :override #'consult-register-window)

  ;; Use Consult to select xref locations with preview
  (setq xref-show-definitions-function #'consult-xref)

  ;; Configure other variables and modes in the :config section,
  ;; after lazily loading the package.
  :config

  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  ;; (setq consult-preview-key "M-.")
  (setq consult-preview-key "C-.")
  ;; (setq consult-preview-key '("S-<down>" "S-<up>"))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-ripgrep consult-git-grep consult-grep
   :preview-key (kbd "C-."))

  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep
   consult-bookmark consult-recent-file consult-xref
   consult--source-bookmark consult--source-file-register
   consult--source-recent-file consult--source-project-recent-file
   ;; :preview-key "M-."
   ;; :preview-key '(:debounce 0.4 any))
   :preview-key (kbd "C-.")
   )

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setq consult-narrow-key "<") ;; "C-+"

  ;; Optionally make narrowing help available in the minibuffer.
  ;; You may want to use `embark-prefix-help-command' or which-key instead.
  ;; (define-key consult-narrow-map (vconcat consult-narrow-key "?") #'consult-narrow-help)

  ;; By default `consult-project-function' uses `project-root' from project.el.
  ;; Optionally configure a different project root function.
  ;;;; 1. project.el (the default)
  ;; (setq consult-project-function #'consult--default-project--function)
  ;;;; 2. vc.el (vc-root-dir)
  ;; (setq consult-project-function (lambda (_) (vc-root-dir)))
  ;;;; 3. locate-dominating-file
  ;; (setq consult-project-function (lambda (_) (locate-dominating-file "." ".git")))
  ;;;; 4. projectile.el (projectile-project-root)
  ;; (autoload 'projectile-project-root "projectile")
  ;; (setq consult-project-function (lambda (_) (projectile-project-root)))
  ;;;; 5. No project support
  ;; (setq consult-project-function nil)

  (advice-add #'project-find-regexp :override #'consult-ripgrep)
)

(defun my/consult-insert-word-at-point ()
  "Insert the word or symbol at point from the original buffer into the minibuffer."
  (interactive)
  (let ((word (with-current-buffer (window-buffer (minibuffer-selected-window))
                (or (thing-at-point 'symbol t)
                    (thing-at-point 'word t)))))
    (when word
      (insert word))))

(use-package consult-project-extra
  :straight (:host github :repo "Qkessler/consult-project-extra")
  :after (consult project)
  :general
  (tyrant-def
    "p f" '(consult-project-extra-find :wk "project file/buffer")))

;; Enable rich annotations using the Marginalia package
(use-package marginalia
  ;; Bind `marginalia-cycle' locally in the minibuffer.  To make the binding
  ;; available in the *Completions* buffer, add it to the
  ;; `completion-list-mode-map'.
  :bind
  (:map minibuffer-local-map
        ("M-A" . marginalia-cycle))
  :init
  (marginalia-mode)
  :custom
  (marginalia-align 'right)
  (marginalia-separator " ")
  (marginalia-align-offset 0))

;; Consult users will also want the embark-consult package.
(use-package embark-consult
  :after (embark consult)
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

(use-package embark
  :bind
  (("C-," . embark-act)         ;; pick some comfortable binding
   ("C-;" . embark-dwim)        ;; good alternative: M-.
   ("C-h B" . embark-bindings)) ;; alternative for `describe-bindings'

  :init

  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)

  ;; Show the Embark target at point via Eldoc. You may adjust the
  ;; Eldoc strategy, if you want to see the documentation from
  ;; multiple providers. Beware that using this can be a little
  ;; jarring since the message shown in the minibuffer can be more
  ;; than one line, causing the modeline to move up and down:

  ;; (add-hook 'eldoc-documentation-functions #'embark-eldoc-first-target)
  ;; (setq eldoc-documentation-strategy #'eldoc-documentation-compose-eagerly)

  :config

  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
         '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
     nil
     (window-parameters (mode-line-format . none)))))

(use-package corfu
  :init
  (global-corfu-mode)
  :general
  (:keymaps 'corfu-map
   :states 'insert
   "C-j" #'corfu-next
   "C-k" #'corfu-previous
   "<escape>" #'corfu-quit
   "C-g" #'corfu-quit
   "<return>" #'corfu-insert
   "<S-SPC>" #'corfu-insert-separator
   "<TAB>" #'corfu-complete
   "C-i" #'corfu-quick-insert
   "M-d" #'corfu-info-documentation
   "M-l" #'corfu-info-location)
  :config
  (setq corfu-auto t
  corfu-auto-prefix 1
  corfu-count 20))

;; Install and configure cape
(use-package cape
  :after corfu)

;; Optional: Add corfu-popupinfo
(use-package corfu-popupinfo
  :straight nil
  :after corfu
  :hook (corfu-mode . corfu-popupinfo-mode)
  :config
  (setq corfu-popupinfo-delay 0.5))

;; make project-find-file a bit faster
(setq vc-follow-symlinks t)

;; ==============================
;; tabspaces
;; ==============================

(use-package tabspaces
  :straight (:type git :host github :repo "mclear-tools/tabspaces")
  :hook (after-init . tabspaces-mode)      ;; enable at startup
  :custom
  (tabspaces-use-filtered-buffers-as-default t)
  (tabspaces-default-tab "Default")
  (tabspaces-remove-to-default t)
  (tabspaces-initialize-project-with-todo t) ;; don't auto-create project-todo.org
  (tabspaces-session t)                        ;; optional session save
  (tabspaces-session-auto-restore t))

;; Consult source: workspace buffers by default, "b" to see all
(with-eval-after-load 'consult
  (consult-customize consult--source-buffer :hidden t :default nil)
  (defvar consult--source-workspace
    (list :name "Workspace Buffers" :narrow ?w :history 'buffer-name-history
          :category 'buffer :state #'consult--buffer-state :default t
          :items (lambda () (consult--buffer-query
                             :predicate #'tabspaces--local-buffer-p
                             :sort 'visibility :as #'buffer-name))))
  (add-to-list 'consult-buffer-sources 'consult--source-workspace))

;; A couple of useful commands on your Evil leader
;; (assuming SPC is your leader via general.el)
(general-define-key
 :states '(normal visual) :prefix "SPC"
 "t s" #'tabspaces-switch-or-create-workspace
 "t o" #'tabspaces-open-or-create-project-and-workspace
 "t b" #'tabspaces-switch-to-buffer
 "t d" #'tabspaces-close-workspace
 "t k" #'tabspaces-kill-buffers-close-workspace)

;; ==============================
;; Dired
;; ==============================

(use-package dired
  :straight nil
  :config
  (setq dired-recursive-copies 'always
  dired-recursive-deletes 'top
  dired-dwim-target t
  dired-use-ls-dired nil)
  (add-hook 'dired-mode-hook
      (lambda ()
        (dired-hide-details-mode t)))
  (evil-collection-define-key 'normal 'dired-mode-map
    ;; "h" 'dired-single-up-directory   # <=====
    ;; "l" 'dired-single-buffer         # <=====
    " " 'nil
    ))

;; ==============================
;; Browsers
;; ==============================

(use-package eww
  :straight nil
  :defer t
  :config
  (setq
   shr-use-fonts  nil                                ; No special fonts
   shr-use-colors nil                                ; No colors
   shr-indentation 2                                 ; Left-side margin
   shr-width 80                                      ; Fold text to 80 columns
   eww-auto-rename-buffer 'url                       ; open url in new buffer
   eww-download-directory
   (expand-file-name "~/Downloads/eww-downloads")    ; keeps eww downloads separate
   eww-use-external-browser-for-content-type
   "\\`\\(video/\\|audio\\)"                         ; On GNU/Linux check your mimeapps.list
   eww-search-prefix "https://duckduckgo.com/?q="))

;; ==============================
;; Shells and utilities
;; ==============================

(use-package eat
  :straight (:type git
             :host codeberg
             :repo "akib/emacs-eat"
             :files ("*.el" ("term" "term/*.el") "*.texi"
                     "*.ti" ("terminfo/e" "terminfo/e/*")
                     ("terminfo/65" "terminfo/65/*")
                     ("integration" "integration/*")
                     (:exclude ".dir-locals.el" "*-tests.el")))
  :init
  (setq eat-term-name "xterm-256color")
  :hook ((eshell-load . eat-eshell-mode)
         (eshell-load . eat-eshell-visual-command-mode)))

(use-package eshell-git-prompt
  :after eshell
  :config
  (eshell-git-prompt-use-theme 'powerline))

(use-package eshell
  :init
  (setq eshell-history-size 10000
        eshell-hist-ignoredups t
        eshell-error-if-no-glob t
        eshell-glob-case-insensitive t
        eshell-scroll-to-bottom-on-input t
        eshell-term-name "eat")
  ;; (setq eshell-aliases-file "~/.emacs.vertico/eshell/alias")
  :config
  (add-hook 'eshell-mode-hook
            (lambda ()
              (setenv "TERM" "xterm-256color")
              ;; (eshell/alias "ecs_exec_rt_rake" "eshell/ecs_exec_rt_rake $1")
              (eshell/alias "ecs-exec-rt-rake" "my/ecs-exec-rt-console")
              (eshell/alias "aws-set-creds" "my/aws-set-credentials")
              (define-key eshell-mode-map (kbd "C-d")
                          'my/eshell-quit-or-delete-char))))

(add-hook
 'eshell-mode-hook
 (lambda ()
   ;; Give this Eshell buffer its own external-process environment.
   (setq-local process-environment
               (copy-sequence process-environment))

   ;; GitHub CLI's interactive pager does not work reliably in Eshell.
   (setenv "GH_PAGER" "cat")

   ;; Avoid terminal formatting in output intended for buffers or files.
   (setenv "NO_COLOR" "1")

   ;; Do not inherit an externally configured forced-TTY setting.
   (setenv "GH_FORCE_TTY" nil)))

(defun my/eshell-quit-or-delete-char (arg)
  "Quits the eshell or deletes ARG (a char)."
  (interactive "p")
  (if (and (eolp) (looking-back eshell-prompt-regexp))
      (progn
        (eshell-life-is-too-much) ; Why not? (eshell/exit)
        (delete-window))
    (delete-forward-char arg)))

(defun my/eshell-here ()
  "Opens up a new shell in the directory associated with the current
buffer's file. The eshell is renamed to match that directory to make
multiple eshell windows easier."
  (interactive)
  (let* ((parent (if (buffer-file-name)
                     (file-name-directory (buffer-file-name))
                   default-directory))
         (height (/ (window-total-height) 3))
         (name   (car (last (split-string parent "/" t)))))
    (split-window-vertically (- height))
    (other-window 1)
    (eshell "new")
    (rename-buffer (concat "*eshell: " name "*"))
    (insert (concat "ls"))
    (eshell-send-input)))

;; (defun eshell/ecs_exec_rt_rake (task_name)
;;   "Run ECS exec rake command from Eshell."
;;   (let* ((region "eu-west-1")
;;          (cluster "internal-production")
;;          (container_name "running-tings")
;;          (command (format "bundle exec rake %s" task_name))
;;          (task_arns (shell-command-to-string
;;                      (format "aws ecs list-tasks --region %s --cluster %s --family %s --desired-status RUNNING --query 'taskArns' --output text"
;;                              region cluster container_name)))
;;          (task_arn (car (split-string task_arns))))
;;     (if (string-empty-p task_arn)
;;         (progn
;;           (message "No running tasks found for container: %s in cluster: %s" container_name cluster)
;;           nil)
;;       (shell-command
;;        (format "aws ecs execute-command --region %s --cluster %s --task %s --container %s --command '%s' --interactive"
;;                region cluster task_arn container_name command)))))

;; (defun eshell/ecs_exec_rt_console ()
;;   "Run ECS exec rake environment:console command from Eshell."
;;   (let* ((region "eu-west-1")
;;          (cluster "internal-production")
;;          (container-name "running-tings")
;;          (command "bundle exec rake environment:console")
;;          (interactive "--interactive")
;;          (aws-env (format "AWS_ACCESS_KEY_ID=%s AWS_SECRET_ACCESS_KEY=%s AWS_SESSION_TOKEN=%s"
;;                           (getenv "AWS_ACCESS_KEY_ID")
;;                           (getenv "AWS_SECRET_ACCESS_KEY")
;;                           (getenv "AWS_SESSION_TOKEN")))
;;          (task-arns (string-trim
;;                      (shell-command-to-string
;;                       (format "%s aws ecs list-tasks \
;;                                --region %s \
;;                                --cluster %s \
;;                                --family %s \
;;                                --desired-status RUNNING \
;;                                --query 'taskArns' \
;;                                --output text"
;;                               aws-env region cluster container-name))))
;;          (task-arn (if (string-match "\\(arn:aws:ecs:[^[:space:]]+\\)" task-arns)
;;                        (match-string 1 task-arns)
;;                      "")))
;;     (message "Raw task ARNs: %s" task-arns)
;;     (if (string-empty-p task-arn)
;;         (progn
;;           (message "No running tasks found for container: %s in cluster: %s" container-name cluster)
;;           nil)
;;       (message "Executing rake task on container: %s with task ARN: %s" container-name task-arn)
;;       (async-shell-command
;;        (format "%s aws ecs execute-command \
;;                 --region %s \
;;                 --cluster %s \
;;                 --task %s \
;;                 --container %s \
;;                 --command \"%s\" \
;;                 %s"
;;                aws-env region cluster task-arn container-name command interactive)))))

(defun my/ecs-exec-rt-console ()
  "Run ECS exec rake environment:console command from Eshell using a comint buffer."
  (interactive)
  (let* ((region "eu-west-1")
         (cluster "internal-production")
         (container-name "running-tings")
         (command "bundle exec rake environment:console")
         (interactive-flag "--interactive")
         (buffer-name "*ecs-pry*")

         ;; AWS credentials from environment variables
         (aws-env (format "AWS_ACCESS_KEY_ID=%s AWS_SECRET_ACCESS_KEY=%s AWS_SESSION_TOKEN=%s"
                          (getenv "AWS_ACCESS_KEY_ID")
                          (getenv "AWS_SECRET_ACCESS_KEY")
                          (getenv "AWS_SESSION_TOKEN")))

         ;; Retrieve the running task ARN
         (task-arns (string-trim
                     (shell-command-to-string
                      (format "%s aws ecs list-tasks \
                               --region %s \
                               --cluster %s \
                               --family %s \
                               --desired-status RUNNING \
                               --query 'taskArns' \
                               --output text"
                              aws-env region cluster container-name))))
         (task-arn (if (string-match "\\(arn:aws:ecs:[^[:space:]]+\\)" task-arns)
                       (match-string 1 task-arns)
                     "")))

    ;; Display retrieved task ARNs for debugging
    (message "Raw task ARNs: %s" task-arns)

    ;; Check if task ARN was found
    (if (string-empty-p task-arn)
        (progn
          (message "No running tasks found for container: %s in cluster: %s" container-name cluster)
          nil)
      (let ((ecs-command (format "%s aws ecs execute-command \
                                   --region %s \
                                   --cluster %s \
                                   --task %s \
                                   --container %s \
                                   --command \"%s\" \
                                   %s"
                                 aws-env region cluster task-arn container-name command interactive-flag)))

        ;; Create a comint buffer and run the command
        (with-current-buffer (get-buffer-create buffer-name)
          (unless (comint-check-proc (current-buffer))
            (make-comint-in-buffer "ecs-pry" (current-buffer) "sh" nil "-c" ecs-command))
          (display-buffer (current-buffer)))

        (message "Connected to ECS Pry session on container: %s" container-name)))))

(defun my/aws-set-credentials ()
  "Prompt to paste AWS credentials and set them in the environment."
  (interactive)
  (let ((input (read-string "Paste AWS credentials: ")))
    (when (string-match "export AWS_ACCESS_KEY_ID=\"\\(.*?\\)\"" input)
      (setenv "AWS_ACCESS_KEY_ID" (match-string 1 input)))
    (when (string-match "export AWS_SECRET_ACCESS_KEY=\"\\(.*?\\)\"" input)
      (setenv "AWS_SECRET_ACCESS_KEY" (match-string 1 input)))
    (when (string-match "export AWS_SESSION_TOKEN=\"\\(.*?\\)\"" input)
      (setenv "AWS_SESSION_TOKEN" (match-string 1 input))))
  (message "AWS credentials set!"))

(set-register ?e (cons 'file "~/.emacs.vertico/init.el"))
(set-register ?z (cons 'file "~/.zshrc"))
(set-register ?g (cons 'file "~/Documents/org/general.org"))
(set-register ?m (cons 'file "/Users/timmillar/Documents/org/roam/mysticism-and-philosophy/mystical-reading-plan-6-months.org"))
(set-register ?n (cons 'file "~/Documents/org/notes.org"))
(set-register ?p (cons 'file "/Users/timmillar/Documents/org/roam/geopolitics/reading-plan/twelve-month-geopolitics-mysticism-reading-rule.org"))
(set-register ?a (cons 'file "~/Documents/org/roam/ai/ai-learning-loop.org"))
(set-register ?d (cons 'file "~/Downloads"))

;; ==============================
;; Magit
;; ==============================

(use-package magit
  :commands (magit-status magit-blame)
  :config
  ;; (setq magit-completing-read-function 'ivy-completing-read)
  ;; (setq magit-refs-local-branch-format "%4c %-25n %h %U%m\n")
  (magit-wip-mode 1))

(use-package git-timemachine
  :commands (git-timemachine-toggle)
  :config
  (evil-make-overriding-map git-timemachine-mode-map 'normal)
  (add-hook 'git-timemachine-mode-hook #'evil-normalize-keymaps))

(setq ediff-window-setup-function 'ediff-setup-windows-plain)
(setq ediff-split-window-function 'split-window-horizontally)
(setq ediff-keep-variants nil)

;; ============================================================
;; Difftastic
;; ============================================================

(use-package difftastic
  :defer t

  :init

  (defun my/difftastic-display-buffer (buffer _width)
    "Display and select the difftastic result buffer."
    (pop-to-buffer buffer))

  (defun my/difftastic-no-background (face &rest _)
    "Preserve ANSI faces without adding theme backgrounds."
    face)

  :config

  ;; Automatically display the completed diff.
  (setq difftastic-display-buffer-function
        #'my/difftastic-display-buffer)

  ;; Prefer working-tree files over historical HEAD blobs.
  (setq difftastic-diff-visit-avoid-head-blob t)

  ;; Preserve foreground colours and remove intrusive backgrounds.
  (setq difftastic-highlight-alist nil)

  (advice-add 'difftastic--ansi-color-add-background
              :override
              #'my/difftastic-no-background)

  ;; Resolve Evil keybinding conflicts.
  (evil-define-key 'normal difftastic-mode-map
    (kbd "]c")    #'difftastic-next-chunk
    (kbd "[c")    #'difftastic-previous-chunk
    (kbd "]f")    #'difftastic-next-file
    (kbd "[f")    #'difftastic-previous-file
    (kbd "RET")   #'difftastic-diff-visit-file
    (kbd "C-RET") #'difftastic-diff-visit-worktree-file
    (kbd "gr")    #'difftastic-rerun))


;; Native Magit integration.

(use-package difftastic-bindings
  :straight nil
  :after magit
  :config
  (difftastic-bindings-mode 1))


;; ============================================================
;; Branch and file review commands
;; ============================================================

(defun my/difftastic-review-branch (base)
  "Review committed changes introduced since merging with BASE."
  (interactive
   (progn
     (require 'magit)
     (list (magit-read-branch-or-commit "Review against"))))

  (require 'difftastic)

  (let ((root (magit-toplevel)))
    (unless root
      (user-error "Not inside a Git repository"))

    (let ((default-directory root))
      (difftastic-git-diff-range
       (concat base "...HEAD")
       nil
       nil))))

(defun my/difftastic-review-file (base)
  "Review committed changes to the current file against BASE."
  (interactive
   (progn
     (require 'magit)
     (unless buffer-file-name
       (user-error "Current buffer is not visiting a file"))
     (list (magit-read-branch-or-commit "Review against"))))

  (require 'difftastic)

  (unless buffer-file-name
    (user-error "Current buffer is not visiting a file"))

  (let ((root (magit-toplevel)))
    (unless root
      (user-error "Not inside a Git repository"))

    (let ((default-directory root)
          (file (file-relative-name buffer-file-name root)))
      (difftastic-git-diff-range
       (concat base "...HEAD")
       nil
       (list file)))))

;; ============================================================
;; Diff Review
;; ============================================================

(use-package diff-review
  :straight (:host github
             :repo "xiaoxinghu/diff-review")

  :commands (diff-review
             diff-review-branch
             diff-review-find-file
             diff-review-magit-commits
             diff-review-magit-mode)

  :custom

  ;; Review layout.
  (diff-review-sidebar t)
  (diff-review-sidebar-side 'left)
  (diff-review-sidebar-width 40)

  ;; Preserve the normal source-reading environment.
  (diff-review-context 5)
  (diff-review-inline-removed t)
  (diff-review-tint-added nil)
  (diff-review-tint-removed t)
  (diff-review-fringe 'left)

  ;; File-buffer commands.
  (diff-review-command-prefix "C-c _")

  ;; Built-in Evil integration.
  (diff-review-evil-keys t)

  :hook
  ((diff-review-mode diff-review-sidebar-mode)
   . hl-line-mode)

  :init

  (with-eval-after-load 'magit
    (diff-review-magit-mode 1)))

;; (with-eval-after-load 'diff-review
;;   (evil-define-minor-mode-key
;;     'normal 'diff-review-file-mode
;;     "]c" #'diff-review-next-hunk
;;     "[c" #'diff-review-previous-hunk
;;     "zv" #'diff-review-viewed-and-next
;;     "zf" #'diff-review-toggle-focus
;;     "zd" #'diff-review-toggle-inline-removed
;;     "gl" #'diff-review-overview))

;; ==============================
;; editing
;; ==============================

(use-package smartparens
  :diminish smartparens-mode)

(use-package smartparens-config
  :straight nil
  :init
  (smartparens-global-mode t)
  (smartparens-global-strict-mode t)
  (show-smartparens-global-mode t))

;; (use-package evil-cleverparens
;;   :after (evil smartparens)
;;   :init
;;   (add-hook 'smartparens-enabled-hook #'evil-cleverparens-mode))

(use-package evil-smartparens
  :diminish evil-smartparen-mode
  :after (evil smartparens)
  :init
  (add-hook 'smartparens-enabled-hook #'evil-smartparens-mode))

;; ==============================
;; snippets
;; ==============================
(use-package yasnippet
  :diminish yas-minor-mode
  :config
  (yas-global-mode 1))

(use-package yasnippet-snippets
  :after yasnippet)

(use-package react-snippets
  :straight (react-snippets
             :type git
             :host github
             :repo "johnmastro/react-snippets.el"
             :files (:defaults "snippets"))
  :after yasnippet)

(use-package consult-yasnippet
  :after yasnippet)

;; ==============================
;; Writing
;; ==============================

(use-package writeroom-mode
  :defer t)

(use-package olivetti
  :straight t
  :commands (olivetti-mode)
  :custom
  (olivetti-body-width 110))

(tyrant-def
  "z"  '(:ignore t :which-key "zen/focus")
  "zz" '(olivetti-mode :which-key "olivetti")
  "zw" '(writeroom-mode :which-key "writeroom")
  "zv" '(visual-fill-column-mode :which-key "visual-fill-column"))

;; ==============================
;; Software Development / Programming General
;; ==============================

(add-hook 'prog-mode-hook
          (lambda ()
            (setq indent-tabs-mode nil)
            (setq tab-width 2)))

(use-package add-node-modules-path
  :hook ((js-ts-mode tsx-ts-mode typescript-ts-mode json-ts-mode)
         . add-node-modules-path))

;; ==============================
;; flycheck
;; ==============================

(use-package flycheck
  :after add-node-modules-path
  :init
  (global-flycheck-mode)
  :config
  (setq flycheck-shellcheck-shell 'bash))

(with-eval-after-load 'flycheck
  (defun my/flycheck-chain-lsp-to-eslint ()
    (when (flycheck-valid-checker-p 'lsp)
      (flycheck-add-next-checker 'lsp '(warning . javascript-eslint))))
  (my/flycheck-chain-lsp-to-eslint)
  (with-eval-after-load 'lsp-mode
    (my/flycheck-chain-lsp-to-eslint)))

;; flycheck debugging functions
;; ==============================
(defun my/--expand-tilde (path)
  (if (and path (string-prefix-p "~" path))
      (expand-file-name path)
    path))

(defun my/eslint--exec ()
  (let ((exe (or (bound-and-true-p flycheck-javascript-eslint-executable)
                 (executable-find "eslint_d")
                 (executable-find "eslint")
                 (user-error "No eslint/eslint_d found"))))
    (my/--expand-tilde exe)))

(defun my/project-root-or-default ()
  (or (when-let ((pr (project-current))) (project-root pr))
      default-directory))

(defun my/eslint--file-arg ()
  "File arg for ESLint: relative to project root (works in containers)."
  (unless buffer-file-name (user-error "Buffer not visiting a file"))
  (let* ((root (file-truename (my/project-root-or-default)))
         (file (file-truename buffer-file-name)))
    (if (string-prefix-p root file)
        (file-relative-name file root)
      ;; fall back if not in project
      buffer-file-name)))

(defun my/eslint-version ()
  (interactive)
  (let* ((exe (my/eslint--exec))
         (cmd (format "%s --version" (shell-quote-argument exe))))
    (compilation-start cmd 'compilation-mode (lambda (_) "*eslint-version*"))))

(defun my/eslint-print-config ()
  (interactive)
  (let* ((exe (my/eslint--exec))
         (file (my/eslint--file-arg))
         (cmd (format "%s --print-config %s"
                      (shell-quote-argument exe)
                      (shell-quote-argument file))))
    (compilation-start cmd 'compilation-mode (lambda (_) "*eslint-print-config*"))))

(defun my/eslint-config-trace ()
  (interactive)
  (let* ((exe (my/eslint--exec))
         (file (my/eslint--file-arg))
         (process-environment (cons "DEBUG=eslint:config:*" process-environment))
         (cmd (format "%s --print-config %s"
                      (shell-quote-argument exe)
                      (shell-quote-argument file))))
    (compilation-start cmd 'compilation-mode (lambda (_) "*eslint-config-trace*"))))

;; select right node version
;; ==============================
;; (require 'seq)

;; (defun my/closest-node-bin (exe &optional start-dir)
;;   "Return the closest node_modules/.bin/EXE from START-DIR upward, or nil."
;;   (let* ((dir (file-truename (or start-dir
;;                                  (when-let ((pr (project-current))) (project-root pr))
;;                                  default-directory)))
;;          (root (locate-dominating-file dir "node_modules/.bin"))
;;          (candidate (and root (expand-file-name (concat "node_modules/.bin/" exe) root))))
;;     (when (and candidate (file-exists-p candidate)) candidate)))

;; (defun my/flat-config-present-p (&optional start-dir)
;;   "Non-nil if a flat ESLint config exists at/above START-DIR."
;;   (let* ((dir (file-truename (or start-dir default-directory)))
;;          (root (or (when-let ((pr (project-current))) (project-root pr)) dir)))
;;     (seq-some (lambda (n) (file-exists-p (expand-file-name n root)))
;;               '("eslint.config.js" "eslint.config.mjs" "eslint.config.cjs"))))

;; (defun my/js-pick-eslint ()
;;   "Prefer project-local eslint(_d); only add --no-eslintrc for flat config."
;;   (let* ((dir (or (when-let ((pr (project-current))) (project-root pr)) default-directory))
;;          ;; Prefer local > global
;;          (exe (or (my/closest-node-bin "eslint_d" dir)
;;                   (my/closest-node-bin "eslint" dir)
;;                   (executable-find "eslint_d")
;;                   (executable-find "eslint"))))
;;     (setq-local flycheck-javascript-eslint-executable exe)
;;     ;; Only forbid .eslintrc when a flat config exists
;;     (setq-local flycheck-javascript-eslint-args
;;                 (when (my/flat-config-present-p dir) '("--no-eslintrc")))
;;     ;; no container path rewriting on host
;;     (setq-local flycheck-substitute-paths nil)))

;; ;; Ensure node_modules/.bin is on PATH, then pick eslint (picker runs *after*)
;; (dolist (h '(js-ts-mode-hook tsx-ts-mode-hook typescript-ts-mode-hook json-ts-mode-hook))
;;   (add-hook h #'my/js-pick-eslint 'append))
;; run after add-node-modules-path
;; ==============================

(require 'seq)

;; select right eslint version
;; ==============================
(defcustom my/eslint-prefer-container 'when-running
  "Prefer docker wrapper in dockerized repos."
  :type '(choice (const always) (const when-running) (const never)))

(defun my/docker-project-root-p (&optional dir)
  (let* ((d (file-truename (or dir default-directory)))
         (root (or (when-let ((pr (project-current nil d))) (project-root pr)) d)))
    (seq-some (lambda (n) (file-exists-p (expand-file-name n root)))
              '("docker-compose.yml" "docker-compose.yaml" "compose.yml" "compose.yaml"))))

(defun my/docker-service-running-p (&optional service)
  (eq 0 (call-process "bash" nil nil nil "-lc"
                      (format "docker compose ps -q %s 2>/dev/null | grep -q ." (or service "web")))))

(defun my/closest-node-bin (exe &optional dir)
  (let* ((d (file-truename (or dir default-directory)))
         (root (or (when-let ((pr (project-current nil d))) (project-root pr)) d))
         (p (expand-file-name (concat "node_modules/.bin/" exe) root)))
    (when (file-exists-p p) p)))

(defun my/flat-config-present-p (&optional dir)
  (let* ((d (file-truename (or dir default-directory)))
         (root (or (when-let ((pr (project-current nil d))) (project-root pr)) d)))
    (seq-some (lambda (n) (file-exists-p (expand-file-name n root)))
              '("eslint.config.js" "eslint.config.mjs" "eslint.config.cjs"))))

(defun my/js-pick-eslint ()
  "Order: container > project eslint(_d) > global. Also set env/path mapping."
  (let* ((d (file-truename (or (and (project-current) (project-root (project-current))) default-directory)))
         (wrapper (expand-file-name "~/bin/eslint-in-docker"))
         (docker-ok (and (file-exists-p wrapper) (my/docker-project-root-p d)
                         (pcase my/eslint-prefer-container
                           ('always t) ('when-running (my/docker-service-running-p "web")))))
         (exe (or (and docker-ok wrapper)
                  (my/closest-node-bin "eslint_d" d)
                  (my/closest-node-bin "eslint" d)
                  (executable-find "eslint_d")
                  (executable-find "eslint"))))
    (setq-local flycheck-javascript-eslint-executable exe)
    ;; Only add --no-eslintrc for flat-config projects
    (setq-local flycheck-javascript-eslint-args (when (my/flat-config-present-p d) '("--no-eslintrc")))
    ;; Node tools on PATH
    (when (fboundp 'add-node-modules-path) (add-node-modules-path))
    ;; Container extras
    (if (and docker-ok (string= exe wrapper))
        (let ((host-root (directory-file-name d)))
          (setq-local process-environment
                      (append (list "ESLINT_SERVICE=web"
                                    "ESLINT_WORKDIR=/usr/src/app"
                                    (concat "HOST_ROOT=" host-root))
                              process-environment))
          (setq-local flycheck-substitute-paths (list (cons "/usr/src/app" host-root))))
      (setq-local flycheck-substitute-paths nil))))

(dolist (h '(js-mode-hook js-ts-mode-hook tsx-ts-mode-hook typescript-ts-mode-hook json-ts-mode-hook))
  (add-hook h #'my/js-pick-eslint 'append))

(defun my/eslint-toggle-container ()
  (interactive)
  (setq-local my/eslint-prefer-container
              (if (eq my/eslint-prefer-container 'never) 'always 'never))
  (message "my/eslint-prefer-container → %s" my/eslint-prefer-container)
  (my/js-pick-eslint)
  (flycheck-buffer))
;; ==============================

;; select right rubocop version
;; ==============================
(defun my/project-root ()
  (file-truename (or (when-let ((pr (project-current))) (project-root pr)) default-directory)))

(defun my/docker-project-root-p (root)
  (seq-some (lambda (n) (file-exists-p (expand-file-name n root)))
            '("docker-compose.yml" "docker-compose.yaml" "compose.yml" "compose.yaml")))

(defun my/docker-service-running-p (root &optional service)
  (eq 0 (call-process "bash" nil nil nil "-lc"
                      (format "cd %s && docker compose ps -q %s 2>/dev/null | grep -q ."
                              (shell-quote-argument root) (or service "web")))))

(defun my/docker-rubocop-present-p (root &optional service workdir)
  (eq 0 (call-process "bash" nil nil nil "-lc"
                      (format "cd %s && docker compose exec -T -w %s %s bash -lc 'bundle exec rubocop -v >/dev/null 2>&1'"
                              (shell-quote-argument root) (or workdir "/usr/src/app") (or service "web")))))

(defun my/closest-rubocop (root)
  "Prefer bin/rubocop binstub, else rubocop in PATH."
  (let* ((binstub (expand-file-name "bin/rubocop" root)))
    (cond
     ((file-exists-p binstub) binstub)
     (t (executable-find "rubocop")))))

(defun my/ruby-pick-rubocop ()
  "Pick RuboCop: container > project bin/rubocop > global.
Also wire env + path mapping for container runs."
  (let* ((root (my/project-root))
         (wrapper (expand-file-name "~/bin/rubocop-in-docker"))
         (dockerized (my/docker-project-root-p root))
         (container-ok (and dockerized (file-exists-p wrapper)
                            (my/docker-service-running-p root "web")
                            (my/docker-rubocop-present-p root "web" "/usr/src/app")))
         (exe (or (and container-ok wrapper)
                  (my/closest-rubocop root))))

    ;; Point Flycheck's RuboCop checker at our chosen executable
    (setq-local flycheck-ruby-rubocop-executable exe)

    ;; Container extras: env + path mapping so errors attach to host buffers
    (if (and container-ok (string= exe wrapper))
        (let ((host-root (directory-file-name root)))
          (setq-local process-environment
                      (append (list "RUBY_SERVICE=web"
                                    "RUBY_WORKDIR=/usr/src/app"
                                    (concat "HOST_ROOT=" host-root))
                              process-environment))
          ;; make sure container paths map back to host for Flycheck
          (setq-local flycheck-substitute-paths (list (cons "/usr/src/app" host-root))))
      (setq-local flycheck-substitute-paths nil))))

(add-hook 'ruby-mode-hook    #'my/ruby-pick-rubocop)
(add-hook 'ruby-ts-mode-hook #'my/ruby-pick-rubocop)
;; ==============================

;; ==============================
;; general dev stuff
;; ==============================

(use-package direnv
  :config
  (direnv-mode))

(use-package apheleia
  :init
  (setq apheleia-mode-alist
        '((js-ts-mode . prettier)
          (tsx-ts-mode . prettier)
          (typescript-ts-mode . prettier) ; or biome
          (js-mode . prettier)
          (ruby-ts-mode . rubocop)        ; or standardrb
          (elixir-ts-mode . mix-format)   ; mix format
          (python-mode . black)
          (sql-mode . pgformatter)))
  :config (apheleia-global-mode +1))

(use-package pgsql
  :straight (:host github
             :repo "LuciusChen/pgsql.el")
  :defer t)

(use-package sqlformat
  :hook (sql-mode . sqlformat-on-save-mode)
  :init (setq sqlformat-command 'pgformatter
              sqlformat-args '("-s2" "-g")))

(use-package clutch
  :straight (:host github
             :repo "LuciusChen/clutch")
  :commands (clutch-mode
             clutch-query-console
             clutch-query-sqlite-file)
  :config
  (add-to-list
   'clutch-connection-alist
   '("pgexercises"
     . (:backend pg
        :host "127.0.0.1"
        :port 5432
        :user "timmillar"
        :database "exercises"))))

(use-package sql
  :straight nil
  :commands (sql-postgres
             sql-connect
             sql-sqlite)
  :custom
  (sql-product 'postgres)
  :config
  (let ((prefix
         (string-trim
          (shell-command-to-string
           "brew --prefix postgresql@14"))))
    (setq sql-postgres-program
          (expand-file-name "bin/psql" prefix)))

  (add-to-list
   'sql-connection-alist
   '("pgexercises"
     (sql-product 'postgres)
     (sql-server "127.0.0.1")
     (sql-port 5432)
     (sql-user "timmillar")
     (sql-database "exercises"))))

;; ==============================
;; lsp mode
;; lsp-mode for language server integration
;; ==============================

(defun my/solargraph-compose-file (root)
  "Find a Docker Compose file at ROOT."
  (seq-some
   (lambda (name)
     (let ((path (expand-file-name name root)))
       (when (file-exists-p path) path)))
   '("compose.yaml" "compose.yml"
     "docker-compose.yaml" "docker-compose.yml")))

(defun my/docker-solargraph-present-p (root)
  "Return non-nil when Solargraph works in ROOT's web service."
  (let ((default-directory root))
    (and (executable-find "docker")
         (my/docker-service-running-p root "web")
         (eq 0
             (call-process
              "docker" nil nil nil
              "compose" "exec" "-T" "-w" "/usr/src/app"
              "web" "bundle" "exec" "solargraph" "--version")))))

(defun my/closest-solargraph (root)
  "Find a project binstub or Solargraph executable on PATH."
  (let ((binstub (expand-file-name "bin/solargraph" root)))
    (cond
     ((file-executable-p binstub) binstub)
     ((executable-find "solargraph")))))

(defun my/solargraph-command (root)
  "Resolve the Solargraph command for ROOT, or nil."
  (let ((default-directory root))
    (cond
     ((and (my/solargraph-compose-file root)
           (my/docker-solargraph-present-p root))
      '("docker" "compose" "exec" "-T"
        "-w" "/usr/src/app"
        "web" "bundle" "exec" "solargraph" "stdio"))

     ((my/closest-solargraph root)
      (list (my/closest-solargraph root) "stdio"))

     (t nil))))

(defun my/solargraph-root (&optional filename)
  "Find the project root associated with FILENAME."
  (let ((default-directory
         (if filename
             (file-name-directory (expand-file-name filename))
           default-directory)))
    (my/project-root)))

(use-package lsp-mode
  :hook
  ((ruby-mode . lsp-deferred)
   (python-mode . lsp-deferred)
   (js-mode . lsp-deferred)
   ;; (sql-mode . lsp-deferred)
   (ruby-ts-mode       . lsp-deferred)
   (python-ts-mode     . lsp-deferred)
   (js-ts-mode         . lsp-deferred)
   (typescript-ts-mode . lsp-deferred)
   (tsx-ts-mode        . lsp-deferred)
   )
  :commands lsp lsp-deferred
  :init
  ;; Enable LSP features
  (setq lsp-keymap-prefix "C-c l")
  (setq lsp-enable-file-watchers nil) ;; Optional: Disable file watchers for large projects
  (setq lsp-solargraph-multi-root nil)
  :config
  (add-to-list 'lsp-disabled-clients 'copilot-ls)
  (add-hook 'lsp-mode-hook #'lsp-enable-which-key-integration)
  (setq read-process-output-max (* 1024 1024)) ;; 1mb
  ;; Configure Ruby language server
  (setq lsp-solargraph-use-bundler nil
        lsp-solargraph-diagnostics t)
  (setq lsp-completion-provider :none
        lsp-idle-delay 0.0
        lsp-enable-snippet t)
  (setq lsp-prefer-flymake nil))

(with-eval-after-load 'lsp-solargraph
  (let ((ruby-activation (lsp-activate-on "ruby")))
    (lsp-register-client
     (make-lsp-client
      :server-id 'ruby-ls
      :priority -1
      :multi-root nil

      :activation-fn
      (lambda (&rest args)
        (and (apply ruby-activation args)
             (my/solargraph-command
              (my/solargraph-root (car args)))))

      :new-connection
      (lsp-stdio-connection
       (lambda ()
         (or (my/solargraph-command
              (my/solargraph-root))
             (error "Solargraph unavailable for project"))))

      :library-folders-fn
      (lambda (_workspace)
        lsp-solargraph-library-directories)

      :initialized-fn
      (lambda (workspace)
        (with-lsp-workspace workspace
          (lsp--set-configuration
           (lsp-configuration-section "solargraph"))))))))

;; Optional: Use `lsp-ui` for better UI integrations
(use-package lsp-ui
  :commands lsp-ui-mode
  :config
  (setq lsp-ui-sideline-enable t
        lsp-ui-peek-enable t
        lsp-ui-doc-enable t))

(use-package lsp-treemacs
  :after lsp-mode)

(with-eval-after-load 'lsp-mode
  (define-key goto-map (kbd "h") #'lsp-treemacs-call-hierarchy))

;; ==============================
;; treesitter stuff
;; ==============================

(use-package treesit
  :straight nil
  :init
  (setq treesit-language-source-alist
        '((bash        "https://github.com/tree-sitter/tree-sitter-bash")
          (css         "https://github.com/tree-sitter/tree-sitter-css")
          (dockerfile  "https://github.com/camdencheek/tree-sitter-dockerfile")
          (elixir      "https://github.com/elixir-lang/tree-sitter-elixir")
          (heex        "https://github.com/phoenixframework/tree-sitter-heex")
          (html        "https://github.com/tree-sitter/tree-sitter-html")
          (javascript  "https://github.com/tree-sitter/tree-sitter-javascript")
          (json        "https://github.com/tree-sitter/tree-sitter-json")
          (markdown    "https://github.com/ikatyang/tree-sitter-markdown")
          (python      "https://github.com/tree-sitter/tree-sitter-python")
          (ruby        "https://github.com/tree-sitter/tree-sitter-ruby")
          (sql         "https://github.com/DerekStride/tree-sitter-sql")
          (toml        "https://github.com/tree-sitter/tree-sitter-toml")
          (typescript  "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
          (tsx         "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
          (yaml        "https://github.com/ikatyang/tree-sitter-yaml"))))

(use-package treesit-auto
  :custom
  (treesit-auto-install 'prompt)
  :config
  (global-treesit-auto-mode -1))

;; 2) Emulate Emacs 29 and remap ONLY the modes you actually care about.
;;    This avoids per-visit “ready?” checks across every possible language.
(setq major-mode-remap-alist
      '((ruby-mode        . ruby-ts-mode)
        (js-mode          . js-ts-mode)
        (typescript-mode  . typescript-ts-mode)
        ;; If you used rjsx-mode or jsx via js-mode, route .jsx to js-ts-mode:
        ;; (add-to-list 'auto-mode-alist '("\\.jsx\\'" . js-ts-mode))
        ;; TSX files:
        ;; Emacs 30 uses tsx-ts-mode; make sure .tsx goes there:
        ;; (add-to-list 'auto-mode-alist '("\\.tsx\\'" . tsx-ts-mode))
        (python-mode      . python-ts-mode)
        (json-mode        . json-ts-mode)
        (css-mode         . css-ts-mode)
        (yaml-mode        . yaml-ts-mode)
        (html-mode        . html-ts-mode)))

;; Optional: make font-lock cheaper in -ts modes you do use.
(setq treesit-font-lock-level 2)

;; Optional: make first paint faster while you’re still moving around
(setq jit-lock-defer-time 0.05
      jit-lock-stealth-time 1)

(global-so-long-mode 1)

(use-package evil-textobj-tree-sitter
  :after evil
  :config
  ;; Methods/functions
  (define-key evil-outer-text-objects-map "f"
              (evil-textobj-tree-sitter-get-textobj "function.outer"))
  (define-key evil-inner-text-objects-map "f"
              (evil-textobj-tree-sitter-get-textobj "function.inner"))
  ;; Classes/modules
  (define-key evil-outer-text-objects-map "c"
              (evil-textobj-tree-sitter-get-textobj "class.outer"))
  (define-key evil-inner-text-objects-map "c"
              (evil-textobj-tree-sitter-get-textobj "class.inner"))
  ;; Blocks (do…end / {…})
  (define-key evil-outer-text-objects-map "b"
              (evil-textobj-tree-sitter-get-textobj "block.outer"))
  (define-key evil-inner-text-objects-map "b"
              (evil-textobj-tree-sitter-get-textobj "block.inner"))
  (define-key evil-outer-text-objects-map "a"
              (evil-textobj-tree-sitter-get-textobj ("conditional.outer" "loop.outer" "block.outer" "function.outer")))
  (define-key evil-inner-text-objects-map "a"
              (evil-textobj-tree-sitter-get-textobj ("conditional.inner" "loop.inner" "block.inner" "function.inner")))
  ;; Goto start of next function
  (define-key evil-normal-state-map
              (kbd "]f")
              (lambda ()
                (interactive)
                (evil-textobj-tree-sitter-goto-textobj "function.outer")))
  ;; Goto start of previous function
  (define-key evil-normal-state-map
              (kbd "[f")
              (lambda ()
                (interactive)
                (evil-textobj-tree-sitter-goto-textobj "function.outer" t)))
  ;; Goto end of next function
  (define-key evil-normal-state-map
              (kbd "]F")
              (lambda ()
                (interactive)
                (evil-textobj-tree-sitter-goto-textobj "function.outer" nil t)))
  ;; Goto end of previous function
  (define-key evil-normal-state-map
              (kbd "[F")
              (lambda ()
                (interactive)
                (evil-textobj-tree-sitter-goto-textobj "function.outer" t t))))

;; Combobulate on supported modes (JS/TS/TSX/HTML/JSON/YAML/TOML/Go, etc.)
(use-package combobulate
  :straight (combobulate :type git :host github :repo "mickeynp/combobulate" :files ("*.el"))
  :custom (combobulate-key-prefix "C-c o")
  :hook (;; Start only for the languages you actually use with TS
         (js-ts-mode         . my/combobulate-idle)
         (tsx-ts-mode        . my/combobulate-idle)
         (typescript-ts-mode . my/combobulate-idle)
         (json-ts-mode       . my/combobulate-idle)
         (html-ts-mode       . my/combobulate-idle)
         (css-ts-mode        . my/combobulate-idle)
         (yaml-ts-mode       . my/combobulate-idle)
         (ruby-ts-mode       . my/combobulate-idle)))

(defun my/combobulate-idle ()
  (run-with-idle-timer 0.6 nil (lambda () (when (derived-mode-p 'prog-mode) (combobulate-mode 1)))))

;; --- Evil-style bindings for common structural edits ------------------------
;; Use concrete command symbols where public; fall back to sending the default keys
;; Combobulate defaults (as of now):
;;   C-M-n / C-M-p  : next/prev sibling
;;   M-N / M-P      : drag node down/up
;;   M-<right>      : splice outer (“vanish parent”)
;;   M-h            : expand node selection (à la expand-region)
(defun my/combobulate-sibling-next () (interactive) (execute-kbd-macro (kbd "C-M-n")))
(defun my/combobulate-sibling-prev () (interactive) (execute-kbd-macro (kbd "C-M-p")))
(defun my/combobulate-drag-down   () (interactive) (execute-kbd-macro (kbd "M-N")))
(defun my/combobulate-drag-up     () (interactive) (execute-kbd-macro (kbd "M-P")))
(defun my/combobulate-splice-outer() (interactive) (execute-kbd-macro (kbd "M-<right>")))
(defun my/combobulate-expand      () (interactive) (execute-kbd-macro (kbd "M-h")))

;; If available in your checkout, prefer the public commands directly:
(when (fboundp 'combobulate-drag-up)   (defalias 'my/combobulate-drag-up   #'combobulate-drag-up))
(when (fboundp 'combobulate-drag-down) (defalias 'my/combobulate-drag-down #'combobulate-drag-down))
;; Expand region is typically `combobulate-mark-node-dwim`:
(when (fboundp 'combobulate-mark-node-dwim) (defalias 'my/combobulate-expand #'combobulate-mark-node-dwim))

;; Evil bindings (normal/visual)
(with-eval-after-load 'evil
  (define-key evil-normal-state-map (kbd "]e") #'my/combobulate-sibling-next)
  (define-key evil-normal-state-map (kbd "[e") #'my/combobulate-sibling-prev)
  (define-key evil-visual-state-map (kbd "]e") #'my/combobulate-sibling-next)
  (define-key evil-visual-state-map (kbd "[e") #'my/combobulate-sibling-prev)

  (define-key evil-normal-state-map (kbd "]E") #'my/combobulate-drag-down)
  (define-key evil-normal-state-map (kbd "[E") #'my/combobulate-drag-up)
  (define-key evil-visual-state-map (kbd "]E") #'my/combobulate-drag-down)
  (define-key evil-visual-state-map (kbd "[E") #'my/combobulate-drag-up)

  (define-key evil-normal-state-map (kbd "gS")  #'my/combobulate-splice-outer) ; “splice (vanish parent)”
  (define-key evil-visual-state-map (kbd "gS")  #'my/combobulate-splice-outer)
  (define-key evil-normal-state-map (kbd "g=")  #'my/combobulate-expand) ; expand selection
  (define-key evil-visual-state-map (kbd "g=")  #'my/combobulate-expand))

;; ==============================
;; Code Nav
;; ==============================
;; Use built-in project.el safely (zero-arg wrapper for Citre)
(defun my/citre-project-root ()
  "Return current project root directory or nil."
  (when-let ((pr (project-current)))          ; or (project-current t) if you want an error when not in a project
    (if (fboundp 'project-root)               ; Emacs 28+
        (expand-file-name (project-root pr))
      (expand-file-name (car (project-roots pr))))))

;; Make Emacs aware of already-built global-cache tags (in case you
;; rebuild them outside Emacs, e.g., via a git hook).
(defun my/citre--global-cache-tags-path (root)
  ;; Citre encodes absolute paths by replacing "/" with "!" and wrapping with "!".
  (let* ((enc (replace-regexp-in-string "/" "!" (directory-file-name root)))
         (base (expand-file-name (format "!%s!.tags" enc) "~/.cache/tags")))
    base))

(defun my/citre-register-global-tags ()
  (when-let* ((root (my/citre-project-root))
              (tags (my/citre--global-cache-tags-path root)))
    (when (file-exists-p tags)
      (add-to-list 'citre-tags-file-alist (cons root tags)))))

(use-package citre
  :straight (citre :type git :host github :repo "universal-ctags/citre")
  :init
  ;; Recommended defaults (keymaps, peek UI, etc.)
  (require 'citre-config)
  :custom
  ;; Use built-in project.el roots (magit/git works too)
  (setq citre-project-root-function #'my/citre-project-root)
  :hook ((prog-mode . citre-mode))  ; this enables xref + CAPF
  :config
  ;; Prefer Citre for xref; keep dumb-jump as a fallback
  (setq xref-backend-functions
        (delete-dups
         (append (list #'citre-xref-backend
                       #'dumb-jump-xref-activate)
                 xref-backend-functions)))
  (setq citre-default-create-tags-file-location 'global-cache)

  (add-hook 'citre-mode-hook #'my/citre-register-global-tags)
  ;; Handy: build/update tags quickly
  ;; M-x citre-update-this-tags-file (per project)
  )

;; Xref with nice Consult UI + ripgrep engine
(use-package xref
  :custom
  (xref-search-program 'ripgrep)
  (xref-show-definitions-function #'consult-xref)
  :config
  (with-eval-after-load 'xref
    (add-hook 'xref--xref-buffer-mode-hook
              (lambda () (when (bound-and-true-p next-error-follow-minor-mode)
                           (next-error-follow-minor-mode -1))))))

(use-package dumb-jump
  :commands (dumb-jump-go)
  :init
  (setq dumb-jump-aggressive nil)
  ;; (setq xref-show-definitions-function #'xref-show-definitions-completing-read)
  (setq dumb-jump-force-searcher 'rg)
  (setq dumb-jump-disable-obsolete-warnings t)
  (setq dumb-jump-selector 'completing-read)
  :config
  (add-to-list 'xref-backend-functions 'dumb-jump-xref-activate)
  (dumb-jump-mode))

;; --- Keys (Evil/general) ----------------------------------------------------
;; Put these anywhere after general (and after citre if you like)
(with-eval-after-load 'citre
  ;; Core nav
  (define-key goto-map (kbd "g") #'xref-find-definitions) ; SPC g g -> goto def (Citre via Xref)
  (define-key goto-map (kbd "G") #'xref-go-back) ; SPC g G -> goto def (Citr via Xref)
  (define-key goto-map (kbd "b") #'citre-jump-back)       ; SPC g b -> jump back
  (define-key goto-map (kbd "r") #'xref-find-references)  ; SPC g r -> references
  (define-key goto-map (kbd "P") #'citre-peek)            ; SPC g P -> peek def
  (define-key goto-map (kbd "B") #'citre-peek-jump-back)) ; SPC g B -> peek back

(with-eval-after-load 'prog-mode
  (define-key prog-mode-map (kbd "M-.") #'xref-find-definitions) ; default anyway
  (define-key prog-mode-map (kbd "M-,") #'citre-jump-back)
  (define-key prog-mode-map (kbd "M-]") #'dumb-jump-go)
  (define-key prog-mode-map (kbd "M-[") #'dumb-jump-back))

;; ==============================
;; Symbols Outline
;; ==============================

(defun my/symbols-outline-use-lsp ()
  (setq-local symbols-outline-fetch-fn
              #'symbols-outline-lsp-fetch))

(use-package symbols-outline
  :bind (:map goto-map
              ("s" . symbols-outline-show))
  :init
  (add-hook 'lsp-mode-hook
            #'my/symbols-outline-use-lsp)
  (add-hook 'eglot-managed-mode-hook
            #'my/symbols-outline-use-lsp)
  :config
  (setq symbols-outline-window-position 'left)
  (symbols-outline-follow-mode))

;; ==============================
;; Whisper
;; ==============================

(defvar my/whisper-mode 'openai)

(defun my/toggle-whisper-mode ()
  (interactive)
  (setq my/whisper-mode
        (if (eq my/whisper-mode 'openai) nil 'openai))
  (message "Whisper mode: %s"
           (if my/whisper-mode "OpenAI" "Local")))

(defun my/whisper-run ()
  (interactive)
  (setq whisper-server-mode my/whisper-mode)
  (call-interactively #'whisper-run))

(use-package whisper
  :straight (:host github :repo "natrys/whisper.el")
  :commands (whisper-run)
  :bind (("C-c w" . my/whisper-run)
         ("C-c W" . my/toggle-whisper-mode))
  :init
  (setq whisper-install-directory
        (expand-file-name "whisper/" user-emacs-directory))
  :config
  (setq whisper-openai-model "gpt-live-transcribe"
        whisper-openai-api-key (getenv "OPENAI_API_KEY"))
  (setq whisper-model "base"
        whisper-language "en"
        whisper-translate nil
        whisper-use-threads (max 1 (/ (num-processors) 2))
        whisper-cursor-return nil
        whisper-recording-timeout 300
        whisper-quantize nil
        whisper--ffmpeg-input-format "avfoundation"
        whisper--ffmpeg-extra-args "-af dynaudnorm"
        whisper--ffmpeg-input-device ":MacBook Pro Microphone"))

;; ==============================
;; Software Development / LLMs and Gen AI
;; ==============================

(use-package gptel
  :commands (gptel gptel-request gptel-send gptel-menu)
  :init
  (setq gptel-api-key
        (let ((entry (car (auth-source-search :host "openai.com" :max 1 :require '(:key)))))
          (when entry
            (let ((api-key (plist-get entry :key)))
              (when (stringp api-key) api-key)))))
  (setq gptel-temperature nil)

  :config
  (setq gptel-include-reasoning 'ignore)
  ;; Palace OpenAI backend
  (require 'gptel-openai-responses)

  (gptel-make-openai-responses "OpenAI-Palace"
    :stream t
    :key (lambda ()
           (gptel-api-key-from-auth-source
            "api.openai.com" "palace-gptel"))
    :models
    '((gpt-6.2-sol
       :description "General-purpose reasoning and coding"
       :capabilities (media tool-use json url responses-api)
       :context-window 1050
       :input-cost 2
       :output-cost 10)
      (gpt-6.2-astra
       :description "Complex reasoning and coding"
       :capabilities (media tool-use json url responses-api)
       :context-window 1050
       :input-cost 8
       :output-cost 40)
      gpt-6.1-terra
      gpt-6-luna))

  ;; Palace Anthropic backend
  (gptel-make-anthropic "Claude-Palace"
    :request-params
    '(:thinking
      (:type "adaptive"
             :block_binding
             (:prefix_mismatch_behavior "drop_block")))

    :header
    (lambda (_info)
      (when-let* ((key (gptel--get-api-key)))
        `(("x-api-key" . ,key)
          ("anthropic-version" . "2023-06-01")
          ("anthropic-beta" .
           "extended-cache-ttl-2025-04-11,thinking-binding-controls-2026-08-01"))))
    :stream t
    :key (lambda ()
           (gptel-api-key-from-auth-source
            "api.anthropic.com" "palace-gptel")))

  (gptel-make-ollama "Ollama"
    :host "localhost:11434"
    :stream t
    :models '(qwen3:8b qwen3.5))

  (defun my/gptel-use-ollama (model)
    (interactive
     (list (intern (completing-read "Ollama model: " '("qwen3:8b" "qwen3.5") nil t))))
    (setq-local gptel-backend (gptel-get-backend "Ollama"))
    (setq-local gptel-model model)
    (message "gptel -> Ollama / %s" model))

  :general
  (:keymaps 'gptel-mode-map
            :states '(normal insert visual motion)
            "C-<return>" 'gptel-send)  ;; Send input with Ctrl+Enter
  (tyrant-def
    "jO" '(my/gptel-use-ollama :which-key "Use Ollama in gptel")
    "jg" '(gptel :which-key "Open GPT chat")
    "js" '(gptel-send :which-key "Send to GPT")
    "jm" '(gptel-menu :which-key "GPT Menu"))
  )

;; gptel-agent
(use-package gptel-agent
  :straight (:host github :repo "karthink/gptel-agent")
  :after gptel
  :config
  (gptel-agent-update))

;; Org AI integration with Org-mode
(use-package org-ai
  :straight (:host github :repo "rksm/org-ai"
             :files ("*.el" "README.md" "snippets"))
  :after org
  :commands (org-ai-mode org-ai-global-mode)
  :hook (org-mode . org-ai-mode)  ;; Enable org-ai in Org buffers
  :init
  (setq org-ai-auto-fill t)
  (setq org-ai-default-chat-model "gpt-5.4-mini"
        org-ai-directory (expand-file-name "org-ai" org-directory))
  (setq org-ai-openai-api-token
        (let ((entry (car (auth-source-search :host "openai.com" :max 1 :require '(:key)))))
          (when entry
            (let ((api-key (plist-get entry :key)))
              (when (stringp api-key) api-key)))))
  :config
  ;; Enable org-ai globally (optional, remove if you prefer manual activation)
  (org-ai-global-mode)
  (org-ai-install-yasnippets)
  ;; Keybindings under "oi" (Org AI)
  (with-eval-after-load 'general
    (tyrant-def
      "oi" '(:ignore t :which-key "org-ai")   ;; Org AI group
      ;; "oim" '(org-ai-mode :which-key "toggle org-ai")
      "oir" '(org-ai-on-region :which-key "AI on region")
      "ois" '(org-ai-summarize :which-key "summarize region")
      "oif" '(org-ai-refactor-code :which-key "AI refactor code")
      "oit" '(org-ai-prompt :which-key "AI prompt")
      "oip" '(org-ai-on-project :which-key "AI on project")
      "oit" '(org-ai-switch-chat-model :which-key "AI switch chat model")
      "oix" '(org-ai-explain-code :which-key "AI explain code")
      )))

;; ==============================
;; Aidermacs (New Config)
;; ==============================

;;; Baseline Aidermacs config

(require 'auth-source)

(defun my/auth-source-secret (host)
  "Return auth-source secret for HOST."
  (let* ((entry (car (auth-source-search
                      :host host
                      :max 1
                      :require '(:key))))
         (secret (plist-get entry :key)))
    (cond
     ((functionp secret) (funcall secret))
     ((stringp secret) secret)
     (t nil))))

(defun my/aidermacs-load-env ()
  "Load API keys for Aidermacs/Aider."
  (let ((openai-key (my/auth-source-secret "openai.com")))
    (when openai-key
      (setenv "OPENAI_API_KEY" openai-key))))

(use-package aidermacs
  :straight (:host github :repo "MatthewZMD/aidermacs")
  :commands
  (aidermacs-transient-menu
   aidermacs-run
   aidermacs-send-line-or-region)
  :init
  (my/aidermacs-load-env)

  (setq aidermacs-default-model "openai/gpt-5.4"
        aidermacs-auto-commits nil
        aidermacs-show-diff-after-change t)

  ;; Leave this alone for baseline testing.
  ;; (setq aidermacs-backend 'vterm)

  :config
  (setq aidermacs-history-max-length 50)

  :general
  (:keymaps 'aidermacs-mode-map
            :states '(normal insert visual motion)
            "C-<return>" #'aidermacs-send-line-or-region)

  (tyrant-def
    "ja" '(aidermacs-transient-menu :which-key "Aidermacs menu")
    "jj" '(aidermacs-run :which-key "Aidermacs run")))

;; ==============================
;; agent-shell (Codex via ACP)
;; ==============================

(defun my/openai-api-key-from-auth-source ()
  "Return OpenAI API key from auth-source entry for host openai.com."
  (let ((entry (car (auth-source-search :host "openai.com"
                                        :max 1
                                        :require '(:key)))))
    (when entry
      (let ((api-key (plist-get entry :key)))
        (when (stringp api-key) api-key)))))

;; ==============================
;; agent-shell deps (straight recipes)
;; ==============================

(use-package shell-maker
  :straight (:host github :repo "xenodium/shell-maker"))

(use-package acp
  :straight (:host github :repo "xenodium/acp.el" :local-repo "acp.el"))

(use-package agent-shell
  :straight (:host github :repo "xenodium/agent-shell")
  :after (acp shell-maker)
  :commands (agent-shell agent-shell-openai-start-codex)
  :config
  ;; ;; API key auth
  ;; (setq agent-shell-openai-authentication
  ;;       (agent-shell-openai-make-authentication
  ;;        :api-key #'my/openai-api-key-from-auth-source))
  (setq agent-shell-openai-authentication
      (agent-shell-openai-make-authentication :login t))
  ;; Gemini auth (login-based is the documented default)
  (setq agent-shell-google-authentication
        (agent-shell-google-make-authentication :login t))
  ;; Anthropic
  (setq agent-shell-anthropic-authentication
      (agent-shell-anthropic-make-authentication :login t))

  ;; Inherit env so PATH includes codex-acp / your wrapper scripts
  (setq agent-shell-openai-codex-environment
        (agent-shell-make-environment-variables :inherit-env t))
  (setq agent-shell-google-gemini-environment
        (agent-shell-make-environment-variables :inherit-env t))
  (setq agent-shell-github-environment
        (agent-shell-make-environment-variables :inherit-env t))
  (setq agent-shell-anthropic-environment
        (agent-shell-make-environment-variables :inherit-env t))

  (setq agent-shell-google-gemini-acp-command
        '("gemini" "--experimental-acp" "--model" "auto"))

  ;; Ctrl+Enter submits (shell-maker)
  (define-key agent-shell-mode-map (kbd "C-<return>") #'shell-maker-submit)

  :general
  (with-eval-after-load 'general
    (tyrant-def
      "jS" '(agent-shell :which-key "Agent shell")
      "jC" '(tim/agent-shell-codex-plain :which-key "Codex plain")
      "jW" '(tim/agent-shell-codex-wrapped :which-key "Codex wrapped")
      "jI" '(tim/agent-shell-codex-on-issue :which-key "Codex on issue")
      "jA" '(tim/agent-shell-codex-auto :which-key "Codex auto")
      ))
  )

(defun tim/agent-shell-project-env ()
  (require 'agent-shell)
  (let* ((root (or (locate-dominating-file default-directory ".git")
                   default-directory))
         (tmp  (expand-file-name ".tmp" root))
         (xdg  (expand-file-name ".cache/xdg" root))
         (yarn (expand-file-name ".cache/yarn" root))
         (home (or (getenv "HOME")
                   (expand-file-name ".home" root))))
    (dolist (dir (list tmp xdg yarn home))
      (make-directory dir t))
    (agent-shell-make-environment-variables
     :inherit-env t
     "HOME" home
     "TMPDIR" tmp
     "XDG_CACHE_HOME" xdg
     "YARN_CACHE_FOLDER" yarn)))

(defun tim/agent-shell-display-smart (buffer _alist)
  "Display agent-shell BUFFER in a sensible side-by-side window.

If there is only one window, split left/right and show BUFFER on the right.
If there is more than one window, reuse the next window instead of taking
over the selected one."
  (let ((selected (selected-window)))
    (cond
     ;; Reuse an existing visible window already showing this buffer.
     ((get-buffer-window buffer)
      (let ((win (get-buffer-window buffer)))
        (select-window win)
        win))

     ;; Single window: create a right-hand split.
     ((one-window-p t)
      (let ((win (split-window-right)))
        (set-window-buffer win buffer)
        (select-window win)
        win))

     ;; Already split: use the "other" window, not the current one.
     (t
      (let ((win (next-window selected nil t)))
        (set-window-buffer win buffer)
        (select-window win)
        win)))))

(with-eval-after-load 'agent-shell
  (setq agent-shell-display-action #'tim/agent-shell-display-smart))

(use-package agent-review
  :straight (:host github :repo "nineluj/agent-review")
  :commands (agent-review))

;; ==============================
;; codex wrapper config
;; ==============================

(require 'subr-x)
(require 'seq)

(defun tim/project-root-or-default ()
  (or (locate-dominating-file default-directory ".git")
      default-directory))

(defun tim/agent-shell--buffer-name (label root)
  (format "*agent-shell:%s:%s*"
          label
          (file-name-nondirectory
           (directory-file-name (expand-file-name root)))))

(defun tim/codex-acp-wrapper-for-project (&optional root)
  (let* ((root (file-name-as-directory (or root (tim/project-root-or-default))))
         (candidates
          (list
           (expand-file-name "scripts/run_codex_acp.sh" root))))
    (seq-find #'file-exists-p candidates)))

(defun tim/codex-acp-plain-command ()
  (cond
   ((executable-find "codex-acp")
    '("codex-acp"))
   ((executable-find "npx")
    '("npx" "--yes" "@zed-industries/codex-acp"))
   (t
    (user-error "Neither codex-acp nor npx is available on PATH"))))

(defun tim/codex-acp-wrapper-script (&optional root)
  (let ((wrapper (tim/codex-acp-wrapper-for-project root)))
    (unless wrapper
      (user-error "No project ACP wrapper found"))
    wrapper))

(defun tim/codex-wrapper-prompt-command (&rest args)
  (append (list (tim/codex-acp-wrapper-script)) args))

(defun tim/codex-wrapper-prompt (&rest args)
  (let* ((default-directory (tim/project-root-or-default))
         (cmd (append (tim/codex-wrapper-prompt-command "--emit-prompt") args))
         (buf (generate-new-buffer " *tim-codex-wrapper-prompt*")))
    (unwind-protect
        (let ((exit (apply #'call-process (car cmd) nil buf nil (cdr cmd))))
          (unless (eq exit 0)
            (with-current-buffer buf
              (error "Wrapper prompt command failed:\n%s" (buffer-string))))
          (with-current-buffer buf
            (string-trim-right (buffer-string))))
      (kill-buffer buf))))

(defun tim/agent-shell-project-env ()
  (require 'agent-shell)
  (let* ((root (or (locate-dominating-file default-directory ".git")
                   default-directory))
         (tmp  (expand-file-name ".tmp" root))
         (xdg  (expand-file-name ".cache/xdg" root))
         (yarn (expand-file-name ".cache/yarn" root))
         (home (or (getenv "HOME")
                   (expand-file-name ".home" root))))
    (dolist (dir (list tmp xdg yarn home))
      (make-directory dir t))
    (agent-shell-make-environment-variables
     :inherit-env t
     "HOME" home
     "TMPDIR" tmp
     "XDG_CACHE_HOME" xdg
     "YARN_CACHE_FOLDER" yarn)))

(defun tim/git-config-value (key)
  (let ((default-directory (tim/project-root-or-default)))
    (string-trim
     (with-temp-buffer
       (if (eq 0 (call-process "git" nil t nil "config" "--get" key))
           (buffer-string)
         "")))))

(defun tim/agent-shell-project-env-wrapped (&optional issue-number)
  (require 'agent-shell)
  (let* ((root (or (locate-dominating-file default-directory ".git")
                   default-directory))
         (tmp  (expand-file-name ".tmp" root))
         (xdg  (expand-file-name ".cache/xdg" root))
         (yarn (expand-file-name ".cache/yarn" root))
         (home (or (getenv "HOME")
                   (expand-file-name ".home" root)))
         (developer-name (tim/git-config-value "user.name"))
         (developer-email (tim/git-config-value "user.email"))
         (prompt-file (expand-file-name "docs/CODEX_PROMPT.txt" root)))
    (dolist (dir (list tmp xdg yarn home))
      (make-directory dir t))
    (agent-shell-make-environment-variables
     :inherit-env t
     "HOME" home
     "TMPDIR" tmp
     "XDG_CACHE_HOME" xdg
     "YARN_CACHE_FOLDER" yarn
     "AGENT_NAME" "Codex"
     "AGENT_GIT_MODE" "developer-author"
     "AGENT_LAUNCHED_BY_NAME" developer-name
     "AGENT_LAUNCHED_BY_EMAIL" developer-email
     "AGENT_ISSUE_NUMBER" (or issue-number "")
     "AGENT_PROMPT_FILE" prompt-file
     "AGENT_REPO_ROOT" root)))

(defun tim/agent-shell-openai-make-codex-client-with-command (buffer command environment)
  (require 'agent-shell)
  (unless buffer
    (error "Missing required argument: buffer"))
  (let ((auth agent-shell-openai-authentication))
    (cond
     ((map-elt auth :api-key)
      (let ((api-key (funcall (map-elt auth :api-key))))
        (unless api-key
          (user-error "Please set your `agent-shell-openai-authentication'"))
        (agent-shell--make-acp-client
         :command (car command)
         :command-params (cdr command)
         :environment-variables
         (append (list (format "OPENAI_API_KEY=%s" api-key))
                 environment)
         :context-buffer buffer)))
     ((map-elt auth :codex-api-key)
      (let ((codex-key (funcall (map-elt auth :codex-api-key))))
        (unless codex-key
          (user-error "Please set your `agent-shell-openai-authentication'"))
        (agent-shell--make-acp-client
         :command (car command)
         :command-params (cdr command)
         :environment-variables
         (append (list (format "CODEX_API_KEY=%s" codex-key))
                 environment)
         :context-buffer buffer)))
     ((map-elt auth :login)
      (agent-shell--make-acp-client
       :command (car command)
       :command-params (cdr command)
       :environment-variables
       (append '("OPENAI_API_KEY=") environment)
       :context-buffer buffer))
     (t
      (error "Invalid authentication configuration")))))

(defun tim/agent-shell-codex-config-with-command (command environment)
  (require 'agent-shell)
  (let ((config (agent-shell-openai-make-codex-config)))
    (setf (alist-get :client-maker config)
          (lambda (&rest args)
            (tim/agent-shell-openai-make-codex-client-with-command
             (car args)
             command
             environment)))
    config))

(defvar tim/agent-shell-pending-initial-prompt nil)

(defun tim/agent-shell--inject-pending-prompt ()
  (when (and tim/agent-shell-pending-initial-prompt
             (derived-mode-p 'agent-shell-mode))
    (let ((text tim/agent-shell-pending-initial-prompt)
          (buf (current-buffer)))
      (setq tim/agent-shell-pending-initial-prompt nil)
      (run-at-time
       0.8 nil
       (lambda (buffer prompt)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (message "Injecting prompt into %s (%d chars)"
                      (buffer-name buffer) (length prompt))
             (agent-shell--insert-to-shell-buffer
              :text prompt
              :shell-buffer buffer)
             (run-at-time
              0.2 nil
              (lambda (b)
                (when (buffer-live-p b)
                  (with-current-buffer b
                    (shell-maker-submit))))
              buffer))))
       buf text))))

(with-eval-after-load 'agent-shell
  (add-hook 'agent-shell-mode-hook #'tim/agent-shell--inject-pending-prompt))

(defun tim/agent-shell-start-codex-with-command (label command environment &optional initial-prompt)
  (require 'agent-shell)
  (let* ((root (file-name-as-directory (tim/project-root-or-default)))
         (default-directory root)
         (config (tim/agent-shell-codex-config-with-command command environment)))
    (message "Launching Codex label=%S root=%S command=%S prompt-len=%S"
             label root command (and initial-prompt (length initial-prompt)))
    (setq tim/agent-shell-pending-initial-prompt initial-prompt)
    (agent-shell--dwim :config config :new-shell t)))

(defun tim/agent-shell-codex-plain ()
  "Start plain Codex ACP for ad hoc exploratory work."
  (interactive)
  (tim/agent-shell-start-codex-with-command
   "codex-plain"
   (tim/codex-acp-plain-command)
   (tim/agent-shell-project-env)))

(defun tim/agent-shell-codex-wrapped ()
  "Start Codex ACP with wrapper-built prompt for structured deterministic work."
  (interactive)
  (let ((prompt (tim/codex-wrapper-prompt)))
    (tim/agent-shell-start-codex-with-command
     "codex-wrapped"
     (tim/codex-acp-plain-command)
     (tim/agent-shell-project-env-wrapped)
     prompt)))

(defun tim/agent-shell-codex-on-issue (issue-number &optional no-prompt)
  "Start Codex ACP with wrapper-built prompt on ISSUE-NUMBER."
  (interactive
   (list
    (read-number "Issue number: ")
    current-prefix-arg))
  (let* ((args (append (when no-prompt (list "--no-prompt"))
                       (list "--issue" (number-to-string issue-number))))
         (prompt (apply #'tim/codex-wrapper-prompt args)))
    (tim/agent-shell-start-codex-with-command
     (format "codex-issue-%s" issue-number)
     (tim/codex-acp-plain-command)
     (tim/agent-shell-project-env-wrapped (number-to-string issue-number))
     prompt)))

(defun tim/agent-shell-codex-auto ()
  "Use wrapped Codex if available, else fall back to plain Codex ACP."
  (interactive)
  (if (tim/codex-acp-wrapper-for-project)
      (call-interactively #'tim/agent-shell-codex-wrapped)
    (call-interactively #'tim/agent-shell-codex-plain)))

(defun tim/debug-codex-launch-config ()
  (interactive)
  (message
   "root=%S wrapper=%S plain=%S env=%S wrapped-env=%S"
   (tim/project-root-or-default)
   (tim/codex-acp-wrapper-for-project)
   (tim/codex-acp-plain-command)
   (tim/agent-shell-project-env)
   (tim/agent-shell-project-env-wrapped)))

(defun tim/debug-run-codex-wrapper (&optional issue)
  (interactive "P")
  (let* ((default-directory (tim/project-root-or-default))
         (cmd (if issue
                  (tim/codex-wrapper-prompt-command "--emit-prompt" "--issue" "1")
                (tim/codex-wrapper-prompt-command "--emit-prompt")))
         (buf (get-buffer-create "*tim-codex-wrapper-debug*")))
    (with-current-buffer buf
      (erase-buffer)
      (insert (format "default-directory: %s\n\n" default-directory))
      (insert (format "cmd: %S\n\n" cmd)))
    (let ((exit (apply #'call-process (car cmd) nil buf t (cdr cmd))))
      (with-current-buffer buf
        (goto-char (point-min)))
      (pop-to-buffer buf)
      (message "Wrapper exit code: %S" exit))))

(defun tim/debug-wrapper-prompt ()
  (interactive)
  (let ((prompt (tim/codex-wrapper-prompt)))
    (with-current-buffer (get-buffer-create "*tim-wrapper-prompt*")
      (erase-buffer)
      (insert prompt)
      (goto-char (point-min))
      (pop-to-buffer (current-buffer)))))

(defun tim/debug-acp-make-client (orig-fn &rest args)
  (with-current-buffer (get-buffer-create "*tim-acp-debug*")
    (goto-char (point-max))
    (insert "\n=== acp-make-client ===\n")
    (insert (format "%S\n" args)))
  (apply orig-fn args))

(advice-add 'acp-make-client :around #'tim/debug-acp-make-client)

;; ==============================
;; macher
;; ==============================

(use-package macher
  :straight (:type git :host github :repo "kmontag/macher")
  :after gptel
  :commands
  (macher-implement
   macher-revise
   macher-discuss
   macher-action
   macher-abort)
  :custom
  (macher-action-buffer-ui 'default)
  :hook
  (macher-action-buffer-setup
   . (lambda ()
       (visual-line-mode 1)
       (setq-local window-point-insertion-type t)))
  :config
  (setq gptel-default-mode #'markdown-mode)
  (macher-install)
  (macher-enable))

(use-package macher-agent
  :straight (:type git :host github :repo "elij/macher-agent")
  :after (gptel macher)
  :commands
  (macher-agent
   macher-agent-run
   macher-agent-abort))

(with-eval-after-load 'macher
  (tyrant-def
    "lm" '(:ignore t :which-key "macher")
    "lmd" '(macher-discuss :which-key "discuss")
    "lmi" '(macher-implement :which-key "implement")
    "lmr" '(macher-revise :which-key "revise")
    "lma" '(macher-action :which-key "action")
    "lmq" '(macher-abort :which-key "abort")))

(with-eval-after-load 'macher-agent
  (tyrant-def
    "lA" '(:ignore t :which-key "macher-agent")
    "lAa" '(macher-agent-add-subagent :which-key "add subagent")
    "lAb" '(macher-agent-add-buffer-to-scope :which-key "add buffer")
    "lAc" '(macher-agent-clear-context :which-key "clear context")
    "lAi" '(macher-agent-inject-thought :which-key "inject thought")
    "lAp" '(macher-agent-apply-patch :which-key "apply patch")
    "lAI" '(macher-agent-insert-patch :which-key "insert patch")
    "lAv" '(macher-agent-apply-virtual-buffers :which-key "apply virtual buffers")
    "lAs" '(macher-agent-initialize-skills :which-key "initialize skills")))

;; ==============================
;; Software Development / Programming Language Specific
;; ==============================

(use-package ruby-mode
  :interpreter "ruby"
  :mode
  ("\\(?:\\.rb\\|ru\\|rake\\|thor\\|jbuilder\\|gemspec\\|podspec\\|/\\(?:Gem\\|Rake\\|Cap\\|Thor\\|Vagrant\\|Guard\\|Pod\\)file\\)\\'" . ruby-mode))

(use-package inf-ruby
  :hook ((ruby-mode . inf-ruby-minor-mode)
         (compilation-filter . inf-ruby-auto-enter-and-focus)))

(use-package rspec-mode
  :straight (rspec-mode
             :type git
             :host github
             :repo "pezra/rspec-mode"
             :files ("rspec-mode.el" "snippets"))
  :after yasnippet
  :config
  (rspec-install-snippets))

(use-package terraform-mode
  :mode ("\\.tf\\'" "\\.tfvars\\'")
  :custom (terraform-format-on-save t))

(use-package php-mode
  :mode "\\.php\\'")

(use-package dockerfile-mode)

(use-package yaml-mode
  :mode "\\.ya?ml\\'")

(use-package typescript-mode
  :mode "\\.tsx?\\'"
  :init
  (setq typescript-indent-level 2))

(add-to-list 'auto-mode-alist '("\\.cjs\\'" . js-mode))
(add-to-list 'auto-mode-alist '("\\.mjs\\'" . js-mode))

;; --- Error regexps for both common tsc formats ---
;;  1) path/file.ts(5,10): error TS1234: message
;;  2) path/file.ts:5:10 - error TS1234: message
(with-eval-after-load 'compile
  (add-to-list 'compilation-error-regexp-alist-alist
               '(tsc-paren
                 "^\\([^(\n]+\\)(\\([0-9]+\\),\\([0-9]+\\)): error TS[0-9]+: .*$"
                 1 2 3))
  (add-to-list 'compilation-error-regexp-alist 'tsc-paren)

  (add-to-list 'compilation-error-regexp-alist-alist
               '(tsc-colon
                 "^\\([^:\n]+\\.tsx?\\):\\([0-9]+\\):\\([0-9]+\\) - error TS[0-9]+: .*$"
                 1 2 3))
  (add-to-list 'compilation-error-regexp-alist 'tsc-colon))

(defun my/tsc--project-root ()
  (or (when-let ((pr (project-current))) (project-root pr))
      default-directory))

(defun my/tsc-compile (&optional no-cache)
  "Run `yarn tsc --noEmit` at the project root with clickable errors.
If NO-CACHE (\\[universal-argument]) is non-nil, don’t use yarn’s script cache."
  (interactive "P")
  (let* ((default-directory (file-truename (my/tsc--project-root)))
         ;; Prefer deterministic, parseable output
         (cmd (string-join
               (append
                '("yarn")
                (when no-cache '("--check-files")) ;; optional, Yarn v1: force re-resolve
                '("tsc" "--noEmit" "--pretty" "false"))
               " ")))
    (compilation-start cmd 'compilation-mode (lambda (_) "*tsc*"))))

;; Optional: bind it in TS buffers
(with-eval-after-load 'typescript-ts-mode
  (define-key typescript-ts-mode-map (kbd "C-c t") #'my/tsc-compile))
(with-eval-after-load 'tsx-ts-mode
  (define-key tsx-ts-mode-map (kbd "C-c t") #'my/tsc-compile))

(use-package web-mode
  :mode
  (("\\.erb$" . web-mode)
   ("\\.html?" . web-mode))
  :init
  (setq web-mode-code-indent-offset 2
        web-mode-css-indent-offset 2
        web-mode-enable-css-colorization t
        web-mode-markup-indent-offset 2
        web-mode-script-padding 2
        web-mode-style-padding 2))

(use-package markdown-mode
  :mode ("README\\.md\\'" . gfm-mode)
  :init
  (setq markdown-command "multimarkdown")
  (setq markdown-fontify-code-blocks-natively t)
  :bind
  (:map markdown-mode-map
         ("C-c C-e" . markdown-do)))

;; ==============================
;; org-mode
;; ==============================

(use-package org
  :straight t
  :defer t
  :hook (org-mode . visual-line-mode)
  :config
  ;; Core paths
  (setq org-directory (expand-file-name "~/Documents/org")
        my/org-tasks-file   (expand-file-name "tasks.org" org-directory)
        my/org-links-file   (expand-file-name "links.org" org-directory)
        my/org-journal-file (expand-file-name "journal.org" org-directory)
        my/org-workout-file (expand-file-name "roam/fitness/workout-log.org" org-directory))

  ;; Keep agenda tight: only the “systems of record”
  (setq org-agenda-files (list my/org-tasks-file
                               my/org-links-file
                               my/org-journal-file
                               my/org-workout-file))

  ;; General UX
  (setq org-log-done 'time
        org-log-into-drawer t
        org-startup-indented t
        org-insert-heading-respect-content t
        org-fold-catch-invisible-edits 'show-and-error
        org-pretty-entities t
        org-hide-emphasis-markers t
        org-src-fontify-natively t)

  ;; TODO workflow: includes clean “noise control” states
  (setq org-todo-keywords
        '((sequence
           "TODO(t)"   ; captured / not committed
           "NEXT(n)"   ; actively chosen
           "WAIT(w@/!)" ; blocked (log note+time)
           "SOMEDAY(s)" ; intentionally out of the way
           "|"
           "DONE(d!)"
           "CANCELLED(c@)")))

  ;; Make agenda less noisy:
  ;; - Don't show SOMEDAY in agenda by default
  ;; - Prefer showing NEXT/WAIТ
  (setq org-agenda-todo-ignore-with-date nil
        org-agenda-tags-todo-honor-ignore-options t)

  ;; Quick refile: only into top-level tracks in tasks.org (and Archive)
  (setq org-refile-use-outline-path 'file
        org-outline-path-complete-in-steps nil
        org-refile-allow-creating-parent-nodes 'confirm
        org-refile-targets
        `((,my/org-tasks-file :maxlevel . 2)))

  ;; Optional: a simple archive location (keeps tasks file tidy)
  (setq org-archive-location (concat my/org-tasks-file "::Archive"))

  ;; Capture templates (fast, low-friction)
  (setq org-capture-templates
      `(
        ("t" "Task → Inbox" entry
         (file+headline ,my/org-tasks-file "Inbox")
         "* TODO %?\n  %U\n  %a"
         :empty-lines 1)

        ("T" "Task → Today" entry
         (file+headline ,my/org-tasks-file "Today")
         "* NEXT %? :today:\n  %U\n  %a"
         :empty-lines 1)

        ("s" "Scheduled Task" entry
         (file+headline ,my/org-tasks-file "Inbox")
         "* TODO %?\nSCHEDULED: %^t\n  %U\n  %a"
         :empty-lines 1)

        ;; Links: default :read: tag + prompt for optional extra tags
        ("l" "Link → Read Later" entry
         (file+headline ,my/org-links-file "Read Later")
         "* TODO %? :read:%^g\n  %U\n  %a"
         :empty-lines 1)

        ("j" "Journal" entry
         (file+datetree ,my/org-journal-file)
         "* %?\nEntered on %U"
         :empty-lines 1)

        ("u" "Undivided Attention – Sunday Ship Log"
         entry
         (file+headline "~/Documents/org/roam/ai/undivided-attention-log.org" "Sunday Ship Log")
         "* %<%Y-%m-%d> — Undivided Attention\n:PROPERTIES:\n:ID: %(org-id-new)\n:END:\n\n** 🎯 Shipped Artifact\n- \n\n** 🧠 What I Understood This Week\n- \n\n** 🔬 Bottleneck / Lever Observed\n- \n\n** 📎 Links / References\n- \n\n** ➡️ Next Week’s Focus\n- \n\n"
         :empty-lines 1)

        ("w" "💪 Daily Workout Log" entry
         (file+datetree ,my/org-workout-file)
         "* %<%Y-%m-%d> Daily Workout\n\n%?"
         :empty-lines 1)))

  ;; Agenda: make it feel like your notebook list
  (setq org-agenda-start-on-weekday nil
        org-agenda-span 1
        org-deadline-warning-days 7)

  (setq org-agenda-custom-commands
        '(
          ("d" "Daily Dashboard"
           (
            (todo "TODO|NEXT"
                  ((org-agenda-files (list my/org-tasks-file))
                   (org-agenda-overriding-header "Today")
                   (org-agenda-skip-function (lambda () (my/org-agenda-skip-not-under "Today")))))

            (todo "DONE"
                  ((org-agenda-files (list my/org-tasks-file))
                   (org-agenda-overriding-header "Done Today")
                   (org-agenda-skip-function #'my/org-agenda-skip-not-closed-today)))

            (todo "NEXT"
                  ((org-agenda-files (list my/org-tasks-file))
                   (org-agenda-overriding-header "Next Actions")
                   (org-agenda-todo-ignore-scheduled 'future)
                   (org-agenda-todo-ignore-deadlines 'future)))

            (todo "WAIT"
                  ((org-agenda-files (list my/org-tasks-file))
                   (org-agenda-overriding-header "Waiting / Blocked")))

            (todo "TODO"
                  ((org-agenda-files (list my/org-tasks-file))
                   (org-agenda-overriding-header "Inbox (triage)")
                   (org-agenda-skip-function (lambda () (my/org-agenda-skip-not-under "Inbox")))
                   (org-agenda-todo-ignore-scheduled 'all)
                   (org-agenda-todo-ignore-deadlines 'all)))
            ))

        ("a" "All Active Tasks"
         ((todo "TODO|NEXT|WAIT"
                ((org-agenda-files (list my/org-tasks-file))
                 (org-agenda-overriding-header "Active Tasks")))))

        ("r" "Read Later"
         ((tags-todo "read"
                     ((org-agenda-files (list my/org-links-file))
                      (org-agenda-overriding-header "Read / Watch / Buy Queue")))))

        ("S" "Someday"
         ((todo "SOMEDAY"
                ((org-agenda-files (list my/org-tasks-file))
                 (org-agenda-overriding-header "Someday / Later")))))
        ))

  ;; Quality-of-life: a couple of helper commands
  (defun my/org-cancel-task ()
    "Mark current item CANCELLED with a note."
    (interactive)
    (org-todo 'CANCELLED))

  (defun my/org-someday ()
    "Mark current item SOMEDAY."
    (interactive)
    (org-todo 'SOMEDAY))

  (defun my/org--in-heading-p (heading)
    "Return non-nil if point is under a top-level HEADING."
    (save-excursion
      (let ((path (org-get-outline-path t t)))
        (and path (member heading path)))))

  (defun my/org-agenda-skip-not-under (heading)
    "Skip entries not under HEADING (a top-level heading name)."
    (unless (my/org--in-heading-p heading)
      (or (outline-next-heading) (point-max))))
  )

(use-package evil-org
  :after org
  :hook (org-mode . evil-org-mode)
  :config
  (require 'evil-org-agenda)
  (evil-org-agenda-set-keys))

(use-package consult-org
  :after (org consult)
  :straight nil
  :commands (consult-org-heading consult-org-agenda))

(use-package org-ql
  :after org)

(defun my/org-agenda-skip-not-closed-today ()
  "Skip entries that are not CLOSED today."
  (let ((today (format-time-string "%Y-%m-%d")))
    (save-excursion
      (org-back-to-heading t)
      (if (re-search-forward
           (concat "^[ \t]*CLOSED:.*\\[" today)
           (save-excursion (org-end-of-subtree t) (point))
           t)
          nil
        (or (outline-next-heading) (point-max))))))

(defun my/org-ql-ai-notes ()
  "Display second-level AI-related notes from ai-notes.org using org-ql."
  (interactive)
  (org-ql-search
   (append (list "~/Documents/org/ai-notes.org")
           (directory-files "~/Documents/org/roam/" t "\\.org$"))
    '(or (parent "AI Notes")
         (tags "ai"))  ;; Only include direct subheadings of "AI Notes"
    ;; '(path "AI Notes")  ;; Match headings under "AI Notes"
    :sort '(date priority)
    :super-groups '((:name "AI Notes"
                           :auto-map (lambda (_) "AI Notes"))  ;; Override default category
                    (:name "Important AI Notes"
                           :tag "important")
                    (:name "Recent AI Notes"
                           :date t))))

(defun my/org-ql-general-notes ()
  "Display second-level general notes from notes.org using org-ql."
  (interactive)
  (org-ql-search "~/Documents/org/notes.org"
    '(or (parent "Notes")
         (tags "notes"))  ;; Include direct subheadings of "Notes" or tagged notes
    :sort '(date priority)
    :super-groups '((:name "Notes"
                           :auto-map (lambda (_) "Notes"))
                    (:name "Important Notes"
                           :tag "important")
                    (:name "Recent Notes"
                           :date t))))

(defun my/org-ql-journal-entries ()
  "Display journal entries from journal.org using org-ql."
  (interactive)
  (org-ql-search "~/Documents/org/journal.org"
    '(ts)  ;; Use 'ts' for all timestamps, or 'ts-active' for only active timestamps
    :sort '(date)
    :super-groups '((:name "Recent Entries" :date t))))

(defun my/org-ql-outstanding-todos ()
  "Search for outstanding TODOs in the org folder, sorted by most recently created first if they have a date."
  (interactive)
  (org-ql-search (directory-files "~/Documents/org/" t "\\.org$")
    '(todo)  ;; Select headings with TODO status
    :sort '(date)
    :super-groups '((:name "Outstanding TODOs"
                           :todo t)
                    (:name "Recently Created"
                           :date t))))

(use-package org-roam
  :straight t
  :after org
  :commands (org-roam-buffer-toggle
             org-roam-node-find
             org-roam-node-insert
             org-roam-capture)
  :custom
  (org-roam-directory (file-truename "~/Documents/org/roam"))
  (org-roam-completion-everywhere t)
  :config
  (org-roam-db-autosync-mode)
  (setq org-roam-capture-templates
        '(("r" "research note" plain "* ${my-title}\n\n%?"
           :target (file+head "%<%Y%m%d%H%M%S>-${my-slug}.org"
                              "#+title: ${my-title}\n")
           :unnarrowed t)
          ("a" "AI research note" plain "* ${my-title}\n\n%?"
           :target (file+head "%<%Y%m%d%H%M%S>-${my-slug}.org"
                              "#+title: ${my-title}\n#+filetags: ai\n")
           :unnarrowed t
           :tags "ai")
          ))
  )

(use-package consult-org-roam
   :after (consult org-roam)
   :commands (consult-org-roam-file-find
              consult-org-roam-backlinks
              consult-org-roam-backlinks-recursive
              consult-org-roam-forward-links
              consult-org-roam-search)
   :init
   (require 'consult-org-roam)
   ;; Activate the minor mode
   (consult-org-roam-mode 1)
   :custom
   ;; Use `ripgrep' for searching with `consult-org-roam-search'
   (consult-org-roam-grep-func #'consult-ripgrep)
   ;; Configure a custom narrow key for `consult-buffer'
   (consult-org-roam-buffer-narrow-key ?r)
   ;; Display org-roam buffers right after non-org-roam buffers
   ;; in consult-buffer (and not down at the bottom)
   (consult-org-roam-buffer-after-buffers t)
   :config
   ;; Eventually suppress previewing for certain functions
   (consult-customize
    consult-org-roam-forward-links
    :preview-key "M-.")
   )

(use-package ob-mermaid
  ;; :defer t
  :after (org general)
  :init
  ;; Path to Mermaid CLI (via npm)
  (setq ob-mermaid-cli-path "~/.nvm/versions/node/v20.14.0/bin/mmdc")
  (setq org-babel-mermaid-cli-args '("-t" "default" "-o" "svg"))

  :hook (org-babel-before-execute . my/org-babel-setup-mermaid-output-dir)

  :config
  (defun my/org-babel-setup-mermaid-output-dir ()
    "Set `org-babel-mermaid-output-dir` relative to Org file and create it if missing."
    (when (and buffer-file-name (derived-mode-p 'org-mode))
      (let* ((dir (expand-file-name "img" (file-name-directory buffer-file-name))))
        (setq-local org-babel-mermaid-output-dir dir)
        (unless (file-directory-p dir)
          (make-directory dir t)))))

  ;; ✅ Safely register Mermaid with existing org-babel languages
  ;; (with-eval-after-load 'org
  ;;   (let ((existing org-babel-load-languages))
  ;;     (cl-pushnew '(mermaid . t) existing :test #'equal)
  ;;     (org-babel-do-load-languages 'org-babel-load-languages existing)))

  ;; Org-style keybindings using general
  (general-define-key
   :keymaps 'org-mode-map
   "C-c C-v m" #'org-babel-execute-src-block
   "C-c C-v o" #'org-open-at-point))

;; ==============================
;; org geopolitics briefing
;; ==============================
;; (require 'org-id)

(defvar my/geopolitics-dir "~/Documents/org/roam/geopolitics/daily-briefs")
(defvar my/geopolitics-index-file (expand-file-name "global-geopolitics-briefs.org" my/geopolitics-dir))

(defun my/auto-link-keywords (text)
  "Link key entities like China, Russia, etc. using Org-roam-style [[...]] links."
  (replace-regexp-in-string
   "\\b\\(China\\|Russia\\|United States\\|EU\\|Middle East\\|Red Sea\\|energy flows\\|financial markets\\|Ukraine\\|Taiwan\\)\\b"
   "[[\\1]]"
   text t))

(defun my/auto-link-named-entities (text callback)
  "Use GPT via gptel to extract and auto-link named entities in TEXT, then pass to CALLBACK."
  (let ((prompt (concat
                 "Given the following text, identify named entities (countries, organizations, regions, key concepts), "
                 "and return the text with each named entity replaced by an Org-mode-style link like [[Entity]]. "
                 "Don't modify anything else.\n\nText:\n" text)))
    (gptel-request
     prompt
     :callback callback)))

(defun my/insert-daily-geopolitics-brief (linked-text &rest _)
  "Insert LINKED-TEXT as a new dated heading in the monthly geopolitics org-roam file."
  (let* ((date-str (format-time-string "%Y-%m-%d"))
         (month-str (format-time-string "%Y-%m"))
         (file-name (concat month-str "-global-geopolitics-brief.org"))
         (file-path (expand-file-name file-name my/geopolitics-dir))
         (brief-title (concat date-str " - Global Geopolitics Brief"))
         (monthly-link (concat "[[" file-name "][" month-str "]]")))
    ;; Insert daily brief in monthly file
    (with-current-buffer (find-file-noselect file-path)
      (goto-char (point-max))
      (insert (format "* %s\n:PROPERTIES:\n:ID: %s\n:ROAM_TAGS: geopolitics\n:END:\n\n"
                      brief-title (org-id-new)))
      (insert linked-text "\n\n")
      (save-buffer))
    ;; Ensure monthly file is linked from index
    (with-current-buffer (find-file-noselect my/geopolitics-index-file)
      (goto-char (point-min))
      (unless (re-search-forward (regexp-quote monthly-link) nil t)
        (goto-char (point-max))
        (re-search-backward "^\\* Index" nil t)
        (forward-line)
        (insert (concat "- " monthly-link "\n"))
        (save-buffer)))))

(defun my/ensure-geopolitics-index ()
  "Create the global geopolitics index file if it doesn't exist."
  (unless (file-exists-p my/geopolitics-index-file)
    (let ((buffer (find-file-noselect my/geopolitics-index-file)))
      (with-current-buffer buffer
        (read-only-mode -1)
        (erase-buffer)
        (insert "#+title: Global Geopolitics\n#+filetags: :geopolitics:index:\n\n* Index\n\n* Monthly Summaries\n")
        (save-buffer)))))

(defun my/generate-geopolitics-brief ()
  "Generate the daily geopolitics brief using gptel and insert it."
  (interactive)
  (my/ensure-geopolitics-index)
  (let ((prompt "Please summarise all of the important news and current events in the last 24 hours, especially with respect to ongoing conflicts in Asia, Europe, and the Middle East, especially with respect to global trade and energy flows, movements in financial and money markets, and especially with respect to the actions and activities of China, Russia, the United States, and the EU. I'm also interested in reading any important statements or communications made by representatives of the major powers with respect to any of the issues we are discussing. Provide a detailed Org-mode outline in plain text (do not include code fences or triple backticks). Do not include a top-level heading since the summary will be inserted under an existing date heading; instead, start with level-2 headings for each section. Go to level-3 or beyond as necessary. Include links to your sources next to each summary."))
    (gptel-request
     prompt
     :callback (lambda (response &rest _)
                 (message "Raw response: %s" response)
                 (my/auto-link-named-entities
                  response
                  #'my/insert-daily-geopolitics-brief)))))

(defun my/generate-monthly-geopolitics-summary ()
  "Generate an AI summary of the current month's geopolitical briefs and update the global index."
  (interactive)
  (my/ensure-geopolitics-index)
  (let* ((month-str (format-time-string "%Y-%m"))
         (month-file-name (concat month-str "-global-geopolitics-brief.org"))
         (month-file-path (expand-file-name month-file-name my/geopolitics-dir))
         (index-buffer (find-file-noselect my/geopolitics-index-file))
         (prompt-base "Please read the following global geopolitical briefs from the past month. Summarise the major developments, emerging trends, and turning points. Present the summary in bullet points under appropriate headings. Be concise, analytical, and neutral.\n\n---\n\n")
         (month-content (with-temp-buffer
                          (insert-file-contents month-file-path)
                          (buffer-string)))
         (prompt (concat prompt-base month-content)))
    (gptel-request
     prompt
     :callback (lambda (response &rest _)
                 (with-current-buffer index-buffer
                   (goto-char (point-min))
                   (re-search-forward "^\\* Monthly Summaries")
                   (unless (re-search-forward (regexp-quote month-str) nil t)
                     (insert (format "\n** %s\n[[%s][%s]]\n\n%s\n"
                                     month-str month-file-name month-str response))
                     (save-buffer)
                     (message "Monthly summary added for %s" month-str)))))))

(defun my/show-liturgical-season ()
  (interactive)
  (org-ql-search "~/Documents/org/roam/mysticism-and-philosophy/seasonal-prayer-rotation.org"
    '(and (property "FROM")
          (property "TO")
          (let* ((from (org-entry-get nil "FROM"))
                 (to   (org-entry-get nil "TO"))
                 (today (format-time-string "[%Y-%m-%d]")))
            (and (string<= from today) (string<= today to))))
    :title "Today's Liturgical Season"))

;; ==============================
;; Writing
;; ==============================
(use-package visual-fill-column)

(defun my/prose-mode ()
  "Settings for prose writing."
  (interactive)
  (visual-line-mode 1)
  (visual-fill-column-mode 1)
  (setq visual-fill-column-width 80
        visual-fill-column-center-text t))

;; ==============================
;; Stuff
;; ==============================

(use-package ansi-color)

(defun my/ansi-colorize-buffer ()
  (let ((buffer-read-only nil))
    (ansi-color-apply-on-region (point-min) (point-max))))
(add-hook 'compilation-filter-hook 'my/ansi-colorize-buffer)

(defun my/compile-in-environments-directory ()
  (interactive)
  (if (not buffer-file-name)
      (message "Buffer is not visiting a file.")
    (let ((default-directory
           (if (string= (file-name-extension buffer-file-name) "tf")
               (expand-file-name "aws/terraform/environments"
                                 default-directory) default-directory)))
      (call-interactively #'compile))))

(defun my/rubocop-autocorrect ()
  "Run Rubocop autocorrect on the current buffer, handling containerized projects.

If the project contains a docker-compose.yml or docker-compose.yaml file and defines a service named 'web',
Rubocop will be run inside the 'web' container using Docker Compose.
Otherwise, Rubocop will be run locally, either via Bundler if available,
or directly if not."
  (interactive)
  (when (eq major-mode 'ruby-mode)
    (save-buffer)  ;; Ensure buffer is saved before running Rubocop
    (let* (
           ;; Define the names of docker-compose files to look for
           (docker-compose-files '("docker-compose.yml" "docker-compose.yaml"))

           ;; Find the project root by locating a docker-compose file or Gemfile
           (project-root
            (or
             (locate-dominating-file buffer-file-name "docker-compose.yml")
             (locate-dominating-file buffer-file-name "docker-compose.yaml")
             (locate-dominating-file buffer-file-name "Gemfile")
             default-directory))

           ;; Set the default directory to the project root
           (default-directory (or project-root default-directory))

           ;; Get the absolute path of the current file
           (file (buffer-file-name))

           ;; Get the path of the current file relative to the project root
           (relative-file (file-relative-name file default-directory))

           ;; Determine the Rubocop command based on the project setup
           (rubocop-command
            (cond
             ;; If a docker-compose file is present, assume containerized project
             ((or
               (file-exists-p (expand-file-name "docker-compose.yml" project-root))
               (file-exists-p (expand-file-name "docker-compose.yaml" project-root)))
              ;; Construct the Docker Compose command to run Rubocop inside the 'web' container
              (format "docker compose exec web bundle exec rubocop -A %s"
                      (shell-quote-argument relative-file)))

             ;; Else if Bundler is available, use it to run Rubocop
             ((executable-find "bundle")
              (format "bundle exec rubocop -A %s" (shell-quote-argument relative-file)))

             ;; Else, run Rubocop directly
             (t
              (format "rubocop -A %s" (shell-quote-argument relative-file))))))
      ;; Start the Rubocop process in a compilation buffer named "*Rubocop Autocorrect*"
      (compilation-start rubocop-command
                         'compilation-mode
                         (lambda (mode-name) "*Rubocop Autocorrect*")))))

(defun my/copy-file-path-relative-to-project ()
  "Copy the current buffer file path relative to the project root."
  (interactive)
  (if-let* ((file (buffer-file-name))
            (project (project-current))
            (root (project-root project)))
      (let ((rel (file-relative-name file root)))
        (kill-new rel)
        (message "Copied: %s" rel))
    (user-error "Not in a project or no file")))

(defun my/copy-file-path-with-line ()
  "Copy file path relative to project root, with line number."
  (interactive)
  (if-let* ((file (buffer-file-name))
            (line (line-number-at-pos))
            (project (project-current))
            (root (project-root project)))
      (let ((text (format "%s:%d"
                          (file-relative-name file root)
                          line)))
        (kill-new text)
        (message "Copied: %s" text))
    (user-error "Not in a project or no file")))

;; Mode-specific scratch buffers
;; ==============================
(use-package scratch
  :straight (:type git
             :host nil
             :repo "https://codeberg.org/emacs-weirdware/scratch.git")
  :commands (scratch)

  :init
  (tyrant-def
    "bx" '(scratch :which-key "scratch"))

  :config
  (add-to-list 'scratch-mode-alist '(eshell-mode . sh-mode))
  (add-to-list 'scratch-mode-alist '(term-mode . sh-mode)))

;; ==============================
;; Utils
;; ==============================

(use-package pdf-tools
  :straight t
  :config
  (pdf-tools-install)
  (setq-default pdf-view-display-size 'fit-page)
  (save-place-mode 1)
  (setq pdf-view-use-scaling t)
  (setq pdf-view-use-imagemagick nil))

(defun open-in-preview ()
  (interactive)
  (shell-command
   (format "open -a Preview %s"
           (shell-quote-argument buffer-file-name))))

;; ==============================
;; Emacs Auto-gen
;; ==============================

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(custom-safe-themes
   '("571661a9d205cb32dfed5566019ad54f5bb3415d2d88f7ea1d00c7c794e70a36"
     "34cf3305b35e3a8132a0b1bdf2c67623bc2cb05b125f8d7d26bd51fd16d547ec"
     "9013233028d9798f901e5e8efb31841c24c12444d3b6e92580080505d56fd392"
     "7964b513f8a2bb14803e717e0ac0123f100fb92160dcf4a467f530868ebaae3e"
     "7c28419e963b04bf7ad14f3d8f6655c078de75e4944843ef9522dbecfcd8717d"
     default))
 '(package-selected-packages
   '(dumb-jump lsp-mode eglot flycheck-eglot direnv yaml-mode
               dockerfile-mode add-node-modules-path
               all-the-icons-completion all-the-icons-dired cape
               consult corfu doom-modeline doom-themes embark
               embark-consult evil-collection evil-escape
               exec-path-from-shell flycheck general git-timemachine
               magit marginalia orderless php-mode rvm terraform-mode
               vertico which-key writeroom-mode))
 '(safe-local-variable-values
   '((flycheck-javascript-eslint-args "--no-eslintrc")
     (eval let*
           ((pr (project-current))
            (root (if pr (project-root pr) default-directory))
            (host-root (directory-file-name (file-truename root))))
           (setq-local flycheck-javascript-eslint-executable
                       (expand-file-name "~/bin/eslint-in-docker"))
           (setq-local process-environment
                       (append
                        (list "ESLINT_SERVICE=web"
                              "ESLINT_WORKDIR=/usr/src/app"
                              (concat "HOST_ROOT=" host-root))
                        process-environment))
           (setq-local flycheck-substitute-paths
                       (list (cons "/usr/src/app" host-root)))))))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
