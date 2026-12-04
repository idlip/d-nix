;; -*- lexical-binding: t; -*-

(use-package package :if d/on-droid :ensure nil
  :custom
  (use-package-always-ensure nil)
  (package-archives
        '(("gnu-elpa" . "https://elpa.gnu.org/packages/")
          ("nongnu" . "https://elpa.nongnu.org/nongnu/")
          ("melpa" . "https://melpa.org/packages/")))
  (package-archive-priorities
        '(("gnu-elpa" . 3)
          ("nongnu" . 2)
          ("melpa" . 1))))

;; -*- lexical-binding: t; -*-

(setopt
 display-time-24hr-format t
 display-time-default-load-average nil
 display-time-format "%H:%M")
(display-time-mode -1)

(setopt battery-load-low '40 battery-load-critical '29)
(display-battery-mode -1)

;; credits :: https://protesilaos.com/codelog/2026-04-30-emacs-decent-default-sacha-chua/
(defun d/keyboard-quit-dwim ()
  "Do-What-I-Mean behaviour for a general `keyboard-quit'.

The generic `keyboard-quit' does not do the expected thing when
the minibuffer is open.  Whereas we want it to close the
minibuffer, even without explicitly focusing it.

The DWIM behaviour of this command is as follows:

- When the region is active, disable it.
- When a minibuffer is open, but not focused, close the minibuffer.
- When the Completions buffer is selected, close it.
- In every other case use the regular `keyboard-quit'."
  (interactive)
  (cond
   ((region-active-p)
    (keyboard-quit))
   ((derived-mode-p 'completion-list-mode)
    (delete-completion-window))
   ((> (minibuffer-depth) 0)
    (abort-recursive-edit))
   (t
    (keyboard-quit))))

(bind-keys ("C-z") ("C-x C-z") ("M-o" . other-window) ("M-j" . duplicate-dwim) ("C-g" . d/keyboard-quit-dwim))

(setopt
 inhibit-startup-screen t
 initial-scratch-message (format "\n\n")

 tab-always-indent 'complete
 reb-re-syntax 'string
 fill-column 100

 window-combination-resize t
 history-delete-duplicates t
 help-window-select t
 help-window-keep-selected t

 sentence-end-double-space nil
 sentence-end "[.?!]"
 read-process-output-max (* 4 1024 1024)
 initial-major-mode 'org-mode
 enable-recursive-minibuffers t
 switch-to-buffer-obey-display-actions t
 recenter-positions '(top middle bottom)
 )

(delete-selection-mode nil)
(setq-default
 indent-tabs-mode nil
 tab-width 4
 standard-indent 4)
(global-so-long-mode 1)
(with-current-buffer "*scratch*" (emacs-lock-mode 'kill))
(modify-all-frames-parameters '((alpha-background . 85) (blur-background . t) (window-right-divider-width . 10)))
(window-divider-mode 1)

(dolist (cmd '(narrow-to-region
               list-timers narrow-to-region narrow-to-page upcase-region downcase-region
               upcase-dwim
               downcase-dwim
               dired-find-alternate-file
               narrow-to-page
               set-goal-column
               scroll-left
               scroll-right))
  (put cmd 'disabled nil))

(setq use-default-font-for-symbols nil)
(set-face-attribute 'default nil :family "Code D OnePiece" :height (if d/on-droid 170 130))
(set-face-attribute 'variable-pitch nil :family "Code D Haki" :height 1.1)
(set-face-attribute 'fixed-pitch nil :family "Code D OnePiece")
(set-face-attribute 'fixed-pitch-serif nil :family "Code D OnePiece")

(defun d/set-fontsets (&optional frame)
  "Send icons and emoji to their fonts, once a graphical FRAME exists.
A daemon has no graphical frame while init runs, so it waits for the first one."
  (when (display-graphic-p frame)
    ;; Name the Private Use Areas, or Emacs may draw an icon from any other font that claims it.
    (set-fontset-font t '(#xE000 . #xF8FF) (font-spec :family "Symbols Nerd Font Mono"))
    (set-fontset-font t '(#xF0000 . #xFFFFD) (font-spec :family "Symbols Nerd Font Mono"))
    (set-fontset-font t 'emoji (font-spec :family "Noto Color Emoji") nil 'prepend)
    (remove-hook 'after-make-frame-functions #'d/set-fontsets)))

(if (daemonp)
    (add-hook 'after-make-frame-functions #'d/set-fontsets)
  (d/set-fontsets))

(global-font-lock-mode 1)

(setopt
 kill-ring-max 30000
 kill-do-not-save-duplicates t
 set-mark-command-repeat-pop t
 use-dialog-box nil
 use-file-dialog nil
 use-short-answers t
 async-shell-command-buffer 'new-buffer
 async-shell-command-display-buffer nil
 grep-use-headings t
 save-interprogram-paste-before-kill t
 global-hl-line-sticky-flag 'window
 )

(global-hl-line-mode 1)
(save-place-mode 1)
(column-number-mode)
(global-visual-line-mode 1)
;; (global-visual-wrap-prefix-mode 1)
(global-subword-mode 1)

;; credits oantolin's config
(dolist (cmd '(narrow-to-region
               upcase-region
               downcase-region
               dired-find-alternate-file
               LaTeX-narrow-to-environment
               TeX-narrow-to-group
               narrow-to-page
               set-goal-column
               scroll-left
               scroll-right))
  (put cmd 'disabled nil))

(setopt display-line-numbers-type 'relative)
(add-hook 'prog-mode-hook #'display-line-numbers-mode)

(setopt
 whitespace-style
 '(face tabs
   spaces trailing
   space-before-tab newline indentation
   empty space-after-tab space-mark tab-mark))

(auto-save-visited-mode -1)

(setopt
 save-silently t
 confirm-kill-emacs 'yes-or-no-p
 view-read-only t
 custom-file (expand-file-name "custom.el" user-emacs-directory)
 safe-local-variable-directories
 '("~/d-sync/notes/")
 create-lockfiles nil
 backup-directory-alist '(("." . "~/.config/emacs/backups"))
 version-control t 
 delete-old-versions t
 kept-new-versions 5
 kept-old-versions 2
 )

(use-package undo-fu-session
  :init (undo-fu-session-global-mode)
  :custom (undo-fu-session-incompatible-files '("/COMMIT_EDITMSG\\'" "/git-rebase-todo\\'")))

(use-package vundo
  :bind
  (("C-x u" . vundo) ("C-z" . undo-only) ("C-S-z" . undo-redo) ("C-M-r" . undo-redo))
  :custom
  (vundo-compact-display t) (vundo-glyph-alist vundo-unicode-symbols))

(setopt undo-limit         (* 10 1024 1024)) ;  96 MiB. The change group at which this size is exceeded is the last one kept.
(setopt undo-strong-limit (* 10 1024 1024)) ; 128 MiB
;; The change group at which this size is exceeded is discarded itself (along with all older change
;; groups).There is one exception: the very latest change group is only discarded if it exceeds
;; ‘undo-outer-limit’.
(setopt undo-outer-limit (* 30 1024 1024)) ;   1 GiB
;;.If at garbage collection time the undo info for the current command exceeds this limit,Emacs
;;discards the info and displays a warning.This is a last ditch limit to prevent memory overflow.

(setopt global-auto-revert-non-file-buffers t
        auto-revert-check-vc-info t
        auto-revert-avoid-polling t)
(global-auto-revert-mode 1)

(add-hook 'savehist-save-hook
          (lambda ()
            (setq kill-ring
                  (mapcar #'substring-no-properties
                          (cl-remove-if-not #'stringp kill-ring)))))
(setopt
 history-length 2000
 save-place-limit nil
 savehist-additional-variables
 '(kill-ring command-history
             set-variable-value-history custom-variable-history
             query-replace-history read-expression-history
             minibuffer-history read-char-history face-name-history
             bookmark-history file-name-history
             mark-ring global-mark-ring search-ring regexp-search-ring register-alist extended-command-history))
(savehist-mode 1)

(global-set-key (kbd "C-x C-r") #'recentf)
(setopt recentf-max-menu-items 1000
        recentf-max-saved-items 1000)
(recentf-mode 1)

(file-name-shadow-mode 1)
(add-hook 'dired-mode-hook #'dired-hide-details-mode)
(add-hook 'dired-mode-hook #'dired-omit-mode)

(setopt
 dired-listing-switches "-agho --group-directories-first -S"
 dired-omit-files "\\`[.]?#\\|\\`[.][.]?\\'\\|^\\..*$"
 delete-by-moving-to-trash t
 dired-dwim-target t
 dired-kill-when-opening-new-dired-buffer nil ;; for single dired
 dired-auto-revert-buffer #'dired-directory-changed-p
 dired-create-destination-dirs 'ask
 dired-create-destination-dirs-on-trailing-dirsep t
 dired-open-extensions '(("png"  . "swayimg") ("pdf" . "sioyek") ("mp4"  . "mpv"))
 dired-clean-confirm-killing-deleted-buffers nil
 dired-movement-style 'bounded-files
 dired-mouse-drag-files t
 )

(setopt wdired-allow-to-change-permissions t
        wdired-create-parent-directories t)

(keymap-global-set "<remap> <dabbrev-expand>" 'hippie-expand)
(setopt hippie-expand-verbose t
        hippie-expand-dabbrev-skip-space t)

(use-package vertico :init (vertico-mode)
  :bind ((:map vertico-map ("C-v" . vertico-scroll-up) ("M-v" . vertico-scroll-down)
               ("DEL" . vertico-directory-delete-char) ("M-DEL" . vertico-directory-delete-word) ))
  :custom ;;(vertico-count 5)
  (read-extended-command-predicate #'command-completion-default-include-p)
  :init
  (setq minibuffer-prompt-properties
        '(read-only t cursor-intangible t face minibuffer-prompt))
  (add-hook 'minibuffer-setup-hook #'cursor-intangible-mode))

(use-package vertico-multiform :init (vertico-multiform-mode)
  :custom
  (vertico-multiform-commands
   '((load-theme grid) (consult-theme grid)
     (dired-goto-file flat) (consult-recoll buffer)
     (consult-dff unobtrusive) (d/insert-bookmark-link unobtrusive)
     (embark-act grid) (org-set-tags-command grid)
     ))

  (vertico-multiform-categories
   '((consult-grep buffer)
     (jinx grid) (embark-bindings grid) (embark-keybinding grid)
     (command flat) (file grid)
     (buffer flat (vertico-cycle . t)))))

(use-package consult :defer t
  :bind
  (;; C-c bindings (mode-specific-map)
   ("C-c h" . consult-history) ("C-c k" . consult-kmacro)
   ;; C-x bindings (ctl-x-map)
   ("C-x M-x" . consult-mode-command)
   ("C-x C-b" . ibuffer) ("C-x b" . consult-buffer)
   ("C-x 4 b" . consult-buffer-other-window)
   ("C-x r b" . consult-bookmark) ("C-x p b" . consult-project-buffer)
   ;; ("M-y" . consult-yank-pop) ;; Other custom bindings
   ;; M-g bindings (goto-map)
   ("M-g f" . consult-flycheck)
   ("M-g M-g" . consult-goto-line)
   ("M-g o" . consult-outline) ("M-g m" . consult-mark)
   ("M-g k" . consult-global-mark) ("M-g i" . consult-imenu)
   ("M-g s" . consult-eglot-symbols)
   ;; M-s bindings (search-map)
   ("M-s d" . consult-fd)
   ("M-s g" . consult-ripgrep) ("M-s m" . consult-man)
   ("M-s r" . consult-ripgrep)
   ("M-s i" . consult-info) ("M-s l" . consult-line)

   ("M-s e" . consult-isearch-history)
   ("M-s a" . consult-org-agenda)
   :map isearch-mode-map
   ("M-e" . consult-isearch-history) ("M-s e" . consult-isearch-history)
   ("M-s l" . consult-line) ("M-s L" . consult-line-multi)
   ;; Minibuffer history
   :map minibuffer-local-map
   ("M-s" . consult-history) ("M-r" . consult-history)

   :map org-mode-map
   ("M-g o" . consult-org-heading)
   ("M-g a" . consult-org-agenda))

  :custom
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref)
  (imenu-max-item-length nil)
  (consult-ripgrep-args
   "rg --null --line-buffered --color=never --max-columns=1000 \
      --path-separator / --smart-case --no-heading --with-filename \
      --line-number --search-zip -U")
  (consult-preview-excluded-buffers
   (lambda (buf)
     (or (string-match-p "ewm2" (buffer-name buf))
         (seq-some (lambda (entry)
                     (ignore-errors (buffer-match-p (car entry) buf)))
                   display-buffer-alist))))
  :config
  (delq 'consult-source-recent-file consult-buffer-sources)
  )

(defun d/consult-buffer-font (&optional buffer)
  "Pick a font family for BUFFER (default current buffer), with live preview."
  (interactive)
  (let* ((buf (or buffer (current-buffer)))
         (orig-face (buffer-local-value 'buffer-face-mode-face buf))
         (orig-mode (buffer-local-value 'buffer-face-mode buf))
         (selected
          (consult--read
           (font-family-list)
           :prompt (format "Font for %s: " (buffer-name buf))
           :require-match t
           :sort t
           :preview-key 'any
           :default (plist-get orig-face :family)
           :state (lambda (action cand)
                    (when (buffer-live-p buf)
                      (with-current-buffer buf
                        (pcase action
                          ('preview
                           (if cand
                               (progn
                                 (setq buffer-face-mode-face (list :family cand))
                                 (buffer-face-mode 1))
                             (setq buffer-face-mode-face orig-face)
                             (buffer-face-mode (if orig-mode 1 -1)))))))))))
    (when selected
      (with-current-buffer buf
        (setq buffer-face-mode-face (list :family selected))
        (buffer-face-mode 1)))))

(use-package orderless :demand t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion))))
  (completion-ignore-case t) (completion-pcm-leading-wildcard t)
  (completion-category-defaults nil)
  (orderless-matching-styles '(orderless-prefixes orderless-regexp))
  (read-buffer-completion-ignore-case t) (read-file-name-completion-ignore-case t)
  (orderless-smart-case nil))

(use-package embark :defer t
  :bind
  (("C-." . embark-act) ("C-;" . embark-act-all)
   ("M-." . embark-dwim) ("C-h B" . embark-bindings)
   ("C-h b" . embark-bindings) ("C-h M" . embark-bindings-in-keymap)

   (:map embark-general-map
         ("D" . d/sdcv)
         ("=" . quick-calc))
   (:map embark-identifier-map
         ("!" . shell-command-on-region)
         ("ch" . color-name-to-hex)
         ("cr" . color-name-to-rgb)
         ("D" . d/sdcv)
         ("(" . insert-parentheses)
         ("[" . insert-pair-map) )
   (:map embark-url-map
         ("b" . browse-url-at-point)
         ("e" . eww-open-in-new-buffer) )
   (:map embark-file-map
         ("b" . browse-url-of-dired-file))
   (:map embark-expression-map
         ("(" . insert-parentheses)
         ("[" . insert-pair-map))
   (:map embark-region-map
         ("(" . insert-parentheses)
         ("[" . insert-pair-map)
         ("D" . d/sdcv)
         ("=" . quick-calc))
   )


  :custom
  (prefix-help-command #'embark-prefix-help-command)
  (embark-indicators
   '(embark-minimal-indicator
     embark-highlight-indicator
     embark-isearch-highlight-indicator))
  (embark-confirm-act-all nil)
  )
(add-to-list 'display-buffer-alist `("\\*\\(Embark\\|Completions\\).*\\*"
									 nil (window-parameters (mode-line-format . none))))

(use-package embark-consult :defer t)

(defun d/sdcv (word)
  "Look up WORD with sdcv and show the result in a read-only buffer."
  (interactive
   (list (string-trim
          (read-string "sdcv: "
                       (if (use-region-p)
                           (buffer-substring-no-properties (region-beginning) (region-end))
                         (thing-at-point 'word t))))))
  (let ((buf (get-buffer-create "*sdcv*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (call-process "sdcv" nil t nil "-n" "--utf8-output" word))
      (goto-char (point-min))
      (special-mode)
      (setq-local outline-regexp "-->"
                  outline-minor-mode-cycle t)
      (outline-minor-mode 1))
    (pop-to-buffer buf)))

(use-package marginalia :init (marginalia-mode))

(use-package corfu :init (global-corfu-mode)
  :bind (:map corfu-map ("SPC" . corfu-insert-separator))
  :custom (corfu-auto nil) (corfu-auto-trigger ".")
  :config (corfu-history-mode) (corfu-echo-mode) (corfu-popupinfo-mode)
  (eldoc-add-command #'corfu-insert))

(use-package cape
  :bind ("C-c p" . cape-prefix-map)
  ("M-i" . cape-prefix-map)  ("C-'" . cape-prefix-map)
  :init
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-history)
  (add-hook 'completion-at-point-functions #'cape-keyword)
  (add-hook 'completion-at-point-functions #'cape-elisp-block)
  (add-hook 'completion-at-point-functions #'cape-abbrev))

(use-package tempel :hook (prog-mode . tempel-abbrev-mode)
  :bind (("M-+" . tempel-complete) ("M-*" . tempel-insert)))

(use-package ibuffer :ensure nil
  :bind ("C-x C-b" . ibuffer)
  :hook (ibuffer-mode . ibuffer-set-filter-groups-by-mode))

(setopt uniquify-buffer-name-style 'forward)

(add-to-list 'display-buffer-alist
             '((or (derived-mode . occur-mode)
                   (derived-mode . eshell-mode) (derived-mode . eat-mode)
                   (derived-mode . help-mode)
                   (derived-mode . term-mode) (derived-mode . compilation-mode)
                   (derived-mode . shell-mode) (derived-mode . grep-mode) (derived-mode . shell-command-mode)
                   (derived-mode . Buffer-menu-mode) (derived-mode . log-view-mode)
                   "\\*sdcv\\*")
               (display-buffer-reuse-mode-window display-buffer-at-bottom)
               (dedicated . t)
               (window-height . 0.3)
               (window-parameters . ((mode-line-format . none)))
               (post-command-select-window . t)))

(setopt isearch-lazy-count t
        search-whitespace-regexp ".*?")

(tooltip-mode -1)
(context-menu-mode -1)
(setopt mouse-autoselect-window t)

(winner-mode 1)

(setopt
 scroll-step 3
 scroll-margin 0
 mouse-wheel-progressive-speed nil
 mouse-wheel-scroll-amount '(1 ((control) . 1)  ((shift) . 2) ((meta) . 3))
 scroll-conservatively 101
 scroll-preserve-screen-position t
 pixel-scroll-precision-interpolate-page t)

;; (pixel-scroll-precision-mode 1)

;; (bind-keys ("C-v" . (lambda () (interactive) (ultra-scroll-down 200)))
           ;; ("M-v" . (lambda () (interactive) (ultra-scroll-up 200))))
(if d/on-foss (ultra-scroll-mode 1))

(setq fast-but-imprecise-scrolling t)

(setq repeat-exit-timeout 2) (put 'other-window 'repeat-map nil)
(repeat-mode 1)

(with-eval-after-load 'zone
  (zone-when-idle (* 60 5)))

(setq-default cursor-in-non-selected-windows nil
              bidi-paragraph-direction 'left-to-right)
(setopt bidi-inhibit-bpa t
        save-interprogram-paste-before-kill t
        highlight-nonselected-windows nil
        redisplay-skip-fontification-on-input t)

(use-package info :ensure nil
  :config
  (add-to-list 'Info-additional-directory-list "~/learn/info-manuals/"))

(use-package magit :defer t
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  (magit-diff-refine-hunk t)
  (magit-display-buffer-function #'magit-display-buffer-fullframe-status-v1)
  (magit-bury-buffer-function #'magit-restore-window-configuration))

(use-package ediff :ensure nil
  :custom (ediff-window-setup-function 'ediff-setup-windows-plain "Do actions from single frame")
  (ediff-split-window-function 'split-window-horizontally))

(use-package diff-mode :ensure nil
  :custom
  (diff-default-read-only t)
  (diff-font-lock-syntax 'hunk-also))

(use-package envrc :defer 2
  :config (envrc-global-mode 1)
  (setopt envrc-async t)
  (advice-add 'org-babel-eval :around #'envrc-propagate-environment))

(use-package esh-mode :ensure nil
  :hook (eshell-mode . (lambda () (setq outline-regexp eshell-prompt-regexp)))
  :custom
  (eshell-hist-ignoredups t)
  (eshell-kill-processes-on-exit 'ask)
  (eshell-aliases-file (expand-file-name "eshell/alias" user-emacs-directory)))

(use-package em-hist :ensure nil
  :bind ((:map eshell-hist-mode-map
               ("M-s" . nil)
               ("M-s r" . consult-ripgrep)
               ("M-s s" . consult-history)))
  :custom
  (eshell-buffer-maximum-lines 10000) (eshell-history-size 10000))

(use-package rio :unless d/on-droid
  :bind (:map project-prefix-map
              ("m" . project-rio))
  :config
  (defun project-rio ()
    "start a rio terminal for project"
    (interactive)
    (let* ((default-directory (project-root (project-current t)))
           (rio-buffer-name (project-prefixed-buffer-name "rio")))
      (rio current-prefix-arg)))
  )

(setopt
 tramp-use-ssh-controlmaster-options nil  ; use ~/.ssh/config multiplexing
 tramp-default-method "ssh"
 remote-file-name-inhibit-cache 60        ; cache remote stat 60s, less round-trips
 tramp-verbose 1                          ; quiet
 vc-handled-backends '(Git))

(setq vc-ignore-dir-regexp
      (format "\\(%s\\)\\|\\(%s\\)"
              vc-ignore-dir-regexp
              tramp-file-name-regexp))

(setq comint-pager "cat")
(setenv "MANPAGER" "cat") ;; or mxp script

(add-hook 'after-save-hook #'executable-make-buffer-file-executable-if-script-p)

(use-package flycheck :defer t
  :hook (prog-mode . flycheck-mode)
  :custom
  (flycheck-check-syntax-automatically '(save idle-change mode-enabled))
  (flycheck-idle-change-delay 3)
  (flycheck-checker-error-threshold 5000)
  (flycheck-emacs-lisp-load-path 'inherit)
  (flycheck-buffer-switch-check-intermediate-buffers t)
  (flycheck-display-errors-delay 0.25))

(use-package reformatter
  :hook
  (python-ts-mode . ruff-format-on-save-mode)
  (ess-r-mode . styler-format-on-save-mode)
  (bash-ts-mode . shell-format-on-save-mode)
  ;; (nix-ts-mode . nixfmt-rfc-format-on-save-mode)

  :config
  (reformatter-define ruff-check-fix :program "ruff"
    :args (list "check" "--fix" "--stdin-filename" input-file "-"))
  (reformatter-define ruff-format :program "ruff"
    :args (list "format" "--stdin-filename" input-file "-"))

  (reformatter-define pyblack-format :program "black"
    :args (list "black" "-"))

  (reformatter-define shell-format :program "shfmt" )

  (reformatter-define nixfmt-rfc :program "nixfmt")

  (reformatter-define eslint-format :program "eslint"
	:args (list "--fix-dry-run" "--stdin" "--stdin-filename" buffer-file-name)
	:stdin t :stdout nil )

  (reformatter-define prettier-format :program "prettier"
	:args (list "--stdin-filepath" buffer-file-name))

  (reformatter-define jinja-format :program "djlint"
	:args '("--reformat" "--quiet" "-"))
  )

(use-package eglot :defer t :ensure nil :unless d/on-droid
  :custom
  (eglot-autoshutdown t)
  (eglot-events-buffer-size 0)
  (eglot-sync-connect nil) (eglot-report-progress nil)
  (eglot-events-buffer-config '(:size 0 :format short))  
  (eglot-max-file-watches 5000)
  
  :config
  (fset #'jsonrpc--log-event #'ignore)
  (add-to-list 'eglot-server-programs '(nix-mode . ("nixd")))
  (add-to-list 'eglot-server-programs '(markdown-mode . ("harper-ls" "--stdio")))
  (add-to-list 'eglot-server-programs '(org-mode . ("harper-ls" "--stdio")))
  (add-to-list 'eglot-server-programs '(text-mode . ("harper-ls" "--stdio")))
  ;;   (add-to-list 'eglot-server-programs '(bash-ts-mode . ("bash-language-server")))
  ;;   (add-to-list 'eglot-server-programs '(markdown-mode . ("marksman")))
  )

(use-package flycheck-eglot :unless d/on-droid :after eglot :init (global-flycheck-eglot-mode))

(setopt xref-search-program 'ripgrep
        grep-command "rg ")

(use-package compile
  :hook (compilation-filter . ansi-color-compilation-filter)
  :bind ("M-#" . compile) ; M-! M-# M-& M-\
  ("M-s c" . compile)
  :custom
  (shell-command-switch "-c") ;; -i
  (compilation-scroll-output t)
  (compile-command nil)
  )

(use-package project :ensure nil
  :custom (project-compilation-buffer-name-function 'project-prefixed-buffer-name)
  (project-switch-use-entire-map t))

(use-package treesit :ensure nil
  ;; :mode
  ;; (("\\.tsx\\'" . tsx-ts-mode)
  ;;  ("\\.yaml\\'" . yaml-ts-mode) ("\\.toml\\'" . toml-ts-mode) ("\\.jsonrc\\'" . json-ts-mode)
  ;;   ("\\.json\\'" .  json-ts-mode)
  ;;  ("\\.jsx\\'" . tsx-ts-mode)
  ;;  ("\\.Dockerfile\\'" . dockerfile-ts-mode)
  ;;  ("\\.sh\\'" . bash-ts-mode))

  :custom
  (treesit-enabled-modes t)
  (treesit-font-lock-level 4)
  (standard-indent 2)
  ;; (major-mode-remap-alist
  ;;  '((c-mode . c-ts-mode) (c++-mode . c++-ts-mode) (nix-mode . nix-ts-mode)
  ;;    (csharp-mode . csharp-ts-mode) (css-mode . css-ts-mode)
  ;;    (java-mode . java-ts-mode) (js-mode . js-ts-mode) (html-mode . mhtml-ts-mode)
  ;;    (js-json-mode . json-ts-mode) ;; (org-mode . org-ts-mode) ;; not mature yet
  ;;    (python-mode . python-ts-mode) (julia-mode . ess-julia-mode)
  ;;    (typescript-mode . typescript-ts-mode) (sh-mode . bash-ts-mode) (shell-script-mode . bash-ts-mode)
  ;;    (ruby-mode . ruby-ts-mode) (rust-mode . rust-ts-mode)
  ;;    (toml-mode . toml-ts-mode) (yaml-mode . yaml-ts-mode)))
  )

(use-package devdocs-browser
  :bind ("C-c d v" . devdocs-browser-open-in)
  :custom
  (devdocs-browser-major-mode-docs-alist
   '((c++-ts-mode "cpp")
     (c-ts-mode "c")
     (go-ts-mode "go")
     (python-ts-mode "Python")
     (emacs-lisp-mode "elisp")
     (rust-ts-mode "rust")
     (cmake-mode "CMake")))

  (devdocs-browser-highlight-lang-mode-alist
   '(("c" . c-ts-mode)
     ("cpp" . c++-ts-mode)
     ("py" . python-ts-mode)
     ("bash" . bash-ts-mode)
     ("shell" . bash-ts-mode)
     ("python" . python-ts-mode)))

  (devdocs-browser-data-directory (expand-file-name "var/devdocs" user-emacs-directory)))

(use-package prog-mode :ensure nil :hook (prog-mode . hs-minor-mode) (prog-mode . outline-minor-mode))

(use-package hi-lock
  :hook (prog-mode . highlight-marker-mode)
  :config
  (define-minor-mode highlight-marker-mode
    "A minor mode that toggles a chunk of functionality."
    :init-value nil
    (let ((regexps
           `((, (rx (or "FIXME:" "fixme:")) . hi-red-b)   ; fixme
             (, (rx (or "NOTE:" "note:")) . hi-blue)      ; note
             (, (rx (or "TODO:" "todo:")) . hi-green)     ; todo
             (, (rx (group (repeat 8 digit)) "T") . org-date) ; date 20250228T  (denote style)
             (, (rx "T" (group (repeat 6 digit))) . org-modeline-clock)))) ; time T201020

      (if highlight-marker-mode
          (dolist (regexp regexps)
            (highlight-regexp (car regexp) (cdr regexp)) )
        (dolist (regexp regexps)
          (unhighlight-regexp (car regexp)))))
    )
  )

(electric-pair-mode 1)

;; credits to oantolin's config
(bind-keys :prefix-map insert-pair-map
           :prefix "M-]"
           ("d" . delete-pair)
           ([t] . insert-pair))
(global-set-key (kbd "C-M-z") #'delete-pair)
(setopt delete-pair-blink-delay 0.1)

(define-advice insert-pair (:filter-args (args) numeric-prefix)
  (cons (prefix-numeric-value (car args)) (cdr args)))

(use-package paren :ensure nil
  :hook (after-init . show-paren-mode)
  :custom
  (show-paren-highlight-openparen t) (show-paren-context-when-offscreen t)
  (show-paren-delay 0) (show-paren-style 'parenthesis) (show-paren-context-when-offscreen 'overlay)
  )

(use-package colorful-mode :unless d/on-droid
  :config (global-colorful-mode))

(use-package rainbow-delimiters :defer t
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package combobulate :after treesit
  :preface (setq combobulate-key-prefix "C-c o")
  :hook
  ((python-ts-mode . combobulate-mode) (css-ts-mode . combobulate-mode)
   (bash-ts-mode . combobulate-mode)))

(use-package proced
  :bind ("C-x x p" . 'proced)
  :custom
  (proced-enable-color-flag t)
  (proced-format '(user start time pcpu pmem rss args))
  (proced-sort 'pmem)
  (proced-auto-update-flag t))

(use-package python :ensure nil
  :bind (:map python-mode-map ("C-c C-d" . devdocs-browser-open))
  :custom
  ;; (python-forward-sexp-function nil)
  (python-indent-guess-indent-offset-verbose nil))

(unless d/on-droid (use-package nix-ts-mode) )

(use-package js :ensure nil :mode ("\\.jsx\\'" . js-jsx-mode)
  ("\\.vue\\'" . js-ts-mode))

(use-package verb :after org :unless d/on-droid
  :config (define-key org-mode-map (kbd "C-c C-r") verb-command-map))

(defun color-convert (color format)
  "Convert COLOR to FORMAT using color library.
   No prefix: copy.
   C-u: insert.
   Numeric: insert all."
  (interactive
   (list (read-color "Color: " t nil t)
         (if (numberp current-prefix-arg) 'all
           (intern (completing-read "To: "
                                    '("hex" "rgb" "hsl" "oklch" "oklab" "lch" "lab")
                                    nil t)))))
  (require 'color)
  (let* ((rgb  (color-name-to-rgb color))
         (ok   (apply #'color-srgb-to-oklab rgb))
         (lab  (apply #'color-srgb-to-lab rgb))
         (->ch (lambda (a b)
                 (list (sqrt (+ (* a a) (* b b)))
                       (mod (* (/ (atan b a) float-pi) 180) 360))))
         (cvt  (lambda (f)
                 (pcase f
                   ('hex   (apply #'color-rgb-to-hex (append rgb '(2))))
                   ('rgb   (apply #'format "rgb(%d %d %d)"
                                  (mapcar (lambda (x) (round (* 255 x))) rgb)))
                   ('hsl   (seq-let (h s l) (apply #'color-rgb-to-hsl rgb)
                             (format "hsl(%.1f %.1f%% %.1f%%)"
                                     (* 360 h) (* 100 s) (* 100 l))))
                   ('oklch (seq-let (L a b) ok
                             (apply #'format "oklch(%.3f %.4f %.2f)"
                                    (cons L (funcall ->ch a b)))))
                   ('oklab (apply #'format "oklab(%.3f %.4f %.4f)" ok))
                   ('lch   (seq-let (L a b) lab
                             (apply #'format "lch(%.2f %.4f %.2f)"
                                    (cons L (funcall ->ch a b)))))
                   ('lab   (apply #'format "lab(%.2f %.4f %.4f)" lab)))))
         (fmts '(hex rgb hsl oklch oklab lch lab))
         (out  (if (eq format 'all)
                   (mapconcat (lambda (f) (format "%s: %s" f (funcall cvt f))) fmts "\n")
                 (funcall cvt format))))
    (cond ((numberp current-prefix-arg) (insert out "\n"))
          ((consp   current-prefix-arg) (insert out))
          (t (kill-new out) (message "%s → %s [copied]" color out)))))

;; access phone storage as default
;; Better is to symlink file to ~/ itself

;;(setq default-directory "/storage/emulated/0/")

(when d/on-droid
  (custom-set-variables
   '(touch-screen-precision-scroll t)
   '(touch-screen-display-keyboard t)
   '(browse-url-android-share t)
   '(touch-screen-enable-hscroll nil "Avoid horizontal scroll that stutters"))

  ;; credits to https://github.com/danijelcamdzic/dotemacs/
  (setq display-buffer-alist
        '((".*" (display-buffer-same-window) (inhibit-same-window . nil))))
  )

(use-package doc-view :ensure nil
  :bind ((:map doc-view-mode-map
               ("M-g M-g" . doc-view-goto-page)
               ("<f8>" . doc-view-presentation)
               ("j" . doc-view-next-line-or-next-page)
               ("k" . doc-view-previous-line-or-previous-page)
               ("C-v" . doc-view-scroll-up-or-next-page)
               ("M-v" . doc-view-scroll-down-or-previous-page)
               ("I" . d/doc-view-theme)
               ))
  :hook (doc-view-mode . (lambda () (setq-local pixel-scroll-precision-mode nil)))
  :custom-face (doc-view-svg-face ((t (:background "#000000" :foreground "#ffffff"))))
  :custom
  (doc-view-continuous t)
  (image-cache-eviction-delay 10))

(defun d/doc-view-theme ()
  "Toggle between dark and reading mode in Doc-view buffer."
  (interactive)
  (let ((choice (completing-read "theme Color: " '("black" "reader" "white" "tokyonight") nil t)))
    (cond
     ((string= "black" choice)
      (set-face-attribute 'doc-view-svg-face nil :background "#050505" :foreground "#ffffff"))
     ((string= "reader" choice)
      (set-face-attribute 'doc-view-svg-face nil :background "#edd1b0" :foreground "#000000"))
     ((string= "tokyonight" choice)
      (set-face-attribute 'doc-view-svg-face nil :background "#24283b" :foreground "#fefefe"))
     ((string= "white" choice)
      (set-face-attribute 'doc-view-svg-face nil :background "#fefefe" :foreground "#000000"))))
  (doc-view-next-page) (doc-view-previous-page))

(use-package nov :mode ("\\.epub\\'" . nov-mode)
  :hook
  (nov-mode . nov-imenu-setup)
  (nov-mode . d/reading-mode)
  :custom
  (nov-text-width t)
  (imenu-flatten "prefix")
  (nov-shr-rendering-functions '((img . nov-render-img) (title . nov-render-title))))

(define-minor-mode d/reading-mode
  "Zen reading mode with no bars and bar cursor."
  :init-value nil
  (if d/reading-mode
      (progn
        (mode-line-invisible-mode 1) (hl-line-mode -1) (blink-cursor-mode -1)
        (olivetti-mode 1)
        (setq-local line-spacing '(0.5 . 0.5))
        (setq-local cursor-type 'bar))
    (progn
      (mode-line-invisible-mode -1) (hl-line-mode 1)
      (setq-local line-spacing nil)
      (setq-local cursor-type t))
    ))

(setopt
 fast-read-process-output nil
 ;; mail-user-agent 'gnus-user-agent ;; why open gnus?
 ;; read-mail-command #'gnus
 message-confirm-send t
 message-forward-as-mime t
 message-send-mail-function #'smtpmail-send-it)

;; from prot's config
(add-hook 'message-setup-hook #'message-sort-headers)
(setq mail-user-agent 'message-user-agent
      message-mail-user-agent t) ; use `mail-user-agent'
(setq mail-header-separator "--text follows this line--")
(setq message-elide-ellipsis "\n> [... %l lines elided]\n")
(setq message-citation-line-function #'message-insert-formatted-citation-line)
(setq message-citation-line-format (concat "> From: %f\n"
                                           "> Date: %a, %e %b %Y %T %z\n"
                                           ">")
      message-ignored-cited-headers "") ; default is "." for all headers
(setq message-kill-buffer-on-exit t)
;; (add-to-list 'mm-body-charset-encoding-alist '(utf-8 . base64))
(setq message-wide-reply-confirm-recipients nil)
(add-hook 'dired-mode-hook #'turn-on-gnus-dired-mode)

(use-package smtpmail :unless d/on-droid
  ;; :after gnus
  :custom
  (starttls-use-gnutls t)
  (send-function 'smtpmail-send-it)
  (message-send-mail-function 'smtpmail-send-it)
  (mail-from-style 'angles)
  (smtpmail-debug-info t)
  (mail-signature message-signature)
  (smtpmail-debug-verb t))

(setopt
 user-mail-address "dilip@fossunited.org"
 user-full-name "Dilip G"
 smtpmail-default-smtp-server "smtp.gmail.com"
 smtpmail-smtp-server "smtp.gmail.com"
 smtpmail-smtp-service 587
 message-server-alist '(("dilip@fossunited.org"
                         . "smtp smtp.gmail.com 587"))
 message-signature "Best,\nDilip G\nFOSS United"
 compose-mail-user-agent-warnings nil)

(use-package gnus
  :hook
  (gnus-group-mode . gnus-topic-mode)
  (gnus-summary-mode . turn-on-gnus-mailing-list-mode)
  :bind (("C-c d g" . gnus))
  :custom
  (gnus-home-directory (expand-file-name "feeds/gnews" user-emacs-directory))
  (gnus-directory (expand-file-name "news" gnus-home-directory))
  (gnus-cache-directory (nnheader-concat gnus-directory "cache/"))
  (message-directory (expand-file-name "mail" gnus-home-directory))
  (gnus-startup-file (expand-file-name "newsrc" gnus-home-directory))
  (gnus-message-archive-group '((format-time-string "sent.%Y")))
  (gnus-article-save-directory (expand-file-name "saved" gnus-home-directory))
  (gnus-widen-article-window t)
  (gnus-completion-styles completion-styles)
  (gnus-auto-expirable-newsgroups
   "nnimap\\+.*:\\[Gmail\\]/\\(Trash\\|Spam\\)")
  (gnus-options-subscribe "^nnnostr")
  (gnus-save-newsrc-file nil)
  (gnus-read-newsrc-file nil)
  (gnus-search-use-imap t)
  (Gnus-expiry-wait 7)
  (nnimap-expunge t)
  (mm-automatic-display
   '("text/plain"
     "text/enriched"
     "text/richtext" "application/emacs-lisp" "application/x-emacs-lisp" "text/x-org" "text/markdown"
     "text/html"))
  (nnimap-fetch-partial-articles t)
  (mm-inline-large-images nil)

  (gnus-select-method
   '(nnnil ""))

  (gnus-secondary-select-methods
   '((nntp "feedbase"
           (nntp-open-connection-function nntp-open-tls-stream) ; feedbase does not do STARTTLS (yet?)
					 (nntp-connection-timeout 5)
           (nntp-port-number 563) (nntp-address "feedbase.org") )
     ;; (nntp "gwene" (nntp-address "news.gwene.org"))
		 ;;  		 (nntp-open-connection-function nntp-open-network-stream) (nntp-connection-timeout 5) )
     ;; (nntp "news.gmane.io"
		 ;;  		 (nntp-open-connection-function nntp-open-network-stream)
		 ;;  		 (nntp-connection-timeout 5))
	   ;; (nntp "yhetil" (nntp-address "news.yhetil.org"))
     (nnrss "")
     ))

  (gnus-server-alist '(
					   ("archive" nnfolder "archive"
						(nnfolder-directory "~/.config/emacs/feeds/gnews/mail/archive")
						(nnfolder-active-file "~/.config/emacs/feeds/gnews/mail/archive/active")
						(nnfolder-get-new-mail nil) (nnfolder-inhibit-expiry t))
					   ))

  ;; refer: https://github.com/redguardtoo/mastering-emacs-in-one-year-guide/blob/master/gnus-guide-en.org
  (gnus-thread-sort-functions '(gnus-thread-sort-by-most-recent-date gnus-thread-sort-by-score))
  (gnus-use-cache t)
  (gnus-thread-hide-subtree t)
  ;; (gnus-activate-level 2)

  (gnus-auto-center-summary nil)
  (gnus-asynchronous t)

  ;;; credits - https://libreddit.kavin.rocks/r/emacs/comments/1cfv84p/tipps_on_gnus_summary_formatting/ - u/ballfresno
  ;; (gnus-summary-line-format "%1{%U%R%O %4k%} %3{%&user-date;%*%ud│%}%I%(%-16,16f%) %4{%s%}\n")
  (gnus-user-date-format-alist
   '(((gnus-seconds-today) . " %k:%M")
     ((+ (gnus-seconds-today) (* 24 3600)) . " %l %p")
     (604800 . " %a")
     (31536000 . "%e %b")
     (t . " %Y")))

  (gnus-summary-line-format
   (concat
    "%0{%U%R%z%}"
    "%3{│%}" "%1{%d%}" "%3{│%}" ;; date
    "  "
    "%4{%-20,20f%}"               ;; name
    "  "
    "%3{│%}"
    " "
    "%1{%B%}"
    "%s\n"))

  (gnus-group-line-format "%M%S%p%P%5y:%B%(%G%)\n")

  (gnus-topic-line-format "%i[ %(%{%n%}%) -- %g | %A ]%v\n")

  (gnus-summary-thread-gathering-function 'gnus-gather-threads-by-references)

      ;;; credits - https://github.com/jbranso/.emacs.d/blob/master/lisp/init-gnus.org
  (gnus-sum--tree-indent " ")
  (gnus-sum-thread-tree-indent " ")
  (gnus-sum-thread-tree-false-root "○ ")
  (gnus-sum-thread-tree-single-indent "◎ ")
  (gnus-sum-thread-tree-leaf-with-other "├► ")
  (gnus-sum-thread-tree-root "● ")
  (gnus-sum-thread-tree-single-leaf "╰► ")
  (gnus-sum-thread-tree-vertical "│")


  ;; Yay (seen here: `https://github.com/cofi/dotfiles/blob/master/gnus.el')
  ;; (gnus-cached-mark ?󰃨)
  ;; (gnus-canceled-mark ?󱞐)
  ;; (gnus-del-mark ?󰆴)
  ;; gnus-dormant-mark ?⚐
  ;; (gnus-expirable-mark ?♻)
  ;; (gnus-forwarded-mark ?)
  ;; gnus-killed-mark ?☠
  ;; gnus-process-mark ?⚙
  ;; (gnus-read-mark ?󰑇)
  ;; (gnus-recent-mark ?✩)
  ;; (gnus-replied-mark ?↺)
  ;; (gnus-unread-mark ?)
  ;; gnus-unseen-mark ?★
  ;; gnus-ticked-mark ?⚑

  :config
  (setq nnrss-group-alist '( ("manga" "https://nyaa.si/?page=rss&c=3_1&f=0") ) )
  (gnus-demon-add-handler 'gnus-group-save-newsrc 5 t) ;; minutes
  (gnus-demon-init)
  (if d/on-foss (load-file "~/d-sync/feeds/gnews/privmail.el"))
  )

(use-package gnus-group
  :bind
  (:map gnus-group-mode-map
        ("M-g" . goto-map)
        ("M-&") ("M-n") ("M-p") ; Gnus taking over useful keybindings
        ("C-&" . gnus-group-universal-argument)))

(use-package gnus-art
  :bind
  (:map gnus-article-mode-map
        ("C-h b") ; come on Gnus, that key binding is sacred!
        ("M-&")   ; also pretty important
        ("C-&" . gnus-summary-universal-argument)
        ("M-g" . goto-map)
        ("{" . backward-paragraph)
        ("}" . forward-paragraph)))

(use-package gnus-sum
  :bind
  (:map gnus-summary-mode-map
        ("-" . gnus-summary-hide-thread)
        ("+" . gnus-summary-show-thread)
        ("M-&")   ; also pretty important
        ("C-&" . gnus-summary-universal-argument)
        ("M-g" . goto-map) ; rescan is also on Z G, and I use that prefix a lot!
        ("M-a" . gnus-symbolic-argument)))

(use-package gnus-srvr
  :bind
  (:map gnus-server-mode-map
        ("q" . quit-window)))

(use-package nnflux :unless d/on-droid
  :load-path "~/projects/nnflux/" :after gnus
  )
(use-package nnnostr :unless d/on-droid
  :load-path "~/projects/nnnostr/" :after gnus
  )

(use-package notmuch :unless d/on-droid
  :custom
  (notmuch-show-logo nil) (notmuch-column-control 1.0)
  (notmuch-hello-auto-refresh t) (notmuch-hello-recent-searches-max 20)
  (notmuch-hello-thousands-separator "")
  (notmuch-hello-sections '(notmuch-hello-insert-header notmuch-hello-insert-saved-searches notmuch-hello-insert-search notmuch-hello-insert-alltags))
  (notmuch-show-all-tags-list t) (notmuch-search-oldest-first nil)
  (notmuch-search-result-format
   '(("date" . "%12s  ")
     ("count" . "%-7s  ")
     ("authors" . "%-20s  ")
     ("subject" . "%-80s  ")
     ("tags" . "(%s)")))
  (notmuch-tree-result-format
   '(("date" . "%12s  ")
     ("authors" . "%-20s  ")
     ((("tree" . "%s")
       ("subject" . "%s"))
      . " %-80s  ")
     ("tags" . "(%s)")))

  (notmuch-show-empty-saved-searches t)
  (notmuch-archive-tags nil) ; I do not archive email
  (notmuch-message-replied-tags '("+replied"))
  (notmuch-message-forwarded-tags '("+forwarded")) (notmuch-show-mark-read-tags '("-unread"))
  (notmuch-draft-tags '("+draft")) (notmuch-draft-folder "drafts")
  (notmuch-draft-save-plaintext 'ask)
  (notmuch-fcc-dirs nil) ;; no saving outgoing mails

  (notmuch-mua-compose-in 'current-window) (notmuch-mua-hidden-headers nil)
  (notmuch-address-command 'internal) (notmuch-address-use-company nil)
  (notmuch-always-prompt-for-sender t)
  (notmuch-mua-cite-function 'message-cite-original-without-signature)
  (notmuch-mua-reply-insert-header-p-function 'notmuch-show-reply-insert-header-p-never)
  (notmuch-mua-user-agent-function nil) (notmuch-maildir-use-notmuch-insert t)
  (notmuch-crypto-process-mime t) (notmuch-crypto-get-keys-asynchronously t)
  (notmuch-show-relative-dates t) (notmuch-show-all-multipart/alternative-parts nil)
  (notmuch-show-indent-messages-width 0) (notmuch-show-indent-multipart nil)
  (notmuch-show-part-button-default-action 'notmuch-show-view-part)
  (notmuch-show-text/html-blocked-images ".") ; block everything
  (notmuch-wash-wrap-lines-length 120) (notmuch-unthreaded-show-out nil)
  (notmuch-message-headers '("To" "Cc" "Subject" "Date"))
  (notmuch-message-headers-visible t))

(use-package elfeed :unless d/on-droid
  ;; :custom
  ;; (elfeed-feeds '(("https://planet.emacslife.com/atom.xml" emacs)))
  )

(use-package miniflux :unless d/on-droid
  :vc "https://github.com/bladrome/miniflux.el"
  :config
  (setq miniflux-server "https://reader.fossunited.org")
  (setq miniflux-token ""))

(use-package url :ensure nil
  :custom (url-privacy-level 'high) ;; reddit/SO does not like it 'paranoid
  :config (url-setup-privacy-info))

(use-package shr :ensure nil :demand t
  :custom-face (shr-text ((t (:height 1.1 :inherit variable-pitch-text))))
  :custom (shr-bullet "⦿ ") (shr-width 100) (shr-max-image-proportion 0.5)
  (shr-use-colors nil) (shr-use-fonts nil))

(use-package eww :ensure nil :demand t
  :hook
  (eww-after-render . (lambda () (d/eww-readable) (setq-local line-spacing '0.4)))
  :custom
  (eww-auto-rename-buffer 'title) (shr-use-fonts t)
  :config
  (defun d/eww-readable ()
    "Use more opinionated `eww-readable'.

Set width is set to `current-fill-column'.  Adjust size of
images."
    (interactive)
    (let ((shr-width (current-fill-column))
          (shr-max-image-proportion 0.35))
      (eww-readable)))

  (setq d/search-engines
        '(
          ("go google" . "https://google.com/search?q=%s")
          ("ddg duckduckgo" . "https://duckduckgo.com/?q=%s")
          ("yt invidious" . "https://yewtu.be/search?q=%s")
          ("sxng searxng" . "https://searxng.world/search?q=%s")
          ("mg marginalia rss" . "https://marginalia-search.com/search?query=")
          ("feedle rss" . "https://feedle.world/search?query=")
          ("lists gnu mail" . "https://yhetil.org/")
          ))

  (defun d/search-eww (term)
    "Search for a term using an engine."
    (interactive "MTerm: ")
    (let* ((url
            (cdr (assoc (completing-read "Engine: " d/search-engines) d/search-engines))))
      (if (equal url nil) (message "Error: search engine unknown.")
        (eww (format url (url-hexify-string term))))))
  )

(use-package browse-url :ensure nil :unless d/on-droid
  :config
  (setq browse-url-handlers '((".*" . ewm-handle-link))
        browse-url-browser-function #'ewm-handle-link
        browse-url-secondary-browser-function #'ewm-handle-link
        browse-url-generic-program "d-stuff")
  )

(use-package mpc
  :bind (("C-c d m" . mpc)
         (:map mpc-mode-map
               ("SPC" . mpc-playlist-add)
               ("RET" . mpc-select)
               ("C-k" . mpc-playlist-delete)
               ("m" . mpc-select-dwim)
               ("C-r" . mpc-songs-search)
               ("f" . mpc-ffwd)
               ("b" . mpc-rewind)
			   ("." . mpc-play-at-point) ("u" . mpc-update)
               ))
  :custom (mpc-browser-tags '(Title))
  :config
  (defun mpc-select-dwim ()
    (interactive)
    (mpc-select-toggle)
    (next-line)
    ))

(use-package modus-themes :ensure nil :demand t
  :init (require-theme 'modus-themes)
  :custom-face
  (minibuffer-nonselected ((t (:inverse-video t))))
  ;; (region ((t :extend nil)))
  :custom
  (modus-themes-italic-constructs t) (modus-themes-bold-constructs t)
  (modus-themes-mixed-fonts t)

  (modus-themes-headings
   '((1 . (variable-pitch 1.5))
     (2 . (1.3))
     (agenda-date . (regular 1.1))
     (agenda-structure . (variable-pitch light 1.3))
     (t . (1.1))))

  (modus-vivendi-palette-overrides
   '(
     (bg-main        "#000000") (bg-dim         "#0a0f0a")
     (bg-active      "#111c17") (bg-inactive    "#1b2a24")

     (fg-main     "#ffffff") (fg-dim      "#b4aeae")

     (fg-heading-1  "#ab82ff") (fg-heading-2  "#fab387") (prose-tag "#ffe")
     (mail-subject  "#6ae4b9")
     
     (cursor "#5fd7af") (bg-completion "#248f6c") (bg-hl-line "#142f2b") ;;seagreen
     ;; (cursor "#7aa2f7") (bg-completion "#2a2e3b") (bg-hl-line "#24283b") ;; tokyonight
     ;; (cursor "#528bff") (bg-completion "#3e4451") (bg-hl-line "#2c313c") ;; onedark
     ;; (cursor "#9fc5e8") (bg-completion "#2a2f3a") (bg-hl-line "#212530") ;; Moonlight
     ;; (cursor "#89b4fa") (bg-completion "#292d3e") (bg-hl-line "#222538") ;; Palenight
     ;; (cursor "#d3869b") (bg-completion "#665c54") (bg-hl-line "#3c3836") ;; Gruvbox Dark Hard
     ;; (cursor "#a7c080") (bg-completion "#2a2e26") (bg-hl-line "#232823") ;; Everforest
     ;; (cursor "#f2cdcd") (bg-completion "#6d4f4f") (bg-hl-line "#3e2f2f") ;; Catppuccin Mocha
     ;; (cursor "#e0def4") (bg-completion "#44415a") (bg-hl-line "#2a273f") ;; Rose Pine

     (bg-region     bg-completion) (fg-region unspecified)
     (bg-tab-bar bg-main) (bg-tab-current bg-region) (bg-tab-other bg-dim)

     (fringe unspecified)
     (bg-mode-line-active bg-inactive)
     (bg-line-number-active  bg-main) (bg-line-number-inactive  bg-main)
     (fg-line-number-active fg-dim) (fg-line-number-inactive border)
     (border-mode-line-active fg-heading-1) (border-mode-line-inactive unspecified)
     ))

  :config
  (load-theme 'modus-vivendi t))

(add-to-list 'custom-theme-load-path (locate-user-emacs-file "themes/"))

(setopt
 mode-line-format
 '("%e" " "
   mode-line-modified "   "              ; was "%+", clickable to toggle read-only
   mode-line-buffer-identification "  "  ; click: previous buffer, right click: next
   mode-line-position                    ; line, column and scroll, clickable menu
   mode-line-format-right-align
   mode-line-misc-info "  "              ; appt countdown, org-timer, clock, battery
   (vc-mode vc-mode) "  "                ; clickable VC menu
   mode-line-modes "  ")                 ; major mode and collapsed minor-mode menu
 mode-line-collapse-minor-modes t
 mode-line-position-column-line-format '(" %l:%c"))

(global-set-key (kbd "<f9>") 'mode-line-invisible-mode)

(modus-themes-with-colors
  (custom-set-faces
   ;; Add "padding" to the mode lines
   `(tab-bar  ((,c :height 0.75)))
   `(mode-line ((,c :height 0.9  :box (:line-width 5 :color ,bg-mode-line-active))))
   `(mode-line-active ((,c :height 0.9 :box (:line-width 5 :color ,bg-mode-line-active))))
   `(mode-line-inactive ((,c :height 0.9 :box (:line-width 5 :color ,bg-mode-line-inactive))))))

(use-package olivetti :defer t :custom (olivetti-body-width 100)
  :hook (org-mode Info-mode help-mode gnus-group-mode gnus-article-mode markdown-ts-mode eww-mode))
;; (add-hook 'olivetti-mode-hook #'variable-pitch-mode)

(setopt
 tab-bar-format
 '(tab-bar-format-menu-bar tab-bar-format-history
                           tab-bar-format-tabs-groups tab-bar-separator
                           tab-bar-format-align-right
                           )
 ;; tab-bar-auto-width-max nil
 tab-bar-show 1
 tab-bar-close-button-show nil)
(tab-bar-mode t) (tab-bar-history-mode 1)
;; (global-tab-line-mode 1)

(use-package org :ensure nil :defer t
  :hook
  (org-mode . variable-pitch-mode)
  (org-mode . org-indent-mode)

  :bind (
         ("C-c t i" . org-timer-set-timer)

         (:map org-mode-map
               ("C-c l" . org-store-link)
               ("M-n" . org-shiftdown) ("M-p" . org-shiftup)
               ("C-x C-n" . org-next-item) ("C-x C-p" . org-previous-item)
               ("M-g M-n" . org-next-item) ("M-g M-p" . org-previous-item)
               ))

  :custom
  (org-ellipsis " [...]")
  (org-use-sub-superscripts '{})
  (org-log-done 'note) (orgl-log-reschedule 'note)
  (org-log-into-drawer t)
  (org-export-exclude-tags '("noexport" "ignore") "excludes these tagged heading from export")
  (org-latex-compiler "lualatex" "Lualatex is fast and gets custom font too") ;; i moved to typst
  (org-todo-keywords
   '((sequence "TODO(t)" "ONGO(o)" "WAIT(w)" "|" "DONE(d)" "SKIP(s)") ))
  (org-todo-keyword-faces
   '(("ONGO" . org-agenda-clocking) ("WAIT" . org-sexp-date) ("SKIP" . org-agenda-dimmed-todo-face)))

  (org-priority-highest 1) (org-priority-lowest  5) (org-priority-default 3)

  (org-clock-in-switch-to-state "STARTED")
  
  (org-refile-targets '( (org-agenda-files :maxlevel . 5) (nil :maxlevel . 6) ))

  (org-directory "~/d-sync/notes/")
  (org-default-notes-file (concat org-directory "d-brain.org")) ;; my second brain in OBTF
  (org-pretty-entities t) (org-hide-emphasis-markers t)
  (org-list-allow-alphabetical t)

  (org-fontify-whole-heading-line t) (org-fontify-quote-and-verse-blocks t)

  (org-hierarchical-todo-statistics nil)

  (org-special-ctrl-k t) (org-special-ctrl-a/e t)
  (org-insert-heading-respect-content t)

  (org-image-actual-width nil)

  :config
  ;; Save Org buffers after refiling!
  (advice-add 'org-refile :after 'org-save-all-org-buffers)  )

(defun d/org-activity()
  "Make temp activity buffer for org tags."
  (interactive)
  (with-current-buffer (completing-read "File: " '("foss.org" "d-brain.org"))
    (let ((org-export-select-tags (completing-read-multiple "tags: " (org-get-buffer-tags))))
      (org-export-to-buffer 'org (format "export %s.org" org-export-select-tags)))
    (org-mode) (delete-other-windows)
    ))
(global-set-key (kbd "C-x C-a C-o") #'d/org-activity)

;;; Org agenda
;; show agenda if idle to get back to tasks
;; (run-with-idle-timer 600 t
;;                      (lambda ()
;;                        (unless (or (minibufferp) (derived-mode-p 'org-agenda-mode))
;;                          (org-agenda nil "d"))))
(use-package org-agenda :ensure nil :demand t
  :init (org-agenda nil "a") ;; open agenda as dashboard
  :bind ( ("C-c a" . org-agenda) ("M-j" . org-agenda)
          (:map org-agenda-mode-map
                ("C-x C-k" . org-agenda-exit)
                ("n" . org-agenda-next-item)
                ("p" . org-agenda-previous-item)))

  ;; :hook (org-agenda-finalize . org-agenda-entry-text-mode)
  :custom
  (org-agenda-restore-windows-after-quit t)
  (org-agenda-window-setup 'only-window)
  (org-agenda-span 1)
  (org-agenda-start-day "+0d")
  (org-agenda-start-on-weekday nil)
  (org-agenda-sticky t)                 ; one buffer per view, M-j returns instantly
  (org-agenda-current-time-string "← now ───────────────────────────────────────────────")
  (org-agenda-time-grid '((daily today require-timed) (1100 1500 1800 2100) " :: " "┄┄┄┄┄┄"))
  (org-agenda-prefix-format
   '((agenda . "  %?-2i %t ")
     (todo . " %i %-12:c")
     (tags . " %i %-12:c")
     (search . " %i %-12:c")))

  ;; Hide noise and duplicates (from Prot's agenda settings)
  (org-agenda-skip-scheduled-if-done t)
  (org-agenda-skip-deadline-if-done t)
  (org-agenda-skip-scheduled-if-deadline-is-shown t)
  (org-agenda-skip-timestamp-if-deadline-is-shown t)
  (org-agenda-skip-deadline-prewarning-if-scheduled 1)
  (org-agenda-skip-comment-trees t)
  (org-agenda-todo-ignore-scheduled 'future) ; keep later-scheduled items out of TODO blocks
  (org-agenda-todo-ignore-deadlines 'far)
  (org-agenda-dim-blocked-tasks t)

  ;; Ordering and display
  (org-agenda-sorting-strategy
   '((agenda habit-down time-up priority-down category-keep)
     (todo priority-down category-keep)
     (tags priority-down category-keep)
     (search category-keep)))
  (org-agenda-sort-notime-is-late t)
  (org-agenda-show-future-repeats 'next)
  (org-agenda-move-date-from-past-immediately-to-today t)
  (org-agenda-time-leading-zero t)
  (org-agenda-default-appointment-duration 60)
  (org-agenda-tags-column 0)

  ;; Logging and clock views (press `l' in the agenda)
  (org-agenda-log-mode-items '(closed clock))
  (org-agenda-clockreport-parameter-plist '(:link t :maxlevel 2))

  (org-agenda-files
   '("~/d-sync/notes/d-brain.org"
     "~/d-sync/notes/inbox.org" "~/d-sync/notes/foss.org"
     ;; "~/d-git/d-nix/d-setup.org"
     ;; "~/d-git/d-site/README.md"
     ))

  (org-agenda-custom-commands
   '(;; Default dashboard, opens on startup
     ("A" "Today"
      ((agenda "" ((org-agenda-span 1)))))

     ;; Pure work view during work hours
     ("d" "Dashboard"
      ((agenda ""
               ((org-agenda-span 1)))
       (todo "ONGO"
             ((org-agenda-overriding-header "Active Now")))
       (todo "TODO"
             ((org-agenda-max-entries 15)
              (org-agenda-overriding-header "Backlog")))))

     ;; Sunday ritual
     ("w" "Weekly Review"
      ((agenda "" ((org-agenda-span 7)
                   (org-agenda-show-all-dates t)))
       (todo "WAIT" ((org-agenda-overriding-header "Still Waiting")))
       (todo "SKIP" ((org-agenda-max-entries 10)
                     (org-agenda-overriding-header "Someday / Skipped")))))

     ;; Quick next-action view
     ("n" "Active Tasks"
      ((todo "ONGO")
       (todo "TODO" ((org-agenda-max-entries 20)))))))
  )

(use-package org-capture :ensure nil :after org
  :bind  (("C-c c" . org-capture) ("C-x j" . org-capture) ("M-k" . org-capture)
          ("C-c j" . (lambda () (interactive) (org-capture nil "e"))))
  :custom
  ;; I use tempel template names here, so M-+ inserts in buffer for whole template
  (org-capture-templates
   `(("f" "Work → foss"      entry (file+olp+datetree "foss.org")    "entry%?"    :empty-lines 1)
     ("d" "Brain → brain"     entry (file+olp+datetree "d-brain.org") "entry%?"    :empty-lines 1)
     ("i" "Inbox"             plain (file "inbox.org")                "inbox-entry%?" :empty-lines 1)
     ("w" "Weekly Review"     entry (file+olp+datetree "d-brain.org")    "weekly-review%?" :empty-lines 1 :jump-to-captured t)
     ("c" "Consume (book/media)" entry (file+olp+datetree "d-brain.org") "consume%?" :empty-lines 1 :jump-to-captured t)
     ("b" "Blog")
     ("bb" "Blog Post"         plain (file ,(lambda ()
                                              (setq d/capture-blog-title    (read-string "Post title: "))
                                              (setq d/capture-blog-filename (read-string "Filename (no .org): "))
                                              (expand-file-name (concat d/capture-blog-filename ".org")
                                                                "~/d-git/d-site/content/posts/")))
      "blog-post%?" :jump-to-captured t :empty-lines-after 1)
     ("bi" "Blog Idea"         plain (file+headline "~/d-git/d-site/README.org" "Ideas") "blog-idea%?" :empty-lines 1)
     ("br" "Blog Resource"     plain (file+headline "~/d-git/d-site/README.org" "Resources") "blog-resource%?")
     ("bp" "Pose" entry (file "~/d-git/d-site/content/pose.org") "* %u %?" :empty-lines-before 1)
     ("x"  "Contact"          plain (file "contacts.org")             "* contact%?")
     ("l"  "Link"              item  (file+headline "bookmarks.org" "gnus") "%a\n"))))

(use-package org-src :ensure nil :after org
    :bind ((:map org-mode-map ("C-c ;" . d/org-babel-edit)))
    :custom (org-src-window-setup 'current-window)
    :config ;; advice to get treesit modes in org src buffer/blocks
    (advice-add 'org-src-get-lang-mode :filter-return
                (lambda (mode)
                  (pcase (assoc mode major-mode-remap-alist)
                    (`(,mode . ,ts-mode) ts-mode)
                    (_ mode)))))

(defun d/org-babel-edit ()
  "Edit any src block with lsp support by tangling the block and
then setting the org-edit-special buffer-file-name to the
absolute path. Finally load eglot."
  (interactive)
  (setq d/tangled-file-name (expand-file-name (assoc-default :tangle (nth 2 (org-babel-get-src-block-info)))))
  (org-babel-tangle '(4)) (org-edit-special)
  (setq-local buffer-file-name d/tangled-file-name)
  (eglot-ensure) )

(use-package org-id
  :hook (org-insert-heading . org-id-get-create)
  :custom
  (org-id-method 'ts)
  (org-id-link-to-org-use-id 'create-if-interactive-and-no-custom-id)
  ;; denote inspired heading id as identifier
  (org-id-ts-format "%Y%m%dT%H%M%S"))

(use-package ob-core :ensure nil :after org
  :custom ;; Don't ask every time when I run a code block
  (org-confirm-babel-evaluate t)
  :config
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((emacs-lisp . t) (calc . t)
     (latex . t) (C . t)
     (R . t) (shell . t) (python . t)
     (julia . t))))

(use-package org-re-reveal :after ox :unless d/on-droid
  :custom
  (add-to-list 'org-export-backends 're-reveal)
  (org-re-reveal-title-slide
   "<h1 class=\"title\">%t</h1> <br> <br> <h2 class=\"subtitle\">%s</h2> <br> <h4 class=\"misc\">%m</h4> <h3 class=\"misc\">%A</h3> <br> <h2 class=\"author\">%a</h2>"))

(use-package org-ql :after org
  :bind (
         ("M-s q" . org-ql-find)
         ("M-s n" . org-ql-find-in-agenda)
         (:map org-mode-map
               ("C-c q f" . org-ql-find) ("C-c q /" . org-ql-sparse-tree)
               ("C-c q s" . org-ql-search)
               ("C-c q l" . org-ql-open-link)
               ("C-c q v" . org-ql-view))) )


(use-package org-super-agenda :after org
  :hook (org-agenda-mode . org-super-agenda-mode)
  (org-agenda-mode . olivetti-mode)
  :custom
  (org-super-agenda-hide-empty-groups t)
  (org-agenda-block-separator ?─)

  (org-super-agenda-groups
   '(;; Each group has an implicit boolean OR operator between its selectors.
     (:name " Overdue "  ; Optionally specify section name
            :scheduled past
            :order 3
            :face 'error)

     (:name "📅 Deadline Approaching"
            :deadline future
            :order 1)

     (:name " Today "  ; Optionally specify section name
            :time-grid t
            :date today
            :order 2)
     (:name "⏳ Waiting"  :todo "WAIT" :order 4)
     (:name "💤 Someday"  :todo "SKIP" :order 5)            
     ))
  )

(use-package org-super-links :unless d/on-droid :after org
  :bind ((:map org-mode-map
               ("C-c s s" . org-super-links-link)
               ("C-c s l" . org-super-links-store-link)
               ("C-c s C-l" . org-super-links-insert-link)
               ("C-c s d" . org-super-links-quick-insert-drawer-link)
               ("C-c s i" . org-super-links-quick-insert-inline-link)
               ("C-c s C-d" . org-super-links-delete-link)))
  :config
  (advice-add 'org-capture :before #'org-super-links-store-link)
  (setopt org-super-links-related-into-drawer "REFERENCE"
          org-super-links-link-prefix 'org-super-links-link-prefix-timestamp
          org-super-links-backlink-into-drawer "CITATION"))

;;; Appt :: every timed task warns 1 hour ahead, refreshed on change instead of only by timer
(use-package appt :ensure nil :demand t
  :custom
  (appt-disp-window-function #'appt-org-notify)
  (appt-message-warning-time 60)   ; default warning for every task
  (appt-display-interval 10)       ; repeat every 10 min inside the hour, not every 3
  (appt-display-mode-line t)
  (appt-display-diary nil)
  (appt-audible nil)
  :config
  (define-advice appt-activate (:after (&optional _arg) hold-your-horses)
    "`appt-activate' is too eager, rein it in."
    (remove-hook 'write-file-functions #'appt-update-list)
    (when (timerp appt-timer)
      (timer-set-time appt-timer (current-time) 60)))

  (defun d/org-agenda-to-appt ()
    "Rebuild the appt list from the Org agenda files."
    (when (featurep 'org-agenda)
      (ignore-errors
        (let ((inhibit-message t))
          (org-agenda-to-appt :refresh)))))

  ;; Refresh right after anything that can change a timed entry (Prot's approach).
  (dolist (hook '(org-capture-after-finalize-hook
                  org-after-todo-state-change-hook
                  org-agenda-after-show-hook))
    (add-hook hook #'d/org-agenda-to-appt))

  (defun d/org-agenda-to-appt-advice (&rest _) (d/org-agenda-to-appt))
  (dolist (fn '(org-agenda-schedule org-agenda-deadline org-agenda-todo
                org-agenda-archive org-archive-subtree
                org-schedule org-deadline))
    (advice-add fn :after #'d/org-agenda-to-appt-advice))

  ;; Slow safety net for edits made outside Emacs (Syncthing changes to d-sync/notes).
  (run-with-timer 600 600 #'d/org-agenda-to-appt)

  (appt-activate 1)
  (with-eval-after-load 'org-agenda
    (d/org-agenda-to-appt)))

(defvar d/appt-last-notified (make-hash-table :test 'equal))

(use-package notifications :ensure nil :config
  (defun appt-org-notify (remaining _new-time msg)
    (let ((notif (if d/on-droid
                     #'android-notifications-notify
                   #'notifications-notify))
          (i 0))
      ;; `remaining' and `msg' are lists when several tasks are due together
      (cl-mapc
       (lambda (m mins)
         (let ((key (substring-no-properties m)))
           ;; at most one notification per task every 10 min, whatever calls us
           (when (> (- (float-time) (gethash key d/appt-last-notified 0)) 600)
             (puthash key (float-time) d/appt-last-notified)
             ;; one at a time, 20s apart, instead of all at once
             (run-at-time (* (cl-incf i) 20) nil notif
                          :body (if (eql mins 0) "Now" (format "In %s minutes" mins))
                          :title key
                          :timeout 0
                          :urgency 'critical))))
       (if (listp msg) msg (list msg))
       (if (listp remaining) remaining (list remaining))))))

;;; Digest reminders for tasks without a clock time (appt ignores those)
(defun d/due-today-digest ()
  (when-let* ((tasks (org-ql-select (org-agenda-files)
                       '(and (todo) (or (scheduled :to today) (deadline :to today)))
                       :action '(org-get-heading t t t t))))
    (seq-do-indexed
     (lambda (task i)
       (run-at-time (* i 20) nil #'notifications-notify :title "Due today" :body task
                    :timeout 0 :urgency 'critical))
     tasks)))

(dolist (time '("12:00" "15:00" "18:00")) ; or '("09:00" "13:00" "17:00" "21:00") for every 4 hours
  (run-at-time time 86400 #'d/due-today-digest))

(defvar d/remind-time-presets '("5 min" "10 min" "15 min" "25 min" "2 hours" "19:45" "16:30 tomorrow"))
(defvar d/remind-texts '("Short break over!" "Long break done!" "Drink water!"
                         "Stop wasting time and read something" "Learn the market"))

(defun d/remind (time text)
  "Notify with TEXT at TIME. TIME is relative (\"25 min\") or anything `org-read-date' parses."
  (interactive (list (completing-read "Remind at: " d/remind-time-presets)
                     (completing-read "Text: " d/remind-texts)))
  (let ((when (if (timer-duration time)
                  time
                (org-read-date t t time))))
    (when (and (consp when) (time-less-p when (current-time)))
      (setq when (time-add when (* 24 60 60))))   ; a past time of day means tomorrow, like `at'
    (run-at-time when nil #'notifications-notify
                 :title "Reminder" :body text :urgency 'critical :timeout 0)
    (message "Reminder set: %s" text)))
(global-set-key (kbd "s-r") #'d/remind)
(global-set-key (kbd "s-t") #'org-timer-set-timer)

(use-package ox :after org
  :custom (org-export-backends '(org odt md man latex icalendar html ascii)))

(defun d/org-export-clean-brain()
  "Function to retain only level 4 heading in `datetree' single big org file export."
  (interactive)
  (if (y-or-n-p "Do you want to only have 4th headings and flush rest?")
      (progn (beginning-of-buffer)
        (flush-lines "^\\* ")
        (flush-lines "^\\*\\* ")
        (flush-lines "^\\*\\*\\* ")
        (query-replace "****" "*"))
    ))

(use-package org-crypt :after org :ensure nil
  :config (org-crypt-use-before-save-magic)
  :custom
  (org-tags-exclude-from-inheritance '("crypt"))
  (org-crypt-key nil)
  (epg-pinentry-mode 'loopback)
  )

(use-package remember :ensure nil
  :bind ("C-x M-r" . remember) ("C-c r r" . remember) ("C-c r n" . remember-notes)
  :custom
  (initial-buffer-choice 'remember-notes)
	(remember-data-file (expand-file-name (if d/on-foss "foss.org" "inbox.org") org-directory))
	(remember-notes-initial-major-mode 'org-mode))

(use-package calendar :bind ("C-c d d" . calendar))

(use-package markdown-ts-mode
  :ensure nil
  :mode ("\\.md\\'" "\\.mdx\\'" "\\.markdown\\'")
  :config
  (require 'markdown-ts-mode-x))

(use-package ox-typst :unless d/on-droid 
  :vc (:url "https://github.com/jmpunkt/ox-typst")
  :config (defalias 'typst-mode #'typst-ts-mode))

(use-package jinx :unless d/on-droid
  :init (global-jinx-mode)
  :hook org-mode
  :bind ("M-$". jinx-correct))

(use-package flycheck-vale :if d/on-foss :config
 (flycheck-vale-setup))

(use-package telega :if d/on-foss
  :hook
  (telega-load . telega-notifications-mode)
  ;; (telega-load . telega-appindicator-mode)
  ;; (telega-root-mode . hl-line-mode)
  :custom-face
  (telega-msg-heading ((t :extend nil :background nil)))
  (telega-msg-user-title ((t :extend nil :background "#111")))
  :config
  (define-key global-map (kbd "C-c t") telega-prefix-map)
  (setopt telega-chat-input-markups '("org")
          telega-emoji-use-images nil
          )
  )

(use-package mastodon :if d/on-foss
  :custom
  (mastodon-instance-url "https://fosstodon.org")
  (mastodon-active-user "idlip"))

(use-package erc
  :config
  (erc-services-mode) (erc-notifications-mode)
  :custom
  (erc-prompt-for-password nil) (erc-prompt-for-nickserv-password nil) (erc-server-reconnect-timeout 3)
  (erc-autojoin-channels-alist '((Libera.Chat "#emacs" "#systemcrafters" "#technicalrenaissance")))
  (erc-hide-list '("JOIN" "PART" "QUIT"))
  (erc-track-exclude-types
   '("JOIN" "MODE" "NICK" "PART" "QUIT"
     "324" "329" "332" "333" "353" "477"))
  (erc-buffer-display 'buffer) (erc-interactive-display nil)
  (erc-autojoin-timing 'ident) (erc-fill-static-center 0)
  (erc-fill-function 'erc-fill-static)
  (erc-fill-column (- fill-column 1))
  (erc-interpret-mirc-color t)
  (erc-kill-buffer-on-part t) (erc-kill-queries-on-quit t) (erc-kill-server-buffer-on-quit t)
  (erc-nicks-colors 'all) (erc-nicks-track-faces t)
  (erc-save-buffer-on-part t))

(use-package ewm
  :hook
  (ewm-mode . (lambda () (interactive)
                (start-process-shell-command "noctalia" "*noctalia*" "noctalia")
                ))
  (ewm-surface-mode . mode-line-invisible-mode)
  :bind ("C-x C-c" . nil)
  :custom
  (ewm-animations-enabled t)
  (ewm-output-config '(("eDP-1" :scale 1.25 :enabled t)
                       ("HDMI-A-1" :scale 1.5)))
  (ewm-input-config ;; (ewm--send-input-config)
   '((touchpad :natural-scroll t :tap t :dwt nil :accel-speed 0.5)
     (mouse :accel-profile "flat" :accel-speed 0.6)
     (keyboard :repeat-delay 500 :repeat-rate 100
               :xkb-layouts "us" :xkb-options "ctrl:nocaps")
     (trackpoint :accel-speed 0.5)))
  (ewm-idle 200)
  (ewm-focus-follows-mouse t) (mouse-autoselect-window t) (ewm-mouse-follows-focus nil)
  (ewm-cursor-auto-hide 5) (ewm-cursor-hide-when-typing t)
  (ewm-unfocused-alpha 0.8)

  :config
  (defun ewm--spawn (cmd)
    "Return a command that runs CMD via `ewm-launcher--run' as a spawn."
    (lambda () (interactive) (ewm-launcher--run cmd)))

  (define-keymap :keymap ewm-mode-map
    "M-y" (ewm-key :intercept) "M-:" (ewm-key :intercept)
    "M-&" (ewm-key :intercept) "M-#" (ewm-key :intercept) "M-*" (ewm-key :intercept)
    "s-E" nil

    "s-<tab>" (ewm-key #'tab-next :fullscreen :repeat)
    "s-n"     (ewm-key #'tab-next :fullscreen :repeat)
    "s-p"     (ewm-key #'tab-previous :fullscreen :repeat)
    "s-N"     (ewm-key #'next-buffer :fullscreen :repeat)
    "s-P"     (ewm-key #'previous-buffer :fullscreen :repeat)

    ;; get more productive
    "s-j" (ewm-key #'org-agenda :fullscreen)
    "s-k" (ewm-key #'org-capture :fullscreen)
    "s-a" (ewm-key #'org-agenda :fullscreen)
    "s-F" (ewm-key #'org-ql-find-in-agenda :fullscreen)
    "s-r" (ewm-key #'d/remind :fullscreen)
    "s-t" (ewm-key #'org-timer-set-timer :fullscreen)
    "s-l" (ewm-key #'org-store-link :fullscreen)

    "s-z" #'d/ewm-scratch-toggle
    "s-w" #'d/insert-bookmark-link     ; replaces the default `ewm-frame-close'
    "s-W" #'d/firefox-history-insert
    "s-`" #'d/insert-icon
    "s-i" #'ewm-link-handler-unified
    "s-o" #'ewm-handle-link
    "s-d" #'ewm-launch                 ; replaces the default `ewm-launch-app'

    "<swipe-4-down>"   #'ewm-screenshot
    "s-<swipe-3-down>" #'ewm-floating-toggle

    "C-S-s-l" (ewm--spawn "noctalia msg session lock")
    "C-s-p"   (ewm--spawn "noctalia msg session lock-and-suspend")

    "<Print>"   (ewm-key (ewm--spawn "noctalia msg screenshot-region") :fullscreen)
    "s-<Print>" (ewm-key (ewm--spawn "noctalia msg screenshot-region") :fullscreen)
    "M-<Print>" (ewm-key (ewm--spawn "noctalia msg screenshot-fullscreen") :fullscreen)
    "C-<Print>" (ewm-key (ewm--spawn "noctalia msg screenshot-fullscreen") :fullscreen)
    "s-S"       (ewm-key (ewm--spawn "noctalia msg screenshot-fullscreen") :fullscreen)

    "<AudioRaiseVolume>"   (ewm-key (ewm--spawn "noctalia msg volume-up") :fullscreen :repeat)
    "<AudioLowerVolume>"   (ewm-key (ewm--spawn "noctalia msg volume-down") :fullscreen :repeat)
    "<AudioMute>"          (ewm-key (ewm--spawn "noctalia msg volume-mute") :fullscreen :repeat)
    "<MonBrightnessUp>"    (ewm-key (ewm--spawn "noctalia msg brightness-up") :fullscreen :repeat)
    "<MonBrightnessDown>"  (ewm-key (ewm--spawn "noctalia msg brightness-down") :fullscreen :repeat)

    "s-x"        (ewm--spawn "noctalia msg panel-toggle session")
    "s-y"        (ewm--spawn "vicinae vicinae://extensions/vicinae/clipboard/history")
    "s-u"        (ewm--spawn "d-menu")
    "s-b"        (ewm--spawn "noctalia msg panel-toggle control-center")
    "s-D"        (ewm--spawn "vicinae toggle")
    "s-B"        (ewm--spawn "d-bookmark")
    "s-T"        (ewm--spawn "noctalia msg panel-toggle control-center notifications")
    "s-<f5>"     (ewm--spawn "noctalia msg wallpaper-random")
    "s-<delete>" (ewm--spawn "noctalia msg plugin noctalia/screen_recorder:service all stop"))


  (ewm--define-action ewm-screenshot
    (spawn :command ("noctalia" "msg" "screenshot-region"))
    "Take screenshot using noctalia.")
  (add-to-list 'display-buffer-alist
               `(,(ewm-surface-match :app "mpv") ewm-display-buffer-floating
                 (ewm-size . (500 . 200))))
  (add-to-list 'display-buffer-alist
               '("\\`\\*ewm-edit "
                 (ewm-display-buffer-floating)
                 (ewm-size . (700 . 300))))

  (defun d/ewm-scratch-toggle ()
    "Toggle scratch buffer as scratch frame."
    (interactive)
    (let* ((buf (get-buffer-create "*scratch*"))
           (win (get-buffer-window buf t))
           (frame (and win (window-frame win))))
      (if (and frame (frame-parameter frame 'ewm-floating))
          (progn
            (select-frame frame)
            (delete-frame frame t))
        (let* ((area (frame-monitor-workarea))
               (w 700) (h 300))
          (pop-to-buffer
           buf
           `(ewm-display-buffer-floating
             (ewm-output . ,(frame-parameter nil 'ewm-output))
             (ewm-size . (,w . ,h))
             (ewm-position . (,(/ (- (nth 2 area) w) 2) . ,(/ (- (nth 3 area) h) 2)))))))))
  )

;;; Unified launcher with PATH executables + .desktop actions
(require 'ewm-commands)

(defvar ewm-launcher-cache nil "Cache of (display-string . command) pairs.")

(defun ewm-launcher--run (cmd)
  "Run CMD in its own systemd scope without selecting its window.
A scope inherits the calling environment, so no --setenv is needed."
  (let ((ewm-launch-hint '(:quiet t)))
    (start-process "ewm-launch" nil "systemd-run" "--user" "--scope" "--quiet"
                   "--slice=app.slice" "--" "sh" "-c" cmd)))

(defun ewm-launcher--async (cmd &optional compile)
  "Run CMD from `default-directory' in a buffer, with `compile' if COMPILE."
  (let ((ewm-launch-hint '(:quiet t)))
    (if compile (compile cmd) (async-shell-command cmd))))

(defun ewm-launcher--desktop-actions (file)
  "Return Desktop Action entries from FILE as (\"App: Action\" . cmd) pairs."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (let (app-name actions)
        (when (re-search-forward "^\\[Desktop Entry\\]" nil t)
          (let ((end (or (save-excursion (re-search-forward "^\\[" nil t)) (point-max))))
            (when (re-search-forward "^Name=\\(.+\\)" end t)
              (setq app-name (string-trim (match-string 1))))))
        (goto-char (point-min))
        (while (re-search-forward "^\\[Desktop Action .+?\\]" nil t)
          (let ((start (point))
                (end   (or (save-excursion (re-search-forward "^\\[" nil t)) (point-max)))
                action-name action-exec)
            (when (re-search-forward "^Name=\\(.+\\)" end t)
              (setq action-name (string-trim (match-string 1))))
            (goto-char start)
            (when (re-search-forward "^Exec=\\(.+\\)" end t)
              (setq action-exec (string-trim
                                 (replace-regexp-in-string " %[uUfFdDnNickvm].*$" "" (match-string 1)))))
            (when (and app-name action-name action-exec)
              (push (cons (format "%s: %s" app-name action-name) action-exec) actions))))
        (nreverse actions)))))

(defun ewm-launcher--build-cache ()
  "Build cache of PATH executables + XDG desktop apps + desktop actions."
  (require 'xdg)
  (let (entries seen)
    ;; PATH executables
    (dolist (dir (seq-filter #'file-directory-p exec-path))
      (dolist (file (directory-files dir nil "^[^.]"))
        (let ((full (expand-file-name file dir)))
          (when (and (file-regular-p full) (file-executable-p full)
                     (>= (length file) 3) (not (member file seen)))
            (push file seen)
            (push (cons file file) entries)))))
    ;; XDG desktop apps via ewm
    (dolist (app (ewm-list-xdg-apps))
      (let ((label (car app))
            (cmd (string-trim (replace-regexp-in-string " %[uUfFdDnNickvm]" "" (cdr app)))))
        (unless (member label seen)
          (push label seen)
          (push (cons label cmd) entries))))
    ;; Desktop Actions from .desktop files
    (dolist (dir (mapcar (lambda (d) (expand-file-name "applications" d)) (xdg-data-dirs)))
      (dolist (file (when (file-directory-p dir) (directory-files dir t "\\.desktop$")))
        (dolist (action (ewm-launcher--desktop-actions file))
          (unless (member (car action) seen)
            (push (car action) seen)
            (push action entries)))))
    (nreverse entries)))

(defun ewm-launch (&optional arg cmd)
  "Launch an executable or desktop app chosen by completion, or CMD if given.
With \\[universal-argument] run it in an async buffer from `default-directory',
with a numeric or double prefix run it with `compile' instead."
  (interactive "P")
  (unless cmd
    (unless ewm-launcher-cache
      (setq ewm-launcher-cache (ewm-launcher--build-cache)))
    (let ((input (completing-read "Run: " ewm-launcher-cache)))
      (setq cmd (or (cdr (assoc input ewm-launcher-cache)) input))))
  (cond ((null arg)      (ewm-launcher--run cmd))
        ((equal arg '(4)) (ewm-launcher--async cmd))
        (t               (ewm-launcher--async cmd t))))

(defun ewm-launcher-refresh ()
  "Rebuild launcher cache."
  (interactive)
  (setq ewm-launcher-cache (ewm-launcher--build-cache))
  (message "Launcher cache refreshed (%d entries)" (length ewm-launcher-cache)))

;;; Link handler

(defvar ewm-link-handlers
  `(("Copy URL"                          . ,(lambda (url) (kill-new url)))
    ("GlideFox Private window"           . "glide --private-window")
    ("GlideFox Normal Window"            . "glide --new-tab")
    ("Open via Brave"                    . "brave")
    ("Open via Qutebrowser"              . "qutebrowser --target=tab-silent")
    ("Open via Chromium"                 . "chromium")
    ("Open via LibreWolf"                . "librewolf")
    ("Open Search Engine"                . "d-search")
    ("Bookmark Url with tags"            . "d-bookmark")
    ("Get BibTex biblio reference"       . "d-bibtex")
    ("Document Pdf/cbz Manga via Sioyek" . "sioyek")
    ("Play Watch Stream HQ"              . "mpv -quiet")
    ("Play Watch Stream LQ"              . "mpv --ytdl-format=18 -quiet")
    ("Media YT Vid Download"             . (async "yt-dlp --embed-metadata --embed-subs -f 'bestvideo[height<=1080]+bestaudio' -P ~/Videos"))
    ("Media Audio Music Download"        . (async "yt-dlp -P ~/Music -icx --embed-metadata"))
    ("Download Files via Aria2c"         . (async "aria2c -j 6 -x 16 -c -d ~/Downloads"))
    ("Misc Download"                     . (async "aria2c -j 6 -x 10 -c -d ~/Videos"))
    ("Add Torrent via Transmission"      . (async "transmission-remote -a"))
    ("Stream Podcast via Mpv"             . "mpv --ytdl-format=bestaudio --force-window --geometry=15% --title=podcast --vid=1")
    ("Add Song to Mpd via yt-dlp"         . ,(lambda (url)
       (ewm-launcher--run (format "mpc add \"$(yt-dlp -f bestaudio -g '%s')\"" url))))
    ("Youtube Search Play Music"         . ,(lambda (url)
       (ewm-launcher--run (format "mpc add \"$(yt-dlp -g 'ytsearch:%s')\"" url))))
    ("View Image via swayimg"            . ,(lambda (url)
       (let ((tmp "/tmp/ewm-image"))
         (url-copy-file url tmp t)
         (ewm-launcher--run (format "swayimg %s" tmp)))))
    ("Torrent files via Aria"            . ,(lambda (url)
       (ewm-launcher--run
        (format "curl http://localhost:6800/jsonrpc -d '{\"jsonrpc\":\"2.0\",\"id\":\"someID\",\"method\":\"aria2.addUri\",\"params\":[\"token:ariatest\",[\"%s\"]]}'" url))))
    ("CLI Youtube DL with Format Options" . ,(lambda (url)
       (ewm-launcher--async
        (format "yt-dlp -F '%s' && read -p 'Choose format: ' fmt && yt-dlp -f $fmt '%s'" url url)))))
  "Alist of (label . handler) for link handling.
A handler is a function of the URL, a command string run in the background,
or (async COMMAND) run in a buffer from `default-directory'.")

(defun ewm-handle-link (url &rest _args)
  "Handle URL with selected action from `ewm-link-handlers'."
  (interactive (list (or (current-kill 0) (read-string "URL: "))))
  (let* ((choice  (completing-read "Open with: " (mapcar #'car ewm-link-handlers)))
         (handler (cdr (assoc choice ewm-link-handlers))))
    (pcase handler
      ((pred functionp) (funcall handler url))
      (`(async ,cmd) (ewm-launcher--async (format "%s %s" cmd (shell-quote-argument url))))
      (_ (ewm-launcher--run (format "%s %s" handler (shell-quote-argument url)))))))

(defun ewm-link-handler-unified ()
  "Select link from clipboard, browser history, bookmarks, or manual entry."
  (interactive)
  (let* ((clip (current-kill 0))
         (url  (pcase (completing-read "Link source: "
                                       (list (format "Clipboard: %s" clip)
                                             "Firefox History" "Bookmarks" "Manual Entry"))
                 ((pred (string-prefix-p "Clipboard:")) clip)
                 ("Firefox History" (d/firefox-history-insert t))
                 ("Bookmarks"       (d/insert-bookmark-link t))
                 (_                 (read-string "URL: ")))))
    (when url (ewm-handle-link url))))

(defun ewm-link-handler-unified ()
  "Select link from clipboard, browser history, bookmarks, or manual entry."
  (interactive)
  (let* ((clip (current-kill 0))
         (url  (pcase (completing-read "Link source: "
                                       (list (format "Clipboard: %s" clip)
                                             "Firefox History" "Bookmarks" "Manual Entry"))
                 ((pred (string-prefix-p "Clipboard:")) clip)
                 ("Firefox History" (d/firefox-history-insert t))
                 ("Bookmarks"       (d/insert-bookmark-link t))
                 (_                 (read-string "URL: ")))))
    (when url (ewm-handle-link url))))

;;; Noctalia integration
(defun ewm--noctalia-msg (&rest args)
  "Run `noctalia msg ARGS...' as a compositor spawn action."
  (ewm-action-module (list 'spawn :command (append '("noctalia" "msg") args))))

(ewm--define-action ewm-noctalia-nightlight-toggle (spawn :command ("noctalia" "msg" "nightlight-toggle"))
  "Toggle the night light schedule via noctalia.")

(ewm--define-action ewm-noctalia-notification-clear-active (spawn :command ("noctalia" "msg" "notification-clear-active"))
  "Dismiss all active notifications via noctalia.")

(ewm--define-action ewm-noctalia-notification-clear-history (spawn :command ("noctalia" "msg" "notification-clear-history"))
  "Clear notification history via noctalia.")

(ewm--define-action ewm-noctalia-screenshot-region (spawn :command ("noctalia" "msg" "screenshot-region"))
  "Start an interactive region screenshot via noctalia.")

(ewm--define-action ewm-noctalia-screenshot-annotate (spawn :command ("noctalia" "msg" "screenshot-annotate"))
  "Freeze the screen and annotate it via noctalia.")

(ewm--define-action ewm-noctalia-wallpaper-random (spawn :command ("noctalia" "msg" "wallpaper-random"))
  "Switch to a random wallpaper via noctalia.")

(defun ewm-noctalia-wallpaper-set (path)
  "Set the wallpaper for all outputs to PATH via noctalia."
  (interactive "fWallpaper: ")
  (ewm--noctalia-msg "wallpaper-set" (expand-file-name path)))

(defun d/completing-read-file (file-or-files &optional return-re prompt)
  "Present lines of FILE-OR-FILES as completing-read candidates.
FILE-OR-FILES may be a string or a list of strings; lines from all
files are concatenated.  Return the selected line, or when
RETURN-RE is given, return the first capturing group of that
regexp applied to the selection (falls back to the whole match if
no capturing group).  PROMPT defaults to \"Select: \"."
  (let* ((files (if (listp file-or-files) file-or-files (list file-or-files)))
         (lines (mapcan (lambda (f)
                          (with-temp-buffer
                            (insert-file-contents (expand-file-name f))
                            (split-string (buffer-string) "\n" t)))
                        files))
         (selected (completing-read (or prompt "Select: ") lines nil nil)))
    (if return-re
        (when (string-match return-re selected)
          (or (match-string 1 selected) (match-string 0 selected)))
      selected)))

(defun d/insert-bookmark-link (&optional return)
  "Select and insert a link from bookmarks.org."
  (interactive)
  (let* ((selected (d/completing-read-file "~/d-sync/notes/bookmarks.org" nil "Link: "))
         (url (if (equal selected "pass")
                  (with-temp-buffer
                    (sit-for 0.5)
                    (insert-file-contents "~/.local/bin/pass.txt")
                    (buffer-string))
                (when (string-match (rx (or "http://" "https://") (one-or-more (not (any space "]")))) selected)
                  (match-string 0 selected)))))
    (when url (if return url (insert url)))))

(defun d/firefox-history-insert (&optional return)
  "Select a URL from Firefox history. If RETURN is non-nil, return it; else insert."
  (interactive)
  (require 'sqlite)
  (let ((cache "/tmp/glidemacs-history")
        (db    "~/.glide/glide/oollv4xx.default-glide/places.sqlite"))
    (unless (file-exists-p cache)
      (let ((tmp (make-temp-file "ffhist" nil ".sqlite")))
        (copy-file db tmp t)
        (let ((conn (sqlite-open tmp)))
          (with-temp-file cache
            (dolist (row (sqlite-select conn "SELECT url,title FROM moz_places
                                              ORDER BY last_visit_date DESC LIMIT 7000"))
              (insert (format "%s - %s\n" (or (nth 1 row) "") (nth 0 row)))))
          (sqlite-close conn))))
    (let ((url (d/completing-read-file
                cache
                (rx " - " (group (one-or-more nonl)))
                "Firefox history: ")))
      (if return url (insert url)))))

(defun d/insert-icon (&optional return)
  "Select an icon or emoji from nerd-fonts and emoji files.
Each line's first character is the icon/emoji; the rest is
searchable annotation.  If RETURN is non-nil, return it; else insert."
  (interactive)
  (let ((icon (d/completing-read-file
               '("~/d-git/d-bin/treasure/unicodes/emoji"
                 "~/d-git/d-bin/treasure/unicodes/icons")
               (rx bol (group nonl))
               "Icon: ")))
    (when icon (if return icon (insert icon)))))
