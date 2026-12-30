;; -*- lexical-binding: t; -*-
;; Start emacs as a server
(server-start)

;;(setq gc-cons-threshold (* 10 1024 1024))

;; bootstrap straight.el
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (bootstrap-version 6))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

;; custom set-variables and set-faces
(let ((custom.el (expand-file-name "custom.el" user-emacs-directory)))
  (setq custom-file custom.el)
  (load custom.el))

;;; User
(setq user-mail-address "info@christopheradams.io")

;;; Themes
(setq custom-safe-themes t)
(add-to-list 'custom-theme-load-path "~/.emacs.d/themes")
(add-to-list 'default-frame-alist '(tty-color-mode . -1))

;;; init.el
(global-set-key (kbd "C-c i")
                (lambda ()
                  (interactive)
                  (find-file user-init-file)))
(global-set-key (kbd "C-c I")
                (lambda ()
                  (interactive)
                  (load-file user-init-file)))

;;; Appearance
(scroll-bar-mode -1)
(tool-bar-mode -1)
(blink-cursor-mode -1)
(setq inhibit-startup-screen t)
;; (menu-bar-mode -1)

;; line numbers
;; (global-linum-mode 1)
;; (add-hook 'org-mode-hook (lambda () (linum-mode 0)))
(setq line-number-mode t)
(setq column-number-mode t)
(setq column-number-indicator-zero-based nil)

(setq ring-bell-function #'ignore)
(setq auto-save-default nil)

(setq-default show-trailing-whitespace t)
(setq sort-fold-case t)
(show-paren-mode t)
(winner-mode 1)
(setq split-window-keep-point nil)

(put 'upcase-region 'disabled nil)

(which-function-mode 1)

;;; Fonts
(setq font-use-system-font t)
(set-fontset-font t 'bopomofo (font-spec :family "Noto Sans Mono CJK TC") nil 'prepend)
(set-fontset-font t 'cjk-misc (font-spec :family "Noto Sans Mono CJK TC") nil 'prepend)
(set-fontset-font t 'han      (font-spec :family "Noto Sans Mono CJK TC") nil 'prepend)
(set-fontset-font t 'hangul   (font-spec :family "Noto Sans Mono CJK KR") nil 'prepend)
(set-fontset-font t 'kana     (font-spec :family "Noto Sans Mono CJK JP") nil 'prepend)

;;; Frames
(add-hook 'after-make-frame-functions 'cxa/contextual-menubar)

;;; Window Resize
(global-set-key (kbd "s-h") 'shrink-window-horizontally)
(global-set-key (kbd "s-l") 'enlarge-window-horizontally)
(global-set-key (kbd "s-a") 'shrink-window)
(global-set-key (kbd "s-z") 'enlarge-window)

;;; Window Navigate
(global-set-key (kbd "s-j") (lambda () (interactive) (other-window 1)))
(global-set-key (kbd "s-k") (lambda () (interactive) (other-window -1)))

;;; Scrolling
(setq scroll-step 1)
(setq scroll-conservatively 10000)
(setq auto-window-vscroll nil)
(setq mouse-wheel-progressive-speed nil)
(setq mouse-wheel-scroll-amount '(2 ((shift) . 1)))
(setq compilation-scroll-output t)

;;; Formatting
(setq-default indent-tabs-mode nil)
(defun cxa/truncate-no-wrap () (setq truncate-lines t word-wrap nil))
(add-hook 'prog-mode-hook 'cxa/truncate-no-wrap)
(add-hook 'nxml-mode-hook 'cxa/truncate-no-wrap)
(add-hook 'org-mode-hook 'cxa/truncate-no-wrap)
(add-hook 'org-agenda-mode-hook 'cxa/truncate-no-wrap)
(add-hook 'diff-mode-hook (lambda () (setq truncate-lines nil)))

;;; Zooming
(defun cxa/zoom-in ()
  "Increase text scale and line spacing together."
  (interactive)
  (text-scale-increase 1)
  (setq-local line-spacing (+ (or line-spacing 0) 0.2)))

(defun cxa/zoom-out ()
  "Decrease text scale and line spacing together."
  (interactive)
  (text-scale-decrease 1)
  (setq-local line-spacing (max 0 (- (or line-spacing 0) 0.2))))

(defun cxa/zoom-reset ()
  "Reset text scale and line spacing to defaults."
  (interactive)
  (text-scale-set 0)
  (setq-local line-spacing nil))

(defun cxa/zoom-all ()
  "Zoom in one step in every open buffer."
  (interactive)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (cxa/zoom-in))))

(defun cxa/zoom-none ()
  "Reset zoom in every open buffer."
  (interactive)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (cxa/zoom-reset))))

;;; Line wrap fringe bitmaps
(define-fringe-bitmap 'right-curly-arrow
  [#b00000000
   #b00000000
   #b00000000
   #b00000000
   #b01110000
   #b00010000
   #b00010000
   #b00000000])
(define-fringe-bitmap 'left-curly-arrow
  [#b00000000
   #b00001000
   #b00001000
   #b00001110
   #b00000000
   #b00000000
   #b00000000
   #b00000000])

;;; Dired
;; Hide details by default. Show them with `(`.
(add-hook 'dired-mode-hook
          (function (lambda()
                      (dired-hide-details-mode 1))))

;;; Recentf
(require 'recentf)
(setq recentf-max-saved-items 50
      recentf-max-menu-items 15)
(recentf-mode t)
(add-to-list 'recentf-exclude "\\.emacs.d/")

;;; Tail logs
(add-to-list 'auto-mode-alist '("\\.log\\'" . auto-revert-tail-mode))

;;; Auto Fill Mode (wraps line automatically)
(remove-hook 'text-mode-hook 'turn-on-auto-fill)
(add-hook 'org-mode-hook 'turn-on-auto-fill)
(setq-default fill-column 72)

;;; Text mode shift width
(add-hook 'text-mode-hook
          (function (lambda()
                      (setq evil-shift-width 2))))

;;; Bookmarks
(setq inhibit-splash-screen t)
(require 'bookmark)
(bookmark-bmenu-list)
(setq initial-buffer-choice
      (lambda () (list-bookmarks) (get-buffer "*Bookmark List*")))

;;; Backups
(setq backup-directory-alist
      `((".*" . ,temporary-file-directory)))
(setq auto-save-file-name-transforms
      `((".*" ,temporary-file-directory t)))

;;; Lock files
(setq create-lockfiles nil)

;;; ispell
(setq ispell-help-in-bufferp t)

;;; sh-mode
(add-hook 'sh-mode-hook
          (lambda ()
            (setq sh-basic-offset 2)
            (setq sh-indentation 2)
            (setq indent-tabs-mode nil)))

;;; SQLi
(add-hook 'sql-interactive-mode-hook
          (lambda ()
            (toggle-truncate-lines t)))

;;; C++
(add-hook 'c++-mode-hook
          (lambda ()
            (setq c-basic-offset 4
                  tab-width 4
                  indent-tabs-mode t)))

;;; css-mode
(add-hook 'css-mode-hook
          (function (lambda()
                      (setq css-indent-offset 2)
                      (setq evil-shift-width css-indent-offset))))
(add-to-list 'auto-mode-alist '("\\.less$" . css-mode))

;;; Java
(add-hook 'java-mode-hook
          (lambda ()
            (setq c-basic-offset 2)))
(add-to-list 'auto-mode-alist '("\\.pde$" . java-mode))

;;; xml-mode
(add-to-list `auto-mode-alist '("\\.svg\\'" . xml-mode))

;;; Makefile
(add-hook 'makefile-mode-hook
          (lambda ()
            (setq evil-shift-width 8)))

;;; Regex re-builder
(require 're-builder)
(setq reb-re-syntax 'string)

;;; Functions
(defun cxa/contextual-menubar (&optional frame)
  "Display the menubar in FRAME (default: selected frame) if on a
graphical display, but hide it if in terminal."
  (interactive)
  (set-frame-parameter frame 'menu-bar-lines (if (display-graphic-p frame) 1 0)))

(defun title-case-region (beg end)
  "Convert region to title case by first downcasing, then upcasing initials."
  (interactive "r")
  (downcase-region beg end)
  (upcase-initials-region beg end))

;;; Packages
(straight-use-package 'use-package)

;;; general
(use-package general
  :straight t
  :config
  (general-define-key
   :states '(normal visual emacs motion)
   :keymaps 'override
   :prefix "SPC"
   "" nil
   "<SPC>" 'execute-extended-command
   "0" 'delete-window
   "1" 'delete-other-windows
   "2" 'split-window-below
   "3" 'split-window-right
   "4" 'balance-windows
   ":" 'eval-expression
   "/" 'consult-line
   "<RET>" "<M-return>"
   "a." 'mix-test-current-test
   "ab" 'mix-test-current-buffer
   "af" 'elixir-format
   "ac" 'mix-compile
   "at" 'mix-test
   "ax" 'mix-execute-task ;; C-u C-u SPC a x (choose MIX_ENV and tasks params)
   "b" 'previous-buffer
   "c" 'comment-or-uncomment-region
   "d" 'dired
   "D" 'dired-jump
   "e" 'evil-edit
   "E" (lambda ()
         (interactive)
         (let ((current-prefix-arg '(4))) ; C-u
           (call-interactively #'eshell)))
   "f" 'find-file
   "G" 'magit-blame-toggle
   "g" 'magit-status
   "h" 'evil-window-left
   "I" 'insert-char
   "i" 'fill-paragraph
   "j" 'evil-window-down
   "k" 'evil-window-up
   "l" 'evil-window-right
   "m" 'consult-buffer
   "n" 'next-buffer
   "o <RET>" 'org-meta-return
   "o*" 'org-table-iterate
   "o/" 'org-show-todo-tree
   "oa" 'org-agenda
   "ob" 'org-switchb
   "oB" 'org-tree-to-indirect-buffer
   "oc" 'org-capture
   "oD" 'org-dblock-update
   "od" 'org-deadline
   "oe" 'org-set-effort
   "oi" 'org-clock-in
   "oj" 'cxa/org-refile-jump
   "oL" 'cxa/org-insert-link
   "ol" 'org-store-link
   "on" 'org-insert-heading-respect-content
   "oN" 'org-add-note
   "oo" 'org-clock-out
   "op" 'org-open-at-point
   "oq" 'org-set-tags-command
   "or" 'org-reveal
   "os" 'org-schedule
   "oS" 'org-narrow-to-subtree
   "oT" 'cxa/org-todo-done-last-clock-out-time
   "ot" 'org-todo
   "ow" 'cxa/org-refile
   "oW" 'org-refile-goto-last-stored
   "pc" 'project-compile
   "pC" 'project-recompile
   "pE" 'project-eshell
   "pf" 'project-find-file
   "pm" 'consult-project-buffer
   "pp" 'project-switch-project
   "pr" 'project-query-replace-regexp
   "ps" 'consult-ripgrep
   "pS" 'rg-project-wide
   "R" 're-builder
   "s" 'save-buffer
   "S" 'save-some-buffers
   "T" 'toggle-truncate-lines
   "ta" 'gptel-add
   "tf" 'gptel-add-file
   "tg" 'gptel-agent
   "tm" 'gptel-mode
   "tr" 'gptel-rewrite
   "ts" 'gptel-set-topic
   "tt" 'gptel-tools
   "tu" 'gptel-menu
   "V" (lambda ()
         (interactive)
         (let ((current-prefix-arg '(4))) ; C-u
           (call-interactively #'vterm)))
   "w" 'widen
   "x" 'eval-defun
   "y" 'consult-yank-from-kill-ring
   "Y" 'cxa/copy-simple))

;;; bibtex
(add-to-list 'safe-local-variable-values
              '(eval bibtex-set-dialect 'biblatex))

;;; Org-mode
(use-package org
  :straight (:type git :host github :repo "bzg/org-mode"
                   :commit "2afac54c573e373aa77912c5e5c8c9cbe477108e")
  :init
  (require 'org-tempo)
  :config
  (progn
    (setq org-agenda-remove-tags nil)
    (setq org-agenda-skip-archived-trees t)
    (setq org-agenda-start-with-clockreport-mode t)
    (setq org-agenda-use-time-grid t)
    (setq org-agenda-window-setup 'current-window)
    (setq org-clock-idle-time 10)
    (setq org-clock-into-drawer t)
    (setq org-clock-x11idle-program-name "xprintidle")
    (setq org-default-priority ?D)
    (setq org-duration-format '(("h" . nil) (special . 2)))
    (setq org-ellipsis "…") ;; … ⤵ ⬎
    (setq org-export-backends '(ascii html icalendar latex md org))
    (setq org-export-with-smart-quotes t)
    (setq org-export-with-sub-superscripts '{})
    (setq org-fontify-done-headline t)
    (setq org-fontify-quote-and-verse-blocks t)
    (setq org-fontify-whole-heading-line t)
    (setq org-highlight-sparse-tree-matches nil)
    (setq org-id-link-to-org-use-id 'create-if-interactive)
    (setq org-html-validation-link nil)
    (setq org-log-done t)
    (setq org-log-into-drawer "LOGBOOK")
    (setq org-lowest-priority ?D)
    (setq org-M-RET-may-split-line '((default . nil)))
    (setq org-mouse-1-follows-link nil)
    (setq org-reverse-note-order t)
    (setq org-src-window-setup 'split-window-below)
    (setq org-startup-truncated nil)
    (setq org-todo-repeat-to-state t)
    (setq org-treat-S-cursor-todo-selection-as-state-change nil)
    (setq org-use-fast-todo-selection 'expert)

    (setq-default org-catch-invisible-edits 'smart)

    ;; indentation
    (setq org-adapt-indentation 'headline-data)
    (add-hook 'org-mode-hook (lambda () (electric-indent-local-mode -1)))

    ;; Org files
    (setq org-directory '"~/Nextcloud/Org")
    (setq org-agenda-files '("~/Nextcloud/Org"))
    (setq org-default-notes-file (concat
                                  org-directory "/Notes.org"))

    ;; Org refile
    (setq org-refile-targets '((org-agenda-files . (:maxlevel
                                                    . 2))))
    (setq org-refile-use-outline-path 'file
          org-outline-path-complete-in-steps nil)

    ;; Automatically save org buffers after refile
    (advice-add 'org-refile :after
                (lambda (&rest _)
                  (org-save-all-org-buffers)))

    (setq org-file-apps
         (quote ((auto-mode . emacs)
                (directory . emacs)
                ("\\.mm\\'" . default)
                ("\\.x?html?\\'" . browse-url)
                ("\\.pdf\\'" . default))))

    (setq org-capture-templates
          `(("n" "Note" entry (file+olp "" "Inbox" "Notes")
             "* %?\n:PROPERTIES:\n:CREATED: %U\n:END:\n- %i" :prepend t)
            ("t" "Todo" entry (file+olp "" "Inbox" "Tasks")
             "* TODO %?\n:PROPERTIES:\n:CREATED: %U\n:END:\n- %i" :prepend t)
            ("i" "Idea" entry (file+olp "" "Inbox" "Ideas")
             "* IDEA %?\n:PROPERTIES:\n:CREATED: %U\n:END:\n- %i" :prepend t)
            ("d" "Date" entry (file+olp "" "Inbox" "Tasks")
             "* %?%t\n:PROPERTIES:\n:CREATED: %U\n:END:\n- %i" :prepend t)
            ("m" "Time" entry (file+olp "" "Inbox" "Tasks")
             "* %?%T\n:PROPERTIES:\n:CREATED: %U\n:END:\n- %i" :prepend t)
            ("r" "Range" entry (file+olp "" "Inbox" "Tasks")
             "* %?%t--%t\n:PROPERTIES:\n:CREATED: %U\n:END:\n- %i" :prepend t)
            ("l" "Link" entry (file+olp "" "Inbox" "Tasks")
             "* TODO %?\n:PROPERTIES:\n:CREATED: %U\n:END:\n- %a" :prepend t)
            ("j" "Journal" entry
             (file+olp+datetree ,(concat org-directory "/Journal.org"))
             "* Journal%?%t :taiwan:taipei:\n:PROPERTIES:\n:CREATED: %U\n:END:\n- %i"
             :tree-type month
             :prepend t)))

    (setq org-agenda-prefix-format
          (quote
           ((agenda . " %i %-12:c%?-12t% s %b ")
            (todo . " %i %-12:c %b ")
            (tags . " %i %-12:c %b ")
            (search . " %i %-12:c %b "))))

    ;; in Org Agenda, document that '1 gr' searches for the numbered
    ;; TODO keyword, not '1 r'
    (add-hook 'org-agenda-finalize-hook
              (lambda ()
                (save-excursion
                  (goto-char (point-min))
                  (let ((inhibit-read-only t))
                    (while (re-search-forward "\\([N0]\\) r\\([’']\\)" nil t)
                      (replace-match "\\1 gr\\2" t))))))

    ;; in Org Agenda, treat 0 as a digit instead of beginning-of-line,
    ;; so it can be used to search again for "(0)[ALL]"
    (with-eval-after-load 'org-agenda
      (evil-define-key '(normal motion) org-agenda-mode-map
        "0" #'digit-argument))

    ;; WAIT(w!)   Timestamp on entering
    ;; WAIT(w@)   Timestamp and note on entering
    ;; WAIT(w/!)  Timestamp on leaving
    ;; WAIT(w@/!) Note on entering, timestamp on leaving
    (setq org-todo-keywords
          '((sequence
             "TODO(t)"
             "IDEA(i)"
             ;; "NEXT(n)"
             "OPEN(o)"    ;; started task
             "PLAN(p)"    ;; project with tasks
             ;; "LOOP(r)" ;; repeated task
             "WAIT(w@)"   ;; waiting on others
             "HOLD(h@)"   ;; postponed by me
             "BUSY(b)"    ;; current task
             "|"
             "DONE(d)"
             "DROP(x)"))) ;; canceled or moot task

    (setq org-clock-in-switch-to-state
          (lambda (state)
            (unless (member state '("LOOP" "PLAN"))
              "BUSY")))

    (setq org-clock-out-switch-to-state
          (lambda (state)
            (when (equal state "BUSY")
              "OPEN")))

    (setq org-stuck-projects
          '("/PLAN" ("TODO" "NEXT" "BUSY" "OPEN" "WAIT") nil ""))

    (setq org-todo-keyword-faces
          (quote (("TODO" . org-warning)
                  ("NEXT" . org-scheduled-today)
                  ("BUSY" . org-agenda-current-time)
                  ("WAIT" . org-warning)
                  ("OPEN" . org-warning))))

    ;; agenda clock report
    (setq org-agenda-clockreport-parameter-plist
          (quote (:link t :maxlevel 5 :fileskip0 t :compact t :narrow 80)))

    ;; code
    (org-babel-do-load-languages
     'org-babel-load-languages
     '((emacs-lisp . t)
       (calc .t)
       (python . t)
       (ruby . t)
       (js . t)
       (shell . t)))
    (setq org-src-fontify-natively t)
    (setq org-confirm-babel-evaluate nil)

    (setq org-babel-python-command "python3")

    (setq org-cite-global-bibliography
          (list (expand-file-name "Ref.bib" org-directory)))))

(straight-use-package 'org-contrib)

(use-package org-clock-convenience
  :straight t)

(defun cxa/org-refile ()
  "Move the entry or entries at point to another heading."
  (interactive)
  (if (bound-and-true-p org-capture-mode)
      (org-capture-refile)
    (org-refile)))

(defun cxa/org-refile-jump ()
  "Use the refile interface to jump to a heading."
  (interactive)
  (let ((current-prefix-arg '(4))) ;; emulate C-u
    (call-interactively 'org-refile)))

(defun cxa/org-insert-link ()
  "Insert an Org link after the Evil cursor, with a space if needed."
  (interactive)
  (when (and (boundp 'evil-state)
             (eq evil-state 'normal)
             (not (eolp)))
    (forward-char 1))
  (skip-chars-forward " \t")
  (unless (or (bolp)
              (memq (char-before) '(?\s ?\t)))
    (insert " "))
  (call-interactively #'org-insert-link))

(defun cxa/org-todo-done-last-clock-out-time ()
  "Close the task at the time of the last clock out."
  (interactive)
  (let ((org-use-last-clock-out-time-as-effective-time t))
    (org-todo "DONE")))

(defun cxa/org-export-subtree-to-html-and-open ()
  "Export the current Org subtree to an HTML file and open it."
  (interactive)
  (let ((output-file (org-export-to-file 'html (org-export-output-file-name ".html" t) nil t)))
    (browse-url output-file)))

(defun cxa/org-which-function ()
  (when (and (derived-mode-p 'org-mode)
             (not (org-before-first-heading-p)))
    (mapconcat #'identity (org-get-outline-path t) " → ")))

(defun cxa/org-which-func-setup ()
  (setq-local which-func-functions '(cxa/org-which-function)))

(add-hook 'org-mode-hook #'cxa/org-which-func-setup)

;;; Column-marker
(use-package column-marker
  :straight t
  :config
  (add-hook 'prog-mode-hook (lambda () (interactive) (column-marker-1 80))))

;;; exec-path-from-shell
;;; ensure environment variables match the shell
(use-package exec-path-from-shell
  :straight t
  :init
  (when (memq window-system '(mac ns nil))
    (setq exec-path-from-shell-check-startup-files nil)
    (exec-path-from-shell-initialize)))

;;; Emacs libvterm integration
(use-package vterm
  :straight t)

;;; Eat: Emulate A Terminal
(use-package eat
  :straight
  (eat :type git
       :host codeberg
       :repo "akib/emacs-eat"
       :files ("*.el" ("term" "term/*.el") "*.texi"
               "*.ti" ("terminfo/e" "terminfo/e/*")
               ("terminfo/65" "terminfo/65/*")
               ("integration" "integration/*")
               (:exclude ".dir-locals.el" "*-tests.el"))))

(add-hook 'eat-exec-hook
           (lambda (&rest _)
             (eat-semi-char-mode)
             (evil-insert-state)))

;;; Undo Fu
(use-package undo-fu
  :straight t)

;;; Evil
(use-package evil
  :straight t
  :init
  (setq evil-want-C-i-jump nil)
  (setq evil-want-keybinding nil)
  (setq evil-undo-system 'undo-fu)
  (setq evil-respect-visual-line-mode t)
  :config
  (evil-mode +1)
  (fset 'evil-visual-update-x-selection 'ignore))

;; https://gist.github.com/xahlee/d364cbbff9b3abd12d29
(defun cxa/copy-simple (&optional beg end)
  "Save the current region (or line) to the `kill-ring' after stripping extra whitespace and new lines"
  (interactive
   (if (region-active-p)
       (list (region-beginning) (region-end))
     (list (line-beginning-position) (line-end-position))))
  (let ((my-text (buffer-substring-no-properties beg end)))
    (with-temp-buffer
      (insert my-text)
      (goto-char 1)
      (while (looking-at "[ \t\n]")
        (delete-char 1))
      (let ((fill-column 9333999))
        (fill-region (point-min) (point-max)))
      (kill-region (point-min) (point-max)))))

(use-package evil-collection
  :after evil
  :straight t
  :config
  (evil-collection-init))

;;; Persist history over Emacs restarts.
(use-package savehist
  :init
  (savehist-mode))

;;; VERTical Interactive COmpletion
(use-package vertico
  :straight t
  :demand t
  :custom
  (vertico-count 10)
  :init
  (vertico-mode 1))

(use-package vertico-multiform
  :straight nil
  :demand t
  :custom
  (vertico-multiform-commands
   '((execute-extended-command flat)))
  :config
  (vertico-multiform-mode 1))

;;; Orderless completion style
(use-package orderless
  :straight t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles basic partial-completion)))))

;;; Marginalia in the minibuffer
(use-package marginalia
  :straight t
  :custom
  (marginalia-max-relative-age 0)
  (marginalia-align 'right)
  :init
  (marginalia-mode))

;;; Consulting completing-read
(use-package consult
  :straight t
  :hook (completion-list-mode . consult-preview-at-point-mode))

;;; Completion Overlay Region FUnction
(use-package corfu
  :straight t
  :custom
  (corfu-auto t)
  (corfu-cycle t)
  (corfu-preselect 'prompt)
  (corfu-auto-delay 0.25)
  :config
  (setq corfu-quit-no-match t)
  (setq global-corfu-modes '((not org-mode markdown-mode) t))
  :bind
  (:map corfu-map
        ("SPC" . corfu-insert-separator)
        ("TAB" . corfu-next)
        ([tab] . corfu-next)
        ("S-TAB" . corfu-previous)
        ([backtab] . corfu-previous))
  :init
  (global-corfu-mode))

;;; EditorConfig
(use-package editorconfig
  :straight t
  :config (editorconfig-mode 1))

;;; The Silver Searcher
(use-package ag
  :straight t
  :config
  (setq ag-arguments (quote ("--smart-case" "--stats" "--width" "120")))
  (setq ag-reuse-buffers 't)
  (setq ag-highlight-search t))

;;; ripgrep
(use-package rg
  :straight t
  :config
  (rg-define-search rg-project-wide
    "Search project-wide."
    :files "everything"
    :dir project
    :menu ("Search" "w" "Project-wide")))

;;; transient
(use-package transient
  :straight t)

;;; Magit
(use-package magit
  :straight t
  :after transient
  :config
  (setq git-commit-summary-max-length 50
        git-commit-fill-column 72)
  (setq-default magit-diff-refine-hunk nil)
  (setq magit-log-margin '(t "%Y-%m-%d %H:%M " magit-log-margin-width t 18))
  (setq magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  (defun magit-blame-toggle()
    (interactive)
    (let* ((active (--filter (and (boundp it) (symbol-value it)) minor-mode-list)))
      (if (member 'magit-blame-mode active)
          (magit-blame-quit)
        (magit-blame))))
  (with-eval-after-load 'project
    (setq project-switch-commands
          (assq-delete-all 'project-vc-dir
                           project-switch-commands))

    (add-to-list 'project-switch-commands
                 '(magit-project-status "Magit" ?m)))
  :init
  (add-hook 'magit-blame-mode-hook
            (lambda ()
              (setq magit-blame--style '(headings (heading-format . "%H %-20a %C %s\n")))))
  (add-hook 'magit-diff-mode-hook (lambda () (setq truncate-lines nil)))
  (add-hook 'magit-status-mode-hook (lambda () (setq truncate-lines nil)))
  (add-hook 'with-editor-mode-hook 'evil-insert-state)
  (global-set-key (kbd "C-x G") 'magit-blame-toggle)
  (global-set-key (kbd "C-x g") 'magit-status))

;;; diff-hl
(use-package diff-hl
  :straight t
  :init
  (global-diff-hl-mode)
  :config
  (diff-hl-dired-mode)
  ;;(setq diff-hl-draw-borders nil)
  ;;(diff-hl-margin-mode)
  (setq diff-hl-side 'right)
  (add-hook 'magit-post-refresh-hook 'diff-hl-magit-post-refresh))

;;; nginx
(use-package nginx-mode
  :straight t)

;;; rainbow-mode
(use-package rainbow-mode
  :straight t)

;;; web-mode
(use-package web-mode
  :straight t
  :config
  (setq web-mode-css-indent-offset 2)
  (setq web-mode-code-indent-offset 2)
  (setq web-mode-markup-indent-offset 2)
  (setq web-mode-enable-auto-closing t)
  (setq web-mode-enable-css-indent t)
  (add-to-list 'auto-mode-alist '("\\.htm[l]?\\'" . web-mode))
  (add-to-list 'auto-mode-alist '("\\.eex\\'" . web-mode))
  (add-to-list 'auto-mode-alist '("\\.heex\\'" . web-mode))
  (add-to-list 'auto-mode-alist '("\\.hbs\\'" . web-mode))
  (add-to-list 'auto-mode-alist '("\\.[s]?css\\'" . web-mode))
  (add-to-list 'web-mode-engines-alist '("none" . "\\.html\\'"))
  :init
  (add-hook 'web-mode-hook
            (function (lambda()
                        (setq evil-shift-width web-mode-markup-indent-offset)))))

;;; Yankpad
(use-package yankpad
  :straight t
  :defer 10
  :init
  (setq yankpad-file (concat org-directory "/Yankpad.org")))

;;; Markdown
(use-package markdown-mode
  :straight t
  :config
  (add-hook 'markdown-mode-hook (lambda () (set-fill-column 72)))
  (setq markdown-command "pandoc --from gfm --to html --standalone")
  :hook (markdown-mode . visual-line-mode))

;;; YAML
(use-package yaml-mode
  :straight t
  :mode ("\\.yml\\'" "\\.yaml\\'")
  :hook (yaml-mode . (lambda () (setq-local comment-auto-fill-only-comments t)))
  :config
  (add-hook 'yaml-mode-hook
            (lambda ()
              (define-key yaml-mode-map (kbd "RET") 'newline-and-indent))))

;;; SQL
;;; sudo pip install format-sql --prefix='/usr/local'
(use-package format-sql
  :straight t)

(use-package sql-indent
  :straight t
  :init
  (add-hook 'sql-mode-hook
            (lambda () (sqlind-minor-mode))))

;;; TeX
(use-package tex
  :straight auctex
  :init
  (add-hook 'TeX-mode-hook
            (lambda ()
              (setq require-final-newline t)
              (auto-fill-mode -1)))
  :config
  (add-to-list 'auto-mode-alist '("\\.latex\\'" . LaTeX-mode))
  (add-to-list 'auto-mode-alist '("\\.fontspec\\'" . LaTeX-mode)))

;;; CSV
(use-package csv-mode
  :straight t)

;;; JSON
(use-package json-mode
  :straight t
  :init
  (add-hook 'json-mode-hook
            (lambda ()
              (make-local-variable 'js-indent-level)
              (setq js-indent-level 2))))

;;; JavaScript
(use-package js2-mode
  :straight t
  :init
  (add-hook 'js2-mode-hook
            (lambda ()
              (setq tab-width 2)
              (setq js-indent-level tab-width)
              (setq evil-shift-width js-indent-level)))
  :config
  (setq js2-mode-show-parse-errors nil)
  (setq js2-mode-show-strict-warnings nil)
  (setq js2-strict-missing-semi-warning nil)
  (add-to-list 'auto-mode-alist '("\\.js\\'" . js2-mode))
  (add-to-list 'auto-mode-alist '("\\.jsx\\'" . js2-jsx-mode)))

;;; Typescript
(use-package typescript-mode
  :straight t
  :init
  (add-hook 'typescript-mode-hook
            (lambda ()
              (setq tab-width 2)
              (setq typescript-indent-level tab-width)
              (setq evil-shift-width typescript-indent-level))))

;;; Ruby
(use-package ruby-end
  :straight t
  :defer t)
(use-package ruby-mode
  :straight t
  :init
  (add-hook 'ruby-mode-hook
            (function (lambda()
                        (setq evil-shift-width ruby-indent-level))))
  :config
  (add-to-list 'auto-mode-alist
               '("\\.\\(?:cap\\|gemspec\\|irbrc\\|gemrc\\|rake\\|rb\\|ru\\|thor\\)\\'" . ruby-mode))
  (add-to-list 'auto-mode-alist
               '("\\(?:Brewfile\\|Capfile\\|Gemfile\\(?:\\.[a-zA-Z0-9._-]+\\)?\\|[rR]akefile\\)\\'" . ruby-mode)))

;;; Erlang
(use-package erlang
  :straight t
  :init
  (add-hook 'erlang-mode-hook
            (lambda ()
              (setq tab-width 4)
              (setq erlang-indent-level tab-width))))

;;; Elixir
(use-package elixir-mode
  :straight t
  :config
  (add-to-list 'elixir-mode-hook
               (defun auto-activate-ruby-end-mode-for-elixir-mode ()
                 (set (make-variable-buffer-local 'ruby-end-expand-keywords-before-re)
                      "\\(?:^\\|\\s-+\\)\\(?:do\\)")
                 (set (make-variable-buffer-local 'ruby-end-check-statement-modifiers) nil)
                 (ruby-end-mode +1)))
  :init
  (add-hook 'elixir-mode-hook
            (function (lambda()
                        (setq evil-shift-width elixir-smie-indent-basic)))))

(use-package mix
  :straight t
  :config
  (add-hook 'elixir-mode-hook 'mix-minor-mode))

;;; Haskell
(use-package haskell-mode
  :straight t
  :config
  (add-to-list 'auto-mode-alist '("\\.xmobarrc\\'" . haskell-mode)))

;;; Go
(use-package go-mode
  :straight t
  :init
  (add-hook 'go-mode-hook
            (lambda ()
              (setq tab-width 4))))

;;; PHP
(use-package php-mode
  :straight t)

;;; Lua
(use-package lua-mode
  :custom
  (lua-indent-level 2)
  :hook
  (lua-mode . (lambda () (setq-local indent-tabs-mode nil))))

;;; GraphQL
(use-package graphql-mode
  :straight t)

;;; Solidity
(use-package solidity-mode
  :straight t
  :init
  (add-hook 'solidity-mode-hook
            (lambda ()
              (setq c-basic-offset 4
                    tab-width 4
                    indent-tabs-mode nil)))
  :config
  (setq solidity-comment-style 'slash))

;; (init-open-recentf)
(put 'downcase-region 'disabled nil)

;;; base16
(use-package base16-theme
  :straight t
  :config
  (require 'base16-grayscale-light-theme)
  (require 'base16-grayscale-dark-theme)
  (require 'base16-3024-theme)

  (defun cxa/current-base16-colors ()
    (cond
     ((member 'base16-grayscale-light custom-enabled-themes) base16-grayscale-light-theme-colors)
     ((member 'base16-grayscale-dark custom-enabled-themes)  base16-grayscale-dark-theme-colors)))

  (defun cxa/apply-custom-faces (&rest _)
    (when-let* ((bases (cxa/current-base16-colors)))
      (let* ((color         base16-3024-theme-colors)
             (cust00         "#AB4642")
             (cust01         "#F1E437")
             (base00        (plist-get bases :base00))  ; #f7f7f7 #101010
             (base01        (plist-get bases :base01))  ; #e3e3e3 #252525
             (base02        (plist-get bases :base02))  ; #b9b9b9 #464646
             (base03        (plist-get bases :base03))  ; #ababab #525252
             (base04        (plist-get bases :base04))  ; #525252 #ababab
             (base05        (plist-get bases :base05))  ; #464646 #b9b9b9
             (base06        (plist-get bases :base06))  ; #252525 #e3e3e3
             (base07        (plist-get bases :base07))  ; #101010 #f7f7f7
             (base08        (plist-get bases :base08))  ; #7c7c7c #7c7c7c
             (base09        (plist-get bases :base09))  ; #999999 #999999
             (base0A        (plist-get bases :base0A))  ; #a0a0a0 #a0a0a0
             (base0B        (plist-get bases :base0B))  ; #8e8e8e #8e8e8e
             (base0C        (plist-get bases :base0C))  ; #868686 #868686
             (base0D        (plist-get bases :base0D))  ; #686868 #686868
             (base0E        (plist-get bases :base0E))  ; #747474 #747474
             (base0F        (plist-get bases :base0F))  ; #5e5e5e #5e5e5e
             (colr00        (plist-get color :base00))  ; #090300
             (colr01        (plist-get color :base01))  ; #3a3432
             (colr02        (plist-get color :base02))  ; #4a4543
             (colr03        (plist-get color :base03))  ; #5c5855
             (colr04        (plist-get color :base04))  ; #807d7c
             (colr05        (plist-get color :base05))  ; #a5a2a2
             (colr06        (plist-get color :base06))  ; #d6d5d4
             (colr07        (plist-get color :base07))  ; #f7f7f7
             (colr08        (plist-get color :base08))  ; #db2d20
             (colr09        (plist-get color :base09))  ; #e8bbd0
             (colr0A        (plist-get color :base0A))  ; #fded02
             (colr0B        (plist-get color :base0B))  ; #01a252
             (colr0C        (plist-get color :base0C))  ; #b5e4f4
             (colr0D        (plist-get color :base0D))  ; #01a0e4
             (colr0E        (plist-get color :base0E))  ; #a16a94
             (colr0F        (plist-get color :base0F))) ; #cdab53
        (dolist (entry
                 (list
                  `(column-marker-1 ((t (:background unspecified :inherit highlight))))

                  `(compilation-column-number ((t (:inherit default :underline t))))
                  `(compilation-info ((t (:weight bold :foreground ,base08))))
                  `(compilation-line-number ((t (:inherit default :underline t))))

                  `(cursor ((t (:background ,cust00 :foreground ,colr07))))

                  `(diff-added ((t (:foreground ,colr0B))))
                  `(diff-changed ((t (:foreground ,colr0E))))
                  `(diff-file-header ((t (:foreground ,base05 :background ,base01))))
                  `(diff-header ((t (:foreground ,base03))))
                  `(diff-hl-change ((t (:inherit magit-diff-base))))
                  `(diff-hl-delete ((t (:inherit magit-diff-removed))))
                  `(diff-hl-insert ((t (:inherit magit-diff-added))))
                  `(diff-hl-unknown ((t (:foreground ,base02))))
                  `(diff-hunk-header ((t (:foreground ,base03))))
                  `(diff-removed ((t (:inherit magit-diff-removed))))

                  `(elixir-atom-face ((t (:foreground ,colr0D))))
                  `(elixir-attribute-face ((t (:foreground ,colr0E))))

                  `(error ((t (:foreground, colr08))))

                  `(font-lock-constant-face ((t (:foreground ,colr0D))))
                  `(font-lock-doc-face ((t (:foreground ,base02))))
                  `(font-lock-function-name-face ((t (:weight bold))))
                  `(font-lock-variable-name-face ((t (:foreground ,colr0B))))
                  `(font-lock-warning-face ((t (:foreground ,cust00 :weight bold))))

                  `(fringe ((t (:background ,base00))))

                  `(gptel-context-deletion-face ((t (:foreground ,colr09 :background ,colr0A))))
                  `(gptel-context-highlight-face
                    ((((type tty)) (:underline t))
                     (t (:foreground ,base07 :background ,colr0C))))
                  `(gptel-response-fringe-highlight ((t (:foreground ,base03))))
                  `(gptel-response-highlight ((t (:foreground ,base07 :background ,colr0C))))
                  `(gptel-rewrite-highlight-face ((t (:foreground ,base07 :background ,colr0A))))

                  `(help-key-binding ((t (:foreground ,colr08 :background ,base00 :box (:line-width 1 :color ,colr08)))))

                  `(isearch ((t (:foreground ,colr0A :background ,colr00 :inverse-video t))))
                  `(isearch-lazy-highlight-face ((t (:foreground ,base02 :background ,base06 :inverse-video t))))

                  `(link ((t (:underline t :foreground unspecified))))
                  `(link-visited ((t (:underline t :foreground ,base0E))))

                  `(linum ((t (:background ,base00 :foreground ,base01))))
                  `(linum-highlight-face ((t (:background ,base00 :foreground ,colr09))))

                  `(magit-branch-current ((t (:foreground ,colr0D :weight bold))))
                  `(magit-branch-local ((t (:foreground ,colr0D))))
                  `(magit-branch-remote ((t (:foreground ,colr0B))))
                  `(magit-diff-hunk-heading ((t (:background ,base01))))
                  `(magit-diff-hunk-heading-highlight ((t (:background ,base02))))
                  `(magit-popup-argument ((t (:inherit highlight :weight bold :background unspecified))))
                  `(magit-popup-key ((t (:foreground ,colr0D))))
                  `(magit-section-heading ((t (:foreground ,colr0F :weight bold))))

                  `(mode-line ((((type tty))
                                (:underline t :box nil))
                               (t (:background ,cust01 :foreground ,colr00 :box ,base04))))
                  `(mode-line-highlight ((t (:background ,cust00 :foreground ,colr07))))
                  `(mode-line-inactive ((t (:background ,base00 :foreground ,base03 :box ,base03))))

                  `(orderless-match-face-0 ((t (:foreground ,colr0D :weight bold))))
                  `(orderless-match-face-1 ((t (:foreground ,colr0E :weight bold))))
                  `(orderless-match-face-2 ((t (:foreground ,colr0B :weight bold))))
                  `(orderless-match-face-3 ((t (:foreground ,colr0F :weight bold))))

                  `(org-agenda-current-time ((t (:foreground ,colr0D))))
                  `(org-agenda-date-weekend ((t (:inherit org-agenda-date :weight normal :slant italic))))
                  `(org-block ((t (:background ,base00))))
                  `(org-block-begin-line ((t (:foreground ,base02 :background ,base00))))
                  `(org-block-end-line ((t (:foreground ,base02 :background ,base00))))
                  `(org-cite-key ((t (:foreground ,colr0B))))
                  `(org-date ((t (:foreground ,base0E))))
                  `(org-document-title ((t (:foreground ,base07 :weight bold :height 1.0))))
                  `(org-done ((t (:background ,base00 :foreground ,base02))))
                  `(org-drawer ((t (:foreground ,base0E))))
                  `(org-headline-done ((t (:background ,base00 :foreground ,base02 :weight normal))))
                  `(org-hide ((t (:foreground ,base06))))
                  `(org-imminent-deadline ((t (:foreground ,colr08 :weight bold))))
                  `(org-level-1 ((t (:foreground ,colr0D :weight bold))))
                  `(org-level-2 ((t (:foreground ,colr0E :weight bold))))
                  `(org-level-3 ((t (:foreground ,base06 :weight bold))))
                  `(org-level-4 ((t (:foreground ,base04 :weight bold))))
                  `(org-level-5 ((t (:foreground ,base04 :weight bold))))
                  `(org-level-6 ((t (:foreground ,base04 :weight bold))))
                  `(org-level-7 ((t (:foreground ,base04 :weight bold))))
                  `(org-level-8 ((t (:foreground ,base04 :weight bold))))
                  `(org-link ((t (:underline t :foreground ,base0D))))
                  `(org-priority ((t (:foreground ,base07 :weight normal))))
                  `(org-scheduled ((t (:foreground ,base06))))
                  `(org-scheduled-today ((t (:foreground ,colr0B :weight bold))))
                  `(org-tag ((t (:foreground ,base06 :weight normal))))
                  `(org-todo ((t (:background ,base00))))

                  `(reb-match-0 ((t (:foreground ,base00 :background ,colr0B)))) ; the whole match
                  `(reb-match-1 ((t (:foreground ,base07 :background ,colr0C)))) ; first subexpression
                  `(reb-match-2 ((t (:foreground ,base07 :background ,colr09)))) ; second subexpression
                  `(reb-match-3 ((t (:foreground ,base07 :background ,colr0F)))) ; third subexpression

                  `(region ((((type tty))
                            (:underline t :inverse-video nil))
                            (t (:background ,colr0A :foreground ,colr00))))

                  `(secondary-selection ((t (:background ,base01))))

                  `(show-paren-match ((t (:foreground ,colr08 :background ,base00 :weight bold))))

                  `(success ((t (:foreground ,colr0B :weight normal))))

                  `(vertical-border ((t (:foreground ,base03))))

                  `(warning ((t (:foreground ,cust00 :weight normal))))

                  `(wgrep-delete-face ((t (:foreground ,base00 :background ,colr08 :weight normal))))
                  `(wgrep-done-face ((t (:foreground ,base00 :background ,colr0D :weight normal))))
                  `(wgrep-face ((t (:foreground ,base00 :background ,colr0B :weight normal))))
                  `(wgrep-file-face ((t (:foreground ,base00 :background ,colr0B :weight normal))))
                  `(wgrep-reject-face ((t (:foreground ,base07 :background ,colr09 :weight normal))))

                  `(which-func ((t (:weight normal))))

                  `(widget-field ((t (:foreground ,base07 :background ,base04 :box (:line-width 1 :color ,base01))))))
                 )
          (face-spec-set (car entry) (cadr entry) 'face-override-spec)))))

  ;; base16-theme's generated Gnus group-level faces have a latent
  ;; :inherit cycle across this whole family, surfaced by Emacs 31's
  ;; new circular-inheritance check (bug#79672). Rather than patch
  ;; each one as it's hit, neutralize the whole family up front.
  (defconst cxa/gnus-group-faces
    (append
     (mapcar (lambda (n) (intern (format "gnus-group-mail-%s" n))) '(1 2 3 low))
     (mapcar (lambda (n) (intern (format "gnus-group-mail-%s-empty" n))) '(1 2 3 low))
     (mapcar (lambda (n) (intern (format "gnus-group-news-%s" n))) '(1 2 3 4 5 6 low))
     (mapcar (lambda (n) (intern (format "gnus-group-news-%s-empty" n))) '(1 2 3 4 5 6 low)))
    "All standard Gnus group-level faces, prone to base16-theme's inheritance cycle bug.")

  (defun cxa/neutralize-gnus-group-faces (theme)
    (apply #'custom-theme-set-faces theme
           (mapcar (lambda (face) `(,face ((t (:inherit default :weight normal)))))
                   cxa/gnus-group-faces)))

  (with-eval-after-load 'base16-grayscale-dark-theme
    (cxa/neutralize-gnus-group-faces 'base16-grayscale-dark))

  (with-eval-after-load 'base16-grayscale-light-theme
    (cxa/neutralize-gnus-group-faces 'base16-grayscale-light))

  (add-hook 'enable-theme-functions #'cxa/apply-custom-faces))

;;; auto-dark
(use-package auto-dark
  :straight t
  :config
  (setq auto-dark-themes '((base16-grayscale-dark) (base16-grayscale-light)))
  (auto-dark-mode))

;;; mode-line
(let ((modeline.el (expand-file-name "modeline.el" user-emacs-directory)))
  (load modeline.el))

;;; agent-shell
(use-package agent-shell
  :straight t
  :ensure-system-package
  (codex-acp . "npm install -g @agentclientprotocol/codex-acp")
  :config
  (setq agent-shell-openai-authentication
        (agent-shell-openai-make-authentication
         :api-key (lambda ()
                    (auth-source-pick-first-password
                     :host "api.openai.com"
                     :user "apikey"))))
  (setq agent-shell-preferred-agent-config
        (agent-shell-openai-make-codex-config)))

(use-package agent-shell-manager
  :straight (:type git
             :host github
             :repo "jethrokuan/agent-shell-manager"
             :branch "main")
  :after agent-shell
  :config
  (defun cxa/fit-agent-shell-manager (&rest _)
    (when (derived-mode-p 'agent-shell-manager-mode)
      (fit-window-to-buffer)))

  (advice-add 'agent-shell-manager-toggle :after
              #'cxa/fit-agent-shell-manager))

(use-package agent-shell-org-transcript
  :straight (:type git
             :host github
             :repo "lllShamanlll/agent-shell-org-transcript"
             :branch "main")
  :after agent-shell
  :custom
  (agent-shell-org-transcript-directory (concat org-directory "/agent-shell")))

;;; gptel
(use-package gptel
  :straight t
  :custom
  (gptel-model 'gpt-5.4-mini)
  (gptel-default-mode 'org-mode)
  (gptel-highlight-methods nil)
  :hook
  ((gptel-mode . visual-line-mode)
   (gptel-mode . gptel-highlight-mode)
   (gptel-post-stream . gptel-auto-scroll))
  :config
  (setq gptel-expert-commands t)
  (setq gptel-org-branching-context t)
  (setf (alist-get 'org-mode gptel-prompt-prefix-alist) "_@user_\n")
  (setf (alist-get 'org-mode gptel-response-prefix-alist) "_@assistant_\n")

  (defun cxa/gptel-save-if-modified (&rest _ignored)
    (when (and buffer-file-name
               (buffer-modified-p))
      (save-buffer)))

  (add-hook 'gptel-post-response-functions #'cxa/gptel-save-if-modified)

  ;; Evil Collection binds <return> directly in gptel buffers, bypassing
  ;; Emacs's fallback to RET. Give the menu action both bindings.
  (with-eval-after-load 'gptel-transient
    (dolist (menu '(gptel-menu gptel-tools))
      (unless (ignore-errors (transient-get-suffix menu "<return>"))
        (let ((props (cdr (transient-get-suffix menu "RET"))))
          (transient-append-suffix menu "RET"
            (append (list (plist-get props :command))
                    props '(:key "<return>"))))))))

;;; gptel-agent
(use-package gptel-agent
  :straight t
  :after gptel
  :config
  (gptel-agent-update))

;;; gptel-tools
(let ((gptel-file (expand-file-name "gptel.el" user-emacs-directory)))
  (when (file-exists-p gptel-file)
    (load gptel-file nil 'nomessage)))

;;; Local file
(let ((local-file (expand-file-name "local.el" user-emacs-directory)))
  (when (file-exists-p local-file)
    (load local-file nil 'nomessage)))
