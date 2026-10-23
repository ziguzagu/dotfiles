;;; init.el --- Personal Emacs configuration -*- lexical-binding: t; -*-

(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/"))

(eval-when-compile
  (setq use-package-enable-imenu-support t)
  (require 'use-package))

(use-package exec-path-from-shell
  :ensure t
  :config
  (exec-path-from-shell-initialize))

(eval-and-compile
  (when (and (daemonp) (getenv "TMUX"))
    (shell-command (concat "tmux display -p '#I' > " (expand-file-name "emacs-server-window" temporary-file-directory)))
    (add-hook 'kill-emacs-hook
      (lambda ()
        (delete-file (expand-file-name "emacs-server-window" temporary-file-directory))))))

(use-package emacs
  :ensure nil
  :init
  (setq custom-file (expand-file-name "custom.el" temporary-file-directory))
  ;; Suppress *Warnings* buffer popup (e.g., native-comp warnings, missing packages)
  ;; Removing this will bring back annoying popups on every startup
  (add-to-list 'display-buffer-alist
    '("\\`\\*Warnings\\*\\'"
       (display-buffer-no-window)
       (allow-no-window . t)))
  :custom
  (scroll-conservatively 35)
  (scroll-margin 0)
  (scroll-step 1)
  (tab-always-indent 'complete)
  (column-number-mode t)
  :custom-face
  (default ((t (:family "Moralerspace Argon" :height 140 :weight regular))))
  (fixed-pitch ((t (:inherit default))))
  :config
  (setq-default tab-width 4)
  (setq-default indent-tabs-mode nil)
  (menu-bar-mode -1)
  (context-menu-mode 1)
  (put 'upcase-region 'disabled nil)
  (put 'downcase-region 'disabled nil)
  (set-fontset-font t nil "Moralerspace Argon"))

(use-package simple
  :ensure nil
  :bind (("RET" . newline-and-indent)
          ("C-c h" . help-for-help)
          ("C-g" . my:keyboard-quit-dwim)
          ("C-h" . delete-backward-char)
          ("C-r" . isearch-backward-regexp)
          ("C-s" . isearch-forward-regexp)
          ("C-x C-b" . ibuffer)
          ("C-t" . nil)
          ("M-/" . hippie-expand)
          ("M-d" . my:delete-word-at-point)
          ("M-n" . scroll-up)
          ("M-p" . scroll-down))
  :config
  (defun my:delete-word-at-point ()
    "Delete the word at point."
    (interactive)
    (let ((bounds (bounds-of-thing-at-point 'word)))
      (when bounds
        (kill-region (car bounds) (cdr bounds)))))

  ;; make C-g a bit more helpful:
  ;; https://protesilaos.com/codelog/2024-11-28-basic-emacs-configuration/
  (defun my:keyboard-quit-dwim ()
    "Do-What-I-Mean behaviour for a general `keyboard-quit'."
    (interactive)
    (cond
      ((region-active-p)
        (keyboard-quit))
      ((derived-mode-p 'completion-list-mode)
        (delete-completion-window))
      ((> (minibuffer-depth) 0)
        (abort-recursive-edit))
      (t
        (keyboard-quit)))))

(use-package ns-win
  :ensure nil
  :if (eq system-type 'darwin)
  :custom
  (ns-command-modifier 'meta)
  (ns-option-modifier 'super))

(use-package doom-themes
  :ensure t
  :config
  (load-theme 'doom-monokai-classic t)
  (set-face-attribute 'cursor nil :background "#F8F8F2"))

(use-package nerd-icons
  :ensure t
  :config
  (when (eq system-type 'darwin)
    (let ((font-file (expand-file-name "~/Library/Fonts/NFM.ttf")))
      (unless (file-exists-p font-file)
        (nerd-icons-install-fonts t)))))

(use-package nerd-icons-completion
  :ensure t
  :hook
  (after-init . nerd-icons-completion-mode))

(use-package nerd-icons-corfu
  :ensure t
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(use-package nerd-icons-dired
  :ensure t
  :hook
  (dired-mode . nerd-icons-dired-mode))

(use-package doom-modeline
  :ensure t
  :after nerd-icons
  :hook
  (after-init . doom-modeline-mode)
  :custom
  (doom-modeline-height 25)
  (doom-modeline-column-zero-based nil)
  (doom-modeline-env-version nil))

(use-package treesit
  :ensure nil
  :when (treesit-available-p)
  :demand t
  :custom
  ;; install a missing grammar when the mode is turned on, not at startup
  (treesit-auto-install-grammar 'ask)
  :config
  ;; replaces per-mode `major-mode-remap-alist' entries, and lets
  ;; `*-ts-mode-maybe' offer to install a missing grammar
  (setopt treesit-enabled-modes '(css-ts-mode
                                   dockerfile-ts-mode
                                   go-ts-mode
                                   js-ts-mode
                                   json-ts-mode
                                   ruby-ts-mode
                                   tsx-ts-mode
                                   typescript-ts-mode
                                   yaml-ts-mode)))

(use-package whitespace
  :ensure nil
  :custom
  (whitespace-style '(face tabs tab-mark trailing))
  (whitespace-global-modes '(not dired-mode go-ts-mode))
  :config
  (global-whitespace-mode t))

(use-package saveplace
  :ensure nil
  :config
  (save-place-mode 1))

(use-package rainbow-mode
  :ensure t
  :hook
  (emacs-lisp-mode . rainbow-mode))

(use-package tramp
  :ensure nil
  :custom
  (tramp-default-method "rsync")
  ;; Improve tramp performance:
  ;; * https://www.gnu.org/software/emacs/manual/html_node/tramp/Frequently-Asked-Questions.html
  ;; * https://www.gnu.org/software/tramp/tramp-emacs.html
  (tramp-verbose 1)
  (tramp-completion-reread-directory-timeout nil)
  (tramp-chunksize 500))

(use-package unkillable-scratch
  :ensure t
  :config
  (unkillable-scratch t))

(use-package persistent-scratch
  :ensure t
  :config
  (persistent-scratch-setup-default)
  (persistent-scratch-autosave-mode 1))

(use-package replace
  :ensure nil
  :bind (:prefix-map my:replace-command-map
          :prefix-docstring "My replace command map"
          :prefix "C-c q"
          ("q" . query-replace)
          ("r" . query-replace-regexp)
          ("s" . replace-string)))

(use-package dired
  :ensure nil
  :bind (:map dired-mode-map
          ("e" . wdired-change-to-wdired-mode)
          ("RET" . dired-find-alternate-file)
          ("M-o" . my:dired-open-file-by-open))
  :hook
  (dired-mode . dired-hide-details-mode)
  (dired-mode . hl-line-mode)
  :custom
  (insert-directory-program "gls")
  (dired-listing-switches "-AlhXF --color=auto --group-directories-first")
  (dired-recursive-copies 'always)
  (dired-recursive-deletes 'always)
  (delete-by-moving-to-trash t)
  (wdired-allow-to-change-permissions t)
  :config
  ;; don't create new buffer at moving directory
  (put 'dired-find-alternate-file 'disabled nil)

  (defun my:dired-open-file-by-open ()
    "Open file by `open` command in dired mode."
    (interactive)
    (let ((file (dired-get-file-for-visit)))
      (shell-command (concat "open " (shell-quote-argument file))))))

(use-package dired-x
  :ensure nil)

(use-package dired-subtree
  :ensure t
  :after dired
  :bind (:map dired-mode-map
          ("TAB" . dired-subtree-toggle))
  :custom
  (dired-subtree-use-backgrounds nil))

(use-package uniquify
  :ensure nil
  :custom
  (uniquify-buffer-name-style 'forward)
  (uniquify-ignore-buffers-re "*[^*]+*"))

(use-package ffap
  :ensure nil
  :custom
  (ffap-machine-p-known 'reject)
  :config
  (ffap-bindings))

(use-package minibuffer
  :ensure nil
  :custom
  (read-file-name-completion-ignore-case t)
  :config
  (define-key key-translation-map (kbd "C-h") (kbd "<DEL>")))

(use-package newcomment
  :ensure nil
  :custom
  (comment-style 'extra-line))

(use-package recentf
  :ensure nil
  :custom
  (recentf-max-saved-items 5000)
  :config
  (recentf-mode 1))

(use-package autorevert
  :ensure nil
  :custom
  (auto-revert-check-vc-info t)
  :config
  (global-auto-revert-mode t))

(use-package files
  :ensure nil
  :custom
  (backup-by-copying t)
  (version-control t)
  (kept-new-versions 5)
  (kept-old-versions 1)
  (delete-old-versions t)
  ;; Find .dir-locals.el in remote hosts by tramp
  (enable-remote-dir-locals t)
  ;; Improve tramp performance: https://www.gnu.org/software/emacs/manual/html_node/tramp/Frequently-Asked-Questions.html
  (remote-file-name-inhibit-locks t)
  :config
  ;; I don't want to see backup files in the same directory
  (let ((my-backup-dir (expand-file-name (format "emacs%d/backup" (user-uid)) temporary-file-directory)))
    (setq backup-directory-alist `((".*" . ,my-backup-dir)))
    (setq auto-save-file-name-transforms `((".*" ,my-backup-dir t)))
    (setq auto-save-list-file-prefix my-backup-dir)))

(use-package window
  :ensure nil
  :bind (("C-c b" . my:switch-last-buffer)
          ("C-x 9" . window-layout-transpose)
          ("C-x o" . my:other-window-or-split))
  :config
  (defun my:switch-last-buffer ()
    "Switch to last buffer."
    (interactive)
    (switch-to-buffer (other-buffer (current-buffer) 1)))

  (defun my:other-window-or-split ()
    "Move into other window or split window."
    (interactive)
    (when (one-window-p)
      (split-window-horizontally))
    (other-window 1)))

(use-package popwin
  :ensure t
  :custom
  (popwin:popup-window-position 'bottom)
  (popwin:popup-window-height 20)
  :config
  (popwin-mode 1))

(use-package expand-region
  :ensure t
  :bind (("C-]" . er/expand-region)
          ("M-]" . er/contract-region)))

(use-package multiple-cursors
  :ensure t
  :bind (("C-M-c" . mc/edit-lines)
          ("C-M-n" . mc/mark-next-like-this)
          ("C-M-p" . mc/mark-previous-like-this)
          ("C-M-a" . mc/mark-all-like-this)))

(use-package flyspell
  :ensure nil
  :hook
  (prog-mode . flyspell-prog-mode)
  (text-mode . flyspell-mode)
  :custom
  (ispell-program-name "aspell")
  (ispell-extra-args '("--ignore-case"
                       "--lang=en_US"
                       ;; work for camel case
                       "--run-together"
                       "--run-together-min=2"
                       "--run-together-limit=16")))

(use-package wgrep
  :ensure t)

(use-package yasnippet
  :ensure t
  :custom
  (yas-snippet-dirs `(,(expand-file-name "snippets" user-emacs-directory)))
  :config
  (yas-global-mode 1))

(use-package yasnippet-snippets
  :ensure t)

(use-package corfu
  :ensure t
  :bind (:map corfu-map
          ("TAB" . corfu-complete)
          ("RET" . nil))
  :custom
  (corfu-auto t)
  (corfu-auto-delay 0.1)
  (corfu-cycle t)
  (corfu-max-width 100)
  (corfu-scroll-margin 4)
  (corfu-preview-current nil)
  (corfu-min-width 20)
  (corfu-popupinfo-delay '(0.8 . 0.3))
  :init
  (global-corfu-mode)
  :config
  (corfu-history-mode)
  (corfu-popupinfo-mode))

(use-package cape
  :ensure t
  :bind ("C-o" . cape-dabbrev)
  :custom
  (cape-dabbrev-min-length 3)
  (cape-dabbrev-check-other-buffers t)
  :init
  ;; Add global completion functions
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-keyword)
  ;; Add mode-specific completions
  (add-hook 'emacs-lisp-mode-hook
    (lambda ()
      (add-hook 'completion-at-point-functions #'cape-elisp-symbol -10 t))))

(use-package projectile
  :ensure t
  :bind ("C-x f" . projectile-find-file-dwim)
  :bind-keymap
  ("C-c p" . projectile-command-map)
  :config
  (projectile-mode t))

(use-package vertico
  :ensure t
  :custom
  (vertico-count 15)
  :init
  (vertico-mode))

(use-package savehist
  :ensure nil
  :config
  (savehist-mode))

(use-package consult
  :ensure t
  :bind (("C-x b" . consult-buffer)
          ("C-c f" . consult-flymake)
          ("C-c g" . my:consult-git-grep-dwim)
          ("C-c s" . consult-line)
          ("C-c j" . consult-imenu))
  :config
  (autoload 'projectile-project-root "projectile")
  (setq consult-project-root-function #'projectile-project-root)
  ;; Start consult-git-grep with active region
  ;; see also: https://github.com/minad/consult/wiki#start-consult-ripgrep-search-with-active-region
  (defun my:consult-git-grep-dwim ()
    "Pass the region to consult-git-grep if available."
    (interactive)
    (if (use-region-p)
      (let ((initial (buffer-substring-no-properties (region-beginning) (region-end))))
        (deactivate-mark t)
        (consult-git-grep nil initial))
      (consult-git-grep))))

(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic))
  ;; disable default completion styles to use orderless for every completions
  (completion-category-defaults nil)
  (completion-category-overrides nil))

(use-package browse-kill-ring
  :ensure t
  :bind (("C-c y" . browse-kill-ring)))

(use-package sql
  :ensure nil
  :config
  (sql-highlight-mysql-keywords))

(use-package markdown-ts-mode
  :ensure nil
  :mode ("\\.\\(?:md\\|markdown\\|mkd\\|mdown\\|mkdn\\|mdwn\\|mdx\\)\\'" . markdown-ts-mode))

(use-package sh-script
  :ensure nil
  :custom
  (sh-shell-file "/bin/zsh"))

(use-package elisp-mode
  :ensure nil
  :bind (:map emacs-lisp-mode-map
          ("C-c h ." . my:describe-symbol-at-point))
  :init
  (defun my:describe-symbol-at-point ()
    "Describe the function or variable at point."
    (interactive)
    (let* ((sym (symbol-at-point)))
      (if (not sym)
        (message "No valid symbol at point")
        (cond
          ((fboundp sym) (describe-function sym))
          ((boundp sym) (describe-variable sym))
          (t (message "Symbol `%s' is neither a function nor a variable" sym)))))))

(use-package vc
  :ensure nil
  :bind (:map vc-prefix-map
          ("t" . my:tig-current-file))
  :init
  (defun my:vc-git-log-edit-setup ()
    "Setup commit message editing."
    (setq-local fill-column 72)
    (auto-fill-mode 1))

  (defun my:commit-editmsg-setup ()
    "Setup COMMIT_EDITMSG buffer."
    (when (equal (file-name-nondirectory buffer-file-name) "COMMIT_EDITMSG")
      (unless (derived-mode-p 'text-mode)
        (text-mode))
      (my:vc-git-log-edit-setup)))

  (add-hook 'find-file-hook #'my:commit-editmsg-setup)
  :hook
  (vc-git-log-edit-mode . my:vc-git-log-edit-setup)
  :custom
  (vc-follow-symlinks t)
  (vc-make-backup-files t)
  ;; Limit vc backends to Git only to improve performance of tramp:)
  ;; https://www.gnu.org/software/emacs/manual/html_node/tramp/Frequently-Asked-Questions.html
  (vc-handled-backends '(Git))
  :config
  (defun my:tig-current-file ()
    "Open current file by tig with blame mode."
    (interactive)
    (shell-command
      (format "tmux new-window 'cd %s && tig blame +%s %s'"
        (file-name-directory buffer-file-name)
        (line-number-at-pos)
        (file-name-nondirectory buffer-file-name)))))

(use-package vc-dir
  :ensure nil
  :bind (:map vc-dir-mode-map
          ("r" . vc-revert))
  :custom
  (vc-dir-auto-hide-up-to-date 'revert))

(use-package vc-annotate
  :ensure nil
  :bind (:map vc-annotate-mode-map
          ("8" . my:open-pr-at-line)
          ("," . vc-annotate-revision-previous-to-line)
          ("<" . my:vc-annotate-back))
  :hook
  (vc-annotate-mode . my:vc-annotate-tig-style)
  :config
  (defun my:open-pr-at-line ()
    "Open Pull Request URL at the line from git blame output."
    (interactive)
    (let* ((rev-at-line (vc-annotate-extract-revision-at-line))
            (rev (car rev-at-line)))
      (shell-command (concat "git hub open " rev))))

  ;; Color only the annotation columns like tig's blame view, instead of
  ;; painting whole lines by age.  The ansi-color faces set the same color
  ;; for background too, so only their foreground is borrowed.
  (defconst my:vc-annotate-id-colors
    [(ansi-color-magenta) (ansi-color-yellow) (ansi-color-cyan)
      (ansi-color-green) (default) (ansi-color-white) (ansi-color-red)
      (ansi-color-magenta . bold) (ansi-color-yellow . bold)
      (ansi-color-cyan . bold) (ansi-color-green . bold) (default . bold)
      (ansi-color-white . bold) (ansi-color-red . bold)]
    "Colors to tell commits apart by their revision id, as (FACE . BOLD).
Same as tig's palette-0 to palette-13.")

  (defun my:ansi-foreground (face)
    "Return a face spec with only the foreground of ansi-color FACE."
    (list :foreground (face-foreground face nil t)))

  (defun my:vc-annotate-id-face (id)
    "Return a face for revision ID, stable for the same commit."
    (let ((color (aref my:vc-annotate-id-colors
                   (mod (sxhash-equal id) (length my:vc-annotate-id-colors)))))
      (append (unless (eq (car color) 'default)
                (my:ansi-foreground (car color)))
        (and (cdr color) '(:weight bold)))))

  (defconst my:vc-annotate-font-lock-keywords
    '(("^\\(\\^?[0-9a-f]+\\)\\( [^(]+\\)? \\((\\)\\(.*?\\) +\\([0-9]+-[0-9]+-[0-9]+\\) +\\([0-9]+\\)\\()\\)"
        (1 (my:vc-annotate-id-face (match-string 1)))
        ;; file name, shown by git blame when the file was renamed
        (2 '(face nil invisible my:vc-annotate-file) nil t)
        (3 'shadow)
        (4 (my:ansi-foreground 'ansi-color-green))
        (5 (my:ansi-foreground 'ansi-color-blue))
        (6 (my:ansi-foreground 'ansi-color-cyan))
        (7 'shadow))))

  (defun my:vc-annotate-tig-style ()
    "Fontify the annotation columns only."
    (setq-local font-lock-defaults '(my:vc-annotate-font-lock-keywords t))
    (setq-local font-lock-extra-managed-props '(invisible))
    (add-to-invisibility-spec 'my:vc-annotate-file))

  ;; `<' goes back to the revision shown before `,', `j', `n' or `p', like
  ;; tig's blame view.  Every jump goes through `vc-annotate-warp-revision'.
  (defvar-local my:vc-annotate-history nil
    "Stack of (FILE REVISION LINE) shown before each revision jump.")
  (put 'my:vc-annotate-history 'permanent-local t)

  (defun my:vc-annotate-push-history (fn &rest args)
    "Record where FN jumps from, unless it stays on the same revision."
    (let ((entry (list (caadr vc-buffer-overriding-fileset)
                   vc-buffer-revision
                   (line-number-at-pos))))
      (apply fn args)
      (unless (and (equal (nth 0 entry) (caadr vc-buffer-overriding-fileset))
                (equal (nth 1 entry) vc-buffer-revision))
        (push entry my:vc-annotate-history))))
  (advice-add 'vc-annotate-warp-revision :around #'my:vc-annotate-push-history)

  (defun my:vc-annotate-back ()
    "Go back to the revision shown before the last jump."
    (interactive)
    (pcase-let ((`(,file ,rev ,line) (pop my:vc-annotate-history)))
      (if (not rev)
        (message "No previous annotation")
        (vc-annotate file rev vc-annotate-parent-display-mode
          (current-buffer) line vc-annotate-backend)))))

(use-package smerge-mode
  :ensure nil
  :hook
  (find-file . my:smerge-start-maybe)
  (server-visit . my:smerge-start-maybe)
  (after-revert . my:smerge-start-maybe)
  :config
  (defun my:smerge-start-maybe ()
    "Auto-start smerge-mode when conflict markers are detected."
    (save-excursion
      (goto-char (point-min))
      (when (re-search-forward "^<<<<<<< " nil t)
        (smerge-mode 1)))))

(use-package ediff
  :ensure nil
  :custom
  (ediff-window-setup-function 'ediff-setup-windows-plain)
  (ediff-split-window-function 'split-window-horizontally))

(use-package browse-at-remote
  :ensure t
  :bind (:map vc-prefix-map
          ("8" . browse-at-remote))
  :custom
  (browse-at-remote-add-line-number-if-no-region-selected nil))

(use-package git-modes
  :ensure t)

(use-package editorconfig
  :ensure nil
  :config
  (editorconfig-mode 1))

(use-package eglot
  :ensure nil
  :custom
  ;; ruby-lsp runs `bundle install` for its composed bundle on startup, which can
  ;; take minutes with native extensions. The 30s default kills it mid-install.
  (eglot-connect-timeout 300)
  :hook
  (go-ts-mode . eglot-ensure)
  (ruby-ts-mode . eglot-ensure)
  (typescript-ts-mode . eglot-ensure)
  (tsx-ts-mode . eglot-ensure)
  (java-mode . eglot-ensure)
  (terraform-mode . eglot-ensure)
  :config
  (add-to-list 'eglot-server-programs '(ruby-ts-mode "ruby-lsp")))

(use-package flymake
  :ensure nil
  :hook
  (prog-mode . flymake-mode))

(use-package dumb-jump
  :ensure t
  :custom
  (dumb-jump-prefer-searcher 'rg)
  (dumb-jump-default-project nil)
  :config
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))

(use-package dash-at-point
  :ensure t
  :bind (("C-c ." . dash-at-point)
          ("C-c C-." . dash-at-point-with-docset)))

(use-package ruby-ts-mode
  :ensure nil
  :mode "Dangerfile"
  :interpreter "ruby"
  :custom
  (ruby-insert-encoding-magic-comment nil)
  :config
  ;; imenu for schema.rb
  (defun rails-schema-imenu-create-index ()
    "Create an imenu index for Ruby on Rails schema.rb."
    (let ((index-alist '())
           (tables '())
           (foreign-keys '())
           (table-regex "^\\s-*create_table\\s-+\"\\([^\"]+\\)\"")
           (foreign-key-regex "^\\s-*add_foreign_key\\s-+\"\\([^\"]+\\)\",\\s-+\"\\([^\"]+\\)\""))
      (goto-char (point-min))
      (while (re-search-forward table-regex nil t)
        (let ((table-name (match-string 1))
               (table-pos (match-beginning 0)))
          (push (cons table-name table-pos) tables)))
      (goto-char (point-min))
      (while (re-search-forward foreign-key-regex nil t)
        (let ((from-table (match-string 1))
               (to-table (match-string 2))
               (foreign-key-pos (match-beginning 0)))
          (push (cons (format "%s -> %s" from-table to-table) foreign-key-pos) foreign-keys)))
      (setq index-alist (append index-alist
                          (list (cons "Tables" (nreverse tables))
                            (cons "Foreign Keys" (nreverse foreign-keys)))))
      index-alist))
  (defun rails-schema-imenu-setup ()
    "Setup imenu for Ruby on Rails schema.rb."
    ;; Eglot on Emacs 31 overrides imenu-create-index-function unconditionally
    (setq-local eglot-stay-out-of '(imenu))
    (setq-local imenu-create-index-function 'rails-schema-imenu-create-index))
  (add-hook 'ruby-ts-mode-hook
    (lambda ()
      (when (and (buffer-file-name)
              (string-match-p "db/schema\\.rb\\'" (buffer-file-name)))
        (rails-schema-imenu-setup)))))

(use-package ruby-end
  :ensure t
  :hook
  (ruby-ts-mode . ruby-end-mode))

(use-package rspec-mode
  :ensure t
  :custom
  (rspec-use-relative-path t)
  (rspec-use-docker-when-possible t)
  (rspec-docker-file-name "compose.yaml")
  (rspec-docker-container "app")
  ;; Most projects use Compose and have a Rails server running during development
  (rspec-docker-command "docker compose exec")
  ;; Use binstub to run RSpec to use Spring for faster startup
  (rspec-use-bundler-when-possible nil)
  (rspec-use-spring-when-possible nil)
  (rspec-spec-command "bin/rspec")
  :config
  (rspec-install-snippets))

(use-package rbenv
  :ensure t
  :custom
  (rbenv-show-active-ruby-in-modeline nil)
  :config
  (global-rbenv-mode))

(use-package projectile-rails
  :ensure t
  :bind-keymap
  ("C-c r" . projectile-rails-command-map)
  :config
  (projectile-rails-global-mode))

(use-package slim-mode
  :vc (:url "https://github.com/slim-template/emacs-slim" :rev :newest :branch "master"))

(use-package cperl-mode
  :ensure nil
  :mode ("\\.t\\'" "\\.psgi\\'" "cpanfile")
  :interpreter "perl"
  :bind (:map cperl-mode-map
          ("M-?" . cperl-perldoc-at-point)
          ("C-c ." . cperl-perldoc)
          ("C-c t" . my:perltidy-region)
          ("C-c T" . my:perltidy-buffer))
  :custom
  (cperl-close-paren-offset -4)
  (cperl-continued-statement-offset 4)
  (cperl-indent-level 4)
  (cperl-label-offset -4)
  (cperl-indent-parens-as-block t)
  (cperl-tab-always-indent t)
  (cperl-auto-newline nil)
  (cperl-electric-linefeed nil)
  (cperl-autoindent-on-semi t)
  (cperl-highlight-variables-indiscriminately t)
  :custom-face
  (cperl-array-face ((t (:foreground "#87afd7" :background unspecified :slant normal :weight normal))))
  (cperl-hash-face ((t (:foreground "#87afd7" :background unspecified :slant normal :weight normal))))
  (cperl-nonoverridable-face ((t (:foreground "#d7d700"))))
  :config
  (defalias 'perl-mode 'cperl-mode)

  (defun my:perltidy-region (beg end)
    (interactive "r")
    (shell-command-on-region beg end "perltidy -q" nil t))

  (defun my:perltidy-buffer (buffer)
    "Run the perltidy formatter on the buffer."
    (interactive (list (current-buffer)))
    (with-current-buffer buffer
      (my:perltidy-region (point-min) (point-max))))

  ;; ffap with perldoc
  (defun my:ffap-cperl-mode (file)
    (let ((real-file (shell-command-to-string (concat "perldoc -lm " file))))
      (unless (string-match "No module found for " real-file)
        (substring real-file (string-match "/" real-file) -1))))
  (add-to-list 'ffap-alist '(cperl-mode . my:ffap-cperl-mode)))

(use-package js
  :ensure nil
  :interpreter "node"
  :custom
  (js-indent-level 2))

(use-package json-ts-mode
  :ensure nil)

(use-package typescript-ts-mode
  :ensure nil)

(use-package prettier-js
  :ensure t
  :hook
  (js-ts-mode . prettier-js)
  (typescript-ts-mode . prettier-js)
  (tsx-ts-mode . prettier-js))

(use-package web-mode
  :ensure t
  :mode ("\\.html\\'" "\\.erb\\'")
  :custom
  (web-mode-attr-indent-offset nil)
  (web-mode-markup-indent-offset 2)
  (web-mode-css-indent-offset 2)
  (web-mode-code-indent-offset 2)
  (web-mode-style-padding 2)
  (web-mode-script-padding 2)
  :config
  (defun my:escape-html-region (start end)
    "Escape HTML unsafe characters in the region between START and END."
    (interactive "*r")
    (save-excursion
      (save-restriction
        (narrow-to-region start end)
        (goto-char start)
        (while (search-forward "&" nil t)
          (replace-match "&amp;" nil t))
        (goto-char start)
        (while (search-forward "<" nil t)
          (replace-match "&lt;" nil t))
        (goto-char start)
        (while (search-forward ">" nil t)
          (replace-match "&gt;" nil t))))))

(use-package css-mode
  :ensure nil
  :custom
  (css-indent-offset 2))

(use-package go-ts-mode
  :ensure nil
  :hook
  (go-ts-mode . (lambda ()
                  (add-hook 'before-save-hook 'eglot-format-buffer nil t)))
  :custom
  (go-ts-mode-indent-offset 4))

(use-package terraform-mode
  :ensure t
  :hook
  (terraform-mode . terraform-format-on-save-mode))

(use-package conf-mode
  :ensure nil
  :mode ("\\.env\\'" . conf-unix-mode))

(use-package org
  :ensure nil
  :bind (("C-x m" . org-capture))
  :custom
  (org-directory "~/Library/Mobile Documents/com~apple~CloudDocs/Documents/org/")
  (org-default-notes-file (concat org-directory "notes.org"))
  (org-startup-truncated nil)
  (org-startup-folded nil)
  (org-return-follows-link t)
  (org-log-done 'time) ;; insert `CLOSED [timestamp]` after the headline
  :init
  ;; blog template
  (defun my:blog-subtree-post-capture-template ()
    "Returns `org-capture' template for new blog post."
    (let ((section (format-time-string "posts/%Y/%m/" (org-current-time)))
           (date (format-time-string "%Y-%m-%d" (org-current-time))))
      (mapconcat 'identity
        `("** TODO %?"
           "  :PROPERTIES:"
           "  :EXPORT_FILE_NAME: "
           ,(concat "  :EXPORT_DATE: " date)
           ,(concat "  :EXPORT_HUGO_SECTION: " section)
           "  :END:"
           "\n")
        "\n")))
  ;; org-capture
  (setq org-capture-templates
    '(("n" "Notes" entry (file+datetree (lambda () (concat org-directory "notes.org")))
        "* [%<%H:%M>] %?\n")
       ("b" "Blog Posts" entry (file+olp "~/src/ziguzagu.org/blog.org" "Blog Posts")
         (function my:blog-subtree-post-capture-template)
         :prepend t :empty-lines 1)))
  :config
  (require 'org-tempo))

(use-package ox-hugo
  :ensure t
  :after ox)

(use-package groovy-mode
  :ensure t)

(eval-and-compile
  ;; load additional config per machine
  (let ((host-local-config (expand-file-name "init-local.el" user-emacs-directory)))
    (when (file-exists-p host-local-config)
      (load host-local-config))))

;; Fit the frame to the left half of the monitor's usable area.
;;
;; This used to size the height from `display-pixel-height', which is the
;; whole screen including the menu bar, so the frame was always asked to be
;; taller than the space it actually gets.  On macOS 26.6 that reliably
;; crashed Emacs in ns_scroll_run / -[EmacsView copyRect:to:] while
;; scrolling, and made scrolling stutter the rest of the time.
;;
;; `frame-monitor-workarea' excludes the menu bar and the Dock, and the
;; frame's own chrome (title bar, internal borders) has to come off on top
;; of that before dividing into rows and columns.  The frame is moved to
;; the workarea origin as well, so a correctly sized frame cannot end up
;; hanging off the bottom anyway.
(defconst my:frame-max-columns 157
  "Preferred frame width in columns, about half of a QHD screen.")

(defun my:fit-frame-size (&optional frame)
  "Fit FRAME to the left half of its monitor's workarea."
  (let ((frame (or frame (selected-frame))))
    (when (display-graphic-p frame)
      (let* ((workarea (frame-monitor-workarea frame))
             (x (nth 0 workarea))
             (y (nth 1 workarea))
             (usable-width (- (nth 2 workarea)
                              (- (frame-outer-width frame)
                                 (frame-text-width frame))))
             (usable-height (- (nth 3 workarea)
                               (- (frame-outer-height frame)
                                  (frame-text-height frame))))
             (columns (min my:frame-max-columns
                           (floor usable-width (frame-char-width frame))))
             (rows (floor usable-height (frame-char-height frame))))
        (set-frame-position frame x y)
        (set-frame-size frame columns rows)))))

;; window-setup-hook covers a directly started GUI frame, and
;; server-after-make-frame-hook covers frames created by emacsclient.
(add-hook 'window-setup-hook #'my:fit-frame-size)
(add-hook 'server-after-make-frame-hook #'my:fit-frame-size)

(use-package server
  :ensure nil
  :config
  (unless (server-running-p)
    (server-start)))
