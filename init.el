;; == package mgmt ==========================================================
(setq warning-suppress-log-types '((package reinitialization)))

(require 'package)
(setq package-archives
      '(("gnu"    . "https://elpa.gnu.org/packages/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("melpa"  . "https://melpa.org/packages/")))
(package-initialize)

(defvar my/packages
  '(magit ruby-end full-ack
    markdown-mode multi-term ag gist projectile projectile-rails
    github-browse-file yaml-mode haml-mode
    rspec-mode coffee-mode sass-mode elixir-mode
    protobuf-mode slim-mode inf-ruby smart-mode-line
    dash-at-point web-mode ruby-tools go-mode gotest vue-mode
    vue-html-mode rainbow-delimiters exec-path-from-shell
    corfu vertico consult marginalia orderless eat))

(when (seq-some (lambda (pkg) (not (package-installed-p pkg))) my/packages)
  (package-refresh-contents))

(dolist (pkg my/packages)
  (unless (package-installed-p pkg)
    (package-install pkg)))

;; claude-code.el isn't on MELPA -- install straight from GitHub via
;; Emacs 30's built-in package-vc.
(unless (package-installed-p 'claude-code)
  (package-vc-install "https://github.com/stevemolitor/claude-code.el"))

;; == tree-sitter grammars ===================================================
(setq treesit-language-source-alist
      '((ruby       . ("https://github.com/tree-sitter/tree-sitter-ruby"))
        (go         . ("https://github.com/tree-sitter/tree-sitter-go"))
        (gomod      . ("https://github.com/camdencheek/tree-sitter-go-mod"))
        (typescript . ("https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src"))
        (tsx        . ("https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src"))
        (javascript . ("https://github.com/tree-sitter/tree-sitter-javascript"))))

(dolist (lang '(ruby go gomod typescript tsx javascript))
  (unless (treesit-language-available-p lang)
    (treesit-install-language-grammar lang)))

(setq major-mode-remap-alist
      '((ruby-mode       . ruby-ts-mode)
        (go-mode         . go-ts-mode)
        (js-mode         . js-ts-mode)
        (javascript-mode . js-ts-mode)
        (typescript-mode . typescript-ts-mode)))

;; -- load everything from dotfiles-init-dir ---------------------------------
(setq init-file (or load-file-name buffer-file-name))
(setq dotfiles-dir (file-name-directory init-file))
(setq dotfiles-init-dir (expand-file-name "init.d" dotfiles-dir))
(if (file-exists-p dotfiles-init-dir)
  (dolist (file (directory-files dotfiles-init-dir t "\\.el$"))
    (load file)))


;; == third-party packages ===================================================
(setq vendor-dir (expand-file-name "vendor" dotfiles-dir))
(dolist (project (directory-files vendor-dir t "\\w+"))
  (when (file-directory-p project)
    (add-to-list 'load-path project)))

(require 'window-numbering)
(window-numbering-mode 1)
(show-paren-mode 1)

(require 'osx-clipboard)
(require 'uniquify)

(require 'rspec-mode)
(require 'yaml-mode)
(require 'coffee-mode)
(require 'slim-mode)
(require 'web-mode)
(require 'ruby-tools)

;(add-hook 'ruby-mode-hook
 ;         (lambda () (rvm-activate-corresponding-ruby)))

;; == window control =========================================================
;(add-to-list 'default-frame-alist '(height . 50))
;(add-to-list 'default-frame-alist '(width . 100))

(global-set-key "\C-c=" 'v-resize)
(global-set-key "\C-c}" 'h-resize)

; Successive -/= or {/} shrink/enlarge windows vertically/horizontally

(defun v-resize (key)
  "interactively resize the window vertically"
  (interactive "cHit -/= to enlarge/shrink")
  (cond
   ((eq key (string-to-char "="))
    (enlarge-window 1)
    (call-interactively 'v-resize))
   ((eq key (string-to-char "-"))
    (enlarge-window -1)
    (call-interactively 'v-resize))
   (t (push key unread-command-events))))

(defun h-resize (key)
  "interactively resize the window horizontally"
  (interactive "cHit {/} to enlarge/shrink")
  (cond
   ((eq key (string-to-char "}"))
    (enlarge-window-horizontally 1)
    (call-interactively 'h-resize))
   ((eq key (string-to-char "{/}"))
    (shrink-window-horizontally 1)
    (call-interactively 'h-resize))
   (t (push key unread-command-events))))


;; -- M-g g is annoying
(global-set-key (kbd "C-x l") 'goto-line)

;; -- disable stuff ----------------------------------------------------------
(setq make-backup-files nil)
(setq auto-save-default nil)
(setq inhibit-startup-message t)
(fset 'yes-or-no-p 'y-or-n-p)
(menu-bar-mode -1)
(tool-bar-mode -1)

;; -- rows and columns -------------------------------------------------------
(setq line-number-mode t)
(setq column-number-mode t)
(global-display-line-numbers-mode t)

;; TODO turn off linum in multi-term dammit!

;; -- look -------------------------------------------------------------------
;(setq default-line-spacing 5)
;;(set-default-font "Monaco-16")
(set-frame-font "Monaco-16" nil t)

;; -- coding -----------------------------------------------------------------
(setq tags-table-list
  '("./TAGS"))

(add-to-list 'auto-mode-alist '("\\.rb$" . ruby-mode))
(add-to-list 'auto-mode-alist '("\\.rabl" . ruby-mode))
(add-to-list 'interpreter-mode-alist '("ruby" . ruby-mode))
(add-to-list 'auto-mode-alist '("\\.rake$" . ruby-mode))
(add-to-list 'auto-mode-alist '("Rakefile$" . ruby-mode))
(add-to-list 'auto-mode-alist '("Gemfile$" . ruby-mode))
(add-to-list 'auto-mode-alist '("Guardfile$" . ruby-mode))
(add-to-list 'auto-mode-alist '("\\.yml$" . yaml-mode))
(add-to-list 'auto-mode-alist '("\\.es6$" . javascript-mode))
(add-to-list 'auto-mode-alist '("\\.js\\'" . js-ts-mode))
(add-to-list 'auto-mode-alist '("\\.mjs\\'" . js-ts-mode))
(add-to-list 'auto-mode-alist '("\\.ts\\'" . typescript-ts-mode))
(add-to-list 'auto-mode-alist '("\\.tsx\\'" . tsx-ts-mode))
(add-to-list 'auto-mode-alist '("\\.jsx\\'" . tsx-ts-mode))
(add-to-list 'auto-mode-alist '("\\.erb\\'" . web-mode))
(add-to-list 'auto-mode-alist '("\\.vue" . vue-mode))

;;(add-hook 'ruby-ts-mode-hook 'inf-ruby-minor-mode)
;;(add-hook 'after-init-hook 'inf-ruby-switch-setup)

(add-to-list 'auto-mode-alist '("\\.md$" . markdown-mode))

(autoload 'scss-mode "scss-mode")
(add-to-list 'auto-mode-alist '("\\.scss\\'" . scss-mode))


;; == themes =================================================================

;; It's in Cask now instead /themes. Yay!
                                        ;(load-theme 'misterioso t)

(add-to-list 'custom-theme-load-path "~/.emacs.d/vendor/blackboard-theme")
 (if window-system
     (load-theme 'blackboard t)
;;     (load-theme 'tsdh-light t)
	(load-theme 'wombat t))


;; == minibuffer completion (vertico + consult + marginalia + orderless) =====
;; vertico enhances every completing-read prompt (M-x, C-x b, projectile,
;; eglot's rename/code-action pickers, ...) with no per-package wiring.
(require 'vertico)
(vertico-mode 1)
;; The blackboard/wombat themes leave vertico-current (the selected
;; candidate) almost invisible; give it a real highlight.
(set-face-attribute 'vertico-current nil
                     :background "#264f78" :foreground "white" :extend t)

(require 'orderless)
(setq completion-styles '(orderless basic)
      completion-category-overrides '((file (styles basic partial-completion))))

(require 'marginalia)
(marginalia-mode 1)

(require 'consult)
(global-set-key (kbd "C-s") 'consult-line)
(global-set-key (kbd "C-x b") 'consult-buffer)

;; == projectile setup from http://crypt.codemancers.com/posts/2013-09-26-setting-up-emacs-as-development-environment-on-osx/?utm_source=rubyweekly&utm_medium=email

;; == projectile

(projectile-mode)
(setq projectile-enable-caching t)
(setq projectile-completion-system 'default)
(add-hook 'projectile-mode-hook 'projectile-rails-on)
(global-set-key (kbd "C-x p") 'projectile-find-file)
(global-set-key (kbd "C-c p k") 'projectile-kill-buffers)

;; ==  Hey, backspace, work right, dammit!
(normal-erase-is-backspace-mode 1)

;; == browse on github
(global-set-key (kbd "C-c o") 'github-browse-file)

;; == gist

; gist private/public
(setq gist-view-gist t)
(global-set-key (kbd "C-c g r") 'gist-region-or-buffer-private)
(global-set-key (kbd "C-c g u") 'gist-region-or-buffer)

;; == in-buffer completion (corfu) ============================================
;; corfu reads completion-at-point-functions directly, so eglot's completions
;; (and elisp's, etc.) show up with no per-mode/per-server wiring.
(require 'corfu)
(setq corfu-auto t
      corfu-auto-delay 0.2
      corfu-auto-prefix 2
      corfu-cycle t)
(global-corfu-mode 1)
;; Same visibility fix as vertico-current, for the in-buffer popup.
(set-face-attribute 'corfu-current nil
                     :background "#264f78" :foreground "white" :extend t)

;; ruby-tools is an old package that only hooks itself onto ruby-mode-hook;
;; bridge it onto ruby-ts-mode too.
(add-hook 'ruby-ts-mode-hook 'ruby-tools-mode)

; http://www.jefftk.com/p/emacs-auto-revert-mode
(global-auto-revert-mode 1)

;; == multi-term
(global-unset-key (kbd "C-x m"))
(define-key global-map (kbd "C-x m") 'multi-term)
(add-hook 'term-mode-hook 'linum-mode-off)

(defun linum-mode-off ()
  (interactive)
  (display-line-numbers-mode 0))

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(ansi-color-names-vector
   ["black" "red3" "green3" "yellow3" "blue2" "magenta3" "cyan3" "gray90"])
 '(custom-safe-themes
   '("45631691477ddee3df12013e718689dafa607771e7fd37ebc6c6eb9529a8ede5" "fc1275617f9c8d1c8351df9667d750a8e3da2658077cfdda2ca281a2ebc914e0" "a27c00821ccfd5a78b01e4f35dc056706dd9ede09a8b90c6955ae6a390eb1c1e" "1e7e097ec8cb1f8c3a912d7e1e0331caeed49fef6cff220be63bd2a6ba4cc365" "fc2782b33667eb932e4ffe9dac475f898bf7c656f8ba60e2276704fabb7fa63b" "fc5fcb6f1f1c1bc01305694c59a1a861b008c534cae8d0e48e4d5e81ad718bc6" "75c9f0b0499ecdd0c856939a5de052742d85af81814e84faa666522c2bba7e85" "42ac06835f95bc0a734c21c61aeca4286ddd881793364b4e9bc2e7bb8b6cf848" "758da0cfc4ecb8447acb866fb3988f4a41cf2b8f9ca28de9b21d9a68ae61b181" "f0ea6118d1414b24c2e4babdc8e252707727e7b4ff2e791129f240a2b3093e32" default))
 '(package-selected-packages
   '(alchemist elixir-mode yaml-mode sass-mode rvm ruby-end rspec-mode projectile-rails multi-term markdown-mode magit github-browse-file gist full-ack coffee-mode exec-path-from-shell corfu vertico consult marginalia orderless ag))
 '(ruby-deep-arglist 'f))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )

;; mise (and other login-shell PATH additions, e.g. Homebrew) aren't visible
;; to a GUI-launched Emacs, so pull them in from the shell explicitly.
(require 'exec-path-from-shell)
(when (memq window-system '(mac ns))
  (exec-path-from-shell-initialize))

(add-to-list 'load-path "~/.emacs.d/vendor/")

(defun my-go-mode-hook ()
  ; Use goimports instead of go-fmt
  (setq gofmt-command "goimports")
  ; Call Gofmt before saving.  gofmt-before-save (from the go-mode package)
  ; hard-codes a (eq major-mode 'go-mode) guard, which never matches under
  ; go-ts-mode, so call gofmt directly instead.
  (add-hook 'before-save-hook 'gofmt nil t)
  ; Customize compile command to run go build
  (if (not (string-match "go" compile-command))
      (set (make-local-variable 'compile-command)
           "go build -v && go test -v && go vet")))
(add-hook 'go-ts-mode-hook 'my-go-mode-hook)
;; M-. is xref-find-definitions, backed by eglot/gopls once eglot-ensure
;; runs below -- no need for go-mode's own godef-jump.

(setq-default indent-tabs-mode nil)
(add-hook 'before-save-hook 'delete-trailing-whitespace)

(setq ruby-insert-encoding-magic-comment nil)

(global-set-key (kbd "C-x g") 'magit-status)
(global-set-key (kbd "s-t") 'projectile-find-file)
(global-set-key (kbd "s-g") 'projectile-ag)


(setq initial-major-mode 'text-mode)
(setq initial-scratch-message "\
# This buffer is for notes you don't want to save.
# If you want to create a file, visit that file with C-x C-f,
# then enter the text in that file's own buffer.")

(defun comment-dwim-line (&optional arg)
  "Replacement for the comment-dwim command.
        If no region is selected and current line is not blank and we are not at the end of the line,
        then comment current line.
        Replaces default behaviour of comment-dwim, when it inserts comment at the end of the line."
  (interactive "*P")
  (comment-normalize-vars)
  (if (and (not (region-active-p)) (not (looking-at "[ \t]*$")))
      (comment-or-uncomment-region (line-beginning-position) (line-end-position))
    (comment-dwim arg)))
(global-set-key (kbd "s-/") 'comment-dwim-line)


(setq display-time-default-load-average nil)
(display-time-mode)

(setq sml/mode-width 0)
(setq sml/name-width 20)
(rich-minority-mode 1)
(setf rm-blacklist "")
(sml/setup)

(add-to-list 'dash-at-point-mode-alist '(ruby-ts-mode . "ruby,rubygems,rails"))
(global-set-key (kbd "s-d") 'dash-at-point)
(put 'upcase-region 'disabled nil)


(setq ispell-program-name "/usr/local/bin/aspell")

(setq rspec-use-spring-when-possible nil)

(require 'go-mode)
(require 'go-ts-mode)
(require 'gotest)
(define-key go-ts-mode-map (kbd "C-c , v") 'go-test-current-file)
(define-key go-ts-mode-map (kbd "C-c , s") 'go-test-current-test)

(add-hook 'prog-mode-hook 'rainbow-delimiters-mode)

;; == eglot (LSP) =============================================================
(require 'eglot)

;; Ruby: prefer ruby-lsp (Shopify, actively maintained) over eglot's default
;; of solargraph. `gem install ruby-lsp` first.
(add-to-list 'eglot-server-programs '((ruby-mode ruby-ts-mode) . ("ruby-lsp")))

;; Vue has no default eglot mapping; Volar speaks LSP over the whole .vue
;; SFC (template included), not just the <script> block.
;; `npm install -g @vue/language-server` first.
(add-to-list 'eglot-server-programs '(vue-mode . ("vue-language-server" "--stdio")))

;; go-ts-mode and typescript-ts-mode/tsx-ts-mode/js-ts-mode already have
;; default eglot-server-programs entries (gopls / typescript-language-server).
(dolist (hook '(ruby-ts-mode-hook go-ts-mode-hook
                typescript-ts-mode-hook tsx-ts-mode-hook js-ts-mode-hook
                vue-mode-hook))
  (add-hook hook 'eglot-ensure))

;; (setq rspec-docker-container "web")
;; (setq rspec-use-docker-when-possible t)
;; (setq rspec-docker-cwd "/opt/spinweb/")

;; (setq rspec-docker-container "mds")
;; (setq rspec-use-docker-when-possible t)
;; (setq rspec-docker-cwd "/opt/mds/")

;; == claude-code =============================================================
;; Wraps the `claude` CLI in an eat terminal buffer (claude-code-terminal-backend
;; defaults to 'eat, already installed above -- pure Elisp, no native build).
;; C-c a opens the same kind of transient command menu as magit-status (C-x g):
;; "c" starts Claude, "t" toggles the window, "r" sends the region/buffer,
;; "x" sends a question with file/line context (select a region first for
;; the Cursor-like "ask about this code" workflow), "e" fixes the error at
;; point via flymake.
(require 'claude-code)

;; claude-code.el only ships a "below selected window" display function;
;; dock it as a persistent right-side window instead, Cursor-sidebar style.
(defun my/claude-code-display-right (buffer)
  "Display the claude-code BUFFER in a persistent right-side window."
  (display-buffer
   buffer
   '((display-buffer-in-side-window)
     (side . right)
     (window-width . 0.4))))
(setq claude-code-display-window-fn #'my/claude-code-display-right)

(global-set-key (kbd "C-c a") 'claude-code-transient)
