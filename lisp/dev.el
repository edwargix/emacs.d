(require 'evil)

;; show unnecessary whitespace that can mess up your diff
(add-hook 'prog-mode-hook
          (lambda () (interactive)
            (setq show-trailing-whitespace t)))

(setq-default indent-tabs-mode nil)

;; setup GDB
(setq
 ;; use gdb-many-windows by default
 gdb-many-windows t
 ;; Non-nil means display source file contatining the main routine at startup
 gdb-show-main t)

;; Reload file's buffer when the file changes on disk
(global-auto-revert-mode t)

;; Company (complete anything) mode
(use-package company
  :hook
  (after-init . global-company-mode)
  :config
  (delete 'company-semantic company-backends)
  (evil-global-set-key 'insert (kbd "C-SPC") #'company-complete)
  (define-key company-active-map (kbd "RET") #'company-complete-selection)
  (define-key company-active-map (kbd "M-<") #'company-select-first)
  (define-key company-active-map (kbd "M->") #'company-select-last))

;; Quickhelp (documentation lookup) for company
(use-package company-quickhelp
  :after company
  :config
  (company-quickhelp-mode 1))

;; company backend for C/C++ headers
(use-package company-c-headers
  :after company
  :config
  (add-to-list 'company-backends 'company-c-headers)
  (dolist (folder (file-expand-wildcards "/usr/include/c++/*"))
    (add-to-list 'company-c-headers-path-system folder)))

(use-package company-emoji
  :after company
  :config
  (company-emoji-init))

(use-package projectile
  :demand
  :bind
  (:map evil-normal-state-map
        ("C-p" . projectile-command-map)
        ("C-p C-p" . projectile-switch-project))
  :config
  (projectile-mode)
  ;; In terminal frames with the Kitty Keyboard Protocol active, a second C-p
  ;; arrives as the escape sequence ESC[112;5u.  projectile binds ESC in this
  ;; map (projectile-project-buffers-other-buffer), so `C-p ESC' matches a
  ;; complete command and fires before `input-decode-map' can translate the
  ;; sequence back into C-p -- breaking `C-p C-p' and spilling the rest into
  ;; the buffer.  Drop the ESC binding so the sequence decodes normally.
  (define-key projectile-command-map (kbd "ESC") nil)
  ;; Force the known-projects list to load eagerly rather than on first use.
  (projectile-known-projects)

  (setq projectile-switch-project-action #'projectile-vc)
  ;; counsel-ag narrows in the minibuffer rather than popping ag.el's
  ;; compilation buffer; it finds the git root and honors .gitignore itself.
  (define-key projectile-command-map (kbd "s a") #'counsel-ag))

(use-package lsp-mode
  :defer t
  :custom
  (lsp-keymap-prefix "C-c C-l")
  (lsp-prefer-flymake nil)
  :config
  (evil-collection-define-key 'normal 'lsp-mode-map
    "gd" 'lsp-find-definition
    (kbd "C-t") 'xref-go-back
    "K" 'lsp-describe-thing-at-point))

(use-package editorconfig
  :config
  (editorconfig-mode 1))

(use-package cc-mode
  :straight nil
  :hook
  (c-mode . (lambda ()
              (setq-local indent-tabs-mode t)
              (setq-local c-basic-offset 8)))
  :init
  (setq-default c-file-style "linux"))

(use-package semantic
  :straight nil
  :config
  (global-semanticdb-minor-mode 1)
  (global-semantic-idle-scheduler-mode 1)
  (add-to-list 'semantic-default-submodes 'global-semantic-stickyfunc-mode)
  (add-to-list 'semantic-new-buffer-setup-functions
               (cons 'emacs-lisp-mode #'semantic-default-elisp-setup))
  (semantic-mode 1))

(use-package systemd)

(use-package stickyfunc-enhance)

(use-package pkgbuild-mode
  :mode ("\\`PKGBUILD\\'"
         "APKBUILD")
  :hook (pkgbuild-mode . (lambda ()
                           ; only APKBUILDs consistently use tabs of 8 columns
                           (when (string= (buffer-name (current-buffer))
                                          "APKBUILD")
                             (setq-local indent-tabs-mode t)
                             (setq-local sh-basic-offset 8)))))

(use-package ebuild-mode
  :defer t)

(use-package nginx-mode
  :defer t)

(use-package smarty-mode
  :defer t)

(use-package browse-at-remote
  :commands (browse-at-remote browse-at-remote-kill)
  :config
  (add-to-list 'browse-at-remote-remote-type-regexps
               '(:host "^git\\.hnitbjorg\\.xyz$" :type "sourcehut"))
  :bind
  (("C-c g o" . browse-at-remote)
   ("C-c g y" . browse-at-remote-kill)
   ("C-c g c" .
    (lambda ()
      (interactive)
      (let ((browse-at-remote-prefer-symbolic nil))
        (browse-at-remote-kill))))))

(use-package ccls
  :hook ((c-mode c++-mode objc-mode cuda-mode) .
         (lambda () (require 'ccls) (lsp-deferred))))

(use-package just-ts-mode
  :config
  ;; just-ts-mode only checks `treesit-ready-p', so Emacs 31's
  ;; `treesit-auto-install-grammar' never kicks in on its own.  Register
  ;; the grammar source and, when the mode is first activated, ensure the
  ;; grammar is installed (prompts per `treesit-auto-install-grammar',
  ;; default `ask').
  (add-to-list 'treesit-language-source-alist
               just-ts-mode-treesit-language-source)
  (advice-add 'just-ts-mode :before
              (lambda (&rest _) (treesit-ensure-installed 'just))
              '((name . ensure-just-grammar))))
