;; Go — built-in `go-ts-mode' / `go-mod-ts-mode' (Emacs 29+),
;; LSP via built-in `eglot' talking to `gopls'.
;;
;; Prerequisites (outside Emacs):
;;   - Go toolchain on PATH
;;   - gopls:  go install golang.org/x/tools/gopls@latest
;; Tree-sitter grammars (`go', `gomod') are registered and auto-installed
;; by config/treesitter.el -- also buildable via `make emacs-grammars'.

;; Make sure Go toolchain and gopls are found by Emacs.
(let ((gobin (expand-file-name "bin" (or (getenv "GOPATH")
                                         (expand-file-name "~/go")))))
  (when (file-directory-p gobin)
    (add-to-list 'exec-path gobin)))
(add-to-list 'exec-path "/usr/local/go/bin")
(setenv "PATH" (concat "/usr/local/go/bin:" (or (getenv "GOPATH") (expand-file-name "~/go")) "/bin:" (getenv "PATH")))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               `(go-ts-mode . (,(expand-file-name "bin/gopls" (or (getenv "GOPATH")
                                                                   (expand-file-name "~/go"))))))
  (add-to-list 'eglot-server-programs
               `(go-mod-ts-mode . (,(expand-file-name "bin/gopls" (or (getenv "GOPATH")
                                                                        (expand-file-name "~/go")))))))

;; gopls settings: staticcheck, argument placeholders, inlay hints.
(defun my/go-eglot-config ()
  (setq-local eglot-workspace-configuration
              '(:gopls (:usePlaceholders t
                        :staticcheck t
                        :hints (:parameterNames t
                                :assignVariableTypes t)))))

;; gofmt + organize imports on save, both handled by gopls.
(defun my/go-before-save ()
  (when (eglot-managed-p)
    (ignore-errors (eglot-code-actions nil nil "source.organizeImports" t))
    (eglot-format-buffer)))

(defun my/go-mode-setup ()
  (my/go-eglot-config)
  (eglot-ensure)
  (add-hook 'before-save-hook #'my/go-before-save nil t))

(add-to-list 'auto-mode-alist '("\\.go\\'" . go-ts-mode))
(add-to-list 'auto-mode-alist '("/go\\.mod\\'" . go-mod-ts-mode))

(add-hook 'go-ts-mode-hook #'my/go-mode-setup)
(add-hook 'go-mod-ts-mode-hook #'eglot-ensure)
