;; Go — built-in `go-ts-mode' / `go-mod-ts-mode' (Emacs 29+),
;; LSP via built-in `eglot' talking to `gopls'.
;;
;; Prerequisites (outside Emacs):
;;   - Go toolchain on PATH
;;   - gopls:  go install golang.org/x/tools/gopls@latest
;; Tree-sitter grammars (`go', `gomod') are registered and auto-installed
;; by config/treesitter.el -- also buildable via `make emacs-grammars'.

;; Make sure gopls (installed into $GOPATH/bin) is found by Emacs.
(let ((gobin (expand-file-name "bin" (or (getenv "GOPATH")
                                         (expand-file-name "~/.go")))))
  (when (file-directory-p gobin)
    (add-to-list 'exec-path gobin)))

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

(add-hook 'go-ts-mode-hook #'my/go-mode-setup)
(add-hook 'go-mod-ts-mode-hook #'eglot-ensure)
