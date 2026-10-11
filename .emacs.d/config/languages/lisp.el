;;; lisp.el --- Common Lisp / SLIME setup  -*- lexical-binding: t; -*-

;; Autocompletion
(use-package company
  :hook (prog-mode . company-mode))

;; Load SLIME helper only if quicklisp is installed -- avoids halting
;; startup on machines without Common Lisp tooling.
(when (file-exists-p (expand-file-name "~/quicklisp/slime-helper.el"))
  (load (expand-file-name "~/quicklisp/slime-helper.el")))

;; Common Lisp REPL
(use-package slime
  :init
  (setq inferior-lisp-program "sbcl")
  (setq slime-repl-history-file "~/.emacs.d/slime-history.eld")
  :config
  (slime-setup '(slime-fancy slime-asdf)))

(use-package slime-company
  :after (slime company)
  :config
  (setq slime-company-completion 'fuzzy))

;; Paredit (structured editing for Lisp)
(use-package paredit
  :hook ((emacs-lisp-mode
          lisp-mode
          lisp-interaction-mode
          scheme-mode
          slime-repl-mode) . paredit-mode))

;; Colored parentheses
(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))
