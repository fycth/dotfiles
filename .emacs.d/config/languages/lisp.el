;;; lisp.el --- Common Lisp / SLIME setup  -*- lexical-binding: t; -*-

;; Autocompletion
(use-package company
  :hook (prog-mode . company-mode))

;; Point at Quicklisp's SLIME and install its autoloads without loading
;; SLIME itself.  Quicklisp's `slime-helper.el' ends with
;; `(slime-setup '(slime-fancy))', which eagerly loads all of SLIME and
;; byte-compiles its hotspots on every startup.  Here we only do the
;; cheap path/autoload setup; `use-package slime' below is deferred, and
;; the real `slime-setup' runs when SLIME is first loaded.
(defun my/slime--quicklisp-directory ()
  "Return Quicklisp's SLIME directory, or nil if Quicklisp is missing."
  (let* ((base (expand-file-name "~/.local/opt/quicklisp/"))
         (location-file (expand-file-name
                         "dists/quicklisp/installed/systems/swank.txt" base)))
    (when (file-exists-p location-file)
      (with-temp-buffer
        (insert-file-contents location-file)
        (let ((relative (string-trim (buffer-string))))
          (unless (string-empty-p relative)
            (file-name-directory (expand-file-name relative base))))))))

(let ((quicklisp-slime-directory (my/slime--quicklisp-directory)))
  (when quicklisp-slime-directory
    (add-to-list 'load-path quicklisp-slime-directory)
    (require 'slime-autoloads)
    (setq slime-backend (expand-file-name "swank-loader.lisp"
                                          quicklisp-slime-directory))
    (setq slime-path quicklisp-slime-directory)))

;; Common Lisp REPL
(use-package slime
  :defer t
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
