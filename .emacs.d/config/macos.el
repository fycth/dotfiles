;;; macos.el --- macOS-specific tweaks  -*- lexical-binding: t; -*-

;; Find the best available GCC for native compilation.  Homebrew gcc
;; versions come and go, and the prefix differs between Apple Silicon
;; (/opt/homebrew) and Intel (/usr/local).  Search PATH instead of
;; hardcoding -- if nothing is found native compilation falls back
;; gracefully to bytecode.
(let ((gcc (or (executable-find "gcc-15")
               (executable-find "gcc-14")
               (executable-find "gcc"))))
  (when gcc
    (setenv "CC" gcc)))

(setq mac-command-modifier 'meta)
(setq mac-option-modifier 'none)

(when (display-graphic-p)
  (menu-bar-mode 1))

