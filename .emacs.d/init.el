;;; init.el --- Entry point; loads the config files  -*- lexical-binding: t; -*-

;; Load custom variables
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(load custom-file 'noerror)

;; Load config
(load "~/.emacs.d/config/core.el")
(load "~/.emacs.d/config/icons.el")
(load "~/.emacs.d/config/treesitter.el")
(load "~/.emacs.d/config/coding.el")
(load "~/.emacs.d/config/projects.el")

;; Language support
(load "~/.emacs.d/config/languages/lisp.el")
(load "~/.emacs.d/config/languages/ocaml.el")
(load "~/.emacs.d/config/languages/web.el")
(load "~/.emacs.d/config/languages/go.el")
(load "~/.emacs.d/config/languages/cpp.el")
(load "~/.emacs.d/config/languages/rust.el")
(load "~/.emacs.d/config/languages/markdown.el")

;; MacOS configs
(when (eq system-type 'darwin)
  (load "~/.emacs.d/config/macos.el"))

