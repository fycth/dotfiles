;;; ocaml.el --- OCaml (tuareg, ocaml-eglot)  -*- lexical-binding: t; -*-

(use-package tuareg
  :mode (("\\.ocamlinit\\'" . tuareg-mode)))

(use-package ocaml-eglot
  :after tuareg
  :hook
  (tuareg-mode . ocaml-eglot)
  (ocaml-eglot . eglot-ensure))

