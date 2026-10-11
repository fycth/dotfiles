;;; markdown.el --- Markdown (markdown-mode, wc-mode)  -*- lexical-binding: t; -*-

;; Markdown support
(use-package markdown-mode
  :mode (("\\.md\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode))
  :custom
  (markdown-command (if (eq system-type 'darwin) "marked" "pandoc"))
  (markdown-header-scaling t)
  (markdown-enable-wiki-links t)
  (markdown-enable-math t))
