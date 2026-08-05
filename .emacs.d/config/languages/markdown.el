;; Markdown support
(use-package markdown-mode
  :mode (("\\.md\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode))
  :custom
  (markdown-command "marked")
  (markdown-header-scaling t)
  (markdown-enable-wiki-links t)
  (markdown-enable-math t))
