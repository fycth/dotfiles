;;; icons.el --- Nerd Font icon setup  -*- lexical-binding: t; -*-

;; Cross-cutting icon configuration.  Loaded after config/core.el (which runs
;; `package-initialize') and before config/projects.el (which configures the
;; dashboard).  `treemacs-nerd-icons' bakes the font family into every icon
;; string when its theme is created, so `nerd-icons-font-family' is set below
;; *before* the treemacs theme is installed.

(use-package nerd-icons
  :demand t                     ; set the font before any consumer loads
  :config
  ;; Render icons with the same Nerd Font as body text.  Maple Mono NF is
  ;; installed by `make fonts' on both Linux and macOS; fall back to the
  ;; symbols-only font, then to Maple Mono NF (correct for a daemon/TTY init
  ;; where `find-font' sees no frame -- the terminal ignores the face family).
  (setq nerd-icons-font-family
        (or (seq-find (lambda (family) (find-font (font-spec :family family)))
                      '("Maple Mono NF" "Symbols Nerd Font Mono"))
            "Maple Mono NF")))

;; Treemacs
(use-package treemacs-nerd-icons
  :after treemacs
  :config (treemacs-load-theme "nerd-icons"))

;; Dired
(use-package nerd-icons-dired
  :hook (dired-mode . nerd-icons-dired-mode))

;; Minibuffer completion (vertico/consult), cooperating with marginalia.
(use-package nerd-icons-completion
  :config
  (nerd-icons-completion-mode 1)
  (add-hook 'marginalia-mode-hook #'nerd-icons-completion-marginalia-setup))

;;; icons.el ends here
