;;; core.el --- Packages, completion, theme, and UI  -*- lexical-binding: t; -*-

;; Keep backups/autosaves out of your working tree
(setq backup-directory-alist `(("." . ,(expand-file-name "backups" user-emacs-directory))))
(setq auto-save-file-name-transforms `((".*" ,(expand-file-name "auto-save/" user-emacs-directory) t)))
(setq create-lockfiles nil)

;; Ensure the directories actually exist (Emacs won't create them automatically).
(make-directory (expand-file-name "backups" user-emacs-directory) t)
(make-directory (expand-file-name "auto-save" user-emacs-directory) t)

;; Package archives
(require 'package)
(setq package-archives
      '(("gnu"    . "https://elpa.gnu.org/packages/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("melpa"  . "https://melpa.org/packages/")))
(package-initialize)

;; Byte-code from a previous Emacs version is stale, and `package' will happily
;; keep loading it after an upgrade.  That is usually harmless, but some
;; packages bake compile-time decisions into their .elc and then fail at
;; runtime.  The classic case is `compat-call', which expands to either the
;; built-in function or a `compat--' fallback depending on which one was
;; fboundp in the *compiling* Emacs.  Upgrading Emacs without recompiling
;; therefore yields errors like
;;   marginalia--time-relative: void-function compat--seconds-to-string
;; which surface as an opaque "Vertico detected an error" backtrace.  Warn
;; loudly instead, and say how to fix it.
(defun core--foreign-elc (dir)
  "Return the .elc files under DIR compiled by another Emacs major version."
  (let ((major (number-to-string emacs-major-version))
        foreign)
    (when (file-directory-p dir)
      (dolist (elc (directory-files-recursively dir "\\.elc\\'"))
        (with-temp-buffer
          (insert-file-contents elc nil 0 200)
          (goto-char (point-min))
          (when (re-search-forward "^;;; in Emacs version \\([0-9]+\\)" nil t)
            (unless (equal (match-string 1) major)
              (push elc foreign))))))
    (nreverse foreign)))

(let* ((stamp (expand-file-name (format ".bytecode-ok-%s" emacs-version)
                                user-emacs-directory))
       (foreign (unless (file-exists-p stamp)
                  (core--foreign-elc package-user-dir))))
  (if foreign
      (let ((sample nil)
            (n 0))
        (dolist (elc foreign)
          (when (< n 5)
            (push (concat "  " elc) sample)
            (setq n (1+ n))))
        (display-warning
         'package
         (format (concat "%d package file(s) are byte-compiled for a different "
                         "Emacs major version (running %s).\n"
                         "This can break packages at runtime; recompile them:\n"
                         "  M-x package-recompile-all\n"
                         "then delete ~/.emacs.d/eln-cache and restart Emacs.\n"
                         "First offenders:\n%s")
                 (length foreign) emacs-version
                 (mapconcat #'identity (nreverse sample) "\n"))
         :warning))
    ;; Everything matches this Emacs: don't rescan on every startup.
    (write-region "" nil stamp nil 'silent)))

;; Refresh package archives only when stale (> 7 days old) or missing
;; (fresh install).  This keeps startup fast while picking up new
;; packages roughly once a week.
;;
;; We use a sentinel file (not the archives/ directory) for the
;; staleness check because package-refresh-contents overwrites files
;; inside subdirectories, which does NOT update the parent directory's
;; mtime on Linux – only adding/removing entries does.  A sentinel we
;; touch ourselves always reflects the last refresh time.
;;
;; When the archives are fresh we still call package-read-archive-contents
;; to populate package-archive-contents in memory; without it the first
;; use-package :ensure would trigger a network refresh anyway.
(defvar package-refresh-interval-days 7
  "Number of days before refreshing package archives again.")

(let* ((archive-dir (expand-file-name "archives" package-user-dir))
       (stamp-file (expand-file-name ".last-refresh" archive-dir)))
  (if (or (not (file-exists-p stamp-file))
          (> (/ (time-to-seconds
                 (time-since
                  (file-attribute-modification-time
                   (file-attributes stamp-file))))
                86400)
             package-refresh-interval-days))
      (progn
        (package-refresh-contents)
        (write-region "" nil stamp-file nil 'silent))
    ;; Load cached archive contents into memory so use-package's
    ;; :ensure doesn't hit the network.  One call per archive.
    (dolist (archive package-archives)
      (ignore-errors
        (package-read-archive-contents (car archive))))))

(add-to-list 'package-pinned-packages '(transient . "gnu"))
(add-to-list 'package-pinned-packages '(compat . "gnu"))
(add-to-list 'package-pinned-packages '(vertico . "gnu"))
(add-to-list 'package-pinned-packages '(marginalia . "gnu"))
(add-to-list 'package-pinned-packages '(consult . "gnu"))
(add-to-list 'package-pinned-packages '(orderless . "gnu"))

(require 'use-package-ensure)
(setq use-package-always-ensure t)

;; Tree-sitter setup & grammar auto-install live in config/treesitter.el

;; Font - prefer the Nerd Font build (same metrics & ligatures as the plain
;; build, plus icon glyphs); fall back to plain Maple Mono, then Fira Code.
;; Only relevant in GUI frames; in terminal Emacs the terminal controls the font.
(when (display-graphic-p)
  (set-face-attribute 'default nil
                      :family (cond
                               ((find-font (font-spec :family "Maple Mono NF"))
                                "Maple Mono NF")
                               ((find-font (font-spec :family "Maple Mono"))
                                "Maple Mono")
                               (t "Fira Code"))
                      :height 160))

;; Ligatures via ligature.el (Emacs 28+)
(use-package ligature
  :config
  (ligature-set-ligatures
   'prog-mode
   '("www" "**" "***" "**/" "*>" "*/" "\\\\" "\\\\\\"
     "{-" "[]" "::" ":::" ":=" "!!" "!=" "!==" "-}"
     "--" "---" "-->" "->" "->>" "-<" "-<<" "-~"
     "#{" "#[" "##" "###" "####" "#(" "#?" "#_" "#_("
     ".-" ".=" ".." "..<" "..." "?=" "??" ";;" "/*"
     "/**" "/=" "/==" "/>" "//" "///" "&&" "||" "||="
     "|=" "|>" "^=" "$>" "++" "+++" "+>" "=:=" "=="
     "===" "==>" "=>" "=>>" "<=" "=<<" "=/=" ">-" ">="
     ">=>" ">>" ">>-" ">>=" ">>>" "<*" "<*>" "<|" "<|>"
     "<$" "<$>" "<!--" "<-" "<--" "<->" "<+" "<+>"
     "<=" "<==" "<=>" "<=<" "<>" "<<" "<<-" "<<=" "<<<"
     "<~" "<~~" "</" "</>" "~@" "~-" "~=" "~>" "~~"
     "~~>" "%%"))
  (global-ligature-mode t))

;; Theme
(setq custom-safe-themes t)
(use-package gruvbox-theme
  :config (load-theme 'gruvbox-dark-soft t))

;; Completion: Vertico stack
(use-package compat)

(use-package vertico
  :init (vertico-mode))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion)))))

(use-package consult
  :bind (("C-x b"   . consult-buffer)
         ("C-x C-r" . consult-recent-file)
         ("M-y"     . consult-yank-pop)
         ("M-s l"   . consult-line)
         ("M-s g"   . consult-grep)))

(use-package marginalia
  :init (marginalia-mode))

(use-package embark
  :bind (("C-." . embark-act)))

(use-package embark-consult
  :after (embark consult)
  :hook (embark-collect-mode . consult-preview-at-point-mode))

;; Persist minibuffer history
(savehist-mode 1)

;; Track recent files
(recentf-mode 1)

;; UI
(use-package which-key
  :config (which-key-mode))

;; Keep the mode line readable when the window is narrow:
;; - scale down the font relative to body text
;; - compact mode trims minor-mode names and drops the major mode
;;   name when space is tight (Emacs ≥ 28)
(set-face-attribute 'mode-line nil :height 0.8)
(set-face-attribute 'mode-line-inactive nil :height 0.8)
(set-face-attribute 'header-line nil :height 0.8)
(setq mode-line-compact t)

(global-set-key [remap list-buffers] 'ibuffer)
(global-set-key (kbd "M-o") 'other-window)
(windmove-default-keybindings)
(global-set-key (kbd "M-i") 'imenu)
(global-font-lock-mode 1)

;; File tree sidebar
(use-package treemacs
  :bind (("C-c t" . treemacs))
  :config
  (treemacs-follow-mode t)
  (treemacs-git-mode 'simple))

;; Word count
(use-package wc-mode
  :hook ((text-mode . wc-mode)
         (markdown-mode . wc-mode))
  :config
  (setq wc-modeline-format " WC:%tw"))

;; Populate package-selected-packages from the actual installed packages
;; if it's still nil (e.g. after a fresh clone).  This keeps
;; `package-autoremove' safe and gives Customize an accurate picture.
(add-hook 'after-init-hook
          (lambda ()
            (when (and (boundp 'package-selected-packages)
                       (null package-selected-packages))
              (setq package-selected-packages
                    (mapcar #'car package-alist)))))
