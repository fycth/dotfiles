;;; treesitter.el --- Tree-sitter setup & grammar auto-install  -*- lexical-binding: t; -*-
;;
;; This file is intentionally free of package.el / use-package dependencies
;; so it can also be loaded standalone in batch mode -- see the dotfiles
;; Makefile target `emacs-grammars':
;;
;;   emacs --batch -l ~/.emacs.d/config/treesitter.el \
;;         --eval '(my/treesit-install-missing t)'

(require 'treesit)

;; Extra place Emacs looks for compiled grammar libraries.  The default
;; ~/.emacs.d/tree-sitter (where `treesit-install-language-grammar' puts
;; them) is always searched; this just adds one more directory.
(setq treesit-extra-load-path '("~/.emacs.d/tree-sitter/lib"))
(setq treesit-font-lock-level 4)

;; Use the tree-sitter major modes in place of the classic ones.
(setq major-mode-remap-alist
      '((js-mode         . js-ts-mode)
        (typescript-mode . typescript-ts-mode)
        (c-mode          . c-ts-mode)))

;; Grammar recipes: (LANG URL REVISION [SOURCE-DIR]).
;;
;; Revisions are PINNED -- to the newest *release tag* of each grammar --
;; for two reasons:
;;   * Reproducibility: `make' produces identical grammars on every
;;     machine and run; an unpinned `master' silently drifts.
;;   * ABI ceiling: Emacs loads grammars only up to the ABI of the
;;     libtree-sitter it links against -- here libtree-sitter0 0.20.8,
;;     i.e. ABI 14 (check with `M-: (treesit-library-abi-version)').
;;     These repos' `master' and v0.25+ tags ship ABI 15 parsers, which
;;     fail to load ("version-mismatch: 15").  The pins below are each
;;     grammar's newest tag that still builds an ABI-14 parser; moving
;;     past them needs a newer libtree-sitter system library.
;;
;; After editing this list, rebuild with `make emacs-grammars-force'
;; (a plain `make emacs-grammars' only builds grammars that are missing).
;;
;; `my/treesit-install-missing' builds every entry not already installed.
(dolist (entry
         '((javascript "https://github.com/tree-sitter/tree-sitter-javascript" "v0.23.1")
           (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "v0.23.2" "typescript/src")
           (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "v0.23.2" "tsx/src")
           (go "https://github.com/tree-sitter/tree-sitter-go" "v0.23.4")
           (gomod "https://github.com/camdencheek/tree-sitter-go-mod" "v1.1.0")))
  (add-to-list 'treesit-language-source-alist entry))

(defun my/treesit-install-missing (&optional verbose force)
  "Build and install grammars from `treesit-language-source-alist'.

Normally only grammars that are not already available are built, so
this is cheap to call on every startup.  With FORCE non-nil every
grammar is rebuilt even if already present -- do this after changing a
pinned revision above (interactively, call with a prefix argument; from
the shell, run `make emacs-grammars-force').

Building requires Git and a C/C++ compiler on PATH;
`treesit-install-language-grammar' reports failures as warnings rather
than signalling, so a missing toolchain won't break startup.

Interactively (or with VERBOSE non-nil) also reports grammars that were
already present and the reason if nothing can be installed."
  (interactive (list t current-prefix-arg))
  (cond
   ((not (treesit-available-p))
    (when verbose (message "treesit: this Emacs was built without tree-sitter")))
   ((not (executable-find "git"))
    (when verbose (message "treesit: git not found on PATH; cannot install grammars")))
   (t
    (dolist (lang (mapcar #'car treesit-language-source-alist))
      (if (and (not force) (treesit-language-available-p lang))
          (when verbose (message "treesit: %s already installed" lang))
        (message "treesit: %sinstalling grammar for %s..."
                 (if force "re-" "") lang)
        (treesit-install-language-grammar lang))))))

;; Self-heal on interactive startup: install anything missing.  A no-op
;; once grammars exist (just a handful of availability checks).  Skipped
;; under --batch so the Makefile target controls timing itself.
(unless noninteractive
  (my/treesit-install-missing))

(provide 'my-treesit)
;;; treesitter.el ends here
