;;; theme-test.el --- ERT tests for the tango-black theme  -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Guards the repo-managed `tango-black' theme's palette and key face
;; mappings so future config edits don't silently drift from the
;; reference screenshot.
;;
;; Run from the dotfiles root with:
;;
;;   make test-emacs

;;; Code:

(require 'ert)

(defconst my/theme-test--themes-dir
  (expand-file-name "themes"
                    (file-name-directory
                     (directory-file-name
                      (file-name-directory (or load-file-name buffer-file-name)))))
  "Directory holding the repo-managed custom themes.")

(defun my/theme-test--load ()
  "Load `tango-black' from the repo's themes directory."
  (add-to-list 'custom-theme-load-path
               (file-name-as-directory my/theme-test--themes-dir))
  (load-theme 'tango-black t))

(defun my/theme-test--face-plist (face)
  "Return FACE's attribute plist as stored in the `tango-black' theme.

Batch Emacs has no color display, so `face-attribute' cannot evaluate
the theme's `(class color)' spec; read the theme spec directly instead."
  (let* ((entry (assq 'tango-black (get face 'theme-face)))
         (spec (car (cdr entry)))
         (clause (car spec)))
    (cadr clause)))

(defun my/theme-test--face-attr (face attr)
  "Return FACE's ATTR from the `tango-black' theme spec."
  (let ((value (plist-get (my/theme-test--face-plist face) attr)))
    (if (stringp value) (downcase value) value)))

(ert-deftest my/theme-test-loads ()
  "The theme must load from the repo's themes directory."
  (should (my/theme-test--load))
  (should (memq 'tango-black custom-enabled-themes)))

(ert-deftest my/theme-test-base-colors ()
  "Background, text, cursor, and chrome must match the screenshot."
  (my/theme-test--load)
  (should (equal (my/theme-test--face-attr 'default :background) "#000000"))
  (should (equal (my/theme-test--face-attr 'default :foreground) "#ffffff"))
  (should (equal (my/theme-test--face-attr 'cursor :background) "#ffffff"))
  (should (equal (my/theme-test--face-attr 'hl-line :background) "#252b2b"))
  (should (equal (my/theme-test--face-attr 'line-number :foreground) "#555753"))
  (should (equal (my/theme-test--face-attr 'mode-line :background) "#555753"))
  (should (equal (my/theme-test--face-attr 'mode-line :foreground) "#eeeeec"))
  (should (equal (my/theme-test--face-attr 'header-line :background) "#222222"))
  (should (equal (my/theme-test--face-attr 'region :background) "#204a87")))

(ert-deftest my/theme-test-font-lock-mapping ()
  "Syntax faces must use the screenshot's Tango-on-black mapping."
  (my/theme-test--load)
  (should (equal (my/theme-test--face-attr 'font-lock-keyword-face :foreground)
                 "#729fcf"))
  (should (equal (my/theme-test--face-attr 'font-lock-type-face :foreground)
                 "#edd400"))
  (should (equal (my/theme-test--face-attr 'font-lock-constant-face :foreground)
                 "#edd400"))
  (should (equal (my/theme-test--face-attr 'font-lock-string-face :foreground)
                 "#ad7fa8"))
  (should (equal (my/theme-test--face-attr 'font-lock-number-face :foreground)
                 "#8ae234"))
  (should (equal (my/theme-test--face-attr 'font-lock-comment-face :foreground)
                 "#888a85"))
  (should (eq (my/theme-test--face-attr 'font-lock-comment-face :slant)
              'italic))
  (should (equal (my/theme-test--face-attr 'font-lock-function-name-face :foreground)
                 "#ffffff"))
  (should (eq (my/theme-test--face-attr 'font-lock-function-name-face :weight)
              'bold)))

(ert-deftest my/theme-test-derived-faces ()
  "Faces absent from the screenshot must be Tango-derived, not defaults."
  (my/theme-test--load)
  (should (equal (my/theme-test--face-attr 'diff-added :background)
                 "#16330f"))
  (should (equal (my/theme-test--face-attr 'diff-removed :background)
                 "#331111"))
  (should (equal (my/theme-test--face-attr 'error :foreground)
                 "#ef2929"))
  (should (equal (my/theme-test--face-attr 'warning :foreground)
                 "#fcaf3e"))
  (should (equal (my/theme-test--face-attr 'rainbow-delimiters-depth-1-face
                                           :foreground)
                 "#ffffff"))
  (should (equal (my/theme-test--face-attr 'rainbow-delimiters-unmatched-face
                                           :foreground)
                 "#ef2929")))

;;; theme-test.el ends here
