;;; startup-test.el --- ERT tests for startup performance guards  -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Guard that early-init disables automatic ("JIT") native compilation,
;; which otherwise spawns background `emacs --batch' processes that peg
;; CPU at 100% compiling every package loaded at startup.
;;
;; Run from the dotfiles root with:
;;
;;   make test-emacs

;;; Code:

(require 'ert)
(require 'warnings)

(defconst my/startup-test--emacs-dir
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Directory holding this test file's .emacs.d tree.")

(ert-deftest my/startup-test-early-init-disables-jit-native-compilation ()
  "Loading early-init.el must disable automatic native compilation."
  (let ((early-init (expand-file-name "early-init.el"
                                      my/startup-test--emacs-dir))
        (expected '((inhibit-automatic-native-compilation . t)
                    (native-comp-jit-compilation . nil)
                    (native-comp-enable-subr-trampolines . nil)))
        (saved '()))
    (unwind-protect
        (progn
          ;; Flip any bound variables to the wrong value so a missing
          ;; early-init assignment cannot pass accidentally.
          (dolist (entry expected)
            (let ((var (car entry)))
              (when (boundp var)
                (push (cons var (symbol-value var)) saved)
                (set var (not (cdr entry))))))
          (load early-init nil t)
          (dolist (entry expected)
            (let ((var (car entry))
                  (want (cdr entry)))
              (when (boundp var)
                (should (eq (and (symbol-value var) t) want))))))
      (dolist (entry saved)
        (set (car entry) (cdr entry))))))

;;; startup-test.el ends here
