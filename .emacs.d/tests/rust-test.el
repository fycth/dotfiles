;;; rust-test.el --- ERT tests for config/languages/rust.el  -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Tests for the pure command-generation helpers in rust.el.  They need
;; neither rust-analyzer, cargo, rustfmt, nor a tree-sitter grammar.
;;
;; Run from the dotfiles root with:
;;
;;   make test-emacs

;;; Code:

(require 'ert)

(defconst my/rust-test--emacs-dir
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Directory holding this test file's .emacs.d tree.")

(load (expand-file-name "config/languages/rust.el" my/rust-test--emacs-dir)
      nil t)

;;; Helpers -------------------------------------------------------------------

(defun my/rust-test--temp-dir (&rest files)
  "Create a temporary directory containing empty FILES."
  (let ((dir (make-temp-file "rust-test-" t)))
    (dolist (file files)
      (let ((path (expand-file-name file dir)))
        (make-directory (file-name-directory path) t)
        (with-temp-file path
          (insert ""))))
    dir))

(defmacro my/rust-test--with-dir (files &rest body)
  "Run BODY with `dir' bound to a temp directory containing FILES."
  (declare (indent 1))
  `(let ((dir (my/rust-test--temp-dir ,@files)))
     (unwind-protect
         (progn ,@body)
       (delete-directory dir t))))

;;; Project type --------------------------------------------------------------

(ert-deftest my/rust-test-project-type-cargo ()
  (my/rust-test--with-dir ("Cargo.toml" "src/main.rs")
    (should (eq (my/rust--project-type dir) 'cargo))))

(ert-deftest my/rust-test-project-type-single ()
  (my/rust-test--with-dir ("main.rs")
    (should (eq (my/rust--project-type dir) 'single))))

;;; Compile commands ----------------------------------------------------------

(ert-deftest my/rust-test-cargo-uses-cargo-build ()
  (my/rust-test--with-dir ("Cargo.toml")
    (let ((cmd (my/rust--compile-command
                (expand-file-name "src/main.rs" dir) 'cargo)))
      (should (equal cmd "cargo build")))))

(ert-deftest my/rust-test-single-uses-rustc-edition-2024 ()
  (my/rust-test--with-dir ("main.rs")
    (let ((cmd (my/rust--compile-command
                (expand-file-name "main.rs" dir) 'single)))
      (should (string-match-p "\\`rustc --edition 2024 " cmd))
      (should (string-match-p "-g" cmd))
      (should (string-match-p "main\\.rs" cmd)))))

(ert-deftest my/rust-test-cargo-command-injects-no-edition ()
  (my/rust-test--with-dir ("Cargo.toml")
    (let ((cmd (my/rust--compile-command
                (expand-file-name "main.rs" dir) 'cargo)))
      (should-not (string-match-p "--edition" cmd)))))

(ert-deftest my/rust-test-single-command-quotes-path-with-space ()
  (my/rust-test--with-dir ("dir with space" "main.rs")
    (let ((cmd (my/rust--compile-command
                (expand-file-name "main.rs" (expand-file-name "dir with space" dir))
                'single)))
      (should (string-match-p "dir\\\\ with\\\\ space" cmd)))))

;;; Test commands -------------------------------------------------------------

(ert-deftest my/rust-test-test-command-cargo ()
  (should (equal (my/rust--test-command 'cargo) "cargo test")))

(ert-deftest my/rust-test-test-command-single-is-unsupported ()
  (should (null (my/rust--test-command 'single))))

;;; Run command ---------------------------------------------------------------

(ert-deftest my/rust-test-run-command-builds-and-executes ()
  (my/rust-test--with-dir ("main.rs")
    (let ((cmd (my/rust--run-command (expand-file-name "main.rs" dir))))
      (should (string-match-p "&&" cmd))
      (should (string-match-p "my-main" cmd)))))

;;; Formatting ----------------------------------------------------------------

(ert-deftest my/rust-test-rustfmt-args-use-single-file-edition ()
  (let ((args (my/rust--rustfmt-args)))
    (should (member "--emit" args))
    (should (member "stdout" args))
    (should (equal (cadr (member "--edition" args)) "2024"))))

;;; Project root --------------------------------------------------------------

(ert-deftest my/rust-test-project-root-falls-back-to-file-directory ()
  (let ((dir (make-temp-file "rust-test-" t)))
    (unwind-protect
        (should (equal (file-name-as-directory dir)
                       (my/rust--project-root
                        (expand-file-name "main.rs" dir))))
      (delete-directory dir t))))

;;; rust-test.el ends here
