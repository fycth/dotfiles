;;; cpp-test.el --- ERT tests for config/languages/cpp.el  -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Tests for the pure command-generation helpers in cpp.el.  They need
;; neither clangd, clang-format, nor a tree-sitter grammar.
;;
;; Run from the dotfiles root with:
;;
;;   make test-emacs

;;; Code:

(require 'ert)
(require 'use-package)

(defconst my/cpp-test--emacs-dir
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Directory holding this test file's .emacs.d tree.")

;; cpp.el declares `(use-package clang-format ...)'; never hit the
;; network from a test run, and don't require the package to be present.
(setq use-package-always-ensure nil)

(load (expand-file-name "config/languages/cpp.el" my/cpp-test--emacs-dir)
      nil t)

;;; Helpers -------------------------------------------------------------------

(defun my/cpp-test--temp-dir (&rest files)
  "Create a temporary directory containing empty FILES."
  (let ((dir (make-temp-file "cpp-test-" t)))
    (dolist (file files)
      (let ((path (expand-file-name file dir)))
        (make-directory (file-name-directory path) t)
        (with-temp-file path
          (insert ""))))
    dir))

(defmacro my/cpp-test--with-dir (files &rest body)
  "Run BODY with `dir' bound to a temp directory containing FILES."
  (declare (indent 1))
  `(let ((dir (my/cpp-test--temp-dir ,@files)))
     (unwind-protect
         (progn ,@body)
       (delete-directory dir t))))

;;; Project type --------------------------------------------------------------

(ert-deftest my/cpp-test-project-type-cmake ()
  (my/cpp-test--with-dir ("CMakeLists.txt")
    (should (eq (my/cpp--project-type dir) 'cmake))))

(ert-deftest my/cpp-test-project-type-make ()
  (my/cpp-test--with-dir ("Makefile")
    (should (eq (my/cpp--project-type dir) 'make))))

(ert-deftest my/cpp-test-project-type-single ()
  (my/cpp-test--with-dir ("main.cpp")
    (should (eq (my/cpp--project-type dir) 'single))))

;;; Compile commands ----------------------------------------------------------

(ert-deftest my/cpp-test-cmake-command-exports-compilation-database ()
  (my/cpp-test--with-dir ("CMakeLists.txt")
    (let ((cmd (my/cpp--compile-command
                (expand-file-name "main.cpp" dir) 'cmake)))
      (should (string-match-p "cmake -S \\. -B build" cmd))
      (should (string-match-p "CMAKE_EXPORT_COMPILE_COMMANDS=ON" cmd)))))

(ert-deftest my/cpp-test-make-command ()
  (my/cpp-test--with-dir ("Makefile")
    (let ((cmd (my/cpp--compile-command
                (expand-file-name "main.cpp" dir) 'make)))
      (should (string-match-p "make -k" cmd)))))

(ert-deftest my/cpp-test-single-cpp-uses-c++23 ()
  (my/cpp-test--with-dir ("main.cpp")
    (let ((cmd (my/cpp--compile-command
                (expand-file-name "main.cpp" dir) 'single)))
      (should (string-match-p "g\\+\\+ -std=c\\+\\+23 " cmd))
      (should (string-match-p "-Wall -Wextra -g" cmd))
      (should (string-match-p "main\\.cpp" cmd)))))

(ert-deftest my/cpp-test-single-c-does-not-use-c++23 ()
  (my/cpp-test--with-dir ("main.c")
    (let ((cmd (my/cpp--compile-command
                (expand-file-name "main.c" dir) 'single)))
      (should (string-match-p "\\`gcc " cmd))
      (should-not (string-match-p "-std=c\\+\\+23" cmd)))))

(ert-deftest my/cpp-test-single-command-quotes-path-with-space ()
  (my/cpp-test--with-dir ("dir with space" "main.cpp")
    (let ((cmd (my/cpp--compile-command
                (expand-file-name "main.cpp" (expand-file-name "dir with space" dir))
                'single)))
      (should (string-match-p "dir\\\\ with\\\\ space" cmd)))))

;;; Run command ---------------------------------------------------------------

(ert-deftest my/cpp-test-run-command-builds-and-executes ()
  (my/cpp-test--with-dir ("main.cpp")
    (let ((cmd (my/cpp--run-command (expand-file-name "main.cpp" dir))))
      (should (string-match-p "&&" cmd))
      (should (string-match-p "my-main" cmd)))))

;;; Project root --------------------------------------------------------------

(ert-deftest my/cpp-test-project-root-falls-back-to-file-directory ()
  (let ((dir (make-temp-file "cpp-test-" t)))
    (unwind-protect
        (should (equal (file-name-as-directory dir)
                       (my/cpp--project-root
                        (expand-file-name "main.cpp" dir))))
      (delete-directory dir t))))

;;; cpp-test.el ends here
