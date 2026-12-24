;;; cpp.el --- C/C++ (c-ts-mode, eglot/clangd, clang-format)  -*- lexical-binding: t; -*-

;; C and C++ — built-in `c-ts-mode' / `c++-ts-mode' (Emacs 29+),
;; LSP via built-in `eglot' talking to `clangd', formatting via
;; `clang-format'.
;;
;; The C++ standard a file is compiled with belongs to the project, not
;; to this config: clangd follows the project's `compile_commands.json'
;; or `.clangd', and `my/cpp-compile' defers to the project's build
;; system.  Only the explicit single-file commands below pass
;; `-std=c++23'.  See docs/adr/0001-cpp-standard-comes-from-projects.md.
;;
;; Prerequisites (outside Emacs):
;;   - clangd, clang-format: openSUSE package `clang', or on macOS
;;     `brew install llvm' (keg-only; the path is added below).
;; Tree-sitter grammars (`c', `cpp') are registered and auto-installed
;; by config/treesitter.el -- also buildable via `make emacs-grammars'.

;; Homebrew's LLVM is keg-only, so its binaries are not on PATH.
(dolist (dir '("/opt/homebrew/opt/llvm/bin" "/usr/local/opt/llvm/bin"))
  (when (file-directory-p dir)
    (add-to-list 'exec-path dir)))

(require 'project)
(require 'c-ts-mode)

;;; Build & run ---------------------------------------------------------------

(defun my/cpp--project-type (dir)
  "Classify DIR as `cmake', `make', or `single'."
  (cond
   ((file-exists-p (expand-file-name "CMakeLists.txt" dir)) 'cmake)
   ((or (file-exists-p (expand-file-name "Makefile" dir))
        (file-exists-p (expand-file-name "makefile" dir))
        (file-exists-p (expand-file-name "GNUmakefile" dir)))
    'make)
   (t 'single)))

(defun my/cpp--project-root (file)
  "Return the project root for FILE, or its own directory."
  (let ((dir (file-name-directory (expand-file-name file))))
    (or (when-let* ((project (project-current nil dir)))
          (file-name-as-directory (project-root project)))
        dir)))

(defun my/cpp--c++-file-p (file)
  "Non-nil when FILE has a C++ source or header extension."
  (let ((case-fold-search nil))
    (string-match-p
     "\\.\\(?:cpp\\|cxx\\|cc\\|C\\|c\\+\\+\\|hpp\\|hxx\\|hh\\|h\\+\\+\\|ii\\)\\'"
     file)))

(defun my/cpp--compiler (file)
  "Return the compiler executable for FILE."
  (if (my/cpp--c++-file-p file) "g++" "gcc"))

(defun my/cpp--exe (file)
  "Return the temporary executable path used for FILE."
  (expand-file-name (concat "my-" (file-name-base file))
                    temporary-file-directory))

(defun my/cpp--compile-command (file type)
  "Return a compile command for FILE under project TYPE.
TYPE is as returned by `my/cpp--project-type'."
  (pcase type
    ('cmake
     ;; Export the compilation database so clangd sees the project's
     ;; real flags instead of guessing a standard.
     "cmake -S . -B build -DCMAKE_EXPORT_COMPILE_COMMANDS=ON && cmake --build build --parallel")
    ('make "make -k")
    (_ (format "%s %s-Wall -Wextra -g %s -o %s"
               (my/cpp--compiler file)
               (if (my/cpp--c++-file-p file) "-std=c++23 " "")
               (shell-quote-argument (expand-file-name file))
               (shell-quote-argument (my/cpp--exe file))))))

(defun my/cpp--run-command (file)
  "Return a build-and-run command for the single source FILE."
  (format "%s && %s"
          (my/cpp--compile-command file 'single)
          (shell-quote-argument (my/cpp--exe file))))

(defun my/cpp--file ()
  "Return the current buffer's file, or signal a user error."
  (or (buffer-file-name)
      (user-error "Buffer is not visiting a file")))

(defun my/cpp-compile ()
  "Compile the current C/C++ buffer using its project's build system."
  (interactive)
  (let* ((file (my/cpp--file))
         (root (my/cpp--project-root file))
         (type (my/cpp--project-type root)))
    (let ((default-directory root))
      (compile (my/cpp--compile-command file type)))))

(defun my/cpp-run ()
  "Build and run the current C/C++ file.
Only meaningful outside a project with a build system; use
`my/cpp-compile' for CMake and Make projects."
  (interactive)
  (let* ((file (my/cpp--file))
         (root (my/cpp--project-root file)))
    (pcase (my/cpp--project-type root)
      ('single
       (let ((default-directory root))
         (compile (my/cpp--run-command file))))
      (_ (user-error "Project has a build system; use C-c C-c instead")))))

;;; Keybindings ---------------------------------------------------------------
;;
;; `c-ts-mode' and `c++-ts-mode' are sibling derived modes, so both
;; keymaps need the binding explicitly.

(declare-function clang-format-buffer "clang-format" ())

(defun my/cpp-format ()
  "Format the current C/C++ buffer with clang-format."
  (interactive)
  (unless (executable-find "clang-format")
    (user-error "clang-format not found (install clang, or `brew install llvm')"))
  (require 'clang-format)
  (clang-format-buffer))

(dolist (map '(c-ts-mode-map c++-ts-mode-map))
  (keymap-set (symbol-value map) "C-c C-c" #'my/cpp-compile)
  (keymap-set (symbol-value map) "C-c C-r" #'my/cpp-run)
  (keymap-set (symbol-value map) "C-c C-f" #'my/cpp-format))

;;; Formatting ----------------------------------------------------------------

;; On demand only: on-save rewriting fights project styles and drifts
;; between clang-format versions.  The package uses `--style=file'
;; (the project's .clang-format, LLVM's rules when there is none).
(use-package clang-format :defer t)

;;; LSP -----------------------------------------------------------------------

(when (executable-find "clangd")
  (add-hook 'c-ts-base-mode-hook #'eglot-ensure))

(provide 'cpp)
;;; cpp.el ends here
