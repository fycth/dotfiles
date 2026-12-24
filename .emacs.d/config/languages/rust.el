;;; rust.el --- Rust (rust-ts-mode, eglot/rust-analyzer, rustfmt, cargo)  -*- lexical-binding: t; -*-

;; Rust — built-in `rust-ts-mode' (Emacs 29+), LSP via built-in `eglot'
;; talking to `rust-analyzer', formatting via `rustfmt', build/test via
;; `cargo'.
;;
;; The Rust edition and toolchain belong to the project: rust-analyzer
;; reads them from the project's `Cargo.toml' / `rust-toolchain.toml',
;; and `cargo' honors them directly.  Only the explicit single-file
;; commands below pass `--edition 2024'.  See
;; docs/adr/0001-cpp-standard-comes-from-projects.md — same principle,
;; different language.
;;
;; Prerequisites (outside Emacs):
;;   - Rust toolchain via rustup: rustc, cargo, rustfmt, clippy
;;   - rust-analyzer: rustup component add rust-analyzer
;; Tree-sitter grammar (`rust') is registered and auto-installed by
;; config/treesitter.el -- also buildable via `make emacs-grammars'.

;; rustup installs its tools into ~/.cargo/bin, which GUI Emacs does
;; not always inherit on PATH.
(let ((cargo-bin (expand-file-name "~/.cargo/bin")))
  (when (file-directory-p cargo-bin)
    (add-to-list 'exec-path cargo-bin)))

(require 'project)
(require 'rust-ts-mode)

(defconst my/rust--single-file-edition "2024"
  "Rust edition passed by the ad-hoc single-file commands only.
Cargo projects take their edition from `Cargo.toml' instead.")

;;; Build, test & run ---------------------------------------------------------

(defun my/rust--project-type (dir)
  "Classify DIR as `cargo' or `single'."
  (if (file-exists-p (expand-file-name "Cargo.toml" dir))
      'cargo
    'single))

(defun my/rust--project-root (file)
  "Return the project root for FILE, or its own directory."
  (let ((dir (file-name-directory (expand-file-name file))))
    (or (when-let* ((project (project-current nil dir)))
          (file-name-as-directory (project-root project)))
        dir)))

(defun my/rust--exe (file)
  "Return the temporary executable path used for FILE."
  (expand-file-name (concat "my-" (file-name-base file))
                    temporary-file-directory))

(defun my/rust--compile-command (file type)
  "Return a compile command for FILE under project TYPE.
TYPE is as returned by `my/rust--project-type'."
  (pcase type
    ('cargo "cargo build")
    (_ (format "rustc --edition %s -g %s -o %s"
               my/rust--single-file-edition
               (shell-quote-argument (expand-file-name file))
               (shell-quote-argument (my/rust--exe file))))))

(defun my/rust--test-command (type)
  "Return a test command for project TYPE, or nil if unsupported."
  (pcase type
    ('cargo "cargo test")
    (_ nil)))

(defun my/rust--run-command (file)
  "Return a build-and-run command for the single source FILE."
  (format "%s && %s"
          (my/rust--compile-command file 'single)
          (shell-quote-argument (my/rust--exe file))))

(defun my/rust--file ()
  "Return the current buffer's file, or signal a user error."
  (or (buffer-file-name)
      (user-error "Buffer is not visiting a file")))

(defun my/rust-compile ()
  "Compile the current Rust buffer using its project's build system."
  (interactive)
  (let* ((file (my/rust--file))
         (root (my/rust--project-root file))
         (type (my/rust--project-type root)))
    (let ((default-directory root))
      (compile (my/rust--compile-command file type)))))

(defun my/rust-test ()
  "Run the current Rust project's test suite with `cargo test'."
  (interactive)
  (let* ((file (my/rust--file))
         (root (my/rust--project-root file))
         (type (my/rust--project-type root))
         (command (my/rust--test-command type)))
    (unless command
      (user-error "Not in a Cargo project; nothing to test"))
    (let ((default-directory root))
      (compile command))))

(defun my/rust-run ()
  "Build and run the current single-file Rust buffer.
Only meaningful outside a Cargo project; use `my/rust-compile' or
`my/rust-test' inside one."
  (interactive)
  (let* ((file (my/rust--file))
         (root (my/rust--project-root file)))
    (pcase (my/rust--project-type root)
      ('single
       (let ((default-directory root))
         (compile (my/rust--run-command file))))
      (_ (user-error "Cargo project; use C-c C-c to build or C-c C-t to test")))))

;;; Formatting ----------------------------------------------------------------

(defun my/rust--rustfmt-args ()
  "Return the `rustfmt' arguments for the single-file format path."
  (list "--emit" "stdout" "--edition" my/rust--single-file-edition))

(defun my/rust--format-region-with-rustfmt ()
  "Format the whole buffer with `rustfmt', preserving point."
  (let ((outbuf (generate-new-buffer " *rustfmt*"))
        (lines (line-number-at-pos))
        (col (current-column)))
    (unwind-protect
        (let ((status (apply #'call-process-region
                             (point-min) (point-max)
                             "rustfmt" nil outbuf nil
                             (my/rust--rustfmt-args))))
          (if (and (integerp status) (eql status 0))
              (let ((formatted (with-current-buffer outbuf (buffer-string))))
                (unless (string= formatted
                                 (buffer-substring-no-properties
                                  (point-min) (point-max)))
                  (erase-buffer)
                  (insert formatted)
                  (goto-char (point-min))
                  (forward-line (1- lines))
                  (move-to-column col)))
            (user-error "rustfmt failed: %s"
                        (string-trim
                         (with-current-buffer outbuf (buffer-string))))))
      (kill-buffer outbuf))))

(defun my/rust-format ()
  "Format the current Rust buffer on demand.
Inside an Eglot-managed buffer, rust-analyzer formats it so the
project's edition and rustfmt.toml apply.  Otherwise `rustfmt' runs on
the buffer text with the single-file edition, matching the explicit
single-file compile path."
  (interactive)
  (cond
   ((and (fboundp 'eglot-managed-p) (eglot-managed-p))
    (eglot-format-buffer))
   ((executable-find "rustfmt")
    (my/rust--format-region-with-rustfmt))
   (t
    (user-error "Neither an Eglot server nor rustfmt is available"))))

;;; Keybindings ---------------------------------------------------------------

(keymap-set rust-ts-mode-map "C-c C-c" #'my/rust-compile)
(keymap-set rust-ts-mode-map "C-c C-r" #'my/rust-run)
(keymap-set rust-ts-mode-map "C-c C-t" #'my/rust-test)
(keymap-set rust-ts-mode-map "C-c C-f" #'my/rust-format)

;;; LSP -----------------------------------------------------------------------

(defun my/rust-eglot-config ()
  "Configure rust-analyzer workspace settings for the current buffer."
  (setq-local eglot-workspace-configuration
              '(:check (:command "clippy")
                :inlayHints (:typeHints t
                             :parameterHints t
                             :chainingHints t))))

(add-hook 'rust-ts-mode-hook #'my/rust-eglot-config)

(when (executable-find "rust-analyzer")
  (add-hook 'rust-ts-mode-hook #'eglot-ensure))

(provide 'rust)
;;; rust.el ends here
