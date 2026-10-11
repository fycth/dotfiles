;;; projects.el --- Per-project file sessions on top of project.el  -*- lexical-binding: t; -*-

;; Emacs 30's built-in `project.el' already tracks known projects
;; (`project-list-file', and `C-x p p' = `project-switch-project').
;; The one thing it does not do is remember which files were open in
;; each project.  This file adds exactly that: switching projects with
;; `C-x p p' saves the files open in the project being left and reopens
;; the files saved for the project being entered.

(require 'project)

;;; Per-project sessions

(defvar my-project-sessions-dir
  (expand-file-name "my-projects/sessions" user-emacs-directory)
  "Directory holding one saved file-list per project.")

(make-directory my-project-sessions-dir t)

(defun my-project--session-file (root)
  "Return the session file path for the project at ROOT."
  (expand-file-name
   (md5 (file-name-as-directory (file-truename root)))
   my-project-sessions-dir))

(defun my-project--save-session (project)
  "Save the list of files open in PROJECT to its session file."
  (when project
    (let ((files (delq nil (mapcar #'buffer-file-name
                                   (project-buffers project)))))
      (with-temp-file (my-project--session-file (project-root project))
        (prin1 files (current-buffer))))))

(defun my-project--restore-session (root)
  "Reopen the files previously saved for the project at ROOT."
  (let ((file (my-project--session-file root)))
    (when (file-exists-p file)
      (dolist (f (with-temp-buffer
                   (insert-file-contents file)
                   (read (current-buffer))))
        (when (file-exists-p f)
          (find-file-noselect f))))))

(defun my-project-save-current-session ()
  "Save the current project's session (used on `kill-emacs-hook')."
  (my-project--save-session (project-current nil)))

;; `project-switch-project' (C-x p p) is the single switch point: save
;; the session of the project being left, restore the one being entered.
(define-advice project-switch-project
    (:before (&rest _) my-project-save-session)
  (my-project--save-session (project-current nil)))

(define-advice project-switch-project
    (:after (dir &rest _) my-project-restore-session)
  (my-project--restore-session dir))

;; Also save the current project's session when Emacs exits.
(add-hook 'kill-emacs-hook #'my-project-save-current-session)

;; Automatically remember projects when a file is visited.
(add-hook 'find-file-hook
          (lambda ()
            (when-let ((proj (project-current nil)))
              (project-remember-project proj t))))

;;; Startup dashboard
;; Replace the default splash screen with recent files (via recentf)
;; and the known-projects list maintained by project.el.

(setq inhibit-startup-screen t)

(use-package dashboard
  :config
  (setq dashboard-items '((recents  . 10)
                          (projects . 10))
        dashboard-projects-backend 'project-el
        dashboard-projects-switch-function #'project-switch-project
        dashboard-center-content t
        dashboard-icon-type 'nerd-icons
        dashboard-set-heading-icons t
        dashboard-set-file-icons t
        dashboard-startup-banner 'official)
  ;; Show the dashboard on startup, including for emacsclient frames.
  (setq initial-buffer-choice
        (lambda () (get-buffer-create dashboard-buffer-name)))
  (dashboard-setup-startup-hook))
