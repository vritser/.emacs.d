;;; init-env.el --- Share a shell environment with GUI Emacs. -*- lexical-binding: t; -*-

;; Copyright (C) 2026  vritser

;; Author: vritser <vritser@gmail.com>
;; Keywords: convenience, processes

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; The emacs-env-sync function in ~/.zshrc runs the following command
;; to capture the current shell environment on demand.
;;   `emacs -Q --batch -l ~/.emacs.d/lisp/init-env.el -f my/save-env'
;;
;; GUI Emacs reads the snapshot at startup.  Use M-x my/reload-env to
;; update an existing session without starting another shell.

;;; Code:

(defconst my/env--variables
  '("PATH" "MANPATH" "JAVA_HOME" "GOROOT" "GOPATH" "GOPROXY")
  "Environment variables shared between the shell and Emacs.")

(defconst my/env--file ".cache/env.eld"
  "Snapshot file relative to `user-emacs-directory'.")

(defun my/save-env ()
  "Save the selected shell variables from a clean batch Emacs."
  (let* ((file (locate-user-emacs-file my/env--file))
         (env (mapcar (lambda (name) (cons name (getenv name)))
                      my/env--variables)))
    (unless (length> (getenv "PATH") 0)
      (user-error "Cannot save an empty PATH"))
    (make-directory (file-name-directory file) t)
    ;; Publish a complete, owner-only snapshot in one rename.
    (let ((temp (make-temp-file (concat file ".") nil nil
                                (concat (prin1-to-string env) "\n"))))
      (unwind-protect
          (rename-file temp file t)
        (when (file-exists-p temp)
          (delete-file temp))))
    (message "Saved %s" file)))

(defun my/env--read (file)
  "Read and validate the environment data in FILE."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix)
          (read-circle nil)
          (remaining my/env--variables))
      (insert-file-contents file)
      (let ((env (read (current-buffer))))
        (skip-chars-forward " \t\r\n")
        (unless (and (eobp) (proper-list-p env)
                     (length> (cdr (assoc "PATH" env)) 0))
          (error "Invalid environment snapshot"))
        (dolist (entry env env)
          (unless (and (member (car-safe entry) remaining)
                       (or (null (cdr entry)) (stringp (cdr entry))))
            (error "Invalid or duplicate environment entry"))
          (setq remaining (remove (car entry) remaining)))))))

(defun my/reload-env ()
  "Load the shell snapshot for future subprocesses and executable lookup.
Keep the inherited environment if no snapshot has been saved yet."
  (interactive)
  (let ((file (locate-user-emacs-file my/env--file)))
    (if (file-readable-p file)
        (let* ((env (my/env--read file))
               ;; The shell already expanded PATH.  Keep literal dollar signs.
               (dirs (split-string (cdr (assoc "PATH" env)) path-separator t))
               (updated (copy-sequence (default-value 'process-environment))))
          ;; Build the new defaults without changing buffer-local overrides.
          (let ((process-environment updated))
            (dolist (entry env)
              (setenv (car entry) (cdr entry)))
            (setq updated process-environment))
          (setq-default process-environment updated
                        exec-path (append dirs (list exec-directory)))
          (when (called-interactively-p 'interactive)
            (message "Loaded %s" file)))
      (when (called-interactively-p 'interactive)
        (user-error "Run emacs-env-sync in your shell first")))))

(provide 'init-env)
;;; init-env.el ends here
