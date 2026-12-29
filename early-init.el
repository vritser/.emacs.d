;;; early-init.el --- Startup GC tuning -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Loading the configuration allocates many short-lived objects.  Raise
;; the GC limits while Emacs starts, then restore practical limits once
;; startup is complete so normal garbage collection resumes.

;;; Code:

(defconst my/gc-cons-threshold-after-startup (* 64 1024 1024)
  "GC consing threshold restored after Emacs finishes starting.")

(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 1.0)

(defun my/restore-gc-after-startup ()
  "Restore normal GC limits after Emacs finishes starting."
  (setq gc-cons-threshold my/gc-cons-threshold-after-startup
        gc-cons-percentage 0.1)
  (garbage-collect))

(add-hook 'emacs-startup-hook #'my/restore-gc-after-startup)

(provide 'early-init)
;;; early-init.el ends here
