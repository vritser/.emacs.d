;;; early-init.el --- Set the frame font and tune startup GC -*- lexical-binding: t; -*-

;; Copyright (C) 2026  vritser

;; Author: vritser <vritser@gmail.com>
;; Keywords: faces, convenience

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
;; Set the default font before Emacs creates the first graphical frame.
;; Loading the configuration allocates many short-lived objects.  Raise
;; the GC limits while Emacs starts, then restore practical limits once
;; startup is complete so normal garbage collection resumes.

;;; Code:

(add-to-list 'default-frame-alist '(font . "Monaco-16"))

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
