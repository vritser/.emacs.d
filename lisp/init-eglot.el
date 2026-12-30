;;; init-eglot.el --- Configure built-in Eglot. -*- lexical-binding: t; -*-

;; Copyright (C) 2026  vritser

;; Author: vritser <vritser@gmail.com>
;; Keywords: languages, tools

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
;; Start Eglot for selected languages using its built-in server choices.
;; Other languages and remote files can be connected with M-x eglot.

;;; Code:

(eval-when-compile
  (require 'init-custom))

(defun my-eglot-ensure ()
  "Start Eglot for file buffers, skipping remote files by default."
  (when (and buffer-file-name
             (or centaur-eglot-enable-remote
                 (not (file-remote-p buffer-file-name))))
    (eglot-ensure)))

(defun my-eglot-format-on-save ()
  "Format the buffer if its mode and current server allow it."
  (when (and (eglot-managed-p)
             (not (apply #'derived-mode-p centaur-lsp-format-on-save-ignore-modes))
             (eglot-current-server)
             (eglot-server-capable :documentFormattingProvider))
    (eglot-format-buffer)))

(defun my-eglot--update-format-on-save ()
  "Keep the buffer-local save hook in sync with Eglot."
  (if (eglot-managed-p)
      (add-hook 'before-save-hook #'my-eglot-format-on-save t t)
    (remove-hook 'before-save-hook #'my-eglot-format-on-save t)))

(use-package eglot
  :ensure nil
  :defer t
  :functions (eglot-managed-p eglot-current-server
              eglot-server-capable eglot-format-buffer)
  :hook (((go-mode go-ts-mode js-mode js-ts-mode
           typescript-mode typescript-ts-mode tsx-ts-mode scala-mode)
          . my-eglot-ensure)
         (eglot-managed-mode . my-eglot--update-format-on-save))
  :bind (:map eglot-mode-map
              ("M-RET" . eglot-code-actions)
              ("C-c C-d" . eldoc))
  :init
  (setq read-process-output-max (* 1024 1024)
        eglot-autoshutdown t))

(provide 'init-eglot)
;;; init-eglot.el ends here
