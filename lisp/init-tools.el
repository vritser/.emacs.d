;;; init-tools.el ---                                -*- lexical-binding: t; -*-

;; Copyright (C) 2020  vritser

;; Author: vritser <vritser@gmail.com>
;; Keywords: tools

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

;;; Requires:

(require 'init-const)

;;; Code:

;; `navicat' and `clutch' are local checkouts without generated autoloads.
;; Declare their entry points here so they load on first use instead of
;; during every startup.
(autoload 'navicat-mode "navicat" "Major mode for editing Navicat files." t)
(add-to-list 'auto-mode-alist '("\\.nav\\'" . navicat-mode))

(autoload 'clutch-mode "clutch" "Major mode for interactive database queries." t)
(autoload 'clutch-query-console "clutch" nil t)
(autoload 'clutch-switch-console "clutch" nil t)
(autoload 'clutch-connect "clutch" nil t)
(autoload 'clutch-repl "clutch" nil t)
(autoload 'clutch-debug-mode "clutch" nil t)
(autoload 'clutch-refresh-schema "clutch" nil t)
(autoload 'clutch-switch-database "clutch" nil t)
(autoload 'clutch-switch-schema "clutch" nil t)
(autoload 'clutch-execute-dwim "clutch" nil t)
(autoload 'clutch-execute-region "clutch" nil t)
(autoload 'clutch-execute-buffer "clutch" nil t)
(autoload 'clutch-copy-context-for-agent "clutch" nil t)
(autoload 'clutch-prepare-ssh-host "clutch" nil t)
(autoload 'clutch-jdbc-ensure-agent "clutch-db-jdbc" nil t)
(add-to-list 'auto-mode-alist '("\\.mysql\\'" . clutch-mode))

(use-package restclient
  :mode ("\\.http\\'" . restclient-mode))

(with-eval-after-load 'navicat
  (add-to-list 'auto-mode-alist '("\\.nav\\'" . navicat-mode))
  (add-hook 'navicat-mode-hook 'sqlup-mode)
  (setq navicat-db-host "47.94.37.100"
        navicat-db-port "20617"
        navicat-db-user "root"
        navicat-db-passwd "qweQWE!@#"))

(use-package youdao-dictionary
  :commands youdao-dictionary-play-voice-of-current-word
  :bind (("C-c y" . my-youdao-search-at-point)
         ("C-c Y" . youdao-dictionary-search-at-point))
  :init
  (setq url-automatic-caching t
        youdao-dictionary-use-chinese-word-segmentation t) ; 中文分词

  (defun my-youdao-search-at-point ()
    "Search word at point and display result with `posframe', `pos-tip', or buffer."
    (interactive)
    (if (display-graphic-p)
        (if emacs/>=26p
            (youdao-dictionary-search-at-point-posframe)
        (youdao-dictionary-search-at-point-tooltip))
      (youdao-dictionary-search-at-point))))

(use-package visual-regexp)

(provide 'init-tools)
;;; init-tools.el ends here
