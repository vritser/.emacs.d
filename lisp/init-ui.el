;;; init-ui.el ---                                   -*- lexical-binding: t; -*-

;; Copyright (C) 2020  vritser

;; Author: vritser <vritser@gmail.com>
;; Keywords: faces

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

;;; Code:

(use-package doom-themes
  :init (load-theme 'doom-one))

(use-package nerd-icons)

;; Hiden bars
(tool-bar-mode 0)
(scroll-bar-mode 0)
(menu-bar-mode 0)

;; Remove the left and right fringes (including wrap-arrow indicators).
(fringe-mode 0)

;; Turn off alarms completely
(setq ring-bell-function 'ignore)

;; Set
(set-face-attribute 'default nil
		    :height 160
		    :family "Monaco"
		    :weight 'normal
		    :width 'normal)


(add-to-list 'default-frame-alist '(ns-transparent-titlebar . t))
(add-to-list 'default-frame-alist '(ns-appearance . dark))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Compilation mode
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(set-face-attribute 'font-lock-function-name-face nil
                    :height 180
                    :weight 'bold)

(provide 'init-ui)
;;; init-ui.el ends here
