;;; init-ui.el --- Configure frames, windows and text display -*- lexical-binding: t; -*-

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
;; Global display settings.  The default font is set in early-init.el
;; before the first graphical frame is created.

;;; Code:

(eval-when-compile
  (require 'init-const))

(use-package nerd-icons)

;; Frame appearance
(tool-bar-mode 0)
(scroll-bar-mode 0)
(menu-bar-mode 0)
(fringe-mode 0)
(setq ring-bell-function 'ignore)

(add-to-list 'default-frame-alist '(ns-transparent-titlebar . t))
(add-to-list 'default-frame-alist '(ns-appearance . dark))

;; Avoid blank child frames in native macOS fullscreen.
(when sys/mac-x-p
  (add-hook 'window-setup-hook
            (lambda () (setq ns-use-native-fullscreen nil))))

(bind-keys ("C-<f11>" . toggle-frame-fullscreen)
           ("C-s-f" . toggle-frame-fullscreen)
           ("S-s-<return>" . toggle-frame-fullscreen)
           ("M-S-<return>" . toggle-frame-fullscreen))

;; Window placement
(setq help-window-select t)
(add-to-list 'display-buffer-alist '("*Help*" (display-buffer-at-bottom)))
(add-to-list 'display-buffer-alist '("*Buffer List*" (display-buffer-same-window)))

;; Scrolling
(when (display-graphic-p)
  (setq mouse-wheel-scroll-amount '(1 ((shift) . 1))))
(setq scroll-step 1
      scroll-conservatively 100000)

;; Text display
(setq-default prettify-symbols-unprettify-at-point 'right-edge)
(set-face-attribute 'font-lock-function-name-face nil
                    :height 180
                    :weight 'bold)

;; Parenthesis highlighting
(use-package paren
  :ensure nil
  :hook (after-init . show-paren-mode)
  :init (setq show-paren-when-point-inside-paren t
              show-paren-when-point-in-periphery t))

(use-package paren-face
  :init (setq paren-face-regexp "[][(){}]")
  :hook (after-init . global-paren-face-mode))

(provide 'init-ui)
;;; init-ui.el ends here
