;;; init-funcs.el --- funcs                          -*- lexical-binding: t; -*-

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

;;; Code:

(defun smart-bol (arg)
  "Move point back to indentation of beginning of line.

Move point to the first non-whitespace character on this line.
If point is already there, move to the beginning of the line.
Effectively toggle between the first non-whitespace character and
the beginning of the line.

If ARG is not nil or 1, move forward ARG - 1 lines first.  If
point reaches the beginning or end of the buffer, stop there."
  (interactive "^p")
  (setq arg (or arg 1))

  (when (/= arg 1)
    (let ((line-move-visual nil))
      (forward-line (1- arg))))

  (let ((orig-point (point)))
    (back-to-indentation)
    (when (= orig-point (point))
      (move-beginning-of-line 1))))

(defun open-init-file ()
  "Open ~/.emacs.d/init.el."
  (interactive)
  (find-file "~/.emacs.d/init.el"))

(defalias 'zsh (lambda () (interactive) (find-file "~/.zshrc")))

(defun publish-hugo-posts-to-github-pages ()
  "Auto publish to github pages."
  (interactive)
  (org-hugo-export-wim-to-md t nil nil)
  (async-shell-command "sh ~/org/deploy.sh"))
(defalias 'hp 'publish-hugo-posts-to-github-pages)

(defun my-dired-find-file ()
  "Open buffer on another window."
  (interactive)
  (let ((filename (dired-get-filename nil t)))
    ;; first element of attributes represents is it a folder
    (if (car (file-attributes filename))
        (dired-find-alternate-file)
      (dired-find-file-other-window))))

(defun v-dired-up-directory ()
  "Goto up directory and resue buffer."
  (interactive)
  (find-alternate-file ".."))

;; Misc
(defun byte-compile-elpa ()
  "Compile packages in elpa directory. Useful if you switch Emacs versions."
  (interactive)
  (if (fboundp 'async-byte-recompile-directory)
      (async-byte-recompile-directory package-user-dir)
    (byte-recompile-directory package-user-dir 0 t)))

(defun byte-compile-site-lisp ()
  "Compile packages in site-lisp directory."
  (interactive)
  (let ((dir (locate-user-emacs-file "site-lisp")))
    (if (fboundp 'async-byte-recompile-directory)
        (async-byte-recompile-directory dir)
      (byte-recompile-directory dir 0 t))))

(defun native-compile-elpa ()
  "Native-compile packages in elpa directory."
  (interactive)
  (if (fboundp 'native-compile-async)
      (native-compile-async package-user-dir t)))

(defun native-compile-site-lisp ()
  "Native compile packages in site-lisp directory."
  (interactive)
  (let ((dir (locate-user-emacs-file "site-lisp")))
    (if (fboundp 'native-compile-async)
        (native-compile-async dir t))))

(defun org-haskell-highlight ()
  "Replace empty src block to haskell."
(interactive)
(save-excursion
  (goto-char (point-min))
  (while (re-search-forward "\\(#\\+begin_src\\) *$" nil t)
    (message (match-string 1))
    (replace-match (concat (match-string 1) " haskell")))))

(defun v-jump-to-http ()
  "Jump to related http file."
  (interactive)
  (when (string-suffix-p ".ts" (buffer-name))
    (xref-push-marker-stack)
    (let* ((name (replace-regexp-in-string (rx (zero-or-one (or "Svc" "Ctrl")) ".ts" eol) "" (buffer-name)))
           (http (concat name ".http")))
      (if (buffer-live-p (get-buffer http))
          (switch-to-buffer http)
        (find-file (f-join default-directory http))))))
(global-set-key (kbd "C-c j") 'v-jump-to-http)

;;
;; Convert parameters to destructured object
;;
(defun to_dest_obj ()
  "Convert parameters to destructured object."
  (interactive)
  (let* ((beg (progn
                (backward-up-list)
                (forward-char 1)
                (point)))
         (end (progn
                (up-list)
                (forward-char -1)
                (point)
                ))
         (params (buffer-substring beg end)))
    (goto-char beg)
    (delete-char (- end beg))
    (insert (format "{ %s }: { %s }"
                    (string-join (mapcar (lambda (s) (string-trim (car (split-string s ":")))) (split-string params ",")) ", ")
                    params
                    ))))

;; Network Proxy
(defun proxy-http-show ()
  "Show HTTP/HTTPS proxy."
  (interactive)
  (if url-proxy-services
      (message "Current HTTP proxy is `%s'" centaur-proxy)
    (message "No HTTP proxy")))

(defun proxy-http-enable ()
  "Enable HTTP/HTTPS proxy."
  (interactive)
  (setq url-proxy-services
        `(("http" . ,centaur-proxy)
          ("https" . ,centaur-proxy)
          ("no_proxy" . "^\\(localhost\\|192.168.*\\|10.*\\)")))
  (proxy-http-show))

(defun proxy-http-disable ()
  "Disable HTTP/HTTPS proxy."
  (interactive)
  (setq url-proxy-services nil)
  (proxy-http-show))

(defun proxy-http-toggle ()
  "Toggle HTTP/HTTPS proxy."
  (interactive)
  (if (bound-and-true-p url-proxy-services)
      (proxy-http-disable)
    (proxy-http-enable)))

(defun proxy-socks-show ()
  "Show SOCKS proxy."
  (interactive)
  (when (fboundp 'cadddr)                ; defined 25.2+
    (if (bound-and-true-p socks-noproxy)
        (message "Current SOCKS%d proxy is %s:%d"
                 (cadddr socks-server) (cadr socks-server) (caddr socks-server))
      (message "No SOCKS proxy"))))

(defun proxy-socks-enable ()
  "Enable SOCKS proxy."
  (interactive)
  (require 'socks)
  (setq url-gateway-method 'socks
        socks-noproxy '("localhost")
        socks-server '("Default server" "127.0.0.1" 7897 5))
  (proxy-socks-show))

(defun proxy-socks-disable ()
  "Disable SOCKS proxy."
  (interactive)
  (setq url-gateway-method 'native
        socks-noproxy nil)
  (proxy-socks-show))

(defun proxy-socks-toggle ()
  "Toggle SOCKS proxy."
  (interactive)
  (if (bound-and-true-p socks-noproxy)
      (proxy-socks-disable)
    (proxy-socks-enable)))

(proxy-socks-toggle)

(defun my-shell-execute(cmd)
   (interactive "sShell command: ")
   (shell (get-buffer-create "my-shell-buf"))
   (process-send-string (get-buffer-process "my-shell-buf") (concat cmd "\n")))

(defun vritser/extract-var ()
  "Extract yasnippet variable name."
  (save-excursion
    (beginning-of-line)
    (kill-word 1)
    (delete-char 1))
  (yank))

(defun selected-region-or-symbol-at-point ()
  "Return the selected region text or symbol at point."
  (if (region-active-p)
      (buffer-substring-no-properties (region-beginning) (region-end))
    (thing-at-point 'symbol t)))

;; UI

(defun childframe-workable-p ()
  "Whether childframe is workable."
  (and (>= emacs-major-version 26)
       (not noninteractive)
       (not emacs-basic-display)
       (or (display-graphic-p)
           (featurep 'tty-child-frames))
       (eq (frame-parameter (selected-frame) 'minibuffer) 't)
       (featurep 'childframe)))


;; Editing helpers
(defun v-newline ()
  "Newline and auto indent when match pairs."
  (interactive)
  (let ((break-open-pair (or (and (looking-back "{") (looking-at "}"))
                             (and (looking-back ">") (looking-at "<"))
                             (and (looking-back "(") (looking-at ")"))
                             (and (looking-back "\\[") (looking-at "\\]")))))
    (when break-open-pair
      (save-excursion
        (newline)
        (indent-for-tab-command)))
    (newline-and-indent)))

(defun v-smart-open-line ()
  "Smart open line."
  (interactive)
  (move-end-of-line nil)
  (newline-and-indent))

(defun v-down-2-lines ()
  "Jump out curly."
  (interactive)
  (forward-line)
  (move-end-of-line nil)
  (newline-and-indent))

(defun v-open-line-indent ()
  "Open line then indent."
  (interactive)
  (if (looking-at ".+")
      (progn
        (move-beginning-of-line nil)
        (newline)
        (forward-line -1))
    (save-excursion
      (newline)))

  (indent-according-to-mode))

(defalias 'lml 'list-matching-lines)

;; Keybindings
(global-set-key (kbd "M-i") 'beginning-of-defun)
(global-set-key (kbd "M-k") 'end-of-defun)

(global-set-key (kbd "C-j") 'v-smart-open-line)
(global-set-key (kbd "RET") 'v-newline)

(global-set-key [C-tab] #'(lambda ()
                                 (interactive)
                                 (switch-to-buffer (other-buffer))))

(global-set-key (kbd "M-j") 'capitalize-dwim)
;; imenu keymap
(global-set-key (kbd "M-m") 'consult-imenu)

;; avy keymap
(global-set-key (kbd "M-c") 'avy-goto-char-timer)
(global-set-key (kbd "M-l") 'avy-goto-line)

(global-set-key (kbd "s-g") 'magit-status)


(provide 'init-funcs)
;;; init-funcs.el ends here
