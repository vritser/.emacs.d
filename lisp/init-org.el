;;; init-org.el ---                                  -*- lexical-binding: t; -*-

;; Copyright (C) 2020  vritser

;; Author: vritser <vritser@gmail.com>
;; Keywords: tex, extensions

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

(use-package org
  :ensure nil
  :custom-face (org-ellipsis ((t (:foreground nil))))
  :bind
  ("C-c l" . org-store-link)
  ("C-c a" . org-agenda)
  ("C-c c" . org-capture)
  ("C-c b" . org-switchb)

  :hook ((org-mode . (lambda ()
                       "Beautify org symbols."
                       (push '("[ ]" . ?☐) prettify-symbols-alist)
                       (push '("[X]" . ?☑) prettify-symbols-alist)
                       (push '("[-]" . ?⛝) prettify-symbols-alist)

                       (push '("#+ARCHIVE:" . ?📦) prettify-symbols-alist)
                       (push '("#+AUTHOR:" . ?👤) prettify-symbols-alist)
                       (push '("#+CREATOR:" . ?💁) prettify-symbols-alist)
                       (push '("#+DATE:" . ?📆) prettify-symbols-alist)
                       (push '("#+DESCRIPTION:" . ?⸙) prettify-symbols-alist)
                       (push '("#+EMAIL:" . ?🖂) prettify-symbols-alist)
                       (push '("#+OPTIONS:" . ?⛭) prettify-symbols-alist)
                       (push '("#+SETUPFILE:" . ?⛮) prettify-symbols-alist)
                       (push '("#+TAGS:" . ?🏷) prettify-symbols-alist)
                       (push '("#+TITLE:" . ?🕮) prettify-symbols-alist)

                       (push '("#+BEGIN_SRC" . ?✎) prettify-symbols-alist)
                       (push '("#+END_SRC" . ?□) prettify-symbols-alist)
                       (push '("#+BEGIN_QUOTE" . ?») prettify-symbols-alist)
                       (push '("#+END_QUOTE" . ?«) prettify-symbols-alist)
                       (push '("#+HEADERS" . ?☰) prettify-symbols-alist)
                       (push '("#+RESULTS:" . ?💻) prettify-symbols-alist)

                       (prettify-symbols-mode 1)))

         (org-indent-mode . (lambda ()
                              (diminish 'org-indent-mode))))
  :init
  (setq org-log-done 'time
        org-use-speed-commands t
        org-confirm-babel-evaluate nil
        ;;       org-agenda-window-setup 'other-window
        org-todo-keywords
        '((sequence "TODO" "IN-PROGRESS" "REVIEW" "|" "DONE"))
        org-tags-column -80
        org-catch-invisible-edits 'smart
        org-startup-indented t
        org-ellipsis (if (char-displayable-p ?) "  " nil)
        org-edit-src-content-indentation 0
        org-agenda-files '("~/github/notebook/"))

  :config
  ;; These add-ons would pull in all of Org, so load them only once Org is
  ;; actually used.  Export backends are selected here, before `ox' loads.
  (require 'org-tempo)
  (require 'org-protocol)
  (add-to-list 'org-modules 'org-tempo)
  (add-to-list 'org-modules 'org-protocol)
  (add-to-list 'org-export-backends 'md)
  (add-to-list 'org-export-backends 'hugo)

  ;; Prettify UI
  (use-package org-bullets
    :hook (org-mode . org-bullets-mode))

  ;; Babel
  (setq org-src-fontify-natively t
        org-babel-python-command "python3")

  (defvar load-language-list '((emacs-lisp . t)
                               (python . t)
                               (js . t)
                               (java . t)
                               (plantuml . t)
                               (dot . t)
                               (shell . t)))

  (org-babel-do-load-languages 'org-babel-load-languages
                               load-language-list)

  ;; Table of contents
  (use-package toc-org
    :hook (org-mode . toc-org-mode))

  ;; Preview
  (use-package org-preview-html
    :diminish)

  (use-package ox-hugo
    :after ox)

  (defun v-org-hugo-new-subtree-post-capture-template ()
    "Returns `org-capture` template string for the new Hugo post."
    (let* ((title (read-from-minibuffer "Post Title: "))
           (fname (org-hugo-slug title)))
      (mapconcat #'identity `(
                              ,(concat "** TODO " title)
                              ":PROPERTIES:"
                              ,(concat ":EXPORT_FILE_NAME: " fname)
                              ":END:"
                              "%?\n")
                 "\n")))

  (setq-default org-capture-templates
                '(("t" "TODO" entry (file+headline "~/github/notebook/gtd.org" "Tasks")
                   "* TODO %?\n%i\n")

                  ("s" "Code Snippet" entry (file+headline "~/github/notebook/snippets.org" "Code Snippets")
                   "** %^{title}\n#+BEGIN_SRC %^{language}\n%?\n#+END_SRC ")

                  ("b" "Blog" entry (file+headline "~/github/notebook/blog.org" "Technical Blogs")
                   (function v-org-hugo-new-subtree-post-capture-template) :empty-lines-after 1)
                  ("p" "Protocol" entry (file+headline "~/github/notebook/notes.org" "Inbox")
                   "* [[%:link][%:description]] \n\n%u \n\n%i\n%?\n")
	                ("L" "Protocol Link" entry (file+headline "~/github/notebook/notes.org" "Inbox")
                   "* %?[[%:link][%:description]] \nCaptured On: %U\n")))

  )

(provide 'init-org)
;;; init-org.el ends here
