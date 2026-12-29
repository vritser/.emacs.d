;;; init-modeline.el --- Lightweight native mode line -*- lexical-binding: t; -*-

;; Copyright (C) 2026  vritser

;; Author: vritser <vritser@gmail.com>
;; Keywords: convenience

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
;; A compact mode line built only from native Emacs faces and constructs.
;; Buffer state, major mode, process and VC information are rendered in
;; one lightweight prefix function.  Native `mode-line-position' and
;; `mode-line-misc-info' stay in `mode-line-format', so cursor position,
;; window-specific data and mouse menus keep working as usual.
;;
;; Colors are reused from Doom: when a Doom theme is active the palette is
;; read from its own `doom-color' entries; otherwise light and dark frames
;; fall back to the Doom One Light and Doom One palettes.  The specs are
;; installed as face overrides for both background modes, so enabling or
;; disabling a theme recalculates them automatically without a timer.
;;
;; Set `my/modeline-minimal t' before startup to hide every optional
;; field.  It can also be toggled with `my/modeline-toggle-minimal',
;; which updates the mode line immediately.

;;; Code:

(declare-function doom-color "doom-themes" (name &optional type))

(defgroup my/modeline nil
  "Lightweight native mode line."
  :group 'convenience
  :prefix "my/modeline-")

(defcustom my/modeline-minimal nil
  "Non-nil means show only the most essential mode-line fields.
When enabled, only the Xah state color block, buffer name, modification state
and major mode are shown; VC, process and read-only indicators are
hidden.  This variable is read when the mode line is rendered, so
changing it takes effect immediately."
  :type 'boolean
  :group 'my/modeline)

(defface my/modeline-buffer-active
  '((t :foreground "#51afef" :weight bold))
  "Face for the buffer name in the selected window's mode line."
  :group 'my/modeline)

(defface my/modeline-buffer-inactive
  '((t :foreground "#5B6268" :weight bold))
  "Face for the buffer name in an inactive window's mode line."
  :group 'my/modeline)

(defface my/modeline-mode-active
  '((t :foreground "#ECBE7B" :weight semi-bold))
  "Face for the major mode name in the selected window's mode line."
  :group 'my/modeline)

(defface my/modeline-mode-inactive
  '((t :foreground "#5B6268" :weight semi-bold))
  "Face for the major mode name in an inactive window's mode line."
  :group 'my/modeline)

(defface my/modeline-command
  '((t :background "#ff6c6b"))
  "Face supplying the red Xah Fly Keys command-state color block."
  :group 'my/modeline)

(defface my/modeline-insert
  '((t :background "#98be65"))
  "Face supplying the green Xah Fly Keys insert-state color block."
  :group 'my/modeline)

(defface my/modeline-pill-inactive
  '((t :background "#3f444a"))
  "Face supplying the muted state color block in an inactive window."
  :group 'my/modeline)

(defface my/modeline-modified
  '((t :foreground "#ECBE7B" :weight bold))
  "Face for the modified/read-only indicator in the active window."
  :group 'my/modeline)

(defface my/modeline-vc-active
  '((t :foreground "#98be65" :weight semi-bold))
  "Face for the version-control branch in the selected window."
  :group 'my/modeline)

(defface my/modeline-vc-inactive
  '((t :foreground "#5B6268"))
  "Face for the version-control branch in an inactive window."
  :group 'my/modeline)

(defconst my/modeline--state-block
  (propertize " " 'display '(space :width (4)))
  "Thin four-pixel bar for the Xah Fly Keys state indicator.
Its face supplies the background color; the stretch space keeps the bar
narrow like Doom's modeline indicator instead of occupying a whole cell.")

(defun my/modeline--trim (string)
  "Remove leading and trailing whitespace from STRING.
Return a new string that keeps STRING's text properties."
  (when (string-match "\\`[ \t\n]+" string)
    (setq string (substring string (match-end 0))))
  (when (string-match "[ \t\n]+\\'" string)
    (setq string (substring string 0 (match-beginning 0))))
  string)

(defun my/modeline--add-face (string face)
  "Return a copy of STRING with FACE added as a fallback face.
Faces already present in STRING keep their precedence."
  (let ((copy (copy-sequence string)))
    (add-face-text-property 0 (length copy) face t copy)
    copy))

(defun my/modeline--squeeze-spaces (string)
  "Trim STRING and collapse each run of whitespace to a single space.
Keep the first character of every run, so text properties survive."
  (let* ((string (my/modeline--trim string))
         (length (length string))
         (index 0)
         (start 0)
         parts)
    (while (< index length)
      (if (memq (aref string index) '(?\s ?\t ?\n))
          (progn
            (push (substring string start index) parts)
            (push (substring string index (1+ index)) parts)
            (while (and (< (1+ index) length)
                        (memq (aref string (1+ index)) '(?\s ?\t ?\n)))
              (setq index (1+ index)))
            (setq start (1+ index))
            (setq index (1+ index)))
        (setq index (1+ index))))
    (push (substring string start) parts)
    (apply #'concat (nreverse parts))))

(defun my/modeline--trim-dsh-segment (segment)
  "Give DSH mode-line SEGMENT one plain leading gap and no outer padding.
DSH normally pads both edges with spaces for its own layout.  Its
interior display-bearing spaces stay untouched because they render icons."
  (if (not (stringp segment))
      segment
    (let ((trimmed (my/modeline--trim segment)))
      (if (string-empty-p trimmed)
          ""
        (concat " " trimmed)))))

(defun my/modeline--install-dsh-trim ()
  "Normalize outer padding of the DSH segment in the native mode line."
  (when (fboundp 'dsh-emacs-modeline--doom-segment)
    (unless (advice-member-p #'my/modeline--trim-dsh-segment
                             'dsh-emacs-modeline--doom-segment)
      (advice-add 'dsh-emacs-modeline--doom-segment :filter-return
                  #'my/modeline--trim-dsh-segment))))

(my/modeline--install-dsh-trim)
(with-eval-after-load 'dsh-emacs-modeline
  (my/modeline--install-dsh-trim))

(defun my/modeline--prefix ()
  "Return the propertized mode-line prefix for the current buffer.
The order is state bar, buffer identity, native position, native major
mode, process, then VC.  Position and mode strings are rendered by
Emacs's native formatters inside this prefix so position follows the
buffer directly.  A single trailing gap is left for native tail fields."
  (let* ((active (mode-line-window-selected-p))
         (xah-p (bound-and-true-p xah-fly-keys))
         (insert-p (bound-and-true-p xah-fly-insert-state-p))
         (name-face (if active
                        'my/modeline-buffer-active
                      'my/modeline-buffer-inactive))
         (mode-face (if active
                        'my/modeline-mode-active
                      'my/modeline-mode-inactive))
         (vc-face (if active
                      'my/modeline-vc-active
                    'my/modeline-vc-inactive))
         (state-face (if active
                         (if insert-p 'my/modeline-insert 'my/modeline-command)
                       'my/modeline-pill-inactive))
         (position-string
          (my/modeline--squeeze-spaces
           (format-mode-line 'mode-line-position nil nil (current-buffer))))
         (mode-string (my/modeline--trim
                       (format-mode-line 'mode-name nil nil (current-buffer))))
         (process-string (my/modeline--trim
                          (format-mode-line 'mode-line-process nil nil (current-buffer))))
         (vc-string (my/modeline--trim
                     (format-mode-line '((vc-mode vc-mode)) nil nil (current-buffer))))
         (parts nil))
    ;; A thin state bar sits flush left like a powerline indicator.
    (when xah-p
      (push (propertize my/modeline--state-block
                        'face state-face
                        'help-echo (if insert-p
                                       "Xah Fly Keys: insert state"
                                     "Xah Fly Keys: command state"))
            parts))
    ;; Uncolored gap between the state bar (or window edge) and buffer name.
    (push " " parts)
    ;; Buffer identity and modification/read-only markers.
    (push (propertize (or (buffer-name) "") 'face name-face) parts)
    (when (buffer-modified-p)
      (push " " parts)
      (push (if active
                (propertize "●" 'face 'my/modeline-modified)
              "●")
            parts))
    (unless (or my/modeline-minimal (buffer-modified-p))
      (when buffer-read-only
        (push " " parts)
        (push (if active
                  (propertize "RO" 'face 'my/modeline-modified)
                "RO")
              parts)))
    ;; Position directly after the buffer name and its state markers.
    (unless (string-empty-p position-string)
      (push " " parts)
      (push position-string parts))
    ;; Major mode and optional process/VC context, one space apart.
    (unless (string-empty-p mode-string)
      (push " " parts)
      (push (my/modeline--add-face mode-string mode-face) parts))
    (unless my/modeline-minimal
      (unless (string-empty-p process-string)
        (push " " parts)
        (push process-string parts))
      (unless (string-empty-p vc-string)
        (push " " parts)
        (push (my/modeline--add-face vc-string vc-face) parts)))
    (apply #'concat (nreverse parts))))

(defun my/modeline--refresh-dsh-mode-lines ()
  "Rebuild existing DSH buffer-local mode lines from the current default.
DSH snapshots the default format when a chat buffer starts.  Re-splice
it after a format change so live buffers keep their activity segment."
  (when (fboundp 'dsh-emacs-modeline--splice)
    (let ((base (default-value 'mode-line-format)))
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when (and (local-variable-p 'mode-line-format)
                     (derived-mode-p 'dsh-emacs-mode))
            (setq-local mode-line-format (dsh-emacs-modeline--splice base))
            (force-mode-line-update t)))))))

(defun my/modeline-use ()
  "Install `my/modeline--prefix' as the default mode line.
Keep the prefix as the first element: dsh-emacs splices its status
segments right after it when `mode-line-modes' is absent.  The native
position is already inside the prefix, directly after the buffer name."
  (setq-default mode-line-format
                '((:eval (my/modeline--prefix))
                  "%e"
                  " "
                  mode-line-misc-info))
  (my/modeline--refresh-dsh-mode-lines))

(defun my/modeline-toggle-minimal ()
  "Toggle between the full and minimal native mode lines."
  (interactive)
  (setq my/modeline-minimal (not my/modeline-minimal))
  (force-mode-line-update t)
  (message "Mode line: %s" (if my/modeline-minimal "minimal" "full")))

(defconst my/modeline--light-palette
  '((mode-line-active
     :background "#e7e7e7" :foreground "#383a42" :weight normal :box nil)
    (mode-line-inactive
     :background "#e1e1e1" :foreground "#a190a7" :weight normal :box nil)
    (my/modeline-buffer-active :foreground "#4078f2" :weight bold)
    (my/modeline-buffer-inactive :foreground "#a190a7" :weight bold)
    (my/modeline-mode-active :foreground "#986801" :weight semi-bold)
    (my/modeline-mode-inactive :foreground "#a190a7" :weight semi-bold)
    (my/modeline-command :background "#e45649")
    (my/modeline-insert :background "#50a14f")
    (my/modeline-pill-inactive :background "#9ca0a4")
    (my/modeline-modified :foreground "#986801" :weight bold)
    (my/modeline-vc-active :foreground "#50a14f" :weight semi-bold)
    (my/modeline-vc-inactive :foreground "#a190a7"))
  "Mode-line attributes for light frames, from Doom One Light's palette.")

(defconst my/modeline--dark-palette
  '((mode-line-active
     :background "#1d2026" :foreground "#bbc2cf" :weight normal :box nil)
    (mode-line-inactive
     :background "#21242b" :foreground "#5B6268" :weight normal :box nil)
    (my/modeline-buffer-active :foreground "#51afef" :weight bold)
    (my/modeline-buffer-inactive :foreground "#5B6268" :weight bold)
    (my/modeline-mode-active :foreground "#ECBE7B" :weight semi-bold)
    (my/modeline-mode-inactive :foreground "#5B6268" :weight semi-bold)
    (my/modeline-command :background "#ff6c6b")
    (my/modeline-insert :background "#98be65")
    (my/modeline-pill-inactive :background "#3f444a")
    (my/modeline-modified :foreground "#ECBE7B" :weight bold)
    (my/modeline-vc-active :foreground "#98be65" :weight semi-bold)
    (my/modeline-vc-inactive :foreground "#5B6268"))
  "Mode-line attributes for dark frames, from Doom One's palette.")

(defun my/modeline--doom-theme-active-p ()
  "Return non-nil when an enabled Doom theme supplies a color palette."
  (and (fboundp 'doom-color)
       (bound-and-true-p doom-themes--colors)
       (seq-some (lambda (theme)
                   (string-prefix-p "doom-" (symbol-name theme)))
                 custom-enabled-themes)))

(defun my/modeline--doom-color (names)
  "Return the first usable color in NAMES from the active Doom palette.
Some themes use the symbol `unspecified' for a palette slot; skip such
values so the caller can try its next fallback."
  (catch 'found
    (dolist (name names)
      (let ((value (doom-color name)))
        (when (stringp value)
          (throw 'found value))))))

(defun my/modeline--doom-palette ()
  "Build the mode-line palette from the active Doom theme, if any.
Reuse the theme's own `doom-color' entries instead of keeping another
copy of its colors.  Return nil when no Doom theme is active or its
palette lacks one of the semantic colors used here."
  (when (my/modeline--doom-theme-active-p)
    (let ((bg (my/modeline--doom-color '(modeline-bg bg)))
          (fg (my/modeline--doom-color '(modeline-fg fg base8)))
          (bg-inactive (my/modeline--doom-color '(modeline-bg-inactive bg-alt)))
          (fg-alt (my/modeline--doom-color '(modeline-fg-alt fg-alt base5)))
          (blue (my/modeline--doom-color '(blue cyan)))
          (yellow (my/modeline--doom-color '(yellow orange)))
          (warning (my/modeline--doom-color '(warning yellow orange)))
          (red (my/modeline--doom-color '(red error)))
          (green (my/modeline--doom-color '(green success)))
          (base4 (my/modeline--doom-color '(base4 grey))))
      (when (and bg fg bg-inactive fg-alt blue yellow warning red green base4)
        `((mode-line-active
           :background ,bg :foreground ,fg :weight normal :box nil)
          (mode-line-inactive
           :background ,bg-inactive :foreground ,fg-alt
           :weight normal :box nil)
          (my/modeline-buffer-active :foreground ,blue :weight bold)
          (my/modeline-buffer-inactive :foreground ,fg-alt :weight bold)
          (my/modeline-mode-active :foreground ,yellow :weight semi-bold)
          (my/modeline-mode-inactive :foreground ,fg-alt :weight semi-bold)
          (my/modeline-command :background ,red)
          (my/modeline-insert :background ,green)
          (my/modeline-pill-inactive :background ,base4)
          (my/modeline-modified :foreground ,warning :weight bold)
          (my/modeline-vc-active :foreground ,green :weight semi-bold)
          (my/modeline-vc-inactive :foreground ,fg-alt))))))

(defun my/modeline--install-faces ()
  "Install the current mode-line face specs.
When a Doom theme is active, use the colors from its own palette.
Otherwise install Doom One Light and Doom One attributes keyed on the
frame background mode, so Emacs switches them when a theme is enabled or
disabled.  Built-in bar faces are included to keep the bar flat and
readable even when a theme contributes its own boxed mode line."
  (let ((doom-palette (my/modeline--doom-palette)))
    (if doom-palette
        (pcase-dolist (`(,face . ,attrs) doom-palette)
          (face-spec-set
           face
           `((((class color)) ,@attrs)
             (t ,@attrs))
           'face-override-spec))
      (pcase-dolist (`(,face . ,light-attrs) my/modeline--light-palette)
        (let ((dark-attrs (cdr (assq face my/modeline--dark-palette))))
          (unless dark-attrs
            (error "Missing dark mode-line palette for %s" face))
          (face-spec-set
           face
           `((((class color) (background light)) ,@light-attrs)
             (((class color) (background dark)) ,@dark-attrs)
             (t ,@light-attrs))
           'face-override-spec))))))

(defun my/modeline--refresh-faces (&optional _theme)
  "Reinstall the mode-line palettes after a theme change.
Emacs normally recalculates display-dependent face overrides by itself;
reinstalling them here also covers themes that snapshot or replace the
built-in mode-line faces when they are disabled."
  (my/modeline--install-faces)
  (force-mode-line-update t))

(my/modeline--install-faces)
(add-hook 'enable-theme-functions #'my/modeline--refresh-faces)
(add-hook 'disable-theme-functions #'my/modeline--refresh-faces)
(my/modeline-use)

(provide 'init-modeline)
;;; init-modeline.el ends here
