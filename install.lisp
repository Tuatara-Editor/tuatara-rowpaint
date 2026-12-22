;;;; install.lisp --- The rowpaint package put in place: its painting each frame, its keys under C-c P.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Once loaded, the lines of a file's buffer are painted in the colours kept
;;;; for that file, and C-c P holds the painting commands in every mode of a
;;;; file's text: p paints, 1 to 9 paint with a numbered pair, c clears, C
;;;; clears every line, l lists the painted lines, m shows the manager and t
;;;; hides or shows them. The manager holds the work on files: copying the
;;;; colours out and reading them back, and a spreadsheet of a CSV.

(in-package #:rowpaint)

(defparameter *rowpaint-keys*
  (append '(("C-c P p" rowpaint-paint) ("C-c P c" rowpaint-clear) ("C-c P C" rowpaint-clear-all)
            ("C-c P l" rowpaint-list) ("C-c P m" rowpaint-manager) ("C-c P t" rowpaint-toggle))
          (loop for digit from 1 to 9 collect (list (format nil "C-c P ~d" digit) 'rowpaint-paint-preset)))
  "The keys of rowpaint's commands, bound in the keymap every mode of a file's
text starts from.")

(defparameter *rowpaint-manager-keys*
  '(("C-c t" rowpaint-manager-text) ("C-c g" rowpaint-manager-ground) ("C-c s" rowpaint-manager-set)
    ("C-c d" rowpaint-manager-drop) ("C-c o" rowpaint-manager-open) ("C-c e" rowpaint-manager-export)
    ("C-c i" rowpaint-import) ("C-c E" rowpaint-export-sheet) ("C-c k" rowpaint-manager-forget))
  "The keys of the rowpaint manager's commands, straight under C-c in its own
mode.")

(defun install-rowpaint ()
  "Have the lines of a file's buffer painted in their colours, over the syntax
colours and under selections and search matches, have colours from beside a
file judged again when a theme is put in force, have the colours of a file
saved changed kept under its new sum, have the manager drawn again before a
frame when a frame changed the colours, have colours set aside for a change
that could not be followed said, and bind the package's keys under C-c P in
fundamental-mode's keymap, which every mode takes its keys from, and the list
of painted lines' keys."
  (add-highlight-function 'rowpaint-highlights :lasting)
  (add-theme-function 'rowpaint-theme-put-in-force)
  (pushnew 'rowpaint-saved *after-save-functions*)
  (pushnew 'rowpaint-manager-tick *tick-functions*)
  (pushnew 'rowpaint-say-set-aside *tick-functions*)
  (define-keys (mode-keymap 'fundamental-mode) *rowpaint-keys*)
  (label-keys (mode-keymap 'fundamental-mode) '(("C-c P" "rowpaint")))
  (entry-list-keys 'rowpaint-list-mode "the list of painted lines (\\[rowpaint-list])")
  (entry-list-keys 'rowpaint-manager-mode "the rowpaint manager (\\[rowpaint-manager])" :kind :manager)
  (define-keys (mode-keymap 'rowpaint-manager-mode) *rowpaint-manager-keys*)
  (commands-for-mode 'rowpaint-manager-mode "the rowpaint manager (\\[rowpaint-manager])"
                     'rowpaint-manager-text 'rowpaint-manager-ground 'rowpaint-manager-set 'rowpaint-manager-drop
                     'rowpaint-manager-open 'rowpaint-manager-export 'rowpaint-manager-forget))

(install-rowpaint)
