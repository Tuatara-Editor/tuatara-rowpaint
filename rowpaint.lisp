;;;; rowpaint.lisp --- The rowpaint package: lines of a file painted in colours of your own, kept by its sum.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;; Needs: Tuatara 0.90.74
;;;;
;;;; A package, not part of the editor: loaded by (load-package "rowpaint") in
;;;; the init file.
;;;;
;;;; Paint the lines of any file you open with a text colour and a ground of
;;;; your own, given as #RRGGBB, as a reader marks a page. The colours are kept
;;;; for you alone in Tuatara's state directory, in a file named by the file's
;;;; SHA-256 sum: a copy of the file anywhere has the same colours; edited in
;;;; the editor, they move with its lines and are kept under its new sum once it
;;;; is saved, and a file changed by another program has none. Nothing is ever
;;;; written beside the file. A file of colours beside it, NAME.rowpaint, is
;;;; read as data when the state directory has none. C-c P holds the painting
;;;; commands; the manager (C-c P m) holds the work on files, a spreadsheet of a
;;;; CSV among it.

(defpackage #:rowpaint
  (:use #:cl #:tuatara)
  (:documentation "Lines of a file painted in colours of your own, kept by the file's sum."))

(in-package #:rowpaint)

(dolist (file '("runs" "store" "presets" "paint" "commands" "manager" "sheets" "install"))
  (load-package-file (format nil "~a.lisp" file)))
