;;;; presets.lisp --- Numbered pairs of colours, painted with one key: the setting's, and a file's own.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; C-c P 1 to C-c P 9 paint with a pair of colours numbered 1 to 9. The pairs
;;;; are *rowpaint-presets*', but where a file has a pair of its own for a
;;;; digit (kept with its colours, so that a case's colour code travels with
;;;; them), that one is used instead.

(in-package #:rowpaint)

(define-package-setting *rowpaint-presets*
    '((1 "#ff0000" nil) (2 "#00ff00" nil) (3 "#ff9000" nil) (4 "#4d7dff" nil) (5 "#8000ff" nil)
      (6 "#f3f4f6" "#2c5484") (7 "#f3f4f6" "#7533bd") (8 "#000000" "#ffba00") (9 "#dadada" "#540b0c"))
  "The numbered pairs of colours \\[rowpaint-paint-preset] paints with, C-c P 1
to C-c P 9: a list of (DIGIT TEXT GROUND), DIGIT from 1 to 9, TEXT and GROUND
each written #RRGGBB, or NIL to leave that colour as the line has it. A digit
not in the list has no pair. A file's own pair for a digit (\\[rowpaint-manager])
is used in place of this one. As standard: bright red, green, orange, blue
and purple text on the window's own ground, made for a dark theme, each at
least 3:1 from a dark ground (green and orange read poorly on a white one);
then, from the Ao theme, white on blue, white on violet, black on amber, and
white on rust."
  :values "a list of (DIGIT TEXT GROUND), DIGIT 1 to 9, TEXT and GROUND #RRGGBB or NIL")

(defun rowpaint-digit-p (object)
  "True when OBJECT is a digit a pair of colours may be numbered with: 1 to 9."
  (and (integerp object) (<= 1 object 9)))

(defun rowpaint-presets-read (value)
  "The pairs VALUE, a value of *ROWPAINT-PRESETS*, gives: a table from each
digit to (FG . BG), each #rrggbb or NIL; and a list of words saying what is
wrong with it, a second value, NIL when nothing is. A value with anything
wrong is used for no pair at all."
  (let ((table (make-hash-table)) (faults '()))
    (if (not (listp value))
        (push "it is not a list" faults)
        (dolist (entry value)
          (let ((fault
                  (cond ((not (and (consp entry) (= 3 (length entry))))
                         (format nil "~s is not (DIGIT TEXT GROUND)" entry))
                        ((not (rowpaint-digit-p (first entry)))
                         (format nil "~s: ~s is not a digit from 1 to 9" entry (first entry)))
                        ((gethash (first entry) table)
                         (format nil "~d is given twice" (first entry)))
                        ((notevery (lambda (colour) (or (null colour) (rowpaint-colour colour))) (rest entry))
                         (format nil "~s: a colour is written #RRGGBB, or NIL" entry))
                        ((not (or (second entry) (third entry)))
                         (format nil "~s gives no colour" entry)))))
            (if fault
                (push fault faults)
                (setf (gethash (first entry) table)
                      (cons (and (second entry) (rowpaint-colour (second entry)))
                            (and (third entry) (rowpaint-colour (third entry)))))))))
    (values table (nreverse faults))))

(defvar *rowpaint-presets-read* nil
  "The last value of *ROWPAINT-PRESETS* read and what ROWPAINT-PRESETS-READ
gave for it, as (VALUE TABLE FAULTS).")

(defun rowpaint-presets ()
  "The pairs *ROWPAINT-PRESETS* gives and the words saying what is wrong with
it, as ROWPAINT-PRESETS-READ gives them: read again only when the setting has
changed since it was last read. Complexity: O(1) while it has not changed."
  (let ((value *rowpaint-presets*)
        (read *rowpaint-presets-read*))
    (unless (and read (equal (first read) value))
      (setf read (multiple-value-call #'list (copy-tree value) (rowpaint-presets-read value))
            *rowpaint-presets-read* read))
    (values (second read) (third read))))

(defun rowpaint-presets-fault ()
  "Words saying what is wrong with *ROWPAINT-PRESETS*, or NIL when nothing is."
  (let ((faults (nth-value 1 (rowpaint-presets))))
    (and faults (format nil "*rowpaint-presets* is not used: ~{~a~^; ~}" faults))))

(defun rowpaint-pairs-pair (pairs digit)
  "The pair of colours DIGIT paints with for a file whose own pairs are PAIRS (a
table from each digit to (FG . BG), or NIL), (FG . BG), as three values: the
pair, or NIL when there is none; where it comes from, :FILE for the file's own
or :SETTING for *ROWPAINT-PRESETS*; and, when the setting is wrong, the words
saying so, the pair then NIL."
  (let ((own (and pairs (gethash digit pairs))))
    (if own
        (values own :file nil)
        (let ((fault (rowpaint-presets-fault)))
          (if fault
              (values nil :setting fault)
              (values (gethash digit (rowpaint-presets)) :setting nil))))))

(defun rowpaint-pair (state digit)
  "The pair of colours DIGIT paints with for the file of STATE, as
ROWPAINT-PAIRS-PAIR gives it for the file's own pairs."
  (rowpaint-pairs-pair (and (rowpaint-state-p state) (rowpaint-state-pairs state)) digit))

(defun rowpaint-command-digit ()
  "The digit the command running now was asked for: the last key that ran it
when that is a digit from 1 to 9 (C-c P 3), else its prefix argument when that
is one (C-u 3 M-x); NIL otherwise."
  (let* ((keys (this-command-keys))
         (last (and keys (plusp (length keys)) (char keys (1- (length keys)))))
         (alone (or (= 1 (length (or keys ""))) (and keys (> (length keys) 1)
                                                     (char= #\Space (char keys (- (length keys) 2)))))))
    (cond ((and last alone (char<= #\1 last #\9)) (- (char-code last) (char-code #\0)))
          ((rowpaint-digit-p (prefix-argument)) (prefix-argument)))))

(defun rowpaint-read-digit (prompt)
  "Ask with PROMPT in the minibuffer for a digit from 1 to 9; refused, said,
when the answer is not one."
  (let* ((text (string-trim " " (read-string prompt)))
         (digit (whole-number text :digits-only t :most-digits 1)))
    (if (rowpaint-digit-p digit) digit (refuse "~a is not a digit from 1 to 9" text))))

(defun rowpaint-pair-words (pair)
  "PAIR, (FG . BG), in words: #ffffff on #aa0000, a colour left as the line has
it said so."
  (format nil "~a on ~a" (or (car pair) "the line's text") (or (cdr pair) "the line's ground")))
