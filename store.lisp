;;;; store.lisp --- Where rowpaint keeps the colours of a file's lines, and how a file of colours is read.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The colours of a file are a state journal (Tuatara's) in the state
;;;; directory, under rowpaint/, named by the file's SHA-256 sum. Each change is
;;;; a line: + a line's number, its text colour and its ground, or - a line's
;;;; number to take its colours away; a colour is #rrggbb, or - for none. Lines
;;;; are numbered from 1, the first line of the file, whatever Tuatara is set to
;;;; show. A file of colours copied out, and one found beside the file, have
;;;; the same lines after a heading saying what they are and which file they
;;;; are for. Such a file comes from outside: it is read as data, within
;;;; bounds, and a line that makes no sense is passed over and counted.

(in-package #:rowpaint)

(defparameter *rowpaint-file-heading* "# tuatara-rowpaint 1"
  "The first line of a file of colours copied out, or put beside a file.")

(defparameter *rowpaint-file-most* (* 4 1024 1024)
  "The most octets a file of colours may hold to be read: one beside a file or
named to read from. A larger one is refused, said.")

(defparameter *rowpaint-file-lines-most* 200000
  "The most lines a file of colours may hold to be read. A file with more is
refused, said.")

(defparameter *rowpaint-line-most* 100000000000
  "The highest line number a colours file may name: one past it makes the line
it is on make no sense.")

(defparameter *rowpaint-least-contrast* 3
  "The least contrast (CONTRAST-RATIO) a line's text colour should have with its
ground: a pair of your own below it is painted all the same, and said; one
from a file beside the file or read in is made readable.")

(defparameter *rowpaint-journal-slack* 256
  "How many lines a journal of colours may hold beyond twice the painted lines it
leaves before it is written again with those alone.")

(defvar *rowpaint-directory* nil
  "The directory the colours of files are kept in, once found (ROWPAINT-DIRECTORY).")

(defun rowpaint-directory ()
  "The directory the colours of files are kept in, for you alone, in the state
directory: made the first time, then kept, so that the editor's thread finds
it without asking the file system again."
  (or *rowpaint-directory* (setf *rowpaint-directory* (private-state-directory "rowpaint/"))))

(defun rowpaint-journal-path (sum)
  "The path of the journal of the colours of the file whose SHA-256 sum is SUM."
  (path-join (rowpaint-directory) sum))

(defvar *rowpaint-export-directory* nil
  "The directory files of colours are copied out to at first, once found (ROWPAINT-EXPORT-DIRECTORY).")

(defun rowpaint-export-directory ()
  "The directory files of colours are copied out to at first, apart from the
journals, for you alone, in the state directory: made the first time, in the
background as a file is looked at, then kept."
  (or *rowpaint-export-directory* (setf *rowpaint-export-directory* (private-state-directory "rowpaint/exports/"))))

(defun rowpaint-table-copy (table)
  "A copy of TABLE, a file's colours or its pairs, made on the editor's thread
for work in the background to read while the editor changes the original.
Complexity: O(TABLE)."
  (let ((copy (make-hash-table :size (max 16 (hash-table-count table)))))
    (maphash (lambda (key value) (setf (gethash key copy) value)) table)
    copy))

(defun rowpaint-colour-counts (table)
  "How many lines of TABLE, a file's colours (ROWPAINT-REPLAY), are painted in
each pair of colours: a table from each (FG . BG) to the count. Goes once
through TABLE, so it is called in the background. Complexity: O(TABLE)."
  (let ((counts (make-hash-table :test 'equal)))
    (maphash (lambda (line colours) (declare (ignore line)) (incf (gethash colours counts 0))) table)
    counts))

(defun rowpaint-beside-path (path)
  "The path of the file of colours that may lie beside the file at PATH: its
name with .rowpaint after it. It is only ever read."
  (concatenate 'string (native path) ".rowpaint"))

(defun rowpaint-colour (text)
  "TEXT read as a colour, #RRGGBB in hexadecimal digits of either case: the
colour written #rrggbb, or NIL when TEXT is not one."
  (and (stringp text) (= 7 (length text)) (char= #\# (char text 0))
       (every (lambda (c) (< (char-code c) 128)) text)
       (colour-hex (colour-components text))))

(defun rowpaint-paint-line (line fg bg)
  "The journal's line painting LINE (from 0) with the text colour FG and the
ground BG, each #rrggbb or NIL for none, without its line end: +, its number
from 1 and the two, apart by tabs."
  (format nil "+~c~d~c~a~c~a" #\Tab (1+ line) #\Tab (or fg "-") #\Tab (or bg "-")))

(defun rowpaint-clear-line (line)
  "The journal's line taking away the colours of LINE (from 0), without its
line end: -, a tab and its number from 1."
  (format nil "-~c~d" #\Tab (1+ line)))

(defun rowpaint-pair-line (digit fg bg)
  "The journal's line giving this file's own pair of colours for DIGIT (1 to
9), the text colour FG and the ground BG, each #rrggbb or NIL to leave it,
without its line end: =, the digit and the two, apart by tabs. With FG and BG
both NIL, the line takes the file's pair for DIGIT away: = and the digit."
  (if (or fg bg)
      (format nil "=~c~d~c~a~c~a" #\Tab digit #\Tab (or fg "-") #\Tab (or bg "-"))
      (format nil "=~c~d" #\Tab digit)))

(defun rowpaint-read-line (text)
  "What TEXT, a line of a journal or a file of colours, says, read as data: (:PAINT
LINE FG BG), LINE from 0 and FG and BG each #rrggbb or NIL; (:CLEAR LINE);
\(:PAIR DIGIT FG BG) or (:UNPAIR DIGIT) for the file's own pair of a digit; or
NIL when it makes no sense: not +, - or = and a tab, a number not of ASCII
digits alone or not from 1 to *ROWPAINT-LINE-MOST* (a digit from 1 to 9 for
=), a colour neither #rrggbb nor -, fields missing or too many, or longer than
64 characters in all."
  (when (<= 3 (length text) 64)
    (let* ((fields (uiop:split-string text :separator (string #\Tab)))
           (sign (first fields))
           (number (and (rest fields)
                        (whole-number (second fields) :most-digits 12 :digits-only t)))
           (most (if (string= sign "=") 9 *rowpaint-line-most*))
           (number (and number (<= 1 number most) number)))
      (when number
        (flet ((colour (field) (if (string= field "-") (values nil t) (values (rowpaint-colour field) nil))))
          (cond ((= 2 (length fields))
                 (cond ((string= sign "-") (list :clear (1- number)))
                       ((string= sign "=") (list :unpair number))))
                ((and (member sign '("+" "=") :test #'string=) (= 4 (length fields)))
                 (multiple-value-bind (fg no-fg) (colour (third fields))
                   (multiple-value-bind (bg no-bg) (colour (fourth fields))
                     (and (or fg no-fg) (or bg no-bg) (or fg bg)
                          (if (string= sign "+") (list :paint (1- number) fg bg) (list :pair number fg bg))))))))))))

(defun rowpaint-replay (lines)
  "The colours LINES, a journal's or a colours file's, leave: a table from each
line (from 0) to its colours, (FG . BG); how many of LINES made no sense, a
second value; and the file's own pairs of colours, a table from each digit to
\(FG . BG), a third. Both tables may be read on other threads than the one
changing them. A line beginning @ or # tells what the file is, and is
passed over. Complexity: O(LINES)."
  (let ((table (make-hash-table :synchronized t)) (pairs (make-hash-table :synchronized t)) (bad 0))
    (dolist (line lines)
      (unless (or (zerop (length line)) (char= (char line 0) #\@) (char= (char line 0) #\#))
        (let ((said (rowpaint-read-line line)))
          (case (first said)
            (:paint (setf (gethash (second said) table) (cons (third said) (fourth said))))
            (:clear (remhash (second said) table))
            (:pair (setf (gethash (second said) pairs) (cons (third said) (fourth said))))
            (:unpair (remhash (second said) pairs))
            (t (incf bad))))))
    (values table bad pairs)))

(defun rowpaint-table-lines (table &optional pairs)
  "The journal's lines giving each pair of PAIRS, the file's own pairs by digit,
then painting each line of TABLE (ROWPAINT-REPLAY), in order."
  (append (loop for digit from 1 to 9
                for pair = (and pairs (gethash digit pairs))
                when pair collect (rowpaint-pair-line digit (car pair) (cdr pair)))
          (loop for line in (sort (loop for line being the hash-keys of table collect line) #'<)
                for (fg . bg) = (gethash line table)
                collect (rowpaint-paint-line line fg bg))))

(defun rowpaint-live-lines (lines)
  "The lines a journal of colours whose lines are LINES is written again with
\(STATE-JOURNAL-COMPACT): one giving each of the file's own pairs, one
painting each line its colours paint."
  (multiple-value-bind (table bad pairs) (rowpaint-replay lines)
    (declare (ignore bad))
    (rowpaint-table-lines table pairs)))

(defun rowpaint-meta-line (path size sum)
  "The journal's line telling which file its colours are of: the @ line of kind
file (STATE-JOURNAL-META-LINE) with its name, its path, its SIZE, SUM and
now."
  (state-journal-meta-line "file" (list (native-file-name path) (native path) size sum (get-universal-time))))

(defun rowpaint-file-text (table sum name &optional pairs)
  "The text of a file of colours holding TABLE and PAIRS (ROWPAINT-REPLAY) for
the file whose SHA-256 sum is SUM and whose name is NAME (COPIED-OUT-TEXT): the
heading, lines beginning # with the sum and the name, then a line giving each
of its own pairs and a line painting each line."
  (copied-out-text *rowpaint-file-heading* (list (cons "sha256" sum) (cons "file" name))
                   (rowpaint-table-lines table pairs)))

(defun rowpaint-read-file (path)
  "What the file of colours at PATH holds, read as data (READ-COPIED-OUT-FILE):
the SHA-256 sum of the file it is for, a table of its colours, how many of its
lines made no sense and a table of its own pairs of colours by digit. NIL and
the words saying why when it is not there, is a symbolic link or no regular
file, holds more than *ROWPAINT-FILE-MOST* octets or *ROWPAINT-FILE-LINES-MOST*
lines, or is not a file of colours: no heading, or no sum. Reads the whole
file, so it is called in the background."
  (multiple-value-bind (fields lines)
      (read-copied-out-file path *rowpaint-file-heading* :most-octets *rowpaint-file-most*
                                                        :most-lines *rowpaint-file-lines-most*)
    (let ((sum (cdr (assoc "sha256" fields :test #'string=))))
      (cond ((null fields)
             (values nil (if (stringp lines) lines (format nil "~a is not a file of colours" (native-file-name path)))))
            ((not (sha256-hex-p sum)) (values nil (format nil "~a is not a file of colours" (native-file-name path))))
            (t (multiple-value-bind (table bad pairs) (rowpaint-replay lines)
                 (values sum table bad pairs)))))))

(defun rowpaint-make-readable (table pairs)
  "Make readable, in place, each pair of colours of TABLE and PAIRS (a file's
lines and its own pairs, from outside) whose text colour and ground stand
less than *ROWPAINT-LEAST-CONTRAST* apart, a colour left out taken as the
window's: its ground kept, its text drawn in the window's text or ground
colour, whichever reads better on it (READABLE-TEXT-COLOUR), as the terminal
draws a program's unreadable text. How many were made so. Complexity: O(the
pairs)."
  (let ((made 0)
        (text (face-attribute :default :fg))
        (paper (face-attribute :default :bg)))
    (flet ((mend (key colours table)
             (let* ((fg (or (car colours) text)) (bg (or (cdr colours) paper))
                    (ratio (and fg bg (contrast-ratio fg bg))))
               (when (and ratio (< ratio *rowpaint-least-contrast*))
                 (let ((readable (and bg (colour-hex (readable-text-colour bg)))))
                   (when readable
                     (setf (gethash key table) (cons readable (cdr colours)))
                     (incf made)))))))
      (dolist (each (list table pairs))
        (loop for (key . colours) in (loop for k being the hash-keys of each using (hash-value v) collect (cons k v))
              do (mend key colours each))))
    made))

(defun rowpaint-read-colours (path sum)
  "The colours kept for the file at PATH, whose SHA-256 sum is SUM: those of its
journal in the state directory when it has one (written again shorter first
when it has grown long), else those of the file of colours beside it when that
is for this very file (STATE-JOURNAL-OR-BESIDE). Five values: a table of the
colours (ROWPAINT-REPLAY), where they came from (:STATE, :BESIDE or NIL for
none), how many lines made no sense, words about the file beside it when it
was passed over, and the file's own pairs of colours by digit, from the same
place. Reads files, so it is called in the background."
  (let ((journal (rowpaint-journal-path sum)))
    (multiple-value-bind (lines source note)
        (state-journal-or-beside journal (rowpaint-beside-path path) *rowpaint-file-heading* sum
                                 :most-octets *rowpaint-file-most* :most-lines *rowpaint-file-lines-most*)
      (when (and (eq source :state) (> (length lines) *rowpaint-journal-slack*)
                 (state-journal-compact journal #'rowpaint-live-lines :slack *rowpaint-journal-slack*))
        (setf lines (state-journal-lines journal)))
      (multiple-value-bind (table bad pairs) (rowpaint-replay lines)
        (values table source bad note pairs)))))

(defun rowpaint-change-lines (table changes)
  "The journal's lines that make TABLE, a file's colours, what CHANGES say:
each (LINE FG BG) paints LINE, each (LINE) takes its colours away. A change
that leaves a line as it is gives no line."
  (loop for (line . colours) in changes
        for had = (gethash line table)
        if colours
          unless (equal had (cons (first colours) (second colours)))
            collect (rowpaint-paint-line line (first colours) (second colours))
          end
        else
          when had collect (rowpaint-clear-line line)))
