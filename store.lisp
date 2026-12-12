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

(defparameter *rowpaint-outside-colours-most* 256
  "The most colours a file of colours from outside, beside a file or read in,
is shown in as they are written; one holding more has each rounded to one of
4,096, as the terminal rounds a program's.")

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

(defun rowpaint-table-copy (table &optional synchronized)
  "A copy of TABLE, a file's colours or its pairs, for work in the background
to read or change while the original is shown: SYNCHRONIZED for one other
threads may read while it is changed. Complexity: O(TABLE)."
  (let ((copy (make-hash-table :size (max 16 (hash-table-count table)) :synchronized synchronized)))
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

(defun rowpaint-field-colour (text start end &optional cache)
  "The part of TEXT from START to END read as a colour, as two values: the
colour written #rrggbb when it is one, #RRGGBB in hexadecimal digits of either
case; and true when it is - alone, which stands for none. CACHE, when given, is
a table (EQL) from each colour's value to the string written for it, so that
the lines of a file painted alike share one string. Nothing is made but a
colour not in CACHE. Complexity: O(1)."
  (cond ((and (= (- end start) 1) (char= (char text start) #\-)) (values nil t))
        ((and (= (- end start) 7) (char= (char text start) #\#)
              (loop for at from (1+ start) below end
                    always (let ((c (char text at))) (and (< (char-code c) 128) (digit-char-p c 16)))))
         (let ((value (parse-integer text :start (1+ start) :end end :radix 16)))
           (flet ((written () (format nil "#~(~6,'0x~)" value)))
             (values (if cache (or (gethash value cache) (setf (gethash value cache) (written))) (written)) nil))))
        (t (values nil nil))))

(defun rowpaint-colour (text)
  "TEXT read as a colour, #RRGGBB in hexadecimal digits of either case: the
colour written #rrggbb, or NIL when TEXT is not one."
  (and (stringp text) (values (rowpaint-field-colour text 0 (length text)))))

(defun rowpaint-colours-tail (fg bg)
  "The end of a journal's line painting a line with the text colour FG and the
ground BG, each #rrggbb or NIL for none: a tab before each, - for none; an
octet a character, as the lines it ends are (ROWPAINT-NUMBERED-LINE)."
  (coerce (concatenate 'string (string #\Tab) (or fg "-") (string #\Tab) (or bg "-")) 'simple-base-string))

(defun rowpaint-numbered-line (sign number tail)
  "The journal's line SIGN, a character, then a tab, NUMBER, a whole number
from 1, in decimal digits, and TAIL, a string of ASCII characters alone, as
colours written #rrggbb are. Made without the printer, as one is made for each
line a change touches, and an octet a character, as a large change holds many
until they are kept. Complexity: O(its length)."
  (let* ((digits (loop for n = number then (floor n 10) count t while (>= n 10)))
         (line (make-string (+ 2 digits (length tail)) :element-type 'base-char)))
    (setf (char line 0) sign (char line 1) #\Tab)
    (loop for at from (1+ digits) downto 2
          for n = number then (floor n 10)
          do (setf (char line at) (code-char (+ 48 (mod n 10)))))
    (replace line tail :start1 (+ 2 digits))
    line))

(defun rowpaint-paint-line (line fg bg &optional (tail (rowpaint-colours-tail fg bg)))
  "The journal's line painting LINE (from 0) with the text colour FG and the
ground BG, each #rrggbb or NIL for none, without its line end: +, its number
from 1 and the two, apart by tabs. TAIL, their end of the line
\(ROWPAINT-COLOURS-TAIL), may be given when it was made already."
  (rowpaint-numbered-line #\+ (1+ line) tail))

(defun rowpaint-clear-line (line)
  "The journal's line taking away the colours of LINE (from 0), without its
line end: -, a tab and its number from 1."
  (rowpaint-numbered-line #\- (1+ line) ""))

(defun rowpaint-pair-line (digit fg bg)
  "The journal's line giving this file's own pair of colours for DIGIT (1 to
9), the text colour FG and the ground BG, each #rrggbb or NIL to leave it,
without its line end: =, the digit and the two, apart by tabs. With FG and BG
both NIL, the line takes the file's pair for DIGIT away: = and the digit."
  (if (or fg bg)
      (format nil "=~c~d~c~a~c~a" #\Tab digit #\Tab (or fg "-") #\Tab (or bg "-"))
      (format nil "=~c~d" #\Tab digit)))

(defun rowpaint-read-line-fields (text &optional cache)
  "What TEXT, a line of a journal or a file of colours, says, read as data, as
four values: :PAINT, the line (from 0) and FG and BG, each #rrggbb or NIL;
:CLEAR and the line; :PAIR, the digit and FG and BG, or :UNPAIR and the digit,
for the file's own pair of a digit; or NIL when it makes no sense: not +, - or
= and a tab, a number not of ASCII digits alone or not from 1 to
*ROWPAINT-LINE-MOST* (a digit from 1 to 9 for =), a colour neither #rrggbb nor
-, fields missing or too many, or longer than 64 characters in all. Read in
place: CACHE is ROWPAINT-FIELD-COLOUR's, and nothing else is made.
Complexity: O(TEXT)."
  (let ((length (length text)))
    (when (and (<= 3 length 64) (eql 1 (position #\Tab text)))
      (let* ((sign (char text 0))
             (second (position #\Tab text :start 2))
             (third (and second (position #\Tab text :start (1+ second))))
             (fields (cond ((null second) 2) ((and third (not (position #\Tab text :start (1+ third)))) 4))))
        (when fields
          (let ((number (whole-number text :start 2 :end (or second length) :most-digits 12 :digits-only t)))
            (when (and number (<= 1 number (if (char= sign #\=) 9 *rowpaint-line-most*)))
              (if (= fields 2)
                  (case sign
                    (#\- (values :clear (1- number)))
                    (#\= (values :unpair number)))
                  (when (member sign '(#\+ #\=))
                    (multiple-value-bind (fg no-fg) (rowpaint-field-colour text (1+ second) third cache)
                      (multiple-value-bind (bg no-bg) (rowpaint-field-colour text (1+ third) length cache)
                        (when (and (or fg no-fg) (or bg no-bg) (or fg bg))
                          (if (char= sign #\+)
                              (values :paint (1- number) fg bg)
                              (values :pair number fg bg))))))))))))))

(defun rowpaint-read-line (text)
  "What TEXT, a line of a journal or a file of colours, says, read as data
\(ROWPAINT-READ-LINE-FIELDS) as a list: (:PAINT LINE FG BG), (:CLEAR LINE),
\(:PAIR DIGIT FG BG) or (:UNPAIR DIGIT); NIL when it makes no sense."
  (multiple-value-bind (kind number fg bg) (rowpaint-read-line-fields text)
    (case kind
      ((:paint :pair) (list kind number fg bg))
      ((:clear :unpair) (list kind number)))))

(defun rowpaint-replay (lines)
  "The colours LINES, a journal's or a colours file's, leave: a table from each
line (from 0) to its colours, (FG . BG); how many of LINES made no sense, a
second value; and the file's own pairs of colours, a table from each digit to
\(FG . BG), a third. LINES is a list of lines, or a function of one argument,
REPLAY, that calls REPLAY with each line in turn, so that the lines are read
one at a time and never held at once (ROWPAINT-REPLAY-JOURNAL). Both tables
may be read on other threads than the one changing them. A line beginning @
or # tells what the file is, and is passed over. Lines painted alike share
one pair (FG . BG). Complexity: O(LINES)."
  (let ((table (make-hash-table :synchronized t)) (pairs (make-hash-table :synchronized t)) (bad 0)
        (colours (make-hash-table)) (shared (make-hash-table :test 'equal)) (last nil))
    (flet ((replay-line (line)
             (unless (or (zerop (length line)) (char= (char line 0) #\@) (char= (char line 0) #\#))
               (multiple-value-bind (kind number fg bg) (rowpaint-read-line-fields line colours)
                 (case kind
                   ;; the colours are the cache's strings, so the pair of the line before is found by EQ
                   (:paint (setf (gethash number table)
                                 (if (and last (eq fg (car last)) (eq bg (cdr last)))
                                     last
                                     (setf last (let ((pair (cons fg bg)))
                                                  (or (gethash pair shared) (setf (gethash pair shared) pair)))))))
                   (:clear (remhash number table))
                   (:pair (setf (gethash number pairs) (cons fg bg)))
                   (:unpair (remhash number pairs))
                   (t (incf bad)))))))
      (if (functionp lines)
          (funcall lines #'replay-line)
          (dolist (line lines) (replay-line line))))
    (values table bad pairs)))

(defun rowpaint-file-meta (line)
  "The fields of LINE, a journal's, when it is the @ line telling which file
the colours are of (ROWPAINT-META-LINE): a list of five strings; else NIL."
  (and (plusp (length line)) (char= (char line 0) #\@) (state-journal-meta (list line) "file" 5)))

(defun rowpaint-replay-journal (path)
  "The colours the state journal at PATH leaves (ROWPAINT-REPLAY), its lines
read one at a time (MAP-STATE-JOURNAL-LINES), so that a journal of a million
lines takes the memory of its colours alone. Five values: the table of the
colours, how many lines made no sense and the file's own pairs, as
ROWPAINT-REPLAY gives them; the fields of its latest @ line telling which file
it is of (ROWPAINT-FILE-META), or NIL; and how many lines it holds, 0 when
there is no such file. Reads the journal, so it is called in the background.
Complexity: O(the journal)."
  (let ((count 0) (meta nil))
    (multiple-value-bind (table bad pairs)
        (rowpaint-replay (lambda (replay)
                           (map-state-journal-lines (lambda (line)
                                                      (incf count)
                                                      (let ((fields (rowpaint-file-meta line)))
                                                        (when fields (setf meta fields)))
                                                      (funcall replay line))
                                                    path)))
      (values table bad pairs meta count))))

(defun rowpaint-changes-journal (changes)
  "The journal's lines for CHANGES, a vector of (LINE . COLOURS), as a function
of one argument, GIVE, called with each line in turn, made as it is given:
one painting LINE (from 0) with COLOURS, (FG . BG), or taking its colours
away for NIL. CHANGES is not changed after, so that the function may be
called on another thread, and more than once. Complexity: O(CHANGES) for
each call."
  (lambda (give)
    (let ((shared nil) (tail nil))
      (loop for (line . colours) across changes
            do (funcall give (cond ((null colours) (rowpaint-clear-line line))
                                   (t (unless (eq colours shared)
                                        (setf shared colours tail (rowpaint-colours-tail (car colours) (cdr colours))))
                                      (rowpaint-paint-line line (car colours) (cdr colours) tail))))))))

(defun rowpaint-journal-join (&rest journals)
  "JOURNALS, each a list of journal's lines, NIL, or a function giving them as
KEEP-STATE-JOURNAL-LINES takes one (ROWPAINT-CHANGES-JOURNAL), as one: NIL
when each is NIL, the list when there is one list alone, else a function of
GIVE calling GIVE with the lines of each in turn."
  (let ((given (remove nil journals)))
    (cond ((null given) nil)
          ((and (null (rest given)) (listp (first given))) (first given))
          (t (lambda (give)
               (dolist (journal given)
                 (if (functionp journal) (funcall journal give) (mapc give journal))))))))

(defun rowpaint-journal-lines (journal)
  "The lines JOURNAL gives, a list of journal's lines or a function giving
them (ROWPAINT-JOURNAL-JOIN), as a list, each held at once. Complexity:
O(the lines)."
  (if (functionp journal)
      (let ((lines '()))
        (funcall journal (lambda (line) (push line lines)))
        (nreverse lines))
      journal))

(defun rowpaint-table-journal (table &optional pairs)
  "The journal's lines giving each pair of PAIRS, the file's own pairs by digit,
then painting each line of TABLE (ROWPAINT-REPLAY), in order, as a function
giving them (ROWPAINT-CHANGES-JOURNAL): what TABLE and PAIRS hold is taken
now, a pair for each painted line, so that they may change after; the lines
are put in order the first time they are given, and made as they are given.
Complexity: O(TABLE) now, O(TABLE log TABLE) the first call, O(TABLE) each
after."
  (let ((own (loop for digit from 1 to 9
                   for pair = (and pairs (gethash digit pairs))
                   when pair collect (rowpaint-pair-line digit (car pair) (cdr pair))))
        (changes (make-array (hash-table-count table))) (at 0) (sorted nil))
    (maphash (lambda (line colours) (setf (aref changes at) (cons line colours)) (incf at)) table)
    (lambda (give)
      (mapc give own)
      (unless sorted
        (setf changes (sort changes #'< :key #'car) sorted t))
      (funcall (rowpaint-changes-journal changes) give))))

(defun rowpaint-table-lines (table &optional pairs)
  "The journal's lines giving each pair of PAIRS, the file's own pairs by digit,
then painting each line of TABLE (ROWPAINT-REPLAY), in order, as a list
\(ROWPAINT-TABLE-JOURNAL)."
  (rowpaint-journal-lines (rowpaint-table-journal table pairs)))

(defun rowpaint-live-lines (lines)
  "The lines a journal of colours whose lines LINES gives, a function of one
argument calling it with each line in turn, is written again with
\(STATE-JOURNAL-COMPACT :PIECES T): one giving each of the file's own pairs,
one painting each line its colours paint, as a function of GIVE, and how many
lines they are. Complexity: O(the lines read)."
  (multiple-value-bind (table bad pairs) (rowpaint-replay lines)
    (declare (ignore bad))
    (values (rowpaint-table-journal table pairs)
            (+ (hash-table-count table) (hash-table-count pairs)))))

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
the SHA-256 sum of the file it is for, or :PAIRS for a file of pairs alone
\(ROWPAINT-PAIRS-TEXT); a table of its colours, empty for a file of pairs; how
many of its lines made no sense; and a table of its own pairs of colours by
digit. NIL and the words saying why when it is not there, is a symbolic link
or no regular file, holds more than *ROWPAINT-FILE-MOST* octets or
*ROWPAINT-FILE-LINES-MOST* lines, or is not a file of colours: no heading, or
neither a sum nor pairs alone. Reads the whole file, so it is called in the
background."
  (multiple-value-bind (fields lines)
      (read-copied-out-file path *rowpaint-file-heading* :most-octets *rowpaint-file-most*
                                                        :most-lines *rowpaint-file-lines-most*)
    (let ((sum (cdr (assoc "sha256" fields :test #'string=)))
          (kind (cdr (assoc "kind" fields :test #'string=))))
      (cond ((null fields)
             (values nil (if (stringp lines) lines (format nil "~a is not a file of colours" (native-file-name path)))))
            ((equal kind "pairs")
             (multiple-value-bind (table bad pairs) (rowpaint-replay lines)
               (values :pairs (make-hash-table) (+ bad (hash-table-count table)) pairs)))
            ((not (sha256-hex-p sum)) (values nil (format nil "~a is not a file of colours" (native-file-name path))))
            (t (multiple-value-bind (table bad pairs) (rowpaint-replay lines)
                 (values sum table bad pairs)))))))

(defun rowpaint-pairs-text (pairs)
  "The text of a file of pairs of colours alone, PAIRS a table from each digit
to (FG . BG) (COPIED-OUT-TEXT): the heading, a line saying it holds pairs
alone, then a line giving each pair. Read into any file by \\[rowpaint-import],
each pair given to that file as its own."
  (copied-out-text *rowpaint-file-heading* (list (cons "kind" "pairs")) (rowpaint-table-lines (make-hash-table) pairs)))

(defun rowpaint-recolour (mappings)
  "A function of a line's colours (FG . BG), for ROWPAINT-CHANGE-TABLE, giving
a line painted in a pair the colours of the pair that takes its place:
MAPPINGS is a list of (OLD . NEW), each a pair of colours, the first whose
OLD the line is painted in counting. A line is painted in OLD when it has
each colour OLD gives. Each colour OLD gave becomes NEW's, or goes when NEW
gives none; a colour OLD left out stays as the line has it. A line left with
no colour is cleared (NIL). Every other line is left as it is. Complexity:
O(MAPPINGS) a line."
  (lambda (had)
    (let ((mapping (and had
                        (find-if (lambda (mapping)
                                   (let ((old (car mapping)))
                                     (and (or (car old) (cdr old))
                                          (or (null (car old)) (equal (car had) (car old)))
                                          (or (null (cdr old)) (equal (cdr had) (cdr old))))))
                                 mappings))))
      (if mapping
          (destructuring-bind (old . new) mapping
            (let ((fg (if (car old) (car new) (car had)))
                  (bg (if (cdr old) (cdr new) (cdr had))))
              (and (or fg bg) (cons fg bg))))
          had))))

(defun rowpaint-give-pairs (table pairs changes)
  "Give a file whose colours are TABLE and whose own pairs are PAIRS (as
ROWPAINT-REPLAY gives them, both changed in place) the pairs CHANGES say:
each (DIGIT . OWN), OWN the file's own pair for DIGIT, (FG . BG), or NIL to
take it away so that *ROWPAINT-PRESETS*' stands. The lines painted in a
pair a digit gave before are painted in the one it gives after, every
change worked out from the pairs as they were before any of them, in one
pass (ROWPAINT-RECOLOUR), so that pairs swapped stay apart. Two values: the
journal's lines for what changed, a list or a function giving them
\(ROWPAINT-JOURNAL-JOIN), NIL for none; and how many lines changed. Complexity:
O(TABLE x CHANGES)."
  (let ((journal '()) (mappings '()))
    (let ((olds (loop for (digit) in changes collect (rowpaint-pairs-pair pairs digit))))
      (loop for (digit . own) in changes
            for old in olds
            unless (equal own (gethash digit pairs))
              do (if own (setf (gethash digit pairs) own) (remhash digit pairs))
                 (push (rowpaint-pair-line digit (car own) (cdr own)) journal)
                 (let ((new (rowpaint-pairs-pair pairs digit)))
                   (when (and old new (not (equal old new)))
                     (push (cons old new) mappings)))))
    (if mappings
        (multiple-value-bind (lines count)
            (rowpaint-change-table table :all (rowpaint-recolour (nreverse mappings)))
          (values (rowpaint-journal-join (nreverse journal) lines) count))
        (values (nreverse journal) 0))))

(defun rowpaint-round-colour (colour)
  "COLOUR, #rrggbb, its red, green and blue each rounded to the nearest of
sixteen steps, one of 4,096 colours, as the terminal rounds a program's
colours; NIL for NIL."
  (and colour (colour-hex (mapcar (lambda (c) (* 17 (round c 17))) (colour-components colour)))))

(defun rowpaint-colours-over-p (tables most)
  "True when the pairs of colours in TABLES, a list of a file's lines and its
own pairs (ROWPAINT-REPLAY), hold more than MOST colours, text and grounds
counted together. Complexity: O(the pairs)."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (table tables nil)
      (maphash (lambda (key colours)
                 (declare (ignore key))
                 (dolist (colour (list (car colours) (cdr colours)))
                   (when (and colour (not (gethash colour seen)))
                     (setf (gethash colour seen) t)
                     (when (> (hash-table-count seen) most)
                       (return-from rowpaint-colours-over-p t)))))
               table))))

(defun rowpaint-theme-colours ()
  "The window's text colour and ground in the theme in force, (FG . BG), each
#rrggbb or NIL: what a colour a pair leaves out is drawn in."
  (cons (face-attribute :default :fg) (face-attribute :default :bg)))

(defun rowpaint-make-readable (table pairs &optional (theme (rowpaint-theme-colours)))
  "Take in place each pair of colours of TABLE and PAIRS (a file's lines and
its own pairs, from outside) as it is shown. When they hold more than
*ROWPAINT-OUTSIDE-COLOURS-MOST* colours, each is rounded to one of 4,096
\(ROWPAINT-ROUND-COLOUR), so that a file from outside makes no more faces than
the terminal does; fewer are left as they are. A pair whose text colour and
ground stand less than *ROWPAINT-LEAST-CONTRAST* apart, a colour left out
taken as the window's (THEME, (FG . BG), as ROWPAINT-THEME-COLOURS gives it),
is made readable: its ground kept, its text drawn in the window's text or
ground colour, whichever reads better on it (READABLE-TEXT-COLOUR), as the
terminal draws a program's unreadable text. How many pairs were made
readable, and true as a second value when the colours were rounded.
Complexity: O(the pairs)."
  (let ((made 0)
        (text (car theme))
        (paper (cdr theme))
        (over (rowpaint-colours-over-p (list table pairs) *rowpaint-outside-colours-most*))
        (rounded (make-hash-table :test 'equal)))
    (flet ((round-colour (colour)
             (if (and colour over)
                 (or (gethash colour rounded) (setf (gethash colour rounded) (rowpaint-round-colour colour)))
                 colour)))
      (flet ((mend (key colours table)
               (let* ((colours (if over (cons (round-colour (car colours)) (round-colour (cdr colours))) colours))
                      (fg (or (car colours) text)) (bg (or (cdr colours) paper))
                      (ratio (and fg bg (contrast-ratio fg bg)))
                      (readable (and ratio (< ratio *rowpaint-least-contrast*) bg
                                     (colour-hex (readable-text-colour bg)))))
                 (cond (readable (incf made) (setf (gethash key table) (cons readable (cdr colours))))
                       (over (setf (gethash key table) colours))))))
        (dolist (each (list table pairs))
          (loop for (key . colours) in (loop for k being the hash-keys of each using (hash-value v) collect (cons k v))
                do (mend key colours each)))))
    (values made over)))

(defun rowpaint-beside-note (path note fields)
  "Words about the file of colours beside the file at PATH, passed over for
NOTE, with FIELDS the fields read from it (STATE-JOURNAL-OR-BESIDE): NOTE,
but for a file of pairs alone (ROWPAINT-PAIRS-TEXT), which is for no one
file, words saying that it holds pairs and how they are read in."
  (if (and note (equal (cdr (assoc "kind" fields :test #'string=)) "pairs"))
      (format nil "~a holds pairs of colours alone, for no one file: rowpaint-import gives them to it"
              (native-file-name (rowpaint-beside-path path)))
      note))

(defun rowpaint-read-colours (path sum)
  "The colours kept for the file at PATH, whose SHA-256 sum is SUM: those of its
journal in the state directory when it has one, read a line at a time
\(ROWPAINT-REPLAY-JOURNAL) and written again shorter first when it holds more
than twice the lines its colours need and *ROWPAINT-JOURNAL-SLACK* more; else
those of the file of colours beside it when that is for this very file
\(STATE-JOURNAL-OR-BESIDE). Five values: a table of the colours
\(ROWPAINT-REPLAY), where they came from (:STATE, :BESIDE or NIL for none), how
many lines made no sense, words about the file beside it when it was passed
over, and the file's own pairs of colours by digit, from the same place. Reads
files, so it is called in the background."
  (let ((journal (rowpaint-journal-path sum)))
    (multiple-value-bind (table bad pairs meta count) (rowpaint-replay-journal journal)
      (declare (ignore meta))
      (if (plusp count)
          (progn
            (when (and (> count (+ (* 2 (+ (hash-table-count table) (hash-table-count pairs)))
                                   *rowpaint-journal-slack*))
                       (state-journal-compact journal #'rowpaint-live-lines :slack *rowpaint-journal-slack* :pieces t))
              ;; written again: read as it is now, lines another session added meanwhile with it
              (setf (values table bad pairs) (rowpaint-replay-journal journal)))
            (values table :state bad nil pairs))
          (multiple-value-bind (lines source note fields)
              (state-journal-or-beside journal (rowpaint-beside-path path) *rowpaint-file-heading* sum
                                       :most-octets *rowpaint-file-most* :most-lines *rowpaint-file-lines-most*)
            (multiple-value-bind (table bad pairs) (rowpaint-replay lines)
              (values table source bad (rowpaint-beside-note path note fields) pairs)))))))

(defun rowpaint-in-lines-p (line ranges)
  "True when LINE is in RANGES, a vector of ranges (FIRST . LAST) in order,
apart. Complexity: O(log RANGES)."
  (let ((low 0) (high (length ranges)))
    (loop while (< low high)
          do (let* ((mid (floor (+ low high) 2)) (range (aref ranges mid)))
               (cond ((< line (car range)) (setf high mid))
                     ((> line (cdr range)) (setf low (1+ mid)))
                     (t (return-from rowpaint-in-lines-p t)))))
    nil))

(defun rowpaint-change-table (table lines colours &optional painted-only)
  "Change TABLE, a file's colours (ROWPAINT-REPLAY), in place: each of LINES,
a list of lines (from 0) and of ranges (FIRST . LAST) of them in order, or
:ALL for every line TABLE paints, gets the colours COLOURS, a function of the
line's colours (FG . BG) or NIL, gives: a pair (FG . BG), or NIL to take its
colours away. With PAINTED-ONLY, COLOURS changes no line not painted, so the
painted lines alone are looked at when they are fewer than LINES. Four
values: the journal's lines for the lines that changed, as a function giving
them (ROWPAINT-CHANGES-JOURNAL), NIL when none changed; how many changed; a
table from each pair to how many more lines it paints (fewer when below 0),
and the pairs the lines are painted in after. Complexity: O(LINES), O(TABLE
log ranges) when that is less with PAINTED-ONLY, or O(TABLE) for :ALL."
  (let ((journal (make-array 16 :adjustable t :fill-pointer 0)) (count 0)
        (deltas (make-hash-table :test 'equal)) (pairs (make-hash-table :test 'equal))
        ;; the pair given last, shared by the lines given it
        (shared nil)
        ;; the pair counted last in DELTAS and how many more lines it paints, not yet added
        (counted nil) (by 0))
    (labels ((tally (pair change)
               (unless (equal pair counted)
                 (when counted (incf (gethash counted deltas 0) by))
                 (setf counted pair by 0))
               (incf by change))
             (change (line)
               (let* ((had (gethash line table))
                      (now (funcall colours had)))
                 (when now
                   (if (equal now shared)
                       (setf now shared)
                       (setf shared now (gethash now pairs) t)))
                 (unless (equal had now)
                   (when had
                     (tally had -1))
                   (if now
                       (progn (tally now 1) (setf (gethash line table) now))
                       (remhash line table))
                   (vector-push-extend (cons line now) journal (max 16 (length journal)))
                   (incf count)))))
      (cond
        ((eq lines :all)
         (dolist (line (loop for line being the hash-keys of table collect line))
           (change line)))
        ((and painted-only
              (> (loop for each in lines sum (if (consp each) (1+ (- (cdr each) (car each))) 1))
                 (hash-table-count table)))
         (let ((ranges (map 'vector (lambda (each) (if (consp each) each (cons each each))) lines)))
           (dolist (line (loop for line being the hash-keys of table
                               when (rowpaint-in-lines-p line ranges) collect line))
             (change line))))
        (t
         (dolist (each lines)
           (if (consp each)
               (loop for line from (car each) to (cdr each) do (change line))
               (change each))))))
    (when counted
      (incf (gethash counted deltas 0) by))
    (values (and (plusp count) (rowpaint-changes-journal journal)) count deltas
            (loop for pair being the hash-keys of pairs collect pair))))

(defun rowpaint-first-painted (table most)
  "The first MOST lines (from 0) TABLE, a file's colours, paints, in order, and
how many it paints in all. Complexity: O(TABLE log TABLE)."
  (let ((lines (sort (loop for line being the hash-keys of table collect line) #'<)))
    (values (if (> (length lines) most) (subseq lines 0 most) lines) (length lines))))
