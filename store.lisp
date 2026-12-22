;;;; store.lisp --- Where rowpaint keeps the colours of a file's lines, and how a file of colours is read.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The colours of a file are a state journal (Tuatara's) in the state
;;;; directory, under rowpaint/, named by the file's SHA-256 sum and .2. Each
;;;; change is a line: + runs of lines, a text colour and a ground, or - runs
;;;; of lines to take their colours away; a colour is #rrggbb, or - for none.
;;;; A run is FIRST-LAST, or one line's number, and runs are joined by commas:
;;;; "+ 1-100,300 #ffffff #aa0000", the fields apart by tabs. A span of text,
;;;; LINE:COLUMN-LINE:COLUMN, its first character and its last, follows the
;;;; runs: "+ 1-100,12:4-12:10,300:3-301:4 #ffffff -". A span crossing lines
;;;; paints their text alone, and the column 2147483648 (2^31) stands for a
;;;; line's end. Lines and columns are numbered from 1, the first line of the
;;;; file and its first character, whatever Tuatara is set to show; a column
;;;; counts characters, a tab and an octet that is not UTF-8 each one. A
;;;; journal written again holds one + line for each pair of colours.
;;;; A journal of the first kind, named by the sum alone, a line for each
;;;; painted line, is read once, its colours written into a journal of runs,
;;;; and then deleted. A file of colours copied out, and one found beside the
;;;; file, have the same lines after a heading saying what they are and which
;;;; file they are for. Such a file comes from outside: it is read as data,
;;;; within bounds, and a line that makes no sense is passed over and counted.

(in-package #:rowpaint)

(defparameter *rowpaint-file-heading* "# tuatara-rowpaint 2"
  "The first line of a file of colours copied out, or put beside a file. A
file whose first line names another version, such as 1, is read all the
same.")

(defparameter *rowpaint-file-most* (* 4 1024 1024)
  "The most octets a file of colours may hold to be read: one beside a file or
named to read from. A larger one is refused, said.")

(defparameter *rowpaint-file-lines-most* 200000
  "The most lines a file of colours may hold to be read. A file with more is
refused, said.")

(defparameter *rowpaint-line-most* 100000000000
  "The highest line number a run of a colours file may name: one past it makes
the line it is on make no sense. A span of text names lines and columns up to
2^31 (+ROWPAINT-LINE-COLUMNS+), its last column standing for the end of its
line.")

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
  "The path of the journal of the colours of the file whose SHA-256 sum is SUM:
its sum and .2, the journal of runs of lines. Complexity: O(1)."
  (path-join (rowpaint-directory) (concatenate 'string sum ".2")))

(defun rowpaint-old-journal-path (sum)
  "The path of the journal of the first kind, one line a painted line, of the
file whose SHA-256 sum is SUM: its sum alone. Only read, once, and deleted
once its colours are in the journal of runs (ROWPAINT-JOURNAL-PATH).
Complexity: O(1)."
  (path-join (rowpaint-directory) sum))

(defun rowpaint-journal-sum (name)
  "The SHA-256 sum NAME, a file's name in the directory of colours, is the
journal of: NAME is the sum alone (the first kind) or the sum and .2; NIL for
any other name. True as a second value for the journal of runs (.2).
Complexity: O(NAME)."
  (cond ((sha256-hex-p name) (values name nil))
        ((and (= (length name) 66) (string= ".2" name :start2 64) (sha256-hex-p (subseq name 0 64)))
         (values (subseq name 0 64) t))))

(defun rowpaint-kept-journals ()
  "The journals of colours the state directory holds, one for each file: a
list of (SUM . PATH), PATH the journal of runs (ROWPAINT-JOURNAL-PATH) when
it is there, else the journal of the first kind. Reads the directory, so it
is called in the background. Complexity: O(the files in the directory)."
  (let ((found (make-hash-table :test 'equal)))
    (dolist (entry (directory-entries (rowpaint-directory)))
      (multiple-value-bind (sum runs) (rowpaint-journal-sum (first entry))
        (when (and sum (eq :regular (second entry)) (or runs (not (gethash sum found))))
          (setf (gethash sum found) (if runs (rowpaint-journal-path sum) (rowpaint-old-journal-path sum))))))
    (loop for sum being the hash-keys of found using (hash-value path) collect (cons sum path))))

(defun rowpaint-table-copy (pairs &optional synchronized)
  "A copy of PAIRS, a file's own pairs by digit, for work in the background
to read or change while the original is shown: SYNCHRONIZED for one other
threads may read while it is changed. Complexity: O(PAIRS)."
  (let ((copy (make-hash-table :size (max 16 (hash-table-count pairs)) :synchronized synchronized)))
    (maphash (lambda (key value) (setf (gethash key copy) value)) pairs)
    copy))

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

(defun rowpaint-runs-line (sign runs tail &optional (spans #()))
  "The journal's line SIGN, a character, then a tab, RUNS and SPANS written
from 1 and TAIL, a string of ASCII characters alone, as colours written
#rrggbb are. RUNS is a vector of lines (from 0), FIRST and LAST of each run in
turn, the runs in order and apart; a run of one line is written as its
number, a longer one FIRST-LAST. SPANS is a vector of the places
\(ROWPAINT-POSITION) of the first character of each span of text and of its
last, in turn, the spans in order and apart, each written
LINE:COLUMN-LINE:COLUMN after the runs. Runs and spans are joined by commas:
\"1-100,300,12:4-12:10\". Made without the printer, an octet a character, as
a large change holds many lines until they are kept. Complexity: O(its
length)."
  (flet ((digits (number)
           (loop for n = number then (floor n 10) count t while (>= n 10))))
    (let* ((length (+ 2 (length tail)
                      (loop for at from 0 below (length runs) by 2
                            for first = (1+ (aref runs at)) for last = (1+ (aref runs (1+ at)))
                            sum (+ (if (plusp at) 1 0) (digits first) (if (= first last) 0 (1+ (digits last)))))
                      (loop for place across spans
                            sum (multiple-value-bind (line column) (rowpaint-line-column place)
                                  (+ 2 (digits (1+ line)) (digits (1+ column)))))
                      (if (and (plusp (length spans)) (zerop (length runs))) -1 0)))
           (line (make-string length :element-type 'base-char))
           (end 2))
      (flet ((put (number)
               (let ((stop (+ end (digits number))))
                 (loop for at from (1- stop) downto end
                       for n = number then (floor n 10)
                       do (setf (char line at) (code-char (+ 48 (mod n 10)))))
                 (setf end stop)))
             (mark (char) (setf (char line end) char) (incf end)))
        (flet ((place (place)
                 (multiple-value-bind (line column) (rowpaint-line-column place)
                   (put (1+ line)) (mark #\:) (put (1+ column)))))
          (setf (char line 0) sign (char line 1) #\Tab)
          (loop for at from 0 below (length runs) by 2
                for first = (1+ (aref runs at)) for last = (1+ (aref runs (1+ at)))
                do (when (plusp at) (mark #\,))
                   (put first)
                   (unless (= first last) (mark #\-) (put last)))
          (loop for at from 0 below (length spans) by 2
                do (when (or (plusp at) (plusp (length runs))) (mark #\,))
                   (place (aref spans at))
                   (mark #\-)
                   (place (aref spans (1+ at)))))
        (replace line tail :start1 end)
        line))))

(defun rowpaint-clear-all-line ()
  "The journal's line taking away the colours of every line and all text: -,
a tab, every line a run may name and every place a span may."
  (rowpaint-runs-line #\- (vector 0 (1- *rowpaint-line-most*)) ""
                      (vector 0 (rowpaint-position (1- +rowpaint-line-columns+) (rowpaint-line-end)))))

(defun rowpaint-pair-line (digit fg bg)
  "The journal's line giving this file's own pair of colours for DIGIT (1 to
9), the text colour FG and the ground BG, each #rrggbb or NIL to leave it,
without its line end: =, the digit and the two, apart by tabs. With FG and BG
both NIL, the line takes the file's pair for DIGIT away: = and the digit."
  (if (or fg bg)
      (format nil "=~c~d~c~a~c~a" #\Tab digit #\Tab (or fg "-") #\Tab (or bg "-"))
      (format nil "=~c~d" #\Tab digit)))

(defun rowpaint-read-runs (text start end)
  "The part of TEXT from START to END read as runs of lines and spans of text
numbered from 1 (ROWPAINT-RUNS-LINE), as two values: a vector of fixnums,
FIRST and LAST (from 0) of each run in turn; and NIL when there is no span,
else a vector of fixnums, the places (ROWPAINT-POSITION) of the first
character of each span and of its last in turn. NIL when it makes no sense:
an item empty or with other than none or two colons, a number not of ASCII
digits alone, a run's line not from 1 to *ROWPAINT-LINE-MOST*, a span's line
or column not from 1 to 2^31, a run or a span ending before it starts, runs
out of order or overlapping, spans so too; runs and spans that touch are read.
Nothing is made before the items are known to be whole. Complexity: O(END -
START)."
  (let ((runs 0) (spans 0))
    ;; the items counted, each looked at whole first
    (let ((length 0) (colons 0))
      (loop for at from start to end
            do (let ((char (if (< at end) (char text at) #\,)))
                 (case char
                   (#\, (cond ((zerop length) (return-from rowpaint-read-runs nil))
                              ((zerop colons) (incf runs))
                              ((= colons 2) (incf spans))
                              (t (return-from rowpaint-read-runs nil)))
                    (setf length 0 colons 0))
                   (#\: (incf colons) (incf length))
                   (t (incf length))))))
    (let ((runs (make-array (* 2 runs) :element-type 'fixnum))
          (places (and (plusp spans) (make-array (* 2 spans) :element-type 'fixnum)))
          (at start) (kept 0) (placed 0) (before -1) (place-before -1))
      (flet ((number (from to most)
               (let ((number (and (<= from to) (whole-number text :start from :end to :most-digits 12 :digits-only t))))
                 (and number (<= 1 number most) (1- number))))
             (no-sense () (return-from rowpaint-read-runs nil)))
        (flet ((place (from colon to)
                 ;; LINE:COLUMN as a place, or NIL
                 (let ((line (number from colon +rowpaint-line-columns+))
                       (column (number (1+ colon) to +rowpaint-line-columns+)))
                   (and line column (rowpaint-position line column)))))
          (loop while (<= at end)
                do (let* ((stop (or (position #\, text :start at :end end) end))
                          (dash (position #\- text :start at :end stop))
                          (colon (position #\: text :start at :end stop)))
                     (if (null colon)
                         (let* ((first (number at (or dash stop) *rowpaint-line-most*))
                                (last (if dash (number (1+ dash) stop *rowpaint-line-most*) first)))
                           (unless (and first last (<= first last) (> first before))
                             (no-sense))
                           (setf (aref runs kept) first (aref runs (1+ kept)) last before last)
                           (incf kept 2))
                         ;; LINE:COLUMN-LINE:COLUMN
                         (let* ((other (and dash (position #\: text :start dash :end stop)))
                                (first (and dash (< colon dash) other (place at colon dash)))
                                (last (and first (place (1+ dash) other stop))))
                           (unless (and last (<= first last) (> first place-before))
                             (no-sense))
                           (setf (aref places placed) first (aref places (1+ placed)) last place-before last)
                           (incf placed 2)))
                     (setf at (1+ stop))))))
      (values runs places))))

(defun rowpaint-read-line-fields (text &optional cache)
  "What TEXT, a line of a journal or a file of colours, says, read as data, as
up to five values: :PAINT, the runs of lines it paints, FG and BG, each
#rrggbb or NIL, and the spans of text it paints (ROWPAINT-READ-RUNS); :CLEAR,
the runs, NIL, NIL and the spans; :PAIR, the digit and FG and BG, or :UNPAIR
and the digit, for the file's own pair of a digit; or NIL when it makes no
sense: not +, - or = and a tab, runs and spans that make no sense (a digit
from 1 to 9 for =, the line no longer than 64 characters), a colour neither
#rrggbb nor -, or fields missing or too many. Read in place: CACHE is
ROWPAINT-FIELD-COLOUR's, and nothing else is made but the runs and spans.
Complexity: O(TEXT)."
  (let ((length (length text)))
    (when (and (<= 3 length) (eql 1 (position #\Tab text)))
      (let* ((sign (char text 0))
             (second (position #\Tab text :start 2))
             (third (and second (position #\Tab text :start (1+ second))))
             (fields (cond ((null second) 2) ((and third (not (position #\Tab text :start (1+ third)))) 4))))
        (when fields
          ;; the digit of an = line, the runs and spans of a + or - line
          (multiple-value-bind (head spans)
              (case sign
                (#\= (let ((digit (and (<= length 64) (whole-number text :start 2 :end (or second length)
                                                                        :most-digits 1 :digits-only t))))
                       (and digit (<= 1 digit 9) digit)))
                ((#\+ #\-) (and (eql fields (if (char= sign #\+) 4 2))
                                (rowpaint-read-runs text 2 (or second length)))))
            (when head
              (if (= fields 2)
                  (if (char= sign #\=) (values :unpair head) (values :clear head nil nil spans))
                  (multiple-value-bind (fg no-fg) (rowpaint-field-colour text (1+ second) third cache)
                    (multiple-value-bind (bg no-bg) (rowpaint-field-colour text (1+ third) length cache)
                      (when (and (or fg no-fg) (or bg no-bg) (or fg bg))
                        (if (char= sign #\=) (values :pair head fg bg) (values :paint head fg bg spans)))))))))))))

(defun rowpaint-data-line-p (line)
  "True when LINE, a line of a journal or a file of colours, may tell colours:
not empty, and not an @ or # line telling what the file is."
  (and (plusp (length line)) (char/= (char line 0) #\@) (char/= (char line 0) #\#)))

(defun rowpaint-replay (lines)
  "The colours LINES, a journal's or a colours file's, leave, as four
values: the colours of the file's lines and text (ROWPAINT-COLOURS); how many
of LINES made no sense; the file's own pairs of colours, a table from each
digit to (FG . BG), which other threads may read while it is changed; and how
many of LINES paint or clear lines or text.
LINES is a list of lines, or a function of one argument, REPLAY, that calls
REPLAY with each line in turn, so that the lines are read one at a time and
never held at once (ROWPAINT-REPLAY-JOURNAL). A line beginning @ or # tells
what the file is, and is passed over. Each line paints over the lines before
it, in whatever order their lines come (ROWPAINT-SET-LATEST-RUNS), and its
spans over the text before it, each span one run however many lines it
covers; the colours of lines and of text stand apart. Lines painted alike
share one pair (FG . BG), and runs touching the run of the line before in the
same pair are taken as one, so that a journal of the first kind, one line a
painted line, costs about what its runs cost. Complexity: O(LINES + R log R +
S log S), R the runs and S the spans the lines name."
  (let ((colours (make-rowpaint-colours)) (pairs (make-hash-table :synchronized t)) (bad 0) (painting 0)
        (cache (make-hash-table)) (shared (make-hash-table :test 'equal)) (last nil)
        ;; every run named, in the order read: its first and last line and its pair, NIL for none
        (firsts (make-array 64 :element-type 'fixnum :adjustable t :fill-pointer 0))
        (lasts (make-array 64 :element-type 'fixnum :adjustable t :fill-pointer 0))
        (given (make-array 64 :adjustable t :fill-pointer 0))
        ;; every span of text named, so too
        (text-firsts (make-array 0 :element-type 'fixnum :adjustable t :fill-pointer 0))
        (text-lasts (make-array 0 :element-type 'fixnum :adjustable t :fill-pointer 0))
        (text-given (make-array 0 :adjustable t :fill-pointer 0)))
    (labels ((gather (number pair)
               (loop for at from 0 below (length number) by 2
                     for first = (aref number at) for end = (aref number (1+ at))
                     do (let ((count (length firsts)))
                          ;; touching the run read just before it in the same pair: one run
                          (if (and (plusp count) (= first (1+ (aref lasts (1- count))))
                                   (eq pair (aref given (1- count))))
                              (setf (aref lasts (1- count)) end)
                              (progn (vector-push-extend first firsts (max 64 count))
                                     (vector-push-extend end lasts (max 64 count))
                                     (vector-push-extend pair given (max 64 count)))))))
             (gather-text (spans pair)
               (loop for at from 0 below (length spans) by 2
                     do (let ((count (length text-firsts)))
                          (vector-push-extend (aref spans at) text-firsts (max 16 count))
                          (vector-push-extend (aref spans (1+ at)) text-lasts (max 16 count))
                          (vector-push-extend pair text-given (max 16 count)))))
             (replay-line (line)
               (when (rowpaint-data-line-p line)
                 (multiple-value-bind (kind number fg bg spans) (rowpaint-read-line-fields line cache)
                   (case kind
                     ;; the colours are the cache's strings, so the pair of the line before is found by EQ
                     (:paint (incf painting)
                             (let ((pair (if (and last (eq fg (car last)) (eq bg (cdr last)))
                                             last
                                             (setf last (let ((pair (cons fg bg)))
                                                          (or (gethash pair shared)
                                                              (setf (gethash pair shared) pair)))))))
                               (gather number pair)
                               (when spans (gather-text spans pair))))
                     (:clear (incf painting)
                             (gather number nil)
                             (when spans (gather-text spans nil)))
                     (:pair (setf (gethash number pairs) (cons fg bg)))
                     (:unpair (remhash number pairs))
                     (t (incf bad)))))))
      (if (functionp lines)
          (funcall lines #'replay-line)
          (dolist (line lines) (replay-line line)))
      (when (plusp (length firsts))
        (rowpaint-set-latest-runs colours firsts lasts given))
      (when (plusp (length text-firsts))
        (rowpaint-set-latest-runs colours text-firsts text-lasts text-given t)))
    (values colours bad pairs painting)))

(defun rowpaint-file-meta (line)
  "The fields of LINE, a journal's, when it is the @ line telling which file
the colours are of (ROWPAINT-META-LINE): a list of five strings; else NIL."
  (and (plusp (length line)) (char= (char line 0) #\@) (state-journal-meta (list line) "file" 5)))

(defun rowpaint-replay-journal (journal)
  "The colours the state journal JOURNAL leaves (ROWPAINT-REPLAY), its lines
read one at a time (MAP-STATE-JOURNAL-LINES), so that a journal of a million
lines takes the memory of its colours alone. JOURNAL is the journal's path,
or a function calling its argument with each line in turn, as
STATE-JOURNAL-CHANGE gives one with :PIECES. Six values: the colours, how
many lines made no sense and the file's own pairs, as ROWPAINT-REPLAY gives
them; the fields of its latest @ line telling which file it is of
\(ROWPAINT-FILE-META), or NIL; how many lines it holds, 0 when there is no
such file; and how many of them may tell colours (ROWPAINT-DATA-LINE-P).
Reads the journal, so it is called in the background. Complexity: as
ROWPAINT-REPLAY."
  (let ((count 0) (data 0) (meta nil)
        (each (if (functionp journal) journal (lambda (function) (map-state-journal-lines function journal)))))
    (multiple-value-bind (colours bad pairs)
        (rowpaint-replay (lambda (replay)
                           (funcall each (lambda (line)
                                           (incf count)
                                           (when (rowpaint-data-line-p line) (incf data))
                                           (let ((fields (rowpaint-file-meta line)))
                                             (when fields (setf meta fields)))
                                           (funcall replay line)))))
      (values colours bad pairs meta count data))))

(defun rowpaint-replay-kept (sum &optional lines)
  "The colours kept for the file whose SHA-256 sum is SUM: those its journal
of runs (ROWPAINT-JOURNAL-PATH) leaves, LINES giving its lines as
STATE-JOURNAL-CHANGE does with :PIECES while its lock is held, else read from
it; when it holds no line telling colours (ROWPAINT-DATA-LINE-P), those of
its journal of the first kind (ROWPAINT-OLD-JOURNAL-PATH). Seven values: the
first five ROWPAINT-REPLAY-JOURNAL gives; when they came from the journal of
the first kind, the lines that carry them into the journal of runs
\(ROWPAINT-COLOURS-JOURNAL, then its latest @ line), else NIL; and then the
stamp (PATH-STAMP) that journal had before it was read, so that it is deleted
only when no line has been added to it since (ROWPAINT-OLD-JOURNAL-SAME-P).
Reads journals, so it is called in the background. Complexity: O(the journal
read + R log R), R the runs its lines name."
  (multiple-value-bind (colours bad pairs meta count data)
      (let ((journal (rowpaint-journal-path sum)))
        (if (or lines (path-stamp journal :failure nil :follow nil))
            (rowpaint-replay-journal (or lines journal))
            (values nil 0 nil nil 0 0)))
    (if (plusp data)
        (values colours bad pairs meta count nil nil)
        (let ((old (rowpaint-old-journal-path sum)))
          (let ((stamp (path-stamp old :failure nil :follow nil)))
            (multiple-value-bind (colours bad pairs meta count data) (rowpaint-replay-journal old)
              (if (plusp data)
                  (values colours bad pairs meta count
                          (rowpaint-journal-join (rowpaint-colours-journal colours pairs)
                                                 (and meta (list (state-journal-meta-line "file" meta))))
                          stamp)
                  (values colours bad pairs meta count nil nil))))))))

(defun rowpaint-old-journal-same-p (sum stamp)
  "True when the journal of the first kind of the file whose sum is SUM is
there with STAMP (PATH-STAMP), the stamp it had when its colours were read
\(ROWPAINT-REPLAY-KEPT): no line was added to it since, so that it may be
deleted once its colours are in the journal of runs. Complexity: O(1)."
  (and stamp (equalp stamp (path-stamp (rowpaint-old-journal-path sum) :failure nil :follow nil))))

(defun rowpaint-journal-empty-p (lines)
  "True when LINES, a function calling its argument with each line of a
journal in turn (STATE-JOURNAL-CHANGE with :PIECES), gives no line telling
colours (ROWPAINT-DATA-LINE-P). Complexity: O(1) past the first such line
read."
  (block lines
    (funcall lines (lambda (line) (when (rowpaint-data-line-p line) (return-from lines nil))))
    t))

(defun rowpaint-carry-over (sum carry)
  "Write CARRY, the lines that carry the colours of the journal of the first
kind of the file whose sum is SUM into its journal of runs
\(ROWPAINT-REPLAY-KEPT), into that journal holding its lock, when it holds no
line telling colours by then (ROWPAINT-JOURNAL-EMPTY-P); another session may
have written it meanwhile. True when the journal of runs holds the colours
now, so that the journal of the first kind may be deleted; NIL when its lock
was not had. Waits, so it is called in the background. Complexity: O(the
lines written)."
  (and (state-journal-change (rowpaint-journal-path sum)
                             (lambda (lines) (and (rowpaint-journal-empty-p lines) carry))
                             :pieces t)
       t))

(defun rowpaint-runs-by-pair (each &optional text-each)
  "The runs EACH gives, a function called with a function of FIRST, LAST and
PAIR (a pair (FG . BG), or NIL for none) that it calls with each run in
order, and the pieces of text TEXT-EACH gives, a function called the same way
with the places (ROWPAINT-POSITION) of each piece's first character and its
last, grouped by pair: a list of (PAIR RUNS SPANS), RUNS a vector of FIRST
and LAST in turn and SPANS one of the first and last place of each piece
\(ROWPAINT-RUNS-LINE); the pairs in the order first given. Complexity:
O(runs + pieces)."
  (let ((groups (make-hash-table :test 'equal)) (order '()))
    (flet ((group (pair)
             (or (gethash pair groups)
                 (progn (push pair order)
                        (setf (gethash pair groups)
                              (list (make-array 16 :element-type 'fixnum :adjustable t :fill-pointer 0)
                                    (make-array 0 :element-type 'fixnum :adjustable t :fill-pointer 0))))))
           (add (first last vector)
             (vector-push-extend first vector (max 16 (length vector)))
             (vector-push-extend last vector (max 16 (length vector)))))
      (funcall each (lambda (first last pair) (add first last (first (group pair)))))
      (when text-each
        (funcall text-each (lambda (first last pair) (add first last (second (group pair)))))))
    (loop for pair in (nreverse order) collect (cons pair (gethash pair groups)))))

(defun rowpaint-runs-journal (groups)
  "The journal's lines for GROUPS, a list of (PAIR RUNS SPANS)
\(ROWPAINT-RUNS-BY-PAIR), as a function of one argument, GIVE, called with
each line in turn: one line painting the runs and spans of each pair, or
taking their colours away for NIL. The lines are made as they are given, so
that the function may be called on another thread, and more than once.
Complexity: O(runs + spans) for each call."
  (lambda (give)
    (loop for (pair runs spans) in groups
          do (funcall give (if pair
                               (rowpaint-runs-line #\+ runs (rowpaint-colours-tail (car pair) (cdr pair)) spans)
                               (rowpaint-runs-line #\- runs "" spans))))))

(defun rowpaint-colours-journal (colours &optional pairs)
  "The journal's lines giving each pair of PAIRS, the file's own pairs by
digit, then one line for each pair COLOURS, a file's colours, paints lines or
text in, naming all its runs and spans, as a function giving them
\(ROWPAINT-RUNS-JOURNAL): the colours and pairs as they are now; the function
may be called on another thread. Two values: the function and how many lines
it gives. Complexity: O(runs)."
  (let ((own (loop for digit from 1 to 9
                   for pair = (and pairs (gethash digit pairs))
                   when pair collect (rowpaint-pair-line digit (car pair) (cdr pair))))
        (groups (let ((snapshot (rowpaint-runs-snapshot colours)))
                  (rowpaint-runs-by-pair (lambda (function) (map-rowpaint-runs function snapshot))
                                         (lambda (function) (map-rowpaint-runs function snapshot :text t))))))
    (values (rowpaint-journal-join own (rowpaint-runs-journal groups))
            (+ (length own) (length groups)))))

(defun rowpaint-run-changes-journal (changes &optional text-changes)
  "The journal's lines for CHANGES, a list of (FIRST LAST . PAIR) in order,
lines, and TEXT-CHANGES, the same of places in the text, as
ROWPAINT-CHANGE-RUNS gives them, as a function giving them
\(ROWPAINT-RUNS-JOURNAL): one line for each pair given, one taking colours
away. Complexity: O(CHANGES + TEXT-CHANGES)."
  (flet ((each (changes)
           (lambda (function)
             (loop for (first last . pair) in changes
                   do (funcall function first last pair)))))
    (rowpaint-runs-journal (rowpaint-runs-by-pair (each changes) (each text-changes)))))

(defun rowpaint-journal-join (&rest journals)
  "JOURNALS, each a list of journal's lines, NIL, or a function giving them as
KEEP-STATE-JOURNAL-LINES takes one (ROWPAINT-RUNS-JOURNAL), as one: NIL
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

(defun rowpaint-live-lines (lines)
  "The lines a journal of colours whose lines LINES gives, a function of one
argument calling it with each line in turn, is written again with
\(STATE-JOURNAL-COMPACT :PIECES T): one giving each of the file's own pairs,
one for each pair of colours naming all the runs of lines painted in it
\(ROWPAINT-COLOURS-JOURNAL), as a function of GIVE, and how many lines they
are. Complexity: O(the lines read + runs log runs)."
  (multiple-value-bind (colours bad pairs) (rowpaint-replay lines)
    (declare (ignore bad))
    (rowpaint-colours-journal colours pairs)))

(defun rowpaint-meta-line (path size sum)
  "The journal's line telling which file its colours are of: the @ line of kind
file (STATE-JOURNAL-META-LINE) with its name, its path, its SIZE, SUM and
now."
  (state-journal-meta-line "file" (list (native-file-name path) (native path) size sum (get-universal-time))))

(defun rowpaint-file-text (colours sum name &optional pairs)
  "The text of a file of colours holding COLOURS and PAIRS (ROWPAINT-REPLAY)
for the file whose SHA-256 sum is SUM and whose name is NAME
\(COPIED-OUT-TEXT): the heading, lines beginning # with the sum and the name,
then a line giving each of its own pairs and a line for each pair of colours
naming the runs of lines painted in it (ROWPAINT-COLOURS-JOURNAL).
Complexity: O(runs)."
  (copied-out-text *rowpaint-file-heading* (list (cons "sha256" sum) (cons "file" name))
                   (rowpaint-journal-lines (rowpaint-colours-journal colours pairs))))

(defun rowpaint-read-file (path)
  "What the file of colours at PATH holds, read as data (READ-COPIED-OUT-FILE):
the SHA-256 sum of the file it is for, or :PAIRS for a file of pairs alone
\(ROWPAINT-PAIRS-TEXT); its colours (ROWPAINT-COLOURS), none for a file of
pairs; how many of its lines made no sense; and a table of its own pairs of
colours by digit. NIL and the words saying why when it is not there, is a
symbolic link or no regular file, holds more than *ROWPAINT-FILE-MOST* octets
or *ROWPAINT-FILE-LINES-MOST* lines, or is not a file of colours: no heading,
or neither a sum nor pairs alone. A file whose heading names another version
of the format is read too. Reads the whole file, so it is called in the
background."
  (multiple-value-bind (fields lines)
      (read-copied-out-file path *rowpaint-file-heading* :most-octets *rowpaint-file-most*
                                                        :most-lines *rowpaint-file-lines-most*)
    (let ((sum (cdr (assoc "sha256" fields :test #'string=)))
          (kind (cdr (assoc "kind" fields :test #'string=))))
      (cond ((null fields)
             (values nil (if (stringp lines) lines (format nil "~a is not a file of colours" (native-file-name path)))))
            ((equal kind "pairs")
             (multiple-value-bind (colours bad pairs painting) (rowpaint-replay lines)
               (declare (ignore colours))
               (values :pairs (make-rowpaint-colours) (+ bad painting) pairs)))
            ((not (sha256-hex-p sum)) (values nil (format nil "~a is not a file of colours" (native-file-name path))))
            (t (multiple-value-bind (colours bad pairs) (rowpaint-replay lines)
                 (values sum colours bad pairs)))))))

(defun rowpaint-pairs-text (pairs)
  "The text of a file of pairs of colours alone, PAIRS a table from each digit
to (FG . BG) (COPIED-OUT-TEXT): the heading, a line saying it holds pairs
alone, then a line giving each pair. Read into any file by \\[rowpaint-import],
each pair given to that file as its own."
  (copied-out-text *rowpaint-file-heading* (list (cons "kind" "pairs"))
                   (rowpaint-journal-lines (rowpaint-colours-journal (make-rowpaint-colours) pairs))))

(defun rowpaint-recolour (mappings)
  "A function of a line's colours (FG . BG), for ROWPAINT-CHANGE-RUNS, giving
a line painted in a pair the colours of the pair that takes its place:
MAPPINGS is a list of (OLD . NEW), each a pair of colours, the first whose
OLD the line is painted in counting. A line is painted in OLD when it has
each colour OLD gives. Each colour OLD gave becomes NEW's, or goes when NEW
gives none; a colour OLD left out stays as the line has it. A line left with
no colour is cleared (NIL). Every other line is left as it is. Painted text
is given its colours the same way. Complexity: O(MAPPINGS) a line."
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

(defun rowpaint-pair-changes (pairs changes)
  "Give PAIRS, a file's own pairs by digit, the pairs CHANGES say, in place:
each (DIGIT . OWN), OWN the file's own pair for DIGIT, (FG . BG), or NIL to
take it away so that *ROWPAINT-PRESETS*' stands. Three values: the journal's
lines for the pairs that changed, a list in order; the mappings (OLD . NEW)
from each pair a digit painted with before to the one it paints with after,
where both are and differ, every one worked out from the pairs as they were
before any change, for ROWPAINT-RECOLOUR, so that pairs swapped stay apart;
and for each of CHANGES (DIGIT . PAIR), the pair DIGIT paints with after.
Complexity: O(CHANGES)."
  (let ((olds (loop for (digit) in changes collect (rowpaint-pairs-pair pairs digit)))
        (journal '()) (mappings '()) (now '()))
    (loop for (digit . own) in changes
          for old in olds
          do (unless (equal own (gethash digit pairs))
               (if own (setf (gethash digit pairs) own) (remhash digit pairs))
               (push (rowpaint-pair-line digit (car own) (cdr own)) journal))
             (let ((new (rowpaint-pairs-pair pairs digit)))
               (push (cons digit new) now)
               (when (and old new (not (equal old new)))
                 (push (cons old new) mappings))))
    (values (nreverse journal) (nreverse mappings) (nreverse now))))

(defun rowpaint-give-pairs (colours pairs changes)
  "Give a file whose colours are COLOURS and whose own pairs are PAIRS (as
ROWPAINT-REPLAY gives them, both changed in place) the pairs CHANGES say
\(ROWPAINT-PAIR-CHANGES). The lines painted in a pair a digit gave before
are painted in the one it gives after, in one pass (ROWPAINT-RECOLOUR), and
the text painted in them so too. Three values: the journal's lines for what
changed, a list or a function giving them (ROWPAINT-JOURNAL-JOIN), NIL for
none; how many lines changed, a line whose painted text changed counted too;
and the pairs each digit changed paints with after, as ROWPAINT-PAIR-CHANGES
gives them. Complexity: O(runs x CHANGES)."
  (multiple-value-bind (journal mappings now) (rowpaint-pair-changes pairs changes)
    (if mappings
        (multiple-value-bind (changed count deltas given text-changed text-count)
            (rowpaint-change-runs colours :all (rowpaint-recolour mappings))
          (declare (ignore deltas given))
          (values (rowpaint-journal-join journal (and (or changed text-changed)
                                                      (rowpaint-run-changes-journal changed text-changed)))
                  (+ count text-count) now))
        (values journal 0 now))))

(defun rowpaint-round-colour (colour)
  "COLOUR, #rrggbb, its red, green and blue each rounded to the nearest of
sixteen steps, one of 4,096 colours, as the terminal rounds a program's
colours; NIL for NIL."
  (and colour (colour-hex (mapcar (lambda (c) (* 17 (round c 17))) (colour-components colour)))))

(defun rowpaint-colours-over-p (colours pairs most)
  "True when the pairs of colours COLOURS paints lines in and PAIRS, a file's
own pairs by digit (ROWPAINT-REPLAY), hold more than MOST colours, text and
grounds counted together. Complexity: O(the pairs)."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (pair (append (rowpaint-pairs-painted colours) (loop for pair being the hash-values of pairs collect pair))
                  nil)
      (dolist (colour (list (car pair) (cdr pair)))
        (when (and colour (not (gethash colour seen)))
          (setf (gethash colour seen) t)
          (when (> (hash-table-count seen) most)
            (return-from rowpaint-colours-over-p t)))))))

(defun rowpaint-theme-colours ()
  "The window's text colour and ground in the theme in force, (FG . BG), each
#rrggbb or NIL: what a colour a pair leaves out is drawn in."
  (cons (face-attribute :default :fg) (face-attribute :default :bg)))

(defun rowpaint-make-readable (colours pairs theme)
  "Take in place each pair of colours of COLOURS and PAIRS (a file's lines and
its own pairs, from outside) as it is shown. When they hold more than
*ROWPAINT-OUTSIDE-COLOURS-MOST* colours, each is rounded to one of 4,096
\(ROWPAINT-ROUND-COLOUR), so that a file from outside makes no more faces than
the terminal does; fewer are left as they are. A pair whose text colour and
ground stand less than *ROWPAINT-LEAST-CONTRAST* apart, a colour left out
taken as the window's (THEME, (FG . BG), as ROWPAINT-THEME-COLOURS gave it on
the editor's thread), is made readable: its ground kept, its text drawn in
THEME's text or ground colour, whichever reads better on it
\(READABLE-TEXT-COLOUR), as the terminal draws a program's unreadable text.
Painted text that leaves a colour out is drawn in that of the line under it:
it is judged on each painted line under it too, and where it reads under
*ROWPAINT-LEAST-CONTRAST* on one it is given the colours it left out, its
ground THEME's when it had none, its text made readable on its ground; when
THEME has no ground either, it is left as it is and not counted. No
face is looked at, so a job's thread may call it. Each pair is worked out
once, however many lines it paints. How many pairs and pieces were made
readable, and true as a second value when the colours were rounded.
Complexity: O(the pairs + runs + the runs of lines under each piece leaving
a colour out)."
  (let ((made 0)
        (text (car theme))
        (paper (cdr theme))
        (over (rowpaint-colours-over-p colours pairs *rowpaint-outside-colours-most*))
        (rounded (make-hash-table :test 'equal))
        (shown (make-hash-table :test 'equal)))
    (labels ((readable-p (fg bg)
               (let ((ratio (and fg bg (contrast-ratio fg bg))))
                 (not (and ratio (< ratio *rowpaint-least-contrast*)))))
             (round-colour (colour)
               (if (and colour over)
                   (or (gethash colour rounded) (setf (gethash colour rounded) (rowpaint-round-colour colour)))
                   colour))
             (mend (colours)
               ;; the pair as it is shown
               (let* ((colours (if over (cons (round-colour (car colours)) (round-colour (cdr colours))) colours))
                      (fg (or (car colours) text)) (bg (or (cdr colours) paper))
                      (readable (and (not (readable-p fg bg)) bg (colour-hex (readable-text-colour bg text paper)))))
                 (cond (readable (incf made) (cons readable (cdr colours)))
                       (t colours))))
             (own (pair)
               ;; the colours a piece left out given, so that no line under it changes how it reads
               (let ((fg (or (car pair) text)) (bg (or (cdr pair) paper)))
                 (cons (if (or (null bg) (readable-p fg bg)) fg (colour-hex (readable-text-colour bg text paper)))
                       bg)))
             (unreadable-p (first last pair)
               ;; true when the piece reads under the least contrast on a painted line under it
               (map-rowpaint-runs (lambda (line-first line-last line-pair)
                                    (declare (ignore line-first line-last))
                                    (unless (readable-p (or (car pair) (car line-pair) text)
                                                        (or (cdr pair) (cdr line-pair) paper))
                                      (return-from unreadable-p t)))
                                  colours :from (rowpaint-line-column first) :to (rowpaint-line-column last))
               nil))
      (dolist (pair (rowpaint-pairs-painted colours))
        (setf (gethash pair shown) (mend pair)))
      (rowpaint-change-runs colours :all (lambda (had) (values (gethash had shown had))))
      (loop for (digit . pair) in (loop for k being the hash-keys of pairs using (hash-value v) collect (cons k v))
            do (setf (gethash digit pairs) (mend pair)))
      (let ((places '()) (owns '()))
        (map-rowpaint-runs (lambda (first last pair)
                             (when (and (or (null (car pair)) (null (cdr pair))) (unreadable-p first last pair))
                               ;; with no ground in the theme either, nothing is known to make it read on
                               (let ((own (own pair)))
                                 (unless (equal own pair)
                                   (push (cons first last) places)
                                   (push own owns)))))
                           colours :text t)
        (when places
          (let ((owns (coerce (nreverse owns) 'simple-vector)))
            (incf made (length owns))
            (rowpaint-change-ranges colours #() (lambda (had index) (declare (ignore index)) had)
                                    (coerce (nreverse places) 'simple-vector)
                                    (lambda (had index) (declare (ignore had)) (svref owns index)))))))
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
\(ROWPAINT-REPLAY-KEPT) and written again shorter first when it holds more
than twice the lines its colours need and *ROWPAINT-JOURNAL-SLACK* more; else
those of the file of colours beside it when that is for this very file
\(STATE-JOURNAL-OR-BESIDE). Colours found in a journal of the first kind alone
are written into the journal of runs first (ROWPAINT-CARRY-OVER). Six values:
the colours (ROWPAINT-REPLAY), where they came from (:STATE, :BESIDE or NIL
for none), how many lines made no sense, words about the file beside it when
it was passed over, the file's own pairs of colours by digit, from the same
place, and the path of the journal of the first kind when this reading
carried its colours into the journal of runs and no line was added to it
since it was read (ROWPAINT-OLD-JOURNAL-SAME-P), to be deleted
\(FORGET-STATE-JOURNAL), else NIL. Signals an error when they are in a journal
of the first kind alone and the journal of runs is held by another session.
Reads files, so it is called in the background."
  (let ((journal (rowpaint-journal-path sum)) (old (rowpaint-old-journal-path sum)) (forget nil))
    (multiple-value-bind (colours bad pairs meta count carry stamp) (rowpaint-replay-kept sum)
      (declare (ignore meta))
      (cond ((not carry))
            ((rowpaint-carry-over sum carry)
             ;; read as it is now: another session may have written it first
             (setf forget (and (rowpaint-old-journal-same-p sum stamp) old)
                   (values colours bad pairs) (rowpaint-replay-journal journal)))
            ;; a change kept now would go into a journal of runs without them
            (t (error "the colours of ~a are held by another session" (native-file-name path))))
      (if (plusp count)
          (progn
            (when (and (not carry)
                       (> count (+ (* 2 (+ (length (rowpaint-pairs-painted colours)) (hash-table-count pairs)))
                                   *rowpaint-journal-slack*))
                       (state-journal-compact journal #'rowpaint-live-lines :slack *rowpaint-journal-slack* :pieces t))
              ;; written again: read as it is now, lines another session added meanwhile with it
              (setf (values colours bad pairs) (rowpaint-replay-journal journal)))
            (values colours :state bad nil pairs forget))
          (multiple-value-bind (lines source note fields)
              (state-journal-or-beside journal (rowpaint-beside-path path) *rowpaint-file-heading* sum
                                       :most-octets *rowpaint-file-most* :most-lines *rowpaint-file-lines-most*)
            (multiple-value-bind (colours bad pairs) (rowpaint-replay lines)
              (values colours source bad (rowpaint-beside-note path note fields) pairs nil)))))))

(defun rowpaint-first-painted (colours most)
  "What COLOURS, a file's colours, paints first, as four values: the first
MOST lines (from 0) it paints, in order; how many it paints in all; the first
MOST pieces of its painted text, in order, each (FIRST LAST PAIR), FIRST and
LAST places (ROWPAINT-POSITION); and how many pieces there are in all.
Complexity: O(log runs + MOST)."
  (let* ((colours (rowpaint-runs-snapshot colours)) (lines '()) (pieces '()) (left most))
    (block found
      (map-rowpaint-runs (lambda (first last pair)
                           (declare (ignore pair))
                           (loop for line from first to last
                                 do (when (<= left 0) (return-from found))
                                    (push line lines)
                                    (decf left)))
                         colours))
    (setf left most)
    (block found
      (map-rowpaint-runs (lambda (first last pair)
                           (when (<= left 0) (return-from found))
                           (push (list first last pair) pieces)
                           (decf left))
                         colours :text t))
    (values (nreverse lines) (rowpaint-painted-count colours) (nreverse pieces) (rowpaint-runs-count colours t))))
