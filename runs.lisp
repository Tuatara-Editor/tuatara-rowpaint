;;;; runs.lisp --- The colours of a file as runs of lines and of text painted alike, changed by copying.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:rowpaint)

;;; The colours of one file are two stores of the same kind: one of lines
;;; (from 0), one of places in the text, a place being a line and a column in
;;; one number (ROWPAINT-POSITION). Each holds runs FIRST..LAST painted in one
;;; pair (FG . BG), in order, apart, and joined when two touch with the same
;;; pair, so that a span of text across a million lines is one run. The runs
;;; sit in chunks of at most +ROWPAINT-CHUNK-RUNS+, each but the last at least
;;; a quarter full, each a simple vector of FIRST LAST PAIR triples. A change
;;; builds new roots that share every chunk it did not touch; a reader takes
;;; the roots once and needs no lock.

(defconstant +rowpaint-chunk-runs+ 256
  "The most runs one chunk of a file's colours holds.")

(defconstant +rowpaint-line-columns+ (expt 2 31)
  "How many lines may hold painted text, and how many columns of a line: a
place in the text is one number made of both (ROWPAINT-POSITION), each below
this.")

(declaim (inline rowpaint-position))
(defun rowpaint-position (line column)
  "The place of COLUMN of LINE (both from 0, each below
+ROWPAINT-LINE-COLUMNS+) in a file's text, as one number: places follow the
order of the text. Complexity: O(1)."
  (+ (* line +rowpaint-line-columns+) column))

(defun rowpaint-line-column (position)
  "The line and the column (both from 0) of POSITION, a place in a file's text
\(ROWPAINT-POSITION), as two values. Complexity: O(1)."
  (floor position +rowpaint-line-columns+))

(defun rowpaint-line-end ()
  "The last column of a line, which stands for its end: painted text going on
to the next line covers its line to it. Complexity: O(1)."
  (1- +rowpaint-line-columns+))

(defstruct (rowpaint-runs-root (:constructor make-rowpaint-runs-root (chunks firsts painted runs counts pieces)))
  "One state of one store of a file's colours, its lines or its text, never
changed once made: CHUNKS, a simple vector of chunks in order; FIRSTS, the
first line or place of each chunk; PAINTED, how many lines or places are
painted; RUNS, how many runs the chunks hold; COUNTS, a table from each pair to
how many lines or places it paints; PIECES, a table from each pair to how many
runs it paints, NIL in the store of lines."
  (chunks #() :type simple-vector :read-only t)
  (firsts (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*)) :read-only t)
  (painted 0 :type (integer 0) :read-only t)
  (runs 0 :type fixnum :read-only t)
  (counts (make-hash-table :test 'equal) :type hash-table :read-only t)
  (pieces nil :type (or null hash-table) :read-only t))

(defvar *rowpaint-empty-text-root*
  (make-rowpaint-runs-root #() (make-array 0 :element-type 'fixnum) 0 0 (make-hash-table :test 'equal)
                           (make-hash-table :test 'equal))
  "A store of a file's painted text with nothing painted.")

(defvar *rowpaint-empty-rows-root*
  (make-rowpaint-runs-root #() (make-array 0 :element-type 'fixnum) 0 0 (make-hash-table :test 'equal) nil)
  "A store of a file's painted lines with nothing painted.")

(defstruct (rowpaint-roots (:constructor make-rowpaint-roots (rows text)))
  "One state of a file's colours, never changed once made: ROWS, the store of
its painted lines, and TEXT, that of its painted text (ROWPAINT-RUNS-ROOT),
so that a reader takes both at once."
  (rows *rowpaint-empty-rows-root* :type rowpaint-runs-root :read-only t)
  (text *rowpaint-empty-text-root* :type rowpaint-runs-root :read-only t))

(defvar *rowpaint-no-roots* (make-rowpaint-roots *rowpaint-empty-rows-root* *rowpaint-empty-text-root*)
  "The colours of a file with nothing painted.")

(defstruct (rowpaint-colours (:constructor make-rowpaint-colours (&optional (roots *rowpaint-no-roots*))))
  "The colours of a file's lines and text, as runs painted alike. Read from any
thread; changed by one thread at a time (ROWPAINT-CHANGE-RUNS)."
  (roots *rowpaint-no-roots* :type rowpaint-roots))

(defun rowpaint-root (colours &optional text)
  "The store of COLOURS, a file's colours, as it is now: that of its painted
text when TEXT is true, else that of its lines. Complexity: O(1)."
  (let ((roots (rowpaint-colours-roots colours)))
    (if text (rowpaint-roots-text roots) (rowpaint-roots-rows roots))))

(defun rowpaint-runs-snapshot (colours)
  "A copy of COLOURS, a file's colours, for work in the background to read or
change while COLOURS is shown; a change to one is not seen in the other.
Complexity: O(1)."
  (make-rowpaint-colours (rowpaint-colours-roots colours)))

(defun rowpaint-painted-count (colours)
  "How many lines COLOURS, a file's colours, paints. Complexity: O(1)."
  (rowpaint-runs-root-painted (rowpaint-root colours)))

(defun rowpaint-runs-count (colours &optional text)
  "How many runs of lines painted alike COLOURS, a file's colours, holds, or
with TEXT true how many pieces of painted text, a piece being text painted
alike however many lines it covers. Complexity: O(1)."
  (rowpaint-runs-root-runs (rowpaint-root colours text)))

(defun rowpaint-pair-counts (colours &optional text)
  "A table from each pair (FG . BG) COLOURS, a file's colours, paints lines in
to how many lines it paints, or with TEXT true from each pair it paints text in
to how many pieces of text it paints (ROWPAINT-RUNS-COUNT), as they are now;
the table is never changed, a change to COLOURS makes a new one.
Complexity: O(1)."
  (let ((root (rowpaint-root colours text)))
    (if text (rowpaint-runs-root-pieces root) (rowpaint-runs-root-counts root))))

(defun rowpaint-pair-count (colours pair)
  "How many lines COLOURS, a file's colours, paints in PAIR, a pair (FG . BG).
Complexity: O(1)."
  (values (gethash pair (rowpaint-pair-counts colours) 0)))

(defun rowpaint-pairs-painted (colours)
  "The pairs (FG . BG) COLOURS, a file's colours, paints lines or text in, in
no order. Complexity: O(pairs)."
  (let ((roots (rowpaint-colours-roots colours)) (seen (make-hash-table :test 'equal)) (pairs '()))
    (dolist (root (list (rowpaint-roots-rows roots) (rowpaint-roots-text roots)))
      (loop for pair being the hash-keys of (rowpaint-runs-root-counts root)
            unless (gethash pair seen)
              do (setf (gethash pair seen) t)
                 (push pair pairs)))
    pairs))

(defun rowpaint-painted-p (colours)
  "True when COLOURS, a file's colours, paints a line or some text.
Complexity: O(1)."
  (let ((roots (rowpaint-colours-roots colours)))
    (or (plusp (rowpaint-runs-root-runs (rowpaint-roots-rows roots)))
        (plusp (rowpaint-runs-root-runs (rowpaint-roots-text roots))))))

(defun rowpaint-chunk-at (root at)
  "The index of the chunk of ROOT, a store (ROWPAINT-RUNS-ROOT), whose runs AT
falls among or after: the last chunk starting at or before AT, 0 when none
does, NIL when ROOT has no chunk. Complexity: O(log chunks)."
  (let* ((firsts (rowpaint-runs-root-firsts root)) (low 0) (high (length firsts)))
    (declare (type fixnum low high))
    (when (plusp high)
      ;; the first chunk starting after AT, by halves
      (loop while (< low high)
            do (let ((mid (ash (+ low high) -1)))
                 (if (> (aref firsts mid) at) (setf high mid) (setf low (1+ mid)))))
      (max 0 (1- low)))))

(defun rowpaint-run-at (chunk at)
  "The index in CHUNK, a chunk of runs, of the first run that ends at or after
AT, or the number of runs when none does. Complexity: O(log runs)."
  (let ((low 0) (high (floor (length chunk) 3)))
    (declare (type fixnum low high))
    (loop while (< low high)
          do (let ((mid (ash (+ low high) -1)))
               (if (< (the fixnum (svref chunk (+ (* 3 mid) 1))) at) (setf low (1+ mid)) (setf high mid))))
    low))

(defun rowpaint-root-run (root at)
  "The run of ROOT, a store (ROWPAINT-RUNS-ROOT), that ends at or after AT and
comes first, as three values, FIRST, LAST and PAIR; NIL when none does.
Complexity: O(log runs)."
  (let ((index (rowpaint-chunk-at root at)) (chunks (rowpaint-runs-root-chunks root)))
    (when index
      (loop for i from index below (length chunks)
            for chunk = (svref chunks i)
            for run = (* 3 (rowpaint-run-at chunk at))
            when (< run (length chunk))
              return (values (svref chunk run) (svref chunk (+ run 1)) (svref chunk (+ run 2)))))))

(defun rowpaint-colours-at (colours line)
  "The pair (FG . BG) LINE (from 0) is painted in by COLOURS, a file's
colours, or NIL. Complexity: O(log runs)."
  (multiple-value-bind (first last pair) (rowpaint-root-run (rowpaint-root colours) line)
    (declare (ignore last))
    (and first (<= first line) pair)))

(defun rowpaint-runs-meet-p (colours from to &optional text)
  "True when a run of COLOURS, a file's colours, meets lines FROM to TO, or
with TEXT true a piece of its painted text meets the places FROM to TO
\(ROWPAINT-POSITION). Makes nothing. Complexity: O(log runs)."
  (let ((first (rowpaint-root-run (rowpaint-root colours text) from)))
    (and first (<= first to))))

(defun map-rowpaint-runs (function colours &key (from 0) (to most-positive-fixnum) text)
  "Call FUNCTION with FIRST, LAST and PAIR for each run of lines COLOURS, a
file's colours, paints alike that meets lines FROM to TO, in order: the whole
run, from FIRST to LAST (from 0), each painted in PAIR (FG . BG). With TEXT
true, each piece of its painted text that meets the places FROM to TO, FIRST
and LAST the places (ROWPAINT-POSITION) of its first character and its last.
Reads the colours as they were when called. Complexity: O(log runs + runs
met)."
  (let* ((root (rowpaint-root colours text)) (chunks (rowpaint-runs-root-chunks root))
         (index (rowpaint-chunk-at root from)))
    (when index
      (loop for i from index below (length chunks)
            for chunk = (svref chunks i)
            do (loop for at from (if (= i index) (* 3 (rowpaint-run-at chunk from)) 0) below (length chunk) by 3
                     do (when (> (svref chunk at) to)
                          (return-from map-rowpaint-runs nil))
                        (funcall function (svref chunk at) (svref chunk (+ at 1)) (svref chunk (+ at 2))))))
    nil))

(defun rowpaint-shown-pairs (colours lines pieces)
  "The pairs (FG . BG) that LINES and PIECES of COLOURS, a file's colours, are
shown in, each once, NIL in a pair standing for the window's colour: each run
of lines meeting LINES, a vector of ranges (FIRST . LAST) of lines from 0 in
order or :ALL, in its pair; and each piece of painted text meeting those lines
or PIECES, a vector of (FIRST . LAST), places (ROWPAINT-POSITION), in its pair
with a colour it leaves out taken from the line under it, and as it is where
no line under it is painted. Complexity: O((LINES + PIECES) log runs + runs
met, of lines and of text, + the runs of lines under each piece met)."
  (let ((seen (make-hash-table :test 'equal)) (pairs '()))
    (labels ((note (fg bg)
               (when (or fg bg)
                 (let ((pair (cons fg bg)))
                   (unless (gethash pair seen)
                     (setf (gethash pair seen) t)
                     (push pair pairs)))))
             (line-run (first last pair)
               (declare (ignore first last))
               (note (car pair) (cdr pair)))
             (piece (first last pair)
               (let ((next (rowpaint-line-column first)) (to (rowpaint-line-column last)))
                 (map-rowpaint-runs (lambda (line-first line-last line-pair)
                                      (when (> line-first next)
                                        (note (car pair) (cdr pair)))
                                      (note (or (car pair) (car line-pair)) (or (cdr pair) (cdr line-pair)))
                                      (setf next (max next (1+ line-last))))
                                    colours :from next :to to)
                 (when (<= next to)
                   (note (car pair) (cdr pair)))))
             (text (from to)
               (map-rowpaint-runs #'piece colours :from from :to to :text t)))
      (if (eq lines :all)
          (progn (map-rowpaint-runs #'line-run colours)
                 (text 0 most-positive-fixnum))
          (loop for (first . last) across lines
                do (map-rowpaint-runs #'line-run colours :from first :to last)
                   (when (< first +rowpaint-line-columns+)
                     (text (rowpaint-position first 0)
                           (rowpaint-position (min last (1- +rowpaint-line-columns+)) (rowpaint-line-end))))))
      (loop for (first . last) across pieces
            do (text first last)))
    pairs))

(defun rowpaint-lines-covered (changes)
  "On how many lines CHANGES, a list of (FIRST LAST . PAIR) in order, FIRST and
LAST places in a file's text (ROWPAINT-POSITION), fall, each line counted
once. Complexity: O(CHANGES)."
  (let ((count 0) (counted -1))
    (loop for (first last) in changes
          do (let ((from (max (1+ counted) (rowpaint-line-column first))) (to (rowpaint-line-column last)))
               (when (<= from to)
                 (incf count (1+ (- to from)))
                 (setf counted to))))
    count))

(defun rowpaint-ranges-in-order (ranges)
  "RANGES, a sequence of numbers and of ranges (FIRST . LAST) of them, as a
simple vector of ranges (FIRST . LAST) in order, apart and not touching.
Signals an error for a range whose FIRST is past its LAST.
Complexity: O(RANGES), O(RANGES log RANGES) when not given in order."
  (let ((ranges (map 'vector (lambda (each)
                               (cond ((atom each) (cons each each))
                                     ((> (car each) (cdr each))
                                      (error "rowpaint: the range ~d to ~d runs backwards" (car each) (cdr each)))
                                     (t (cons (car each) (cdr each)))))
                     ranges))
        (kept 0))
    (unless (loop for i from 1 below (length ranges) always (<= (car (aref ranges (1- i))) (car (aref ranges i))))
      (setf ranges (sort ranges #'< :key #'car)))
    (loop for range across ranges
          do (if (and (plusp kept) (<= (car range) (1+ (cdr (aref ranges (1- kept))))))
                 (setf (cdr (aref ranges (1- kept))) (max (cdr range) (cdr (aref ranges (1- kept)))))
                 (progn (setf (aref ranges kept) range) (incf kept))))
    (subseq ranges 0 kept)))

(defun rowpaint-text-ranges (lines pieces)
  "The stretches of text a change of LINES and PIECES meets, as two values: a
simple vector of (FIRST . LAST), places (ROWPAINT-POSITION) in order and
apart, and a vector of as many fixnums, each the index in PIECES of the piece
the stretch is, or -1 for text of LINES no piece covers. LINES is a vector of
\(FIRST . LAST), lines from 0, and PIECES one of (FIRST . LAST), places, each
in order and apart; a piece covers the text of LINES under it, and lines with
no place (past +ROWPAINT-LINE-COLUMNS+) are left out. Complexity: O(LINES +
PIECES)."
  (let ((made (make-array (+ (length lines) (* 2 (length pieces))) :fill-pointer 0))
        (tags (make-array (+ (length lines) (* 2 (length pieces))) :element-type 'fixnum :fill-pointer 0))
        (i 0) (j 0) (done -1))
    (flet ((out (first last tag)
             ;; FIRST..LAST but for what was put before it
             (let ((first (max first (1+ done))))
               (when (<= first last)
                 (vector-push (cons first last) made)
                 (vector-push tag tags)
                 (setf done last)))))
      ;; each turn puts a range of lines whole or a piece
      (loop while (and (< i (length lines)) (< (car (aref lines i)) +rowpaint-line-columns+))
            do (let* ((range (aref lines i))
                      (start (rowpaint-position (car range) 0))
                      (end (rowpaint-position (min (cdr range) (1- +rowpaint-line-columns+)) (rowpaint-line-end))))
                 (if (and (< j (length pieces)) (<= (car (aref pieces j)) end))
                     (let ((piece (aref pieces j)))
                       (out start (1- (car piece)) -1)
                       (out (car piece) (cdr piece) j)
                       (incf j))
                     (progn (out start end -1) (incf i)))))
      (loop while (< j (length pieces))
            do (out (car (aref pieces j)) (cdr (aref pieces j)) j) (incf j)))
    (values (coerce made 'simple-vector) tags)))

(defun rowpaint-root-change (root ranges function)
  "ROOT, a store of a file's colours (ROWPAINT-RUNS-ROOT), as a change leaves
it: each of RANGES, a vector of (FIRST . LAST) in order and apart, lines or
places, or :ALL for all ROOT paints, given the pair FUNCTION gives, called
with the pair each part of it had (NIL where none) and the index in RANGES of
the range it is in (NIL for :ALL), NIL taking the colours away. Five values:
the new root, ROOT itself when nothing changed; the changes, a list of (FIRST
LAST . PAIR) in order, PAIR NIL where colours went away; how many lines or
places changed; a table from each pair to how many more it paints (fewer when
below 0); and a table (EQUAL) of every pair FUNCTION gave, NIL left out,
whether or not what it was given for changed. When RANGES is empty nothing is
made and both tables are NIL. Complexity: O(RANGES log chunks + runs in the
chunks met + pairs), never O(lines) for lines painted alike; beyond the chunks
met and made, the tables of pairs and the work they take, a change that
changes something makes one copy of the vector of chunks and of their first
lines (O(chunks) pointers and fixnums copied, no work for each chunk)."
  (when (and (not (eq ranges :all)) (zerop (length ranges)))
    (return-from rowpaint-root-change (values root nil 0 nil nil)))
  (let* ((chunks (rowpaint-runs-root-chunks root))
         (firsts (rowpaint-runs-root-firsts root))
         (all (eq ranges :all))
         (ranges (if all #() ranges))
         (next-range 0)
         ;; the chunks of the new root in order, each a chunk made or a span (START . END) of ROOT's chunks shared;
         ;; ROOT's chunks the new root no longer holds; and the runs not yet put in a chunk
         (parts (make-array 16 :adjustable t :fill-pointer 0))
         (dropped '())
         (pending (make-array (* 6 +rowpaint-chunk-runs+) :adjustable t :fill-pointer 0))
         (changes '()) (count 0) (deltas (make-hash-table :test 'equal)) (given (make-hash-table :test 'equal)))
    (labels ((last-part ()
               (and (plusp (length parts)) (aref parts (1- (length parts)))))
             (last-chunk ()
               ;; the last chunk of the new root so far, or NIL
               (let ((part (last-part)))
                 (if (consp part) (svref chunks (1- (cdr part))) part)))
             (take-back ()
               ;; the last chunk of the new root so far, taken out of it
               (let ((part (last-part)))
                 (if (consp part)
                     (let ((chunk (svref chunks (decf (cdr part)))))
                       (when (= (car part) (cdr part))
                         (vector-pop parts))
                       (push chunk dropped)
                       chunk)
                     (vector-pop parts))))
             (share (start end)
               ;; ROOT's chunks from START below END, as they are
               (when (< start end)
                 (let ((part (last-part)))
                   (if (and (consp part) (= (cdr part) start))
                       (setf (cdr part) end)
                       (vector-push-extend (cons start end) parts)))))
             (last-put-joins-p (first pair)
               ;; whether a run FIRST.. of PAIR touches the last run put, pending or in the last chunk, alike
               (let ((end (length pending)))
                 (if (plusp end)
                     (and (= first (1+ (aref pending (- end 2)))) (equal pair (aref pending (- end 1))))
                     (let ((chunk (last-chunk)))
                       (and chunk
                            (= first (1+ (svref chunk (- (length chunk) 2))))
                            (equal pair (svref chunk (- (length chunk) 1))))))))
             (flush ()
               ;; the pending runs as chunks of their own, split evenly
               (let* ((runs (floor (length pending) 3)) (made (ceiling runs +rowpaint-chunk-runs+)))
                 (dotimes (part made)
                   (vector-push-extend (subseq pending (* 3 (floor (* part runs) made))
                                               (* 3 (floor (* (1+ part) runs) made)))
                                       parts))
                 (setf (fill-pointer pending) 0)))
             (put (first last pair)
               ;; a run of the new colours, after every run put before it
               (cond ((last-put-joins-p first pair)
                      (when (zerop (length pending))
                        ;; the last chunk taken back as pending runs to join
                        (loop for each across (take-back) do (vector-push-extend each pending)))
                      (setf (aref pending (- (length pending) 2)) last))
                     (t (when (= (length pending) (* 6 +rowpaint-chunk-runs+))
                          ;; one full chunk made, so that what is left pending can still be split evenly
                          (vector-push-extend (subseq pending 0 (* 3 +rowpaint-chunk-runs+)) parts)
                          (replace pending pending :start2 (* 3 +rowpaint-chunk-runs+))
                          (setf (fill-pointer pending) (* 3 +rowpaint-chunk-runs+)))
                        (vector-push-extend first pending)
                        (vector-push-extend last pending)
                        (vector-push-extend pair pending))))
             (each-run (function chunk)
               (loop for at from 0 below (length chunk) by 3
                     do (funcall function (svref chunk at) (svref chunk (1+ at)) (svref chunk (+ at 2)))))
             (note (first last had now)
               ;; FIRST..LAST changed from HAD to NOW
               (let ((size (1+ (- last first))))
                 (incf count size)
                 (when had (incf (gethash had deltas 0) (- size)))
                 (when now (incf (gethash now deltas 0) size))
                 (if (and changes (= first (1+ (cadar changes))) (equal now (cddar changes)))
                     (setf (cadar changes) last)
                     (push (list* first last now) changes))))
             (piece (first last had index)
               ;; FIRST..LAST, painted in HAD or not painted, given new colours by range INDEX
               (let ((now (funcall function had index)))
                 (when now (setf (gethash now given) t))
                 (unless (equal now had)
                   (note first last had now))
                 (when now
                   (put first last (if (equal now had) had now)))))
             (keep (first last pair)
               (when pair (put first last pair)))
             (run-through (first last pair start end)
               ;; the run FIRST..LAST of PAIR (NIL for a gap) with the ranges meeting it changed, from START to END
               ;; of it
               (let ((at (max first start)) (stop (min last end)))
                 (loop while (<= at stop)
                       do (let ((range (and (< next-range (length ranges)) (aref ranges next-range))))
                            (cond ((or (null range) (> (car range) stop))
                                   (keep at stop pair) (setf at (1+ stop)))
                                  ((< at (car range))
                                   (keep at (1- (car range)) pair) (setf at (car range)))
                                  (t (let ((upto (min stop (cdr range))))
                                       (piece at upto pair next-range)
                                       (setf at (1+ upto))
                                       (when (= upto (cdr range)) (incf next-range)))))))))
             (chunk-touched-p (index)
               ;; whether a range meets the runs chunk INDEX holds or the gap after them
               (and (< next-range (length ranges))
                    (or (= index (1- (length chunks)))
                        (< (car (aref ranges next-range)) (aref firsts (1+ index))))))
             (change-chunk (index)
               ;; chunk INDEX, its runs and the gaps between them from the start of its runs to the next chunk, with
               ;; the ranges meeting it changed
               (let* ((chunk (svref chunks index))
                      (start (if (zerop index) 0 (svref chunk 0)))
                      (end (if (= index (1- (length chunks))) most-positive-fixnum (1- (aref firsts (1+ index))))))
                 (loop with from = start
                       for at from 0 below (length chunk) by 3
                       do (let ((first (svref chunk at)) (last (svref chunk (1+ at))))
                            (when (< from first)
                              (run-through from (1- first) nil start end))
                            (run-through first last (svref chunk (+ at 2)) start end)
                            (setf from (1+ last)))
                       finally (when (<= from end)
                                 (run-through from end nil start end)))
                 (push chunk dropped)))
             (take (index)
               ;; chunk INDEX, which no range meets: shared, or its runs put after a few pending runs or the run they
               ;; join, so that chunks stay at least a quarter full and the next chunk is shared again
               (let ((chunk (svref chunks index)))
                 (if (or (< 0 (length pending) (* 3 (floor +rowpaint-chunk-runs+ 4)))
                         (last-put-joins-p (svref chunk 0) (svref chunk 2)))
                     (progn (each-run #'put chunk) (flush) (push chunk dropped))
                     (progn (flush) (share index (1+ index)))))))
      (cond
        (all
         (loop for chunk across chunks
               do (each-run (lambda (first last pair) (piece first last pair nil)) chunk)
                  (push chunk dropped)))
        ((zerop (length chunks))
         (run-through 0 most-positive-fixnum nil 0 most-positive-fixnum))
        (t
         ;; the chunks a range meets changed; between them the first chunk taken, the rest shared as a span
         (let ((index 0))
           (loop while (< index (length chunks))
                 do (if (chunk-touched-p index)
                        (progn (change-chunk index) (incf index))
                        (let ((next (if (< next-range (length ranges))
                                        (max (1+ index) (rowpaint-chunk-at root (car (aref ranges next-range))))
                                        (length chunks))))
                          (take index)
                          (share (1+ index) next)
                          (setf index next)))))))
      (flush))
    (if (zerop count)
        (values root nil 0 deltas given)
        (flet ((changed (table deltas)
                 ;; TABLE, from pairs to numbers, with DELTAS added, as a new table
                 (let ((now (make-hash-table :test 'equal :size (max 16 (hash-table-count table)))))
                   (maphash (lambda (pair n) (setf (gethash pair now) n)) table)
                   (maphash (lambda (pair change)
                              (let ((n (+ (gethash pair now 0) change)))
                                (if (zerop n) (remhash pair now) (setf (gethash pair now) n))))
                            deltas)
                   now)))
          (let* ((size (loop for part across parts sum (if (consp part) (- (cdr part) (car part)) 1)))
                 (chunks-now (make-array size))
                 (firsts-now (make-array size :element-type 'fixnum))
                 (runs (rowpaint-runs-root-runs root))
                 (pieces (rowpaint-runs-root-pieces root))
                 (run-deltas (and pieces (make-hash-table :test 'equal))))
            ;; the runs, and the runs by pair when kept: those of the chunks dropped taken off, those made added
            (flet ((tally (chunk sign)
                     (incf runs (* sign (floor (length chunk) 3)))
                     (when run-deltas
                       (loop for at from 2 below (length chunk) by 3
                             do (incf (gethash (svref chunk at) run-deltas 0) sign)))))
              (dolist (chunk dropped)
                (tally chunk -1))
              (loop with at = 0
                    for part across parts
                    do (if (consp part)
                           (let ((start (car part)) (end (cdr part)))
                             (replace chunks-now chunks :start1 at :start2 start :end2 end)
                             (replace firsts-now firsts :start1 at :start2 start :end2 end)
                             (incf at (- end start)))
                           (progn (tally part 1)
                                  (setf (svref chunks-now at) part (aref firsts-now at) (svref part 0))
                                  (incf at)))))
            (values (make-rowpaint-runs-root chunks-now firsts-now
                                             (+ (rowpaint-runs-root-painted root)
                                                (loop for change being the hash-values of deltas sum change))
                                             runs
                                             (changed (rowpaint-runs-root-counts root) deltas)
                                             (and pieces (changed pieces run-deltas)))
                    (nreverse changes) count deltas given))))))

(defun rowpaint-change-ranges (colours ranges function &optional (pieces #()) piece-function)
  "Change COLOURS, a file's colours, as ROWPAINT-CHANGE-RUNS says, RANGES a
vector of (FIRST . LAST), lines from 0, in order and apart, or :ALL for the
lines and text painted (PIECES then empty); FUNCTION is called with the pair a
part had and the index in RANGES of the range it is in, NIL for :ALL. PIECES,
a vector of (FIRST . LAST), places in the text (ROWPAINT-POSITION) in order
and apart, is painted after, with the pairs PIECE-FUNCTION gives, called with
the pair a part had and the index in PIECES. Both stores are changed and
swapped in together. Values as ROWPAINT-CHANGE-RUNS gives them."
  (let* ((roots (rowpaint-colours-roots colours))
         (rows (rowpaint-roots-rows roots)) (text (rowpaint-roots-text roots)))
    (multiple-value-bind (text-ranges text-function)
        (cond ((eq ranges :all) (values :all function))
              ((and (zerop (rowpaint-runs-root-runs text)) (zerop (length pieces))) #())
              (t (multiple-value-bind (stretches tags)
                     (rowpaint-text-ranges (if (plusp (rowpaint-runs-root-runs text)) ranges #()) pieces)
                   (values stretches (lambda (had index)
                                       (let ((piece (aref tags index)))
                                         (and (>= piece 0) (funcall piece-function had piece))))))))
      (multiple-value-bind (rows-now changes count deltas given) (rowpaint-root-change rows ranges function)
        (multiple-value-bind (text-now text-changes text-count text-deltas text-given)
            (rowpaint-root-change text text-ranges text-function)
          (declare (ignore text-count text-deltas))
          (unless (and (eq rows-now rows) (eq text-now text))
            (setf (rowpaint-colours-roots colours) (make-rowpaint-roots rows-now text-now)))
          (values changes count deltas
                  (let ((pairs (and given (loop for pair being the hash-keys of given collect pair))))
                    (when text-given
                      (loop for pair being the hash-keys of text-given
                            unless (and given (gethash pair given))
                              do (push pair pairs)))
                    pairs)
                  text-changes (rowpaint-lines-covered text-changes)))))))

(defun rowpaint-change-runs (colours lines function &optional (pieces #()))
  "Change COLOURS, a file's colours: each of LINES, a list of lines (from 0)
and of ranges (FIRST . LAST) of them, or :ALL for every line and all the text
COLOURS paints, gets the colours FUNCTION gives: FUNCTION is called with the
pair (FG . BG) a part of them had, or NIL for what was not painted, once for
each such part, and gives a pair or NIL to take the colours away. The text
painted on LINES goes with their old colours (not with :ALL). Then each of
PIECES, a sequence of (FIRST . LAST), the text from place FIRST to place LAST
\(ROWPAINT-POSITION, both inside), gets the pair FUNCTION gives for each part
of it, called with the pair the part's text was painted in, NIL for none.
Readers of COLOURS on other threads see it before or after, never between. Six
values: the changes of lines, a list of (FIRST LAST . PAIR) in order with PAIR
NIL where colours went away; how many lines changed; a table from each pair to
how many more lines it paints (fewer when below 0), NIL when LINES is empty;
every pair FUNCTION gave, NIL left out, whether or not what it was given for
changed; the changes of text, a list of (FIRST LAST . PAIR), places in order;
and on how many lines the text changed. Signals an error for a range of LINES
or PIECES whose FIRST is past its LAST. Complexity: for each store, O((LINES +
PIECES) log chunks + runs in the chunks met + pairs), never O(lines) for lines
or text painted alike; beyond the chunks met and made, a store that changes
makes one copy of its vector of chunks and of their first lines (O(chunks)
pointers and fixnums copied, no work for each chunk)."
  (rowpaint-change-ranges colours (if (eq lines :all) :all (rowpaint-ranges-in-order lines))
                          (lambda (had index) (declare (ignore index)) (funcall function had))
                          (rowpaint-ranges-in-order pieces)
                          (lambda (had index) (declare (ignore index)) (funcall function had))))

(defun rowpaint-set-runs (colours runs pairs &optional (pieces #()) piece-pairs)
  "Paint each run of RUNS in COLOURS, a file's colours, in its own pair: RUNS
a vector of (FIRST . LAST), lines from 0, in order and apart, and PAIRS a
vector of as many pairs (FG . BG), each NIL to take the colours of its run
away; the text painted on them goes. Then each of PIECES, a vector of (FIRST .
LAST), places in the text (ROWPAINT-POSITION) in order and apart, is painted
in the pair of PIECE-PAIRS, a vector of as many, NIL taking its colours away.
Values as ROWPAINT-CHANGE-RUNS gives them. Complexity: as
ROWPAINT-CHANGE-RUNS, RUNS for LINES."
  (rowpaint-change-ranges colours runs (lambda (had index) (declare (ignore had)) (svref pairs index))
                          pieces (lambda (had index) (declare (ignore had)) (svref piece-pairs index))))

(defun rowpaint-set-latest-runs (colours firsts lasts pairs &optional text)
  "Paint COLOURS, a file's colours, as runs given in turn leave them, each
painting over those before it where they overlap: the Nth run is lines from
\(AREF FIRSTS N) to (AREF LASTS N) (from 0), or with TEXT true the text from
place (AREF FIRSTS N) to (AREF LASTS N) (ROWPAINT-POSITION), painted in (AREF
PAIRS N), a pair (FG . BG), or taken out of their colours for NIL. FIRSTS and
LASTS are vectors of fixnums and PAIRS a vector, of as many runs, in any
order. What no run reaches keeps its colours. Values as ROWPAINT-CHANGE-RUNS
gives them. Complexity: O(R log R), R the runs given, and that of
ROWPAINT-CHANGE-RUNS."
  (multiple-value-bind (runs given) (rowpaint-latest-runs firsts lasts pairs)
    (if text
        (rowpaint-set-runs colours #() #() runs given)
        (rowpaint-set-runs colours runs given))))

(defun rowpaint-latest-runs (firsts lasts pairs)
  "The runs given in turn leave, each over those before it where they
overlap: the Nth from (AREF FIRSTS N) to (AREF LASTS N) in (AREF PAIRS N),
FIRSTS and LASTS vectors of fixnums and PAIRS a vector of as many, in any
order. Two values: a simple vector of (FIRST . LAST), in order and apart, and
a simple vector of the pair each is painted in, NIL where the latest run
reaching it gave none; runs of one pair (EQ) that touch are joined, and what
no run reaches is left out. Complexity: O(R log R), R the runs given."
  (let* ((count (length firsts))
         (order (let ((order (make-array count :element-type 'fixnum)))
                  (dotimes (n count) (setf (aref order n) n))
                  (sort order #'< :key (lambda (n) (aref firsts n)))))
         ;; the runs that reach the place at hand, the latest given on top; those that ended taken off when on top
         (heap (make-array count :element-type 'fixnum)) (size 0)
         (runs (make-array 16 :adjustable t :fill-pointer 0)) (given (make-array 16 :adjustable t :fill-pointer 0))
         (next 0) (at 0))
    (declare (type fixnum size next at))
    (labels ((swap (a b) (rotatef (aref heap a) (aref heap b)))
             (heap-push (run)
               (setf (aref heap size) run)
               (loop with child = size
                     for parent = (ash (1- child) -1)
                     while (and (plusp child) (> (aref heap child) (aref heap parent)))
                     do (swap child parent) (setf child parent))
               (incf size))
             (heap-pop ()
               (decf size)
               (setf (aref heap 0) (aref heap size))
               (loop with parent = 0
                     for left = (1+ (* 2 parent))
                     for larger = (if (and (< (1+ left) size) (> (aref heap (1+ left)) (aref heap left)))
                                      (1+ left)
                                      left)
                     while (and (< left size) (> (aref heap larger) (aref heap parent)))
                     do (swap larger parent) (setf parent larger)))
             (out (first last pair)
               (let ((made (length runs)))
                 (if (and (plusp made) (= first (1+ (cdr (aref runs (1- made))))) (eq pair (aref given (1- made))))
                     (setf (cdr (aref runs (1- made))) last)
                     (progn (vector-push-extend (cons first last) runs (max 16 made))
                            (vector-push-extend pair given (max 16 made)))))))
      (loop
        (when (zerop size)
          (when (= next count) (return))
          (setf at (aref firsts (aref order next))))
        (loop while (and (< next count) (<= (aref firsts (aref order next)) at))
              do (heap-push (aref order next)) (incf next))
        (loop while (and (plusp size) (< (aref lasts (aref heap 0)) at))
              do (heap-pop))
        (when (plusp size)
          ;; the stretch from AT the latest run reaching it paints, up to where it or the next run begins
          (let* ((top (aref heap 0))
                 (end (if (< next count)
                          (min (aref lasts top) (1- (aref firsts (aref order next))))
                          (aref lasts top))))
            (out at end (aref pairs top))
            (if (= end most-positive-fixnum) (return) (setf at (1+ end)))))))
    (values (coerce runs 'simple-vector) (coerce given 'simple-vector))))
