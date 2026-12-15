;;;; runs.lisp --- The colours of a file as runs of lines and of text painted alike, changed by copying.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:rowpaint)

;;; The colours of one file are two stores of the same kind: one of lines
;;; (from 0), one of places in the text, a place being a line and a column in
;;; one number (ROWPAINT-POSITION). Each holds runs FIRST..LAST painted in one
;;; pair (FG . BG), in order, apart, and joined when two touch with the same
;;; pair, so that a span of text across a million lines is one run. The runs
;;; sit in chunks of at most +ROWPAINT-CHUNK-RUNS+, each but the last at least
;;; a quarter full, each a simple vector of FIRST LAST PAIR triples counted
;;; from the chunk's own first line or place. The chunks sit in a balanced
;;; tree (ROWPAINT-NODE) whose every node counts what is under it from a
;;; shift of its own, so that moving every run after an edit makes a new path
;;; to it and one shift changed, not a copy of every chunk. A change builds
;;; new roots that share every chunk and every part of the tree it did not
;;; touch; a reader takes the roots once and needs no lock.

(declaim (type fixnum *rowpaint-chunk-runs*))

(defparameter *rowpaint-chunk-runs* 64
  "The most runs one chunk of a file's colours holds. Not a constant, so that a
newer package loads over an older one in the same editor.")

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

(defstruct (rowpaint-node (:constructor %make-rowpaint-node (left right chunk base shift height size)))
  "One chunk of a store of a file's colours in a balanced tree of them (AVL),
never changed once made: CHUNK, a simple vector of FIRST LAST PAIR triples
counted from BASE, its first line or place; LEFT and RIGHT, the trees of the
chunks before it and after it, or NIL; SHIFT, added to what the node's parent
counts from, gives what BASE and the trees under it count from; HEIGHT and
SIZE, the levels and the chunks of the tree it heads."
  (left nil :read-only t)
  (right nil :read-only t)
  (chunk #() :type simple-vector :read-only t)
  (base 0 :type fixnum :read-only t)
  (shift 0 :type fixnum :read-only t)
  (height 1 :type fixnum :read-only t)
  (size 1 :type fixnum :read-only t))

(declaim (inline rowpaint-tree-height rowpaint-tree-size))
(defun rowpaint-tree-height (tree)
  "How many levels TREE, a tree of chunks (ROWPAINT-NODE) or NIL, has.
Complexity: O(1)."
  (if tree (rowpaint-node-height tree) 0))

(defun rowpaint-tree-size (tree)
  "How many chunks TREE, a tree of chunks (ROWPAINT-NODE) or NIL, holds.
Complexity: O(1)."
  (if tree (rowpaint-node-size tree) 0))

(defun rowpaint-tree-shifted (tree delta)
  "TREE, a tree of chunks or NIL, with every line or place in it moved on by
DELTA. Complexity: O(1)."
  (if (or (null tree) (zerop delta))
      tree
      (%make-rowpaint-node (rowpaint-node-left tree) (rowpaint-node-right tree) (rowpaint-node-chunk tree)
                           (rowpaint-node-base tree) (+ delta (rowpaint-node-shift tree))
                           (rowpaint-node-height tree) (rowpaint-node-size tree))))

(defun rowpaint-tree-node (left chunk base right)
  "A tree of LEFT's chunks, CHUNK counted from BASE, then RIGHT's, all three
counted alike, LEFT and RIGHT no more than one level apart. Complexity: O(1)."
  (%make-rowpaint-node left right chunk base 0
                       (1+ (max (rowpaint-tree-height left) (rowpaint-tree-height right)))
                       (+ 1 (rowpaint-tree-size left) (rowpaint-tree-size right))))

(defun rowpaint-tree-expose (tree)
  "The top of TREE, a tree of chunks, as four values counted as TREE's parent
counts: the tree of the chunks before it, its chunk, the line or place that
chunk counts from, and the tree of the chunks after it. Complexity: O(1)."
  (let ((shift (rowpaint-node-shift tree)))
    (values (rowpaint-tree-shifted (rowpaint-node-left tree) shift) (rowpaint-node-chunk tree)
            (+ shift (rowpaint-node-base tree)) (rowpaint-tree-shifted (rowpaint-node-right tree) shift))))

(defun rowpaint-tree-rotate-left (tree)
  "TREE, a tree of chunks whose right side is two levels higher than its
left, with its right top made its top. Complexity: O(1)."
  (multiple-value-bind (a chunk base b) (rowpaint-tree-expose tree)
    (multiple-value-bind (c top top-base d) (rowpaint-tree-expose b)
      (rowpaint-tree-node (rowpaint-tree-node a chunk base c) top top-base d))))

(defun rowpaint-tree-rotate-right (tree)
  "TREE, a tree of chunks whose left side is two levels higher than its
right, with its left top made its top. Complexity: O(1)."
  (multiple-value-bind (a chunk base b) (rowpaint-tree-expose tree)
    (multiple-value-bind (c top top-base d) (rowpaint-tree-expose a)
      (rowpaint-tree-node c top top-base (rowpaint-tree-node d chunk base b)))))

(defun rowpaint-tree-join-right (left chunk base right)
  "ROWPAINT-TREE-JOIN for LEFT more than one level higher than RIGHT."
  (multiple-value-bind (ll top top-base lr) (rowpaint-tree-expose left)
    (if (<= (rowpaint-tree-height lr) (1+ (rowpaint-tree-height right)))
        (let ((middle (rowpaint-tree-node lr chunk base right)))
          (if (<= (rowpaint-tree-height middle) (1+ (rowpaint-tree-height ll)))
              (rowpaint-tree-node ll top top-base middle)
              (rowpaint-tree-rotate-left
               (rowpaint-tree-node ll top top-base (rowpaint-tree-rotate-right middle)))))
        (let* ((middle (rowpaint-tree-join-right lr chunk base right))
               (joined (rowpaint-tree-node ll top top-base middle)))
          (if (<= (rowpaint-tree-height middle) (1+ (rowpaint-tree-height ll)))
              joined
              (rowpaint-tree-rotate-left joined))))))

(defun rowpaint-tree-join-left (left chunk base right)
  "ROWPAINT-TREE-JOIN for RIGHT more than one level higher than LEFT."
  (multiple-value-bind (rl top top-base rr) (rowpaint-tree-expose right)
    (if (<= (rowpaint-tree-height rl) (1+ (rowpaint-tree-height left)))
        (let ((middle (rowpaint-tree-node left chunk base rl)))
          (if (<= (rowpaint-tree-height middle) (1+ (rowpaint-tree-height rr)))
              (rowpaint-tree-node middle top top-base rr)
              (rowpaint-tree-rotate-right
               (rowpaint-tree-node (rowpaint-tree-rotate-left middle) top top-base rr))))
        (let* ((middle (rowpaint-tree-join-left left chunk base rl))
               (joined (rowpaint-tree-node middle top top-base rr)))
          (if (<= (rowpaint-tree-height middle) (1+ (rowpaint-tree-height rr)))
              joined
              (rowpaint-tree-rotate-right joined))))))

(defun rowpaint-tree-join (left chunk base right)
  "A balanced tree of LEFT's chunks, CHUNK counted from BASE, then RIGHT's,
all three counted alike. Complexity: O(1 + the levels LEFT and RIGHT stand
apart)."
  (let ((hl (rowpaint-tree-height left)) (hr (rowpaint-tree-height right)))
    (cond ((> hl (1+ hr)) (rowpaint-tree-join-right left chunk base right))
          ((> hr (1+ hl)) (rowpaint-tree-join-left left chunk base right))
          (t (rowpaint-tree-node left chunk base right)))))

(defun rowpaint-tree-split (tree index)
  "TREE, a tree of chunks or NIL, as two trees, counted as TREE's parent
counts: its first INDEX chunks and the rest. Complexity: O(log chunks)."
  (cond ((<= index 0) (values nil tree))
        ((>= index (rowpaint-tree-size tree)) (values tree nil))
        (t (multiple-value-bind (left chunk base right) (rowpaint-tree-expose tree)
             (let ((size (rowpaint-tree-size left)))
               (if (<= index size)
                   (multiple-value-bind (a b) (rowpaint-tree-split left index)
                     (values a (rowpaint-tree-join b chunk base right)))
                   (multiple-value-bind (a b) (rowpaint-tree-split right (- index size 1))
                     (values (rowpaint-tree-join left chunk base a) b))))))))

(defun rowpaint-tree-split-last (tree)
  "TREE, a tree of chunks, as three values: the tree of all its chunks but
the last, the last chunk, and the line or place it counts from. Complexity:
O(log chunks)."
  (multiple-value-bind (left chunk base right) (rowpaint-tree-expose tree)
    (if (null right)
        (values left chunk base)
        (multiple-value-bind (rest last last-base) (rowpaint-tree-split-last right)
          (values (rowpaint-tree-join left chunk base rest) last last-base)))))

(defun rowpaint-tree-concatenate (left right)
  "One balanced tree of the chunks of LEFT then those of RIGHT, trees of
chunks or NIL counted alike. Complexity: O(log chunks)."
  (cond ((null left) right)
        ((null right) left)
        (t (multiple-value-bind (rest chunk base) (rowpaint-tree-split-last left)
             (rowpaint-tree-join rest chunk base right)))))

(defun rowpaint-tree-replace (tree index chunk base delta)
  "TREE, a tree of chunks, with CHUNK, counted from BASE, in place of its
chunk INDEX (from 0), and every chunk after that moved on by DELTA, all
counted as TREE's parent counts. Its shape is kept: a node or two is made for
each level down to that chunk, and nothing else. Complexity: O(log chunks)."
  (declare (type fixnum index base delta))
  (let* ((shift (rowpaint-node-shift tree)) (base (- base shift))
         (left (rowpaint-node-left tree)) (right (rowpaint-node-right tree)) (size (rowpaint-tree-size left)))
    (declare (type fixnum shift size))
    (flet ((node (left right chunk base)
             (%make-rowpaint-node left right chunk base shift (rowpaint-node-height tree) (rowpaint-node-size tree))))
      (cond ((< index size)
             (node (rowpaint-tree-replace left index chunk base delta) (rowpaint-tree-shifted right delta)
                   (rowpaint-node-chunk tree) (+ delta (rowpaint-node-base tree))))
            ((= index size) (node left (rowpaint-tree-shifted right delta) chunk base))
            (t (node left (rowpaint-tree-replace right (- index size 1) chunk base delta)
                     (rowpaint-node-chunk tree) (rowpaint-node-base tree)))))))

(defun rowpaint-tree-slice (tree start end)
  "The tree of the chunks of TREE, a tree of chunks, from index START below
END, counted as TREE's parent counts. Complexity: O(log chunks)."
  (values (rowpaint-tree-split (nth-value 1 (rowpaint-tree-split tree start)) (- end start))))

(defun rowpaint-tree-build (chunks bases &optional (start 0) (end (length chunks)))
  "A balanced tree of the chunks of CHUNKS from START below END, a vector,
each counted from the line or place at the same index of BASES. Complexity:
O(END - START)."
  (when (< start end)
    (let ((middle (ash (+ start end) -1)))
      (rowpaint-tree-node (rowpaint-tree-build chunks bases start middle) (aref chunks middle) (aref bases middle)
                          (rowpaint-tree-build chunks bases (1+ middle) end)))))

(defun rowpaint-tree-nth (tree index)
  "Chunk INDEX (from 0) of TREE, a tree of chunks, and the line or place it
counts from, as two values. Complexity: O(log chunks)."
  (let ((frame 0) (node tree))
    (declare (type fixnum frame index))
    (loop (let* ((here (+ frame (rowpaint-node-shift node))) (left (rowpaint-node-left node))
                 (size (rowpaint-tree-size left)))
            (cond ((< index size) (setf node left))
                  ((= index size) (return (values (rowpaint-node-chunk node) (+ here (rowpaint-node-base node)))))
                  (t (decf index (1+ size)) (setf node (rowpaint-node-right node))))
            (setf frame here)))))

(defun rowpaint-tree-index-at (tree at)
  "The index of the last chunk of TREE, a tree of chunks, that starts at or
before AT, a line or place; 0 when none does, NIL when TREE is NIL.
Complexity: O(log chunks)."
  (when tree
    (let ((frame 0) (index 0) (best 0) (node tree))
      (declare (type fixnum frame index best))
      (loop while node
            do (let* ((here (+ frame (rowpaint-node-shift node))) (left (rowpaint-node-left node))
                      (at-node (+ index (rowpaint-tree-size left))))
                 (if (> (+ here (rowpaint-node-base node)) at)
                     (setf node left)
                     (setf best at-node index (1+ at-node) node (rowpaint-node-right node)))
                 (setf frame here)))
      best)))

(defun rowpaint-tree-walk (function tree &optional (start 0))
  "Call FUNCTION with each chunk of TREE, a tree of chunks or NIL, from chunk
START (from 0) on, in order, and the line or place it counts from, until it
returns true; true then. Makes nothing. Complexity: O(log chunks + the
chunks walked)."
  (declare (type function function))
  (labels ((walk (node frame start)
             (declare (type fixnum frame start))
             (when node
               (let* ((here (+ frame (rowpaint-node-shift node))) (left (rowpaint-node-left node))
                      (size (rowpaint-tree-size left)))
                 (or (and (< start size) (walk left here start))
                     (and (<= start size)
                          (funcall function (rowpaint-node-chunk node) (+ here (rowpaint-node-base node))))
                     (walk (rowpaint-node-right node) here (max 0 (- start size 1))))))))
    (walk tree 0 start)))

(defstruct (rowpaint-runs-root (:constructor make-rowpaint-runs-root (tree painted runs counts pieces)))
  "One state of one store of a file's colours, its lines or its text, never
changed once made: TREE, a balanced tree of its chunks in order (ROWPAINT-NODE)
or NIL; PAINTED, how many lines or places are painted; RUNS, how many runs the
chunks hold; COUNTS, a table from each pair to how many lines or places it
paints; PIECES, a table from each pair to how many runs it paints, NIL in the
store of lines."
  (tree nil :type (or null rowpaint-node) :read-only t)
  (painted 0 :type (integer 0) :read-only t)
  (runs 0 :type fixnum :read-only t)
  (counts (make-hash-table :test 'equal) :type hash-table :read-only t)
  (pieces nil :type (or null hash-table) :read-only t))

(defvar *rowpaint-empty-text-root*
  (make-rowpaint-runs-root nil 0 0 (make-hash-table :test 'equal) (make-hash-table :test 'equal))
  "A store of a file's painted text with nothing painted.")

(defvar *rowpaint-empty-rows-root*
  (make-rowpaint-runs-root nil 0 0 (make-hash-table :test 'equal) nil)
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
  (rowpaint-tree-index-at (rowpaint-runs-root-tree root) at))

(defun rowpaint-run-at (chunk base at)
  "The index in CHUNK, a chunk of runs counted from BASE, its first line or
place, of the first run that ends at or after AT, or the number of runs when
none does. Complexity: O(log runs)."
  (let ((low 0) (high (floor (length chunk) 3)) (at (- at base)))
    (declare (type fixnum low high))
    (loop while (< low high)
          do (let ((mid (ash (+ low high) -1)))
               (if (< (the fixnum (svref chunk (+ (* 3 mid) 1))) at) (setf low (1+ mid)) (setf high mid))))
    low))

(defun rowpaint-root-run (root at)
  "The run of ROOT, a store (ROWPAINT-RUNS-ROOT), that ends at or after AT and
comes first, as three values, FIRST, LAST and PAIR; NIL when none does.
Complexity: O(log runs)."
  (let ((index (rowpaint-chunk-at root at)) (tree (rowpaint-runs-root-tree root)))
    ;; in the chunk starting at or before AT, else the first run of the next
    (when index
      (loop for i from index below (rowpaint-tree-size tree)
            do (multiple-value-bind (chunk base) (rowpaint-tree-nth tree i)
                 (let ((run (* 3 (rowpaint-run-at chunk base at))))
                   (when (< run (length chunk))
                     (return (values (+ base (svref chunk run)) (+ base (svref chunk (+ run 1)))
                                     (svref chunk (+ run 2)))))))))))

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
  (let* ((root (rowpaint-root colours text)) (index (rowpaint-chunk-at root from)))
    (when index
      (flet ((each (chunk base)
               ;; the first chunk from its first run reaching FROM, those after it whole (they start past FROM)
               (loop for at from (if (> base from) 0 (* 3 (rowpaint-run-at chunk base from))) below (length chunk) by 3
                     do (when (> (+ base (svref chunk at)) to)
                          (return-from each t))
                        (funcall function (+ base (svref chunk at)) (+ base (svref chunk (+ at 1)))
                                 (svref chunk (+ at 2))))))
        (declare (dynamic-extent #'each))
        (rowpaint-tree-walk #'each (rowpaint-runs-root-tree root) index)))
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

(defun rowpaint-chunk-from (chunk)
  "CHUNK, a simple vector of FIRST LAST PAIR triples, its lines or places as
they are, made to count them from its first, in place; CHUNK. Complexity:
O(CHUNK)."
  (let ((base (svref chunk 0)))
    (loop for at from 0 below (length chunk) by 3
          do (decf (svref chunk at) base)
             (decf (svref chunk (1+ at)) base))
    chunk))

(defun rowpaint-counts-changed (table deltas)
  "TABLE, from each pair to a number, with DELTAS, a table from pairs to what
is added to them, added: a new table, a pair coming to 0 left out; TABLE
itself, never changed, when DELTAS is NIL or adds nothing. Complexity:
O(TABLE + DELTAS), O(DELTAS) when it adds nothing."
  (if (or (null deltas) (loop for change being the hash-values of deltas always (zerop change)))
      table
      (let ((now (make-hash-table :test 'equal :size (max 16 (hash-table-count table)))))
        (maphash (lambda (pair n) (setf (gethash pair now) n)) table)
        (maphash (lambda (pair change)
                   (let ((n (+ (gethash pair now 0) change)))
                     (if (zerop n) (remhash pair now) (setf (gethash pair now) n))))
                 deltas)
        now)))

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
chunks met + pairs), never O(lines) for lines painted alike and never
O(chunks) for the chunks not met, which are shared."
  (when (and (not (eq ranges :all)) (zerop (length ranges)))
    (return-from rowpaint-root-change (values root nil 0 nil nil)))
  (let* ((tree (rowpaint-runs-root-tree root))
         (chunk-count (rowpaint-tree-size tree))
         (all (eq ranges :all))
         (ranges (if all #() ranges))
         (next-range 0)
         ;; the chunks of the new root in order, each a chunk made, its runs counted from 0 until the root is made, or
         ;; a span (START . END) of ROOT's chunks shared; ROOT's chunks the new root no longer holds; and the runs not
         ;; yet put in a chunk
         (parts (make-array 16 :adjustable t :fill-pointer 0))
         (dropped '())
         (pending (make-array (* 6 *rowpaint-chunk-runs*) :adjustable t :fill-pointer 0))
         (changes '()) (count 0) (deltas (make-hash-table :test 'equal)) (given (make-hash-table :test 'equal)))
    (labels ((last-part ()
               (and (plusp (length parts)) (aref parts (1- (length parts)))))
             (last-chunk ()
               ;; the last chunk of the new root so far and the line or place its runs are counted from, or NIL
               (let ((part (last-part)))
                 (if (consp part)
                     (rowpaint-tree-nth tree (1- (cdr part)))
                     (values part 0))))
             (take-back ()
               ;; the last chunk of the new root so far, taken out of it, and what its runs are counted from
               (let ((part (last-part)))
                 (if (consp part)
                     (multiple-value-bind (chunk base) (rowpaint-tree-nth tree (decf (cdr part)))
                       (when (= (car part) (cdr part))
                         (vector-pop parts))
                       (push chunk dropped)
                       (values chunk base))
                     (values (vector-pop parts) 0))))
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
                     (multiple-value-bind (chunk base) (last-chunk)
                       (and chunk
                            (= first (+ base 1 (svref chunk (- (length chunk) 2))))
                            (equal pair (svref chunk (- (length chunk) 1))))))))
             (flush ()
               ;; the pending runs as chunks of their own, split evenly
               (let* ((runs (floor (length pending) 3)) (made (ceiling runs *rowpaint-chunk-runs*)))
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
                        (multiple-value-bind (chunk base) (take-back)
                          (loop for at from 0 below (length chunk) by 3
                                do (vector-push-extend (+ base (svref chunk at)) pending)
                                   (vector-push-extend (+ base (svref chunk (1+ at))) pending)
                                   (vector-push-extend (svref chunk (+ at 2)) pending))))
                      (setf (aref pending (- (length pending) 2)) last))
                     (t (when (= (length pending) (* 6 *rowpaint-chunk-runs*))
                          ;; one full chunk made, so that what is left pending can still be split evenly
                          (vector-push-extend (subseq pending 0 (* 3 *rowpaint-chunk-runs*)) parts)
                          (replace pending pending :start2 (* 3 *rowpaint-chunk-runs*))
                          (setf (fill-pointer pending) (* 3 *rowpaint-chunk-runs*)))
                        (vector-push-extend first pending)
                        (vector-push-extend last pending)
                        (vector-push-extend pair pending))))
             (each-run (function index)
               ;; FUNCTION called with each run of ROOT's chunk INDEX, its lines or places as they are
               (multiple-value-bind (chunk base) (rowpaint-tree-nth tree index)
                 (each-run-of function chunk base)))
             (each-run-of (function chunk base)
               (loop for at from 0 below (length chunk) by 3
                     do (funcall function (+ base (svref chunk at)) (+ base (svref chunk (1+ at)))
                                 (svref chunk (+ at 2)))))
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
                    (or (= index (1- chunk-count))
                        (< (car (aref ranges next-range)) (nth-value 1 (rowpaint-tree-nth tree (1+ index)))))))
             (change-chunk (index)
               ;; chunk INDEX, its runs and the gaps between them from the start of its runs to the next chunk, with
               ;; the ranges meeting it changed
               (multiple-value-bind (chunk base) (rowpaint-tree-nth tree index)
                 (let ((start (if (zerop index) 0 base))
                       (end (if (= index (1- chunk-count))
                                most-positive-fixnum
                                (1- (nth-value 1 (rowpaint-tree-nth tree (1+ index)))))))
                   (loop with from = start
                         for at from 0 below (length chunk) by 3
                         do (let ((first (+ base (svref chunk at))) (last (+ base (svref chunk (1+ at)))))
                              (when (< from first)
                                (run-through from (1- first) nil start end))
                              (run-through first last (svref chunk (+ at 2)) start end)
                              (setf from (1+ last)))
                         finally (when (<= from end)
                                   (run-through from end nil start end)))
                   (push chunk dropped))))
             (take (index)
               ;; chunk INDEX, which no range meets: shared, or its runs put after a few pending runs or the run they
               ;; join, so that chunks stay at least a quarter full and the next chunk is shared again
               (multiple-value-bind (chunk base) (rowpaint-tree-nth tree index)
                 (if (or (< 0 (length pending) (* 3 (floor *rowpaint-chunk-runs* 4)))
                         (last-put-joins-p base (svref chunk 2)))
                     (progn (each-run-of #'put chunk base) (flush) (push chunk dropped))
                     (progn (flush) (share index (1+ index)))))))
      (cond
        (all
         (rowpaint-tree-walk (lambda (chunk base)
                               (each-run-of (lambda (first last pair) (piece first last pair nil)) chunk base)
                               (push chunk dropped)
                               nil)
                             tree))
        ((zerop chunk-count)
         (run-through 0 most-positive-fixnum nil 0 most-positive-fixnum))
        (t
         ;; the chunks a range meets changed; between them the first chunk taken, the rest shared as a span
         (let ((index 0))
           (loop while (< index chunk-count)
                 do (if (chunk-touched-p index)
                        (progn (change-chunk index) (incf index))
                        (let ((next (if (< next-range (length ranges))
                                        (max (1+ index) (rowpaint-chunk-at root (car (aref ranges next-range))))
                                        chunk-count)))
                          (take index)
                          (share (1+ index) next)
                          (setf index next)))))))
      (flush))
    (if (zerop count)
        (values root nil 0 deltas given)
        (let* ((tree-now nil)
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
            ;; the new tree: each stretch of chunks made built whole, each span of ROOT's taken out of it, joined
            (let ((made '()) (bases '()))
              (flet ((put-made ()
                       (when made
                         (setf tree-now (rowpaint-tree-concatenate
                                         tree-now (rowpaint-tree-build (coerce (nreverse made) 'simple-vector)
                                                                       (coerce (nreverse bases) 'simple-vector)))
                               made '() bases '()))))
                (loop for part across parts
                      do (if (consp part)
                             (progn (put-made)
                                    (setf tree-now (rowpaint-tree-concatenate
                                                    tree-now (rowpaint-tree-slice tree (car part) (cdr part)))))
                             (progn (tally part 1)
                                    (push (svref part 0) bases)
                                    (push (rowpaint-chunk-from part) made))))
                (put-made))))
          (values (make-rowpaint-runs-root tree-now
                                           (+ (rowpaint-runs-root-painted root)
                                              (loop for change being the hash-values of deltas sum change))
                                           runs
                                           (rowpaint-counts-changed (rowpaint-runs-root-counts root) deltas)
                                           (and pieces (rowpaint-counts-changed pieces run-deltas)))
                  (nreverse changes) count deltas given)))))

;;; Following edits of the text

(defun rowpaint-tree-last (tree)
  "The last chunk of TREE, a tree of chunks, and the line or place it counts
from, as two values, counted as TREE's parent counts. Makes nothing.
Complexity: O(log chunks)."
  (let ((frame 0) (node tree))
    (declare (type fixnum frame))
    (loop (let ((here (+ frame (rowpaint-node-shift node))))
            (if (rowpaint-node-right node)
                (setf node (rowpaint-node-right node) frame here)
                (return (values (rowpaint-node-chunk node) (+ here (rowpaint-node-base node)))))))))

(defun rowpaint-root-follow (root froms tos deltas transform &optional skip)
  "ROOT, a store of a file's colours (ROWPAINT-RUNS-ROOT), as the edits of
one change of the text leave it. Edit K (from 0) meets the lines or places
from FROMS's K to TOS's K and moves those after it on by DELTAS's K; the three
are vectors of as many fixnums, the edits in the order of their places, and
each edit is followed as if those after it were followed first. A run an edit
meets is replaced by the runs TRANSFORM gives, called with its FIRST, LAST,
PAIR and K: a list of (FIRST . LAST) in order, each in PAIR, NIL when it goes.
A run wholly after an edit moves on with it; one wholly before it stays. Runs
that come to touch in one pair are joined. ROOT itself when nothing changed.
SKIP, when given, is called with K and the FIRST and LAST of one run left by
the edits after K, and may give three values: where it is once edit K and
some before it have moved it, and the edit to go on from; NIL when it cannot.
The edits are followed in one pass over the chunks they meet, the chunks
between them shared, each stretch moved on by one shift in the tree; when
they meet one chunk and make one in its place, as a key typed does, the tree
is copied only on the way down to it (ROWPAINT-TREE-REPLACE).
Complexity: O(edits + log chunks for each stretch of chunks met or shared +
the runs of the chunks met times the edits before each that meet it, which
SKIP may take at once), and O(pairs) when the count of lines or runs in a
pair changes."
  (declare (type (simple-array fixnum (*)) froms tos deltas) (type function transform)
           (type (or null function) skip))
  (let* ((tree (rowpaint-runs-root-tree root)) (n (length froms))
         (count (rowpaint-tree-size tree))
         (shifts (make-array (1+ n) :element-type 'fixnum :initial-element 0))
         (index 0) (parts '()) (made #()) (filled 0) (first-edit 0) (last-edit -1)
         (changed nil) (painted-deltas nil) (run-deltas nil)
         (runs (rowpaint-runs-root-runs root)) (pieces (rowpaint-runs-root-pieces root))
         ;; while ONE-CHUNK: the index of the one chunk met so far (-1 before it), the chunk made for it and what it
         ;; counts from, and the shift of what comes after it, so that the new tree is the old one with that chunk
         ;; put in its place
         (one-chunk t) (met -1) (met-chunk nil) (met-base 0) (after-shift 0) (after-seen nil))
    (declare (type fixnum count index filled first-edit last-edit runs met met-base after-shift)
             (type simple-vector made))
    ;; SHIFTS's K: how far the edits before edit K move what comes after them
    (dotimes (k n)
      (setf (aref shifts (1+ k)) (+ (aref shifts k) (aref deltas k))))
    (labels ((note (pair painted run-count)
               ;; PAIR paints PAINTED more lines or places in RUN-COUNT more runs
               (setf changed t)
               (incf runs run-count)
               (unless (zerop painted)
                 (incf (gethash pair (or painted-deltas (setf painted-deltas (make-hash-table :test 'equal))) 0)
                       painted))
               (when pieces
                 (incf (gethash pair (or run-deltas (setf run-deltas (make-hash-table :test 'equal))) 0)
                       run-count)))
             (part-tree (part)
               ;; PART of the new root as a tree: a slice (START END SHIFT) of ROOT's chunks made when asked for
               (if (consp part)
                   (destructuring-bind (start end shift) part
                     (rowpaint-tree-shifted (rowpaint-tree-slice tree start end) shift))
                   part))
             (make-room (more)
               ;; room in MADE for MORE slots
               (when (> (+ filled more) (length made))
                 (let ((bigger (make-array (max (+ filled more) (+ (length made) (ash (length made) -2) 24)))))
                   (replace bigger made :end2 filled)
                   (setf made bigger))))
             (gather (chunk base)
               ;; CHUNK's runs, counted from BASE, put in MADE as they are
               (make-room (length chunk))
               (loop for at from 0 below (length chunk) by 3
                     do (setf (svref made filled) (+ base (svref chunk at))
                              (svref made (+ filled 1)) (+ base (svref chunk (+ at 1)))
                              (svref made (+ filled 2)) (svref chunk (+ at 2)))
                        (incf filled 3)))
             (put (first last pair)
               ;; a run of the new root, joined to the one before it when they touch in one pair
               (when (and (zerop filled) parts)
                 (multiple-value-bind (chunk base)
                     (let ((part (first parts)))
                       (if (consp part)
                           ;; a slice not made yet: its last chunk read from ROOT's tree
                           (multiple-value-bind (chunk base) (rowpaint-tree-nth tree (1- (second part)))
                             (values chunk (+ base (third part))))
                           (rowpaint-tree-last part)))
                   (let ((end (length chunk)))
                     (when (and (= first (+ base (svref chunk (- end 2)) 1)) (equal pair (svref chunk (1- end))))
                       ;; the chunk put last ends in a run this one joins: taken back
                       (setf one-chunk nil)
                       (let ((part (pop parts)))
                         (if (consp part)
                             (destructuring-bind (start end shift) part
                               (when (< start (1- end))
                                 (push (list start (1- end) shift) parts))
                               (gather chunk base))
                             (multiple-value-bind (front chunk base) (rowpaint-tree-split-last part)
                               (when front
                                 (push front parts))
                               (gather chunk base))))))))
               (if (and (plusp filled) (= first (1+ (the fixnum (svref made (- filled 2)))))
                        (equal pair (svref made (1- filled))))
                   (progn (setf (svref made (- filled 2)) last)
                          (note pair 0 -1))
                   (progn (make-room 3)
                          (setf (svref made filled) first (svref made (+ filled 1)) last
                                (svref made (+ filled 2)) pair)
                          (incf filled 3))))
             (apply-edit (k now pair)
               ;; NOW, a list of runs of PAIR, as edit K leaves them
               (loop for piece in now
                     nconc (cond ((< (the fixnum (cdr piece)) (aref froms k)) (list piece))
                                 ((> (the fixnum (car piece)) (aref tos k))
                                  (list (cons (+ (car piece) (aref deltas k)) (+ (cdr piece) (aref deltas k)))))
                                 (t (funcall transform (car piece) (cdr piece) pair k)))))
             (follow (first last pair)
               ;; a run of ROOT as the edits leave it: those it meets followed, the last first, and those before
               ;; while one may meet what they made, an edit joining lines bringing text to an edit before it;
               ;; then moved on by those wholly before it
               (loop while (and (< first-edit n) (< (aref tos first-edit) first)) do (incf first-edit))
               (loop while (and (< (1+ last-edit) n) (<= (aref froms (1+ last-edit)) last)) do (incf last-edit))
               (if (> first-edit last-edit)
                   (let ((shift (aref shifts first-edit)))
                     (unless (zerop shift)
                       (setf changed t))
                     (put (+ first shift) (+ last shift) pair))
                   (let ((now (funcall transform first last pair last-edit)) (k (1- last-edit)))
                     (declare (type fixnum k))
                     (loop while (and now (>= k 0)
                                      (or (>= k first-edit) (<= (the fixnum (car (first now))) (aref tos k))))
                           do (multiple-value-bind (skip-first skip-last next)
                                  (and skip (null (rest now)) (funcall skip k (car (first now)) (cdr (first now))))
                                (if next
                                    (setf now (list (cons skip-first skip-last)) k next)
                                    (setf now (apply-edit k now pair) k (1- k)))))
                     (let ((shift (aref shifts (1+ k))))
                       (if (and now (null (rest now)) (= first (car (first now))) (= last (cdr (first now))))
                           (progn (unless (zerop shift)
                                    (setf changed t))
                                  (put (+ first shift) (+ last shift) pair))
                           (progn (note pair (- (1+ (- last first))) -1)
                                  (loop for (new-first . new-last) in now
                                        do (note pair (1+ (- new-last new-first)) 1)
                                           (put (+ new-first shift) (+ new-last shift) pair))))))))
             (flush ()
               ;; the runs in MADE put in chunks of about equal size, none past +ROWPAINT-CHUNK-RUNS+: MADE itself
               ;; when it is one chunk filled to its end, as when the runs of one chunk only moved
               (let* ((runs-made (floor filled 3)) (count-made (ceiling runs-made *rowpaint-chunk-runs*)))
                 (dotimes (part count-made)
                   (let* ((chunk (if (and (= count-made 1) (= filled (length made)))
                                     (shiftf made #())
                                     (subseq made (* 3 (floor (* part runs-made) count-made))
                                             (* 3 (floor (* (1+ part) runs-made) count-made)))))
                          (base (svref chunk 0)))
                     (if (or met-chunk (> count-made 1))
                         (setf one-chunk nil)
                         (setf met-chunk chunk met-base base))
                     (push (rowpaint-tree-node nil (rowpaint-chunk-from chunk) base nil) parts)))
                 (setf filled 0))))
      (loop while (< index count)
            do (multiple-value-bind (chunk base) (rowpaint-tree-nth tree index)
                 (loop while (and (< first-edit n) (< (aref tos first-edit) base)) do (incf first-edit))
                 (if (or (and (< first-edit n)
                              (<= (aref froms first-edit) (+ base (svref chunk (- (length chunk) 2)))))
                         ;; runs made not yet a quarter of a chunk, or ending in one its first run joins
                         (and (plusp filled)
                              (or (< filled (* 3 (floor *rowpaint-chunk-runs* 4)))
                                  (and (= (+ base (aref shifts first-edit))
                                          (1+ (the fixnum (svref made (- filled 2)))))
                                       (equal (svref chunk 2) (svref made (1- filled)))))))
                     (progn (if (minusp met) (setf met index) (setf one-chunk nil))
                            (incf index)
                            (make-room (length chunk))
                            (loop for at from 0 below (length chunk) by 3
                                  do (follow (+ base (svref chunk at)) (+ base (svref chunk (+ at 1)))
                                             (svref chunk (+ at 2)))))
                     ;; the chunks up to the one the next edit is in shared, moved on by the edits before them
                     (let ((to (if (< first-edit n)
                                   (max (1+ index) (rowpaint-tree-index-at tree (aref froms first-edit)))
                                   count))
                           (shift (aref shifts first-edit)))
                       (flush)
                       (unless (zerop shift)
                         (setf changed t))
                       (cond ((minusp met) (unless (zerop shift) (setf one-chunk nil)))
                             ((not after-seen) (setf after-shift shift after-seen t))
                             (t (setf one-chunk nil)))
                       (push (list index to shift) parts)
                       (setf index to)))))
      (flush)
      (unless changed
        (return-from rowpaint-root-follow root))
      (make-rowpaint-runs-root (if (and one-chunk met-chunk)
                                   (rowpaint-tree-replace tree met met-chunk met-base after-shift)
                                   (let ((tree-now nil))
                                     (dolist (part (nreverse parts) tree-now)
                                       (setf tree-now (rowpaint-tree-concatenate tree-now (part-tree part))))))
                               (+ (rowpaint-runs-root-painted root)
                                  (if painted-deltas
                                      (loop for change being the hash-values of painted-deltas sum change)
                                      0))
                               runs
                               (rowpaint-counts-changed (rowpaint-runs-root-counts root) painted-deltas)
                               (and pieces (rowpaint-counts-changed pieces run-deltas))))))

(defun rowpaint-edit-line-runs (edits at first last)
  "The runs of lines a run FIRST to LAST becomes by the edit at AT of EDITS,
six fixnums an edit as FOLLOW-EDITS tells it, which it meets: a list of (FIRST
. LAST) in order. A line changed in place keeps its colours; a line taken
away whole loses them; lines put in have none. Of the lines the edit begins
and ends on, the first keeps its colours when the edit leaves some of its
text before it, else the last does, on the line its rest is now on; the
lines after the edit move with it. Complexity: O(1)."
  (declare (type (simple-array fixnum (*)) edits) (type fixnum at first last))
  (let* ((first-line (aref edits at)) (first-column (aref edits (+ at 1))) (last-line (aref edits (+ at 2)))
         (lines (aref edits (+ at 4)))
         (delta (- lines (- last-line first-line)))
         (kept (if (plusp first-column) first-line last-line))
         (kept-now (if (plusp first-column) first-line (+ first-line lines))))
    (nconc (and (< first first-line) (list (cons first (1- first-line))))
           (and (<= first kept last) (list (cons kept-now kept-now)))
           (and (> last last-line) (list (cons (+ delta (max first (1+ last-line))) (+ delta last)))))))

(defun rowpaint-edit-text-runs (edits at first last)
  "The piece of painted text FIRST to LAST, places (ROWPAINT-POSITION), as
the edit at AT of EDITS, six fixnums an edit as FOLLOW-EDITS tells it, which
it meets, leaves it: a list of its one piece now, (FIRST . LAST), or NIL when
it goes. Painted text moves with its characters: text put in inside a piece
widens it, text put in just before or just after it is not painted, text
taken away from it narrows it. Complexity: O(1)."
  (declare (type (simple-array fixnum (*)) edits) (type fixnum at first last))
  (let* ((first-line (aref edits at)) (first-column (aref edits (+ at 1))) (last-line (aref edits (+ at 2)))
         (last-column (aref edits (+ at 3))) (lines (aref edits (+ at 4))) (columns (aref edits (+ at 5)))
         (delta (- lines (- last-line first-line)))
         (end (rowpaint-line-end))
         (from (rowpaint-position (min first-line (1- +rowpaint-line-columns+)) first-column))
         (upto (rowpaint-position (min last-line (1- +rowpaint-line-columns+)) last-column))
         (base (if (plusp lines) columns (+ first-column columns))))
    (flet ((moved (place)
             ;; PLACE, at or after what was taken away, where it is now
             (multiple-value-bind (line column) (rowpaint-line-column place)
               (cond ((> line last-line) (rowpaint-position (+ line delta) column))
                     ((= column end) (rowpaint-position (+ first-line lines) end))
                     (t (rowpaint-position (+ first-line lines) (min (1- end) (+ base (- column last-column)))))))))
      (let ((first-now (cond ((< first from) first)
                             ((>= first upto) (moved first))
                             ((>= last upto) (moved upto))))
            (last-now (cond ((>= last upto) (moved last))
                            ((< first from) (1- from)))))
        (and first-now last-now (<= first-now last-now) (list (cons first-now last-now)))))))

(defun rowpaint-follow-edits (colours edits)
  "Make COLOURS, a file's colours, follow EDITS, a change of its text as
FOLLOW-EDITS tells it: six fixnums an edit, FIRST-LINE FIRST-COLUMN LAST-LINE
LAST-COLUMN LINES COLUMNS, in the order of their places, each the text from
FIRST-LINE FIRST-COLUMN to LAST-LINE LAST-COLUMN (just after its last
character) taken away and text of LINES line ends put in, COLUMNS characters
after the last of them (all of them for none). Each is followed as if those
after it were followed first (ROWPAINT-EDIT-LINE-RUNS,
ROWPAINT-EDIT-TEXT-RUNS), all of them in one pass over each store
\(ROWPAINT-ROOT-FOLLOW); in the text, a pass more from each edit that begins
where the one before it ends or earlier, as text put in at one place and
taken away there, just after a piece: painted text the later one joins is
then widened by the earlier as one piece. Readers on other threads see the colours before or
after, never between. True when they changed. Complexity: that of
ROWPAINT-ROOT-FOLLOW for each store; nothing is made for an edit after every
painted line and piece, nor for one of a line's text with nothing painted
after it on its line."
  (declare (type (simple-array fixnum (*)) edits))
  (let ((roots (rowpaint-colours-roots colours)) (columns +rowpaint-line-columns+))
    (labels ((wanted-p (at text)
               ;; whether the edit at AT may change the store of text (TEXT true) or of lines: one within a line,
               ;; putting in no line end, leaves every line where it was
               (if text
                   (< (aref edits at) columns)
                   (not (and (= (aref edits at) (aref edits (+ at 2))) (zerop (aref edits (+ at 4)))))))
             (from (at text)
               (if text (rowpaint-position (aref edits at) (aref edits (+ at 1))) (aref edits at)))
             (to (at text)
               (if text
                   (rowpaint-position (min (aref edits (+ at 2)) (1- columns)) (rowpaint-line-end))
                   (aref edits (+ at 2))))
             (delta (at text)
               (* (if text columns 1) (- (aref edits (+ at 4)) (- (aref edits (+ at 2)) (aref edits at)))))
             (changes-p (root text start end)
               ;; whether an edit from offset START below END may change ROOT: a run at or after the first, and one
               ;; moving what is after it or meeting a run
               (let ((first (loop for at from start below end by 6 when (wanted-p at text) return at)))
                 (and first (rowpaint-root-run root (from first text))
                      (loop for at from first below end by 6
                            thereis (and (wanted-p at text)
                                         (or (/= 0 (delta at text))
                                             (let ((run (rowpaint-root-run root (from at text))))
                                               (and run (<= run (to at text))))))))))
             (pass-start (root end)
               ;; the offset of the first edit of the pass over ROOT, the text, ending at END: one beginning where
               ;; the edit before it ends or earlier, just after a piece, which it may join to one after it
               (loop for at from (- end 6) above 0 by 6
                     when (let ((from (from at t)))
                            (and (<= from (rowpaint-position (min (aref edits (- at 4)) (1- columns))
                                                             (aref edits (- at 3))))
                                 (let ((first (rowpaint-root-run root (1- from))))
                                   (and first (< first from)))))
                       return at
                     finally (return 0)))
             (follow (root text start end)
               ;; ROOT as the edits from offset START below END leave it
               (if (not (changes-p root text start end))
                   root
                   (let* ((count (loop for at from start below end by 6 count (wanted-p at text)))
                          (froms (make-array count :element-type 'fixnum))
                          (tos (make-array count :element-type 'fixnum))
                          (deltas (make-array count :element-type 'fixnum))
                          (offsets (make-array count :element-type 'fixnum))
                          ;; in the text, for each edit within one line putting in no line end, the first of those
                          ;; next to it on its line (-1 for other edits), and the columns those before it add
                          (groups (and text (make-array count :element-type 'fixnum)))
                          (sums (and text (make-array (1+ count) :element-type 'fixnum :initial-element 0)))
                          (k 0))
                     (declare (type fixnum k))
                     (loop for at from start below end by 6
                           when (wanted-p at text)
                             do (setf (aref froms k) (from at text) (aref tos k) (to at text)
                                      (aref deltas k) (delta at text) (aref offsets k) at)
                                (when text
                                  (let ((plain (and (= (aref edits at) (aref edits (+ at 2)))
                                                    (zerop (aref edits (+ at 4))))))
                                    (setf (aref groups k)
                                          (cond ((not plain) -1)
                                                ((and (plusp k) (>= (aref groups (1- k)) 0)
                                                      (= (aref edits at) (aref edits (aref offsets (1- k)))))
                                                 (aref groups (1- k)))
                                                (t k))
                                          (aref sums (1+ k))
                                          (+ (aref sums k)
                                             (if plain
                                                 (- (aref edits (+ at 5))
                                                    (- (aref edits (+ at 3)) (aref edits (+ at 1))))
                                                 0)))))
                                (incf k))
                     (flet ((transform (first last pair k)
                              (declare (ignore pair))
                              (if text
                                  (rowpaint-edit-text-runs edits (aref offsets k) first last)
                                  (rowpaint-edit-line-runs edits (aref offsets k) first last)))
                            (skip (k first last)
                              ;; a piece after edit K on its line, within one line and putting in no line end, and
                              ;; after those next to it on the line: moved by the columns all of them add at once
                              (let ((group (aref groups k)) (at (aref offsets k)))
                                (when (and (>= group 0)
                                           (>= first (rowpaint-position (aref edits at) (aref edits (+ at 3)))))
                                  (let ((add (- (aref sums (1+ k)) (aref sums group))) (line (aref edits at))
                                        (end (rowpaint-line-end)))
                                    (flet ((moved (place)
                                             (multiple-value-bind (place-line column) (rowpaint-line-column place)
                                               (if (or (/= place-line line) (= column end))
                                                   place
                                                   (rowpaint-position line (min (1- end) (+ column add)))))))
                                      (values (moved first) (moved last) (1- group))))))))
                       (declare (dynamic-extent #'transform #'skip))
                       (rowpaint-root-follow root froms tos deltas #'transform (and text #'skip)))))))
      (let ((rows (follow (rowpaint-roots-rows roots) nil 0 (length edits)))
            (text (rowpaint-roots-text roots)))
        ;; the passes over the text, the last first
        (loop with end = (length edits)
              while (plusp end)
              do (let ((start (pass-start text end)))
                   (setf text (follow text t start end) end start)))
        (unless (and (eq rows (rowpaint-roots-rows roots)) (eq text (rowpaint-roots-text roots)))
          (setf (rowpaint-colours-roots colours) (make-rowpaint-roots rows text))
          t)))))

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

(defun rowpaint-change-ordered (colours lines function pieces)
  "Change COLOURS, a file's colours, as ROWPAINT-CHANGE-RUNS does, LINES and
PIECES given in order already (ROWPAINT-RANGES-IN-ORDER), LINES :ALL for
every line and all the text. Values as ROWPAINT-CHANGE-RUNS gives them."
  (rowpaint-change-ranges colours lines
                          (lambda (had index) (declare (ignore index)) (funcall function had))
                          pieces
                          (lambda (had index) (declare (ignore index)) (funcall function had))))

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
or text painted alike, and never O(chunks): the chunks not met are shared."
  (rowpaint-change-ordered colours (if (eq lines :all) :all (rowpaint-ranges-in-order lines)) function
                           (rowpaint-ranges-in-order pieces)))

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

(defun rowpaint-take-marked (colours marks from)
  "Make COLOURS, a file's colours, hold what FROM, other colours of the same
text, holds on the lines and the text MARKS, colours of the same text too,
paints in any pair: lines and pieces of text there painted as in FROM, or
not painted where FROM paints nothing; the rest of COLOURS left as it is.
Complexity: O(runs of MARKS + runs of FROM meeting them), and that of
ROWPAINT-SET-RUNS for as many."
  (flet ((parts (text)
           ;; the runs MARKS paints, cut where FROM's runs begin and end, and the pair FROM paints each in or NIL
           (let ((runs '()) (pairs '()))
             (map-rowpaint-runs
              (lambda (first last mark)
                (declare (ignore mark))
                (let ((at first))
                  (flet ((part (part-first part-last pair)
                           (push (cons part-first part-last) runs)
                           (push pair pairs)))
                    (map-rowpaint-runs (lambda (from-first from-last pair)
                                         (let ((from-first (max from-first first)) (from-last (min from-last last)))
                                           (when (< at from-first)
                                             (part at (1- from-first) nil))
                                           (part from-first from-last pair)
                                           (setf at (1+ from-last))))
                                       from :from first :to last :text text)
                    (when (<= at last)
                      (part at last nil)))))
              marks :text text)
             (values (coerce (nreverse runs) 'simple-vector) (coerce (nreverse pairs) 'simple-vector)))))
    (multiple-value-bind (runs pairs) (parts nil)
      (multiple-value-bind (pieces piece-pairs) (parts t)
        (rowpaint-set-runs colours runs pairs pieces piece-pairs)))))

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
