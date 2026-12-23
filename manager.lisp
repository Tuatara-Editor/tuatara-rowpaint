;;;; manager.lisp --- The rowpaint manager: this file's numbered pairs, and every file whose colours are kept.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; C-c P m lists, for the file at hand, the nine numbered pairs of colours,
;;;; each with a sample painted in it, its colours, where it comes from (this
;;;; file, the file beside it, the setting, or nowhere) and how many lines of
;;;; the file it paints; and under it every file whose colours the state
;;;; directory keeps, as the @ lines of their journals tell them. On a pair,
;;;; keys give the file a pair of its own or take it away again; on a file,
;;;; keys open it, copy its colours out or forget them. Everything changed is
;;;; written to the state directory alone, never beside a file.

(in-package #:rowpaint)

(define-major-mode rowpaint-manager-mode sectioned-list-mode
  "The rowpaint manager (\\[rowpaint-manager]): first the nine numbered pairs of
colours of the file it was opened from, each with a sample painted in it, its
text colour and ground, where it comes from (this file, the file beside it,
the setting or none) and how many lines and pieces of text of the file it
paints; then a section for each file whose colours the state directory keeps,
with its name, where it was last opened, its size, when its colours last
changed and how many lines and pieces of text are painted, and its nine pairs
as well.
\\<rowpaint-manager-mode>\\[list-mark-entry] marks a pair (>) of any file,
\\[list-mark-for-deletion] marks one to set back to the setting's (D), and
\\[list-execute] does that, after asking. On the pairs marked, or on the pair
on the line, \\[rowpaint-manager-text] gives a text colour of the file's own,
\\[rowpaint-manager-ground] a ground, \\[rowpaint-manager-set] both, all at once,
and \\[rowpaint-manager-drop] takes the file's own pair away so that the
setting's stands again; the lines painted in a pair before are painted in it
after, in a file not open too. \\[rowpaint-manager-export] writes the pairs
marked into a file of pairs alone, which \\[rowpaint-import] gives another file.
On a file, with none marked, \\[rowpaint-manager-open] opens it,
\\[rowpaint-manager-export] copies its colours out, \\[rowpaint-import] reads
colours into it, \\[rowpaint-export-sheet] writes it as a spreadsheet, the
last two opening it first when it is not open, and
\\[rowpaint-manager-forget] forgets its colours, after asking. A file no
longer where it was last opened is listed after the others, dimmed and said
to be not there now: its colours come back if it does, or are found by its
sum in a copy elsewhere. A file with no painted lines and no pairs of its
own is not listed. The manager is drawn again as colours change in this
session; \\[revert-buffer] reads the state directory again."
  :lighter "Rowpaint" :interactive nil)

(defmethod list-entry-noun ((mode rowpaint-manager-mode))
  "A pair of colours, or a file whose colours are kept."
  "entry")

(define-record (rowpaint-file-set (:copier nil))
  "The colours kept for one file in the state directory, as its journal leaves
them, counted in the background, or as a buffer of this session holds them
\(ROWPAINT-LIVE-SET). SUM names the journal; NAME, PATH, SIZE and CHANGED are
what its latest @ line tells (its file's name, where it was last opened, its
size, when its colours last changed, a universal time); PAINTED how many of
its lines are painted; TEXT how many pieces of its text are painted; PAIRS
its own pairs; COUNTS how many lines each pair paints and TEXT-COUNTS how many
pieces of text (ROWPAINT-PAIR-COUNTS); GONE true when nothing was at PATH as
the journal was read."
  (sum nil :documentation "The SHA-256 sum of the file ROWPAINT-FILE-SET is of.")
  (name "" :documentation "The file's name, as the journal's @ line tells it.")
  (path "" :documentation "Where the file was last opened, as the journal's @ line tells it.")
  (size 0 :documentation "The file's size in octets, as the journal's @ line tells it.")
  (changed nil :documentation "When the file's colours last changed, a universal time, or NIL.")
  (painted 0 :documentation "How many of the file's lines are painted.")
  (text 0 :documentation "How many pieces of the file's text are painted.")
  (pairs (make-hash-table) :documentation "The file's own pairs of colours by digit (ROWPAINT-REPLAY).")
  (counts (make-hash-table :test 'equal)
   :documentation "A table from each pair (FG . BG) to how many of the file's lines it paints, never changed.")
  (text-counts (make-hash-table :test 'equal)
   :documentation "A table from each pair (FG . BG) to how many pieces of the file's text it paints, never changed.")
  (gone nil :documentation "True when nothing was where the file was last opened as its journal was read."))

(defvar *rowpaint-journals-read* (make-hash-table :test 'equal :synchronized t)
  "What the journals of colours held when ROWPAINT-FILE-SETS last read them,
by the file's sum: (STAMPS META PAINTED PAIRS COUNTS TEXT TEXT-COUNTS), STAMPS
those of its journals (PATH-STAMP) then, so that journals not changed since
are not read again, COUNTS how many lines each pair paints, TEXT how many
pieces of text are painted and TEXT-COUNTS how many each pair paints
\(ROWPAINT-PAIR-COUNTS): what the manager shows, not the colours of each
line.")

(defun rowpaint-journal-read (sum)
  "What the journals of colours of the file whose sum is SUM hold
\(ROWPAINT-REPLAY-KEPT), as (STAMPS META PAINTED PAIRS COUNTS TEXT
TEXT-COUNTS): the stamps of its journal of runs and of the first kind, the
fields of the latest @ line, how many lines it paints, its own pairs, how many
lines each pair paints, how many pieces of text it paints and how many each
pair paints; read again only when a stamp has changed since they were last
read (*ROWPAINT-JOURNALS-READ*), NIL when neither is there. Reads journals, so
it is called in the background. Complexity: O(1) for journals read before and
not changed since, else O(the journal read)."
  (let* ((stamps (list (path-stamp (rowpaint-journal-path sum) :failure nil :follow nil)
                       (path-stamp (rowpaint-old-journal-path sum) :failure nil :follow nil)))
         (had (gethash sum *rowpaint-journals-read*)))
    (cond ((notany #'identity stamps) nil)
          ((and had (equalp (first had) stamps)) had)
          (t (multiple-value-bind (colours bad pairs meta) (rowpaint-replay-kept sum)
               (declare (ignore bad))
               (list stamps meta (rowpaint-painted-count colours) pairs (rowpaint-pair-counts colours)
                     (rowpaint-runs-count colours t) (rowpaint-pair-counts colours t)))))))

(defun rowpaint-file-sets ()
  "Every file whose colours the state directory keeps, in a journal of runs or
of the first kind (ROWPAINT-KEPT-JOURNALS), a ROWPAINT-FILE-SET for each, by
name, each looked for where it was last opened. Reads every journal changed
since it was last read (ROWPAINT-JOURNAL-READ), so it is called in the
background."
  (let ((sets '()) (read (make-hash-table :test 'equal :synchronized t)))
    (loop for (sum) in (rowpaint-kept-journals)
          do (let ((journal (rowpaint-journal-read sum)))
               (when journal
                 (setf (gethash sum read) journal)
                 (destructuring-bind (stamps meta painted pairs counts text text-counts) journal
                   (declare (ignore stamps))
                   (push (make-rowpaint-file-set
                          :sum sum :name (or (first meta) "") :path (or (second meta) "")
                          :size (or (and meta (whole-number (third meta) :digits-only t)) 0)
                          :changed (and meta (whole-number (fifth meta) :digits-only t))
                          :painted painted :text text :pairs pairs :counts counts :text-counts text-counts
                          :gone (and meta (plusp (length (second meta)))
                                     (null (ignore-errors (path-kind (second meta) :follow t)))))
                         sets)))))
    ;; journals forgotten since are no longer held
    (setf *rowpaint-journals-read* read)
    (sort sets #'string< :key #'rowpaint-file-set-name)))

(defun rowpaint-live-set (state kept)
  "The colours of STATE's file as this session holds them, a ROWPAINT-FILE-SET,
KEPT being the set its journal was last read as, or NIL: when they last
changed is KEPT's until this session changes them. Nothing is counted: the
counts are those STATE's colours hold. Complexity: O(1)."
  (make-rowpaint-file-set :sum (rowpaint-state-sum state) :name (rowpaint-file-name state)
                          :path (rowpaint-state-path state) :size (rowpaint-state-size state)
                          :changed (or (rowpaint-state-changed state) (and kept (rowpaint-file-set-changed kept)))
                          :painted (rowpaint-painted-count (rowpaint-state-colours state))
                          :text (rowpaint-runs-count (rowpaint-state-colours state) t)
                          :pairs (rowpaint-state-pairs state)
                          :counts (rowpaint-pair-counts (rowpaint-state-colours state))
                          :text-counts (rowpaint-pair-counts (rowpaint-state-colours state) t)))

(defun rowpaint-shown-sets (kept)
  "The files the manager lists, by name, those gone from where they were last
opened after the others: each of KEPT, the sets the journals were last read
as, but as a buffer of this session holds its colours when one has them read
\(ROWPAINT-LIVE-SET), and the files whose colours this session began to keep
since; none with no painted lines or text and no pairs of its own.
Complexity: O(buffers + KEPT log KEPT)."
  (let ((live (make-hash-table :test 'equal)) (shown '()))
    (dolist (buffer (buffer-list))
      (let ((state (rowpaint-state buffer)))
        (when (and (rowpaint-state-p state) (eq (rowpaint-state-status state) :ready) (rowpaint-state-sum state))
          (setf (gethash (rowpaint-state-sum state) live) state))))
    (dolist (set kept)
      (let ((state (gethash (rowpaint-file-set-sum set) live)))
        (push (if state (rowpaint-live-set state set) set) shown)
        (remhash (rowpaint-file-set-sum set) live)))
    (maphash (lambda (sum state)
               (declare (ignore sum))
               (when (eq (rowpaint-state-source state) :state) (push (rowpaint-live-set state nil) shown)))
             live)
    (sort (remove-if (lambda (set) (and (zerop (rowpaint-file-set-painted set)) (zerop (rowpaint-file-set-text set))
                                        (zerop (hash-table-count (rowpaint-file-set-pairs set)))))
                     shown)
          (lambda (a b)
            (if (eq (rowpaint-file-set-gone a) (rowpaint-file-set-gone b))
                (string< (rowpaint-file-set-name a) (rowpaint-file-set-name b))
                (rowpaint-file-set-gone b))))))

(defun rowpaint-manager-state (manager)
  "What rowpaint knows of the file MANAGER, the rowpaint manager, was opened
from (ROWPAINT-STATE), or NIL once that buffer is killed or before the file
is looked at. Complexity: O(1)."
  (let* ((buffer (buffer-local manager 'rowpaint-file))
         (state (and (live-buffer-p buffer) (rowpaint-state buffer))))
    (and (rowpaint-state-p state) state)))

(defun rowpaint-buffer-of-sum (sum)
  "The buffer of this session whose file's colours are those of the file whose
SHA-256 sum is SUM, or NIL. Complexity: O(buffers)."
  (find-if (lambda (buffer)
             (let ((state (rowpaint-state buffer)))
               (and (rowpaint-state-p state) (equal (rowpaint-state-sum state) sum))))
           (buffer-list)))

(defun rowpaint-manager-file-set (manager sum)
  "The file whose colours are kept, with SUM, as MANAGER lists it
\(ROWPAINT-SHOWN-SETS), or NIL. Complexity: O(1)."
  (let ((sets (buffer-local manager 'rowpaint-shown-by-sum)))
    (and sets (values (gethash sum sets)))))

(defun rowpaint-source-of-pair (pairs digit own)
  "The pair of colours DIGIT paints with for a file whose own pairs are PAIRS
\(ROWPAINT-PAIRS-PAIR), and where it comes from in words, as two values: OWN
for the file's own, the setting, the setting not right, or none."
  (multiple-value-bind (pair from fault) (rowpaint-pairs-pair pairs digit)
    (values pair (cond ((eq from :file) own)
                       (fault "setting (not right)")
                       (pair "setting")
                       (t "none")))))

(defparameter *rowpaint-detail-most* 76
  "The most characters the path under a file's heading in the manager takes: a
longer one is shortened (ROWPAINT-SHORT-PATH).")

(defun rowpaint-short-path (path most)
  "PATH as messages show it, ~ for your home directory (ABBREVIATED-PATH); when
that is longer than MOST characters, its first name, then … for the
directories left out, then as many of its last names as fit, the file's own
always: ~/…/logs/system.log."
  (let ((shown (abbreviated-path path)))
    (if (<= (length shown) most)
        shown
        (let* ((names (uiop:split-string shown :separator "/"))
               (head (format nil "~a/…/" (first names)))
               (kept (list (car (last names)))))
          (loop for name in (rest (reverse (rest names)))
                while (<= (+ (length head) (length name) (reduce #'+ kept :key #'length) (length kept)) most)
                do (push name kept))
          (format nil "~a~{~a~^/~}" head kept)))))

(defun rowpaint-set-detail (set)
  "The lines under the heading of SET's file in the manager: where it was last
opened, shortened to fit *ROWPAINT-DETAIL-MOST* (ROWPAINT-SHORT-PATH); then
its size, how many lines are painted, how many pieces of text, and when its
colours last changed."
  (let ((path (rowpaint-file-set-path set)))
    (format nil "~a~%~a, ~:d painted line~:p~[~:;, ~:*~:d painted piece~:p of text~], changed ~a"
            (if (plusp (length path))
                (rowpaint-short-path path *rowpaint-detail-most*)
                "where it was is not known")
            (octets-words (rowpaint-file-set-size set)) (rowpaint-file-set-painted set) (rowpaint-file-set-text set)
            (if (rowpaint-file-set-changed set)
                (time-words (rowpaint-file-set-changed set))
                "at a time not known"))))

(defparameter *rowpaint-sample* "Sample"
  "The text a pair of colours is painted on in the manager, to show how it looks.")

(defun rowpaint-manager-render (manager &optional (point :keep))
  "Fill MANAGER, the rowpaint manager, with the pairs of the file it is for and
the files whose colours are kept (ROWPAINT-SHOWN-SETS), point kept on its
entry, its samples to be found again as frames show them: at once, and again
once the whole table is in place, which for a large one is made in the
background. Counts nothing.
Complexity: O(buffers + files listed)."
  (let* ((state (rowpaint-manager-state manager))
         (sets (rowpaint-shown-sets (buffer-local manager 'rowpaint-sets)))
         (by-sum (make-hash-table :test 'equal))
         (here (and state (rowpaint-state-sum state))))
    (dolist (set sets) (setf (gethash (rowpaint-file-set-sum set) by-sum) set))
    (setf (buffer-local manager 'rowpaint-shown-by-sum) by-sum)
    (render-table-list
     manager '((" M" :width 2) ("Pair" :width 4) ("Sample" :width 8) ("Text" :width 7) ("Ground" :width 7)
               ("From" :width 16) ("Lines" :width 8 :right t) ("Pieces" :width 8 :right t))
     (cons (cons :here (loop for digit from 1 to 9 collect (list :here digit)))
           (loop for set in sets
                 collect (cons (rowpaint-file-set-sum set)
                               (loop for digit from 1 to 9 collect (list (rowpaint-file-set-sum set) digit)))))
     (lambda (member mark section)
       (destructuring-bind (where digit) member
         (multiple-value-bind (pair source)
             (if (eq section :here)
                 (if state
                     (rowpaint-source-of-pair (rowpaint-state-pairs state) digit
                                              (if (eq (rowpaint-state-source state) :beside)
                                                  "beside the file"
                                                  "this file"))
                     (values nil "none"))
                 (rowpaint-source-of-pair (rowpaint-file-set-pairs (rowpaint-manager-file-set manager where)) digit
                                          "the file's own"))
           (flet ((painted (text)
                    ;; how many lines, or pieces of text, the pair paints
                    (let ((counts (if (eq section :here)
                                      (let ((colours (and state (rowpaint-state-colours state))))
                                        (and colours (rowpaint-pair-counts colours text)))
                                      (let ((set (rowpaint-manager-file-set manager where)))
                                        (if text (rowpaint-file-set-text-counts set) (rowpaint-file-set-counts set))))))
                      (if (and pair counts) (princ-to-string (gethash pair counts 0)) ""))))
             (rowpaint-row-dimmed
              (and (not (eq section :here)) (rowpaint-file-set-gone (rowpaint-manager-file-set manager where)))
              (list (list-mark-sign mark) (cons (princ-to-string digit) (list-mark-face mark))
                    (if pair *rowpaint-sample* "")
                    (or (car pair) "-") (or (cdr pair) "-") source
                    (painted nil) (painted t)))))))
     :sections t
     :section-title (lambda (section)
                      (if (eq section :here)
                          (format nil "This file: ~a~:[ (its sum still being made)~;~]~
                                       ~[~:;, ~:*~:d pair~:p under 3:1 made readable~]"
                                  (if (and state (rowpaint-state-path state)) (rowpaint-file-name state) "none") here
                                  (if state (rowpaint-state-readable state) 0))
                          (rowpaint-file-set-name (rowpaint-manager-file-set manager section))))
     :section-face (lambda (section)
                     (and (not (eq section :here))
                          (rowpaint-file-set-gone (rowpaint-manager-file-set manager section))
                          :list-dim))
     :section-detail (lambda (section)
                       (unless (eq section :here)
                         (rowpaint-set-detail (rowpaint-manager-file-set manager section))))
     :section-note (lambda (section)
                     (and (not (eq section :here))
                          (rowpaint-file-set-gone (rowpaint-manager-file-set manager section))
                          "not there now"))
     :marked-by (lambda (member section) (declare (ignore section)) member)
     :before (list (cons (format nil "Rowpaint: the pairs of colours of this file, and ~:d file~:p with colours kept~%"
                                 (length sets))
                         :heading))
     :point point
     :refill (lambda (list) (rowpaint-manager-render list :keep) (rowpaint-manager-start list))
     :drawn #'rowpaint-manager-mark-samples)
    ;; what the manager shows until a large table is in place has its samples found too
    (rowpaint-manager-mark-samples manager)))

(defun rowpaint-row-dimmed (dimmed cells)
  "CELLS, a row of the manager's pairs, set back in the theme's dim
\(:LIST-DIM) when DIMMED, as for a file not there now: every cell but the
sample, which keeps its pair's colours, and a mark's own face. Complexity:
O(CELLS)."
  (if dimmed
      (loop for cell in cells
            for column from 0
            collect (cond ((= column 2) cell)
                          ((and (consp cell) (cdr cell)) cell)
                          (t (cons (if (consp cell) (car cell) cell) :list-dim))))
      cells))

(defun rowpaint-manager-mark-samples (manager)
  "Have the samples of MANAGER's pairs found again, row by row as frames show
them (ROWPAINT-SAMPLE-RANGES): what was found before it was drawn again is
forgotten. Complexity: O(1)."
  (setf (buffer-local manager 'rowpaint-samples) (make-hash-table)))

(defun rowpaint-manager-pair (manager where digit)
  "The pair (FG . BG) DIGIT paints with in the section WHERE of MANAGER, the
rowpaint manager: :HERE for the file at hand, else the sum of a file whose
colours are kept; NIL when it has none. Complexity: O(1)."
  (if (eq where :here)
      (let ((state (rowpaint-manager-state manager)))
        (and state (rowpaint-pair state digit)))
      (let ((set (rowpaint-manager-file-set manager where)))
        (and set (rowpaint-pairs-pair (rowpaint-file-set-pairs set) digit)))))

(defun rowpaint-row-sample (manager at)
  "The sample of a pair in the row of MANAGER, the rowpaint manager, that
starts at AT, as (START END FG BG), the pair it shows painted on its text from
START below END; NIL when the row shows none. Complexity: O(the row)."
  (let ((entry (list-entry-at manager at)))
    (when (and (consp entry) (eq (first entry) :member))
      (destructuring-bind (where digit) (second entry)
        (let ((pair (rowpaint-manager-pair manager where digit))
              (column (search *rowpaint-sample* (buffer-line-text manager at))))
          (when (and pair column)
            (list (+ at column) (+ at column (length *rowpaint-sample*)) (car pair) (cdr pair))))))))

(defun rowpaint-sample-ranges (manager shown)
  "The ranges to paint the samples of MANAGER, the rowpaint manager, with,
each in its pair's text colour and ground: those of the rows in SHOWN, the
stretches of its text a window shows, a list of (START . END) in order
\(SHOWN-RANGES). Each row is looked at the first time a frame shows it after
the manager was drawn, and what it shows kept (ROWPAINT-MANAGER-MARK-SAMPLES),
so that drawing the manager costs nothing for the rows never shown.
Complexity: O(rows shown), and the first time O(their text)."
  (let ((samples (buffer-local manager 'rowpaint-samples)) (size (buffer-size manager)) (ranges '()))
    (loop for (from . to) in shown
          do (let ((at (buffer-line-start manager from)))
               (loop while (< at (min to size))
                     do (let ((sample (multiple-value-bind (found there) (gethash at samples)
                                        (if there found (setf (gethash at samples) (rowpaint-row-sample manager at))))))
                          (when sample
                            (destructuring-bind (start end fg bg) sample
                              (when (and (< start to) (> end from))
                                (when fg (push (list start end (colour-face :fg fg)) ranges))
                                (when bg (push (list start end (colour-face :bg bg)) ranges)))))
                          (let ((next (buffer-forward-line manager at)))
                            (setf at (if (> next at) next size)))))))
    ranges))

;;; Reading in the background, and kept current

(defun rowpaint-manager-start (manager &optional action)
  "Have the colours kept read again and counted for MANAGER in the background,
ACTION, a function of no arguments giving words to say, run first when given
\(WORK-LATER); shown once done."
  (work-later manager "reading the colours kept"
              (lambda ()
                (list (and action (funcall action)) (rowpaint-file-sets)))
              (lambda (done)
                (destructuring-bind (said sets) done
                  (when (live-buffer-p manager)
                    (setf (buffer-local manager 'rowpaint-sets) sets)
                    (rowpaint-manager-render manager))
                  (when said (message "~a" said))))
              :failed (lambda (words) (message "The colours kept were not read: ~a" words))))

(defun rowpaint-colours-changed ()
  "Draw the rowpaint manager again in place, when it is open, as the colours or
pairs of a file have changed in this session: from what the session holds,
nothing read nor counted (ROWPAINT-MANAGER-RENDER). Complexity: O(buffers +
files listed)."
  (let ((manager (find-buffer "*Rowpaint*")))
    (when (and manager (typep (buffer-major-mode manager) 'rowpaint-manager-mode))
      (rowpaint-manager-render manager :keep))))

(defvar *rowpaint-manager-stale* nil
  "True when the rowpaint manager is to be drawn again before the next frame
\(ROWPAINT-COLOURS-CHANGED-LATER).")

(defun rowpaint-colours-changed-later ()
  "Have the rowpaint manager drawn again before the next frame
\(ROWPAINT-COLOURS-CHANGED), not while one is drawn. Complexity: O(1)."
  (setf *rowpaint-manager-stale* t))

(defun rowpaint-manager-tick (editor)
  "Draw the rowpaint manager again when ROWPAINT-COLOURS-CHANGED-LATER asked
for it; a function of *TICK-FUNCTIONS*, called with EDITOR before each frame:
NIL, not called again before the next key. Complexity: O(1), else that of
ROWPAINT-COLOURS-CHANGED."
  (declare (ignore editor))
  (when (shiftf *rowpaint-manager-stale* nil)
    (rowpaint-colours-changed))
  nil)

(define-command rowpaint-manager (:cursors :once)
  "Show the rowpaint manager for this file: its nine numbered pairs of
colours, each with a sample, its colours, where it comes from and how many
lines and pieces of text it paints, to give the file pairs of its own; and
every file whose colours the state directory keeps, to open, copy out or
forget. The files are read and counted in the background."
  (let* ((buffer (current-buffer))
         (manager (buffer-in-mode "*Rowpaint*" 'rowpaint-manager-mode)))
    (unless (eq buffer manager)
      (setf (buffer-local manager 'rowpaint-file) buffer)
      (rowpaint-current-state buffer))
    (show-buffer manager)
    (rowpaint-manager-render manager)
    (rowpaint-manager-start manager)))

;;; Keys on a pair

(defun rowpaint-manager-keys (manager)
  "Every pair MANAGER lists, each (WHERE DIGIT) as its marks are kept by:
the file at hand's, WHERE :HERE, then each file's, WHERE its sum."
  (append (loop for digit from 1 to 9 collect (list :here digit))
          (let ((keys '()))
            (maphash (lambda (sum set)
                       (declare (ignore set))
                       (loop for digit from 1 to 9 do (push (list sum digit) keys)))
                     (or (buffer-local manager 'rowpaint-shown-by-sum) (make-hash-table)))
            keys)))

(defun rowpaint-manager-marked (manager)
  "The pairs marked (>) in MANAGER, each (WHERE DIGIT)."
  (remove-if-not (lambda (key) (eq (entry-mark manager key) :marked)) (rowpaint-manager-keys manager)))

(defun rowpaint-manager-here-sum (manager)
  "The SHA-256 sum of the file at hand of MANAGER, or NIL while it is not known."
  (let ((state (rowpaint-manager-state manager)))
    (and state (rowpaint-state-sum state))))

(defun rowpaint-manager-targets (manager keys)
  "KEYS, pairs of MANAGER as its marks are kept by (ROWPAINT-MANAGER-KEYS),
each the file at hand's taken as its file's sum once that is known, a pair
named twice once, in the order first named. Complexity: O(KEYS)."
  (let ((here (rowpaint-manager-here-sum manager)) (seen (make-hash-table :test 'equal)))
    (loop for (where digit) in keys
          for key = (list (if (and (eq where :here) here) here where) digit)
          unless (gethash key seen)
            collect (setf (gethash key seen) key))))

(defun rowpaint-manager-live (manager where)
  "The buffer of this session whose colours are those of WHERE, :HERE for
MANAGER's file at hand or a file's sum, and its state, as two values, when
they may be changed now; :NONE when no buffer has them, so that they are
changed in the state directory alone; NIL, said, when they may not be changed
now: a buffer has them but is still reading them, or has changes not saved
\(ROWPAINT-READY-STATE)."
  (if (eq where :here)
      (let ((buffer (buffer-local manager 'rowpaint-file)))
        (if (live-buffer-p buffer)
            (let ((state (rowpaint-ready-state buffer))) (and state (values buffer state)))
            (progn (message "The buffer of that file has been killed") nil)))
      (let ((buffer (rowpaint-buffer-of-sum where)))
        (if buffer
            (let ((state (rowpaint-ready-state buffer))) (and state (values buffer state)))
            :none))))

(defun rowpaint-pair-said (name digit pair recoloured)
  "Words saying that the pair DIGIT of the file NAME is now PAIR, (FG . BG) or
NIL for none, and how many lines were RECOLOURED; a pair under 3:1 said so."
  (format nil "~a: pair ~d is ~:[none~;~:*~a~]~[~:;, ~:*~:d line~:p recoloured~]~@[ (~a)~]"
          name digit (and pair (rowpaint-pair-words pair)) recoloured
          (and pair (rowpaint-contrast-words (list pair)))))

(defun rowpaint-pairs-said (name now recoloured)
  "Words saying that the pairs of the file NAME are now NOW, a list of (DIGIT
. PAIR), and how many lines were RECOLOURED (ROWPAINT-PAIR-SAID); that none
changed when NOW is empty."
  (if now
      (format nil "~{~a~^; ~}" (loop for (digit . pair) in now
                                     for first = t then nil
                                     collect (rowpaint-pair-said name digit pair (if first recoloured 0))))
      (format nil "~a: no pair changed" name)))

(defun rowpaint-pair-changes-for (pairs digits own-for)
  "The changes OWN-FOR gives DIGITS of a file whose own pairs are PAIRS, for
ROWPAINT-PAIR-CHANGES: (DIGIT . OWN) for each digit OWN-FOR, given the pair
the digit paints with now, does not leave as it is (:SAME)."
  (loop for digit in digits
        for own = (funcall own-for (rowpaint-pairs-pair pairs digit))
        unless (eq own :same)
          collect (cons digit own)))

(defun rowpaint-manager-change-live (buffer state digits own-for)
  "Give the file of STATE, BUFFER's, for each of DIGITS the pair of its own
OWN-FOR gives (ROWPAINT-MANAGER-CHANGE), kept in its journal, and paint its
lines painted in a pair before in that pair after, every change worked out
from the pairs before any of them, all in turn after the changes asked before
\(ROWPAINT-IN-TURN, ROWPAINT-PAIR-CHANGES, ROWPAINT-RECOLOUR,
ROWPAINT-CHANGE-NOW); said once done."
  (let ((name (rowpaint-file-name state)))
    (rowpaint-in-turn
     state
     (lambda ()
       (multiple-value-bind (journal mappings now)
           (rowpaint-pair-changes (rowpaint-state-pairs state)
                                  (rowpaint-pair-changes-for (rowpaint-state-pairs state) digits own-for))
         (when journal
           (rowpaint-keep buffer state journal)
           (rowpaint-colours-changed))
         (if mappings
             (rowpaint-change-now buffer state :all (rowpaint-recolour mappings)
                                  (lambda (count pairs text-count)
                                    (declare (ignore pairs))
                                    (message "~a" (rowpaint-pairs-said name now (+ count text-count)))))
             (message "~a" (rowpaint-pairs-said name now 0)))))
     buffer)))

(defvar *rowpaint-kept-changes* (make-hash-table :test 'equal)
  "The changes waiting to be made to the journals of files no buffer has, by
the file's sum: each a function of none, the first asked first; one is made
at a time (ROWPAINT-MANAGER-CHANGE-KEPT).")

(defun rowpaint-kept-in-turn (sum step)
  "Have STEP, a function of none that starts a job and calls ROWPAINT-KEPT-DONE
with SUM when it ends, run once the changes to the journal of SUM asked
before it have ended: at once when none waits. Called on the editor's thread."
  (let ((waiting (gethash sum *rowpaint-kept-changes*)))
    (setf (gethash sum *rowpaint-kept-changes*) (append waiting (list step)))
    (unless waiting (funcall step))))

(defun rowpaint-kept-done (sum)
  "The change to the journal of SUM now running has ended: start the next
waiting (ROWPAINT-KEPT-IN-TURN), if any."
  (let ((rest (rest (gethash sum *rowpaint-kept-changes*))))
    (if rest
        (progn (setf (gethash sum *rowpaint-kept-changes*) rest) (funcall (first rest)))
        (remhash sum *rowpaint-kept-changes*))))

(defun rowpaint-manager-change-kept (manager set digits own-for)
  "Give the file of SET, whose colours no buffer has, for each of DIGITS the
pair of its own OWN-FOR gives (ROWPAINT-MANAGER-CHANGE), in the background,
after the changes to it asked before (ROWPAINT-KEPT-IN-TURN): its journal
read and the changes added to it holding its lock (STATE-JOURNAL-CHANGE), so
that no change of another session is lost meanwhile; its lines painted in a
pair before painted in it after (ROWPAINT-GIVE-PAIRS). Colours still in a
journal of the first kind alone are written into the journal of runs first,
and that journal deleted after when no line was added to it since it was read
\(ROWPAINT-OLD-JOURNAL-SAME-P). Said also when MANAGER was killed meanwhile,
and MANAGER drawn again while it is there; quitting Tuatara asks before it
stops one under way. The next change waiting runs once this one ends."
  (let ((sum (rowpaint-file-set-sum set)) (name (rowpaint-file-set-name set))
        (path (rowpaint-file-set-path set)) (size (rowpaint-file-set-size set)))
    (rowpaint-kept-in-turn
     sum
     (lambda ()
       ;; a job of no buffer, so that the change is made and said also when MANAGER is killed meanwhile
       (work-later
        nil "changing the pairs of a file"
        (lambda ()
          (let ((now '()) (count 0) (carried nil))
            (if (state-journal-change
                 (rowpaint-journal-path sum)
                 (lambda (lines)
                   (multiple-value-bind (colours bad pairs meta read carry stamp) (rowpaint-replay-kept sum lines)
                     (declare (ignore bad meta read))
                     (multiple-value-bind (journal changed given)
                         (rowpaint-give-pairs colours pairs (rowpaint-pair-changes-for pairs digits own-for))
                       (setf count changed carried (and carry stamp) now given)
                       (and (or carry journal)
                            (rowpaint-journal-join
                             carry journal
                             (and (plusp (length path)) (list (rowpaint-meta-line path size sum))))))))
                 :pieces t)
                (list (rowpaint-pairs-said name now count) (rowpaint-old-journal-same-p sum carried))
                (list "The colours were not changed: another session holds them" nil))))
        (lambda (said)
          (destructuring-bind (words carried) said
            (when carried
              (forget-state-journal (rowpaint-old-journal-path sum) nil (lambda (gone) (declare (ignore gone)))))
            (when (live-buffer-p manager) (rowpaint-manager-start manager))
            (message "~a" words)))
        :failed (lambda (why) (message "rowpaint: ~a" why))
        ;; also when the manager was killed meanwhile, so that the changes asked after it still run
        :finally (lambda () (rowpaint-kept-done sum))
        :at-exit :stop)))))

(defun rowpaint-manager-change (manager keys own-for)
  "Change the pairs KEYS names in MANAGER (ROWPAINT-MANAGER-KEYS): OWN-FOR, a
function of a pair as it is now, (FG . BG) or NIL, gives the file's own pair
after, (FG . BG), NIL to take it away so that the setting's stands, or :SAME
to leave it. The lines painted in a pair before are painted in it after. A
file a buffer has read is changed there (ROWPAINT-MANAGER-CHANGE-LIVE), any
other in the state directory (ROWPAINT-MANAGER-CHANGE-KEPT)."
  (let ((by-file '()))
    (loop for (where digit) in (rowpaint-manager-targets manager keys)
          do (let ((entry (assoc where by-file :test #'equal)))
               (if entry (push digit (cdr entry)) (push (list where digit) by-file))))
    (loop for (where . digits) in (nreverse by-file)
          do (let ((digits (reverse digits)))
               (multiple-value-bind (buffer state) (rowpaint-manager-live manager where)
                 (cond ((null buffer))
                       ((not (eq buffer :none)) (rowpaint-manager-change-live buffer state digits own-for))
                       (t (let ((set (rowpaint-manager-file-set manager where)))
                            (if set
                                (rowpaint-manager-change-kept manager set digits own-for)
                                (message "The colours of that file are no longer kept"))))))))))

(defun rowpaint-manager-acted (manager)
  "The pairs a command of MANAGER acts on, those marked (>) or the one on the
current line (LIST-ACTED-ON); NIL, said, when there is none."
  (let ((keys (remove-if-not (lambda (key) (and (consp key) (rowpaint-digit-p (second key))))
                             (list-acted-on manager))))
    (or keys (progn (message "Not on a pair, and none marked") nil))))

(define-command rowpaint-manager-text (:cursors :once)
  "Give the pairs marked, or the pair on the current line, a text colour of
their file's own, asked for as #RRGGBB, each keeping its ground. The lines
painted in a pair before are painted in it after. A file not open is changed
in the state directory alone."
  (let* ((manager (current-buffer)) (keys (rowpaint-manager-acted manager)))
    (when keys
      (let ((fg (rowpaint-read-colour "Text colour")))
        (if fg
            (rowpaint-manager-change manager keys (lambda (pair) (cons fg (cdr pair))))
            (message "No colour given: the pairs are as they were"))))))

(define-command rowpaint-manager-ground (:cursors :once)
  "Give the pairs marked, or the pair on the current line, a ground of their
file's own, asked for as #RRGGBB, each keeping its text colour. The lines
painted in a pair before are painted in it after. A file not open is changed
in the state directory alone."
  (let* ((manager (current-buffer)) (keys (rowpaint-manager-acted manager)))
    (when keys
      (let ((bg (rowpaint-read-colour "Ground colour")))
        (if bg
            (rowpaint-manager-change manager keys (lambda (pair) (cons (car pair) bg)))
            (message "No colour given: the pairs are as they were"))))))

(define-command rowpaint-manager-set (:cursors :once)
  "Give the pairs marked, or the pair on the current line, a text colour and a
ground of their file's own, each asked for as #RRGGBB, one left empty to leave
it out. The lines painted in a pair before are painted in it after. A file
not open is changed in the state directory alone."
  (let* ((manager (current-buffer)) (keys (rowpaint-manager-acted manager)))
    (when keys
      (let* ((fg (rowpaint-read-colour "Text colour"))
             (bg (rowpaint-read-colour "Ground colour")))
        (if (or fg bg)
            (rowpaint-manager-change manager keys (lambda (pair) (declare (ignore pair)) (cons fg bg)))
            (message "No colour given: the pairs are as they were"))))))

(define-command rowpaint-manager-drop (:cursors :once)
  "Take away the file's own pair of the pairs marked, or of the pair on the
current line, so that the setting's stands again; the lines painted in the
file's own are painted in the setting's."
  (let* ((manager (current-buffer)) (keys (rowpaint-manager-acted manager)))
    (when keys
      (rowpaint-manager-change manager keys (constantly nil)))))

(defmethod delete-entries ((mode rowpaint-manager-mode) list keys mark)
  "Set the pairs KEYS names back to the setting's, after asking: those marked
for deletion (D), as \\[list-execute] does, or those marked (>) or the one on
the line, as \\[list-delete-marked] does (ROWPAINT-MANAGER-DROP); their marks
are taken away."
  (declare (ignore mark))
  (let ((keys (remove-if-not (lambda (key) (and (consp key) (rowpaint-digit-p (second key)))) keys)))
    (when (and keys (y-or-n-p* (format nil "Set ~:d pair~:p back to the setting's?" (length keys))
                               :details "Their lines are painted in the setting's pairs."))
      (rowpaint-manager-change list keys (constantly nil))
      (keep-list-marks list (set-difference (rowpaint-manager-keys list) keys :test #'equal)))))

;;; Keys on a file

(defun rowpaint-manager-set-here ()
  "The file whose colours are kept that the current line of the manager is in
\(ROWPAINT-FILE-SET), the file at hand on the lines of its own pairs; NIL,
said, on no such line."
  (let* ((manager (current-buffer))
         (entry (list-entry-at))
         (sum (and (consp entry) (case (first entry) (:section (second entry)) (:member (third entry)))))
         (sum (if (eq sum :here) (rowpaint-manager-here-sum manager) sum))
         (set (and (stringp sum) (rowpaint-manager-file-set manager sum))))
    (or set (progn (message "Not on a file whose colours are kept") nil))))

(defun rowpaint-manager-visit-set (set then)
  "Visit the file of SET, the manager's, where it was last opened, once it is
found there in the background, and call THEN with its buffer; said, THEN not
called, when where it was opened is not known or nothing is there now."
  (let ((path (rowpaint-file-set-path set)))
    (if (zerop (length path))
        (message "Where ~a was opened is not known" (rowpaint-file-set-name set))
        (work-later (current-buffer) "looking for the file"
                    (lambda () (ignore-errors (path-stamp path)))
                    (lambda (there)
                      (if there (funcall then (visit-path path)) (message "~a is not there now" path)))))))

(defun rowpaint-manager-in-file (function)
  "Call FUNCTION with the buffer of the file the manager's current line is in:
the one open, else the file visited first where it was last opened (looked
for in the background). Said, FUNCTION not called, when it is not there or
has changed since its colours were kept (its sum another)."
  (let ((set (rowpaint-manager-set-here)))
    (when set
      (let* ((sum (rowpaint-file-set-sum set)) (open (rowpaint-buffer-of-sum sum)))
        (flet ((in (buffer)
                 (rowpaint-when-ready buffer
                                      (lambda (state)
                                        (if (equal sum (rowpaint-state-sum state))
                                            (funcall function buffer)
                                            (message "~a has changed since its colours were kept: nothing done"
                                                     (rowpaint-file-name state)))))))
          (if open (in open) (rowpaint-manager-visit-set set #'in)))))))

(define-command rowpaint-manager-open (:cursors :once)
  "Open the file the current line is in, where it was last opened, as any file
is visited; whether it is still there is looked at in the background."
  (let ((set (rowpaint-manager-set-here)))
    (when set
      (rowpaint-manager-visit-set set #'identity))))

(defmethod visit-entry ((mode rowpaint-manager-mode) list entry other)
  "Open the file of the line's section, when it is not the file at hand."
  (declare (ignore list entry other))
  (rowpaint-manager-open))

(defmethod visit-section ((mode rowpaint-manager-mode) list section other)
  "Open the file of the section whose heading is on the line; the file at
hand's section folds and unfolds, as any section does."
  (declare (ignore list other))
  (if (eq section :here)
      (call-next-method)
      (rowpaint-manager-open)))

(defun rowpaint-manager-marked-pairs (manager)
  "The pairs marked (>) in MANAGER as a table from each digit to (FG . BG),
for a file of pairs alone (ROWPAINT-PAIRS-TEXT); NIL, said, when two marked
pairs of one digit differ, or a marked digit has no pair."
  (let ((pairs (make-hash-table)))
    (block marked
      (loop for (where digit) in (rowpaint-manager-marked manager)
            do (let* ((pair (rowpaint-manager-pair manager where digit))
                      (had (gethash digit pairs)))
                 (cond ((null pair)
                        (message "Pair ~d marked has no colours: nothing written" digit)
                        (return-from marked nil))
                       ((and had (not (equal had pair)))
                        (message "Two pairs ~d are marked, ~a and ~a: mark one, nothing written"
                                 digit (rowpaint-pair-words had) (rowpaint-pair-words pair))
                        (return-from marked nil))
                       (t (setf (gethash digit pairs) pair)))))
      pairs)))

(defun rowpaint-manager-export-pairs (manager)
  "Write the pairs marked in MANAGER into a file of pairs alone, asked for in
the minibuffer (ROWPAINT-MANAGER-MARKED-PAIRS, ROWPAINT-PAIRS-TEXT)."
  (let ((pairs (rowpaint-manager-marked-pairs manager)))
    (when pairs
      (let ((state (rowpaint-manager-state manager)))
        (rowpaint-ask-where-to-write
         manager (and state (rowpaint-state-path state))
         (format nil "Write ~:d pair~:p into: " (hash-table-count pairs)) "pairs.rowpaint"
         "The pairs marked, in a file of pairs alone, which reading colours in gives any file as its own."
         (lambda (path)
           (copy-out-later manager path (lambda () (rowpaint-pairs-text pairs))
                           :then (lambda (words) (message "Pairs: ~a" words)))))))))

(define-command rowpaint-manager-export (:cursors :once)
  "Write the pairs marked into a file of pairs alone, which \\[rowpaint-import]
gives any file as its own; with none marked, the colours of the file the
current line is in into a file of their own, as \\[rowpaint-export] writes
them. The file is asked for in the minibuffer."
  (if (rowpaint-manager-marked (current-buffer))
      (rowpaint-manager-export-pairs (current-buffer))
      (let ((set (rowpaint-manager-set-here)))
        (when set
          (let ((known (and (plusp (length (rowpaint-file-set-path set))) (rowpaint-file-set-path set)))
                (manager (current-buffer))
                (sum (rowpaint-file-set-sum set)) (name (rowpaint-file-set-name set)))
            (rowpaint-ask-where-to-write
             manager known "Write the colours into: " (format nil "~a.rowpaint" name)
             (format nil "The colours of ~a." name)
             (lambda (path)
               (rowpaint-copy-out manager path known
                                  (lambda ()
                                    (multiple-value-bind (colours bad pairs) (rowpaint-replay-kept sum)
                                      (declare (ignore bad))
                                      (rowpaint-file-text colours sum name pairs)))))))))))

(define-command rowpaint-manager-forget (:cursors :once)
  "Forget the colours of the file the current line is in, after asking: its
journals in the state directory are deleted, of either kind, and nothing
else."
  (let ((set (rowpaint-manager-set-here)) (manager (current-buffer)))
    (when (and set (yes-or-no-p* (format nil "Forget the colours of ~a?" (rowpaint-file-set-name set))
                                 :details (format nil "~:d painted line~:p~[~:;, ~:*~:d painted piece~:p of text~] ~
                                                       and ~:d pair~:p of its own."
                                                  (rowpaint-file-set-painted set) (rowpaint-file-set-text set)
                                                  (hash-table-count (rowpaint-file-set-pairs set)))))
      (flet ((forgotten (gone)
               (dolist (buffer (buffer-list))
                 (let ((state (rowpaint-state buffer)))
                   (when (and (rowpaint-state-p state) (equal (rowpaint-state-sum state) (rowpaint-file-set-sum set)))
                     (rowpaint-again buffer))))
               (when (live-buffer-p manager)
                 (rowpaint-manager-start manager (lambda ()
                                                   (if gone
                                                       (format nil "The colours of ~a are forgotten"
                                                               (rowpaint-file-set-name set))
                                                       "The colours are being changed by another session"))))))
        ;; the first kind first: with the journal of runs gone, a reading would carry its colours over again
        (forget-state-journal (rowpaint-old-journal-path (rowpaint-file-set-sum set)) manager
                              (lambda (gone)
                                (if gone
                                    (forget-state-journal (rowpaint-journal-path (rowpaint-file-set-sum set)) manager
                                                          #'forgotten)
                                    (forgotten nil))))))))

(defun rowpaint-journals-to-forget ()
  "The files whose colours are kept, as FORGET-KEPT-FILES takes them: a list
for each, its name, then its journal of the first kind and its journal of runs,
the first kind first, as a reading would carry its colours over again with the
journal of runs gone. Reads the journals changed since they were last read, so
it is called in the background."
  (loop for set in (rowpaint-file-sets)
        for sum = (rowpaint-file-set-sum set)
        collect (list (if (plusp (length (rowpaint-file-set-path set)))
                          (abbreviated-path (rowpaint-file-set-path set))
                          sum)
                      (rowpaint-old-journal-path sum) (rowpaint-journal-path sum))))

(define-command forget-rowpaint (:cursors :once)
  "Forget the colours of every file, after asking, the files named beside the
question: their journals in the state directory are deleted, and no file is
touched, nor any file of colours copied out. \\[rowpaint-manager-forget] in the
manager forgets those of one file, and \\[rowpaint-manager-export] copies them
out first."
  (forget-kept-files "the colours of every file"
                     :journals 'rowpaint-journals-to-forget
                     :after (lambda ()
                              (dolist (buffer (buffer-list))
                                (when (rowpaint-state-p (rowpaint-state buffer))
                                  (rowpaint-again buffer))
                                (when (typep (buffer-major-mode buffer) 'rowpaint-manager-mode)
                                  (rowpaint-manager-render buffer :keep)
                                  (rowpaint-manager-start buffer))))))
