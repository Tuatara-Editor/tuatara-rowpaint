;;;; commands.lisp --- rowpaint's commands: paint, clear, list, copy out and read back the colours of a file's lines.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Painting and clearing act on each cursor's selection, or on the line
;;;; point is on: a selection of whole lines and a line with nothing selected
;;;; paint lines, selected text paints that text alone. Only what is shown is
;;;; acted on: what search filters or folds hide is left as it is. A change
;;;; shows at once and is kept in the background, in the state directory alone;
;;;; in a buffer with changes not saved it is held until the buffer is saved.

(in-package #:rowpaint)

(defparameter *rowpaint-most-lines* 1000000
  "The most lines one command paints at once, the lines of all its selections
together, a line whose text alone is painted counted too: a selection of more
is refused, said. Clearing has no such bound.")

(defparameter *rowpaint-now-most* 10000
  "The most ranges of lines and pieces of text a change of colours may name,
and the most runs of lines painted alike and pieces of painted text the file's
colours may hold, for the change to be made at once; past either it is made in
the background, shown once made.")

(defparameter *rowpaint-list-most* 2000
  "The most painted lines the list of them shows: the first in the file, its
heading saying how many there are in all.")

(defun rowpaint-file-name (state)
  "The name of the file STATE is of, for what is said."
  (native-file-name (rowpaint-state-path state)))

(defun rowpaint-ready-state (buffer &optional then)
  "What rowpaint knows of BUFFER's file (ROWPAINT-STATE) when its colours may be
changed now; otherwise NIL, having said why: a buffer that is not a file's own
text (FILE-OCTETS-SHOWN-P), the file's sum still to be made, which is begun
then, in the background, or the file saved last not summed, so that no colour
can be kept for it (ROWPAINT-STATE-WHY) until it is read again or saved
changed. THEN, a function of the state, is then called
once the colours are read (ROWPAINT-STATE-ON-READY), in place of one given
before."
  (let ((state (rowpaint-current-state buffer)))
    (flet ((later (words)
             (when then
               (setf (rowpaint-state-on-ready state) (list then)))
             (message "~a ~a: ~:[try again~;done~] once its colours are read" words (rowpaint-file-name state) then)
             nil))
      (cond ((eq (rowpaint-state-status state) :none)
             (message "rowpaint: ~a" (or (rowpaint-state-why state) "no colours can be kept here")) nil)
            ((eq (rowpaint-state-status state) :idle)
             (rowpaint-sum buffer state)
             (later "Summing"))
            ((member (rowpaint-state-status state) '(:looking :summing :reading))
             (later "Still summing"))
            ((and (null (rowpaint-state-sum state)) (rowpaint-state-why state))
             (message "rowpaint: ~a; read it again, or save a change of it, first" (rowpaint-state-why state)) nil)
            (t state)))))

(defvar *rowpaint-asked-later* nil
  "True while a function ROWPAINT-WHEN-READY was given runs once the file's
colours are read, after the command that gave it ended.")

(defun rowpaint-when-ready (buffer function)
  "Call FUNCTION with BUFFER's ROWPAINT-STATE once its colours may be changed:
at once when they may; once the file is summed and its colours read, when
that is under way, while BUFFER is still the buffer at hand and its text as it
was; never, said, when they cannot be (ROWPAINT-READY-STATE) or BUFFER was
changed meanwhile."
  (let* ((version (buffer-version buffer))
         (state (rowpaint-ready-state
                 buffer
                 (lambda (state)
                   (cond ((not (eq (current-buffer) buffer))
                          (message "rowpaint: nothing done to ~a, no longer the buffer at hand"
                                   (rowpaint-file-name state)))
                         ((not (eql version (buffer-version buffer)))
                          (message "rowpaint: nothing done to ~a, changed while it was summed"
                                   (rowpaint-file-name state)))
                         (t (let ((*rowpaint-asked-later* t)) (funcall function state))))))))
    (when state
      (funcall function state))))

(defun rowpaint-y-or-n-p (prompt details)
  "Ask PROMPT, answered by y or n (Y-OR-N-P*), with DETAILS beside it: true
for y. Asked once the file's colours are read, after the command asking it
ended (ROWPAINT-WHEN-READY), only a key pressed once it is shown answers it,
so that keys typed meanwhile do not."
  (y-or-n-p* prompt :fresh *rowpaint-asked-later* :details details))

(defmacro rowpaint-with-ready-state ((buffer state &optional acted) &body body)
  "Run BODY with BUFFER bound to the buffer at hand and STATE to its
ROWPAINT-STATE once its colours may be changed (ROWPAINT-WHEN-READY); with
ACTED, (LINES PIECES) or (LINES PIECES MOST), LINES and PIECES bound to the
lines and the pieces of text the command acts on as it is given
\(ROWPAINT-ACTED-LINES, no more than MOST, *ROWPAINT-MOST-LINES* unless
given, NIL for no bound), and only when there are some; the selections they
were taken from end then (DROP-SELECTIONS), once BODY has run when it runs at
once, the cursors staying where they are."
  (destructuring-bind (&optional lines pieces (most '*rowpaint-most-lines*)) acted
    (if lines
        ;; what is asked for, told when the command is given
        `(let ((,buffer (current-buffer)))
           (multiple-value-bind (,lines ,pieces) (rowpaint-acted-lines ,buffer :most ,most)
             (when (or ,lines ,pieces)
               (rowpaint-when-ready ,buffer (lambda (,state) (declare (ignorable ,state)) ,@body))
               (drop-selections ,buffer))))
        `(let ((,buffer (current-buffer)))
           (rowpaint-when-ready ,buffer (lambda (,state) (declare (ignorable ,state)) ,@body))))))

(defun rowpaint-run-on-ready (state)
  "Call each function waiting for STATE's colours to be read
\(ROWPAINT-STATE-ON-READY) with it, in the order they came, now they are."
  (let ((waiting (rowpaint-state-on-ready state)))
    (setf (rowpaint-state-on-ready state) '())
    (dolist (function waiting)
      (funcall function state))))

(defun rowpaint-shown-lines (buffer start end &optional (most *rowpaint-most-lines*))
  "The lines (from 0) that begin in BUFFER's text from START below END and are
shown, those neither search filters nor folds hide (UNHIDDEN-PARTS), as
ranges (FIRST . LAST) in order; :UNKNOWN when the lines of a large file are
still being counted, or :TOO-MANY when there are more than MOST (NIL for no
bound). Complexity: O(parts log n)."
  (block lines
    (let ((ranges '()) (count 0))
      (loop for (from . to) in (unhidden-parts buffer start end)
            do (let* ((first (buffer-known-line-number buffer from))
                      (last (buffer-known-line-number buffer (max from (1- to)))))
                 (unless (and first last) (return-from lines :unknown))
                 ;; a part beginning inside a line: that line began in the part before
                 (when (and (plusp from) (eql first (buffer-known-line-number buffer (1- from)))) (incf first))
                 (incf count (max 0 (1+ (- last first))))
                 (when (and most (> count most)) (return-from lines :too-many))
                 (when (<= first last) (push (cons first last) ranges))))
      (nreverse ranges))))

(defun rowpaint-whole-lines-p (buffer start end)
  "True when the text of BUFFER from START below END is whole lines: START
at a line's start and END at one or at a line's end, the line end itself
left out, past START. Complexity: O(log n)."
  (and (< start end) (= start (buffer-line-start buffer start))
       (or (= end (buffer-line-start buffer end)) (= end (buffer-line-end buffer end)))))

(defun rowpaint-selected-pieces (buffer start end &optional most)
  "The pieces of text of BUFFER from START below END that are shown, those
neither search filters nor folds hide (UNHIDDEN-PARTS), as two values: a list
of (FIRST . LAST), the places (ROWPAINT-POSITION) of the first character and
the last of each piece, in order, a line end ending a piece left out of it, so
that a piece of a line end alone is none; and on how many lines they fall.
:UNKNOWN when the lines of a large file are still being counted, :TOO-MANY
when there are more than MOST lines (NIL for no bound), or :TOO-FAR when a
line or a column is past those painted text may have
\(+ROWPAINT-LINE-COLUMNS+), told before any piece is made. Complexity:
O(parts log n), and the columns of lines not yet counted read."
  (let ((pieces '()) (count 0) (far (1- +rowpaint-line-columns+)))
    (loop for (from . to) in (unhidden-parts buffer start end)
          do (let ((to (if (and (< from to) (= to (buffer-line-start buffer to))) (1- to) to)))
               (when (< from to)
                 (let ((line (buffer-known-line-number buffer from))
                       (last-line (buffer-known-line-number buffer to)))
                   (unless (and line last-line) (return-from rowpaint-selected-pieces :unknown))
                   (incf count (1+ (- last-line line)))
                   (when (and most (> count most)) (return-from rowpaint-selected-pieces :too-many))
                   (let ((column (buffer-column buffer from)) (last-column (1- (buffer-column buffer to))))
                     (when (or (> last-line far) (> column far) (> last-column far))
                       (return-from rowpaint-selected-pieces :too-far))
                     ;; a last column of -1, for an empty line, is the end of the line before
                     (push (cons (rowpaint-position line column) (rowpaint-position last-line last-column)) pieces))))))
    (values (nreverse pieces) count)))

(defun rowpaint-acted-lines (buffer &key (most *rowpaint-most-lines*))
  "What a command acts on in BUFFER, for each selection MAP-SELECTIONS gives,
as two values: the lines (from 0), as ranges (FIRST . LAST), of selections of
whole lines and of the line each cursor selecting nothing is on; and the
pieces of selected text that are not whole lines, a list of (FIRST . LAST)
\(ROWPAINT-SELECTED-PIECES). Only what is shown counts. Both NIL, said, when
there is nothing, more than MOST lines (NIL for no bound), text past the line
or column painted text may have, or it cannot be told now. Point after the
last line end of the text, or in an empty text, is on no line."
  (let ((ranges '()) (pieces '()) (count 0) (size (buffer-size buffer)))
    (flet ((fail (words) (message "~a" words) (return-from rowpaint-acted-lines (values nil nil)))
           (left () (and most (- most count))))
      (flet ((unknown () (fail "The lines of this file are still being counted: try again in a moment"))
             (too-many () (fail (format nil "More than ~:d lines selected: nothing painted"
                                        most))))
        (flet ((lines (start end)
                 ;; past the last line end: the empty line there is none of the file's
                 (when (< start size)
                   (let ((found (rowpaint-shown-lines buffer start (max end (1+ start)) (left))))
                     (case found
                       (:unknown (unknown))
                       (:too-many (too-many))
                       (t (loop for (first . last) in found do (incf count (1+ (- last first))))
                          (dolist (range found) (push range ranges)))))))
               (text (start end)
                 (multiple-value-bind (found lines) (rowpaint-selected-pieces buffer start end (left))
                   (case found
                     (:unknown (unknown))
                     (:too-many (too-many))
                     (:too-far (fail (format nil "Text past line or column ~:d cannot be painted: nothing painted"
                                             (1- +rowpaint-line-columns+)))))
                   (incf count lines)
                   (setf pieces (revappend found pieces)))))
          (map-selections (lambda (start end kind)
                            (case kind
                              (:lines (lines start end))
                              (:point (let ((start (buffer-line-start buffer start)))
                                        (lines start (min size (1+ start)))))
                              (t (if (rowpaint-whole-lines-p buffer start end) (lines start end) (text start end)))))
                          buffer))))
    (if (or ranges pieces)
        (values (nreverse ranges) (nreverse pieces))
        (progn (message "No line shown there: nothing done") (values nil nil)))))

(defun rowpaint-keep (buffer state lines &key whole)
  "Have LINES, journal lines, a list or a function giving them made as they are
written (ROWPAINT-RUNS-JOURNAL), added to the journal of the colours of
STATE, BUFFER's file, in the state directory, in the background
\(KEEP-STATE-JOURNAL-LINES), with a line telling which file it is of; said
when they could not be kept. From then on the journal is where the colours
are read from. When the colours came from the file of colours beside it, a
line painting each line they paint goes first in every write until one is
kept, so that the journal holds them too: those taken before the change, in
turn (ROWPAINT-STATE-BASE), else taken now; for a write begun before the one
that first carried them is known to be kept (it may have failed), taken from
the colours as they are then, so that no change is lost. They are taken as a
line for each pair naming its runs (ROWPAINT-COLOURS-JOURNAL). Complexity:
O(LINES), O(runs) for the first change of colours from beside the file whose
lines were not taken in turn, and for each such later write. While BUFFER
has changes not saved, or its sum is still being made after a save, nothing
is written: the colours are held and kept once it is saved (ROWPAINT-SAVED),
and ROWPAINT-STATE-PAINTED made ready to note what changed. WHOLE true says
LINES begin by taking every colour away: no lines from beside the file go
before them."
  (when (or (buffer-modified-p buffer) (null (rowpaint-state-sum state)))
    (setf (rowpaint-state-unsaved state) t
          (rowpaint-state-painted state) (or (rowpaint-state-painted state) (make-rowpaint-colours))
          (rowpaint-state-changed state) (get-universal-time))
    (return-from rowpaint-keep nil))
  (setf (rowpaint-state-saved state) (rowpaint-runs-snapshot (rowpaint-state-colours state))
        (rowpaint-state-painted state) nil)
  (let ((before (rowpaint-state-source state))
        (base (rowpaint-state-base state))
        (path (rowpaint-state-path state)) (size (rowpaint-state-size state)) (sum (rowpaint-state-sum state)))
    (setf (rowpaint-state-source state) :state (rowpaint-state-changed state) (get-universal-time))
    (when (eq before :beside)
      (setf (rowpaint-state-base state) nil))
    (rowpaint-note-index path size)
    (rowpaint-write-journal buffer path size sum lines
                          :base (and (eq before :beside) (not whole)
                                     (let ((base (if (functionp base)
                                                     base
                                                     ;; none taken in turn, or the step that took them failed
                                                     (rowpaint-colours-journal (rowpaint-state-colours state)
                                                                               (rowpaint-state-pairs state)))))
                                       (lambda ()
                                         (if (eq base :given)
                                             ;; the write that carried them may have failed
                                             (rowpaint-colours-journal (rowpaint-state-colours state)
                                                                       (rowpaint-state-pairs state))
                                             (shiftf base :given))))))))

(defun rowpaint-run-waiting (state)
  "Run the work on STATE's colours waiting its turn (ROWPAINT-IN-TURN), in
order, until none is left or one runs in the background; a step that fails
leaves the next to run all the same."
  (loop until (or (rowpaint-state-busy state) (null (rowpaint-state-waiting state)))
        do (let ((done nil))
             (unwind-protect (progn (funcall (pop (rowpaint-state-waiting state))) (setf done t))
               ;; a step that failed on this thread: the steps after it still run
               (unless done
                 (setf (rowpaint-state-busy state) nil)
                 (rowpaint-run-waiting state))))))

(defun rowpaint-in-turn (state step &optional buffer)
  "Have STEP, a function of none, run once the work on STATE's colours asked
before it has ended: at once when none waits. A step that works in the
background does so through ROWPAINT-STEP-LATER, and the next waits for it, so
that changes are made and kept in the order asked. With BUFFER, STATE's
buffer, STEP keeps what it changes (ROWPAINT-KEEP): while the colours still
come from the file beside it, the lines that carry them into the journal are
made first (ROWPAINT-MAKE-BASE). Complexity: O(steps waiting)."
  (when (and buffer (eq (rowpaint-state-source state) :beside) (null (rowpaint-state-base state)))
    (setf (rowpaint-state-base state) :making)
    (setf (rowpaint-state-waiting state)
          (nconc (rowpaint-state-waiting state) (list (lambda () (rowpaint-make-base buffer state))))))
  (setf (rowpaint-state-waiting state) (nconc (rowpaint-state-waiting state) (list step)))
  (rowpaint-run-waiting state))

(defun rowpaint-make-base (buffer state)
  "Take the colours of STATE, BUFFER's file, read from the file beside it, as
the journal's lines that carry them into its journal with the first change
kept (ROWPAINT-STATE-BASE, ROWPAINT-COLOURS-JOURNAL): a step in turn
\(ROWPAINT-IN-TURN), in the background for more than *ROWPAINT-NOW-MOST*
runs of lines and pieces of text together (ROWPAINT-RUNS-TOTAL), while
nothing changes them. Complexity: O(runs) on the editor's thread up to
*ROWPAINT-NOW-MOST*, else O(1)."
  (let ((colours (rowpaint-runs-snapshot (rowpaint-state-colours state)))
        (pairs (rowpaint-table-copy (rowpaint-state-pairs state))))
    (flet ((made (lines)
             (when (eq (rowpaint-state-base state) :making)
               (setf (rowpaint-state-base state) lines))))
      (if (<= (rowpaint-runs-total colours) *rowpaint-now-most*)
          (made (rowpaint-colours-journal colours pairs))
          (rowpaint-step-later buffer state "reading the colours beside the file"
                               (lambda () (rowpaint-colours-journal colours pairs))
                               #'made)))))

(defun rowpaint-step-later (buffer state words work then)
  "Run WORK, a function of none, in the background as a job of BUFFER, WORDS
saying what it does (WORK-LATER), as the step of STATE's colours now running
\(ROWPAINT-IN-TURN); then call THEN with what it gave on the editor's thread,
when STATE is still BUFFER's. The steps waiting go on after it, also when it
failed. Returns at once."
  (setf (rowpaint-state-busy state) t)
  (flet ((go-on ()
           ;; no change runs in the background now for edits to be kept for (ROWPAINT-STATE-MEANWHILE)
           (setf (rowpaint-state-busy state) nil (rowpaint-state-meanwhile state) :off)
           (rowpaint-run-waiting state)))
    (work-later buffer words work
                (lambda (made)
                  (unwind-protect (when (eq (rowpaint-state buffer) state) (funcall then made))
                    (go-on)))
                :failed (lambda (why) (go-on) (message "rowpaint: ~a" why)))))

(defun rowpaint-change-at-once-p (colours lines &optional pieces)
  "True when a change of LINES and PIECES (ROWPAINT-CHANGE-RUNS) of COLOURS,
a file's colours, is made at once: LINES and PIECES name no more than
*ROWPAINT-NOW-MOST* ranges and pieces together, and COLOURS holds no more
runs of lines and pieces of text together. Complexity: O(LINES + PIECES)."
  (and (<= (rowpaint-runs-total colours) *rowpaint-now-most*)
       (or (eq lines :all) (<= (+ (length lines) (length pieces)) *rowpaint-now-most*))))

(defun rowpaint-change-colours (colours lines function &optional pieces)
  "Change COLOURS, a file's colours, as ROWPAINT-CHANGE-RUNS does for LINES,
FUNCTION and PIECES (a list of (FIRST . LAST), places in the text): a list of
the journal's lines for what changed, a function giving them
\(ROWPAINT-RUN-CHANGES-JOURNAL) or NIL for nothing; how many lines changed;
the pairs LINES and PIECES are now shown in, painted text judged on the line
under it (ROWPAINT-SHOWN-PAIRS); and on how many lines the painted text
changed; and the changes of lines and of text (ROWPAINT-CHANGE-RUNS). LINES
and PIECES are put in order once for both. Complexity: that of
ROWPAINT-CHANGE-RUNS and of ROWPAINT-SHOWN-PAIRS."
  (let ((lines (if (eq lines :all) :all (rowpaint-ranges-in-order lines)))
        (pieces (rowpaint-ranges-in-order (or pieces #()))))
    (multiple-value-bind (changes count deltas pairs text-changes text-count)
        (rowpaint-change-ordered colours lines function pieces)
      (declare (ignore deltas pairs))
      (list (and (or changes text-changes) (rowpaint-run-changes-journal changes text-changes))
            count
            (rowpaint-shown-pairs colours lines pieces)
            text-count changes text-changes))))

(defun rowpaint-note-marks (marks made)
  "Note in MARKS, colours of a file's text marking what changed
\(ROWPAINT-STATE-PAINTED), the lines and text a change changed, MADE as
ROWPAINT-CHANGE-COLOURS gives it. Complexity: that of ROWPAINT-CHANGE-RUNS
for the changes."
  (flet ((ranges (changes)
           (map 'simple-vector (lambda (change) (cons (first change) (second change))) changes)))
    (rowpaint-change-runs marks (ranges (fifth made)) (constantly '(t . t)) (ranges (sixth made)))))

(defun rowpaint-changed (buffer state made then &optional marks whole)
  "Take in MADE, what ROWPAINT-CHANGE-COLOURS gave for a change of the colours
of STATE, BUFFER's file: colours hidden in BUFFER (\\[rowpaint-toggle]) shown
again, and when lines or text changed, kept in the background (ROWPAINT-KEEP),
or, while that is held, noted in ROWPAINT-STATE-PAINTED: MARKS, when given,
noted already with them in the background, stands for it; and the manager
drawn again; then THEN, when given, called with how many lines changed, the
pairs they are shown in and on how many lines the painted text changed. With
WHOLE true every colour shown is kept in place of the lines that changed
\(ROWPAINT-WHOLE-JOURNAL), as after a change whose lines were numbered for a
text edited since. Complexity: O(1) and the lines to keep handed over, and
while keeping is held without MARKS, O(changes) to note them."
  (setf (buffer-local buffer 'rowpaint-hidden) nil)
  (destructuring-bind (lines count pairs text-count &rest changes) made
    (declare (ignore changes))
    (when lines
      (if whole
          (rowpaint-keep buffer state
                         (rowpaint-whole-journal (rowpaint-state-colours state) (rowpaint-state-pairs state)) :whole t)
          (rowpaint-keep buffer state lines))
      (let ((painted (rowpaint-state-painted state)))
        (cond ((null painted))
              (marks (setf (rowpaint-state-painted state) marks))
              (t (rowpaint-note-marks painted made))))
      (rowpaint-colours-changed))
    (when then
      (funcall then count pairs text-count))))

(define-command rowpaint-toggle (:cursors :once)
  "Hide the colours of this buffer's lines, or show them again. They stay kept
as they are; painting or clearing lines shows them again. For this buffer
alone, until it is killed."
  (let* ((buffer (current-buffer))
         (hidden (setf (buffer-local buffer 'rowpaint-hidden) (not (buffer-local buffer 'rowpaint-hidden)))))
    (message "The colours of ~a are ~:[shown~;hidden~]" (buffer-name buffer) hidden)))

(defun rowpaint-change (buffer state lines colours &key then pieces)
  "Give LINES and PIECES of STATE, BUFFER's file, the colours COLOURS gives for
each, in turn after the changes asked before (ROWPAINT-IN-TURN,
ROWPAINT-CHANGE-NOW for LINES, COLOURS, THEN and PIECES), the lines and
pieces as the buffer's text stands now. Colours hidden in BUFFER
\(\\[rowpaint-toggle]) are shown again once the change is made.
Complexity: O(1) when work waits, else that of ROWPAINT-CHANGE-NOW."
  (let ((version (buffer-version buffer)))
    (rowpaint-in-turn state (lambda () (rowpaint-change-now buffer state lines colours then pieces version)) buffer)))

(defun rowpaint-change-now (buffer state lines colours then &optional pieces version)
  "Give LINES of STATE, BUFFER's file, a list of lines (from 0) and ranges
\(FIRST . LAST) of them or :ALL, and PIECES, a list of pieces of text (FIRST .
LAST) (ROWPAINT-ACTED-LINES), the colours COLOURS gives
\(ROWPAINT-CHANGE-RUNS), as a step in turn (ROWPAINT-IN-TURN): shown and kept
\(ROWPAINT-CHANGED) in one change, then THEN, when given, called with how
many lines changed, the pairs they are shown in and on how many lines the
painted text changed. Made at once while the ranges and pieces and the
file's runs are few (ROWPAINT-CHANGE-AT-ONCE-P); else in the background as a
job, on a copy of the colours, which then follows the edits made meanwhile
\(ROWPAINT-STATE-MEANWHILE) and stands for them, kept whole when there were
some; with what changed noted on a copy of ROWPAINT-STATE-PAINTED there too while keeping may be held. LINES and
PIECES are those of the buffer's text at VERSION, its BUFFER-VERSION when they
were taken: once it has been edited before the change begins, it is not made,
and said; so too when more edits than *ROWPAINT-EDITS-MOST* are made while it
is made. Complexity: that of ROWPAINT-CHANGE-RUNS on the editor's thread for a
change made at once, else O(1), and that of following the edits made
meanwhile."
  (labels ((stale-p ()
             (and version (not (eq lines :all)) (not (eql version (buffer-version buffer)))
                  (progn (message "rowpaint: nothing done to ~a, changed meanwhile" (rowpaint-file-name state))
                         t)))
           (change-step ()
             (let ((shown (rowpaint-state-colours state)))
               (cond
                 ((stale-p))
                 ((rowpaint-change-at-once-p shown lines pieces)
                  (rowpaint-changed buffer state (rowpaint-change-colours shown lines colours pieces) then))
                 (t
                  (let ((copy (rowpaint-runs-snapshot shown))
                        ;; noted whether or not keeping is held when it ends: an edit meanwhile may hold it
                        (marks (rowpaint-runs-snapshot (or (rowpaint-state-painted state) (make-rowpaint-colours)))))
                    (setf (rowpaint-state-meanwhile state) (cons 0 '()))
                    (rowpaint-step-later
                     buffer state "painting lines"
                     (lambda ()
                       (let ((made (rowpaint-change-colours copy lines colours pieces)))
                         (rowpaint-note-marks marks made)
                         made))
                     (lambda (made)
                       (let ((meanwhile (shiftf (rowpaint-state-meanwhile state) :off)))
                         (cond ((not (eq (rowpaint-state-colours state) shown))
                                ;; the colours were replaced meanwhile: the change made on them next, before any
                                ;; asked after it
                                (push #'change-step (rowpaint-state-waiting state)))
                               ((not (consp meanwhile))
                                (message "rowpaint: nothing done to ~a, changed too much meanwhile"
                                         (rowpaint-file-name state)))
                               (t
                                ;; the edits made meanwhile, which the colours shown followed, followed by the copy
                                (dolist (edits (reverse (cdr meanwhile)))
                                  (rowpaint-follow-edits copy edits)
                                  (rowpaint-follow-edits marks edits))
                                (setf (rowpaint-state-colours state) copy)
                                ;; MADE's lines are numbered for the text before those edits: when the text was saved
                                ;; meanwhile they would be kept under its new sum, so every colour is kept instead
                                (rowpaint-changed buffer state made then marks (consp (cdr meanwhile))))))))))))))
    (change-step)))

(defun rowpaint-colour-words (typed)
  "What is said of TYPED, a colour being typed: how a colour is written, or
NIL when TYPED is one or nothing."
  (let ((typed (string-trim " " typed)))
    (cond ((or (zerop (length typed)) (rowpaint-colour typed)) nil)
          ((and (char= (char typed 0) #\#) (<= (length typed) 7)
                (every (lambda (c) (and (< (char-code c) 128) (digit-char-p c 16))) (subseq typed 1)))
           (format nil "~d more digit~:p" (- 7 (length typed))))
          (t "#RRGGBB: # and six hexadecimal digits"))))

(defun rowpaint-read-colour (what)
  "Ask in the minibuffer for a colour, WHAT saying which: #rrggbb, or NIL when
nothing is typed. Each key typed says whether what is typed is a colour yet;
an answer that is not one is refused, said."
  (let ((text (string-trim " " (read-string (format nil "~a: " what)
                                            :details "#RRGGBB, or nothing to leave it as it is."
                                            :changed (lambda (typed)
                                                       (let ((words (rowpaint-colour-words typed)))
                                                         (when words (message "~a" words))))))))
    (cond ((zerop (length text)) nil)
          ((rowpaint-colour text))
          (t (refuse "~a is not a colour: write #RRGGBB" text)))))

(defun rowpaint-contrast-words (pairs)
  "Words saying that a pair of PAIRS, each (FG . BG), the colours lines or text
are shown in, NIL standing for the window's own (the :default face's), stands
less than *ROWPAINT-LEAST-CONTRAST* apart in contrast (CONTRAST-RATIO); NIL
when none does or it cannot be told."
  (loop with theme = (rowpaint-theme-colours)
        for (fg . bg) in pairs
        for text = (or fg (car theme))
        for ground = (or bg (cdr theme))
        for ratio = (and text ground (contrast-ratio text ground))
        when (and ratio (< ratio *rowpaint-least-contrast*))
          return (format nil "~a on ~a stand ~,1f:1 apart, under ~d:1: painted as asked"
                         (if (stringp text) text "the window's text")
                         (if (stringp ground) ground "the window's ground")
                         ratio *rowpaint-least-contrast*)))

(defun rowpaint-changed-words (count text-count &optional pieces)
  "What changed, in words, COUNT lines and the painted text on TEXT-COUNT
lines: \"3 lines\", \"text on 2 lines\" or both; with PIECES true,
TEXT-COUNT pieces of text: \"2 pieces of text\"."
  (format nil "~:[~:d line~:p~;~*~]~:[~; and ~]~:[~*~;~:[text on ~:d line~:p~;~:d piece~:p of text~]~]"
          (and (zerop count) (plusp text-count)) count (and (plusp count) (plusp text-count))
          (plusp text-count) pieces text-count))

(defun rowpaint-paint-lines (buffer state lines pieces fg bg words)
  "Paint LINES and PIECES (ROWPAINT-CHANGE) of STATE, BUFFER's file, with the
text colour FG and the ground BG, each #rrggbb or NIL to leave the line's or
the text's own; then say what WORDS, a function of what changed in words
\(ROWPAINT-CHANGED-WORDS), gives, or that a pair stands less than 3:1 apart
\(ROWPAINT-CONTRAST-WORDS). With no PIECES, text painted on the lines is taken
away, and said so after WORDS' (ROWPAINT-TAKEN-WORDS)."
  (rowpaint-change buffer state lines (lambda (had) (cons (or fg (car had)) (or bg (cdr had))))
                   :pieces pieces
                   :then (lambda (count pairs text-count)
                           (let ((taken (and (null pieces) (plusp text-count))))
                             (message "~a" (or (rowpaint-contrast-words pairs)
                                               (format nil "~a~@[, ~a~]"
                                                       (funcall words (rowpaint-changed-words
                                                                       count (if taken 0 text-count)))
                                                       (and taken (rowpaint-taken-words count text-count)))))))))

(defun rowpaint-taken-words (count text-count)
  "Words saying that the text painted on TEXT-COUNT lines was taken away as
COUNT lines changed colours: \"its painted text taken away\", \"their ...\",
\"the painted text on 2 of them taken away\" when fewer, or \"the painted
text on 3 lines taken away\" when more, as when lines painted again in their
own pair changed no colour."
  (cond ((< text-count count) (format nil "the painted text on ~:d of them taken away" text-count))
        ((> text-count count) (format nil "the painted text on ~:d line~:p taken away" text-count))
        ((= count 1) "its painted text taken away")
        (t "their painted text taken away")))

(define-command rowpaint-paint (:cursors :once)
  "Paint each cursor's selection, or the line point is on, with a text colour
and a ground of your own, each asked for as #RRGGBB, either left empty to
leave that colour as it was. A selection of whole lines paints those lines;
selected text paints that text alone, drawn over its lines' colours, its
ground never past a line's end; a rectangle paints each of its rows, as a
block of cursors would. Only what is shown is painted: what search
filters or folds hide is left as it is. A pair that stands less than 3:1
apart in contrast is painted all the same, and said; text is judged as shown,
a colour left empty being its line's. The colours are kept for you alone in
Tuatara's state directory, by the file's SHA-256 sum, never beside the file: a
copy of the file anywhere shows them, a changed file none. The selections end
once it is given, each cursor staying where it is."
  (rowpaint-with-ready-state (buffer state (lines pieces))
    (let* ((fg (rowpaint-read-colour "Text colour"))
           (bg (rowpaint-read-colour "Ground colour")))
      (if (and (null fg) (null bg))
          (message "No colour given: nothing painted")
          (rowpaint-paint-lines buffer state lines pieces fg bg (lambda (words) (format nil "~a painted" words)))))))

(define-command rowpaint-paint-preset (:cursors :once)
  "Paint each cursor's selection, or the line point is on, as
\\[rowpaint-paint] paints it, with the pair of colours of the digit that ran
it: C-c P 1 to C-c P 9, or a count before M-x. The pair is the file's own for
that digit when it has one (\\[rowpaint-manager]), else *ROWPAINT-PRESETS*'.
A colour the pair leaves out stays as the line or the text has it. A digit
with no pair, or a setting that is not right, is said, and nothing painted."
  (let ((digit (rowpaint-command-digit)))
    (if (null digit)
        (message "Which pair? C-c P 1 to C-c P 9, or a count from 1 to 9 before M-x")
        (rowpaint-with-ready-state (buffer state (lines pieces))
          (multiple-value-bind (pair from fault) (rowpaint-pair state digit)
            (cond (fault (message "~a" fault))
                  ((null pair)
                   (message "No pair for ~d: \\[rowpaint-manager] gives one, as *rowpaint-presets* does" digit))
                  (t (let ((whose (if (eq from :file) "this file's" "the setting's")))
                       (rowpaint-paint-lines buffer state lines pieces (car pair) (cdr pair)
                                           (lambda (words)
                                             (format nil "~a painted with pair ~d (~a)" words digit whose)))))))))))

(define-command rowpaint-clear (:cursors :once)
  "Take away the colours of each cursor's selection, or of the line point is
on: of whole lines and the text painted on them, or of selected text alone,
the painted text cut where the selection ends; of a rectangle, each of its
rows. Only of what is shown: what search filters or folds hide is left as it
is. The selections end once it is given, each cursor staying where it is."
  (rowpaint-with-ready-state (buffer state (lines pieces nil))
    (rowpaint-change buffer state lines (constantly nil)
                     :pieces pieces
                     :then (lambda (count pairs text-count)
                             (declare (ignore pairs))
                             (message "~a cleared" (rowpaint-changed-words count text-count))))))

(define-command rowpaint-clear-all (:cursors :once)
  "Take away the colours of every line of this file and of all its painted
text, after asking. While changes asked before are still being made, the
question names no count: everything painted once they are made is cleared,
and the echo area says how much."
  (rowpaint-with-ready-state (buffer state)
    (let* ((colours (rowpaint-state-colours state))
           (count (rowpaint-painted-count colours)) (text (rowpaint-runs-count colours t))
           (pending (or (rowpaint-state-busy state) (rowpaint-state-waiting state))))
      (cond ((and (not (rowpaint-painted-p colours)) (not pending))
             (message "No line of ~a is painted" (rowpaint-file-name state)))
            ((rowpaint-y-or-n-p (if pending
                                    "Clear the colours of every painted line and text?"
                                    (format nil "Clear the colours of ~a?" (rowpaint-changed-words count text t)))
                                (format nil "Of ~a~:[~;, once the changes asked before are made~]."
                                        (rowpaint-file-name state) pending))
             (rowpaint-change buffer state :all (constantly nil)
                              :then (lambda (count pairs text-count)
                                      (declare (ignore pairs))
                                      (message "~a cleared" (rowpaint-changed-words count text-count)))))))))

;;; The list of painted lines

(define-major-mode rowpaint-list-mode special-mode
  "The painted lines and text of a file (\\[rowpaint-list]): each line's number
or each piece's first and last line and column, its colours and its text.
\\<rowpaint-list-mode>\\[list-visit] goes to it."
  :lighter "Painted" :interactive nil)

(defmethod list-entry-noun ((mode rowpaint-list-mode))
  "A painted line or piece of text of a file."
  "painted line")

(defun rowpaint-place-words (place)
  "PLACE, a place in a file's text (ROWPAINT-POSITION), as LINE:COLUMN, each
counted as you see them (USER-COUNT-NUMBER)."
  (multiple-value-bind (line column) (rowpaint-line-column place)
    (format nil "~d:~d" (user-count-number line :line) (user-count-number column :column))))

(defun rowpaint-place-octet (buffer place)
  "The octet of BUFFER where PLACE, a place in its file's text
\(ROWPAINT-POSITION), is, or the end of its line when the line is shorter;
NIL when the line is not there or its place is not known yet. Complexity:
O(log n)."
  (multiple-value-bind (line column) (rowpaint-line-column place)
    (let ((start (buffer-known-line-position buffer line)))
      (and start (< start (buffer-size buffer)) (buffer-column-position buffer start column)))))

(defparameter *rowpaint-list-text-most* 100
  "The most characters of a line's text, or of a piece's from its first, the
list of painted lines shows.")

(defun rowpaint-text-from (buffer start column)
  "The text of BUFFER's line beginning at START from COLUMN on, on one line
\(ONE-LINE), shortened to *ROWPAINT-LIST-TEXT-MOST* characters; only those
are read, however long the line. Complexity: O(log n +
*ROWPAINT-LIST-TEXT-MOST*)."
  (shorten-string (one-line (buffer-string buffer :start (buffer-column-position buffer start column)
                                                  :end (buffer-column-position buffer start
                                                                               (+ column *rowpaint-list-text-most* 1))))
                  *rowpaint-list-text-most*))

(defun rowpaint-list-render (list buffer state found)
  "Fill LIST with FOUND, what ROWPAINT-FIRST-PAINTED found of STATE, BUFFER's
file: the first painted lines in order, then the first pieces of painted
text, each with the start of its text (ROWPAINT-TEXT-FROM). Complexity:
O(entries x (log n + log runs + *ROWPAINT-LIST-TEXT-MOST*))."
  (destructuring-bind (lines total pieces pieces-total) found
    (let ((colours (rowpaint-state-colours state))
          (rope-size (buffer-size buffer)))
      (render-table-list
       list '(("Line" :width 21 :right t) ("Text" :width 7) ("Ground" :width 7) ("What it says"))
       (append (loop for line in lines collect (list buffer line))
               (loop for piece in pieces collect (cons buffer piece)))
       (lambda (entry mark section)
         (declare (ignore mark section))
         (if (rest (rest entry))
             (destructuring-bind (first last pair) (rest entry)
               (multiple-value-bind (line column) (rowpaint-line-column first)
                 (let ((start (buffer-known-line-position buffer line)))
                   (list (format nil "~a-~a" (rowpaint-place-words first) (rowpaint-place-words last))
                         (or (car pair) "-") (or (cdr pair) "-")
                         (if (and start (< start rope-size)) (rowpaint-text-from buffer start column) "")))))
             (let* ((line (second entry))
                    (pair (rowpaint-colours-at colours line))
                    (start (buffer-known-line-position buffer line))
                    (text (if (and start (< start rope-size)) (rowpaint-text-from buffer start 0) "")))
               (list (princ-to-string (user-count-number line :line)) (or (car pair) "-") (or (cdr pair) "-")
                     text))))
       :before (list (cons (format nil "Painted lines of ~a: ~:d~:[~*~;, the first ~:d shown~]~
                                        ~[~:;, ~:*~:d piece~:p of text~]~:[~*~;, the first ~:d shown~], ~a~
                                        ~[~:;, ~:*~:d pair~:p under 3:1 made readable~]~%"
                                   (rowpaint-file-name state) total (< (length lines) total) (length lines)
                                   pieces-total (< (length pieces) pieces-total) (length pieces)
                                   (rowpaint-source-words state) (rowpaint-state-readable state))
                           :heading))))))

(defun rowpaint-source-words (state)
  "Where the colours of STATE's file come from, in words."
  (case (rowpaint-state-source state)
    (:beside (format nil "from ~a beside the file, read only" (native-file-name (rowpaint-beside-path
                                                                                (rowpaint-state-path state)))))
    (:state "kept in the state directory")
    (t "none kept yet")))

(define-command rowpaint-list (:cursors :once)
  "List the painted lines of this file, with their colours and their text, the
first *ROWPAINT-LIST-MOST* of them when there are more, then as many pieces of
painted text, each from its first line and column to its last;
\\<rowpaint-list-mode>\\[list-visit] on one goes to it. Shown once the
changes asked before are made."
  (rowpaint-with-ready-state (buffer state)
    (if (not (rowpaint-painted-p (rowpaint-state-colours state)))
        (message "No line of ~a is painted" (rowpaint-file-name state))
        (rowpaint-in-turn
         state
         (lambda ()
           (let ((list (buffer-in-mode (format nil "*Painted lines of ~a*" (rowpaint-file-name state))
                                       'rowpaint-list-mode)))
             (rowpaint-list-render list buffer state
                                   (multiple-value-list
                                    (rowpaint-first-painted (rowpaint-state-colours state) *rowpaint-list-most*)))
             (pop-to-buffer list)))))))

(defmethod visit-entry ((mode rowpaint-list-mode) list entry other)
  "Go to the painted line or the start of the piece of painted text on the
list's line, in its buffer."
  (declare (ignore list))
  (destructuring-bind (buffer line &optional last pair) entry
    (declare (ignore last pair))
    (if (not (live-buffer-p buffer))
        (message "The buffer of that file has been killed")
        (let ((start (if (rest (rest entry))
                         (rowpaint-place-octet buffer line)
                         (buffer-known-line-position buffer line))))
          (cond ((null start)
                 (message "~a is not there, or its place is not known yet"
                          (if (rest (rest entry))
                              (rowpaint-place-words line)
                              (format nil "Line ~:d" (user-count-number line :line)))))
                (t (if other (display-buffer buffer) (pop-to-buffer buffer))
                   (setf (buffer-point buffer) start)))))))

;;; Copying out and reading back

(define-command rowpaint-export (:cursors :once)
  "Write the colours of this file's lines into a file of their own, asked for
in the minibuffer (beside the file at first, else where *COPY-OUT-DIRECTORY*
says): a plain text file holding the file's SHA-256 sum, a line for each of
its own pairs of colours (\\[rowpaint-manager]) and a line for each pair its
lines are painted in, naming the runs of lines painted in it, read back by
\\[rowpaint-import]; put beside the file as NAME.rowpaint, it is read as the
file's colours when none are kept. A name taken gets (2) and so on, nothing is
written over but that file beside the file, after asking, and nothing is
written in a directory set as evidence (*EVIDENCE-DIRECTORIES*)
\(COPY-OUT-LATER). It is written in the background. In the rowpaint manager,
the colours of the file the current line is in are written, as
\\<rowpaint-manager-mode>\\[rowpaint-manager-export] writes them."
  (if (typep (buffer-major-mode (current-buffer)) 'rowpaint-manager-mode)
      (rowpaint-manager-export)
      (rowpaint-with-ready-state (buffer state)
        (cond ((not (rowpaint-saved-p buffer state)))
              ((and (not (rowpaint-painted-p (rowpaint-state-colours state)))
                    (zerop (hash-table-count (rowpaint-state-pairs state))))
               (message "No line of ~a is painted: nothing written" (rowpaint-file-name state)))
              (t (rowpaint-ask-where-to-write
                  buffer (rowpaint-state-path state) "Write the colours into: "
                  (format nil "~a.rowpaint" (rowpaint-file-name state))
                  (format nil "The colours of ~a." (rowpaint-file-name state))
                  (lambda (path) (rowpaint-export-later buffer state path))))))))

(defun rowpaint-ask-where-to-write (buffer file prompt name details function)
  "Ask in the minibuffer, PROMPT with DETAILS beside it, where to write a file
of BUFFER's, offering NAME in the directory to write beside FILE in
\(COPY-OUT-DIRECTORY-LATER, *COPY-OUT-DIRECTORY*), then call FUNCTION with
the path given; said when none is. Returns at once."
  (copy-out-directory-later
   file
   (lambda (directory)
     (let ((path (read-native-path prompt :kind :any :writing t :initial (path-join directory name) :details details)))
       (if (null path)
           (message "No file named: nothing written")
           (funcall function path))))
   :buffer buffer))

(defun rowpaint-saved-p (buffer state)
  "True when BUFFER, STATE's, holds no change not saved and the sum of the file
saved is known, so that its colours are those of the file its sum names;
otherwise NIL, said: a file of colours names the file by its sum, and lines
of a text not saved are not its lines."
  (cond ((buffer-modified-p buffer)
         (message "Save ~a first: its colours are kept by the sum of the file as saved" (rowpaint-file-name state))
         nil)
        ((null (rowpaint-state-sum state))
         (message "~a is still being summed after it was saved: try again once it is" (rowpaint-file-name state))
         nil)
        (t t)))

(defun rowpaint-copy-out (buffer path file contents)
  "Write what CONTENTS, a function of none run in the background, gives into
PATH as a job of BUFFER, never in a directory set as evidence: a new file
\(COPY-OUT-LATER), a name taken getting (2) and so on; but when PATH is the
file of colours beside FILE (ROWPAINT-BESIDE-PATH) and one is there, it is
written over after asking (REPLACE-FILE), whole, the old or the new, and
nothing written when the answer is no, nor without asking where nothing may
be written (WRITING-REFUSAL). What was done is said."
  (if (and file
           (string= (native path) (native (rowpaint-beside-path file)))
           (eq :regular (ignore-errors (path-kind path :follow nil))))
      (let ((refused (writing-refusal path :follow nil)))
        (cond (refused (message "Colours not written: ~a" refused))
              ((y-or-n-p* (format nil "Replace ~a beside the file?" (native-file-name path))
                          :details "It is read as the file's colours where none are kept, as on another computer.")
               (work-later buffer "writing a file"
                           (lambda ()
                             (replace-file path (funcall contents))
                             (format nil "Written over ~a" (native path)))
                           (lambda (words) (message "Colours: ~a" words))
                           :failed (lambda (words) (message "Colours not written: ~a" words))))
              (t (message "~a is as it was: nothing written" (native-file-name path)))))
      (copy-out-later buffer path contents :then (lambda (words) (message "Colours: ~a" words)))))

(defun rowpaint-export-later (buffer state path)
  "Write the colours of STATE's file, BUFFER's, as they are now into PATH, in
the background, never in a directory set as evidence: a new file, or the file
of colours beside the file written over after asking (ROWPAINT-COPY-OUT). A
copy of them is made first, so that what is painted meanwhile is no part of
it. Complexity: O(the file's own pairs) on the calling thread for the copy."
  (let ((colours (rowpaint-runs-snapshot (rowpaint-state-colours state)))
        (pairs (rowpaint-table-copy (rowpaint-state-pairs state)))
        (sum (rowpaint-state-sum state)) (name (rowpaint-file-name state)))
    (rowpaint-copy-out buffer path (rowpaint-state-path state)
                       (lambda () (rowpaint-file-text colours sum name pairs)))))

(defun rowpaint-import-file (path state shown shown-pairs theme)
  "Read the file of colours at PATH (ROWPAINT-READ-FILE) and paint what it
paints on a copy of SHOWN and SHOWN-PAIRS, the colours and pairs of STATE's
file as they are shown, when it is for that very file: the colours of the
lines it does not name left as they are, and its own pairs of colours too,
taken as they are shown first. From a file of pairs alone, those pairs are
given to the file as its own, its lines painted in a pair's colours before
painted in the new ones (ROWPAINT-GIVE-PAIRS). Pairs under 3:1 are made
readable against THEME, the window's colours taken on the editor's thread
\(ROWPAINT-THEME-COLOURS), and many colours rounded (ROWPAINT-MAKE-READABLE).
Five values: words saying what was done; the colours and the pairs after, or
NIL when nothing changed; how many pairs were made readable; and the
journal's lines for what changed, a list or a function giving them
\(ROWPAINT-JOURNAL-JOIN). Reads a file, so it is called in the background,
while nothing changes SHOWN. Complexity: O(the file + runs)."
  ;; FOUND is the colours read, or with no SUM the words saying why there are none
  (multiple-value-bind (sum found bad pairs) (rowpaint-read-file path)
    (cond ((null sum) (values found nil nil 0 nil))
          ((eq sum :pairs)
           (let ((readable (rowpaint-make-readable found pairs theme))
                 (now (rowpaint-runs-snapshot shown))
                 (now-pairs (rowpaint-table-copy shown-pairs t)))
             (multiple-value-bind (lines count)
                 (rowpaint-give-pairs now now-pairs (loop for digit from 1 to 9
                                                          for pair = (gethash digit pairs)
                                                          when pair collect (cons digit pair)))
               (if (null lines)
                   (values (format nil "~a gives no pair this file has not" (native-file-name path)) nil nil 0 nil)
                   (values (format nil "~:d pair~:p read from ~a, ~:d line~:p recoloured~
                                    ~[~:;, ~:*~:d pair~:p under 3:1 made readable~]~[~:;, ~:*~:d line~:p passed over~]"
                                   (hash-table-count pairs) (native-file-name path) count readable bad)
                           now now-pairs readable lines)))))
          ((string/= sum (rowpaint-state-sum state))
           (values (format nil "~a holds the colours of another file (sum ~a...): nothing read"
                           (native-file-name path) (subseq sum 0 8))
                   nil nil 0 nil))
          (t (multiple-value-bind (readable rounded) (rowpaint-make-readable found pairs theme)
               (let* ((own (loop for digit from 1 to 9
                                 for pair = (gethash digit pairs)
                                 when (and pair (not (equal pair (gethash digit shown-pairs))))
                                   collect (rowpaint-pair-line digit (car pair) (cdr pair))))
                      (now (rowpaint-runs-snapshot shown))
                      (runs (make-array 16 :adjustable t :fill-pointer 0))
                      (given (make-array 16 :adjustable t :fill-pointer 0))
                      (pieces (make-array 0 :adjustable t :fill-pointer 0))
                      (piece-pairs (make-array 0 :adjustable t :fill-pointer 0)))
                 (flet ((gather (runs given)
                          ;; a function putting each run it is given and its pair at the end of RUNS and GIVEN
                          (lambda (first last pair)
                            (vector-push-extend (cons first last) runs (max 16 (length runs)))
                            (vector-push-extend pair given (max 16 (length given))))))
                   (map-rowpaint-runs (gather runs given) found)
                   (map-rowpaint-runs (gather pieces piece-pairs) found :text t))
                 (multiple-value-bind (changes changed deltas painted-in text-changes text-changed)
                     (rowpaint-set-runs now (coerce runs 'simple-vector) (coerce given 'simple-vector)
                                        (coerce pieces 'simple-vector) (coerce piece-pairs 'simple-vector))
                   (declare (ignore deltas painted-in))
                   (let ((count (+ (length own) changed text-changed))
                         (lines (rowpaint-journal-join own (and (or changes text-changes)
                                                                (rowpaint-run-changes-journal changes text-changes))))
                         (tail (format nil "~:[~;, its colours rounded to 4,096~]~
                                            ~[~:;, ~:*~:d pair~:p under 3:1 made readable~]~
                                            ~[~:;, ~:*~:d line~:p passed over~]" rounded readable bad)))
                     (if (null lines)
                         (values (format nil "~a paints nothing new~a" (native-file-name path) tail) nil nil 0 nil)
                         (let ((now-pairs (rowpaint-table-copy shown-pairs t)))
                           (maphash (lambda (digit pair) (setf (gethash digit now-pairs) pair)) pairs)
                           (values (format nil "~:d change~:p read from ~a~a" count (native-file-name path) tail)
                                   now now-pairs readable lines)))))))))))

(defun rowpaint-import-later (buffer state path)
  "Read the file of colours at PATH into the colours of STATE's file, BUFFER's,
in the background (ROWPAINT-IMPORT-FILE), in turn after the changes asked
before (ROWPAINT-IN-TURN): shown and kept in its journal after those changes
\(ROWPAINT-KEEP); what was done said, and the manager drawn again.
Complexity: O(the file's own pairs) on the calling thread, and O(1) to hand
the colours over once read."
  (rowpaint-in-turn
   state
   (lambda ()
     ;; nothing changes the colours shown while the job runs: changes asked meanwhile wait their turn
     (let ((shown (rowpaint-runs-snapshot (rowpaint-state-colours state))) (version (buffer-version buffer))
           (shown-pairs (rowpaint-table-copy (rowpaint-state-pairs state)))
           (theme (rowpaint-theme-colours)))
       (rowpaint-step-later
        buffer state "reading colours"
        (lambda () (multiple-value-list (rowpaint-import-file path state shown shown-pairs theme)))
        (lambda (read)
          (destructuring-bind (words colours pairs readable lines) read
            (when (and colours (not (eql version (buffer-version buffer))))
              (setf colours nil
                    words (format nil "nothing read into ~a, changed meanwhile" (rowpaint-file-name state))))
            (when colours
              (setf (rowpaint-state-colours state) colours (rowpaint-state-pairs state) pairs
                    (rowpaint-state-readable state) (+ (rowpaint-state-readable state) readable))
              (rowpaint-keep buffer state lines)
              (rowpaint-colours-changed))
            (message "~a" words))))))
   buffer))

(define-command rowpaint-import (:cursors :once)
  "Read a file of colours, written by \\[rowpaint-export] or put beside the
file as NAME.rowpaint (offered first when there is one), and paint this
file's lines and text as it says, when it holds the colours of this very
file: what it does not name stays as it is, but for the text painted on lines
it paints. A file of pairs alone, written from the manager's marked pairs,
gives this file those pairs as its own, the lines painted in a pair before
painted in its new colours. Its text is read as data alone; a line that makes
no sense is passed over and counted, and a pair of colours under 3:1 is drawn
readable: its ground kept, its text in the window's text or ground colour.
It is read in the background. In the rowpaint manager, into the file the
current line is in, opened first when it is not open."
  (if (typep (buffer-major-mode (current-buffer)) 'rowpaint-manager-mode)
      (rowpaint-manager-in-file #'rowpaint-import-in)
      (rowpaint-import-in (current-buffer))))

(defun rowpaint-import-in (buffer)
  "Ask for a file of colours and read it into the colours of BUFFER's file, as
\\[rowpaint-import] says, once they may be changed (ROWPAINT-WHEN-READY)."
  (rowpaint-when-ready
   buffer
   (lambda (state)
     (flet ((ask (initial)
              (let ((path (read-native-path "Read colours from: " :kind :file :initial initial)))
                (if (null path)
                    (message "No file named: nothing read")
                    (rowpaint-import-later buffer state path)))))
       (cond ((not (rowpaint-saved-p buffer state)))
             ((rowpaint-state-beside state) (ask (rowpaint-beside-path (rowpaint-state-path state))))
             (t (copy-out-directory-later (rowpaint-state-path state) #'ask :buffer buffer)))))))
