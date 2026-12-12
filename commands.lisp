;;;; commands.lisp --- rowpaint's commands: paint, clear, list, copy out and read back the colours of a file's lines.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Painting and clearing act on the lines the selection touches, or on the
;;;; line point is on, and only on those shown: lines search filters or folds
;;;; hide are left as they are. A change shows at once and is kept in the
;;;; background, in the state directory alone.

(in-package #:rowpaint)

(defparameter *rowpaint-most-lines* 1000000
  "The most lines one command paints at once, each painted line kept in memory:
a selection of more is refused, said. Clearing has no such bound.")

(defparameter *rowpaint-now-most* 10000
  "The most lines a change of colours, or the list of painted lines, may touch
to be made at once; one touching more is made in the background, shown once
made.")

(defparameter *rowpaint-list-most* 2000
  "The most painted lines the list of them shows: the first in the file, its
heading saying how many there are in all.")

(defun rowpaint-file-name (state)
  "The name of the file STATE is of, for what is said."
  (native-file-name (rowpaint-state-path state)))

(defun rowpaint-ready-state (buffer &optional then)
  "What rowpaint knows of BUFFER's file (ROWPAINT-STATE) when its colours may be
changed now; otherwise NIL, having said why: a buffer that is not a file's own
text (FILE-OCTETS-SHOWN-P), changes not saved, or the file's sum still to be
made, which is begun then, in the background. THEN, a function of the state,
is then called once the colours are read (ROWPAINT-STATE-ON-READY), in place
of one given before."
  (let ((state (rowpaint-current-state buffer)))
    (flet ((later (words)
             (when then
               (setf (rowpaint-state-on-ready state) (list then)))
             (message "~a ~a: ~:[try again~;done~] once its colours are read" words (rowpaint-file-name state) then)
             nil))
      (case (rowpaint-state-status state)
        (:none (message "rowpaint: ~a" (or (rowpaint-state-why state) "no colours can be kept here")) nil)
        (t (cond ((buffer-modified-p buffer)
                  (message "The buffer has changes not saved: its lines are not those of the file") nil)
                 ((eq (rowpaint-state-status state) :idle)
                  (rowpaint-sum buffer state)
                  (later "Summing"))
                 ((member (rowpaint-state-status state) '(:looking :summing :reading))
                  (later "Still summing"))
                 (t state)))))))

(defun rowpaint-when-ready (buffer function)
  "Call FUNCTION with BUFFER's ROWPAINT-STATE once its colours may be changed:
at once when they may; once the file is summed and its colours read, when
that is under way, while BUFFER is still the buffer at hand and its text as it
was, saved; never, said, when they cannot be (ROWPAINT-READY-STATE) or BUFFER
was changed meanwhile."
  (let* ((version (buffer-version buffer))
         (state (rowpaint-ready-state
                 buffer
                 (lambda (state)
                   (cond ((not (eq (current-buffer) buffer))
                          (message "rowpaint: nothing done to ~a, no longer the buffer at hand"
                                   (rowpaint-file-name state)))
                         ((or (buffer-modified-p buffer) (not (eql version (buffer-version buffer))))
                          (message "rowpaint: nothing done to ~a, changed while it was summed"
                                   (rowpaint-file-name state)))
                         (t (funcall function state)))))))
    (when state
      (funcall function state))))

(defmacro rowpaint-with-ready-state ((buffer state &optional lines) &body body)
  "Run BODY with BUFFER bound to the buffer at hand and STATE to its
ROWPAINT-STATE once its colours may be changed (ROWPAINT-WHEN-READY); with
LINES, a name or (NAME MOST), NAME bound to the lines the command acts on as
it is given (ROWPAINT-ACTED-LINES, no more than MOST, *ROWPAINT-MOST-LINES*
unless given, NIL for no bound), and only when there are some."
  (let ((most (if (consp lines) (second lines) '*rowpaint-most-lines*))
        (lines (if (consp lines) (first lines) lines)))
    (if lines
        ;; the lines asked for, told when the command is given
        `(let* ((,buffer (current-buffer))
                (,lines (rowpaint-acted-lines ,buffer :most ,most)))
           (when ,lines
             (rowpaint-when-ready ,buffer (lambda (,state) (declare (ignorable ,state)) ,@body))))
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

(defun rowpaint-acted-lines (buffer &key (most *rowpaint-most-lines*))
  "The lines (from 0) a command acts on in BUFFER, as ranges (FIRST . LAST):
those the selection touches, or the line point is on, that are shown; NIL,
said, when there are none, more than MOST (NIL for no bound) or they cannot
be told now. Point after the last line end of the text, or in an empty text,
is on no line."
  (multiple-value-bind (start end) (selected-lines buffer)
    (unless start
      (setf start (buffer-line-start buffer (buffer-point buffer))
            end (min (buffer-size buffer) (1+ start))))
    (let ((lines (if (< start (buffer-size buffer))
                     (rowpaint-shown-lines buffer start (max end (1+ start)) most)
                     ;; past the last line end: the empty line there is none of the file's
                     nil)))
      (case lines
        (:unknown (message "The lines of this file are still being counted: try again in a moment") nil)
        (:too-many (message "More than ~:d lines, each painted line kept in memory: nothing painted" most) nil)
        ((nil) (message "No line shown there: nothing done") nil)
        (t lines)))))

(defun rowpaint-keep (buffer state lines)
  "Have LINES, journal lines, a list or a function giving them made as they are
written (ROWPAINT-CHANGES-JOURNAL), added to the journal of the colours of
STATE, BUFFER's file, in the state directory, in the background
\(KEEP-STATE-JOURNAL-LINES), with a line telling which file it is of; said
when they could not be kept. From then on the journal is where the colours
are read from. When the colours came from the file of colours beside it, a
line painting each line they paint goes first in every write until one is
kept, so that the journal holds them too: those taken before the change, in
turn (ROWPAINT-STATE-BASE), else taken now; for a write begun before the one
that first carried them is known to be kept (it may have failed), taken from
the colours as they are then, so that no change is lost. They are taken as a
pair for each painted line and made into lines as they are written
\(ROWPAINT-TABLE-JOURNAL). Complexity: O(LINES), O(painted lines) for the
first change of colours from beside the file whose lines were not taken in
turn, and for each such later write."
  (let ((before (rowpaint-state-source state))
        (base (rowpaint-state-base state))
        (path (rowpaint-state-path state)) (size (rowpaint-state-size state)) (sum (rowpaint-state-sum state)))
    (setf (rowpaint-state-source state) :state (rowpaint-state-changed state) (get-universal-time))
    (when (eq before :beside)
      (setf (rowpaint-state-base state) nil))
    (rowpaint-note-index path size)
    (keep-state-journal-lines (rowpaint-journal-path sum) lines
                              :buffer buffer
                              :meta (lambda () (rowpaint-meta-line path size sum))
                              :base (and (eq before :beside)
                                         (let ((base (if (functionp base)
                                                         base
                                                         ;; none taken in turn, or the step that took them failed
                                                         (rowpaint-table-journal (rowpaint-state-table state)
                                                                                 (rowpaint-state-pairs state)))))
                                           (lambda ()
                                             (if (eq base :given)
                                                 ;; the write that carried them may have failed
                                                 (rowpaint-table-journal (rowpaint-state-table state)
                                                                         (rowpaint-state-pairs state))
                                                 (shiftf base :given)))))
                              :on-failure (lambda (words) (message "The colours were not kept: ~a" words)))))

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
kept (ROWPAINT-STATE-BASE, ROWPAINT-TABLE-JOURNAL): a step in turn
\(ROWPAINT-IN-TURN), in the background for more than *ROWPAINT-NOW-MOST*
painted lines, while nothing changes them. Complexity: O(painted lines) on the
editor's thread up to *ROWPAINT-NOW-MOST*, else O(1)."
  (let ((table (rowpaint-state-table state))
        (pairs (rowpaint-table-copy (or (rowpaint-state-pairs state) (make-hash-table)))))
    (flet ((made (lines)
             (when (eq (rowpaint-state-base state) :making)
               (setf (rowpaint-state-base state) lines))))
      (if (<= (hash-table-count table) *rowpaint-now-most*)
          (made (rowpaint-table-journal table pairs))
          (rowpaint-step-later buffer state "reading the colours beside the file"
                               (lambda () (rowpaint-table-journal table pairs))
                               #'made)))))

(defun rowpaint-step-later (buffer state words work then)
  "Run WORK, a function of none, in the background as a job of BUFFER, WORDS
saying what it does (WORK-LATER), as the step of STATE's colours now running
\(ROWPAINT-IN-TURN); then call THEN with what it gave on the editor's thread,
when STATE is still BUFFER's. The steps waiting go on after it, also when it
failed. Returns at once."
  (setf (rowpaint-state-busy state) t)
  (flet ((go-on () (setf (rowpaint-state-busy state) nil) (rowpaint-run-waiting state)))
    (work-later buffer words work
                (lambda (made)
                  (unwind-protect (when (eq (rowpaint-state buffer) state) (funcall then made))
                    (go-on)))
                :failed (lambda (why) (go-on) (message "rowpaint: ~a" why)))))

(defun rowpaint-lines-count (lines table)
  "How many lines LINES names (ROWPAINT-CHANGE-TABLE), TABLE's lines for :ALL.
Complexity: O(ranges)."
  (if (eq lines :all)
      (hash-table-count table)
      (loop for each in lines sum (if (consp each) (1+ (- (cdr each) (car each))) 1))))

(defun rowpaint-changed (buffer state made then)
  "Take in MADE, what ROWPAINT-CHANGE-TABLE gave for a change of the colours of
STATE, BUFFER's file: colours hidden in BUFFER (\\[rowpaint-toggle]) shown
again, and when lines changed, counted (ROWPAINT-STATE-COUNTS), kept in the
background (ROWPAINT-KEEP) and the manager drawn again; then THEN, when given,
called with how many changed and the pairs they are painted in.
Complexity: O(pairs) and the lines to keep handed over."
  (setf (buffer-local buffer 'rowpaint-hidden) nil)
  (destructuring-bind (lines count deltas pairs) made
    (when lines
      (maphash (lambda (colours by) (rowpaint-count-colours state colours by)) deltas)
      (rowpaint-keep buffer state lines)
      (rowpaint-colours-changed))
    (when then
      (funcall then count pairs))))

(define-command rowpaint-toggle (:cursors :once)
  "Hide the colours of this buffer's lines, or show them again. They stay kept
as they are; painting or clearing lines shows them again. For this buffer
alone, until it is killed."
  (let* ((buffer (current-buffer))
         (hidden (setf (buffer-local buffer 'rowpaint-hidden) (not (buffer-local buffer 'rowpaint-hidden)))))
    (message "The colours of ~a are ~:[shown~;hidden~]" (buffer-name buffer) hidden)))

(defun rowpaint-change (buffer state lines colours &key then painted-only)
  "Give LINES of STATE, BUFFER's file, the colours COLOURS gives for each, in
turn after the changes asked before (ROWPAINT-IN-TURN, ROWPAINT-CHANGE-NOW for
LINES, COLOURS, THEN and PAINTED-ONLY). Colours hidden in BUFFER
\(\\[rowpaint-toggle]) are shown again once the change is made. Complexity:
O(1) when work waits, else that of ROWPAINT-CHANGE-NOW."
  (rowpaint-in-turn state (lambda () (rowpaint-change-now buffer state lines colours then painted-only)) buffer))

(defun rowpaint-change-now (buffer state lines colours then painted-only)
  "Give LINES of STATE, BUFFER's file, the colours COLOURS gives for each
\(ROWPAINT-CHANGE-TABLE for LINES, COLOURS and PAINTED-ONLY, true when only
painted lines change), as a step in turn (ROWPAINT-IN-TURN): shown, counted
and kept (ROWPAINT-CHANGED), then THEN, when given, called with how many lines
changed and the pairs they are painted in. Up to *ROWPAINT-NOW-MOST* lines are
changed at once; more in the background as a job, on a copy of the colours,
which then stands for them. Complexity: O(LINES, or the painted lines when
fewer and PAINTED-ONLY) on the editor's thread up to *ROWPAINT-NOW-MOST*, else
O(ranges)."
  (labels ((change-step ()
             (let ((table (rowpaint-state-table state)))
               (if (<= (let ((count (rowpaint-lines-count lines table)))
                         (if painted-only (min count (hash-table-count table)) count))
                       *rowpaint-now-most*)
                   (rowpaint-changed buffer state
                                     (multiple-value-list (rowpaint-change-table table lines colours painted-only))
                                     then)
                   (rowpaint-step-later
                    buffer state "painting lines"
                    (lambda ()
                      (let ((copy (rowpaint-table-copy table t)))
                        (cons copy (multiple-value-list
                                    (rowpaint-change-table copy lines colours painted-only)))))
                    (lambda (made)
                      (if (eq (rowpaint-state-table state) table)
                          (progn (setf (rowpaint-state-table state) (car made))
                                 (rowpaint-changed buffer state (cdr made) then))
                          ;; the colours were replaced meanwhile: the change made on them next, before any
                          ;; asked after it
                          (push #'change-step (rowpaint-state-waiting state)))))))))
    (change-step)))

(defun rowpaint-give-pair (buffer state digit fg bg)
  "Give the file of STATE, BUFFER's, a pair of its own for DIGIT, FG on BG (each
#rrggbb or NIL to leave it), or with both NIL take its own pair away so that
*ROWPAINT-PRESETS*' stands again: kept in its journal in the state directory
alone (ROWPAINT-KEEP), and the manager drawn again. Called in a step in turn
\(ROWPAINT-IN-TURN, with the buffer), so that no other change of the colours
runs meanwhile. True when it changed."
  (let* ((pairs (or (rowpaint-state-pairs state) (setf (rowpaint-state-pairs state) (make-hash-table))))
         (had (gethash digit pairs))
         (now (and (or fg bg) (cons fg bg))))
    (unless (equal had now)
      (if now (setf (gethash digit pairs) now) (remhash digit pairs))
      (rowpaint-keep buffer state (list (rowpaint-pair-line digit fg bg)))
      (rowpaint-colours-changed)
      t)))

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
  (let ((text (string-trim " " (read-string (format nil "~a (#RRGGBB, empty leaves it): " what)
                                            :changed (lambda (typed)
                                                       (let ((words (rowpaint-colour-words typed)))
                                                         (when words (message "~a" words))))))))
    (cond ((zerop (length text)) nil)
          ((rowpaint-colour text))
          (t (refuse "~a is not a colour: write #RRGGBB" text)))))

(defun rowpaint-contrast-words (pairs)
  "Words saying that a pair of PAIRS, each (FG . BG), the colours lines are
painted in, NIL standing for the window's own (the :default face's), stands
less than *ROWPAINT-LEAST-CONTRAST* apart in contrast (CONTRAST-RATIO); NIL
when none does or it cannot be told."
  (loop for (fg . bg) in pairs
        for text = (or fg (face-attribute :default :fg))
        for ground = (or bg (face-attribute :default :bg))
        for ratio = (and text ground (contrast-ratio text ground))
        when (and ratio (< ratio *rowpaint-least-contrast*))
          return (format nil "~a on ~a stand ~,1f:1 apart, under ~d:1: painted as asked"
                         (if (stringp text) text "the window's text")
                         (if (stringp ground) ground "the window's ground")
                         ratio *rowpaint-least-contrast*)))

(defun rowpaint-paint-lines (buffer state lines fg bg words)
  "Paint LINES (ROWPAINT-CHANGE) of STATE, BUFFER's file, with the text colour
FG and the ground BG, each #rrggbb or NIL to leave the line's own; then say
what WORDS, a function of how many lines changed, gives, or that a pair stands
less than 3:1 apart (ROWPAINT-CONTRAST-WORDS)."
  (rowpaint-change buffer state lines (lambda (had) (cons (or fg (car had)) (or bg (cdr had))))
                   :then (lambda (count pairs)
                           (message "~a" (or (rowpaint-contrast-words pairs) (funcall words count))))))

(define-command rowpaint-paint (:cursors :once)
  "Paint the lines the selection touches, or the line point is on, with a text
colour and a ground of your own, each asked for as #RRGGBB, either left empty
to leave that colour as it was. Only the lines shown are painted: those search
filters or folds hide are left as they are. A pair that stands less than 3:1
apart in contrast is painted all the same, and said. The colours are kept for
you alone in Tuatara's state directory, by the file's SHA-256 sum, never
beside the file: a copy of the file anywhere shows them, a changed file none."
  (rowpaint-with-ready-state (buffer state lines)
    (let* ((fg (rowpaint-read-colour "Text colour"))
           (bg (rowpaint-read-colour "Ground colour")))
      (if (and (null fg) (null bg))
          (message "No colour given: nothing painted")
          (rowpaint-paint-lines buffer state lines fg bg
                                (lambda (count) (format nil "~:d line~:p painted" count)))))))

(define-command rowpaint-paint-preset (:cursors :once)
  "Paint the lines the selection touches, or the line point is on, with the
pair of colours of the digit that ran it: C-c P 1 to C-c P 9, or a count
before M-x. The pair is the file's own for that digit when it has one
\(\\[rowpaint-manager]), else *ROWPAINT-PRESETS*'. A colour the pair leaves
out stays as the line has it. Only the lines shown are painted, as
\\[rowpaint-paint] paints them. A digit with no pair, or a setting that is not
right, is said, and nothing painted."
  (let ((digit (rowpaint-command-digit)))
    (if (null digit)
        (message "Which pair? C-c P 1 to C-c P 9, or a count from 1 to 9 before M-x")
        (rowpaint-with-ready-state (buffer state lines)
          (multiple-value-bind (pair from fault) (rowpaint-pair state digit)
            (cond (fault (message "~a" fault))
                  ((null pair)
                   (message "No pair for ~d: \\[rowpaint-manager] gives one, as *rowpaint-presets* does" digit))
                  (t (let ((whose (if (eq from :file) "this file's" "the setting's")))
                       (rowpaint-paint-lines buffer state lines (car pair) (cdr pair)
                                             (lambda (count)
                                               (format nil "~:d line~:p painted with pair ~d (~a)"
                                                       count digit whose)))))))))))

(define-command rowpaint-clear (:cursors :once)
  "Take away the colours of the lines the selection touches, or of the line
point is on: only of the lines shown, those search filters or folds hide left
as they are."
  (rowpaint-with-ready-state (buffer state (lines nil))
    (rowpaint-change buffer state lines (constantly nil)
                     :then (lambda (count pairs)
                             (declare (ignore pairs))
                             (message "~:d line~:p cleared" count))
                     :painted-only t)))

(define-command rowpaint-clear-all (:cursors :once)
  "Take away the colours of every line of this file, after asking. While
changes asked before are still being made, the question names no count: every
line painted once they are made is cleared, and the echo area says how many."
  (rowpaint-with-ready-state (buffer state)
    (let ((count (hash-table-count (rowpaint-state-table state)))
          (pending (or (rowpaint-state-busy state) (rowpaint-state-waiting state))))
      (cond ((and (zerop count) (not pending)) (message "No line of ~a is painted" (rowpaint-file-name state)))
            ((y-or-n-p* (if pending
                            "Clear the colours of every painted line?"
                            (format nil "Clear the colours of ~:d line~:p?" count))
                        :details (format nil "Of ~a~:[~;, once the changes asked before are made~]."
                                         (rowpaint-file-name state) pending))
             (rowpaint-change buffer state :all (constantly nil)
                              :then (lambda (count pairs)
                                      (declare (ignore pairs))
                                      (message "~:d line~:p cleared" count))))))))

;;; The list of painted lines

(define-major-mode rowpaint-list-mode special-mode
  "The painted lines of a file (\\[rowpaint-list]): each line's number, its
colours and its text. \\<rowpaint-list-mode>\\[list-visit] goes to the line."
  :lighter "Painted" :interactive nil)

(defmethod list-entry-noun ((mode rowpaint-list-mode))
  "A painted line of a file."
  "painted line")

(defun rowpaint-list-render (list buffer state lines total)
  "Fill LIST with LINES, the first painted lines of STATE, BUFFER's file, in
order, of TOTAL painted in all. Complexity: O(LINES log n)."
  (let ((table (rowpaint-state-table state))
        (rope-size (buffer-size buffer)))
    (render-table-list
     list '(("Line" :width 10 :right t) ("Text" :width 7) ("Ground" :width 7) ("What it says"))
     (loop for line in lines collect (list buffer line))
     (lambda (entry mark section)
       (declare (ignore mark section))
       (let* ((line (second entry))
              (colours (gethash line table))
              (start (buffer-known-line-position buffer line))
              (text (if (and start (< start rope-size))
                        (shorten-string (one-line (buffer-line-text buffer start)) 100)
                        "")))
         (list (princ-to-string (user-count-number line :line)) (or (car colours) "-") (or (cdr colours) "-")
               text)))
     :before (list (cons (format nil "Painted lines of ~a: ~:d~:[~*~;, the first ~:d shown~], ~a~
                                      ~[~:;, ~:*~:d pair~:p under 3:1 made readable~]~%"
                                 (rowpaint-file-name state) total (< (length lines) total) (length lines)
                                 (rowpaint-source-words state) (rowpaint-state-readable state))
                         :heading)))))

(defun rowpaint-source-words (state)
  "Where the colours of STATE's file come from, in words."
  (case (rowpaint-state-source state)
    (:beside (format nil "from ~a beside the file, read only" (native-file-name (rowpaint-beside-path
                                                                                (rowpaint-state-path state)))))
    (:state "kept in the state directory")
    (t "none kept yet")))

(define-command rowpaint-list (:cursors :once)
  "List the painted lines of this file, with their colours and their text, the
first *ROWPAINT-LIST-MOST* of them when there are more;
\\<rowpaint-list-mode>\\[list-visit] on one goes to it. Those of a file of
many painted lines are found in the background, and the list shown once they
are."
  (rowpaint-with-ready-state (buffer state)
    (if (zerop (hash-table-count (rowpaint-state-table state)))
        (message "No line of ~a is painted" (rowpaint-file-name state))
        (flet ((show (found)
                 (let ((list (buffer-in-mode (format nil "*Painted lines of ~a*" (rowpaint-file-name state))
                                             'rowpaint-list-mode)))
                   (rowpaint-list-render list buffer state (car found) (cdr found))
                   (pop-to-buffer list))))
          (rowpaint-in-turn
           state
           (lambda ()
             (let ((table (rowpaint-state-table state)))
               (flet ((find-lines ()
                        (multiple-value-bind (lines total) (rowpaint-first-painted table *rowpaint-list-most*)
                          (cons lines total))))
                 (if (<= (hash-table-count table) *rowpaint-now-most*)
                     (show (find-lines))
                     (rowpaint-step-later buffer state "finding the painted lines" #'find-lines #'show))))))))))

(defmethod visit-entry ((mode rowpaint-list-mode) list entry other)
  "Go to the painted line on the list's line, in its buffer."
  (declare (ignore list))
  (destructuring-bind (buffer line) entry
    (if (not (live-buffer-p buffer))
        (message "The buffer of that file has been killed")
        (let ((start (buffer-known-line-position buffer line)))
          (cond ((null start)
                 (message "Line ~:d is not there, or its place is not known yet" (user-count-number line :line)))
                (t (if other (display-buffer buffer) (pop-to-buffer buffer))
                   (setf (buffer-point buffer) start)))))))

;;; Copying out and reading back

(define-command rowpaint-export (:cursors :once)
  "Write the colours of this file's lines into a file of their own, asked for
in the minibuffer (beside the file at first, as *COPY-OUT-DIRECTORY* says): a
plain text file holding the file's SHA-256 sum, a line for each of its own
pairs of colours (\\[rowpaint-manager]) and a line for each painted line,
read back by \\[rowpaint-import]; put beside the file as NAME.rowpaint, it is
read as the file's colours when none are kept. A name taken gets (2) and so
on, nothing is written over but that file beside the file, after asking, and
nothing is written in a directory set as evidence (*EVIDENCE-DIRECTORIES*) (COPY-OUT-LATER). It is written in the
background. In the rowpaint manager, the colours of the file the current line
is in are written, as \\<rowpaint-manager-mode>\\[rowpaint-manager-export] writes them."
  (if (typep (buffer-major-mode (current-buffer)) 'rowpaint-manager-mode)
      (rowpaint-manager-export)
      (rowpaint-with-ready-state (buffer state)
        (if (and (zerop (hash-table-count (rowpaint-state-table state)))
                 (zerop (hash-table-count (or (rowpaint-state-pairs state) (make-hash-table)))))
            (message "No line of ~a is painted: nothing written" (rowpaint-file-name state))
            (copy-out-directory-later
             (rowpaint-state-path state)
             (lambda (directory)
               (let ((path (read-native-path "Write the colours into: "
                                             :kind :any :writing t
                                             :initial (path-join directory (format nil "~a.rowpaint"
                                                                                   (rowpaint-file-name state)))
                                             :details (format nil "The colours of ~a." (rowpaint-file-name state)))))
                 (if (null path)
                     (message "No file named: nothing written")
                     (rowpaint-export-later buffer state path))))
             :buffer buffer)))))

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
it. Complexity: O(painted lines) on the calling thread for the copy."
  (let ((table (rowpaint-table-copy (rowpaint-state-table state)))
        (pairs (rowpaint-table-copy (or (rowpaint-state-pairs state) (make-hash-table))))
        (sum (rowpaint-state-sum state)) (name (rowpaint-file-name state)))
    (rowpaint-copy-out buffer path (rowpaint-state-path state)
                       (lambda () (rowpaint-file-text table sum name pairs)))))

(defun rowpaint-import-file (path state shown shown-pairs)
  "Read the file of colours at PATH (ROWPAINT-READ-FILE) and paint what it
paints on a copy of SHOWN and SHOWN-PAIRS, the colours and pairs of STATE's
file as they are shown, when it is for that very file: the colours of the
lines it does not name left as they are, and its own pairs of colours too,
taken as they are shown first. From a file of pairs alone, those pairs are
given to the file as its own, its lines painted in a pair's colours before
painted in the new ones (ROWPAINT-GIVE-PAIRS). Pairs under 3:1 are made
readable and many colours rounded (ROWPAINT-MAKE-READABLE). Five values:
words saying what was done; the colours and the pairs after, or NIL when
nothing changed; how many pairs were made readable; and the journal's lines
for what changed, a list or a function giving them (ROWPAINT-JOURNAL-JOIN).
Reads a file, so it is called in the background, while nothing changes
SHOWN. Complexity: O(SHOWN + the file)."
  (multiple-value-bind (sum table bad pairs) (rowpaint-read-file path)
    (cond ((null sum) (values table nil nil 0 nil))
          ((eq sum :pairs)
           (let ((readable (rowpaint-make-readable table pairs))
                 (now (rowpaint-table-copy shown t))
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
          (t (multiple-value-bind (readable rounded) (rowpaint-make-readable table pairs)
               (let* ((own (loop for digit from 1 to 9
                                 for pair = (gethash digit pairs)
                                 when (and pair (not (equal pair (gethash digit shown-pairs))))
                                   collect (rowpaint-pair-line digit (car pair) (cdr pair))))
                      (changes (let ((changes (make-array 16 :adjustable t :fill-pointer 0)))
                                 (maphash (lambda (line colours)
                                            (unless (equal colours (gethash line shown))
                                              (vector-push-extend (cons line colours) changes
                                                                  (max 16 (length changes)))))
                                          table)
                                 changes))
                      (count (+ (length own) (length changes)))
                      (lines (rowpaint-journal-join own (and (plusp (length changes))
                                                             (rowpaint-changes-journal changes))))
                      (tail (format nil "~:[~;, its colours rounded to 4,096~]~
                                         ~[~:;, ~:*~:d pair~:p under 3:1 made readable~]~
                                         ~[~:;, ~:*~:d line~:p passed over~]" rounded readable bad)))
                 (if (null lines)
                     (values (format nil "~a paints nothing new~a" (native-file-name path) tail) nil nil 0 nil)
                     (let ((now (rowpaint-table-copy shown t))
                           (now-pairs (rowpaint-table-copy shown-pairs t)))
                       (maphash (lambda (line colours) (setf (gethash line now) colours)) table)
                       (maphash (lambda (digit pair) (setf (gethash digit now-pairs) pair)) pairs)
                       (values (format nil "~:d change~:p read from ~a~a" count (native-file-name path) tail)
                               now now-pairs readable lines)))))))))

(defun rowpaint-import-later (buffer state path)
  "Read the file of colours at PATH into the colours of STATE's file, BUFFER's,
in the background (ROWPAINT-IMPORT-FILE), in turn after the changes asked
before (ROWPAINT-IN-TURN): shown, counted, and kept in its journal after
those changes (ROWPAINT-KEEP); what was done said, and the manager drawn
again. Complexity: O(1) on the calling thread, and O(lines changed) to hand
them over once read."
  (rowpaint-in-turn
   state
   (lambda ()
     ;; nothing changes the colours shown while the job runs: changes asked meanwhile wait their turn
     (let ((shown (rowpaint-state-table state))
           (shown-pairs (rowpaint-table-copy (or (rowpaint-state-pairs state) (make-hash-table)))))
       (rowpaint-step-later
        buffer state "reading colours"
        (lambda ()
          (multiple-value-bind (words table pairs readable lines) (rowpaint-import-file path state shown shown-pairs)
            (list words table pairs readable lines (and table (rowpaint-colour-counts table)))))
        (lambda (read)
          (destructuring-bind (words table pairs readable lines counts) read
            (when table
              (setf (rowpaint-state-table state) table (rowpaint-state-pairs state) pairs
                    (rowpaint-state-counts state) counts
                    (rowpaint-state-readable state) (+ (rowpaint-state-readable state) readable))
              (rowpaint-keep buffer state lines)
              (rowpaint-colours-changed))
            (message "~a" words))))))
   buffer))

(define-command rowpaint-import (:cursors :once)
  "Read a file of colours, written by \\[rowpaint-export] or put beside the
file as NAME.rowpaint (offered first when there is one), and paint this
file's lines as it says, when it holds the colours of this very file: those
it does not name stay as they are. A file of pairs alone, written from the
manager's marked pairs, gives this file those pairs as its own, the lines
painted in a pair before painted in its new colours. Its text is read as data alone; a line
that makes no sense is passed over and counted, and a pair of colours under
3:1 is drawn readable: its ground kept, its text in the window's text or
ground colour. It is read in the background."
  (rowpaint-with-ready-state (buffer state)
    (flet ((ask (initial)
             (let ((path (read-native-path "Read colours from: " :kind :file :initial initial)))
               (if (null path)
                   (message "No file named: nothing read")
                   (rowpaint-import-later buffer state path)))))
      (if (rowpaint-state-beside state)
          (ask (rowpaint-beside-path (rowpaint-state-path state)))
          (copy-out-directory-later (rowpaint-state-path state) #'ask :buffer buffer)))))
