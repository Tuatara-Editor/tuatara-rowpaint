;;;; paint.lisp --- The colours of a buffer's lines: found by the file's sum in the background, painted each frame.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The first time a window shows a buffer whose text is a file's own octets,
;;;; rowpaint looks, in the background, whether the file can have colours: a
;;;; journal of colours naming this path and size, a sum of it made already this
;;;; session, or a file of colours beside it, when the file is no larger than
;;;; *rowpaint-beside-sum-most*. Only then is it summed without asking (the mode
;;;; line's P sign lit meanwhile), and its colours read, in the background too;
;;;; any other file is summed on the first rowpaint command. Until then no
;;;; colours are shown. Each frame then looks up each line in sight once in the
;;;; runs of lines painted alike (ROWPAINT-COLOURS-AT), and paints a painted
;;;; line with one face for its text colour and one for its ground
;;;; (COLOUR-FACE), carried to the window's edge; painted text over that, its
;;;; ground to the end of the text alone. The colours follow the edits of the
;;;; buffer (FOLLOW-EDITS), held in memory while it has changes not saved; once
;;;; it is saved they are kept under the sum of the file as it is then, in the
;;;; background. Undoing back to the text saved shows the colours kept for it,
;;;; or, when lines were painted or cleared since, the colours as they followed
;;;; the undoing, kept then. Nothing here touches the file system on the
;;;; editor's thread.

(in-package #:rowpaint)

(define-record (rowpaint-state (:constructor make-rowpaint-state (path)) (:copier nil))
  "What rowpaint knows of the colours of a buffer's file."
  (path nil :documentation "The file's native name as the buffer visits it, or NIL for no file.")
  (version nil :documentation "The buffer's text version when the file was looked at: another, the buffer saved
since, has the file looked at again.")
  (status :looking :documentation "Where ROWPAINT-STATE has got: :LOOKING whether to sum the file, :IDLE till a
command asks, :SUMMING, :READING, :READY, or :NONE when it can have no colours (WHY says why).")
  (why nil :documentation "Why the file can have no colours, in words, while the status is :NONE; or, while its
SUM is NIL after a save, why the file saved could not be summed, NIL while it is being summed.")
  (size 0 :documentation "The file's size in octets when it was looked at.")
  (stamp nil :documentation "The file's stamp (PATH-STAMP) when it was looked at, or NIL.")
  (beside nil :documentation "True when a regular file of colours lay beside the file when it was looked at.")
  (sum nil :documentation "The SHA-256 sum of the file, once it is known.")
  (colours nil :documentation "The colours of the buffer's lines (ROWPAINT-COLOURS), runs of lines painted alike,
once read, following its edits; readable from other threads.")
  (saved nil :documentation "The colours of the file as it was read or last saved (ROWPAINT-COLOURS), shown again
once the buffer holds no change not saved, or NIL before they are read.")
  (edits '() :documentation "The changes of the buffer's text made before its colours were read, newest first,
each as FOLLOW-EDITS tells one, followed once they are; :LOST when one could not be followed line by line or
there were too many to keep, :UNREAD when the buffer was changed while its file was left to a command or had
changes not saved when it was looked at; then the colours read can be shown only for the text saved.")
  (edit-count 0 :documentation "How many edits the changes kept in ROWPAINT-STATE-EDITS hold.")
  (laying nil :documentation "The colours shown (ROWPAINT-COLOURS-ROOTS) when laying what changed over the
colours kept last began in the background (ROWPAINT-AT-TEXT-SAVED): not begun again for the same, so that work
that failed is tried again only once they change; NIL again when its result was not taken.")
  (meanwhile :off :documentation "While a change of the colours is made in the background on a copy of them
\(ROWPAINT-CHANGE-NOW): how many edits of the buffer were made since it began and the changes holding them,
newest first, as (COUNT . CHANGES), for the copy to follow; :LOST past *ROWPAINT-EDITS-MOST* edits or the whole
text swapped; :OFF while none is.")
  (unsaved nil :documentation "True when the colours shown may differ from those kept for the file, the buffer
edited while something was painted or colours changed while it had changes not saved: kept once it is saved.")
  (painted nil :documentation "Once the colours or pairs were changed by a command since those kept for the file
\(ROWPAINT-STATE-SAVED) were taken, the lines and text changed (ROWPAINT-COLOURS, in any pair), following the
edits as the colours shown do: undoing back to the text saved then shows the colours kept with those lines and
text as they are shown laid over them. NIL before.")
  (source nil :documentation "Where the colours came from: :STATE, :BESIDE, or NIL for none kept yet.")
  (bad 0 :documentation "How many lines of the file the colours came from made no sense.")
  (readable 0 :documentation "How many pairs of colours from the file beside it, or read in, stood under 3:1 and
are drawn in the window's text or ground colour instead.")
  (pairs (make-hash-table :synchronized t)
   :documentation "The file's own pairs of colours, a table from each digit to (FG . BG), empty till read, which
other threads may read while it is changed: they stand in for *ROWPAINT-PRESETS* digit by digit.")
  (changed nil :documentation "When the file's colours or pairs were last changed this session, a universal time,
or NIL.")
  (note nil :documentation "Words about the file of colours beside the file, when it was passed over.")
  (theme nil :documentation "The window's text colour and ground, (FG . BG), the colours from beside the file were
made readable against (ROWPAINT-MAKE-READABLE), or NIL; :STALE once a theme was put in force while
work on them ran (ROWPAINT-THEME-PUT-IN-FORCE).")
  (base nil :documentation "While the colours still come from the file beside it: a function giving the journal's
lines that carry them into the journal with the first change kept (ROWPAINT-KEEP, ROWPAINT-COLOURS-JOURNAL), once
taken, :MAKING while they are taken in turn, or NIL before.")
  (waiting '() :documentation "Work on the file's colours waiting its turn (ROWPAINT-IN-TURN), the first asked
first.")
  (busy nil :documentation "True while a piece of work on the file's colours runs in the background.")
  (on-ready '() :documentation "Commands waiting for the file to be summed and its colours read, each a function of
the state, the first asked first (ROWPAINT-WHEN-READY)."))

(defun rowpaint-state (buffer)
  "What rowpaint knows of BUFFER's file (ROWPAINT-STATE), or NIL before it is
first looked at."
  (buffer-local buffer 'rowpaint))

(defun rowpaint-whole-journal (colours pairs)
  "The journal's lines that take every colour away and then paint COLOURS, a
file's colours, and give PAIRS, its own pairs by digit, as they are now: a
function giving them as they are written (ROWPAINT-COLOURS-JOURNAL), which
may be called on another thread. Complexity: O(PAIRS) now, O(runs) when
called."
  (let ((colours (rowpaint-runs-snapshot colours)) (pairs (rowpaint-table-copy pairs)))
    (lambda (give)
      (funcall give (rowpaint-clear-all-line))
      (let ((lines (rowpaint-colours-journal colours pairs)))
        (if (functionp lines) (funcall lines give) (mapc give lines))))))

(defun rowpaint-write-journal (buffer path size sum lines &key base)
  "Add LINES, journal lines or a function giving them as they are written, to
the journal of colours of the file at PATH, SIZE octets with the sum SUM, in
the background as a job of BUFFER (KEEP-STATE-JOURNAL-LINES), each write
followed by an @ line telling which file it is of (ROWPAINT-META-LINE), and
BASE, when given, put before the lines until a write carrying them is kept;
said when they could not be kept. Complexity: O(LINES) handed over."
  (keep-state-journal-lines (rowpaint-journal-path sum) lines
                            :buffer buffer
                            :meta (lambda () (rowpaint-meta-line path size sum))
                            :base base
                            :on-failure (lambda (words) (message "The colours were not kept: ~a" words))))

(defun rowpaint-at-text-saved (buffer state)
  "Once BUFFER, the buffer of STATE's file, holds no change not saved while
the colours shown may differ from those kept for the file
\(ROWPAINT-STATE-UNSAVED), as after undoing back to the text saved: show the
colours kept for it; when colours were changed since they were kept
\(ROWPAINT-STATE-PAINTED), with the lines and text changed taken as they are
shown, which followed each edit (ROWPAINT-TAKE-MARKED), and kept as the
file's (ROWPAINT-KEEP) once its sum is known: at once while those and the
colours shown are no more than *ROWPAINT-NOW-MOST* runs, else in turn in the
background (ROWPAINT-IN-TURN), taken once it is done if nothing changed
meanwhile. Nothing is done while a change of the colours is made in the
background: it is looked at again once that has ended. The manager is drawn
again after the frame (ROWPAINT-COLOURS-CHANGED-LATER). A change undone may be
told before the buffer knows it is as saved. Complexity: O(1), or up to
O(*ROWPAINT-NOW-MOST*) once colours were changed."
  (when (and (rowpaint-state-p state) (rowpaint-state-unsaved state) (rowpaint-state-saved state)
             (not (buffer-modified-p buffer))
             ;; a change made in the background now is still to be shown
             (not (consp (rowpaint-state-meanwhile state))))
    (cond ((not (rowpaint-state-painted state))
           (setf (rowpaint-state-colours state) (rowpaint-runs-snapshot (rowpaint-state-saved state))
                 (rowpaint-state-unsaved state) nil))
          ;; while the file saved is being summed, the colours are taken as they stand once it is
          ;; one at a time, after any work on the colours under way
          ((and (rowpaint-state-sum state) (not (rowpaint-state-busy state)) (null (rowpaint-state-waiting state))
                (not (eq (rowpaint-state-laying state) (rowpaint-colours-roots (rowpaint-state-colours state)))))
           (let* ((saved (rowpaint-runs-snapshot (rowpaint-state-saved state)))
                  (marks (rowpaint-runs-snapshot (rowpaint-state-painted state)))
                  (shown (rowpaint-runs-snapshot (rowpaint-state-colours state)))
                  (roots (rowpaint-colours-roots shown)))
             (labels ((laid ()
                        ;; the colours kept with what changed since laid over them
                        (rowpaint-take-marked saved marks shown)
                        saved)
                      (take (colours)
                        (setf (rowpaint-state-colours state) colours)
                        (rowpaint-keep buffer state (rowpaint-whole-journal colours (rowpaint-state-pairs state))
                                       :whole t)
                        (setf (rowpaint-state-unsaved state) nil (rowpaint-state-painted state) nil)
                        (rowpaint-colours-changed-later)))
               (if (<= (+ (rowpaint-runs-total marks) (rowpaint-runs-total shown)) *rowpaint-now-most*)
                   (take (laid))
                   (progn
                     (setf (rowpaint-state-laying state) roots)
                     (rowpaint-in-turn
                      state
                      (lambda ()
                        (rowpaint-step-later buffer state "laying the colours over those kept" #'laid
                                             (lambda (colours)
                                               ;; not taken when the text or the colours changed meanwhile:
                                               ;; then begun again at the text saved
                                               (if (and (not (buffer-modified-p buffer))
                                                        (rowpaint-state-painted state)
                                                        (eq (rowpaint-colours-roots (rowpaint-state-colours state))
                                                            roots))
                                                   (take colours)
                                                   (setf (rowpaint-state-laying state) nil))))))))))))))

(defun rowpaint-current-state (buffer)
  "What rowpaint knows of BUFFER's file now (ROWPAINT-STATE): looked at afresh
\(ROWPAINT-LOOK-AT) the first time and when the buffer visits another file
than the one looked at; looked at again when its text has changed and holds
no change not saved (ROWPAINT-LOOK-AGAIN), as after it was saved; and its
colours from the file beside it read again once work under way when a theme
was put in force has ended (ROWPAINT-THEME-PUT-IN-FORCE); and the colours
kept for the file shown again once the buffer is back to its text saved
\(ROWPAINT-AT-TEXT-SAVED). Starts work in the background alone, so it is
called while a window is drawn. Complexity: O(1)."
  (let ((state (rowpaint-state buffer))
        (file (buffer-file buffer)))
    (rowpaint-at-text-saved buffer state)
    (cond ((or (null state)
               (not (equal (rowpaint-state-path state) (and file (native file)))))
           (rowpaint-look-at buffer))
          ;; a buffer of no file has no colours, whatever its text
          ((and (rowpaint-state-path state)
                (not (eq (buffer-version buffer) (rowpaint-state-version state)))
                (not (buffer-modified-p buffer))
                (member (rowpaint-state-status state) '(:idle :ready :none)))
           (rowpaint-look-again buffer state))
          ((and (eq (rowpaint-state-theme state) :stale) (null (rowpaint-state-busy state))
                (null (rowpaint-state-waiting state)) (not (buffer-modified-p buffer)))
           (rowpaint-again buffer))
          (t state))))

(defun rowpaint-theme-changed-p (state)
  "True when STATE's colours came from the file beside it, are ready and were
made readable against another text colour or ground than the theme's now
\(ROWPAINT-STATE-THEME). Two lookups of a face. Complexity: O(1)."
  (let ((theme (rowpaint-state-theme state)))
    (and (consp theme) (eq (rowpaint-state-source state) :beside) (eq (rowpaint-state-status state) :ready)
         (not (equal theme (rowpaint-theme-colours))))))

(defun rowpaint-theme-put-in-force ()
  "Look again at the colours from the file beside a file, in every buffer,
that were made readable against other colours than those of the theme put in
force now: at once when no work on them is under way or waiting, else once it
has ended (ROWPAINT-STATE-THEME is :STALE until then). Runs once for each
theme put in force (ADD-THEME-FUNCTION). Complexity: O(buffers)."
  (dolist (buffer (buffer-list))
    (let ((state (rowpaint-state buffer)))
      (when (and state (rowpaint-theme-changed-p state) (not (buffer-modified-p buffer)))
        (if (or (rowpaint-state-busy state) (rowpaint-state-waiting state))
            (setf (rowpaint-state-theme state) :stale)
            (rowpaint-again buffer))))))

(defvar *rowpaint-index* (make-hash-table :test 'equal :synchronized t)
  "What the journals of colours tell of the files they are for, read once a
session in the background (ROWPAINT-INDEX), and the files whose colours this
session began to keep: a table from each (PATH . SIZE) to true, so that a file
is summed without asking only when it may have colours kept.")

(defvar *rowpaint-index-read* nil
  "True once the journals of colours have been read into *ROWPAINT-INDEX*.")

(defparameter *rowpaint-journal-tail* 4096
  "How many octets at the end of a journal of colours are read for the @ line
telling which file it is of (ROWPAINT-JOURNAL-META).")

(defun rowpaint-journal-meta (path)
  "The fields of the latest @ line of kind file of the journal of colours at
PATH (ROWPAINT-META-LINE, STATE-JOURNAL-META), or NIL when it has none or is
not there: looked for in its last *ROWPAINT-JOURNAL-TAIL* octets, where each
write puts one, and in the whole journal only when none is there. Reads the
journal, so it is called in the background. Complexity: O(1), or O(the
journal) for one whose last write put no @ line."
  (let ((tail (ignore-errors
               (call-with-file
                path (lambda (fd name size)
                       (declare (ignore name))
                       (let* ((count (min size *rowpaint-journal-tail*))
                              (octets (make-array count :element-type '(unsigned-byte 8)))
                              (read (read-fd-at fd octets (- size count) :path path))
                              (lines (uiop:split-string (octets-string octets :end read)
                                                        :separator (string #\Newline))))
                         ;; the first line read is cut short unless the journal was read from its start
                         (remove "" (if (< count size) (rest lines) lines) :test #'string=)))
                :follow nil))))
    (or (state-journal-meta tail "file" 5)
        (let ((meta nil))
          (map-state-journal-lines (lambda (line) (setf meta (or (rowpaint-file-meta line) meta))) path)
          meta))))

(defun rowpaint-index ()
  "The table *ROWPAINT-INDEX* holds, the journals read into it the first time
\(ROWPAINT-KEPT-JOURNALS, ROWPAINT-JOURNAL-META), one for each file. Reads the
state directory, so it is called in the background. Complexity: O(journals)
the first time, else O(1)."
  (unless *rowpaint-index-read*
    (loop for (nil . path) in (rowpaint-kept-journals)
          do (let ((meta (rowpaint-journal-meta path)))
               (when meta
                 (setf (gethash (cons (second meta) (whole-number (third meta) :digits-only t)) *rowpaint-index*) t))))
    (setf *rowpaint-index-read* t))
  *rowpaint-index*)

(defun rowpaint-note-index (path size)
  "Note in *ROWPAINT-INDEX* that the file at PATH of SIZE octets has colours
kept."
  (setf (gethash (cons path size) *rowpaint-index*) t))

(defun rowpaint-none (state words &key say)
  "Mark STATE as a file that can have no colours, WORDS saying why: said when
SAY is true or commands were waiting for its colours (ROWPAINT-STATE-ON-READY),
which are dropped."
  (when (or say (rowpaint-state-on-ready state))
    (message "rowpaint: ~a" words))
  (setf (rowpaint-state-status state) :none (rowpaint-state-why state) words
        (rowpaint-state-on-ready state) '()))

(defun rowpaint-take-colours (buffer state)
  "Read the colours of STATE, BUFFER's file now summed, in the background, and
have them shown once read; those from the file beside it taken as they are
shown, pairs under 3:1 made readable and many colours rounded
\(ROWPAINT-MAKE-READABLE), and said. A journal of the first kind whose
colours are now in the journal of runs is deleted (ROWPAINT-READ-COLOURS)."
  (setf (rowpaint-state-status state) :reading)
  (let ((path (rowpaint-state-path state)) (sum (rowpaint-state-sum state)) (theme (rowpaint-theme-colours)))
    (work-later buffer "reading the colours"
                (lambda ()
                  (multiple-value-bind (colours source bad note pairs old) (rowpaint-read-colours path sum)
                    (multiple-value-bind (readable rounded)
                        (if (eq source :beside) (rowpaint-make-readable colours pairs theme) 0)
                      (list colours source bad note pairs readable rounded old))))
                (lambda (read)
                  (destructuring-bind (colours source bad note pairs readable rounded old) read
                    (when old
                      (forget-state-journal old buffer (lambda (gone) (declare (ignore gone)))))
                    (when (eq (rowpaint-state buffer) state)
                      (rowpaint-take-read buffer state colours)
                      (setf (rowpaint-state-source state) source
                            (rowpaint-state-pairs state) pairs (rowpaint-state-readable state) readable
                            (rowpaint-state-bad state) bad (rowpaint-state-note state) note
                            (rowpaint-state-theme state) (and (eq source :beside) theme)
                            (rowpaint-state-status state) :ready)
                      (rowpaint-colours-changed)
                      (rowpaint-run-on-ready state)
                      (when note
                        (message "rowpaint: ~a" note))
                      (when (eq source :beside)
                        (message "rowpaint: colours of ~a beside the file, ~:d line~:p~
                                  ~:[~;, its colours rounded to 4,096~]~[~:;, ~:*~:d pair~:p under 3:1 made readable~]~
                                  ~[~:;, ~:*~:d line~:p passed over~]"
                                 (native-file-name (rowpaint-beside-path path)) (rowpaint-painted-count colours)
                                 rounded readable bad))
                      (when (and (plusp bad) (not (eq source :beside)))
                        (message "rowpaint: ~:d line~:p of the colours of ~a made no sense: passed over"
                                 bad (native-file-name path))))))
                :failed (lambda (words)
                          (when (eq (rowpaint-state buffer) state)
                            (rowpaint-none state words :say t))))))

(defparameter *rowpaint-edits-most* 10000
  "The most edits of a buffer kept while its colours are still being read, to
be followed once they are, on the editor's thread: past them the colours read
are shown only for the text saved. An edit is one place a change of the text
changes; a change at many places, as indenting a region, is that many.")

(defvar *rowpaint-set-aside* '()
  "The buffers whose colours were set aside for changes of their text that
could not be followed line by line, each (BUFFER . LOST), LOST true when
colours painted since the file was saved went with them: said before the
next frame (ROWPAINT-SAY-SET-ASIDE).")

(defun rowpaint-set-aside (buffer lost &optional unread)
  "Have it said before the next frame that the colours of BUFFER's file are
not shown while its text differs from the file saved, as a change of its text
could not be followed line by line, or, UNREAD true, as it was changed before
they were read; LOST true when colours painted since it was saved went with
them. Complexity: O(1)."
  (push (list buffer lost unread) *rowpaint-set-aside*))

(defun rowpaint-say-set-aside (editor)
  "Say of each buffer ROWPAINT-SET-ASIDE named that its colours are not shown
while its text differs from the file saved, so that they are seen again by
undoing back to the text saved or reading the file again, and that saving it
keeps none for the new text; unless it is as saved already, as after reading
its file again: a function of *TICK-FUNCTIONS*, called with EDITOR
before each frame; NIL, not called again before the next key. Complexity:
O(buffers named)."
  (declare (ignore editor))
  (loop for (buffer lost unread) in (nreverse (shiftf *rowpaint-set-aside* '()))
        do (let ((state (rowpaint-state buffer)))
             (when (and (live-buffer-p buffer) (rowpaint-state-p state) (buffer-modified-p buffer))
               (message "rowpaint: the colours of ~a are hidden while its text differs from the file saved, as ~
                         ~:[the changes made to it could not be followed line by line~;it was changed before they ~
                         were read~]~:[~;, and those painted since it was saved are lost~]: undo back to the text ~
                         saved, or read the file again, to see them; saved as it is, it keeps none"
                        (rowpaint-file-name state) unread lost))))
  nil)

(defun rowpaint-take-read (buffer state colours)
  "Take COLOURS, those read for STATE's file, BUFFER's, as the colours kept
for it, and show them as the buffer's text stands: through the edits made
while they were read (ROWPAINT-STATE-EDITS), or, when those were not kept,
none until the buffer holds no change not saved, and said
\(ROWPAINT-SET-ASIDE). Complexity: that of ROWPAINT-FOLLOW-EDITS for each
edit kept."
  (let ((edits (shiftf (rowpaint-state-edits state) '()))
        (shown (rowpaint-runs-snapshot colours)))
    (setf (rowpaint-state-edit-count state) 0)
    (setf (rowpaint-state-saved state) colours (rowpaint-state-painted state) nil)
    (when (buffer-modified-p buffer)
      (if (member edits '(:lost :unread))
          (progn (when (rowpaint-painted-p shown)
                   (rowpaint-set-aside buffer nil (eq edits :unread)))
                 (setf shown (make-rowpaint-colours)))
          (dolist (each (reverse edits))
            (rowpaint-follow-edits shown each)))
      (setf (rowpaint-state-unsaved state) t))
    (setf (rowpaint-state-colours state) shown)))

(defun rowpaint-note-meanwhile (state edits)
  "Keep EDITS, a change of the text of STATE's file as FOLLOW-EDITS tells it
or :ALL, for a change of its colours made in the background meanwhile to
follow (ROWPAINT-STATE-MEANWHILE); none is kept once that work has ended.
Complexity: O(1)."
  (let ((meanwhile (rowpaint-state-meanwhile state)))
    (when (consp meanwhile)
      (let ((count (if (eq edits :all) 0 (+ (car meanwhile) (floor (length edits) 6)))))
        (setf (rowpaint-state-meanwhile state)
              (cond ((not (rowpaint-state-busy state)) :off)
                    ((or (eq edits :all) (> count *rowpaint-edits-most*)) :lost)
                    (t (cons count (cons edits (cdr meanwhile))))))))))

(defun rowpaint-note-edits (buffer edits)
  "Have the colours of BUFFER's file follow EDITS, a change of its text as
FOLLOW-EDITS tells it: those shown moved with it (ROWPAINT-FOLLOW-EDITS), or,
before they are read, the change kept to follow then. :ALL, a change that
cannot be followed line by line (the whole text swapped, a large splice, an
edit beside raw octets, or one made while the lines are counted), sets the
colours shown aside, with those painted since the file was saved, and has it
said (ROWPAINT-SET-ASIDE): the colours kept for the file are shown again once
the buffer is back to its text saved, and none is ever drawn on a line it was
not painted on. While something is painted, the colours are then kept once the
buffer is saved, whether or not the change moved them. Once the buffer holds
no change not saved, ROWPAINT-AT-TEXT-SAVED. Called on the editor's thread
for every change, so it costs what ROWPAINT-FOLLOW-EDITS does: nothing for a
change after every painted line and piece, or within a line with nothing
painted after it on that line."
  (let ((state (rowpaint-state buffer)))
    (when (and (rowpaint-state-p state) (rowpaint-state-path state))
      (let ((colours (rowpaint-state-colours state)))
        (cond ((eq (rowpaint-state-status state) :none))
              ((null colours)
               ;; not read yet: the change kept, unless the file is left to a command (then it is summed as saved)
               (let ((kept (rowpaint-state-edits state))
                     (count (if (eq edits :all) 0 (+ (rowpaint-state-edit-count state) (floor (length edits) 6)))))
                 (setf (rowpaint-state-edit-count state) count
                       (rowpaint-state-edits state)
                       (cond ((member kept '(:lost :unread)) kept)
                             ((eq (rowpaint-state-status state) :idle) :unread)
                             ((or (eq edits :all) (> count *rowpaint-edits-most*)) :lost)
                             (t (cons edits kept))))))
              ((eq edits :all)
               (when (or (rowpaint-painted-p colours) (rowpaint-state-painted state))
                 (rowpaint-set-aside buffer (and (rowpaint-state-painted state) t)))
               (rowpaint-note-meanwhile state edits)
               ;; read again from the file: what was painted on the text before goes with it
               (setf (rowpaint-state-colours state) (make-rowpaint-colours) (rowpaint-state-unsaved state) t
                     (rowpaint-state-painted state) nil)
               (rowpaint-at-text-saved buffer state))
              (t
               ;; a file saved after an edit that moved no colour is still a file of other text and sum, and one
               ;; with colours being made in the background has them kept under it
               (when (or (rowpaint-follow-edits colours edits) (rowpaint-painted-p colours)
                         (plusp (hash-table-count (rowpaint-state-pairs state)))
                         (consp (rowpaint-state-meanwhile state)))
                 (setf (rowpaint-state-unsaved state) t))
               (when (rowpaint-state-painted state)
                 (rowpaint-follow-edits (rowpaint-state-painted state) edits))
               (rowpaint-note-meanwhile state edits)
               (rowpaint-at-text-saved buffer state)))))))

(defun rowpaint-saved (buffer)
  "Keep the colours of BUFFER's file as they stand under the sum of the file
just saved, in the background, when they differ from those kept for it
before (ROWPAINT-STATE-UNSAVED): the file summed, then its journal written
with every line and piece painted and the file's own pairs, as they stood
when it was saved, or as they stand once it is summed when the buffer is
still as saved. The colours kept under its sum before stay for that text.
When the file cannot be summed, that is said, and the commands that keep
colours say it until the buffer is saved or read again (ROWPAINT-STATE-WHY,
ROWPAINT-READY-STATE). A function of *AFTER-SAVE-FUNCTIONS*. Complexity: O(1)
on the editor's thread."
  (let ((state (rowpaint-state buffer)))
    (when (and (rowpaint-state-p state) (rowpaint-state-unsaved state) (rowpaint-state-colours state)
               (equal (rowpaint-state-path state) (let ((file (buffer-file buffer))) (and file (native file)))))
      (let ((colours (rowpaint-runs-snapshot (rowpaint-state-colours state)))
            (pairs (rowpaint-table-copy (rowpaint-state-pairs state)))
            (path (rowpaint-state-path state)) (size (buffer-size buffer)))
        ;; the text saved is the file's now: not looked at again as a text changed and changed back
        (setf (rowpaint-state-version state) (buffer-version buffer) (rowpaint-state-unsaved state) nil
              (rowpaint-state-painted state) nil (rowpaint-state-saved state) colours (rowpaint-state-sum state) nil
              (rowpaint-state-why state) nil
              (rowpaint-state-stamp state) nil (rowpaint-state-size state) size
              (rowpaint-state-source state) :state)
        (file-sha256-later buffer path
                           (lambda (sum &optional words)
                             (when (and (live-buffer-p buffer) (eq (rowpaint-state buffer) state))
                               (if (null sum)
                                   (let ((why (format nil "the colours of ~a were not kept: ~a" (native-file-name path)
                                                      (or words "it could not be summed"))))
                                     (setf (rowpaint-state-why state) why)
                                     (message "rowpaint: ~a" why))
                                   (progn
                                     ;; painted meanwhile with the text as saved: kept with it
                                     (unless (buffer-modified-p buffer)
                                       (setf colours (rowpaint-runs-snapshot (rowpaint-state-colours state))
                                             pairs (rowpaint-table-copy (rowpaint-state-pairs state))
                                             (rowpaint-state-saved state) colours
                                             (rowpaint-state-unsaved state) nil (rowpaint-state-painted state) nil))
                                     (setf (rowpaint-state-sum state) sum)
                                     (rowpaint-note-index path size)
                                     (when (or (rowpaint-painted-p colours) (plusp (hash-table-count pairs)))
                                       (rowpaint-write-journal buffer path size sum
                                                               (rowpaint-whole-journal colours pairs)))
                                     (rowpaint-colours-changed)))))
                           :as-read t)))))

(defun rowpaint-sum (buffer state)
  "Sum STATE's file, BUFFER's, in the background, the file as the buffer read
it alone (FILE-SHA256-LATER), then read its colours."
  (setf (rowpaint-state-status state) :summing)
  (file-sha256-later buffer (rowpaint-state-path state)
                     (lambda (sum &optional words)
                       (when (and (live-buffer-p buffer) (eq (rowpaint-state buffer) state))
                         (if (null sum)
                             (rowpaint-none state (or words "it could not be summed"))
                             (progn (setf (rowpaint-state-sum state) sum)
                                    (rowpaint-take-colours buffer state)))))
                     :as-read t))

(defparameter *rowpaint-beside-sum-most* (* 1024 1024 1024)
  "The largest file, in octets, that a file of colours lying beside it has
summed without asking, so that its colours show at once. A larger one is
summed on the first rowpaint command, the echo area saying that colours lie
beside it: anyone can put a file of colours beside a file, and summing a
large one reads all of it.")

(defun rowpaint-look-at (buffer)
  "Begin to find the colours of BUFFER's file, when its text is the file's own
octets (FILE-OCTETS-SHOWN-P): in the background, look whether a journal of
colours names its path and size (ROWPAINT-INDEX), whether it was summed
already this session, or whether a file of colours lies beside it while it
is no larger than *ROWPAINT-BESIDE-SUM-MOST*; then sum it (ROWPAINT-SUM) when
one of them holds, else leave it to the first command, said when a file of
colours lies beside it. Returns what rowpaint now knows of it
\(ROWPAINT-STATE)."
  (let* ((file (buffer-file buffer))
         (state (make-rowpaint-state (and file (native file)))))
    (setf (rowpaint-state-version state) (buffer-version buffer)
          (buffer-local buffer 'rowpaint) state)
    ;; the colours read are for the file as saved: a text already changed cannot be followed to them
    (when (buffer-modified-p buffer)
      (setf (rowpaint-state-edits state) :unread))
    (multiple-value-bind (shown why) (file-octets-shown-p buffer)
      (if (not shown)
          (rowpaint-none state (format nil "~@(~a~)" why))
          (let ((path (rowpaint-state-path state)))
            (unless (buffer-local buffer 'rowpaint-following)
              (setf (buffer-local buffer 'rowpaint-following) (follow-edits buffer 'rowpaint-note-edits)))
            (work-later buffer "looking for colours"
                        (lambda ()
                          (let ((stamp (path-stamp path :failure nil))
                                (beside (ignore-errors (path-kind (rowpaint-beside-path path) :follow nil))))
                            (list stamp (and stamp (stamp-size stamp))
                                  (eq beside :regular)
                                  (and stamp (known-file-sha256 stamp))
                                  (and stamp (gethash (cons path (stamp-size stamp)) (rowpaint-index))))))
                        (lambda (looked)
                          (when (eq (rowpaint-state buffer) state)
                            (destructuring-bind (stamp size beside known indexed) looked
                              (setf (rowpaint-state-size state) (or size 0) (rowpaint-state-beside state) beside
                                    (rowpaint-state-stamp state) stamp)
                              (cond ((null size) (rowpaint-none state (format nil "~a is not there" path)))
                                    ((or known indexed (rowpaint-state-on-ready state)
                                         (and beside (<= size *rowpaint-beside-sum-most*)))
                                     (rowpaint-sum buffer state))
                                    (t (setf (rowpaint-state-status state) :idle)
                                       (when beside
                                         (message "rowpaint: colours lie beside ~a, ~a: read on the first ~
                                                   rowpaint command, which sums it"
                                                  (native-file-name path) (octets-words size))))))))
                        :failed (lambda (words)
                                  (when (eq (rowpaint-state buffer) state) (rowpaint-none state words)))))))
    state))

(defun rowpaint-again (buffer)
  "Forget what rowpaint knew of BUFFER's file and look at it again, as after it
was saved changed: what rowpaint now knows of it (ROWPAINT-STATE)."
  (setf (buffer-local buffer 'rowpaint) nil)
  (rowpaint-look-at buffer))

(defun rowpaint-look-again (buffer state)
  "Look again whether STATE, what rowpaint knows of BUFFER's file, still holds
now that the buffer's text version has moved on while it holds no change not
saved: in the background, when the file on disk is as it was when it was
looked at (its stamp the same), or was summed this session as it is now
\(KNOWN-FILE-SHA256) and that sum is STATE's, its text was changed and changed
back, and STATE stands, its colours shown again and the commands waiting for
it run; otherwise the file is looked at afresh (ROWPAINT-AGAIN), those
commands waiting for it then. Nothing is painted meanwhile. Returns what
rowpaint now knows of the file."
  (let ((path (rowpaint-state-path state)) (sum (rowpaint-state-sum state)) (stamp (rowpaint-state-stamp state)))
    (setf (rowpaint-state-version state) (buffer-version buffer))
    (flet ((afresh ()
             (let ((waiting (rowpaint-state-on-ready state))
                   (new (rowpaint-again buffer)))
               (unless (eq (rowpaint-state-status new) :none)
                 (setf (rowpaint-state-on-ready new) waiting))
               new)))
      (if (not (and sum (eq (rowpaint-state-status state) :ready)))
          (afresh)
          (progn
            (setf (rowpaint-state-status state) :looking)
            (work-later buffer "looking for colours"
                        (lambda ()
                          (let ((now (path-stamp path :failure nil)))
                            (and now (or (equalp now stamp) (equal (known-file-sha256 now) sum)))))
                        (lambda (same)
                          (when (eq (rowpaint-state buffer) state)
                            (if same
                                (progn (setf (rowpaint-state-status state) :ready)
                                       (rowpaint-run-on-ready state))
                                (afresh))))
                        :failed (lambda (words)
                                  (declare (ignore words))
                                  (when (eq (rowpaint-state buffer) state) (afresh))))
            state)))))

(defun rowpaint-showing-p (buffer state)
  "True when BUFFER's lines are painted as STATE says: its colours read, some
there, and not hidden (\\[rowpaint-toggle])."
  (and (rowpaint-state-p state) (eq (rowpaint-state-status state) :ready)
       (not (buffer-local buffer 'rowpaint-hidden))
       (rowpaint-painted-p (rowpaint-state-colours state))))

(defun rowpaint-line-text-ranges (buffer colours line at next end ranges)
  "RANGES, a list of (START END FACE) made from the last, with those of the
painted text of LINE (from 0) of BUFFER pushed on it, for COLOURS, the file's
colours: the line shown from AT below NEXT, END being where the line's text
stops in sight (its line end, or NEXT). One (START END FACE) for each piece's
text colour and one for its ground, each piece from the octet of its first
column (BUFFER-COLUMN-POSITION), from AT for one begun on a line before, to
that of its last or to END, never past it; pieces past NEXT are not looked
at. Complexity: O(log runs + pieces in sight x log n)."
  (let* ((start (buffer-line-start buffer at))
         (line-first (rowpaint-position line 0))
         (line-last (rowpaint-position line (rowpaint-line-end))))
    (flet ((piece (first last pair)
             (let ((from (if (<= first line-first)
                             at
                             (max at (buffer-column-position buffer start (- first line-first))))))
               (when (>= from next)
                 (return-from rowpaint-line-text-ranges ranges))
               (let ((to (if (>= last line-last)
                             end
                             (min end (buffer-column-position buffer start (- (1+ last) line-first))))))
                 (when (< from to)
                   (when (car pair) (push (list from to (colour-face :fg (car pair))) ranges))
                   (when (cdr pair) (push (list from to (colour-face :bg (cdr pair))) ranges)))))))
      (declare (dynamic-extent #'piece))
      (map-rowpaint-runs #'piece colours :from line-first :to line-last :text t)
      ranges)))

(defun rowpaint-ranges (buffer colours from to)
  "The ranges of BUFFER's text from FROM below TO, a stretch shown, to paint
for COLOURS, the file's colours (ROWPAINT-STATE-COLOURS): for each painted
line there, from where it is shown to past its line end (or TO), one (START
END FACE) for its text colour and one for its ground, when it has them; then,
for a line with painted text, the same for each piece of it in sight
\(ROWPAINT-LINE-TEXT-RANGES), after its line's so that they are drawn over
them, its ground never past the line's end. NIL when the line number of FROM
is not yet known (the lines of a large file still being counted). One line
number found for FROM, one lookup in COLOURS for each line
\(ROWPAINT-COLOURS-AT, and ROWPAINT-RUNS-MEET-P when some text is painted),
the octets from FROM to TO looked through once for line ends (a line feed, or
a carriage return alone, as the editor counts lines), and the octets of the
columns of each piece of text in sight: O(log n + TO - FROM + lines x log
runs + pieces x log n). Nothing is made for a line with no colours."
  (let* ((rope (buffer-text buffer))
         (at from)
         (line (buffer-known-line-number buffer from))
         (text (plusp (rowpaint-runs-count colours t)))
         (ranges '()))
    (when line
      (loop while (< at to)
            do (let* ((newline (rope-find-line-end rope :start at :end to))
                      (next (if newline (1+ newline) to))
                      (pair (rowpaint-colours-at colours line)))
                 (when pair
                   (when (car pair) (push (list at next (colour-face :fg (car pair))) ranges))
                   (when (cdr pair) (push (list at next (colour-face :bg (cdr pair) :extend t)) ranges)))
                 (when (and text (< line +rowpaint-line-columns+)
                            (rowpaint-runs-meet-p colours (rowpaint-position line 0)
                                                  (rowpaint-position line (rowpaint-line-end)) t))
                   (setf ranges (rowpaint-line-text-ranges buffer colours line at next (or newline to) ranges)))
                 (setf at next)
                 (incf line))))
    (nreverse ranges)))

(defun rowpaint-highlights (editor window rows)
  "The colours of the lines of the buffer WINDOW shows in ROWS, as ranges to
paint (ROWPAINT-RANGES): a function of *HIGHLIGHT-FUNCTIONS*. Only the text
the rows show is looked at (SHOWN-RANGES), never what folds and search filters
hide between them nor the rest of a line cut short on screen: O(ranges log n
+ octets shown) a frame. A buffer not looked at yet, or saved since, is
\(ROWPAINT-CURRENT-STATE), in the background; nothing is painted until its
colours are known. Never waits, and never touches the file system: a part of
a file still being read paints nothing."
  (declare (ignore editor))
  (let* ((buffer (window-buffer window))
         (samples (buffer-local buffer 'rowpaint-samples))
         (state (and (not samples) (rowpaint-current-state buffer))))
    ;; the manager's samples of the pairs, painted as they look
    (when samples
      (return-from rowpaint-highlights (rowpaint-sample-ranges buffer (shown-ranges rows :buffer buffer))))
    (when (rowpaint-showing-p buffer state)
      (let ((colours (rowpaint-state-colours state)) (size (buffer-size buffer)))
        (handler-case (loop for (from . to) in (shown-ranges rows :buffer buffer)
                            nconc (rowpaint-ranges buffer colours from (min to size)))
          ;; a part of a large file not read yet (refused, NOT-ARRIVED): painted once it is
          (refusal () nil))))))
