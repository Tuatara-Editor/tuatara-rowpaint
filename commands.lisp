;;;; commands.lisp --- rowpaint's commands: paint, clear, list, copy out and read back the colours of a file's lines.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Painting and clearing act on the lines the selection touches, or on the
;;;; line point is on, and only on those shown: lines search filters or folds
;;;; hide are left as they are. A change shows at once and is kept in the
;;;; background, in the state directory alone.

(in-package #:rowpaint)

(defparameter *rowpaint-most-lines* 1000000
  "The most lines one command paints or clears at once: a selection of more is
refused, said.")

(defun rowpaint-file-name (state)
  "The name of the file STATE is of, for what is said."
  (native-file-name (rowpaint-state-path state)))

(defun rowpaint-ready-state (buffer)
  "What rowpaint knows of BUFFER's file (ROWPAINT-STATE) when its colours may be
changed now; otherwise NIL, having said why: a buffer that is not a file's own
text (FILE-OCTETS-SHOWN-P), changes not saved, or the file's sum still to be
made, which is begun then, in the background."
  (let ((state (rowpaint-current-state buffer)))
    (case (rowpaint-state-status state)
      (:none (message "rowpaint: ~a" (or (rowpaint-state-why state) "no colours can be kept here")) nil)
      (t (cond ((buffer-modified-p buffer)
                (message "The buffer has changes not saved: its lines are not those of the file") nil)
               ((eq (rowpaint-state-status state) :idle)
                (rowpaint-sum buffer state)
                (message "Summing ~a first (P on the mode line): paint again once its colours are read"
                         (rowpaint-file-name state))
                nil)
               ((member (rowpaint-state-status state) '(:looking :summing :reading))
                (message "Still summing ~a (P on the mode line): paint once its colours are read"
                         (rowpaint-file-name state))
                nil)
               (t state))))))

(defun rowpaint-shown-lines (buffer start end)
  "The lines (from 0) that begin in BUFFER's text from START below END and are
shown, those neither search filters nor folds hide (UNHIDDEN-PARTS), in order;
:UNKNOWN when the lines of a large file are still being counted, or :TOO-MANY
when there are more than *ROWPAINT-MOST-LINES*."
  (block lines
    (let ((lines '()) (count 0))
      (loop for (from . to) in (unhidden-parts buffer start end)
            do (let* ((first (buffer-known-line-number buffer from))
                      (last (buffer-known-line-number buffer (max from (1- to)))))
                 (unless (and first last) (return-from lines :unknown))
                 ;; a part beginning inside a line: that line began in the part before
                 (when (and (plusp from) (eql first (buffer-known-line-number buffer (1- from)))) (incf first))
                 (incf count (max 0 (1+ (- last first))))
                 (when (> count *rowpaint-most-lines*) (return-from lines :too-many))
                 (loop for line from first to last do (push line lines))))
      (nreverse lines))))

(defun rowpaint-acted-lines (buffer)
  "The lines (from 0) a command acts on in BUFFER: those the selection touches,
or the line point is on, that are shown; NIL, said, when there are none or
they cannot be told now."
  (multiple-value-bind (start end) (selected-lines buffer)
    (unless start
      (setf start (buffer-line-start buffer (buffer-point buffer))
            end (min (buffer-size buffer) (1+ (buffer-line-start buffer (buffer-point buffer))))))
    (let ((lines (rowpaint-shown-lines buffer start (max end (1+ start)))))
      (case lines
        (:unknown (message "The lines of this file are still being counted: try again in a moment") nil)
        (:too-many (message "More than ~:d lines: nothing done" *rowpaint-most-lines*) nil)
        ((nil) (message "No line shown there: nothing done") nil)
        (t lines)))))

(defun rowpaint-keep (buffer state lines)
  "Have LINES, journal lines, added to the journal of the colours of STATE,
BUFFER's file, in the state directory, in the background
\(KEEP-STATE-JOURNAL-LINES), with a line telling which file it is of; said
when they could not be kept. From then on the journal is where the colours
are read from. When the colours came from the file of colours beside it, a
line painting each line they paint goes first in every write until one is
kept, so that the journal holds them too."
  (let ((before (rowpaint-state-source state))
        (path (rowpaint-state-path state)) (size (rowpaint-state-size state)) (sum (rowpaint-state-sum state)))
    (setf (rowpaint-state-source state) :state (rowpaint-state-changed state) (get-universal-time))
    (rowpaint-note-index path size)
    (keep-state-journal-lines (rowpaint-journal-path sum) lines
                              :buffer buffer
                              :meta (lambda () (rowpaint-meta-line path size sum))
                              :base (and (eq before :beside)
                                         (lambda ()
                                           (rowpaint-table-lines (rowpaint-state-table state)
                                                                 (rowpaint-state-pairs state))))
                              :on-failure (lambda (words) (message "The colours were not kept: ~a" words)))))

(defun rowpaint-change (buffer state changes)
  "Make the colours of STATE, BUFFER's file, what CHANGES say
\(ROWPAINT-CHANGE-LINES): shown at once, counted (ROWPAINT-STATE-COUNTS), kept
in the background (ROWPAINT-KEEP) and the manager drawn again. How many lines
changed. Complexity: O(CHANGES)."
  (let* ((table (rowpaint-state-table state))
         (lines (rowpaint-change-lines table changes)))
    (when lines
      (loop for (line . colours) in changes
            for had = (gethash line table)
            for now = (and colours (cons (first colours) (second colours)))
            unless (equal had now)
              do (rowpaint-count-colours state had -1)
                 (rowpaint-count-colours state now 1)
                 (if now (setf (gethash line table) now) (remhash line table)))
      (rowpaint-keep buffer state lines)
      (rowpaint-colours-changed))
    (length lines)))

(defun rowpaint-give-pair (buffer state digit fg bg)
  "Give the file of STATE, BUFFER's, a pair of its own for DIGIT, FG on BG (each
#rrggbb or NIL to leave it), or with both NIL take its own pair away so that
*ROWPAINT-PRESETS*' stands again: kept in its journal in the state directory
alone (ROWPAINT-KEEP), and the manager drawn again. True when it changed."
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

(define-command rowpaint-paint (:cursors :once)
  "Paint the lines the selection touches, or the line point is on, with a text
colour and a ground of your own, each asked for as #RRGGBB, either left empty
to leave that colour as it was. Only the lines shown are painted: those search
filters or folds hide are left as they are. A pair that stands less than 3:1
apart in contrast is painted all the same, and said. The colours are kept for
you alone in Tuatara's state directory, by the file's SHA-256 sum, never
beside the file: a copy of the file anywhere shows them, a changed file none."
  (let* ((buffer (current-buffer))
         (state (rowpaint-ready-state buffer))
         (lines (and state (rowpaint-acted-lines buffer))))
    (when lines
      (let* ((fg (rowpaint-read-colour "Text colour"))
             (bg (rowpaint-read-colour "Ground colour"))
             (table (rowpaint-state-table state)))
        (if (and (null fg) (null bg))
            (message "No colour given: nothing painted")
            (let* ((changes (loop for line in lines
                                  for had = (gethash line table)
                                  collect (list line (or fg (car had)) (or bg (cdr had)))))
                   (count (rowpaint-change buffer state changes))
                   (pairs (remove-duplicates (mapcar (lambda (change) (cons (second change) (third change))) changes)
                                             :test #'equal))
                   (warning (rowpaint-contrast-words pairs)))
              (message "~:[~:d line~:p painted~;~*~a~]" warning count warning)))))))

(define-command rowpaint-paint-preset (:cursors :once)
  "Paint the lines the selection touches, or the line point is on, with the
pair of colours of the digit that ran it: C-c P 1 to C-c P 9, or a count
before M-x. The pair is the file's own for that digit when it has one
\(\\[rowpaint-manager]), else *ROWPAINT-PRESETS*'. A colour the pair leaves
out stays as the line has it. Only the lines shown are painted, as
\\[rowpaint-paint] paints them. A digit with no pair, or a setting that is not
right, is said, and nothing painted."
  (let* ((buffer (current-buffer))
         (digit (rowpaint-command-digit))
         (state (and digit (rowpaint-ready-state buffer))))
    (cond ((null digit) (message "Which pair? C-c P 1 to C-c P 9, or a count from 1 to 9 before M-x"))
          ((null state))
          (t (multiple-value-bind (pair from fault) (rowpaint-pair state digit)
               (cond (fault (message "~a" fault))
                     ((null pair)
                      (message "No pair for ~d: \\[rowpaint-manager] gives one, as *rowpaint-presets* does" digit))
                     (t (let ((lines (rowpaint-acted-lines buffer)))
                          (when lines
                            (let* ((table (rowpaint-state-table state))
                                   (changes (loop for line in lines
                                                  for had = (gethash line table)
                                                  collect (list line (or (car pair) (car had))
                                                                (or (cdr pair) (cdr had)))))
                                   (count (rowpaint-change buffer state changes))
                                   (warning (rowpaint-contrast-words
                                             (remove-duplicates
                                              (mapcar (lambda (change) (cons (second change) (third change))) changes)
                                              :test #'equal))))
                              (message "~:[~:d line~:p painted with pair ~d (~a)~;~3*~a~]" warning count digit
                                       (if (eq from :file) "this file's" "the setting's") warning)))))))))))

(define-command rowpaint-clear (:cursors :once)
  "Take away the colours of the lines the selection touches, or of the line
point is on: only of the lines shown, those search filters or folds hide left
as they are."
  (let* ((buffer (current-buffer))
         (state (rowpaint-ready-state buffer))
         (lines (and state (rowpaint-acted-lines buffer))))
    (when lines
      (message "~:d line~:p cleared" (rowpaint-change buffer state (mapcar #'list lines))))))

(define-command rowpaint-clear-all (:cursors :once)
  "Take away the colours of every line of this file, after asking."
  (let* ((buffer (current-buffer)) (state (rowpaint-ready-state buffer)))
    (when state
      (let ((count (hash-table-count (rowpaint-state-table state))))
        (cond ((zerop count) (message "No line of ~a is painted" (rowpaint-file-name state)))
              ((y-or-n-p* (format nil "Clear the colours of ~:d line~:p?" count)
                          :details (format nil "Of ~a." (rowpaint-file-name state)))
               (message "~:d line~:p cleared"
                        (rowpaint-change buffer state
                                         (loop for line being the hash-keys of (rowpaint-state-table state)
                                               collect (list line))))))))))

;;; The list of painted lines

(define-major-mode rowpaint-list-mode special-mode
  "The painted lines of a file (\\[rowpaint-list]): each line's number, its
colours and its text. \\<rowpaint-list-mode>\\[list-visit] goes to the line."
  :lighter "Painted" :interactive nil)

(defmethod list-entry-noun ((mode rowpaint-list-mode))
  "A painted line of a file."
  "painted line")

(defun rowpaint-list-render (list buffer state)
  "Fill LIST with the painted lines of STATE, BUFFER's file, in order."
  (let* ((table (rowpaint-state-table state))
         (lines (sort (loop for line being the hash-keys of table collect line) #'<))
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
     :before (list (cons (format nil "Painted lines of ~a: ~:d, ~a~[~:;, ~:*~:d pair~:p under 3:1 made readable~]~%"
                                 (rowpaint-file-name state) (length lines) (rowpaint-source-words state)
                                 (rowpaint-state-readable state))
                         :heading)))))

(defun rowpaint-source-words (state)
  "Where the colours of STATE's file come from, in words."
  (case (rowpaint-state-source state)
    (:beside (format nil "from ~a beside the file, read only" (native-file-name (rowpaint-beside-path
                                                                                (rowpaint-state-path state)))))
    (:state "kept in the state directory")
    (t "none kept yet")))

(define-command rowpaint-list (:cursors :once)
  "List the painted lines of this file, with their colours and their text;
\\<rowpaint-list-mode>\\[list-visit] on one goes to it."
  (let* ((buffer (current-buffer)) (state (rowpaint-ready-state buffer)))
    (when state
      (if (zerop (hash-table-count (rowpaint-state-table state)))
          (message "No line of ~a is painted" (rowpaint-file-name state))
          (let ((list (buffer-in-mode (format nil "*Painted lines of ~a*" (rowpaint-file-name state))
                                      'rowpaint-list-mode)))
            (rowpaint-list-render list buffer state)
            (pop-to-buffer list))))))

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
in the minibuffer (in rowpaint/exports/ of the state directory at first): a
plain text file holding the file's SHA-256 sum, a line for each of its own
pairs of colours (\\[rowpaint-manager]) and a line for each painted line,
read back by \\[rowpaint-import]; put beside the file as NAME.rowpaint, it is
read as the file's colours when none are kept. A name taken gets (2) and so
on, nothing is written over, and nothing is written in a directory set as
evidence (*EVIDENCE-DIRECTORIES*) (COPY-OUT-LATER). It is written in the
background."
  (let* ((buffer (current-buffer)) (state (rowpaint-ready-state buffer)))
    (when state
      (if (and (zerop (hash-table-count (rowpaint-state-table state)))
               (zerop (hash-table-count (or (rowpaint-state-pairs state) (make-hash-table)))))
          (message "No line of ~a is painted: nothing written" (rowpaint-file-name state))
          (let ((path (read-native-path "Write the colours into: "
                                        :kind :any :writing t
                                        :initial (path-join (rowpaint-export-directory)
                                                            (format nil "~a.rowpaint" (rowpaint-file-name state)))
                                        :details (format nil "The colours of ~a." (rowpaint-file-name state)))))
            (if (null path)
                (message "No file named: nothing written")
                (rowpaint-export-later buffer state path)))))))

(defun rowpaint-export-later (buffer state path)
  "Write the colours of STATE's file, BUFFER's, as they are now into a new file
PATH names, in the background (COPY-OUT-LATER), never in a directory set as
evidence: a copy of them is made first, so that what is painted meanwhile is
no part of it. Complexity: O(painted lines) on the calling thread for the
copy."
  (let ((table (rowpaint-table-copy (rowpaint-state-table state)))
        (pairs (rowpaint-table-copy (or (rowpaint-state-pairs state) (make-hash-table))))
        (sum (rowpaint-state-sum state)) (name (rowpaint-file-name state)))
    (copy-out-later buffer path (lambda () (rowpaint-file-text table sum name pairs))
                    :then (lambda (words) (message "Colours: ~a" words)))))

(defun rowpaint-import-file (path state base)
  "Read the file of colours at PATH (ROWPAINT-READ-FILE) and add what it paints
to the journal of STATE's file, when it is for that very file, the colours of
the lines it does not name left as they are, and its own pairs of colours too,
those under 3:1 made readable first (ROWPAINT-MAKE-READABLE): BASE, journal
lines written first when the journal has none yet (the colours shown). Four
values: words saying what was done, the colours and the pairs the journal
leaves after, or NIL when nothing was added, and how many pairs were made
readable. Reads and writes files, so it is called in the background."
  (multiple-value-bind (sum table bad pairs) (rowpaint-read-file path)
    (cond ((null sum) (values table nil nil 0))
          ((string/= sum (rowpaint-state-sum state))
           (values (format nil "~a holds the colours of another file (sum ~a...): nothing read"
                           (native-file-name path) (subseq sum 0 8))
                   nil nil 0))
          (t (let* ((readable (rowpaint-make-readable table pairs))
                    (journal (rowpaint-journal-path sum)) (painted 0)
                    (written
                      (state-journal-change
                       journal
                       (lambda (lines)
                         (let ((first (and (null lines) base)))
                           (multiple-value-bind (now ignored now-pairs) (rowpaint-replay (or lines first))
                             (declare (ignore ignored))
                             (let ((new (append
                                         (loop for digit from 1 to 9
                                               for pair = (gethash digit pairs)
                                               when (and pair (not (equal pair (gethash digit now-pairs))))
                                                 collect (rowpaint-pair-line digit (car pair) (cdr pair)))
                                         (rowpaint-change-lines
                                          now (loop for line being the hash-keys of table using (hash-value colours)
                                                    collect (list line (car colours) (cdr colours)))))))
                               (setf painted (length new))
                               (and new (append first new
                                                (list (rowpaint-meta-line (rowpaint-state-path state)
                                                                          (rowpaint-state-size state) sum)))))))))))
               (flet ((tail () (format nil "~[~:;, ~:*~:d pair~:p under 3:1 made readable~]~
                                            ~[~:;, ~:*~:d line~:p passed over~]" readable bad)))
                 (cond ((null written)
                        (values "The colours are being changed by another session: nothing read" nil nil 0))
                       ((zerop painted)
                        (values (format nil "~a paints nothing new~a" (native-file-name path) (tail)) nil nil 0))
                       (t (multiple-value-bind (now ignored now-pairs) (rowpaint-replay (state-journal-lines journal))
                            (declare (ignore ignored))
                            (values (format nil "~:d change~:p read from ~a~a" painted (native-file-name path) (tail))
                                    now now-pairs readable))))))))))

(defun rowpaint-import-later (buffer state path)
  "Read the file of colours at PATH into the journal of STATE's file, BUFFER's,
in the background (ROWPAINT-IMPORT-FILE), and show what it leaves once read,
counted there too; what was done said, and the manager drawn again. A copy of
the colours shown is made first, for a journal that has none yet.
Complexity: O(painted lines) on the calling thread for the copy."
  ;; the colours shown, copied as they are now for the job to write first into a journal that has none: those
  ;; read from beside the file, and changes whose writing failed
  (let ((base-table (rowpaint-table-copy (rowpaint-state-table state)))
        (base-pairs (rowpaint-table-copy (or (rowpaint-state-pairs state) (make-hash-table)))))
    (work-later buffer "reading colours"
                (lambda ()
                  (multiple-value-bind (words table pairs readable)
                      (rowpaint-import-file path state (rowpaint-table-lines base-table base-pairs))
                    (list words table pairs readable (and table (rowpaint-colour-counts table)))))
                (lambda (read)
                  (destructuring-bind (words table pairs readable counts) read
                    (when (and table (eq (rowpaint-state buffer) state))
                      (setf (rowpaint-state-table state) table (rowpaint-state-pairs state) pairs
                            (rowpaint-state-counts state) counts (rowpaint-state-source state) :state
                            (rowpaint-state-changed state) (get-universal-time)
                            (rowpaint-state-readable state) (+ (rowpaint-state-readable state) readable))
                      (rowpaint-colours-changed))
                    (message "~a" words))))))

(define-command rowpaint-import (:cursors :once)
  "Read a file of colours, written by \\[rowpaint-export] or put beside the
file as NAME.rowpaint (offered first when there is one), and paint this
file's lines as it says, when it holds the colours of this very file: those
it does not name stay as they are. Its text is read as data alone; a line
that makes no sense is passed over and counted, and a pair of colours under
3:1 is drawn readable: its ground kept, its text in the window's text or
ground colour. It is read in the background."
  (let* ((buffer (current-buffer)) (state (rowpaint-ready-state buffer)))
    (when state
      (let ((path (read-native-path "Read colours from: " :kind :file
                                    :initial (if (rowpaint-state-beside state)
                                                 (rowpaint-beside-path (rowpaint-state-path state))
                                                 (rowpaint-export-directory)))))
        (if (null path)
            (message "No file named: nothing read")
            (rowpaint-import-later buffer state path))))))
