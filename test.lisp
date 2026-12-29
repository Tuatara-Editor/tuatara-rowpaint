;;;; test.lisp --- The rowpaint package: lines painted, kept by the file's sum, read back, copied out and in.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test rowpaint
  :description "The rowpaint package: lines painted and read back by the file's sum, a copy elsewhere
painted alike, a changed file not; the file of colours beside a file read and never written; colours
copied out and read back; bad lines passed over and counted; pairs under 3:1 said; the safe visit left
as it is; a selection paints only the lines shown; selected text painted, drawn over its lines, cut when
part of it is cleared and read back; garbage per frame.")

(defparameter *rowpaint-sample*
  (format nil "~{line ~d~%~}" (loop for i from 1 to 30 collect i))
  "Thirty lines, line N holding \"line N\".")

(defmacro with-rowpaint-test ((directory) &body body)
  "Run BODY with DIRECTORY a new empty directory of the test's own
\(WITH-TEST-DIRECTORY) and *ROWPAINT-SAMPLE* given a last line of its own, so
that its sum, and so its colours, are no other test's."
  `(with-test-directory (,directory)
     (let ((*rowpaint-sample* (format nil "~aend of test ~36r~%" *rowpaint-sample*
                                      (random (expt 36 10) (load-time-value (make-random-state t)))))
           ;; the tests' long paths whole under each heading
           (rowpaint::*rowpaint-detail-most* 1000))
       ,@body)))

(defun rowpaint-test-sum ()
  "The SHA-256 sum of *ROWPAINT-SAMPLE*."
  (tuatara:octets-sha256 (tuatara:string-octets *rowpaint-sample*)))

(defun rowpaint-test-paint-line (line fg bg)
  "The journal's line painting LINE (from 0) with the text colour FG and the ground BG, each #rrggbb or NIL."
  (rowpaint::rowpaint-runs-line #\+ (vector line line) (rowpaint::rowpaint-colours-tail fg bg)))

(defun rowpaint-test-clear-line (line)
  "The journal's line taking away the colours of LINE (from 0)."
  (rowpaint::rowpaint-runs-line #\- (vector line line) ""))

(defun rowpaint-test-read-line (text)
  "What TEXT, a line of a journal or a file of colours, says, read as data (ROWPAINT-READ-LINE-FIELDS) as a list:
\(:PAINT RUNS FG BG), (:CLEAR RUNS), (:PAIR DIGIT FG BG) or (:UNPAIR DIGIT), RUNS a list of (FIRST . LAST), lines
from 0, and for a line naming spans of text a list of them after, each (LINE COLUMN LAST-LINE LAST-COLUMN) from 0;
NIL when it makes no sense."
  (multiple-value-bind (kind number fg bg spans) (rowpaint::rowpaint-read-line-fields text)
    (let ((runs (and (member kind '(:paint :clear))
                     (loop for at from 0 below (length number) by 2
                           collect (cons (aref number at) (aref number (1+ at))))))
          (spans (loop for at from 0 below (length spans) by 2
                       collect (multiple-value-call #'list (rowpaint::rowpaint-line-column (aref spans at))
                                 (rowpaint::rowpaint-line-column (aref spans (1+ at)))))))
      (case kind
        (:paint (if spans (list kind runs fg bg spans) (list kind runs fg bg)))
        (:clear (if spans (list kind runs spans) (list kind runs)))
        (:pair (list kind number fg bg))
        (:unpair (list kind number))))))

(defun rowpaint-test-pieces (colours)
  "The pieces of painted text of COLOURS, each ((LINE COLUMN) (LINE COLUMN) PAIR), lines and columns from 0."
  (let ((pieces '()))
    (rowpaint::map-rowpaint-runs (lambda (first last pair)
                                   (push (list (multiple-value-list (rowpaint::rowpaint-line-column first))
                                               (multiple-value-list (rowpaint::rowpaint-line-column last))
                                               pair)
                                         pieces))
                                 colours :text t)
    (nreverse pieces)))

(defun rowpaint-test-least-seconds (function)
  "The least time of five calls of FUNCTION, in seconds."
  (loop repeat 5
        minimize (let ((start (get-internal-real-time)))
                   (funcall function)
                   (/ (- (get-internal-real-time) start) internal-time-units-per-second))))

(defun rowpaint-test-file (directory name &optional (text *rowpaint-sample*))
  "Write TEXT into a new file NAME in DIRECTORY; its native name."
  (let ((path (namestring (ensure-directories-exist (merge-pathnames name directory)))))
    (alexandria:write-string-into-file text path :if-exists :supersede)
    path))

(defun rowpaint-test-settle (&optional (test (constantly nil)))
  "Take in the jobs that end, a few seconds at most, until TEST, a function of
none, is true or no job is left."
  (loop repeat 500
        until (funcall test)
        while tuatara.runtime:*jobs*
        do (sleep 0.01) (tuatara.runtime:take-in-jobs))
  (tuatara.runtime:take-in-jobs))

(defun rowpaint-test-ready (buffer)
  "Find the colours of BUFFER's file as drawing it would and wait till they are read, the file summed when nothing
made rowpaint sum it of itself, as a command would: its ROWPAINT-STATE. Waits on the state, a minute at most,
then fails."
  (flet ((wait (statuses)
           (loop with deadline = (+ (get-internal-real-time) (* 60 internal-time-units-per-second))
                 for state = (rowpaint::rowpaint-current-state buffer)
                 until (member (rowpaint::rowpaint-state-status state) statuses)
                 do (when (> (get-internal-real-time) deadline)
                      (error "The colours of ~a still ~(~a~) after a minute"
                             (rowpaint::rowpaint-file-name state) (rowpaint::rowpaint-state-status state)))
                    (sleep 0.01)
                    (tuatara.runtime:take-in-jobs)
                 finally (return state))))
    (let ((state (wait '(:idle :ready :none))))
      (when (eq (rowpaint::rowpaint-state-status state) :idle)
        (rowpaint::rowpaint-sum buffer state)
        (setf state (wait '(:ready :none))))
      state)))

(defun rowpaint-test-visit (path &key safe)
  "The buffer visiting PATH, SAFE as the safe visit opens it, its colours read;
and its ROWPAINT-STATE."
  (let ((buffer (tuatara.io:visit-file path :safe safe)))
    (values buffer (rowpaint-test-ready buffer))))

(defun rowpaint-test-at (state line)
  "The pair (FG . BG) LINE (from 0) of STATE's file is painted in, or NIL."
  (rowpaint::rowpaint-colours-at (rowpaint::rowpaint-state-colours state) line))

(defun rowpaint-test-lines (colours)
  "The lines (from 0) COLOURS, a file's colours, paints, in order."
  (let ((lines '()))
    (rowpaint::map-rowpaint-runs (lambda (first last pair)
                                   (declare (ignore pair))
                                   (loop for line from first to last do (push line lines)))
                                 colours)
    (nreverse lines)))

(defun rowpaint-test-put (colours line pair)
  "Paint LINE (from 0) of COLOURS, a file's colours, in PAIR, as it is shown at once."
  (rowpaint::rowpaint-change-runs colours (list line) (constantly pair)))

(defun rowpaint-test-export (path state)
  "Copy the colours of STATE's file out to PATH as \\[rowpaint-export] does, and wait till it is done: the words
saying what was done."
  (let ((said nil)
        (colours (rowpaint::rowpaint-runs-snapshot (rowpaint::rowpaint-state-colours state)))
        (pairs (rowpaint::rowpaint-state-pairs state))
        (sum (rowpaint::rowpaint-state-sum state)) (name (rowpaint::rowpaint-file-name state)))
    (tuatara:copy-out-later nil path (lambda () (rowpaint::rowpaint-file-text colours sum name pairs))
                            :then (lambda (words) (setf said words)))
    (rowpaint-test-settle (lambda () "~a" said))
    said))

(defun rowpaint-test-colours (path)
  "The colours of the file at PATH as a fresh visit reads them: a sorted list of
\(LINE FG BG), lines from 0."
  (multiple-value-bind (buffer state) (rowpaint-test-visit path)
    (unwind-protect
         (let ((colours (rowpaint::rowpaint-state-colours state)))
           (loop for line in (rowpaint-test-lines colours)
                 collect (let ((pair (rowpaint::rowpaint-colours-at colours line))) (list line (car pair) (cdr pair)))))
      (tuatara.buffer:kill-buffer buffer))))

(defun rowpaint-test-change (buffer state changes)
  "Make the colours of BUFFER, read into STATE, what CHANGES say, each (LINE FG
BG) painting LINE, each (LINE) taking its colours away, without waiting."
  (dolist (change changes)
    (let ((now (and (rest change) (cons (second change) (third change)))))
      (rowpaint::rowpaint-change buffer state (list (first change)) (constantly now)))))

(defun rowpaint-test-paint (buffer state changes)
  "Make the colours of BUFFER, read into STATE, what CHANGES say
\(ROWPAINT-TEST-CHANGE), and wait till they are made and kept."
  (rowpaint-test-change buffer state changes)
  (let ((journal (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum state))))
    (rowpaint-test-settle (lambda () (and (not (rowpaint::rowpaint-state-busy state))
                                          (tuatara:state-journal-settled journal))))))

(defun rowpaint-test-import (buffer state path)
  "Read the colours of the file at PATH into STATE, BUFFER's, as \\[rowpaint-import] does, and wait till they are
shown and kept: what was said meanwhile."
  (with-messages-said (messages)
    (rowpaint::rowpaint-import-later buffer state path)
    (rowpaint-test-paint buffer state '())
    (messages)))

(defun rowpaint-test-directory-state (directory)
  "What DIRECTORY holds, to tell that nothing in it changed: each file's name,
size, time of change and text."
  (sort (loop for file in (directory (merge-pathnames "*.*" directory))
              collect (list (namestring file) (with-open-file (in file) (file-length in)) (file-write-date file)
                            (alexandria:read-file-into-string file)))
        #'string< :key #'first))

(define-test (rowpaint painted-and-read-back)
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "events.log")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (is eq :ready (rowpaint::rowpaint-state-status state))
        (is equal (rowpaint-test-sum) (rowpaint::rowpaint-state-sum state))
        (rowpaint-test-paint buffer state '((0 "#ffffff" "#aa0000") (4 nil "#00aa00") (5 "#0000aa" nil)))
        (tuatara.buffer:kill-buffer buffer))
      ;; kept in the state directory by the sum, read again by a fresh visit
      (true (probe-file (rowpaint::rowpaint-journal-path (rowpaint-test-sum))))
      (is equal '((0 "#ffffff" "#aa0000") (4 nil "#00aa00") (5 "#0000aa" nil)) (rowpaint-test-colours path))
      ;; a line cleared, one painted over
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((0) (4 "#123456" "#00aa00")))
        (tuatara.buffer:kill-buffer buffer))
      (is equal '((4 "#123456" "#00aa00") (5 "#0000aa" nil)) (rowpaint-test-colours path))
      ;; the journal names the file it is for
      (let ((lines (tuatara:state-journal-lines (rowpaint::rowpaint-journal-path (rowpaint-test-sum)))))
        (is equal "events.log" (first (tuatara:state-journal-meta lines "file" 5)))))))

(define-test (rowpaint painted-lines-in-ranges)
  ;; each painted line in sight gives a range for its text colour and one for its ground, past its line end
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "ranges.log")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (unwind-protect
             (progn
               (rowpaint-test-paint buffer state '((1 "#ffffff" "#aa0000") (3 nil "#00aa00")))
               (let ((ranges (rowpaint::rowpaint-ranges buffer (rowpaint::rowpaint-state-colours state)
                                                        0 (tuatara:buffer-size buffer))))
                 ;; line 2 is "line 2\n" from 7 to 14, line 4 from 21 to 28
                 (false (set-exclusive-or (list (list 7 14 (tuatara:colour-face :fg "#ffffff"))
                                                (list 7 14 (tuatara:colour-face :bg "#aa0000" :extend t))
                                                (list 21 28 (tuatara:colour-face :bg "#00aa00" :extend t)))
                                          ranges :test #'equal)
                        "~s" ranges)
                 ;; from the middle of the text, the lines counted from where it starts
                 (is equal '(21) (remove-duplicates (mapcar #'first (rowpaint::rowpaint-ranges
                                                                     buffer (rowpaint::rowpaint-state-colours state)
                                                                     15 40))))))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (rowpaint copy-elsewhere-alike-changed-file-none)
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "a/notes.txt")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
        (tuatara.buffer:kill-buffer buffer))
      ;; a copy under another name elsewhere has the same colours
      (is equal '((2 "#ffffff" "#000000")) (rowpaint-test-colours (rowpaint-test-file dir "b/copy.txt")))
      ;; one octet changed: none
      (is equal '() (rowpaint-test-colours (rowpaint-test-file dir "c/notes.txt"
                                                               (concatenate 'string *rowpaint-sample* "x")))))))

(define-test (rowpaint beside-file-read-never-written)
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "evidence/system.log"))
           (sum (rowpaint-test-sum))
           (beside (rowpaint-test-file dir "evidence/system.log.rowpaint"
                                       (format nil "# tuatara-rowpaint 1~%# sha256 ~a~%# file system.log~%~
                                                    +~c3~c#ffffff~c#aa0000~%+~c7~c-~c#00aa00~%"
                                               sum #\Tab #\Tab #\Tab #\Tab #\Tab #\Tab)))
           (evidence (merge-pathnames "evidence/" dir))
           (before (rowpaint-test-directory-state evidence)))
      (declare (ignore beside))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (is eq :beside (rowpaint::rowpaint-state-source state))
        (is equal '("#ffffff" . "#aa0000") (rowpaint-test-at state 2))
        ;; painting writes to the state directory alone, the colours from beside the file kept there too
        (rowpaint-test-paint buffer state '((9 "#000000" "#ffffff")))
        (tuatara.buffer:kill-buffer buffer))
      (is equal before (rowpaint-test-directory-state evidence) "nothing beside the file changed")
      (is equal '((2 "#ffffff" "#aa0000") (6 nil "#00aa00") (9 "#000000" "#ffffff")) (rowpaint-test-colours path))
      ;; once the state directory holds them, they come from there
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (is eq :state (rowpaint::rowpaint-state-source state))
        (tuatara.buffer:kill-buffer buffer))
      ;; a file beside it for another version of the file is passed over
      (let ((other (rowpaint-test-file dir "other/system.log" (concatenate 'string *rowpaint-sample* "more"))))
        (rowpaint-test-file dir "other/system.log.rowpaint"
                            (format nil "# tuatara-rowpaint 1~%# sha256 ~a~%+~c1~c#ffffff~c-~%" sum #\Tab #\Tab #\Tab))
        (multiple-value-bind (buffer state) (rowpaint-test-visit other)
          (is equal '() (rowpaint-test-lines (rowpaint::rowpaint-state-colours state)))
          (true (search "another version" (rowpaint::rowpaint-state-note state)))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (rowpaint copied-out-and-read-back)
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "data.csv"))
           (out (namestring (merge-pathnames "out/data" dir))))
      (ensure-directories-exist out)
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((0 "#ffffff" "#aa0000") (12 nil "#00aa00")))
        (true (search "Written to" (rowpaint-test-export out state)))
        ;; nothing written over: a second copy gets (2)
        (rowpaint-test-export out state)
        (true (probe-file (merge-pathnames "out/data (2)" dir)))
        ;; refused in an evidence directory
        (let ((was tuatara-user:*evidence-directories*))
          ;; set, not bound: the file is written on a thread of its own
          (setf tuatara-user:*evidence-directories* (list (namestring (merge-pathnames "out/" dir))))
          (unwind-protect
               (true (search "nothing written"
                             (rowpaint-test-export (namestring (merge-pathnames "out/again" dir)) state)))
            (setf tuatara-user:*evidence-directories* was)))
        (rowpaint-test-paint buffer state '((0) (12) (20 "#111111" "#eeeeee")))
        ;; read back: its lines painted again, the others left
        (let ((words (rowpaint-test-import buffer state out)))
          (true (search "2 changes read" words) "~a" words)
          (is equal '("#ffffff" . "#aa0000") (rowpaint-test-at state 0))
          (is equal '("#111111" . "#eeeeee") (rowpaint-test-at state 20)))
        ;; a file of another file's colours is refused
        (let ((wrong (rowpaint-test-file dir "out/wrong"
                                         (format nil "# tuatara-rowpaint 1~%# sha256 ~a~%+~c1~c#ffffff~c-~%"
                                                 (make-string 64 :initial-element #\a) #\Tab #\Tab #\Tab))))
          (true (search "another file" (rowpaint-test-import buffer state wrong))))
        (tuatara.buffer:kill-buffer buffer))
      (is equal '((0 "#ffffff" "#aa0000") (12 nil "#00aa00") (20 "#111111" "#eeeeee")) (rowpaint-test-colours path)))))

(define-test (rowpaint bad-lines-passed-over-and-counted)
  ;; a file of colours is data: lines that make no sense are skipped and counted, nothing in it is run
  (with-rowpaint-test (dir)
    (let* ((sum (make-string 64 :initial-element #\b))
           (good (format nil "+~c2~c#FFFFFF~c#aa0000" #\Tab #\Tab #\Tab))
           (bad (list (format nil "+~c0~c#ffffff~c-" #\Tab #\Tab #\Tab)           ; no line 0
                      (format nil "+~c-3~c#ffffff~c-" #\Tab #\Tab #\Tab)          ; not digits alone
                      (format nil "+~c999999999999~c#ffffff~c-" #\Tab #\Tab #\Tab) ; past the most
                      (format nil "+~c4~c#fffff~c-" #\Tab #\Tab #\Tab)            ; five digits
                      (format nil "+~c4~cred~c-" #\Tab #\Tab #\Tab)               ; a name
                      (format nil "+~c4~c-~c-" #\Tab #\Tab #\Tab)                 ; no colour at all
                      (format nil "+~c4~c#ffffff" #\Tab #\Tab)                    ; a field short
                      (format nil "*~c4" #\Tab)                                   ; no such sign
                      (format nil "+~c4~c#ffffff~c#000000~c" #\Tab #\Tab #\Tab #\Tab) ; a field too many
                      "#.(run-program \"/bin/false\")"                            ; a comment, passed over
                      "(setf *x* 1)"
                      (format nil "+~c~a~c#ffffff~c-" #\Tab (make-string 80 :initial-element #\1) #\Tab #\Tab)))
           (path (rowpaint-test-file dir "colours.rowpaint"
                                     (format nil "# tuatara-rowpaint 1~%# sha256 ~a~%~a~%~{~a~%~}" sum good bad))))
      (multiple-value-bind (read colours count) (rowpaint::rowpaint-read-file path)
        (is equal sum read)
        (is equal '("#ffffff" . "#aa0000") (rowpaint::rowpaint-colours-at colours 1))
        (is = 1 (rowpaint::rowpaint-painted-count colours))
        (is = 11 count "every bad line but the one beginning # counted")))
    ;; no heading, too large, not there: refused in words
    (true (search "is not a file of"
                  (nth-value 1 (rowpaint::rowpaint-read-file (rowpaint-test-file dir "plain.txt" "just text")))))
    (let ((rowpaint::*rowpaint-file-most* 10))
      (true (search "more than"
                    (nth-value 1 (rowpaint::rowpaint-read-file (rowpaint-test-file dir "big" *rowpaint-sample*))))))
    (true (search "not there" (nth-value 1 (rowpaint::rowpaint-read-file (namestring (merge-pathnames "gone" dir))))))))

(define-test (rowpaint colours-checked-and-contrast-said)
  (is equal "#a0b1c2" (rowpaint::rowpaint-colour "#A0B1C2"))
  (false (rowpaint::rowpaint-colour "a0b1c2"))
  (false (rowpaint::rowpaint-colour "#a0b1c"))
  (false (rowpaint::rowpaint-colour (format nil "#a0b1c~c" (code-char #x661))))
  ;; as typed: what is still to come is said
  (is equal "2 more digits" (rowpaint::rowpaint-colour-words "#a0b1"))
  (false (rowpaint::rowpaint-colour-words "#a0b1c2"))
  (false (rowpaint::rowpaint-colour-words ""))
  (true (search "#RRGGBB" (rowpaint::rowpaint-colour-words "red")))
  ;; under 3:1: said, painted all the same
  (true (search "under 3:1" (rowpaint::rowpaint-contrast-words '(("#777777" . "#808080")))))
  (false (rowpaint::rowpaint-contrast-words '(("#000000" . "#ffffff"))))
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "grey.log")) (said nil) (state nil))
      (with-messages-said (messages)
        ;; twice: the second time the line is painted in the pair already
        (run-keys (list (lambda () (setf state (rowpaint-test-ready (tuatara:current-buffer))))
                        "C-c P p # 7 7 7 7 7 7 RET # 8 0 8 0 8 0 RET"
                        "C-c P p # 7 7 7 7 7 7 RET # 8 0 8 0 8 0 RET")
                  :file path :width 100)
        (setf said (messages)))
      (is = 2 (loop with words = "under 3:1: painted as asked"
                    for at = (search words said) then (search words said :start2 (1+ at))
                    while at count t)
          "~a" said)
      (is equal '("#777777" . "#808080") (rowpaint-test-at state 0))
      (rowpaint-test-settle (lambda () (tuatara:state-journal-settled
                                        (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum state))))))))

(define-test (rowpaint safe-visit-left-as-it-is)
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "case/seized.log"))
           (case (merge-pathnames "case/" dir))
           (before (rowpaint-test-directory-state case)))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path :safe t)
        (true (tuatara:safe-visit-p buffer))
        (is eq :ready (rowpaint::rowpaint-state-status state))
        (rowpaint-test-paint buffer state '((3 "#ffffff" "#aa0000")))
        (is string= *rowpaint-sample* (tuatara:buffer-string buffer))
        (false (tuatara:buffer-modified-p buffer))
        (true (tuatara:buffer-read-only-p buffer))
        (tuatara.buffer:kill-buffer buffer))
      (is equal before (rowpaint-test-directory-state case))
      (is equal '((3 "#ffffff" "#aa0000")) (rowpaint-test-colours path)))))

;;; A selection paints only the lines shown

(defun rowpaint-test-select (buffer first last)
  "Select in BUFFER from the start of line FIRST to the end of line LAST, lines from 0."
  (setf (tuatara.buffer:buffer-mark buffer) (tuatara.buffer:buffer-goto-line buffer first)
        (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-line-end buffer (tuatara.buffer:buffer-goto-line
                                                                                   buffer last))
        (tuatara.buffer:buffer-mark-active-p buffer) t))

(defun rowpaint-test-shown-painted (hide)
  "The lines painted when lines 5 to 20 (from 1) are selected and painted after
HIDE, a function of the buffer, hid lines 10 to 12; then those left painted
when the same selection is cleared after line 8 was painted alone with all
shown. Lines from 1."
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "hidden.log")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (unwind-protect
             (progn
               (funcall hide buffer)
               (rowpaint-test-select buffer 4 19)
               (let ((lines (rowpaint::rowpaint-acted-lines buffer)))
                 (rowpaint::rowpaint-change buffer state lines (constantly '("#ffffff" . "#aa0000")))
                 (rowpaint-test-paint buffer state '()))
               (let ((painted (mapcar #'1+ (rowpaint-test-lines (rowpaint::rowpaint-state-colours state)))))
                 ;; the hidden lines painted on their own, then the same selection cleared
                 (rowpaint-test-paint buffer state (loop for line from 9 to 11 collect (list line "#000000" "#ffffff")))
                 (let ((lines (rowpaint::rowpaint-acted-lines buffer)))
                   (rowpaint::rowpaint-change buffer state lines (constantly nil))
                   (rowpaint-test-paint buffer state '()))
                 (list painted
                       (mapcar #'1+ (rowpaint-test-lines (rowpaint::rowpaint-state-colours state))))))
          (tuatara.buffer:kill-buffer buffer))))))

(defparameter *rowpaint-shown-expected*
  (list (append (loop for i from 5 to 9 collect i) (loop for i from 13 to 20 collect i)) '(10 11 12))
  "Lines 5 to 20 painted but the hidden 10 to 12; then, cleared, the hidden ones left as they were.")

(define-test (rowpaint selection-paints-lines-shown-past-filters)
  ;; search filters hide lines 10 to 12 (C-x / s on a file of records)
  (is equal *rowpaint-shown-expected*
      (rowpaint-test-shown-painted
       (lambda (buffer)
         (let ((from (tuatara.buffer:buffer-goto-line buffer 9)) (to (tuatara.buffer:buffer-goto-line buffer 12)))
           (hide-lines-but buffer (list 0 from to (tuatara.buffer:buffer-size buffer))))))))

(define-test (rowpaint selection-paints-lines-shown-past-folds)
  ;; a fold (Org's, a language server's) hides lines 10 to 12
  (is equal *rowpaint-shown-expected*
      (rowpaint-test-shown-painted
       (lambda (buffer)
         (tuatara.display:fold-region buffer (tuatara.buffer:buffer-goto-line buffer 9)
                                      (tuatara.buffer:buffer-goto-line buffer 12))))))

(define-test (rowpaint selection-paints-within-narrowing)
  ;; narrowed to lines 1 to 15: a selection reaches no further, so lines past it are left
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "narrow.log")))
      (let ((buffer (rowpaint-test-visit path)))
        (unwind-protect
             (progn
               (tuatara:narrow-buffer buffer 0 (tuatara.buffer:buffer-goto-line buffer 15))
               (setf (tuatara.buffer:buffer-mark buffer) (tuatara.buffer:buffer-goto-line buffer 4)
                     (tuatara.buffer:buffer-point buffer) (tuatara:buffer-end buffer)
                     (tuatara.buffer:buffer-mark-active-p buffer) t)
               (is equal '((4 . 14)) (rowpaint::rowpaint-acted-lines buffer)))
          (tuatara.buffer:kill-buffer buffer))))))

;;; Garbage per frame

(defun rowpaint-test-frame-garbage (buffer colours from to)
  "The octets ROWPAINT-RANGES makes for a frame of BUFFER showing FROM to TO,
COLOURS its colours, over 1,000 frames, once the other threads are quiet."
  (rowpaint::rowpaint-ranges buffer colours from to)
  (tuatara.bench::wait-for-others-quiet)
  (let ((before (tuatara.bench::bytes-consed)))
    (loop repeat 1000 do (rowpaint::rowpaint-ranges buffer colours from to))
    (round (- (tuatara.bench::bytes-consed) before) 1000)))

(define-test (rowpaint garbage-per-frame)
  ;; a frame of 40 lines: none painted in sight makes nothing; each painted line its two ranges alone
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "frame.log"
                                    (format nil "~{entry ~d of the log~%~}" (loop for i below 200 collect i)))))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (unwind-protect
             (let* ((to (tuatara.buffer:buffer-goto-line buffer 40))
                    (colours (rowpaint::rowpaint-state-colours state)))
               (rowpaint-test-put colours 150 '("#ffffff" . "#aa0000"))
               (let ((unpainted (rowpaint-test-frame-garbage buffer colours 0 to)))
                 (loop for line below 40 do (rowpaint-test-put colours line '("#ffffff" . "#aa0000")))
                 (let ((painted (rowpaint-test-frame-garbage buffer colours 0 to)))
                   (format t "~&rowpaint garbage per frame of 40 lines: ~:d octets with none painted, ~:d with all ~
                              painted~%" unpainted painted)
                   (true (< unpainted 64) "~:d octets a frame with no painted line in sight" unpainted)
                   (true (<= painted (* 40 160)) "~:d octets a frame with 40 painted lines" painted))))
          (tuatara.buffer:kill-buffer buffer))))))

(defun rowpaint-test-distinct (colours)
  "How many different pairs, by EQ, the runs of COLOURS, a file's colours, are
painted in; and how many different text colours."
  (let ((pairs (make-hash-table :test 'eq)) (texts (make-hash-table :test 'eq)))
    (rowpaint::map-rowpaint-runs (lambda (first last pair)
                                   (declare (ignore first last))
                                   (setf (gethash pair pairs) t (gethash (car pair) texts) t))
                                 colours)
    (values (hash-table-count pairs) (hash-table-count texts))))

(define-test (rowpaint lines-painted-alike-share-their-pair)
  ;; a thousand lines painted alike, and read back from their journal's lines, hold one pair and one string of
  ;; each colour, not a thousand: a file of a million painted lines is held in little memory
  (let* ((colours (rowpaint::make-rowpaint-colours))
         (lines (rowpaint::rowpaint-journal-lines
                 (rowpaint::rowpaint-run-changes-journal
                  (rowpaint::rowpaint-change-runs colours '((0 . 999)) (lambda (had) (cons "#ffffff" (cdr had))))))))
    (is = 1000 (rowpaint::rowpaint-painted-count colours))
    (is = 1 (rowpaint-test-distinct colours))
    (is equal (format nil "+~c1-1000~c#ffffff~c-" #\Tab #\Tab #\Tab) (first lines))
    (let ((read (rowpaint::rowpaint-replay (append lines (list (rowpaint-test-paint-line 5 "#FFFFFF" nil))))))
      (is = 1000 (rowpaint::rowpaint-painted-count read))
      (is equal '("#ffffff") (rowpaint::rowpaint-colours-at read 5))
      (multiple-value-bind (pairs texts) (rowpaint-test-distinct read)
        (is = 1 pairs)
        (is = 1 texts)))))

(defvar *rowpaint-test-painting* nil
  "True while ROWPAINT-HIGHLIGHTS works out a frame's colours, in a test that counts what it looks at.")

(define-test (rowpaint paint-cost-past-hidden-lines)
  ;; a fold hiding nearly all of a long file between two lines in sight: each frame looks at the lines shown,
  ;; never at the ones hidden between them
  (with-rowpaint-test (dir)
    (let* ((count 200000)
           (path (rowpaint-test-file dir "long.log" (format nil "~{line ~d~%~}" (loop for i below count collect i))))
           (looked 0) (state nil))
      (sb-int:encapsulate 'rowpaint::rowpaint-highlights 'cost
                          (lambda (function &rest arguments)
                            (let ((*rowpaint-test-painting* t)) (apply function arguments))))
      (sb-int:encapsulate 'tuatara:rope-find-line-end 'cost
                          (lambda (function &rest arguments)
                            (when *rowpaint-test-painting* (incf looked))
                            (apply function arguments)))
      (unwind-protect
           (run-keys (list (lambda ()
                             (let ((buffer (tuatara:current-buffer)))
                               (setf state (rowpaint-test-ready buffer))
                               (let ((colours (rowpaint::rowpaint-state-colours state)))
                                 (rowpaint-test-put colours 0 '("#ffffff" . "#aa0000"))
                                 (rowpaint-test-put colours (1- count) '("#ffffff" . "#aa0000")))
                               (tuatara.display:fold-region buffer (tuatara.buffer:buffer-goto-line buffer 5)
                                                            (tuatara.buffer:buffer-goto-line buffer (- count 10)))
                               (setf looked 0)))
                           :tick)
                     :file path :width 60 :height 20)
        (sb-int:unencapsulate 'tuatara:rope-find-line-end 'cost)
        (sb-int:unencapsulate 'rowpaint::rowpaint-highlights 'cost))
      (true (plusp looked) "the frame was painted")
      (true (< looked 1000) "~:d line ends looked for in frames of 20 rows" looked))))

;;; Numbered pairs of colours

(defun rowpaint-test-keys (path keys &key (before (constantly nil)))
  "Type KEYS (a string or a list of RUN-KEYS' steps) on the file at PATH once its colours are read, BEFORE
called with its buffer first; the file's ROWPAINT-STATE after, and what was said meanwhile."
  (let ((state nil) (said ""))
    (with-messages-said (messages)
      (run-keys (append (list (lambda ()
                                (let ((buffer (tuatara:current-buffer)))
                                  (setf state (rowpaint-test-ready buffer))
                                  (funcall before buffer))))
                        (if (listp keys) keys (list keys))
                        (list (lambda () (rowpaint-test-settle (lambda () (tuatara:state-journal-settled
                                                                           (rowpaint::rowpaint-journal-path
                                                                            (rowpaint::rowpaint-state-sum state))))))))
                :file path :width 120 :height 30)
      (setf said (messages)))
    (values state said)))

(define-test (rowpaint presets-read-well-on-both-grounds)
  ;; every pair as standard stands at least 3:1 apart, one with no ground of its own 3:1 from the dark Ao ground
  ;; it is made for, and no two are alike
  (let ((pairs (rowpaint::rowpaint-presets-read
                (tuatara.runtime::setting-standard-value 'tuatara-user::*rowpaint-presets*))))
    (is = 9 (hash-table-count pairs))
    (loop for digit from 1 to 9
          for (fg . bg) = (gethash digit pairs)
          do (dolist (ground (list (or bg "#080d15")))
               (let ((ratio (tuatara:contrast-ratio fg ground)))
                 (true (>= ratio 3) "pair ~d on ~a: ~,1f:1" digit ground ratio))))
    (is = 9 (length (remove-duplicates (loop for v being the hash-values of pairs collect v) :test #'equal))))
  (is equal '("#ff0000") (gethash 1 (rowpaint::rowpaint-presets-read tuatara-user::*rowpaint-presets*)))
  (is equal '("#00ff00") (gethash 2 (rowpaint::rowpaint-presets-read tuatara-user::*rowpaint-presets*)))
  (is equal '("#dadada" . "#540b0c") (gethash 9 (rowpaint::rowpaint-presets-read tuatara-user::*rowpaint-presets*))))

(define-test (rowpaint preset-painted-by-its-key)
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "preset.log")))
      ;; as standard pair 1 leaves the line's ground, pair 9 gives one
      (multiple-value-bind (state said) (rowpaint-test-keys path "C-c P 1")
        (is equal '("#ff0000") (rowpaint-test-at state 0) "~a" said))
      (let ((state (rowpaint-test-keys path "C-c P 9")))
        (is equal '("#dadada" . "#540b0c") (rowpaint-test-at state 0)))
      ;; a changed setting: its pair, a colour it leaves out kept as the line had it
      (let ((tuatara-user::*rowpaint-presets* '((1 "#00ff00" nil) (3 nil "#ffffff"))))
        (let ((state (rowpaint-test-keys path "C-c P 1")))
          (is equal '("#00ff00" . "#540b0c") (rowpaint-test-at state 0)))
        ;; a digit with no pair: said, nothing painted
        (multiple-value-bind (state said) (rowpaint-test-keys path "C-n C-c P 2")
          (true (search "No pair for 2" said) "~a" said)
          (false (rowpaint-test-at state 1))))
      ;; a setting that is not right: said, nothing painted with it
      (let ((tuatara-user::*rowpaint-presets* '((1 "red" "#000000") (0 "#ffffff" nil) (4 nil nil))))
        (multiple-value-bind (state said) (rowpaint-test-keys path "C-n C-n C-c P 1")
          (true (search "*rowpaint-presets* is not used" said) "~a" said)
          (true (search "#RRGGBB" said) "~a" said)
          (false (rowpaint-test-at state 2)))))))

(define-test (rowpaint painting-lines-says-text-taken-away)
  ;; whole lines painted over painted text: said as lines painted and their text taken away, never as text painted
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "text-taken.log")))
      (multiple-value-bind (state said)
          (rowpaint-test-keys path "C-c P 9"
                              :before (lambda (buffer)
                                        (setf (tuatara.buffer:buffer-mark buffer) 1
                                              (tuatara.buffer:buffer-point buffer) 3
                                              (tuatara.buffer:buffer-mark-active-p buffer) t)))
        (declare (ignore state))
        (true (search "text on 1 line painted with pair 9" said) "~a" said))
      (multiple-value-bind (state said) (rowpaint-test-keys path "C-c P 9")
        (is equal '("#dadada" . "#540b0c") (rowpaint-test-at state 0))
        (true (search "1 line painted with pair 9 (the setting's), its painted text taken away" said) "~a" said)
        (false (search "text on" said) "~a" said)))))

(define-test (rowpaint selection-ends-once-painted)
  ;; painting or clearing a selection ends it: the next key acts on the line point is on, not on a selection
  ;; grown from the one before
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "selection-ends.log")))
      (let ((state (rowpaint-test-keys path "C-c P 1 C-n C-c P 9"
                                       :before (lambda (buffer) (rowpaint-test-select buffer 0 1)))))
        (is equal '("#ff0000") (rowpaint-test-at state 0))
        (is equal '("#ff0000") (rowpaint-test-at state 1))
        (is equal '("#dadada" . "#540b0c") (rowpaint-test-at state 2)))
      (let* ((active :unknown)
             (state (rowpaint-test-keys path (list "C-c P c"
                                                   (lambda ()
                                                     (setf active (tuatara.buffer:buffer-mark-active-p
                                                                   (tuatara:current-buffer))))
                                                   "C-n C-c P 9")
                                        :before (lambda (buffer) (rowpaint-test-select buffer 0 1)))))
        (false active)
        (false (rowpaint-test-at state 0))
        (false (rowpaint-test-at state 1))
        (is equal '("#dadada" . "#540b0c") (rowpaint-test-at state 2))))))

(define-test (rowpaint presets-checked)
  (flet ((faults (value) (nth-value 1 (rowpaint::rowpaint-presets-read value))))
    (false (faults '((1 "#ffffff" "#000000") (9 nil "#123456"))))
    (true (faults 'kea))
    (true (faults '((1 "#ffffff"))))
    (true (faults '((10 "#ffffff" nil))))
    (true (faults '((1 "#ffffff" nil) (1 nil "#000000"))))
    (true (faults '((1 "#fffff" nil))))
    (true (faults '((1 nil nil))))
    ;; dotted, an easy slip: said, not an error
    (true (faults '((1 . "#ff0000"))))
    (true (faults '((1 "#ff0000" nil) . 2)))))

(define-test (rowpaint many-pieces-from-beside-taken-in-the-background)
  ;; colours from beside the file with few runs of lines but many pieces of text are taken into lines for the journal
  ;; in the background, as many runs of lines are
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "pieces/log.txt")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (unwind-protect
             (let ((rowpaint::*rowpaint-now-most* 2))
               (rowpaint::rowpaint-change-runs (rowpaint::rowpaint-state-colours state) '() (constantly '("#ff0000"))
                                               (loop for line below 5
                                                     collect (cons (rowpaint::rowpaint-position line 0)
                                                                   (rowpaint::rowpaint-position line 1))))
               (setf (rowpaint::rowpaint-state-base state) :making)
               (rowpaint::rowpaint-make-base buffer state)
               (true (rowpaint::rowpaint-state-busy state) "in the background")
               (rowpaint-test-settle (lambda () (not (rowpaint::rowpaint-state-busy state))))
               (true (functionp (rowpaint::rowpaint-state-base state))))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (rowpaint taken-words-count-the-lines-said)
  ;; the words never count more lines of text taken away than lines changed as "of them"
  (is string= "its painted text taken away" (rowpaint::rowpaint-taken-words 1 1))
  (is string= "the painted text on 2 of them taken away" (rowpaint::rowpaint-taken-words 3 2))
  (is string= "the painted text on 3 lines taken away" (rowpaint::rowpaint-taken-words 0 3))
  (is string= "the painted text on 3 lines taken away" (rowpaint::rowpaint-taken-words 1 3)))

(define-test (rowpaint preset-paints-only-lines-shown)
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "hidden-preset.log"))
           (state (rowpaint-test-keys
                   path "C-c P 2"
                   :before (lambda (buffer)
                             (tuatara.display:fold-region buffer (tuatara.buffer:buffer-goto-line buffer 9)
                                                          (tuatara.buffer:buffer-goto-line buffer 12))
                             (rowpaint-test-select buffer 4 19)))))
      (is equal (first *rowpaint-shown-expected*)
          (mapcar #'1+ (rowpaint-test-lines (rowpaint::rowpaint-state-colours state)))))))

(define-test (rowpaint file-pairs-from-beside-and-fallback)
  ;; a file's own pairs, here from the file beside it, take the place of the setting's digit by digit
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "case/a.log"))
           (case (merge-pathnames "case/" dir)))
      (rowpaint-test-file dir "case/a.log.rowpaint"
                          (format nil "# tuatara-rowpaint 1~%# sha256 ~a~%=~c1~c#00ff00~c#000000~%=~c0~c#ffffff~c-~%"
                                  (rowpaint-test-sum) #\Tab #\Tab #\Tab #\Tab #\Tab #\Tab))
      (let ((before (rowpaint-test-directory-state case)))
        (multiple-value-bind (state said) (rowpaint-test-keys path "C-c P 1 C-n C-c P 2")
          (is equal '("#00ff00" . "#000000") (rowpaint-test-at state 0) "~a" said)
          (is equal '("#00ff00") (rowpaint-test-at state 1))
          (is = 1 (rowpaint::rowpaint-state-bad state) "the pair line for 0 passed over and counted"))
        (is equal before (rowpaint-test-directory-state case) "nothing written beside the file")
        ;; the pair written to the state directory with the colours
        (let ((lines (tuatara:state-journal-lines (rowpaint::rowpaint-journal-path (rowpaint-test-sum)))))
          (true (member (format nil "=~c1~c#00ff00~c#000000" #\Tab #\Tab #\Tab) lines :test #'string=)))))))

(define-test (rowpaint pair-lines-read-as-data)
  (is equal '(:pair 3 "#ffffff" nil) (rowpaint-test-read-line (format nil "=~c3~c#FFFFFF~c-" #\Tab #\Tab #\Tab)))
  (is equal '(:unpair 3) (rowpaint-test-read-line (format nil "=~c3" #\Tab)))
  (dolist (bad (list (format nil "=~c0~c#ffffff~c-" #\Tab #\Tab #\Tab)
                     (format nil "=~c10~c#ffffff~c-" #\Tab #\Tab #\Tab)
                     (format nil "=~c3~c-~c-" #\Tab #\Tab #\Tab) (format nil "=~c3~cblue~c-" #\Tab #\Tab #\Tab)
                     (format nil "=~c3~c#ffffff" #\Tab #\Tab)))
    (false (rowpaint-test-read-line bad) "~s" bad)))

(defun rowpaint-test-give-pair (buffer state digit fg bg)
  "Give the file of STATE, BUFFER's, a pair of its own for DIGIT, FG on BG, or with both NIL take it away, kept in
its journal, as the manager gives one, its lines not recoloured."
  (let ((journal (rowpaint::rowpaint-pair-changes (rowpaint::rowpaint-state-pairs state)
                                                  (list (cons digit (and (or fg bg) (cons fg bg)))))))
    (when journal
      (rowpaint::rowpaint-keep buffer state journal)
      (rowpaint::rowpaint-colours-changed))))

(define-test (rowpaint manager-drawn-again-by-the-tick-it-is-given)
  ;; the editor calls each function of *tick-functions* with itself before a frame
  (true (member 'rowpaint::rowpaint-manager-tick tuatara.command:*tick-functions*))
  (let ((drawn 0) (rowpaint::*rowpaint-manager-stale* t))
    (sb-int:encapsulate 'rowpaint::rowpaint-colours-changed 'count (lambda (f) (incf drawn) (funcall f)))
    (unwind-protect
         (progn (is eq nil (funcall 'rowpaint::rowpaint-manager-tick :editor))
                (is = 1 drawn)
                (false rowpaint::*rowpaint-manager-stale*)
                (funcall 'rowpaint::rowpaint-manager-tick :editor)
                (is = 1 drawn))
      (sb-int:unencapsulate 'rowpaint::rowpaint-colours-changed 'count))))

(define-test (rowpaint pairs-copied-out-and-read-back)
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "pairs.csv")) (out (namestring (merge-pathnames "out/pairs" dir))))
      (ensure-directories-exist out)
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-give-pair buffer state 4 "#123456" "#fedcba")
        (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
        (rowpaint-test-export out state)
        (rowpaint-test-give-pair buffer state 4 nil nil)
        (rowpaint-test-paint buffer state '((2)))
        (let ((words (rowpaint-test-import buffer state out)))
          (true (search "changes read" words) "~a" words)
          (is equal '("#123456" . "#fedcba") (gethash 4 (rowpaint::rowpaint-state-pairs state)))
          (is equal '("#ffffff" . "#000000") (rowpaint-test-at state 2)))
        (tuatara.buffer:kill-buffer buffer)))))

;;; The manager

(defun rowpaint-test-manager-go (manager where digit)
  "Put MANAGER's point on the line of the pair of DIGIT in the section WHERE (:HERE, or a file's sum)."
  (let ((size (tuatara:buffer-size manager)))
    (loop for at = 0 then (tuatara:buffer-forward-line manager at)
          while (< at size)
          for entry = (tuatara:list-entry-at manager at)
          when (and (consp entry) (eq (first entry) :member) (equal (second entry) (list where digit)))
            do (setf (tuatara.buffer:buffer-point manager) at) (return t))))

(defun rowpaint-test-manager-line (manager where digit)
  "The text of MANAGER's line of the pair of DIGIT in the section WHERE."
  (rowpaint-test-manager-go manager where digit)
  (tuatara:buffer-line-text manager (tuatara:buffer-line-start manager (tuatara:buffer-point manager))))

(defun rowpaint-test-manager (path steps &key (before (constantly nil)))
  "Open the manager for the file at PATH once its colours are read, BEFORE called with the file's buffer, then
run STEPS (functions of the manager, and keys) and wait for its work: the manager, the file's state, and what
was said."
  (let ((manager nil) (state nil) (said ""))
    (with-messages-said (messages)
      (run-keys (append (list (lambda ()
                                (let ((buffer (tuatara:current-buffer)))
                                  (setf state (rowpaint-test-ready buffer))
                                  (funcall before buffer)))
                              "C-c P m"
                              (lambda () (setf manager (tuatara.buffer:find-buffer "*Rowpaint*"))
                                (rowpaint-test-settle)))
                        (loop for step in steps
                              collect (if (functionp step) (let ((step step)) (lambda () (funcall step manager))) step)
                              collect (lambda () (rowpaint-test-settle)))
                        (list :tick))
                :file path :width 140 :height 40)
      (setf said (messages)))
    (values manager state said)))

(define-test (rowpaint manager-drawn-without-reading-its-rows)
  ;; drawing the manager of many files reads its rows no more: the samples are found for the rows a frame shows
  (with-rowpaint-test (dir)
    (loop for k below 12
          do (multiple-value-bind (buffer state)
                 (rowpaint-test-visit (rowpaint-test-file dir (format nil "drawn/~d.log" k)
                                                          (format nil "~afile ~d~%" *rowpaint-sample* k)))
               (rowpaint-test-paint buffer state '((0 "#ffffff" "#000000")))
               (tuatara.buffer:kill-buffer buffer)))
    (let ((manager (rowpaint-test-manager (rowpaint-test-file dir "drawn/here.log") '())))
      (multiple-value-bind (result calls) (counting-calls (tuatara:list-entry-at)
                                            (rowpaint::rowpaint-manager-render manager))
        (declare (ignore result))
        (true (> (tuatara.buffer:buffer-line-count manager) 100))
        ;; the few that keep point where it was, not one a row
        (true (< calls 20) "~:d entries looked up drawing ~:d rows" calls (tuatara.buffer:buffer-line-count manager)))
      (tuatara.buffer:kill-buffer manager))))

(define-test (rowpaint manager-shows-where-each-pair-comes-from)
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "m/src.log")))
      (rowpaint-test-file dir "m/src.log.rowpaint"
                          (format nil "# tuatara-rowpaint 1~%# sha256 ~a~%=~c3~c#00ff00~c#000000~%"
                                  (rowpaint-test-sum) #\Tab #\Tab #\Tab))
      (let ((tuatara-user::*rowpaint-presets* '((1 "#ff0000" "#000000") (3 "#ffffff" "#000000"))))
        (let ((manager (rowpaint-test-manager path '())))
          (true (search "setting" (rowpaint-test-manager-line manager :here 1)))
          (true (search "#ff0000" (rowpaint-test-manager-line manager :here 1)))
          (true (search "beside the file" (rowpaint-test-manager-line manager :here 3)))
          (true (search "#00ff00" (rowpaint-test-manager-line manager :here 3)))
          (true (search "none" (rowpaint-test-manager-line manager :here 2)))
          ;; each sample painted in its pair
          (true (find-if (lambda (sample) (equal (cddr sample) '("#ff0000" "#000000")))
                         (alexandria:hash-table-values (tuatara:buffer-local manager 'rowpaint::rowpaint-samples))))
          (tuatara.buffer:kill-buffer manager))))))

(define-test (rowpaint manager-sets-and-drops-a-file-pair)
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "n/set.log"))
           (n (merge-pathnames "n/" dir))
           (before (rowpaint-test-directory-state n)))
      (multiple-value-bind (manager state said)
          (rowpaint-test-manager path (list (lambda (manager) (rowpaint-test-manager-go manager :here 5))
                                            "C-c s # 7 7 7 7 7 7 RET # 8 0 8 0 8 0 RET"))
        (is equal '("#777777" . "#808080") (gethash 5 (rowpaint::rowpaint-state-pairs state)))
        (true (search "under 3:1" said) "~a" said)
        (true (search "this file" (rowpaint-test-manager-line manager :here 5)))
        (tuatara.buffer:kill-buffer manager))
      ;; dropped: the setting's stands again, kept in the journal
      (multiple-value-bind (manager state)
          (rowpaint-test-manager path (list (lambda (manager) (rowpaint-test-manager-go manager :here 5)) "C-c d"))
        (false (gethash 5 (rowpaint::rowpaint-state-pairs state)))
        (true (search "setting" (rowpaint-test-manager-line manager :here 5)))
        (tuatara.buffer:kill-buffer manager))
      (is equal before (rowpaint-test-directory-state n) "nothing written beside the file"))))

(define-test (rowpaint manager-lists-other-files-and-forgets-after-asking)
  (with-rowpaint-test (dir)
    (let ((one (rowpaint-test-file dir "o/one.log"))
          (two (rowpaint-test-file dir "o/two.log" (concatenate 'string *rowpaint-sample* "two"))))
      (multiple-value-bind (buffer state) (rowpaint-test-visit two)
        (rowpaint-test-give-pair buffer state 7 "#ffffff" "#0000cc")
        (rowpaint-test-paint buffer state '((0 "#ffffff" "#000000")))
        (tuatara.buffer:kill-buffer buffer))
      (let* ((sum (tuatara:octets-sha256 (tuatara:string-octets (concatenate 'string *rowpaint-sample* "two"))))
             (journal (rowpaint::rowpaint-journal-path sum)))
        (let ((manager (rowpaint-test-manager one '())))
          (let ((set (find sum (tuatara:buffer-local manager 'rowpaint::rowpaint-sets)
                           :key #'rowpaint::rowpaint-file-set-sum :test #'equal)))
            (true set)
            (is equal "two.log" (rowpaint::rowpaint-file-set-name set))
            (is equal two (rowpaint::rowpaint-file-set-path set))
            (true (search "two.log" (tuatara:buffer-string manager))))
          (true (search "#0000cc" (rowpaint-test-manager-line manager sum 7)))
          (tuatara.buffer:kill-buffer manager))
        ;; forgetting asks first: no leaves it, yes forgets it
        (let ((manager (rowpaint-test-manager one (list (lambda (manager) (rowpaint-test-manager-go manager sum 7))
                                                        "C-c k n o RET"))))
          (true (probe-file journal))
          (tuatara.buffer:kill-buffer manager))
        (let ((manager (rowpaint-test-manager one (list (lambda (manager) (rowpaint-test-manager-go manager sum 7))
                                                        "C-c k y e s RET"))))
          (false (probe-file journal))
          (tuatara.buffer:kill-buffer manager))))))

;;; Colours from outside, files looked at, and the editor's thread

(defun rowpaint-test-beside (dir name lines &key (text *rowpaint-sample*) (ends (string #\Newline)))
  "Write the file NAME in DIR holding TEXT and a file of colours beside it for it holding LINES (without line
ends), each line ended by ENDS; the file's path."
  (let ((path (rowpaint-test-file dir name text)))
    (rowpaint-test-file dir (concatenate 'string name ".rowpaint")
                        (format nil (concatenate 'string "~{~a" ends "~}")
                                (list* "# tuatara-rowpaint 1"
                                       (format nil "# sha256 ~a" (tuatara:octets-sha256 (tuatara:string-octets text)))
                                       lines)))
    path))

(define-test (rowpaint unreadable-pairs-from-beside-made-readable)
  ;; a file beside the file cannot hide a line: a pair under 3:1 keeps its ground, its text in the window's
  ;; text or ground colour, and that is said; a pair of your own stays as you chose it
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-beside dir "x/log.txt" (list (format nil "+~c12~c#101010~c#101010" #\Tab #\Tab #\Tab)
                                                            (format nil "+~c13~c#ffffff~c#000000" #\Tab #\Tab #\Tab)
                                                            (format nil "=~c4~c#202020~c#202020" #\Tab #\Tab #\Tab))))
          (said ""))
      (with-messages-said (messages)
        (multiple-value-bind (buffer state) (rowpaint-test-visit path)
          (let ((hidden (rowpaint-test-at state 11)))
            (is equal "#101010" (cdr hidden))
            (isnt equal "#101010" (car hidden))
            (true (>= (tuatara:contrast-ratio (car hidden) (cdr hidden)) 3)))
          (is equal '("#ffffff" . "#000000") (rowpaint-test-at state 12))
          (isnt equal "#202020" (car (gethash 4 (rowpaint::rowpaint-state-pairs state))))
          (is = 2 (rowpaint::rowpaint-state-readable state))
          ;; your own pair under 3:1 stays as you chose it
          (rowpaint-test-paint buffer state '((20 "#777777" "#808080")))
          (is equal '("#777777" . "#808080") (rowpaint-test-at state 20))
          (tuatara.buffer:kill-buffer buffer))
        (setf said (messages)))
      (true (search "2 pairs under 3:1 made readable" said) "~a" said)
      (true (search "log.txt.rowpaint beside the file" said) "~a" said))))

(define-test (rowpaint pairs-made-readable-in-the-theme-given)
  ;; made readable on a job's thread: the window's colours are those taken on the editor's thread, no face looked at
  (let ((pairs (make-hash-table)) (looked 0))
    (setf (gethash 1 pairs) (cons "#101010" "#101010"))
    (sb-int:encapsulate 'tuatara:face-attribute 'counted
                        (lambda (function &rest arguments) (incf looked) (apply function arguments)))
    (unwind-protect
         (is = 1 (rowpaint::rowpaint-make-readable (rowpaint::make-rowpaint-colours) pairs
                                                   (cons "#000000" "#ffffff")))
      (sb-int:unencapsulate 'tuatara:face-attribute 'counted))
    (is equal '("#ffffff" . "#101010") (gethash 1 pairs))
    (is = 0 looked)))

(define-test (rowpaint closed-file-change-asked-about-at-exit)
  ;; a pair change of a file not open is work quitting asks about before it stops it
  (with-rowpaint-test (dir)
    (let* ((text (concatenate 'string *rowpaint-sample* "exit"))
           (closed (rowpaint-test-file dir "x/closed.log" text))
           (sum (tuatara:octets-sha256 (tuatara:string-octets text)))
           (asked '()))
      (multiple-value-bind (buffer state) (rowpaint-test-visit closed)
        (rowpaint-test-paint buffer state '((0 "#ff0000" nil)))
        (tuatara.buffer:kill-buffer buffer))
      (sb-int:encapsulate 'tuatara:work-later 'at-exit
                          (lambda (function buffer words work then &rest keys)
                            (when (string= words "changing the pairs of a file")
                              (push (getf keys :at-exit :quiet) asked))
                            (apply function buffer words work then keys)))
      (unwind-protect
           (let ((set (rowpaint::make-rowpaint-file-set :sum sum :name "closed.log" :path closed :size (length text)))
                 (manager (tuatara:buffer-in-mode "*Rowpaint*" 'rowpaint::rowpaint-manager-mode)))
             (rowpaint::rowpaint-manager-change-kept manager set '(4) (constantly '("#444444")))
             (rowpaint-test-settle (lambda () (null (gethash sum rowpaint::*rowpaint-kept-changes*))))
             (tuatara.buffer:kill-buffer manager))
        (sb-int:unencapsulate 'tuatara:work-later 'at-exit))
      (is equal '(:stop) asked))))

(define-test (rowpaint piece-on-a-painted-line-made-readable)
  ;; colours from outside: text painted black with no ground of its own on a line of a black ground is black on
  ;; black, though each pair alone reads; it is given a ground of its own and reads, another piece left as it is
  (multiple-value-bind (colours bad pairs)
      (rowpaint::rowpaint-replay (list (format nil "+~c1~c-~c#000000" #\Tab #\Tab #\Tab)
                                       (format nil "+~c1:1-1:4~c#000000~c-" #\Tab #\Tab #\Tab)
                                       (format nil "+~c3:1-3:4~c#000000~c-" #\Tab #\Tab #\Tab)))
    (is = 0 bad)
    (is = 2 (rowpaint::rowpaint-make-readable colours pairs '("#000000" . "#ffffff")) "the line's pair and the piece")
    (let ((shown (rowpaint::rowpaint-shown-pairs colours #((0 . 2)) #())))
      (true (every (lambda (pair)
                     (let ((fg (or (car pair) "#000000")) (bg (or (cdr pair) "#ffffff")))
                       (>= (tuatara:contrast-ratio fg bg) rowpaint::*rowpaint-least-contrast*)))
                   shown)
            "~s" shown))
    (is equal '(("#000000")) (mapcar #'third (remove 0 (rowpaint-test-pieces colours) :key #'caar))
        "the piece on an unpainted line as it was")))

(define-test (rowpaint piece-left-alike-not-counted-readable)
  ;; with no ground in the theme, a piece leaving out its ground on a line of the same colour cannot be given one:
  ;; left as it is and not counted as made readable
  (multiple-value-bind (colours bad pairs)
      (rowpaint::rowpaint-replay (list (format nil "+~c1~c#ffffff~c#000000" #\Tab #\Tab #\Tab)
                                       (format nil "+~c1:1-1:4~c#000000~c-" #\Tab #\Tab #\Tab)))
    (is = 0 bad)
    (is = 0 (rowpaint::rowpaint-make-readable colours pairs '("#000000")))
    (is equal '(("#000000")) (mapcar #'third (rowpaint-test-pieces colours)))))

(define-test (rowpaint shown-pairs-of-the-lines-asked-alone)
  ;; text painted over lines 1 to 100 and a ground on line 51: the pairs of line 6 alone leave line 51's out
  (let ((colours (rowpaint::make-rowpaint-colours)))
    (rowpaint::rowpaint-change-runs colours '(50) (constantly '(nil . "#000000")))
    (rowpaint::rowpaint-change-runs colours '() (constantly '("#111111"))
                                    (vector (cons 0 (rowpaint::rowpaint-position 99 3))))
    (is equal '(("#111111")) (rowpaint::rowpaint-shown-pairs colours #((5 . 5)) #()))))

(define-test (rowpaint many-colours-from-beside-rounded)
  ;; a file beside the file in thousands of colours is shown in the terminal's 4,096, so that it makes no more
  ;; faces than that; one in few colours is shown as written
  (with-rowpaint-test (dir)
    (let* ((count 3000)
           (text (format nil "~{line ~d~%~}" (loop for i below count collect i)))
           (path (rowpaint-test-beside dir "many/many.log"
                                       (loop for i below count
                                             collect (format nil "+~c~d~c#ffffff~c#~6,'0x" #\Tab (1+ i) #\Tab #\Tab
                                                             (+ #x406080 (* i 7))))
                                       :text text))
           (said ""))
      (with-messages-said (messages)
        (multiple-value-bind (buffer state) (rowpaint-test-visit path)
          ;; the grounds, which making a pair readable leaves
          (let ((colours (remove-duplicates (mapcar #'cdr (rowpaint::rowpaint-pairs-painted
                                                           (rowpaint::rowpaint-state-colours state)))
                                            :test #'equal)))
            (is = count (rowpaint::rowpaint-painted-count (rowpaint::rowpaint-state-colours state)))
            (true (<= (length colours) 200) "~:d colours" (length colours))
            (true (every (lambda (colour) (every (lambda (c) (zerop (mod c 17))) (tuatara:colour-components colour)))
                         colours)
                  "~s" (subseq colours 0 (min 5 (length colours)))))
          (tuatara.buffer:kill-buffer buffer))
        (setf said (messages)))
      (true (search "its colours rounded to 4,096" said) "~a" said)))
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-beside dir "few/few.log"
                                      (list (format nil "+~c2~c#123456~c#fedcba" #\Tab #\Tab #\Tab)))))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (is equal '("#123456" . "#fedcba") (rowpaint-test-at state 1))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint unreadable-pairs-read-in-made-readable)
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "in/a.log"))
           (from (rowpaint-test-beside dir "elsewhere/a.log"
                                       (list (format nil "+~c2~c#333333~c#333333" #\Tab #\Tab #\Tab)))))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (let ((words (rowpaint-test-import buffer state (concatenate 'string from ".rowpaint"))))
          (true (search "1 pair under 3:1 made readable" words) "~a" words)
          (is = 1 (rowpaint::rowpaint-state-readable state))
          (is equal "#333333" (cdr (rowpaint-test-at state 1)))
          (isnt equal "#333333" (car (rowpaint-test-at state 1))))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint summed-only-when-it-may-have-colours)
  ;; a file with nothing beside it and no colours kept is not read to sum it till a command asks
  (with-rowpaint-test (dir)
    (let ((plain (rowpaint-test-file dir "plain/big.log")) (summed 0))
      (sb-int:encapsulate 'tuatara:file-sha256 'counted
                          (lambda (function &rest arguments) (incf summed) (apply function arguments)))
      (unwind-protect
           (let* ((buffer (tuatara.io:visit-file plain))
                  (state (rowpaint::rowpaint-current-state buffer)))
             (rowpaint-test-settle (lambda () (member (rowpaint::rowpaint-state-status state) '(:idle :ready :none))))
             (is eq :idle (rowpaint::rowpaint-state-status state))
             (is = 0 summed "not read")
             ;; the first command sums it
             (false (tuatara.command:with-buffer-current (buffer) (rowpaint::rowpaint-ready-state buffer)))
             (rowpaint-test-settle (lambda () (eq :ready (rowpaint::rowpaint-state-status state))))
             (is = 1 summed)
             (rowpaint-test-paint buffer state '((0 "#ffffff" "#000000")))
             (tuatara.buffer:kill-buffer buffer)
             ;; colours kept for this path and size: summed of itself the next time
             (let* ((buffer (tuatara.io:visit-file plain))
                    (state (rowpaint::rowpaint-current-state buffer)))
               (rowpaint-test-settle (lambda () (member (rowpaint::rowpaint-state-status state) '(:idle :ready :none))))
               (is eq :ready (rowpaint::rowpaint-state-status state))
               (tuatara.buffer:kill-buffer buffer)))
        (sb-int:unencapsulate 'tuatara:file-sha256 'counted))
      ;; a file of colours beside it: summed of itself
      (let* ((buffer (tuatara.io:visit-file (rowpaint-test-beside dir "b/c.log" '() :text (format nil "c~%"))))
             (state (rowpaint::rowpaint-current-state buffer)))
        (rowpaint-test-settle (lambda () (member (rowpaint::rowpaint-state-status state) '(:idle :ready :none))))
        (is eq :ready (rowpaint::rowpaint-state-status state))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint beside-colours-kept-when-the-first-write-fails)
  ;; the first change after colours from beside the file fails (its journal held by another session): the next
  ;; one writes them all, so none is lost
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-beside dir "f/f.log" (list (format nil "+~c3~c#ffffff~c#aa0000" #\Tab #\Tab #\Tab)))))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (let ((journal (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum state))))
          (tuatara.io:call-with-state-lock
           journal (lambda ()
                     (let ((tuatara.defaults::*state-journal-lock-wait* 0.2))
                       (rowpaint-test-change buffer state '((5 "#000000" "#ffffff")))
                       (rowpaint-test-settle (lambda () (tuatara:state-journal-settled journal))))))
          (rowpaint-test-paint buffer state '((7 "#000000" "#00ff00")))
          (tuatara.buffer:kill-buffer buffer)))
      (is equal '((2 "#ffffff" "#aa0000") (5 "#000000" "#ffffff") (7 "#000000" "#00ff00"))
          (rowpaint-test-colours path)))))

(define-test (rowpaint beside-colours-kept-when-a-change-follows-a-failed-write-at-once)
  ;; the first write after colours from beside the file fails, and the next change is asked for before that
  ;; failure is taken in: it writes them all, so none is lost
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-beside dir "g/g.log" (list (format nil "+~c3~c#ffffff~c#aa0000" #\Tab #\Tab #\Tab)))))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (let ((journal (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum state))))
          (tuatara.io:call-with-state-lock
           journal (lambda ()
                     (let ((tuatara.defaults::*state-journal-lock-wait* 0.2))
                       (rowpaint-test-change buffer state '((5 "#000000" "#ffffff")))
                       (loop repeat 500 while (some #'tuatara.runtime:job-running-p (tuatara.runtime:jobs-of buffer))
                             do (sleep 0.01)))))
          (rowpaint-test-paint buffer state '((7 "#000000" "#00ff00")))
          (tuatara.buffer:kill-buffer buffer)))
      (is equal '((2 "#ffffff" "#aa0000") (5 "#000000" "#ffffff") (7 "#000000" "#00ff00"))
          (rowpaint-test-colours path)))))

(define-test (rowpaint failed-read-said-and-not-stuck)
  ;; colours that cannot be read leave the file marked so, with why, never waiting for ever
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-beside dir "r/r.log" '())))
      (sb-int:encapsulate 'rowpaint::rowpaint-read-colours 'failing
                          (lambda (function &rest arguments) (declare (ignore function arguments)) (error "disk gone")))
      (unwind-protect
           (multiple-value-bind (buffer state) (rowpaint-test-visit path)
             (is eq :none (rowpaint::rowpaint-state-status state))
             (true (search "disk gone" (rowpaint::rowpaint-state-why state)) "~a" (rowpaint::rowpaint-state-why state))
             (tuatara.buffer:kill-buffer buffer))
        (sb-int:unencapsulate 'rowpaint::rowpaint-read-colours 'failing)))))

(define-test (rowpaint beside-file-crlf-link-fifo-directory)
  (with-rowpaint-test (dir)
    ;; saved with carriage returns: read
    (multiple-value-bind (buffer state)
        (rowpaint-test-visit (rowpaint-test-beside dir "w/win.log"
                                                   (list (format nil "+~c1~c#ffffff~c#000000" #\Tab #\Tab #\Tab))
                                                   :ends (coerce '(#\Return #\Newline) 'string)))
      (is equal '("#ffffff" . "#000000") (rowpaint-test-at state 0))
      (tuatara.buffer:kill-buffer buffer))
    ;; a link, a FIFO, a directory: not read, said
    (let ((target (rowpaint-test-file dir "secret" (format nil "# tuatara-rowpaint 1~%"))))
      (flet ((beside-made (name make)
               (let ((path (rowpaint-test-file dir name)))
                 (funcall make (concatenate 'string path ".rowpaint"))
                 (multiple-value-bind (buffer state) (rowpaint-test-visit path)
                   (prog1 (list (rowpaint::rowpaint-painted-count (rowpaint::rowpaint-state-colours state))
                                (rowpaint::rowpaint-state-note state))
                     (tuatara.buffer:kill-buffer buffer))))))
        (destructuring-bind (count note) (beside-made "l/link.log" (lambda (at) (sb-posix:symlink target at)))
          (is = 0 count)
          (true (search "symbolic link" (or note "")) "~a" note))
        (destructuring-bind (count note) (beside-made "p/pipe.log" (lambda (at) (sb-posix:mkfifo at #o600)))
          (is = 0 count)
          (true (search "not a regular file" (or note "")) "~a" note))
        (destructuring-bind (count note)
            (beside-made "d/dir.log" (lambda (at) (ensure-directories-exist (concatenate 'string at "/"))))
          (is = 0 count)
          (true (search "not a regular file" (or note "")) "~a" note))))))

(define-test (rowpaint export-refused-in-evidence-alone)
  ;; a file of colours may be written beside the file it is about, and read back from there; a directory set as
  ;; evidence is refused, nothing written in it
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "e/e.log"))
           (evidence (namestring (ensure-directories-exist (merge-pathnames "ev/" dir))))
           (was tuatara-user:*evidence-directories*))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((0 "#ffffff" "#000000")))
        (true (search "Written to" (rowpaint-test-export (concatenate 'string path ".rowpaint") state)))
        ;; set, not bound: the file is written on a thread of its own
        (setf tuatara-user:*evidence-directories* (list evidence))
        (unwind-protect
             (true (search "nothing written" (rowpaint-test-export (concatenate 'string evidence "colours") state)))
          (setf tuatara-user:*evidence-directories* was))
        (is equal '() (tuatara.io:directory-entries evidence))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint only-a-files-own-text)
  ;; a view made from a file, or its octets in hex, is not the file's lines: no colours, and why said
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "v/doc.txt")) (said ""))
      (with-test-buffer (view "*a view*" :text "made from the file" :file path)
        (with-messages-said (messages)
          (false (rowpaint::rowpaint-ready-state view))
          (setf said (messages)))
        (true (search "view made from its file" said) "~a" said)
        (is eq :none (rowpaint::rowpaint-state-status (rowpaint::rowpaint-state view)))))))

(define-test (rowpaint file-changed-since-read-not-summed)
  ;; another program changed the file after it was opened: its sum is not taken for the buffer's text
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "c/changed.log"))
           (buffer (tuatara.io:visit-file path)))
      (alexandria:write-string-into-file "changed by another program" path :if-exists :supersede)
      (let ((state (rowpaint-test-ready buffer)))
        (is eq :none (rowpaint::rowpaint-state-status state))
        (true (search "changed on disk" (rowpaint::rowpaint-state-why state)) "~a"
              (rowpaint::rowpaint-state-why state)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (rowpaint looked-at-again-once-it-visits-a-file)
  ;; a buffer marked as having no file is looked at again once it visits one
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "n/new.log")))
      (with-test-buffer (b "*new*" :text *rowpaint-sample*)
        (is eq :none (rowpaint::rowpaint-state-status (rowpaint::rowpaint-current-state b)))
        (setf (tuatara.buffer:buffer-file b) (pathname path)
              (tuatara.io:buffer-file-stamp b) (tuatara.io:path-stamp path))
        (let ((state (rowpaint::rowpaint-current-state b)))
          (isnt eq :none (rowpaint::rowpaint-state-status state))
          (rowpaint-test-settle (lambda () (member (rowpaint::rowpaint-state-status state) '(:idle :ready :none))))
          (true (member (rowpaint::rowpaint-state-status state) '(:idle :ready))))))))

(define-test (rowpaint nothing-on-the-editor-thread-touches-files)
  ;; looking at a file, keeping a change and drawing touch no file on the thread that asks: a mount that no
  ;; longer answers never holds the editor up
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-beside dir "t/t.log" (list (format nil "+~c1~c#ffffff~c#000000" #\Tab #\Tab #\Tab))))
          (here sb-thread:*current-thread*) (touched '()))
      (let ((buffer (tuatara.io:visit-file path)))
        (dolist (name '(tuatara.io:path-stamp tuatara.io:open-for-reading tuatara:file-text))
          (let ((name name))
            (sb-int:encapsulate name 'thread
                                (lambda (function &rest arguments)
                                  (when (eq sb-thread:*current-thread* here) (push name touched))
                                  (apply function arguments)))))
        (unwind-protect
             (let ((state (rowpaint::rowpaint-current-state buffer)))
               (rowpaint-test-settle (lambda () (member (rowpaint::rowpaint-state-status state) '(:ready :none))))
               (is eq :ready (rowpaint::rowpaint-state-status state))
               (rowpaint-test-paint buffer state '((4 "#000000" "#ffffff"))))
          (dolist (name '(tuatara.io:path-stamp tuatara.io:open-for-reading tuatara:file-text))
            (sb-int:unencapsulate name 'thread)))
        (false touched "~s on the editor's thread" touched)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint manager-counts-off-the-editor-thread)
  ;; drawing the manager reads no journal: the journals are read in the background and the counts come with the
  ;; colours, so a file of many painted lines costs the editor no more than one of few
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "m/many.log")) (counted '()) (here sb-thread:*current-thread*))
      (dolist (name '(rowpaint::rowpaint-replay-journal))
        (let ((name name))
          (sb-int:encapsulate name 'thread (lambda (function &rest arguments)
                                             (when (eq sb-thread:*current-thread* here) (push name counted))
                                             (apply function arguments)))))
      (unwind-protect
           (multiple-value-bind (manager state)
               (rowpaint-test-manager path (list #'rowpaint::rowpaint-manager-render))
             (true (rowpaint::rowpaint-state-colours state))
             (tuatara.buffer:kill-buffer manager))
        (dolist (name '(rowpaint::rowpaint-replay-journal))
          (sb-int:unencapsulate name 'thread)))
      (false counted "~s counted on the editor's thread" counted))))

(define-test (rowpaint export-is-the-colours-when-it-began)
  ;; lines painted while an export is being written are no part of it, and it holds no line half made
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "x/exported.log" (format nil "~{l~d~%~}" (loop for i below 3000 collect i))))
           (out (namestring (merge-pathnames "out/exported" dir))))
      (ensure-directories-exist out)
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state (loop for i below 1000 collect (list i "#ffffff" "#000000")))
        ;; the export's text made a moment later, as on a busy machine
        (sb-int:encapsulate 'rowpaint::rowpaint-file-text 'late
                            (lambda (function &rest arguments) (sleep 0.3) (apply function arguments)))
        (unwind-protect
             (progn (rowpaint::rowpaint-export-later buffer state out)
                    (rowpaint-test-change buffer state (loop for i from 1000 below 2000
                                                               collect (list i "#000000" "#ffffff")))
                    (rowpaint-test-settle))
          (sb-int:unencapsulate 'rowpaint::rowpaint-file-text 'late))
        (rowpaint-test-settle (lambda () (tuatara:state-journal-settled
                                          (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum state)))))
        (multiple-value-bind (sum colours bad) (rowpaint::rowpaint-read-file out)
          (true sum)
          (is = 0 bad)
          (is = 1000 (rowpaint::rowpaint-painted-count colours)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint heading-alone-said-in-words)
  (with-rowpaint-test (dir)
    (multiple-value-bind (sum words)
        (rowpaint::rowpaint-read-file
         (rowpaint-test-file dir "h.rowpaint" (format nil "# tuatara-rowpaint 1~%+	1	-	#000000~%")))
      (false sum)
      (true (stringp words) "~s" words))))

;;; The manager kept current

(defun rowpaint-test-listed (manager path)
  "The heading of the section MANAGER has for the file at PATH among the files whose colours are kept, with the
line under it, or NIL."
  (let* ((lines (uiop:split-string (tuatara:buffer-string manager) :separator '(#\Newline)))
         (heading (format nil " ~a (" (file-namestring path)))
         (detail (format nil "~a, " (tuatara:abbreviated-path path))))
    (loop for (line next after) on lines
          when (and next (search heading line) (search detail (format nil "~a, " next)))
            return (format nil "~a ~a ~a" line next after))))

(defun rowpaint-test-journal-shape (sum path)
  "Journal lines for the file at PATH, whose sum is SUM, in the shape a session leaves them: lines painted, an @
line, more painted and cleared, the first painted line cleared last of all, an @ line after each write; they
paint nothing in the end."
  (let ((meta (lambda (time) (format nil "@~cfile~c~a~c~a~c~d~c~a~c~d" #\Tab #\Tab (file-namestring path) #\Tab path
                                     #\Tab (length *rowpaint-sample*) #\Tab sum #\Tab time))))
    (append (list (format nil "+~c13~c#ff0000~c#001100" #\Tab #\Tab #\Tab) (funcall meta 4005908663))
            (loop for line from 15 to 18 collect (format nil "+~c~d~c#000000~c#ff0000" #\Tab line #\Tab #\Tab))
            (loop for line from 15 to 18 collect (format nil "-~c~d" #\Tab line))
            (list (funcall meta 4005908818) (format nil "-~c13" #\Tab) (funcall meta 4005923950)))))

(define-test (rowpaint manager-lists-no-file-whose-journal-paints-nothing)
  ;; a journal whose lines clear all they paint, kept as a session leaves it, lists no file
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "j/cleared.log")) (sum (rowpaint-test-sum))
           (other (rowpaint-test-file dir "j/other.log" "other"))
           (journal (rowpaint::rowpaint-journal-path sum)))
      (tuatara:state-journal-append journal (rowpaint-test-journal-shape sum path))
      (is = 0 (rowpaint::rowpaint-painted-count (rowpaint::rowpaint-replay (tuatara:state-journal-lines journal))))
      (let ((manager (rowpaint-test-manager other '())))
        (false (rowpaint-test-listed manager path) "~a" (rowpaint-test-listed manager path))
        (tuatara.buffer:kill-buffer manager)))))

(defmacro with-rowpaint-manager-open ((manager file path &key (painted ''((12 "#ffffff" "#000000")))) &body body)
  "Run BODY with MANAGER the rowpaint manager opened from FILE, the buffer visiting PATH, once PAINTED, changes
of its colours, are kept; BODY runs in the editor, MANAGER still open, no command run in it."
  `(let ((,file nil))
     (rowpaint-test-manager ,path
                            (list (lambda (,manager)
                                    (declare (ignorable ,manager))
                                    ,@body))
                            :before (lambda (buffer)
                                      (setf ,file buffer)
                                      (rowpaint-test-paint buffer (rowpaint::rowpaint-state buffer) ,painted)))))

(define-test (rowpaint manager-kept-current-as-lines-are-cleared)
  ;; the manager left open is drawn again as the file's lines are cleared in its own buffer
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "k/cleared.log")) (before nil) (after nil) (row nil))
      (let ((manager (with-rowpaint-manager-open (manager file path)
                       (setf before (rowpaint-test-listed manager path))
                       (rowpaint-test-manager-go manager :here 4)
                       (setf row (tuatara:buffer-point manager))
                       (let ((state (rowpaint::rowpaint-state file)))
                         (rowpaint-test-paint file state '((12))))
                       (setf after (rowpaint-test-listed manager path)))))
        (true (search "1 painted line" before) "~a" before)
        (false after "~a" after)
        (is = row (tuatara:buffer-point manager) "point on the same row")
        (tuatara.buffer:kill-buffer manager)))))

(define-test (rowpaint manager-kept-current-as-lines-are-painted)
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "k/painted.log")) (before nil) (after nil))
      (let ((manager (with-rowpaint-manager-open (manager file path :painted '())
                       (setf before (rowpaint-test-listed manager path))
                       (let ((state (rowpaint::rowpaint-state file)))
                         (rowpaint-test-paint file state '((3 "#ffffff" "#000000") (4 "#ffffff" "#000000"))))
                       (setf after (rowpaint-test-listed manager path)))))
        (false before "~a" before)
        (true (search "2 painted lines" after) "~a" after)
        (tuatara.buffer:kill-buffer manager)))))

(define-test (rowpaint manager-kept-current-as-colours-are-read-in)
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "k/read.log"))
          (from (rowpaint-test-beside dir "elsewhere/read.log"
                                      (list (format nil "+~c2~c#ffffff~c#000000" #\Tab #\Tab #\Tab)
                                            (format nil "+~c3~c#ffffff~c#000000" #\Tab #\Tab #\Tab)
                                            (format nil "+~c4~c#ffffff~c#000000" #\Tab #\Tab #\Tab))))
          (after nil))
      (let ((manager (with-rowpaint-manager-open (manager file path)
                       (rowpaint::rowpaint-import-later file (rowpaint::rowpaint-state file)
                                                        (concatenate 'string from ".rowpaint"))
                       (rowpaint-test-settle)
                       (setf after (rowpaint-test-listed manager path)))))
        (true (search "4 painted lines" after) "~a" after)
        (tuatara.buffer:kill-buffer manager)))))

(define-test (rowpaint manager-opened-again-lists-no-file-cleared)
  ;; the manager closed, the file's lines cleared, the manager opened again: the file is no longer listed
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "k/again.log")))
      (flet ((change (changes)
               (multiple-value-bind (buffer state) (rowpaint-test-visit path)
                 (rowpaint-test-paint buffer state changes)
                 (tuatara.buffer:kill-buffer buffer))))
        (change '((5 "#ffffff" "#000000")))
        (let ((manager (rowpaint-test-manager path '())))
          (true (rowpaint-test-listed manager path))
          (tuatara.buffer:kill-buffer manager))
        (change '((5)))
        (let ((manager (rowpaint-test-manager path '())))
          (false (rowpaint-test-listed manager path) "~a" (rowpaint-test-listed manager path))
          (tuatara.buffer:kill-buffer manager))))))

(define-test (rowpaint manager-read-again-by-hand)
  ;; r reads the state directory again: colours kept by another session meanwhile are listed
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "r/here.log"))
           (elsewhere (rowpaint-test-file dir "r/elsewhere.log" "elsewhere"))
           (sum (tuatara:octets-sha256 (tuatara:string-octets "elsewhere")))
           (before nil))
      (let ((manager (rowpaint-test-manager
                      path (list (lambda (manager)
                                   (setf before (rowpaint-test-listed manager elsewhere))
                                   (tuatara:state-journal-append
                                    (rowpaint::rowpaint-journal-path sum)
                                    (list (format nil "+~c1~c#ffffff~c#000000" #\Tab #\Tab #\Tab)
                                          (rowpaint::rowpaint-meta-line elsewhere 9 sum))))
                                 "r"))))
        (false before "~a" before)
        (true (rowpaint-test-listed manager elsewhere) "~a" (tuatara:buffer-string manager))
        (tuatara.buffer:kill-buffer manager)))))

;;; Work on the colours in turn

(define-test (rowpaint large-paint-clear-and-list-off-the-editor-thread)
  ;; 200,000 lines painted, listed and cleared by their keys: the journal's lines are made and the painted lines
  ;; found in the background, and the list shows the first of them alone, so the editor never waits on them all
  (with-rowpaint-test (dir)
    (let* ((count 200000)
           (path (rowpaint-test-file dir "large/large.log" (format nil "~{line ~d~%~}" (loop for i below count
                                                                                            collect i))))
           (here nil) (made 0) (texts 0) (painted 0) (heading "") (left nil))
      (dolist (name '(rowpaint::rowpaint-runs-line tuatara:buffer-string))
        (let ((name name))
          (sb-int:encapsulate name 'thread
                              (lambda (function &rest arguments)
                                (when (eq sb-thread:*current-thread* here)
                                  (if (eq name 'tuatara:buffer-string) (incf texts) (incf made)))
                                (apply function arguments)))))
      (unwind-protect
           (let ((state (rowpaint-test-keys
                         path (list "C-c P 1" (lambda () (rowpaint-test-settle))
                                    (lambda () (setf painted (rowpaint::rowpaint-painted-count
                                                              (rowpaint::rowpaint-state-colours
                                                               (rowpaint::rowpaint-state (tuatara:current-buffer))))))
                                    "C-c P l" (lambda () (rowpaint-test-settle))
                                    (lambda () (setf heading (tuatara.buffer:buffer-string (tuatara:current-buffer))))
                                    "q" "C-c P C" "y" (lambda () (rowpaint-test-settle)))
                         :before (lambda (buffer)
                                   (setf here sb-thread:*current-thread*)
                                   (rowpaint-test-settle (lambda () (tuatara:buffer-known-line-number
                                                                     buffer (1- (tuatara:buffer-size buffer)))))
                                   (rowpaint-test-select buffer 0 (1- count))))))
             (setf left (rowpaint::rowpaint-painted-count (rowpaint::rowpaint-state-colours state))))
        (dolist (name '(rowpaint::rowpaint-runs-line tuatara:buffer-string))
          (sb-int:unencapsulate name 'thread)))
      (is = count painted)
      (true (search (format nil "the first ~:d shown" rowpaint::*rowpaint-list-most*) heading)
            "~a" (subseq heading 0 (min 200 (length heading))))
      (is = 0 left)
      (true (< made 1000) "~:d journal lines made on the editor's thread" made)
      ;; a list this large shows its first rows while the whole is made, their cells asked for each
      (true (<= texts (+ rowpaint::*rowpaint-list-most* tuatara.defaults::*table-list-head*))
            "~:d lines' text read on the editor's thread" texts))))

(define-test (rowpaint change-redone-first-after-colours-replaced)
  ;; the colours replaced while a large change runs: it is made again on them before a change asked after it
  (with-rowpaint-test (dir)
    (let* ((count 30000)
           (path (rowpaint-test-file dir "r/r.log" (format nil "~{line ~d~%~}" (loop for i below count collect i))))
           ;; a change of any range made in the background
           (rowpaint::*rowpaint-now-most* 0))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint::rowpaint-change buffer state (list (cons 0 (1- count))) (constantly '("#111111" . "#eeeeee")))
        (is eq t (rowpaint::rowpaint-state-busy state))
        (setf (rowpaint::rowpaint-state-colours state) (rowpaint::make-rowpaint-colours))
        (rowpaint::rowpaint-change buffer state (list 5) (constantly '("#222222" . "#dddddd")))
        (rowpaint-test-paint buffer state '())
        (is equal '("#222222" . "#dddddd") (rowpaint-test-at state 5))
        (is equal '("#111111" . "#eeeeee") (rowpaint-test-at state 6))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint import-waits-its-turn)
  ;; colours read in while a large change runs, then a line painted: each in the order asked, on screen and in
  ;; the journal alike, none lost
  (with-rowpaint-test (dir)
    (let* ((count 30000)
           (text (format nil "~{line ~d~%~}" (loop for i below count collect i)))
           (path (rowpaint-test-file dir "t/t.log" text))
           (from (rowpaint-test-file dir "t/in.rowpaint"
                                     (format nil "# tuatara-rowpaint 1~%# sha256 ~a~%+~c3~c#00ff00~c#000000~%~
                                                  +~c6~c#00ff00~c#000000~%"
                                             (tuatara:octets-sha256 (tuatara:string-octets text))
                                             #\Tab #\Tab #\Tab #\Tab #\Tab #\Tab)))
           (expected '((0 "#111111" . "#eeeeee") (2 "#00ff00" . "#000000") (5 "#222222" . "#dddddd")
                       (7 "#111111" . "#eeeeee")))
           ;; the large change made in the background
           (rowpaint::*rowpaint-now-most* 0))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint::rowpaint-change buffer state (list (cons 0 (1- count))) (constantly '("#111111" . "#eeeeee")))
        (rowpaint::rowpaint-import-later buffer state from)
        (rowpaint::rowpaint-change buffer state (list 5) (constantly '("#222222" . "#dddddd")))
        (rowpaint-test-paint buffer state '())
        (rowpaint-test-paint buffer state '())
        (loop for (line . colours) in expected
              do (is equal colours (rowpaint-test-at state line) "line ~d" line))
        (tuatara.buffer:kill-buffer buffer))
      (let ((kept (rowpaint-test-colours path)))
        (loop for (line . colours) in expected
              do (is equal (list (car colours) (cdr colours)) (rest (assoc line kept)) "line ~d kept" line))))))

(define-test (rowpaint failed-step-leaves-the-next-to-run)
  ;; a piece of work on a file's colours that fails: the work asked after it still runs
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "e/e.log")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (setf (rowpaint::rowpaint-state-busy state) t)
        (rowpaint::rowpaint-in-turn state (lambda () (error "a step that fails")))
        (rowpaint::rowpaint-change buffer state (list 3) (constantly '("#ffffff" . "#000000")))
        (setf (rowpaint::rowpaint-state-busy state) nil)
        (ignore-errors (rowpaint::rowpaint-run-waiting state))
        (rowpaint-test-paint buffer state '())
        (is equal '("#ffffff" . "#000000") (rowpaint-test-at state 3))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint export-offered-beside-the-file)
  ;; the colours are offered beside the file to write out and read back, and where *copy-out-directory* says for
  ;; evidence
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "x/beside.log"))
           (here (tuatara.io:parent-path path))
           (downloads (namestring (ensure-directories-exist (merge-pathnames "downloads/" dir))))
           (offered '()))
      (sb-int:encapsulate 'tuatara:read-native-path 'offered
                          (lambda (function prompt &rest arguments)
                            (declare (ignore function prompt))
                            (push (getf arguments :initial) offered)
                            nil))
      (unwind-protect
           (with-environment-variable ("XDG_DOWNLOAD_DIR" downloads)
             (rowpaint-test-keys path (format nil "C-c P 1 M-x ~a RET M-x ~a RET"
                                             (rimu-typed "rowpaint-export") (rimu-typed "rowpaint-import")))
             (is equal (list (concatenate 'string here "beside.log.rowpaint") here) (reverse offered))
             (setf offered '())
             (let ((evidence tuatara-user:*evidence-directories*) (out tuatara-user:*copy-out-directory*))
               (setf tuatara-user:*evidence-directories* (list here) tuatara-user:*copy-out-directory* :downloads)
               (unwind-protect (rowpaint-test-keys path (format nil "M-x ~a RET" (rimu-typed "rowpaint-export")))
                 (setf tuatara-user:*evidence-directories* evidence tuatara-user:*copy-out-directory* out)))
             (is equal (list (concatenate 'string downloads "beside.log.rowpaint")) offered))
        (sb-int:unencapsulate 'tuatara:read-native-path 'offered)))))

(define-test (rowpaint paint-waits-for-the-sum)
  ;; a pair given before the file is summed is painted once its colours are read, not dropped
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "w/first.log")) (state nil) (said ""))
      (with-messages-said (messages)
        (run-keys (list (lambda ()
                          (let ((buffer (tuatara:current-buffer)))
                            (setf state (rowpaint::rowpaint-current-state buffer))
                            (rowpaint-test-settle (lambda () (member (rowpaint::rowpaint-state-status state)
                                                                     '(:idle :ready :none))))))
                        "C-c P 1"
                        (lambda ()
                          (rowpaint-test-settle (lambda () (eq :ready (rowpaint::rowpaint-state-status state)))))
                        (lambda () (rowpaint-test-settle (lambda () (tuatara:state-journal-settled
                                                                     (rowpaint::rowpaint-journal-path
                                                                      (rowpaint::rowpaint-state-sum state)))))))
                  :file path :width 120 :height 30)
        (setf said (messages)))
      (true (search "done once its colours are read" said) "~a" said)
      (true (rowpaint-test-at state 0) "~a" said))))

(define-test (rowpaint export-in-the-manager)
  ;; C-c e in the manager writes out the colours of the file the current line is in
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "g/managed.log"))
           (offered '()))
      (sb-int:encapsulate 'tuatara:read-native-path 'offered
                          (lambda (function prompt &rest arguments)
                            (declare (ignore function prompt))
                            (push (getf arguments :initial) offered)
                            nil))
      (unwind-protect
           (multiple-value-bind (manager state said)
               (rowpaint-test-manager path (list "C-c e")
                                      :before (lambda (buffer)
                                                (rowpaint-test-paint buffer (rowpaint::rowpaint-state buffer)
                                                                     '((0 "#ffffff" "#000000")))))
             (declare (ignore state))
             (is equal (list (concatenate 'string (tuatara.io:parent-path path) "managed.log.rowpaint")) offered
                 "~a" said)
             (tuatara.buffer:kill-buffer manager))
        (sb-int:unencapsulate 'tuatara:read-native-path 'offered)))))

(define-test (rowpaint manager-says-a-file-is-gone)
  ;; a file whose colours are kept but which is no longer where it was is listed last, said to be gone
  (with-rowpaint-test (dir)
    (let ((gone (rowpaint-test-file dir "n/aaa-gone.log"))
          (here (rowpaint-test-file dir "n/here.log" (format nil "here~%"))))
      (multiple-value-bind (buffer state) (rowpaint-test-visit gone)
        (rowpaint-test-paint buffer state '((0 "#ffffff" "#000000")))
        (tuatara.buffer:kill-buffer buffer))
      (delete-file gone)
      (multiple-value-bind (manager state said)
          (rowpaint-test-manager here '()
                                 :before (lambda (buffer)
                                           (rowpaint-test-paint buffer (rowpaint::rowpaint-state buffer)
                                                                '((0 "#000000" "#ffffff")))))
        (declare (ignore state said))
        (let* ((text (tuatara.buffer:buffer-string manager))
               (gone-at (search "aaa-gone.log (" text))
               (here-at (search "here.log (" text)))
          (true (and gone-at here-at (< here-at gone-at)) "~a" text)
          (true (search "not there now" text :start2 (or gone-at 0)) "~a" text))
        (tuatara.buffer:kill-buffer manager)))))

(define-test (rowpaint manager-drawn-once-its-file-is-killed)
  ;; the manager of a file whose buffer is killed draws again, the file at hand none
  (with-rowpaint-test (dir)
    (let ((manager (rowpaint-test-manager (rowpaint-test-file dir "killed/here.log") '())))
      (tuatara.buffer:kill-buffer (tuatara:buffer-local manager 'rowpaint::rowpaint-file))
      (rowpaint::rowpaint-manager-render manager)
      (true (search "This file: none" (tuatara.buffer:buffer-string manager)) "~a"
            (tuatara.buffer:buffer-string manager))
      (tuatara.buffer:kill-buffer manager))))

(define-test (rowpaint short-path-keeps-a-directory-that-fits-exactly)
  (is string= "/…/bbbb/cccc/f.csv" (rowpaint::rowpaint-short-path "/aaaa/bbbb/cccc/f.csv" 18))
  (is string= "/…/cccc/f.csv" (rowpaint::rowpaint-short-path "/aaaa/bbbb/cccc/f.csv" 17)))

(define-test (rowpaint manager-targets-in-step-with-their-number)
  ;; the pairs a manager's command acts on, each once: four times the pairs take about four times as long
  (let ((manager (tuatara:buffer-in-mode "*rowpaint targets test*" 'rowpaint::rowpaint-manager-mode)))
    (unwind-protect
         (flet ((seconds (count)
                  (let ((keys (loop for k below count
                                    collect (list (format nil "~64,'0d" (floor k 2)) (1+ (mod k 9))))))
                    (rowpaint-test-least-seconds (lambda () (rowpaint::rowpaint-manager-targets manager keys))))))
           (let ((small (seconds 2000)) (large (seconds 8000)))
             (format t "~&rowpaint targets of 2,000 pairs ~,3fs, of 8,000 ~,3fs~%" small large)
             (true (< large (* 8 (max small 1/1000))) "~,3fs for 8,000 pairs, ~,3fs for 2,000" large small)))
      (tuatara.buffer:kill-buffer manager))))

(define-test (rowpaint pairs-file-counts-its-own-lines-passed-over)
  ;; a file of pairs alone that also paints: the painting line is one line passed over, however many it names
  (with-rowpaint-test (dir)
    (let* ((pairs (let ((table (make-hash-table))) (setf (gethash 1 table) '("#ffffff" . "#000000")) table))
           (path (rowpaint-test-file dir "pairs-bad/pairs.rowpaint"
                                     (format nil "~a+~c1-1000~c#ff0000~c-~%" (rowpaint::rowpaint-pairs-text pairs)
                                             #\Tab #\Tab #\Tab))))
      (multiple-value-bind (kind colours bad) (rowpaint::rowpaint-read-file path)
        (declare (ignore colours))
        (is eq :pairs kind)
        (is = 1 bad)))))

(define-test (rowpaint colours-read-in-take-no-face-off-the-editor-thread)
  ;; reading a file of colours in looks up the window's colours on the editor's thread alone
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "theme-in/log.txt")) (out (namestring (merge-pathnames "theme-in/out" dir)))
          (here sb-thread:*current-thread*) (elsewhere 0))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
        (rowpaint-test-export out state)
        (sb-int:encapsulate 'tuatara:face-attribute 'thread
                            (lambda (function &rest arguments)
                              (unless (eq sb-thread:*current-thread* here) (incf elsewhere))
                              (apply function arguments)))
        (unwind-protect (rowpaint-test-import buffer state out)
          (sb-int:unencapsulate 'tuatara:face-attribute 'thread))
        (is = 0 elsewhere)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint list-reads-the-start-of-a-long-line-alone)
  ;; the list of painted lines shows the start of a line of four mebibytes without making it a string
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "long-line/long.log"
                                    (format nil "~a~%short~%" (make-string (* 4 1024 1024) :initial-element #\x)))))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((0 "#ffffff" "#000000")))
        (let ((list (tuatara:buffer-in-mode "*rowpaint long line test*" 'rowpaint::rowpaint-list-mode))
              (before (sb-ext:get-bytes-consed)))
          (rowpaint::rowpaint-list-render list buffer state
                                          (multiple-value-list (rowpaint::rowpaint-first-painted
                                                                (rowpaint::rowpaint-state-colours state) 10)))
          (let ((made (- (sb-ext:get-bytes-consed) before)))
            (true (< made (* 1024 1024)) "~:d octets made" made))
          (true (search "xxxxxxxx" (tuatara.buffer:buffer-string list)))
          (tuatara.buffer:kill-buffer list))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint colour-asked-for-with-its-details-beside)
  ;; the question is short; how a colour is written is said beside it
  (let ((asked '()))
    (sb-int:encapsulate 'tuatara:read-string 'asked
                        (lambda (function prompt &rest keys)
                          (declare (ignore function))
                          (push (cons prompt (getf keys :details)) asked)
                          ""))
    (unwind-protect (is eq nil (rowpaint::rowpaint-read-colour "Text colour"))
      (sb-int:unencapsulate 'tuatara:read-string 'asked))
    (is string= "Text colour: " (car (first asked)))
    (true (search "#RRGGBB" (or (cdr (first asked)) "")))))

(define-test (rowpaint change-puts-its-ranges-in-order-once)
  ;; a change of lines and pieces orders each once, for the change and for the pairs it shows
  (let ((colours (rowpaint::make-rowpaint-colours)))
    (multiple-value-bind (made calls)
        (counting-calls (rowpaint::rowpaint-ranges-in-order)
          (rowpaint::rowpaint-change-colours colours '((3 . 5) 1) (constantly '("#ffffff" . nil))
                                             (list (cons (rowpaint::rowpaint-position 8 0)
                                                         (rowpaint::rowpaint-position 8 4)))))
      (is = 4 (second made))
      (is = 2 calls))))

(define-test (rowpaint manager-dims-a-file-not-there-now)
  ;; a file no longer where it was: its heading and its rows of pairs set back in the theme's dim, the samples
  ;; painted as ever and the words "not there now" as they are
  (with-rowpaint-test (dir)
    (let ((gone (rowpaint-test-file dir "dim/gone.log"))
          (here (rowpaint-test-file dir "dim/here.log" (format nil "here~%")))
          (drawn '()))
      (multiple-value-bind (buffer state) (rowpaint-test-visit gone)
        (rowpaint-test-paint buffer state '((0 "#ffffff" "#000000")))
        (tuatara.buffer:kill-buffer buffer))
      (delete-file gone)
      (sb-int:encapsulate 'tuatara:render-table-list 'seen
                          (lambda (function list columns items cells &rest options)
                            (push (list items cells options) drawn)
                            (apply function list columns items cells options)))
      (unwind-protect (tuatara.buffer:kill-buffer (rowpaint-test-manager here '()))
        (sb-int:unencapsulate 'tuatara:render-table-list 'seen))
      (destructuring-bind (items cells options) (first drawn)
        (let* ((sum (rowpaint-test-sum))
               (row (funcall cells (list sum 1) nil sum))
               (here-row (funcall cells (list :here 1) nil :here)))
          (true (find sum items :key #'car :test #'equal))
          (is eq :list-dim (funcall (getf options :section-face) sum))
          (is eq nil (funcall (getf options :section-face) :here))
          (is string= "not there now" (funcall (getf options :section-note) sum))
          (is equal "Sample" (third row) "the sample keeps its pair's colours")
          (true (every (lambda (cell) (and (consp cell) (cdr cell))) (remove (third row) row)) "~s" row)
          (is eq :list-dim (cdr (fourth row)))
          (false (consp (fourth here-row)) "the file at hand's rows as they are"))))))

(define-test (rowpaint colours-follow-edits-in-the-buffer)
  ;; a line put in above painted lines moves them on, painted text typed inside widens, and the colours show while
  ;; the buffer has changes not saved; painting then is held, the journal of the file as saved left as it was
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "follow/log.txt")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
        (rowpaint::rowpaint-change buffer state '() (constantly '("#00ff00" . nil))
                                   :pieces (list (cons (rowpaint::rowpaint-position 4 1)
                                                       (rowpaint::rowpaint-position 4 3))))
        (rowpaint-test-paint buffer state '())
        (let* ((journal (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum state)))
               (kept (length (tuatara:state-journal-lines journal))))
          (tuatara:buffer-insert buffer 0 (format nil "a new first line~%"))
          (true (tuatara:buffer-modified-p buffer))
          (is equal '("#ffffff" . "#000000") (rowpaint-test-at state 3) "line 3 is line 4 now")
          (false (rowpaint-test-at state 2))
          (true (rowpaint::rowpaint-showing-p buffer state))
          ;; "line 5" is line 6 now: a character typed after its l widens the piece by one
          (tuatara:buffer-insert buffer (+ (tuatara.buffer:buffer-goto-line buffer 5) 2) "x")
          (is equal '(((5 1) (5 4))) (mapcar (lambda (piece) (list (first piece) (second piece)))
                                             (rowpaint-test-pieces (rowpaint::rowpaint-state-colours state))))
          (rowpaint-test-change buffer state '((0 "#123456" nil)))
          (rowpaint-test-settle (lambda () (not (rowpaint::rowpaint-state-busy state))))
          (is equal '("#123456") (rowpaint-test-at state 0) "painted with changes not saved")
          (true (rowpaint::rowpaint-state-unsaved state))
          (rowpaint-test-settle)
          (is = kept (length (tuatara:state-journal-lines journal)) "nothing written for the text not saved"))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint colours-shown-again-at-the-text-saved)
  ;; undoing back to the text saved shows the colours kept for it
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "undo/log.txt")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
        (tuatara.buffer:buffer-delete buffer 0 (tuatara.buffer:buffer-goto-line buffer 3))
        (false (rowpaint-test-at state 2) "lines 1 to 3 taken away")
        (tuatara.buffer:buffer-undo buffer)
        (false (tuatara:buffer-modified-p buffer))
        ;; as the next frame drawn does
        (rowpaint::rowpaint-current-state buffer)
        (is equal '("#ffffff" . "#000000") (rowpaint-test-at state 2))
        (false (rowpaint::rowpaint-state-unsaved state))
        (tuatara.buffer:kill-buffer buffer)))))

(defun rowpaint-test-kept (text)
  "The colours and own pairs kept in the state directory for the file whose text is TEXT, as two values."
  (multiple-value-bind (colours bad pairs)
      (rowpaint::rowpaint-replay
       (tuatara:state-journal-lines
        (rowpaint::rowpaint-journal-path (tuatara:octets-sha256 (tuatara:string-octets text)))))
    (declare (ignore bad))
    (values colours pairs)))

(define-test (rowpaint colours-kept-on-save-after-an-edit-that-moved-none)
  ;; a character typed where it moves no colour, then the file saved: the colours stay shown and are kept under the
  ;; new sum, not lost to a file of other text looked at afresh
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "still/log.txt")) (state nil) (now nil))
      (run-keys (list (lambda ()
                        (let ((buffer (tuatara:current-buffer)))
                          (setf state (rowpaint-test-ready buffer))
                          (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
                          (tuatara:buffer-insert buffer (tuatara.buffer:buffer-goto-line buffer 10) "x")))
                      "C-x C-s"
                      (lambda ()
                        (let ((buffer (tuatara:current-buffer)))
                          ;; as frames drawn meanwhile do
                          (dotimes (n 3)
                            (rowpaint-test-settle (lambda () (rowpaint::rowpaint-state-sum state)))
                            (rowpaint::rowpaint-current-state buffer))
                          (setf now (rowpaint::rowpaint-state buffer))
                          (rowpaint-test-settle (lambda () (tuatara:state-journal-settled
                                                            (rowpaint::rowpaint-journal-path
                                                             (rowpaint::rowpaint-state-sum now))))))))
                :file path :width 120 :height 30)
      (is eq :ready (rowpaint::rowpaint-state-status now))
      (is equal '("#ffffff" . "#000000") (rowpaint-test-at now 2) "line 3 still painted")
      (let ((text (alexandria:read-file-into-string path)))
        (is equal '("#ffffff" . "#000000") (rowpaint::rowpaint-colours-at (rowpaint-test-kept text) 2)
            "kept under the new sum")))))

(define-test (rowpaint paint-made-before-undoing-to-the-text-saved-kept)
  ;; typed, a line painted while the text is not saved, the typing undone: the paint stays, and is kept for the
  ;; text saved
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "held/log.txt")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
        (tuatara.buffer:buffer-insert buffer 0 "x")
        (rowpaint-test-change buffer state '((5 "#123456" nil)))
        (rowpaint-test-settle (lambda () (not (rowpaint::rowpaint-state-busy state))))
        (tuatara.buffer:buffer-undo buffer)
        (false (tuatara:buffer-modified-p buffer))
        (rowpaint::rowpaint-current-state buffer)
        (is equal '("#123456") (rowpaint-test-at state 5) "the paint made after typing")
        (is equal '("#ffffff" . "#000000") (rowpaint-test-at state 2))
        (rowpaint-test-settle (lambda () (tuatara:state-journal-settled
                                          (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum state)))))
        (let ((kept (rowpaint-test-kept *rowpaint-sample*)))
          (is equal '("#123456") (rowpaint::rowpaint-colours-at kept 5) "kept for the text saved")
          (is equal '("#ffffff" . "#000000") (rowpaint::rowpaint-colours-at kept 2)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint lines-lost-to-edits-undone-after-paint-shown-as-saved)
  ;; lines 3 and 8 painted and kept; line 8 deleted whole, line 5 painted, the deletion undone: line 5 keeps its
  ;; paint, and line 8 is painted as saved again, shown and kept
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "lost/log.txt")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000") (7 "#ff00ff" nil)))
        (tuatara.buffer:buffer-delete buffer (tuatara.buffer:buffer-goto-line buffer 7)
                                      (tuatara.buffer:buffer-goto-line buffer 8))
        (rowpaint-test-change buffer state '((4 "#123456" nil)))
        (rowpaint-test-settle (lambda () (not (rowpaint::rowpaint-state-busy state))))
        (tuatara.buffer:buffer-undo buffer)
        (false (tuatara:buffer-modified-p buffer))
        (rowpaint::rowpaint-current-state buffer)
        (is equal '("#123456") (rowpaint-test-at state 4) "the paint made after the deletion")
        (is equal '("#ff00ff") (rowpaint-test-at state 7) "line 8 as saved, shown")
        (rowpaint-test-settle (lambda () (tuatara:state-journal-settled
                                          (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum state)))))
        (let ((kept (rowpaint-test-kept *rowpaint-sample*)))
          (is equal '("#ff00ff") (rowpaint::rowpaint-colours-at kept 7) "line 8 as saved, kept")
          (is equal '("#123456") (rowpaint::rowpaint-colours-at kept 4) "line 5 kept"))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint paint-in-the-background-follows-edits-made-meanwhile)
  ;; a change made in the background, the text edited meanwhile: the change follows the edits, as the colours
  ;; shown did, and lands on the lines it was asked for where they are now
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "late/log.txt")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (tuatara.buffer:buffer-insert buffer 0 (format nil "one~%two~%"))
        (let ((rowpaint::*rowpaint-now-most* -1))
          (rowpaint-test-change buffer state '((6 "#123456" nil))))
        (true (rowpaint::rowpaint-state-busy state) "made in the background")
        (tuatara.buffer:buffer-undo buffer)
        ;; the window drawn at the text saved, before the change is made
        (rowpaint::rowpaint-current-state buffer)
        (rowpaint-test-settle (lambda () (not (rowpaint::rowpaint-state-busy state))))
        (is equal '("#123456") (rowpaint-test-at state 4) "line 7 then is line 5 now")
        (false (rowpaint-test-at state 6))
        (is eq :off (rowpaint::rowpaint-state-meanwhile state))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint background-paint-edited-meanwhile-then-undone)
  ;; the file saved and summed, a line painted in the background, two lines put in before it meanwhile, then
  ;; undone: the paint is where it was asked, shown and kept
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "edited/log.txt")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
        (let ((rowpaint::*rowpaint-now-most* -1))
          (rowpaint-test-change buffer state '((10 "#123456" nil)))
          (true (rowpaint::rowpaint-state-busy state) "made in the background")
          (tuatara.buffer:buffer-insert buffer 0 (format nil "one~%two~%"))
          (rowpaint-test-settle (lambda () (not (rowpaint::rowpaint-state-busy state))))
          (is equal '("#123456") (rowpaint-test-at state 12) "followed the lines put in")
          (tuatara.buffer:buffer-undo buffer)
          (false (tuatara:buffer-modified-p buffer))
          (rowpaint::rowpaint-current-state buffer)
          (rowpaint-test-settle (lambda () (and (not (rowpaint::rowpaint-state-busy state))
                                                (null (rowpaint::rowpaint-state-painted state)))))
          (is equal '("#123456") (rowpaint-test-at state 10) "line 11 painted after the undo")
          (is equal '("#ffffff" . "#000000") (rowpaint-test-at state 2)))
        (rowpaint-test-settle (lambda () (tuatara:state-journal-settled
                                          (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum state)))))
        (let ((kept (rowpaint-test-kept *rowpaint-sample*)))
          (is equal '("#123456") (rowpaint::rowpaint-colours-at kept 10) "kept"))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint background-paint-edited-and-saved-meanwhile)
  ;; a line painted in the background, two lines put in before it and the file saved and summed meanwhile: what is
  ;; kept under the new sum is where the paint is shown, not where the line was when it was asked
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "saved/log.txt")) (gate nil))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
        (let ((rowpaint::*rowpaint-now-most* -1))
          (rowpaint::rowpaint-change buffer state (list 10) (lambda (had)
                                                             (declare (ignore had))
                                                             (loop until gate do (sleep 0.01))
                                                             '("#123456"))))
        (true (rowpaint::rowpaint-state-busy state) "made in the background")
        (tuatara.buffer:buffer-insert buffer 0 (format nil "one~%two~%"))
        (let ((done nil))
          (tuatara.defaults::save-buffer-with-care buffer :quiet t :then (lambda (&rest ignored)
                                                                           (declare (ignore ignored))
                                                                           (setf done t)))
          (rowpaint-test-settle (lambda () (or done (not (tuatara:buffer-modified-p buffer))))))
        (rowpaint-test-settle (lambda () (rowpaint::rowpaint-state-sum state)))
        (true (rowpaint::rowpaint-state-busy state) "summed while the paint is made")
        (setf gate t)
        (let ((journal (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum state))))
          (rowpaint-test-settle (lambda () (and (not (rowpaint::rowpaint-state-busy state))
                                                (tuatara:state-journal-settled journal)))))
        (is equal '(4 12) (rowpaint-test-lines (rowpaint::rowpaint-state-colours state)) "shown")
        (tuatara.buffer:kill-buffer buffer)
        (is equal '((4 "#ffffff" "#000000") (12 "#123456" nil)) (rowpaint-test-colours path) "kept")))))

(define-test (rowpaint first-paint-in-the-background-edited-and-saved-meanwhile)
  ;; the first line painted in a file with no colours, made in the background while two lines are put in before it
  ;; and the file is saved: kept under the new sum where it is shown
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "first/log.txt")) (gate nil))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (let ((rowpaint::*rowpaint-now-most* -1))
          (rowpaint::rowpaint-change buffer state (list 10) (lambda (had)
                                                             (declare (ignore had))
                                                             (loop until gate do (sleep 0.01))
                                                             '("#123456"))))
        (true (rowpaint::rowpaint-state-busy state) "made in the background")
        (tuatara.buffer:buffer-insert buffer 0 (format nil "one~%two~%"))
        (let ((done nil))
          (tuatara.defaults::save-buffer-with-care buffer :quiet t :then (lambda (&rest ignored)
                                                                           (declare (ignore ignored))
                                                                           (setf done t)))
          (rowpaint-test-settle (lambda () (or done (not (tuatara:buffer-modified-p buffer))))))
        (rowpaint-test-settle (lambda () (rowpaint::rowpaint-state-sum state)))
        (setf gate t)
        (let ((journal (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum state))))
          (rowpaint-test-settle (lambda () (and (not (rowpaint::rowpaint-state-busy state))
                                                (tuatara:state-journal-settled journal)))))
        (rowpaint::rowpaint-current-state buffer)
        (is equal '(12) (rowpaint-test-lines (rowpaint::rowpaint-state-colours state)) "shown")
        (tuatara.buffer:kill-buffer buffer)
        (is equal '((12 "#123456" nil)) (rowpaint-test-colours path) "kept")))))

(define-test (rowpaint change-not-followed-sets-the-colours-aside)
  ;; a change told as :ALL, here a splice: no colour drawn on a guessed line, said once before the next frame with
  ;; the paint not yet kept named as lost; undone back to the text saved, the colours kept are shown again
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "aside/log.txt")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (unwind-protect
             (progn
               (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
               (tuatara.buffer:buffer-insert buffer (tuatara.buffer:buffer-size buffer) "x")
               (rowpaint-test-change buffer state '((5 "#123456" nil)))
               (is equal '(2 5) (rowpaint-test-lines (rowpaint::rowpaint-state-colours state)))
               (let ((tuatara.buffer::*large-edit-octets* 2))
                 (tuatara.buffer:buffer-delete buffer 0 3))
               (is equal '() (rowpaint-test-lines (rowpaint::rowpaint-state-colours state)) "set aside")
               (with-messages-said (messages)
                 (rowpaint::rowpaint-say-set-aside nil)
                 (rowpaint::rowpaint-say-set-aside nil)
                 (is = 1 (length (cl-ppcre:all-matches-as-strings "hidden while its text differs" (messages)))
                     "~a" (messages))
                 (true (search "saved as it is, it keeps none" (messages)) "~a" (messages))
                 (true (search "those painted since it was saved are lost" (messages)) "~a" (messages)))
               (tuatara.buffer:buffer-undo buffer)
               (tuatara.buffer:buffer-undo buffer)
               (false (tuatara:buffer-modified-p buffer))
               (rowpaint::rowpaint-current-state buffer)
               (is equal '(2) (rowpaint-test-lines (rowpaint::rowpaint-state-colours state)) "the colours kept")
               (with-messages-said (messages)
                 (rowpaint::rowpaint-say-set-aside nil)
                 (is string= "" (messages))))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (rowpaint edit-before-the-colours-are-read-said-as-such)
  ;; a file left to a command and edited: its colours, once read, are set aside, said as changed before they were
  ;; read rather than as a change not followed
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "unread/log.txt")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (unwind-protect
             (progn
               (setf (rowpaint::rowpaint-state-status state) :idle (rowpaint::rowpaint-state-colours state) nil
                     (rowpaint::rowpaint-state-edits state) '())
               (tuatara.buffer:buffer-insert buffer 0 "x")
               (is eq :unread (rowpaint::rowpaint-state-edits state))
               (setf (rowpaint::rowpaint-state-status state) :ready)
               (rowpaint::rowpaint-take-read
                buffer state (rowpaint::rowpaint-replay (list (format nil "+~c2~c#ffffff~c#000000" #\Tab #\Tab #\Tab))))
               (is equal '() (rowpaint-test-lines (rowpaint::rowpaint-state-colours state)) "set aside")
               (with-messages-said (messages)
                 (rowpaint::rowpaint-say-set-aside nil)
                 (true (search "it was changed before they were read" (messages)) "~a" (messages))
                 (false (search "followed" (messages)) "~a" (messages))))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (rowpaint copied-out-only-once-summed-after-a-save)
  ;; saved, its new sum not made yet: copying the colours out or reading them in waits for it, said, rather than
  ;; name no file
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "unsummed/log.txt")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (unwind-protect
             (progn
               (setf (rowpaint::rowpaint-state-sum state) nil)
               (with-messages-said (messages)
                 (false (rowpaint::rowpaint-saved-p buffer state))
                 (true (search "still being summed" (messages)) "~a" (messages))))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (rowpaint sum-failed-after-a-save-said-to-each-command)
  ;; the file changed on disk before the sum after a save is made: said then, and each later command that would keep
  ;; colours says it rather than hold them for a save that is not coming
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "failed/log.txt")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (unwind-protect
             (progn
               (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
               (setf (rowpaint::rowpaint-state-unsaved state) t)
               (sleep 1.1)
               (alexandria:write-string-into-file "more" path :if-exists :append)
               (with-messages-said (messages)
                 (rowpaint::rowpaint-saved buffer)
                 (rowpaint-test-settle)
                 (true (search "were not kept" (messages)) "~a" (messages)))
               (false (tuatara:buffer-modified-p buffer))
               (with-messages-said (messages)
                 (false (rowpaint::rowpaint-ready-state buffer))
                 (true (search "were not kept" (messages)) "~a" (messages)))
               (is equal '(2) (rowpaint-test-lines (rowpaint::rowpaint-state-colours state)) "still shown"))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (rowpaint command-waiting-for-a-failed-sum-told-why)
  ;; a command waits for the file to be summed and the sum fails: why is said, not only that it would be done
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "gone/log.txt"))
           (buffer (tuatara.io:visit-file path))
           (state (rowpaint::rowpaint-current-state buffer))
           (ran nil))
      (unwind-protect
           (progn
             (rowpaint-test-settle (lambda () (eq :idle (rowpaint::rowpaint-state-status state))))
             (sleep 1.1)
             (alexandria:write-string-into-file "other text" path :if-exists :supersede)
             (with-messages-said (messages)
               (rowpaint::rowpaint-when-ready buffer (lambda (state) (declare (ignore state)) (setf ran t)))
               (rowpaint-test-settle)
               (is eq :none (rowpaint::rowpaint-state-status state))
               (true (search (rowpaint::rowpaint-state-why state) (messages)) "~a" (messages))
               (false ran)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint failed-work-in-the-background-not-begun-again-for-nothing)
  ;; laying the colours over those kept fails in the background: frame after frame with nothing changed does not
  ;; begin it again; and a paint that fails keeps no edits made after it for nobody
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "fails/log.txt")) (tries 0))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
        (tuatara.buffer:buffer-insert buffer 0 "x")
        (rowpaint-test-change buffer state '((5 "#123456" nil)))
        (sb-int:encapsulate 'rowpaint::rowpaint-take-marked 'fail
                            (lambda (function &rest arguments)
                              (declare (ignore function arguments))
                              (incf tries)
                              (error "laying failed")))
        (unwind-protect
             (let ((rowpaint::*rowpaint-now-most* -1))
               (with-messages-said (messages)
                 (tuatara.buffer:buffer-undo buffer)
                 (dotimes (n 3)
                   (rowpaint::rowpaint-current-state buffer)
                   (rowpaint-test-settle (lambda () (not (rowpaint::rowpaint-state-busy state)))))
                 (messages))
               (is = 1 tries "begun once")
               (sb-int:encapsulate 'rowpaint::rowpaint-change-colours 'fail
                                   (lambda (function &rest arguments)
                                     (declare (ignore function arguments))
                                     (error "painting failed")))
               (with-messages-said (messages)
                 (rowpaint-test-change buffer state '((6 "#654321" nil)))
                 (rowpaint-test-settle (lambda () (not (rowpaint::rowpaint-state-busy state))))
                 (messages))
               (is eq :off (rowpaint::rowpaint-state-meanwhile state) "no edits kept after it failed"))
          (sb-int:unencapsulate 'rowpaint::rowpaint-take-marked 'fail)
          (sb-int:unencapsulate 'rowpaint::rowpaint-change-colours 'fail))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint laying-thrown-away-by-an-edit-begun-again)
  ;; undoing to the text saved lays what changed over the colours kept in the background; a character typed
  ;; meanwhile where no colour moves, and undone, leaves the colours as they were: laying is begun again
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "again/log.txt")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
        (let ((rowpaint::*rowpaint-now-most* -1))
          (tuatara.buffer:buffer-insert buffer 0 "x")
          (rowpaint-test-change buffer state '((5 "#123456" nil)))
          (rowpaint-test-settle (lambda () (not (rowpaint::rowpaint-state-busy state))))
          (tuatara.buffer:buffer-undo buffer)
          (rowpaint::rowpaint-current-state buffer)
          (true (rowpaint::rowpaint-state-busy state) "laying in the background")
          (tuatara.buffer:buffer-insert buffer (tuatara:buffer-size buffer) "y")
          (rowpaint-test-settle (lambda () (not (rowpaint::rowpaint-state-busy state))))
          (tuatara.buffer:buffer-undo buffer)
          (false (tuatara:buffer-modified-p buffer))
          (dotimes (n 3)
            (rowpaint::rowpaint-current-state buffer)
            (rowpaint-test-settle (lambda () (not (rowpaint::rowpaint-state-busy state)))))
          (false (rowpaint::rowpaint-state-painted state) "laid and taken")
          (is equal '("#123456") (rowpaint-test-at state 5)))
        (rowpaint-test-settle (lambda () (tuatara:state-journal-settled
                                          (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum state)))))
        (let ((kept (rowpaint-test-kept *rowpaint-sample*)))
          (is equal '("#123456") (rowpaint::rowpaint-colours-at kept 5) "kept"))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint large-changes-noted-and-laid-over-off-the-editor-thread)
  ;; with changes not saved, a change made in the background notes what it changed there too, and undoing back to
  ;; the text saved lays it over the colours kept in the background: neither on the editor's thread
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "off/log.txt")) (here sb-thread:*current-thread*) (touched '())
          (names '(rowpaint::rowpaint-change-runs rowpaint::rowpaint-take-marked)))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
        (tuatara.buffer:buffer-insert buffer 0 "x")
        (dolist (name names)
          (let ((name name))
            (sb-int:encapsulate name 'thread
                                (lambda (function &rest arguments)
                                  (when (eq sb-thread:*current-thread* here) (push name touched))
                                  (apply function arguments)))))
        (unwind-protect
             (let ((rowpaint::*rowpaint-now-most* -1))
               (rowpaint-test-change buffer state '((5 "#123456" nil)))
               (rowpaint-test-settle (lambda () (not (rowpaint::rowpaint-state-busy state))))
               (tuatara.buffer:buffer-undo buffer)
               (rowpaint::rowpaint-current-state buffer)
               (rowpaint-test-settle (lambda () (not (rowpaint::rowpaint-state-busy state)))))
          (dolist (name names)
            (sb-int:unencapsulate name 'thread)))
        (false touched "~s on the editor's thread" touched)
        (is equal '("#123456") (rowpaint-test-at state 5))
        (is equal '("#ffffff" . "#000000") (rowpaint-test-at state 2))
        (false (rowpaint::rowpaint-state-unsaved state))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint colours-from-beside-kept-once-on-undo-to-the-text-saved)
  ;; colours from beside the file, a line painted while the text is not saved, the edit undone: the journal begins
  ;; by taking every colour away and then holds them all, not the colours from beside the file again before it
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-beside dir "beside-undo/log.txt"
                                      (list (format nil "+~c3~c#ffffff~c#aa0000" #\Tab #\Tab #\Tab)))))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (is eq :beside (rowpaint::rowpaint-state-source state))
        (tuatara.buffer:buffer-insert buffer 0 "x")
        (rowpaint-test-change buffer state '((5 "#123456" nil)))
        (rowpaint-test-settle (lambda () (not (rowpaint::rowpaint-state-busy state))))
        (tuatara.buffer:buffer-undo buffer)
        (rowpaint::rowpaint-current-state buffer)
        (let ((journal (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum state))))
          (rowpaint-test-settle (lambda () (tuatara:state-journal-settled journal)))
          (let ((lines (remove-if (lambda (line) (or (zerop (length line)) (char= #\@ (char line 0))))
                                  (tuatara:state-journal-lines journal))))
            (is equal (rowpaint::rowpaint-clear-all-line) (first lines) "every colour taken away first")
            (is = 1 (count (rowpaint::rowpaint-clear-all-line) lines :test #'string=))))
        (let ((kept (rowpaint-test-kept *rowpaint-sample*)))
          (is equal '("#ffffff" . "#aa0000") (rowpaint::rowpaint-colours-at kept 2))
          (is equal '("#123456") (rowpaint::rowpaint-colours-at kept 5)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint paint-made-while-a-save-is-summed-kept)
  ;; a line painted after a save, before the file saved is summed: the paint stays shown and is kept with the sum
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "summing/log.txt")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
        ;; as a save does once it is written: the file summed again in the background
        (setf (rowpaint::rowpaint-state-unsaved state) t)
        (rowpaint::rowpaint-saved buffer)
        (false (rowpaint::rowpaint-state-sum state))
        (rowpaint-test-change buffer state '((5 "#123456" nil)))
        (rowpaint::rowpaint-current-state buffer)
        (is equal '("#123456") (rowpaint-test-at state 5) "the paint shown")
        (rowpaint-test-settle (lambda () (rowpaint::rowpaint-state-sum state)))
        (rowpaint::rowpaint-current-state buffer)
        (rowpaint-test-settle (lambda () (tuatara:state-journal-settled
                                          (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum state)))))
        (is equal '("#123456") (rowpaint-test-at state 5) "the paint still shown")
        (let ((kept (rowpaint-test-kept *rowpaint-sample*)))
          (is equal '("#123456") (rowpaint::rowpaint-colours-at kept 5) "kept with the sum")
          (is equal '("#ffffff" . "#000000") (rowpaint::rowpaint-colours-at kept 2)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint edits-kept-before-the-colours-are-read-counted-by-edit)
  ;; while the colours are still being looked for, the edits are kept to follow once they are read, up to
  ;; *ROWPAINT-EDITS-MOST* edits, a change at many places counted as that many
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "count/log.txt")) (rowpaint::*rowpaint-edits-most* 3))
      (flet ((edits (count)
               (coerce (loop for line below count append (list line 0 line 0 0 1)) '(simple-array fixnum (*)))))
        (let* ((buffer (tuatara.io:visit-file path)) (state (rowpaint::rowpaint-current-state buffer)))
          (false (rowpaint::rowpaint-state-colours state))
          (rowpaint::rowpaint-note-edits buffer (edits 1))
          (rowpaint::rowpaint-note-edits buffer (edits 2))
          (is = 2 (length (rowpaint::rowpaint-state-edits state)) "three edits kept")
          (rowpaint::rowpaint-note-edits buffer (edits 1))
          (is eq :lost (rowpaint::rowpaint-state-edits state) "a fourth edit is past them")
          (rowpaint-test-settle)
          (tuatara.buffer:kill-buffer buffer))
        (let* ((buffer (tuatara.io:visit-file path)) (state (rowpaint::rowpaint-current-state buffer)))
          (rowpaint::rowpaint-note-edits buffer (edits 4))
          (is eq :lost (rowpaint::rowpaint-state-edits state) "one change of four edits is past them")
          (rowpaint-test-settle)
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (rowpaint colours-kept-under-the-new-sum-on-save)
  ;; a file edited and saved: its colours as they then stand are kept under its new sum in the background, and
  ;; read back so by a fresh visit; the colours kept under its old sum stay for the old text
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "save/log.txt"))
           (old (rowpaint::rowpaint-journal-path (rowpaint-test-sum)))
           (state nil))
      (run-keys (list (lambda ()
                        (let ((buffer (tuatara:current-buffer)))
                          (setf state (rowpaint-test-ready buffer))
                          (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
                          (tuatara:buffer-insert buffer 0 (format nil "a new first line~%"))))
                      "C-x C-s"
                      (lambda () (rowpaint-test-settle (lambda () (rowpaint::rowpaint-state-sum state)))
                        (rowpaint-test-settle (lambda () (tuatara:state-journal-settled
                                                          (rowpaint::rowpaint-journal-path
                                                           (rowpaint::rowpaint-state-sum state)))))))
                :file path :width 120 :height 30)
      (flet ((kept (journal)
               (let ((colours (rowpaint::rowpaint-replay (tuatara:state-journal-lines journal))))
                 (loop for line in (rowpaint-test-lines colours)
                       collect (let ((pair (rowpaint::rowpaint-colours-at colours line)))
                                 (list line (car pair) (cdr pair)))))))
        (let ((new (rowpaint::rowpaint-state-sum state)))
          (false (equal new (rowpaint-test-sum)))
          (is equal '((3 "#ffffff" "#000000")) (kept (rowpaint::rowpaint-journal-path new)) "kept under the new sum")
          (is equal '((2 "#ffffff" "#000000")) (kept old) "the old sum's colours as they were"))))))

(defmacro with-rowpaint-presets ((value) &body body)
  "Run BODY with *ROWPAINT-PRESETS* set to VALUE for every thread, the work in the background included, set back
after."
  (let ((old (gensym)))
    `(let ((,old tuatara-user::*rowpaint-presets*))
       (unwind-protect (progn (setf tuatara-user::*rowpaint-presets* ,value) ,@body)
         (setf tuatara-user::*rowpaint-presets* ,old)))))

(define-test (rowpaint manager-changes-marked-pairs-of-several-files)
  ;; pair 1 of the file at hand and pair 4 of a file not open, marked, take one pair at once, their lines recoloured
  (with-rowpaint-test (dir)
    (with-rowpaint-presets ('((1 "#ff0000" "#000000") (4 "#000000" "#ffd700")))
      (let* ((other-text (concatenate 'string *rowpaint-sample* "other"))
             (other (rowpaint-test-file dir "k/other.log" other-text))
             (here (rowpaint-test-file dir "k/here.log"))
             (sum (tuatara:octets-sha256 (tuatara:string-octets other-text)))
             (marked "") (setting ""))
        (multiple-value-bind (buffer state) (rowpaint-test-visit other)
          (rowpaint-test-paint buffer state '((0 "#000000" "#ffd700") (1 "#ffffff" "#000000")))
          (tuatara.buffer:kill-buffer buffer))
        (multiple-value-bind (manager state said)
            (rowpaint-test-manager here
                                   (list (lambda (manager) (rowpaint-test-manager-go manager :here 1)) "m"
                                         (lambda (manager) (rowpaint-test-manager-go manager sum 4)) "m"
                                         (lambda (manager)
                                           (setf marked (rowpaint-test-manager-line manager :here 1)
                                                 setting (rowpaint-test-manager-line manager sum 4)))
                                         "C-c s # 1 1 1 1 1 1 RET # 2 2 2 2 2 2 RET")
                                   :before (lambda (buffer)
                                             (rowpaint-test-paint buffer (rowpaint::rowpaint-state buffer)
                                                                  '((0 "#ff0000" "#000000")))))
          (true (search ">" marked) "~a" marked)
          ;; every file shows its nine pairs, the setting's among them
          (true (search "#ffd700" setting) "~a" setting)
          (is equal '("#111111" . "#222222") (gethash 1 (rowpaint::rowpaint-state-pairs state)) "~a" said)
          (is equal '("#111111" . "#222222") (rowpaint-test-at state 0))
          (tuatara.buffer:kill-buffer manager))
        (multiple-value-bind (colours pairs) (rowpaint-test-kept other-text)
          (is equal '("#111111" . "#222222") (gethash 4 pairs))
          (is equal '("#111111" . "#222222") (rowpaint::rowpaint-colours-at colours 0))
          (is equal '("#ffffff" . "#000000") (rowpaint::rowpaint-colours-at colours 1)))))))

(define-test (rowpaint manager-sets-pairs-back-marked-for-deletion)
  ;; d then x sets the pair back to the setting's after asking, its lines painted in the setting's pair
  (with-rowpaint-test (dir)
    (with-rowpaint-presets ('((1 "#ff0000" "#000000")))
      (let ((path (rowpaint-test-file dir "r/reset.log")))
        (multiple-value-bind (manager state)
            (rowpaint-test-manager path
                                   (list (lambda (manager) (rowpaint-test-manager-go manager :here 1)) "d" "x" "y")
                                   :before (lambda (buffer)
                                             (let ((state (rowpaint::rowpaint-state buffer)))
                                               (rowpaint-test-give-pair buffer state 1 "#00ff00" "#000000")
                                               (rowpaint-test-paint buffer state '((0 "#00ff00" "#000000"))))))
          (false (gethash 1 (rowpaint::rowpaint-state-pairs state)))
          (is equal '("#ff0000" . "#000000") (rowpaint-test-at state 0))
          (false (search "D" (subseq (rowpaint-test-manager-line manager :here 1) 0 2)))
          (tuatara.buffer:kill-buffer manager))))))

(define-test (rowpaint marked-pairs-written-out-and-read-into-another-file)
  ;; the pairs marked are written out alone, and read into another file as its own, its lines recoloured
  (with-rowpaint-test (dir)
    (with-rowpaint-presets ('((3 "#ffffff" "#000000")))
      (let ((from (rowpaint-test-file dir "p/from.log"))
            (into (rowpaint-test-file dir "p/into.log" (concatenate 'string *rowpaint-sample* "into")))
            (out (namestring (merge-pathnames "p/pairs.rowpaint" dir))))
        (sb-int:encapsulate 'tuatara:read-native-path 'answer
                            (lambda (function prompt &rest arguments)
                              (declare (ignore function prompt arguments))
                              out))
        (unwind-protect
             (let ((manager (rowpaint-test-manager from
                                                   (list (lambda (manager) (rowpaint-test-manager-go manager :here 3))
                                                         "m" "C-c e")
                                                   :before (lambda (buffer)
                                                             (rowpaint-test-give-pair
                                                              buffer (rowpaint::rowpaint-state buffer) 3
                                                              "#123456" "#fedcba")))))
               (tuatara.buffer:kill-buffer manager))
          (sb-int:unencapsulate 'tuatara:read-native-path 'answer))
        (multiple-value-bind (kind colours bad pairs) (rowpaint::rowpaint-read-file out)
          (is eq :pairs kind)
          (is = 0 (rowpaint::rowpaint-painted-count colours))
          (is = 0 bad)
          (is equal '("#123456" . "#fedcba") (gethash 3 pairs)))
        (multiple-value-bind (buffer state) (rowpaint-test-visit into)
          (rowpaint-test-paint buffer state '((0 "#ffffff" "#000000")))
          (let ((said (rowpaint-test-import buffer state out)))
            (is equal '("#123456" . "#fedcba") (gethash 3 (rowpaint::rowpaint-state-pairs state)) "~a" said)
            (is equal '("#123456" . "#fedcba") (rowpaint-test-at state 0) "~a" said))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (rowpaint toggle-hides-and-shows-the-colours)
  ;; C-c P t hides the colours of the buffer, kept as they are, and shows them again; painting shows them too
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "t/toggled.log")) (shown '()))
      (rowpaint-test-keys path (list "C-c P 1"
                                     (lambda ()
                                       (let ((buffer (tuatara:current-buffer)))
                                         (push (rowpaint::rowpaint-showing-p buffer (rowpaint::rowpaint-state buffer))
                                               shown)))
                                     "C-c P t"
                                     (lambda ()
                                       (let ((buffer (tuatara:current-buffer)))
                                         (push (rowpaint::rowpaint-showing-p buffer (rowpaint::rowpaint-state buffer))
                                               shown)
                                         (push (rowpaint::rowpaint-painted-count (rowpaint::rowpaint-state-colours
                                                                                  (rowpaint::rowpaint-state buffer)))
                                               shown)))
                                     "C-c P t"
                                     (lambda ()
                                       (let ((buffer (tuatara:current-buffer)))
                                         (push (rowpaint::rowpaint-showing-p buffer (rowpaint::rowpaint-state buffer))
                                               shown)))
                                     "C-c P t" "C-c P 2"
                                     (lambda ()
                                       (let ((buffer (tuatara:current-buffer)))
                                         (push (rowpaint::rowpaint-showing-p buffer (rowpaint::rowpaint-state buffer))
                                               shown)))))
      (destructuring-bind (first hidden kept again painted) (reverse shown)
        (true first)
        (false hidden)
        (is = 1 kept)
        (true again)
        (true painted)))))

(define-test (rowpaint export-replaces-the-file-beside-after-asking)
  ;; exporting onto the file of colours beside the file asks first: n leaves it, y writes the colours over it
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "b/shared.log"))
           (beside (rowpaint::rowpaint-beside-path path)))
      (rowpaint-test-file dir "b/shared.log.rowpaint"
                          (format nil "# tuatara-rowpaint 1~%# sha256 ~a~%+~c1~c#00ff00~c#000000~%"
                                  (rowpaint-test-sum) #\Tab #\Tab #\Tab))
      (sb-int:encapsulate 'tuatara:read-native-path 'beside
                          (lambda (function prompt &rest arguments)
                            (declare (ignore function prompt arguments))
                            beside))
      (unwind-protect
           (progn
             (rowpaint-test-keys path (format nil "j C-c P 1 M-x ~a RET n" (rimu-typed "rowpaint-export")))
             (is = 1 (rowpaint::rowpaint-painted-count (nth-value 1 (rowpaint::rowpaint-read-file beside)))
                 "left as it was")
             (rowpaint-test-keys path (list (format nil "M-x ~a RET y" (rimu-typed "rowpaint-export"))
                                            (lambda () (rowpaint-test-settle))))
             (is = 2 (rowpaint::rowpaint-painted-count (nth-value 1 (rowpaint::rowpaint-read-file beside)))
                 "written over")
             (false (probe-file (concatenate 'string (namestring dir) "b/shared.log (2).rowpaint"))))
        (sb-int:unencapsulate 'tuatara:read-native-path 'beside)))))

(define-test (rowpaint recolour-takes-the-old-pairs-colours-away)
  ;; a colour the old pair gave is the new pair's, or gone when it gives none; the line's own colours stay
  (flet ((recoloured (old new had) (funcall (rowpaint::rowpaint-recolour (list (cons old new))) had)))
    (is equal '("#00ff00") (recoloured '("#111111" . "#90ee90") '("#00ff00") '("#111111" . "#90ee90")))
    (is equal '("#00ff00" . "#000000") (recoloured '("#111111") '("#00ff00") '("#111111" . "#000000")))
    (is equal '("#ffffff" . "#0000cc") (recoloured '("#111111" . "#90ee90") '("#ffffff" . "#0000cc")
                                                   '("#111111" . "#90ee90")))
    (false (recoloured '(nil . "#90ee90") '() '(nil . "#90ee90")))
    (is equal '("#222222" . "#333333") (recoloured '("#111111" . "#90ee90") '("#00ff00") '("#222222" . "#333333")))))

(define-test (rowpaint clear-of-many-lines-not-refused)
  ;; clearing a selection of more lines than one command paints is done, in the background past the lines done at
  ;; once, and only the painted lines are looked at
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "c/many.log" (format nil "~{l~d~%~}" (loop for i below 40 collect i))))
          (rowpaint::*rowpaint-most-lines* 10)
          (rowpaint::*rowpaint-now-most* 2))
      (multiple-value-bind (state said)
          (rowpaint-test-keys path "C-c P c"
                              :before (lambda (buffer)
                                        (rowpaint-test-paint buffer (rowpaint::rowpaint-state buffer)
                                                             '((1 "#ffffff" "#000000") (20 "#ffffff" "#000000")
                                                               (30 "#ffffff" "#000000")))
                                        (rowpaint-test-select buffer 0 39)))
        (false (search "nothing done" said) "~a" said)
        (is = 0 (rowpaint::rowpaint-painted-count (rowpaint::rowpaint-state-colours state)) "~a" said)))))

(define-test (rowpaint pairs-given-at-once-swap-cleanly)
  ;; pairs given in one batch are each recoloured from the colours before the batch: a swap stays a swap
  (let ((colours (rowpaint::make-rowpaint-colours)) (pairs (make-hash-table)))
    (rowpaint-test-put colours 0 '("#aaaaaa" . "#000000"))
    (rowpaint-test-put colours 1 '("#bbbbbb" . "#000000"))
    (setf (gethash 1 pairs) '("#aaaaaa" . "#000000") (gethash 2 pairs) '("#bbbbbb" . "#000000"))
    (rowpaint::rowpaint-give-pairs colours pairs '((1 . ("#bbbbbb" . "#000000")) (2 . ("#aaaaaa" . "#000000"))))
    (is equal '("#bbbbbb" . "#000000") (rowpaint::rowpaint-colours-at colours 0))
    (is equal '("#aaaaaa" . "#000000") (rowpaint::rowpaint-colours-at colours 1))))

(define-test (rowpaint queued-command-dropped-when-the-buffer-changed)
  ;; a command waiting for the file's sum is not run when the buffer was changed meanwhile, and said so
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "q/queued.log"))
           (buffer (tuatara.io:visit-file path))
           (state (rowpaint::rowpaint-current-state buffer))
           (ran nil) (said ""))
      (rowpaint-test-settle (lambda () (member (rowpaint::rowpaint-state-status state) '(:idle :ready :none))))
      (with-messages-said (messages)
        (tuatara.command:with-buffer-current (buffer)
          (rowpaint::rowpaint-when-ready buffer (lambda (state) (declare (ignore state)) (setf ran t)))
          (tuatara.buffer:buffer-insert buffer 0 "x")
          (rowpaint-test-settle (lambda () (eq :ready (rowpaint::rowpaint-state-status state)))))
        (setf said (messages)))
      (false ran "~a" said)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (rowpaint manager-changes-to-a-closed-file-one-after-another)
  ;; two changes asked at once of a file not open are both kept, each made on what the other left
  (with-rowpaint-test (dir)
    (with-rowpaint-presets ('((1 "#ff0000" nil)))
      (let* ((text (concatenate 'string *rowpaint-sample* "closed"))
             (closed (rowpaint-test-file dir "z/closed.log" text))
             (here (rowpaint-test-file dir "z/here.log"))
             (sum (tuatara:octets-sha256 (tuatara:string-octets text))))
        (multiple-value-bind (buffer state) (rowpaint-test-visit closed)
          (rowpaint-test-paint buffer state '((0 "#ff0000" nil)))
          (tuatara.buffer:kill-buffer buffer))
        (let ((manager (rowpaint-test-manager
                        here
                        (list (lambda (manager)
                                (rowpaint::rowpaint-manager-change manager (list (list sum 1))
                                                                   (lambda (pair) (cons "#111111" (cdr pair))))
                                (rowpaint::rowpaint-manager-change manager (list (list sum 1))
                                                                   (lambda (pair) (cons (car pair) "#222222"))))
                              (lambda (manager) (declare (ignore manager)) (rowpaint-test-settle))))))
          (tuatara.buffer:kill-buffer manager))
        (multiple-value-bind (colours pairs) (rowpaint-test-kept text)
          (is equal '("#111111" . "#222222") (gethash 1 pairs))
          ;; the text colour the pair gave is the new one's; the ground it left out stays as the line had it
          (is equal '("#111111") (rowpaint::rowpaint-colours-at colours 0)))))))

(define-test (rowpaint manager-killed-while-a-closed-file-changes)
  ;; the manager killed while the pairs of a file not open are changed: the change asked after it still runs and is
  ;; kept, nothing left waiting
  (with-rowpaint-test (dir)
    (let* ((text (concatenate 'string *rowpaint-sample* "killed"))
           (closed (rowpaint-test-file dir "k/closed.log" text))
           (sum (tuatara:octets-sha256 (tuatara:string-octets text))))
      (multiple-value-bind (buffer state) (rowpaint-test-visit closed)
        (rowpaint-test-paint buffer state '((0 "#ff0000" nil)))
        (tuatara.buffer:kill-buffer buffer))
      (let ((set (rowpaint::make-rowpaint-file-set :sum sum :name "closed.log" :path closed :size (length text))))
        (let ((manager (tuatara:buffer-in-mode "*Rowpaint*" 'rowpaint::rowpaint-manager-mode)))
          (rowpaint::rowpaint-manager-change-kept manager set '(1) (constantly '("#111111")))
          (tuatara.buffer:kill-buffer manager))
        (rowpaint-test-settle)
        (false (gethash sum rowpaint::*rowpaint-kept-changes*) "none left waiting")
        (let ((manager (tuatara:buffer-in-mode "*Rowpaint*" 'rowpaint::rowpaint-manager-mode)))
          (rowpaint::rowpaint-manager-change-kept manager set '(2) (constantly '("#222222")))
          (rowpaint-test-settle (lambda () (null (gethash sum rowpaint::*rowpaint-kept-changes*))))
          (tuatara.buffer:kill-buffer manager)))
      (multiple-value-bind (colours pairs) (rowpaint-test-kept text)
        (declare (ignore colours))
        (is equal '("#222222") (gethash 2 pairs) "the change asked after it kept")))))

(define-test (rowpaint closed-file-change-said-after-its-manager-is-killed)
  ;; the manager killed while the pairs of a file not open are changed: the change is made and said
  (with-rowpaint-test (dir)
    (let* ((text (concatenate 'string *rowpaint-sample* "said"))
           (closed (rowpaint-test-file dir "s/closed.log" text))
           (sum (tuatara:octets-sha256 (tuatara:string-octets text))))
      (multiple-value-bind (buffer state) (rowpaint-test-visit closed)
        (rowpaint-test-paint buffer state '((0 "#ff0000" nil)))
        (tuatara.buffer:kill-buffer buffer))
      (let ((set (rowpaint::make-rowpaint-file-set :sum sum :name "closed.log" :path closed :size (length text))))
        (with-messages-said (messages)
          (let ((manager (tuatara:buffer-in-mode "*Rowpaint*" 'rowpaint::rowpaint-manager-mode)))
            (rowpaint::rowpaint-manager-change-kept manager set '(3) (constantly '("#333333")))
            (tuatara.buffer:kill-buffer manager))
          (rowpaint-test-settle (lambda () (null (gethash sum rowpaint::*rowpaint-kept-changes*))))
          (true (search "closed.log" (messages)) "~a" (messages))))
      (multiple-value-bind (colours pairs) (rowpaint-test-kept text)
        (declare (ignore colours))
        (is equal '("#333333") (gethash 3 pairs))))))

(define-test (rowpaint export-beside-in-evidence-not-asked)
  ;; the file of colours beside a file in evidence is not offered to be written over: refused at once, said
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "e/held.log"))
           (beside (rowpaint::rowpaint-beside-path path))
           (asked nil))
      (rowpaint-test-file dir "e/held.log.rowpaint"
                          (format nil "# tuatara-rowpaint 1~%# sha256 ~a~%+~c1~c#00ff00~c#000000~%"
                                  (rowpaint-test-sum) #\Tab #\Tab #\Tab))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (let ((evidence tuatara-user:*evidence-directories*))
          (setf tuatara-user:*evidence-directories* (list (tuatara.io:parent-path path)))
          (sb-int:encapsulate 'tuatara:y-or-n-p* 'asked (lambda (function &rest arguments)
                                                          (declare (ignore function arguments))
                                                          (setf asked t) nil))
          (unwind-protect
               (let ((said (with-messages-said (messages)
                             (tuatara.command:with-buffer-current (buffer)
                               (rowpaint::rowpaint-export-later buffer state beside))
                             (messages))))
                 (false asked)
                 (true (search "evidence" said) "~a" said))
            (sb-int:unencapsulate 'tuatara:y-or-n-p* 'asked)
            (setf tuatara-user:*evidence-directories* evidence)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint manager-heading-names-the-file-detail-under-it)
  ;; a file's heading is its name; where it is, its size, its lines and when they changed are on the line under
  ;; it, a long path shortened in the middle, the file's own name kept
  (is string= "/a/b/c.log" (rowpaint::rowpaint-short-path "/a/b/c.log" 40))
  (is string= "/…/dd/eeee.log" (rowpaint::rowpaint-short-path "/aaaa/bbbb/cccc/dd/eeee.log" 15))
  (is string= "/…/eeee.log" (rowpaint::rowpaint-short-path "/aaaa/bbbb/cccc/dd/eeee.log" 10))
  (with-rowpaint-test (dir)
    (let* ((other-text (concatenate 'string *rowpaint-sample* "detail"))
           (other (rowpaint-test-file dir "d/listed.log" other-text))
           (here (rowpaint-test-file dir "d/here.log")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit other)
        (rowpaint-test-paint buffer state '((0 "#ffffff" "#000000")))
        (tuatara.buffer:kill-buffer buffer))
      (let* ((manager (rowpaint-test-manager here '()))
             (lines (uiop:split-string (tuatara.buffer:buffer-string manager) :separator '(#\Newline)))
             (at (position-if (lambda (line) (search "▾ listed.log (9)" line)) lines)))
        (true at "~{~a~%~}" lines)
        ;; the path on a line of its own, the rest on the next
        (true (search "listed.log" (nth (1+ at) lines)) "~a" (nth (1+ at) lines))
        (true (search "1 painted line, changed" (nth (+ 2 at) lines)) "~a" (nth (+ 2 at) lines))
        (false (search "painted line" (nth at lines)))
        (tuatara.buffer:kill-buffer manager)))))

;;; Summing, looking again and the theme

(define-test (rowpaint large-file-beside-colours-summed-on-a-command)
  ;; colours beside a file larger than *rowpaint-beside-sum-most* have it summed only when a command asks, and
  ;; the echo area says they lie there
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-beside dir "s/large.log" (list (format nil "+~c3~c#ffffff~c#aa0000" #\Tab #\Tab #\Tab))))
          (rowpaint::*rowpaint-beside-sum-most* 10)
          (said ""))
      (with-messages-said (messages)
        (let* ((buffer (tuatara.io:visit-file path))
               (state (rowpaint::rowpaint-current-state buffer)))
          (rowpaint-test-settle (lambda () (member (rowpaint::rowpaint-state-status state) '(:idle :ready :none))))
          (setf said (messages))
          (is eq :idle (rowpaint::rowpaint-state-status state))
          (true (search "colours lie beside large.log" said) "~a" said)
          ;; the first command sums it and reads them
          (false (tuatara.command:with-buffer-current (buffer) (rowpaint::rowpaint-ready-state buffer)))
          (rowpaint-test-settle (lambda () (eq :ready (rowpaint::rowpaint-state-status state))))
          (is equal '("#ffffff" . "#aa0000") (rowpaint-test-at state 2))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (rowpaint text-changed-back-keeps-its-colours)
  ;; a buffer changed and changed back, its text the file's again, keeps what was known of it: not read again
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "v/back.log")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((2 "#ffffff" "#aa0000")))
        (tuatara.buffer:buffer-insert buffer 0 "x")
        (tuatara.buffer:buffer-delete buffer 0 1)
        (tuatara.buffer::buffer-mark-saved buffer)
        (false (tuatara:buffer-modified-p buffer))
        (let ((now (rowpaint::rowpaint-current-state buffer)))
          (rowpaint-test-settle (lambda () (eq :ready (rowpaint::rowpaint-state-status now))))
          (is eq state now)
          (is eq state (rowpaint::rowpaint-current-state buffer))
          (is eq :ready (rowpaint::rowpaint-state-status state))
          (is equal '("#ffffff" . "#aa0000") (rowpaint-test-at state 2)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint beside-colours-judged-again-after-a-theme-change)
  ;; light text on the window's ground, readable on a dark theme, is made readable once a light theme is put in
  ;; force
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-beside dir "th/th.log" (list (format nil "+~c2~c#f0f0f0~c-" #\Tab #\Tab #\Tab))))
          (theme tuatara.display::*current-theme*))
      (unwind-protect
           (progn
             (tuatara.display:apply-theme 'ao-dark)
             (multiple-value-bind (buffer state) (rowpaint-test-visit path)
               (is equal "#f0f0f0" (car (rowpaint-test-at state 1)))
               (tuatara.display:apply-theme 'ao-light)
               (let ((now (rowpaint::rowpaint-current-state buffer)))
                 (rowpaint-test-settle (lambda () (eq :ready (rowpaint::rowpaint-state-status now))))
                 (is eq :ready (rowpaint::rowpaint-state-status now))
                 (isnt equal "#f0f0f0" (car (rowpaint-test-at now 1)))
                 (is = 1 (rowpaint::rowpaint-state-readable now)))
               (tuatara.buffer:kill-buffer buffer)))
        (tuatara.display:apply-theme theme)))))

(define-test (rowpaint no-theme-colours-looked-up-while-drawing)
  ;; the theme is judged when one is put in force (ADD-THEME-FUNCTION), not each time a window is drawn
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-beside dir "nt/nt.log" (list (format nil "+~c2~c#f0f0f0~c-" #\Tab #\Tab #\Tab))))
          (looked 0))
      (true (member 'rowpaint::rowpaint-theme-put-in-force tuatara.display:*theme-applied-functions*))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (declare (ignore state))
        (unwind-protect
             (progn
               (sb-int:encapsulate 'tuatara.display:face-attribute 'count
                                   (lambda (function &rest arguments) (incf looked) (apply function arguments)))
               (dotimes (i 5) (rowpaint::rowpaint-current-state buffer)))
          (sb-int:unencapsulate 'tuatara.display:face-attribute 'count)
          (tuatara.buffer:kill-buffer buffer)))
      (is = 0 looked))))

(define-test (rowpaint point-past-the-last-line-paints-nothing)
  ;; point after the last line end is on no line of the file: nothing to paint, said
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "e/end.log")) (said ""))
      (let ((buffer (tuatara.io:visit-file path)))
        (setf (tuatara.buffer:buffer-point buffer) (tuatara:buffer-size buffer))
        (with-messages-said (messages)
          (false (rowpaint::rowpaint-acted-lines buffer))
          (setf said (messages)))
        (true (search "No line shown there" said) "~a" said)
        ;; the last line itself is one
        (setf (tuatara.buffer:buffer-point buffer) (1- (tuatara:buffer-size buffer)))
        (is equal '((30 . 30)) (rowpaint::rowpaint-acted-lines buffer))
        (tuatara.buffer:kill-buffer buffer)))))

;;; Journals read no more than needed

(defun rowpaint-test-journals (dir)
  "Two journals of colours in a directory of DIR's own, each of 300 painted lines: one whose last line tells which
file it is of, one whose @ line comes first. The directory, and the paths the two journals name, as three values."
  (let ((journals (namestring (ensure-directories-exist (merge-pathnames "journals/" dir))))
        (first (namestring (merge-pathnames "a/first.log" dir)))
        (second (namestring (merge-pathnames "a/second.log" dir))))
    (flet ((journal (sum lines)
             (alexandria:write-string-into-file (format nil "~{~a~%~}" lines) (concatenate 'string journals sum))))
      (journal (make-string 64 :initial-element #\a)
               (append (loop for line below 300 collect (rowpaint-test-paint-line line "#ffffff" "#000000"))
                       (list (rowpaint::rowpaint-meta-line first 100 (make-string 64 :initial-element #\a)))))
      (journal (make-string 64 :initial-element #\b)
               (cons (rowpaint::rowpaint-meta-line second 200 (make-string 64 :initial-element #\b))
                     (loop for line below 300 collect (rowpaint-test-paint-line line "#ffffff" "#000000")))))
    (values journals first second)))

(defmacro with-rowpaint-whole-reads ((count) &body body)
  "Run BODY with COUNT, a place, counting the journals read whole (MAP-STATE-JOURNAL-LINES) meanwhile."
  `(progn
     (sb-int:encapsulate 'tuatara:map-state-journal-lines 'counted
                         (lambda (function &rest arguments) (incf ,count) (apply function arguments)))
     (unwind-protect (progn ,@body)
       (sb-int:unencapsulate 'tuatara:map-state-journal-lines 'counted))))

(define-test (rowpaint index-reads-each-journals-tail-alone)
  ;; the index of the files whose colours are kept reads the end of each journal, where its @ line is, and a
  ;; journal whole only when none is there
  (with-rowpaint-test (dir)
    (multiple-value-bind (journals first second) (rowpaint-test-journals dir)
      (let ((rowpaint::*rowpaint-directory* journals)
            (rowpaint::*rowpaint-index* (make-hash-table :test 'equal :synchronized t))
            (rowpaint::*rowpaint-index-read* nil)
            (whole 0) (index nil))
        (with-rowpaint-whole-reads (whole)
          (setf index (rowpaint::rowpaint-index)))
        (true (gethash (cons first 100) index))
        (true (gethash (cons second 200) index))
        (is = 1 whole "journals read whole")))))

(define-test (rowpaint manager-reads-a-journal-again-only-when-changed)
  ;; the manager reads again only the journals changed since it last read them
  (with-rowpaint-test (dir)
    (let ((rowpaint::*rowpaint-directory* (rowpaint-test-journals dir))
          (rowpaint::*rowpaint-journals-read* (make-hash-table :test 'equal :synchronized t))
          (whole 0))
      (is = 2 (length (rowpaint::rowpaint-file-sets)))
      (with-rowpaint-whole-reads (whole)
        (rowpaint::rowpaint-file-sets))
      (is = 0 whole "journals not changed read again")
      (tuatara:state-journal-append (rowpaint::rowpaint-old-journal-path (make-string 64 :initial-element #\b))
                                    (list (rowpaint-test-paint-line 300 "#ffffff" "#000000")))
      (let ((sets '()))
        (with-rowpaint-whole-reads (whole)
          (setf sets (rowpaint::rowpaint-file-sets)))
        (is = 1 whole "the journal changed read again")
        (is equal '(300 301) (mapcar #'rowpaint::rowpaint-file-set-painted sets))
        ;; what the manager shows is kept, not the colours of each line
        (is equal '(300 301) (mapcar (lambda (set)
                                       (gethash '("#ffffff" . "#000000") (rowpaint::rowpaint-file-set-counts set)))
                                     sets))
        (false (loop for read being the hash-values of rowpaint::*rowpaint-journals-read*
                     thereis (some #'rowpaint::rowpaint-colours-p read))
               "colours held for the manager")))))

;;; Journals a line at a time

(define-test (rowpaint colours-read-back-a-line-at-a-time)
  ;; a journal of colours longer than its slack, not past twice what its colours need, is read back a line at a
  ;; time: never held as a list of its lines, nor written again
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "r/read.log")) (sum (rowpaint-test-sum))
           (journal (rowpaint::rowpaint-journal-path sum)) (whole 0))
      ;; each line in a pair of its own: as many lines as its colours need
      (tuatara:state-journal-append
       journal (loop for line below 400
                     collect (rowpaint-test-paint-line line (format nil "#~6,'0x" line) "#000000")))
      (sb-int:encapsulate 'tuatara:state-journal-lines 'counted
                          (lambda (function &rest arguments) (incf whole) (apply function arguments)))
      (unwind-protect
           (multiple-value-bind (colours source) (rowpaint::rowpaint-read-colours path sum)
             (is = 400 (rowpaint::rowpaint-painted-count colours))
             (is eq :state source))
        (sb-int:unencapsulate 'tuatara:state-journal-lines 'counted))
      (is = 0 whole "journals held whole as a list of lines"))))

(define-test (rowpaint long-journal-written-again-shorter-when-read)
  ;; a journal past twice what its colours need and its slack is written again with those alone as it is read
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "r/long.log")) (sum (rowpaint-test-sum))
           (journal (rowpaint::rowpaint-journal-path sum)))
      (tuatara:state-journal-append
       journal (append (loop for line below 400 collect (rowpaint-test-paint-line line "#ffffff" "#000000"))
                       (loop for line from 1 below 400 collect (rowpaint-test-clear-line line))))
      (multiple-value-bind (colours source) (rowpaint::rowpaint-read-colours path sum)
        (is = 1 (rowpaint::rowpaint-painted-count colours))
        (is equal '("#ffffff" . "#000000") (rowpaint::rowpaint-colours-at colours 0))
        (is eq :state source))
      (is = 1 (length (tuatara:state-journal-lines journal))))))

(define-test (rowpaint large-change-kept-as-lines-made-as-written)
  ;; a change of many lines hands its journal's lines over as a function making them as they are written, never
  ;; as a list holding them all
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "k/kept.log" (format nil "~{line ~d~%~}" (loop for k below 2000 collect k))))
          (given '()))
      (sb-int:encapsulate 'tuatara:keep-state-journal-lines 'given
                          (lambda (function path lines &rest arguments)
                            (push lines given)
                            (apply function path lines arguments)))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (unwind-protect
             (progn (rowpaint::rowpaint-change buffer state '((0 . 1999)) (constantly (cons "#ffffff" "#000000")))
                    (rowpaint-test-paint buffer state '()))
          (sb-int:unencapsulate 'tuatara:keep-state-journal-lines 'given))
        (tuatara.buffer:kill-buffer buffer))
      (is = 1 (length given))
      (true (functionp (first given)) "the lines given as ~a" (type-of (first given)))
      (let ((kept (rowpaint-test-colours path)))
        (is = 2000 (length kept))
        (is equal '(1999 "#ffffff" "#000000") (car (last kept)))))))

(define-test (rowpaint manager-paints-only-the-samples-shown)
  ;; a manager of more pairs than its window shows paints the samples in sight alone each frame, and looks only
  ;; at the rows in sight for them
  (with-rowpaint-test (dir)
    (let ((most 0))
      (loop for k below 12
            do (multiple-value-bind (buffer state)
                   (rowpaint-test-visit (rowpaint-test-file dir (format nil "many/~d.log" k)
                                                            (format nil "~afile ~d~%" *rowpaint-sample* k)))
                 (rowpaint-test-paint buffer state '((0 "#ffffff" "#000000")))
                 (tuatara.buffer:kill-buffer buffer)))
      (sb-int:encapsulate 'rowpaint::rowpaint-highlights 'counted
                          (lambda (function editor window rows)
                            (let ((ranges (funcall function editor window rows)))
                              (when (string= "*Rowpaint*" (tuatara:buffer-name (tuatara:window-buffer window)))
                                (setf most (max most (length ranges))))
                              ranges)))
      (unwind-protect
           (let ((manager (rowpaint-test-manager (rowpaint-test-file dir "many/here.log") '())))
             ;; the rows in sight alone looked at for samples, not the 100 and more below them
             (true (< 0 (hash-table-count (tuatara:buffer-local manager 'rowpaint::rowpaint-samples)) 60))
             (tuatara.buffer:kill-buffer manager))
        (sb-int:unencapsulate 'rowpaint::rowpaint-highlights 'counted))
      (true (plusp most) "samples painted")
      (true (<= most 80) "~:d ranges painted in a frame of 40 rows" most))))

;;; Work in turn

(define-test (rowpaint beside-colours-carried-in-off-the-editor-thread)
  ;; the first change of many colours from beside the file carries them into the journal, made in the background
  (with-rowpaint-test (dir)
    (let* ((text (format nil "~a~{more ~d~%~}" *rowpaint-sample* (loop for i below 30 collect i)))
           (path (rowpaint-test-beside dir "c/carried.log"
                                       ;; two grounds in turn: 50 runs
                                       (loop for line from 1 to 50
                                             collect (format nil "+~c~d~c#ffffff~c~:[#aa0000~;#00aa00~]"
                                                             #\Tab line #\Tab #\Tab (evenp line)))
                                       :text text))
           (rowpaint::*rowpaint-now-most* 10)
           (here sb-thread:*current-thread*) (made 0))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (sb-int:encapsulate 'rowpaint::rowpaint-colours-journal 'thread
                            (lambda (function &rest arguments)
                              (when (eq sb-thread:*current-thread* here) (incf made))
                              (apply function arguments)))
        (unwind-protect (rowpaint-test-paint buffer state '((55 "#000000" "#ffffff")))
          (sb-int:unencapsulate 'rowpaint::rowpaint-colours-journal 'thread))
        (tuatara.buffer:kill-buffer buffer))
      (is = 0 made "the colours from beside made into lines on the editor's thread")
      (let ((kept (rowpaint-test-colours path)))
        (is = 51 (length kept))
        (is equal '(55 "#000000" "#ffffff") (assoc 55 kept))))))

(define-test (rowpaint clear-all-asked-without-a-stale-count)
  ;; asked to clear every line while a change is still being made, the question names no count it cannot know
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "a/all.log")) (asked '()))
      (sb-int:encapsulate 'tuatara:y-or-n-p* 'asked
                          (lambda (function prompt &rest arguments)
                            (declare (ignore function arguments))
                            (push prompt asked)
                            nil))
      (unwind-protect
           (rowpaint-test-keys path "C-c P C"
                               :before (lambda (buffer)
                                         (let ((state (rowpaint::rowpaint-state buffer)))
                                           (rowpaint-test-paint buffer state '((1 "#ffffff" "#000000")
                                                                               (2 "#ffffff" "#000000")))
                                           ;; a large change under way
                                           (setf (rowpaint::rowpaint-state-busy state) t))))
        (sb-int:unencapsulate 'tuatara:y-or-n-p* 'asked))
      (is = 1 (length asked))
      (false (search "2 lines" (first asked)) "~a" (first asked))
      (true (search "every painted line" (first asked)) "~a" (first asked)))))

(define-test (rowpaint pair-given-while-colours-are-read-in-kept)
  ;; a pair given in the manager while colours are being read in waits its turn, and is shown and kept after
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "p/given.log"))
           (from (rowpaint-test-file dir "p/in.rowpaint"
                                     (format nil "# tuatara-rowpaint 1~%# sha256 ~a~%+~c4~c#00ff00~c#000000~%"
                                             (rowpaint-test-sum) #\Tab #\Tab #\Tab))))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint::rowpaint-import-later buffer state from)
        (rowpaint::rowpaint-manager-change-live buffer state '(1) (constantly '("#123456")))
        (rowpaint-test-paint buffer state '())
        (is equal '("#123456") (gethash 1 (rowpaint::rowpaint-state-pairs state)))
        (is equal '("#00ff00" . "#000000") (rowpaint-test-at state 3))
        (tuatara.buffer:kill-buffer buffer))
      (multiple-value-bind (colours pairs) (rowpaint-test-kept *rowpaint-sample*)
        (is equal '("#123456") (gethash 1 pairs))
        (is equal '("#00ff00" . "#000000") (rowpaint::rowpaint-colours-at colours 3))))))

(define-test (rowpaint beside-pairs-alone-said-for-what-they-are)
  ;; a file of pairs alone beside a file is said to be one, not a file of colours for another version
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "o/own.log")) (pairs (make-hash-table)) (said ""))
      (setf (gethash 1 pairs) '("#ff0000"))
      (rowpaint-test-file dir "o/own.log.rowpaint" (rowpaint::rowpaint-pairs-text pairs))
      (with-messages-said (messages)
        (multiple-value-bind (buffer state) (rowpaint-test-visit path)
          (let ((note (or (rowpaint::rowpaint-state-note state) "")))
            (true (search "pairs of colours alone" note) "~a" note)
            (false (search "another version" note) "~a" note))
          (tuatara.buffer:kill-buffer buffer))
        (setf said (messages)))
      (true (search "pairs of colours alone" said) "~a" said))))

(define-test (rowpaint hidden-colours-stay-hidden-when-a-change-fails)
  ;; colours hidden are shown again by a change made, never by one that failed
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "h/hidden.log")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-paint buffer state '((2 "#ffffff" "#000000")))
        (setf (tuatara:buffer-local buffer 'rowpaint::rowpaint-hidden) t)
        (ignore-errors (rowpaint::rowpaint-change buffer state (list 3) (lambda (had) (declare (ignore had))
                                                                           (error "a change that fails"))))
        (true (tuatara:buffer-local buffer 'rowpaint::rowpaint-hidden))
        (rowpaint-test-paint buffer state '((4 "#ffffff" "#000000")))
        (false (tuatara:buffer-local buffer 'rowpaint::rowpaint-hidden))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (rowpaint copy-out-directory-found-in-the-background)
  ;; where colours are offered to be written or read is worked out away from the editor's thread, a drive that does
  ;; not answer never holding it, and the question comes up once it is known
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "w/where.log")) (here sb-thread:*current-thread*) (threads '()) (asked '()))
      (sb-int:encapsulate 'tuatara.defaults::copy-out-directory 'seen
                          (lambda (function &rest arguments)
                            (push sb-thread:*current-thread* threads)
                            (apply function arguments)))
      (sb-int:encapsulate 'tuatara:read-native-path 'asked
                          (lambda (function prompt &rest arguments)
                            (declare (ignore function arguments))
                            (push prompt asked)
                            nil))
      (unwind-protect
           (rowpaint-test-keys path (list "C-c P 1" (format nil "M-x ~a RET" (rimu-typed "rowpaint-export"))
                                          (lambda () (rowpaint-test-settle (lambda () asked)))
                                          :tick (format nil "M-x ~a RET" (rimu-typed "rowpaint-import"))
                                          (lambda () (rowpaint-test-settle (lambda () (cdr asked))))
                                          :tick))
        (sb-int:unencapsulate 'tuatara:read-native-path 'asked)
        (sb-int:unencapsulate 'tuatara.defaults::copy-out-directory 'seen))
      (is = 2 (length asked) "~s" asked)
      (is = 2 (length threads))
      (false (member here threads) "worked out on the editor's thread"))))

(defun rowpaint-test-chunks (root)
  "The chunks of ROOT, a store of a file's colours, in order, as a vector, and the line or place each counts from,
as a second."
  (let ((chunks (make-array 0 :adjustable t :fill-pointer 0)) (firsts (make-array 0 :adjustable t :fill-pointer 0)))
    (rowpaint::rowpaint-tree-walk (lambda (chunk first)
                                    (vector-push-extend chunk chunks)
                                    (vector-push-extend first firsts)
                                    nil)
                                  (rowpaint::rowpaint-runs-root-tree root))
    (values chunks firsts)))

(defun rowpaint-test-tree-problem (tree)
  "What is wrong with TREE, a tree of chunks, as a balanced tree: words, or NIL when nothing is."
  (labels ((check (node)
             ;; its height, after its sides are checked
             (if (null node)
                 0
                 (let ((left (check (rowpaint::rowpaint-node-left node)))
                       (right (check (rowpaint::rowpaint-node-right node))))
                   (cond ((> (abs (- left right)) 1)
                          (return-from rowpaint-test-tree-problem (format nil "sides ~d and ~d levels" left right)))
                         ((/= (rowpaint::rowpaint-node-height node) (1+ (max left right)))
                          (return-from rowpaint-test-tree-problem "a height wrong"))
                         ((/= (rowpaint::rowpaint-node-size node)
                              (+ 1 (rowpaint::rowpaint-tree-size (rowpaint::rowpaint-node-left node))
                                 (rowpaint::rowpaint-tree-size (rowpaint::rowpaint-node-right node))))
                          (return-from rowpaint-test-tree-problem "a size wrong"))
                         (t (1+ (max left right))))))))
    (check tree)
    nil))

(defun rowpaint-test-runs-problem (colours model &optional text)
  "What is wrong with COLOURS, a file's colours as runs, held against MODEL, a table from line to pair holding the
same colours, or NIL to look at the runs alone; with TEXT true, what is wrong with its painted text, MODEL then NIL:
words, or NIL when nothing is."
  (let ((root (rowpaint::rowpaint-root colours text)) (seen 0) (before nil)
        (counts (make-hash-table :test 'equal)) (pieces (make-hash-table :test 'equal)))
    (let ((problem (rowpaint-test-tree-problem (rowpaint::rowpaint-runs-root-tree root))))
      (when problem
        (return-from rowpaint-test-runs-problem problem)))
    (loop with chunks = (rowpaint-test-chunks root)
          for chunk across chunks
          for index from 0
          do (cond ((zerop (length chunk)) (return-from rowpaint-test-runs-problem "an empty chunk"))
                   ((> (length chunk) (* 3 rowpaint::*rowpaint-chunk-runs*))
                    (return-from rowpaint-test-runs-problem "a chunk past its size"))
                   ((and (< (1+ index) (length chunks))
                         (< (length chunk) (* 3 (floor rowpaint::*rowpaint-chunk-runs* 4))))
                    (return-from rowpaint-test-runs-problem (format nil "chunk ~d under a quarter full" index)))
                   ((/= 0 (svref chunk 0)) (return-from rowpaint-test-runs-problem "a chunk's first line wrong"))))
    (rowpaint::map-rowpaint-runs
     (lambda (first last pair)
       (cond ((> first last) (return-from rowpaint-test-runs-problem (format nil "run ~d-~d backwards" first last)))
             ((and before (<= first (second before)))
              (return-from rowpaint-test-runs-problem (format nil "run ~d-~d out of order" first last)))
             ((and before (= first (1+ (second before))) (equal pair (third before)))
              (return-from rowpaint-test-runs-problem (format nil "runs at ~d alike, not joined" first))))
       (when model
         (loop for line from first to last
               unless (equal pair (gethash line model))
                 do (return-from rowpaint-test-runs-problem (format nil "line ~d is ~s, not ~s" line pair
                                                                    (gethash line model)))))
       (incf seen (1+ (- last first)))
       (incf (gethash pair counts 0) (1+ (- last first)))
       (incf (gethash pair pieces 0))
       (setf before (list first last pair)))
     colours :text text)
    (when model
      (maphash (lambda (line pair)
                 (unless (equal pair (rowpaint::rowpaint-colours-at colours line))
                   (return-from rowpaint-test-runs-problem (format nil "line ~d not found as ~s" line pair))))
               model))
    (flet ((table-wrong-p (table wanted)
             (or (/= (hash-table-count table) (hash-table-count wanted))
                 (loop for pair being the hash-keys of wanted using (hash-value n)
                       thereis (/= n (gethash pair table 0))))))
      (cond ((and model (/= seen (hash-table-count model)))
             (format nil "~d lines in runs, ~d painted" seen (hash-table-count model)))
            ((/= seen (rowpaint::rowpaint-runs-root-painted root)) "the count of what is painted wrong")
            ((table-wrong-p (rowpaint::rowpaint-runs-root-counts root) counts) "a count by pair wrong")
            ((and (not text) (rowpaint::rowpaint-runs-root-pieces root)) "runs of lines counted by pair")
            ((and text (table-wrong-p (rowpaint::rowpaint-runs-root-pieces root) pieces))
             "a count of runs by pair wrong")
            ((/= (rowpaint::rowpaint-runs-count colours text) (loop for n being the hash-values of pieces sum n))
             "the count of runs wrong")))))

(defun rowpaint-test-tree-list (tree)
  "The chunks of TREE, a tree of chunks, in order, as a list of (CHUNK . BASE), each base as TREE's parent counts."
  (let ((chunks '()))
    (rowpaint::rowpaint-tree-walk (lambda (chunk base) (push (cons chunk base) chunks) nil) tree)
    (nreverse chunks)))

(define-test (rowpaint tree-of-chunks-agrees-with-a-list)
  ;; random joins, splits, slices, shifts and chunks put in place leave every tree balanced, its heights and sizes
  ;; right, and its chunks and what they count from as a plain list of them does; each chunk is found by its index
  ;; and by a place in it
  (let ((*random-state* (sb-ext:seed-random-state 1414)) (made 0) (checked 0))
    (labels ((chunk ()
               (vector 0 0 (incf made)))
             (model-of (count)
               ;; COUNT chunks counted from places in order, 10 apart
               (loop for k below count collect (cons (chunk) (* 10 k))))
             (tree-of (model)
               (rowpaint::rowpaint-tree-build (coerce (mapcar #'car model) 'simple-vector)
                                              (coerce (mapcar #'cdr model) 'simple-vector)))
             (shifted (model delta)
               (mapcar (lambda (each) (cons (car each) (+ delta (cdr each)))) model))
             (problem (tree model)
               (incf checked)
               (or (rowpaint-test-tree-problem tree)
                   (unless (= (rowpaint::rowpaint-tree-size tree) (length model)) "the size wrong")
                   (let ((have (rowpaint-test-tree-list tree)))
                     (unless (and (= (length have) (length model))
                                  (every (lambda (a b) (and (eq (car a) (car b)) (= (cdr a) (cdr b)))) have model))
                       (format nil "chunks from ~s, not ~s" (mapcar #'cdr have) (mapcar #'cdr model))))
                   (loop for (chunk . base) in model
                         for index from 0
                         unless (multiple-value-bind (found found-base) (rowpaint::rowpaint-tree-nth tree index)
                                  (and (eq found chunk) (= found-base base)))
                           return (format nil "chunk ~d not found by its index" index)
                         unless (= index (rowpaint::rowpaint-tree-index-at tree (+ base 5)))
                           return (format nil "chunk ~d not found by a place in it" index)))))
      (dotimes (step 3000)
        (let* ((model (model-of (random 60))) (tree (tree-of model)) (count (length model))
               (index (random (1+ count))) (delta (- (random 1003) 2)) (wrong nil))
          (flet ((check (tree model label)
                   (let ((problem (problem tree model)))
                     (when (and problem (not wrong))
                       (setf wrong (format nil "~a: ~a" label problem))))))
            (case (random 5)
              (0 (multiple-value-bind (left right) (rowpaint::rowpaint-tree-split tree index)
                   (check left (subseq model 0 index) "split, before")
                   (check right (subseq model index) "split, after")
                   (check (rowpaint::rowpaint-tree-concatenate left right) model "joined again")))
              (1 (let* ((end (+ index (random (1+ (- count index)))))
                        (slice (rowpaint::rowpaint-tree-slice tree index end)))
                   (check slice (subseq model index end) "slice")
                   (check (rowpaint::rowpaint-tree-shifted slice delta) (shifted (subseq model index end) delta)
                          "slice shifted")))
              (2 (let* ((other (model-of (random 200))) (other-tree (tree-of other)) (chunk (chunk))
                        (end (* 10 count)) (other-end (* 10 (length other))))
                   ;; trees of any heights joined around one chunk, what follows moved past what comes before
                   (check (rowpaint::rowpaint-tree-join tree chunk end
                                                        (rowpaint::rowpaint-tree-shifted other-tree (+ end 10)))
                          (append model (list (cons chunk end)) (shifted other (+ end 10)))
                          "joined, the left lower")
                   (check (rowpaint::rowpaint-tree-join other-tree chunk other-end
                                                        (rowpaint::rowpaint-tree-shifted tree (+ other-end 10)))
                          (append other (list (cons chunk other-end)) (shifted model (+ other-end 10)))
                          "joined, the right lower")))
              (3 (when (< index count)
                   (let ((chunk (chunk)) (base (+ (cdr (nth index model)) (random 2))))
                     (check (rowpaint::rowpaint-tree-replace tree index chunk base delta)
                            (append (subseq model 0 index) (list (cons chunk base))
                                    (shifted (subseq model (1+ index)) delta))
                            "a chunk put in place"))))
              (4 (when (plusp count)
                   (multiple-value-bind (rest last base) (rowpaint::rowpaint-tree-split-last tree)
                     (check rest (butlast model) "all but the last")
                     (unless (and (eq last (car (car (last model)))) (= base (cdr (car (last model)))))
                       (setf wrong "the last chunk split off wrong")))
                   (multiple-value-bind (last base) (rowpaint::rowpaint-tree-nth tree (1- count))
                     (unless (and (eq last (car (car (last model)))) (= base (cdr (car (last model)))))
                       (setf wrong "the last chunk wrong"))))))
            ;; a tree whose nodes count from shifts of their own, taken apart and joined the same way
            (when (> count 1)
              (let* ((at (random count))
                     (moved (rowpaint::rowpaint-tree-replace tree at (chunk) (cdr (nth at model)) delta))
                     (moved-model (rowpaint-test-tree-list moved)))
                (multiple-value-bind (left right) (rowpaint::rowpaint-tree-split moved index)
                  (check left (subseq moved-model 0 index) "a moved tree split, before")
                  (check (rowpaint::rowpaint-tree-concatenate left right) moved-model "a moved tree joined again"))))
            (when wrong
              (true nil "step ~d: ~a" step wrong)
              (return)))))
      (true (> checked 6000) "~d trees checked" checked))))

(define-test (rowpaint runs-agree-with-a-table)
  ;; random paints, clears and recolours of ranges give the colours a plain table of lines gives, the runs sorted,
  ;; apart and joined when alike, the changes said line for line, and a copy taken before a change left as it was
  (let ((*random-state* (sb-ext:seed-random-state 1212))
        (pairs '(("#ff0000" . "#000000") ("#00ff00" . "#000000") ("#0000ff" . "#ffffff")))
        (most-chunks 0))
    (dotimes (round 9)
      (let ((colours (rowpaint::make-rowpaint-colours)) (model (make-hash-table)) (problem nil)
            (size (nth (mod round 3) '(3000 60 20000))) (longest (nth (mod round 3) '(50 50 4))))
        (dotimes (step 600)
          (let* ((lines (if (zerop (random 40))
                            :all
                            (loop repeat (1+ (random (if (zerop (random 4)) 40 3)))
                                  collect (let ((first (random size)))
                                            (if (zerop (random 3)) first (cons first (+ first (random longest))))))))
                 (kind (random 5))
                 (given (nth (random 3) pairs))
                 (answer (nth (random 3) pairs))
                 (function (case kind
                             ((0 1) (constantly answer))
                             (2 (constantly nil))
                             (3 (lambda (had) (and had given)))
                             (t (lambda (had) (and had (cons (car had) (cdr given)))))))
                 (before (rowpaint::rowpaint-runs-snapshot colours))
                 (kept (alexandria:copy-hash-table model))
                 (wanted '()) (expected-count 0) (expected-deltas (make-hash-table :test 'equal)))
            ;; the same change made line by line on the table
            (flet ((change (line)
                     (let* ((had (gethash line model)) (now (funcall function had)))
                       (unless (equal had now)
                         (push (cons line now) wanted)
                         (incf expected-count)
                         (when had (decf (gethash had expected-deltas 0)))
                         (when now (incf (gethash now expected-deltas 0)))
                         (if now (setf (gethash line model) now) (remhash line model))))))
              (if (eq lines :all)
                  (dolist (line (loop for line being the hash-keys of kept collect line)) (change line))
                  (let ((seen (make-hash-table)))
                    (dolist (each lines)
                      (loop for line from (if (consp each) (car each) each) to (if (consp each) (cdr each) each)
                            unless (gethash line seen)
                              do (setf (gethash line seen) t) (change line))))))
            (multiple-value-bind (changes count deltas) (rowpaint::rowpaint-change-runs colours lines function)
              (setf problem
                    (or (rowpaint-test-runs-problem colours model)
                        (rowpaint-test-runs-problem before kept)
                        (and (/= count expected-count) (format nil "~d lines changed, not ~d" count expected-count))
                        (let ((said (sort (loop for (first last . now) in changes
                                                append (loop for line from first to last collect (cons line now)))
                                          #'< :key #'car)))
                          (and (not (equal said (sort wanted #'< :key #'car))) "the changes said wrong"))
                        (loop for pair being the hash-keys of expected-deltas using (hash-value change)
                              unless (= change (gethash pair deltas 0))
                                return (format nil "~s changed by ~d, not ~d" pair (gethash pair deltas 0) change))
                        (loop for (this next) on changes
                              while next
                              unless (> (first next) (second this)) return "changes out of order"))))
            (setf most-chunks (max most-chunks (rowpaint::rowpaint-tree-size
                                                        (rowpaint::rowpaint-runs-root-tree
                                                         (rowpaint::rowpaint-root colours)))))
            (when problem
              (return))))
        (false problem "round ~d: ~a" round problem)))
    (true (> most-chunks 2) "runs in ~d chunks at most" most-chunks)
    ;; the first run of a chunk recoloured as the run before it, in a chunk not touched, joins it
    (let ((colours (rowpaint::make-rowpaint-colours)) (model (make-hash-table)))
      (dotimes (line 1000)
        (let ((pair (nth (mod line 2) pairs)))
          (rowpaint::rowpaint-change-runs colours (list line) (constantly pair))
          (setf (gethash line model) pair)))
      (let ((first (aref (nth-value 1 (rowpaint-test-chunks (rowpaint::rowpaint-root colours))) 1)))
        (rowpaint::rowpaint-change-runs colours (list first) (constantly (gethash (1- first) model)))
        (setf (gethash first model) (gethash (1- first) model)))
      (false (rowpaint-test-runs-problem colours model)))))

;;; One change copies only the chunks it meets

(defun rowpaint-test-follow (colours &rest edits)
  "Make COLOURS follow EDITS, each a list (FIRST-LINE FIRST-COLUMN LAST-LINE LAST-COLUMN LINES COLUMNS) from 0, as
FOLLOW-EDITS tells one; true when they changed."
  (rowpaint::rowpaint-follow-edits colours (coerce (loop for edit in edits append edit) '(simple-array fixnum (*)))))

(define-test (rowpaint painted-lines-follow-lines-added-and-taken-away)
  ;; lines 3 to 10 painted: a line end typed at the end of line 5 opens an unpainted line 6 and moves the rest on;
  ;; line 5 taken away whole closes the gap; text typed in a line moves nothing and makes nothing
  (let ((colours (rowpaint::make-rowpaint-colours)) (red '("#ff0000" . nil)))
    (rowpaint::rowpaint-change-runs colours '((2 . 9)) (constantly red))
    (true (rowpaint-test-follow colours '(4 6 4 6 1 0)))
    (is equal '(2 3 4 6 7 8 9 10) (rowpaint-test-lines colours))
    (true (rowpaint-test-follow colours '(5 0 6 0 0 0)) "line 6, unpainted, taken away whole")
    (is equal '(2 3 4 5 6 7 8 9) (rowpaint-test-lines colours))
    (true (rowpaint-test-follow colours '(2 0 2 0 1 0)) "a line end typed at the start of line 3")
    (is equal '(3 4 5 6 7 8 9 10) (rowpaint-test-lines colours))
    (let ((roots (rowpaint::rowpaint-colours-roots colours)))
      (false (rowpaint-test-follow colours '(5 2 5 2 0 1)) "a character typed in line 6")
      (true (eq roots (rowpaint::rowpaint-colours-roots colours))))
    (true (rowpaint-test-follow colours '(4 3 6 1 0 0)) "the end of line 5 to the start of line 7 taken away")
    (is equal '(3 4 5 6 7 8) (rowpaint-test-lines colours) "line 5 keeps its colours, 6 and 7 go")
    (is equal '(nil) (list (rowpaint-test-runs-problem colours nil)))))

(define-test (rowpaint painted-text-follows-edits-in-its-line)
  ;; 1:5-1:10 painted: typed inside it widens it, typed just before it moves it, typed just after it leaves it;
  ;; text taken away inside narrows it, and all of it taken away takes it away
  (let ((green '("#00ff00" . nil)))
    (flet ((piece (&rest edits)
             (let ((colours (rowpaint::make-rowpaint-colours)))
               (rowpaint::rowpaint-change-runs colours '() (constantly green)
                                               (list (cons (rowpaint::rowpaint-position 0 4)
                                                           (rowpaint::rowpaint-position 0 9))))
               (apply #'rowpaint-test-follow colours edits)
               (mapcar (lambda (piece) (list (first piece) (second piece))) (rowpaint-test-pieces colours)))))
      (is equal '(((0 4) (0 10))) (piece '(0 6 0 6 0 1)) "1:5-1:11")
      (is equal '(((0 5) (0 10))) (piece '(0 4 0 4 0 1)) "moved on")
      (is equal '(((0 4) (0 9))) (piece '(0 10 0 10 0 1)) "as it was")
      (is equal '(((0 7) (0 12))) (piece '(0 0 0 0 0 3)) "three typed before it")
      (is equal '(((1 4) (1 9))) (piece '(0 0 0 0 1 0)) "a line end typed before it")
      (is equal '(((0 4) (0 7))) (piece '(0 5 0 7 0 0)) "two taken away inside")
      (is equal '() (piece '(0 4 0 10 0 0)) "all taken away")
      (is equal '(((0 2) (0 4))) (piece '(0 2 0 7 0 0)) "its start taken away with what was before it")
      (is equal '(((0 4) (1 3))) (piece '(0 6 0 6 1 0)) "a line end typed inside it: it goes on to the next line"))))

(define-test (rowpaint edits-followed-at-small-cost)
  ;; 100,000 runs of lines painted apart: a character typed in a painted line makes nothing, and a line end typed
  ;; near the start makes the one chunk it meets again and a few nodes of the tree, never the runs after it again
  (let ((colours (rowpaint::make-rowpaint-colours)))
    (rowpaint::rowpaint-change-runs colours (loop for line below 200000 by 2 collect line)
                                    (constantly '("#ff0000" . nil)))
    (let ((typed (coerce '(10 3 10 3 0 1) '(simple-array fixnum (*))))
          (line-end (coerce '(10 3 10 3 1 0) '(simple-array fixnum (*))))
          (taken (coerce '(10 3 11 0 0 0) '(simple-array fixnum (*)))))
      (rowpaint::rowpaint-follow-edits colours typed)
      (let* ((before (sb-ext:get-bytes-consed))
             (made (progn (rowpaint::rowpaint-follow-edits colours typed) (- (sb-ext:get-bytes-consed) before))))
        (is = 0 made "octets made for a character typed"))
      ;; on average over many keys, a line end typed and taken away again
      (let ((before (sb-ext:get-bytes-consed)))
        (dotimes (n 100)
          (rowpaint::rowpaint-follow-edits colours line-end)
          (rowpaint::rowpaint-follow-edits colours taken))
        (let ((made (round (- (sb-ext:get-bytes-consed) before) 200)))
          (format t "~&rowpaint line end typed among 100,000 runs: ~:d octets~%" made)
          ;; the chunk met made again and the nodes down to it come to about 3 KB; chunks of 256 runs and the tree
          ;; split and joined around them came to 9 KB, three chunks gathered and cut again to 28 KB
          (true (< made 5000) "~:d octets made for a line end typed" made)))
      (rowpaint::rowpaint-follow-edits colours line-end)
      (is equal '("#ff0000" . nil) (rowpaint::rowpaint-colours-at colours 199999) "the last run moved on a line")
      (is eq nil (rowpaint-test-runs-problem colours nil)))))

(define-test (rowpaint character-typed-before-a-piece-at-small-cost)
  ;; 50,000 pieces of text painted: a character typed before one on its line makes the chunk it meets again, not
  ;; those beside it
  (let ((colours (rowpaint::make-rowpaint-colours))
        (typed (coerce '(100001 2 100001 2 0 1) '(simple-array fixnum (*))))
        (taken (coerce '(100001 2 100001 3 0 0) '(simple-array fixnum (*)))))
    (rowpaint::rowpaint-change-runs colours '() (constantly '("#00ff00" . nil))
                                    (loop for line from 1 below 200000 by 4
                                          collect (cons (rowpaint::rowpaint-position line 5)
                                                        (rowpaint::rowpaint-position line 9))))
    (rowpaint::rowpaint-follow-edits colours typed)
    (rowpaint::rowpaint-follow-edits colours taken)
    ;; on average over many keys, a character typed and taken away again
    (let ((before (sb-ext:get-bytes-consed)))
      (dotimes (n 100)
        (rowpaint::rowpaint-follow-edits colours typed)
        (rowpaint::rowpaint-follow-edits colours taken))
      (let ((made (round (- (sb-ext:get-bytes-consed) before) 200)))
        (format t "~&rowpaint character typed before a piece among 50,000: ~:d octets~%" made)
        ;; the chunk met made again and the nodes down to it come to about 3.5 KB; chunks of 256 runs and the
        ;; tree split and joined around them came to 8 KB, three chunks gathered and cut again to 42 KB
        (true (< made 6000) "~:d octets made" made)))
    (rowpaint::rowpaint-follow-edits colours typed)
    (rowpaint::rowpaint-follow-edits colours typed)
    (is equal '(((100001 7) (100001 11))) (mapcar (lambda (piece) (list (first piece) (second piece)))
                                                  (remove 100001 (rowpaint-test-pieces colours)
                                                          :key #'caar :test-not #'=)))))

(define-test (rowpaint line-end-among-runs-and-pieces-at-small-cost)
  ;; 100,000 runs of lines and 50,000 pieces of text: a line end typed in line 1000 (from 0) and taken away again moves
  ;; every run and piece after it, and makes for each store one small chunk and the nodes down to it
  (let ((colours (rowpaint::make-rowpaint-colours))
        (line-end (coerce '(1000 3 1000 3 1 0) '(simple-array fixnum (*))))
        (taken (coerce '(1000 3 1001 0 0 0) '(simple-array fixnum (*)))))
    (rowpaint::rowpaint-set-runs colours (coerce (loop for n below 100000 collect (cons (* 2 n) (* 2 n))) 'vector)
                                 (coerce (loop for n below 100000 collect (if (evenp n) '("#ff0000") '("#00ff00")))
                                         'vector))
    (rowpaint::rowpaint-change-runs colours '() (constantly '("#0000ff" . nil))
                                    (loop for line from 1 below 200000 by 4
                                          collect (cons (rowpaint::rowpaint-position line 5)
                                                        (rowpaint::rowpaint-position line 9))))
    (rowpaint::rowpaint-follow-edits colours line-end)
    (rowpaint::rowpaint-follow-edits colours taken)
    (let ((before (sb-ext:get-bytes-consed)))
      (dotimes (n 100)
        (rowpaint::rowpaint-follow-edits colours line-end)
        (rowpaint::rowpaint-follow-edits colours taken))
      (let ((made (round (- (sb-ext:get-bytes-consed) before) 200)))
        (format t "~&rowpaint line end typed among 100,000 runs and 50,000 pieces: ~:d octets~%" made)
        ;; a chunk of 64 runs made again in each store and the nodes down to it come to about 6 KB; chunks of 256
        ;; runs and the tree split and joined around them came to 17 KB
        (true (< made 9000) "~:d octets made for a line end typed" made)))
    (rowpaint::rowpaint-follow-edits colours line-end)
    (is equal '("#00ff00") (rowpaint::rowpaint-colours-at colours 1003) "the run of line 1002 (from 0) moved on a line")
    (is equal '(((1002 5) (1002 9))) (mapcar (lambda (piece) (list (first piece) (second piece)))
                                             (remove 1002 (rowpaint-test-pieces colours) :key #'caar :test-not #'=))
        "the piece of line 1001 (from 0) moved on a line")
    (is eq nil (rowpaint-test-runs-problem colours nil))
    (is eq nil (rowpaint-test-runs-problem colours nil t))))

(defun rowpaint-test-follow-model (model edit)
  "MODEL, a vector of the pair of each line from 0, as EDIT (ROWPAINT-TEST-FOLLOW) leaves it, by the rule a line
keeps its colours by."
  (destructuring-bind (first-line first-column last-line last-column lines columns) edit
    (declare (ignore last-column columns))
    (let ((made (make-list (1+ lines))))
      (if (plusp first-column)
          (setf (first made) (aref model first-line))
          (setf (car (last made)) (aref model last-line)))
      (coerce (append (coerce (subseq model 0 first-line) 'list) made
                      (coerce (subseq model (1+ last-line)) 'list))
              'vector))))

(define-test (rowpaint painted-lines-follow-random-edits-as-a-table)
  ;; random paints and edits of a file of many lines leave the lines painted as a plain table of them does, and the
  ;; runs and painted text sorted, apart, joined and counted
  (let ((*random-state* (sb-ext:seed-random-state 1313))
        (pairs '(("#ff0000" . "#000000") ("#00ff00" . "#000000"))))
    (dotimes (round 4)
      (let ((colours (rowpaint::make-rowpaint-colours)) (model (make-array 3000 :initial-element nil)))
        (dotimes (step 400)
          (if (zerop (random 3))
              (let* ((first (random 2900)) (last (+ first (random (if (zerop round) 3 60))))
                     (pair (nth (random 2) pairs)))
                (rowpaint::rowpaint-change-runs colours (list (cons first last)) (constantly pair)
                                                (list (cons (rowpaint::rowpaint-position (random 2900) (random 20))
                                                            (rowpaint::rowpaint-position (+ 2900 (random 10))
                                                                                         (random 20)))))
                (loop for line from first to last do (setf (aref model line) pair)))
              (let* ((first-line (random 2900)) (last-line (+ first-line (random 4)))
                     (edit (list first-line (random 3) last-line (random 3) (random 3) (random 3))))
                (when (and (= first-line last-line) (< (fourth edit) (second edit)))
                  (rotatef (second edit) (fourth edit)))
                (apply #'rowpaint-test-follow colours (list edit))
                (setf model (rowpaint-test-follow-model model edit))
                (when (< (length model) 3000)
                  (setf model (concatenate 'vector model (make-array (- 3000 (length model)) :initial-element nil))))))
          (let ((problem (or (rowpaint-test-runs-problem colours nil) (rowpaint-test-runs-problem colours nil t)
                             (loop for line below 2800
                                   unless (equal (aref model line) (rowpaint::rowpaint-colours-at colours line))
                                     return (format nil "line ~d is ~s, not ~s" line
                                                    (rowpaint::rowpaint-colours-at colours line) (aref model line))))))
            (when problem
              (true nil "round ~d step ~d: ~a" round step problem)
              (return))))))))

;;; The edits of one change followed in one pass

(defun rowpaint-test-random-change (lines)
  "A change of a text of LINES lines as FOLLOW-EDITS tells it, a list of edits (ROWPAINT-TEST-FOLLOW) in the order
of their places and apart: one to forty, now and then several on one line, some joining lines or putting them in."
  (let ((edits '()) (line (random lines)) (column -1))
    (dotimes (k (if (zerop (random 3)) 1 (1+ (random 40))))
      (let* ((last-line (+ line (if (zerop (random 2)) 0 (random 3))))
             (first-column (if (minusp column) (random 14) (+ column (random 3))))
             (last-column (if (= line last-line) (+ first-column (random 4)) (random 14))))
        (push (list line first-column last-line last-column (if (zerop (random 2)) 0 (random 3)) (random 4)) edits)
        (if (and (= line last-line) (zerop (random 3)))
            (setf column (1+ last-column))
            (setf column -1 line (+ last-line 1 (random (if (zerop (random 3)) 2 40)))))))
    (nreverse edits)))

(define-test (rowpaint changes-of-many-edits-follow-as-each-edit-alone)
  ;; colours of thousands of runs and pieces, across many chunks: a change of many edits, followed in one pass,
  ;; leaves them as each of its edits followed alone does, the last first, and the chunks, tree and counts sound
  (let ((*random-state* (sb-ext:seed-random-state 2718))
        (pairs '(("#ff0000" . nil) ("#00ff00" . nil) ("#0000ff" . "#000000"))))
    (flet ((made ()
             (let ((colours (rowpaint::make-rowpaint-colours)) (runs (make-array 3000)) (given (make-array 3000))
                   (pieces (make-array 1500)) (piece-pairs (make-array 1500)))
               (dotimes (n 3000)
                 (setf (svref runs n) (cons (* 2 n) (* 2 n)) (svref given n) (nth (mod n 2) pairs)))
               (dotimes (n 1500)
                 (setf (svref pieces n) (cons (rowpaint::rowpaint-position (* 4 n) 2)
                                              (rowpaint::rowpaint-position (* 4 n) 6))
                       (svref piece-pairs n) (nth (mod n 3) pairs)))
               (rowpaint::rowpaint-set-runs colours runs given pieces piece-pairs)
               colours)))
      (let ((together (made)) (alone (made)))
        (dotimes (step 300)
          (if (zerop (random 8))
              (let ((lines (list (let ((first (random 6000))) (cons first (+ first (random 300))))))
                    (pieces (list (let ((line (random 6000)))
                                    (cons (rowpaint::rowpaint-position line (random 8))
                                          (rowpaint::rowpaint-position (+ line (random 3)) (+ 8 (random 8)))))))
                    (pair (nth (random 3) pairs)))
                (dolist (colours (list together alone))
                  (rowpaint::rowpaint-change-runs colours lines (constantly pair) pieces)))
              (let ((edits (rowpaint-test-random-change 6000)))
                (apply #'rowpaint-test-follow together edits)
                (dolist (edit (reverse edits))
                  (rowpaint-test-follow alone edit))))
          (let ((problem (or (rowpaint-test-runs-problem together nil) (rowpaint-test-runs-problem together nil t)
                             (and (not (equal (rowpaint-test-pieces together) (rowpaint-test-pieces alone)))
                                  "the painted text differs")
                             (and (not (equal (rowpaint-test-lines together) (rowpaint-test-lines alone)))
                                  "the painted lines differ")
                             (loop for line in (rowpaint-test-lines alone)
                                   unless (equal (rowpaint::rowpaint-colours-at together line)
                                                 (rowpaint::rowpaint-colours-at alone line))
                                     return (format nil "line ~d in another pair" line)))))
            (when problem
              (true nil "step ~d: ~a" step problem)
              (return))))
        (true (> (rowpaint::rowpaint-tree-size (rowpaint::rowpaint-runs-root-tree (rowpaint::rowpaint-root together)))
                 4)
              "the runs in many chunks")))))

(define-test (rowpaint edits-at-one-place-follow-as-each-edit-alone)
  ;; two pieces apart in one pair; one change puts a character in at column 3 and takes columns 3 and 4 away there:
  ;; the second edit joins the pieces, so the first, followed after it, widens the one piece they make
  (let ((colours (rowpaint::make-rowpaint-colours)))
    (rowpaint::rowpaint-change-runs colours '() (constantly '("#00ff00" . nil))
                                    (list (cons (rowpaint::rowpaint-position 0 0) (rowpaint::rowpaint-position 0 1))
                                          (cons (rowpaint::rowpaint-position 0 4) (rowpaint::rowpaint-position 0 5))))
    (true (rowpaint-test-follow colours '(0 2 0 2 0 1) '(0 2 0 4 0 0)))
    (is equal '(((0 0) (0 4))) (mapcar (lambda (piece) (list (first piece) (second piece)))
                                       (rowpaint-test-pieces colours)))))

(define-test (rowpaint many-cursors-on-one-line-followed-at-small-cost)
  ;; 2,000 pieces on one line and a character typed after each, as 2,000 cursors do: each piece moved on once by
  ;; the columns put in before it, not once by each edit before it on the line
  (let ((colours (rowpaint::make-rowpaint-colours)) (count 2000))
    (rowpaint::rowpaint-change-runs colours '() (constantly '("#00ff00" . nil))
                                    (loop for n below count
                                          collect (cons (rowpaint::rowpaint-position 5 (* 4 n))
                                                        (rowpaint::rowpaint-position 5 (1+ (* 4 n))))))
    (let ((edits (coerce (loop for n below count append (list 5 (+ 3 (* 4 n)) 5 (+ 3 (* 4 n)) 0 1))
                         '(simple-array fixnum (*))))
          (before (sb-ext:get-bytes-consed)))
      (true (rowpaint::rowpaint-follow-edits colours edits))
      (let ((made (- (sb-ext:get-bytes-consed) before)))
        (format t "~&rowpaint 2,000 cursors on one line of 2,000 pieces: ~:d octets~%" made)
        (true (< made 4000000) "~:d octets made" made)))
    (is equal '((5 9995) (5 9996)) (let ((last (car (last (rowpaint-test-pieces colours)))))
                                     (list (first last) (second last))))))

(define-test (rowpaint replacements-side-by-side-followed-in-one-pass)
  ;; 5,000 characters each replaced by one, side by side on a line, as replacing all of a run of one letter does,
  ;; with a piece later on the line: one pass over the text, not a pass for each edit that touches the one before
  (let ((colours (rowpaint::make-rowpaint-colours)) (count 5000))
    (rowpaint::rowpaint-change-runs colours '() (constantly '("#00ff00" . nil))
                                    (list (cons (rowpaint::rowpaint-position 5 6000)
                                                (rowpaint::rowpaint-position 5 6003))))
    (let ((edits (coerce (loop for n below count append (list 5 n 5 (1+ n) 0 2)) '(simple-array fixnum (*))))
          (before (sb-ext:get-bytes-consed)))
      (true (rowpaint::rowpaint-follow-edits colours edits))
      (let ((made (- (sb-ext:get-bytes-consed) before)))
        (format t "~&rowpaint 5,000 replacements side by side: ~:d octets~%" made)
        ;; about 500 octets an edit; a pass for each came to 1,900
        (true (< made 5000000) "~:d octets made" made)))
    (is equal '(((5 11000) (5 11003))) (mapcar (lambda (piece) (list (first piece) (second piece)))
                                               (rowpaint-test-pieces colours)))))

(define-test (rowpaint change-of-many-edits-followed-at-small-cost)
  ;; one change putting a space at the start of 20,000 lines among 100,000 pieces of painted text, as indenting a
  ;; region does: followed in one pass, it makes a few hundred octets an edit, not the chunks met again for each
  (let ((colours (rowpaint::make-rowpaint-colours)) (edits (make-array (* 6 20000) :element-type 'fixnum)))
    (rowpaint::rowpaint-change-runs colours '() (constantly '("#00ff00" . nil))
                                    (loop for line below 400000 by 4
                                          collect (cons (rowpaint::rowpaint-position line 2)
                                                        (rowpaint::rowpaint-position line 6))))
    (dotimes (k 20000)
      (replace edits (list (+ 200000 k) 0 (+ 200000 k) 0 0 1) :start1 (* 6 k)))
    (let ((before (sb-ext:get-bytes-consed)))
      (true (rowpaint::rowpaint-follow-edits colours edits))
      (let ((made (- (sb-ext:get-bytes-consed) before)))
        (format t "~&rowpaint 20,000 edits in one change among 100,000 pieces: ~:d octets~%" made)
        (true (< made 8000000) "~:d octets made" made)))
    (is equal '(((200000 3) (200000 7)) ((200004 3) (200004 7)))
        (mapcar (lambda (piece) (list (first piece) (second piece)))
                (remove-if-not (lambda (piece) (<= 200000 (caar piece) 200004)) (rowpaint-test-pieces colours))))
    (is equal '((220000 2) (220000 6))
        (let ((piece (find 220000 (rowpaint-test-pieces colours) :key #'caar)))
          (list (first piece) (second piece))))
    (is eq nil (rowpaint-test-runs-problem colours nil t))))

(define-test (rowpaint one-paint-shares-the-chunks-it-does-not-meet)
  ;; one line painted near the top of colours of 100,000 runs, in a pair of its own or joining the runs beside it:
  ;; every chunk but a few is the chunk before, shared, never a copy of each chunk after it
  (let ((pairs '(("#ff0000" . nil) ("#00ff00" . nil) ("#0000ff" . nil))))
    (dolist (pair (list (third pairs) (first pairs)))
      (let* ((count 100000) (colours (rowpaint::make-rowpaint-colours)) (model (make-hash-table))
             (runs (make-array count)) (given (make-array count)))
        ;; every other line, two pairs in turn
        (dotimes (n count)
          (setf (aref runs n) (cons (* 2 n) (* 2 n)) (aref given n) (nth (mod n 2) pairs)
                (gethash (* 2 n) model) (nth (mod n 2) pairs)))
        (rowpaint::rowpaint-set-runs colours runs given)
        (let ((before (rowpaint-test-chunks (rowpaint::rowpaint-root colours)))
              (old (make-hash-table :test 'eq)))
          (loop for chunk across before do (setf (gethash chunk old) t))
          ;; between lines 1000 and 1002, both in the first pair
          (rowpaint::rowpaint-change-runs colours '(1001) (constantly pair))
          (setf (gethash 1001 model) pair)
          (let* ((after (rowpaint-test-chunks (rowpaint::rowpaint-root colours)))
                 (shared (count-if (lambda (chunk) (gethash chunk old)) after)))
            (true (>= shared (- (length before) 3)) "~s: ~d of ~d chunks shared" pair shared (length before))
            (false (rowpaint-test-runs-problem colours model))))))))

;;; A change costs the chunks it meets, not every chunk

(defun rowpaint-test-change-garbage (runs &optional follow)
  "The octets one change of one line makes on average in colours of RUNS runs of
one line each, on every other line in two pairs in turn, a line between two
runs painted and then cleared; with FOLLOW true, a line end typed at the start
of line 11 and taken away again, as FOLLOW-EDITS tells it. And how many chunks
the runs are in, and the microseconds a change took on average."
  (let ((colours (rowpaint::make-rowpaint-colours)) (pairs (vector '("#ff0000" . nil) '("#00ff00" . nil)))
        (lines (make-array runs)) (given (make-array runs))
        (paint (constantly '("#0000ff" . nil))) (clear (constantly nil))
        (typed (coerce '(10 0 10 0 1 0) '(simple-array fixnum (*))))
        (taken (coerce '(10 0 11 0 0 0) '(simple-array fixnum (*))))
        (*random-state* (sb-ext:seed-random-state 1216)))
    (dotimes (n runs)
      (setf (svref lines n) (cons (* 2 n) (* 2 n)) (svref given n) (svref pairs (mod n 2))))
    (rowpaint::rowpaint-set-runs colours lines given)
    (let ((gaps (loop repeat 200 collect (list (1+ (* 2 (random runs)))))))
      (tuatara.bench::wait-for-others-quiet)
      (let ((before (tuatara.bench::bytes-consed)) (began (get-internal-real-time)))
        (dolist (gap gaps)
          (cond (follow (rowpaint::rowpaint-follow-edits colours typed)
                        (rowpaint::rowpaint-follow-edits colours taken))
                (t (rowpaint::rowpaint-change-runs colours gap paint)
                   (rowpaint::rowpaint-change-runs colours gap clear))))
        (values (round (- (tuatara.bench::bytes-consed) before) (* 2 (length gaps)))
                (rowpaint::rowpaint-tree-size (rowpaint::rowpaint-runs-root-tree (rowpaint::rowpaint-root colours)))
                (round (* 1000000 (- (get-internal-real-time) began))
                       (* 2 (length gaps) internal-time-units-per-second)))))))

(define-test (rowpaint one-line-change-garbage-apart-from-the-chunk-count)
  ;; a one-line change in colours of 1,000,000 runs makes no more than twice what it makes in colours of 40 chunks:
  ;; the chunks it does not meet are shared, not copied
  (multiple-value-bind (small small-chunks) (rowpaint-test-change-garbage 5120)
    (multiple-value-bind (large large-chunks) (rowpaint-test-change-garbage 1000000)
      (format t "~&rowpaint garbage per one-line change: ~:d octets in ~:d chunks, ~:d in ~:d~%"
              small small-chunks large large-chunks)
      (true (> large-chunks (* 50 small-chunks)) "~:d chunks and ~:d" small-chunks large-chunks)
      (true (<= large (* 2 small)) "~:d octets a change in ~:d chunks, ~:d in ~:d" large large-chunks small
            small-chunks))))

(define-test (rowpaint line-end-followed-at-a-cost-apart-from-the-chunk-count)
  ;; a line end typed near the start of colours of 1,000,000 runs, and taken away, moves every run after it by a
  ;; few nodes of the tree of chunks: it makes no more than half as much again as in colours of 40 chunks, and
  ;; takes well under a millisecond
  (multiple-value-bind (small small-chunks) (rowpaint-test-change-garbage 5120 t)
    (multiple-value-bind (large large-chunks microseconds) (rowpaint-test-change-garbage 1000000 t)
      (format t "~&rowpaint garbage per line end followed: ~:d octets in ~:d chunks, ~:d in ~:d, ~:d us~%"
              small small-chunks large large-chunks microseconds)
      (true (< microseconds 1000) "~:d microseconds a line end" microseconds)
      (true (<= (* 2 large) (* 3 small)) "~:d octets a line end in ~:d chunks, ~:d in ~:d" large large-chunks small
            small-chunks))))

(define-test (rowpaint backwards-range-refused)
  ;; a range of lines or of text whose first is past its last is an error, the colours left as they were
  (let ((colours (rowpaint::make-rowpaint-colours)) (pair '("#ff0000" . nil)))
    (rowpaint::rowpaint-change-runs colours '((0 . 9)) (constantly pair))
    (fail (rowpaint::rowpaint-change-runs colours '((5 . 3)) (constantly nil)) 'error)
    (let ((backwards (cons (rowpaint::rowpaint-position 1 5) (rowpaint::rowpaint-position 1 2))))
      (fail (rowpaint::rowpaint-change-runs colours '() (constantly pair) (list backwards)) 'error))
    (is = 10 (rowpaint::rowpaint-painted-count colours))
    (is = 0 (rowpaint::rowpaint-runs-count colours t))))

(define-test (rowpaint run-lines-read-as-data)
  (flet ((line (&rest fields) (format nil "~{~a~^	~}" fields)))
    (is equal '(:paint ((0 . 99) (299 . 299) (399 . 409)) "#ff0000" nil)
        (rowpaint-test-read-line (line "+" "1-100,300,400-410" "#FF0000" "-")))
    (is equal '(:clear ((0 . 99) (299 . 299))) (rowpaint-test-read-line (line "-" "1-100,300")))
    (is equal '(:paint ((11 . 11)) "#ffffff" nil) (rowpaint-test-read-line (line "+" "12" "#FFFFFF" "-"))
        "a line of the first kind")
    (is equal (line "+" "1-100,300,400-410" "#ff0000" "-")
        (rowpaint::rowpaint-runs-line #\+ #(0 99 299 299 399 409) (rowpaint::rowpaint-colours-tail "#ff0000" nil)))
    (dolist (bad (list (line "+" "5-3" "#ffffff" "-") (line "+" "3,2" "#ffffff" "-") (line "+" "3,3" "#ffffff" "-")
                       (line "+" "1-5,5" "#ffffff" "-") (line "+" "1-" "#ffffff" "-") (line "+" ",1" "#ffffff" "-")
                       (line "+" "1,,2" "#ffffff" "-") (line "+" "1," "#ffffff" "-") (line "+" "0" "#ffffff" "-")
                       (line "+" "1-100000000001" "#ffffff" "-") (line "+" "1--2" "#ffffff" "-")
                       (line "+" "+1" "#ffffff" "-") (line "-" "1" "#ffffff" "-") (line "+" "1")
                       (line "+" "1" "-" "-")))
      (false (rowpaint-test-read-line bad) "~s" bad))))

(defun rowpaint-test-colours-table (colours)
  "The lines COLOURS, a file's colours as runs, paints, as ROWPAINT-REPLAY's table holds them: a sorted list of
\(LINE . PAIR)."
  (let ((lines '()))
    (rowpaint::map-rowpaint-runs (lambda (first last pair)
                                   (loop for line from first to last do (push (cons line pair) lines)))
                                 colours)
    (nreverse lines)))

(define-test (rowpaint run-lines-written-and-read-back)
  ;; colours written as one line for each pair, then changes written as lines of runs after them, read back give the
  ;; same colours
  (let ((*random-state* (sb-ext:seed-random-state 1213))
        (pairs '(("#ff0000" . "#000000") ("#00ff00" . nil) (nil . "#ffffff"))))
    (dotimes (round 20)
      (let ((colours (rowpaint::make-rowpaint-colours)))
        (dotimes (step 30)
          (rowpaint::rowpaint-change-runs colours (loop repeat (1+ (random 20))
                                                        collect (let ((first (random 5000)))
                                                                  (cons first (+ first (random 30)))))
                                          (constantly (nth (random 3) pairs))))
        (multiple-value-bind (journal count) (rowpaint::rowpaint-colours-journal colours)
          (let ((lines (rowpaint::rowpaint-journal-lines journal)))
            (is = count (length lines))
            (is = (length (rowpaint::rowpaint-pairs-painted colours)) (length lines))
            (dotimes (step 5)
              (let ((changes (rowpaint::rowpaint-change-runs
                              colours (loop repeat (1+ (random 10))
                                            collect (let ((first (random 5000))) (cons first (+ first (random 300)))))
                              (let ((now (nth (random 4) pairs))) (lambda (had) (and (or had (evenp step)) now))))))
                (setf lines (append lines (rowpaint::rowpaint-journal-lines
                                           (rowpaint::rowpaint-run-changes-journal changes))))))
            (multiple-value-bind (read bad) (rowpaint::rowpaint-replay lines)
              (is = 0 bad)
              (is equal (rowpaint-test-colours-table colours) (rowpaint-test-colours-table read)))))))))

;;; Journals of the first kind carried over

(defun rowpaint-test-measured (function)
  "Call FUNCTION, of no arguments: what it returns, then the seconds it took and the most octets of memory in use
meanwhile past what was in use before, sampled each millisecond, as two more values."
  (sb-ext:gc :full t)
  (let* ((before (sb-kernel:dynamic-usage)) (most before) (done nil)
         (sampler (sb-thread:make-thread (lambda ()
                                           (loop until done
                                                 do (setf most (max most (sb-kernel:dynamic-usage)))
                                                    (sleep 0.001)))
                                         :name "rowpaint test memory"))
         (start (get-internal-real-time)))
    (let ((result (unwind-protect (funcall function)
                    (setf done t)
                    (sb-thread:join-thread sampler :default nil))))
      (values result (/ (- (get-internal-real-time) start) internal-time-units-per-second)
              (max 0 (- most before))))))

(defun rowpaint-test-old-pair (line)
  "The pair (FG . BG) line LINE (from 0) is painted in by a journal ROWPAINT-TEST-WRITE-OLD-JOURNAL writes: one
pair for each thousand lines, three pairs in turn."
  (nth (mod (floor line 1000) 3) '(("#ffffff" . "#aa0000") ("#000000" . "#00ff00") ("#123456" . nil))))

(defun rowpaint-test-write-old-journal (path count file size sum)
  "Write at PATH a journal of the first kind painting lines 1 to COUNT one line a line, in order, each in its
ROWPAINT-TEST-OLD-PAIR, then an @ line naming FILE of SIZE octets whose sum is SUM."
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (dotimes (line count)
      (let ((pair (rowpaint-test-old-pair line)))
        (format out "+~c~d~c~a~c~a~%" #\Tab (1+ line) #\Tab (or (car pair) "-") #\Tab (or (cdr pair) "-"))))
    (format out "~a~%" (rowpaint::rowpaint-meta-line file size sum))))

(define-test (rowpaint old-journal-carried-over-to-runs)
  ;; a journal of the first kind, 500,000 lines painted one line a line, is read as one batch of runs, written into
  ;; the journal of runs as a handful of lines when the file is opened, and deleted
  (with-rowpaint-test (dir)
    (let* ((count 500000)
           (path (rowpaint-test-file dir "old/old.log"))
           (sum (rowpaint-test-sum))
           (old (rowpaint::rowpaint-old-journal-path sum))
           (batches 0))
      (rowpaint-test-write-old-journal old count path (length *rowpaint-sample*) sum)
      (sb-int:encapsulate 'rowpaint::rowpaint-set-runs 'counted
                          (lambda (function &rest arguments) (incf batches) (apply function arguments)))
      (unwind-protect
           (multiple-value-bind (colours seconds octets)
               (rowpaint-test-measured (lambda () (rowpaint::rowpaint-replay-journal old)))
             (format t "~&rowpaint journal of the first kind, ~:d lines: read in ~,2f s, ~,1f MB in use at most~%"
                     count seconds (/ octets 1d6))
             (is = 1 batches "batches of runs painted")
             (is = count (rowpaint::rowpaint-painted-count colours))
             (is = (/ count 1000) (rowpaint::rowpaint-runs-count colours))
             (true (< seconds 2) "~,2f s to read ~:d lines" seconds count))
        (sb-int:unencapsulate 'rowpaint::rowpaint-set-runs 'counted))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (rowpaint-test-settle (lambda () (not (probe-file old))))
        (let ((colours (rowpaint::rowpaint-state-colours state)) (wrong nil))
          (rowpaint::map-rowpaint-runs (lambda (first last pair)
                                         (unless (and (zerop (mod first 1000)) (= last (+ first 999))
                                                      (equal pair (rowpaint-test-old-pair first)))
                                           (setf wrong (or wrong (list first last pair)))))
                                       colours)
          (false wrong "run ~s" wrong)
          (is = count (rowpaint::rowpaint-painted-count colours))
          (is eq :state (rowpaint::rowpaint-state-source state)))
        (tuatara.buffer:kill-buffer buffer))
      (false (probe-file old) "the journal of the first kind deleted")
      (let ((lines (tuatara:state-journal-lines (rowpaint::rowpaint-journal-path sum))))
        (is = 4 (length lines) "a line for each pair and the @ line")
        (is equal "old.log" (first (tuatara:state-journal-meta lines "file" 5)))))))

(define-test (rowpaint old-journal-deleted-only-when-carried-unchanged)
  ;; a journal of the first kind is left alone when the journal of runs held colours already, or when a line was
  ;; added to it after it was read; a journal of runs holding only an @ line is empty, and the old colours carried
  (flet ((old-journal (path sum)
           (let ((old (rowpaint::rowpaint-old-journal-path sum)))
             (rowpaint-test-write-old-journal old 10 path (length *rowpaint-sample*) sum)
             old)))
    (with-rowpaint-test (dir)
      (let* ((path (rowpaint-test-file dir "o/had.log")) (sum (rowpaint-test-sum)) (old (old-journal path sum)))
        (tuatara:state-journal-append (rowpaint::rowpaint-journal-path sum)
                                      (list (rowpaint-test-paint-line 20 "#ffffff" nil)))
        (multiple-value-bind (colours source bad note pairs forget) (rowpaint::rowpaint-read-colours path sum)
          (declare (ignore bad note pairs))
          (is eq :state source)
          (is = 1 (rowpaint::rowpaint-painted-count colours))
          (false forget "the journal of the first kind given to be deleted"))
        (true (probe-file old))))
    (with-rowpaint-test (dir)
      (let* ((path (rowpaint-test-file dir "o/added.log")) (sum (rowpaint-test-sum)) (old (old-journal path sum)))
        ;; an older rowpaint adds a line to it while it is carried over
        (sb-int:encapsulate 'rowpaint::rowpaint-carry-over 'added
                            (lambda (function &rest arguments)
                              (tuatara:state-journal-append old (list (rowpaint-test-paint-line 20 "#ffffff" nil)))
                              (apply function arguments)))
        (unwind-protect
             (multiple-value-bind (colours source bad note pairs forget) (rowpaint::rowpaint-read-colours path sum)
               (declare (ignore bad note pairs))
               (is eq :state source)
               (is = 10 (rowpaint::rowpaint-painted-count colours))
               (false forget "the journal of the first kind given to be deleted"))
          (sb-int:unencapsulate 'rowpaint::rowpaint-carry-over 'added))
        (true (probe-file old))))
    (with-rowpaint-test (dir)
      (let* ((path (rowpaint-test-file dir "o/meta.log")) (sum (rowpaint-test-sum)) (old (old-journal path sum)))
        (tuatara:state-journal-append (rowpaint::rowpaint-journal-path sum)
                                      (list (rowpaint::rowpaint-meta-line path (length *rowpaint-sample*) sum)))
        (multiple-value-bind (colours source bad note pairs forget) (rowpaint::rowpaint-read-colours path sum)
          (declare (ignore bad note pairs))
          (is eq :state source)
          (is = 10 (rowpaint::rowpaint-painted-count colours))
          (is equal old forget))
        (is = 10 (rowpaint::rowpaint-painted-count
                  (rowpaint::rowpaint-replay-journal (rowpaint::rowpaint-journal-path sum))))))))

;;; Lines read in any order

(define-test (rowpaint replay-agrees-with-a-table)
  ;; lines painting and clearing random overlapping runs, read back, give the colours a plain table replayed line by
  ;; line gives
  (let ((*random-state* (sb-ext:seed-random-state 1214))
        (pairs '(("#ff0000" . "#000000") ("#00ff00" . nil) (nil . "#ffffff"))))
    (dotimes (round 30)
      (let ((model (make-hash-table)) (lines '()))
        (dotimes (step (1+ (random 60)))
          (let* ((ranges (rowpaint::rowpaint-ranges-in-order
                          (loop repeat (1+ (random 4))
                                collect (let ((first (random 300))) (cons first (+ first (random 40)))))))
                 (runs (coerce (loop for (first . last) across ranges collect first collect last) 'vector))
                 (pair (and (plusp (random 4)) (nth (random 3) pairs))))
            (loop for (first . last) across ranges
                  do (loop for line from first to last
                           do (if pair (setf (gethash line model) pair) (remhash line model))))
            (push (if pair
                      (rowpaint::rowpaint-runs-line #\+ runs (rowpaint::rowpaint-colours-tail (car pair) (cdr pair)))
                      (rowpaint::rowpaint-runs-line #\- runs ""))
                  lines)))
        (multiple-value-bind (read bad) (rowpaint::rowpaint-replay (reverse lines))
          (is = 0 bad)
          (is equal (sort (loop for line being the hash-keys of model using (hash-value pair) collect (cons line pair))
                          #'< :key #'car)
              (rowpaint-test-colours-table read)
              "round ~d" round))))))

(define-test (rowpaint replay-of-lines-in-falling-order)
  ;; 20,000 lines, each painting the line before the last one's in a pair of its own, are painted at once, in well
  ;; under a second
  (let* ((count 20000) (batches 0)
         (lines (loop for n below count
                      collect (rowpaint-test-paint-line (- count n 1) (format nil "#~6,'0x" n) nil))))
    (sb-int:encapsulate 'rowpaint::rowpaint-set-runs 'counted
                        (lambda (function &rest arguments) (incf batches) (apply function arguments)))
    (unwind-protect
         (multiple-value-bind (colours seconds) (rowpaint-test-measured (lambda () (rowpaint::rowpaint-replay lines)))
           (format t "~&rowpaint ~:d lines in falling order: read in ~,3f s~%" count seconds)
           (is = 1 batches "batches of runs painted")
           (is = count (rowpaint::rowpaint-painted-count colours))
           (is = count (length (rowpaint::rowpaint-pairs-painted colours)))
           (is equal '("#000000") (rowpaint::rowpaint-colours-at colours (1- count)))
           (is equal (list (format nil "#~(~6,'0x~)" (1- count))) (rowpaint::rowpaint-colours-at colours 0))
           (true (< seconds 0.5) "~,3f s" seconds))
      (sb-int:unencapsulate 'rowpaint::rowpaint-set-runs 'counted))))

(define-test (rowpaint long-run-read-in-a-moment)
  ;; a hundred million lines painted alike are one run: read with nothing done a line at a time
  (let ((line (format nil "+~c1-100000000~c#ffffff~c-" #\Tab #\Tab #\Tab)))
    (multiple-value-bind (colours seconds) (rowpaint-test-measured (lambda () (rowpaint::rowpaint-replay (list line))))
      (is = 100000000 (rowpaint::rowpaint-painted-count colours))
      (is = 1 (rowpaint::rowpaint-runs-count colours))
      (is equal '("#ffffff") (rowpaint::rowpaint-colours-at colours 99999999))
      (true (< seconds 0.1) "~,3f s" seconds))))

;;; Painted text

(defun rowpaint-test-place (line column)
  "The place of COLUMN of LINE (both from 0) in a file's text (ROWPAINT-POSITION)."
  (rowpaint::rowpaint-position line column))

(defun rowpaint-test-text (colours)
  "The painted text of COLOURS, a file's colours, a piece at a time: a list of (FIRST LAST PAIR), places."
  (let ((pieces '()))
    (rowpaint::map-rowpaint-runs (lambda (first last pair) (push (list first last pair) pieces)) colours :text t)
    (nreverse pieces)))

(defun rowpaint-test-spans-line (spans &optional (pair "#ffffff"))
  "A journal's line painting SPANS, a list of (LINE COLUMN LAST-LINE LAST-COLUMN) from 1, as text in PAIR's text
colour, written as the journal writes it."
  (format nil "+~c~{~{~d:~d-~d:~d~}~^,~}~c~a~c-" #\Tab spans #\Tab pair #\Tab))

(define-test (rowpaint text-lines-read-as-data)
  (flet ((line (&rest fields) (format nil "~{~a~^	~}" fields))
         (place (line column) (rowpaint-test-place line column)))
    (is equal '(:paint ((0 . 99)) "#ff0000" nil ((11 3 11 9) (299 2 300 3)))
        (rowpaint-test-read-line (line "+" "1-100,12:4-12:10,300:3-301:4" "#FF0000" "-")))
    (is equal '(:clear () ((11 4 11 29))) (rowpaint-test-read-line (line "-" "12:5-12:30")))
    (is equal (line "+" "1-100,12:4-12:10,300:3-301:4" "#ff0000" "-")
        (rowpaint::rowpaint-runs-line #\+ #(0 99) (rowpaint::rowpaint-colours-tail "#ff0000" nil)
                                      (vector (place 11 3) (place 11 9) (place 299 2) (place 300 3))))
    (is equal (line "-" "12:5-12:30") (rowpaint::rowpaint-runs-line #\- #() "" (vector (place 11 4) (place 11 29))))
    ;; the last line and column text may have, the column standing for the line's end
    (is equal '(:clear () ((0 0 2147483647 2147483647)))
        (rowpaint-test-read-line (line "-" "1:1-2147483648:2147483648")))
    (is equal (line "-" "1:1-2147483648:2147483648")
        (rowpaint::rowpaint-runs-line #\- #() "" (vector 0 most-positive-fixnum)))
    (dolist (bad (list (line "+" "12:5-12:3" "#ffffff" "-") (line "+" "12:5-11:9" "#ffffff" "-")
                       (line "+" "12:0-12:3" "#ffffff" "-") (line "+" "12:5" "#ffffff" "-")
                       (line "+" "12:5-13" "#ffffff" "-") (line "+" "3:1-3:4,1:1-1:2" "#ffffff" "-")
                       (line "+" "1:2-3:4,3:4-3:5" "#ffffff" "-") (line "+" "1:2:3-4:5" "#ffffff" "-")
                       (line "+" "1:2-3:4:5" "#ffffff" "-") (line "+" "1:100000000001-2:1" "#ffffff" "-")
                       (line "+" "1:2147483649-2:1" "#ffffff" "-") (line "+" "2147483649:1-2147483649:2" "#ffffff" "-")
                       (line "+" "1:1-1:2," "#ffffff" "-") (line "+" ":1-1:2" "#ffffff" "-")
                       (line "-" "1:1-1:2" "#ffffff" "-")
                       ;; colons and commas alone
                       (line "+" "::::" "#ffffff" "-") (line "+" ",,,," "#ffffff" "-") (line "-" ":,:,:")
                       (line "-" "1-2:::")))
      (false (rowpaint-test-read-line bad) "~s" bad))
    ;; a line of colons or of commas makes no sense, counted as such, never an error
    (multiple-value-bind (colours bad)
        (rowpaint::rowpaint-replay (list (line "+" "::::" "#ffffff" "-")
                                         (line "+" (make-string 100000 :initial-element #\,) "#ffffff" "-")
                                         (line "+" "1:1-1:5" "#ffffff" "-")))
      (is = 2 bad)
      (is = 1 (rowpaint::rowpaint-runs-count colours t)))))

(define-test (rowpaint text-read-in-a-moment)
  ;; a span across a million lines is one piece, read at once; 16,000 pieces on one line are read in well under a
  ;; second
  (multiple-value-bind (colours seconds)
      (rowpaint-test-measured (lambda ()
                                (rowpaint::rowpaint-replay (list (rowpaint-test-spans-line '((1 1 1000000 1)))))))
    (format t "~&rowpaint a span of a million lines: read in ~,3f s~%" seconds)
    (is = 1 (rowpaint::rowpaint-runs-count colours t))
    (is equal `((0 ,(rowpaint-test-place 999999 0) ("#ffffff"))) (rowpaint-test-text colours))
    (true (< seconds 0.1) "~,3f s" seconds))
  (let* ((count 16000)
         (line (rowpaint-test-spans-line (loop for n below count collect (list 1 (1+ (* 2 n)) 1 (1+ (* 2 n)))))))
    (multiple-value-bind (colours seconds) (rowpaint-test-measured (lambda () (rowpaint::rowpaint-replay (list line))))
      (format t "~&rowpaint ~:d pieces on one line: read in ~,3f s~%" count seconds)
      (is = count (rowpaint::rowpaint-runs-count colours t))
      (false (rowpaint-test-runs-problem colours nil t))
      (true (< seconds 0.5) "~,3f s" seconds))))

(define-test (rowpaint text-painted-near-a-long-span-at-once)
  ;; a span of 900,000 lines and 50,000 pieces of text after it: one more piece painted inside the span, or one of
  ;; its lines painted whole, makes a few chunks of the text again and shares the others, never the text of each line
  (let* ((count 50000) (span 900000)
         (colours (rowpaint::rowpaint-replay
                   (list (rowpaint-test-spans-line `((1 1 ,span 1)))
                         (rowpaint-test-spans-line (loop for n below count
                                                         collect (let ((line (+ span 2 (* 2 n)))) (list line 1 line 1)))
                                                   "#ff0000")))))
    (is = (1+ count) (rowpaint::rowpaint-runs-count colours t))
    (dolist (change (list (lambda ()
                            (rowpaint::rowpaint-change-runs colours '() (constantly '("#00ff00"))
                                                            (list (cons (rowpaint-test-place 500000 3)
                                                                        (rowpaint-test-place 500000 5)))))
                          (lambda () (rowpaint::rowpaint-change-runs colours '(700000) (constantly '("#0000ff"))))))
      (let ((before (rowpaint-test-chunks (rowpaint::rowpaint-root colours t)))
            (old (make-hash-table :test 'eq)))
        (loop for chunk across before do (setf (gethash chunk old) t))
        (let ((consed (sb-ext:get-bytes-consed)))
          (funcall change)
          (let* ((garbage (- (sb-ext:get-bytes-consed) consed))
                 (after (rowpaint-test-chunks (rowpaint::rowpaint-root colours t)))
                 (shared (count-if (lambda (chunk) (gethash chunk old)) after)))
            (format t "~&rowpaint a change beside a span of ~:d lines: ~:d octets made, ~:d of ~:d chunks shared~%"
                    span garbage shared (length after))
            (true (>= shared (- (length before) 3)) "~:d of ~:d chunks shared" shared (length before))
            (true (< garbage 300000) "~:d octets made" garbage)
            (false (rowpaint-test-runs-problem colours nil t))))))
    ;; the span cut in three by the piece, then in two again by the line
    (is = (+ count 4) (rowpaint::rowpaint-runs-count colours t))
    (is equal '("#0000ff") (rowpaint::rowpaint-colours-at colours 700000))))

(define-test (rowpaint text-repainted-many-times-kept-whole)
  ;; a span of 20,000 lines painted again and again, cleared in part between: the journal read back, and written
  ;; again shorter, keeps every line of it, none passed over
  (let ((lines '()) (pairs '("#ff0000" "#00ff00" "#0000ff")))
    (dotimes (n 60)
      (push (rowpaint-test-spans-line '((1 5 20000 5)) (nth (mod n 3) pairs)) lines)
      (when (evenp n) (push (format nil "-~c3:1-3:2" #\Tab) lines)))
    (setf lines (nreverse lines))
    (flet ((check (colours bad)
             (is = 0 bad)
             (is equal `((,(rowpaint-test-place 0 4) ,(rowpaint-test-place 19999 4) ("#0000ff")))
                 (rowpaint-test-text colours))))
      (multiple-value-bind (colours bad) (rowpaint::rowpaint-replay lines)
        (check colours bad))
      (multiple-value-bind (live count) (rowpaint::rowpaint-live-lines (lambda (give) (mapc give lines)))
        (is = 1 count)
        (multiple-value-bind (colours bad) (rowpaint::rowpaint-replay (rowpaint::rowpaint-journal-lines live))
          (check colours bad))))))

(define-test (rowpaint many-pairs-of-text-told-at-once)
  ;; 50,000 pieces of text, each in a pair of its own: the pairs painted told in a moment
  (let* ((count 50000)
         (colours (rowpaint::rowpaint-replay
                   (loop for n below count
                         collect (rowpaint-test-spans-line (list (list (1+ n) 1 (1+ n) 1)) (format nil "#~6,'0x" n))))))
    (multiple-value-bind (pairs seconds) (rowpaint-test-measured (lambda () (rowpaint::rowpaint-pairs-painted colours)))
      (format t "~&rowpaint ~:d pairs of text told in ~,3f s~%" count seconds)
      (is = count (length pairs))
      (true (< seconds 0.5) "~,3f s" seconds))))

(define-test (rowpaint text-counted-for-a-change-at-once)
  ;; a file with more pieces of text than a change made at once may meet has its changes made in the background
  (let ((rowpaint::*rowpaint-now-most* 10)
        (colours (rowpaint::rowpaint-replay
                  (list (rowpaint-test-spans-line (loop for n from 1 to 11 collect (list n 1 n 1)))))))
    (is = 11 (rowpaint::rowpaint-runs-count colours t))
    (false (rowpaint::rowpaint-change-at-once-p colours '((0 . 0))))
    (true (rowpaint::rowpaint-change-at-once-p (rowpaint::make-rowpaint-colours) '((0 . 0))))))

(defun rowpaint-test-text-keys (pieces)
  "The characters PIECES paint, a list of (FIRST LAST PAIR) as ROWPAINT-TEST-TEXT gives it, columns from 0 below 50
and the columns from 50 to the line's end as one, 50: a sorted list of ((LINE . COLUMN) . PAIR)."
  (let ((keys '()))
    (loop for (first last pair) in pieces
          do (multiple-value-bind (line column) (rowpaint::rowpaint-line-column first)
               (multiple-value-bind (last-line last-column) (rowpaint::rowpaint-line-column last)
                 (loop for at from line to last-line
                       do (loop for c from (if (= at line) (min column 50) 0)
                                  to (if (= at last-line) (min last-column 50) 50)
                                do (push (cons (cons at c) pair) keys))))))
    (sort keys (lambda (a b) (or (< (caar a) (caar b)) (and (= (caar a) (caar b)) (< (cdar a) (cdar b))))))))

(defun rowpaint-test-model-list (table)
  "TABLE, from keys to pairs, as a sorted list of (KEY . PAIR): lines, or (LINE . COLUMN) keys."
  (sort (loop for key being the hash-keys of table using (hash-value pair) collect (cons key pair))
        (lambda (a b)
          (let ((a (car a)) (b (car b)))
            (if (consp a)
                (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cdr a) (cdr b))))
                (< a b))))))

(define-test (rowpaint text-written-and-read-back-against-a-model)
  ;; random paints and clears of lines and of text, overlapping, and recolours: the colours agree with a plain model
  ;; of line -> pair and (line, column) -> pair, both stores sorted, joined and counted; the journal of the changes,
  ;; the colours written again, and the journal written again shorter, read back give the same
  (let ((*random-state* (sb-ext:seed-random-state 1215))
        (pairs '(("#ff0000" . "#000000") ("#00ff00" . nil) (nil . "#ffffff"))))
    (dotimes (round 40)
      (let ((colours (rowpaint::make-rowpaint-colours)) (rows (make-hash-table)) (text (make-hash-table :test 'equal))
            (lines '()))
        (flet ((keep (changes count deltas given text-changes text-count)
                 (declare (ignore count deltas given text-count))
                 (setf lines (append lines (rowpaint::rowpaint-journal-lines
                                            (rowpaint::rowpaint-run-changes-journal changes text-changes))))))
          (dotimes (step (1+ (random 30)))
            (let ((pair (and (plusp (random 4)) (nth (random 3) pairs))))
              (case (random 5)
                ((0 1)
                 ;; whole lines, the text on them going with their old colours
                 (let ((ranges (loop repeat (1+ (random 3))
                                     collect (let ((first (random 40))) (cons first (+ first (random 4)))))))
                   (loop for (first . last) in ranges
                         do (loop for line from first to last
                                  do (if pair (setf (gethash line rows) pair) (remhash line rows))
                                     (loop for column from 0 to 50 do (remhash (cons line column) text))))
                   (multiple-value-call #'keep (rowpaint::rowpaint-change-runs colours ranges (constantly pair)))))
                ((2 3)
                 ;; spans of text, on one line or across a few
                 (let ((pieces '()))
                   (loop repeat (1+ (random 3))
                         do (let* ((line (random 40)) (first (random 50))
                                   (last-line (if (zerop (random 3)) (+ line 1 (random 3)) line))
                                   (last (if (= line last-line) (+ first (random (- 50 first))) (random 50))))
                              (push (cons (rowpaint-test-place line first) (rowpaint-test-place last-line last)) pieces)
                              (loop for at from line to last-line
                                    do (loop for column from (if (= at line) first 0) to (if (= at last-line) last 50)
                                             do (if pair
                                                    (setf (gethash (cons at column) text) pair)
                                                    (remhash (cons at column) text))))))
                   (multiple-value-call #'keep
                     (rowpaint::rowpaint-change-runs colours '() (constantly pair) (reverse pieces)))))
                (4
                 ;; one pair recoloured in lines and text alike
                 (let ((old (nth (random 3) pairs)) (new (nth (random 3) pairs)))
                   (dolist (table (list rows text))
                     (maphash (lambda (key had) (when (equal had old) (setf (gethash key table) new))) table))
                   (multiple-value-call #'keep
                     (rowpaint::rowpaint-change-runs colours :all (lambda (had) (if (equal had old) new had)))))))))
          (let ((rows-model (rowpaint-test-model-list rows)) (text-model (rowpaint-test-model-list text)))
            (is equal rows-model (rowpaint-test-colours-table colours) "round ~d: lines" round)
            (is equal text-model (rowpaint-test-text-keys (rowpaint-test-text colours)) "round ~d: text" round)
            (false (rowpaint-test-runs-problem colours nil) "round ~d: lines" round)
            (false (rowpaint-test-runs-problem colours nil t) "round ~d: text" round)
            (dolist (journal (list lines
                                   (rowpaint::rowpaint-journal-lines (rowpaint::rowpaint-colours-journal colours))
                                   (rowpaint::rowpaint-journal-lines
                                    (rowpaint::rowpaint-live-lines (lambda (give) (mapc give lines))))))
              (multiple-value-bind (read bad) (rowpaint::rowpaint-replay journal)
                (is = 0 bad)
                (is equal rows-model (rowpaint-test-colours-table read) "round ~d: lines read back" round)
                (is equal text-model (rowpaint-test-text-keys (rowpaint-test-text read))
                    "round ~d: text read back" round)
                (is equal (rowpaint-test-text colours) (rowpaint-test-text read))))
            (true (<= (length (rowpaint::rowpaint-journal-lines (rowpaint::rowpaint-colours-journal colours))) 3)
                  "one line for each pair")))))))

(defun rowpaint-test-acted (turns &rest keys)
  "What ROWPAINT-ACTED-LINES gives after the key sequences TURNS, as a list (LINES PIECES), in a session
RUN-KEYS-IN-TURNS runs with KEYS."
  (let ((acted nil))
    (apply #'run-keys-in-turns
           (append turns (list (lambda ()
                                 (setf acted (multiple-value-list
                                              (rowpaint::rowpaint-acted-lines (tuatara.defaults::current-buffer)))))
                               ""))
           keys)
    acted))

(define-test (rowpaint text-acted-on-for-each-cursor)
  ;; selected text paints text, each cursor's; whole lines, a line selection and a cursor selecting nothing paint
  ;; lines; a line end ending a selection is left out of it, and a line end alone is no text
  (flet ((piece (line column last-line last-column)
           (cons (rowpaint-test-place line column) (rowpaint-test-place last-line last-column))))
    (with-modal-layer
      (let ((text (format nil "abcdef~%abcdef~%abcdef~%")))
        (loop for (turns point mark expected)
                in `((() 2 nil (((0 . 0)) ()))
                     (("v l l") 2 nil (() (,(piece 0 2 0 3))))
                     (("V j") 2 nil (((0 . 1)) ()))
                     (("V j j t") 2 nil (((0 . 0) (1 . 1) (2 . 2)) ()))
                     (("V j j t v l") 2 nil (() (,(piece 0 0 0 0) ,(piece 1 0 1 0) ,(piece 2 0 2 0))))
                     (("V j j t V") 2 nil (((0 . 0) (1 . 1) (2 . 2)) ()))
                     ;; across a line end, and to one
                     (() 9 3 (() (,(piece 0 3 1 1))))
                     (() 7 2 (() (,(piece 0 2 0 5))))
                     ;; a line end alone
                     (() 7 6 (nil nil))
                     ;; the whole text of a line, its line end left out
                     (() 6 0 (((0 . 0)) ())))
              do (is equal expected (apply #'rowpaint-test-acted turns :text text :point point
                                           (and mark (list :mark mark)))
                     "~s from ~d to ~d" turns mark point))
        ;; text on more lines than one command paints: refused before its pieces are made
        (let ((rowpaint::*rowpaint-most-lines* 1))
          (is equal '(nil nil) (rowpaint-test-acted '() :text text :point 9 :mark 3)))))))

(define-test (rowpaint text-painted-cleared-and-recoloured)
  ;; text painted with a line, in one change and one journal line; part of a span cleared; a whole line painted takes
  ;; its text away; a pair recoloured recolours text; all read back, copied out and read in
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "text.log"))
          (red '("#ffffff" . "#aa0000")) (blue '("#ffffff" . "#0000aa")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (unwind-protect
             (flet ((piece (line column last-line last-column)
                      (cons (rowpaint-test-place line column) (rowpaint-test-place last-line last-column)))
                    (piece* (line column last-line last-column)
                      (list (rowpaint-test-place line column) (rowpaint-test-place last-line last-column)))
                    (change (lines pieces pair)
                      (rowpaint::rowpaint-change buffer state lines (if (functionp pair) pair (constantly pair))
                                                 :pieces pieces)
                      (rowpaint-test-paint buffer state '()))
                    (text () (rowpaint-test-text (rowpaint::rowpaint-state-colours state))))
               (change '((10 . 10)) (list (piece 2 0 2 3) (piece 4 2 5 1)) red)
               (is equal `((,@(piece* 2 0 2 3) ,red) (,@(piece* 4 2 5 1) ,red)) (text))
               (is equal red (rowpaint-test-at state 10))
               (let ((journal '()) (sum (rowpaint::rowpaint-state-sum state)))
                 (tuatara:map-state-journal-lines (lambda (line) (push line journal))
                                                  (rowpaint::rowpaint-journal-path sum))
                 (is = 1 (count-if (lambda (line) (search (format nil "11,3:1-3:4,5:3-6:2~c#ffffff" #\Tab) line))
                                   journal)))
               ;; part of the span cleared, cut where the clearing ends
               (change '() (list (piece 4 5 5 0)) nil)
               (is equal `((,@(piece* 2 0 2 3) ,red) (,@(piece* 4 2 4 4) ,red) (,@(piece* 5 1 5 1) ,red)) (text))
               ;; a whole line painted: its text goes
               (change '((2 . 2)) '() blue)
               (is equal `((,@(piece* 4 2 4 4) ,red) (,@(piece* 5 1 5 1) ,red)) (text))
               (is equal blue (rowpaint-test-at state 2))
               (change :all '() (rowpaint::rowpaint-recolour (list (cons red blue))))
               (is equal `((,@(piece* 4 2 4 4) ,blue) (,@(piece* 5 1 5 1) ,blue)) (text))
               (let ((kept (text)) (copy (namestring (merge-pathnames "copy.rowpaint" dir))))
                 (tuatara.buffer:kill-buffer buffer)
                 (multiple-value-bind (again again-state) (rowpaint-test-visit path)
                   (setf buffer again state again-state)
                   (is equal kept (text) "read back from the journal")
                   (rowpaint-test-export copy state)
                   (true (search "5:3-5:5,6:2-6:2" (alexandria:read-file-into-string copy)))
                   (change :all '() nil)
                   (is equal '() (text))
                   (rowpaint-test-import buffer state copy)
                   (is equal kept (text) "read in from the copy"))))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (rowpaint text-alone-listed-and-counted)
  ;; a file with painted text alone: its pieces listed, each from its first line and column to its last, and counted
  ;; by pair in the manager beside the lines
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "alone.log")) (listed ""))
      (rowpaint-test-keys path (list "C-c P l" (lambda ()
                                                 (rowpaint-test-settle)
                                                 (setf listed (tuatara.buffer:buffer-string (tuatara:current-buffer)))))
                          :before (lambda (buffer)
                                    (rowpaint::rowpaint-change buffer (rowpaint::rowpaint-state buffer) '()
                                                               (constantly '("#ff0000" . "#000000"))
                                                               :pieces (list (cons (rowpaint-test-place 2 0)
                                                                                   (rowpaint-test-place 2 3))))
                                    (rowpaint-test-settle)))
      (true (search "3:1-3:4" listed) "~a" listed)
      (true (search "1 piece of text" listed) "~a" listed)
      (let ((tuatara-user::*rowpaint-presets* '((1 "#ff0000" "#000000"))))
        (let* ((manager (rowpaint-test-manager path '()))
               (cells (remove "" (uiop:split-string (rowpaint-test-manager-line manager :here 1) :separator " ")
                              :test #'string=)))
          (is equal '("0" "1") (last cells 2) "~s" cells)
          (tuatara.buffer:kill-buffer manager))))))

(define-test (rowpaint text-judged-on-its-line)
  ;; text painted without a ground is judged for contrast on the line under it, the window's ground only where no line
  ;; is painted; a line's colour fills what the text leaves out
  (let* ((colours (rowpaint::make-rowpaint-colours))
         (white-text '("#ffffff")) (white-line '(nil . "#ffffff")) (black-line '(nil . "#000000")))
    (rowpaint-test-put colours 0 white-line)
    (rowpaint-test-put colours 1 black-line)
    (flet ((shown (pieces)
             (third (rowpaint::rowpaint-change-colours colours '() (constantly white-text) pieces))))
      (let ((pairs (shown (list (cons (rowpaint-test-place 0 2) (rowpaint-test-place 0 4))))))
        (is equal '(("#ffffff" . "#ffffff")) pairs)
        (true (search "under 3:1" (rowpaint::rowpaint-contrast-words pairs))))
      (is equal '(("#ffffff" . "#000000")) (shown (list (cons (rowpaint-test-place 1 0) (rowpaint-test-place 1 9)))))
      (is equal '(("#ffffff")) (shown (list (cons (rowpaint-test-place 2 0) (rowpaint-test-place 2 3))))
          "no line painted under it: the window's ground")
      (let ((pairs (shown (list (cons (rowpaint-test-place 1 5) (rowpaint-test-place 2 1))))))
        (is = 2 (length pairs) "over a painted line and on past it: ~s" pairs)
        (true (member '("#ffffff" . "#000000") pairs :test #'equal))
        (true (member '("#ffffff") pairs :test #'equal))))))

(define-test (rowpaint lone-carriage-return-paints-the-line-numbered)
  ;; a carriage return alone ends a line, as the editor counts lines: each painted line is drawn on the text the editor
  ;; numbers so, from any stretch shown, its painted text no further than its end
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "returns.log" (format nil "a,1~cb,2~cc,3~%d,4~%e,5~%" #\Return #\Return))))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (unwind-protect
             (let ((colours (rowpaint::rowpaint-state-colours state)) (size (tuatara.buffer:buffer-size buffer)))
               (rowpaint-test-put colours 1 '("#00ff00"))
               (rowpaint-test-put colours 3 '("#ff0000"))
               (rowpaint::rowpaint-change-runs colours '() (constantly '(nil . "#0000ff"))
                                               (list (cons (rowpaint-test-place 1 1)
                                                           (rowpaint-test-place 1 (rowpaint::rowpaint-line-end)))))
               (is equal (list (list 4 8 (tuatara:colour-face :fg "#00ff00"))
                               (list 5 7 (tuatara:colour-face :bg "#0000ff"))
                               (list 12 16 (tuatara:colour-face :fg "#ff0000")))
                   (rowpaint::rowpaint-ranges buffer colours 0 size))
               (is equal (list (list 12 16 (tuatara:colour-face :fg "#ff0000")))
                   (rowpaint::rowpaint-ranges buffer colours 8 size) "from line 2 on"))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (rowpaint text-drawn-over-its-line)
  ;; painted text drawn after its line's colours, from the octet of its first column to that of its last, a tab and a
  ;; character of several octets a column each; a span to the line's end stops at it
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "drawn.log" (format nil "a~cbé中x~%second line~%" #\Tab)))
           (red '("#ffffff" . "#aa0000")) (gold '("#000000" . "#ffd700")))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (unwind-protect
             (let ((colours (rowpaint::rowpaint-state-colours state)))
               (rowpaint::rowpaint-change-runs colours '(0) (constantly red)
                                               (list (cons (rowpaint-test-place 0 1) (rowpaint-test-place 0 3))
                                                     (cons (rowpaint-test-place 1 7)
                                                           (rowpaint-test-place 1 (rowpaint::rowpaint-line-end)))))
               (is equal (list (list 0 10 (tuatara:colour-face :fg "#ffffff"))
                               (list 0 10 (tuatara:colour-face :bg "#aa0000" :extend t))
                               (list 1 5 (tuatara:colour-face :fg "#ffffff"))
                               (list 1 5 (tuatara:colour-face :bg "#aa0000")))
                   (rowpaint::rowpaint-ranges buffer colours 0 10))
               (rowpaint::rowpaint-change-runs colours '() (constantly gold)
                                               (list (cons (rowpaint-test-place 0 0) (rowpaint-test-place 0 0))))
               (is equal (list (list 0 1 (tuatara:colour-face :fg "#000000"))
                               (list 0 1 (tuatara:colour-face :bg "#ffd700")))
                   (subseq (rowpaint::rowpaint-ranges buffer colours 0 10) 2 4)
                   "a piece of another pair beside it")
               (is equal (list (list 17 21 (tuatara:colour-face :fg "#ffffff"))
                               (list 17 21 (tuatara:colour-face :bg "#aa0000")))
                   (rowpaint::rowpaint-ranges buffer colours 10 (tuatara.buffer:buffer-size buffer))
                   "to the line's end, not past it"))
          (tuatara.buffer:kill-buffer buffer))))))

;;; Spreadsheets

(defun rowpaint-test-sheet (kind text journal &key (header t) folds hidden)
  "The parts of the spreadsheet of KIND (:XLSX or :ODS) written from TEXT, a
CSV, painted as the JOURNAL's lines say: an alist of each part's name and its
text, and the ROWPAINT-SHEET. FOLDS and HIDDEN, when given, are what the
buffer hid (FOLDS-NOW) and what is done with the records it hid
\(ROWPAINT-SHEET)."
  (let* ((sheet (rowpaint::make-rowpaint-sheet (tuatara:make-rope text) 44 (rowpaint::rowpaint-replay journal)
                                               header))
         (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (setf (rowpaint::rowpaint-sheet-at sheet) (rowpaint::rowpaint-sheet-start sheet)
          (rowpaint::rowpaint-sheet-folds sheet) folds
          (rowpaint::rowpaint-sheet-hidden sheet) hidden)
    (tuatara:zip-write (if (eq kind :xlsx)
                           (rowpaint::rowpaint-xlsx-entries sheet)
                           (rowpaint::rowpaint-ods-entries sheet))
                       (lambda (octets) (loop for o across octets do (vector-push-extend o out))))
    (let ((octets (coerce out '(simple-array (unsigned-byte 8) (*)))))
      (values (mapcar (lambda (entry)
                        (cons (getf entry :name)
                              (tuatara:octets-string (tuatara.io:zip-entry-octets octets entry))))
                      (tuatara.io:zip-entries octets))
              sheet))))

(defun rowpaint-test-part (parts name)
  "The text of the part NAME of PARTS (ROWPAINT-TEST-SHEET)."
  (cdr (assoc name parts :test #'string=)))

(defparameter *rowpaint-test-csv* (format nil "~ca,b~%1,\"x\"\"y\"~%3,4~%" (code-char #xFEFF))
  "A CSV with a byte-order mark, a header, and a quoted field holding a doubled quote.")

(defparameter *rowpaint-test-journal*
  (list (rowpaint-test-paint-line 1 "#ff0000" "#0000ff")
        (format nil "+~c3:1-3:1~c#00ff00~c-" #\Tab #\Tab #\Tab)
        (format nil "+~c3:3-3:3~c-~c#00ff00" #\Tab #\Tab #\Tab))
  "Line 2 painted red on blue, the 3 of line 3 green text, the 4 after it on a green ground.")

(define-test (rowpaint xlsx-carries-the-colours)
  ;; a painted line's pair on every cell of its row; painted text's colour on its characters, its ground on its
  ;; cell; every field as text, a doubled quote one, the byte-order mark no part of the first name
  (multiple-value-bind (parts sheet) (rowpaint-test-sheet :xlsx *rowpaint-test-csv* *rowpaint-test-journal*)
    (let ((rows (rowpaint-test-part parts "xl/worksheets/sheet1.xml"))
          (styles (rowpaint-test-part parts "xl/styles.xml")))
      (true (search "<c r=\"A1\" t=\"inlineStr\"><is><t xml:space=\"preserve\">a</t>" rows))
      (true (search "<c r=\"A2\" s=\"1\" t=\"inlineStr\"><is><t xml:space=\"preserve\">1</t></is></c>" rows))
      (true (search "<c r=\"B2\" s=\"1\" t=\"inlineStr\"><is><t xml:space=\"preserve\">x&quot;y</t>" rows))
      (true (search "<r><rPr><color rgb=\"FF00FF00\"/></rPr><t xml:space=\"preserve\">3</t></r>" rows))
      (true (search "<c r=\"B3\" s=\"2\" t=\"inlineStr\">" rows))
      (true (search "<color rgb=\"FFFF0000\"/>" styles))
      (true (search "<fgColor rgb=\"FF0000FF\"/>" styles))
      (true (search "<fgColor rgb=\"FF00FF00\"/>" styles))
      (true (search "Target=\"worksheets/sheet1.xml\"" (rowpaint-test-part parts "xl/_rels/workbook.xml.rels")))
      (true (search "/xl/worksheets/sheet1.xml" (rowpaint-test-part parts "[Content_Types].xml")))
      (is = 2 (rowpaint::rowpaint-sheet-records sheet))
      (is string= "2 records in 1 sheet" (rowpaint::rowpaint-sheet-words sheet)))))

(define-test (rowpaint ods-carries-the-colours)
  ;; the same in OpenDocument: the kind first, cell styles, spans of text colour, spaces kept
  (multiple-value-bind (parts sheet)
      (rowpaint-test-sheet :ods (format nil "a,b~%1,\"x\"\"y\"~%3,\"  4 5\"~%") *rowpaint-test-journal*)
    (declare (ignore sheet))
    (let ((content (rowpaint-test-part parts "content.xml")) (styles (rowpaint-test-part parts "styles.xml")))
      (is string= "mimetype" (car (first parts)))
      (true (search "<table:table-cell office:value-type=\"string\" table:style-name=\"ce1\"><text:p>x&quot;y</text:p>"
                    content))
      (true (search "<text:span text:style-name=\"T" content))
      (true (search "<text:p><text:s/><text:s/>4 5</text:p>" content))
      (true (search "fo:background-color=\"#0000ff\"" styles))
      (true (search "fo:color=\"#ff0000\"" styles))
      (true (search "content.xml" (rowpaint-test-part parts "META-INF/manifest.xml"))))))

(define-test (rowpaint ods-text-styles-are-automatic-styles-before-the-body)
  ;; LibreOffice drops a text style of the styles part that a span names: it is defined in the content, ahead of
  ;; the body, and every span's style is defined there
  (let* ((parts (rowpaint-test-sheet :ods (format nil "a,b~%1,2~%3,4~%") *rowpaint-test-journal*))
         (content (rowpaint-test-part parts "content.xml"))
         (head (search "<office:automatic-styles>" content))
         (body (search "<office:body>" content))
         (defined (search "<style:style style:name=\"T00ff00\" style:family=\"text\">" content))
         (used 0))
    (true (and head body defined (< head defined body)))
    (false (search "style:family=\"text\"" (rowpaint-test-part parts "styles.xml")))
    (loop with from = body
          for at = (search "<text:span text:style-name=\"" content :start2 from)
          while at
          do (let* ((name-start (+ at (length "<text:span text:style-name=\"")))
                    (name (subseq content name-start (position #\" content :start name-start))))
               (incf used)
               (true (search (format nil "<style:style style:name=\"~a\" " name) content :end2 body)))
             (setf from (1+ at)))
    (is = 1 used)))

(define-test (rowpaint sheets-split-and-cut)
  ;; past the rows a sheet holds the rows go on in another, the header atop each; fields past the columns left
  ;; out and cells past the characters cut, both counted
  (let ((rowpaint::*rowpaint-sheet-rows* 3) (rowpaint::*rowpaint-sheet-columns* 2)
        (rowpaint::*rowpaint-cell-characters* 4))
    (multiple-value-bind (parts sheet)
        (rowpaint-test-sheet :xlsx (format nil "h1,h2,h3~%1,2,3~%4,5~%longer,6~%7,8~%9,0~%") '())
      (is = 3 (rowpaint::rowpaint-sheet-sheets sheet))
      (is = 5 (rowpaint::rowpaint-sheet-records sheet))
      (is = 2 (rowpaint::rowpaint-sheet-columns-cut sheet) "h3 and 3")
      (is = 1 (rowpaint::rowpaint-sheet-cells-cut sheet))
      (is string= "5 records in 3 sheets, 2 fields past column 2 left out, 1 cell cut at 4 characters"
          (rowpaint::rowpaint-sheet-words sheet))
      (let ((third (rowpaint-test-part parts "xl/worksheets/sheet3.xml")))
        (true (search ">h1<" third))
        (true (search ">9<" third)))
      (true (search ">long</t>" (rowpaint-test-part parts "xl/worksheets/sheet2.xml")))
      (true (search "Sheet3" (rowpaint-test-part parts "xl/workbook.xml"))))))

(defparameter *rowpaint-test-hidden-csv* (format nil "a,b~%1,2~%3,\"x~%y\"~%5,6~%7,8~%")
  "A CSV of a header and four records, the second over two lines.")

(defun rowpaint-test-hidden-folds (directory &optional (hide (lambda (buffer)
                                                                (tuatara:add-search-filter buffer "^[37],"
                                                                                           :hide t))))
  "What a buffer of *ROWPAINT-TEST-HIDDEN-CSV*, a file in DIRECTORY, hides
\(FOLDS-NOW) once HIDE, a function of the buffer, hid some of it; as it
stands, records 3 and 7 hidden by a search filter."
  (let ((buffer (tuatara.io:visit-file (rowpaint-test-file directory "hidden.csv" *rowpaint-test-hidden-csv*))))
    (unwind-protect (tuatara.command:with-buffer-current (buffer)
                      (funcall hide buffer)
                      (tuatara:folds-now buffer))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (rowpaint hidden-lines-from-the-filters)
  ;; the lines core's filters hide, a record over two lines whole; the header and the others shown
  (with-rowpaint-test (dir)
    (let ((folds (rowpaint-test-hidden-folds dir)) (text *rowpaint-test-hidden-csv*))
      (is equal '("3,\"x" "y\"" "7,8")
          (loop for line in (uiop:split-string text :separator '(#\Newline))
                for at = 0 then (+ at 1 (length previous))
                for previous = line
                when (and (plusp (length line)) (tuatara:folds-hide-line-p folds at)) collect line))
      (let ((plain (tuatara.io:visit-file (rowpaint-test-file dir "plain.csv" text))))
        (false (tuatara:folds-now plain) "nothing hidden: nothing to walk")
        (tuatara.buffer:kill-buffer plain)))))

(define-test (rowpaint sheets-mark-or-leave-hidden-rows)
  ;; records hidden in the buffer written marked hidden, a record over two lines as one, or left out
  (with-rowpaint-test (dir)
    (let ((folds (rowpaint-test-hidden-folds dir)))
      (multiple-value-bind (parts sheet)
          (rowpaint-test-sheet :xlsx *rowpaint-test-hidden-csv* '() :folds folds :hidden :mark)
        (let ((rows (rowpaint-test-part parts "xl/worksheets/sheet1.xml")))
          (true (search "<row r=\"1\"><c r=\"A1\"" rows))
          (true (search "<row r=\"2\"><c r=\"A2\"" rows))
          (true (search "<row r=\"3\" hidden=\"1\"><c r=\"A3\"" rows))
          (true (search "<row r=\"4\"><c r=\"A4\"" rows))
          (true (search "<row r=\"5\" hidden=\"1\"><c r=\"A5\"" rows))
          (is string= "4 records in 1 sheet, 2 hidden records marked hidden"
              (rowpaint::rowpaint-sheet-words sheet))))
      (multiple-value-bind (parts sheet)
          (rowpaint-test-sheet :xlsx *rowpaint-test-hidden-csv* '() :folds folds :hidden :leave)
        (let ((rows (rowpaint-test-part parts "xl/worksheets/sheet1.xml")))
          (false (search "hidden=" rows))
          (false (search ">3<" rows))
          (false (search ">7<" rows))
          (true (search "<row r=\"3\"><c r=\"A3\" t=\"inlineStr\"><is><t xml:space=\"preserve\">5<" rows))
          (is string= "2 records in 1 sheet, 2 hidden records left out" (rowpaint::rowpaint-sheet-words sheet))))
      (let ((content (rowpaint-test-part (rowpaint-test-sheet :ods *rowpaint-test-hidden-csv* '()
                                                              :folds folds :hidden :mark)
                                         "content.xml")))
        (is = 2 (loop with from = 0
                      for at = (search "<table:table-row table:visibility=\"collapse\">" content :start2 from)
                      while at count t do (setf from (1+ at))))
        (true (search (concatenate 'string "<table:table-row table:visibility=\"collapse\">"
                                   "<table:table-cell office:value-type=\"string\"><text:p>3")
                      content)))
      (let ((content (rowpaint-test-part (rowpaint-test-sheet :ods *rowpaint-test-hidden-csv* '()
                                                              :folds folds :hidden :leave)
                                         "content.xml")))
        (false (search "collapse" content))
        (false (search "<text:p>7</text:p>" content)))))
  ;; nothing hidden: no row marked, nothing said
  (multiple-value-bind (parts sheet) (rowpaint-test-sheet :xlsx *rowpaint-test-hidden-csv* '())
    (false (search "hidden=" (rowpaint-test-part parts "xl/worksheets/sheet1.xml")))
    (is string= "4 records in 1 sheet" (rowpaint::rowpaint-sheet-words sheet))))

(define-test (rowpaint sheets-write-a-record-shown-in-part)
  ;; a fold hiding the second line of the record over two lines leaves it shown, one hiding both lines hidden
  (with-rowpaint-test (dir)
    (let* ((text *rowpaint-test-hidden-csv*)
           (second (search "y\"" text)) (record (search "3," text)))
      (flet ((rows (from to)
               (rowpaint-test-part (rowpaint-test-sheet
                                    :xlsx text '() :hidden :mark
                                    :folds (rowpaint-test-hidden-folds
                                            dir (lambda (buffer) (tuatara.display::fold-region buffer from to))))
                                   "xl/worksheets/sheet1.xml")))
        (let ((part (rows (1- second) (+ second 2))))
          (false (search "hidden=" part) "~a" part))
        (let ((whole (rows (1- record) (+ second 2))))
          (true (search "<row r=\"3\" hidden=\"1\">" whole) "~a" whole)
          (is = 2 (length (cl-ppcre:all-matches "hidden=" whole)) "one row: ~a" whole))))))

(defun rowpaint-test-exported-rows (directory answer)
  "The rows of the .xlsx written from *ROWPAINT-TEST-HIDDEN-CSV*, a file in
DIRECTORY named for ANSWER, by \\[rowpaint-export-xlsx] while a search filter hides records 3
and 7, \"Export the hidden rows?\" answered by ANSWER, \"y\" or \"n\"; and
what was said."
  (let* ((path (rowpaint-test-file directory (format nil "exported-~a.csv" answer) *rowpaint-test-hidden-csv*))
         (out (concatenate 'string (namestring directory) (format nil "exported-~a.xlsx" answer))))
    (sb-int:encapsulate 'tuatara:read-native-path 'answer (lambda (function prompt &rest arguments)
                                                            (declare (ignore function prompt arguments))
                                                            out))
    (unwind-protect
         (multiple-value-bind (state said)
             (rowpaint-test-keys path (list (format nil "M-x ~a RET ~a" (rimu-typed "rowpaint-export-xlsx") answer)
                                            (lambda () (rowpaint-test-settle (lambda () (probe-file out)))))
                                 :before (lambda (buffer) (tuatara:add-search-filter buffer "^[37]," :hide t)))
           (declare (ignore state))
           (let ((octets (alexandria:read-file-into-byte-vector out)))
             (values (tuatara:octets-string
                      (tuatara.io:zip-entry-octets octets (find "xl/worksheets/sheet1.xml"
                                                                (tuatara.io:zip-entries octets)
                                                                :key (lambda (entry) (getf entry :name))
                                                                :test #'string=)))
                     said)))
      (sb-int:unencapsulate 'tuatara:read-native-path 'answer))))

(define-test (rowpaint export-asks-about-hidden-rows)
  ;; a filtered buffer exported: y writes the hidden records marked hidden, n leaves them out
  (with-rowpaint-test (dir)
    (multiple-value-bind (rows said) (rowpaint-test-exported-rows dir "y")
      (true (search "<row r=\"3\" hidden=\"1\">" rows) "~a" rows)
      (true (search "2 hidden records marked hidden" said) "~a" said))
    (multiple-value-bind (rows said) (rowpaint-test-exported-rows dir "n")
      (false (search "hidden=" rows) "~a" rows)
      (false (search ">7<" rows))
      (true (search "2 hidden records left out" said) "~a" said))))

(define-test (rowpaint question-after-summing-wants-a-fresh-key)
  ;; a question asked once the file is summed, after its command, is answered only by a key pressed after it
  (with-rowpaint-test (dir)
    (let* ((path (rowpaint-test-file dir "f/fresh.log"))
           (buffer (tuatara.io:visit-file path))
           (state (rowpaint::rowpaint-current-state buffer))
           (later :not-run) (at-once :not-run))
      (rowpaint-test-settle (lambda () (member (rowpaint::rowpaint-state-status state) '(:idle :ready :none))))
      (tuatara.command:with-buffer-current (buffer)
        (rowpaint::rowpaint-when-ready buffer (lambda (state) (declare (ignore state))
                                                (setf later rowpaint::*rowpaint-asked-later*)))
        (rowpaint-test-settle (lambda () (eq :ready (rowpaint::rowpaint-state-status state))))
        (rowpaint::rowpaint-when-ready buffer (lambda (state) (declare (ignore state))
                                                (setf at-once rowpaint::*rowpaint-asked-later*))))
      (is eq t later)
      (is eq nil at-once)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (rowpaint sheet-field-spaces-kept-as-written)
  ;; spaces about a field not quoted are part of it, as the CSV mode reads it: kept in both kinds of sheet, and a
  ;; quote after a space a plain character
  (let ((text (format nil "a,b~%1, two ~%3, \"q\"~%")))
    (true (search "<t xml:space=\"preserve\"> two </t>"
                  (rowpaint-test-part (rowpaint-test-sheet :xlsx text '()) "xl/worksheets/sheet1.xml")))
    (let ((content (rowpaint-test-part (rowpaint-test-sheet :ods text '()) "content.xml")))
      (true (search "<text:p><text:s/>two<text:s/></text:p>" content) "~a" content)
      (true (search "<text:p><text:s/>&quot;q&quot;</text:p>" content) "~a" content))))

(define-test (rowpaint xlsx-text-read-back-as-written)
  ;; Excel reads _xHHHH_ in a string as a character: one in the field kept by _x005F_ before it, and a character
  ;; XML cannot hold written as _xHHHH_ rather than lost
  (let ((parts (rowpaint-test-sheet :xlsx (format nil "a~%id_x0041_end~%b~cc_x12_~%" (code-char 1)) '())))
    (let ((rows (rowpaint-test-part parts "xl/worksheets/sheet1.xml")))
      (true (search ">id_x005F_x0041_end</t>" rows))
      (true (search ">b_x0001_c_x12_</t>" rows)))))

(define-test (rowpaint doubled-quote-split-by-painted-text-made-one)
  ;; painted text beginning on the second quote of a doubled pair: the cell still reads one quote, in xlsx and ods
  (let ((journal (list (format nil "+~c2:4-2:5~c#00ff00~c-" #\Tab #\Tab #\Tab)))
        (text (format nil "h~%\"a\"\"b\"~%")))
    (let ((rows (rowpaint-test-part (rowpaint-test-sheet :xlsx text journal) "xl/worksheets/sheet1.xml"))
          (content (rowpaint-test-part (rowpaint-test-sheet :ods text journal) "content.xml")))
      (true (search (concatenate 'string "<r><t xml:space=\"preserve\">a&quot;</t></r>"
                                 "<r><rPr><color rgb=\"FF00FF00\"/></rPr><t xml:space=\"preserve\">b</t></r>")
                    rows))
      (false (search "&quot;&quot;" rows))
      (true (search "<text:p>a&quot;<text:span text:style-name=\"T00ff00\">b</text:span></text:p>" content)))))

(define-test (rowpaint xlsx-cell-cut-counts-utf-16-units)
  ;; Excel counts a character past the Basic Multilingual Plane as two of its 32,767: three such in a cell of four
  ;; are cut to two in .xlsx; .ods counts characters and keeps all three
  (let* ((rowpaint::*rowpaint-cell-characters* 4)
         (face (code-char #x1F600))
         (text (format nil "h~%~c~c~c~%" face face face)))
    (multiple-value-bind (parts sheet) (rowpaint-test-sheet :xlsx text '())
      (is = 1 (rowpaint::rowpaint-sheet-cells-cut sheet))
      (true (search (format nil ">~c~c</t>" face face) (rowpaint-test-part parts "xl/worksheets/sheet1.xml"))))
    (multiple-value-bind (parts sheet) (rowpaint-test-sheet :ods text '())
      (is = 0 (rowpaint::rowpaint-sheet-cells-cut sheet))
      (true (search (format nil ">~c~c~c<" face face face) (rowpaint-test-part parts "content.xml"))))))

(define-test (rowpaint carriage-return-in-a-field-alike-in-both)
  ;; a carriage return alone in a quoted field is a line end, one before a line feed no part of it: the same in
  ;; .xlsx and .ods
  (let ((text (format nil "h,i~%\"a~cb\",\"c~c~%d\"~%" #\Return #\Return)))
    (let ((rows (rowpaint-test-part (rowpaint-test-sheet :xlsx text '()) "xl/worksheets/sheet1.xml"))
          (content (rowpaint-test-part (rowpaint-test-sheet :ods text '()) "content.xml")))
      (false (find #\Return rows))
      (true (search (format nil ">a~%b</t>" ) rows))
      (true (search (format nil ">c~%d</t>" ) rows))
      (true (search "<text:p>a<text:line-break/>b</text:p>" content))
      (true (search "<text:p>c<text:line-break/>d</text:p>" content)))))

(define-test (rowpaint ods-text-escaped-a-stretch-at-a-time)
  ;; the ordinary characters of a stretch are escaped in one call, not one call each
  (let ((calls 0))
    (sb-int:encapsulate 'tuatara:xml-escape 'count
                        (lambda (function &rest arguments) (incf calls) (apply function arguments)))
    (unwind-protect
         (let ((content (rowpaint-test-part (rowpaint-test-sheet :ods (format nil "h~%abc&def~%") '()) "content.xml")))
           (true (search "<text:p>abc&amp;def</text:p>" content)))
      (sb-int:unencapsulate 'tuatara:xml-escape 'count))
    (is = 2 calls "one for h, one for abc&def")))

(define-test (rowpaint xlsx-colour-pairs-capped)
  ;; past the most pairs a workbook takes, a cell of a new pair is written without its colours, and said
  (let ((rowpaint::*rowpaint-sheet-styles* 2)
        (journal (list (rowpaint-test-paint-line 1 "#ff0000" "#000000")
                       (rowpaint-test-paint-line 2 "#00ff00" "#000000")
                       (rowpaint-test-paint-line 3 "#0000ff" "#000000"))))
    (multiple-value-bind (parts sheet) (rowpaint-test-sheet :xlsx (format nil "h~%1~%2~%3~%") journal)
      (let ((rows (rowpaint-test-part parts "xl/worksheets/sheet1.xml")))
        (true (search "<c r=\"A3\" s=\"2\" t=\"inlineStr\">" rows))
        (true (search "<c r=\"A4\" t=\"inlineStr\"><is>" rows))
        (true (search "<cellXfs count=\"3\">" (rowpaint-test-part parts "xl/styles.xml")))
        (is = 1 (rowpaint::rowpaint-sheet-colours-cut sheet))
        (is string= "3 records in 1 sheet, the colours of 1 cell left out past 2 pairs"
            (rowpaint::rowpaint-sheet-words sheet))))))

(defun rowpaint-test-records (text journal)
  "The records of TEXT, a CSV with no header, painted as JOURNAL's lines say, each as ROWPAINT-NEXT-RECORD gives
it."
  (let ((sheet (rowpaint::make-rowpaint-sheet (tuatara:make-rope text) 44 (rowpaint::rowpaint-replay journal)
                                              nil)))
    (loop for record = (rowpaint::rowpaint-next-record sheet)
          while record
          collect record)))

(define-test (rowpaint lone-carriage-return-ends-a-row-as-it-ends-a-line)
  ;; a carriage return alone ends a line of the editor and a record: each record takes the colours of the line the
  ;; editor numbers it on, painted text found by its column on that line, a carriage return before a line feed no line
  ;; end of its own
  (with-rowpaint-test (dir)
    (let ((path (rowpaint-test-file dir "returns.csv"
                                    (format nil "a,b~cc,d~c~%e,f~c\"g~ch\"~%i,j~%"
                                            #\Return #\Return #\Return #\Return))))
      (multiple-value-bind (buffer state) (rowpaint-test-visit path)
        (unwind-protect
             (let ((colours (rowpaint::rowpaint-state-colours state)))
               (is = 5 (tuatara:buffer-known-line-number buffer (search "i,j" (tuatara.buffer:buffer-string buffer)))
                   "the editor's own count")
               (rowpaint-test-put colours 1 '("#00ff00"))
               (rowpaint-test-put colours 4 '("#ff0000"))
               (rowpaint-test-put colours 5 '("#ffff00"))
               (rowpaint::rowpaint-change-runs colours '() (constantly '("#0000ff"))
                                               (list (cons (rowpaint-test-place 2 2) (rowpaint-test-place 2 2))))
               (let ((records (loop with sheet = (rowpaint::make-rowpaint-sheet
                                                  (tuatara:buffer-text buffer) 44
                                                  (rowpaint::rowpaint-runs-snapshot colours) nil)
                                    for record = (rowpaint::rowpaint-next-record sheet)
                                    while record
                                    collect record)))
                 (is = 5 (length records))
                 (is equal '((nil nil) ("#00ff00" "#00ff00") (nil nil) ("#ff0000") ("#ffff00" "#ffff00"))
                     (mapcar (lambda (record) (mapcar (lambda (cell) (car (fifth cell))) record)) records)
                     "c,d on line 1, the quoted field on lines 3 and 4, i,j on line 5")
                 (is equal '((2 3 "#0000ff")) (sixth (second (third records))) "the f of line 2, column 2")))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (rowpaint long-rows-handed-on-before-a-thousand)
  ;; rows of long records are handed on to be written once they hold enough characters, not only every thousand
  ;; rows; a record past the most octets read is cut there, at a character's start, and said
  (let ((rowpaint::*rowpaint-piece-characters* 30) (rowpaint::*rowpaint-record-most* 26) (puts 0))
    (let ((sheet (rowpaint::make-rowpaint-sheet
                  (tuatara:make-rope (format nil "~{~a~%~}" (list (make-string 20 :initial-element #\a)
                                                                        (make-string 20 :initial-element #\b)
                                                                        (make-string 20 :initial-element #\c)
                                                                        (format nil "~a~ce"
                                                                                (make-string 25 :initial-element #\d)
                                                                                (code-char 233)))))
                  44 (rowpaint::make-rowpaint-colours) nil)))
      (rowpaint::rowpaint-sheet-each-row sheet (make-string-output-stream)
                                         (lambda (text) (declare (ignore text)) (incf puts))
                                         (lambda (cells row hidden) (declare (ignore cells row hidden))))
      (is = 2 puts "after the second row and after the fourth")
      (is = 1 (rowpaint::rowpaint-sheet-records-cut sheet))
      (true (search "1 record cut at" (rowpaint::rowpaint-sheet-words sheet))))))

(define-test (rowpaint record-over-lines-takes-its-first-painted-line)
  ;; a quoted field over two lines whose second line alone is painted: its row takes that line's pair
  (let ((records (rowpaint-test-records (format nil "h~%\"x~%y\"~%") (list (format nil "+~c3~c-~c#0000ff" #\Tab #\Tab
                                                                                     #\Tab)))))
    (is equal '(nil . "#0000ff") (fifth (first (second records))))))

(define-test (rowpaint record-of-many-lines-in-step-with-its-lines)
  ;; a quoted field of many lines, each with painted text: four times the lines take about four times as long
  (flet ((seconds (lines)
           (let* ((text (format nil "\"~{x~*~^~%~}\"~%" (make-list lines)))
                  (journal (list (format nil "+~c~{~d:1-~:*~d:1~^,~}~c#00ff00~c-" #\Tab
                                         (loop for line from 1 to lines collect line) #\Tab #\Tab)))
                  (colours (rowpaint::rowpaint-replay journal)))
             (rowpaint-test-least-seconds
              (lambda ()
                (let ((sheet (rowpaint::make-rowpaint-sheet (tuatara:make-rope text) 44 colours nil)))
                  (rowpaint::rowpaint-next-record sheet)))))))
    (let ((small (seconds 2000)) (large (seconds 8000)))
      (format t "~&rowpaint record of 2,000 painted lines ~,3fs, of 8,000 ~,3fs~%" small large)
      (true (< large (* 8 (max small 1/1000))) "~,3fs for 8,000 lines, ~,3fs for 2,000" large small))))

(define-test (rowpaint wide-painted-record-in-time-in-step-with-its-fields)
  ;; a record of many fields, each painted: four times the fields take about four times as long, not sixteen
  (flet ((seconds (fields)
           (let* ((text (format nil "~{f~d~^,~}~%" (loop for i below fields collect i)))
                  (journal (list (format nil "+~c~{1:~d-1:~:*~d~^,~}~c#00ff00~c-" #\Tab
                                         (loop for i below fields
                                               for column = 1 then (+ column 2 (length (princ-to-string (1- i))))
                                               collect column)
                                         #\Tab #\Tab)))
                  (colours (rowpaint::rowpaint-replay journal)))
             (rowpaint-test-least-seconds
              (lambda ()
                (let ((sheet (rowpaint::make-rowpaint-sheet (tuatara:make-rope text) 44 colours nil)))
                  (rowpaint::rowpaint-next-record sheet)))))))
    (let ((small (seconds 2000)) (large (seconds 8000)))
      (format t "~&rowpaint record of 2,000 painted fields ~,3fs, of 8,000 ~,3fs~%" small large)
      (true (< large (* 8 (max small 1/1000))) "~,3fs for 8,000 fields, ~,3fs for 2,000" large small))))

(define-test (rowpaint many-styles-written-in-step-with-their-number)
  ;; the styles part of a workbook of many colour pairs: four times the pairs take about four times as long
  (flet ((seconds (count)
           (let ((sheet (rowpaint::make-rowpaint-sheet (tuatara:make-rope "") 44 nil nil)))
             (dotimes (i count)
               (rowpaint::rowpaint-style-number sheet (cons (format nil "#~6,'0x" i) (format nil "#~6,'0x" (+ i 7)))))
             (rowpaint-test-least-seconds (lambda () (rowpaint::rowpaint-xlsx-styles sheet))))))
    (let ((small (seconds 3000)) (large (seconds 12000)))
      (format t "~&rowpaint styles of 3,000 pairs ~,3fs, of 12,000 ~,3fs~%" small large)
      (true (< large (* 8 (max small 1/1000))) "~,3fs for 12,000 pairs, ~,3fs for 3,000" large small))))

(defparameter *rowpaint-test-runs-file* (tuatara-user:package-file "runs.lisp")
  "The path of the package's runs.lisp, where the tests read how it defines the size of a chunk.")

(define-test (rowpaint chunk-size-loads-over-an-older-value)
  ;; the size of a chunk changed between versions: a package loaded over the older one, in an editor that was
  ;; not restarted, must not stop on the old value
  (let* ((*package* (find-package :rowpaint))
         (*read-eval* nil)
         (form (with-open-file (in *rowpaint-test-runs-file* :external-format :utf-8)
                 (loop for form = (read in nil nil)
                       while form
                       when (and (consp form) (symbolp (second form))
                                 (search "ROWPAINT-CHUNK-RUNS" (symbol-name (second form))))
                         return form)))
         (name (second form))
         (value (symbol-value name)))
    (true form "the definition of the size of a chunk is in runs.lisp")
    (unwind-protect
         (progn
           (eval (list (first form) name (1+ value)))
           (eval form)
           (is = value (symbol-value name)))
      (eval form))))

(defparameter *rowpaint-test-root* (make-pathname :name nil :type nil :defaults *load-truename*)
  "The package's directory, where its source and README are.")

(define-test (rowpaint forget-rowpaint-forgets-every-file)
  ;; the journals of every file go, of both kinds, the files named beside the question; what else is in the
  ;; directory stays
  (with-fresh-state
    (let ((had rowpaint::*rowpaint-directory*) (asked nil) (sums (list (make-string 64 :initial-element #\a)
                                                                       (make-string 64 :initial-element #\b))))
      (setf rowpaint::*rowpaint-directory* nil)
      (unwind-protect
           (let ((journals (list (rowpaint::rowpaint-journal-path (first sums))
                                 (rowpaint::rowpaint-old-journal-path (first sums))
                                 (rowpaint::rowpaint-journal-path (second sums))))
                 (other (tuatara:path-join (rowpaint::rowpaint-directory) "notes.txt")))
             (dolist (path journals)
               (tuatara:state-journal-append path (list (rowpaint::rowpaint-meta-line "/cases/log.csv" 10 "sum"))))
             (put-file other "mine")
           (sb-int:encapsulate 'tuatara:yes-or-no-p* 'answered
                               (lambda (function prompt &key details &allow-other-keys)
                                 (declare (ignore function prompt))
                                 (setf asked details)
                                 t))
             (auto-save-session (list (format nil "M-x ~a RET" (typed-keys "forget-rowpaint"))
                                      (list :until (lambda () (notany #'probe-file journals)) 20)))
             (true (search "log.csv" (princ-to-string asked)) "~a" asked)
             (true (notany #'probe-file journals))
             (true (probe-file other)))
        (sb-int:unencapsulate 'tuatara:yes-or-no-p* 'answered)
        (setf rowpaint::*rowpaint-directory* had)))))

(define-test (rowpaint rowpaint-readme-names-the-needed-tuatara)
  :description "The README names the Tuatara version that the Needs line of the source header names."
  (let* ((source (alexandria:read-file-into-string (merge-pathnames "rowpaint.lisp" *rowpaint-test-root*)))
         (readme (alexandria:read-file-into-string (merge-pathnames "README.md" *rowpaint-test-root*)))
         (needs (cl-ppcre:register-groups-bind (version) ("(?m)^;;;; Needs: Tuatara (\\S+)$" source) version))
         (named (cl-ppcre:register-groups-bind (version) ("(?m)^- Tuatara (\\S+) or later\\.$" readme) version)))
    (true needs)
    (is equal needs named)))
