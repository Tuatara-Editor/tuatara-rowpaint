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
the setting or none) and how many lines of the file it paints; then a section
for each file whose colours the state directory keeps, with its name, where it
was last opened, its size, when its colours last changed, how many lines are
painted and its own pairs. On a pair, \\<rowpaint-manager-mode>\\[rowpaint-manager-text]
gives it a text colour of the file's own, \\[rowpaint-manager-ground] a ground,
\\[rowpaint-manager-both] both, and \\[rowpaint-manager-drop] takes the file's
own pair away so that the setting's stands again. On a file,
\\[rowpaint-manager-open] opens it, \\[rowpaint-manager-export] copies its
colours out and \\[rowpaint-manager-forget] forgets them, after asking. A file
with no painted lines and no pairs of its own is not listed. The manager is
drawn again as colours change in this session; \\[revert-buffer] reads the
state directory again."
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
its lines are painted; PAIRS its own pairs (ROWPAINT-REPLAY) and COUNTS how
many lines are painted in each pair of colours (ROWPAINT-COLOUR-COUNTS)."
  (sum nil :documentation "The SHA-256 sum of the file ROWPAINT-FILE-SET is of.")
  (name "" :documentation "The file's name, as the journal's @ line tells it.")
  (path "" :documentation "Where the file was last opened, as the journal's @ line tells it.")
  (size 0 :documentation "The file's size in octets, as the journal's @ line tells it.")
  (changed nil :documentation "When the file's colours last changed, a universal time, or NIL.")
  (painted 0 :documentation "How many of the file's lines are painted.")
  (pairs nil :documentation "The file's own pairs of colours by digit (ROWPAINT-REPLAY).")
  (counts nil :documentation "How many lines are painted in each pair of colours, a table from each (FG . BG)."))

(defun rowpaint-file-sets ()
  "Every file whose colours the state directory keeps, a ROWPAINT-FILE-SET for
each journal, by name. Reads every journal, so it is called in the
background."
  (let ((sets '()))
    (dolist (entry (directory-entries (rowpaint-directory)) (sort sets #'string< :key #'rowpaint-file-set-name))
      (let ((sum (first entry)))
        (when (and (sha256-hex-p sum) (eq :regular (second entry)))
          (let ((lines (state-journal-lines (rowpaint-journal-path sum))))
            (multiple-value-bind (table bad pairs) (rowpaint-replay lines)
              (declare (ignore bad))
              (let ((meta (state-journal-meta lines "file" 5)))
                (push (make-rowpaint-file-set
                       :sum sum :name (or (first meta) "") :path (or (second meta) "")
                       :size (or (and meta (whole-number (third meta) :digits-only t)) 0)
                       :changed (and meta (whole-number (fifth meta) :digits-only t))
                       :painted (hash-table-count table) :pairs pairs
                       :counts (rowpaint-colour-counts table))
                      sets)))))))))

(defun rowpaint-live-set (state kept)
  "The colours of STATE's file as this session holds them, a ROWPAINT-FILE-SET,
KEPT being the set its journal was last read as, or NIL: when they last
changed is KEPT's until this session changes them. Nothing is counted: the
counts are STATE's own. Complexity: O(1)."
  (make-rowpaint-file-set :sum (rowpaint-state-sum state) :name (rowpaint-file-name state)
                          :path (rowpaint-state-path state) :size (rowpaint-state-size state)
                          :changed (or (rowpaint-state-changed state) (and kept (rowpaint-file-set-changed kept)))
                          :painted (hash-table-count (rowpaint-state-table state))
                          :pairs (or (rowpaint-state-pairs state) (make-hash-table))
                          :counts (or (rowpaint-state-counts state) (make-hash-table :test 'equal))))

(defun rowpaint-shown-sets (kept)
  "The files the manager lists, by name: each of KEPT, the sets the journals
were last read as, but as a buffer of this session holds its colours when one
has them read (ROWPAINT-LIVE-SET), and the files whose colours this session
began to keep since; none with no painted lines and no pairs of its own.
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
    (sort (remove-if (lambda (set) (and (zerop (rowpaint-file-set-painted set))
                                        (zerop (hash-table-count (rowpaint-file-set-pairs set)))))
                     shown)
          #'string< :key #'rowpaint-file-set-name)))

(defun rowpaint-manager-set (manager sum)
  "The file whose colours are kept, with SUM, as MANAGER lists it
\(ROWPAINT-SHOWN-SETS), or NIL. Complexity: O(1)."
  (let ((sets (buffer-local manager 'rowpaint-shown-by-sum)))
    (and sets (values (gethash sum sets)))))

(defun rowpaint-manager-source (state digit)
  "Where the pair of DIGIT for the file of STATE comes from, in words: this
file, the file beside it, the setting, or none."
  (multiple-value-bind (pair from fault) (rowpaint-pair state digit)
    (cond ((eq from :file) (if (eq (rowpaint-state-source state) :beside) "beside the file" "this file"))
          (fault "setting (not right)")
          (pair "setting")
          (t "none"))))

(defparameter *rowpaint-sample* "Sample"
  "The text a pair of colours is painted on in the manager, to show how it looks.")

(defun rowpaint-manager-render (manager &optional (point :keep))
  "Fill MANAGER, the rowpaint manager, with the pairs of the file it is for and
the files whose colours are kept (ROWPAINT-SHOWN-SETS), point kept on its
entry, then mark where each sample is to be painted. Counts nothing.
Complexity: O(buffers + files listed)."
  (let* ((buffer (buffer-local manager 'rowpaint-file))
         (state (and (live-buffer-p buffer) (rowpaint-state buffer)))
         (sets (rowpaint-shown-sets (buffer-local manager 'rowpaint-sets)))
         (by-sum (make-hash-table :test 'equal))
         (here (and (rowpaint-state-p state) (rowpaint-state-sum state))))
    (dolist (set sets) (setf (gethash (rowpaint-file-set-sum set) by-sum) set))
    (setf (buffer-local manager 'rowpaint-shown-by-sum) by-sum)
    (render-table-list
     manager '(("Pair" :width 4) ("Sample" :width 8) ("Text" :width 7) ("Ground" :width 7) ("From" :width 16)
               ("Lines" :width 8 :right t))
     (cons (cons :here (loop for digit from 1 to 9 collect (list :here digit)))
           (loop for set in sets
                 collect (cons (rowpaint-file-set-sum set)
                               (loop for digit from 1 to 9
                                     when (gethash digit (rowpaint-file-set-pairs set))
                                       collect (list (rowpaint-file-set-sum set) digit)))))
     (lambda (member mark section)
       (declare (ignore mark))
       (destructuring-bind (where digit) member
         (multiple-value-bind (pair source)
             (if (eq section :here)
                 (values (and (rowpaint-state-p state) (rowpaint-pair state digit))
                         (if (rowpaint-state-p state) (rowpaint-manager-source state digit) "none"))
                 (values (gethash digit (rowpaint-file-set-pairs (rowpaint-manager-set manager where)))
                         "the file's own"))
           (let* ((counts (if (eq section :here)
                              (and (rowpaint-state-p state) (rowpaint-state-counts state))
                              (rowpaint-file-set-counts (rowpaint-manager-set manager where))))
                  (count (and pair counts (gethash pair counts 0))))
             (list (princ-to-string digit) (if pair *rowpaint-sample* "")
                   (or (car pair) "-") (or (cdr pair) "-") source
                   (if count (princ-to-string count) ""))))))
     :sections t
     :section-title (lambda (section)
                      (if (eq section :here)
                          (format nil "This file: ~a~:[ (its sum still being made)~;~]~
                                       ~[~:;, ~:*~:d pair~:p under 3:1 made readable~]"
                                  (if (rowpaint-state-path state) (rowpaint-file-name state) "none") here
                                  (if (rowpaint-state-p state) (rowpaint-state-readable state) 0))
                          (let ((set (rowpaint-manager-set manager section)))
                            (format nil "~a, ~a, ~a, ~:d painted line~:p, changed ~a"
                                    (rowpaint-file-set-name set)
                                    (if (plusp (length (rowpaint-file-set-path set)))
                                        (rowpaint-file-set-path set) "where it was is not known")
                                    (octets-words (rowpaint-file-set-size set))
                                    (rowpaint-file-set-painted set)
                                    (if (rowpaint-file-set-changed set)
                                        (time-words (rowpaint-file-set-changed set))
                                        "at a time not known")))))
     :marked-by (lambda (member section) (declare (ignore section)) member)
     :before (list (cons (format nil "Rowpaint: the pairs of colours of this file, and ~:d file~:p with colours kept~%"
                                 (length sets))
                         :heading))
     :point point
     :refill (lambda (list) (rowpaint-manager-render list :keep) (rowpaint-manager-start list)))
    (rowpaint-manager-mark-samples manager state)))

(defun rowpaint-manager-mark-samples (manager state)
  "Keep in MANAGER where each sample of a pair stands and the pair it shows,
for ROWPAINT-HIGHLIGHTS to paint them as they look."
  (let ((samples '()) (size (buffer-size manager)) (at 0))
    (loop while (< at size)
          do (let ((entry (list-entry-at manager at))
                   (next (buffer-forward-line manager at)))
               (when (and (consp entry) (eq (first entry) :member))
                 (destructuring-bind (where digit) (second entry)
                   (let ((pair (if (eq where :here)
                                   (and (rowpaint-state-p state) (rowpaint-pair state digit))
                                   (let ((set (rowpaint-manager-set manager where)))
                                     (and set (gethash digit (rowpaint-file-set-pairs set))))))
                         (column (search *rowpaint-sample* (buffer-line-text manager at))))
                     (when (and pair column)
                       (push (list (+ at column) (+ at column (length *rowpaint-sample*)) (car pair) (cdr pair))
                             samples)))))
               (setf at (if (> next at) next size))))
    (setf (buffer-local manager 'rowpaint-samples) samples)))

(defun rowpaint-sample-ranges (manager)
  "The ranges to paint the samples of MANAGER, the rowpaint manager, with
(ROWPAINT-MANAGER-MARK-SAMPLES): each in its pair's text colour and ground."
  (loop for (start end fg bg) in (buffer-local manager 'rowpaint-samples)
        when fg collect (list start end (colour-face :fg fg))
        when bg collect (list start end (colour-face :bg bg))))

;;; Reading in the background, and kept current

(defun rowpaint-manager-start (manager &optional action)
  "Have the colours kept read again and counted for MANAGER in the background,
ACTION, a function of no arguments giving words to say, run first when given
\(WORK-LATER); shown once done."
  (work-later manager "reading the colours kept"
              (lambda ()
                (rowpaint-export-directory)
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

(define-command rowpaint-manager (:cursors :once)
  "Show the rowpaint manager for this file: its nine numbered pairs of colours,
each with a sample, its colours, where it comes from and how many lines it
paints, to give the file pairs of its own; and every file whose colours the
state directory keeps, to open, copy out or forget. The files are read and
counted in the background."
  (let* ((buffer (current-buffer))
         (manager (buffer-in-mode "*Rowpaint*" 'rowpaint-manager-mode)))
    (unless (eq buffer manager)
      (setf (buffer-local manager 'rowpaint-file) buffer)
      (rowpaint-current-state buffer))
    (show-buffer manager)
    (rowpaint-manager-render manager)
    (rowpaint-manager-start manager)))

;;; Keys on a pair

(defun rowpaint-manager-pair-here ()
  "The file buffer, its state and the digit of the pair on the current line of
the manager, as three values, when that pair is the file's at hand and its
colours may be changed; NIL, said, otherwise."
  (let* ((manager (current-buffer))
         (entry (list-entry-at))
         (buffer (buffer-local manager 'rowpaint-file)))
    (cond ((not (and (consp entry) (eq (first entry) :member) (eq (first (second entry)) :here)))
           (message "Not on a pair of this file: the pairs of the file at hand are at the top") nil)
          ((not (live-buffer-p buffer)) (message "The buffer of that file has been killed") nil)
          (t (let ((state (rowpaint-ready-state buffer)))
               (and state (values buffer state (second (second entry)))))))))

(defun rowpaint-manager-give (fg bg &key drop)
  "Give the pair on the current line of the manager FG on BG as the file's own,
each #rrggbb or :KEEP for the colour the pair has now; with DROP, take the
file's own pair away. Said; the manager is drawn again as the pair changes
\(ROWPAINT-GIVE-PAIR)."
  (multiple-value-bind (buffer state digit) (rowpaint-manager-pair-here)
    (when buffer
      (let* ((now (rowpaint-pair state digit))
             (fg (if (eq fg :keep) (car now) fg))
             (bg (if (eq bg :keep) (cdr now) bg)))
        (cond (drop
               (if (and (rowpaint-state-pairs state) (gethash digit (rowpaint-state-pairs state)))
                   (progn (rowpaint-give-pair buffer state digit nil nil)
                          (message "Pair ~d of ~a is the setting's again" digit (rowpaint-file-name state)))
                   (message "~a has no pair of its own for ~d" (rowpaint-file-name state) digit)))
              ((not (or fg bg)) (message "No colour given: the pair is as it was"))
              (t (rowpaint-give-pair buffer state digit fg bg)
                 (message "~:[Pair ~d of ~a is ~a~;~3*~a~]" (rowpaint-contrast-words (list (cons fg bg)))
                          digit (rowpaint-file-name state) (rowpaint-pair-words (cons fg bg))
                          (rowpaint-contrast-words (list (cons fg bg))))))))))

(define-command rowpaint-manager-text (:cursors :once)
  "Give the pair on the current line a text colour of this file's own, asked
for as #RRGGBB, its ground as it is. Kept in the state directory alone."
  (when (rowpaint-manager-pair-here)
    (let ((fg (rowpaint-read-colour "Text colour")))
      (rowpaint-manager-give (or fg :keep) :keep))))

(define-command rowpaint-manager-ground (:cursors :once)
  "Give the pair on the current line a ground of this file's own, asked for as
#RRGGBB, its text colour as it is. Kept in the state directory alone."
  (when (rowpaint-manager-pair-here)
    (let ((bg (rowpaint-read-colour "Ground colour")))
      (rowpaint-manager-give :keep (or bg :keep)))))

(define-command rowpaint-manager-both (:cursors :once)
  "Give the pair on the current line a text colour and a ground of this file's
own, each asked for as #RRGGBB, one left empty to leave it out. Kept in the
state directory alone."
  (when (rowpaint-manager-pair-here)
    (let* ((fg (rowpaint-read-colour "Text colour"))
           (bg (rowpaint-read-colour "Ground colour")))
      (rowpaint-manager-give fg bg))))

(define-command rowpaint-manager-drop (:cursors :once)
  "Take away this file's own pair on the current line, so that the setting's
\(*ROWPAINT-PRESETS*) stands again. Kept in the state directory alone."
  (rowpaint-manager-give nil nil :drop t))

;;; Keys on a file

(defun rowpaint-manager-set-here ()
  "The file whose colours are kept that the current line of the manager is in
\(ROWPAINT-FILE-SET); NIL, said, on no such line."
  (let* ((entry (list-entry-at))
         (sum (and (consp entry) (case (first entry) (:section (second entry)) (:member (third entry)))))
         (set (and (stringp sum) (rowpaint-manager-set (current-buffer) sum))))
    (or set (progn (message "Not on a file whose colours are kept") nil))))

(define-command rowpaint-manager-open (:cursors :once)
  "Open the file the current line is in, where it was last opened, as any file
is visited; whether it is still there is looked at in the background."
  (let ((set (rowpaint-manager-set-here)))
    (when set
      (let ((path (rowpaint-file-set-path set)))
        (if (zerop (length path))
            (message "Where ~a was opened is not known" (rowpaint-file-set-name set))
            (work-later (current-buffer) "looking for the file"
                        (lambda () (ignore-errors (path-stamp path)))
                        (lambda (there)
                          (if there (visit-path path) (message "~a is not there now" path)))))))))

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

(define-command rowpaint-manager-export (:cursors :once)
  "Write the colours of the file the current line is in into a file of their
own, asked for in the minibuffer, as \\[rowpaint-export] writes them."
  (let ((set (rowpaint-manager-set-here)))
    (when set
      (let ((path (read-native-path "Write the colours into: " :kind :any :writing t
                                    :initial (path-join (rowpaint-export-directory)
                                                        (format nil "~a.rowpaint" (rowpaint-file-set-name set))))))
        (if (null path)
            (message "No file named: nothing written")
            (let ((sum (rowpaint-file-set-sum set)) (name (rowpaint-file-set-name set)))
              (copy-out-later (current-buffer) path
                              (lambda ()
                                (multiple-value-bind (table bad pairs)
                                    (rowpaint-replay (state-journal-lines (rowpaint-journal-path sum)))
                                  (declare (ignore bad))
                                  (rowpaint-file-text table sum name pairs)))
                              :then (lambda (words) (message "Colours: ~a" words)))))))))

(define-command rowpaint-manager-forget (:cursors :once)
  "Forget the colours of the file the current line is in, after asking: its
journal in the state directory is deleted, and nothing else."
  (let ((set (rowpaint-manager-set-here)) (manager (current-buffer)))
    (when (and set (yes-or-no-p* (format nil "Forget the colours of ~a?" (rowpaint-file-set-name set))
                                 :details (format nil "~:d painted line~:p and ~:d pair~:p of its own."
                                                  (rowpaint-file-set-painted set)
                                                  (hash-table-count (rowpaint-file-set-pairs set)))))
      (forget-state-journal
       (rowpaint-journal-path (rowpaint-file-set-sum set)) manager
       (lambda (gone)
         (dolist (buffer (buffer-list))
           (let ((state (rowpaint-state buffer)))
             (when (and (rowpaint-state-p state) (equal (rowpaint-state-sum state) (rowpaint-file-set-sum set)))
               (rowpaint-again buffer))))
         (when (live-buffer-p manager)
           (rowpaint-manager-start manager (lambda ()
                                             (if gone
                                                 (format nil "The colours of ~a are forgotten"
                                                         (rowpaint-file-set-name set))
                                                 "The colours are being changed by another session")))))))))
