;;;; test/bench.lisp --- rowpaint's speed benchmarks on a large file, run by Tuatara's speed harness.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Run with the package loaded and Tuatara's test system, by the speed harness
;;;; (speed-env.sh TREE REPOSITORY), which gives the SPEED-... functions used
;;;; here and names the read-only test data in TUATARA_SPEED_DATA. One session
;;;; on gigantic.csv, 160 x 50: the file summed with keys typed meanwhile; one
;;;; line painted and cleared; 10,000 lines at once; a million in the
;;;; background, keys typed meanwhile, and the size of the journal they are kept
;;;; in; frames with every line in sight painted, at the start and at the end;
;;;; the colours read back, keys typed meanwhile; the manager with many files of
;;;; colours kept; the processor at rest. Colours are kept only in the tests'
;;;; state directory. Each figure is printed on a SPEED line beside its budget,
;;;; with OVER when it is past it.

(in-package #:tuatara.tests)

(defparameter *rowpaint-bench-file*
  (format nil "~a/gigantic.csv" (uiop:getenv "TUATARA_SPEED_DATA"))
  "The large file the benchmarks open, never written.")

(defparameter *rowpaint-bench-files-kept* 1000
  "How many files with colours kept the manager is timed with.")

(defvar *rowpaint-bench-buffer* nil
  "The buffer of the large file.")

(defvar *rowpaint-bench-time* 0
  "When the phase being timed began, monotonic seconds.")

(defun rowpaint-bench-state ()
  "What rowpaint knows of the large file now."
  (rowpaint::rowpaint-state *rowpaint-bench-buffer*))

(defun rowpaint-bench-status ()
  "The status of the large file's colours (ROWPAINT-STATE-STATUS), or NIL."
  (let ((state (rowpaint-bench-state)))
    (and state (rowpaint::rowpaint-state-status state))))

(defun rowpaint-bench-settle (test &optional (seconds 600))
  "Take in the jobs that end until TEST, a function of none, is true; SECONDS at
most. True when it came true."
  (loop with until = (+ (tuatara.bench::monotonic-seconds) seconds)
        until (funcall test)
        while (< (tuatara.bench::monotonic-seconds) until)
        do (sleep 0.005) (tuatara.runtime:take-in-jobs))
  (tuatara.runtime:take-in-jobs)
  (funcall test))

(defun rowpaint-bench-kept-p ()
  "True when no change of the large file's colours is being made or kept."
  (let ((state (rowpaint-bench-state)))
    (and state (not (rowpaint::rowpaint-state-busy state)) (null (rowpaint::rowpaint-state-waiting state))
         (or (null (rowpaint::rowpaint-state-sum state))
             (tuatara:state-journal-settled (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum state)))))))

(defun rowpaint-bench-select (first last)
  "Select in the large file from the start of line FIRST to the end of line
LAST, lines from 0."
  (let ((buffer *rowpaint-bench-buffer*))
    (setf (tuatara.buffer:buffer-mark buffer) (tuatara.buffer:buffer-goto-line buffer first)
          (tuatara.buffer:buffer-point buffer)
          (tuatara.buffer:buffer-line-end buffer (tuatara.buffer:buffer-goto-line buffer last))
          (tuatara.buffer:buffer-mark-active-p buffer) t)))

(defun rowpaint-bench-lines ()
  "How many lines the large file has."
  (tuatara.buffer:buffer-line-count *rowpaint-bench-buffer*))

(defun rowpaint-bench-verdict (figure budget)
  "OVER when FIGURE is past BUDGET, else empty."
  (if (> figure budget) "  OVER" ""))

(defun rowpaint-bench-keys (label box ms-budget &key (p95-budget ms-budget) (kib-budget 64))
  "Print the keys timed in BOX under LABEL with their budgets: the slowest key
in MS-BUDGET, the 95th percentile in P95-BUDGET, KiB a key in KIB-BUDGET, and
no wait on the editor's thread."
  (destructuring-bind (&key count median p95 max kib waits &allow-other-keys) (speed-summary (car box))
    (declare (ignore median))
    (speed-report (format nil "rowpaint ~a" label) (car box))
    (format t "~&SPEED   budget: max ~d ms~a, p95 ~d ms~a, ~d KiB~a, no wait~a~@[ (only ~d keys)~]~%"
            ms-budget (rowpaint-bench-verdict max ms-budget) p95-budget (rowpaint-bench-verdict p95 p95-budget)
            kib-budget (rowpaint-bench-verdict kib kib-budget) (if waits "  OVER" "") (and (< count 3) count))))

(defun rowpaint-bench-ranges (line)
  "The milliseconds and octets ROWPAINT-RANGES takes for a frame of 50 lines
from LINE of the large file, the least of 1,000 frames' average."
  (let* ((buffer *rowpaint-bench-buffer*)
         (colours (rowpaint::rowpaint-state-colours (rowpaint-bench-state)))
         (from (tuatara.buffer:buffer-goto-line buffer line))
         (to (tuatara.buffer:buffer-goto-line buffer (+ line 50))))
    (rowpaint::rowpaint-ranges buffer colours from to)
    (tuatara.bench::wait-for-others-quiet)
    (let ((t0 (tuatara.bench::monotonic-seconds)) (b0 (tuatara.bench::bytes-consed)))
      (loop repeat 1000 do (rowpaint::rowpaint-ranges buffer colours from to))
      (values (/ (speed-ms t0) 1000) (round (- (tuatara.bench::bytes-consed) b0) 1000)))))

(defun rowpaint-bench-make-kept (count)
  "Write the journals of colours of COUNT invented files, 100 painted lines and
a pair of their own each, into the state directory rowpaint keeps them in."
  (dotimes (k count)
    (let* ((name (format nil "kept-~4,'0d.log" k))
           (sum (tuatara:octets-sha256 (tuatara:string-octets name)))
           (path (format nil "/nonexistent/rowpaint-bench/~a" name)))
      (tuatara:state-journal-append
       (rowpaint::rowpaint-journal-path sum)
       (append (list (rowpaint::rowpaint-pair-line 3 "#ffffff" "#003300"))
               (loop for line below 100 collect (rowpaint::rowpaint-paint-line (* 7 line) "#ffffff" "#550000"))
               (list (rowpaint::rowpaint-meta-line path 4096 sum)))))))

(defun rowpaint-bench-steps ()
  "The steps of the session (RUN-KEYS), each phase printing its SPEED lines."
  (let ((sum-keys (list nil)) (one-paint (list nil)) (one-clear (list nil))
        (many-paint (list nil)) (many-clear (list nil)) (million (list nil)) (during-million (list nil))
        (start-frames (list nil)) (start-pages (list nil)) (end-frames (list nil)) (end-pages (list nil))
        (hidden-frames (list nil)) (read-keys (list nil)) (manager-open (list nil)) (manager-frames (list nil))
        (manager-pages (list nil)) (renders '()) (summed-at nil) (kept-at nil) (read-at nil))
    (flet ((work (function) (list function :tick))
           (alternate (n a b) (loop for k below n collect (if (evenp k) a b))))
      (append
       ;; the file open and its lines counted
       (work (lambda ()
               (setf *rowpaint-bench-buffer* (tuatara.command:current-buffer)
                     *rowpaint-bench-time* (tuatara.bench::monotonic-seconds))
               (rowpaint-bench-settle (lambda () (tuatara.buffer:buffer-indexed-p *rowpaint-bench-buffer*)))
               (format t "~&SPEED rowpaint file ~a, ~:d lines, counted in ~,1f s~%" *rowpaint-bench-file*
                       (rowpaint-bench-lines) (/ (speed-ms *rowpaint-bench-time*) 1000))))
       ;; c. summed in the background, keys typed meanwhile
       (work (lambda ()
               (let ((state (rowpaint::rowpaint-current-state *rowpaint-bench-buffer*)))
                 (rowpaint-bench-settle (lambda ()
                                          (member (rowpaint::rowpaint-state-status state) '(:idle :ready :none))))
                 (setf *rowpaint-bench-time* (tuatara.bench::monotonic-seconds))
                 (rowpaint::rowpaint-sum *rowpaint-bench-buffer* state))))
       (speed-key-steps (alternate 800 "C-n" "C-p") sum-keys
                        :pause 0.03 :collect nil
                        :before (lambda ()
                                  (or (member (rowpaint-bench-status) '(:summing :reading))
                                      (progn (unless summed-at (setf summed-at (speed-ms *rowpaint-bench-time*)))
                                             nil))))
       (work (lambda ()
               (rowpaint-bench-settle (lambda () (member (rowpaint-bench-status) '(:ready :none))))
               (let ((ms (or summed-at (speed-ms *rowpaint-bench-time*))))
                 (format t "~&SPEED rowpaint summed and read: ~,1f s, ~,2f GB/s (status ~(~a~))~%"
                         (/ ms 1000) (/ (tuatara:buffer-size *rowpaint-bench-buffer*) ms 1d6) (rowpaint-bench-status)))
               (rowpaint-bench-keys "keys while summed" sum-keys 16 :p95-budget 8)))
       ;; b. one line painted and cleared
       (list "M-<" :tick)
       (loop repeat 6
             append (speed-key-steps '("C-c P 9") one-paint)
             append (work (lambda () (rowpaint-bench-settle #'rowpaint-bench-kept-p)))
             append (speed-key-steps '("C-c P c") one-clear)
             append (work (lambda () (rowpaint-bench-settle #'rowpaint-bench-kept-p))))
       (work (lambda ()
               (rowpaint-bench-keys "one line painted" one-paint 8)
               (rowpaint-bench-keys "one line cleared" one-clear 8)))
       ;; b. 10,000 lines at once, the most changed on the editor's thread
       (loop repeat 3
             append (work (lambda () (rowpaint-bench-select 1000 10999)))
             append (speed-key-steps '("C-c P 9") many-paint)
             append (work (lambda () (rowpaint-bench-settle #'rowpaint-bench-kept-p)))
             append (work (lambda () (rowpaint-bench-select 1000 10999)))
             append (speed-key-steps '("C-c P c") many-clear)
             append (work (lambda () (rowpaint-bench-settle #'rowpaint-bench-kept-p))))
       (work (lambda ()
               (rowpaint-bench-keys "10,000 lines painted at once" many-paint 16 :kib-budget 100000)
               (rowpaint-bench-keys "10,000 lines cleared at once" many-clear 16 :kib-budget 100000)))
       ;; b. a million lines in the background, keys typed meanwhile; then the last 100,000
       (work (lambda () (rowpaint-bench-select 0 999999)))
       (speed-key-steps '("C-c P 8") million)
       (work (lambda () (setf *rowpaint-bench-time* (tuatara.bench::monotonic-seconds))))
       (speed-key-steps (alternate 600 "C-n" "C-p") during-million
                        :pause 0.03 :collect nil
                        :before (lambda ()
                                  (or (not (rowpaint-bench-kept-p))
                                      (progn (unless kept-at (setf kept-at (speed-ms *rowpaint-bench-time*))) nil))))
       (work (lambda ()
               (rowpaint-bench-settle #'rowpaint-bench-kept-p)
               (format t "~&SPEED rowpaint a million lines painted and kept in ~,1f s~%"
                       (/ (or kept-at (speed-ms *rowpaint-bench-time*)) 1000))
               (rowpaint-bench-keys "a million lines asked" million 8 :kib-budget 1024)
               (rowpaint-bench-keys "keys while a million are painted and kept" during-million 16 :p95-budget 8)
               (let ((lines (rowpaint-bench-lines)))
                 (rowpaint-bench-select (- lines 100001) (- lines 2)))))
       (list "C-c P 7" :tick)
       (work (lambda () (rowpaint-bench-settle #'rowpaint-bench-kept-p)
               (format t "~&SPEED rowpaint painted lines: ~:d~%"
                       (rowpaint::rowpaint-painted-count (rowpaint::rowpaint-state-colours (rowpaint-bench-state))))
               (let ((journal (rowpaint::rowpaint-journal-path (rowpaint::rowpaint-state-sum (rowpaint-bench-state)))))
                 (format t "~&SPEED rowpaint journal: ~:d octets~%"
                         (with-open-file (stream journal :element-type '(unsigned-byte 8)) (file-length stream))))))
       ;; a. frames with every line in sight painted, at the start and at the end
       (list "M-<" :tick)
       (speed-key-steps (alternate 40 "C-n" "C-p") start-frames)
       (speed-key-steps (alternate 20 "C-v" "M-v") start-pages)
       (work (lambda ()
               (multiple-value-bind (us octets) (rowpaint-bench-ranges 0)
                 (format t "~&SPEED rowpaint ranges of a frame of 50 painted lines at the start: ~,1f us, ~:d octets~%"
                         (* 1000 us) octets))
               (multiple-value-bind (us octets) (rowpaint-bench-ranges (- (rowpaint-bench-lines) 60))
                 (format t "~&SPEED rowpaint ranges of a frame of 50 painted lines at the end: ~,1f us, ~:d octets~%"
                         (* 1000 us) octets))))
       (list "M->" :tick)
       (speed-key-steps (alternate 40 "C-p" "C-n") end-frames)
       (speed-key-steps (alternate 20 "M-v" "C-v") end-pages)
       (list "M-<" :tick "C-c P t" :tick)
       (speed-key-steps (alternate 40 "C-n" "C-p") hidden-frames)
       (list "C-c P t" :tick)
       (work (lambda ()
               (rowpaint-bench-keys "frames painted, start (C-n C-p)" start-frames 8)
               (rowpaint-bench-keys "frames painted, start (C-v M-v)" start-pages 8 :kib-budget 200)
               (rowpaint-bench-keys "frames painted, end (C-p C-n)" end-frames 8)
               (rowpaint-bench-keys "frames painted, end (M-v C-v)" end-pages 8 :kib-budget 200)
               (rowpaint-bench-keys "frames, colours hidden, start (C-n C-p)" hidden-frames 8)))
       ;; c. the colours read back in the background, keys typed meanwhile
       (work (lambda ()
               (tuatara.bench::wait-for-others-quiet)
               (setf *rowpaint-bench-time* (tuatara.bench::monotonic-seconds))
               (rowpaint::rowpaint-again *rowpaint-bench-buffer*)))
       (speed-key-steps (alternate 600 "C-n" "C-p") read-keys
                        :pause 0.03 :collect nil
                        :before (lambda ()
                                  (or (not (member (rowpaint-bench-status) '(:ready :none)))
                                      (progn (unless read-at (setf read-at (speed-ms *rowpaint-bench-time*))) nil))))
       (work (lambda ()
               (rowpaint-bench-settle (lambda () (member (rowpaint-bench-status) '(:ready :none))))
               (format t "~&SPEED rowpaint colours read back: ~:d lines in ~,1f s (status ~(~a~))~%"
                       (rowpaint::rowpaint-painted-count (rowpaint::rowpaint-state-colours (rowpaint-bench-state)))
                       (/ (or read-at (speed-ms *rowpaint-bench-time*)) 1000) (rowpaint-bench-status))
               (rowpaint-bench-keys "keys while read back" read-keys 16 :p95-budget 8)))
       ;; d. the manager with many files of colours kept
       (work (lambda ()
               (rowpaint-bench-make-kept *rowpaint-bench-files-kept*)
               (sb-int:encapsulate 'rowpaint::rowpaint-manager-render 'bench
                                   (lambda (function &rest arguments)
                                     (let ((t0 (tuatara.bench::monotonic-seconds)))
                                       (multiple-value-prog1 (apply function arguments)
                                         (push (speed-ms t0) renders)))))
               (setf *rowpaint-bench-time* (tuatara.bench::monotonic-seconds))))
       (speed-key-steps '("C-c P m") manager-open)
       (work (lambda ()
               (let ((manager (tuatara.buffer:find-buffer "*Rowpaint*")))
                 (rowpaint-bench-settle (lambda () (tuatara:buffer-local manager 'rowpaint::rowpaint-sets)))
                 (format t "~&SPEED rowpaint manager, ~:d files kept: read in ~,1f s; ~:d rows; each drawing ~
                            ~{~,1f~^, ~} ms~a~%"
                         *rowpaint-bench-files-kept* (/ (speed-ms *rowpaint-bench-time*) 1000)
                         (tuatara.buffer:buffer-line-count manager) (reverse renders)
                         (rowpaint-bench-verdict (reduce #'max renders :initial-value 0) 8)))))
       (speed-key-steps (alternate 40 "C-n" "C-p") manager-frames)
       (speed-key-steps (alternate 20 "C-v" "M-v") manager-pages)
       (work (lambda ()
               (sb-int:unencapsulate 'rowpaint::rowpaint-manager-render 'bench)
               (rowpaint-bench-keys "manager opened (C-c P m)" manager-open 16)
               (rowpaint-bench-keys "manager frames (C-n C-p)" manager-frames 8)
               (rowpaint-bench-keys "manager frames (C-v M-v)" manager-pages 8 :kib-budget 200)))
       ;; e. the processor at rest, the painted file and the manager open
       (work (lambda ()
               (rowpaint-bench-settle (lambda () (notany #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*)))
               (sleep 2)
               (multiple-value-bind (rows total) (speed-cpu-at-rest 10)
                 (format t "~&SPEED rowpaint at rest over 10 s: ~,2f % of a processor~a~%" total
                         (rowpaint-bench-verdict total 0))
                 (loop for (name tid percent) in rows repeat 8
                       do (format t "~&SPEED   ~a (~d) ~,2f %~%" name tid percent)))))))))

(let ((*print-right-margin* 100000))
  (run-keys (rowpaint-bench-steps) :file *rowpaint-bench-file* :width 160 :height 50 :keep-history nil))
