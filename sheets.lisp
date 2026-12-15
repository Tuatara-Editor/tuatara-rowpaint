;;;; sheets.lisp --- A painted CSV written as a spreadsheet, .xlsx or .ods, its colours in its cells.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The records of a CSV or TSV buffer are read from its text in the
;;;; background, a record at a time, and written as the rows of a workbook,
;;;; every field as text: Excel's Office Open XML (.xlsx) or OpenDocument
;;;; (.ods, LibreOffice's), each a zip archive written a piece at a time
;;;; (ZIP-WRITE), so that a large file is never held whole. A painted line
;;;; gives every cell of its row its pair; painted text gives its cell its
;;;; ground and its own characters its text colour. Past the rows a sheet
;;;; holds the rows go on in another sheet, the header first in each.

(in-package #:rowpaint)

(defparameter *rowpaint-sheet-rows* 1048576
  "The most rows a sheet holds, Excel's and LibreOffice's limit: past it the
rows go on in another sheet.")

(defparameter *rowpaint-sheet-columns* 16384
  "The most cells of a row written: fields past them are left out, and said.")

(defparameter *rowpaint-cell-characters* 32767
  "The most characters a cell holds, Excel's limit: a longer field is cut,
and said. In .xlsx a character past the Basic Multilingual Plane, such as an
emoji, counts as two, as Excel counts it.")

(defparameter *rowpaint-sheet-styles* 63999
  "The most colour pairs of cells an .xlsx file holds, so that with the plain
one it keeps within Excel's 64,000 cell formats: a cell of a pair met past
them is written without its colours, and said.")

(defparameter *rowpaint-record-most* (* 4 1024 1024)
  "The most octets of one record read for its cells: a longer record, which is
one line, as a record over lines is read no further than a mebibyte (MiB), is
cut there, its fields past it left out, and said.")

(defparameter *rowpaint-piece-characters* (* 1024 1024)
  "About how many characters of the records written are held before they are
handed on to be written into the file, so that long rows are not held a
thousand at a time.")

(defparameter *rowpaint-xml-head* "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>"
  "What every XML part of a spreadsheet begins with.")

(defstruct (rowpaint-sheet (:constructor make-rowpaint-sheet (kind rope delimiter colours header)) (:predicate nil))
  "A workbook being written from a CSV's text: KIND, :XLSX or :ODS; ROPE, the
text as the export was asked for; DELIMITER, the code of its separator;
COLOURS, its colours then (ROWPAINT-RUNS-SNAPSHOT); HEADER, true when its
first record is its header. AT, the octet the next record begins at, LINE,
its line (from 0), and COLUMN, the character of that line it begins at, past
0 after a record ended by a carriage return alone, which ends no line of the
editor; HEADING, the header's cells, repeated atop each sheet; STYLES, each
pair of a cell (FG . BG) to its number, in the order met; SHEETS, how many
begun; ROWS, the rows of the sheet being written; RECORDS, the records
written; COLUMNS-CUT, CELLS-CUT, COLOURS-CUT and RECORDS-CUT, the fields
left out, the cells cut short, the cells written without their colours and
the records cut at *ROWPAINT-RECORD-MOST*; FOLDS, when the buffer hid some
of its lines as the export was asked for, what it hid (FOLDS-NOW), else NIL;
HIDDEN, what is done with a record not shown, :MARK to write it marked
hidden or :LEAVE to leave it out; HIDDEN-ROWS, the records not shown so
marked or left out; HELD, the characters of the rows
not yet handed on; SPANS, where the
fields of a record are, used again for each (CSV-FIELD-SPANS); STARTS, where
the lines of a record begin in its text, used again for each."
  kind rope delimiter colours header (at 0) (line 0) (column 0) heading
  (styles (make-hash-table :test 'equal)) (sheets 0) (rows 0) (records 0) (columns-cut 0) (cells-cut 0)
  (colours-cut 0) (records-cut 0) folds hidden (hidden-rows 0) (held 0)
  (spans (make-array 64 :element-type 'fixnum :initial-element 0))
  (starts (make-array 16 :element-type 'fixnum :adjustable t :fill-pointer 0)))

;;; Records and their cells

(defun rowpaint-sheet-start (sheet)
  "Where SHEET's text begins its first record: after a UTF-8 byte-order mark,
which is no part of the first field."
  (let ((rope (rowpaint-sheet-rope sheet)))
    (if (and (>= (rope-octet-length rope) 3)
             (= #xEF (rope-octet rope 0)) (= #xBB (rope-octet rope 1)) (= #xBF (rope-octet rope 2)))
        3
        0)))

(defun rowpaint-next-record (sheet)
  "The next record of SHEET's text as a row: a list of its cells, each (TEXT
START END QUOTED PAIR RUNS), the field's value from START below END in TEXT
\(a doubled quote inside one QUOTED standing for one), PAIR the cell's
colours (FG . BG), RUNS the stretches (START END FG) of its value painted in
a text colour; NIL after the last. A record goes on over line ends inside
quotes (CSV-RECORD-END); one ended by a carriage return alone leaves the next
on the same line of the editor, which ends its lines at line feeds alone.
Complexity: O(the record + the runs of its lines)."
  (let* ((rope (rowpaint-sheet-rope sheet)) (size (rope-octet-length rope)) (start (rowpaint-sheet-at sheet)))
    (when (< start size)
      (multiple-value-bind (end next) (csv-record-end rope start :delimiter (rowpaint-sheet-delimiter sheet))
        (let ((text (coerce (rope-string rope :start start
                                              :end (if (> (- end start) *rowpaint-record-most*)
                                                       (progn (incf (rowpaint-sheet-records-cut sheet))
                                                              (rowpaint-character-start
                                                               rope (+ start *rowpaint-record-most*)))
                                                       end))
                            'simple-string))
              (first (rowpaint-sheet-line sheet))
              (column (rowpaint-sheet-column sheet))
              (starts (rowpaint-sheet-starts sheet)))
          (setf (fill-pointer starts) 0)
          (vector-push-extend 0 starts)
          (loop for i from 0 below (length text)
                when (char= #\Newline (char text i))
                  do (vector-push-extend (1+ i) starts))
          (let ((last (+ first (1- (length starts)))))
            (if (and (< end next) (= 10 (rope-octet rope (1- next))))
                (setf (rowpaint-sheet-line sheet) (1+ last) (rowpaint-sheet-column sheet) 0)
                ;; a carriage return alone: the next record goes on on this line, past it
                (setf (rowpaint-sheet-line sheet) last
                      (rowpaint-sheet-column sheet) (+ (if (= first last) column 0)
                                                       (- (length text) (aref starts (1- (length starts))))
                                                       (- next end))))
            (setf (rowpaint-sheet-at sheet) next)
            (rowpaint-record-cells sheet text first last column)))))))

(defun rowpaint-character-start (rope at)
  "Where the character of ROPE that octet AT is in begins: AT, or as far back
as the first octet of a UTF-8 character it is the rest of. Complexity: O(1)."
  (loop for back from 0 to (min 3 at)
        for octet = (rope-octet rope (- at back))
        unless (= (logand octet #xC0) #x80)
          return (let ((length (cond ((< octet #xC0) 1) ((< octet #xE0) 2) ((< octet #xF0) 3) ((< octet #xF8) 4)
                                     (t 1))))
                   (if (> length back) (- at back) at))
        finally (return at)))

(defun rowpaint-record-pieces (sheet text first last column)
  "The text painted on lines FIRST to LAST, the record TEXT, which begins at
COLUMN of line FIRST and whose lines begin at SHEET's STARTS, as stretches of
TEXT (START END PAIR), in order. Complexity: O(log runs + the pieces met)."
  (let ((pieces '()) (starts (rowpaint-sheet-starts sheet)))
    (flet ((index (line at)
             ;; where in TEXT the character AT of LINE is, no further than its line's end
             (let* ((k (- line first))
                    (line-start (aref starts k))
                    (line-end (if (< (1+ k) (length starts)) (1- (aref starts (1+ k))) (length text))))
               (min line-end (+ line-start (max 0 (if (zerop k) (- at column) at)))))))
      (map-rowpaint-runs (lambda (from to pair)
                           (multiple-value-bind (from-line from-column) (rowpaint-line-column from)
                             (multiple-value-bind (to-line to-column) (rowpaint-line-column to)
                               (let ((s (if (< from-line first) 0 (index from-line from-column)))
                                     (e (if (> to-line last)
                                            (length text)
                                            (min (length text) (1+ (index to-line to-column))))))
                                 (when (< s e) (push (list s e pair) pieces))))))
                         (rowpaint-sheet-colours sheet)
                         :from (rowpaint-position first column) :to (rowpaint-position last (rowpaint-line-end))
                         :text t))
    (nreverse pieces)))

(defun rowpaint-record-pair (sheet first last)
  "The pair (FG . BG) the first painted of lines FIRST to LAST of SHEET's text
is painted in, which every cell of the record on them takes; NIL when none of
them is painted. Complexity: O(log runs)."
  (map-rowpaint-runs (lambda (from to pair)
                       (declare (ignore from to))
                       (return-from rowpaint-record-pair pair))
                     (rowpaint-sheet-colours sheet) :from first :to last)
  nil)

(defun rowpaint-record-cells (sheet text first last column)
  "The cells of the record TEXT, lines FIRST to LAST of SHEET's text from
COLUMN of FIRST, its lines beginning at SHEET's STARTS, as
ROWPAINT-NEXT-RECORD gives them; fields past *ROWPAINT-SHEET-COLUMNS* counted
and left out. Complexity: O(fields + painted stretches)."
  (let* ((delimiter (rowpaint-sheet-delimiter sheet))
         (count (csv-field-spans text 0 (length text) delimiter (rowpaint-sheet-spans sheet)))
         (line-pair (rowpaint-record-pair sheet first last))
         (pieces (rowpaint-record-pieces sheet text first last column)))
    (when (> (* 2 count) (length (rowpaint-sheet-spans sheet)))
      ;; more fields than any record before: room for them, and read again
      (setf (rowpaint-sheet-spans sheet) (make-array (* 4 count) :element-type 'fixnum :initial-element 0))
      (csv-field-spans text 0 (length text) delimiter (rowpaint-sheet-spans sheet)))
    (when (> count *rowpaint-sheet-columns*)
      (incf (rowpaint-sheet-columns-cut sheet) (- count *rowpaint-sheet-columns*)))
    (loop with spans = (rowpaint-sheet-spans sheet)
          for k below (min count *rowpaint-sheet-columns*)
          for field-start = (aref spans (* 2 k))
          for field-end = (aref spans (1+ (* 2 k)))
          ;; the stretches are in order and apart: those ending before this field meet no later one
          do (loop while (and pieces (<= (second (first pieces)) field-start)) do (pop pieces))
          collect (multiple-value-bind (start end quoted) (csv-value-bounds text field-start field-end)
                    (let ((ground (cdr line-pair)) (runs '()))
                      (loop for (s e pair) in pieces
                            while (< s field-end)
                            do (when (cdr pair) (setf ground (cdr pair)))
                               (when (and (car pair) (< (max s start) (min e end)))
                                 (push (list (max s start) (min e end) (car pair)) runs)))
                      (list text start end quoted (cons (car line-pair) ground) (nreverse runs)))))))

(defun map-rowpaint-cell-text (function text start end quoted runs default &optional wide)
  "Call FUNCTION with each stretch of a cell's value, TEXT from START below
END, and its text colour: FROM, TO and FG, those RUNS paint in theirs, the
rest in DEFAULT (NIL for the cell's own); a doubled quote inside a QUOTED
value given as one, its second half in no stretch. No more than
*ROWPAINT-CELL-CHARACTERS* characters are given, with WIDE true a character
past the Basic Multilingual Plane counted as two; true when the value was
cut. Complexity: O(END - START + RUNS)."
  (declare (type simple-string text) (type fixnum start end))
  (let ((given 0) (at start) (skip -1) (most *rowpaint-cell-characters*))
    (declare (type fixnum given at skip most))
    (flet ((give (from to fg)
             (declare (type fixnum from to))
             (let ((begin from))
               (declare (type fixnum begin))
               (loop for i of-type fixnum from from below to
                     for c = (schar text i)
                     do (if (= i skip)
                            ;; the second half of a doubled quote
                            (progn (when (< begin i) (funcall function begin i fg))
                                   (setf begin (1+ i)))
                            (let ((size (if (and wide (> (char-code c) #xFFFF)) 2 1)))
                              (when (> (+ given size) most)
                                (when (< begin i) (funcall function begin i fg))
                                (return-from map-rowpaint-cell-text t))
                              (incf given size)
                              (when (and quoted (char= c #\") (< (1+ i) end) (char= #\" (schar text (1+ i))))
                                (setf skip (1+ i))))))
               (when (< begin to) (funcall function begin to fg)))))
      (dolist (run runs)
        (destructuring-bind (s e fg) run
          (when (> s at) (give at s default))
          (give (max at s) e fg)
          (setf at (max at e))))
      (give at end default)
      nil)))

(defun rowpaint-style-number (sheet pair &optional most)
  "The number of SHEET's style for a cell coloured PAIR (FG . BG), 0 for one
with neither; a new one when PAIR is met first, unless SHEET already has MOST
styles: then NIL."
  (if (and (null (car pair)) (null (cdr pair)))
      0
      (let ((styles (rowpaint-sheet-styles sheet)))
        (or (gethash pair styles)
            (and (or (null most) (< (hash-table-count styles) most))
                 (setf (gethash pair styles) (1+ (hash-table-count styles))))))))

(defun rowpaint-styles-in-order (sheet)
  "SHEET's styles met, each (NUMBER FG . BG), in the order of their numbers."
  (let ((styles '()))
    (maphash (lambda (pair number) (push (cons number pair) styles)) (rowpaint-sheet-styles sheet))
    (sort styles #'< :key #'first)))

;;; Writing in pieces

(defun rowpaint-rgb (colour)
  "COLOUR, #rrggbb, as Excel writes a colour: FFRRGGBB."
  (format nil "FF~:@(~a~)" (subseq colour 1)))

(defun write-rowpaint-column-name (index out)
  "Write to OUT the name of column INDEX (from 0) as Excel names it: A, B,
..., Z, AA. Makes nothing."
  (multiple-value-bind (next digit) (floor index 26)
    (when (plusp next) (write-rowpaint-column-name (1- next) out))
    (write-char (code-char (+ 65 digit)) out)))

(defun rowpaint-sheet-rows-left (sheet)
  "Whether SHEET's sheet being written may take another row."
  (< (rowpaint-sheet-rows sheet) *rowpaint-sheet-rows*))

(defun rowpaint-record-hidden-p (sheet start end)
  "Whether the buffer hid every line of the record of SHEET's text from START
below END when the export was asked for (SHEET's FOLDS, FOLDS-HIDE-LINE-P): a
record it showed a line of is written as shown. O(lines of the record × log
n) in what was hidden."
  (let ((folds (rowpaint-sheet-folds sheet)) (rope (rowpaint-sheet-rope sheet)))
    (and folds
         (loop for line = start then (1+ (rope-line-end rope line))
               while (< line end)
               always (folds-hide-line-p folds line)))))

(defun rowpaint-sheet-each-row (sheet out put function)
  "Call FUNCTION with each row of the sheet SHEET begins now, its number
from 1 and whether it is to be marked hidden, to be written to OUT, a string
stream whose text is given to PUT a thousand rows at a time, or once the
rows hold *ROWPAINT-PIECE-CHARACTERS*: the header first when there is one,
then records until the sheet is full or the text ends; a record hidden in
the buffer (ROWPAINT-RECORD-HIDDEN-P) marked hidden, or left out, as SHEET's
HIDDEN says. True when records are left for another sheet."
  (incf (rowpaint-sheet-sheets sheet))
  (setf (rowpaint-sheet-rows sheet) 0)
  (flet ((row (cells &optional hidden)
           (funcall function cells (incf (rowpaint-sheet-rows sheet)) hidden)
           (when (or (zerop (mod (rowpaint-sheet-rows sheet) 1000))
                     (>= (incf (rowpaint-sheet-held sheet) (if cells (length (the string (first (first cells)))) 0))
                         *rowpaint-piece-characters*))
             (setf (rowpaint-sheet-held sheet) 0)
             (job-check-stop)
             (funcall put (get-output-stream-string out)))))
    (when (and (rowpaint-sheet-header sheet) (null (rowpaint-sheet-heading sheet)))
      (setf (rowpaint-sheet-heading sheet) (or (rowpaint-next-record sheet) '())))
    (when (rowpaint-sheet-heading sheet)
      (row (rowpaint-sheet-heading sheet)))
    (loop while (rowpaint-sheet-rows-left sheet)
          do (let* ((start (rowpaint-sheet-at sheet))
                    (cells (rowpaint-next-record sheet))
                    (hidden (and cells (rowpaint-record-hidden-p sheet start (rowpaint-sheet-at sheet)))))
               (unless cells (return))
               (when hidden (incf (rowpaint-sheet-hidden-rows sheet)))
               (unless (and hidden (eq (rowpaint-sheet-hidden sheet) :leave))
                 (incf (rowpaint-sheet-records sheet))
                 (row cells hidden))))
    (< (rowpaint-sheet-at sheet) (rope-octet-length (rowpaint-sheet-rope sheet)))))

;;; Office Open XML (.xlsx)

(defun rowpaint-xlsx-escaped-p (text at to)
  "Whether TEXT at AT, below TO, holds what Excel reads as an escaped
character: _x, four hexadecimal digits, and _."
  (and (<= (+ at 7) to)
       (char= #\_ (char text at))
       (char-equal #\x (char text (+ at 1)))
       (loop for i from (+ at 2) below (+ at 6) always (find (char text i) "0123456789abcdefABCDEF"))
       (char= #\_ (char text (+ at 6)))))

(defun write-rowpaint-xlsx-text (out text from to)
  "Write TEXT from FROM below TO to OUT as the text of a SpreadsheetML string,
to read in Excel as written: XML-ESCAPE, with _x005F before each _xHHHH_ in it
so that it is not read as a character, a character XML cannot hold written as
_xHHHH_, and a carriage return before a line feed left out, one alone written
as a line feed. Complexity: O(TO - FROM)."
  (let ((begin from))
    (flet ((flush (i) (when (< begin i) (xml-escape text :stream out :start begin :end i))))
      (loop for i from from below to
            for c = (char text i)
            for code = (char-code c)
            do (cond ((and (char= c #\_) (rowpaint-xlsx-escaped-p text i to))
                      (flush i)
                      (write-string "_x005F" out)
                      (setf begin i))
                     ((char= c #\Return)
                      (flush i)
                      (unless (and (< (1+ i) (length text)) (char= #\Newline (char text (1+ i))))
                        (write-char #\Newline out))
                      (setf begin (1+ i)))
                     ((or (and (< code 32) (/= code 9) (/= code 10))
                          (<= #xD800 code #xDFFF)
                          (= code #xFFFE) (= code #xFFFF))
                      (flush i)
                      (format out "_x~4,'0X_" code)
                      (setf begin (1+ i)))))
      (flush to))))

(defun write-rowpaint-xlsx-cell (out sheet column cell row)
  "Write to OUT the CELL of COLUMN (from 0) of row ROW as SpreadsheetML: an
inline string in its style, its painted characters runs of their colour. A
cell of a pair met past *ROWPAINT-SHEET-STYLES* is written in none, and
counted."
  (destructuring-bind (text start end quoted pair runs) cell
    (let ((style (or (rowpaint-style-number sheet pair *rowpaint-sheet-styles*)
                     (progn (incf (rowpaint-sheet-colours-cut sheet)) 0))))
      (unless (and (= start end) (zerop style))
        (write-string "<c r=\"" out)
        (write-rowpaint-column-name column out)
        (format out "~d\"~[~:; s=\"~:*~d\"~]" row style)
        (if (= start end)
            (write-string "/>" out)
            (progn
              (write-string " t=\"inlineStr\"><is>" out)
              ;; one text element, or a run of its colour for each stretch when some are painted
              (unless runs (write-string "<t xml:space=\"preserve\">" out))
              (when (map-rowpaint-cell-text
                     (lambda (from to fg)
                       (when runs
                         (format out "<r>~@[<rPr><color rgb=\"~a\"/></rPr>~]<t xml:space=\"preserve\">"
                                 (and fg (rowpaint-rgb fg))))
                       (write-rowpaint-xlsx-text out text from to)
                       (when runs (write-string "</t></r>" out)))
                     text start end quoted runs (and runs (car pair)) t)
                (incf (rowpaint-sheet-cells-cut sheet)))
              (unless runs (write-string "</t>" out))
              (write-string "</is></c>" out)))))))

(defun rowpaint-xlsx-sheet (sheet put)
  "Give PUT the next sheet of SHEET as SpreadsheetML, a piece at a time; true
when records are left for another."
  (let ((out (make-string-output-stream)))
    (write-string *rowpaint-xml-head* out)
    (write-string "<worksheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\"><sheetData>" out)
    (prog1 (rowpaint-sheet-each-row sheet out put
                                    (lambda (cells row hidden)
                                      (format out "<row r=\"~d\"~:[~; hidden=\"1\"~]>" row hidden)
                                      (loop for cell in cells for column from 0
                                            do (write-rowpaint-xlsx-cell out sheet column cell row))
                                      (write-string "</row>" out)))
      (write-string "</sheetData></worksheet>" out)
      (funcall put (get-output-stream-string out)))))

(defun rowpaint-xlsx-styles (sheet)
  "The styles of SHEET's cells as SpreadsheetML's styles part: a font for each
text colour, a fill for each ground, a cell format for each pair.
Complexity: O(styles log styles)."
  (let ((styles (rowpaint-styles-in-order sheet))
        (font-numbers (make-hash-table :test 'equal)) (fill-numbers (make-hash-table :test 'equal))
        (fonts '()) (fills '()))
    ;; fonts from 1 and fills from 2, each colour numbered where it is first met
    (loop for (nil fg . bg) in styles
          do (when (and fg (not (gethash fg font-numbers)))
               (setf (gethash fg font-numbers) (1+ (hash-table-count font-numbers)))
               (push fg fonts))
             (when (and bg (not (gethash bg fill-numbers)))
               (setf (gethash bg fill-numbers) (+ 2 (hash-table-count fill-numbers)))
               (push bg fills)))
    (setf fonts (nreverse fonts) fills (nreverse fills))
    (with-output-to-string (out)
      (format out "~a<styleSheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\">~
                   <fonts count=\"~d\"><font><sz val=\"11\"/><name val=\"Calibri\"/></font>"
              *rowpaint-xml-head* (1+ (length fonts)))
      (dolist (fg fonts)
        (format out "<font><color rgb=\"~a\"/><sz val=\"11\"/><name val=\"Calibri\"/></font>" (rowpaint-rgb fg)))
      (format out "</fonts><fills count=\"~d\"><fill><patternFill patternType=\"none\"/></fill>~
                   <fill><patternFill patternType=\"gray125\"/></fill>" (+ 2 (length fills)))
      (dolist (bg fills)
        (format out "<fill><patternFill patternType=\"solid\"><fgColor rgb=\"~a\"/></patternFill></fill>"
                (rowpaint-rgb bg)))
      (format out "</fills><borders count=\"1\"><border/></borders>~
                   <cellStyleXfs count=\"1\"><xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\" borderId=\"0\"/>~
                   </cellStyleXfs>~
                   <cellXfs count=\"~d\"><xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\" borderId=\"0\" xfId=\"0\"/>"
              (1+ (length styles)))
      (loop for (nil fg . bg) in styles
            do (format out "<xf numFmtId=\"0\" fontId=\"~d\" fillId=\"~d\" borderId=\"0\" xfId=\"0\"~
                            ~:[~; applyFont=\"1\"~]~:[~; applyFill=\"1\"~]/>"
                       (if fg (gethash fg font-numbers) 0)
                       (if bg (gethash bg fill-numbers) 0)
                       fg bg))
      (write-string "</cellXfs><cellStyles count=\"1\"><cellStyle name=\"Normal\" xfId=\"0\" builtinId=\"0\"/>" out)
      (write-string "</cellStyles></styleSheet>" out))))

(defparameter *rowpaint-xlsx-relation*
  "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
  "Where the kinds of relationship of Office Open XML are named.")

(defparameter *rowpaint-xlsx-type* "application/vnd.openxmlformats-officedocument.spreadsheetml."
  "How the content types of SpreadsheetML's parts begin.")

(defun rowpaint-xlsx-parts (sheet)
  "The parts of an .xlsx file that name its sheets, once SHEET's are all
written, each (NAME TEXT): the styles, the workbook, its relationships, the
package's and the content types."
  (let ((count (rowpaint-sheet-sheets sheet)) (head *rowpaint-xml-head*) (relation *rowpaint-xlsx-relation*)
        (type *rowpaint-xlsx-type*))
    (list
     (list "xl/styles.xml" (rowpaint-xlsx-styles sheet))
     (list "xl/workbook.xml"
           (format nil "~a<workbook xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\" ~
                        xmlns:r=\"~a\"><sheets>~{<sheet name=\"Sheet~d\" sheetId=\"~:*~d\" r:id=\"rId~:*~d\"/>~}~
                        </sheets></workbook>"
                   head relation (loop for k from 1 to count collect k)))
     (list "xl/_rels/workbook.xml.rels"
           (format nil "~a<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">~
                        ~{<Relationship Id=\"rId~d\" Type=\"~a/worksheet\" Target=\"worksheets/sheet~d.xml\"/>~}~
                        <Relationship Id=\"rId~d\" Type=\"~a/styles\" Target=\"styles.xml\"/></Relationships>"
                   head (loop for k from 1 to count append (list k relation k)) (1+ count) relation))
     (list "_rels/.rels"
           (format nil "~a<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">~
                        <Relationship Id=\"rId1\" Type=\"~a/officeDocument\" Target=\"xl/workbook.xml\"/>~
                        </Relationships>"
                   head relation))
     (list "[Content_Types].xml"
           (format nil "~a<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">~
                        <Default Extension=\"rels\" ~
                        ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>~
                        <Default Extension=\"xml\" ContentType=\"application/xml\"/>~
                        <Override PartName=\"/xl/workbook.xml\" ContentType=\"~asheet.main+xml\"/>~
                        <Override PartName=\"/xl/styles.xml\" ContentType=\"~astyles+xml\"/>~
                        ~{<Override PartName=\"/xl/worksheets/sheet~d.xml\" ContentType=\"~aworksheet+xml\"/>~}~
                        </Types>"
                   head type type (loop for k from 1 to count append (list k type)))))))

(defun rowpaint-xlsx-entries (sheet)
  "The entries of SHEET's .xlsx file, one each time the function returned is
called (ZIP-WRITE): its sheets, as many as its records need, then the parts
naming them."
  (let ((more t) (parts nil))
    (lambda ()
      (cond (more
             (let ((number (1+ (rowpaint-sheet-sheets sheet))))
               (list (format nil "xl/worksheets/sheet~d.xml" number)
                     (lambda (put) (setf more (rowpaint-xlsx-sheet sheet put))))))
            (t (unless parts (setf parts (cons :given (rowpaint-xlsx-parts sheet))))
               (pop (cdr parts)))))))

;;; OpenDocument (.ods)

(defparameter *rowpaint-ods-names*
  (format nil "xmlns:office=\"urn:oasis:names:tc:opendocument:xmlns:office:1.0\" ~
               xmlns:style=\"urn:oasis:names:tc:opendocument:xmlns:style:1.0\" ~
               xmlns:text=\"urn:oasis:names:tc:opendocument:xmlns:text:1.0\" ~
               xmlns:table=\"urn:oasis:names:tc:opendocument:xmlns:table:1.0\" ~
               xmlns:fo=\"urn:oasis:names:tc:opendocument:xmlns:xsl-fo-compatible:1.0\"")
  "The names an OpenDocument spreadsheet's parts are written in.")

(defun rowpaint-ods-text (out text from to)
  "Write TEXT from FROM below TO as OpenDocument text: spaces after the first
of a run, and one at its start, as text:s, tabs and line ends as their
elements, a carriage return before a line feed left out and one alone a line
end; the rest through XML-ESCAPE, a stretch at a time, so that a character
XML cannot hold is U+FFFD. Complexity: O(TO - FROM)."
  (let ((begin from))
    (flet ((flush (i) (when (< begin i) (xml-escape text :stream out :start begin :end i))))
      (loop for i from from below to
            for c = (char text i)
            do (when (member c '(#\Space #\Tab #\Newline #\Return))
                 (flush i)
                 (setf begin (1+ i))
                 (case c
                   (#\Space (write-string (if (or (= i from) (char= #\Space (char text (1- i)))) "<text:s/>" " ") out))
                   (#\Tab (write-string "<text:tab/>" out))
                   (#\Newline (write-string "<text:line-break/>" out))
                   (#\Return (unless (and (< (1+ i) (length text)) (char= #\Newline (char text (1+ i))))
                               (write-string "<text:line-break/>" out))))))
      (flush to))))

(defun rowpaint-ods-text-style (colour)
  "The name of the OpenDocument text style for the text colour COLOUR,
#rrggbb: T and its digits, so that the content and its head agree without
keeping a count. Complexity: O(1)."
  (format nil "T~(~a~)" (remove #\# colour)))

(defun rowpaint-ods-text-styles (sheet)
  "The automatic styles of SHEET's .ods content for the text colours of its
painted characters: one for each distinct colour in its colour store, which
the whole content is read from before its first row is written. A reader may
drop a style a span names from the styles part, so these go in the content.
Complexity: O(colour runs)."
  (let ((names (make-hash-table :test 'equal)))
    (map-rowpaint-runs (lambda (from to pair)
                         (declare (ignore from to))
                         (when (car pair) (setf (gethash (rowpaint-ods-text-style (car pair)) names) (car pair))))
                       (rowpaint-sheet-colours sheet) :text t)
    (with-output-to-string (out)
      (write-string "<office:automatic-styles>" out)
      (maphash (lambda (name colour)
                 (format out "<style:style style:name=\"~a\" style:family=\"text\">~
                              <style:text-properties fo:color=\"~a\"/></style:style>" name colour))
               names)
      (write-string "</office:automatic-styles>" out))))

(defun write-rowpaint-ods-cell (out sheet cell)
  "Write to OUT the CELL as an OpenDocument table cell: a string in its style,
its painted characters spans of their colour."
  (destructuring-bind (text start end quoted pair runs) cell
    (let ((style (rowpaint-style-number sheet pair)))
      (cond ((and (= start end) (zerop style)) (write-string "<table:table-cell/>" out))
            ((= start end) (format out "<table:table-cell table:style-name=\"ce~d\"/>" style))
            (t (format out "<table:table-cell office:value-type=\"string\"~[~:; table:style-name=\"ce~:*~d\"~]>~
                            <text:p>" style)
               (when (map-rowpaint-cell-text
                      (lambda (from to fg)
                        (if fg
                            (progn (format out "<text:span text:style-name=\"~a\">" (rowpaint-ods-text-style fg))
                                   (rowpaint-ods-text out text from to)
                                   (write-string "</text:span>" out))
                            (rowpaint-ods-text out text from to)))
                      text start end quoted runs nil)
                 (incf (rowpaint-sheet-cells-cut sheet)))
               (write-string "</text:p></table:table-cell>" out))))))

(defun rowpaint-ods-content (sheet put)
  "Give PUT the content of SHEET's .ods file a piece at a time: every sheet,
as many as its records need, in one spreadsheet."
  (let ((out (make-string-output-stream)))
    (format out "~a<office:document-content ~a office:version=\"1.2\">~a<office:body><office:spreadsheet>"
            *rowpaint-xml-head* *rowpaint-ods-names* (rowpaint-ods-text-styles sheet))
    (loop do (format out "<table:table table:name=\"Sheet~d\"><table:table-column/>" (1+ (rowpaint-sheet-sheets sheet)))
          while (prog1 (rowpaint-sheet-each-row sheet out put
                                                (lambda (cells row hidden)
                                                  (declare (ignore row))
                                                  (write-string (if hidden
                                                                    "<table:table-row table:visibility=\"collapse\">"
                                                                    "<table:table-row>")
                                                                out)
                                                  (dolist (cell cells) (write-rowpaint-ods-cell out sheet cell))
                                                  (write-string "</table:table-row>" out)))
                  (write-string "</table:table>" out)))
    (write-string "</office:spreadsheet></office:body></office:document-content>" out)
    (funcall put (get-output-stream-string out))))

(defun rowpaint-ods-styles (sheet)
  "The styles of SHEET's cells as OpenDocument's styles part: a cell style ceN
for each pair. The text styles of painted characters are in the content
(ROWPAINT-ODS-TEXT-STYLES). The cell styles stay here: they are known only
once the rows are written."
  (with-output-to-string (out)
    (format out "~a<office:document-styles ~a office:version=\"1.2\"><office:styles>"
            *rowpaint-xml-head* *rowpaint-ods-names*)
    (loop for (number fg . bg) in (rowpaint-styles-in-order sheet)
          do (format out "<style:style style:name=\"ce~d\" style:family=\"table-cell\">~
                          ~@[<style:table-cell-properties fo:background-color=\"~a\"/>~]~
                          ~@[<style:text-properties fo:color=\"~a\"/>~]</style:style>"
                     number bg fg))
    (write-string "</office:styles></office:document-styles>" out)))

(defun rowpaint-ods-entries (sheet)
  "The entries of SHEET's .ods file (ZIP-WRITE): its kind first and stored, as
OpenDocument asks, then its content, its styles once the content has named
them, and its manifest."
  (let ((entries (list (list "mimetype" "application/vnd.oasis.opendocument.spreadsheet" :method :stored)
                       (list "content.xml" (lambda (put) (rowpaint-ods-content sheet put)))
                       :styles
                       (list "META-INF/manifest.xml"
                             (format nil "~a<manifest:manifest ~
                                          xmlns:manifest=\"urn:oasis:names:tc:opendocument:xmlns:manifest:1.0\" ~
                                          manifest:version=\"1.2\"><manifest:file-entry manifest:full-path=\"/\" ~
                                          manifest:version=\"1.2\" ~
                                          manifest:media-type=\"application/vnd.oasis.opendocument.spreadsheet\"/>~
                                          <manifest:file-entry manifest:full-path=\"content.xml\" ~
                                          manifest:media-type=\"text/xml\"/>~
                                          <manifest:file-entry manifest:full-path=\"styles.xml\" ~
                                          manifest:media-type=\"text/xml\"/></manifest:manifest>"
                                     *rowpaint-xml-head*)))))
    (lambda ()
      (let ((entry (pop entries)))
        (if (eq entry :styles) (list "styles.xml" (rowpaint-ods-styles sheet)) entry)))))

;;; The commands

(defun rowpaint-sheet-words (sheet)
  "What was written of SHEET, in words, for after the file's name."
  (let ((columns (rowpaint-sheet-columns-cut sheet)) (cells (rowpaint-sheet-cells-cut sheet))
        (colours (rowpaint-sheet-colours-cut sheet)) (records (rowpaint-sheet-records-cut sheet))
        (hidden (rowpaint-sheet-hidden-rows sheet)))
    (format nil "~:d record~:p in ~:d sheet~:p~@[, ~a~]~@[, ~a~]~@[, ~a~]~@[, ~a~]~@[, ~a~]"
            (rowpaint-sheet-records sheet) (rowpaint-sheet-sheets sheet)
            (and (plusp hidden)
                 (format nil "~:d hidden record~:p ~:[marked hidden~;left out~]" hidden
                         (eq (rowpaint-sheet-hidden sheet) :leave)))
            (and (plusp records)
                 (format nil "~:d record~:p cut at ~a" records (octets-words *rowpaint-record-most*)))
            (and (plusp columns)
                 (format nil "~:d field~:p past column ~:d left out" columns *rowpaint-sheet-columns*))
            (and (plusp cells)
                 (format nil "~:d cell~:p cut at ~:d characters" cells *rowpaint-cell-characters*))
            (and (plusp colours)
                 (format nil "the colours of ~:d cell~:p left out past ~:d pairs" colours *rowpaint-sheet-styles*)))))

(defun rowpaint-export-sheet-in (buffer kind)
  "Write BUFFER's CSV with its colours as a spreadsheet of KIND, :XLSX or
:ODS, into a file asked for in the minibuffer (beside the file at first, as
*COPY-OUT-DIRECTORY* says), in the background, never over a file nor in a
directory set as evidence (COPY-OUT-LATER). The text and the colours are
taken as they are when it is given. When the buffer hides some of its lines
\(FOLDS-NOW: search filters, folds), it is asked first whether the records
hidden are written, marked hidden in the sheet, or left out; a record shown
in part counts as shown."
  (if (not (typep (buffer-major-mode buffer) 'csv-mode))
      (message "~a is no CSV or TSV file: nothing written" (buffer-name buffer))
      (rowpaint-when-ready
       buffer
       (lambda (state)
         (let* ((sheet (make-rowpaint-sheet kind (buffer-text buffer) (csv-delimiter buffer)
                                            (rowpaint-runs-snapshot (rowpaint-state-colours state))
                                            (list-header-p buffer)))
                (type (if (eq kind :xlsx) "xlsx" "ods"))
                (folds (folds-now buffer)))
           (setf (rowpaint-sheet-at sheet) (rowpaint-sheet-start sheet))
           (when folds
             (setf (rowpaint-sheet-folds sheet) folds
                   (rowpaint-sheet-hidden sheet)
                   (if (rowpaint-y-or-n-p "Export the hidden rows?"
                                          "y writes them, marked hidden in the sheet; n leaves them out.")
                       :mark
                       :leave)))
           (copy-out-directory-later
            (rowpaint-state-path state)
            (lambda (directory)
              (let ((path (read-native-path "Write the spreadsheet into: "
                                            :kind :any :writing t
                                            :initial (path-join directory
                                                                (format nil "~a.~a"
                                                                        (native-file-stem (rowpaint-state-path state))
                                                                        type)))))
                (if (null path)
                    (message "No file named: nothing written")
                    (copy-out-later buffer path
                                    (lambda (put)
                                      (zip-write (if (eq kind :xlsx)
                                                     (rowpaint-xlsx-entries sheet)
                                                     (rowpaint-ods-entries sheet))
                                                 put))
                                    :pieces t :type type
                                    :then (lambda (words)
                                            (message "Spreadsheet: ~a~@[: ~a~]" words
                                                     (and (plusp (rowpaint-sheet-sheets sheet))
                                                          (rowpaint-sheet-words sheet))))))))
            :buffer buffer))))))

(defun rowpaint-export-sheet-from (kind)
  "Write a spreadsheet of KIND of the file at hand (ROWPAINT-EXPORT-SHEET-IN),
or in the manager of the file the current line is in, opened first when it
is not open (ROWPAINT-MANAGER-IN-FILE)."
  (if (typep (buffer-major-mode (current-buffer)) 'rowpaint-manager-mode)
      (rowpaint-manager-in-file (lambda (buffer) (rowpaint-export-sheet-in buffer kind)))
      (rowpaint-export-sheet-in (current-buffer) kind)))

(define-command rowpaint-export-xlsx (:cursors :once)
  "Write this CSV or TSV file as an Excel workbook (.xlsx), its colours in its
cells: a painted line's pair on every cell of its row, painted text's ground
on its cell and its text colour on its own characters. Every field is
written as text, as the editor reads it. Past 1,048,576 rows the rows go on
in another sheet, the header at the top of each. The file is asked for in the
minibuffer, beside the file at first, and written in the background, a piece
at a time, never over a file nor in a directory set as evidence. In the
rowpaint manager, of the file the current line is in, opened first."
  (rowpaint-export-sheet-from :xlsx))

(define-command rowpaint-export-ods (:cursors :once)
  "Write this CSV or TSV file as an OpenDocument spreadsheet (.ods, as
LibreOffice writes), its colours in its cells, as \\[rowpaint-export-xlsx]
writes an Excel workbook."
  (rowpaint-export-sheet-from :ods))

(define-menu rowpaint-export-sheet (:title "Spreadsheet")
  "Write this CSV file with its colours as a spreadsheet: \\`x' as an Excel
workbook (.xlsx), \\`o' as an OpenDocument spreadsheet (.ods). In the
rowpaint manager, of the file the current line is in."
  ("Write as"
   ("x" "Excel workbook (.xlsx)" rowpaint-export-xlsx)
   ("o" "OpenDocument spreadsheet (.ods)" rowpaint-export-ods)))
