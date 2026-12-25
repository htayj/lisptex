(in-package #:lisptex.pdffont-sfnt)

;;; writettf.c: TrueType files for fonts with one-byte codes, and the CFF table of OpenType files.

(defparameter +subset-table-order+
  '("OS/2" "PCLT" "cmap" "cvt " "fpgm" "glyf" "head" "hhea" "hmtx" "loca" "maxp" "name" "post"
    "prep"))

(defparameter +ambiguous-glyph-names+
  '("Delta" "Omega" "Pi" "Sigma" "dmacron" "macron" "periodcentered"))

(defconstant +mac-glyph-count+ 258)

(defstruct simple-glyph
  (offset 0 :type u32)
  (new-offset 0 :type fixnum)
  (width 0 :type u16)
  (bearing 0 :type u16)
  (name ".notdef" :type string)
  (name-index 0 :type fixnum)
  (new-index -1 :type fixnum))

(defstruct name-record platform encoding language id text)

(defstruct (simple-file (:constructor %make-simple-file (font warn)))
  (font nil :type sfnt-font)
  (warn #'identity :type function)
  (metrics '() :type list)
  (name nil :type (or null string))
  (glyphs #() :type simple-vector)
  (names '() :type list)
  (post-format 0 :type u32)
  (units-per-em 1000 :type u16)
  (long-loca-p nil :type boolean))

(defun simple-fail (control &rest arguments)
  (error 'sfnt-parse-error :message (apply #'format nil control arguments)))

(defun simple-warn (file control &rest arguments)
  (funcall (simple-file-warn file) (apply #'format nil control arguments)))

(defun table-start (file tag)
  (let ((table (sfnt-find-table (simple-file-font file) tag)))
    (if table (sfnt-table-offset table) (simple-fail "can't find table '~a'" tag))))

(defun has-table-p (file tag) (and (sfnt-find-table (simple-file-font file) tag) t))

(defun table-reader (file tag &optional (skip 0))
  "A function that reads the next N octets as an unsigned number, from SKIP octets into TAG."
  (let ((position (+ (table-start file tag) skip))
        (buffer (sfnt-font-buffer (simple-file-font file))))
    (lambda (n)
      (when (> (+ position n) (length buffer)) (simple-fail "unexpected EOF"))
      (let ((value 0))
        (dotimes (i n value)
          (setf value (logior (ash value 8) (aref buffer position)))
          (incf position))))))

(defun read-signed (reader) (u16->s16 (funcall reader 2)))

(defun font-units (file n) (truncate (* n 1000) (simple-file-units-per-em file)))

(defun put-metrics (file &rest metrics)
  (setf (simple-file-metrics file) (append metrics (simple-file-metrics file))))

(defun read-simple-head (file)
  (let ((read (table-reader file "head" 18)))
    (setf (simple-file-units-per-em file) (funcall read 2))
    (when (zerop (simple-file-units-per-em file)) (simple-fail "no units in the em"))
    (funcall read 16)
    (put-metrics file :bbox (loop repeat 4 collect (font-units file (read-signed read))))
    (funcall read 6)
    (setf (simple-file-long-loca-p file) (/= 0 (funcall read 2)))))

(defun read-simple-hhea (file)
  "Returns the number of widths in hmtx."
  (let ((read (table-reader file "hhea" 4)))
    (put-metrics file :ascent (font-units file (read-signed read))
                      :descent (font-units file (read-signed read)))
    (funcall read 26)
    (funcall read 2)))

(defun read-simple-pclt (file)
  (when (has-table-p file "PCLT")
    (let* ((read (table-reader file "PCLT" 10))
           (x-height (funcall read 2)))
      (funcall read 4)
      (put-metrics file :x-height (font-units file x-height)
                        :cap-height (font-units file (funcall read 2))))))

(defun read-simple-angle (file)
  "Returns the format of the post table."
  (let* ((read (table-reader file "post")) (format (funcall read 4))
         (whole (funcall read 2)) (fraction (/ (funcall read 2) 65536)))
    (put-metrics file :italic-angle (if (> whole #x7FFF)
                                        (- (truncate (+ (- #x10000 whole) fraction)))
                                        (truncate (+ whole fraction))))
    (setf (simple-file-post-format file) format)))

(defun read-simple-hmtx (file count)
  (let ((read (table-reader file "hmtx")) (width 0))
    (loop for glyph across (simple-file-glyphs file)
          for i from 0
          do (when (< i count) (setf width (funcall read 2)))
             (setf (simple-glyph-width glyph) width
                   (simple-glyph-bearing glyph) (funcall read 2)))))

(defun read-pascal-strings (file start)
  (let* ((table (sfnt-find-table (simple-file-font file) "post"))
         (buffer (sfnt-font-buffer (simple-file-font file)))
         (end (min (length buffer) (+ (sfnt-table-offset table) (sfnt-table-length table)))))
    (coerce (loop with position = start
                  while (< position end)
                  collect (let ((next (min end (+ position 1 (aref buffer position)))))
                            (prog1 (octets-to-ascii-string buffer (1+ position) next)
                              (setf position next))))
            'simple-vector)))

(defun read-simple-names (file)
  "The glyph names of the post table."
  (let ((glyphs (simple-file-glyphs file)) (format (simple-file-post-format file)))
    (flet ((mac-indices (named)
             (loop for i from 0 below (min +mac-glyph-count+ (length glyphs))
                   for glyph = (svref glyphs i)
                   do (setf (simple-glyph-name-index glyph) i)
                      (when named (setf (simple-glyph-name glyph) (aref +mac-glyph-names+ i))))))
      (case format
        (#x00010000 (mac-indices t))
        (#x00020000
         (let* ((read (table-reader file "post" 32)) (count (funcall read 2))
                (strings (read-pascal-strings file (+ (table-start file "post") 34 (* 2 count)))))
           (loop for i from 0 below (min count (length glyphs))
                 for glyph = (svref glyphs i)
                 for index = (funcall read 2)
                 for extra = (- index +mac-glyph-count+)
                 do (setf (simple-glyph-name-index glyph) index
                          (simple-glyph-name glyph)
                          (cond ((minusp extra) (aref +mac-glyph-names+ index))
                                ((< extra (length strings)) (svref strings extra))
                                (t ""))))))
        (t
         (unless (= format #x00030000)
           (simple-warn file "unsupported format '~8,'0X' of 'post' table, assuming 3.0" format))
         (mac-indices nil))))))

(defun read-simple-loca (file)
  "Returns the offset at the end, which belongs to no glyph."
  (let* ((read (table-reader file "loca")) (long (simple-file-long-loca-p file)))
    (flet ((next () (if long (funcall read 4) (* 2 (funcall read 2)))))
      (loop for glyph across (simple-file-glyphs file)
            do (setf (simple-glyph-offset glyph) (next)))
      (next))))

(defun plain-name (octets)
  (string-from-codes (remove-if (lambda (code) (or (find code "()<>[]{}/%" :key #'char-code)
                                                   (= code 32) (<= 9 code 13)))
                                octets)))

(defun string-from-codes (codes) (map 'string #'code-char codes))

(defun read-simple-name-table (file)
  "The records, and the PostScript name if there is one."
  (let* ((table (sfnt-find-table (simple-file-font file) "name"))
         (buffer (sfnt-font-buffer (simple-file-font file)))
         (read (table-reader file "name" 2))
         (count (funcall read 2))
         (storage (+ (sfnt-table-offset table) 6 (* 12 count))))
    (funcall read 2)
    (setf (simple-file-names file)
          (loop repeat count
                collect (let ((platform (funcall read 2)) (encoding (funcall read 2))
                              (language (funcall read 2)) (id (funcall read 2))
                              (size (funcall read 2)) (offset (funcall read 2)))
                          (when (> (+ storage offset size) (length buffer))
                            (simple-fail "unexpected EOF"))
                          (make-name-record
                           :platform platform :encoding encoding :language language :id id
                           :text (subseq buffer (+ storage offset) (+ storage offset size))))))
    (flet ((find-name (platform encodings)
             (find-if (lambda (record)
                        (and (= (name-record-platform record) platform)
                             (member (name-record-encoding record) encodings)
                             (= (name-record-id record) 6)))
                      (simple-file-names file))))
      (let ((mac (find-name 1 '(0))) (windows (find-name 3 '(0 1))))
        (setf (simple-file-name file)
              (cond (mac (plain-name (name-record-text mac)))
                    (windows
                     (plain-name (loop with text = (name-record-text windows)
                                       for i from 1 below (length text) by 2
                                       for code = (aref text i)
                                       until (zerop code) collect code)))))))))

(defun read-simple-truetype (octets warn)
  "Read OCTETS as writettf does; WARN is called with the text of each warning."
  (declare (type octet-vector octets) (type function warn))
  (let ((file (%make-simple-file (make-sfnt-font :type :truetype :buffer octets) warn)))
    (sfnt-read-table-directory (simple-file-font file) 0)
    (let ((count (funcall (table-reader file "maxp" 4) 2)))
      (setf (simple-file-glyphs file) (make-array count))
      (map-into (simple-file-glyphs file) #'make-simple-glyph))
    (read-simple-head file)
    (let ((widths (read-simple-hhea file)))
      (read-simple-pclt file)
      (read-simple-hmtx file widths))
    (read-simple-angle file)
    (read-simple-names file)
    (let ((end (read-simple-loca file)))
      (setf (simple-file-glyphs file)
            (concatenate 'simple-vector (simple-file-glyphs file)
                         (list (make-simple-glyph :offset end)))))
    (read-simple-name-table file)
    file))

(defun simple-glyph-count (file) (1- (length (simple-file-glyphs file))))

;;; Reencoding

(defun scan-c-integer (text start radix)
  "sscanf with %i, for which RADIX is NIL, or %X: the number at START of TEXT, or NIL."
  (let* ((end (length text))
         (i (or (position-if-not (lambda (c) (or (char= c #\Space) (<= 9 (char-code c) 13)))
                                 text :start start)
                end))
         (sign 1))
    (when (and (< i end) (find (char text i) "+-"))
      (when (char= (char text i) #\-) (setf sign -1))
      (incf i))
    (let ((radix (or radix (if (and (< i end) (char= (char text i) #\0)) 8 10))))
      (when (and (member radix '(8 16)) (< (+ i 2) end) (string-equal "0x" text :start2 i
                                                                                :end2 (+ i 2))
                 (digit-char-p (char text (+ i 2)) 16))
        (setf radix 16)
        (incf i 2))
      (let ((stop (or (position-if-not (lambda (c) (digit-char-p c radix)) text :start i) end)))
        (and (< i stop) (* sign (parse-integer text :start i :end stop :radix radix)))))))

(defun prefixed-number (prefix name radix)
  (and (eql (mismatch prefix name) (length prefix))
       (scan-c-integer name (length prefix) radix)))

(defun read-simple-cmap (file platform encoding)
  "ttf_read_cmap: a hash table from codes to glyphs, or NIL without a subtable of format 4."
  (let* ((read (table-reader file "cmap" 2))
         (offset (loop repeat (funcall read 2)
                       for p = (funcall read 2) for e = (funcall read 2) for o = (funcall read 4)
                       when (and (= p platform) (= e encoding)) return o)))
    (when offset
      (let ((read (table-reader file "cmap" offset)) (map (make-hash-table)))
        (when (= (funcall read 2) 4)
          (let* ((length (funcall read 2))
                 (count (progn (funcall read 2) (floor (funcall read 2) 2))))
            (funcall read 6)
            (flet ((words (n) (coerce (loop repeat n collect (funcall read 2)) 'simple-vector)))
              (let* ((ends (words count)) (starts (progn (funcall read 2) (words count)))
                     (deltas (words count)) (ranges (words count))
                     (glyphs (words (max 0 (floor (- length 16 (* 8 count)) 2)))))
                (dotimes (segment count map)
                  (let ((delta (svref deltas segment)) (range (svref ranges segment))
                        (start (svref starts segment)))
                    (loop for code from start to (min (svref ends segment) #xFFFE)
                          unless (= range #xFFFF)
                            do (map-code file map code
                                         (segment-glyph glyphs (- code start) segment count
                                                        delta range code)))))))))))))

(defun segment-glyph (glyphs at segment count delta range code)
  (if (zerop range)
      (logand (+ delta code) #xFFFF)
      (let* ((k (+ at (floor range 2) segment (- count)))
             (glyph (if (< -1 k (length glyphs)) (svref glyphs k) 0)))
        (if (zerop glyph) 0 (logand (+ glyph delta) #xFFFF)))))

(defun map-code (file map code index)
  (let ((old (gethash code map)))
    (cond ((>= index (simple-glyph-count file))
           (simple-fail "cmap issue, glyph index ~d out of range [0..~d)" index
                        (simple-glyph-count file)))
          (old (simple-warn file "cmap issue, multiple glyphs are mapped to unicode ~4,'0X, ~d ~
                                  will be used, ~d is ignored)" code old index))
          (t (setf (gethash code map) index)))))

(defun unicode-map (file cache)
  "The Unicode subtable, read once per file: CACHE is a cons whose car holds it."
  (when (eq (car cache) :unread)
    (setf (car cache) (or (read-simple-cmap file 3 1) (read-simple-cmap file 0 3))))
  (car cache))

(defun find-named-glyph (file name cache report-missing)
  "The index of the glyph that an encoding calls NAME, or NIL after a warning."
  (let ((count (simple-glyph-count file)) (index (prefixed-number "index" name nil)))
    (if index
        (cond ((< -1 index count) index)
              (t (simple-warn file "'~a' out of valid range [0..~d)" name count) nil))
        (let ((code (prefixed-number "uni" name 16)))
          (if code
              (let ((map (unicode-map file cache)))
                (cond ((null map) (funcall report-missing) nil)
                      ((gethash code map))
                      (t (simple-warn file "unicode uni~4,'0X is not mapped to any glyph"
                                      (ldb (byte 32 0) code))
                         nil)))
              (or (position name (simple-file-glyphs file) :key #'simple-glyph-name
                                                           :test #'string= :end count)
                  (progn (simple-warn file "glyph '~a' not found" name) nil)))))))

;;; Writing

(defstruct (simple-output (:constructor make-simple-output (file &aux (buffer (make-octet-buf)))))
  "DIRECTORY has entries (tag checksum offset length), and KEPT the glyphs written so far."
  (file nil :type simple-file)
  (buffer nil :type octet-buf)
  (directory '() :type list)
  (kept nil)
  (encoding nil)
  (adjustment 0 :type fixnum))

(defun output-fill (output) (octet-buf-length (simple-output-buffer output)))

(defun call-with-output-table (output tag function)
  (let* ((buffer (simple-output-buffer output)) (start (octet-buf-length buffer)))
    (funcall function buffer)
    (let ((length (- (octet-buf-length buffer) start)))
      (buf-push-zeros buffer (mod (- length) 4))
      (push (list tag
                  (sfnt-calc-checksum (octet-buf-data buffer) start (octet-buf-length buffer))
                  start length)
            (simple-output-directory output)))))

(defmacro with-output-table ((buffer output tag) &body body)
  `(call-with-output-table ,output ,tag (lambda (,buffer) ,@body)))

(defun copy-octets (output buffer start count)
  (let ((source (sfnt-font-buffer (simple-file-font (simple-output-file output)))))
    (when (> (+ start count) (length source)) (simple-fail "unexpected EOF"))
    (buf-push-bytes buffer source start (+ start count))))

(defun copy-simple-table (output tag)
  (let ((table (sfnt-find-table (simple-file-font (simple-output-file output)) tag)))
    (with-output-table (buffer output tag)
      (copy-octets output buffer (sfnt-table-offset table) (sfnt-table-length table)))))

(defun start-simple-output (output table-count)
  (let ((buffer (simple-output-buffer output)) (bits (integer-length table-count)))
    (buf-push-u32 buffer #x00010000)
    (buf-push-u16 buffer table-count)
    (buf-push-u16 buffer (ash 1 (+ bits 3)))
    (buf-push-u16 buffer (1- bits))
    (buf-push-u16 buffer (- (ash table-count 4) (ash 1 (+ bits 3))))
    (buf-push-zeros buffer (* 16 table-count))))

(defun signed-checksum (data end)
  "The sum over a file as LuaTeX makes it, where char is signed."
  (let ((sum 0))
    (loop for i from 0 below end by 4
          do (loop for j from 0 below 4
                   for octet = (aref data (+ i j))
                   for value = (if (> octet 127) (- octet 256) octet)
                   do (incf sum (ash value (* 8 (- 3 j))))))
    (ldb (byte 32 0) sum)))

(defun finish-simple-output (output tags)
  (let ((data (octet-buf-data (simple-output-buffer output))) (position 12))
    (dolist (tag tags)
      (let ((entry (assoc tag (simple-output-directory output) :test #'string=)))
        (when entry
          (replace data (ascii-string-to-octets tag) :start1 position)
          (loop for value in (rest entry)
                for at from (+ position 4) by 4
                do (put-be-u32 data at value))
          (incf position 16))))
    (put-be-u32 data (simple-output-adjustment output)
                (- #xB1B0AFBA (signed-checksum data (output-fill output))))
    (buf-to-octets (simple-output-buffer output))))

(defun write-simple-head (output loca-format)
  "LOCA-FORMAT is NIL to keep that of the file."
  (let ((start (table-start (simple-output-file output) "head")))
    (with-output-table (buffer output "head")
      (copy-octets output buffer start 8)
      (setf (simple-output-adjustment output) (octet-buf-length buffer))
      (buf-push-u32 buffer 0)
      (copy-octets output buffer (+ start 12) 38)
      (cond (loca-format (buf-push-u16 buffer loca-format) (buf-push-u16 buffer 0))
            (t (copy-octets output buffer (+ start 50) 4))))))

(defun copy-simple-truetype (file)
  "ttf_copy_font"
  (let ((output (make-simple-output file))
        (tags (map 'list #'sfnt-table-tag (sfnt-font-tables (simple-file-font file)))))
    (start-simple-output output (length tags))
    (dolist (tag tags)
      (if (string= tag "head") (write-simple-head output nil) (copy-simple-table output tag)))
    (finish-simple-output output tags)))

(defun keep-glyph (output index)
  "The new number of the glyph INDEX."
  (let ((glyph (svref (simple-file-glyphs (simple-output-file output)) index))
        (kept (simple-output-kept output)))
    (when (minusp (simple-glyph-new-index glyph))
      (setf (simple-glyph-new-index glyph) (fill-pointer kept))
      (vector-push-extend index kept))
    (simple-glyph-new-index glyph)))

(defun reindex-glyphs (output names cache)
  "ttf_reindex_glyphs: NAMES are 256 glyph names, or NIL for codes that are not used."
  (let ((file (simple-output-file output)) (told nil))
    (setf (simple-output-kept output)
          (make-array 256 :adjustable t :fill-pointer 2 :initial-element 0)
          (aref (simple-output-kept output) 1) 1
          (simple-output-encoding output)
          (map 'simple-vector
               (lambda (name)
                 (let ((index (and name (string/= name ".notdef")
                                   (find-named-glyph
                                    file name cache
                                    (lambda ()
                                      (unless told
                                        (setf told t)
                                        (simple-warn file "no unicode mapping found, all ~
                                                           'uniXXXX' names will be ignored")))))))
                   (if index (keep-glyph output index) 0)))
               names))))

(defun write-composite-glyph (output buffer position)
  "The parts of a composite glyph, whose first is at POSITION, with new glyph numbers."
  (let ((source (sfnt-font-buffer (simple-file-font (simple-output-file output)))) (flags 0))
    (flet ((copy (count) (copy-octets output buffer position count) (incf position count)))
      (loop
        (when (> (+ position 4) (length source)) (simple-fail "unexpected EOF"))
        (setf flags (be-u16 source position))
        (copy 2)
        (buf-push-u16 buffer (keep-glyph output (be-u16 source position)))
        (incf position 2)
        (copy (if (logtest flags 1) 4 2))
        (cond ((logtest flags 8) (copy 2))
              ((logtest flags 64) (copy 4))
              ((logtest flags 128) (copy 8)))
        (unless (logtest flags 32) (return)))
      (when (logtest flags 256)
        (let ((count (be-u16 source position))) (copy 2) (copy count))))))

(defun write-simple-glyf (output)
  "Returns the length."
  (let* ((file (simple-output-file output)) (glyphs (simple-file-glyphs file))
         (source (sfnt-font-buffer (simple-file-font file)))
         (table (table-start file "glyf")) (start (output-fill output)) (length 0))
    (with-output-table (buffer output "glyf")
      (loop for i from 0
            while (< i (length (simple-output-kept output)))
            do (let* ((index (aref (simple-output-kept output) i)) (glyph (svref glyphs index))
                      (from (+ table (simple-glyph-offset glyph)))
                      (size (- (simple-glyph-offset (svref glyphs (1+ index)))
                               (simple-glyph-offset glyph))))
                 (setf (simple-glyph-new-offset glyph) (- (octet-buf-length buffer) start))
                 (unless (zerop size)
                   (copy-octets output buffer from 10)
                   (if (logtest #x80 (aref source from))
                       (write-composite-glyph output buffer (+ from 10))
                       (copy-octets output buffer (+ from 10) (max 0 (- size 10)))))))
      (setf length (- (octet-buf-length buffer) start)))
    length))

(defmacro do-kept-glyphs ((glyph output) &body body)
  (let ((index (gensym)) (glyphs (gensym)))
    `(let ((,glyphs (simple-file-glyphs (simple-output-file ,output))))
       (loop for ,index across (simple-output-kept ,output)
             do (let ((,glyph (svref ,glyphs ,index))) ,@body)))))

(defun write-simple-loca (output glyf-length)
  "Returns the format."
  (let ((offsets '()))
    (do-kept-glyphs (glyph output) (push (simple-glyph-new-offset glyph) offsets))
    (setf offsets (nreverse (cons glyf-length offsets)))
    (let ((long (or (>= glyf-length #x20000) (some #'oddp offsets))))
      (with-output-table (buffer output "loca")
        (dolist (offset offsets)
          (if long (buf-push-u32 buffer offset) (buf-push-u16 buffer (floor offset 2)))))
      (if long 1 0))))

(defun write-simple-os2 (output)
  (let* ((file (simple-output-file output)) (start (table-start file "OS/2"))
         (version (funcall (table-reader file "OS/2") 2)))
    (when (> version 3) (simple-fail "unknown version '~4,'0X' of OS/2 table" version))
    (with-output-table (buffer output "OS/2")
      (buf-push-u16 buffer 1)
      (copy-octets output buffer (+ start 2) 40)
      (dolist (range '(#x00000003 #x10000000 0 0)) (buf-push-u32 buffer range))
      (copy-octets output buffer (+ start 58) 6)
      (buf-push-u16 buffer 0)
      (buf-push-u16 buffer #xF0FF)
      (copy-octets output buffer (+ start 68) 10)
      (buf-push-u32 buffer #x80000000)
      (buf-push-u32 buffer 0))))

(defun write-simple-counts (output)
  "hhea, hmtx and maxp, which have the number of glyphs."
  (let ((file (simple-output-file output)) (count (length (simple-output-kept output))))
    (with-output-table (buffer output "hhea")
      (copy-octets output buffer (table-start file "hhea") 34)
      (buf-push-u16 buffer count))
    (with-output-table (buffer output "hmtx")
      (do-kept-glyphs (glyph output)
        (buf-push-u16 buffer (simple-glyph-width glyph))
        (buf-push-u16 buffer (simple-glyph-bearing glyph))))
    (with-output-table (buffer output "maxp")
      (buf-push-u32 buffer #x00010000)
      (buf-push-u16 buffer count)
      (copy-octets output buffer (+ (table-start file "maxp") 6) 26))))

(defun tagged-name (record tag)
  "The text of RECORD, after TAG and a plus if it has a name of the font."
  (let ((platform (name-record-platform record)) (encoding (name-record-encoding record))
        (text (name-record-text record)))
    (if (and (member (name-record-id record) '(1 3 4 6))
             (or (and (= platform 1) (= encoding 0)) (and (= platform 3) (<= encoding 1))))
        (concatenate 'octet-vector
                     (loop for char across (concatenate 'string tag "+")
                           when (= platform 3) collect 0
                           collect (char-code char))
                     text)
        text)))

(defun write-simple-name (output tag)
  (let* ((records (simple-file-names (simple-output-file output)))
         (texts (loop for record in records collect (tagged-name record tag)))
         (offset 0))
    (with-output-table (buffer output "name")
      (buf-push-u16 buffer 0)
      (buf-push-u16 buffer (length records))
      (buf-push-u16 buffer (+ 6 (* 12 (length records))))
      (loop for record in records
            for text in texts
            do (dolist (value (list (name-record-platform record) (name-record-encoding record)
                                    (name-record-language record) (name-record-id record)
                                    (length text) offset))
                 (buf-push-u16 buffer value))
               (incf offset (length text)))
      (dolist (text texts) (buf-push-bytes buffer text)))))

(defun write-simple-post (output)
  (let* ((file (simple-output-file output)) (start (table-start file "post"))
         (named (/= (simple-file-post-format file) #x00030000)) (extra 0))
    (with-output-table (buffer output "post")
      (buf-push-u32 buffer (if named #x00020000 #x00030000))
      (copy-octets output buffer (+ start 4) 28)
      (when named
        (buf-push-u16 buffer (length (simple-output-kept output)))
        (do-kept-glyphs (glyph output)
          (when (or (>= (simple-glyph-name-index glyph) +mac-glyph-count+)
                    (member (simple-glyph-name glyph) +ambiguous-glyph-names+ :test #'string=))
            (setf (simple-glyph-name-index glyph) (+ +mac-glyph-count+ extra))
            (incf extra))
          (buf-push-u16 buffer (simple-glyph-name-index glyph)))
        (do-kept-glyphs (glyph output)
          (when (>= (simple-glyph-name-index glyph) +mac-glyph-count+)
            (buf-push-byte buffer (length (simple-glyph-name glyph)))
            (buf-push-ascii buffer (simple-glyph-name glyph))))))))

(defun write-simple-cmap (output)
  "A Macintosh subtable, of format 0 if the glyphs fit in octets and else 6, and a symbol one."
  (let* ((small (< (length (simple-output-kept output)) 256))
         (encoding (simple-output-encoding output)))
    (with-output-table (buffer output "cmap")
      (flet ((words (&rest values) (dolist (value values) (buf-push-u16 buffer value))))
        (words 0 2)
        (words 1 0) (buf-push-u32 buffer 20)
        (words 3 0) (buf-push-u32 buffer (+ 20 (if small 262 522)))
        (cond (small (words 0 262 0)
                     (loop for index across encoding do (buf-push-byte buffer index)))
              (t (words 6 522 0 0 256)
                 (loop for index across encoding do (words index))))
        (words 4 544 0 4 4 1 0 #xF0FF #xFFFF 0 #xF000 #xFFFF 0 1 4 0)
        (loop for index across encoding do (words index))))))

(defun subset-simple-truetype (file names tag cache)
  "ttf_subset_font: the glyphs that NAMES, 256 glyph names or NIL, ask for. TAG goes before the
names of the font, and CACHE is (:UNREAD) or what an earlier call for the same file left there."
  (let ((output (make-simple-output file)) (optional '("PCLT" "fpgm" "cvt " "prep")))
    (start-simple-output output (- (length +subset-table-order+)
                                   (count-if-not (lambda (tag) (has-table-p file tag)) optional)))
    (dolist (tag optional) (when (has-table-p file tag) (copy-simple-table output tag)))
    (reindex-glyphs output names cache)
    (let ((loca-format (write-simple-loca output (write-simple-glyf output))))
      (write-simple-os2 output)
      (write-simple-head output loca-format))
    (write-simple-counts output)
    (write-simple-name output tag)
    (write-simple-post output)
    (table-start file "cmap")
    (write-simple-cmap output)
    (finish-simple-output output +subset-table-order+)))

(defun read-simple-opentype (octets warn)
  "writeotf: the CFF table of OCTETS, and the metrics as APPLY-SFNT-METRICS takes them."
  (declare (type octet-vector octets) (type function warn))
  (let* ((file (%make-simple-file (make-sfnt-font :type :postscript :buffer octets) warn))
         (font (simple-file-font file)))
    (sfnt-read-table-directory font 0)
    (when (has-table-p file "head") (read-simple-head file))
    (when (has-table-p file "hhea") (read-simple-hhea file))
    (read-simple-pclt file)
    (when (has-table-p file "post") (read-simple-angle file))
    (let* ((tag (if (has-table-p file "CFF2") "CFF2" "CFF ")) (start (table-start file tag))
           (end (+ start (sfnt-table-length (sfnt-find-table font tag)))))
      (when (> end (length octets)) (simple-fail "unexpected EOF"))
      (values (subseq octets start end) (simple-file-metrics file)))))
