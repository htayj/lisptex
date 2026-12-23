(in-package #:lisptex.pdffont-sfnt)

(defun utf16be-hex (code)
  "Encode Unicode scalar value CODE as uppercase UTF-16BE hex string (unistring.c:utf16be_str)."
  (declare (type integer code))
  (cond
    ((<= 0 code #xFFFF)
     (format nil "~4,'0X" code))
    ((<= #x10000 code #x10FFFF)
     (let* ((v (- code #x10000))
            (vh (+ (ash v -10) #xD800))
            (vl (+ (logand v #x3FF) #xDC00)))
       (format nil "~4,'0X~4,'0X" vh vl)))
    (t (error 'tounicode-error :message (format nil "Unicode codepoint out of range: ~D" code)))))

(defun xdigit-upper-p (ch)
  (or (char<= #\0 ch #\9) (char<= #\A ch #\F)))

(defun check-unicode-hex (s multiple-p)
  (let ((len (length s)))
    (when (zerop len) (return-from check-unicode-hex nil))
    (when (and multiple-p (not (zerop (mod len 4))))
      (return-from check-unicode-hex nil))
    (when (and (not multiple-p) (not (<= 4 len 6)))
      (return-from check-unicode-hex nil))
    (dotimes (i len)
      (unless (xdigit-upper-p (char s i))
        (return-from check-unicode-hex nil)))
    (if multiple-p
        (loop for i from 0 below len by 4
              for code = (parse-integer s :start i :end (+ i 4) :radix 16)
              unless (or (<= #x0000 code #xD7FF) (<= #xE000 code #xFFFF))
                do (return-from check-unicode-hex nil)
              finally (return code))
        (let ((code (parse-integer s :radix 16)))
          (when (or (<= #x0000 code #xD7FF) (<= #xE000 code #x10FFFF))
            code)))))

(defun parse-glyph-unicode (glyph-name &optional glyph-table)
  "Resolve GLYPH-NAME to an integer codepoint or UTF-16BE hex string as tounicode.c:set_glyph_unicode."
  (when (or (null glyph-name) (string= glyph-name ".notdef"))
    (return-from parse-glyph-unicode nil))
  (let* ((dot (position #\. glyph-name))
         (s (if dot (subseq glyph-name 0 dot) glyph-name)))
    (when (zerop (length s))
      (return-from parse-glyph-unicode nil))
    (let ((underscore (position #\_ s)))
      (when underscore
        (let ((out (make-string-output-stream))
              (start 0))
          (loop
            (let* ((next (position #\_ s :start start))
                   (part (subseq s start next))
                   (val (parse-glyph-unicode part glyph-table)))
              (cond
                ((stringp val) (write-string val out))
                ((integerp val) (write-string (utf16be-hex val) out)))
              (unless next (return))
              (setf start (1+ next))))
          (return-from parse-glyph-unicode (get-output-stream-string out)))))
    (when glyph-table
      (let ((found (gethash s glyph-table)))
        (when found
          (return-from parse-glyph-unicode found))))
    (when (and (>= (length s) 3) (string= s "uni" :end1 3))
      (let* ((rest (subseq s 3))
             (code (check-unicode-hex rest t)))
        (when code
          (return-from parse-glyph-unicode
            (if (= (length rest) 4) code rest))))
      (return-from parse-glyph-unicode nil))
    (when (and (>= (length s) 1) (char= (char s 0) #\u))
      (let ((code (check-unicode-hex (subseq s 1) nil)))
        (when code
          (return-from parse-glyph-unicode code))))
    nil))

(defun generate-cid-tounicode-cmap (entries &key (font-name "unknown") subset-tag)
  "Generate ToUnicode CMap stream bytes identically to LuaTeX tounicode.c:write_cid_tounicode.
ENTRIES is a list of (cid . value) where VALUE is an integer codepoint or a UTF-16BE hex string."
  (let* ((ordering (format nil "~A-~A" (or subset-tag "UCS") font-name))
         (gtab (make-array 65537 :initial-element nil))
         (range-size (make-array 65537 :element-type 'fixnum :initial-element 0)))
    (dolist (pair entries)
      (let ((cid (car pair))
            (val (cdr pair)))
        (when (and (<= 0 cid 65535) val (null (aref gtab cid)))
          (setf (aref gtab cid) val))))
    ;; Compute range sizes identically to tounicode.c:615-639
    (let ((i 0))
      (loop while (< i 65536)
            for v = (aref gtab i)
            do (cond
                 ((null v)
                  (setf (aref range-size i) 0)
                  (incf i))
                 ((stringp v)
                  (setf (aref range-size i) 1)
                  (incf i))
                 (t
                  (let ((j i)
                        (k (logand i #xFF)))
                    (loop while (and (< i 65536)
                                     (< k 255)
                                     (integerp (aref gtab (1+ i)))
                                     (= (1+ (aref gtab i)) (aref gtab (1+ i))))
                          do (incf i)
                             (incf k))
                    (incf i)
                    (setf (aref range-size j) (- i j)))))))
    (let ((bfrange-count 0)
          (bfchar-count 0))
      (let ((i 0))
        (loop while (< i 65536)
              for rs = (aref range-size i)
              do (cond
                   ((= rs 1) (incf bfchar-count) (incf i))
                   ((> rs 1) (incf bfrange-count) (incf i rs))
                   (t (incf i)))))
      (let ((out (make-string-output-stream)))
        (format out
                "%!PS-Adobe-3.0 Resource-CMap~%~
                 %%DocumentNeededResources: ProcSet (CIDInit)~%~
                 %%IncludeResource: ProcSet (CIDInit)~%~
                 %%BeginResource: CMap (TeX-~A-0)~%~
                 %%Title: (TeX-~A-0 TeX ~A 0)~%~
                 %%Version: 1.000~%~
                 %%EndComments~%~
                 /CIDInit /ProcSet findresource begin~%~
                 12 dict begin~%~
                 begincmap~%~
                 /CIDSystemInfo~%~
                 << /Registry (TeX)~%~
                 /Ordering (~A)~%~
                 /Supplement 0~%~
                 >> def~%~
                 /CMapName /TeX-Identity-~A def~%~
                 /CMapType 2 def~%~
                 1 begincodespacerange~%~
                 <0000> <FFFF>~%~
                 endcodespacerange~%"
                ordering ordering ordering ordering ordering)
        ;; Emit bfrange in chunks of at most 100
        (let ((i 0)
              (rem bfrange-count))
          (loop while (> rem 0)
                for chunk = (min rem 100)
                do (decf rem chunk)
                   (format out "~D beginbfrange~%" chunk)
                   (dotimes (j chunk)
                     (loop while (and (< i 65536) (<= (aref range-size i) 1))
                           do (incf i))
                     (let ((rs (aref range-size i)))
                       (format out "<~4,'0X> <~4,'0X> <~A>~%"
                               i (+ i rs -1) (utf16be-hex (aref gtab i)))
                       (incf i rs)))
                   (format out "endbfrange~%")))
        ;; Emit bfchar in chunks of at most 100; LuaTeX always emits at least one block (even 0).
        (let ((i 0)
              (rem bfchar-count))
          (loop
            (let ((chunk (min rem 100)))
              (decf rem chunk)
              (format out "~D beginbfchar~%" chunk)
              (dotimes (j chunk)
                (loop while (< i 65536)
                      for rs = (aref range-size i)
                      do (cond
                           ((> rs 1) (incf i rs))
                           ((zerop rs) (incf i))
                           (t (return))))
                (let ((v (aref gtab i)))
                  (format out "<~4,'0X> <~A>~%"
                          i (if (stringp v) v (utf16be-hex v))))
                (incf i))
              (format out "endbfchar~%")
              (when (<= rem 0) (return)))))
        (format out
                "endcmap~%~
                 CMapName currentdict /CMap defineresource pop~%~
                 end~%~
                 end~%~
                 %%EndResource~%~
                 %%EOF~%")
        (ascii-string-to-octets (get-output-stream-string out))))))

(defun simple-last-byte-valid-p (src-code-1 src-code-2 code)
  (let* ((hex (utf16be-hex code))
         (last-byte (parse-integer hex :start (- (length hex) 2) :radix 16)))
    (< last-byte (- 255 (- src-code-2 src-code-1)))))

(defun generate-simple-tounicode-cmap (entries &key (name "no-name"))
  "Generate 8-bit ToUnicode CMap stream bytes identically to LuaTeX tounicode.c:do_write_tounicode."
  (let* ((enc-name (let ((len (length name)))
                     (if (and (>= len 4) (string= name ".enc" :start1 (- len 4)))
                         (subseq name 0 (- len 4))
                         (concatenate 'string name "-builtin"))))
         (gtab (make-array 257 :initial-element nil))
         (range-size (make-array 257 :element-type 'fixnum :initial-element 0)))
    (dolist (pair entries)
      (let ((code (car pair))
            (val (cdr pair)))
        (when (and (<= 0 code 255) val)
          (setf (aref gtab code) val))))
    (let ((i 0))
      (loop while (< i 256)
            for v = (aref gtab i)
            do (cond
                 ((null v)
                  (setf (aref range-size i) 0)
                  (incf i))
                 ((stringp v)
                  (setf (aref range-size i) 1)
                  (incf i))
                 (t
                  (let ((j i))
                    (loop while (and (< i 256)
                                     (integerp (aref gtab (1+ i)))
                                     (= (1+ (aref gtab i)) (aref gtab (1+ i)))
                                     (simple-last-byte-valid-p j i (aref gtab i)))
                          do (incf i))
                    (incf i)
                    (setf (aref range-size j) (- i j)))))))
    (let ((bfrange-count 0)
          (bfchar-count 0))
      (let ((i 0))
        (loop while (< i 256)
              for rs = (aref range-size i)
              do (cond
                   ((= rs 1) (incf bfchar-count) (incf i))
                   ((> rs 1) (incf bfrange-count) (incf i rs))
                   (t (incf i)))))
      (let ((out (make-string-output-stream)))
        (format out
                "%!PS-Adobe-3.0 Resource-CMap~%~
                 %%DocumentNeededResources: ProcSet (CIDInit)~%~
                 %%IncludeResource: ProcSet (CIDInit)~%~
                 %%BeginResource: CMap (TeX-~A-0)~%~
                 %%Title: (TeX-~A-0 TeX ~A 0)~%~
                 %%Version: 1.000~%~
                 %%EndComments~%~
                 /CIDInit /ProcSet findresource begin~%~
                 12 dict begin~%~
                 begincmap~%~
                 /CIDSystemInfo~%~
                 << /Registry (TeX)~%~
                 /Ordering (~A)~%~
                 /Supplement 0~%~
                 >> def~%~
                 /CMapName /TeX-~A-0 def~%~
                 /CMapType 2 def~%~
                 1 begincodespacerange~%~
                 <00> <FF>~%~
                 endcodespacerange~%"
                enc-name enc-name enc-name enc-name enc-name)
        (let ((i 0)
              (rem bfrange-count))
          (loop while (> rem 0)
                for chunk = (min rem 100)
                do (decf rem chunk)
                   (format out "~D beginbfrange~%" chunk)
                   (dotimes (j chunk)
                     (loop while (and (< i 256) (<= (aref range-size i) 1))
                           do (incf i))
                     (let ((rs (aref range-size i)))
                       (format out "<~2,'0X> <~2,'0X> <~A>~%"
                               i (+ i rs -1) (utf16be-hex (aref gtab i)))
                       (incf i rs)))
                   (format out "endbfrange~%")))
        (let ((i 0)
              (rem bfchar-count))
          (loop
            (let ((chunk (min rem 100)))
              (decf rem chunk)
              (format out "~D beginbfchar~%" chunk)
              (dotimes (j chunk)
                (loop while (< i 256)
                      for rs = (aref range-size i)
                      do (cond
                           ((> rs 1) (incf i rs))
                           ((zerop rs) (incf i))
                           (t (return))))
                (let ((v (aref gtab i)))
                  (format out "<~2,'0X> <~A>~%"
                          i (if (stringp v) v (utf16be-hex v))))
                (incf i))
              (format out "endbfchar~%")
              (when (<= rem 0) (return)))))
        (format out
                "endcmap~%~
                 CMapName currentdict /CMap defineresource pop~%~
                 end~%~
                 end~%~
                 %%EndResource~%~
                 %%EOF~%")
        (ascii-string-to-octets (get-output-stream-string out))))))
