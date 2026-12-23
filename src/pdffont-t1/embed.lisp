(in-package :lisptex.pdffont-t1)

(defconstant +post-subrs-lines+ 5)

(defstruct (font-program (:constructor make-font-program (octets length1 length2 length3)))
  (octets nil :type octets)
  (length1 0 :type index)
  (length2 0 :type index)
  (length3 0 :type index))

(defun copy-glyph-name (names from to)
  (unless (and (< -1 from 256) (< -1 to 256))
    (fail-type1 "encoding copies outside the vector"))
  (setf (svref names to) (svref names from)))

(defun after-phrase (text i phrase)
  (let ((at (search phrase text :start2 i)))
    (unless at (fail-type1 "invalid pfb, no~a found in dup" phrase))
    (skip-one-space text (+ at (length phrase)))))

(defun read-encoding-array (t1 names text)
  (let ((add (glyph-name-adder names))
        (i (skip-one-space text (1+ (position #\[ text)))))
    (loop
      (setf i (scan-glyph-names text i add))
      (unless (find (ch text i) '(#\Newline #\%))
        (when (or (prefix-at-p "] def" text i) (prefix-at-p "] readonly def" text i))
          (return))
        (fail-type1 "a name or '] def' or '] readonly def' expected: '~a'" (trimmed-line text)))
      (next-line t1)
      (setf text (line-text t1)
            i 0))))

(defun read-encoding-program (t1 names text)
  (let ((i (or (position #\Newline text) (length text))))
    (flet ((code-p (n) (<= 0 n 255))
           (match (count &rest pattern)
             (let ((values (scan-pattern text i pattern)))
               (and (= (length values) count) values))))
      (loop
        (when (find (ch text i) '(#\Newline #\Nul))
          (next-line t1)
          (setf text (line-text t1)
                i 0))
        (let ((put (match 2 "dup" :int :word "put"))
              (copy (match 2 "dup" "dup" :int "exch" :int "get" "put"))
              (move (match 3 "dup" "dup" :int :int "getinterval" :int "exch" "putinterval")))
          (cond ((and put (code-p (first put)) (char= (char (second put) 0) #\/))
                 (let ((name (subseq (second put) 1)))
                   (unless (string= name +notdef+)
                     (setf (svref names (first put)) name)))
                 (setf i (after-phrase text i " put")))
                ((and copy (every #'code-p copy))
                 (copy-glyph-name names (second copy) (first copy))
                 (setf i (after-phrase text i " get put")))
                ((and move (every #'code-p move))
                 (destructuring-bind (from count to) move
                   (dotimes (k count) (copy-glyph-name names (+ from k) (+ to k))))
                 (setf i (after-phrase text i " putinterval")))
                ((and (or (zerop i) (char= (char text (1- i)) #\Space))
                      (string= "def" (trimmed-line (subseq text i))))
                 (return))
                (t
                 (setf i (skip-one-space
                          text (or (position-if (lambda (c) (find c '(#\Space #\Newline)))
                                                text :start i)
                                   (length text)))))))))))

(defun read-builtin-encoding (t1)
  "Read the /Encoding that starts on the current line into a vector of 256 names."
  (let ((names (make-glyph-names)) (text (line-text t1)))
    (cond ((line-suffix-p t1 "def")
           (let ((name (or (scan-word text (length "/Encoding")) "")))
             (unless (string= name "StandardEncoding")
               (fail-type1 "cannot subset font (unknown predefined encoding '~a')" name))
             (setf (t1-standard-encoding-p t1) t)
             (replace names +standard-names+)))
          ((or (prefix-at-p "/Encoding [" text 0) (prefix-at-p "/Encoding[" text 0))
           (read-encoding-array t1 names text))
          (t (read-encoding-program t1 names text)))
    names))

(defun cid-name (id)
  "The C string LuaTeX sees when it reads a wide glyph entry as a glyph name."
  (coerce (loop for shift from 0 by 8 below 32
                for byte = (ldb (byte 8 shift) id)
                until (zerop byte) collect (code-char byte))
          'string))

(defun write-encoding (t1 names)
  (if (t1-standard-encoding-p t1)
      (put-text t1 "/Encoding StandardEncoding def~%")
      (let* ((descriptor (t1-descriptor t1))
             (wanted (if (map-entry-cid-keyed-p (descriptor-map-entry descriptor))
                         (mapcar #'cid-name (cid-list descriptor))
                         (glyph-list descriptor)))
             (codes (make-name-set))
             (written nil))
        (put-text t1 "/Encoding 256 array~%0 1 255 {1 index exch /.notdef put} for~%")
        (loop for code from 255 downto 0
              for name = (svref names code)
              unless (string= name +notdef+) do (setf (gethash name codes) code))
        (dolist (name wanted)
          (let ((code (gethash name codes)))
            (when code
              (put-text t1 "dup ~d /~a put~%" code name)
              (setf written t))))
        (unless written (put-text t1 "dup 0 /.notdef put~%"))
        (put-text t1 "readonly def~%"))))

(defun subset-clear-part (t1 registry)
  (next-line t1)
  (loop until (line-prefix-p t1 "/Encoding")
        do (scan-parameter t1)
           (put-line t1)
           (next-line t1))
  (let ((names (read-builtin-encoding t1))
        (descriptor (t1-descriptor t1)))
    (setf (descriptor-builtin-names descriptor) names)
    (loop for code being the hash-keys of (descriptor-codes descriptor)
          do (setf (gethash (svref names code) (descriptor-glyphs descriptor)) t))
    (replace (sink-octets (t1-sink t1)) (text-octets (make-subset-tag descriptor registry))
             :start1 (t1-font-name-offset t1))
    (write-encoding t1 names))
  (loop do (next-line t1)
           (scan-parameter t1)
           (unless (line-prefix-p t1 "/UniqueID") (put-line t1))
        while (eq (t1-eexec-state t1) :before)))

(defun reset-subrs (t1)
  (setf (t1-subrs t1) nil
        (t1-token-pair t1) nil
        (t1-scan-charstrings-p t1) nil
        (t1-synthetic-p t1) t))

(defun read-subr-entries (t1 size)
  (let ((subrs (make-array size)))
    (map-into subrs #'make-charstring)
    (setf (t1-subrs t1) subrs
          (t1-subrs-start t1) (line-text t1))
    (next-line t1)
    (loop until (zerop (t1-data-length t1))
          do (store-subr t1)
             (next-line t1))
    (loop for i below (min size 4)
          do (setf (cs-used-p (svref subrs i)) t))))

(defun read-subrs-tail (t1)
  "Collect the lines between the last subr and /CharStrings. Returns false if there are too
many of them, which marks the font as synthetic."
  (let ((lines '()))
    (loop repeat +post-subrs-lines+
          do (when (charstrings-line-p t1)
               (setf (t1-subrs-end t1) (apply #'concatenate 'string (nreverse lines)))
               (return t))
             (push (line-text t1) lines)
             (next-line t1))))

(defun read-subrs (t1)
  "Read up to the /CharStrings line, writing the private entries and storing the subrs."
  (next-line t1)
  (loop until (or (charstrings-line-p t1) (subrs-line-p t1))
        do (scan-parameter t1)
           (unless (line-prefix-p t1 "/UniqueID") (put-line t1))
           (next-line t1))
  (loop
    (setf (t1-scan-charstrings-p t1) t
          (t1-scan-keys-p t1) nil)
    (unless (subrs-line-p t1) (return))
    (let ((size (scan-number (line-text t1) (1+ (length "/Subrs")))))
      (when (zerop size)
        (loop until (charstrings-line-p t1) do (next-line t1))
        (return))
      (when (minusp size) (fail-type1 "Subrs array: invalid size '~d'" size))
      (read-subr-entries t1 size)
      (when (read-subrs-tail t1) (return))
      (reset-subrs t1)
      (loop until (or (charstrings-line-p t1) (subrs-line-p t1)) do (next-line t1)))))

(defun mark-everything (t1)
  (flet ((mark (entry) (when (cs-valid-p entry) (setf (cs-used-p entry) t))))
    (map nil #'mark (t1-glyphs t1))
    (when (t1-subrs t1)
      (map nil #'mark (t1-subrs t1))
      (setf (t1-last-subr t1) (1- (length (t1-subrs t1)))))))

(defun mark-named-glyphs (t1)
  "Mark the wanted glyphs in name order. Accent parts that marking adds to the set are
visited too when they sort after the current name, as in LuaTeX's tree traversal."
  (flet ((next-name (previous)
           (loop with next = nil
                 for name being the hash-keys of (descriptor-glyphs (t1-descriptor t1))
                 when (and (or (null previous) (string< previous name))
                           (or (null next) (string< name next)))
                   do (setf next name)
                 finally (return next))))
    (loop for name = (next-name nil) then (next-name name)
          while name do (mark-glyph t1 name))))

(defun mark-used (t1 wide)
  (let ((descriptor (t1-descriptor t1)))
    (cond ((or (t1-synthetic-p t1) (descriptor-all-glyphs-p descriptor)) (mark-everything t1))
          (t
           (mark-glyph t1 +notdef+)
           (if wide
               (dolist (id (cid-list descriptor))
                 (unless (< id (length (t1-glyphs t1)))
                   (fail-type1 "glyph index '~d' out of range" id))
                 (mark-glyph t1 (cs-name (aref (t1-glyphs t1) id))))
               (mark-named-glyphs t1))
           (when (t1-subrs t1)
             (setf (t1-last-subr t1)
                   (or (position-if #'cs-used-p (t1-subrs t1) :from-end t) -1)))))))

(defun put-counted-line (t1 text position count)
  "Write TEXT with the number at POSITION replaced by COUNT."
  (put-text t1 "~a" (with-newline
                     (format nil "~a~d~a" (subseq text 0 position) count
                             (subseq text (or (position-if-not #'digit-p text :start position)
                                              (length text)))))))

(defun put-tail (t1 text)
  (let ((line (with-newline text)))
    (when (> (length line) 1) (put-text t1 "~a" line))))

(defun put-charstring (t1 entry control &rest arguments)
  (declare (type charstring entry))
  (put-text t1 "~? ~d" control arguments (cs-length entry))
  (emit t1 (cs-data entry) 0 (length (cs-data entry))))

(defun put-subrs (t1)
  (let* ((filler (make-array (1+ (t1-len-iv t1)) :element-type '(unsigned-byte 8)
                                                 :initial-element 0))
         (stub (progn (setf (aref filler (t1-len-iv t1)) +return+)
                      (crypt filler +charstring-key+ 0 (length filler) :encrypt)))
         (count (1+ (t1-last-subr t1))))
    (destructuring-bind (open close)
        (or (t1-token-pair t1) (fail-type1 "mismatched subroutine begin/end token pairs"))
      (put-counted-line t1 (t1-subrs-start t1) (1+ (length "/Subrs")) count)
      (loop for number below count
            for entry = (svref (t1-subrs t1) number)
            do (cond ((cs-used-p entry) (put-charstring t1 entry "dup ~d" number))
                     (t (put-text t1 "dup ~d ~d~a " number (length stub) open)
                        (emit t1 stub 0 (length stub))
                        (put-text t1 " ~a~%" close)))))
    (put-tail t1 (t1-subrs-end t1))))

(defun put-glyphs (t1 wide)
  (let* ((glyphs (t1-glyphs t1))
         (notdef (and wide (gethash +notdef+ (t1-glyphs-by-name t1)))))
    (put-counted-line t1 (t1-glyphs-start t1) (t1-glyphs-size-position t1)
                      (if wide (1+ (length glyphs)) (count-if #'cs-used-p glyphs)))
    (loop for entry across glyphs
          for data = (if (cs-used-p entry) entry notdef)
          when data do (put-charstring t1 data "/~a" (cs-name entry)))
    (put-tail t1 (t1-glyphs-end t1))))

(defun join-split-charstrings-line (t1)
  "Some fonts put the size after /CharStrings on the next line."
  (let ((text (line-text t1)))
    (unless (scan-integer text (+ (charstrings-line-p t1) (length "/CharStrings")))
      (next-line t1)
      (set-line t1 (with-newline (concatenate 'string text (line-text t1)))))))

(defun subset-charstrings (t1 wide)
  (join-split-charstrings-line t1)
  (let* ((text (line-text t1))
         (position (+ (search "/CharStrings" text) (length "/CharStrings") 1))
         (size (scan-number text position)))
    (setf (t1-glyphs-start t1) text
          (t1-glyphs-size-position t1) position
          (t1-glyphs t1) (make-array (max size 1) :adjustable t :fill-pointer 0))
    (next-line t1)
    (loop until (zerop (t1-data-length t1))
          do (store-glyph t1 size)
             (next-line t1))
    (setf (t1-glyphs-end t1) (line-text t1))
    (mark-used t1 wide)
    (when (t1-subrs t1) (put-subrs t1))
    (put-glyphs t1 wide)))

(defun subset-end (t1)
  (cond ((t1-synthetic-p t1)
         (loop until (search "definefont" (line-text t1))
               do (next-line t1)
                  (put-line t1))
         (loop until (eexec-end-p t1) do (next-line t1))
         (put-line t1))
        (t
         (loop until (eexec-end-p t1)
               do (next-line t1)
                  (put-line t1)))))

(defun copy-clear-part (t1)
  (loop do (next-line t1)
           (scan-parameter t1)
           (put-line t1)
        while (eq (t1-eexec-state t1) :before)))

(defun copy-encrypted-part (t1)
  (loop do (next-line t1)
           (scan-parameter t1)
           (put-line t1)
        until (or (charstrings-line-p t1) (subrs-line-p t1)))
  (setf (t1-scan-charstrings-p t1) t)
  (loop do (next-line t1)
           (put-line t1)
        until (eexec-end-p t1)))

(defun embed-type1 (descriptor octets &key (tags (make-tag-registry)))
  "Produce the font program for DESCRIPTOR's marked glyphs from the PFA or PFB image OCTETS.
DESCRIPTOR receives the metrics, font name, built-in encoding and subset tag; TAGS records
the subset tags in use in the document."
  (let ((t1 (make-type1 (coerce octets 'octets) descriptor))
        (wide (map-entry-cid-keyed-p (descriptor-map-entry descriptor)))
        (length1 0)
        (length2 0))
    (if (subsetted-p t1)
        (subset-clear-part t1 tags)
        (copy-clear-part t1))
    (setf length1 (output-offset t1))
    (start-eexec t1)
    (cond ((subsetted-p t1)
           (read-subrs t1)
           (subset-charstrings t1 wide)
           (subset-end t1))
          (t (copy-encrypted-part t1)))
    (setf length2 (- (output-offset t1) length1))
    (stop-eexec t1)
    (setf (descriptor-embedded-p descriptor) t)
    (make-font-program (subseq (sink-octets (t1-sink t1)) 0 (output-offset t1))
                       length1 length2 0)))

(defun font-program-stream (program)
  "The /FontFile stream object for PROGRAM."
  (pdf:pdf-stream (pdf:pdf-dict "Length1" (pdf:pdf-int (font-program-length1 program))
                                "Length2" (pdf:pdf-int (font-program-length2 program))
                                "Length3" (pdf:pdf-int (font-program-length3 program)))
                  (font-program-octets program)))
