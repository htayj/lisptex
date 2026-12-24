(in-package :lisptex.pdfe.tests)

;;; PDF files as octets

(defun latin (text) (map '(simple-array (unsigned-byte 8) (*)) #'char-code text))
(defun as-text (octets) (map 'string #'code-char octets))

(defun raw-pdf (objects &key (version "1.7") (trailer ""))
  "A file with the texts OBJECTS as objects 1 and so on, the first being the catalog."
  (let ((offsets '()))
    (let ((body (with-output-to-string (s)
                  (let ((position 0))
                    (flet ((put (text) (write-string text s) (incf position (length text))))
                      (put (format nil "%PDF-~a~%" version))
                      (loop for object in objects for n from 1
                            do (push position offsets)
                               (put (format nil "~d 0 obj~%~a~%endobj~%" n object))))))))
      (latin (format nil "~axref~%0 ~d~%0000000000 65535 f ~%~{~10,'0d 00000 n ~%~}trailer~%~
                          << /Size ~d /Root 1 0 R ~a >>~%startxref~%~d~%%%EOF~%"
                     body (1+ (length objects)) (reverse offsets) (1+ (length objects)) trailer
                     (length body))))))

(defun stream-object (data &optional (entries ""))
  (format nil "<< /Length ~d ~a >>~%stream~%~a~%endstream" (length data) entries data))

(defparameter *pages*
  '("<< /Type /Catalog /Pages 2 0 R >>"
    "<< /Type /Pages /Kids [ 3 0 R ] /Count 1 /MediaBox [ 0 0 100 200.5 ] >>"
    "<< /Type /Page /Parent 2 0 R /Contents 4 0 R /Resources << >> /CropBox [ 90 80 10 20 ] >>"))

(defparameter *syntax*
  '("(a\\(b\\)c (nested) \\101\\7\\n)" "(line\\
break)" "()" "<48656C6c6F>" "<48 65 6>" "<>" "<~87cURD]i~>" "<~~>" "/Name" "/A#20B#2f" "/" "1" "-7"
    "+3" "2147483648" "-2147483649" "99999999999" "1.5" "-.5" "4." ".25" "0.000001" "12345.678901"
    "true" "false" "null" "[ ]" "[ 1 [ 2 [ /X ] ] (s) ]" "<< >>" "<< /A << /B [ 1 ] >> /C#20 2 >>"
    "4 0 R" "99 0 R" "[ 1 0 R 2 3 0 R ]" "[/A/B(c)<64>1]" "<< /A 1 /A 2 /B null >>"
    "<</K(v)/N/M/R 3 0 R>>" "(\\\\ \\) \\8 \\x)")
  "Objects as they may be written in a file")

(defun syntax-pdf (texts)
  (raw-pdf (append *pages*
                   (list (stream-object "1 0 0 rg q 10 20 (x\\)y) Tj [ 1 [ 2 ] /A ] TJ Q")
                         (format nil "<< ~{/K~d ~a ~}>>"
                                 (loop for text in texts for i from 1
                                       append (list i text)))
                         (format nil "[ ~{~a ~}]" texts))
                   texts)
           :trailer "/Info 5 0 R /List 6 0 R"))

;;; Filters

(defun hexadecimal (data) (format nil "~{~2,'0x~}>" (coerce (latin data) 'list)))

(defun ascii85 (data)
  (with-output-to-string (s)
    (loop with octets = (latin data)
          for start from 0 below (length octets) by 4
          for count = (min 4 (- (length octets) start))
          for word = (loop for i below 4
                           sum (ash (if (< i count) (aref octets (+ start i)) 0)
                                    (* 8 (- 3 i))))
          do (if (and (= count 4) (zerop word))
                 (write-char #\z s)
                 (loop for i from 4 downto (- 4 count)
                       do (write-char (code-char (+ 33 (mod (floor word (expt 85 i)) 85))) s))))
    (write-string "~>" s)))

(defun run-length (data)
  (with-output-to-string (s)
    (loop for start from 0 below (length data) by 100
          for part = (subseq data start (min (length data) (+ start 100)))
          do (if (and (> (length part) 1) (every (lambda (c) (char= c (char part 0))) part))
                 (format s "~a~a" (code-char (- 257 (length part))) (char part 0))
                 (format s "~a~a" (code-char (1- (length part))) part)))
    (write-char (code-char 128) s)))

(defun lzw (data)
  "DATA in codes of nine bits, which a clear code now and then keeps that short."
  (let ((bits (with-output-to-string (s)
                (loop for char across data for i from 0
                      do (when (zerop (mod i 200)) (format s "~9,'0b" 256))
                         (format s "~9,'0b" (char-code char)))
                (format s "~9,'0b" 257))))
    (coerce (loop for start from 0 below (length bits) by 8
                  collect (code-char (parse-integer (format nil "~8,,,'0a"
                                                            (subseq bits start
                                                                    (min (length bits) (+ start 8))))
                                                    :radix 2)))
            'string)))

(defun flate (data) (as-text (pdf:zlib-compress (latin data))))

(defun with-row-filter (data columns filter)
  "DATA with the number of a PNG filter before each row"
  (with-output-to-string (s)
    (loop for start from 0 below (length data) by columns
          do (format s "~a~a" (code-char filter)
                     (subseq data start (min (length data) (+ start columns)))))))

(defun random-data ()
  (let ((line (pick "q 1 0 0 1 10 20 cm BT /F1 12 Tf (Hello) Tj ET Q " "aaaaaaaaaaaaaaaaaaaaaaaaaa"
                    "" "x" (map 'string #'code-char (loop repeat (random 60)
                                                          collect (random 256))))))
    (format nil "~{~a~}" (make-list (pick 1 1 3 40) :initial-element line))))

(defun random-stream-object ()
  (let ((data (random-data)))
    (case (random 9)
      (0 (stream-object data))
      (1 (stream-object (hexadecimal data) "/Filter /ASCIIHexDecode"))
      (2 (stream-object (ascii85 data) "/Filter /ASCII85Decode"))
      (3 (stream-object (run-length data) "/Filter [ /RunLengthDecode ]"))
      (4 (stream-object (lzw data) "/Filter /LZWDecode"))
      (5 (stream-object (flate data) "/Filter /FlateDecode"))
      (6 (stream-object (ascii85 (flate data)) "/Filter [ /ASCII85Decode /FlateDecode ]"))
      (7 (let ((whole (subseq data 0 (* 10 (floor (length data) 10)))))
           (stream-object (flate (with-row-filter whole 10 (random 5)))
                          "/Filter /FlateDecode /DecodeParms << /Predictor 15 /Columns 10 >>")))
      (8 (stream-object data (pick "/Filter /DCTDecode" "/Filter /Unknown" "/Filter null"
                                   "/Filter [ ]"))))))

(defun random-raw-pdf ()
  (let* ((texts (loop repeat (between 3 12)
                      collect (nth (random (length *syntax*)) *syntax*)))
         (objects (append *pages* (list (stream-object (random-data)))
                          (loop repeat (between 1 6) collect (random-stream-object))
                          texts)))
    (raw-pdf objects :version (pick "1.4" "1.7" "2.0")
                     :trailer (format nil "/All [ ~{~d 0 R ~}]"
                                      (loop for n from 1 to (length objects) collect n)))))

;;; Files other programs write

(defun generated-pdf ()
  (coerce (it::build-source-pdf-from-spec
           (check-it:generate (check-it:generator (it::epdf-spec-gen))))
          '(simple-array (unsigned-byte 8) (*))))

(defun backend-run ()
  (destructuring-bind (settings commands &rest pages) (bt::random-pdf-run)
    (list* (append (list :minor-version (pick 4 5 7) :object-compress-level (random 4)) settings)
           commands (subseq pages 0 (min 2 (length pages))))))

(defun backend-pdf ()
  "A document of lisptex-pdfbackend"
  (with-scratch (directory)
    (loop for run = (backend-run)
          for document = (progn
                           (bt::write-image-files (second run) directory)
                           (bt::our-document run (list :directory (string-right-trim
                                                                   "/" (namestring directory))
                                                       :banner "This is LuaTeX")))
          when (stringp document) return (latin document))))

(defun luatex-pdf ()
  "A document of the reference"
  (loop for document = (with-scratch (directory) (bt::reference-document (backend-run) directory))
        when document return (latin document)))

(defun encrypted-pdf (octets options)
  "OCTETS encrypted by qpdf with the passwords user and owner, or NIL."
  (with-scratch (directory)
    (st::write-octets octets (merge-pathnames "in.pdf" directory))
    (uiop:run-program (format nil "qpdf --allow-weak-crypto --encrypt user owner ~a -- in.pdf out.pdf"
                              options)
                      :directory directory :ignore-error-status t)
    (let ((path (merge-pathnames "out.pdf" directory)))
      (and (probe-file path) (st::read-octets path)))))

(defparameter *encryptions* '("40" "128 --use-aes=n" "128 --use-aes=y" "256"
                              "128 --use-aes=y --cleartext-metadata"))

(defun make-corpus ()
  "Files that take long to make, which the random cases share."
  (remove nil
          (append (loop repeat 6 collect (backend-pdf))
                  (loop repeat 3 collect (luatex-pdf))
                  (loop repeat 4 collect (generated-pdf))
                  (loop for options in *encryptions*
                        collect (encrypted-pdf (generated-pdf) options)))))

;;; Damage. An edit is (position new), the position being a fraction of the length, or (:cut part).

(defun random-edit ()
  (if (chance 0.1)
      (list :cut (random 1.0))
      (list (random 1.0) (pick "" " " "0" "9" "<<" ">>" "[" "]" "(" ")" "/" "R" "obj" "endobj"
                               "stream" "%" (string (code-char (random 256)))))))

(defun damaged (octets edits)
  (dolist (edit edits octets)
    (destructuring-bind (position new) edit
      (setf octets
            (if (eq position :cut)
                (subseq octets 0 (floor (* new (length octets))))
                (let ((at (floor (* position (length octets)))))
                  (concatenate '(simple-array (unsigned-byte 8) (*))
                               (subseq octets 0 at) (latin new)
                               (subseq octets (min (length octets) (1+ at))))))))))
