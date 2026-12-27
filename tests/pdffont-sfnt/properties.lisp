(in-package #:lisptex.pdffont-sfnt.tests)

(define-test pdffont-sfnt-suite)

(defun scratch-path (control &rest arguments)
  "The name, formatted from CONTROL, of a file in the directory TMPDIR names."
  (format nil "~A~?" (uiop:native-namestring (uiop:temporary-directory)) control arguments))

(defun octets-equal-p (a b)
  (and (= (length a) (length b))
       (every #'= a b)))

(defun first-diff-index (a b)
  (loop for i from 0 below (min (length a) (length b))
        when (/= (aref a i) (aref b i))
          return i
        finally (return (if (= (length a) (length b)) nil (min (length a) (length b))))))

(defun kpsewhich (filename)
  (multiple-value-bind (stdout stderr exit-code)
      (uiop:run-program (list "kpsewhich" filename)
                        :output :string
                        :error-output :string
                        :ignore-error-status t)
    (declare (ignore stderr))
    (when (zerop exit-code)
      (let ((trimmed (string-trim '(#\Newline #\Return #\Space) stdout)))
        (when (> (length trimmed) 0)
          trimmed)))))

(defun run-qpdf-check (pdf-octets)
  (let ((tmp (scratch-path "lisptex-sfnt-qpdf-~D-~D.pdf"
                           (get-universal-time)
                           (random 1000000000))))
    (unwind-protect
         (progn
           (with-open-file (out tmp :direction :output
                                    :element-type '(unsigned-byte 8)
                                    :if-exists :supersede)
             (write-sequence pdf-octets out))
           (multiple-value-bind (stdout stderr exit-code)
               (uiop:run-program (list "qpdf" "--check" tmp)
                                 :output :string
                                 :error-output :string
                                 :ignore-error-status t)
             (values (zerop exit-code) exit-code stdout stderr)))
      (uiop:delete-file-if-exists tmp))))

(defun run-luatex-font-oracle (font-path format-str ps-name used-specs
                               &key (tounicode-p t) (subset-p t) (units-per-em 1000)
                                    (font-size 655360) (x-height 282000) (quad 655360))
  "Compile a minimal document in reference luatex embedding FONT-PATH with USED-SPECS.
USED-SPECS is a list of (char-code gid width-sp height-sp depth-sp tounicode-str-or-nil).
Returns a plist (:subset-tag :font-bytes :tounicode-bytes :cidset-bytes :widths-obj :fd-dict :type0-dict :cidfont-dict)."
  (let* ((seed (random 1000000000))
         (dir (scratch-path "lisptex-sfnt-oracle-~D-~D" (get-universal-time) seed))
         (tex-path (format nil "~A/doc.tex" dir))
         (pdf-path (format nil "~A/doc.pdf" dir)))
    (ensure-directories-exist (format nil "~A/" dir))
    (unwind-protect
         (progn
           (with-open-file (out tex-path :direction :output :if-exists :supersede)
             (format out "\\outputmode=1~%")
             (format out "\\pdfvariable compresslevel 0~%")
             (format out "\\pdfvariable objcompresslevel 0~%")
             (format out "\\directlua{~%")
             (format out "  local f = font.define({~%")
             (format out "    name = \"oracle-font\",~%")
             (format out "    filename = ~S,~%" font-path)
             (format out "    psname = ~S,~%" ps-name)
             (format out "    format = ~S,~%" format-str)
             (format out "    encodingbytes = 2,~%")
             (format out "    units_per_em = ~D,~%" units-per-em)
             (format out "    embedding = ~S,~%" (if subset-p "subset" "full"))
             (format out "    size = ~D,~%" font-size)
             (format out "    designsize = ~D,~%" font-size)
             (format out "    tounicode = ~D,~%" (if tounicode-p 1 0))
             (format out "    characters = {~%")
             (dolist (spec used-specs)
               (destructuring-bind (code gid wd ht dp tu) spec
                 (format out "      [~D] = { index = ~D, width = ~D, height = ~D, depth = ~D~@[, tounicode = ~S~] },~%"
                         code gid wd ht dp tu)))
             (format out "    },~%")
             (format out "    parameters = { x_height = ~D, quad = ~D }~%" x-height quad)
             (format out "  })~%")
             (format out "  font.current(f)~%")
             (format out "  for _, c in ipairs({~{~D~^, ~}}) do~%"
                     (mapcar #'first used-specs))
             (format out "    tex.sprint(unicode.utf8.char(c))~%")
             (format out "  end~%")
             (format out "}~%\\bye~%"))
           (multiple-value-bind (stdout stderr exit-code)
               (uiop:run-program
                (list "luatex" "--interaction=nonstopmode"
                      (format nil "--output-directory=~A" dir)
                      tex-path)
                :output :string
                :error-output :string
                :ignore-error-status t)
             (unless (and (zerop exit-code) (probe-file pdf-path))
               (error "luatex oracle failed (exit ~D):~%~A~%~A" exit-code stdout stderr)))
           (let ((pdf (parse-pdf-file pdf-path))
                 (type0-dict nil)
                 (cidfont-dict nil)
                 (fd-dict nil)
                 (widths-obj nil)
                 (font-bytes nil)
                 (tounicode-bytes nil)
                 (cidset-bytes nil)
                 (subset-tag nil))
             (dolist (num (parsed-pdf-object-numbers pdf))
               (let ((obj (parsed-pdf-get-object pdf num)))
                 (when (and (pdf-dict-p obj)
                            (let ((ty (pdf-dict-get obj "Type"))
                                  (sub (pdf-dict-get obj "Subtype")))
                              (and (pdf-name-p ty) (string= (pdf-name-value ty) "Font")
                                   (pdf-name-p sub) (string= (pdf-name-value sub) "Type0"))))
                   (setf type0-dict obj))))
             (unless type0-dict
               (error "No Type0 font found in luatex oracle PDF"))
             (let* ((base-name (pdf-name-value (pdf-dict-get type0-dict "BaseFont")))
                    (plus-pos (position #\+ base-name)))
               (when plus-pos
                 (setf subset-tag (subseq base-name 0 plus-pos))))
             (let* ((tu-ref (pdf-dict-get type0-dict "ToUnicode"))
                    (tu-stm (when tu-ref (parsed-pdf-resolve pdf tu-ref))))
               (when (pdf-stream-p tu-stm)
                 (setf tounicode-bytes (decode-pdf-stream tu-stm))))
             (let* ((desc-arr (parsed-pdf-resolve pdf (pdf-dict-get type0-dict "DescendantFonts")))
                    (cid-ref (aref (pdf-array-elements desc-arr) 0)))
               (setf cidfont-dict (parsed-pdf-resolve pdf cid-ref))
               (setf widths-obj (parsed-pdf-resolve pdf (pdf-dict-get cidfont-dict "W")))
               (setf fd-dict (parsed-pdf-resolve pdf (pdf-dict-get cidfont-dict "FontDescriptor")))
               (let* ((ff-ref (or (pdf-dict-get fd-dict "FontFile3")
                                  (pdf-dict-get fd-dict "FontFile2")))
                      (ff-stm (when ff-ref (parsed-pdf-resolve pdf ff-ref))))
                 (when (pdf-stream-p ff-stm)
                   (setf font-bytes (decode-pdf-stream ff-stm))))
               (let* ((cs-ref (pdf-dict-get fd-dict "CIDSet"))
                      (cs-stm (when cs-ref (parsed-pdf-resolve pdf cs-ref))))
                 (when (pdf-stream-p cs-stm)
                   (setf cidset-bytes (decode-pdf-stream cs-stm)))))
             (list :subset-tag subset-tag
                   :font-bytes font-bytes
                   :tounicode-bytes tounicode-bytes
                   :cidset-bytes cidset-bytes
                   :widths-obj widths-obj
                   :fd-dict fd-dict
                   :type0-dict type0-dict
                   :cidfont-dict cidfont-dict)))
      (handler-case (uiop:delete-directory-tree (pathname (format nil "~A/" dir))
                                                :validate t
                                                :if-does-not-exist :ignore)
        (file-error () nil)))))

(define-test (pdffont-sfnt-suite sfnt-directory-round-trip)
  (let ((*num-trials* 100))
    (true
     (check-it
      (generator (sfnt-dir-spec-gen))
      (lambda (raw-specs)
        (let ((dedup nil))
          (dolist (pair raw-specs)
            (unless (assoc (first pair) dedup :test #'string=)
              (push (cons (first pair) (second pair)) dedup)))
          (let* ((bytes (sfnt-build-from-tables dedup :version +sfnt-truetype+))
                 (sfnt (sfnt-open bytes)))
            (sfnt-read-table-directory sfnt 0)
            (and (eq (sfnt-font-type sfnt) :truetype)
                 (= (length (sfnt-font-tables sfnt)) (length dedup))
                 (every (lambda (pair)
                          (let* ((tag (car pair))
                                 (orig (cdr pair))
                                 (tab (sfnt-find-table sfnt tag))
                                 (read-back (sfnt-table-bytes sfnt tag)))
                            (and tab
                                 (= (sfnt-table-checksum tab) (sfnt-calc-checksum orig))
                                 (= (sfnt-table-length tab) (length orig))
                                 (zerop (mod (sfnt-table-offset tab) 4))
                                 (octets-equal-p orig read-back))))
                        dedup)))))))))

(define-test (pdffont-sfnt-suite tt-tables-round-trip)
  (let* ((head (make-tt-head :version #x00010000 :font-revision #x00010000
                             :checksum-adjustment #x12345678 :magic-number #x5F0F3CF5
                             :flags 11 :units-per-em 2048
                             :x-min -430 :y-min -290 :x-max 1417 :y-max 1127
                             :mac-style 1 :lowest-rec-ppem 9
                             :font-direction-hint 2 :index-to-loc-format 1 :glyph-data-format 0))
         (hhea (make-tt-hhea :version #x00010000 :ascender 1127 :descender -290 :line-gap 0
                             :advance-width-max 1500 :min-left-side-bearing -120
                             :min-right-side-bearing -80 :x-max-extent 1400
                             :caret-slope-rise 1 :caret-slope-run 0
                             :metric-data-format 0 :number-of-hmetrics 42))
         (maxp (make-tt-maxp :version #x00010000 :num-glyphs 123 :max-points 50 :max-contours 6
                             :max-component-points 80 :max-component-contours 10 :max-zones 2
                             :max-twilight-points 4 :max-storage 8 :max-function-defs 2
                             :max-instruction-defs 0 :max-stack-elements 64
                             :max-size-of-instructions 128 :max-component-elements 3
                             :max-component-depth 2))
         (vhea (make-tt-vhea :version #x00011000 :vert-typo-ascender 500 :vert-typo-descender -500
                             :vert-typo-line-gap 0 :advance-height-max 1000
                             :min-top-side-bearing 10 :min-bottom-side-bearing 20
                             :y-max-extent 900 :caret-slope-rise 0 :caret-slope-run 1
                             :caret-offset 0 :num-of-long-ver-metrics 10))
         (bytes (sfnt-build-from-tables
                 (list (cons "head" (tt-pack-head head))
                       (cons "hhea" (tt-pack-hhea hhea))
                       (cons "maxp" (tt-pack-maxp maxp))
                       (cons "vhea" (tt-pack-vhea vhea)))
                 :fix-head-checksum t))
         (sfnt (sfnt-open bytes)))
    (sfnt-read-table-directory sfnt 0)
    (let ((h2 (tt-read-head sfnt))
          (hh2 (tt-read-hhea sfnt))
          (m2 (tt-read-maxp sfnt))
          (v2 (tt-read-vhea sfnt)))
      (is = 2048 (tt-head-units-per-em h2))
      (is = -430 (tt-head-x-min h2))
      (is = 1127 (tt-head-y-max h2))
      (is = 1 (tt-head-index-to-loc-format h2))
      (is = (sfnt-calc-head-checksum-adjustment bytes)
          (tt-head-checksum-adjustment h2))
      (is = 1127 (tt-hhea-ascender hh2))
      (is = -290 (tt-hhea-descender hh2))
      (is = 42 (tt-hhea-number-of-hmetrics hh2))
      (is = 123 (tt-maxp-num-glyphs m2))
      (is = 50 (tt-maxp-max-points m2))
      (is = 10 (tt-vhea-num-of-long-ver-metrics v2)))))

(define-test (pdffont-sfnt-suite truetype-subset-composite-round-trip)
  (let ((*num-trials* 60))
    (true
     (check-it
      (generator (synthetic-ttf-spec-gen))
      (lambda (spec)
        (destructuring-bind (base-specs comp-specs raw-used) spec
          (let* ((notdef (list 500 0 (build-simple-glyf-record 50 0 450 700)))
                 (simples (loop for (nil advw lsb llx lly urx ury) in base-specs
                                collect (list advw lsb (build-simple-glyf-record llx lly urx ury))))
                 (n-simple (length simples))
                 (comps (loop for (c1 c2 advw lsb) in comp-specs
                              for g1 = (1+ (mod c1 n-simple))
                              for g2 = (1+ (mod c2 n-simple))
                              collect (list advw lsb
                                            (build-composite-glyf-record
                                             (list (list g1 0 0) (list g2 100 50))))))
                 (all-glyphs (append (list notdef) simples comps))
                 (total (length all-glyphs))
                 (used-cids (sort (remove-duplicates
                                   (mapcar (lambda (x) (1+ (mod x (1- total)))) raw-used))
                                  #'<))
                 (ttf-bytes (build-synthetic-ttf all-glyphs :ps-name "PropComp")))
            (multiple-value-bind (sub-bytes cidset-bytes stem-v glyphs)
                (subset-truetype-cid ttf-bytes used-cids)
              (declare (ignore cidset-bytes))
              (let ((sfnt2 (sfnt-open sub-bytes)))
                (sfnt-read-table-directory sfnt2 0)
                (let* ((head2 (tt-read-head sfnt2))
                       (hhea2 (tt-read-hhea sfnt2))
                       (maxp2 (tt-read-maxp sfnt2))
                       (loca2 (tt-read-loca sfnt2 (tt-maxp-num-glyphs maxp2)
                                            (tt-head-index-to-loc-format head2)))
                       (hmtx2 (tt-read-long-metrics sfnt2 (tt-maxp-num-glyphs maxp2)
                                                    (tt-hhea-number-of-hmetrics hhea2)))
                       (glyf2 (sfnt-table-bytes sfnt2 "glyf")))
                  (and (= stem-v 86)
                       (= (tt-maxp-num-glyphs maxp2) (1+ (tt-glyphs-last-gid glyphs)))
                       (= (aref loca2 (tt-maxp-num-glyphs maxp2)) (length glyf2))
                       (every (lambda (cid)
                                (let ((orig (nth cid all-glyphs))
                                      (len (- (aref loca2 (1+ cid)) (aref loca2 cid))))
                                  (and (> len 0)
                                       (= (tt-long-metric-advance (aref hmtx2 cid))
                                          (first orig)))))
                              used-cids)
                       (loop for g from 0 below (tt-maxp-num-glyphs maxp2)
                             for off = (aref loca2 g)
                             for len = (- (aref loca2 (1+ g)) off)
                             always (or (zerop len)
                                        (and (>= len 10)
                                             (let ((nc (if (>= (logior (ash (aref glyf2 off) 8)
                                                                       (aref glyf2 (1+ off)))
                                                               #x8000)
                                                           -1 1)))
                                               (or (> nc 0)
                                                   (loop with p = (+ off 10)
                                                         for fl = (logior (ash (aref glyf2 p) 8)
                                                                          (aref glyf2 (1+ p)))
                                                         for cg = (logior (ash (aref glyf2 (+ p 2)) 8)
                                                                          (aref glyf2 (+ p 3)))
                                                         always (and (< cg (tt-maxp-num-glyphs maxp2))
                                                                     (> (- (aref loca2 (1+ cg))
                                                                           (aref loca2 cg))
                                                                        0))
                                                         do (incf p (+ 4 (if (logtest fl +arg-1-and-2-are-words+) 4 2)))
                                                         while (logtest fl +more-components+))))))))))))))))))

(define-test (pdffont-sfnt-suite cff-index-round-trip)
  (let ((*num-trials* 100))
    (true
     (check-it
      (generator (cff-index-entries-gen))
      (lambda (entries)
        (let* ((count (length entries))
               (idx (cff-new-index count)))
          (when (> count 0)
            (let* ((total (reduce #'+ entries :key #'length))
                   (data (make-octet-vector total))
                   (pos 0))
              (loop for e in entries
                    for i from 0
                    do (setf (aref (cff-index-offsets idx) i) (1+ pos))
                       (replace data e :start1 pos)
                       (incf pos (length e)))
              (setf (aref (cff-index-offsets idx) count) (1+ pos)
                    (cff-index-data idx) data)))
          (let* ((packed (cff-pack-index idx))
                 (rebuilt (cff-read-index packed 0)))
            (and (= (length packed) (cff-index-size idx))
                 (= (cff-index-count rebuilt) count)
                 (loop for e in entries
                       for i from 0
                       always (octets-equal-p e (cff-index-entry-bytes rebuilt i)))))))))))

(define-test (pdffont-sfnt-suite cff-dict-round-trip)
  (let ((*num-trials* 100))
    (true
     (check-it
      (generator (tuple (cff-int-gen) (cff-int-gen) (cff-real-gen) (cff-int-gen)))
      (lambda (vals)
        (destructuring-bind (cidcount defaultw bluescale charstr-off) vals
          (let ((d (cff-new-dict)))
            (cff-dict-add d "CIDCount" 1)
            (cff-dict-set d "CIDCount" 0 (float (max 1 (abs cidcount)) 1.0d0))
            (cff-dict-add d "defaultWidthX" 1)
            (cff-dict-set d "defaultWidthX" 0 (float defaultw 1.0d0))
            (cff-dict-add d "BlueScale" 1)
            (cff-dict-set d "BlueScale" 0 bluescale)
            (cff-dict-add d "CharStrings" 1)
            (cff-dict-set d "CharStrings" 0 (float (max 0 (abs charstr-off)) 1.0d0))
            (let* ((packed (cff-dict-pack d))
                   (unpacked (cff-dict-unpack packed 0 (length packed))))
              (and (= (round (cff-dict-get unpacked "CIDCount" 0)) (max 1 (abs cidcount)))
                   (= (round (cff-dict-get unpacked "defaultWidthX" 0)) defaultw)
                   (= (round (cff-dict-get unpacked "CharStrings" 0)) (max 0 (abs charstr-off)))
                   (let ((got (cff-dict-get unpacked "BlueScale" 0))
                         (nearint (float (floor (+ bluescale 0.5d0)) 1.0d0)))
                     (if (> (abs (- bluescale nearint)) 1.0d-5)
                         (< (abs (- got bluescale)) (* 1.0d-9 (max 1.0d0 (abs bluescale))))
                         (= got nearint))))))))))))

(define-test (pdffont-sfnt-suite cff-charset-and-fdselect-round-trip)
  (let ((*num-trials* 80))
    (true
     (check-it
      (generator (tuple (cff-charset-sids-gen) (cff-fdselect-fds-gen)))
      (lambda (pair)
        (destructuring-bind (sids fds) pair
          (let* ((cs0 (lisptex.pdffont-sfnt::make-cff-charsets
                       :format 0
                       :entries (make-array (length sids) :initial-contents sids)))
                 (packed-cs (cff-pack-charsets cs0))
                 (parsed-cs (cff-read-charsets packed-cs 0 (1+ (length sids))))
                 (fd0 (lisptex.pdffont-sfnt::make-cff-fdselect
                       :format 0
                       :entries (make-array (length fds) :initial-contents fds)))
                 (packed-fd (cff-pack-fdselect fd0 (length fds)))
                 (parsed-fd (cff-read-fdselect packed-fd 0 (length fds))))
            (and (= (length (cff-charsets-entries parsed-cs)) (length sids))
                 (loop for s in sids for i from 1
                       always (= (cff-charset-gid-to-sid parsed-cs i) s))
                 (loop for f in fds for i from 0
                       always (= (cff-fdselect-lookup parsed-fd i 6) f))))))))))

(define-test (pdffont-sfnt-suite tounicode-cmap-round-trip)
  (let ((*num-trials* 80))
    (true
     (check-it
      (generator (tounicode-cid-map-gen))
      (lambda (pairs)
        (let ((ht (make-hash-table :test #'eql)))
          (dolist (p pairs)
            (setf (gethash (first p) ht) (second p)))
          (let* ((entries (loop for cid being the hash-keys of ht using (hash-value cp)
                                collect (cons cid cp)))
                 (cmap-bytes (generate-cid-tounicode-cmap
                              entries
                              :font-name "TestFont"
                              :subset-tag "ABCDEF"))
                 (text (map 'string #'code-char cmap-bytes))
                 (decoded (make-hash-table :test #'eql)))
            (with-input-from-string (in text)
              (loop with mode = nil
                    for line = (read-line in nil nil)
                    while line
                    do (cond
                         ((search "beginbfrange" line) (setf mode :range))
                         ((search "endbfrange" line) (setf mode nil))
                         ((search "beginbfchar" line) (setf mode :char))
                         ((search "endbfchar" line) (setf mode nil))
                         ((eq mode :char)
                          (let* ((lt1 (position #\< line))
                                 (gt1 (position #\> line :start lt1))
                                 (lt2 (position #\< line :start gt1))
                                 (gt2 (position #\> line :start lt2))
                                 (cid (parse-integer line :start (1+ lt1) :end gt1 :radix 16))
                                 (hex (subseq line (1+ lt2) gt2)))
                            (setf (gethash cid decoded) hex)))
                         ((eq mode :range)
                          (let* ((lt1 (position #\< line))
                                 (gt1 (position #\> line :start lt1))
                                 (lt2 (position #\< line :start gt1))
                                 (gt2 (position #\> line :start lt2))
                                 (lt3 (position #\< line :start gt2))
                                 (gt3 (position #\> line :start lt3))
                                 (c1 (parse-integer line :start (1+ lt1) :end gt1 :radix 16))
                                 (c2 (parse-integer line :start (1+ lt2) :end gt2 :radix 16))
                                 (base (parse-integer line :start (1+ lt3) :end gt3 :radix 16)))
                            (loop for c from c1 to c2
                                  for offset from 0
                                  do (setf (gethash c decoded)
                                           (if (= (- gt3 lt3 1) 8)
                                               (format nil "~8,'0X" (+ base offset))
                                               (format nil "~4,'0X" (+ base offset))))))))))
            (and (= (hash-table-count decoded) (hash-table-count ht))
                 (loop for (cid . cp) in entries
                       always (string= (gethash cid decoded) (utf16be-hex cp)))))))))))

(define-test (pdffont-sfnt-suite luatex-oracle-cff-byte-for-byte)
  (let ((fonts (remove-if-not #'identity
                              (list (cons "lmroman10-regular.otf" "LMRoman10-Regular")
                                    (cons "lmroman10-italic.otf" "LMRoman10-Italic")
                                    (cons "lmroman10-bold.otf" "LMRoman10-Bold")
                                    (cons "lmsans10-regular.otf" "LMSans10-Regular")
                                    (cons "lmmono10-regular.otf" "LMMono10-Regular")
                                    (cons "latinmodern-math.otf" "LatinModernMath-Regular")
                                    (cons "Philokalia-Regular.otf" "Philokalia-Regular")))))
    (dolist (fpair fonts)
      (let ((path (kpsewhich (car fpair)))
            (ps-name (cdr fpair)))
        (when path
          (let* ((font-octets (read-file-octets path))
                 (sfnt (sfnt-open font-octets))
                 (_ (sfnt-read-table-directory sfnt 0))
                 (cff-bytes (sfnt-table-bytes sfnt "CFF "))
                 (cff (read-cff cff-bytes))
                 (nglyphs (cff-font-num-glyphs cff))
                 (max-gid (min (1- nglyphs) 600)))
            (declare (ignore _))
            (dotimes (trial 4)
              (let* ((count (+ 3 (mod (* trial 7) 12)))
                     (gids (sort (remove-duplicates
                                  (loop repeat count
                                        collect (1+ (random max-gid))))
                                 #'<))
                     (used-specs
                       (loop for g in gids
                             for ch from 65
                             for wd = (+ 250000 (* (mod (* g 37) 40) 10000))
                             for tu = (format nil "~4,'0X" ch)
                             collect (list ch g wd 450000 120000 tu)))
                     (oracle (run-luatex-font-oracle path "opentype" ps-name used-specs
                                                     :tounicode-p t :subset-p t))
                     (glyph-entries
                       (loop for (ch g wd nil nil tu) in used-specs
                             collect (make-cid-glyph-entry :cid g
                                                           :width wd
                                                           :tounicode tu
                                                           :char-code ch)))
                     (char-cap-h (find 72 used-specs :key #'first))
                     (char-h (find 104 used-specs :key #'first))
                     (char-y (find 121 used-specs :key #'first))
                     (char-dot (find 46 used-specs :key #'first))
                     (writer (make-pdf-writer :compress-level 0 :obj-compress-level 0))
                     (spec (make-cid-font-spec
                            :font-bytes font-octets
                            :format :opentype
                            :ps-name ps-name
                            :subset-p t
                            :font-size 655360
                            :units-per-em 1000
                            :tounicode-p t
                            :used-glyphs glyph-entries
                            :x-height 282000
                            :quad 655360
                            :char-h-height (if char-h (fourth char-h) 0)
                            :char-cap-h-height (if char-cap-h (fourth char-cap-h) 0)
                            :char-y-depth (if char-y (fifth char-y) 0)
                            :char-dot-width (if char-dot (third char-dot) 0)))
                     (embedded (embed-cid-sfnt-font writer spec))
                     (pdf-out (progn
                                (pdf-set-root writer (pdf-ref (embedded-cid-font-type0-objnum embedded) 0))
                                (parse-pdf (pdf-finish writer))))
                     (our-w (parsed-pdf-get-object pdf-out (embedded-cid-font-widths-objnum embedded)))
                     (our-fd (parsed-pdf-get-object pdf-out (embedded-cid-font-descriptor-objnum embedded)))
                     (oracle-fd (getf oracle :fd-dict)))
                (is string= (getf oracle :subset-tag) (embedded-cid-font-subset-tag embedded)
                    "Subset tag mismatch on ~A trial ~D" (car fpair) trial)
                (is octets-equal-p (getf oracle :font-bytes) (embedded-cid-font-font-bytes embedded)
                    "CFF stream byte mismatch on ~A trial ~D (first diff at ~A, oracle len ~D vs ours ~D)"
                    (car fpair) trial
                    (first-diff-index (getf oracle :font-bytes) (embedded-cid-font-font-bytes embedded))
                    (length (getf oracle :font-bytes))
                    (length (embedded-cid-font-font-bytes embedded)))
                (is octets-equal-p (getf oracle :tounicode-bytes) (embedded-cid-font-tounicode-bytes embedded)
                    "ToUnicode mismatch on ~A trial ~D" (car fpair) trial)
                (is octets-equal-p (getf oracle :cidset-bytes) (embedded-cid-font-cidset-bytes embedded)
                    "CIDSet mismatch on ~A trial ~D" (car fpair) trial)
                (true (pdf-equal (getf oracle :widths-obj) our-w)
                      "/W array mismatch on ~A trial ~D" (car fpair) trial)
                (dolist (k '("FontName" "Flags" "FontBBox" "Ascent" "CapHeight" "Descent" "ItalicAngle" "StemV" "XHeight"))
                  (true (pdf-equal (pdf-dict-get oracle-fd k) (pdf-dict-get our-fd k))
                        "FontDescriptor /~A mismatch on ~A trial ~D" k (car fpair) trial))
                (let ((reparsed (read-cff (embedded-cid-font-font-bytes embedded))))
                  (true (cff-is-cidfont-p reparsed))
                  (is = (1+ (length gids)) (cff-font-num-glyphs reparsed)))))))))))

(define-test (pdffont-sfnt-suite luatex-oracle-ttf-byte-for-byte)
  (let ((mpchess (kpsewhich "mpchessfont.ttf")))
    (when mpchess
      (let* ((font-octets (read-file-octets mpchess))
             (sfnt (sfnt-open font-octets))
             (_ (sfnt-read-table-directory sfnt 0))
             (nglyphs (tt-maxp-num-glyphs (tt-read-maxp sfnt))))
        (declare (ignore _))
        (dotimes (trial 3)
          (let* ((gids (sort (remove-duplicates
                              (loop repeat (+ 3 trial)
                                    collect (1+ (random (1- nglyphs)))))
                             #'<))
                 (used-specs
                   (loop for g in gids
                         for ch from 65
                         collect (list ch g 655360 655360 0 (format nil "~4,'0X" (+ #x2654 (- ch 65))))))
                 (oracle (run-luatex-font-oracle mpchess "truetype" "MPChessFont" used-specs
                                                 :tounicode-p t :subset-p t))
                 (glyph-entries
                   (loop for (ch g wd nil nil tu) in used-specs
                         collect (make-cid-glyph-entry :cid g :width wd :tounicode tu :char-code ch)))
                 (writer (make-pdf-writer :compress-level 0 :obj-compress-level 0))
                 (spec (make-cid-font-spec
                        :font-bytes font-octets
                        :format :truetype
                        :ps-name "MPChessFont"
                        :subset-p t
                        :font-size 655360
                        :units-per-em 1000
                        :tounicode-p t
                        :used-glyphs glyph-entries
                        :x-height 327680
                        :quad 655360))
                 (embedded (embed-cid-sfnt-font writer spec)))
            (is string= (getf oracle :subset-tag) (embedded-cid-font-subset-tag embedded))
            (is octets-equal-p (getf oracle :font-bytes) (embedded-cid-font-font-bytes embedded)
                "TTF stream byte mismatch on mpchessfont trial ~D (first diff at ~A, oracle ~D vs ours ~D)"
                trial
                (first-diff-index (getf oracle :font-bytes) (embedded-cid-font-font-bytes embedded))
                (length (getf oracle :font-bytes))
                (length (embedded-cid-font-font-bytes embedded)))
            (is octets-equal-p (getf oracle :tounicode-bytes) (embedded-cid-font-tounicode-bytes embedded))
            (is octets-equal-p (getf oracle :cidset-bytes) (embedded-cid-font-cidset-bytes embedded)))))))
  (let* ((synth-glyphs
           (list (list 500 0 (build-simple-glyf-record 20 0 480 700))
                 (list 600 10 (build-simple-glyf-record 10 0 580 700))
                 (list 550 20 (build-simple-glyf-record 20 0 520 500))
                 (list 400 0 (build-simple-glyf-record 50 550 350 750))
                 (list 600 10 (build-composite-glyf-record '((1 0 0) (3 100 0))))
                 (list 650 15 (build-composite-glyf-record '((4 0 0) (2 50 0))))))
         (ttf-bytes (build-synthetic-ttf synth-glyphs :ps-name "SynthComp" :weight-class 700))
         (tmp-ttf (scratch-path "lisptex-synth-comp-~D.ttf" (random 1000000000))))
    (unwind-protect
         (progn
           (with-open-file (out tmp-ttf :direction :output :element-type '(unsigned-byte 8)
                                        :if-exists :supersede)
             (write-sequence ttf-bytes out))
           (let* ((used-specs (list (list 65 5 425984 458752 0 "00C0")
                                    (list 66 2 360448 327680 0 "0062")))
                  (oracle (run-luatex-font-oracle tmp-ttf "truetype" "SynthComp" used-specs
                                                  :tounicode-p t :subset-p t))
                  (glyph-entries (list (make-cid-glyph-entry :cid 5 :width 425984 :tounicode "00C0" :char-code 65)
                                       (make-cid-glyph-entry :cid 2 :width 360448 :tounicode "0062" :char-code 66)))
                  (writer (make-pdf-writer :compress-level 0 :obj-compress-level 0))
                  (spec (make-cid-font-spec :font-bytes ttf-bytes
                                            :format :truetype
                                            :ps-name "SynthComp"
                                            :subset-p t
                                            :font-size 655360
                                            :units-per-em 1000
                                            :tounicode-p t
                                            :used-glyphs glyph-entries
                                            :x-height 282000
                                            :quad 655360))
                  (embedded (embed-cid-sfnt-font writer spec)))
             (is string= (getf oracle :subset-tag) (embedded-cid-font-subset-tag embedded))
             (is octets-equal-p (getf oracle :font-bytes) (embedded-cid-font-font-bytes embedded)
                 "Composite TTF byte mismatch (first diff at ~A, oracle ~D vs ours ~D)"
                 (first-diff-index (getf oracle :font-bytes) (embedded-cid-font-font-bytes embedded))
                 (length (getf oracle :font-bytes))
                 (length (embedded-cid-font-font-bytes embedded)))
             (is octets-equal-p (getf oracle :tounicode-bytes) (embedded-cid-font-tounicode-bytes embedded))
             (is octets-equal-p (getf oracle :cidset-bytes) (embedded-cid-font-cidset-bytes embedded))
             (let ((fd-oracle (getf oracle :fd-dict)))
               (is = 150 (pdf-int-value (pdf-dict-get fd-oracle "StemV"))))))
      (uiop:delete-file-if-exists tmp-ttf))))

(define-test (pdffont-sfnt-suite embedded-pdf-qpdf-valid)
  (let ((path (kpsewhich "lmroman10-regular.otf")))
    (when path
      (let* ((font-octets (read-file-octets path))
             (writer (make-pdf-writer :compress-level 6 :obj-compress-level 0
                                      :id-seed "lisptex-sfnt-qpdf"))
             (glyphs (list (make-cid-glyph-entry :cid 34 :width 491520 :tounicode "0041" :char-code 65)
                           (make-cid-glyph-entry :cid 35 :width 464000 :tounicode "0042" :char-code 66)
                           (make-cid-glyph-entry :cid 36 :width 473000 :tounicode "0043" :char-code 67)))
             (spec (make-cid-font-spec :font-bytes font-octets
                                       :format :opentype
                                       :ps-name "LMRoman10-Regular"
                                       :subset-p t
                                       :font-size 655360
                                       :units-per-em 1000
                                       :tounicode-p t
                                       :used-glyphs glyphs))
             (embedded (embed-cid-sfnt-font writer spec))
             (content-ref (pdf-write-stream-object
                           writer
                           (pdf-stream (make-pdf-dict nil)
                                       (map '(simple-array (unsigned-byte 8) (*)) #'char-code
                                            "BT /F1 10 Tf 72 720 Td <002200230024> Tj ET"))))
             (pages-num (pdf-new-objnum writer))
             (page-ref (pdf-write-indirect-object
                        writer
                        (make-pdf-dict
                         (list (cons "Type" (pdf-name "Page"))
                               (cons "Parent" (pdf-ref pages-num 0))
                               (cons "MediaBox" (pdf-array (pdf-int 0) (pdf-int 0) (pdf-int 612) (pdf-int 792)))
                               (cons "Resources"
                                     (make-pdf-dict
                                      (list (cons "Font"
                                                  (make-pdf-dict
                                                   (list (cons "F1" (pdf-ref (embedded-cid-font-type0-objnum embedded) 0))))))))
                               (cons "Contents" content-ref)))))
             (catalog-ref (progn
                            (pdf-write-indirect-object
                             writer
                             (make-pdf-dict
                              (list (cons "Type" (pdf-name "Pages"))
                                    (cons "Kids" (pdf-array page-ref))
                                    (cons "Count" (pdf-int 1))))
                             :objnum pages-num)
                            (pdf-write-indirect-object
                             writer
                             (make-pdf-dict
                              (list (cons "Type" (pdf-name "Catalog"))
                                    (cons "Pages" (pdf-ref pages-num 0))))))))
        (pdf-set-root writer catalog-ref)
        (let ((pdf-bytes (pdf-finish writer)))
          (multiple-value-bind (ok code stdout stderr)
              (run-qpdf-check pdf-bytes)
            (true ok "qpdf --check failed (~D): ~A ~A" code stdout stderr)))))))

(define-test (pdffont-sfnt-suite luatex-oracle-bfrange-and-full-embed)
  (let ((path (kpsewhich "lmroman10-regular.otf")))
    (when path
      (let* ((font-octets (read-file-octets path))
             ;; Consecutive CIDs across a 256-entry boundary + astral codepoint with tounicode=0
             (used-specs (list (list #x0041 254 491520 450000 0 nil)
                               (list #x0042 255 464000 450000 0 nil)
                               (list #x0043 256 473000 450000 0 nil)
                               (list #x0044 257 480000 450000 0 nil)
                               (list #x0045 258 450000 450000 0 nil)
                               (list #x1D400 300 500000 450000 0 nil)))
             (oracle (run-luatex-font-oracle path "opentype" "LMRoman10-Regular" used-specs
                                             :tounicode-p nil :subset-p t))
             (glyph-entries (loop for (ch g wd nil nil nil) in used-specs
                                  collect (make-cid-glyph-entry :cid g :width wd :char-code ch)))
             (writer (make-pdf-writer :compress-level 0 :obj-compress-level 0))
             (spec (make-cid-font-spec :font-bytes font-octets
                                       :format :opentype
                                       :ps-name "LMRoman10-Regular"
                                       :subset-p t
                                       :font-size 655360
                                       :units-per-em 1000
                                       :tounicode-p nil
                                       :used-glyphs glyph-entries
                                       :x-height 282000
                                       :quad 655360))
             (embedded (embed-cid-sfnt-font writer spec)))
        (is octets-equal-p (getf oracle :tounicode-bytes) (embedded-cid-font-tounicode-bytes embedded)
            "ToUnicode bfrange + astral mismatch")
        (is octets-equal-p (getf oracle :font-bytes) (embedded-cid-font-font-bytes embedded)))
      ;; Full (non-subsetted) OpenType embedding oracle
      (let* ((font-octets (read-file-octets path))
             (used-specs (list (list 65 34 491520 450000 0 "0041")
                               (list 66 35 464000 450000 0 "0042")))
             (oracle (run-luatex-font-oracle path "opentype" "LMRoman10-Regular" used-specs
                                             :tounicode-p t :subset-p nil))
             (glyph-entries (loop for (ch g wd nil nil tu) in used-specs
                                  collect (make-cid-glyph-entry :cid g :width wd :tounicode tu :char-code ch)))
             (writer (make-pdf-writer :compress-level 0 :obj-compress-level 0))
             (spec (make-cid-font-spec :font-bytes font-octets
                                       :format :opentype
                                       :ps-name "LMRoman10-Regular"
                                       :subset-p nil
                                       :font-size 655360
                                       :units-per-em 1000
                                       :tounicode-p t
                                       :used-glyphs glyph-entries))
             (embedded (embed-cid-sfnt-font writer spec)))
        (is octets-equal-p (getf oracle :font-bytes) (embedded-cid-font-font-bytes embedded))
        (is octets-equal-p (getf oracle :tounicode-bytes) (embedded-cid-font-tounicode-bytes embedded))))))

(define-test (pdffont-sfnt-suite cs-type2-subr-inlining)
  ;; Build a local subr (index 0 -> biased -107): 10 add rlineto return
  ;; Build a global subr (index 0 -> biased -107): 20 vmoveto return
  (let ((lsubr-data (list->octets '(149 12 10 5 11)))
        (lsubr (cff-new-index 1))
        (gsubr-data (list->octets '(159 4 11)))
        (gsubr (cff-new-index 1)))
    (setf (aref (cff-index-offsets lsubr) 1) (1+ (length lsubr-data))
          (cff-index-data lsubr) lsubr-data
          (aref (cff-index-offsets gsubr) 1) (1+ (length gsubr-data))
          (cff-index-data gsubr) gsubr-data)
    ;; Charstring: width=50, callgsubr(-107 -> 20 vmoveto), 100, 30, callsubr(-107 -> 10 add -> 40 rlineto), endchar
    ;; Encodings: 50 -> 189, -107 -> 32, callgsubr -> 29, 100 -> 239, 30 -> 169, -107 -> 32, callsubr -> 10, endchar -> 14
    (let ((src (list->octets '(189 32 29 239 169 32 10 14))))
      (multiple-value-bind (expanded width)
          (cs-copy-charstring src gsubr lsubr :default-width 500.0d0 :nominal-width 400.0d0)
        ;; Expected expanded: 50 20 vmoveto 100 40 rlineto endchar
        ;; 50->189, 20->159, vmoveto->4, 100->239, 40->179, rlineto->5, endchar->14
        (is octets-equal-p (list->octets '(189 159 4 239 179 5 14)) expanded)
        (is = 450.0d0 width)))))

(define-test (pdffont-sfnt-suite cff-cid-multi-fd-subset-round-trip)
  ;; Build a 2-FD CID-keyed CFF from lmroman10-regular.otf by first converting via subset-cff
  ;; (producing a valid CID-keyed CFF), then verifying subset-cid-cff round-trips it cleanly.
  (let ((path (kpsewhich "lmroman10-regular.otf")))
    (when path
      (let* ((font-octets (read-file-octets path))
             (sfnt (sfnt-open font-octets))
             (_ (sfnt-read-table-directory sfnt 0))
             (orig-cff (read-cff (sfnt-table-bytes sfnt "CFF ")))
             (cid-cff-bytes (subset-cff orig-cff '(1 2 3 4 5 6) "LMRoman10-Regular" "AAAAAA"))
             (cid-cff (read-cff cid-cff-bytes)))
        (declare (ignore _))
        (true (cff-is-cidfont-p cid-cff))
        (is = 7 (cff-font-num-glyphs cid-cff))
        (multiple-value-bind (sub2 cidset2)
            (subset-cid-cff cid-cff '(1 3 5) "LMRoman10-Regular" "BBBBBB")
          (let ((reparsed (read-cff sub2)))
            (true (cff-is-cidfont-p reparsed))
            (is = 4 (cff-font-num-glyphs reparsed))
            (is string= "BBBBBB+LMRoman10-Regular" (cff-font-fontname reparsed))
            ;; CIDSet for write_cid_cff sets bit 0 (.notdef), 1, 3, 5 -> #b11010100 = #xD4
            (is = 1 (length cidset2))
            (is = #xD4 (aref cidset2 0))))))))

(define-test (pdffont-sfnt-suite truetype-simple-subset-round-trip)
  (let* ((synth-glyphs
           (list (list 500 0 (build-simple-glyf-record 20 0 480 700))
                 (list 600 10 (build-simple-glyf-record 10 0 580 700))
                 (list 550 20 (build-simple-glyf-record 20 0 520 500))
                 (list 400 0 (build-simple-glyf-record 50 550 350 750))
                 (list 600 10 (build-composite-glyf-record '((1 0 0) (3 100 0))))))
         (ttf-bytes (build-synthetic-ttf synth-glyphs :ps-name "SimpleSub")))
    (multiple-value-bind (sub-bytes old-to-new)
        (subset-truetype-simple ttf-bytes '(4))
      (let ((sfnt (sfnt-open sub-bytes)))
        (sfnt-read-table-directory sfnt 0)
        (let ((head (tt-read-head sfnt))
              (maxp (tt-read-maxp sfnt)))
          ;; .notdef (0), composite (4), and its components (1, 3) => 4 glyphs compacted
          (is = 4 (tt-maxp-num-glyphs maxp))
          (is = 1 (gethash 4 old-to-new))
          (true (gethash 1 old-to-new))
          (true (gethash 3 old-to-new))
          (is = (sfnt-calc-head-checksum-adjustment sub-bytes)
              (tt-head-checksum-adjustment head)))))))

(define-test (pdffont-sfnt-suite tounicode-helpers-and-chunking)
  (is string= "0041" (utf16be-hex #x41))
  (is string= "D835DC00" (utf16be-hex #x1D400))
  (is = #x0041 (parse-glyph-unicode "uni0041"))
  (is string= "00660069" (parse-glyph-unicode "uni00660069"))
  (is = #x1F600 (parse-glyph-unicode "u1F600"))
  (is = #x0041 (parse-glyph-unicode "uni0041.sc"))
  (is string= "00660069" (parse-glyph-unicode "uni0066_uni0069.liga"))
  ;; Verify >100 bfchar chunking into 100 + 25
  (let* ((entries (loop for i from 1 to 125 collect (cons (* i 2) (format nil "~4,'0X" (+ #x40 i)))))
         (bytes (generate-cid-tounicode-cmap entries :font-name "ChunkTest" :subset-tag "ZZZZZZ"))
         (text (map 'string #'code-char bytes)))
    (true (search "100 beginbfchar" text))
    (true (search "25 beginbfchar" text)))
  ;; Verify simple 8-bit ToUnicode CMap
  (let* ((bytes (generate-simple-tounicode-cmap '((65 . #x41) (66 . #x42) (67 . #x43) (200 . "00660069"))
                                                :name "ec.enc"))
         (text (map 'string #'code-char bytes)))
    (true (search "<00> <FF>" text))
    (true (search "<41> <43> <0041>" text))
    (true (search "<C8> <00660069>" text))
    (true (search "/CMapName /TeX-ec-0 def" text))))

(define-test (pdffont-sfnt-suite glyph-stream-provider-and-cff2-fallbacks)
  (let* ((synth-glyphs
           (list (list 500 0 (build-simple-glyf-record 20 0 480 700))
                 (list 600 10 (build-simple-glyf-record 10 0 580 700))
                 (list 400 5 (build-simple-glyf-record 50 550 350 750))
                 (list 650 15 (build-composite-glyf-record '((1 0 0) (2 100 0))))))
         (ttf-bytes (build-synthetic-ttf synth-glyphs :ps-name "VarSynth"))
         (alt-glyf (build-simple-glyf-record 0 0 700 800))
         (calls '()))
    (multiple-value-bind (sub2)
        (subset-truetype-cid ttf-bytes '(1)
                             :tex-font 7 :stream-provider 2
                             :glyph-stream-provider
                             (lambda (tf gid mode &optional ogid)
                               (push (list tf gid mode ogid) calls)
                               alt-glyf))
      (is equal '((7 0 2 nil) (7 1 2 nil)) (nreverse calls))
      (let ((sfnt (sfnt-open sub2)))
        (sfnt-read-table-directory sfnt 0)
        (let* ((head (tt-read-head sfnt))
               (maxp (tt-read-maxp sfnt))
               (loca (tt-read-loca sfnt (tt-maxp-num-glyphs maxp) (tt-head-index-to-loc-format head)))
               (glyf (sfnt-table-bytes sfnt "glyf")))
          (is = 2 (tt-maxp-num-glyphs maxp))
          (is octets-equal-p alt-glyf (subseq glyf (aref loca 1) (+ (aref loca 1) (length alt-glyf)))))))
    (setf calls '())
    (multiple-value-bind (sub3)
        (subset-truetype-cid ttf-bytes '(3)
                             :tex-font 9 :stream-provider 3
                             :glyph-stream-provider
                             (lambda (tf gid mode &optional ogid)
                               (push (list tf gid mode ogid) calls)
                               (if (= mode 3)
                                   (values (+ 700 ogid) (+ 20 ogid) 1000 100)
                                   alt-glyf)))
      (let* ((ordered (nreverse calls))
             (m3 (remove-if-not (lambda (c) (= (third c) 3)) ordered))
             (m2 (remove-if-not (lambda (c) (= (third c) 2)) ordered)))
        (is = 4 (length m3))
        (is = 0 (second (first m3)))
        (is = 4 (length m2))
        (is = 0 (second (first m2))))
      (let ((sfnt (sfnt-open sub3)))
        (sfnt-read-table-directory sfnt 0)
        (let* ((hhea (tt-read-hhea sfnt))
               (maxp (tt-read-maxp sfnt))
               (hmtx (tt-read-long-metrics sfnt (tt-maxp-num-glyphs maxp)
                                           (tt-hhea-number-of-hmetrics hhea) "hmtx")))
          (is = 703 (tt-long-metric-advance (aref hmtx 3)))
          (is = 23 (tt-long-metric-side-bearing (aref hmtx 3)))))))
  (let ((warnings '()))
    (multiple-value-bind (out)
        (cs-copy-charstring (list->octets '(140 15)) nil nil :cff2-p t
                            :warn (lambda (k m) (push (cons k m) warnings)))
      (is octets-equal-p (list->octets '(14)) out)
      (is equal '(("cff2" . "unsupported setvindex operator")) warnings))
    (setf warnings '())
    (multiple-value-bind (out)
        (cs-copy-charstring (list->octets '(140 141 140 16)) nil nil :cff2-p t
                            :warn (lambda (k m) (push (cons k m) warnings)))
      (is octets-equal-p (list->octets '(14)) out)
      (is equal '(("cff2" . "unsupported blend operator")) warnings))
    (multiple-value-bind (out)
        (cs-copy-charstring (make-array 60 :element-type '(unsigned-byte 8) :initial-element 140)
                            nil nil :cff2-p t)
      (is octets-equal-p (list->octets '(14)) out))))
