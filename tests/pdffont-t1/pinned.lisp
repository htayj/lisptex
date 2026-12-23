(in-package :lisptex.pdffont-t1.tests)

(defun encoding-of (control &rest arguments)
  (parse-encoding (latin1 (apply #'format nil control arguments)) "x.enc"))

(p:define-test encoding-files
  (let ((names (encoding-glyph-names
                (encoding-of "% comment~%/X[ /A/B /.notdef % rest~%~%  /C~a/D~%] def~%" #\Tab))))
    (p:is = 256 (length names))
    (p:is equalp #("A" "B" ".notdef" "C" "D" ".notdef") (subseq names 0 6)))
  (p:fail (encoding-of "/X /A /B ] def") pdffont-error)
  (p:fail (encoding-of "/X [ /A /B") pdffont-error)
  (p:fail (encoding-of "/X [ /A foo ] def") pdffont-error)
  (p:fail (encoding-of "/X [~%~{/~a~%~}] def" (loop for i to 256 collect i)) pdffont-error))

(p:define-test encoding-differences
  (let ((encoding (encoding-of "/X [ /A /B /C /D /E ] def")))
    (mark-encoding-codes encoding '(4 1 0 1))
    (p:is string= "[ 0 /A /B 4 /E ]"
          (pdf:write-pdf-object-to-string
           (pdf:pdf-dict-get (encoding-dict encoding) "Differences")))))

(p:define-test malformed-fonts-are-errors
  (let ((good (render-type1 (decode-spec '(2 (((0 1 1))) ((1 ((1 0 0)))) (0))))))
    (flet ((embed (octets)
             (quietly (lambda () (embed-type1 (subset-descriptor '("A")) octets)))))
      (p:true (embed good))
      (p:fail (embed (subseq good 0 100)) pdffont-error)
      (p:fail (embed (subseq good 0 (- (length good) 700))) pdffont-error)
      (p:fail (embed (make-array 0 :element-type '(unsigned-byte 8))) pdffont-error))))

(p:define-test standard-font-descriptor
  (multiple-value-bind (dict warnings)
      (collecting-warnings
        (descriptor-dict (make-descriptor (parse-map-line "ptmr Times-Italic"))))
    (p:is = 98 (pdf:pdf-int-value (pdf:pdf-dict-get dict "Flags")))
    (p:is equal '("(map file): No flags specified for non-embedded font 'Times-Italic' (ptmr), I'm using 98, fix your map entry")
          warnings)))
