(in-package :lisptex.pdfe.tests)

(defparameter *trials* (parse-integer (or (uiop:getenvp "LISPTEX_PDFE_TRIALS") "150")))

;;; A case is (octets edits steps).

(defun case-source (case)
  (destructuring-bind (octets edits steps) case
    (let ((path (scratch-file "case.pdf")))
      (with-open-file (out path :direction :output :if-exists :supersede
                                :element-type '(unsigned-byte 8))
        (write-sequence (damaged octets edits) out))
      (format nil "local f = ~a('~a')~%if not f then return end~%~{~a~%~}"
              (if (evenp (length steps)) "open" "new") path steps))))

(defun simpler-cases (case)
  (destructuring-bind (octets edits steps) case
    (append (loop for fewer in (shorter-lists edits) collect (list octets fewer steps))
            (loop for fewer in (shorter-lists steps) collect (list octets edits fewer)))))

(defun shrink (case)
  (let ((budget 150))
    (loop
      (let ((simpler (loop for candidate in (simpler-cases case)
                           while (plusp (decf budget))
                           when (difference (case-source candidate)) return candidate)))
        (if simpler (setf case simpler) (return case))))))

(defun report (case)
  (let ((path (uiop:native-namestring
               (merge-pathnames (format nil "pdfe-~36r.pdf" (random (expt 36 6)))
                                (uiop:temporary-directory)))))
    (st::write-octets (damaged (first case) (second case)) path)
    (format t "~&File ~a, edits ~s~%~{~a~%~}~s~%" path (second case) (third case)
            (difference (case-source case)))))

(defun check-cases (make)
  "Whether both sides agree on *TRIALS* cases that MAKE returns."
  (let* ((seed (parse-integer (or (uiop:getenvp "LISPTEX_PDFE_SEED")
                                  (princ-to-string (random 1000000 (make-random-state t))))))
         (*random-state* (sb-ext:seed-random-state seed)))
    (with-bench
      (let ((make (funcall make)))
        (prog1 (loop repeat *trials*
                     for case = (funcall make)
                     always (or (null (difference (case-source case)))
                                (progn (format t "~&seed ~d~%" seed) (report (shrink case)) nil)))
          (format t "~&~d programs, luatex died in ~d~%" (bench-total *bench*)
                  (bench-dead *bench*)))))))

(defun random-file (corpus)
  (if (chance 0.5)
      (nth (random (length corpus)) corpus)
      (pick (random-raw-pdf) (random-raw-pdf) (generated-pdf))))

(p:define-test sound-files-agree
  :parent lisptex-pdfe-suite
  (p:true (check-cases (lambda ()
                         (let ((corpus (make-corpus)))
                           (lambda () (list (random-file corpus) '() (random-program))))))))

(p:define-test damaged-files-agree
  :parent lisptex-pdfe-suite
  (p:true (check-cases (lambda ()
                         (let ((corpus (list (generated-pdf) (generated-pdf))))
                           (lambda ()
                             (list (random-file corpus)
                                   (loop repeat (between 1 4) collect (random-edit))
                                   (random-program))))))))

(p:define-test every-form-of-object-agrees
  :parent lisptex-pdfe-suite
  (with-bench
    (dolist (text *syntax*)
      (p:true (agrees (case-source (list (syntax-pdf (list text)) '() '("facts()" "walk()"))))))
    (p:true (agrees (case-source (list (syntax-pdf *syntax*) '() '("facts()" "walk()")))))))

(p:define-test scanning-agrees
  :parent lisptex-pdfe-suite
  (p:true
   (check-cases
    (lambda ()
      (lambda ()
        (let ((contents (loop repeat 3 collect (random-content))))
          (list (raw-pdf (append *pages* (mapcar #'stream-object contents))
                         :trailer "/Streams [ 4 0 R 5 0 R 6 0 R ]")
                '()
                (append (mapcar #'scan-step contents)
                        (list "walk()")
                        (loop repeat 2
                              collect (format nil "scanstreams({~{'~a'~^,~}}~{,~d~})"
                                              (random-methods)
                                              (loop repeat (between 1 3)
                                                    collect (between 1 3))))))))))))

(p:define-test libraries-have-the-same-functions
  :parent lisptex-pdfe-suite
  (with-bench
    (p:true (agrees "names(pdfe) names(pdfscanner)
local s pdfscanner.scan('q', { q = function(x) s = x end }, {})
names(getmetatable(s).__index)"))))

(p:define-test closing-and-errors-agree
  :parent lisptex-pdfe-suite
  (with-bench
    (let ((file (syntax-pdf '("1"))))
      (dolist (steps '(("call('close',doc())" "call('close',doc())" "call('type',doc())"
                        "write(tostring(doc()))")
                       ("call('open','missing.pdf')" "call('open',{})" "call('open')")
                       ("call('new','%PDF',4)" "call('new',{},1)" "call('new','abc')"
                        "call('new','abc','x')")
                       ("results('scan',pdfscanner.scan,1,{},{})" "results('scan',pdfscanner.scan)"
                        "results('scan',pdfscanner.scan,'q',1,{})"
                        "results('scan',pdfscanner.scan,'q',{},1)"
                        "results('scan',pdfscanner.scan,doc(),{},{})")))
        (p:true (agrees (case-source (list file '() steps))))))))
