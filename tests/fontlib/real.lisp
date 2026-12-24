(in-package :lisptex.fontlib.tests)

;;; font.read_tfm and font.read_vf for fonts of TeX Live and for damaged VF files

(defparameter *real-fonts* (parse-integer (or (uiop:getenvp "FONTLIB_REAL") "40"))
  "How many files of each kind to compare.")

(defun installed-fonts (directory types)
  "The names of the files of TYPES below fonts/DIRECTORY of the TeX tree."
  (let* ((path (kpsewhich "cmr10.tfm"))
         (root (subseq path 0 (search "/tfm/" path)))
         (names (make-hash-table :test 'equal)))
    (dolist (line (uiop:run-program (list "find" "-L" (format nil "~a/~a/" root directory) "-type" "f")
                                    :output :lines :ignore-error-status t))
      (let ((dot (position #\. line :from-end t)) (slash (position #\/ line :from-end t)))
        (when (and dot (> dot slash) (member (subseq line (1+ dot)) types :test #'string=))
          (setf (gethash (subseq line (1+ slash) dot) names) t))))
    (sort (loop for name being the hash-keys of names collect name) #'string<)))

(defun check-files (function names)
  (loop for name in names
        for source = (format nil "call('~a', font.~a, '~a', ~d)" name function name
                             (pick 655360 (between 1 2000000) (between 1 100000000) -1000
                                   (- (between 1 3000))))
        always (or (agrees-p source) (progn (report-divergence source) nil))))

(defun some-of (count list)
  (loop repeat (min count (length list)) collect (one-of list)))

(define-test metric-files-agree
  :parent lisptex-fontlib-suite
  (with-bench
    (let ((names (installed-fonts "tfm" '("tfm"))))
      (true (> (length names) 100))
      (true (check-files "read_tfm" (append '("cmr10" "cmex10" "ptmr8t" "no-such-font")
                                            (some-of *real-fonts* names)))))))

(define-test omega-files-agree
  :parent lisptex-fontlib-suite
  (let ((names (installed-fonts "ofm" '("ofm"))))
    (if names
        (with-bench (true (check-files "read_tfm" (some-of (ceiling *real-fonts* 8) names))))
        (skip "no OFM files installed" (true names)))))

(define-test virtual-files-agree
  :parent lisptex-fontlib-suite
  (with-bench
    (true (check-files "read_vf" (append '("ptmr8t" "cmr10")
                                         (some-of *real-fonts* (installed-fonts "vf" '("vf"))))))))

(defun damaged (octets)
  (let ((copy (copy-seq octets)))
    (loop repeat (between 1 3)
          do (setf (aref copy (if (chance 0.3) (random (min 40 (length copy))) (random (length copy))))
                   (random 256)))
    (if (chance 0.3) (subseq copy 0 (random (length copy))) copy)))

(define-test damaged-virtual-files-agree
  :parent lisptex-fontlib-suite
  (with-bench
    (let ((octets (font-file :virtual "ptmr8t")))
      (true (loop for i from 1 to (* 3 *real-fonts*)
                  for name = (format nil "damaged~d" i)
                  do (with-open-file (out (local-file (format nil "~a.vf" name))
                                          :direction :output :element-type '(unsigned-byte 8))
                       (write-sequence (damaged octets) out))
                  always (check-files "read_vf" (list name)))))))
