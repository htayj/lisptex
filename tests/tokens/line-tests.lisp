(in-package #:lisptex.tokens.tests)

(defun read-all-lines (source)
  (loop collect (multiple-value-bind (octets length) (source-read-line source)
                  (if octets
                      (coerce (trim-spaces (subseq octets 0 length)) 'list)
                      (loop-finish)))))

(defun bytes-generator ()
  (generator (list (integer 0 (1- (length *byte-pool*))) :max-length 60)))

(defun pool-bytes (indices)
  (to-octets (mapcar (lambda (i) (aref *byte-pool* i)) indices)))

(define-test line-reading-examples
  :parent tokens
  (flet ((lines (string)
           (mapcar (lambda (line) (map 'string #'code-char line))
                   (read-all-lines (make-string-source string)))))
    (is equal '() (lines ""))
    (is equal '("a") (lines "a"))
    (is equal '("a") (lines (format nil "a~%")))
    (is equal '("a" "") (lines (format nil "a~%~%")))
    (is equal '("a" "b" "" "c") (lines (format nil "a~C~Cb~C~C~Cc" #\Return #\Newline
                                               #\Return #\Return #\Newline)))
    (is equal '("a" "" "b") (lines (format nil "a~C~Cb" #\Newline #\Return)))
    (is equal (list "a" (format nil "b~C" #\Tab)) (lines (format nil "a   ~%b~C  " #\Tab)))))

(define-test file-source
  :parent tokens
  (uiop:with-temporary-file (:pathname path :stream stream :element-type '(unsigned-byte 8))
    (write-sequence (string-to-octets (format nil "ab~%c")) stream)
    (finish-output stream)
    (let ((source (make-file-source path)))
      (is equal '((97 98) (99)) (read-all-lines source))
      (source-close source)
      (source-close source))))

(define-test lines-match-model-under-any-chunking
  :parent tokens
  (true (holds (generator (tuple (bytes-generator) (list (integer 1 7) :max-length 5)))
               (lambda (x)
                 (destructuring-bind (indices sizes) x
                   (let ((octets (pool-bytes indices)))
                     (equal (model-split-lines octets)
                            (read-all-lines
                             (make-chunked-source (split-octets octets sizes))))))))))
