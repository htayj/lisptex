(in-package #:lisptex.print.tests)

(defparameter *text-pool*
  (vector 97 32 48 90 10 9 13 1 27 31 127 #xE9 #x7FF #x800 #x20AC #x6F22 #xFFFD #x10000 #x1F600))

(defun pool-text (indices)
  (map 'list (lambda (index) (aref *text-pool* index)) indices))

(defun codes-octets (codes)
  (lisptex.tokens:codes-to-octets codes))

(defun text-generator ()
  (generator (list (integer 0 18) :max-length 200)))

(defun model-lines (codes column width new-line-char)
  "Line breaking stated over characters: a multibyte character of n bytes needs column + n < WIDTH,
an escaped control character column + 2 < WIDTH, and a line ends when WIDTH columns are used."
  (let ((out '()))
    (flet ((put (&rest bytes) (dolist (byte bytes) (push byte out)))
           (break-line () (push 10 out) (setf column 0)))
      (dolist (code codes)
        (let* ((bytes (coerce (codes-octets (list code)) 'list))
               (size (length bytes)))
          (cond ((eql code new-line-char) (break-line))
                (t
                 (cond ((> size 1)
                        (when (>= (+ column size) width) (break-line))
                        (apply #'put bytes)
                        (incf column size))
                       ((or (>= code 32) (member code '(9 10 13)))
                        (put code)
                        (incf column))
                       (t
                        (when (>= (+ column 2) width) (break-line))
                        (put 94 94 (+ code 64))
                        (incf column 3)))
                 (when (= column width) (break-line)))))))
    (values (coerce (reverse out) 'octets) column)))

(defun terminal-output (print codes &key (column 0) (width 79) (new-line-char -1)
                                      (selector +term-only+))
  (let ((p (printer-for (make-instance 'test-host :new-line-char new-line-char)
                        :term-offset column :file-offset column :max-print-line width
                        :selector selector)))
    (funcall print p codes)
    (values (sink-octets (if (= selector +log-only+) (log-sink p) (terminal-sink p)))
            (if (= selector +log-only+) (printer-file-offset p) (printer-term-offset p)))))

(defun print-codes (p codes)
  (dolist (code codes) (print-code p code)))
(defun print-string (p codes) (print-octets p (codes-octets codes)))
(defun tprint-string (p codes) (tprint p (codes-octets codes)))

(defun same-output-p (print selector &optional (model #'model-lines))
  (lambda (input)
    (destructuring-bind (indices column width newline) input
      (let ((codes (pool-text indices))
            (column (mod column width))
            (new-line-char (if (> newline 18) -1 (aref *text-pool* newline))))
        (multiple-value-bind (octets offset)
            (terminal-output print codes :column column :width width :selector selector
                                         :new-line-char new-line-char)
          (multiple-value-bind (expected expected-offset)
              (funcall model codes column width new-line-char)
            (and (equalp octets expected) (= offset expected-offset))))))))

(defun line-case-generator ()
  (generator (tuple (text-generator) (integer 0 200) (integer 60 100) (integer 0 25))))

(defun ascii-newline-p (input)
  (let ((newline (fourth input)))
    (or (> newline 18) (< (aref *text-pool* newline) 128))))

(defun control-index-p (index)
  (let ((code (aref *text-pool* index)))
    (and (< code 32) (not (member code '(9 10 13))))))

(define-test line-breaking-matches-the-model
  (dolist (selector (list +term-only+ +log-only+ +term-and-log+))
    (true (holds (line-case-generator) (same-output-p #'print-codes selector)))
    (true (holds (line-case-generator)
                 (lambda (input)
                   (or (not (ascii-newline-p input))
                       (funcall (same-output-p #'print-string selector) input)))))))

(define-test tprint-breaks-the-terminal-like-print
  (true (holds (line-case-generator)
               (lambda (input)
                 (or (not (ascii-newline-p input))
                     (some #'control-index-p (first input))
                     (funcall (same-output-p #'tprint-string +term-only+) input))))))

(define-test tprint-does-not-make-room-for-control-characters
  (flet ((line-lengths (print)
           (let ((codes (append (make-list 77 :initial-element 97) '(1)
                                (make-list 20 :initial-element 98))))
             (mapcar #'length (uiop:split-string (octets-to-string (terminal-output print codes))
                                                 :separator '(#\Newline))))))
    (is equal '(77 23) (line-lengths #'print-string))
    (is equal '(100) (line-lengths #'tprint-string))))

(define-test lines-stay-within-the-limit-and-keep-the-text
  (true (holds (generator (list (integer 0 18) :max-length 300))
               (lambda (indices)
                 (let* ((codes (remove-if (lambda (code) (< code 32)) (pool-text indices)))
                        (octets (terminal-output #'print-string codes))
                        (lines (uiop:split-string (octets-to-string octets)
                                                  :separator '(#\Newline))))
                   (and (every (lambda (line) (<= (length (string-to-octets line)) 79)) lines)
                        (equal (mapcar #'char-code (coerce (apply #'concatenate 'string lines) 'list))
                               codes)))))))

(define-test terminal-and-transcript-are-independent
  (true (holds (generator (tuple (list (tuple (integer 0 3) (list (integer 0 18) :max-length 90)))
                                 (integer 0 78) (integer 0 78)))
               (lambda (input)
                 (destructuring-bind (operations term-column file-column) input
                   (flet ((run (selector)
                            (let ((p (printer-for (make-instance 'test-host :new-line-char 90)
                                                  :selector selector :term-offset term-column
                                                  :file-offset file-column)))
                              (loop for (kind indices) in operations
                                    for codes = (remove 0 (pool-text indices))
                                    do (ecase kind
                                         (0 (print-codes p codes))
                                         (1 (print-string p codes))
                                         (2 (tprint-string p codes))
                                         (3 (print-ln p))))
                              (list (sink-octets (terminal-sink p)) (sink-octets (log-sink p))))))
                     (let ((both (run +term-and-log+)))
                       (and (equalp (first both) (first (run +term-only+)))
                            (equalp (second both) (second (run +log-only+)))))))))))

(define-test tprint-fills-transcript-lines-one-byte-further
  (flet ((lengths (print)
           (let ((octets (terminal-output print (make-list 200 :initial-element 97)
                                          :selector +log-only+)))
             (mapcar #'length (uiop:split-string (octets-to-string octets)
                                                 :separator '(#\Newline))))))
    (is equal '(79 79 42) (lengths #'print-string))
    (is equal '(80 80 40) (lengths #'tprint-string))))

(define-test tprint-leaves-control-characters-in-the-transcript
  (is equalp #(97 1 98) (terminal-output #'tprint-string '(97 1 98) :selector +log-only+))
  (is equalp #(97 94 94 65 98) (terminal-output #'tprint-string '(97 1 98)))
  (is equalp #(97 94 94 65 98)
      (terminal-output #'print-string '(97 1 98) :selector +log-only+)))

(define-test setescape-turns-escaping-off
  (let ((p (printer-for (make-instance 'test-host) :escape-controls nil)))
    (print-char p 1)
    (is equalp #(1) (sink-octets (terminal-sink p)))))

(define-test newline-character-is-a-code-for-print-and-a-byte-for-strings
  (is equalp #(97 10) (terminal-output #'print-codes '(97 233) :new-line-char 233))
  (is equalp #(97 195 169) (terminal-output #'print-string '(97 233) :new-line-char 233))
  (is equalp #(97 10 169) (terminal-output #'print-string '(97 233) :new-line-char 195)))

(define-test raw-bytes-above-unicode
  (is equalp #(255) (terminal-output #'print-codes (list (+ #x110000 255)) ))
  (let ((p (printer-for (make-instance 'test-host))))
    (lprint p (coerce #(#xF4 #x90 #x83 #xBF 97) 'octets))
    (is equalp #(255 97) (sink-octets (terminal-sink p)))))

(define-test print-nl-starts-a-line-only-when-needed
  (flet ((after (selector term file)
           (let ((p (printer-for (make-instance 'test-host) :selector selector
                                                            :term-offset term :file-offset file)))
             (print-nl p "x")
             (list (utf8 (terminal-sink p)) (utf8 (log-sink p)))))
         (lines (&rest strings) (mapcar (lambda (s) (substitute #\Newline #\/ s)) strings)))
    (is equal (lines "x" "x") (after +term-and-log+ 0 0))
    (is equal (lines "/x" "/x") (after +term-and-log+ 3 0))
    (is equal (lines "/x" "/x") (after +term-and-log+ 0 3))
    (is equal (lines "x" "") (after +term-only+ 0 3))
    (is equal (lines "" "x") (after +log-only+ 3 0))
    (is equal (lines "" "") (after +no-print+ 3 3))))

(define-test new-string-collects-and-nests
  (let ((p (printer-for (make-instance 'test-host :new-line-char 97))))
    (is equalp (string-to-octets "xab1é")
        (with-new-string (p)
          (print-char p 120)
          (print-char p 97)
          (is equalp #(121) (with-new-string (p) (tprint p "y")))
          (print-octets p "b")
          (print-ln p)
          (print-int p 1)
          (print-code p 233)))
    (is = +term-and-log+ (printer-selector p))
    (is equalp #() (sink-octets (terminal-sink p)))))

(define-test diagnostics-go-to-the-transcript
  (flet ((run (tracing-online &rest keys)
           (let ((p (apply #'printer-for (make-instance 'test-host :tracing-online tracing-online)
                           keys)))
             (with-diagnostic (p) (tprint-nl p "trace"))
             (list (utf8 (terminal-sink p)) (printer-history p) (printer-selector p)))))
    (is equal (list "" +warning-issued+ +term-and-log+) (run 0))
    (is equal (list (format nil "trace~%") +spotless+ +term-and-log+) (run 1))
    (is equal (list (format nil "trace~%") +spotless+ +term-only+) (run 0 :selector +term-only+))))

(define-test configure-printer-limits-updates-widths-and-trick-buffer
  (let ((p (printer-for (make-instance 'test-host))))
    (configure-printer-limits p :max-print-line #x7FFFFFFF :error-line 120 :half-error-line 55)
    (is = #x7FFFFFFF (printer-max-print-line p))
    (is = 120 (printer-error-line p))
    (is = 55 (printer-half-error-line p))
    (is = 120 (length (lisptex.print::printer-trick-buffer p)))))
