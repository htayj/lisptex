(in-package #:lisptex.lua.tests)

(defun make-equal-hash-table (alist)
  (let ((ht (make-hash-table :test #'equal)))
    (dolist (pair alist ht)
      (setf (gethash (car pair) ht) (cdr pair)))))

(defun gen-special-char ()
  (check-it:generator
   (or (character 32 126)
       (map (lambda (idx)
              (aref #(#\Null #\Tab #\Newline #\Return #\\ #\" #\'
                      #\u03B1 #\u03B2 #\u03C0 #\u221E #\u4E2D #\u6587 #\u1F600)
                    idx))
            (integer 0 13)))))

(defun gen-rich-string (&optional (max-len 12))
  (check-it:generator
   (map (lambda (chars)
          (coerce chars 'string))
        (list (gen-special-char) :max-length max-len))))

(defun gen-int64 ()
  (check-it:generator
   (or (integer -1000 1000)
       (map (lambda (idx)
              (aref #(0 1 -1 42 -42
                      2147483647 -2147483648
                      4294967296 -4294967296
                      #x7FFFFFFFFFFFFFFF
                      #x-8000000000000000)
                    idx))
            (integer 0 10)))))

(defun gen-double ()
  (check-it:generator
   (or (map (lambda (n d)
              (coerce (/ n (if (zerop d) 1 d)) 'double-float))
            (integer -10000 10000)
            (integer 1 97))
       (map (lambda (idx)
              (aref #(0.0d0 0.5d0 -0.5d0 1.25d0 -3.75d0
                      1.0d100 -1.0d100 1.0d-100 -1.0d-100)
                    idx))
            (integer 0 8)))))

(defun gen-non-integral-double ()
  (check-it:generator
   (map (lambda (n)
          (+ (coerce n 'double-float) 0.25d0))
        (integer -500 500))))

(defun gen-table-key ()
  (check-it:generator
   (or (gen-int64)
       (gen-rich-string 8)
       (gen-non-integral-double)
       (map (lambda (b) (if b t :false)) (boolean)))))

(defun gen-non-nil-scalar ()
  (check-it:generator
   (or (map (lambda (b) (if b t :false)) (boolean))
       (gen-int64)
       (gen-double)
       (gen-rich-string 12))))

(defun gen-lisp-value (&optional (depth 2))
  (if (<= depth 0)
      (check-it:generator
       (or nil
           (gen-non-nil-scalar)))
      (check-it:generator
       (or nil
           (gen-non-nil-scalar)
           (map (lambda (entries)
                  (make-equal-hash-table entries))
                (list (map #'cons
                           (gen-table-key)
                           (gen-non-nil-value (1- depth)))
                      :max-length 5))))))

(defun gen-non-nil-value (&optional (depth 1))
  (if (<= depth 0)
      (gen-non-nil-scalar)
      (check-it:generator
       (or (gen-non-nil-scalar)
           (map (lambda (entries)
                  (make-equal-hash-table entries))
                (list (map #'cons
                           (gen-table-key)
                           (gen-non-nil-value (1- depth)))
                      :max-length 4))))))

(defun gen-byte-vector (&optional (max-len 32))
  (check-it:generator
   (map (lambda (bytes)
          (make-array (length bytes)
                      :element-type '(unsigned-byte 8)
                      :initial-contents bytes))
        (list (integer 0 255) :max-length max-len))))

(defun gen-error-action (&optional (depth 3))
  (if (<= depth 0)
      (check-it:generator
       (or (tuple :ok (integer -100 100))
           (tuple :lua-error (string :max-length 10))
           (tuple :lua-error-obj (integer -50 50))
           (tuple :lisp-error (string :max-length 10))
           (tuple :lisp-raise-error (string :max-length 10))
           (tuple :lisp-throw (integer 0 5))
           (tuple :syntax-error)))
      (check-it:generator
       (or (tuple :ok (integer -100 100))
           (tuple :lua-error (string :max-length 10))
           (tuple :lua-error-obj (integer -50 50))
           (tuple :lisp-error (string :max-length 10))
           (tuple :lisp-raise-error (string :max-length 10))
           (tuple :lisp-throw (integer 0 5))
           (tuple :syntax-error)
           (tuple :pcall-catch (gen-error-action (1- depth)))
           (tuple :nested-call (gen-error-action (1- depth)))
           (tuple :metamethod-error (gen-error-action (1- depth)))
           (tuple :seq (gen-error-action (1- depth))
                  (gen-error-action (1- depth)))))))

(defun gen-gc-op ()
  (check-it:generator
   (or (tuple :alloc-ud (integer 0 11) (integer -1000 1000))
       (tuple :drop-ud (integer 0 11))
       (tuple :read-ud (integer 0 11))
       (tuple :alloc-closure (integer 0 11) (integer -100 100))
       (tuple :alloc-ref (integer -100 100))
       (tuple :unref)
       (tuple :manual-gc (integer 0 11))
       (tuple :collect))))

(defun gen-gc-workload (&optional (max-ops 40))
  (check-it:generator
   (list (gen-gc-op) :max-length max-ops)))
