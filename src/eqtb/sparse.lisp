(in-package #:lisptex.eqtb)

(defconstant +page-size+ 128)

(deftype index () '(integer 0 #.(1- (ash most-positive-fixnum -2))))
(deftype tree-code () '(unsigned-byte 21))

(declaim (inline make-tree tree-ref))
(defstruct (tree (:constructor make-tree (default)) (:copier nil))
  "A sparse array over 21-bit codes with its own save stack."
  (default 0 :read-only t)
  (root (make-array +page-size+ :initial-element nil) :type (simple-vector 128))
  (codes (make-array 8) :type simple-vector)
  (levels (make-array 8) :type simple-vector)
  (values (make-array 8) :type simple-vector)
  (pointer 0 :type index))

(defun tree-ref (tree code)
  (declare (type tree tree) (type tree-code code))
  (let ((middle (svref (tree-root tree) (ldb (byte 7 14) code))))
    (if middle
        (let ((page (svref (the (simple-vector 128) middle) (ldb (byte 7 7) code))))
          (if page
              (svref (the (simple-vector 128) page) (ldb (byte 7 0) code))
              (tree-default tree)))
        (tree-default tree))))

(defun tree-page (tree code)
  (declare (type tree tree) (type tree-code code))
  (let* ((root (tree-root tree))
         (high (ldb (byte 7 14) code))
         (middle (or (svref root high)
                     (setf (svref root high) (make-array +page-size+ :initial-element nil))))
         (index (ldb (byte 7 7) code)))
    (declare (type (simple-vector 128) middle))
    (the (simple-vector 128)
         (or (svref middle index)
             (setf (svref middle index)
                   (make-array +page-size+ :initial-element (tree-default tree)))))))

(defun grow (vector size)
  (declare (type simple-vector vector) (type index size))
  (replace (make-array size) vector))

(defun tree-save (tree code value level)
  (declare (type tree tree))
  (let ((pointer (tree-pointer tree)))
    (when (= pointer (length (tree-codes tree)))
      (let ((size (* 2 pointer)))
        (setf (tree-codes tree) (grow (tree-codes tree) size)
              (tree-levels tree) (grow (tree-levels tree) size)
              (tree-values tree) (grow (tree-values tree) size))))
    (setf (svref (tree-codes tree) pointer) code
          (svref (tree-levels tree) pointer) level
          (svref (tree-values tree) pointer) value
          (tree-pointer tree) (1+ pointer))))

(defun tree-forget-saved (tree code)
  "Keep the entries saved for CODE from being restored: a global value has replaced them."
  (declare (type tree tree) (type tree-code code))
  (let ((codes (tree-codes tree))
        (levels (tree-levels tree)))
    (dotimes (i (tree-pointer tree))
      (when (and (eql (svref codes i) code) (plusp (the fixnum (svref levels i))))
        (setf (svref levels i) (- (the fixnum (svref levels i))))))))

(defun tree-set (tree code value level)
  (declare (type tree tree) (type tree-code code) (type (unsigned-byte 16) level))
  (let ((page (tree-page tree code))
        (low (ldb (byte 7 0) code)))
    (if (<= level +level-one+)
        (tree-forget-saved tree code)
        (tree-save tree code (svref page low) level))
    (setf (svref page low) value)))

(defun tree-restore (tree level &optional on-restore)
  "Undo local settings made at LEVEL or deeper. ON-RESTORE is called with each restored
code and the value it replaced."
  (declare (type tree tree) (type (unsigned-byte 16) level) (type (or null function) on-restore))
  (loop while (plusp (tree-pointer tree))
        for top of-type index = (1- (tree-pointer tree))
        for saved-level of-type fixnum = (svref (tree-levels tree) top)
        while (>= (abs saved-level) level)
        do (when (plusp saved-level)
             (let* ((code (svref (tree-codes tree) top))
                    (page (tree-page tree code))
                    (low (ldb (byte 7 0) (the tree-code code)))
                    (replaced (svref page low)))
               (setf (svref page low) (svref (tree-values tree) top))
               (when on-restore
                 (funcall on-restore code replaced))))
           (setf (svref (tree-values tree) top) 0
                 (tree-pointer tree) top)))

(defun copy-tree-values (tree)
  "A copy of TREE's current values with an empty save stack."
  (declare (type tree tree))
  (let ((copy (make-tree (tree-default tree))))
    (setf (tree-root copy)
          (map '(simple-vector 128)
               (lambda (middle)
                 (and middle (map '(simple-vector 128)
                                  (lambda (page) (and page (copy-seq (the simple-vector page))))
                                  (the simple-vector middle))))
               (tree-root tree)))
    copy))
