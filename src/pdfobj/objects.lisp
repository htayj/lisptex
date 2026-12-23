(in-package #:lisptex.pdfobj)

(defstruct (pdf-object (:constructor nil)))

(defstruct (pdf-null (:include pdf-object)
                     (:constructor %make-pdf-null ())))

(defparameter +pdf-null+ (%make-pdf-null))

(defstruct (pdf-bool (:include pdf-object)
                     (:constructor %make-pdf-bool (value)))
  (value nil :type boolean :read-only t))

(defparameter +pdf-true+ (%make-pdf-bool t))
(defparameter +pdf-false+ (%make-pdf-bool nil))

(defun pdf-bool (value)
  (if value +pdf-true+ +pdf-false+))

(defstruct (pdf-int (:include pdf-object)
                    (:constructor %make-pdf-int (value)))
  (value 0 :type integer :read-only t))

(defun pdf-int (value)
  (declare (type integer value))
  (%make-pdf-int value))

(defstruct (pdf-real (:include pdf-object)
                     (:constructor %make-pdf-real (value digits)))
  (value 0.0d0 :type double-float :read-only t)
  (digits nil :type (or null (integer 0 9)) :read-only t))

(defun pdf-real (value &key digits)
  (declare (type real value))
  (%make-pdf-real (float value 1.0d0)
                  (when digits (clamp-decimal-digits digits))))

(defstruct (pdf-name (:include pdf-object)
                     (:constructor %make-pdf-name (value)))
  (value "" :type simple-string :read-only t))

(defun pdf-name (name)
  (let ((str (etypecase name
               (pdf-name (pdf-name-value name))
               (string (coerce name 'simple-string))
               (symbol (symbol-name name))
               (octet-vector (octets-to-latin1 name)))))
    (when (find (code-char 0) str)
      (error 'pdf-write-error :message "PDF name cannot contain NUL byte (0x00)"))
    (%make-pdf-name str)))

(defun pdf-name-bytes (name)
  (declare (type pdf-name name))
  (string-to-octets (pdf-name-value name)))

(defstruct (pdf-string (:include pdf-object)
                       (:constructor %make-pdf-string (bytes hex-p)))
  (bytes (make-array 0 :element-type 'octet) :type octet-vector :read-only t)
  (hex-p nil :type boolean :read-only t))

(defun pdf-string (data &key hex-p)
  (let ((bytes (etypecase data
                 (octet-vector
                  (let ((copy (make-array (length data) :element-type 'octet)))
                    (replace copy data)
                    copy))
                 (string
                  (string-to-octets data))
                 (vector
                  (let ((out (make-array (length data) :element-type 'octet)))
                    (dotimes (i (length data))
                      (setf (aref out i) (the octet (aref data i))))
                    out)))))
    (%make-pdf-string bytes (not (null hex-p)))))

(defun pdf-string-text (str)
  (declare (type pdf-string str))
  (octets-to-latin1 (pdf-string-bytes str)))

(defstruct (pdf-array (:include pdf-object)
                      (:constructor %make-pdf-array (elements)))
  (elements #() :type simple-vector :read-only t))

(defun make-pdf-array (sequence)
  (let* ((len (length sequence))
         (vec (make-array len)))
    (if (listp sequence)
        (loop for item in sequence
              for i from 0
              do (setf (aref vec i) item))
        (dotimes (i len)
          (setf (aref vec i) (aref sequence i))))
    (%make-pdf-array vec)))

(defun pdf-array (&rest elements)
  (make-pdf-array elements))

(defstruct (pdf-dict (:include pdf-object)
                     (:constructor %make-pdf-dict (entries)))
  (entries nil :type list))

(defun normalize-dict-key (key)
  (etypecase key
    (string key)
    (pdf-name (pdf-name-value key))
    (symbol (symbol-name key))))

(defun make-pdf-dict (&optional entries)
  (let ((dict (%make-pdf-dict nil)))
    (loop for entry in entries
          do (pdf-dict-set dict (car entry) (cdr entry)))
    dict))

(defun pdf-dict (&rest plist)
  (let ((dict (%make-pdf-dict nil)))
    (loop for (k v) on plist by #'cddr
          do (pdf-dict-set dict k v))
    dict))

(defun pdf-dict-get (dict key &optional default)
  (declare (type pdf-dict dict))
  (let* ((k (normalize-dict-key key))
         (pair (assoc k (pdf-dict-entries dict) :test #'string=)))
    (if pair (cdr pair) default)))

(defun pdf-dict-set (dict key value)
  (declare (type pdf-dict dict))
  (let* ((k (normalize-dict-key key))
         (pair (assoc k (pdf-dict-entries dict) :test #'string=)))
    (if pair
        (setf (cdr pair) value)
        (setf (pdf-dict-entries dict)
              (nconc (pdf-dict-entries dict) (list (cons k value))))))
  dict)

(defun pdf-dict-remove (dict key)
  (declare (type pdf-dict dict))
  (let ((k (normalize-dict-key key)))
    (setf (pdf-dict-entries dict)
          (delete k (pdf-dict-entries dict) :key #'car :test #'string=)))
  dict)

(defun pdf-dict-keys (dict)
  (declare (type pdf-dict dict))
  (mapcar #'car (pdf-dict-entries dict)))

(defun pdf-dict-count (dict)
  (declare (type pdf-dict dict))
  (length (pdf-dict-entries dict)))

(defstruct (pdf-stream (:include pdf-object)
                       (:constructor %make-pdf-stream (dict data compress)))
  (dict (%make-pdf-dict nil) :type pdf-dict)
  (data (make-array 0 :element-type 'octet) :type octet-vector)
  (compress :auto :type (member :auto :never :force)))

(defun pdf-stream (dict data &key (compress :auto))
  (let* ((d (etypecase dict
              (pdf-dict dict)
              (list (make-pdf-dict dict))))
         (bytes (etypecase data
                  (octet-vector
                   (let ((copy (make-array (length data) :element-type 'octet)))
                     (replace copy data)
                     copy))
                  (string (string-to-octets data))
                  (vector
                   (let ((out (make-array (length data) :element-type 'octet)))
                     (dotimes (i (length data))
                       (setf (aref out i) (the octet (aref data i))))
                     out)))))
    (%make-pdf-stream d bytes compress)))

(defstruct (pdf-ref (:include pdf-object)
                    (:constructor %make-pdf-ref (num gen)))
  (num 1 :type (integer 1 *) :read-only t)
  (gen 0 :type (integer 0 65535) :read-only t))

(defun pdf-ref (num &optional (gen 0))
  (declare (type (integer 1 *) num)
           (type (integer 0 65535) gen))
  (%make-pdf-ref num gen))

(defun pdf-equal (a b &key (real-tolerance 0.0d0) (coerce-int-real nil))
  (declare (type double-float real-tolerance))
  (cond
    ((and (pdf-null-p a) (pdf-null-p b)) t)
    ((and (pdf-bool-p a) (pdf-bool-p b))
     (eq (pdf-bool-value a) (pdf-bool-value b)))
    ((and (pdf-int-p a) (pdf-int-p b))
     (= (pdf-int-value a) (pdf-int-value b)))
    ((and (pdf-real-p a) (pdf-real-p b))
     (<= (abs (- (pdf-real-value a) (pdf-real-value b))) real-tolerance))
    ((and coerce-int-real
          (or (and (pdf-int-p a) (pdf-real-p b))
              (and (pdf-real-p a) (pdf-int-p b))))
     (let ((va (if (pdf-int-p a) (float (pdf-int-value a) 1.0d0) (pdf-real-value a)))
           (vb (if (pdf-int-p b) (float (pdf-int-value b) 1.0d0) (pdf-real-value b))))
       (<= (abs (- va vb)) real-tolerance)))
    ((and (pdf-name-p a) (pdf-name-p b))
     (string= (pdf-name-value a) (pdf-name-value b)))
    ((and (pdf-string-p a) (pdf-string-p b))
     (equalp (pdf-string-bytes a) (pdf-string-bytes b)))
    ((and (pdf-ref-p a) (pdf-ref-p b))
     (and (= (pdf-ref-num a) (pdf-ref-num b))
          (= (pdf-ref-gen a) (pdf-ref-gen b))))
    ((and (pdf-array-p a) (pdf-array-p b))
     (let ((ea (pdf-array-elements a))
           (eb (pdf-array-elements b)))
       (and (= (length ea) (length eb))
            (loop for i below (length ea)
                  always (pdf-equal (aref ea i) (aref eb i)
                                    :real-tolerance real-tolerance
                                    :coerce-int-real coerce-int-real)))))
    ((and (pdf-dict-p a) (pdf-dict-p b))
     (let ((ea (pdf-dict-entries a))
           (eb (pdf-dict-entries b)))
       (and (= (length ea) (length eb))
            (loop for (k . va) in ea
                  for pair = (assoc k eb :test #'string=)
                  always (and pair
                              (pdf-equal va (cdr pair)
                                         :real-tolerance real-tolerance
                                         :coerce-int-real coerce-int-real))))))
    ((and (pdf-stream-p a) (pdf-stream-p b))
     (and (pdf-equal (pdf-stream-dict a) (pdf-stream-dict b)
                     :real-tolerance real-tolerance
                     :coerce-int-real coerce-int-real)
          (equalp (pdf-stream-data a) (pdf-stream-data b))))
    (t nil)))
