(in-package :lisptex.pdfe)

(defun dict-item (dict index)
  "Key and value number INDEX, from 0, of DICT, and whether there is one."
  (if (< -1 index (pdf:pp-dict-size dict))
      (values (svref (pdf:pp-dict-keys dict) index) (svref (pdf:pp-dict-values dict) index) t)
      (values nil nil nil)))

;;; Functions that give the type and the details of an object

(defun push-from-dictionary (state dict)
  (if (exact-string-p state 2)
      (multiple-value-bind (object found) (pdf:pp-dict-get dict (c-string state 2))
        (if found (push-typed state object) 0))
      (multiple-value-bind (key object found) (dict-item dict (1- (check-int state 2)))
        (cond (found (push-latin-1 state (pdf:pp-name-decoded key))
                     (1+ (push-typed state object)))
              (t 0)))))

(defpdfe "getfromdictionary"
  (let ((dict (check-object library state 1 :dictionary)))
    (if dict (push-from-dictionary state dict) 0)))

(defpdfe "getfromstream"
  (let ((stream (object-of-kind state 1 :stream)))
    (if stream
        (push-from-dictionary state (pdf:pp-stream-dict (stream-reader-source stream)))
        0)))

(defpdfe "getfromarray"
  (let ((array (check-object library state 1 :array)))
    (if (null array)
        0
        (multiple-value-bind (object found) (pdf:pp-array-get array (1- (check-int state 2)))
          (if found (push-typed state object) 0)))))

(defun referenced-object (reference)
  "The object REFERENCE leads to, and whether there is one."
  (let* ((document (reference-document reference))
         (ref (and document (pdf:pp-find-ref document (reference-number reference)))))
    (if ref (values (pdf:pp-ref-object ref) t) (values nil nil))))

(defpdfe "getfromreference"
  (let ((reference (check-object library state 1 :reference)))
    (multiple-value-bind (object found) (if reference (referenced-object reference) (values nil nil))
      (if found (push-typed state object) 0))))

(defun push-as-table (state object flat-p)
  "A table of the type and the details of OBJECT. With FLAT-P, a value without details is pushed
as it is."
  (let ((count (push-details state object)))
    (when (zerop count) (lua:lua-push-nil state) (setf count 1))
    (unless (and flat-p (< count 2))
      (lua:lua-create-table state (1+ count) 0)
      (lua:lua-insert state (- (1+ count)))
      (loop for i from (1+ count) above 1 do (lua:lua-raw-set-i state (- i) i))
      (lua:lua-push-integer state (pdf:pp-kind object))
      (lua:lua-raw-set-i state -2 1))))

(defpdfe "arraytotable"
  (let ((array (check-object library state 1 :array)) (flat-p (lua:lua-boolean-p state 2)))
    (cond ((null array) 0)
          (t (lua:lua-new-table state)
             (loop for object across (pdf:pp-array-items array)
                   for i from 1
                   do (push-as-table state object flat-p)
                      (lua:lua-raw-set-i state -2 i))
             1))))

(defpdfe "dictionarytotable"
  (let ((dict (check-object library state 1 :dictionary)) (flat-p (lua:lua-boolean-p state 2)))
    (cond ((null dict) 0)
          (t (lua:lua-new-table state)
             (loop for key across (pdf:pp-dict-keys dict)
                   for object across (pdf:pp-dict-values dict)
                   do (push-latin-1 state (pdf:pp-name-decoded key))
                      (push-as-table state object flat-p)
                      (lua:lua-raw-set state -3))
             1))))

;;; Functions that give an object of one type. They count array items from 0.

(defun find-value (library state)
  "The object that the second argument selects in the dictionary, array or reference that is the
first, with references resolved."
  (let ((number-p (exact-number-p state 2)) (string-p (exact-string-p state 2)))
    (flet ((expect (text) (warn-lib library text) (return-from find-value nil)))
      (unless (lua:lua-userdata-p state 1)
        (expect (cond (string-p "lua <pdfe dictionary> expected")
                      (number-p "lua <pdfe array> expected")
                      (t "invalid arguments"))))
      (unless (or number-p string-p) (expect "second argument should be integer or string"))
      (let* ((reference (object-of-kind state 1 :reference))
             (container (if reference
                            (values (referenced-object reference))
                            (object-of-kind state 1 (if string-p :dictionary :array)))))
        (cond ((and string-p (typep container 'pdf:pp-dict))
               (values (pdf:pp-dict-resolve container (c-string state 2))))
              ((and number-p (typep container 'pdf:pp-array))
               (pdf:pp-resolve (pdf:pp-array-get container
                                                 (values (lua:lua-to-integer state 2))))))))))

(defmacro define-getter (name (object type) &body push)
  "PUSH pushes OBJECT, which is of TYPE, and returns the number of values."
  `(defpdfe ,name
     (let ((,object (and (> (lua:lua-get-top state) 1) (find-value library state))))
       (if (typep ,object ',type) (progn ,@push) 0))))

(define-getter "getstring" (object pdf:pp-string)
  (let ((kind (cond ((not (lua:lua-boolean-p state 3)) :written)
                    ((lua:lua-to-boolean state 3) :decoded)
                    (t :flagged))))
    (lua:lua-push-bytes state (if (eq kind :decoded)
                                  (pdf:pp-string-decoded object)
                                  (pdf:pp-string-data object)))
    (cond ((eq kind :flagged) (lua:lua-push-boolean state (hexadecimal-p object)) 2)
          (t 1))))

(define-getter "getinteger" (object integer) (push-int state object) 1)
(define-getter "getnumber" (object (or integer double-float))
  (lua:lua-push-number state (pdf:pp-number object))
  1)
(define-getter "getboolean" (object (member :true :false)) (push-simple state object))
(define-getter "getname" (object pdf:pp-name) (push-simple state object))
(define-getter "getdictionary" (object pdf:pp-dict) (push-dictionary state object))
(define-getter "getarray" (object pdf:pp-array) (push-array state object))
(define-getter "getstream" (object pdf:pp-stream) (push-stream state object))

(defpdfe "getbox"
  (let* ((dict (and (> (lua:lua-get-top state) 1)
                    (exact-string-p state 2)
                    (check-object library state 1 :dictionary)))
         (box (and dict (pdf:pp-box dict (c-string state 2)))))
    (cond ((null box) 0)
          (t (lua:lua-create-table state 4 0)
             (loop for number in box
                   for i from 1
                   do (lua:lua-push-number state number)
                      (lua:lua-raw-set-i state -2 i))
             1))))

;;; Indexing

(defun push-indexed (state dict)
  "What a string or number as key gives for DICT. LuaTeX does not resolve references for numbers."
  (cond ((exact-string-p state 2)
         (multiple-value-bind (object found) (pdf:pp-dict-resolve dict (c-string state 2))
           (if found (push-value state object) 0)))
        ((exact-number-p state 2)
         (multiple-value-bind (key object found)
             (dict-item dict (1- (values (lua:lua-to-integer state 2))))
           (declare (ignore key))
           (if found (push-value state object) 0)))
        (t 0)))

(defun stream-dict (state)
  (pdf:pp-stream-dict (stream-reader-source (object-of-kind state 1 :stream))))

(defmetamethod :dictionary "__index" (push-indexed state (object-of-kind state 1 :dictionary)))
(defmetamethod :stream "__index" (push-indexed state (stream-dict state)))
(defmetamethod :array "__index"
  (if (exact-number-p state 2)
      (multiple-value-bind (object found)
          (pdf:pp-array-get (object-of-kind state 1 :array)
                            (1- (values (lua:lua-to-integer state 2))))
        (if found (push-value state (pdf:pp-resolve object)) 0))
      0))

(defmacro define-length (kind form)
  `(defmetamethod ,kind "__len" (lua:lua-push-integer state ,form) 1))

(define-length :dictionary (pdf:pp-dict-size (object-of-kind state 1 :dictionary)))
(define-length :array (pdf:pp-array-size (object-of-kind state 1 :array)))
(define-length :stream (pdf:pp-dict-size (stream-dict state)))
