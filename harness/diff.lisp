(in-package :lisptex.harness)

(defparameter *table-cell-limit* 16000000)

(defun intern-lines (left right)
  (let ((table (make-hash-table :test #'equal)))
    (flet ((codes (lines)
             (map '(simple-array fixnum (*))
                  (lambda (line)
                    (or (gethash line table)
                        (setf (gethash line table) (hash-table-count table))))
                  lines)))
      (values (codes left) (codes right)))))

(defun common-suffix-table (left right)
  "Cell (I, J) holds the longest common subsequence length of LEFT from I and RIGHT from J."
  (declare (type (simple-array fixnum (*)) left right)
           (optimize speed))
  (let* ((rows (length left))
         (columns (length right))
         (table (make-array (list (1+ rows) (1+ columns))
                            :element-type '(unsigned-byte 32) :initial-element 0)))
    (loop for i of-type fixnum from (1- rows) downto 0
          do (loop for j of-type fixnum from (1- columns) downto 0
                   do (setf (aref table i j)
                            (if (= (aref left i) (aref right j))
                                (1+ (aref table (1+ i) (1+ j)))
                                (max (aref table (1+ i) j) (aref table i (1+ j)))))))
    table))

(defun replace-script (left right)
  (append (mapcar (lambda (line) (cons :delete line)) left)
          (mapcar (lambda (line) (cons :insert line)) right)))

(defun middle-script (left right)
  (if (> (* (1+ (length left)) (1+ (length right))) *table-cell-limit*)
      (replace-script left right)
      (multiple-value-bind (left-codes right-codes) (intern-lines left right)
        (let ((table (common-suffix-table left-codes right-codes))
              (i 0)
              (j 0))
          (loop while (or left right)
                collect (cond ((and left right (= (aref left-codes i) (aref right-codes j)))
                               (incf i)
                               (incf j)
                               (pop right)
                               (cons :same (pop left)))
                              ((and left
                                    (or (null right)
                                        (>= (aref table (1+ i) j) (aref table i (1+ j)))))
                               (incf i)
                               (cons :delete (pop left)))
                              (t
                               (incf j)
                               (cons :insert (pop right)))))))))

(defun diff-lines (left right)
  "Return an edit script turning LEFT into RIGHT: a list of (:SAME | :DELETE | :INSERT . LINE)."
  (let* ((prefix (or (mismatch left right :test #'string=) (length left)))
         (left-rest (nthcdr prefix left))
         (right-rest (nthcdr prefix right))
         (mismatch (mismatch left-rest right-rest :test #'string= :from-end t))
         (suffix (if mismatch (- (length left-rest) mismatch) 0)))
    (flet ((same (lines) (mapcar (lambda (line) (cons :same line)) lines)))
      (append (same (subseq left 0 prefix))
              (middle-script (butlast left-rest suffix) (butlast right-rest suffix))
              (same (last left-rest suffix))))))

(defun apply-script (script side)
  "Recover the :LEFT or :RIGHT input of the diff that produced SCRIPT."
  (loop with excluded = (ecase side (:left :insert) (:right :delete))
        for (operation . line) in script
        unless (eq operation excluded) collect line))

(defun printable (line)
  (sb-ext:octets-to-string (sb-ext:string-to-octets line :external-format :latin-1)
                           :external-format '(:utf-8 :replacement #\?)))

(defun number-script (script)
  (loop with left = 1 and right = 1
        for (operation . line) in script
        collect (list operation line left right)
        do (unless (eq operation :insert) (incf left))
           (unless (eq operation :delete) (incf right))))

(defun hunks (entries context)
  "Group the numbered script ENTRIES into runs of changes with CONTEXT unchanged lines around them."
  (let* ((entries (coerce entries 'vector))
         (changes (loop for entry across entries
                        for index from 0
                        unless (eq :same (first entry)) collect index))
         (ranges '()))
    (dolist (index changes)
      (let ((start (max 0 (- index context)))
            (end (min (length entries) (+ index context 1))))
        (if (and ranges (<= start (cdr (first ranges))))
            (setf (cdr (first ranges)) end)
            (push (cons start end) ranges))))
    (loop for (start . end) in (nreverse ranges)
          collect (coerce (subseq entries start end) 'list))))

(defun write-unified (script stream &key (context 3) (limit 60))
  "Write SCRIPT as a unified diff of at most LIMIT lines; NIL means no limit."
  (let ((written 0))
    (flet ((emit (control &rest arguments)
             (when (and limit (>= written limit))
               (format stream "  ... diff truncated after ~D lines~%" limit)
               (return-from write-unified))
             (incf written)
             (format stream "~?~%" control arguments)))
      (dolist (hunk (hunks (number-script script) context))
        (destructuring-bind (operation line left right) (first hunk)
          (declare (ignore operation line))
          (let ((left-count (count :insert hunk :key #'first :test-not #'eq))
                (right-count (count :delete hunk :key #'first :test-not #'eq)))
            (emit "@@ -~D,~D +~D,~D @@"
                  (if (zerop left-count) (1- left) left) left-count
                  (if (zerop right-count) (1- right) right) right-count)))
        (loop for (operation line) in hunk
              do (emit "~A~A"
                       (ecase operation (:same " ") (:delete "-") (:insert "+"))
                       (printable line)))))))
