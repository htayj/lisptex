(in-package :lisptex.nodelib)

;;; A direct node is an integer. A node gets its number when Lua first sees it and keeps it until
;;; some time after it is freed: like LuaTeX's memory, the table hands out the numbers of freed
;;; nodes again.

(defstruct (numbers (:constructor %make-numbers))
  (base 100 :type fixnum)
  (nodes (make-array 1024 :initial-element nil) :type simple-vector)
  (used 0 :type fixnum)
  (reusable '() :type list)
  (by-node (make-hash-table :test 'eq) :type hash-table)
  (static '() :type list))

(defun make-numbers (base)
  (%make-numbers :base base))

(defun reclaim-numbers (numbers)
  "Collect the numbers of freed nodes."
  (let ((nodes (numbers-nodes numbers)) (reusable '()))
    (loop for index from (1- (numbers-used numbers)) downto 0
          for node = (svref nodes index)
          when (or (null node) (node-freed node))
            do (when node (remhash node (numbers-by-node numbers)))
               (setf (svref nodes index) nil)
               (push index reusable))
    (setf (numbers-reusable numbers) reusable)))

(defun grow-numbers (numbers)
  (let* ((old (numbers-nodes numbers))
         (new (make-array (* 2 (length old)) :initial-element nil)))
    (replace new old)
    (setf (numbers-nodes numbers) new)))

(defun fresh-index (numbers)
  (cond ((numbers-reusable numbers) (pop (numbers-reusable numbers)))
        ((< (numbers-used numbers) (length (numbers-nodes numbers)))
         (prog1 (numbers-used numbers) (incf (numbers-used numbers))))
        (t
         (when (< (* 4 (length (reclaim-numbers numbers))) (length (numbers-nodes numbers)))
           (grow-numbers numbers))
         (fresh-index numbers))))

(defun node-number (library node)
  "The number of NODE in node.direct, 0 for NIL."
  (if (null node)
      0
      (let* ((numbers (library-numbers library)) (table (numbers-by-node numbers)))
        (or (gethash node table)
            (let ((index (fresh-index numbers)))
              (setf (svref (numbers-nodes numbers) index) node
                    (gethash node table) (+ index (numbers-base numbers))))))))

(defun known-number (library node)
  "The number of NODE if Lua has seen it."
  (values (gethash node (numbers-by-node (library-numbers library)))))

(defun numbered-node (library number)
  "The node NUMBER stands for, or NIL for 0."
  (declare (type integer number))
  (if (zerop number)
      nil
      (let* ((numbers (library-numbers library))
             (index (- number (numbers-base numbers))))
        (or (if (< -1 index (length (numbers-nodes numbers)))
                (svref (numbers-nodes numbers) index)
                (cdr (assoc number (numbers-static numbers))))
            (lua:lua-error "invalid direct node ~d" number)))))

(defun register-static-node (library node number)
  "Give an engine node such as the head of the contribution list the fixed NUMBER, below the base."
  (let ((numbers (library-numbers library)))
    (check-type number (integer 1))
    (assert (< number (numbers-base numbers)))
    (push (cons number node) (numbers-static numbers))
    (setf (gethash node (numbers-by-node numbers)) number)))

(defun live-numbered-nodes (library)
  (loop for node across (numbers-nodes (library-numbers library))
        when (and node (not (node-freed node))) collect node))
