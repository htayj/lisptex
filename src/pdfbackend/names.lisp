(in-package :lisptex.pdfbackend)

;;; The name tree of the destinations. Names compare by the octets they stand for.

(defconstant +names-per-node+ 32)

(defun hexadecimal-name (name)
  "The octets of NAME as characters if it has the form of a hexadecimal string."
  (let ((length (length name)))
    (when (and (char= (char name 0) #\<) (char= (char name (1- length)) #\>) (evenp length)
               (loop for i from 1 below (1- length) always (digit-char-p (char name i) 16)))
      (coerce (loop for i from 1 below (1- length) by 2
                    collect (code-char (parse-integer name :start i :end (+ i 2) :radix 16)))
              'string))))

(defun unescaped-name (name)
  "unescapebuf: NAME without its escapes, and the balance of the parentheses not escaped."
  (let ((balance 0) (escaped nil) (i 0) (end (length name)))
    (flet ((next () (if (< (1+ i) end) (char name (1+ i)) #\Nul))
           (octal (char) (digit-char-p char 8)))
      (values
       (with-output-to-string (s)
         (loop while (< i end)
               do (let* ((char (char name i))
                         (control (and escaped
                                       (cdr (assoc char '((#\n . 10) (#\r . 13) (#\t . 9)
                                                          (#\b . 8) (#\f . 12)))))))
                    (cond ((char= char #\\)
                           (when escaped (write-char #\\ s)))
                          ((char= char #\Return)
                           (cond ((char= (next) #\Newline) (when escaped (incf i)))
                                 ((not escaped) (write-char #\Newline s))))
                          ((char= char #\Newline)
                           (unless escaped (write-char #\Newline s)))
                          (control (write-char (code-char control) s))
                          ((find char "()")
                           (unless escaped (incf balance (if (char= char #\() 1 -1)))
                           (write-char char s))
                          ((and escaped (octal char))
                           (let ((value (octal char)))
                             (loop repeat 2 while (octal (next))
                                   do (incf i)
                                      (setf value (+ (* 8 value) (octal (char name i)))))
                             (write-char (code-char (ldb (byte 8 0) value)) s)))
                          (t (write-char char s)))
                    (setf escaped (and (char= char #\\) (not escaped))))
                  (incf i)))
       balance))))

(defun name-key (name)
  "What dest_cmp compares for NAME, and whether its parentheses are balanced."
  (cond ((member name '("" "<>") :test #'string=) (values "" t))
        ((hexadecimal-name name) (values (hexadecimal-name name) t))
        ((find-if (lambda (char) (find char '(#\\ #\Newline #\Return))) name)
         (multiple-value-bind (key balance) (unescaped-name name)
           (values key (zerop balance))))
        (t (values name t))))

(defstruct (destination-entry (:constructor make-destination-entry (name number key balanced-p)))
  (name "" :type string) (number 0 :type fixnum) (key "" :type string)
  (balanced-p t :type boolean))

(defun entry-before-p (backend a b)
  "dest_cmp, with its warnings: whether A may stay before B."
  (dolist (entry (list a b))
    (unless (destination-entry-balanced-p entry)
      (warn-user backend "unbalanced () in (~a)" (destination-entry-name entry))))
  (let ((key (destination-entry-key a)))
    (when (string= key (destination-entry-key b))
      (warn-user backend "entries ~a and ~a  are equivalent to ~a"
                 (destination-entry-name a) (destination-entry-name b) key))
    (string<= key (destination-entry-key b))))

(defun merge-sorted (list before-p)
  "LIST sorted with the comparisons of the C library's qsort in their order, which is that of the
warnings."
  (let ((half (floor (length list) 2)))
    (if (zerop half)
        list
        (let ((a (merge-sorted (subseq list 0 half) before-p))
              (b (merge-sorted (nthcdr half list) before-p)))
          (append (loop while (and a b)
                        collect (if (funcall before-p (first a) (first b)) (pop a) (pop b)))
                  a b)))))

(defun sorted-destinations (backend)
  "Pairs of a name and an object number."
  (loop for entry in (merge-sorted
                      (loop for (name . number) in (reverse (document-destination-names
                                                             (pdf-backend-document backend)))
                            collect (multiple-value-call #'make-destination-entry name number
                                      (name-key name)))
                      (lambda (a b) (entry-before-p backend a b)))
        collect (cons (destination-entry-name entry) (destination-entry-number entry))))

(defun split-list (list size)
  (loop while list collect (loop repeat size while list collect (pop list))))

(defstruct (name-node (:constructor make-name-node (number first last)))
  (number 0 :type fixnum) (first "" :type string) (last "" :type string))

(defun write-name-node (document key first last write-kids)
  (let ((number (create-object document :other)))
    (with-object (document number)
      (with-dictionary (document)
        (add-name document key)
        (with-array (document) (funcall write-kids))
        (add-name document "Limits")
        (with-array (document) (add-string document first) (add-string document last))))
    (make-name-node number first last)))

(defun write-name-tree (document pairs)
  "The number of the root of the tree over PAIRS."
  (let ((nodes (loop for group in (split-list pairs +names-per-node+)
                     collect (let ((group group))
                               (write-name-node document "Names" (car (first group))
                                                (car (first (last group)))
                                                (lambda ()
                                                  (loop for (name . number) in group
                                                        do (add-string document name)
                                                           (add-reference document number))))))))
    (loop while (rest nodes)
          do (setf nodes
                   (loop for group in (split-list nodes +names-per-node+)
                         collect (let ((group group))
                                   (write-name-node
                                    document "Kids" (name-node-first (first group))
                                    (name-node-last (first (last group)))
                                    (lambda ()
                                      (dolist (node group)
                                        (add-reference document (name-node-number node)))))))))
    (name-node-number (first nodes))))

(defun write-names (backend)
  "The number of the name dictionary, or NIL."
  (with-backend (document document-tokens) backend
    (let* ((pairs (sorted-destinations backend))
           (tree (and pairs (write-name-tree document pairs)))
           (tokens (getf document-tokens :names)))
      (when (or tree tokens)
        (with-new-object (document)
          (with-dictionary (document)
            (when tree (add-entry document "Dests" :reference tree))
            (add-data document (or tokens ""))
            (add-table-text backend :names)))))))
