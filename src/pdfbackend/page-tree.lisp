(in-package :lisptex.pdfbackend)

;;; pdfpagetree.c. A page list is a list of nodes, and each diversion has one.

(defconstant +kids-per-node+ 10)

(defstruct (pages-node (:constructor make-pages-node (number)))
  (number 0 :type fixnum)
  (page-count 0 :type fixnum)
  (kids '() :type list))

(defun new-pages-node (document) (make-pages-node (create-object document :pages)))
(defun full-p (node) (= (length (pages-node-kids node)) +kids-per-node+))

(defun add-kid (node number pages)
  (push number (pages-node-kids node))
  (incf (pages-node-page-count node) pages))

(defun append-page (document lists page list)
  "Add the object PAGE to the diversion LIST of the table LISTS and return its parent."
  (let ((last (first (gethash list lists))))
    (when (or (null last) (full-p last))
      (setf last (new-pages-node document))
      (push last (gethash list lists)))
    (add-kid last page 1)
    (pages-node-number last)))

(defun merge-page-lists (lists from to)
  "Append the diversion FROM, or all of them if that is 0, to the diversion TO."
  (dolist (list (if (zerop from)
                    (sort (loop for list being the hash-keys of lists collect list) #'<)
                    (list from)))
    (unless (= list to)
      (setf (gethash to lists) (append (gethash list lists) (gethash to lists)))
      (remhash list lists))))

(defun write-pages-node (document node parent write-root-entries)
  (with-object (document (pages-node-number node))
    (with-dictionary (document)
      (add-entry document "Type" :name "Pages")
      (if parent
          (add-entry document "Parent" :reference parent)
          (funcall write-root-entries))
      (add-entry document "Count" :integer (pages-node-page-count node))
      (add-name document "Kids")
      (with-array (document)
        (dolist (kid (reverse (pages-node-kids node))) (add-reference document kid))))))

(defun write-page-tree (document nodes write-root-entries)
  "NODES are in page order. The value is the number of the root."
  (if (null (rest nodes))
      (progn (write-pages-node document (first nodes) nil write-root-entries)
             (pages-node-number (first nodes)))
      (let ((parents (list (new-pages-node document))))
        (dolist (node nodes)
          (when (full-p (first parents)) (push (new-pages-node document) parents))
          (add-kid (first parents) (pages-node-number node) (pages-node-page-count node))
          (write-pages-node document node (pages-node-number (first parents)) nil))
        (write-page-tree document (reverse parents) write-root-entries))))
