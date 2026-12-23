(in-package :lisptex.pdfbackend)

(defun outline-of (document number) (entry-data (entry document number)))

(defun position-in-level (document number)
  (loop for n = number then (outline-previous (outline-of document n))
        until (zerop n) count t))

(defun close-full-levels (backend)
  "Go up from the last outline while its parents have as many children as they announced."
  (with-backend (document first-outline last-outline parent-outline) backend
    (flet ((outline (n) (outline-of document n))
           (room-p (n) (< (position-in-level document n)
                          (abs (outline-count (outline-of document parent-outline))))))
      (loop with n = last-outline
            do (setf (outline-last (outline parent-outline)) n
                     n parent-outline
                     parent-outline (outline-parent (outline parent-outline)))
            until (or (zerop parent-outline) (room-p n)))
      (setf last-outline (if (zerop parent-outline)
                             first-outline
                             (outline-first (outline parent-outline))))
      (loop for next = (outline-next (outline last-outline))
            until (zerop next) do (setf last-outline next)))))

(defun add-outline (backend title &key action use-object (count 0) attributes)
  "\\pdfextension outline. TITLE and ATTRIBUTES are token lists, ACTION is an action node, and
USE-OBJECT the number of an object to take in its place. A nonzero COUNT announces children."
  (with-backend (document first-outline last-outline parent-outline) backend
    (let* ((action (or use-object (with-new-object (document) (write-action backend action))))
           (number (create-object document :outline))
           (title (with-new-object (document)
                    (out document (string-token (text-of backend title)))
                    (out-line-end document)))
           (outline (make-outline action title count
                                  (and attributes (text-of backend attributes)) parent-outline)))
      (setf (entry-data (entry document number)) outline)
      (when (zerop first-outline) (setf first-outline number))
      (cond ((plusp last-outline)
             (setf (outline-next (outline-of document last-outline)) number
                   (outline-previous outline) last-outline))
            ((plusp parent-outline)
             (setf (outline-first (outline-of document parent-outline)) number)))
      (setf last-outline number)
      (cond ((/= count 0) (setf parent-outline number last-outline 0))
            ((and (plusp parent-outline)
                  (= (position-in-level document number)
                     (abs (outline-count (outline-of document parent-outline)))))
             (close-full-levels backend)))
      number)))

(defun count-open-entries (document number)
  "open_subentries: make the count of the outline NUMBER, and of those below it, the number of
visible entries under it."
  (let* ((outline (outline-of document number)) (total 0))
    (loop for child = (outline-first outline) then (outline-next (outline-of document child))
          until (zerop child)
          do (let ((below (count-open-entries document child)) (kid (outline-of document child)))
               (incf total)
               (when (plusp (outline-count kid)) (incf total below))
               (setf (outline-parent kid) number)
               (when (zerop (outline-next kid)) (setf (outline-last outline) child))))
    (setf (outline-count outline) (if (plusp (outline-count outline)) total (- total)))
    total))

(defun write-outline (document number)
  (let ((outline (outline-of document number)))
    (with-object (document number)
      (with-dictionary (document)
        (add-entries document "Title" :reference (outline-title outline)
                              "A" :reference (outline-action outline))
        (loop for (key reader) in '(("Parent" outline-parent) ("Prev" outline-previous)
                                    ("Next" outline-next) ("First" outline-first)
                                    ("Last" outline-last))
              for value = (funcall reader outline)
              unless (zerop value) do (add-entry document key :reference value))
        (unless (zerop (outline-count outline))
          (add-entry document "Count" :integer (outline-count outline)))
        (when (outline-attributes outline)
          (out-line-end document)
          (add-data document (outline-attributes outline))
          (out-line-end document))))))

(defun write-outlines (backend)
  "The number of the outline dictionary, or NIL."
  (with-backend (document first-outline last-outline) backend
    (unless (zerop first-outline)
      (let ((root (create-object document :other)) (total 0))
        (loop for number = first-outline then (outline-next (outline-of document number))
              until (zerop number)
              do (let ((below (count-open-entries document number))
                       (outline (outline-of document number)))
                   (incf total (if (plusp (outline-count outline)) (1+ below) 1))
                   (setf (outline-parent outline) root)))
        (with-object (document root)
          (with-dictionary (document)
            (add-entries document "Type" :name "Outlines" "First" :reference first-outline
                                  "Last" :reference last-outline "Count" :integer total)))
        (do-objects (number entry document :outline) (write-outline document number))
        root))))
