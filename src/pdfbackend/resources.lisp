(in-package :lisptex.pdfbackend)

(defstruct (resources (:constructor make-resources (number)))
  "What a page or form uses: the number of its resource dictionary, and for each type the objects
in order of first use."
  (number 0 :type fixnum)
  (lists '() :type list))

(defun resource-list (resources type)
  (reverse (getf (resources-lists resources) type)))

(defun add-resource (document resources type number)
  "TYPE :DESTINATION also takes structure destinations, and :LINK objects of any type."
  (unless (member number (getf (resources-lists resources) type))
    (push number (getf (resources-lists resources) type))
    (when (eq type (entry-type (entry document number))) (schedule document number))))
