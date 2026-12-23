(in-package :lisptex.pdfbackend)

(defconstant +page-action+ 0)
(defconstant +goto-action+ 1)
(defconstant +thread-action+ 2)
(defconstant +user-action+ 3)

(defun user-action-p (action) (= (nodes:action-kind action) +user-action+))

(defun identifier (backend target named)
  "What an object is found by: a number, or the text of the tokens TARGET if it is NAMED."
  (if named (text-of backend target) target))

(defun named-target-p (action) (logtest 1 (nodes:action-named action)))
(defun named-structure-p (action) (logtest 2 (nodes:action-named action)))

(defun write-file-target (backend action)
  (with-backend (document) backend
    (add-name document "F")
    (out document (format nil " ~a " (string-token (text-of backend (nodes:action-file action)))))
    (unless (zerop (nodes:action-new-window action))
      (add-entry document "NewWindow" :boolean (= (nodes:action-new-window action) 1)))))

(defun write-page-action (backend action)
  (with-backend (document) backend
    (add-entry document "S" :name "GoTo")
    (add-name document "D")
    (with-array (document)
      (let ((page (nodes:action-target action)))
        (if (nodes:action-file action)
            (out-integer document (1- page))
            (add-reference document (get-object document :page page))))
      (out document " ")
      (out document (text-of backend (nodes:action-tokens action))))))

(defun write-target (backend action type)
  "The /D entry for a destination or thread of this file."
  (with-backend (document) backend
    (let* ((name (identifier backend (nodes:action-target action) (named-target-p action)))
           (number (get-object document type name)))
      (if (stringp name)
          (add-entry document "D" :string name)
          (add-entry document "D" :reference number)))))

(defun write-goto-action (backend action)
  (with-backend (document) backend
    (add-entry document "S" :name (if (nodes:action-file action) "GoToR" "GoTo"))
    (cond ((null (nodes:action-file action)) (write-target backend action :destination))
          ((named-target-p action)
           (add-entry document "D" :string (text-of backend (nodes:action-target action))))
          (t (fail "pdf backend" "'goto' option cannot be used with both 'file' and 'num'")))))

(defun structure-target (action)
  (let ((target (nodes:action-structure action))) (if (eql target 0) nil target)))

(defun write-structure-target (backend action)
  (with-backend (document) backend
    (let ((target (structure-target action)))
      (cond ((nodes:action-file action)
             (add-name document "SD")
             (add-tokens backend target))
            (t (add-entry document "SD" :reference
                          (get-object document :structure-destination
                                      (identifier backend target (named-structure-p action)))))))))

(defun write-action (backend action)
  (with-backend (document) backend
    (cond ((user-action-p action)
           (out-line-end document)
           (add-tokens backend (nodes:action-tokens action))
           (out-line-end document))
          (t
           (with-dictionary (document)
             (when (nodes:action-file action) (write-file-target backend action))
             (ecase (nodes:action-kind action)
               (#.+page-action+ (write-page-action backend action))
               (#.+goto-action+ (write-goto-action backend action))
               (#.+thread-action+
                (add-entry document "S" :name "Thread")
                (unless (nodes:action-file action) (write-target backend action :thread))))
             (when (structure-target action) (write-structure-target backend action)))))))
