(in-package :lisptex.pdfbackend)

;;; pdfthread.c. The data of a thread object is its first bead; beads form a ring.

(defstruct (bead (:constructor make-bead (page mark attributes)))
  (page 0 :type fixnum)
  (mark nil :type mark)
  (attributes nil :type (or null string))
  (rectangle 0 :type fixnum)
  (previous 0 :type fixnum)
  (next 0 :type fixnum))

(defun bead-of (document number) (entry-data (entry document number)))

(defun thread-object (backend node)
  (get-object (pdf-backend-document backend) :thread
              (identifier backend (nodes:thread-target node) (plusp (nodes:thread-named node)))))

(defun append-bead (backend shipper mark attributes)
  (forbid-in-form shipper "threads")
  (with-backend (document resources last-page) backend
    (let* ((thread (entry document (thread-object backend (mark-node mark))))
           (bead (make-bead last-page mark (and attributes (text-of backend attributes))))
           (number (create-object document :other)))
      (setf (entry-data (entry document number)) bead)
      (if (null (entry-data thread))
          (setf (entry-data thread) number
                (bead-next bead) number
                (bead-previous bead) number)
          (let* ((first (bead-of document (entry-data thread)))
                 (last (bead-of document (bead-previous first))))
            (setf (bead-previous bead) (bead-previous first)
                  (bead-next bead) (entry-data thread)
                  (bead-previous first) number
                  (bead-next last) number)))
      (add-resource document resources :bead number))))

(defun place-thread (backend shipper node box h v)
  (unless (shipper-doing-leaders shipper)
    (let ((mark (make-mark node :margin (parameter-of backend :thread-margin))))
      (set-rectangle backend shipper mark box h v)
      (append-bead backend shipper mark (nodes:thread-attributes node)))))

(defun start-thread ()
  "LuaTeX 1.22.0 lacks an output function for startthread, so no thread is ever running."
  (fail "pdf backend" "no output function for whatsit pdf_start_thread"))

(defun end-thread (shipper)
  (unless (zerop (shipper-depth shipper))
    (fail "pdf backend"
          "'endthread' ended up in different nesting level than 'startthread'")))

(defun write-bead-rectangles (backend)
  (with-backend (document resources) backend
    (dolist (number (resource-list resources :bead))
      (let ((bead (bead-of document number)))
        (setf (bead-rectangle bead)
              (with-new-object (document)
                (with-array (document) (add-rectangle backend (bead-mark bead)))))))))

(defun write-thread-information (backend thread attributes)
  (with-backend (document) backend
    (cond (attributes
           (out document attributes)
           (out-line-end document))
          (t
           (add-name document "I")
           (with-dictionary (document)
             (add-name document "Title")
             (out document (format nil "(~a)" (entry-key (entry document thread)))))))))

(defun write-missing-thread (backend shipper thread)
  "A thread that is referred to but has no beads gets one that covers the last page."
  (with-backend (document last-page) backend
    (let ((key (entry-key (entry document thread)))
          (bead (create-object document :other))
          (host (backend-host backend)))
      (warn-user backend "unknown thread destination ~:[num '~d'~;name '~a'~]" (stringp key) key)
      (with-object (document bead)
        (with-dictionary (document)
          (add-entries document "T" :reference thread "V" :reference bead "N" :reference bead
                                "P" :reference last-page)
          (add-name document "R")
          (with-array (document)
            (add-integer document 0)
            (add-integer document 0)
            (add-lengths backend (parameter host :page-width) (parameter host :page-height)))))
      (with-object (document thread)
        (with-dictionary (document)
          (write-thread-information backend thread nil)
          (add-entry document "F" :reference bead))))
    shipper))

(defun ring-of-beads (document first)
  (loop for number = first then (bead-next (bead-of document number))
        collect number
        until (= (bead-next (bead-of document number)) first)))

(defun write-thread (backend shipper thread)
  (with-backend (document) backend
    (let ((first (entry-data (entry document thread))))
      (if (null first)
          (write-missing-thread backend shipper thread)
          (let ((ring (ring-of-beads document first)))
            (with-object (document thread)
              (with-dictionary (document)
                (write-thread-information
                 backend thread
                 (loop for number in (reverse ring)
                       for attributes = (bead-attributes (bead-of document number))
                       when attributes return attributes))
                (add-entry document "F" :reference first)))
            (dolist (number ring)
              (let ((bead (bead-of document number)))
                (with-object (document number)
                  (with-dictionary (document)
                    (when (= number first) (add-entry document "T" :reference thread))
                    (add-entries document "V" :reference (bead-previous bead)
                                          "N" :reference (bead-next bead)
                                          "P" :reference (bead-page bead)
                                          "R" :reference (bead-rectangle bead)))))))))))

(defun write-threads (backend shipper)
  "The number of the thread array, or NIL."
  (with-backend (document) backend
    (unless (zerop (head document :thread))
      (prog1 (with-new-object (document)
               (with-array (document)
                 (do-objects (number entry document :thread) (add-reference document number))))
        (do-objects (number entry document :thread) (write-thread backend shipper number))))))
