(in-package :lisptex.pdfbackend)

;;; Objects written by lisptex-pdfimage go into the document through a writer of lisptex-pdfobj
;;; whose sink is the document.

(defclass document-sink (pdf:object-sink)
  ((document :initarg :document :reader sink-document)))

(defmethod pdf:allocate-object-number ((sink document-sink))
  (create-object (sink-document sink) :other))

(defmethod pdf:open-object ((sink document-sink) number level)
  (begin-object (sink-document sink) number (or level +never-in-stream+)))

(defmethod pdf:finish-object ((sink document-sink) number octets)
  (declare (ignore number))
  (out (sink-document sink) octets)
  (end-object (sink-document sink)))

(defmethod pdf:stream-compression-level ((sink document-sink) level)
  (zlib-level (sink-document sink) level))

(defun make-object-writer (document digits)
  (pdf:make-pdf-writer :sink (make-instance 'document-sink :document document)
                       :major-version (document-major-version document)
                       :minor-version (document-minor-version document)
                       :compress-level (document-compress-level document)
                       :decimal-digits digits))
