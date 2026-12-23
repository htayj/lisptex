(in-package :lisptex.pdfbackend)

;;; lisptex-pdfimage writes into a PDF-WRITER of lisptex-pdfobj and remembers numbers of objects it
;;; copied into it, so one such writer lives as long as the document. Its object numbers are kept
;;; equal to the document's, and what it writes is moved into the document after each call.

(defstruct (mirror (:constructor make-mirror (writer &aux (taken (written-size writer)))))
  (writer nil :type pdf:pdf-writer)
  (taken 0 :type fixnum))

(defun written-size (writer)
  (pdf::byte-buffer-length (pdf::pdf-writer-output-buf writer)))

(defun written-octets (writer start end)
  (subseq (pdf::byte-buffer-data (pdf::pdf-writer-output-buf writer)) start end))

(defun written-objects (writer first-offset)
  "The numbers and offsets of the objects written from FIRST-OFFSET on, in order."
  (sort (loop for entry across (pdf::pdf-writer-obj-table writer)
              for number from 0
              when (and (eq (pdf::writer-obj-entry-state entry) :uncompressed)
                        (>= (pdf::writer-obj-entry-offset entry) first-offset))
                collect (cons number (pdf::writer-obj-entry-offset entry)))
        #'< :key #'cdr))

(defun find-stream-data (octets)
  "Where the data of a stream object starts, or NIL if OCTETS are another object."
  (let ((marker (load-time-value (string-octets (format nil ">>~%stream~%"))))
        (end (load-time-value (string-octets (format nil "~%endstream")))))
    (and (>= (length octets) (length end))
         (null (mismatch end octets :start2 (- (length octets) (length end))))
         (+ (search marker octets) (length marker)))))

(defun take-stream (document number octets data-start)
  "The length is padded as LuaTeX pads it."
  (let* ((head (octets-string (subseq octets 0 data-start)))
         (key (search "/Length " head :from-end t))
         (length (parse-integer head :start (+ key 8) :junk-allowed t)))
    (with-object (document number +never-in-stream+)
      (out document (subseq head 0 key))
      (out document (format nil "/Length ~14a~%stream~%" (format nil "~d >>" length)))
      (out document (subseq octets data-start)))))

(defun take-object (document number octets)
  (let ((data-start (find-stream-data octets)))
    (if data-start
        (take-stream document number octets data-start)
        (with-object (document number) (out document octets)))))

(defun call-with-mirror (document mirror function)
  (let ((writer (mirror-writer mirror)))
    (loop while (< (pdf:pdf-new-objnum writer) (object-count document)))
    (multiple-value-prog1 (funcall function writer)
      (loop repeat (- (1- (length (pdf::pdf-writer-obj-table writer))) (object-count document))
            do (create-object document :other))
      (let ((objects (written-objects writer (mirror-taken mirror))) (size (written-size writer)))
        (loop for ((number . offset) . more) on objects
              for start = (+ offset (length (format nil "~d 0 obj~%" number)))
              for end = (- (if more (cdr (first more)) size) (length (format nil "~%endobj~%")))
              do (take-object document number (written-octets writer start end)))
        (setf (mirror-taken mirror) size)))))
