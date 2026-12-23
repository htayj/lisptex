(defpackage #:lisptex.eqtb.tests
  (:use #:cl #:lisptex.eqtb)
  (:import-from #:lisptex.arith #:+unity+)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail #:skip)
  (:import-from #:check-it #:generator #:def-generator #:tuple
                #:*num-trials* #:*size*))

(in-package #:lisptex.eqtb.tests)

(defclass recording-host (host)
  ((diagnostics :initform '() :accessor diagnostics)
   (batches :initform '() :accessor batches)
   (destroyed :initform '() :accessor destroyed)
   (line :initform 0 :accessor line)))

(defstruct glue (width 0) (stretch 0) (stretch-order :normal) (shrink 0) (shrink-order :normal))
(defstruct tokens (text "") (protected nil))

(defmethod host-diagnostic ((host recording-host) text fresh-line-p)
  (declare (ignore fresh-line-p))
  (push text (diagnostics host)))

(defmethod host-line ((host recording-host)) (line host))

(defmethod host-reinsert-token ((host recording-host) token more-p)
  (if more-p
      (push token (first (batches host)))
      (push (list token) (batches host))))

(defmethod host-destroy ((host recording-host) command value)
  (declare (ignore command))
  (push value (destroyed host)))

(defmethod host-print-token-list ((host recording-host) (value tokens) limit stream)
  (declare (ignore limit))
  (write-string (tokens-text value) stream))

(defmethod host-print-glue ((host recording-host) (value glue) unit stream)
  (print-spec (glue-width value) (glue-stretch value) (glue-stretch-order value)
              (glue-shrink value) (glue-shrink-order value) unit stream))

(defmethod host-protected-macro-p ((host recording-host) (value tokens))
  (tokens-protected value))

(defmethod host-print-shape ((host recording-host) location (value vector) stream)
  (if (= location +par-shape-loc+)
      (format stream "~D" (aref value 0))
      (format stream "~D ~D~:[~;\\ETC.~]" (aref value 0) (aref value 1) (> (aref value 0) 1))))

(defun fresh-eqtb ()
  (make-eqtb :host (make-instance 'recording-host) :zero-glue (make-glue)))

(defun transcript (eqtb)
  (reverse (diagnostics (eqtb-host eqtb))))

(defmacro check-property (generator predicate &key (trials 200))
  `(let ((*num-trials* ,trials)
         ;; check-it clips bounded integers to *SIZE*.
         (*size* #x110000))
     (true (check-it:check-it ,generator ,predicate))))
