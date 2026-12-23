(in-package :lisptex.harness)

(defvar *reference* nil "Engine used by PARITY-P; NIL selects REFERENCE-ENGINE.")
(defvar *subject* nil "Engine used by PARITY-P; NIL selects SUBJECT-ENGINE.")

(defvar *last-divergence* nil
  "The most recent failing (SOURCE . COMPARISON) seen by PARITY-P.
After CHECK-IT has shrunk a failure this is the smallest counterexample.")

(defun parity-p (source &rest options)
  "True if both engines agree on SOURCE; a predicate for use inside CHECK-IT:CHECK-IT."
  (let ((comparison (apply #'compare source
                           (append options
                                   (list :reference (or *reference* (reference-engine))
                                         :subject (or *subject* (subject-engine)))))))
    (or (clean-p comparison)
        (progn (setf *last-divergence* (cons source comparison))
               nil))))

(defun check-parity (generator render &rest options
                     &key (trials 100) (stream *standard-output*) &allow-other-keys)
  "Check PARITY-P of RENDER applied to TRIALS values of the check-it GENERATOR.
On failure print the shrunk source with its diff. Return true if every trial agreed."
  (let* ((options (uiop:remove-plist-keys '(:trials :stream) options))
         (*last-divergence* nil)
         (check-it:*num-trials* trials)
         (passed (let ((check-it:*check-it-output* (make-broadcast-stream)))
                   (check-it:check-it generator
                                      (lambda (value)
                                        (apply #'parity-p (funcall render value) options))))))
    (cond (passed t)
          (*last-divergence*
           (destructuring-bind (source . comparison) *last-divergence*
             (format stream "~&counterexample:~%~A~&" (source-text source))
             (report-comparison comparison :stream stream))
           nil)
          (t (error "the property failed without producing a comparison")))))
