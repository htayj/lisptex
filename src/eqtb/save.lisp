(in-package #:lisptex.eqtb)

(defun ensure-save-room (eqtb)
  "Keep eight free entries above SAVE-PTR, as check_full_save_stack promises its callers."
  (declare (type eqtb eqtb))
  (let ((pointer (%save-ptr eqtb))
        (size (length (%save-types eqtb))))
    (when (> pointer (%max-save-stack eqtb))
      (setf (%max-save-stack eqtb) pointer)
      (when (> pointer (- (%save-size eqtb) 8))
        (error 'capacity-exceeded :name "save size" :size (%save-size eqtb))))
    (when (> (+ pointer 8) size)
      (let ((new (* 2 size)))
        (flet ((grown (vector)
                 (replace (make-array new :element-type (array-element-type vector)) vector)))
          (setf (%save-types eqtb) (grown (%save-types eqtb))
                (%save-levels eqtb) (grown (%save-levels eqtb))
                (%save-values eqtb) (grown (%save-values eqtb))
                (%save-word-types eqtb) (grown (%save-word-types eqtb))
                (%save-word-levels eqtb) (grown (%save-word-levels eqtb))))))))

(defun set-saved-record (eqtb offset type level value)
  "Fill the entry OFFSET places from SAVE-PTR without moving the pointer."
  (declare (type eqtb eqtb) (type fixnum offset))
  (let ((position (+ (%save-ptr eqtb) offset)))
    (setf (aref (%save-types eqtb) position) type
          (aref (%save-levels eqtb) position) level
          (svref (%save-values eqtb) position) value)))

(defun push-saved (eqtb type level value)
  (set-saved-record eqtb 0 type level value)
  (incf (%save-ptr eqtb)))

(defun new-save-level (eqtb group)
  "Begin a group of type GROUP."
  (declare (type eqtb eqtb))
  (ensure-save-room eqtb)
  (push-saved eqtb +saved-line+ 0 (host-line (eqtb-host eqtb)))
  (set-saved-record eqtb 0 +level-boundary+ (%cur-group eqtb) (%cur-boundary eqtb))
  (when (= (%cur-level eqtb) +max-level+)
    (error 'capacity-exceeded :name "grouping levels" :size +max-level+))
  (setf (%cur-boundary eqtb) (%save-ptr eqtb)
        (%cur-group eqtb) group)
  (when (plusp (int-par eqtb +tracing-groups-code+))
    (trace-group eqtb nil))
  (incf (%cur-level eqtb))
  (incf (%save-ptr eqtb))
  (values))

(defun current-group-level (eqtb)
  "\\currentgrouplevel"
  (- (%cur-level eqtb) +level-one+))

(defun current-group-type (eqtb)
  "\\currentgrouptype"
  (%cur-group eqtb))

(defun destroy (eqtb command value)
  (when (and value
             (or (<= +call-cmd+ command +long-outer-call-cmd+)
                 (<= +glue-ref-cmd+ command +box-ref-cmd+)))
    (host-destroy (eqtb-host eqtb) command value)))

(declaim (inline tracing-assigns-p))
(defun tracing-assigns-p (eqtb)
  (plusp (int-par eqtb +tracing-assigns-code+)))

(defun eq-save (eqtb location level)
  (declare (type eqtb eqtb) (type location location) (type level level))
  (ensure-save-room eqtb)
  (cond ((= level +level-zero+)
         (push-saved eqtb +restore-zero+ level location))
        (t
         (let ((pointer (%save-ptr eqtb)))
           (if (word-index-p location)
               (push-saved eqtb +saved-eqtb+ 0 (eq-word eqtb location))
               (progn
                 (setf (aref (%save-word-types eqtb) pointer) (eq-type eqtb location)
                       (aref (%save-word-levels eqtb) pointer) level)
                 (push-saved eqtb +saved-eqtb+ 0 (equiv eqtb location)))))
         (push-saved eqtb +restore-old-value+ level location))))

(defun set-meaning (eqtb location level command value)
  (declare (type eqtb eqtb) (type location location))
  (setf (eq-level eqtb location) level
        (eq-type eqtb location) command
        (equiv eqtb location) value))

(defun eq-define (eqtb location command value)
  "Locally give the entry at LOCATION a command and equivalent."
  (declare (type eqtb eqtb) (type location location) (type command command))
  (let ((trace (tracing-assigns-p eqtb))
        (old-command (eq-type eqtb location))
        (old-value (equiv eqtb location)))
    (cond ((and (= old-command command) (eql old-value value))
           (when trace (trace-location eqtb location "reassigning"))
           (destroy eqtb old-command old-value))
          (t
           (when trace (trace-location eqtb location "changing"))
           (cond ((= (eq-level eqtb location) (%cur-level eqtb))
                  (destroy eqtb old-command old-value))
                 ((> (%cur-level eqtb) +level-one+)
                  (eq-save eqtb location (eq-level eqtb location))))
           (set-meaning eqtb location (%cur-level eqtb) command value)
           (when trace (trace-location eqtb location "into"))))
    (values)))

(defun geq-define (eqtb location command value)
  "Globally give the entry at LOCATION a command and equivalent."
  (declare (type eqtb eqtb) (type location location) (type command command))
  (let ((trace (tracing-assigns-p eqtb)))
    (when trace (trace-location eqtb location "globally changing"))
    (destroy eqtb (eq-type eqtb location) (equiv eqtb location))
    (set-meaning eqtb location +level-one+ command value)
    (when trace (trace-location eqtb location "into"))
    (values)))

(defun eq-word-define (eqtb location value)
  "Locally set the integer or dimension at LOCATION."
  (declare (type eqtb eqtb) (type location location) (type word value))
  (let ((trace (tracing-assigns-p eqtb)))
    (cond ((= (eq-word eqtb location) value)
           (when trace (trace-location eqtb location "reassigning")))
          (t
           (when trace (trace-location eqtb location "changing"))
           (unless (= (eq-word-level eqtb location) (%cur-level eqtb))
             (eq-save eqtb location (eq-word-level eqtb location))
             (setf (eq-word-level eqtb location) (%cur-level eqtb)))
           (setf (eq-word eqtb location) value)
           (when trace (trace-location eqtb location "into"))))
    (values)))

(defun geq-word-define (eqtb location value)
  "Globally set the integer or dimension at LOCATION."
  (declare (type eqtb eqtb) (type location location) (type word value))
  (let ((trace (tracing-assigns-p eqtb)))
    (when trace (trace-location eqtb location "globally changing"))
    (setf (eq-word eqtb location) value
          (eq-word-level eqtb location) +level-one+)
    (when trace (trace-location eqtb location "into"))
    (values)))

(defun assign (eqtb location command value globalp)
  (if globalp
      (geq-define eqtb location command value)
      (eq-define eqtb location command value)))

(defun assign-word (eqtb location value globalp)
  (if globalp
      (geq-word-define eqtb location value)
      (eq-word-define eqtb location value)))

(defun resolve-global (eqtb globalp)
  "Whether an assignment with or without \\global is global once \\globaldefs has its say."
  (declare (type eqtb eqtb))
  (let ((global-defs (int-par eqtb +global-defs-code+)))
    (flet ((overridden (text result)
             (when (> (int-par eqtb +tracing-commands-code+) 1)
               (with-diagnostic (stream eqtb :fresh-line t)
                 (write-string text stream)))
             result))
      (cond ((and (minusp global-defs) globalp) (overridden "{\\global canceled}" nil))
            ((and (plusp global-defs) (not globalp)) (overridden "{\\global enforced}" t))
            (t (and globalp t))))))

(defun save-for-after (eqtb token)
  "\\aftergroup: hold TOKEN until the current group ends. Ignored outside all groups."
  (declare (type eqtb eqtb))
  (when (> (%cur-level eqtb) +level-one+)
    (ensure-save-room eqtb)
    (push-saved eqtb +insert-token+ +level-zero+ token))
  (values))

(defun restore-equivalent (eqtb location command level value trace)
  (declare (type eqtb eqtb) (type location location))
  (cond ((= (eq-level eqtb location) +level-one+)
         (destroy eqtb command value)
         (when trace (trace-location eqtb location "retaining")))
        (t
         (destroy eqtb (eq-type eqtb location) (equiv eqtb location))
         (set-meaning eqtb location level command value)
         (when trace (trace-location eqtb location "restoring")))))

(defun restore-word (eqtb location level value trace)
  (declare (type eqtb eqtb) (type location location))
  (cond ((= (eq-word-level eqtb location) +level-one+)
         (when trace (trace-location eqtb location "retaining")))
        (t
         (setf (eq-word eqtb location) value
               (eq-word-level eqtb location) level)
         (when trace (trace-location eqtb location "restoring")))))

(defun restore-saved (eqtb trace)
  "Pop entries down to the boundary of the current group."
  (declare (type eqtb eqtb))
  (let ((more-tokens nil))
    (loop
      (decf (%save-ptr eqtb))
      (let ((type (saved-type eqtb 0))
            (level (saved-level eqtb 0))
            (value (saved-value eqtb 0)))
        (cond
          ((= type +level-boundary+)
           (return))
          ((= type +insert-token+)
           (setf (svref (%save-values eqtb) (%save-ptr eqtb)) 0)
           (host-reinsert-token (eqtb-host eqtb) value more-tokens)
           (setf more-tokens t))
          ((= type +restore-zero+)
           (restore-equivalent eqtb value +undefined-cs-cmd+ +level-zero+ nil trace))
          (t
           (decf (%save-ptr eqtb))
           (let* ((pointer (%save-ptr eqtb))
                  (old (svref (%save-values eqtb) pointer)))
             (setf (svref (%save-values eqtb) pointer) 0)
             (if (word-index-p value)
                 (restore-word eqtb value level old trace)
                 (restore-equivalent eqtb value
                                     (aref (%save-word-types eqtb) pointer)
                                     (aref (%save-word-levels eqtb) pointer)
                                     old trace)))))))))

(defun unsave (eqtb)
  "End the current group: undo its local assignments and reinsert its \\aftergroup tokens."
  (declare (type eqtb eqtb))
  (restore-character-codes eqtb (%cur-level eqtb))
  (when (<= (%cur-level eqtb) +level-one+)
    (error 'confusion :place "curlevel"))
  (let ((trace (plusp (int-par eqtb +tracing-restores-code+))))
    (decf (%cur-level eqtb))
    (restore-saved eqtb trace))
  (when (plusp (int-par eqtb +tracing-groups-code+))
    (trace-group eqtb t))
  (host-group-ending (eqtb-host eqtb) eqtb)
  (setf (%cur-group eqtb) (saved-level eqtb 0)
        (%cur-boundary eqtb) (saved-value eqtb 0))
  (decf (%save-ptr eqtb))
  (values))
