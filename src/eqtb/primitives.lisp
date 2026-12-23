(in-package #:lisptex.eqtb)

(defstruct (primitive (:constructor make-primitive (name command chr origin)))
  (name "" :type string :read-only t)
  (command 0 :type command :read-only t)
  (chr 0 :read-only t)
  (origin :tex :type (member :tex :etex :luatex :core :no) :read-only t))

(defun find-primitive (eqtb name)
  "The primitive called NAME whatever the control sequence now means, or NIL."
  (values (gethash name (%primitives eqtb))))

(defun define-primitive-meaning (eqtb name command chr)
  (let ((location (lookup-cs eqtb name t)))
    (setf (eq-level eqtb location) +level-one+
          (eq-type eqtb location) command
          (equiv eqtb location) chr)
    location))

(defun install-primitive (eqtb name command chr offset origin)
  "Register a primitive. Only :TEX and :CORE ones get a control sequence straight away;
the rest wait for ENABLE-PRIMITIVE. CHR minus OFFSET indexes the names of COMMAND."
  (declare (type eqtb eqtb) (type command command))
  (let* ((name (coerce name '(simple-array character (*))))
         (index (- chr offset))
         (names (or (svref (%primitive-names eqtb) command) #())))
    (setf (gethash name (%primitives eqtb)) (make-primitive name command chr origin))
    (when (>= index (length names))
      (setf names (replace (make-array (1+ index) :initial-element nil) names)))
    (setf (aref names index) name
          (svref (%primitive-names eqtb) command) names
          (svref (%primitive-offsets eqtb) command) offset)
    (when (member origin '(:tex :core))
      (define-primitive-meaning eqtb name command chr))))

(defun enable-primitive (eqtb name &optional (prefix ""))
  "tex.enableprimitives for one name: give PREFIX followed by NAME the primitive meaning
unless it is already defined. Returns its location, or NIL for an unknown primitive."
  (let ((primitive (find-primitive eqtb name)))
    (when primitive
      (let* ((full-name (if (eql (or (mismatch prefix name) (length prefix)) (length prefix))
                            name
                            (concatenate 'string prefix name)))
             (location (lookup-cs eqtb full-name nil)))
        (if (or (= location +undefined-control-sequence+)
                (= (eq-type eqtb location) +undefined-cs-cmd+))
            (define-primitive-meaning eqtb full-name
              (primitive-command primitive) (primitive-chr primitive))
            location)))))

(defun primitive-meaning-p (eqtb name)
  "True when the control sequence NAME still has the meaning of the primitive NAME."
  (let ((primitive (find-primitive eqtb name))
        (location (lookup-cs eqtb name nil)))
    (and primitive
         (= (eq-type eqtb location) (primitive-command primitive))
         (eql (equiv eqtb location) (primitive-chr primitive)))))
