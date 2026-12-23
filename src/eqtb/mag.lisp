(in-package #:lisptex.eqtb)

(defconstant +one-hundred-inch+ 473628672)

(defun prepare-magnification (eqtb)
  "Freeze \\mag before it is used: the first value wins for the rest of the job and
fixes TRUE-INCH."
  (declare (type eqtb eqtb))
  (flet ((mag () (int-par eqtb +mag-code+))
         (correct (value message n help)
           (host-error (eqtb-host eqtb) (format nil "~A (~D)" message n) help)
           (geq-word-define eqtb (+ +int-base+ +mag-code+) value)))
    (let ((frozen (%mag-set eqtb)))
      (when (and (plusp frozen) (/= (mag) frozen))
        (correct frozen
                 (format nil "Incompatible magnification (~D);~% the previous value will be retained"
                         (mag))
                 frozen
                 '("I can handle only one magnification ratio per job. So I've"
                   "reverted to the magnification you used earlier on this run.")))
      (unless (<= 1 (mag) 32768)
        (correct 1000 "Illegal magnification has been changed to 1000" (mag)
                 '("The magnification ratio must be between 1 and 32768.")))
      (when (zerop frozen)
        (setf (%true-inch eqtb)
              (if (= (mag) 1000)
                  +one-inch+
                  (values (xn-over-d +one-hundred-inch+ 10 (mag))))))
      (setf (%mag-set eqtb) (mag))
      (values))))
