(in-package :lisptex.pack.tests)

(defun trials ()
  (parse-integer (or (uiop:getenv "LISPTEX_PACK_TRIALS") "4")))

(defun check-operation (&rest operations)
  (agrees #'cases-agree-p
          (make-instance 'batch-generator
                         :make (lambda () (random-case (apply #'pick operations)))
                         :simplify #'simpler-cases :size 500)
          :trials (trials)))

(p:define-test hpack-agrees-with-luatex (check-operation :hpack))
(p:define-test vpack-agrees-with-luatex (check-operation :vpack))
(p:define-test dimensions-agree-with-luatex (check-operation :dimensions :range))
(p:define-test hboxes-of-the-engine-agree-with-luatex (check-operation :hbox))
(p:define-test vboxes-of-the-engine-agree-with-luatex (check-operation :vbox :vtop))
