(in-package #:lisptex.pdfpage.tests)

(p:define-test pdfpage)

(defparameter *trials*
  (parse-integer (or (uiop:getenv "LISPTEX_PDFPAGE_TRIALS") "150")))

(defmacro with-reference (&body body)
  `(if (find-program "luatex")
       (call-with-format (lambda () ,@body))
       (p:skip "reference luatex not on PATH or LISPTEX_TEXBIN" (p:true nil))))

(defun agreement (generator)
  (let* ((c:*num-trials* *trials*)
         (c:*size* 10000000)
         (c:*list-size* 60)
         (*last-difference* nil)
         (passed (c:check-it generator
                             (lambda (tree)
                               (let ((fonts (make-fonts)))
                                 (plan-agrees-p (tree-plan tree fonts) fonts)))
                             :random-state t)))
    (when *last-difference*
      (format t "~&difference after shrinking:~%~s~%" *last-difference*))
    passed))

(p:define-test positioned-material-matches-luatex
  :parent pdfpage
  (with-reference (p:true (agreement (c:generator (document-tree))))))

(p:define-test dense-text-matches-luatex
  :parent pdfpage
  (with-reference (p:true (agreement (c:generator (text-document-tree))))))
