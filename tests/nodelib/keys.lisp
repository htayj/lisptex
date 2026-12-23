(in-package :lisptex.nodelib.tests)

(defparameter *key-listing*
  "(function(t) local out = {} for name in pairs(t) do out[#out + 1] = tostring(name) end ~
   table.sort(out) return table.concat(out, ' ') end)(~a)")

(defun expression-source (text)
  (format nil "expression([==[~a]==])" text))

(defun reference-keys (table)
  (let ((line (first (reference-transcript
                      (expression-source (format nil *key-listing* table))))))
    (uiop:split-string (string-trim "\"" (subseq line (+ 4 (search " -> " line :from-end t)))))))

(define-test function-names-are-luatex-s
  :parent lisptex-nodelib-suite
  (with-bench
    (loop for (text table) in '(("node" :node) ("node.direct" :direct))
          for reference = (reference-keys text)
          for subject = (library-function-names table)
          do (format t "~&~a: luatex has ~d names, missing here: ~:[none~;~:*~{~a~^ ~}~], ~
                      not in luatex: ~:[none~;~:*~{~a~^ ~}~]~%"
                     text (length reference)
                     (set-difference reference subject :test #'string=)
                     (set-difference subject reference :test #'string=))
             (is equal reference subject))))
