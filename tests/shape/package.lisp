(defpackage :lisptex.shape.tests
  (:use :common-lisp :lisptex.nodes :lisptex.shape)
  (:import-from :lisptex.nodes.tests
                #:batch-generator #:agrees #:every-case-right-p #:holds-p #:*difference*
                #:shorter-lists #:simpler-elements #:simpler-integers
                #:pick #:chance #:between
                #:with-scratch #:write-octet-text #:read-octet-text #:luatex-path #:lua-string)
  (:local-nicknames (:p :parachute) (:c :check-it) (:fonts :lisptex.fonts) (:hyph :lisptex.hyph)))
(in-package :lisptex.shape.tests)

(defun trials ()
  (parse-integer (or (uiop:getenv "LISPTEX_SHAPE_TRIALS") "20")))

(defun pick-from (sequence)
  (elt sequence (random (length sequence))))
