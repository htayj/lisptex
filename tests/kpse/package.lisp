(defpackage #:lisptex.kpse.tests
  (:use #:cl #:lisptex.kpse)
  (:import-from #:parachute
                #:define-test
                #:true
                #:false
                #:is
                #:fail)
  (:import-from #:check-it
                #:check-it
                #:generator
                #:def-generator
                #:def-genex-macro
                #:generate
                #:struct
                #:tuple
                #:guard
                #:chain
                #:elements
                #:*num-trials*
                #:*size*
                #:*list-size*
                #:*recursive-bias-decay*
                #:*bias-sensitivity*))
