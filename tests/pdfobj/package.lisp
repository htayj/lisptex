(defpackage #:lisptex.pdfobj.tests
  (:use #:cl #:lisptex.pdfobj)
  (:import-from #:parachute
                #:define-test
                #:is
                #:isnt
                #:true
                #:false
                #:fail
                #:test)
  (:import-from #:check-it
                #:check-it
                #:generator
                #:def-generator
                #:generate
                #:tuple
                #:chain
                #:*num-trials*
                #:*size*
                #:*list-size*
                #:*recursive-bias-decay*
                #:*bias-sensitivity*))
