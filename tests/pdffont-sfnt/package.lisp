(defpackage #:lisptex.pdffont-sfnt.tests
  (:use #:cl #:parachute #:lisptex.pdffont-sfnt #:lisptex.pdfobj)
  (:shadowing-import-from #:parachute #:of-type)
  (:import-from #:check-it
                #:check-it
                #:def-generator
                #:generator
                #:*num-trials*
                #:*list-size*
                #:*size*
                #:tuple))
