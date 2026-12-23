(defpackage #:lisptex.print.tests
  (:use #:cl #:lisptex.print)
  (:import-from #:lisptex.tokens #:octets #:octet #:string-to-octets #:octets-to-string)
  (:import-from #:parachute #:define-test #:is #:true #:false #:skip)
  (:import-from #:check-it #:check-it #:generator #:tuple))

(in-package #:lisptex.print.tests)
