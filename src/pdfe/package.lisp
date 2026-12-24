(defpackage :lisptex.pdfe
  (:use :common-lisp)
  (:local-nicknames (:lua :lisptex.lua) (:pdf :lisptex.pdfobj))
  (:import-from :lisptex.nodelib #:raise #:argument-error #:check-integer #:type-error-name)
  (:export
   #:pdfe-library #:open-pdfe-library #:library-state #:library-function-names
   #:scanner-method-names))
