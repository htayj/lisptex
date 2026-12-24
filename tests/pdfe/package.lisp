(defpackage :lisptex.pdfe.tests
  (:use :common-lisp)
  (:local-nicknames (:p :parachute) (:lua :lisptex.lua) (:pdfe :lisptex.pdfe) (:pdf :lisptex.pdfobj)
                    (:it :lisptex.pdfimage.tests) (:st :lisptex.shipout.tests)
                    (:bt :lisptex.pdfbackend.tests))
  (:import-from :lisptex.nodes.tests #:between #:chance #:pick #:shorter-lists #:with-scratch
                #:read-octet-text))
