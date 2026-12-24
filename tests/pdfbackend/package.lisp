(defpackage :lisptex.pdfbackend.tests
  (:use :common-lisp)
  (:local-nicknames (:p :parachute) (:nodes :lisptex.nodes) (:fonts :lisptex.fonts)
                    (:pack :lisptex.pack) (:shipout :lisptex.shipout) (:pdf :lisptex.pdfobj)
                    (:image :lisptex.pdfimage) (:backend :lisptex.pdfbackend)
                    (:fontlib :lisptex.fontlib) (:lua :lisptex.lua) (:tokens :lisptex.tokens) (:nodelib :lisptex.nodelib)
                    (:st :lisptex.shipout.tests) (:it :lisptex.pdfimage.tests))
  (:import-from :lisptex.nodes.tests
                #:*difference* #:*lua-builders* #:agrees #:batch-generator #:between #:chance #:pick
                #:read-octet-text #:shorter-lists #:simpler-elements #:with-scratch
                #:write-octet-text))
