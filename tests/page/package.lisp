(defpackage :lisptex.page.tests
  (:use :common-lisp :lisptex.nodes :lisptex.page)
  (:local-nicknames (:p :parachute) (:arith :lisptex.arith) (:pack :lisptex.pack)
                    (:c :check-it))
  (:import-from :lisptex.nodes.tests
                #:*difference* #:agrees #:batch-generator #:batch-simplify #:between #:chance #:holds-p
                #:log-octets #:log-offset #:log-printer #:luatex-path #:pick
                #:read-octet-text #:shorter-lists #:simpler-elements #:simpler-integers
                #:with-scratch #:write-octet-text))
