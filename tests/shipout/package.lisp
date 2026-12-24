(defpackage :lisptex.shipout.tests
  (:use :common-lisp :lisptex.nodes :lisptex.shipout)
  (:local-nicknames (:p :parachute) (:arith :lisptex.arith) (:fonts :lisptex.fonts)
                    (:pack :lisptex.pack) (:dvi :lisptex.dvi))
  (:import-from :lisptex.nodes.tests
                #:*case-seconds* #:*lua-builders* #:agrees #:batch-generator #:between #:chance
                #:every-case-right-p
                #:lua-tree #:luatex-path #:log-octets #:log-offset #:log-printer #:pick
                #:read-octet-text #:shorter-lists #:simpler-elements #:simpler-integers
                #:with-scratch #:write-octet-text))
