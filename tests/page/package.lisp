(defpackage :lisptex.page.tests
  (:use :common-lisp :lisptex.nodes :lisptex.page)
  (:local-nicknames (:p :parachute) (:arith :lisptex.arith) (:pack :lisptex.pack)
                    (:c :check-it))
  (:import-from :lisptex.nodes.tests
                #:*case-seconds* #:agrees #:batch-generator #:between #:chance #:every-case-right-p
                #:log-octets #:log-offset #:log-printer #:luatex-path #:pick
                #:read-octet-text #:shorter-lists #:simpler-elements #:simpler-integers
                #:with-deadline #:with-scratch #:write-octet-text))
