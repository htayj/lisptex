(defpackage :lisptex.nodelib.tests
  (:use :common-lisp :parachute :lisptex.nodelib)
  (:local-nicknames (:lua :lisptex.lua) (:nodes :lisptex.nodes)
                    (:pack :lisptex.pack) (:shape :lisptex.shape) (:fonts :lisptex.fonts)
                    (:hyph :lisptex.hyph))
  (:shadow #:run))
