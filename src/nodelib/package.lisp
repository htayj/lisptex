(defpackage :lisptex.nodelib
  (:use :common-lisp :lisptex.nodes)
  (:local-nicknames (:lua :lisptex.lua) (:tokens :lisptex.tokens)
                    (:pack :lisptex.pack) (:shape :lisptex.shape))
  (:shadow #:step)
  (:export
   #:node-library #:node-library-p #:open-node-library #:close-node-library
   #:library-state #:library-hook #:hook-names #:hook-documentation #:not-wired
   #:wire-packer #:wire-shaper #:wire-interline-glue
   #:library-environment #:library-ini-version-p #:library-fix-node-lists
   #:library-properties-enabled-p #:library-properties-use-metatable-p
   #:node-number #:numbered-node #:register-static-node
   #:push-node #:push-direct #:node-argument #:check-node #:userdata-node-p #:userdata-node
   #:type-error-name #:octets-argument #:raise #:argument-error #:check-integer #:check-number
   #:truncate-to-int #:wrap-halfword
   #:library-function-names))
