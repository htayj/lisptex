(defpackage :lisptex.arith
  (:use :cl)
  (:export #:scaled #:+unity+ #:+two+ #:+max-dimen+ #:+infinity+ #:+inf-bad+
           #:*arith-error* #:with-arith-error
           #:half #:round-decimals #:print-scaled #:format-scaled
           #:mult-and-add #:nx-plus-y #:mult-integers
           #:x-over-n #:xn-over-d #:round-xn-over-d #:badness
           #:add-or-sub #:quotient #:fract
           #:dimension-unit #:unit-conversion #:convert-units #:attach-fraction
           #:scale-internal-dimension #:finish-dimension #:dimension
           #:glue-ratio #:glue-order #:make-glue-ratio #:scale-glue #:vet-glue
           #:print-glue #:format-glue-set))
