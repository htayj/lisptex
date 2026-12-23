(defpackage :lisptex.arith
  (:use :cl)
  (:export #:scaled #:+unity+ #:+two+ #:+max-dimen+ #:+infinity+ #:+inf-bad+
           #:*arith-error* #:with-arith-error
           #:half #:round-decimals #:print-scaled #:format-scaled
           #:mult-and-add #:nx-plus-y #:mult-integers
           #:x-over-n #:xn-over-d #:round-xn-over-d #:badness
           #:divide-scaled #:divide-scaled-n #:ext-xn-over-d
           #:divide-scaled-error #:divide-scaled-error-divisor
           #:random-generator #:make-random-generator #:random-generator-seed
           #:set-random-seed #:initialize-randoms #:clock-random-seed
           #:uniform-deviate #:normal-deviate
           #:add-or-sub #:quotient #:fract
           #:dimension-unit #:unit-conversion #:convert-units #:attach-fraction
           #:scale-internal-dimension #:finish-dimension #:dimension
           #:glue-ratio #:glue-order #:make-glue-ratio #:scale-glue #:vet-glue
           #:print-glue #:format-glue-set))
