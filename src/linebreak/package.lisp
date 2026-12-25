(defpackage :lisptex.linebreak
  (:use :common-lisp :lisptex.nodes)
  (:local-nicknames (:arith :lisptex.arith) (:pack :lisptex.pack))
  (:export
   #:linebreak-error #:linebreak-error-module #:linebreak-error-message #:infinite-shrinkage

   #:pack-width

   #:parameters #:make-parameters #:copy-parameters
   #:parameters-pardir #:parameters-pretolerance #:parameters-tolerance
   #:parameters-tracing-paragraphs #:parameters-printer
   #:parameters-emergency-stretch #:parameters-looseness #:parameters-adjust-spacing
   #:parameters-par-shape #:parameters-adj-demerits #:parameters-protrude-chars
   #:parameters-line-penalty #:parameters-last-line-fit #:parameters-double-hyphen-demerits
   #:parameters-final-hyphen-demerits #:parameters-hang-indent #:parameters-hsize
   #:parameters-hang-after #:parameters-left-skip #:parameters-right-skip
   #:parameters-inter-line-penalties #:parameters-inter-line-penalty
   #:parameters-club-penalty #:parameters-club-penalties #:parameters-widow-penalties
   #:parameters-widow-penalty #:parameters-broken-penalty
   #:parameters-shape-mode #:parameters-shape-hsize
   #:parameters-break-after-dir-mode #:parameters-prev-graf #:parameters-last-line-fill
   #:parameters-directions #:parameters-level

   #:builder-packer #:pack-line #:append-box #:append-nodes #:break-filter
   #:vlist-builder #:builder-list #:builder-prev-depth #:builder-baseline-skip
   #:builder-line-skip #:builder-line-skip-limit

   #:find-protchar-left #:find-protchar-right #:cp-skipable-p

   #:line-break #:add-paragraph-end
   #:result #:result-demerits #:result-looseness #:result-prev-graf #:result-directions
   #:result-last-box))
