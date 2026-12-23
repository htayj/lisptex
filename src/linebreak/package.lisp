(defpackage :lisptex.linebreak
  (:use :common-lisp :lisptex.nodes)
  (:local-nicknames (:arith :lisptex.arith))
  (:export
   #:linebreak-error #:infinite-shrinkage

   #:char-dimensions #:font-quad #:char-protrusion #:char-expansion-factor #:font-expansion
   #:+left-side+ #:+right-side+
   #:char-pw #:char-stretch #:char-shrink #:kern-stretch #:kern-shrink #:substitute-font
   #:pack-width

   #:parameters #:make-parameters #:copy-parameters
   #:parameters-fonts #:parameters-pardir #:parameters-pretolerance #:parameters-tolerance
   #:parameters-tracing-paragraphs #:parameters-printer
   #:parameters-emergency-stretch #:parameters-looseness #:parameters-adjust-spacing
   #:parameters-par-shape #:parameters-adj-demerits #:parameters-protrude-chars
   #:parameters-line-penalty #:parameters-last-line-fit #:parameters-double-hyphen-demerits
   #:parameters-final-hyphen-demerits #:parameters-hang-indent #:parameters-hsize
   #:parameters-hang-after #:parameters-left-skip #:parameters-right-skip
   #:parameters-inter-line-penalties #:parameters-inter-line-penalty
   #:parameters-club-penalty #:parameters-club-penalties #:parameters-widow-penalties
   #:parameters-widow-penalty #:parameters-broken-penalty
   #:parameters-shape-mode #:parameters-shape-hsize #:parameters-math-skip-mode
   #:parameters-break-after-dir-mode #:parameters-prev-graf #:parameters-last-line-fill
   #:parameters-directions #:parameters-level

   #:pack-line #:append-box #:append-nodes #:break-filter
   #:+exactly+ #:+additional+ #:+cal-expand-ratio+ #:+subst-ex-font+
   #:simple-builder #:builder-list #:builder-prev-depth #:builder-baseline-skip
   #:builder-line-skip #:builder-line-skip-limit #:builder-adjust-spacing
   #:builder-glyph-dimensions #:builder-math-skip-mode #:builder-overfull-rule
   #:builder-hfuzz #:builder-hbadness #:builder-fonts #:builder-last-badness
   #:hpack

   #:find-protchar-left #:find-protchar-right
   #:put-new-line

   #:line-break #:add-paragraph-end
   #:result #:result-demerits #:result-looseness #:result-prev-graf #:result-directions
   #:result-last-box))
