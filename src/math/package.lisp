(defpackage :lisptex.math
  (:use :common-lisp :lisptex.nodes)
  (:local-nicknames (:arith :lisptex.arith) (:fonts :lisptex.fonts) (:pack :lisptex.pack))
  (:export
   #:math-error #:math-fatal-error #:math-error-message #:math-error-help

   #:find-font #:font-skew-char #:font-label #:font-at-size #:font-parameter-count
   #:font-parameter #:font-math-constant-count #:font-math-constant #:font-old-math-p
   #:char-present-p #:char-metrics #:char-vertical-italic #:char-top-accent #:char-tag
   #:char-successor #:char-variants #:char-has-kerns-p #:char-has-ligatures-p #:char-kern
   #:char-ligature #:char-math-kerns
   #:part #:make-part #:part-glyph #:part-start #:part-end #:part-advance #:part-extender
   #:table-font #:make-table-font #:table-font-name #:table-font-size
   #:font-set #:add-font

   #:+display-style+ #:+cramped-display-style+ #:+text-style+ #:+cramped-text-style+
   #:+script-style+ #:+cramped-script-style+ #:+script-script-style+
   #:+cramped-script-script-style+ #:+text-size+ #:+script-size+ #:+script-script-size+
   #:style-name #:style-size #:cramped-style #:sub-style #:sup-style #:num-style #:denom-style

   #:+undefined-math-parameter+ #:+thin-mu-skip-code+ #:+med-mu-skip-code+
   #:+thick-mu-skip-code+
   #:math-parameter-keys #:math-parameter-name #:math-parameter-code #:spacing-parameter
   #:math-constant-names #:math-constant-code

   #:math-state #:make-math-state #:math-state-packer #:math-state-fonts
   #:math-parameter #:family-font #:fixup-math-parameters #:initialize-math-spacing
   #:finalize-math-parameters
   #:math-state-thin-mu-skip #:math-state-med-mu-skip #:math-state-thick-mu-skip
   #:math-state-delimiter-factor #:math-state-delimiter-shortfall
   #:math-state-null-delimiter-space #:math-state-script-space #:math-state-direction
   #:math-state-bin-op-penalty #:math-state-rel-penalty #:math-state-pre-bin-op-penalty
   #:math-state-pre-rel-penalty #:math-state-italics-mode #:math-state-scripts-mode
   #:math-state-nolimits-mode #:math-state-delimiters-mode #:math-state-rules-mode
   #:math-state-rules-fam #:math-state-rule-thickness-mode #:math-state-script-box-mode
   #:math-state-script-char-mode #:math-state-penalties-mode #:math-state-defaults-mode
   #:math-state-flatten-mode #:math-state-old-math #:math-state-disable-lig
   #:math-state-disable-kern #:math-state-surround #:math-state-surround-mode
   #:math-state-surround-skip
   #:math-state-error-hook #:math-state-char-warning #:math-state-letter-p
   #:math-state-make-extensible-hook #:math-state-mlist-to-hlist-hook

   #:mlist-to-hlist #:run-mlist-to-hlist #:make-extensible #:extensible-parts #:inline-math #:surround-node
   #:flattened-kernel-p))
