(defpackage :lisptex.shape
  (:use :common-lisp :lisptex.nodes)
  (:local-nicknames (:fonts :lisptex.fonts) (:hyph :lisptex.hyph))
  (:export
   #:shaper #:make-shaper #:shaper-p
   #:shaper-find-font #:shaper-hyphen-char #:shaper-languages
   #:shaper-hyphen-penalty #:shaper-ex-hyphen-penalty #:shaper-automatic-hyphen-penalty
   #:shaper-exception-penalty #:shaper-hyphen-penalty-mode
   #:shaper-ex-hyphen-char #:shaper-automatic-hyphen-mode #:shaper-compound-hyphen-mode
   #:shaper-hyphenation-bounds #:shaper-first-valid-language
   #:shaper-discretionary-ligature-mode #:shaper-origin

   #:+discretionary-disc+ #:+explicit-disc+ #:+automatic-disc+ #:+syllable-disc+
   #:+init-disc+ #:+select-disc+
   #:+cancel-boundary+ #:+user-boundary+ #:+protrusion-boundary+ #:+word-boundary+
   #:+font-kern+ #:+explicit-kern+ #:+accent-kern+ #:+italic-kern+

   #:shape-error
   #:hyphenate #:ligature #:kern-list
   #:new-hyphenation #:new-ligkern
   #:lang-hyphenate #:node-ligaturing #:node-kerning))
