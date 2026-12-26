(defpackage :lisptex.nodes
  (:use :common-lisp)
  (:local-nicknames (:arith :lisptex.arith))
  (:export
   #:halfword #:+null-flag+ #:+unused-attribute+ #:+default-thickness+
   #:node-error #:node-warning

   #:node-types #:node-whatsits #:node-fields #:node-subtypes #:node-values
   #:node-type-name #:node-type-id #:whatsit-name #:whatsit-code
   #:has-attributes-p #:has-subtype-p #:has-prev-p

   #:node-attr #:disc-pre #:disc-post #:disc-replace #:attach-disc-part
   #:glue-zero-p
   #:node-synctex-p #:node-synctex-tag #:node-synctex-line #:set-node-synctex
   #:*synctex-new-node* #:*synctex-new-glyph* #:*synctex-copy-node*
   #:pack-language-data #:glyph-language #:glyph-left-min #:glyph-right-min #:glyph-uc-hyph
   #:character-glyph-p #:ligature-glyph-p #:ghost-glyph-p

   #:*attribute-source* #:invalidate-attribute-cache #:current-attributes
   #:build-attribute-list #:assign-attributes #:release-attributes #:copy-attributes
   #:set-attribute #:unset-attribute #:has-attribute #:set-list-attribute #:attribute-pairs

   #:new-node #:make-static-node #:retype-node #:copy-node #:copy-node-list #:flush-node #:flush-node-list
   #:*copy-datum* #:*release-datum* #:*node-copied* #:*node-flushed* #:*node-number*
   #:node-usage #:node-usage-string #:reset-node-usage
   #:raw-glyph #:new-glyph #:new-character #:new-rule #:new-null-box #:new-disc #:new-math
   #:new-spec #:new-glue #:new-parameter-glue #:new-kern #:new-penalty #:make-local-par
   #:tail-of-list #:fix-node-list #:couple-nodes #:uncouple-node #:do-nodes

   #:node-field #:find-field

   #:printer #:stream-printer #:printer-stream #:printer-escape-char #:printer-depth
   #:printer-breadth #:printer-tracing-fonts #:printer-short-display-font
   #:put-code #:put-text #:put-line-break #:put-tokens #:put-glyph #:put-object
   #:describe-font #:put-string #:put-escaped #:put-integer #:put-scaled #:put-glue #:put-spec
   #:put-font-identifier
   #:show-box #:show-node-list #:short-display #:show-box-to-string))
