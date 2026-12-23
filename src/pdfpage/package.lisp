(defpackage #:lisptex.pdfpage
  (:use #:cl)
  (:import-from #:lisptex.arith #:scaled)
  (:export
   #:octet #:octets #:position-sp #:literal-mode #:direction
   #:pdfpage-error

   #:page-font #:make-page-font #:page-font-p #:page-font-number #:page-font-base
   #:page-font-size #:page-font-char-width #:page-font-char-index #:page-font-format
   #:page-font-wide-p #:page-font-units-per-em #:page-font-slant #:page-font-extend
   #:page-font-squeeze #:page-font-line-width #:page-font-render-mode #:page-font-writing-mode
   #:page-font-resource #:font-char-width

   #:glyph #:make-glyph #:glyph-p #:glyph-font #:glyph-code #:glyph-x #:glyph-y #:glyph-expansion
   #:rule #:make-rule #:rule-p #:rule-x #:rule-y #:rule-width #:rule-height #:rule-kind
   #:rule-line-width
   #:literal #:make-literal #:literal-p #:literal-bytes #:literal-placement #:literal-x #:literal-y
   #:literal-lua-p
   #:save-state #:make-save-state #:save-state-p #:save-state-x #:save-state-y
   #:restore-state #:make-restore-state #:restore-state-p #:restore-state-x #:restore-state-y
   #:matrix-change #:make-matrix-change #:matrix-change-p #:matrix-change-bytes
   #:matrix-change-x #:matrix-change-y
   #:color-change #:make-color-change #:color-change-p #:color-change-stack
   #:color-change-action #:color-change-bytes #:color-change-x #:color-change-y
   #:xobject #:make-xobject #:xobject-p #:xobject-name #:xobject-matrix #:xobject-digits
   #:xobject-x #:xobject-y

   #:page-writer #:make-page-writer #:page-writer-decimal-digits #:page-writer-resource-suffix
   #:capturing-output-p #:capture-output
   #:begin-page #:end-page
   #:place-glyph #:place-rule #:place-user-rule #:place-xobject
   #:put-literal #:set-literal-mode #:write-bytes
   #:put-save #:put-restore #:put-matrix
   #:current-matrix #:matrix-active-p #:transform-point #:transform-rectangle
   #:define-color-stack #:color-stack-count #:put-color
   #:write-command #:write-page

   #:page-content #:page-content-p #:page-content-kind #:page-content-octets
   #:page-content-fonts #:page-content-xobjects
   #:page-content-font-resources #:font-resource-name

   #:offset-position #:format-bp))
