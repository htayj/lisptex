(defpackage #:lisptex.dvi
  (:use #:cl)
  (:export
   #:s32 #:wrap-s32
   #:dvi-font #:make-dvi-font #:dvi-font-number #:dvi-font-checksum #:dvi-font-scale
   #:dvi-font-design-size #:dvi-font-area #:dvi-font-name
   #:glyph #:make-glyph #:glyph-p #:glyph-font #:glyph-code #:glyph-x #:glyph-y
   #:glyph-width #:glyph-advance-p
   #:rule #:make-rule #:rule-p #:rule-x #:rule-y #:rule-width #:rule-height #:rule-advance-p
   #:dvi-special #:make-dvi-special #:dvi-special-p #:dvi-special-x #:dvi-special-y
   #:dvi-special-bytes
   #:move #:make-move #:move-p #:move-x #:move-y #:move-to
   #:push-group #:pop-group #:+push+ #:+pop+ #:push-group-p #:pop-group-p
   #:page #:make-page #:page-counts #:page-commands #:page-width #:page-height-plus-depth
   #:document #:make-document #:document-pages #:document-fonts #:document-numerator
   #:document-denominator #:document-magnification #:document-comment
   #:document-max-stack-depth
   #:dvi-writer #:make-dvi-writer #:define-font #:begin-page #:set-char #:set-rule
   #:put-special #:put-raw-octets #:push-level #:pop-level #:end-page #:finish-dvi
   #:write-command #:write-dvi
   #:parse-dvi #:dvi-error #:dvi-error-offset #:page-marks))
