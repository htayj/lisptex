(defpackage :lisptex.pdfbackend
  (:use :common-lisp :lisptex.shipout)
  (:shadow #:begin-page #:end-page)
  (:local-nicknames (:arith :lisptex.arith) (:nodes :lisptex.nodes) (:fonts :lisptex.fonts)
                    (:pack :lisptex.pack) (:shipout :lisptex.shipout) (:pdf :lisptex.pdfobj)
                    (:page :lisptex.pdfpage) (:t1 :lisptex.pdffont-t1)
                    (:sfnt :lisptex.pdffont-sfnt) (:image :lisptex.pdfimage))
  (:export
   #:pdfbackend-error

   #:pdf-parameter #:pdf-tokens #:pdf-table-string #:tokens-octets #:marked-characters #:job-property
   #:read-data-file #:font-details-of #:page-list-of #:draw-user-rule #:packet-image #:notify
   #:process-image-content
   #:divert-printing #:call-with-diverted-printing #:take-diverted-printing
   #:note-file #:note-file-end #:read-pk-font #:finds-pk-fonts-p #:character-procedures
   #:glyph-stream-provider #:file-header-octets #:next-descriptor-number
   #:font-details #:make-font-details #:tfm-font-details

   #:pdf-backend #:pdf-backend-document #:pdf-backend-page-writer #:pdf-backend-map-table
   #:pdf-host #:host-backend #:set-document-version

   #:reserve-object #:define-object #:refer-to-object #:write-object-now
   #:reserve-annotation #:define-annotation #:register-annotation #:reserve-link
   #:check-destination #:write-log #:*current-file*
   #:define-form #:write-form-now #:form-dimensions #:form-rule
   #:define-image #:install-image #:image-rule #:write-image-now #:image-pages
   #:add-outline
   #:add-document-tokens #:set-open-action
   #:page-object-number #:undivert-pages
   #:font-object-number #:font-resource-number #:include-characters #:set-font-attributes
   #:add-map-item #:define-glyph-unicode
   #:print-to-page #:force-output-file

   #:document #:make-document #:document-octets #:create-object #:find-object #:get-object
   #:object-count))
