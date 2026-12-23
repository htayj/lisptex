(defpackage :lisptex.pdffont-t1
  (:use :common-lisp)
  (:local-nicknames (:pdf :lisptex.pdfobj))
  (:export
   #:octets #:+notdef+
   #:pdffont-error #:pdffont-warning #:message-category #:message-text

   #:map-entry #:make-map-entry #:map-entry-tfm-name #:map-entry-ps-name #:map-entry-flags
   #:map-entry-slant #:map-entry-extend #:map-entry-encoding #:map-entry-file
   #:map-entry-format #:map-entry-included-p #:map-entry-subsetted-p #:map-entry-standard-p
   #:map-entry-slant-set-p #:map-entry-extend-set-p #:map-entry-cid-keyed-p
   #:map-entry-in-use-p #:map-entry-builtin-p #:map-entry-reencoded-p
   #:map-table #:make-map-table #:process-map-item #:find-map-entry #:map-table-entries
   #:parse-map-line #:standard-font-index

   #:encoding #:make-encoding #:encoding-name #:encoding-glyph-names #:encoding-used-codes
   #:parse-encoding #:mark-encoding-codes #:encoding-dict

   #:descriptor #:make-descriptor #:descriptor-font-name #:descriptor-subset-tag
   #:descriptor-map-entry #:descriptor-glyphs #:descriptor-codes #:descriptor-cids
   #:descriptor-builtin-names #:descriptor-embedded-p #:descriptor-metric
   #:descriptor-base-font #:preset-metrics #:divide-scaled
   #:mark-encoded-glyphs #:mark-builtin-codes #:mark-cids #:make-subset-tag
   #:make-tag-registry #:descriptor-flags #:descriptor-dict

   #:embed-type1 #:font-program #:font-program-octets #:font-program-length1
   #:font-program-length2 #:font-program-length3 #:font-program-stream
   #:standard-glyph-name))
