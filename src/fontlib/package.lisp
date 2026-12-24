(defpackage :lisptex.fontlib
  (:use :common-lisp)
  (:local-nicknames (:fonts :lisptex.fonts) (:lua :lisptex.lua) (:nodes :lisptex.nodes)
                    (:nodelib :lisptex.nodelib) (:pack :lisptex.pack) (:math :lisptex.math)
                    (:pdf :lisptex.pdfbackend) (:shipout :lisptex.shipout)
                    (:page :lisptex.pdfpage) (:arith :lisptex.arith))
  (:import-from :lisptex.nodelib #:raise #:argument-error #:check-integer #:check-number
                #:truncate-to-int #:wrap-halfword)
  (:export
   #:font-table #:font-table-node-library #:font-table-state
   #:current-font #:named-font #:default-hyphen-char #:default-skew-char
   #:read-font-data #:font-warning #:font-notice #:font-fatal-error #:report-oversized-font
   #:report-unloadable-font #:run-define-font-callback #:dvi-output-p

   #:find-texfont #:valid-font-p #:max-font-id #:allocate-font #:install-font #:delete-font
   #:look-up-font #:load-font #:load-tfm-font #:copy-font #:letter-space
   #:hyphen-char #:skew-char #:mark-font-touched #:mark-font-used
   #:virtual-packet #:font-details #:shaper-font

   #:open-font-library #:close-font-library #:library-function-names
   #:font-from-lua #:characters-from-lua #:push-font #:push-font-parameters
   #:call-packet-function #:push-packet-function #:call-glyph-not-found
   #:open-vf-library #:vf-library-function-names
   #:decode-text #:encode-text))
