(defpackage :lisptex.synctex
  (:use :common-lisp)
  (:local-nicknames (:nd :lisptex.nodes))
  (:export
   #:synctex-host
   #:host-synctex-value
   #:host-output-mode
   #:host-page-height
   #:host-total-pages
   #:host-current-tag
   #:host-current-line
   #:host-job-name
   #:host-full-log-name
   #:host-output-directory
   #:host-current-input-name
   #:host-work-directory
   #:host-pos-h
   #:host-pos-v
   #:host-write-stdout
   #:host-write-stderr
   #:simple-host
   #:simple-host-stdout
   #:simple-host-stderr

   #:synctex-context
   #:make-synctex-context
   #:synctex-active-p
   #:synctex-init-command
   #:synctex-abort
   #:synctex-start-input
   #:synctex-terminate

   #:synctex-set-mode
   #:synctex-get-mode
   #:synctex-set-no-files
   #:synctex-get-no-files
   #:synctex-set-tag
   #:synctex-get-tag
   #:synctex-set-line
   #:synctex-get-line
   #:synctex-force-tag
   #:synctex-force-line
   #:synctex-tag-new-node
   #:synctex-tag-glyph
   #:synctex-tag-copy-node

   #:synctex-sheet
   #:synctex-teehs
   #:synctex-pdfxform
   #:synctex-mrofxfdp
   #:synctex-pdfrefxform
   #:synctex-vlist
   #:synctex-tsilv
   #:synctex-void-vlist
   #:synctex-hlist
   #:synctex-tsilh
   #:synctex-void-hlist
   #:synctex-math
   #:synctex-horizontal-rule-or-glue
   #:synctex-kern
   #:synctex-char
   #:synctex-node
   #:synctex-current

   #:read-gzip-octets))
