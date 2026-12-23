(defpackage #:lisptex.commands
  (:use #:cl)
  (:import-from #:lisptex.eqtb
   #:eqtb #:eqtb-host #:make-eqtb #:install-primitive #:enable-primitive
   #:*primitive-rows* #:print-cmd-chr
   #:host #:host-print-token-list #:eq-type #:equiv
   #:+call-cmd+ #:+top-bot-mark-cmd+)
  (:export
   #:*command-names* #:command-name #:command-code
   #:*primitive-rows* #:primitive-names #:extra-primitives #:initially-defined-p
   #:install-primitives #:make-primitive-eqtb #:enable-primitives
   #:print-cmd-chr #:print-meaning #:meaning-string #:host-print-mark))
