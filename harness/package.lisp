(defpackage :lisptex.harness
  (:use :cl)
  (:export
   #:engine #:make-engine #:engine-name #:engine-command
   #:reference-engine #:subject-engine #:engine-not-found
   #:run-engine #:run-status #:run-code #:run-terminal #:run-files #:run-directory
   #:*read-limit* #:cut-text #:truncated-p #:same-text-p
   #:normalize #:diff-lines #:apply-script #:write-unified
   #:compare #:comparison-reference #:comparison-subject
   #:clean-p #:report-comparison
   #:comparison-divergences #:divergence-artifact #:divergence-kind #:divergence-script
   #:parity-p #:check-parity #:*last-divergence* #:*reference* #:*subject*
   #:main))
