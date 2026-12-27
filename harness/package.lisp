(defpackage :lisptex.harness
  (:use :cl)
  (:export
   #:engine #:make-engine #:engine-name #:engine-command
   #:reference-engine #:subject-engine #:engine-not-found #:tool-not-found
   #:run-engine #:run-status #:run-code #:run-terminal #:run-files #:run-directory
   #:run-tool-runs #:run-jobname #:run-output-directory
   #:tool-run #:tool-run-pass #:tool-run-name #:tool-run-status #:tool-run-code #:tool-run-output
   #:*allowed-tools*
   #:*read-limit* #:cut-text #:truncated-p #:same-text-p
   #:normalize #:diff-lines #:apply-script #:write-unified
   #:compare #:comparison-reference #:comparison-subject
   #:clean-p #:report-comparison
   #:comparison-divergences #:divergence-artifact #:divergence-kind #:divergence-script
   #:parity-p #:check-parity #:*last-divergence* #:*reference* #:*subject*
   #:document-format #:find-document-format #:run-passes #:run-seconds #:run-engines
   #:call-with-runs #:run-file-path
   #:compare-binaries #:result-verdict #:result-differences #:result-difference-count
   #:result-pixel-lines #:result-extractions #:difference-path #:difference-summary
   #:comparison-results #:report-result #:content-operators #:decode-dvi #:trailer-id
   #:*picture-directory* #:*cache-directory* #:*cache-limit* #:cache-key #:cached-run #:store-run
   #:parse-json #:write-json
   #:main #:corpus-main))
