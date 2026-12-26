(:mallet-config
 (:extends :default)
 (:ignore "build/" "reference/" "harness/corpus/lvt-manifest.lisp")

 ;; Mallet inspects one file at a time, so it misses symbols imported in
 ;; package.lisp / support.lisp that are used in sibling files of the same
 ;; multi-file package (135/197 findings on baseline were false positives).
 (:disable :unused-imported-symbols)

 ;; Same single-file limitation for :local-nicknames declared in package.lisp
 ;; and used across other files of the package (24/29 baseline findings were
 ;; false positives).
 (:disable :unused-local-nicknames))
