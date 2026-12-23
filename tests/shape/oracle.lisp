(in-package :lisptex.shape.tests)

;;; Our side.

(defun link-items (nodes)
  (loop for (a b) on nodes when b do (couple-nodes a b))
  (first nodes))

(defun build-item (item)
  (destructuring-bind (kind . fields) item
    (flet ((attributed (node value)
             (when value (set-attribute node 0 value))
             node))
      (ecase kind
        (glyph (destructuring-bind (char font language left right uc-hyph subtype value) fields
                 (let ((node (new-node +glyph+ subtype)))
                   (loop for (field content) on (list "char" char "font" font "lang" language
                                                      "left" left "right" right
                                                      "uchyph" uc-hyph)
                           by #'cddr
                         do (setf (node-field node field) content))
                   (attributed node value))))
        (disc (destructuring-bind (subtype penalty pre post replace value) fields
                (let ((node (new-node +disc+ subtype)))
                  (setf (disc-penalty node) penalty
                        (disc-pre node) (link-items (mapcar #'build-item pre))
                        (disc-post node) (link-items (mapcar #'build-item post))
                        (disc-replace node) (link-items (mapcar #'build-item replace)))
                  (attributed node value))))
        (other (destructuring-bind (type subtype value &rest contents) fields
                 (let ((node (new-node (node-type-id type) subtype)))
                   (loop for (field content) on contents by #'cddr
                         do (setf (node-field node field) content))
                   (attributed node value))))))))

(defun build-languages ()
  (let ((table (hyph:make-language-table)))
    (hyph:lang-new 0 table)
    (loop for id in *languages*
          for language = (hyph:lang-new id table)
          for codes = (nth id *hj-codes*)
          do (loop for (char . code) in codes do (hyph:lang-set-hjcode language char code))
             (when (nth id *patterns*) (hyph:load-patterns language (nth id *patterns*)))
             (when (nth id *exceptions*) (hyph:load-hyphenation language (nth id *exceptions*))))
    table))

(defun build-shaper (dense-fonts)
  (let ((fonts (coerce (append (list nil) (real-fonts) (mapcar #'fonts:load-tfm dense-fonts))
                       'simple-vector)))
    (make-shaper :find-font (lambda (number) (svref fonts number))
                 :hyphen-char (lambda (number) (if (= number *unhyphenated-font*) -1 45))
                 :languages (build-languages))))

(defun set-parameters (shaper case)
  (loop for (keyword) in *parameters*
        for value in (case-parameters case)
        do (funcall (fdefinition `(setf ,(intern (format nil "SHAPER-~a" keyword)
                                                 :lisptex.shape)))
                    value shaper))
  (loop for id in *languages*
        for (pre post pre-ex post-ex minimum) in (case-languages case)
        for language = (hyph:get-language id (shaper-languages shaper))
        do (setf (hyph:lang-pre-hyphen-char language) pre
                 (hyph:lang-post-hyphen-char language) post
                 (hyph:lang-pre-exhyphen-char language) pre-ex
                 (hyph:lang-post-exhyphen-char language) post-ex
                 (hyph:lang-hyphenation-min language) minimum)))

(defvar *final-only* nil)

(defun report (label head tail stream)
  (when (or (not *final-only*) (string= label "K"))
    (write-string label stream)
    (dump-list head nil tail stream)
    (terpri stream)))

(defun shape-and-report (shaper case stream)
  (invalidate-attribute-cache)
  (let* ((*attribute-source* (constantly nil))
         (*final-only* (case-final-only case))
         (nodes (mapcar #'build-item (case-items case)))
         (tail (and (case-tail case) (nth (case-tail case) nodes)))
         (head (link-items (if (case-head-p case) (cons (new-node +temp+) nodes) nodes)))
         (attribute (case-attribute case)))
    (setf *attribute-source* (constantly (and attribute (list (cons 0 attribute)))))
    (invalidate-attribute-cache)
    (multiple-value-bind (h last) (lang-hyphenate shaper head tail)
      (report "H" h last stream)
      (flet ((shape (list tail find-tail)
               (multiple-value-bind (h last) (node-ligaturing shaper list tail)
                 (report "L" h last stream)
                 (let ((last (if (and h find-tail) (tail-of-list h) last)))
                   (when (and last (node-freed last)) (error 'freed-node-in-list))
                   (when (and h last)
                     (multiple-value-bind (h last) (node-kerning shaper h last)
                       (report "K" h last stream)))))))
        (cond ((not (case-head-p case)) (shape head tail nil))
              ((node-next head) (shape (node-next head) nil t)))))))

(defun our-reports (shaper case)
  "What SHAPER makes of CASE, or :UNDEFINED."
  (with-output-to-string (stream)
    (handler-case
        (progn (set-parameters shaper case)
               (sb-ext:with-timeout 5 (shape-and-report shaper case stream)))
      (freed-node-in-list () (return-from our-reports :undefined))
      ((or error sb-ext:timeout) (condition)
        (let ((*print-level* 2) (*print-length* 4))
          (format stream "~a: ~a~%" (type-of condition) condition))))))

;;; The reference.

(defun lua-item (item stream)
  (destructuring-bind (kind . fields) item
    (ecase kind
      (glyph (format stream "G(~{~d~^,~})" (substitute "nil" nil fields)))
      (other (format stream "O('~a',~d,~a~{,'~a',~d~})" (first fields) (second fields)
                     (or (third fields) "nil") (nthcdr 3 fields)))
      (disc (destructuring-bind (subtype penalty pre post replace value) fields
              (format stream "D(~d,~d," subtype penalty)
              (dolist (part (list pre post replace))
                (lua-items part stream)
                (write-string "," stream))
              (format stream "~a)" (or value "nil")))))))

(defun lua-items (items stream)
  (write-string "{" stream)
  (dolist (item items)
    (lua-item item stream)
    (write-string "," stream))
  (write-string "}" stream))

(defun lua-case (case)
  (with-output-to-string (s)
    (loop for (nil name) in *parameters*
          for value in (case-parameters case)
          do (format s "tex.~a=~d " name value))
    (loop for id in *languages*
          for values in (case-languages case)
          do (format s "L(~d,~{~d~^,~}) " id values))
    (write-string "run(function() return " s)
    (lua-items (case-items case) s)
    (format s " end,~:[false~;true~],~a,~a,~:[false~;true~])~%" (case-head-p case)
            (or (case-tail case) "nil") (or (case-attribute case) "nil")
            (case-final-only case))))

(defun lua-languages ()
  (with-output-to-string (s)
    (loop for id in *languages*
          for codes = (nth id *hj-codes*)
          do (format s "language(~d,~a,~a,~:[nil~;{~:*~{[~d]=~d~^,~}}~])~%" id
                     (if (nth id *patterns*) (lua-string (nth id *patterns*)) "nil")
                     (if (nth id *exceptions*) (lua-string (nth id *exceptions*)) "nil")
                     (loop for (char . code) in codes append (list char code))))))

(defun font-definitions (dense-count)
  (with-output-to-string (s)
    (loop for name in (append *real-fonts*
                              (loop for i from 1 to dense-count
                                    collect (format nil "dense~d" i)))
          for number from 1
          do (format s "\\font\\f=~a \\hyphenchar\\f=~d~%" name
                     (if (= number *unhyphenated-font*) -1 45)))))

(defun octets-text (octets) (map 'string #'code-char octets))

(defun luatex-output (dense-fonts cases)
  (with-scratch (directory)
    (flet ((path (name) (merge-pathnames name directory)))
      (loop for font in dense-fonts
            for i from 1
            do (write-octet-text (octets-text font) (path (format nil "dense~d.tfm" i))))
      (write-octet-text (format nil "local LIMIT = ~d~a~a~{~a~}out:close()~%" *dump-limit* *driver*
                                (lua-languages)
                                (loop for case in cases collect (lua-case case)))
                        (path "driver.lua"))
      (write-octet-text
       (format nil "\\catcode`\\{=1 \\catcode`\\}=2 \\catcode`\\#=6
\\directlua{tex.enableprimitives('',tex.extraprimitives())}
~a\\directlua{dofile('driver.lua')}~%\\end~%" (font-definitions (length dense-fonts)))
       (path "oracle.tex"))
      (uiop:run-program (list "bash" "-c" "ulimit -v 2000000; exec timeout 5 \"$@\"" "luatex"
                              (namestring (luatex-path))
                              "--ini" "--interaction=batchmode" "oracle.tex")
                        :directory directory :output nil :ignore-error-status t)
      (if (probe-file (path "out.txt")) (read-octet-text (path "out.txt")) ""))))

(defun split-reports (output count)
  "The reports per case, and how many cases were finished."
  (let ((start 0) (marker (format nil "E{}~%")))
    (loop repeat count
          for end = (search marker output :start2 start)
          while end
          collect (subseq output start end)
          do (setf start (+ end (length marker))))))

(defvar *skipped* '() "Cases without a defined result, as (reason case).")

(defun compare-cases (dense-fonts cases)
  "The first difference as (case luatex lisptex), or NIL. Where LuaTeX crashes or uses freed nodes,
both sides start afresh on the next case, as they remember what was written to address 0. Cases
known to be undefined are kept from LuaTeX, whose allocator they can upset."
  (setf cases (loop with shaper = (build-shaper dense-fonts)
                    for case in cases
                    if (eq :undefined (our-reports shaper case))
                      do (push (list :undefined case) *skipped*)
                         (setf shaper (build-shaper dense-fonts))
                    else collect case))
  (loop while cases
        do (let ((reports (split-reports (luatex-output dense-fonts cases) (length cases)))
                 (shaper (build-shaper dense-fonts)))
             (loop
               (when (null cases) (return))
               (let* ((theirs (pop reports))
                      (case (pop cases))
                      (ours (our-reports shaper case)))
                 (cond ((eq ours :undefined)
                        (push (list :undefined case) *skipped*)
                        (return))
                       ((null theirs)
                        (push (list :crash case) *skipped*)
                        (return))
                       ((string/= ours theirs)
                        (return-from compare-cases (list case theirs ours)))))))))

(defparameter *batch-size* 400)

(defun check-cases (make)
  "Compare a batch of cases from MAKE. Return the number of cases skipped."
  (let* ((dense-fonts (loop repeat 6 collect (random-dense-font)))
         (*skipped* '())
         (skipped nil)
         (agree-p (lambda (cases)
                    (let ((difference (compare-cases dense-fonts cases)))
                      (unless skipped (setf skipped (length *skipped*)))
                      (when difference (setf *difference* difference))
                      (null difference)))))
    (agrees agree-p
            (make-instance 'batch-generator
                           :size *batch-size* :simplify #'simpler-cases
                           :make (lambda ()
                                   (funcall make (+ (length *real-fonts*) 6)))))
    skipped))

(defun check-batches (make)
  (let ((skipped (loop repeat (trials) sum (or (check-cases make) 0)))
        (total (* *batch-size* (trials))))
    (format *error-output* "~&~d of ~d cases had no defined result~%" skipped total)
    (p:true (< skipped (/ total 100)))))

(p:define-test passes-agree-with-luatex
  (check-batches #'random-case))

(p:define-test hyphenation-agrees-with-luatex
  (check-batches #'random-hyphenation-case))
