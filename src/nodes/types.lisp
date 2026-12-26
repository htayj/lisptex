(in-package :lisptex.nodes)

(define-condition node-error (error)
  ((message :initarg :message))
  (:report (lambda (c s) (write-string (slot-value c 'message) s))))

(define-condition node-warning (warning)
  ((message :initarg :message))
  (:report (lambda (c s) (write-string (slot-value c 'message) s))))

(defvar *node-number* nil
  "Called with a node to return its direct number for warnings and errors.")

(defun node-number-for-message (node)
  (if *node-number* (funcall (the function *node-number*) node) 0))

(defun node-error (control &rest arguments)
  (error 'node-error :message (apply #'format nil control arguments)))

(defun node-warning (control &rest arguments)
  (warn 'node-warning :message (apply #'format nil control arguments)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun constant-name (name)
    (intern (format nil "+~a+" (substitute #\- #\_ (string-upcase name))) :lisptex.nodes)))

(defmacro define-codes (table &rest entries)
  "ENTRIES are (name code [constant]); TABLE becomes a vector from code to name."
  (let ((size (1+ (reduce #'max entries :key #'second))))
    `(progn
       ,@(loop for (name code constant) in entries
               for symbol = (or constant (constant-name name))
               collect `(defconstant ,symbol ,code)
               collect `(export ',symbol))
       (declaim (type simple-vector ,table))
       (defparameter ,table
         (let ((names (make-array ,size :initial-element nil)))
           ,@(loop for (name code) in entries
                   collect `(setf (svref names ,code) ,name))
           names)))))

(define-codes *type-names*
  ("hlist" 0) ("vlist" 1) ("rule" 2) ("ins" 3) ("mark" 4) ("adjust" 5) ("boundary" 6)
  ("disc" 7) ("whatsit" 8) ("local_par" 9) ("dir" 10) ("math" 11) ("glue" 12) ("kern" 13)
  ("penalty" 14) ("unset" 15) ("style" 16) ("choice" 17) ("noad" 18) ("radical" 19)
  ("fraction" 20) ("accent" 21) ("fence" 22) ("math_char" 23) ("sub_box" 24)
  ("sub_mlist" 25) ("math_text_char" 26) ("delim" 27) ("margin_kern" 28) ("glyph" 29)
  ("align_record" 30) ("pseudo_file" 31) ("pseudo_line" 32) ("page_insert" 33)
  ("split_insert" 34) ("expr_stack" 35) ("nested_list" 36) ("span" 37) ("attribute" 38)
  ("glue_spec" 39) ("attribute_list" 40) ("temp" 41) ("align_stack" 42)
  ("movement_stack" 43) ("if_stack" 44) ("unhyphenated" 45) ("hyphenated" 46) ("delta" 47)
  ("passive" 48) ("shape" 49))

(define-codes *whatsit-names*
  ("open" 0 +open-whatsit+) ("write" 1 +write-whatsit+) ("close" 2 +close-whatsit+)
  ("special" 3 +special-whatsit+) ("late_special" 4 +late-special-whatsit+)
  ("save_pos" 7) ("late_lua" 8) ("user_defined" 9)
  ("pdf_literal" 16) ("pdf_late_literal" 17) ("pdf_refobj" 18) ("pdf_annot" 19)
  ("pdf_start_link" 20) ("pdf_end_link" 21) ("pdf_dest" 22) ("pdf_action" 23)
  ("pdf_thread" 24) ("pdf_start_thread" 25) ("pdf_end_thread" 26) ("pdf_thread_data" 27)
  ("pdf_link_data" 28) ("pdf_colorstack" 29) ("pdf_setmatrix" 30) ("pdf_save" 31)
  ("pdf_restore" 32) ("pdf_link_state" 33))

(defun known-type-p (id)
  (typep id '(integer 0 49)))

(defun known-whatsit-p (subtype)
  "LuaTeX accepts the unnamed codes 5, 6 and 15 too."
  (typep subtype '(or (integer 0 9) (integer 15 33))))

(defun names-alist (names)
  (loop for name across names
        for code from 0
        when name collect (cons code name)))

(defun node-types () (names-alist *type-names*))
(defun node-whatsits () (names-alist *whatsit-names*))

(defun node-type-name (id)
  (and (known-type-p id) (svref *type-names* id)))

(defun node-type-id (name)
  (position name *type-names* :test #'equal))

(defun whatsit-name (subtype)
  (and (known-whatsit-p subtype) (svref *whatsit-names* subtype)))

(defun whatsit-code (name)
  (position name *whatsit-names* :test #'equal))

(declaim (inline type-has-attributes-p type-has-subtype-p))
(defun type-has-attributes-p (id)
  (declare (type (unsigned-byte 8) id))
  (and (<= id +glyph+) (/= id +unset+)))

(defun type-has-subtype-p (id)
  (not (or (eql id +attribute-list+) (eql id +attribute+) (eql id +glue-spec+))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun number-from (start names)
    (loop for name in names for code from start collect (cons code name))))

(defparameter *values*
  (list
   (cons "list" (number-from 0 '("unknown" "line" "box" "indent" "alignment" "cell" "equation"
                                 "equationnumber" "math" "mathchar" "hextensible" "vextensible"
                                 "hdelimiter" "vdelimiter" "overdelimiter" "underdelimiter"
                                 "numerator" "denominator" "limits" "fraction" "nucleus" "sup"
                                 "sub" "degree" "scripts" "over" "under" "accent" "radical")))
   (cons "rule" (number-from 0 '("normal" "box" "image" "empty" "user" "over" "under"
                                 "fraction" "radical" "outline")))
   (cons "adjust" (number-from 0 '("normal" "pre")))
   (cons "boundary" (number-from 0 '("cancel" "user" "protrusion" "word")))
   (cons "disc" (number-from 0 '("discretionary" "explicit" "automatic" "regular" "first"
                                 "second")))
   (cons "dir" (number-from 0 '("normal" "cancel")))
   (cons "math" (number-from 0 '("beginmath" "endmath")))
   (cons "glue" (append
                 (number-from 0 '("userskip" "lineskip" "baselineskip" "parskip"
                                  "abovedisplayskip" "belowdisplayskip" "abovedisplayshortskip"
                                  "belowdisplayshortskip" "leftskip" "rightskip" "topskip"
                                  "splittopskip" "tabskip" "spaceskip" "xspaceskip"
                                  "parfillskip" "mathskip" "thinmuskip" "medmuskip"
                                  "thickmuskip"))
                 (number-from 98 '("conditionalmathskip" "muglue" "leaders" "cleaders"
                                   "xleaders" "gleaders"))))
   (cons "leader" (number-from 100 '("leaders" "cleaders" "xleaders" "gleaders")))
   (cons "kern" (number-from 0 '("fontkern" "userkern" "accentkern" "italiccorrection")))
   (cons "penalty" (number-from 0 '("userpenalty" "linebreakpenalty" "linepenalty"
                                    "wordpenalty" "finalpenalty" "noadpenalty"
                                    "beforedisplaypenalty" "afterdisplaypenalty"
                                    "equationnumberpenalty")))
   (cons "noad" (number-from 0 '("ord" "opdisplaylimits" "oplimits" "opnolimits" "bin" "rel"
                                 "open" "close" "punct" "inner" "under" "over" "vcenter")))
   (cons "radical" (number-from 0 '("radical" "uradical" "uroot" "uunderdelimiter"
                                    "uoverdelimiter" "udelimiterunder" "udelimiterover")))
   (cons "accent" (number-from 0 '("bothflexible" "fixedtop" "fixedbottom" "fixedboth")))
   (cons "fence" (number-from 0 '("unset" "left" "middle" "right" "no")))
   (cons "marginkern" (number-from 0 '("left" "right")))
   (cons "glyph" '((0 . "unset") (1 . "character") (2 . "ligature") (4 . "ghost") (8 . "left")
                   (16 . "right")))
   (cons "fill" (number-from 0 '("normal" "fi" "fil" "fill" "filll")))
   (cons "pdf_destination" (number-from 0 '("xyz" "fit" "fith" "fitv" "fitb" "fitbh" "fitbv"
                                            "fitr")))
   (cons "pdf_literal" (number-from 0 '("origin" "page" "always" "raw" "text" "font"
                                        "special")))
   (cons "directions" (number-from 0 '("TLT" "TRT" "LTL" "RTT")))
   (cons "pdf_action" (number-from 0 '("page" "goto" "thread" "user")))
   (cons "pdf_window" (number-from 0 '("unset" "new" "nonew")))
   (cons "color_stack" (number-from 0 '("set" "push" "pop" "current")))
   (cons "pagestate" (number-from 0 '("empty" "box_there" "inserts_only")))))

(defun value-names (table)
  (copy-alist (cdr (assoc table *values* :test #'string=))))

(defparameter *subtype-tables*
  '("list" "list" "rule" nil nil "adjust" "boundary" "disc" nil nil "dir" "math" "glue" "kern"
    "penalty" nil "pdf_literal" "pdf_literal" "noad" "radical" nil "accent" "fence" nil nil nil
    nil nil "marginkern" "glyph" nil nil nil nil nil nil nil nil nil "fill")
  "Indexed by node type. Types 16 and 17 answer with the literal modes because
node.subtypes also compares its argument with the whatsit codes of the literals.")

(defun node-subtypes (designator)
  "The alist node.subtypes returns for a type number or a name, NIL where it returns nil."
  (etypecase designator
    (integer (and (<= 0 designator) (value-names (nth designator *subtype-tables*))))
    (string
     (cond ((member designator '("hlist" "vlist") :test #'string=) (value-names "list"))
           ((member designator '("directions" "pdf_action" "pdf_window" "color_stack" "pagestate")
                    :test #'string=)
            nil)
           (t (value-names designator))))))

(defun node-values (name)
  "The alist node.values returns, NIL where it returns nil."
  (cond ((member name '("dir" "direction") :test #'string=) (value-names "directions"))
        ((string= name "glue") (value-names "fill"))
        ((member name '("pdf_literal" "pdf_action" "pdf_window" "color_stack" "pagestate")
                 :test #'string=)
         (value-names name))))
