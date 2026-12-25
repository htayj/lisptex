(in-package #:lisptex.engine)

;;; \pdfextension, \pdffeedback, \pdfvariable and the resource primitives (extensions.c,
;;; textoken.c and the scan_ functions of pdf/*.c and image/writeimg.c).

(defparameter *object-type-names*
  '(:font "font" :outline "outline" :destination "dest" :structure-destination "struct dest"
    :object "obj" :form "xform" :image "ximage" :thread "thread" :page-stream "pagestream"
    :page "page" :pages "pages" :link "link" :annotation "annot" :annotations "annots"
    :bead "bead" :beads "beads" :other "others"))

(defun pdf-document ()
  (pb:pdf-backend-document (backend)))

(defun object-entry (number)
  "check_obj_exists"
  (unless (<= 0 number (pb:object-count (pdf-document)))
    (normal-error "pdf backend" "cannot find referenced object"))
  (pb::entry (pdf-document) number))

(defun check-object-type (type number)
  "check_obj_type"
  (let ((found (pb::entry-type (object-entry number))))
    (unless (eq found type)
      (normal-error "pdf backend"
                    (format nil "referenced object has wrong type ~a; should be ~a"
                            (getf *object-type-names* found "others")
                            (getf *object-type-names* type "others"))))))

(defun skip-one-space ()
  (get-x-token)
  (unless (= cur-cmd +spacer-cmd+) (back-input)))

;;; \pdfvariable

(defparameter *pdf-variables*
  '(("compresslevel" :compress-level) ("decimaldigits" :decimal-digits)
    ("imageresolution" :image-resolution) ("pkresolution" :pk-resolution)
    ("uniqueresname" :unique-resource-names) ("majorversion" :major-version)
    ("minorversion" :minor-version) ("pagebox" :page-box)
    ("inclusionerrorlevel" :inclusion-error-level)
    ("ignoreunknownimages" :ignore-unknown-images) ("gamma" :gamma)
    ("imageapplygamma" :image-apply-gamma) ("imagegamma" :image-gamma)
    ("imagehicolor" :image-hicolor) ("imageaddfilename" :image-add-filename)
    ("objcompresslevel" :object-compress-level) ("inclusioncopyfonts" :inclusion-copy-fonts)
    ("gentounicode" :gen-tounicode) ("pkfixeddpi" :pk-fixed-dpi)
    ("suppressoptionalinfo" :suppress-optional-info) ("omitcidset" :omit-cidset)
    ("recompress" :recompress) ("omitcharset" :omit-charset) ("omitinfodict" :omit-infodict)
    ("omitmediabox" :omit-mediabox) ("linking" :linking) ("omitprocset" :omit-procset)
    ("ptexprefix" :ptex-prefix)
    ("horigin" :h-origin) ("vorigin" :v-origin) ("threadmargin" :thread-margin)
    ("destmargin" :destination-margin) ("linkmargin" :link-margin) ("xformmargin" :form-margin)
    ("pageattr" :page-attributes) ("pageresources" :page-resources)
    ("pagesattr" :pages-attributes) ("xformattr" :form-attributes)
    ("xformresources" :form-resources) ("pkmode" :pk-mode) ("trailerid" :trailer-id)))

(defun backend-variable-token (name)
  "The internal token \\pdfvariable puts back: an assignment command and its place in eqtb."
  (let ((index (position name *backend-integers*)))
    (cond (index (i32-token +assign-int-cmd+ (+ +backend-int-base+ index)))
          ((setf index (position name *backend-dimensions*))
           (i32-token +assign-dimen-cmd+ (+ +backend-dimen-base+ index)))
          (t (i32-token +assign-toks-cmd+
                        (+ +backend-toks-base+ (position name *backend-token-lists*)))))))

(defun do-variable ()
  (cond ((eq (prim-key +variable-cmd+ cur-chr) :pdfvariable)
         (loop for (keyword name) in *pdf-variables*
               when (scan-keyword keyword)
                 do (back-token (backend-variable-token name))
                    (return)
               finally (normal-warning "pdf backend" "unexpected use of \\pdfvariable")))
        (t (normal-warning "dvi backend" "unexpected use of \\dvivariable"))))

;;; \pdffeedback

(defun scan-literal-mode ()
  (cond ((scan-keyword "direct") 2)
        ((scan-keyword "page") 1)
        ((scan-keyword "text") 4)
        ((scan-keyword "raw") 3)
        ((scan-keyword "origin") 0)
        (t 0)))

(defparameter *literal-mode-names* #(:origin :page :direct :raw :text :font :special))

(defun check-real-font (font)
  "pdf_check_vf"
  (when (= (fn:texfont-type (font-metrics font)) fn:+virtual-font+)
    (normal-error "font" "command cannot be used with virtual font")))

(defun scan-feedback-font (what)
  (scan-font-ident)
  (when (= cur-val 0)
    (normal-error "pdf backend" (format nil "invalid font identifier when asking '~a'" what)))
  cur-val)

(defun new-color-stack (octets mode page-start)
  (pp:define-color-stack (pb:pdf-backend-page-writer (backend)) octets
                           :mode (svref *literal-mode-names* mode) :page-start-p page-start))

(defun color-stack-count ()
  (pp:color-stack-count (pb:pdf-backend-page-writer (backend))))

(defun feedback-color-stack ()
  (let* ((page-start (scan-keyword "page"))
         (mode (scan-literal-mode))
         (octets (tokens-to-octets (scan-expanded-toks)))
         (number (new-color-stack octets mode page-start)))
    (unless number
      (print-err "Too many color stacks")
      (help "The number of color stacks is limited to 32768."
            "I'll use the default color stack 0 here.")
      (tex-error)
      (setf number 0))
    number))

(defun feedback-pdf ()
  "do_feedback_pdf: the octets to insert, :DONE if the tokens are in already, or NIL."
  (macrolet ((printing (&body body) `(with-new-string () ,@body)))
    (let ((state pdf-state) (backend (backend)))
      (cond
        ((scan-keyword "lastlink") (printing (print-int (pdf-last-link state))))
        ((scan-keyword "retval") (printing (print-int (pdf-return-value state))))
        ((scan-keyword "lastobj") (printing (print-int (pdf-last-object state))))
        ((scan-keyword "lastannot") (printing (print-int (pdf-last-annotation state))))
        ((scan-keyword "xformname")
         (scan-int)
         (check-object-type :form cur-val)
         (let ((key (pb::entry-key (object-entry cur-val))))
           (printing (print-int key))))
        ((scan-keyword "creationdate")
         (ins-list (str-toks (string-octets (pb::date-token ship-host))))
         :done)
        ((scan-keyword "fontname")
         (let ((font (scan-feedback-font "fontname")))
           (check-real-font font)
           (let ((number (pb:font-resource-number backend font)))
             (printing (print-int number)))))
        ((scan-keyword "fontobjnum")
         (let ((font (scan-feedback-font "objnum")))
           (check-real-font font)
           (let ((number (pb:font-object-number backend font)))
             (printing (print-int number)))))
        ((scan-keyword "fontsize")
         (let ((font (scan-feedback-font "fontsize")))
           (printing (print-scaled (font-size-of font)) (tprint "pt"))))
        ((scan-keyword "pageref")
         (scan-int)
         (when (<= cur-val 0)
           (normal-error "pdf backend" "invalid page number when asking 'pageref'"))
         (let ((number (pb:page-object-number backend cur-val)))
           (printing (print-int number))))
        ((scan-keyword "colorstackinit")
         (let ((number (feedback-color-stack)))
           (setf cur-val number
                 cur-val-level +int-val+)
           (printing (print-int number))))
        ((scan-keyword "version") (printing (print-int 140)))
        ((scan-keyword "revision")
         (ins-list (str-toks (string-octets "0")))
         :done)
        (t nil)))))

(defun do-feedback ()
  (cond ((eq (prim-key +feedback-cmd+ cur-chr) :pdffeedback)
         (cond ((not (pdf-output-p))
                (error-with "unexpected use of \\pdffeedback"))
               (t (let ((result (with-backend-errors (feedback-pdf))))
                    (cond ((null result)
                           (normal-warning "pdf backend" "unexpected use of \\pdffeedback"))
                          ((eq result :done))
                          (t (ins-list (str-toks result))))))))
        ((pdf-output-p) (error-with "unexpected use of \\dvifeedback"))
        (t (normal-warning "dvi backend" "unexpected use of \\dvifeedback"))))

;;; Whatsits with a rectangle

(defun scan-alt-rule ()
  "Width, height and depth, each the null flag unless given."
  (let ((width nd:+null-flag+) (height nd:+null-flag+) (depth nd:+null-flag+))
    (loop
      (cond ((scan-keyword "width") (scan-normal-dimen) (setf width cur-val))
            ((scan-keyword "height") (scan-normal-dimen) (setf height cur-val))
            ((scan-keyword "depth") (scan-normal-dimen) (setf depth cur-val))
            (t (return))))
    (values width height depth)))

(defun given (length)
  (and (/= length nd:+null-flag+) length))

(defun new-annot-whatsit (name)
  (let ((node (new-whatsit name)))
    (multiple-value-bind (width height depth) (scan-alt-rule)
      (setf (nd:region-width node) width
            (nd:region-height node) height
            (nd:region-depth node) depth))
    (when (member name '("pdf_thread" "pdf_start_thread") :test #'string=)
      (setf (nd:thread-attributes node) (and (scan-keyword "attr") (scan-toks nil t))))
    node))

(defun scan-positive-identifier ()
  (scan-int)
  (when (<= cur-val 0) (normal-error "pdf backend" "num identifier must be positive"))
  cur-val)

(defun scan-thread-id (node)
  (cond ((scan-keyword "num")
         (setf (nd:thread-target node) (scan-positive-identifier)
               (nd:thread-named node) 0))
        ((scan-keyword "name")
         (setf (nd:thread-target node) (scan-toks nil t)
               (nd:thread-named node) 1))
        (t (normal-error "pdf backend" "identifier type missing"))))

(defun scan-action ()
  (let ((action (nd:new-node nd:+whatsit+ (nd:whatsit-code "pdf_action"))))
    (cond ((scan-keyword "user") (setf (nd:action-kind action) 3))
          ((scan-keyword "goto") (setf (nd:action-kind action) 1))
          ((scan-keyword "thread") (setf (nd:action-kind action) 2))
          (t (normal-error "pdf backend" "action type missing")))
    (when (= (nd:action-kind action) 3)
      (setf (nd:action-tokens action) (scan-toks nil t))
      (return-from scan-action action))
    (setf (nd:action-named action) 0)
    (when (scan-keyword "file")
      (setf (nd:action-file action) (scan-toks nil t)))
    (cond ((scan-keyword "struct")
           (unless (= (nd:action-kind action) 1)
             (normal-error "pdf backend" "only GoTo action can be used with `struct'"))
           (flet ((named ()
                    (setf (nd:action-structure action) (scan-toks nil t)
                          (nd:action-named action) (logior (nd:action-named action) 2))))
             (cond ((nd:action-file action) (named))
                   ((scan-keyword "name") (named))
                   ((scan-keyword "num")
                    (setf (nd:action-structure action) (scan-positive-identifier)))
                   (t (normal-error "pdf backend" "identifier type missing")))))
          (t (setf (nd:action-structure action) 0)))
    (cond ((scan-keyword "page")
           (unless (= (nd:action-kind action) 1)
             (normal-error "pdf backend" "only GoTo action can be used with 'page'"))
           (setf (nd:action-kind action) 0)
           (scan-int)
           (when (<= cur-val 0) (normal-error "pdf backend" "page number must be positive"))
           (setf (nd:action-target action) cur-val
                 (nd:action-tokens action) (scan-toks nil t)))
          ((scan-keyword "name")
           (setf (nd:action-target action) (scan-toks nil t)
                 (nd:action-named action) (logior (nd:action-named action) 1)))
          ((scan-keyword "num")
           (when (and (= (nd:action-kind action) 1) (nd:action-file action))
             (normal-error "pdf backend"
                           "'goto' option cannot be used with both 'file' and 'num'"))
           (setf (nd:action-target action) (scan-positive-identifier)))
          (t (normal-error "pdf backend" "identifier type missing")))
    (cond ((scan-keyword "newwindow")
           (setf (nd:action-new-window action) 1)
           (skip-one-space))
          ((scan-keyword "nonewwindow")
           (setf (nd:action-new-window action) 2)
           (skip-one-space))
          (t (setf (nd:action-new-window action) 0)))
    (when (and (plusp (nd:action-new-window action))
               (or (> (nd:action-kind action) 1) (null (nd:action-file action))))
      (normal-error "pdf backend"
                    "'newwindow' or 'nonewwindow' must be used with 'goto' and 'file' option"))
    action))

(defun scan-annotation ()
  (let ((backend (backend)) number)
    (cond ((scan-keyword "reserveobjnum")
           (setf number (pb:reserve-annotation backend))
           (skip-one-space))
          (t
           (cond ((scan-keyword "useobjnum")
                  (scan-int)
                  (check-object-type :annotation cur-val)
                  (setf number (pb:define-annotation backend cur-val)))
                 (t (setf number (pb:define-annotation backend))))
           (let ((node (new-annot-whatsit "pdf_annot")))
             (setf (pb::entry-data (object-entry number)) node
                   (nd:annotation-object node) number
                   (nd:annotation-data node) (scan-toks nil t)))))
    (setf (pdf-last-annotation pdf-state) number)))

(defun scan-start-link ()
  (when (= (abs mode) +vmode+)
    (normal-error "pdf backend" "startlink cannot be used in vertical mode"))
  (let* ((number (pb:reserve-link (backend)))
         (node (new-annot-whatsit "pdf_start_link")))
    (setf (nd:start-link-attributes node) (and (scan-keyword "attr") (scan-toks nil t))
          (nd:start-link-action node) (scan-action)
          (nd:start-link-object node) number
          (pdf-last-link pdf-state) number)))

(defun scan-destination ()
  (let* ((previous cur-tail)
         (node (new-whatsit "pdf_dest")))
    (cond ((scan-keyword "struct")
           (scan-int)
           (when (<= cur-val 0)
             (normal-error "pdf backend" "struct identifier must be positive"))
           (setf (nd:destination-object node) cur-val))
          (t (setf (nd:destination-object node) 0)))
    (cond ((scan-keyword "num")
           (setf (nd:destination-target node) (scan-positive-identifier)
                 (nd:destination-named node) 0))
          ((scan-keyword "name")
           (setf (nd:destination-target node) (scan-toks nil t)
                 (nd:destination-named node) 1))
          (t (normal-error "pdf backend" "identifier type missing")))
    (cond ((scan-keyword "xyz")
           (setf (nd:destination-kind node) 0
                 (nd:destination-zoom node) (if (scan-keyword "zoom")
                                                (progn (scan-int) cur-val)
                                                0)))
          ((scan-keyword "fitbh") (setf (nd:destination-kind node) 5))
          ((scan-keyword "fitbv") (setf (nd:destination-kind node) 6))
          ((scan-keyword "fitb") (setf (nd:destination-kind node) 4))
          ((scan-keyword "fith") (setf (nd:destination-kind node) 2))
          ((scan-keyword "fitv") (setf (nd:destination-kind node) 3))
          ((scan-keyword "fitr") (setf (nd:destination-kind node) 7))
          ((scan-keyword "fit") (setf (nd:destination-kind node) 1))
          (t (normal-error "pdf backend" "destination type missing")))
    (skip-one-space)
    (when (= (nd:destination-kind node) 7)
      (multiple-value-bind (width height depth) (scan-alt-rule)
        (setf (nd:region-width node) width
              (nd:region-height node) height
              (nd:region-depth node) depth)))
    (unless (pb:check-destination (backend) node)
      (setf (nd:node-next previous) nil
            cur-tail previous)
      (nd:flush-node-list node))))

(defun scan-outline ()
  (let* ((attributes (and (scan-keyword "attr") (scan-toks nil t)))
         (use (and (scan-keyword "useobjnum") (progn (scan-int) cur-val)))
         (action (and (null use) (scan-action)))
         (count (if (scan-keyword "count") (progn (scan-int) cur-val) 0))
         (title (scan-toks nil t)))
    (so:ensure-header-written shipper)
    (pb:add-outline (backend) title :action action :use-object use
                                    :count count :attributes attributes)
    (when action (nd:flush-node-list action))))

;;; Objects

(defun scan-object (immediate)
  (let ((backend (backend)) number)
    (cond ((scan-keyword "reserveobjnum")
           (skip-one-space)
           (setf number (pb:reserve-object backend))
           (when immediate
             (normal-error "pdf backend"
                           "\\pdfextension obj 'reserveobjnum' cannot be used with \\immediate")))
          (t
           (let ((use (and (scan-keyword "useobjnum")
                           (progn (scan-int)
                                  (check-object-type :object cur-val)
                                  (when (or (pb::scheduled-p (pdf-document) cur-val)
                                            (pb::entry-data (object-entry cur-val)))
                                    (normal-error "pdf backend"
                                                  "scheduled object is already used"))
                                  cur-val)))
                 (uncompressed (scan-keyword "uncompressed"))
                 (stream (scan-keyword "stream"))
                 attributes file)
             (when (and stream (scan-keyword "attr"))
               (setf attributes (tokenlist-to-cstring (scan-toks nil t) t)))
             (setf file (scan-keyword "file"))
             (setf number (pb:define-object backend (tokenlist-to-cstring (scan-toks nil t) t)
                                            :use-object use :attributes attributes
                                            :stream-p stream :file-p file
                                            :uncompressed-p uncompressed)))
           (when immediate (pb:write-object-now backend shipper number))))
    (setf (pdf-last-object pdf-state) number)))

(defun scan-object-reference ()
  (scan-int)
  (check-object-type :object cur-val)
  (setf (nd:object-reference-object (new-whatsit "pdf_refobj")) cur-val))

;;; Forms and images

(defun image-context ()
  "The settings of lisptex-pdfimage with the \\pdfvariables that LuaTeX reads when it makes or
writes an image; those it reads once, with the header, are for LATCH-IMAGE-SETTINGS."
  (let ((context (pb::images-context (backend))))
    (flet ((within (name low high) (max low (min high (backend-integer name)))))
      (setf (im:image-context-image-resolution context) (within :image-resolution 0 65535)
            (im:image-context-image-add-filename context) (backend-integer :image-add-filename)
            (im:image-context-suppress-optional-info context)
            (backend-integer :suppress-optional-info)
            (im:image-context-ptex-prefix context) (plusp (backend-integer :ptex-prefix))
            (im:image-context-pdf-major-version context) (within :major-version 1 9)
            (im:image-context-pdf-minor-version context) (within :minor-version 0 9)
            (im:image-context-inclusion-error-level context)
            (backend-integer :inclusion-error-level)
            (im:image-context-ignore-unknown-images context)
            (plusp (backend-integer :ignore-unknown-images))
            (im:image-context-pagebox context) (pb::page-box (backend))))
    context))

(defun latch-image-settings ()
  "init_pdf_outputparameters, as far as images go."
  (let ((context (pb::images-context (backend))))
    (flet ((within (name low high) (max low (min high (backend-integer name)))))
      (setf (im:image-context-gamma context) (within :gamma 0 1000000)
            (im:image-context-image-gamma context) (within :image-gamma 0 1000000)
            (im:image-context-image-apply-gamma context) (within :image-apply-gamma 0 1)
            (im:image-context-image-hicolor context) (within :image-hicolor 0 1)
            (im:image-context-recompress context) (within :recompress 0 1)))))

(defun new-image-context ()
  "The settings for a new image, which fixes the version of the file: new_image_dict."
  (fix-pdf-version)
  (image-context))

(defun scan-form (immediate)
  (let* ((type (if (scan-keyword "type") (progn (scan-int) cur-val) 0))
         (attributes (and (scan-keyword "attr") (scan-toks nil t)))
         (resources (and (scan-keyword "resources") (scan-toks nil t)))
         (margin (and (scan-keyword "margin") (progn (scan-int) cur-val))))
    (scan-int)
    (let* ((register cur-val)
           (number (pb:define-form (backend) (box-reg register)
                                   :type type :attributes attributes :resources resources
                                   :margin margin)))
      (setf (box-reg register) nil
            (pdf-last-form pdf-state) number)
      (when immediate (pb:write-form-now (backend) shipper number)))))

(defun scan-form-reference ()
  (multiple-value-bind (width height depth) (scan-alt-rule)
    (scan-int)
    (check-object-type :form cur-val)
    (tail-append (pb:form-rule (backend) cur-val :width (given width) :height (given height)
                                                 :depth (given depth)))))

(defun scan-page-box ()
  (cond ((scan-keyword "mediabox") :media)
        ((scan-keyword "cropbox") :crop)
        ((scan-keyword "bleedbox") :bleed)
        ((scan-keyword "trimbox") :trim)
        ((scan-keyword "artbox") :art)))

(defun scan-image (immediate)
  (multiple-value-bind (width height depth) (scan-alt-rule)
    (flet ((text () (octets-string (tokenlist-to-cstring (scan-toks nil t) t))))
      (let ((attributes (and (scan-keyword "attr") (text)))
            (page 1) user owner visible (colorspace 0))
        (cond ((scan-keyword "named")
               (scan-toks nil t)
               (normal-warning "pdf backend" "named pages are not supported, using page 1"))
              ((scan-keyword "page") (scan-int) (setf page cur-val)))
        (when (scan-keyword "userpassword") (setf user (text)))
        (when (scan-keyword "ownerpassword") (setf owner (text)))
        (when (scan-keyword "visiblefilename") (setf visible (text)))
        (when (scan-keyword "colorspace") (scan-int) (setf colorspace cur-val))
        (let* ((box (scan-page-box))
               (name (text))
               (backend (progn (new-image-context) (backend)))
               (number (apply #'pb:define-image backend name
                              :page page :colorspace colorspace
                              (append (and attributes (list :attr attributes))
                                      (and user (list :userpassword user))
                                      (and owner (list :ownerpassword owner))
                                      (and visible (list :visiblefilename visible))
                                      (and (given width) (list :width width))
                                      (and (given height) (list :height height))
                                      (and (given depth) (list :depth depth))
                                      (and box (list :pagebox box))))))
          (setf (pdf-last-image pdf-state) number
                (pdf-last-image-pages pdf-state) (pb:image-pages backend number)
                (gethash number (pdf-image-rules pdf-state))
                (list (given width) (given height) (given depth)))
          (when immediate (pb:write-image-now backend shipper number)))))))

(defun rescale-saved-image (backend number rule)
  "scan_pdfrefximage scales an image that is used without a size by the size it was saved
with, at the resolution of the moment of use."
  (multiple-value-bind (saved found) (gethash number (pdf-image-rules pdf-state))
    (when found
      (destructuring-bind (width height depth) saved
        (let ((size (im:scale-image (im:image-dict-of (pb::image-of backend number))
                                    (im:make-scaled-whd :wd (or width nd:+null-flag+)
                                                        :ht (or height nd:+null-flag+)
                                                        :dp (or depth nd:+null-flag+))
                                    0 (max 0 (min 65535 (backend-integer :image-resolution))))))
          (setf (nd:rule-width rule) (im:scaled-whd-wd size)
                (nd:rule-height rule) (im:scaled-whd-ht size)
                (nd:rule-depth rule) (im:scaled-whd-dp size)))))))

(defun scan-image-reference ()
  (multiple-value-bind (width height depth) (scan-alt-rule)
    (scan-keyword "keepopen")
    (scan-int)
    (check-object-type :image cur-val)
    (let* ((backend (backend))
           (number cur-val)
           (rule (pb:image-rule backend number :width (given width) :height (given height)
                                               :depth (given depth))))
      (tail-append rule)
      (unless (or (given width) (given height) (given depth))
        (rescale-saved-image backend number rule)))))

(defun define-glyph-unicode (backend glyph unicode)
  "def_tounicode, up to where the pair is stored."
  (let* ((text (string-left-trim " " unicode))
         (digits (string-right-trim " " text)))
    (if (or (zerop (length digits))
            (notevery (lambda (char) (or (char= char #\Space) (digit-char-p char) (char<= #\A char #\F)))
                      digits)
            (zerop (length glyph))
            (string= glyph ".notdef"))
        (normal-warning "tounicode" (format nil "invalid parameter(s): ~a -> ~a" glyph text))
        (pb:define-glyph-unicode backend glyph unicode))))

;;; The rest of \pdfextension

(defun scan-literal (late)
  (let ((node (new-whatsit (if late "pdf_late_literal" "pdf_literal"))))
    (setf (nd:literal-mode node) (scan-literal-mode)
          (nd:literal-data node) (scan-toks nil (not late))
          (nd:literal-kind node) 0)))

(defun scan-color-stack ()
  (scan-int)
  (when (>= cur-val (color-stack-count))
    (print-err "Unknown color stack number ")
    (print-int cur-val)
    (help "Allocate and initialize a color stack with \\pdfextension colorstackinit."
          "I'll use default color stack 0 here."
          "Proceed, with fingers crossed.")
    (tex-error)
    (setf cur-val 0))
  (when (< cur-val 0)
    (print-err "Invalid negative color stack number")
    (help "I'll use default color stack 0 here."
          "Proceed, with fingers crossed.")
    (tex-error)
    (setf cur-val 0))
  (let ((stack cur-val)
        (command (cond ((scan-keyword "set") 0)
                       ((scan-keyword "push") 1)
                       ((scan-keyword "pop") 2)
                       ((scan-keyword "current") 3))))
    (cond (command
           (let ((node (new-whatsit "pdf_colorstack")))
             (setf (nd:color-stack-stack node) stack
                   (nd:color-stack-command node) command
                   (nd:color-stack-data node) (and (<= command 1) (scan-toks nil t)))))
          (t (print-err "Color stack action is missing")
             (help "The expected actions for \\pdfextension colorstack:"
                   "    set, push, pop, current"
                   "I'll ignore the color stack command.")
             (tex-error)))))

(defun scan-text ()
  "tokenlist_to_cstring of a token list read now"
  (octets-string (tokenlist-to-cstring (scan-toks nil t) t)))

(defun scan-string ()
  "tokens_to_string of a token list read now"
  (tokens-to-octets (scan-toks nil t)))

(defun scan-catalog ()
  (let ((backend (backend)))
    (pb:add-document-tokens backend :catalog (scan-toks nil t))
    (when (scan-keyword "openaction")
      (when (pb::open-action backend) (normal-error "pdf backend" "duplicate of openaction"))
      (let ((action (scan-action)))
        (pb:set-open-action backend shipper action)
        (nd:flush-node-list action)))))

(defun scan-font-attributes ()
  (scan-font-ident)
  (let ((font cur-val))
    (when (= font 0) (normal-error "pdf backend" "invalid font identifier"))
    (setf (gethash font (pdf-font-attributes pdf-state)) (octets-string (scan-string)))))

(defun apply-font-attributes ()
  "LuaTeX keeps \\pdfextension fontattr with the font, whether the back end knows it or not."
  (when (so:shipper-backend shipper)
    (let ((uses (and (typep (so:shipper-backend shipper) 'pb:pdf-backend)
                     (pb::font-uses (so:shipper-backend shipper)))))
      (when uses
        (maphash (lambda (font text)
                   (let ((use (gethash font uses)))
                     (when use
                       (setf (pb::font-use-attributes use) (and (plusp (length text)) text)))))
                 (pdf-font-attributes pdf-state))
        (maphash (lambda (font codes)
                   (let ((use (gethash font uses)))
                     (when use (dolist (code codes) (pb::mark-char use code)))))
                 (pdf-included-characters pdf-state))))))

(defun include-character (font code)
  "pdf_mark_char, which does not make the font known to the back end."
  (let ((use (gethash font (pb::font-uses (backend)))))
    (if use
        (pb::mark-char use code)
        (push code (gethash font (pdf-included-characters pdf-state))))))

(defun scan-include-chars ()
  (scan-font-ident)
  (let ((font cur-val))
    (when (= font 0)
      (normal-error "pdf backend" "invalid font identifier for 'includechars'"))
    (pb:include-characters (backend) font (scan-string))))

(defun do-extension-pdf (immediate deferred)
  (let ((backend (backend)))
    (cond
      ((scan-keyword "literal") (scan-literal (or (scan-keyword "shipout") deferred)))
      ((scan-keyword "lateliteral") (scan-literal t))
      ((scan-keyword "dest") (scan-destination))
      ((scan-keyword "annot") (scan-annotation))
      ((scan-keyword "save") (new-whatsit "pdf_save"))
      ((scan-keyword "restore") (new-whatsit "pdf_restore"))
      ((scan-keyword "linkstate")
       (let ((node (new-whatsit "pdf_link_state")))
         (scan-int)
         (setf (nd:link-state-value node) cur-val)))
      ((scan-keyword "setmatrix")
       (setf (nd:set-matrix-data (new-whatsit "pdf_setmatrix")) (scan-toks nil t)))
      ((scan-keyword "obj") (scan-object immediate))
      ((scan-keyword "refobj") (scan-object-reference))
      ((scan-keyword "colorstack") (scan-color-stack))
      ((scan-keyword "startlink") (scan-start-link))
      ((scan-keyword "endlink")
       (when (= (abs mode) +vmode+)
         (normal-error "pdf backend" "\\pdfextension endlink cannot be used in vertical mode"))
       (new-whatsit "pdf_end_link"))
      ((scan-keyword "startthread") (scan-thread-id (new-annot-whatsit "pdf_start_thread")))
      ((scan-keyword "endthread") (new-whatsit "pdf_end_thread"))
      ((scan-keyword "thread") (scan-thread-id (new-annot-whatsit "pdf_thread")))
      ((scan-keyword "outline") (scan-outline))
      ((scan-keyword "glyphtounicode")
       (let* ((glyph (scan-string)) (unicode (scan-string)))
         (define-glyph-unicode backend (octets-string glyph) (octets-string unicode))))
      ((scan-keyword "catalog") (scan-catalog))
      ((scan-keyword "fontattr") (scan-font-attributes))
      ((scan-keyword "mapfile")
       (apply-map-item backend (scan-text) :file))
      ((scan-keyword "mapline")
       (apply-map-item backend (scan-text) :line))
      ((scan-keyword "includechars") (scan-include-chars))
      ((scan-keyword "info") (pb:add-document-tokens backend :info (scan-toks nil t)))
      ((scan-keyword "names") (pb:add-document-tokens backend :names (scan-toks nil t)))
      ((scan-keyword "trailer") (pb:add-document-tokens backend :trailer (scan-toks nil t)))
      (t (error-with "unexpected use of \\pdfextension")))))

(defun do-extension-dvi (deferred)
  (flet ((literal (late)
           (let ((node (new-whatsit (if late "late_special" "special"))))
             (setf (nd:write-whatsit-stream node) 0
                   (nd:write-whatsit-tokens node) (scan-toks nil (not late))))))
    (cond ((scan-keyword "literal") (literal (or (scan-keyword "shipout") deferred)))
          ((scan-keyword "lateliteral") (literal t))
          (t (error-with "unexpected use of \\dviextension")))))

(defun do-backend-extension (key immediate deferred)
  "The extensions of the back ends; true if KEY is one of them."
  (case key
    ((:saveboxresource :useboxresource :saveimageresource :useimageresource)
     (when (pdf-output-p)
       (with-backend-errors
         (with-pack-errors
           (with-shipout-errors
             (ecase key
               (:useboxresource (scan-form-reference))
               (:useimageresource (scan-image-reference))
               (:saveboxresource (scan-form immediate))
               (:saveimageresource (scan-image immediate)))))))
     t)
    (:dviextension
     (unless (pdf-output-p) (do-extension-dvi deferred))
     t)
    (:pdfextension
     (when (pdf-output-p)
       (with-backend-errors
         (with-pack-errors
           (with-shipout-errors
             (do-extension-pdf immediate deferred)))))
     t)))
