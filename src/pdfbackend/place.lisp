(in-package :lisptex.pdfbackend)

(defmethod push-list ((backend pdf-backend) shipper box h v)
  (when (= (nodes:node-id box) nodes:+hlist+) (continue-links backend shipper box h v)))

(defmethod pop-list ((backend pdf-backend) shipper box saved)
  (declare (ignore shipper box saved))
  nil)

(defmethod place-glyph ((backend pdf-backend) shipper font char expansion)
  (let ((use (font-use-of backend font)))
    (add-resource (pdf-backend-document backend) (resources backend) :font
                  (font-use-object (base-font use)))
    (page:place-glyph (pdf-backend-page-writer backend) (font-use-page-font use) char
                      (shipper-h shipper) (shipper-v shipper) expansion)
    (mark-char use char)))

(defconstant +empty-rule+ 3)
(defconstant +user-rule+ 4)
(defconstant +first-math-rule+ 5)
(defconstant +last-math-rule+ 8)
(defconstant +outline-rule+ 9)

(defun rule-drawer (backend shipper)
  "The process_rule callback, which LuaTeX does not pass on to the node lists of virtual characters."
  (and (null (shipper-packet shipper)) (draw-user-rule (backend-host backend))))

(defun place-drawn-rule (backend shipper rule width height)
  (let ((draw (rule-drawer backend shipper)))
    (when draw
      (page:place-user-rule (pdf-backend-page-writer backend)
                            (shipper-h shipper) (shipper-v shipper)
                            (lambda () (funcall draw rule width height))))))

(defmethod place-rule ((backend pdf-backend) shipper rule width height)
  (let ((subtype (if rule (nodes:node-subtype rule) 0)))
    (when (<= +first-math-rule+ subtype +last-math-rule+)
      (setf subtype (if (rule-drawer backend shipper) +user-rule+ 0)))
    (case subtype
      (#.+form-rule+ (place-form backend shipper rule))
      (#.+image-rule+ (place-image-rule backend shipper rule))
      (#.+empty-rule+)
      (#.+user-rule+ (place-drawn-rule backend shipper rule width height))
      (t (let ((outline (= subtype +outline-rule+)))
           (page:place-rule (pdf-backend-page-writer backend)
                            (shipper-h shipper) (shipper-v shipper) width height
                            :kind (if outline :outline :normal)
                            :line-width (if outline (max 0 (nodes:rule-transform rule)) 0)))))))

(defparameter *literal-modes* #(:origin :page :direct :raw :text :font :special))

(defun literal-mode (code)
  (if (< -1 code (length *literal-modes*))
      (svref *literal-modes* code)
      (fail "pdf backend" "unknown literal mode ~d" code)))

(defun put-literal (backend shipper data mode &rest options)
  (apply #'page:put-literal (pdf-backend-page-writer backend)
         (as-octets (tokens-octets (backend-host backend) data)) mode
         (shipper-h shipper) (shipper-v shipper) options))

(defmethod place-special ((backend pdf-backend) shipper node)
  (page:put-literal (pdf-backend-page-writer backend)
                    (as-octets (special-octets (backend-host backend) node)) :special
                    (shipper-h shipper) (shipper-v shipper)))

(defmethod place-packet-command ((backend pdf-backend) shipper command)
  (destructuring-bind (name &rest arguments) command
    (case name
      (:special (let ((*quiet-specials* t))
                  (put-literal backend shipper (first arguments) :special)))
      (:pdf (destructuring-bind (mode data) arguments
              (put-literal backend shipper data (literal-mode mode))))
      (:pdf-mode (page:set-literal-mode (pdf-backend-page-writer backend)
                                        (literal-mode (first arguments))
                                        (shipper-h shipper) (shipper-v shipper)))
      (:image (place-packet-image backend shipper
                                  (packet-image (backend-host backend) (first arguments))))
      ;; LuaTeX does not scale either, but has the font and the text matrix written again.
      (:scale (let ((writer (pdf-backend-page-writer backend)))
                (setf (page::page-writer-need-font-p writer) t
                      (page::page-writer-need-matrix-p writer) t)))
      (t (shipout-error "vf" "invalid DVI command (2)")))))

(defparameter *color-actions* #(:set :push :pop :current))

(defun place-color (backend shipper node)
  (page:put-color (pdf-backend-page-writer backend) (nodes:color-stack-stack node)
                  (or (and (<= 0 (nodes:color-stack-command node) 3)
                           (svref *color-actions* (nodes:color-stack-command node)))
                      (fail "pdf backend" "unknown colorstack command"))
                  (as-octets (tokens-octets (backend-host backend) (nodes:color-stack-data node)))
                  (shipper-h shipper) (shipper-v shipper)))

(defmethod place-whatsit ((backend pdf-backend) shipper node box h v)
  (let ((writer (pdf-backend-page-writer backend))
        (x (shipper-h shipper)) (y (shipper-v shipper)))
    (case (nodes:node-subtype node)
      ((#.+literal+ #.+late-literal+)
       (put-literal backend shipper (nodes:literal-data node)
                    (literal-mode (nodes:literal-mode node))
                    :lua-p (= (nodes:literal-kind node) 1)))
      (#.+object-reference+ (refer-to-object backend (nodes:object-reference-object node)))
      (#.+annotation+ (place-annotation backend shipper node box h v))
      (#.+start-link+ (start-link backend shipper node box h v))
      (#.+end-link+ (end-link backend shipper))
      (#.+destination+ (place-destination backend shipper node box h v))
      (#.+thread+ (place-thread backend shipper node box h v))
      (#.+start-thread+ (start-thread))
      (#.+end-thread+ (end-thread shipper))
      (#.+color-stack+ (place-color backend shipper node))
      (#.+set-matrix+
       (page:put-matrix writer (as-octets (tokens-octets (backend-host backend)
                                                         (nodes:set-matrix-data node)))
                        x y))
      (#.+save+ (page:put-save writer x y))
      (#.+restore+ (page:put-restore writer x y))
      (#.+link-state+
       (case (nodes:link-state-value node)
         (0 (setf (links-suspended-p backend) nil))
         (1 (setf (links-suspended-p backend) t)))))))

(defun print-to-page (backend shipper data mode)
  "pdf.print: write DATA after bringing the page into the state MODE, a keyword, asks for."
  (let ((writer (pdf-backend-page-writer backend)))
    (page:set-literal-mode writer mode (shipper-h shipper) (shipper-v shipper))
    (page:write-bytes writer (as-octets (tokens-octets (backend-host backend) data)))))
