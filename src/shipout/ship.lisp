(in-package :lisptex.shipout)

(defun requested-mode (host)
  (if (plusp (parameter host :output-mode)) :pdf :dvi))

(defun fix-output-mode (shipper)
  "\\outputmode counts from the first output on and may not change afterwards."
  (let ((mode (requested-mode (shipper-host shipper))))
    (cond ((null (shipper-output-mode shipper))
           (setf (shipper-output-mode shipper) mode
                 (shipper-backend shipper) (make-output-backend (shipper-host shipper) mode)))
          ((not (eq mode (shipper-output-mode shipper)))
           (shipout-error "pdf backend" "\\outputmode can only be changed before anything is ~
                                         written to the output")))))

(defun ensure-header-written (shipper)
  (unless (shipper-header-written shipper)
    (unless (shipper-backend shipper) (fix-output-mode shipper))
    (let ((backend (shipper-backend shipper)))
      (open-document backend shipper)
      (write-header backend shipper))
    (setf (shipper-header-written shipper) t)))

(defun put-page-number (host printer)
  "[ and the nonzero \\count registers"
  (multiple-value-bind (terminal log) (output-offsets host)
    (cond ((> terminal (- (line-length host) 9)) (put-line-break printer))
          ((or (plusp terminal) (plusp log)) (put-code printer (char-code #\Space)))))
  (put-code printer (char-code #\[))
  (let ((last (or (loop for n from 9 above 0
                        unless (zerop (count-register host n)) return n)
                  0)))
    (loop for n from 0 to last
          do (put-integer printer (count-register host n))
             (when (< n last) (put-code printer (char-code #\.))))))

(defun put-shipped-box (printer box &optional title)
  (pack:begin-diagnostic printer)
  (when title
    (pack:put-fresh-line printer)
    (put-text printer title))
  (show-box printer box)
  (pack:end-diagnostic printer t))

(defun put-memory-usage (host printer)
  (multiple-value-bind (variable dynamic) (memory-usage host)
    (put-integer printer variable)
    (put-code printer (char-code #\&))
    (put-integer printer dynamic)))

(defun too-large-p (host box)
  (let ((height (box-height box)) (depth (box-depth box)) (limit arith:+max-dimen+))
    (or (> height limit)
        (> depth limit)
        (> (int+ height depth (parameter host :v-offset)) limit)
        (> (int+ (box-width box) (parameter host :h-offset)) limit))))

(defun report-huge-page (host printer box)
  (report-shipout-error host :huge-page "Huge page cannot be shipped out"
                        '("The page just created is more than 18 feet tall or"
                          "more than 18 feet wide, so I suspect something went wrong."))
  (unless (plusp (parameter host :tracing-output))
    (put-shipped-box printer box "The following box has been deleted:")))

(defun warn-bad-direction (host case)
  (report-warning host "pdf backend"
                  (format nil "bad page direction, assuming TLT, case ~d" case)))

(defun set-page-size (shipper box)
  (let* ((host (shipper-host shipper))
         (direction (parameter host :page-direction))
         (across (box-width box))
         (down (int+ (box-height box) (box-depth box))))
    (flet ((given (name) (let ((value (parameter host name))) (and (plusp value) value)))
           (with-margins (extent margin) (int+ extent (* 2 (parameter host margin)))))
      (setf (shipper-page-width shipper)
            (or (given :page-width)
                (case direction
                  (#.+trt+ (with-margins across :page-right-offset))
                  (#.+ltl+ (with-margins down :page-left-offset))
                  (#.+rtt+ (with-margins down :page-right-offset))
                  (t (unless (= direction +tlt+) (warn-bad-direction host 1))
                     (with-margins across :page-left-offset))))
            (shipper-page-height shipper)
            (or (given :page-height)
                (case direction
                  ((#.+ltl+ #.+rtt+) (with-margins across :page-top-offset))
                  (t (unless (<= +tlt+ direction +trt+) (warn-bad-direction host 2))
                     (with-margins down :page-top-offset))))))))

(defun page-place (shipper box)
  "Where the origin of BOX goes on the page."
  (set-page-size shipper box)
  (let* ((host (shipper-host shipper)) (direction (parameter host :page-direction)))
    (multiple-value-bind (h v) (reference-point (shipper-backend shipper) shipper)
      (declare (type halfword h v))
      (unless (<= +tlt+ direction +rtt+) (warn-bad-direction host 3))
      (let ((reference
              (make-place (int+ h (case direction
                                    ((#.+trt+ #.+rtt+)
                                     (int- (shipper-page-width shipper)
                                           (parameter host :page-right-offset)
                                           (shipper-true-inch shipper)))
                                    (t (parameter host :h-offset))))
                          (int- v (parameter host :v-offset)))))
        (move-place (make-place 0 0 (known-direction shipper direction))
                    reference 0 (box-height box))))))

(defun form-place (shipper box)
  "The same for a form, which is as large as its box."
  (let* ((width (box-width box)) (height (box-height box)) (depth (box-depth box))
         (total (int+ height depth))
         (direction (box-direction box)))
    (unless (<= +tlt+ direction +rtt+)
      (warn-bad-direction (shipper-host shipper) 4)
      (warn-bad-direction (shipper-host shipper) 5))
    (multiple-value-bind (page-width page-height h v)
        (case direction
          (#.+trt+ (values width total width depth))
          (#.+ltl+ (values total width height width))
          (#.+rtt+ (values total width depth width))
          (t (values width total 0 depth)))
      (setf (shipper-page-width shipper) page-width
            (shipper-page-height shipper) page-height)
      (make-place h v direction))))

(defun output-box (shipper box)
  (let ((host (shipper-host shipper)) (backend (shipper-backend shipper)))
    (setf (shipper-max-v shipper)
          (max (shipper-max-v shipper)
               (int+ (box-height box) (box-depth box) (parameter host :v-offset)))
          (shipper-max-h shipper)
          (max (shipper-max-h shipper) (int+ (box-width box) (parameter host :h-offset))))
    (let ((place (if (eq (shipper-shipping shipper) :page)
                     (page-place shipper box)
                     (form-place shipper box))))
      (setf (shipper-place shipper) place
            (shipper-origin-h shipper) (place-h place)
            (shipper-origin-v shipper) (place-v place)))
    (begin-page backend shipper box)
    (box-out shipper box)
    (when (eq (shipper-shipping shipper) :page) (incf (shipper-total-pages shipper)))
    (setf (shipper-depth shipper) -1)
    (end-page backend shipper)))

(defun ship-out (shipper box &optional (mode :page))
  "LuaTeX's ship_out: output BOX, an hlist or vlist, as a :PAGE or a :FORM, and flush it."
  (declare (type shipper shipper) (type (member :page :form) mode))
  (let* ((host (shipper-host shipper))
         (printer (host-printer host))
         (page (eq mode :page))
         (tracing (plusp (parameter host :tracing-output))))
    (ensure-header-written shipper)
    (fix-output-mode shipper)
    (let ((synctex (active-synctex shipper)))
      (when synctex
        (funcall (stx-sheet synctex)
                 (if (eq (shipper-output-mode shipper) :dvi)
                     (parameter host :mag)
                     1000))))
    (let ((before (hook host :start-page-number))
          (after (hook host :stop-page-number)))
      (when (and tracing (null before))
        (pack:put-fresh-line printer)
        (put-line-break printer)
        (put-text printer "Completed box being shipped out"))
      (setf (shipper-shipping shipper) mode)
      (when page
        (cond ((null before) (put-page-number host printer))
              ((not (eq before :disabled)) (funcall before))))
      (when (and tracing page)
        (unless before (put-code printer (char-code #\])))
        (update-terminal host)
        (put-shipped-box printer box))
      (when (and page (/= (box-direction box) (parameter host :page-direction)))
        (report-warning host "backend" (format nil "pagedir differs from bodydir, the output may ~
                                                    be placed wrongly on the page")))
      (cond ((too-large-p host box) (report-huge-page host printer box))
            ((not (and (box-p box) (<= (node-id box) +vlist+)))
             (shipout-error "pdf backend" "no vlist or hlist in (xform) shipout"))
            (t (output-box shipper box)))
      (when (and page (not (plusp (parameter host :tracing-output))) (null after))
        (put-code printer (char-code #\]))
        (update-terminal host))
      (reset-dead-cycles host)
      (let ((statistics (> (parameter host :tracing-stats) 1)))
        (when (and statistics (null before))
          (pack:put-fresh-line printer)
          (put-text printer "Memory usage before: ")
          (put-memory-usage host printer)
          (put-code printer (char-code #\;)))
        (flush-node-list box)
        (when (and statistics (null after))
          (put-text printer " after: ")
          (put-memory-usage host printer)
          (put-line-break printer)))
      (when (and page after (not (eq after :disabled))) (funcall after))
      (let ((synctex (active-synctex shipper)))
        (when synctex
          (funcall (stx-teehs synctex))))
      (setf (shipper-shipping shipper) nil)
      (values))))

(defun ship-nested-form (shipper box)
  "Ship BOX as a form while a page or another form is being written, and go on with that one."
  (declare (type shipper shipper))
  (let ((place (shipper-place shipper)) (shipping (shipper-shipping shipper))
        (width (shipper-page-width shipper)) (height (shipper-page-height shipper))
        (origin-h (shipper-origin-h shipper)) (origin-v (shipper-origin-v shipper)))
    (ship-out shipper box :form)
    (setf (shipper-place shipper) place
          (shipper-shipping shipper) shipping
          (shipper-page-width shipper) width
          (shipper-page-height shipper) height
          (shipper-origin-h shipper) origin-h
          (shipper-origin-v shipper) origin-v)
    (values)))

(defun finish-shipping (shipper &key fatal)
  "wrapup_backend: finish the output file at the end of the job and report it."
  (unless (shipper-backend shipper) (fix-output-mode shipper))
  (finish-document (shipper-backend shipper) shipper fatal))
