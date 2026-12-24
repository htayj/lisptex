(in-package :lisptex.shipout)

(defclass dvi-backend (backend)
  ((writer :initform nil :accessor dvi-backend-writer)
   (inch-h :initform 0 :accessor inch-h)
   (inch-v :initform 0 :accessor inch-v)
   (fonts :initform (make-hash-table) :reader defined-fonts))
  (:documentation "The writer counts from the DVI origin downwards, the traversal from the lower
left corner of the page upwards; INCH-H and INCH-V are the origin in page coordinates."))

(defmethod make-output-backend ((host shipout-host) mode)
  (ecase mode
    (:dvi (make-instance 'dvi-backend))
    (:pdf (shipout-error "pdf backend" "there is no PDF back end"))))

(defun octet-string (string)
  "The UTF-8 octets of STRING as characters, which is what the writer takes."
  (map 'string #'code-char (sb-ext:string-to-octets string :external-format :utf-8)))

(defun preamble-comment (host)
  (let ((comment (output-comment host)))
    (if comment
        (octet-string comment)
        (multiple-value-bind (hour minute) (truncate (parameter host :time) 60)
          (flet ((two-digits (n) (mod (abs n) 100)))
            (format nil " LuaTeX output ~d.~2,'0d.~2,'0d:~2,'0d~2,'0d" (parameter host :year)
                    (two-digits (parameter host :month)) (two-digits (parameter host :day))
                    (two-digits hour) (two-digits minute)))))))

(defmethod open-document ((backend dvi-backend) shipper)
  (setf (shipper-output-name shipper) (open-output (shipper-host shipper) ".dvi")))

(defmethod write-header ((backend dvi-backend) shipper)
  (let* ((host (shipper-host shipper))
         (magnification (prepare-magnification host)))
    (setf (shipper-true-inch shipper)
          (if (= magnification 1000)
              +one-inch+
              (values (arith:xn-over-d +one-hundred-inch+ 10 magnification)))
          (dvi-backend-writer backend)
          (dvi:make-dvi-writer :optimization :none
                               :buffer-size (parameter host :dvi-buffer-size)
                               :comment (preamble-comment host)
                               :magnification magnification))))

(defmethod reference-point ((backend dvi-backend) shipper)
  (let ((inch (shipper-true-inch shipper)))
    (values (setf (inch-h backend) inch)
            (setf (inch-v backend) (int- (shipper-page-height shipper) inch)))))

(defmethod begin-page ((backend dvi-backend) shipper box)
  (declare (ignore box))
  (dvi:begin-page (dvi-backend-writer backend)
                  :counts (loop for n below 10
                                collect (count-register (shipper-host shipper) n))
                  :width (shipper-max-h shipper)
                  :height-plus-depth (shipper-max-v shipper)))

(defmethod end-page ((backend dvi-backend) shipper)
  (when (>= (shipper-total-pages shipper) 65536)
    (print-error-line (shipper-host shipper)
                      " ==> Fatal error occurred: total_pages>=65536, bad output DVI file produced!")
    (shipout-error "dvi backend" "total_pages>=65536"))
  (dvi:end-page (dvi-backend-writer backend)))

(defmethod push-list ((backend dvi-backend) shipper box h v)
  (declare (ignore box h v))
  (when (plusp (shipper-depth shipper))
    (dvi:push-level (dvi-backend-writer backend))))

(defmethod pop-list ((backend dvi-backend) shipper box saved)
  (declare (ignore box saved))
  (when (plusp (shipper-depth shipper))
    (dvi:pop-level (dvi-backend-writer backend))))

(defmacro with-dvi-position ((h v writer) (backend shipper) &body body)
  `(let ((,h (int- (shipper-h ,shipper) (inch-h ,backend)))
         (,v (int- (inch-v ,backend) (shipper-v ,shipper)))
         (,writer (dvi-backend-writer ,backend)))
     ,@body))

(defun advances-p (shipper)
  (= (shipper-direction shipper) +tlt+))

(defun define-dvi-font (backend shipper font)
  (unless (gethash font (defined-fonts backend))
    (multiple-value-bind (name checksum size design-size)
        (font-definition (shipper-host shipper) font)
      (dvi:define-font (dvi-backend-writer backend)
                       (dvi:make-dvi-font :number (1- font) :checksum (ldb (byte 32 0) checksum)
                                          :scale size :design-size design-size
                                          :name (octet-string name))))
    (setf (gethash font (defined-fonts backend)) t)
    (font-used (shipper-host shipper) font)))

(defmethod place-glyph ((backend dvi-backend) shipper font char expansion)
  (declare (ignore expansion))
  (define-dvi-font backend shipper font)
  (with-dvi-position (h v writer) (backend shipper)
    (dvi:set-char writer (1- font) char h v
                  (values (pack:char-dimensions (host-metrics (shipper-host shipper)) font char))
                  :advance-p (advances-p shipper))))

(defun space-only-rule-p (rule)
  (and rule (<= 1 (node-subtype rule) 4)))

(defun four-octets (n)
  (loop for position from 24 downto 0 by 8 collect (ldb (byte 8 position) n)))

(defmethod place-rule ((backend dvi-backend) shipper rule width height)
  (with-dvi-position (h v writer) (backend shipper)
    (cond ((space-only-rule-p rule)
           ;; LuaTeX omits the opcode of these rules but still writes their two dimensions.
           (dvi:put-raw-octets writer h v
                               (concatenate '(vector (unsigned-byte 8))
                                            (four-octets height) (four-octets width))
                               :advance (if (advances-p shipper) width 0)))
          (t (dvi:set-rule writer h v width height :advance-p (advances-p shipper))))))

(defmethod place-special ((backend dvi-backend) shipper node)
  (with-dvi-position (h v writer) (backend shipper)
    (dvi:move-to writer h v)
    (dvi:put-special writer h v (special-octets (shipper-host shipper) node))))

(defun close-open-page (backend shipper)
  "After a fatal error inside a page."
  (let ((writer (dvi-backend-writer backend)))
    (loop repeat (max 0 (shipper-depth shipper)) do (dvi:pop-level writer))
    (when (>= (shipper-depth shipper) 0)
      (dvi:end-page writer)
      (incf (shipper-total-pages shipper))
      (setf (shipper-depth shipper) -1))))

(defun report-output (shipper size)
  (let ((printer (host-printer (shipper-host shipper)))
        (pages (shipper-total-pages shipper)))
    (pack:put-fresh-line printer)
    (put-text printer "Output written on ")
    (put-text printer (shipper-output-name shipper))
    (put-text printer " (")
    (put-integer printer pages)
    (put-text printer " page")
    (unless (= pages 1) (put-code printer (char-code #\s)))
    (put-text printer ", ")
    (put-integer printer size)
    (put-text printer " bytes).")))

(defmethod finish-document ((backend dvi-backend) shipper fatal)
  (let* ((host (shipper-host shipper))
         (printer (host-printer host))
         (stop (hook host :stop-run)))
    (when fatal
      (print-error-line host " ==> Fatal error occurred, bad output DVI file produced!"))
    (close-open-page backend shipper)
    (flet ((report (function)
             (cond ((null stop) (funcall function))
                   ((not (eq stop :disabled)) (funcall stop)))))
      (cond ((zerop (shipper-total-pages shipper))
             (report (lambda ()
                       (pack:put-fresh-line printer)
                       (put-text printer "No pages of output.")
                       (put-line-break printer))))
            (t
             (prepare-magnification host)
             (let ((octets (dvi:finish-dvi (dvi-backend-writer backend))))
               (report (lambda () (report-output shipper (length octets))))
               (write-output host octets)))))))
