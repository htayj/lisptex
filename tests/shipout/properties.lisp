(in-package :lisptex.shipout.tests)

(defun trials (variable default)
  (parse-integer (or (uiop:getenv variable) default)))

(defun dvi-marks (octets metrics)
  "The glyphs and rules of the first page of a DVI file, in the order written."
  (let ((document (dvi:parse-dvi octets
                                 :char-width (lambda (font char)
                                               (values (pack:char-dimensions
                                                        metrics (1+ (dvi:dvi-font-number font))
                                                        char))))))
    (loop for command in (dvi:page-commands (first (dvi:document-pages document)))
          when (dvi:glyph-p command)
            collect (list :glyph (dvi:glyph-font command) (dvi:glyph-code command)
                          (dvi:glyph-x command) (dvi:glyph-y command))
          when (dvi:rule-p command)
            collect (list :rule (dvi:rule-x command) (dvi:rule-y command)
                          (dvi:rule-width command) (dvi:rule-height command)))))

(defun ship-one (box h-offset v-offset &key (direction 0))
  "The host after shipping BOX as the only page."
  (let* ((host (install-fonts (make-instance 'simple-host
                                             :parameters (list :h-offset h-offset
                                                               :v-offset v-offset
                                                               :page-direction direction))))
         (shipper (make-shipper host)))
    (ship-out shipper box)
    (finish-shipping shipper)
    (values host shipper)))

(defun marks-agree-p (case)
  (destructuring-bind (h-offset v-offset item) case
    (let* ((metrics (metrics))
           (box (first (realize (pack:make-packer :fonts metrics) item)))
           (x (if (left-to-right-p box) h-offset (box-width box)))
           (y (+ v-offset (box-height box)))
           (expected (model-box box x y (list x y) metrics))
           (actual (dvi-marks (simple-host-output
                               (ship-one box h-offset v-offset :direction (box-direction box)))
                              metrics)))
      (or (equal expected actual)
          (let ((at (or (mismatch expected actual :test #'equal) 0)))
            (setf *difference* (list :case case :at at :model (nth at expected)
                                     :shipped (nth at actual)))
            nil)))))

(defun simpler-placed-box (case)
  (destructuring-bind (h-offset v-offset item) case
    (append (unless (and (zerop h-offset) (zerop v-offset)) (list (list 0 0 item)))
            (loop for simpler in (simpler-item item) collect (list h-offset v-offset simpler)))))

(p:define-test marks-appear-once-where-the-model-puts-them
  (let ((*plain* t) (*directions* '(0 0 1)))
    (agrees (lambda (cases) (every #'marks-agree-p cases))
            (make-instance 'batch-generator
                           :make (lambda ()
                                   (list (random-length -30 30) (random-length -30 30)
                                         (random-box 4)))
                           :simplify #'simpler-placed-box
                           :size (trials "LISPTEX_SHIPOUT_TRIALS" "400")))))

(p:define-test shipping-flushes-the-box
  (let* ((packer (pack:make-packer :fonts (metrics)))
         (before (node-usage-string)))
    (loop repeat 100
          do (ship-one (first (realize packer (random-box 3))) 0 0))
    (p:is string= before (node-usage-string))))
