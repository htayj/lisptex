(in-package :lisptex.pack.tests)

(defun flexible-list ()
  (cons '("rule" 0 ("width" . 100000) ("height" . 0) ("depth" . 0))
        (loop repeat (between 1 8)
              collect `("glue" 0 ("width" . ,(between 0 1000000))
                               ("stretch" . ,(between 1 1000000)) ("shrink" . ,(between 1 1000000))
                               ("stretch_order" . ,(random-order))
                               ("shrink_order" . ,(random-order))))))

(p:define-test set-glue-fills-the-requested-width
  (loop with packer = (make-packer :hbadness 10000 :hfuzz arith:+max-dimen+)
        repeat 2000
        for size = (between 0 9000000)
        for trees = (flexible-list)
        for box = (hpack packer (build-value (cons :list trees)) :size size :mode :exactly)
        for (width) = (multiple-value-list (range-sizes packer box (box-list box)))
        unless (= (packer-last-badness packer) 1000000)
          unless (<= (abs (- width size)) 4)
            return (p:true nil "~a gives ~d for ~d" trees width size)
        finally (p:true t)))

(defclass recording-fonts (font-table)
  ((lost :initform '() :accessor lost)))

(defmethod note-lost-char ((fonts recording-fonts) font char)
  (push (list font char) (lost fonts)))

(p:define-test lost-characters-are-noted-above-level-three
  (let ((fonts (add-font (make-instance 'recording-fonts) 1
                         (fonts:load-tfm (read-octets (tfm-path "cmr10"))))))
    (flet ((pack (level)
             (hpack (make-packer :fonts fonts :tracing-lost-chars level)
                    (make-tree-list '("glyph" 256 ("font" . 1) ("char" . 65))
                                    '("glyph" 256 ("font" . 1) ("char" . 200))))))
      (pack 3)
      (p:is equal '() (lost fonts))
      (pack 4)
      (p:is equal '((1 200)) (lost fonts)))))

(p:define-test impossible-lists-are-errors
  (p:fail (vpack (make-packer) (make-tree-list '("glyph" 256 ("font" . 1) ("char" . 65))))
      'pack-error)
  (p:fail (hpack (make-packer :pre-adjust-tail (new-node +temp+))
                 (make-tree-list '("mark" 0)))
      'pack-error)
  (p:fail (new-margin-kern 0 (new-kern 0) :left) 'pack-error))

(p:define-test glue-orders-without-a-total-are-errors
  (loop for order in '(-1 5 6 70000)
        do (loop for field in '("stretch_order" "shrink_order")
                 for glue = `("glue" 0 ("width" . 1) (,field . ,order))
                 do (p:fail (hpack (make-packer) (make-tree-list glue)) 'pack-error)
                    (p:fail (vpack (make-packer) (make-tree-list glue)) 'pack-error)))
  (p:is = 4 (box-glue-order (hpack (make-packer)
                                   (make-tree-list '("glue" 0 ("stretch" . 1)
                                                     ("stretch_order" . 4)))
                                   :size 5))))

(p:define-test an-excess-of-the-most-negative-integer-is-tight
  (p:is eql t
        (cases-agree-p
         (list (list :operation :hpack :mode :exactly :size (- arith:+max-dimen+)
                     :list '(("rule" 0) ("glue" 0 ("width" . -1073741823)) ("rule" 0)))))))

(p:define-test badness-limits-agree-with-luatex
  (p:is eql t
        (cases-agree-p
         (loop for operation in '(:hpack :vpack)
               append (loop for excess in '(-1003 -1001 -1000 -999 -997 997 999 1000 1001 1003)
                            append (loop for limit in '(98 99 100 101)
                                         collect (list :operation operation :size excess
                                                       :hbadness limit :vbadness limit
                                                       :hfuzz 1 :vfuzz 1
                                                       :list '(("glue" 0 ("stretch" . 1000)
                                                                ("shrink" . 1000))))))))))

(p:define-test set-glue-saturates
  (p:is eql t
        (cases-agree-p
         (loop for sign from 1 to 2
               append (loop for amount in '(400000000 -400000000)
                            collect (list :operation :dimensions :ratio 9000000 :sign sign
                                          :direction 0
                                          :list `(("glue" 0 ("width" . 5) ("stretch" . ,amount)
                                                            ("shrink" . ,amount)))))))))

(p:define-test leaders-of-any-type-have-the-size-luatex-reads
  (p:is eql t
        (cases-agree-p
         (loop for (operation . types)
                 in `((:hpack ,@*measured-leaders*) (:dimensions ,@*measured-leaders*)
                      (:vpack ,@*measured-leaders* ,@*wide-leaders*))
               append (loop for type in types
                            append (loop repeat 5
                                         collect `(:operation ,operation :hbadness 10000
                                                   :vbadness 10000 :direction 0
                                                   :list (("glue" 257 ("width" . 3)
                                                            ("leader" . (:list ,(random-odd-leader
                                                                                 type))))))))))))

(p:define-test a-discretionary-as-leader-does-not-stop-packing
  (let ((glue '("glue" 257 ("width" . 3) ("leader" . (:list ("disc" 3 ("penalty" . 50)))))))
    (p:is = 50 (box-width (vpack (make-packer) (make-tree-list glue))))
    (p:is = 3 (box-width (hpack (make-packer) (make-tree-list glue))))
    (p:is = 3 (natural-sizes (make-packer) (make-tree-list glue) nil))))
