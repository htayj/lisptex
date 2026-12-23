(in-package :lisptex.pdfbackend)

;;; pdflink.c. A link that is still open when a line ends goes on in the next box at its level.

(defconstant +deepest-link+ 10)

(defstruct (open-link (:constructor make-open-link (node mark level direction margin)))
  "NODE is a copy, as the original goes with its page."
  (node nil)
  (mark nil :type mark)
  (level 0 :type fixnum)
  (direction 0 :type fixnum)
  (margin 0 :type fixnum)
  (parts 1 :type fixnum))

(defun reserve-link (backend) (create-object (pdf-backend-document backend) :other))

(defun width-to-link-end (shipper first box)
  "calculate_width_to_endlink: the width from the node FIRST of BOX to the end of the link, and the
widths of the \\leftskip and \\rightskip on the way, which it leaves out."
  (let ((setting (shipout::box-setting box))
        (host (shipper-host shipper))
        (direction (nodes:box-direction box))
        (width 0) (left 0) (right 0) (level 0))
    (flet ((add (amount) (incf width amount)))
      (nodes:do-nodes (node first)
        (typecase node
          (nodes:glyph
           (add (if (shipout::horizontal-p direction)
                    (shipout::expanded-width
                     (values (pack:char-dimensions (host-metrics host) (nodes:glyph-font node)
                                                   (nodes:glyph-char node)))
                     (nodes:glyph-expansion node))
                    (shipout::glyph-total host node))))
          (nodes:box
           (when (<= (nodes:node-id node) nodes:+vlist+)
             (add (if (shipout::parallel-p direction (nodes:box-direction node))
                      (nodes:box-width node)
                      (+ (nodes:box-depth node) (nodes:box-height node))))))
          (nodes:rule (add (nodes:rule-width node)))
          (nodes:margin-kern (add (nodes:margin-kern-width node)))
          (nodes:kern (add (shipout::kern-advance node)))
          (nodes:math (add (if (shipout::math-kern-p node)
                               (nodes:math-surround node)
                               (shipout::set-width setting node))))
          (nodes:glue
           (let ((amount (shipout::set-width setting node)))
             (case (nodes:node-subtype node)
               (#.+left-skip-glue+ (setf left amount))
               (#.+right-skip-glue+ (setf right amount))
               (t (add amount)))))
          (nodes:disc
           (when (nodes:disc-replace node)
             (add (shipout::simple-width shipper (nodes:disc-replace-head node)))))
          (nodes:whatsit
           (case (nodes:node-subtype node)
             (#.+end-link+ (if (zerop level) (return) (decf level)))
             (#.+start-link+ (incf level)))))))
    (values width left right)))

(defun set-link-rectangle (backend shipper mark box h v first direction)
  "FIRST is the node after which the width counts if \\pdfvariable linking is set. DIRECTION is
that of the link, for the parts after the first."
  (if (flag-p backend :linking)
      (multiple-value-bind (width left right) (width-to-link-end shipper first box)
        (declare (ignore right))
        (cond ((not (mark-continued-p mark))
               (set-rectangle backend shipper mark box h v :width width))
              ((= direction +right-to-left+)
               (set-rectangle backend shipper mark box h v :width (- width) :shift left
                                                           :direction direction))
              (t (set-rectangle backend shipper mark box h v :width width :shift (- left)))))
      (set-rectangle backend shipper mark box h v)))

(defun link-mark (backend node)
  "The mark for NODE. LuaTeX keeps the edges in the node, left, right and top taking the place of
width, height and depth. So a link repeated by leaders starts from its previous rectangle, and all
its annotations get the last one."
  (let* ((number (nodes:start-link-object node))
         (mark (entry-data (entry (pdf-backend-document backend) number)))
         (margin (parameter-of backend :link-margin)))
    (cond ((and (mark-p mark) (eq (mark-node mark) node))
           (setf (nodes:region-width node) (mark-left mark)
                 (nodes:region-height node) (mark-right mark)
                 (nodes:region-depth node) (mark-top mark)
                 (mark-width mark) (mark-left mark)
                 (mark-height mark) (mark-right mark)
                 (mark-depth mark) (mark-top mark)
                 (mark-margin mark) margin)
           mark)
          (t (make-mark node :margin margin)))))

(defun start-link (backend shipper node box h v)
  (forbid-in-form shipper "link annotations")
  (with-backend (document resources link-stack) backend
    (when (>= (length link-stack) +deepest-link+)
      (fail "pdf backend" "pdf link stack size exceeded (~d)" +deepest-link+))
    (let ((mark (link-mark backend node))
          (number (nodes:start-link-object node)))
      (when (scheduled-p document number)
        (setf number (reserve-link backend)
              (nodes:start-link-object node) number))
      (push (make-open-link (nodes:copy-node node) mark (shipper-depth shipper)
                            (shipper-direction shipper) (nodes:region-margin node))
            link-stack)
      (set-link-rectangle backend shipper mark box h v node 0)
      (setf (nodes:region-margin node) (mark-margin mark)
            (entry-data (entry document number)) mark)
      (schedule document number)
      (add-resource document resources :link number))))

(defun continue-link (backend shipper link box h v)
  (with-backend (document resources) backend
    (let ((mark (make-mark (open-link-node link) :continued-p t
                                                 :margin (open-link-margin link)))
          (number (reserve-link backend)))
      (setf (open-link-mark link) mark)
      (incf (open-link-parts link))
      (set-link-rectangle backend shipper mark box h v (nodes:box-list box)
                          (open-link-direction (first (link-stack backend))))
      (setf (entry-data (entry document number)) mark)
      (add-resource document resources :link number))))

(defun continue-links (backend shipper box h v)
  (unless (links-suspended-p backend)
    (dolist (link (reverse (link-stack backend)))
      (when (= (open-link-level link) (shipper-depth shipper))
        (continue-link backend shipper link box h v)))))

(defun end-transformed-link (backend mark h)
  "matrixrecalculate: the last rectangle put through the matrix, now ending at H."
  (destructuring-bind (left bottom right top) (last-rectangle backend)
    (declare (ignore right))
    (setf (last-rectangle backend) (list left bottom h top)
          (values (mark-left mark) (mark-top mark) (mark-right mark) (mark-bottom mark))
          (page:transform-rectangle (pdf-backend-page-writer backend) left bottom h top))))

(defun end-right-to-left-link (backend link mark h)
  (cond ((and (flag-p backend :linking) (> (open-link-parts link) 1))
         (let ((right (+ (- (mark-right mark) (mark-left mark)) h)))
           (setf (mark-left mark) h
                 (mark-right mark) (if (> h right) (- h right) right))))
        ((< (mark-left mark) (mark-right mark)) (setf (mark-left mark) h))
        (t (setf (mark-right mark) h))))

(defun end-link-rectangle (backend shipper link)
  "The running width of LINK ends at the position."
  (let ((mark (open-link-mark link)) (h (shipper-h shipper)))
    (if (transformed-p backend shipper)
        (end-transformed-link backend mark h)
        (case (shipper-direction shipper)
          (#.+right-to-left+ (end-right-to-left-link backend link mark h))
          ((#.+downward-to-right+ #.+downward-to-left+) (setf (mark-bottom mark) (shipper-v shipper)))
          (t (setf (mark-right mark) h))))))

(defun end-link (backend shipper)
  (with-backend (document link-stack) backend
    (let ((link (first link-stack)))
      (unless link
        (fail "pdf backend" "pdf link_stack empty, 'endlink' used without 'startlink'"))
      (unless (= (open-link-level link) (shipper-depth shipper))
        (fail "pdf backend"
              "'endlink' ended up in different nesting level than 'startlink'"))
      (when (running-p (nodes:region-width (open-link-node link)))
        (end-link-rectangle backend shipper link))
      (pop link-stack))))

(defun write-links (backend)
  (with-backend (document resources) backend
    (dolist (number (resource-list resources :link))
      (let* ((mark (entry-data (entry document number)))
             (node (mark-node mark))
             (action (nodes:start-link-action node))
             (user (user-action-p action)))
        (with-object (document number)
          (with-dictionary (document)
            (add-entry document "Type" :name "Annot")
            (unless user (add-entry document "Subtype" :name "Link"))
            (add-tokens backend (nodes:start-link-attributes node))
            (add-rectangle-entry backend mark)
            (unless user (out document "/A "))
            (write-action backend action)))))))
