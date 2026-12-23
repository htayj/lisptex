(in-package :lisptex.math)

(defun make-left-right (state fence style max-depth max-height)
  "Build the delimiter of FENCE for a formula of the given extent. Return the class of the
fence for spacing."
  (let ((size (set-current-size state style))
        (same (node-subtype fence))
        (delimiter (fence-delim fence))
        (options (noad-options fence))
        (box nil))
    (setf (fence-delim fence) nil)
    (cond ((or (/= 0 (noad-height fence)) (/= 0 (noad-depth fence)))
           (multiple-value-bind (delimiter-box stack italic)
               (do-delimiter state delimiter size (i+ (noad-height fence) (noad-depth fence))
                             nil style nil :same same)
             (setf (noad-italic fence) italic)
             (when stack
               (setf (box-shift delimiter-box) (noad-depth fence)))
             (when (option-p options +option-exact+)
               (setf (noad-height fence) (i- (box-height delimiter-box)
                                             (box-shift delimiter-box))
                     (noad-depth fence) (i+ (box-depth delimiter-box)
                                            (box-shift delimiter-box))))
             (when (option-p options +option-axis+)
               (setf (noad-height fence) (i+ (noad-height fence) (math-axis-size state size))
                     (noad-depth fence) (i- (noad-depth fence) (math-axis-size state size))
                     (box-shift delimiter-box) (i- (box-shift delimiter-box)
                                                   (math-axis-size state size))))
             (let ((wrapper (new-node +hlist+ 0)))
               (reset-attributes wrapper (node-attr fence))
               (setf (box-direction wrapper) 0
                     (box-height wrapper) (noad-height fence)
                     (box-depth wrapper) (noad-depth fence)
                     (box-width wrapper) (box-width delimiter-box)
                     (box-list wrapper) delimiter-box
                     box wrapper))))
          (t
           (let ((axis (not (option-p options +option-no-axis+))))
             (multiple-value-bind (delimiter-box stack italic)
                 (do-delimiter state delimiter size
                               (delimiter-height state max-depth max-height axis)
                               nil style axis :same same)
               (declare (ignore stack))
               (setf (noad-italic fence) italic
                     box delimiter-box)))))
    (assign-new-hlist fence box)
    (setf (fence-same-size fence) same)
    (let ((class (fence-class fence)))
      (cond ((>= class +ord-noad+) (if (<= class +inner-noad+) class +ord-noad+))
            ((= (node-subtype fence) +left-side+) +open-noad+)
            (t +close-noad+)))))

(defun free-noad (state noad)
  "Free NOAD alone, as the second pass does, leaving whatever it still points to."
  (remhash noad (math-state-same-sizes state))
  (typecase noad
    (choice
     (setf (choice-display noad) nil (choice-text noad) nil
           (choice-script noad) nil (choice-script-script noad) nil))
    (noad
     (setf (noad-nucleus noad) nil (noad-sub noad) nil (noad-sup noad) nil
           (noad-translation noad) nil)
     (typecase noad
       (radical (setf (radical-left noad) nil (radical-degree noad) nil))
       (accent (setf (accent-top noad) nil (accent-bottom noad) nil (accent-overlay noad) nil))
       (fence (setf (fence-delim noad) nil))
       (fraction (setf (fraction-numerator noad) nil (fraction-denominator noad) nil
                       (fraction-left noad) nil (fraction-right noad) nil
                       (fraction-middle noad) nil)))))
  (flush-node noad))

(defun current-mu-of-size (state size)
  (values (x-over-n (math-quad-size state size) 18)))

(defun current-mu-of-style (state style)
  (values (x-over-n (math-quad-style state style) 18)))

(defun bin-context-p (type subtype)
  "Whether a bin noad after a noad of TYPE and SUBTYPE is an ord."
  (cond ((= type +noad+)
         (member subtype '(#.+bin-noad+ #.+op-noad+ #.+op-limits-noad+ #.+op-no-limits-noad+
                           #.+rel-noad+ #.+open-noad+ #.+punct-noad+)))
        ((= type +fence+) (= subtype +left-side+))))

(defun splice-choice (state node style)
  "Turn a choice node into a style node followed by the list for STYLE."
  (let ((chosen (ecase (floor style 2)
                  (0 (shiftf (choice-display node) nil))
                  (1 (shiftf (choice-text node) nil))
                  (2 (shiftf (choice-script node) nil))
                  (3 (shiftf (choice-script-script node) nil)))))
    (flush-node-list (choice-display node))
    (flush-node-list (choice-text node))
    (flush-node-list (choice-script node))
    (flush-node-list (choice-script-script node))
    (setf (choice-display node) nil (choice-text node) nil
          (choice-script node) nil (choice-script-script node) nil)
    (retype-node node +style+ style)
    (when chosen
      (let ((rest (node-next node)))
        (couple-nodes node chosen)
        (try-couple-nodes (list-tail chosen) rest)))
    (values state)))

(defun drop-conditional-glue (state node)
  (declare (ignore state))
  (let ((next (node-next node)))
    (when (and next (member (node-id next) '(#.+glue+ #.+kern+)))
      (cond ((node-next next)
             (couple-nodes node (node-next next))
             (setf (node-next next) nil))
            (t (setf (node-next node) nil)))
      (flush-node-list next))))

(defun italic-kern-wanted-p (state next)
  "Whether the italic correction of a noad without scripts is kept before NEXT."
  (if (= (node-id next) +noad+)
      (case (node-subtype next)
        ((#.+ord-noad+ #.+bin-noad+ #.+rel-noad+ #.+open-noad+ #.+close-noad+ #.+punct-noad+)
         nil)
        (#.+inner-noad+ (delimiter-mode-p state +delimiter-mode-italics+))
        (t t))
      t))

(defun first-pass (state mlist style)
  "Convert every noad to an hlist kept in the noad. Return the height and depth of the list."
  (let ((outer-style style)
        (previous nil) (previous-type +noad+) (previous-subtype +op-noad+)
        (max-height 0) (max-depth 0)
        (mu 0)
        (node mlist))
    (set-current-size state style)
    (setf mu (current-mu-of-size state (math-state-current-size state)))
    (flet ((bin-to-ord ()
             (when (and (= previous-type +noad+) (= previous-subtype +bin-noad+))
               (retype-node previous +noad+ +ord-noad+))))
      (loop while node
            do (let ((delta 0)
                     (next (node-next node))
                     (size (math-state-current-size state))
                     (step :noad))
                 (case (node-id node)
                   (#.+noad+
                    (when (and (= (node-subtype node) +bin-noad+)
                               (bin-context-p previous-type previous-subtype))
                      (setf (node-subtype node) +ord-noad+))
                    (case (node-subtype node)
                      (#.+over-noad+
                       (make-over state node style size (math-state-rules-fam state)))
                      (#.+under-noad+
                       (make-under state node style size (math-state-rules-fam state)))
                      (#.+vcenter-noad+ (make-vcenter state node))
                      ((#.+rel-noad+ #.+close-noad+ #.+punct-noad+) (bin-to-ord))
                      ((#.+op-noad+ #.+op-limits-noad+ #.+op-no-limits-noad+)
                       (setf delta (make-op state node style))
                       (when (member (node-subtype node)
                                     '(#.+op-limits-noad+ #.+op-no-limits-noad+))
                         (setf step :check-dimensions)))
                      (#.+ord-noad+ (make-ord state node))))
                   (#.+fence+
                    (when (/= (node-subtype node) +left-side+)
                      (bin-to-ord))
                    (setf step :done-with-noad))
                   (#.+fraction+
                    (make-fraction state node style)
                    (setf step :check-dimensions))
                   (#.+radical+
                    (case (node-subtype node)
                      (7 (make-hextension state node style))
                      (6 (make-delimiter-over state node style))
                      (5 (make-delimiter-under state node style))
                      (4 (make-over-delimiter state node style))
                      (3 (make-under-delimiter state node style))
                      (t (make-radical state node style))))
                   (#.+accent+ (make-math-accent state node style))
                   (#.+style+
                    (setf style (node-subtype node))
                    (set-current-size state style)
                    (setf mu (current-mu-of-style state style)
                          step :done-with-node))
                   (#.+choice+
                    (splice-choice state node style)
                    (setf step :done-with-node))
                   ((#.+ins+ #.+mark+ #.+adjust+ #.+boundary+ #.+whatsit+ #.+penalty+ #.+disc+)
                    (setf step :done-with-node))
                   (#.+rule+
                    (setf max-height (max max-height (rule-height node))
                          max-depth (max max-depth (rule-depth node))
                          step :done-with-node))
                   (#.+glue+
                    (cond ((= (node-subtype node) +mu-glue+) (math-glue-to-glue node mu))
                          ((and (/= size +text-size+)
                                (= (node-subtype node) +cond-math-glue+))
                           (drop-conditional-glue state node)))
                    (setf step :done-with-node))
                   (#.+kern+
                    (convert-mu-kern node mu)
                    (setf step :done-with-node))
                   (t (confusion "mlist1")))
                 (when (eq step :noad)
                   (multiple-value-bind (list remaining same)
                       (check-nucleus-complexity state node delta style)
                     (setf delta remaining)
                     (when (/= same 0)
                       (setf (gethash node (math-state-same-sizes state)) same))
                     (cond ((and (null (noad-sub node)) (null (noad-sup node)))
                            (when (and next (plusp (math-state-italics-mode state))
                                       (/= delta 0))
                              (unless (italic-kern-wanted-p state next)
                                (setf delta 0))
                              (when (/= delta 0)
                                (let ((kern (math-kern delta (node-attr node) +italic-kern+)))
                                  (couple-nodes (or list (confusion "italic")) kern))))
                            (assign-new-hlist node list))
                           (t (make-scripts state node list delta style 0 0))))
                   (setf step :check-dimensions))
                 (when (eq step :check-dimensions)
                   (let ((packed (hpack-natural state (noad-translation node))))
                     (setf max-height (max max-height (box-height packed))
                           max-depth (max max-depth (box-depth packed))
                           (box-list packed) nil)
                     (flush-node packed))
                   (setf step :done-with-noad))
                 (when (eq step :done-with-noad)
                   (setf previous node
                         previous-type (node-id node)
                         previous-subtype (node-subtype node))
                   (when (= previous-type +fence+)
                     (setf previous-subtype +left-side+
                           style outer-style)
                     (set-current-size state style)
                     (setf mu (current-mu-of-size state (math-state-current-size state)))))
                 (setf node (node-next node))))
      (bin-to-ord))
    (values max-height max-depth)))

(defun second-pass (state mlist style penalties max-height max-depth)
  "Remove the noads, linking their hlists with spacing and penalties. Return the hlist."
  (let* ((outer-style style)
         (head (new-node +temp+))
         (tail head)
         (previous-type 0) (previous-subtype 0)
         (node mlist)
         (mu 0))
    (set-current-size state style)
    (setf mu (current-mu-of-size state (math-state-current-size state)))
    (flet ((add (new)
             (couple-nodes tail new)
             (setf tail new)))
      (loop while node
            do (let ((type +noad+) (subtype +ord-noad+)
                     (penalty +inf-penalty+) (pre-penalty +inf-penalty+)
                     (next (node-next node))
                     (action :noad))
                 (case (node-id node)
                   (#.+noad+
                    (setf subtype (node-subtype node))
                    (case subtype
                      (#.+bin-noad+
                       (setf penalty (math-state-bin-op-penalty state)
                             pre-penalty (math-state-pre-bin-op-penalty state)))
                      (#.+rel-noad+
                       (setf penalty (math-state-rel-penalty state)
                             pre-penalty (math-state-pre-rel-penalty state)))
                      ((#.+vcenter-noad+ #.+over-noad+ #.+under-noad+)
                       (setf subtype +ord-noad+))))
                   ((#.+radical+ #.+accent+))
                   (#.+fraction+ (setf subtype +inner-noad+))
                   (#.+fence+
                    (setf subtype (make-left-right state node outer-style max-depth
                                                   max-height)))
                   (#.+style+
                    (setf style (node-subtype node))
                    (set-current-size state style)
                    (setf mu (current-mu-of-style state style)
                          action :delete))
                   ((#.+whatsit+ #.+penalty+ #.+rule+ #.+disc+ #.+adjust+ #.+ins+ #.+mark+
                     #.+glue+ #.+kern+)
                    (add node)
                    (setf (node-next node) nil
                          action :keep))
                   (t (confusion "mlist3")))
                 (when (eq action :noad)
                   (when (plusp previous-type)
                     (let* ((before tail)
                            (same (cond ((= (node-id node) +fence+) (fence-same-size node))
                                        (t (gethash node (math-state-same-sizes state) 0))))
                            (glue (math-spacing-glue
                                   state previous-subtype
                                   (if (and (delimiter-mode-p state +delimiter-mode-ordinal+)
                                            (= subtype +inner-noad+)
                                            (= same 1))
                                       +ord-noad+
                                       subtype)
                                   style mu)))
                       (when glue
                         (reset-attributes glue (node-attr tail))
                         (add glue))
                       (when (and penalties (< pre-penalty +inf-penalty+)
                                  (/= (node-id before) +penalty+))
                         (let ((new (new-penalty pre-penalty +noad-penalty+)))
                           (reset-attributes new (node-attr tail))
                           (add new)))))
                   (when (noad-translation node)
                     (couple-nodes tail (noad-translation node))
                     (setf tail (list-tail tail)))
                   (when (and penalties next (< penalty +inf-penalty+))
                     (unless (or (= (node-id next) +penalty+)
                                 (and (= (node-id next) +noad+)
                                      (= (node-subtype next) +rel-noad+)))
                       (let ((new (new-penalty penalty +noad-penalty+)))
                         (reset-attributes new (node-attr node))
                         (add new))))
                   (when (and (= (node-id node) +fence+) (= (node-subtype node) +right-side+))
                     (setf type +noad+
                           subtype +open-noad+))
                   (setf previous-type type
                         previous-subtype subtype))
                 (unless (eq action :keep)
                   (free-noad state node))
                 (setf node next))))
    (let ((list (node-next head)))
      (setf (node-next head) nil)
      (flush-node head)
      (when list (setf (node-prev list) nil))
      list)))

(defun mlist-to-hlist (state mlist style penalties)
  "Convert the math list MLIST in STYLE to a horizontal list, with penalties after binary
operators and relations if PENALTIES. The noads are freed. Returns the list."
  (let ((penalties (or penalties (/= 0 (math-state-penalties-mode state)))))
    (multiple-value-bind (max-height max-depth) (first-pass state mlist style)
      (second-pass state mlist style penalties max-height max-depth))))

(defun run-mlist-to-hlist (state mlist style penalties)
  "What TeX does at the end of a formula: finalize the parameters and convert, through the
mlist_to_hlist callback if there is one."
  (when mlist
    (finalize-math-parameters state)
    (let ((hook (math-state-mlist-to-hlist-hook state)))
      (cond ((null hook) (mlist-to-hlist state mlist style penalties))
            ((eq hook :disabled) nil)
            (t
             (setf (node-prev mlist) nil)
             (funcall hook mlist style penalties))))))
