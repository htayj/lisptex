(in-package #:lisptex.engine)

;;; Alignments (align.c, and do_endv of maincontrol.c).
;;;
;;; The preamble is a node list of tabskip glue and align records, which fin_align turns into
;;; unset nodes; an align record has the structure of an unset node. What it carries besides its
;;; width (templates, span widths, the command that ended the cell) lives in a COLUMN beside the
;;; node. The span nodes of a column are an alist from span count to width, in increasing order.

(define-constants
  +span-code+ 1114114 +cr-code+ 1114115 +cr-cr-code+ 1114116
  +token-every-cr-text+ 13
  +align-row-list+ 4 +align-cell-list+ 5
  +tab-skip-subtype+ 12)

(defstruct (column (:conc-name col-))
  (node nil)
  (glue nil)
  (next nil)
  (u *empty-tokens*)
  (v *empty-tokens*)
  (spans '() :type list)
  (info 0))

(defstruct (alignment (:conc-name al-))
  (parent nil)
  (first-glue nil)
  (first-column nil)
  (cur-align nil)
  (cur-span nil)
  (cur-loop nil)
  (template nil)
  (saved-align-state 0 :type fixnum)
  (adjust-head nil)
  (adjust-tail nil)
  (pre-adjust-head nil)
  (pre-adjust-tail nil))

(define-symbol-macro align-state (tk:input-align-state in))

(defparameter *omit-template*
  (make-array 1 :element-type '(unsigned-byte 32)
                :initial-element (+ +cs-token-flag+ +frozen-end-template+)))

(defun interwoven-preambles ()
  (fatal-error "(interwoven alignment preambles are not allowed)"))

(defun push-alignment ()
  (let ((head (nd:new-node nd:+temp+))
        (pre-head (nd:new-node nd:+temp+)))
    (setf cur-alignment
          (make-alignment :parent cur-alignment
                          :saved-align-state align-state
                          :adjust-head head :adjust-tail head
                          :pre-adjust-head pre-head :pre-adjust-tail pre-head))))

(defun pop-alignment ()
  (let ((a cur-alignment))
    (nd:flush-node (al-adjust-head a))
    (nd:flush-node (al-pre-adjust-head a))
    (setf align-state (al-saved-align-state a)
          cur-alignment (al-parent a))))

(defun new-align-record ()
  "The node of a column while the alignment is read; fin_align makes it an unset node."
  (nd:retype-node (nd:new-node nd:+unset+) nd:+align-record+))

(defun copy-glue-node (node &optional (subtype 0))
  "new_glue"
  (let ((glue (nd:new-node nd:+glue+ subtype)))
    (setf (nd:spacing-width glue) (nd:spacing-width node)
          (nd:spacing-stretch glue) (nd:spacing-stretch node)
          (nd:spacing-shrink glue) (nd:spacing-shrink node)
          (nd:spacing-stretch-order glue) (nd:spacing-stretch-order node)
          (nd:spacing-shrink-order glue) (nd:spacing-shrink-order node))
    glue))

(defun get-preamble-token ()
  (loop
    (get-token)
    (loop while (and (= cur-cmd +tab-mark-cmd+) (eql cur-chr +span-code+))
          do (get-token)
             (when (> cur-cmd +max-command-cmd+)
               (expand)
               (get-token)))
    (when (= cur-cmd +endv-cmd+)
      (interwoven-preambles))
    (unless (and (= cur-cmd +assign-glue-cmd+) (eql cur-chr (+ +glue-base+ +tab-skip-code+)))
      (return))
    (scan-optional-equals)
    (scan-glue +glue-val+)
    (if (> (int-par +global-defs-code+) 0)
        (tb:geq-define eqtb (+ +glue-base+ +tab-skip-code+) +glue-ref-cmd+ cur-val)
        (tb:eq-define eqtb (+ +glue-base+ +tab-skip-code+) +glue-ref-cmd+ cur-val))))

(defun align-delimiter-p ()
  (and (<= +tab-mark-cmd+ cur-cmd +car-ret-cmd+) (= align-state -1000000)))

(defun template-in-progress ()
  "What a runaway preamble shows: the template that was being scanned."
  (and cur-alignment (al-template cur-alignment)))

(defun scan-u-template (a last)
  (let ((buffer (make-token-buffer)))
    (setf (al-template a) buffer)
    (loop
      (get-preamble-token)
      (cond ((= cur-cmd +mac-param-cmd+) (return))
            ((align-delimiter-p)
             (cond ((and (zerop (token-buffer-count buffer)) (null (al-cur-loop a))
                         (= cur-cmd +tab-mark-cmd+))
                    (setf (al-cur-loop a) (or last :head)))
                   (t
                    (back-input)
                    (error-with "Missing # inserted in alignment preamble"
                                "There should be exactly one # between &'s, when an"
                                "\\halign or \\valign is being set up. In this case you had"
                                "none, so I've put one in; maybe that will work.")
                    (return))))
            ((or (/= cur-cmd +spacer-cmd+) (plusp (token-buffer-count buffer)))
             (store-token buffer cur-tok))))
    (buffer-tokens buffer)))

(defun scan-v-template (a)
  (let ((buffer (make-token-buffer)))
    (setf (al-template a) buffer)
    (loop
      (get-preamble-token)
      (cond ((align-delimiter-p) (return))
            ((= cur-cmd +mac-param-cmd+)
             (error-with "Only one # is allowed per tab"
                         "There should be exactly one # between &'s, when an"
                         "\\halign or \\valign is being set up. In this case you had"
                         "more than one, so I'm ignoring all but the first."))
            (t (store-token buffer cur-tok))))
    (store-token buffer (+ +cs-token-flag+ +frozen-end-template+))
    (buffer-tokens buffer)))

(defun append-column (a last column)
  (let ((before (if last (col-glue last) (al-first-glue a))))
    (nd:couple-nodes before (col-node column))
    (if last
        (setf (col-next last) column)
        (setf (al-first-column a) column))
    column))

(defun begin-every-cr ()
  (when (equiv +every-cr-loc+)
    (begin-token-list (equiv +every-cr-loc+) +token-every-cr-text+)))

(defun init-align ()
  (let ((save-cs cur-cs))
    (push-alignment)
    (setf align-state -1000000)
    (when (and (= mode +mmode+)
               (or (not (eq cur-tail cur-head)) (ls-incompleat-noad cur-list)))
      (error-with "Improper \\halign inside $$'s"
                  "Displays can use special alignments (like \\eqalignno)"
                  "only if nothing but the alignment itself is between $$'s."
                  "So I've deleted the formulas that preceded this alignment.")
      (flush-math))
    (push-nest)
    (cond ((= mode +mmode+)
           (setf mode (- +vmode+)
                 prev-depth (ls-prev-depth (aref nest (- (nest-ptr) 2)))))
          ((> mode 0)
           (setf mode (- mode))))
    (scan-spec +align-group+)
    (setf scanner-status +status-aligning+
          warning-index save-cs
          align-state -1000000)
    (let ((a cur-alignment)
          (last nil))
      (setf (al-cur-align a) :head)
      (loop
        (let ((glue (param-glue +tab-skip-code+)))
          (cond (last
                 (nd:couple-nodes (col-node last) glue)
                 (setf (col-glue last) glue))
                (t (setf (al-first-glue a) glue))))
        (when (= cur-cmd +car-ret-cmd+)
          (return))
        (let* ((u (scan-u-template a last))
               (column (make-column :node (new-align-record) :u u)))
          (setf last (append-column a last column)
                (al-cur-align a) column
                (col-v column) (scan-v-template a)))))
    (setf scanner-status +status-normal+
          (al-template cur-alignment) nil)
    (tb:new-save-level eqtb +align-group+)
    (begin-every-cr)
    (align-peek)))

(defun run-halign-mmode ()
  (when (privileged)
    (if (= (cur-group) +math-shift-group+)
        (init-align)
        (off-save))))

(defun align-peek ()
  (loop
    (setf align-state 1000000)
    (loop do (get-x-or-protected)
          while (= cur-cmd +spacer-cmd+))
    (cond ((= cur-cmd +no-align-cmd+)
           (scan-left-brace)
           (tb:new-save-level eqtb +no-align-group+)
           (when (= mode (- +vmode+))
             (normal-paragraph))
           (return))
          ((= cur-cmd +right-brace-cmd+)
           (fin-align)
           (return))
          ((and (= cur-cmd +car-ret-cmd+) (eql cur-chr +cr-cr-code+)))
          (t
           (init-row)
           (init-col)
           (return)))))

(defun init-span (column)
  (push-nest)
  (cond ((= mode (- +hmode+))
         (setf space-factor 1000))
        (t
         (setf prev-depth +ignore-depth+)
         (normal-paragraph)))
  (setf (al-cur-span cur-alignment) column))

(defun init-row ()
  (let ((a cur-alignment))
    (push-nest)
    (setf mode (- (- (+ +hmode+ +vmode+)) mode))
    (if (= mode (- +hmode+))
        (setf space-factor 0)
        (setf prev-depth 0))
    (tail-append (copy-glue-node (al-first-glue a) +tab-skip-subtype+))
    (setf (al-cur-align a) (al-first-column a)
          (al-adjust-tail a) (al-adjust-head a)
          (al-pre-adjust-tail a) (al-pre-adjust-head a))
    (init-span (al-cur-align a))))

(defun init-col ()
  (let ((column (al-cur-align cur-alignment)))
    (setf (col-info column) cur-cmd)
    (cond ((= cur-cmd +omit-cmd+)
           (setf align-state 0))
          (t
           (back-input)
           (tk:push-token-list in (col-u column) tk:+token-type-u-template+)))))

(defun insert-vj-template ()
  "A cell has ended: \\cr, \\span or a tab mark came with a zero align_state."
  (let* ((a cur-alignment)
         (column (and a (al-cur-align a))))
    (when (or (= scanner-status +status-aligning+) (not (column-p column)))
      (interwoven-preambles))
    (let ((omitted (eql (col-info column) +omit-cmd+)))
      (setf cur-cmd (col-info column)
            (col-info column) cur-chr)
      (tk:push-token-list in (if omitted *omit-template* (col-v column))
                          tk:+token-type-v-template+)
      (setf align-state 1000000))))

(defun highest-order (totals)
  (loop for order from 4 downto 1
        when (/= (aref totals order) 0) return order
        finally (return 0)))

(defun note-badness ()
  (setf last-badness (pk:packer-last-badness packer)))

(defun lengthen-preamble (a column)
  "Another column for a periodic preamble, after COLUMN, the last one."
  (let* ((marker (al-cur-loop a))
         (source (if (eq marker :head) (al-first-column a) (col-next marker)))
         (new (make-column :node (new-align-record)
                           :u (col-u source) :v (col-v source))))
    (nd:couple-nodes (col-glue column) (col-node new))
    (setf (col-next column) new
          (al-cur-loop a) source
          (col-glue new) (copy-glue-node (col-glue source)))
    (nd:couple-nodes (col-node new) (col-glue new))
    new))

(defun record-span-width (first-column count width)
  (let ((entry (assoc count (col-spans first-column))))
    (cond ((null entry)
           (setf (col-spans first-column)
                 (merge 'list (list (cons count width)) (col-spans first-column) #'<
                        :key #'car)))
          ((< (cdr entry) width)
           (setf (cdr entry) width)))))

(defun package-cell (a)
  "The unset box of the current cell and its natural size."
  (let ((p (current-packer)))
    (cond ((= mode (- +hmode+))
           (setf (pk:packer-adjust-tail p) (al-adjust-tail a)
                 (pk:packer-pre-adjust-tail p) (al-pre-adjust-tail a))
           (let ((box (unwind-protect
                           (with-pack-errors
                             (pk:filtered-hpack p cur-head cur-tail :group +align-set-group+))
                        (setf (al-adjust-tail a) (pk:packer-adjust-tail p)
                              (al-pre-adjust-tail a) (pk:packer-pre-adjust-tail p)
                              (pk:packer-adjust-tail p) nil
                              (pk:packer-pre-adjust-tail p) nil))))
             (values box (nd:box-width box))))
          (t
           (let ((box (with-pack-errors
                        (pk:filtered-vpack p (nd:node-next cur-head)
                                           :max-depth 0 :group +align-set-group+))))
             (values box (nd:box-height box)))))))

(defun fin-col ()
  "The end of a cell. True if the row has ended with it."
  (let* ((a cur-alignment)
         (column (and a (al-cur-align a))))
    (unless (and (column-p column) (col-glue column))
      (confusion "endv"))
    (when (< align-state 500000)
      (interwoven-preambles))
    (let ((p (col-next column)))
      (when (and (null p) (< (col-info column) +cr-code+))
        (cond ((al-cur-loop a)
               (setf p (lengthen-preamble a column)))
              (t
               (setf (col-info column) +cr-code+)
               (error-with "Extra alignment tab has been changed to \\cr"
                           "You have given more \\span or & marks than there were"
                           "in the preamble to the \\halign or \\valign now in progress."
                           "So I'll assume that you meant to type \\cr instead."))))
      (when (/= (col-info column) +span-code+)
        (tb:unsave eqtb)
        (tb:new-save-level eqtb +align-group+)
        (multiple-value-bind (u w) (package-cell a)
          (note-badness)
          (let ((n 0)
                (stretch (pk:packer-total-stretch packer))
                (shrink (pk:packer-total-shrink packer)))
            (cond ((not (eq (al-cur-span a) column))
                   (loop for q = (al-cur-span a) then (col-next q)
                         until (eq q column)
                         do (incf n))
                   (when (> n 65535)
                     (confusion "too many spans"))
                   (record-span-width (al-cur-span a) n w))
                  ((> w (nd:box-width (col-node column)))
                   (setf (nd:box-width (col-node column)) w)))
            (nd:retype-node u nd:+unset+ n)
            (let ((o (highest-order stretch)))
              (setf (nd:box-glue-order u) o
                    (nd:box-stretch u) (aref stretch o)))
            (let ((o (highest-order shrink)))
              (setf (nd:box-glue-sign u) o
                    (nd:box-shrink u) (aref shrink o))))
          (pop-nest)
          (tail-append u)
          (tail-append (copy-glue-node (col-glue column) +tab-skip-subtype+))
          (when (>= (col-info column) +cr-code+)
            (return-from fin-col t))
          (init-span p)))
      (setf align-state 1000000)
      (loop do (get-x-or-protected)
            while (= cur-cmd +spacer-cmd+))
      (setf (al-cur-align a) p)
      (init-col)
      nil)))

(defun fin-row ()
  (let ((a cur-alignment)
        (p (current-packer))
        (row nil))
    (cond ((= mode (- +hmode+))
           (setf row (with-pack-errors
                       (pk:filtered-hpack p cur-head cur-tail :group +fin-row-group+)))
           (note-badness)
           (pop-nest)
           (unless (eq (al-pre-adjust-head a) (al-pre-adjust-tail a))
             (append-list (al-pre-adjust-head a) (al-pre-adjust-tail a)))
           (append-to-vlist row "alignment")
           (unless (eq (al-adjust-head a) (al-adjust-tail a))
             (append-list (al-adjust-head a) (al-adjust-tail a))))
          (t
           (setf row (with-pack-errors
                       (pk:filtered-vpack p (nd:node-next cur-head)
                                          :max-depth (dimen-par +max-depth-code+)
                                          :group +fin-row-group+)))
           (note-badness)
           (pop-nest)
           (tail-append row)
           (setf space-factor 1000)))
    (nd:retype-node row nd:+unset+)
    (setf (nd:box-stretch row) 0)
    (begin-every-cr)
    (align-peek)))

(defun merge-span-widths (column)
  "Move the span widths of COLUMN to the next column, less what COLUMN itself takes up."
  (let* ((next (col-next column))
         (taken (i32 (+ (nd:box-width (col-node column))
                        (nd:spacing-width (col-glue column))))))
    (dolist (span (col-spans column))
      (let ((count (1- (car span)))
            (width (i32 (- (cdr span) taken))))
        (cond ((= count 0)
               (when (> width (nd:box-width (col-node next)))
                 (setf (nd:box-width (col-node next)) width)))
              (t (record-span-width next count width)))))
    (setf (col-spans column) '())))

(defun settle-column-widths (a)
  (loop for column = (al-first-column a) then (col-next column)
        while column
        do (let ((node (col-node column))
                 (glue (col-glue column)))
             (when (= (nd:box-width node) nd:+null-flag+)
               (setf (nd:box-width node) 0
                     (nd:spacing-width glue) 0
                     (nd:spacing-stretch glue) 0
                     (nd:spacing-shrink glue) 0
                     (nd:spacing-stretch-order glue) 0
                     (nd:spacing-shrink-order glue) 0))
             (when (col-spans column)
               (merge-span-widths column))
             (nd:retype-node node nd:+unset+ 0)
             (setf (nd:box-height node) 0
                   (nd:box-depth node) 0
                   (nd:box-glue-order node) 0
                   (nd:box-glue-sign node) 0
                   (nd:box-stretch node) 0
                   (nd:box-shrink node) 0))))

(defun swap-preamble-sizes (a to-height)
  (loop for column = (al-first-column a) then (col-next column)
        while column
        do (let ((node (col-node column)))
             (cond (to-height
                    (setf (nd:box-height node) (nd:box-width node)
                          (nd:box-width node) 0))
                   (t
                    (setf (nd:box-width node) (nd:box-height node)
                          (nd:box-height node) 0))))))

(defun package-preamble (a size pack-mode)
  "The prototype row: the preamble with its final widths, packed to the alignment's size."
  (let ((p (current-packer)))
    (setf (pk:packer-begin-line p) (- mode-line))
    (unwind-protect
         (prog1
             (with-pack-errors
               (cond ((= mode (- +vmode+))
                      (setf (pk:packer-overfull-rule p) 0)
                      (pk:hpack p (al-first-glue a) :size size :mode pack-mode))
                     (t
                      (swap-preamble-sizes a t)
                      (prog1 (pk:filtered-vpack p (al-first-glue a)
                                                :size size :mode pack-mode
                                                :max-depth (dimen-par +max-depth-code+)
                                                :group +preamble-group+)
                        (swap-preamble-sizes a nil)))))
           (note-badness))
      (setf (pk:packer-begin-line p) 0))))

(defun set-cell-glue (cell target horizontal)
  "Make the unset CELL a box whose glue is set as if its size were TARGET."
  (let ((natural (if horizontal (nd:box-width cell) (nd:box-height cell))))
    (flet ((ratio (excess total)
             (if horizontal
                 (coerce (/ (float excess 1d0) total) 'single-float)
                 (coerce (truncate excess total) 'single-float))))
      (cond ((= target natural)
             (setf (nd:box-glue-sign cell) 0
                   (nd:box-glue-order cell) 0
                   (nd:box-glue-set cell) 0f0))
            ((> target natural)
             (let ((stretch (nd:box-stretch cell)))
               (setf (nd:box-glue-sign cell) 1
                     (nd:box-glue-set cell)
                     (if (= stretch 0) 0f0 (ratio (- target natural) stretch)))))
            (t
             (let ((shrink (nd:box-shrink cell))
                   (order (nd:box-glue-sign cell)))
               (setf (nd:box-glue-order cell) order
                     (nd:box-glue-sign cell) 2
                     (nd:box-glue-set cell)
                     (cond ((= shrink 0) 0f0)
                           ((and (= order 0) (> (- natural target) shrink)) 1f0)
                           (t (ratio (- natural target) shrink))))))))))

(defun set-row (row prototype horizontal offset)
  "Set the glue of the unset ROW and of the unset boxes in it from the PROTOTYPE row. OFFSET is
the \\displayindent of an alignment in a display."
  (nd:retype-node row (if horizontal nd:+hlist+ nd:+vlist+) +align-row-list+)
  (if horizontal
      (setf (nd:box-width row) (nd:box-width prototype))
      (setf (nd:box-height row) (nd:box-height prototype)))
  (let ((sign (nd:box-glue-sign prototype))
        (order (nd:box-glue-order prototype))
        (set (nd:box-glue-set prototype)))
    (setf (nd:box-glue-order row) order
          (nd:box-glue-sign row) sign
          (nd:box-glue-set row) set
          (nd:box-shift row) offset)
    (let ((r (and (nd:box-list row) (nd:node-next (nd:box-list row))))
          (s (nd:node-next (nd:box-list prototype))))
      (unless (and r (= (nd:node-id r) nd:+unset+))
        (normal-error "alignment" "bad box"))
      (loop while r
            do (let* ((n (nd:node-subtype r))
                      (w (nd:box-width s))
                      (tt w)
                      (first nil)
                      (last nil))
                 (flet ((add (node)
                          (if last (nd:couple-nodes last node) (setf first node))
                          (setf last node)))
                   (loop repeat n
                         do (setf s (nd:node-next s))
                            (add (copy-glue-node s +tab-skip-subtype+))
                            (setf tt (i32 (+ tt (nd:spacing-width s))))
                            (cond ((= sign 1)
                                   (when (= (nd:spacing-stretch-order s) order)
                                     (setf tt (i32 (+ tt (c-round
                                                          (* set (float (nd:spacing-stretch s)
                                                                        1f0))))))))
                                  ((= sign 2)
                                   (when (= (nd:spacing-shrink-order s) order)
                                     (setf tt (i32 (- tt (c-round
                                                          (* set (float (nd:spacing-shrink s)
                                                                        1f0)))))))))
                            (setf s (nd:node-next s))
                            (let ((box (nd:new-null-box (int-par +text-direction-code+))))
                              (setf tt (i32 (+ tt (nd:box-width s))))
                              (cond (horizontal
                                     (setf (nd:node-subtype box) +align-cell-list+
                                           (nd:box-width box) (nd:box-width s)))
                                    (t
                                     (nd:retype-node box nd:+vlist+ +align-cell-list+)
                                     (setf (nd:box-height box) (nd:box-width s))))
                              (add box))))
                 (cond (horizontal
                        (setf (nd:box-height r) (nd:box-height row)
                              (nd:box-depth r) (nd:box-depth row))
                        (set-cell-glue r tt t)
                        (setf (nd:box-width r) w)
                        (nd:retype-node r nd:+hlist+ +align-cell-list+))
                       (t
                        (setf (nd:box-width r) (nd:box-width row))
                        (set-cell-glue r tt nil)
                        (setf (nd:box-height r) w)
                        (nd:retype-node r nd:+vlist+ +align-cell-list+)))
                 (setf (nd:box-shift r) 0)
                 (when first
                   (try-couple-nodes last (nd:node-next r))
                   (nd:couple-nodes r first)
                   (setf r last))
                 (setf r (nd:node-next (nd:node-next r))
                       s (nd:node-next (nd:node-next s))))))))

(defun fin-align ()
  (unless (= (cur-group) +align-group+)
    (confusion "align1"))
  (tb:unsave eqtb)
  (unless (= (cur-group) +align-group+)
    (confusion "align0"))
  (tb:unsave eqtb)
  (let ((a cur-alignment)
        (horizontal (= mode (- +vmode+)))
        (offset (if (= (ls-mode (aref nest (1- (nest-ptr)))) +mmode+)
                    (dimen-par +display-indent-code+)
                    0)))
    (settle-column-widths a)
    (decf (tb:save-ptr eqtb))
    (let ((prototype (package-preamble a (tb:saved-value eqtb 0)
                                       (if (= (tb:saved-level eqtb 0) 0) :exactly :additional)))
          (s cur-head)
          (q (nd:node-next cur-head)))
      (loop while q
            do (cond ((glyph-node-p q))
                     ((= (nd:node-id q) nd:+unset+)
                      (set-row q prototype horizontal offset))
                     ((= (nd:node-id q) nd:+rule+)
                      (when (= (nd:rule-width q) nd:+null-flag+)
                        (setf (nd:rule-width q) (nd:box-width prototype)))
                      (when (= (nd:rule-height q) nd:+null-flag+)
                        (setf (nd:rule-height q) (nd:box-height prototype)))
                      (when (= (nd:rule-depth q) nd:+null-flag+)
                        (setf (nd:rule-depth q) (nd:box-depth prototype)))
                      (when (/= offset 0)
                        (let ((r (nd:node-next q)))
                          (setf (nd:node-next q) nil
                                (nd:node-prev q) nil)
                          (setf q (with-pack-errors (pk:hpack (current-packer) q)))
                          (note-badness)
                          (setf (nd:box-shift q) offset
                                (nd:node-subtype q) +align-cell-list+)
                          (try-couple-nodes q r)
                          (nd:couple-nodes s q)))))
               (setf s q
                     q (nd:node-next q)))
      (nd:flush-node-list prototype))
    (pop-alignment)
    (let ((depth prev-depth)
          (list (nd:node-next cur-head))
          (tail cur-tail))
      (setf (nd:node-next cur-head) nil)
      (pop-nest)
      (cond ((= mode +mmode+)
             (finish-display-alignment list tail depth))
            (t
             (setf prev-depth depth)
             (when list
               (nd:couple-nodes cur-tail list)
               (setf cur-tail tail))
             (when (= mode +vmode+)
               (checked-page-filter "alignment")
               (build-page)))))))

(defun do-endv ()
  "The end of a <v_j> template, which must be the innermost unfinished token list."
  (flet ((finished-list-p (level)
           (and (= (tk:level-state level) tk:+state-token-list+)
                (>= (tk:level-loc level) (tk:level-tend level))))
         (v-template-p (level)
           (= (tk:level-token-type level) tk:+token-type-v-template+)))
    (let ((index (1- (input-ptr))))
      (loop while (and (> index 0)
                       (let ((level (input-level index)))
                         (and (finished-list-p level) (not (v-template-p level)))))
            do (decf index))
      (let ((level (input-level index)))
        (unless (and (finished-list-p level) (v-template-p level))
          (interwoven-preambles)))))
  (cond ((= (cur-group) +align-group+)
         (end-graf +align-group+)
         (when (fin-col)
           (fin-row)))
        (t (off-save))))
