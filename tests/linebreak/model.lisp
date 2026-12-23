(in-package :lisptex.linebreak.tests)

;;; An independent model of what a set of breaks costs: every sequence of legal breakpoints is
;;; tried, and each line is measured from the items between its two breaks. It knows nothing
;;; of active nodes or delta widths. It covers paragraphs in which no breakpoint lies among the
;;; items another break discards, and in which nothing has negative width.

(defun model-badness (excess total)
  (cond ((zerop excess) 0)
        ((<= total 0) 10000)
        (t (let ((r (cond ((<= excess 7230584) (truncate (* excess 297) total))
                          ((>= total 1663497) (truncate excess (truncate total 297)))
                          (t excess))))
             (if (> r 1290) 10000 (truncate (+ (* r r r) #x20000) #x40000))))))

(defun model-glyph-width (item)
  (fonts:metric-width (metric-of (second item) (third item))))

(defun discardable-item-p (item)
  (or (member (first item) '(:glue :pen :math))
      (and (eq (first item) :kern) (member (third item) '(1 3)))))

(defun legal-breaks (items)
  "Positions in ITEMS where a line may end, with the penalty of each."
  (let ((in-math nil))
    (loop for (item next) on items
          for previous = nil then current
          for current = item
          for i from 0
          do (when (eq (first item) :math) (setf in-math (zerop (second item))))
          when (case (first item)
                 (:glue (and (not in-math) previous (member (first previous) '(:g :box :disc))))
                 (:pen (< (second item) 10000))
                 (:kern (and (member (third item) '(1 3)) (not in-math) (eq (first next) :glue)))
                 (:math (and (not in-math) (eq (first next) :glue)))
                 (:disc t))
            collect (cons i (case (first item)
                              (:pen (second item))
                              (:disc (third item))
                              (t 0))))))

(defun add-item (item totals)
  "TOTALS is #(width stretch0..stretch4 shrink)."
  (ecase (first item)
    (:g (incf (aref totals 0) (model-glyph-width item)))
    (:kern (incf (aref totals 0) (second item)))
    ((:box :rule) (incf (aref totals 0) (second item)))
    (:glue
     (destructuring-bind (width stretch stretch-order shrink shrink-order subtype) (rest item)
       (declare (ignore shrink-order subtype))
       (incf (aref totals 0) width)
       (incf (aref totals (1+ stretch-order)) stretch)
       (incf (aref totals 6) shrink)))
    (:math (incf (aref totals 0) (third item)))
    (:disc (dolist (part (sixth item)) (add-item part totals)))
    ((:pen :par :mark :adjust :boundary :dir))))

(defun line-totals (items from to params)
  "The material of a line that starts after the break at FROM (NIL at the start of the
paragraph) and ends at the break at TO (NIL at its end)."
  (let ((totals (make-array 7 :initial-element 0))
        (vector (coerce items 'vector))
        (start 0)
        (end (if to to (length items))))
    (dolist (skip (list (parameter params :left-skip) (parameter params :right-skip)))
      (incf (aref totals 0) (first skip))
      (incf (aref totals (1+ (third skip))) (second skip))
      (incf (aref totals 6) (fourth skip)))
    (when from
      (setf start (1+ from))
      (let ((broken (aref vector from)))
        (if (and (eq (first broken) :disc) (fifth broken))
            (dolist (part (fifth broken)) (add-item part totals))
            (loop while (and (< start end) (discardable-item-p (aref vector start)))
                  do (incf start)))))
    (loop for i from start below end
          do (add-item (aref vector i) totals))
    (when (and to (eq (first (aref vector to)) :disc))
      (dolist (part (fourth (aref vector to))) (add-item part totals)))
    totals))

(defun model-line-width (params line)
  (let ((hsize (parameter params :hsize))
        (shape (parameter params :par-shape))
        (indent (parameter params :hang-indent))
        (after (parameter params :hang-after)))
    (cond (shape (cdr (nth (min (1- line) (1- (length shape))) shape)))
          ((zerop indent) hsize)
          ((if (minusp after) (<= line (- after)) (> line after)) (- hsize (abs indent)))
          (t hsize))))

(defun line-quality (totals width)
  "Badness and fitness class of a line; the badness is 10001 if it cannot shrink enough."
  (let ((shortfall (- width (aref totals 0))))
    (cond ((> shortfall 0)
           (if (some #'plusp (subseq totals 2 6))
               (values 0 2)
               (let ((b (model-badness shortfall (aref totals 1))))
                 (values b (cond ((> b 99) 0) ((> b 12) 1) (t 2))))))
          ((> (- shortfall) (aref totals 6)) (values 10001 3))
          (t (let ((b (model-badness (- shortfall) (aref totals 6))))
               (values b (if (> b 12) 3 2)))))))

(defun line-demerits (params badness penalty hyphens fitness previous-fitness lastp)
  (let* ((d (+ (parameter params :line-penalty) badness))
         (d (if (>= (abs d) 10000) 100000000 (* d d))))
    (cond ((> penalty 0) (incf d (* penalty penalty)))
          ((< -10000 penalty 0) (decf d (* penalty penalty))))
    (when (= hyphens 2)
      (incf d (parameter params (if lastp :final-hyphen-demerits :double-hyphen-demerits))))
    (when (> (abs (- fitness previous-fitness)) 1)
      (incf d (parameter params :adj-demerits)))
    d))

(defun feasible-sequences (case)
  "(line-count . demerits) of every way to break CASE without a line worse than the tolerance."
  (let* ((items (case-items case))
         (params (case-params case))
         (vector (coerce items 'vector))
         (breaks (legal-breaks items))
         (threshold (min 10000 (parameter params :tolerance)))
         (found '()))
    (labels ((disc-at-p (position)
               (and position (eq (first (aref vector position)) :disc)))
             (walk (from remaining line fitness demerits)
               (flet ((consider (to penalty more)
                        (multiple-value-bind (badness fit)
                            (line-quality (line-totals items from to params)
                                          (model-line-width params line))
                          (when (<= badness threshold)
                            (let ((total (+ demerits
                                            (line-demerits
                                             params badness (if to penalty -10000)
                                             (if (and (disc-at-p from) (or (null to) (disc-at-p to)))
                                                 2
                                                 0)
                                             fit fitness (null to)))))
                              (if to
                                  (walk to more (1+ line) fit total)
                                  (push (cons line total) found)))))))
                 (loop for ((to . penalty) . more) on remaining
                       do (consider to penalty more)
                          (when (<= penalty -10000) (return-from walk)))
                 (consider nil 0 nil))))
      (walk nil breaks 1 2 0))
    found))

(defun model-expectation (case)
  "The demerits and looseness the breaker must report, or NIL if the model cannot say: nothing
is feasible, the best demerits are reached with different numbers of lines, or the looseness
cannot be met, which sends TeX into another pass. The paragraphs have an emergency stretch of
1sp: without one the only pass is the final one, in which TeX gives a line no demerits when it
ends at a forced break and starts at the only active breakpoint."
  (let ((sequences (feasible-sequences case))
        (looseness (parameter (case-params case) :looseness)))
    (when sequences
      (let* ((best (reduce #'min sequences :key #'cdr))
             (counts (remove-duplicates
                      (loop for (lines . demerits) in sequences
                            when (= demerits best) collect lines))))
        (cond ((zerop looseness) (list best 0))
              ((rest counts) nil)
              (t
               (let* ((base (first counts))
                      (differences (remove-duplicates
                                    (loop for (lines) in sequences collect (- lines base))))
                      (reachable (remove-if-not (lambda (d)
                                                  (if (plusp looseness)
                                                      (<= 0 d looseness)
                                                      (<= looseness d 0)))
                                                differences))
                      (actual (if (plusp looseness)
                                  (reduce #'max reachable)
                                  (reduce #'min reachable))))
                 (and (= actual looseness)
                      (list (loop for (lines . demerits) in sequences
                                  when (= (- lines base) actual) minimize demerits)
                            actual)))))))))

;;; Paragraphs the model covers.

(defun model-word ()
  (loop for i from 0 to (between 0 4)
        when (and (plusp i) (chance 0.3))
          collect (list :disc (pick 0 1 2 3) (pick 50 0 -40 200)
                        (and (chance 0.9) (list (list :g 1 45)))
                        (and (chance 0.2) (random-text 1 2))
                        (and (chance 0.2) (random-text 1 2)))
        collect (random-letter 1)))

(defun model-space ()
  (list :glue (between 150000 300000) (between 0 200000) 0 (between 0 100000) 0 0))

(defun model-separator ()
  (case (random 10)
    (0 (list (list :pen (pick 0 100 -100 300 -10000 10000)) (model-space)))
    (1 (list (list :kern (between 0 100000) 1) (model-space)))
    (2 (append (list (model-space) (list :math 0 (pick 0 50000) 0 0 0))
               (random-text 1 2)
               (list (model-space))
               (random-text 1 2)
               (list (list :math 1 (pick 0 50000) 0 0 0) (model-space))))
    (3 (list (model-space) (list :box (between 0 400000) 0 0) (model-space)))
    (t (list (model-space)))))

(defun random-model-case (&optional (looseness 0))
  (let ((hsize (pt (between 40 160))))
    (list :items (append (list '(:par 0 0 0 nil nil))
                         (loop with words = (between 1 6)
                               for i from 1 to words
                               append (model-word)
                               when (< i words) append (model-separator))
                         *paragraph-end*)
          :params (list :hsize hsize
                        :emergency-stretch 1
                        :tolerance (pick 10000 10000 10000 2000 500 200)
                        :looseness looseness
                        :line-penalty (pick 10 0 50 200)
                        :adj-demerits (pick 0 10000 3000)
                        :double-hyphen-demerits (pick 0 10000 2500)
                        :final-hyphen-demerits (pick 0 5000 1700)
                        :hang-indent (pick 0 0 (pt 15) (- (pt 10)))
                        :hang-after (pick 1 2 -1 -2)
                        :par-shape (and (chance 0.2)
                                        (loop repeat (between 1 3)
                                              collect (cons 0 (- hsize (pt (between 0 30))))))
                        :left-skip (pick '(0 0 0 0 0) '(0 0 0 0 0) '(65536 30000 0 10000 0))
                        :right-skip (pick '(0 0 0 0 0) '(0 0 0 0 0) '(32768 50000 0 0 0))))))

(defun model-covers-p (case)
  "TeX drops a breakpoint as soon as a line to some later break cannot shrink enough, so its
choice is only minimal if lines never get shorter further on, and its line widths are only those
of the model if no breakpoint lies among what another break discards. True if CASE is such a
paragraph: a discretionary is followed by a glyph and its pre-break text is no wider than its
replacement and that glyph, nothing after a break up to the first box is a breakpoint itself,
and the pass that finds the breaks is not the final one."
  (let* ((items (case-items case))
         (vector (coerce items 'vector))
         (breaks (mapcar #'car (legal-breaks items))))
    (flet ((width (parts)
             (let ((totals (make-array 7 :initial-element 0)))
               (dolist (part parts (aref totals 0)) (add-item part totals)))))
      (and (plusp (parameter (case-params case) :emergency-stretch))
           (minusp (parameter (case-params case) :pretolerance))
           (loop for i in breaks
                 for item = (aref vector i)
                 always (if (eq (first item) :disc)
                            (let ((next (and (< (1+ i) (length vector)) (aref vector (1+ i)))))
                              (and next (eq (first next) :g)
                                   (<= (width (fourth item))
                                       (+ (width (sixth item)) (width (list next))))))
                            (loop for j from (1+ i) below (length vector)
                                  while (discardable-item-p (aref vector j))
                                  never (member j breaks))))))))
