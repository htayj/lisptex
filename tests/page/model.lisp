(in-package :lisptex.page.tests)

;;; A model of the best break that measures every candidate prefix from scratch, where the builder
;;; keeps running totals. It works on items, not nodes.

(defun item-kind (item)
  (case (first item)
    ((:box :rule) :box)
    (t (first item))))

(defun measure-prefix (items max-depth)
  "Natural height, stretch by order (a vector of five), shrink and depth of ITEMS stacked up. The
depth limit matters only once there is an item, also when it is negative."
  (let ((height 0) (depth 0) (stretch (make-array 5 :initial-element 0)) (shrink 0))
    (dolist (item items)
      (ecase (item-kind item)
        (:box (incf height (+ depth (second item)))
         (setf depth (third item)))
        (:glue (incf height (+ depth (second item)))
         (setf depth 0)
         (incf (aref stretch (fourth item)) (third item))
         (incf shrink (fifth item)))
        (:kern (incf height (+ depth (second item)))
         (setf depth 0))
        ((:penalty :mark :special) nil)))
    (when (and items (> depth max-depth))
      (incf height (- depth max-depth))
      (setf depth max-depth))
    (values height stretch shrink depth)))

(defun model-badness (height goal finite-stretch infinite-stretch-p shrink)
  (cond ((< height goal)
         (if infinite-stretch-p 0 (arith:badness (- goal height) finite-stretch)))
        ((> (- height goal) shrink) +awful-bad+)
        (t (arith:badness (- height goal) shrink))))

(defun model-cost (badness penalty)
  (cond ((= badness +awful-bad+) +awful-bad+)
        ((<= penalty -10000) penalty)
        ((< badness 10000) (+ badness penalty))
        (t 100000)))

(defun legal-break-penalty (items index)
  "The penalty of a break before item INDEX, or NIL if there is none."
  (let ((item (nth index items))
        (previous (and (plusp index) (nth (1- index) items)))
        (next (nth (1+ index) items)))
    (case (item-kind item)
      (:penalty (second item))
      (:glue (and previous (member (item-kind previous) '(:box :mark :special)) 0))
      (:kern (and next (eq (item-kind next) :glue) 0)))))

(defun best-break (items goal max-depth &key lump-first-order)
  "Index of the item to break before, or the length of ITEMS for the end, with the natural height
plus depth of that prefix. Candidates are tried in order until one is forced or does not fit; the
last of the cheapest wins. LUMP-FIRST-ORDER counts fi stretch with fil as the page builder does."
  (let ((best nil) (least +awful-bad+) (best-size 0))
    (loop for index from 0 to (length items)
          for penalty = (if (= index (length items))
                            -10000
                            (legal-break-penalty items index))
          do (when (and penalty (< penalty 10000))
               (multiple-value-bind (height stretch shrink depth)
                   (measure-prefix (subseq items 0 index) max-depth)
                 (let* ((infinite (if lump-first-order
                                      (or (/= 0 (+ (aref stretch 1) (aref stretch 2)))
                                          (/= 0 (aref stretch 3)) (/= 0 (aref stretch 4)))
                                      (some #'plusp (map 'list #'abs (subseq stretch 1)))))
                        (cost (model-cost (model-badness height goal (aref stretch 0) infinite
                                                         shrink)
                                          penalty)))
                   (when (<= cost least)
                     (setf best index least cost best-size (+ height depth)))
                   (when (or (= cost +awful-bad+) (<= penalty -10000))
                     (return))))))
    (values best best-size least)))

(defun discardable-item-p (item)
  (member (item-kind item) '(:glue :kern :penalty)))

(defun page-items (items top-skip)
  "The items of a fresh page made from ITEMS: what precedes the first box loses its glue, kerns and
penalties, and the box gets the top skip in front. The second value maps positions in the
result to positions in ITEMS (NIL for the top skip)."
  (let ((first-box (position :box items :key #'item-kind)))
    (if (null first-box)
        (let ((kept (loop for item in items for i from 0
                          unless (discardable-item-p item) collect (cons item i))))
          (values (mapcar #'car kept) (mapcar #'cdr kept)))
        (let* ((before (loop for item in (subseq items 0 first-box) for i from 0
                             unless (discardable-item-p item) collect (cons item i)))
               (box (nth first-box items))
               (skip (list* :glue (max 0 (- (first top-skip) (second box))) (rest top-skip))))
          (values (append (mapcar #'car before) (list skip) (nthcdr first-box items))
                  (append (mapcar #'cdr before) (list nil)
                          (loop for i from first-box below (length items) collect i)))))))

(defun model-pages (items vsize max-depth top-skip)
  "Split ITEMS, which end in a forced break, into pages: for each the positions in ITEMS of what
it holds."
  (let ((pages '()) (start 0))
    (loop
      (let ((rest (nthcdr start items)))
        (unless (find :box rest :key #'item-kind)
          (return (nreverse pages)))
        (multiple-value-bind (page positions) (page-items rest top-skip)
          (let* ((break (best-break page vsize max-depth :lump-first-order t))
                 (kept (remove nil (subseq positions 0 break))))
            (push (mapcar (lambda (position) (+ start position)) kept) pages)
            (setf start (+ start (or (find-if #'identity (nthcdr break positions))
                                     (length rest))))))))))
