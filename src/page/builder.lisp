(in-package :lisptex.page)

(deftype page-totals () '(simple-array halfword (8)))

(defconstant +goal+ 0)
(defconstant +total+ 1)
(defconstant +shrink+ 6)
(defconstant +depth+ 7)

(defconstant +top-skip-code+ 9)
(defconstant +split-top-skip-code+ 10)
(defconstant +no-insert-class+ 65535)

(defun make-insert-sentinel ()
  (let ((head (new-node +split-insert+ +no-insert-class+)))
    (setf (node-next head) head)
    head))

(defstruct (page-builder (:constructor %make-page-builder) (:conc-name builder-))
  "The global variables of buildpage.c and of the splitting part of packaging.c."
  (host nil)
  (packer nil :type pack:packer)
  (printer nil :type (or null printer))
  (marks nil :type marks)
  (buildpage-filter nil :type (or null function symbol))
  (build-page-insert nil :type (or null function symbol))
  (contribution-head (new-node +temp+) :type node)
  (contribution-tail nil :type (or null node))
  (page-head (new-node +glue+) :type node)
  (page-tail nil :type (or null node))
  (insert-head (make-insert-sentinel) :type node)
  (hold-head (new-node +temp+) :type node)
  (contents +empty+ :type (integer 0 2))
  (so-far (make-array 8 :element-type 'halfword :initial-element 0) :type page-totals)
  (max-depth 0 :type halfword)
  (best-break nil :type (or null node))
  (least-cost 0 :type halfword)
  (best-size 0 :type halfword)
  (best-height-plus-depth 0 :type halfword)
  (last-glue nil :type (or null node))
  (last-penalty 0 :type halfword)
  (last-kern 0 :type halfword)
  (last-node-type -1 :type halfword)
  (insert-penalties 0 :type halfword)
  (dead-cycles 0 :type halfword)
  (output-active nil :type boolean)
  (page-discards nil :type (or null node))
  (page-discards-tail nil :type (or null node))
  (split-discards nil :type (or null node)))

(defun start-new-page (builder)
  (setf (builder-contents builder) +empty+
        (builder-page-tail builder) (builder-page-head builder)
        (node-next (builder-page-head builder)) nil
        (builder-last-glue builder) nil
        (builder-last-penalty builder) 0
        (builder-last-kern builder) 0
        (builder-last-node-type builder) -1
        (aref (builder-so-far builder) +depth+) 0
        (builder-max-depth builder) 0)
  builder)

(defun make-page-builder (host &key (packer (pack:make-packer)) (printer (pack:packer-printer packer))
                                 (marks (make-marks host)) buildpage-filter build-page-insert)
  "A builder with an empty page. PACKER packs the output box, the insertion boxes and the boxes of
\\vsplit; PRINTER receives the lines of \\tracingpages and the displays of deleted boxes."
  (let ((builder (%make-page-builder :host host :packer packer :printer printer :marks marks
                                     :buildpage-filter buildpage-filter
                                     :build-page-insert build-page-insert)))
    (setf (builder-contribution-tail builder) (builder-contribution-head builder))
    (start-new-page builder)))

(defun contribution-head (builder)
  "The node before the contribution list: the head of the outermost vertical list."
  (builder-contribution-head builder))
(defun contribution-list (builder) (node-next (builder-contribution-head builder)))
(defun contribution-tail (builder) (builder-contribution-tail builder))
(defun page-head (builder) (builder-page-head builder))
(defun page-list (builder) (node-next (builder-page-head builder)))
(defun page-tail (builder) (builder-page-tail builder))
(defun page-insert-head (builder) (builder-insert-head builder))
(defun hold-head (builder) (builder-hold-head builder))
(defun page-contents (builder) (builder-contents builder))
(defun page-max-depth (builder) (builder-max-depth builder))
(defun best-page-break (builder) (builder-best-break builder))
(defun least-page-cost (builder) (builder-least-cost builder))
(defun best-size (builder) (builder-best-size builder))
(defun best-height-plus-depth (builder) (builder-best-height-plus-depth builder))
(defun output-active-p (builder) (builder-output-active builder))
(defun last-glue (builder) (builder-last-glue builder))
(defun last-penalty (builder) (builder-last-penalty builder))
(defun last-kern (builder) (builder-last-kern builder))
(defun last-node-type (builder) (builder-last-node-type builder))
(defun page-discards (builder) (builder-page-discards builder))
(defun split-discards (builder) (builder-split-discards builder))

(defun dead-cycles (builder) (builder-dead-cycles builder))
(defun (setf dead-cycles) (value builder) (setf (builder-dead-cycles builder) value))
(defun insert-penalties (builder) (builder-insert-penalties builder))
(defun (setf insert-penalties) (value builder) (setf (builder-insert-penalties builder) value))

(defun set-contribution-tail (builder tail)
  (setf (builder-contribution-tail builder) tail)
  (contribution-tail-changed (builder-host builder) tail))

(defun append-contribution (builder node)
  "Append the list NODE to the contribution list, as tail_append does in the outermost list."
  (couple-nodes (builder-contribution-tail builder) node)
  (setf (builder-contribution-tail builder) (tail-of-list node))
  node)

(defun take-page-discards (builder)
  "The list \\pagediscards unpacks, which is then empty."
  (prog1 (builder-page-discards builder)
    (setf (builder-page-discards builder) nil
          (builder-page-discards-tail builder) nil)))

(defun take-split-discards (builder)
  (prog1 (builder-split-discards builder)
    (setf (builder-split-discards builder) nil)))

(defun page-dimension-index (designator)
  (if (integerp designator)
      designator
      (ecase designator
        (:goal 0) (:total 1) (:stretch 2) (:fil-stretch 3) (:fill-stretch 4) (:filll-stretch 5)
        (:shrink 6) (:depth 7))))

(defun raw-page-dimen (builder designator)
  "An entry of page_so_far: 0 or :GOAL, 1 or :TOTAL, 2 to 5 the stretch by order, 6 or :SHRINK,
7 or :DEPTH."
  (aref (builder-so-far builder) (page-dimension-index designator)))

(defun (setf raw-page-dimen) (value builder designator)
  (setf (aref (builder-so-far builder) (page-dimension-index designator)) value))

(defun page-dimen (builder designator)
  "What \\pagegoal, \\pagetotal and the like give: an empty page has the largest goal and
nothing else, except inside the output routine."
  (let ((index (page-dimension-index designator)))
    (cond ((or (/= (builder-contents builder) +empty+) (builder-output-active builder))
           (aref (builder-so-far builder) index))
          ((zerop index) arith:+max-dimen+)
          (t 0))))

(defun (setf page-dimen) (value builder designator)
  (setf (raw-page-dimen builder designator) value))

(defmacro page-total (builder) `(aref (builder-so-far ,builder) +total+))
(defmacro page-goal (builder) `(aref (builder-so-far ,builder) +goal+))
(defmacro page-shrink (builder) `(aref (builder-so-far ,builder) +shrink+))
(defmacro page-depth (builder) `(aref (builder-so-far ,builder) +depth+))

(defun put-fresh-text (printer text)
  (pack:put-fresh-line printer)
  (put-text printer text))

(defun put-character (printer character)
  (put-code printer (char-code character)))

(defun print-totals (builder printer)
  (let ((totals (builder-so-far builder)))
    (put-scaled printer (aref totals +total+))
    (loop for index from 2 to 5
          for unit in '("" "fil" "fill" "filll")
          unless (zerop (aref totals index))
            do (put-text printer " plus ")
               (put-scaled printer (aref totals index))
               (put-text printer unit))
    (unless (zerop (aref totals +shrink+))
      (put-text printer " minus ")
      (put-scaled printer (aref totals +shrink+)))))

(defun tracing-printer (builder)
  "The printer, if \\tracingpages asks for the builder's commentary."
  (and (plusp (parameter (builder-host builder) :tracing-pages))
       (builder-printer builder)))

(defmacro with-diagnostic ((printer builder &key blank-line) &body body)
  `(let ((,printer (tracing-printer ,builder)))
     (when ,printer
       (pack:begin-diagnostic ,printer)
       ,@body
       (pack:end-diagnostic ,printer ,blank-line))))

(defun freeze-page-specs (builder contents)
  (let ((host (builder-host builder)) (totals (builder-so-far builder)))
    (setf (builder-contents builder) contents
          (builder-max-depth builder) (parameter host :max-depth)
          (builder-least-cost builder) +awful-bad+)
    (fill totals 0)
    (setf (aref totals +goal+) (parameter host :vsize))
    (with-diagnostic (printer builder)
      (put-fresh-text printer "%% goal height=")
      (put-scaled printer (aref totals +goal+))
      (put-text printer ", max depth=")
      (put-scaled printer (builder-max-depth builder)))))

(defun report (builder id message &rest help)
  (report-page-error (builder-host builder) id message help))

(defun box-error (builder number)
  "The second half of an error about \\box NUMBER: show the box and delete it."
  (let* ((host (builder-host builder))
         (printer (builder-printer builder))
         (box (box-register host number)))
    (when printer
      (pack:begin-diagnostic printer)
      (put-fresh-text printer "The following box has been deleted:")
      (show-box printer box)
      (pack:end-diagnostic printer t))
    (flush-node-list box)
    (setf (box-register host number) nil)))

(defun ensure-vbox (builder number)
  (let ((box (box-register (builder-host builder) number)))
    (when (and box (= (node-id box) +hlist+))
      (report builder :insert-into-hbox "Insertions can only be added to a vbox"
              "Tut tut: You're trying to \\insert into a"
              "\\box register that now contains an \\hbox."
              "Proceed, and I'll discard its present contents.")
      (box-error builder number))))

(defun parameter-glue (spec code)
  "new_skip_param: glue with the values of the parameter numbered CODE, which may be NIL."
  (if spec
      (new-parameter-glue spec code)
      (new-node +glue+ (1+ code))))

(defun run-page-filter (builder context)
  "The buildpage_filter callback, which the engine runs before most calls of BUILD-PAGE. CONTEXT
is LuaTeX's name of the occasion, such as :BOX, :PENALTY, :INSERT, :VMODE-PAR or :END."
  (let ((filter (builder-buildpage-filter builder)))
    (when filter (funcall filter context))))
