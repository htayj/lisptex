(in-package :lisptex.page.tests)

;;; The part of TeX's main control that feeds the page builder, for the items of material.lisp:
;;; which commands call build_page, what an \insert group and \vsplit leave behind, and the
;;; output routines of RANDOM-OUTPUT.

(defclass page-log (log-printer) ())

(defmethod pack:put-fresh-line ((printer page-log))
  (when (plusp (log-offset printer)) (put-line-break printer)))

(defclass test-host (simple-host)
  ((printer :initarg :printer :initform nil :reader host-printer)
   (output-pending :initform nil :accessor output-pending)))

(defmethod start-output ((host test-host))
  (setf (output-pending host) t))

(defmethod report-page-error ((host test-host) id message help &key ignored)
  (declare (ignore help ignored))
  (push id (host-errors host))
  (let ((printer (host-printer host)))
    (when printer
      (pack:put-fresh-line printer)
      (put-text printer (format nil "! ~a." message))
      (put-line-break printer))))

(defstruct driver
  host builder packer printer case
  (output-body nil)
  (reinserted 0)
  (pages '()))

(defun case-classes (case) (mapcar #'first (getf case :classes)))

(defun make-case-driver (case &key printer output-body shipper)
  (let* ((host (make-instance 'test-host :printer printer))
         (packer (pack:make-packer :printer printer :vbadness 10000 :vfuzz arith:+max-dimen+
                                   :hbadness 10000))
         (driver (make-driver :host host :packer packer :printer printer :case case
                              :output-body output-body)))
    (dolist (name '(:vsize :max-depth :split-max-depth :holding-inserts :saving-vdiscards
                    :max-dead-cycles))
      (setf (parameter host name) (getf case name)))
    (setf (parameter host :tracing-pages) (if printer 1 0)
          (glue-parameter host :top-skip) (make-spec (getf case :top-skip))
          (glue-parameter host :split-top-skip) (make-spec (getf case :split-top-skip)))
    (loop for (class count dimen skip) in (getf case :classes)
          do (setf (insert-count host class) count
                   (insert-dimen host class) dimen
                   (insert-skip host class) (make-spec skip)))
    (setf (driver-builder driver) (make-page-builder host :packer packer :printer printer)
          (host-shipper host) (lambda (box)
                                (funcall shipper driver box)
                                (setf (dead-cycles (driver-builder driver)) 0)))
    (unless (eq (first (getf case :output)) :none)
      (setf (host-output-routine host) t))
    driver))

(defun run-output (driver)
  (let ((builder (driver-builder driver)))
    (setf (output-pending (driver-host driver)) nil)
    (let ((list (funcall (driver-output-body driver) driver)))
      (resume-after-output builder list)
      (run-page-filter builder :after-output)
      (build-page builder))))

(defun build (driver context)
  (let ((builder (driver-builder driver)))
    (run-page-filter builder context)
    (build-page builder)
    (loop while (output-pending (driver-host driver))
          do (run-output driver))))

(defun insert-node (driver item)
  (destructuring-bind (class cost split-top-skip split-max-depth items) (rest item)
    (let* ((measure (pack:vpack (driver-packer driver) (simple-list items)))
           (insertion (new-node +ins+ class)))
      (setf (ins-height insertion) (+ (box-height measure) (box-depth measure))
            (ins-list insertion) (box-list measure)
            (ins-split-top insertion) (make-spec split-top-skip)
            (ins-depth insertion) split-max-depth
            (ins-cost insertion) cost
            (box-list measure) nil)
      (flush-node measure)
      insertion)))

(defun set-parameter (driver name value)
  (let ((host (driver-host driver)))
    (if (consp name)
        (ecase (first name)
          (:count (setf (insert-count host (second name)) value))
          (:dimen (setf (insert-dimen host (second name)) value)))
        (setf (parameter host name) value))))

(defun fill-register (driver number)
  "\\setbox NUMBER\\hbox{}"
  (let ((host (driver-host driver)))
    (flush-node-list (box-register host number))
    (setf (box-register host number) (simple-node '(:box 0 0 0)))))

(defun show-register (driver number)
  "What \\showbox prints before its error message."
  (let ((printer (driver-printer driver))
        (box (box-register (driver-host driver) number)))
    (pack:begin-diagnostic printer)
    (pack:put-fresh-line printer)
    (put-text printer "> \\box")
    (put-integer printer number)
    (put-code printer (char-code #\=))
    (if box (show-box printer box) (put-text printer "void"))
    (pack:end-diagnostic printer t)))

(defun log-write (driver text)
  "\\immediate\\write-1{TEXT}"
  (let ((printer (driver-printer driver)))
    (pack:put-fresh-line printer)
    (put-string printer text)
    (put-line-break printer)))

(defun points (scaled)
  (format nil "~apt" (arith:format-scaled scaled)))

(defun glue-text (glue)
  (with-output-to-string (s)
    (put-spec (make-instance 'stream-printer :stream s) glue "pt")))

(defun page-dimens-text (builder)
  (format nil "~{~a~^:~}" (loop for index below 8 collect (points (page-dimen builder index)))))

(defun last-items-text (builder)
  "\\lastpenalty, \\lastkern and \\lastskip in the outermost vertical list."
  (let ((tail (contribution-tail builder)))
    (if (eq tail (contribution-head builder))
        (format nil "~d:~a:~a" (last-penalty builder) (points (last-kern builder))
                (glue-text (last-glue builder)))
        (format nil "~d:~a:~a"
                (if (penalty-p tail) (penalty-amount tail) 0)
                (points (if (kern-p tail) (kern-width tail) 0))
                (glue-text (and (glue-p tail) tail))))))

(defun write-status (driver)
  (let ((builder (driver-builder driver)))
    (log-write driver (format nil "@T ~a:~d:~d:~d:~a"
                               (page-dimens-text builder) (insert-penalties builder)
                               (dead-cycles builder) (host-output-penalty (driver-host driver))
                               (last-items-text builder)))))

(defun marks-text (builder &rest kinds)
  (format nil "~{~a~^:~}"
          (loop for class in *mark-classes*
                append (loop for kind in kinds
                             collect (or (mark-text (builder-marks builder) kind class) "")))))

(defun show-list-as-box (driver list)
  "\\setbox3\\vbox{LIST}\\showbox3"
  (let ((host (driver-host driver)))
    (flush-node-list (box-register host 3))
    (setf (box-register host 3) (pack:vpack (driver-packer driver) list))
    (show-register driver 3)))

(defun split-box (driver item)
  (destructuring-bind (height mode items back) (rest item)
    (let ((host (driver-host driver)) (builder (driver-builder driver)))
      (flush-node-list (box-register host 1))
      (flush-node-list (box-register host 2))
      (setf (box-register host 1) (pack:vpack (driver-packer driver) (simple-list items))
            (box-register host 2) (vsplit builder 1 height mode))
      (when (driver-printer driver)
        (show-register driver 1)
        (show-register driver 2)
        (when (plusp (parameter host :saving-vdiscards))
          (show-list-as-box driver (take-split-discards builder)))
        (log-write driver (format nil "@S ~a" (marks-text builder :split-first :split-bot))))
      (when (and back (box-register host 2))
        (append-contribution builder (box-register host 2))
        (setf (box-register host 2) nil)
        (build driver :box)))))

(defun feed (driver item)
  (let ((builder (driver-builder driver)))
    (ecase (first item)
      (:box
       (append-contribution builder (simple-node item))
       (build driver :box))
      ((:rule :glue :kern :mark :special) (append-contribution builder (simple-node item)))
      (:fill (fill-register driver (second item)))
      (:penalty
       (append-contribution builder (simple-node item))
       (build driver :penalty))
      (:insert
       (append-contribution builder (insert-node driver item))
       (build driver :insert))
      (:vsplit (split-box driver item))
      (:set (set-parameter driver (second item) (third item)))
      (:status (when (driver-printer driver) (write-status driver))))))

(defun feed-node (driver node context)
  "Append a ready-made NODE and let the builder run if CONTEXT is not NIL."
  (append-contribution (driver-builder driver) node)
  (when context (build driver context)))

(defun finish-job (driver)
  "What \\end does while anything is left: an empty box, \\vfill and a penalty of -2^30."
  (let ((builder (driver-builder driver)))
    (loop repeat 100
          until (and (null (page-list builder)) (null (contribution-list builder))
                     (zerop (dead-cycles builder)))
          do (append-contribution builder (simple-node '(:box 0 0 0)))
             (append-contribution builder (simple-node '(:glue 0 65536 3 0 0)))
             (append-contribution builder (new-penalty (- (ash 1 30))))
             (build driver :end))))

;;; The output routines of the oracle cases

(defun void-register (driver number)
  (let ((host (driver-host driver)))
    (flush-node-list (box-register host number))
    (setf (box-register host number) nil)))

(defun unpack-register (driver number)
  "\\unvbox: the list of the box, which goes away."
  (let* ((host (driver-host driver)) (box (box-register host number)))
    (when box
      (prog1 (box-list box)
        (setf (box-list box) nil
              (box-register host number) nil)
        (flush-node box)))))

(defun consume-page (driver void-inserts reset-cycles)
  (void-register driver 255)
  (when void-inserts
    (dolist (class (case-classes (driver-case driver))) (void-register driver class)))
  (when reset-cycles
    (setf (dead-cycles (driver-builder driver)) 0))
  nil)

(defun reinsert-page (driver times vsize void-inserts)
  (let ((host (driver-host driver)))
    (cond ((< (driver-reinserted driver) times)
           (incf (driver-reinserted driver))
           (setf (parameter host :vsize) vsize)
           (let ((list (unpack-register driver 255))
                 (penalty (new-penalty (host-output-penalty host))))
             (when void-inserts
               (dolist (class (case-classes (driver-case driver))) (void-register driver class)))
             (cond (list (couple-nodes (tail-of-list list) penalty) list)
                   (t penalty))))
          (t (consume-page driver void-inserts t)))))

(defun traced-output (driver)
  "The output routine of an oracle case: show the boxes and the state, then end as the case says."
  (let* ((case (driver-case driver))
         (builder (driver-builder driver))
         (host (driver-host driver)))
    (show-register driver 255)
    (dolist (class (case-classes case)) (show-register driver class))
    (when (plusp (getf case :saving-vdiscards))
      (show-list-as-box driver (take-page-discards builder)))
    (log-write driver (format nil "@O ~a:~d:~d:~d:~a"
                               (marks-text builder :top :first :bot)
                               (host-output-penalty host) (insert-penalties builder)
                               (dead-cycles builder) (page-dimens-text builder)))
    (destructuring-bind (kind &rest arguments) (getf case :output)
      (ecase kind
        (:consume (apply #'consume-page driver arguments))
        (:reinsert (apply #'reinsert-page driver arguments))))))

(defun traced-shipout (driver box)
  "ship_out under \\tracingoutput with the page number callbacks set."
  (let ((printer (driver-printer driver)))
    (pack:begin-diagnostic printer)
    (show-box printer box)
    (pack:end-diagnostic printer t)
    (flush-node-list box)))

(defun run-case (case)
  "The log lisptex-page writes for CASE between the start and end markers."
  (let* ((printer (make-instance 'page-log :depth 100 :breadth 1000))
         (driver (make-case-driver case :printer printer :output-body #'traced-output
                                        :shipper #'traced-shipout)))
    (dolist (item (getf case :items)) (feed driver item))
    (pack:put-fresh-line printer)
    (get-output-stream-string (log-octets printer))))
