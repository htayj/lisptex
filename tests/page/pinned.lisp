(in-package :lisptex.page.tests)

;;; Fixed examples: accessors, hooks, errors, and cases the generated tests found.

(defun plain-builder (&rest parameters)
  (let ((host (make-instance 'simple-host :parameters parameters)))
    (values (make-page-builder host) host)))

(defun contribute-items (builder &rest items)
  (dolist (item items) (append-contribution builder (simple-node item)))
  (build-page builder))

(p:define-test an-empty-page-has-the-largest-goal
  (multiple-value-bind (builder host)
      (plain-builder :vsize (* 100 +pt+) :max-depth (* 5 +pt+))
    (declare (ignore host))
    (p:is = arith:+max-dimen+ (page-dimen builder :goal))
    (p:is = 0 (page-dimen builder :total))
    (contribute-items builder '(:box 655360 0 0) '(:glue 65536 131072 2 3 0))
    (contribute-items builder '(:box 655360 65536 0))
    (p:is = (* 100 +pt+) (page-dimen builder :goal))
    (p:is = (* 21 +pt+) (page-dimen builder :total))
    (p:is = 131072 (page-dimen builder :fil-stretch))
    (p:is = 3 (page-dimen builder :shrink))
    (p:is = 65536 (page-dimen builder :depth))
    (p:is = +box-there+ (page-contents builder))
    (setf (page-dimen builder :goal) 7)
    (p:is = 7 (raw-page-dimen builder 0))))

(p:define-test last-items-follow-the-contributions
  (let ((builder (plain-builder :vsize (* 100 +pt+))))
    (p:is = -1 (last-node-type builder))
    (contribute-items builder '(:box 655360 0 0) '(:penalty 77))
    (p:is = 77 (last-penalty builder))
    (p:is = (1+ +penalty+) (last-node-type builder))
    (contribute-items builder '(:glue 5 6 0 7 0))
    (p:is = 0 (last-penalty builder))
    (p:is = 5 (spacing-width (last-glue builder)))
    (contribute-items builder '(:kern 9) '(:box 0 0 0))
    (p:false (last-glue builder))
    (p:is = 0 (last-kern builder))))

(p:define-test a-trailing-kern-waits-for-its-successor
  (let ((builder (plain-builder :vsize (* 100 +pt+))))
    (contribute-items builder '(:box 655360 0 0) '(:kern 9))
    (p:true (kern-p (contribution-list builder)))
    (p:is = 9 (last-kern builder))
    (contribute-items builder '(:box 0 0 0))
    (p:false (contribution-list builder))))

(p:define-test hooks-are-called
  (let* ((contexts '())
         (classes '())
         (host (make-instance 'simple-host :parameters (list :vsize (* 100 +pt+))))
         (builder (make-page-builder
                   host
                   :buildpage-filter (lambda (context) (push context contexts))
                   :build-page-insert (lambda (class index)
                                        (push (list class index) classes)
                                        7)))
         (driver (make-driver :host host :builder builder :packer (builder-packer builder))))
    (setf (insert-skip host 7) (make-spec (list (* 3 +pt+) 0 0 0 0))
          (insert-count host 100) 1000 (insert-count host 50) 1000
          (insert-dimen host 100) arith:+max-dimen+ (insert-dimen host 50) arith:+max-dimen+)
    (run-page-filter builder :box)
    (dolist (class '(100 50 100))
      (append-contribution builder (insert-node driver (list :insert class 0 '(0 0 0 0 0) 0 '())))
      (build-page builder))
    (p:is equal '(:box) contexts)
    (p:is equal '((100 1) (50 1)) (reverse classes))
    (p:is = (* 94 +pt+) (page-dimen builder :goal))
    (p:is equal '(50 100)
          (loop for record = (node-next (page-insert-head builder)) then (node-next record)
                until (eq record (page-insert-head builder))
                collect (node-subtype record)))))

(defun error-ids (case)
  (let ((driver (make-case-driver case :output-body (lambda (driver)
                                                     (consume-page driver t t))
                                       :shipper (lambda (driver box)
                                                  (declare (ignore driver))
                                                  (flush-node-list box)))))
    (dolist (item (getf case :items)) (feed driver item))
    (reverse (host-errors (driver-host driver)))))

(defparameter *plain-case*
  (list :vsize (* 50 +pt+) :max-depth 0 :top-skip '(0 0 0 0 0) :split-top-skip '(0 0 0 0 0)
        :split-max-depth 0 :holding-inserts 0 :saving-vdiscards 0 :max-dead-cycles 25
        :classes (list (list 100 1000 arith:+max-dimen+ '(0 0 0 0 1))) :output '(:none)))

(p:define-test errors-are-reported-to-the-host
  (p:is equal '(:infinite-shrink-on-page)
        (error-ids (append *plain-case*
                           '(:items ((:box 65536 0 0) (:glue 0 0 0 5 1) (:box 65536 0 0))))))
  (p:is equal '(:infinite-shrink-in-insert-skip)
        (error-ids (append '(:classes ((100 1000 0 (0 0 0 5 1)))) *plain-case*
                           '(:items ((:insert 100 0 (0 0 0 0 0) 0 ()))))))
  (p:is equal '(:infinite-shrink-in-split)
        (error-ids (append *plain-case*
                           '(:items ((:vsplit 65536 :exactly
                                      ((:box 65536 0 0) (:glue 0 0 0 5 1) (:box 65536 0 0))
                                      nil))))))
  (p:is equal '(:output-loop)
        (error-ids (append '(:max-dead-cycles 0 :output (:consume t t)) *plain-case*
                           '(:items ((:box 65536 0 0) (:penalty -10000)))))))

(p:define-test boxes-in-the-way-are-deleted
  (multiple-value-bind (builder host) (plain-builder :vsize (* 50 +pt+))
    (let ((shipped 0))
      (setf (host-shipper host) (lambda (box) (incf shipped) (flush-node-list box))
            (box-register host 255) (simple-node '(:box 1 2 3)))
      (contribute-items builder '(:box 65536 0 0) '(:penalty -10000))
      (p:is equal '(:output-box-not-void) (host-errors host))
      (p:is = 1 shipped)
      (p:false (box-register host 255))))
  (multiple-value-bind (builder host) (plain-builder)
    (setf (box-register host 4) (simple-node '(:box 1 2 3)))
    (p:false (vsplit builder 4 0))
    (p:is equal '(:vsplit-needs-vbox) (host-errors host))
    (p:true (box-register host 4))
    (p:false (vsplit builder 5 0))))

(p:define-test the-output-box-must-be-used
  (multiple-value-bind (builder host) (plain-builder :vsize (* 50 +pt+))
    (setf (host-output-routine host) (lambda ()))
    (contribute-items builder '(:box 65536 0 0) '(:penalty -10000) '(:box 131072 0 0))
    (p:true (output-active-p builder))
    (p:is = 1 (dead-cycles builder))
    (p:is = -10000 (host-output-penalty host))
    (p:true (box-register host 255))
    (p:true (contribution-list builder))
    (build-page builder)
    (p:true (contribution-list builder) "nothing moves while the output routine is active")
    (resume-after-output builder (simple-node '(:kern 5)))
    (p:is equal '(:output-box-not-used) (host-errors host))
    (p:false (box-register host 255))
    (p:false (output-active-p builder))
    (p:true (kern-p (contribution-list builder)))))

(p:define-test markers-and-error-blocks-are-cut-from-the-reference-log
  (p:is equal '("a" "! Infinite glue shrinkage found on current page." "b" "> \\box1=" "" "c")
        (without-error-details
         '("a" "! Infinite glue shrinkage found on current page." "<output> {" "  x" "l.12 foo"
           "    " "The page about" "to be" "" "b" "> \\box1=" "" "! OK." "l.3 bar" "  " ""
           "c"))))

;;; Split insertions on which LuaTeX looped or lost its way until its node memory was reserved: the
;;; second one is as the generator made it.

(p:define-test split-insertions-agree-with-a-luatex-that-does-not-move-its-memory
  (dolist (case
           (list
            (append '(:classes ((100 1000 655360 (0 0 0 0 0)))) *plain-case*
                    '(:items ((:box 655360 0 0)
                              (:insert 100 0 (0 0 0 0 0) 0
                               ((:box 655360 0 0) (:penalty 0) (:box 655360 0 0) (:penalty 0)
                                (:box 655360 0 0)))
                              (:penalty -10000) (:box 655360 0 0) (:penalty -10000)
                              (:box 655360 0 0) (:penalty -10000))))
            '(:vsize 2686976 :max-depth 1073741823 :top-skip (558151 -327680 1 0 0)
              :split-top-skip (-262144 535073 0 106320 0) :split-max-depth 1073741823
              :holding-inserts 0 :saving-vdiscards 1 :max-dead-cycles 0
              :classes ((100 -300 851968 (196608 0 4 0 0)) (101 0 4784128 (131072 0 0 0 0))
                        (254 1000 321255 (-262144 599488 0 0 0)))
              :output (:none)
              :items
              ((:glue 589824 37510 0 0 0) (:rule 569633 65536 393216) (:mark 1 "v")
               (:insert 254 -50 (38566 0 0 0 0) 1073741823
                ((:penalty -10000) (:penalty 249) (:box 214625 393216 0) (:penalty -10000)
                 (:box 917504 262144 524288)))
               (:box 1703936 366559 196608) (:glue 458752 0 0 327680 0) (:kern 65536)
               (:insert 101 300 (262144 0 3 0 0) 1073741823
                ((:penalty -148) (:mark 0 "d") (:penalty 51) (:mark 1 "s")
                 (:glue 131072 659149 0 267079 0)))
               (:mark 2 "e") (:rule 0 393216 522175) (:penalty 190) (:mark 0 "h") (:mark 0 "l")
               (:insert 101 20000 (-327680 0 2 589824 0) 1073741823
                ((:penalty 109) (:penalty 10000) (:penalty 10000)))
               (:glue 712787 0 0 0 0) (:penalty 148) (:kern 65536) (:glue 196608 0 0 0 2)
               (:glue 1173 131072 0 0 0) (:rule 458752 393216 589824) (:box 327680 131072 0)
               (:insert 254 300 (458752 0 0 466794 0) 1073741823 ())
               (:set :split-max-depth 104797)
               (:insert 100 20000 (131072 0 0 224064 0) 1073741823
                ((:penalty 51) (:penalty 317) (:box 1650859 54752 262144)))
               (:box 0 327680 327680)
               (:insert 254 -50 (73593 0 1 0 0) 1073741823
                ((:box 65536 65536 524288) (:glue 65536 393216 0 131072 0)))
               (:glue 720896 0 0 786432 0) (:set :holding-inserts 0) (:kern 48663)
               (:rule 0 262144 298214)
               (:insert 254 0 (393216 0 0 720896 0) 130489
                ((:rule -155749 393216 524288) (:box 65536 105980 458752)
                 (:box 1179648 196608 372500) (:box 851968 -131072 65536)
                 (:rule 262144 131072 458752)))
               (:mark 2 "k")))))
    (p:is equal nil (luatex-difference case))))

(p:define-test a-looping-luatex-is-killed
  (let ((*reference-seconds* 2) (started (get-internal-real-time)))
    (multiple-value-bind (log status)
        (run-reference "\\catcode`\\{=1 \\catcode`\\}=2 \\def\\x{\\x}\\x")
      (p:false log)
      (p:is = 137 status)
      (p:true (< (- (get-internal-real-time) started) (* 30 internal-time-units-per-second))))))

;;; The variables tex.setlist writes

(p:define-test the-engine-can-write-the-page-variables
  (let ((builder (make-page-builder (make-instance 'simple-host)))
        (node (new-node +kern+)))
    (loop for (name value reader) in `(("BUILDER-BEST-SIZE" 77 best-size)
                                       ("BUILDER-LEAST-COST" -5 least-page-cost)
                                       ("BUILDER-BEST-BREAK" ,node best-page-break)
                                       ("BUILDER-PAGE-TAIL" ,node page-tail)
                                       ("BUILDER-PAGE-DISCARDS" ,node page-discards)
                                       ("BUILDER-PAGE-DISCARDS-TAIL" ,node)
                                       ("BUILDER-SPLIT-DISCARDS" ,node split-discards))
          do (multiple-value-bind (symbol status) (find-symbol name :lisptex.page)
               (p:is eq :external status "~a is not exported" name)
               (funcall (fdefinition (list 'setf symbol)) value builder)
               (p:is eql value (funcall symbol builder))
               (when reader (p:is eql value (funcall reader builder)))))))
