(in-package #:lisptex.eqtb.tests)

(define-test properties)

(defun agrees-with-model-p (program)
  (let* ((eqtb (fresh-eqtb))
         (keys (append *keys* '((:cs "zork"))))
         (model (make-model (list (loop for key in keys
                                        collect (cons key (table-ref eqtb key)))))))
    (and (run-program program eqtb
                      :model model
                      :step (lambda ()
                              (loop for key in keys
                                    always (equal (model-ref model key) (table-ref eqtb key)))))
         (equal (batches (eqtb-host eqtb)) (model-batches model)))))

(define-test "assignments and groups match a persistent map"
  :parent properties
  (check-property (generator (program)) #'agrees-with-model-p :trials 500))

(defun levels-bounded-p (eqtb)
  "No table entry has a level deeper than the current one."
  (loop with level = (cur-level eqtb)
        for key in *keys*
        always (case (first key)
                 ((:int :count :dimen :attribute)
                  (<= 1 (eq-word-level eqtb (word-location key)) level))
                 ((:toks :skip :mu-skip :box :cs :active)
                  (<= (eq-level eqtb (cs-location eqtb key)) level))
                 (t t))))

(define-test "no level exceeds the current one"
  :parent properties
  (check-property (generator (program))
                  (lambda (program)
                    (let ((eqtb (fresh-eqtb)))
                      (run-program program eqtb :step (lambda () (levels-bounded-p eqtb)))))))

(defstruct reference)

(define-test "every reference is live or destroyed exactly once"
  :parent properties
  (check-property
   (generator (program))
   (lambda (program)
     (let ((eqtb (fresh-eqtb))
           (counted '(:toks :skip :mu-skip :box :cs :active))
           (given '()))
       (run-program program eqtb
                    :value (lambda (key n)
                             (if (member (first key) counted)
                                 (let ((reference (make-reference)))
                                   (push reference given)
                                   (list (if (member (first key) '(:cs :active))
                                             +call-cmd+
                                             (table-command key n))
                                         reference))
                                 (model-value key n))))
       (let ((destroyed (remove-if-not #'reference-p (destroyed (eqtb-host eqtb))))
             (live (loop for key in *keys*
                         when (member (first key) counted)
                           collect (second (table-ref eqtb key)))))
         (loop for reference in given
               always (= 1 (+ (count reference destroyed) (count reference live)))))))))

(define-test "tracing does not change what assignments do"
  :parent properties
  (check-property
   (generator (program))
   (lambda (program)
     (flet ((outcome (tracing)
              (let ((eqtb (make-eqtb)))
                (dolist (code (list +tracing-assigns-code+ +tracing-restores-code+
                                    +tracing-groups-code+ +tracing-commands-code+))
                  (setf (int-par eqtb code) tracing))
                (run-program program eqtb)
                (loop for key in *keys* collect (table-ref eqtb key)))))
       (equal (outcome 0) (outcome 2))))
   :trials 100))

(def-generator control-sequence-name ()
  (generator (map (lambda (codes)
                    (map 'string #'code-char
                         (or (remove-if (lambda (code) (<= #xD800 code #xDFFF)) codes) '(65))))
                  (list (or (integer 97 101) (integer 33 126) (integer 160 #x10FFFF))
                        :min-length 1 :max-length 6))))

(define-test "names and locations correspond one to one"
  :parent properties
  (check-property
   (generator (tuple (list (control-sequence-name) :max-length 40) (or 0 3)))
   (lambda (input)
     (destructuring-bind (names hash-extra) input
       (let* ((eqtb (make-eqtb :hash-extra hash-extra))
              (locations (loop for name in names collect (lookup-cs eqtb name t))))
         (and (loop for name in names
                    for location in locations
                    always (and (= location (lookup-cs eqtb name nil))
                                (string= name (cs-text eqtb location))))
              (= (length (remove-duplicates names :test #'string=))
                 (length (remove-duplicates locations)))))))
   :trials 100))
