(in-package :lisptex.fonts.tests)

(defun sample-file (&rest overrides)
  (apply #'make-tfm-file
         (append overrides
                 (list :bc 65 :ec 66
                       :char-infos (vector (make-char-word :width 1 :tag +lig-tag+)
                                           (make-char-word :width 1))
                       :widths (vector 0 524288)
                       :lig-kerns (vector (make-lk 128 66 128 0))
                       :kerns (vector (fix -100000))
                       :params (vector (fix -262144) 349525)))))

(defun failure (octets &rest keys)
  (handler-case (progn (apply #'load-tfm octets keys) nil)
    (tfm-error (e) (font-error-reason e))))

(defun failure-of (&rest overrides)
  (failure (write-tfm (apply #'sample-file overrides))))

(defun patched (position byte)
  (let ((octets (write-tfm (sample-file))))
    (setf (aref octets position) byte)
    octets))

(p:define-test sample-loads
  (let ((font (load-tfm (write-tfm (sample-file)))))
    (p:is = 327680 (metric-width (find-char font 65)))
    (p:is = -16384 (font-param font 1))
    (p:is = 218453 (font-param font 2))
    (p:is = 0 (font-param font 7))
    (p:is = 8 (length (font-params font)))
    (p:is = -62500 (find-kern font 65 66))))

(p:define-test validity-checks
  (p:is eq :negative-size (failure (patched 2 128)))
  (p:is eq :inconsistent-sizes (failure (patched 1 200)))
  (p:is eq :bad-character-range (failure (patched 5 68)))
  (p:is eq :truncated (failure (subseq (write-tfm (sample-file)) 0 40)))
  (p:is eq :truncated (failure (make-array 3 :element-type '(unsigned-byte 8) :initial-element 1)))
  (p:is eq :bad-design-size (failure-of :design-size 1048575))
  (p:is eq :bad-design-size (failure-of :design-size #x80000000))
  (p:is eq :missing-dimension-table (failure-of :heights (vector)))
  (p:is eq :nonzero-first-dimension (failure-of :depths (vector 1048576)))
  (p:is eq nil (failure-of :depths (vector 1)))
  (p:is eq :bad-fix-word (failure-of :widths (vector 0 #x01000000)))
  (p:is eq :bad-fix-word (failure-of :params (vector 0 #x01000000)))
  (p:is eq nil (failure-of :params (vector #x7f000000)))
  (p:is eq :bad-dimension-index
        (failure-of :char-infos (vector (make-char-word :width 1)
                                        (make-char-word :width 1 :height 1))))
  (p:is eq nil (failure-of :char-infos (vector (make-char-word :width 1)
                                               (make-char-word :width 0 :height 1))))
  (p:is eq :bad-lig-kern-start
        (failure-of :char-infos (vector (make-char-word :width 1 :tag +lig-tag+ :remainder 1)
                                        (make-char-word))))
  (p:is eq :bad-extensible-index
        (failure-of :char-infos (vector (make-char-word :width 1 :tag +ext-tag+)
                                        (make-char-word))))
  (p:is eq :bad-kern-index (failure-of :lig-kerns (vector (make-lk 128 66 128 1))))
  (p:is eq :lig-kern-runs-off-end (failure-of :lig-kerns (vector (make-lk 0 66 128 0))))
  (p:is eq :bad-lig-kern-restart (failure-of :lig-kerns (vector (make-lk 254 0 0 1))))
  (p:is eq :bad-character-reference
        (failure-of :char-infos (vector (make-char-word :width 1 :tag +list-tag+ :remainder 67)
                                        (make-char-word))))
  (p:is eq :charlist-cycle
        (failure-of :char-infos (vector (make-char-word :width 1 :tag +list-tag+ :remainder 66)
                                        (make-char-word :width 1 :tag +list-tag+ :remainder 65)))))

(p:define-test oversize-at-size-falls-back-to-design-size
  (let (warned)
    (let ((font (handler-bind ((font-size-too-large
                                 (lambda (w) (setf warned t) (muffle-warning w))))
                  (load-tfm (write-tfm (sample-file)) :size (ash 1 27)))))
      (p:true warned)
      (p:is = 655360 (font-size font)))))

(defun mutate (octets edits length)
  (let ((copy (subseq octets 0 (max 0 (- (length octets) (mod length 9))))))
    (loop for (position byte) in edits
          when (plusp (length copy))
            do (setf (aref copy (mod position (length copy))) byte))
    copy))

(defun edits-generator ()
  (c:generator (list (c:tuple (integer 0 9999) (integer 0 255)) :max-length 4)))

(p:define-test mutated-files-load-or-signal-tfm-error
  (for-all (case (c:generator (c:tuple (spec-generator) (edits-generator) (integer 0 40)))
                 :trials 3000)
    (destructuring-bind (spec edits cut) case
      (handler-case
          (typep (load-tfm (mutate (write-tfm (build-tfm spec)) edits cut)) 'font)
        (tfm-error () t)))))
