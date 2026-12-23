(in-package :lisptex.fonts.tests)

(defun big-endian (value bytes)
  (loop for shift from (* 8 (1- bytes)) downto 0 by 8
        collect (ldb (byte 8 shift) value)))

(defun encode-op (kind value operand-bytes)
  (flet ((with-operand (first) (cons (+ first operand-bytes -1) (big-endian value operand-bytes))))
    (ecase kind
      (:char (with-operand 128))
      (:put (with-operand 133))
      (:set-rule (cons 132 (append (big-endian value 4) (big-endian (* 3 value) 4))))
      (:put-rule (cons 137 (append (big-endian value 4) (big-endian (* 3 value) 4))))
      (:right (with-operand 143))
      (:w (with-operand 148))
      (:w0 (list 147))
      (:x (with-operand 153))
      (:x0 (list 152))
      (:down (with-operand 157))
      (:y (with-operand 162))
      (:y0 (list 161))
      (:z (with-operand 167))
      (:z0 (list 166))
      (:push (list 141))
      (:pop (list 142))
      (:nop (list 138))
      (:special (list 239 2 65 66)))))

(defparameter *op-kinds*
  #(:char :put :set-rule :put-rule :right :w :w0 :x :x0 :down :y :y0 :z :z0
    :push :pop :nop :special))

(defun balance (ops)
  (let ((depth 0))
    (append (loop for op in ops
                  if (eq (first op) :push) do (incf depth) and collect op
                  else if (eq (first op) :pop)
                         when (plusp depth) do (decf depth) and collect op end
                  else collect op)
            (loop repeat depth collect (list :pop 0 1)))))

(defun build-ops (choices codes)
  (balance
   (loop for (kind raw width) in choices
         collect (let ((op (pick *op-kinds* kind))
                       (bytes (1+ (mod width 4))))
                   (list op
                         (if (member op '(:char :put))
                             (nth (mod (abs raw) (length codes)) codes)
                             (let ((limit (if (member op '(:set-rule :put-rule))
                                          (ash 1 22)
                                          (ash 1 (1- (* 8 (min bytes 3)))))))
                               (- (mod raw (* 2 limit)) limit)))
                         bytes)))))

(defun vf-octets (font packets &key (locals '((0 "base" 1048576))) long)
  (let ((out (list* 247 202 3 (map 'list #'char-code "gen"))))
    (flet ((emit (bytes) (setf out (append out bytes))))
      (emit (big-endian (font-checksum font) 4))
      (emit (big-endian (* 16 (font-design-size font)) 4))
      (loop for (number name scale) in locals
            do (emit (append (list 243 number) (big-endian 0 4) (big-endian scale 4)
                             (big-endian (* 16 (font-design-size font)) 4)
                             (list 0 (length name)) (map 'list #'char-code name))))
      (loop for (code tfm-width ops) in packets
            do (let ((body (loop for (kind value bytes) in ops
                                 append (encode-op kind (ldb (byte 32 0) value) bytes))))
                 (if (or long (>= (length body) 242))
                     (emit (append (list 242) (big-endian (length body) 4) (big-endian code 4)
                                   (big-endian tfm-width 4) body))
                     (emit (append (list (length body) code) (big-endian tfm-width 3) body)))))
      (emit (list 248 248 248 248)))
    (coerce out 'octets)))

(defun plain-font (codes &key (size 655360) (width 524288))
  (load-tfm (write-tfm (make-tfm-file
                        :bc (first codes) :ec (car (last codes))
                        :char-infos (coerce (loop for code from (first codes) to (car (last codes))
                                                  collect (make-char-word
                                                           :width (if (member code codes) 1 0)))
                                            'simple-vector)
                        :widths (vector 0 width)))
            :size size))

(defun vf-generator ()
  (c:generator
   (c:tuple (list (list (c:tuple (integer 0 999) (integer -8388608 8388607)
                                     (integer 0 999))
                            :max-length 12)
                    :min-length 1 :max-length 4)
            (integer 0 1)
            (integer 65536 20000000))))

(defun build-vf (spec)
  (destructuring-bind (packet-choices long size) spec
    (let* ((codes (loop for i from 65 repeat (length packet-choices) collect i))
           (font (plain-font codes :size size))
           (packets (loop for code in codes
                          for choices in packet-choices
                          collect (list code 524288 (build-ops choices codes)))))
      (values font packets (vf-octets font packets :long (= long 1))))))

(defun fake-loader (base)
  (lambda (name area size)
    (declare (ignore name area size))
    (values 1 base)))

(defun expected-commands (ops)
  "Independent model of do_vf: the packet without its font selections."
  (let ((registers (list 0 0 0 0))
        (saved '())
        (out '()))
    (loop for (kind value) in ops
          do (flet ((move (command index new)
                      (when new (setf (nth index registers) value))
                      (push (list command (ldb (byte 32 0) (nth index registers))) out)))
               (ecase kind
                 (:char (push (list :char value) out))
                 (:put (push '(:push) out) (push (list :char value) out) (push '(:pop) out))
                 ((:set-rule :put-rule)
                  (when (eq kind :put-rule) (push '(:push) out))
                  (push (list :rule (ldb (byte 32 0) value) (ldb (byte 32 0) (* 3 value))) out)
                  (when (eq kind :put-rule) (push '(:pop) out)))
                 (:right (push (list :right (ldb (byte 32 0) value)) out))
                 (:down (push (list :down (ldb (byte 32 0) value)) out))
                 (:w (move :right 0 t)) (:w0 (move :right 0 nil))
                 (:x (move :right 1 t)) (:x0 (move :right 1 nil))
                 (:y (move :down 2 t)) (:y0 (move :down 2 nil))
                 (:z (move :down 3 t)) (:z0 (move :down 3 nil))
                 (:push (push (copy-list registers) saved) (push '(:push) out))
                 (:pop (setf registers (pop saved)) (push '(:pop) out))
                 (:nop)
                 (:special (push (list :special "AB") out)))))
    (nreverse out)))

(defun unsigned-commands (packet)
  (loop for command in packet
        unless (eq (first command) :font)
          collect (case (first command)
                    ((:right :down) (list (first command) (ldb (byte 32 0) (second command))))
                    (:rule (list :rule (ldb (byte 32 0) (second command))
                                 (ldb (byte 32 0) (third command))))
                    (:special (list :special (map 'string #'code-char (second command))))
                    (t command))))

(p:define-test vf-writer-reader-round-trip
  (for-all (spec (vf-generator) :trials 500)
    (multiple-value-bind (font packets octets) (build-vf spec)
      (let ((vf (parse-vf octets font (fake-loader (plain-font '(65))))))
        (and (eq vf (font-vf font))
             (loop for (code nil ops) in packets
                   always (equal (expected-commands ops)
                                 (unsigned-commands (gethash code (vf-packets vf))))))))))

(p:define-test truncated-or-mutated-vf-signals-font-errors-only
  (for-all (case (c:generator (c:tuple (vf-generator) (edits-generator) (integer 0 40)))
                 :trials 2000)
    (destructuring-bind (spec edits cut) case
      (multiple-value-bind (font packets octets) (build-vf spec)
        (declare (ignore packets))
        (handler-case
            (handler-bind ((vf-warning #'muffle-warning))
              (parse-vf (mutate octets edits cut) font (fake-loader (plain-font '(65))))
              t)
          ((or vf-error vf-fatal-error) () t))))))

(defun vf-reason (octets font)
  (handler-case (progn (parse-vf octets font (fake-loader (plain-font '(65)))) nil)
    ((or vf-error vf-fatal-error) (e) (font-error-reason e))))

(p:define-test vf-errors
  (let ((font (plain-font '(65))))
    (flet ((reason (ops &key (code 65))
             (vf-reason (vf-octets font (list (list code 524288 ops))) font)))
      (p:is eq nil (reason '()))
      (p:is eq :invalid-character-code (reason '() :code 66))
      (p:is eq :more-pops-than-pushes (reason '((:pop 0 1))))
      (p:is eq :more-pushes-than-pops (reason '((:push 0 1))))
      (p:is eq :pre-expected (vf-reason (coerce #(1 2 3) 'octets) font))
      (p:is eq :wrong-id-byte (vf-reason (coerce #(247 1 0) 'octets) font))
      (p:is eq :unexpected-eof (vf-reason (coerce #(247 202 5) 'octets) font)))))

(p:define-test run-packet-positions
  (let* ((base (plain-font '(65 66)))
         (virtual (plain-font '(65 66)))
         (quarter 262144))
    (parse-vf (vf-octets virtual
                         (list (list 65 524288 (list '(:char 66 1)
                                                     '(:push 0 1)
                                                     (list :down quarter 3)
                                                     (list :put-rule quarter 4)
                                                     '(:pop 0 1)
                                                     (list :right (- quarter) 3)
                                                     '(:char 65 1)))
                               (list 66 524288 (list '(:char 65 1)))))
              virtual (fake-loader base))
    (p:is equal
          '((:glyph 0 0 1 66)
            (:rule 327680 163840 163840 491520)
            (:glyph 163840 0 1 65))
          (run-packet 2 65 (lambda (id) (ecase id (1 base) (2 virtual)))))))
