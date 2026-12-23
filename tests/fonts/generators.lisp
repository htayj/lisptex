(in-package :lisptex.fonts.tests)

(defun spec-generator ()
  (c:generator
   (c:tuple (integer 0 1023)
            (list (c:tuple (integer 0 999) (integer 0 999) (integer 0 999)
                             (integer 0 999) (integer 0 999) (integer 0 999))
                    :min-length 1 :max-length 12)
            (list (list (c:tuple (integer 0 999) (integer 0 999)
                                     (integer 0 999) (integer 0 999))
                            :min-length 1 :max-length 5)
                    :max-length 5)
            (list (integer -16777216 16777215) :min-length 1 :max-length 10)
            (list (integer -16777216 16777215) :max-length 10)
            (integer 1048576 134217727))))

(defparameter *ops* #(0 1 2 3 5 6 7 11))

(defun fix (n)
  (ldb (byte 32 0) n))

(defun pick (vector choice)
  (svref vector (mod choice (length vector))))

(defun dimension-table (fixes limit)
  (coerce (cons 0 (loop for x in fixes
                        repeat (1- limit)
                        collect (fix x)))
          'simple-vector))

(defun build-tfm (spec &key (loops nil))
  "Decode SPEC into a TFM-FILE that LuaTeX accepts. LOOPS admits ligature opcodes
that can make the ligature pass run forever."
  (destructuring-bind (flags chars programs dims params design) spec
    (let* ((ofm-p (logbitp 0 flags))
           (base (if (and ofm-p (logbitp 1 flags)) 300 65))
           (codes (let ((code base))
                    (coerce (loop for (gap) in chars
                                  collect (incf code (if (zerop (mod gap 5)) 2 1)))
                            'simple-vector)))
           (bc (svref codes 0))
           (ec (svref codes (1- (length codes))))
           (widths (dimension-table dims 10))
           (heights (dimension-table (reverse dims) 10))
           (depths (dimension-table (cdr dims) 10))
           (italics (dimension-table (cddr dims) 10))
           (bchar (when (logbitp 2 flags)
                    (if (logbitp 3 flags) (pick codes (ash flags -6)) (+ ec 1))))
           (nexts (if bchar (concatenate 'simple-vector codes (vector bchar)) codes))
           (kerns (if params (map 'simple-vector #'fix params) (vector 0)))
           (program (make-array 0 :adjustable t :fill-pointer 0))
           (starts '()))
      (when bchar
        (vector-push-extend (make-lk 255 bchar 0 0) program))
      (loop for steps in programs
            do (push (fill-pointer program) starts)
               (loop for (next kind amount stop) in steps
                     for left downfrom (1- (length steps))
                     do (vector-push-extend
                         (make-lk (cond ((zerop left) 128)
                                        ((and (> left 1) (zerop (mod stop 7))) 1)
                                        (t 0))
                                  (pick nexts next)
                                  (if (evenp kind)
                                      (+ 128 0)
                                      (if loops
                                          (mod amount 12)
                                          (pick *ops* amount)))
                                  (if (evenp kind)
                                      (mod amount (length kerns))
                                      (pick codes (floor amount 12))))
                         program)))
      (setf starts (coerce (nreverse starts) 'simple-vector))
      (let ((entries (map 'simple-vector
                          (lambda (start)
                            (if (and (logbitp 4 flags) (< 0 start))
                                (let ((at (fill-pointer program)))
                                  (vector-push-extend
                                   (make-lk 254 0 (floor start 256) (mod start 256))
                                   program)
                                  at)
                                start))
                          starts))
            (extens (vector))
            (char-infos (make-array (- (1+ ec) bc) :initial-element (make-char-word))))
        (when (and (logbitp 5 flags) (plusp (length starts)))
          (let ((start (pick starts (ash flags -7))))
            (vector-push-extend (make-lk 255 0 (floor start 256) (mod start 256)) program)))
        (loop for (nil w h d kind arg) in chars
              for i from 0
              for code across codes
              do (let ((tag 0)
                       (remainder 0)
                       (choice (mod kind 8)))
                   (cond ((and (< choice 4) (plusp (length entries)))
                          (setf tag +lig-tag+ remainder (pick entries arg)))
                         ((and (= choice 4) (< (1+ i) (length codes)))
                          (setf tag +list-tag+ remainder (svref codes (1+ i))))
                         ((= choice 5)
                          (setf tag +ext-tag+ remainder (length extens))
                          (setf extens (concatenate
                                        'simple-vector extens
                                        (list (loop for shift in '(1 4 9 25)
                                                    collect (if (zerop (mod (floor arg shift) 3))
                                                                0
                                                                (pick codes (floor arg shift)))))))))
                   (setf (svref char-infos (- code bc))
                         (make-char-word
                          :width (if (= 0 (mod w 13)) 0 (mod w (length widths)))
                          :height (mod h (length heights))
                          :depth (mod d (length depths))
                          :italic (mod (+ h d) (length italics))
                          :tag tag
                          :remainder remainder))))
        (make-tfm-file
         :ofm-p ofm-p
         :checksum (mod (* 2654435761 (1+ flags)) (ash 1 31))
         :design-size (ash design 0)
         :bc bc :ec ec
         :char-infos char-infos
         :widths widths :heights heights :depths depths :italics italics
         :lig-kerns (coerce program 'simple-vector)
         :kerns kerns
         :extens extens
         :params (coerce (loop for x in (append dims params)
                               repeat (mod (ash flags -3) 12)
                               collect (fix x))
                         'simple-vector))))))

(defun word-generator ()
  (c:generator (list (integer 0 999) :max-length 10)))

(defun word-codes (font choices)
  (let ((codes (sort (loop for code being the hash-keys of (font-chars font) collect code) #'<)))
    (when codes
      (loop for choice in choices
            collect (nth (mod choice (length codes)) codes)))))
