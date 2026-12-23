(in-package :lisptex.shape.tests)

;;; Font numbers count from 1 in both engines: the real fonts, one of them without hyphenation,
;;; then fonts made up for the batch, whose ligature programs are far denser than real ones.

(defparameter *real-fonts* '("cmr10" "cmti10" "cmtt10" "ecrm1000" "ecti1000" "cmr10 at 11pt"))
(defparameter *unhyphenated-font* 6)

(defun font-octets (name)
  (let ((path (string-trim '(#\Newline #\Space)
                           (uiop:run-program (list "kpsewhich" (format nil "~a.tfm" name))
                                             :output :string))))
    (with-open-file (s path :element-type '(unsigned-byte 8))
      (let ((octets (make-array (file-length s) :element-type '(unsigned-byte 8))))
        (read-sequence octets s)
        octets))))

(defvar *loaded-fonts* nil)

(defun real-fonts ()
  (or *loaded-fonts*
      (setf *loaded-fonts*
            (loop for name in *real-fonts*
                  for space = (position #\Space name)
                  collect (fonts:load-tfm (font-octets (subseq name 0 space))
                                          :size (if space (* 11 65536) -1000))))))

(defparameter *dense-codes* '(45 97 98 99 100 101 102 103 104))

(defun random-program (boundary)
  "For each left side a list of steps (next op replacement) or (next kern). A ligature is
greater than its left part, and than its right part unless that is the boundary character, in
which case it replaces the left part. So every program ends."
  (loop for left in (append *dense-codes* '(nil))
        collect
        (loop for next in (if boundary (append *dense-codes* (list boundary)) *dense-codes*)
              for least = (1+ (max (or left 97) (if (eql next boundary) 97 next) 97))
              when (and (chance 0.3) (<= least 104))
                collect (list next
                              (if (and (eql next boundary) (<= next 104))
                                  (pick 0 0 1 5)
                                  (pick 0 0 0 0 1 2 3 5 6 7 11))
                              (between least 104))
              when (chance 0.3) collect (list next (between 1 5)))))

(defun dense-tfm (boundary program)
  "A TFM file with PROGRAM. BOUNDARY is the right boundary character or NIL; the program of the
left boundary character is the last one."
  (let ((steps (if boundary (list (fonts:make-lk 255 boundary 0 0)) '()))
        (starts '()))
    (dolist (entry program)
      (push (and entry (length steps)) starts)
      (setf steps
            (append steps
                    (loop for (step . more) on entry
                          for (next a b) = step
                          for skip = (if more 0 128)
                          collect (if b
                                      (fonts:make-lk skip next a b)
                                      (fonts:make-lk skip next 128 a))))))
    (let ((left (first starts))
          (starts (reverse (rest starts))))
      (when left
        (setf steps (append steps (list (fonts:make-lk 255 (or boundary 0) (floor left 256)
                                                       (mod left 256))))))
      (fonts:make-tfm-file
       :bc 45 :ec 104
       :char-infos (coerce
                    (loop for code from 45 to 104
                          for place = (position code *dense-codes*)
                          for start = (and place (nth place starts))
                          collect (cond ((null place) (fonts:make-char-word))
                                        (start (fonts:make-char-word :width 1 :tag 1
                                                                     :remainder start))
                                        (t (fonts:make-char-word :width 1))))
                    'simple-vector)
       :widths (vector 0 (ash 1 19))
       :lig-kerns (coerce steps 'simple-vector)
       :kerns (coerce (loop for i from 0 to 5 collect (* i 1000)) 'simple-vector)
       :params (make-array 7 :initial-element 0)))))

(defun random-dense-font ()
  (let ((boundary (pick nil 104 104 105 45)))
    (loop for program = (random-program boundary)
          for octets = (fonts:write-tfm (dense-tfm boundary program))
          when (< (reduce #'+ program :key #'length) 250) return octets)))
