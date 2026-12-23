(in-package :lisptex.harness.tests)

(define-test diffing :parent harness)

(defun decode-lines (numbers)
  (mapcar (lambda (n) (format nil "line ~D" n)) numbers))

(define-test script-recovers-both-sides
  :parent diffing
  (property (check-it:tuple (list (integer 0 4)) (list (integer 0 4)))
            (value)
    (destructuring-bind (left right) (mapcar #'decode-lines value)
      (let ((script (diff-lines left right)))
        (and (equal left (apply-script script :left))
             (equal right (apply-script script :right)))))))

(define-test script-is-minimal
  :parent diffing
  (labels ((common (left right)
             (cond ((or (null left) (null right)) 0)
                   ((equal (first left) (first right)) (1+ (common (rest left) (rest right))))
                   (t (max (common (rest left) right) (common left (rest right)))))))
    (let ((check-it:*list-size* 8))
      (property (check-it:tuple (list (integer 0 2)) (list (integer 0 2)))
                (value)
        (destructuring-bind (left right) (mapcar #'decode-lines value)
          (= (common left right)
             (count :same (diff-lines left right) :key #'first)))))))

(define-test large-inputs-fall-back-to-a-replacement
  :parent diffing
  (let* ((left (decode-lines (loop for i below 5000 collect i)))
         (right (decode-lines (loop for i below 5000 collect (- i)))))
    (is equal right (apply-script (diff-lines left right) :right))))

(define-test unified-output
  :parent diffing
  (is equal (lines-text '("@@ -1,4 +1,4 @@" " a" "-b" "+x" " c" " d"))
      (with-output-to-string (output)
        (write-unified (diff-lines '("a" "b" "c" "d") '("a" "x" "c" "d")) output)))
  (is equal "" (with-output-to-string (output)
                 (write-unified (diff-lines '("a") '("a")) output)))
  (is equal (lines-text '("@@ -1,2 +0,0 @@" "-a" "  ... diff truncated after 2 lines"))
      (with-output-to-string (output)
        (write-unified (diff-lines '("a" "b") '()) output :limit 2))))
