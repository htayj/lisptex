(in-package #:lisptex.print.tests)

(defun context-text (levels &rest keys)
  (let ((p (apply #'printer-for (make-instance 'test-host :levels levels
                                                          :context-lines (getf keys :context-lines 0))
                  (uiop:remove-plist-key :context-lines keys))))
    (show-context p)
    (utf8 (terminal-sink p))))

(defun model-context (label before after)
  "The two context lines for ASCII text with error_line 79 and half_error_line 50."
  (let* ((full (concatenate 'string label before))
         (first (if (<= (length full) 50)
                    full
                    (concatenate 'string label "..." (subseq full (+ (length full) (length label) -47)))))
         (indent (min 50 (length full)))
         (room (- 79 indent))
         (rest (if (<= (length after) room)
                   after
                   (concatenate 'string (subseq after 0 (- room 3)) "..."))))
    (format nil "~A~%~A~A~:[~;~%~]" first (make-string indent :initial-element #\Space) rest
            (= 79 (+ indent (length rest))))))

(defun letters (n offset)
  (coerce (loop for i below n collect (code-char (+ 97 (mod (+ i offset) 26)))) 'string))

(define-test context-lines-match-the-model
  (true (holds (generator (tuple (integer 0 130) (integer 0 130) (integer 1 99999)))
               (lambda (input)
                 (destructuring-bind (read unread line) input
                   (let ((before (letters read 0)) (after (letters unread 7)))
                     (or (> (+ 4 (length (princ-to-string line)) read) 200)
                         (string= (model-context (format nil "l.~D " line) before after)
                                  (context-text (list (line-level before after :line line)))))))))))

(define-test context-crops-only-at-character-boundaries
  (true (holds (generator (tuple (integer 0 80) (integer 0 80)))
               (lambda (input)
                 (destructuring-bind (read unread) input
                   (let ((text (context-text
                                (list (line-level (make-string read :initial-element #\漢)
                                                  (make-string unread :initial-element #\é))))))
                     (not (find (code-char #xFFFD) text))))))))

(define-test omitted-context-levels
  (let* ((host (make-instance 'test-host))
         (tokens (tokens-of host "ab"))
         (levels (append (loop for type in '(4 0 3)
                               collect (make-token-context :type type :tokens tokens
                                                           :loc 2 :end 2))
                         (list (line-level "x" "y") (line-level "never" "shown" :name 0)))))
    (is string= (format nil "<inserted text> ab~%~18@T~%...~%l.1 x~%     y") (context-text levels))
    (is string= (format nil "<inserted text> ab~%~18@T~%<argument> ab~%~13@T~%l.1 x~%     y")
        (context-text levels :context-lines 5))))

(define-test context-level-labels
  (flet ((label (level) (first (uiop:split-string (context-text (list level))
                                                  :separator '(#\Newline)))))
    (is string= "<*> a" (label (line-level "a" "" :name 0)))
    (is string= "<read 3> a" (label (line-level "a" "" :name 4)))
    (is string= "<read *> a" (label (line-level "a" "" :name 17)))
    (is string= "l.7 a" (label (line-level "a" "" :name 18 :line 7)))
    (is string= "<to be read again> " (label (make-token-context :type 3 :end 1 :tokens
                                                                 (tokens-of (make-instance 'test-host)
                                                                            "a"))))
    (is string= "<recently read> " (label (make-token-context :type 3)))
    (is string= "<output> " (label (make-token-context :type 6)))))

(define-test locations-outside-the-hash-table-are-impossible
  (flet ((printed (cs)
           (let ((p (printer-for (make-instance 'test-host))))
             (octets-to-string (with-new-string (p) (print-cs p cs))))))
    (dolist (cs (list 0 lisptex.eqtb:+undefined-control-sequence+
                      (1+ lisptex.eqtb:+undefined-control-sequence+) lisptex.eqtb:+eqtb-size+))
      (is string= "\\IMPOSSIBLE." (printed cs)))
    (dolist (cs (list (1- lisptex.eqtb:+undefined-control-sequence+)
                      (1+ lisptex.eqtb:+eqtb-size+)))
      (is string= (format nil "\\~C" (code-char 0)) (printed cs)))
    (is string= "\\csname\\endcsname " (printed lisptex.eqtb:+null-cs+))))
