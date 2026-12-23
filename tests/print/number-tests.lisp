(in-package #:lisptex.print.tests)

(defun printed (function &rest host-keys)
  (let ((p (printer-for (apply #'make-instance 'test-host host-keys))))
    (octets-to-string (with-new-string (p) (funcall function p)))))

(define-test integers
  (true (holds (generator (integer #.(- (expt 2 20)) #.(expt 2 20)))
               (lambda (n) (= n (parse-integer (printed (lambda (p) (print-int p n))))))))
  (dolist (n (list 0 -1 -99999999 -100000000 -2147483648 2147483647))
    (is string= (princ-to-string n) (printed (lambda (p) (print-int p n)))))
  (is string= "07" (printed (lambda (p) (print-two p 107))))
  (is string= "05" (printed (lambda (p) (print-two p -5))))
  (is string= "\"0" (printed (lambda (p) (print-hex p 0))))
  (is string= "\"10FFFF" (printed (lambda (p) (print-hex p #x10FFFF)))))

(defun tex-roman (n)
  "print_roman_int as written in LuaTeX."
  (let ((mystery "m2d5c2l5x2v5i") (j 0) (v 1000) (out '()))
    (flet ((digit (i) (digit-char-p (char mystery i))))
      (loop
        (loop while (>= n v) do (push (char mystery j) out) (decf n v))
        (when (<= n 0) (return (coerce (reverse out) 'string)))
        (let* ((k (+ j 2)) (u (floor v (digit (1- k)))))
          (when (= 2 (digit (1- k)))
            (incf k 2)
            (setf u (floor u (digit (1- k)))))
          (cond ((>= (+ n u) v) (push (char mystery k) out) (incf n u))
                (t (incf j 2) (setf v (floor v (digit (1- j)))))))))))

(define-test roman-numerals
  (true (loop for n from -3 to 5000
              always (string= (tex-roman n) (printed (lambda (p) (print-roman-int p n)))))))

(define-test scaled-and-glue
  (is string= "-0.5" (printed (lambda (p) (print-scaled p -32768))))
  (is string= "1.0filll" (printed (lambda (p) (print-glue p 65536 :filll "pt"))))
  (is string= "10.0pt plus 1.0fil minus 2.0pt"
      (printed (lambda (p) (print-spec p 655360 65536 :fil 131072 :normal "pt"))))
  (is string= "0.0" (printed (lambda (p) (print-spec p 0 0 :normal 0 :normal)))))

(define-test file-names
  (is string= "a.log" (printed (lambda (p) (print-file-name p "a.log"))))
  (is string= "\"my file.log\"" (printed (lambda (p) (print-file-name p "my \"file\".log")))))

(define-test control-sequences-and-token-lists
  (flet ((show (string &rest keys)
           (let* ((host (apply #'make-instance 'test-host keys))
                  (p (printer-for host))
                  (tokens (tokens-of host string)))
             (octets-to-string (with-new-string (p) (token-show p tokens))))))
    (is string= "a\\relax b" (show "a\\relax b"))
    (is string= "/relax " (show "\\relax" :escape 47))
    (is string= "relax " (show "\\relax" :escape -1))
    (is string= "érelax " (show "\\relax" :escape 233))
    (is string= "\\x " (show "\\x"))))

(define-test token-lists-print-like-the-tokenizer-module
  (true (holds (generator (list (integer 0 5) :max-length 40))
               (lambda (kinds)
                 (let* ((host (make-instance 'test-host))
                        (p (printer-for host))
                        (tokens (tokens-of host (format nil "~{~A~}"
                                                        (mapcar (lambda (kind)
                                                                  (aref #("a" "é" " " "\\relax " "1" "\\z ")
                                                                        kind))
                                                                kinds)))))
                   (equalp (with-new-string (p) (token-show p tokens))
                           (lisptex.tokens:tokens-to-octets host tokens)))))))

(define-test long-token-lists-end-with-etc
  (let* ((host (make-instance 'test-host))
         (p (printer-for host)))
    (show-token-list p (tokens-of host "abcdefgh") :limit 5)
    (is string= "abcde\\ETC." (utf8 (terminal-sink p)))))
