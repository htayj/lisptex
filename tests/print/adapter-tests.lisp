(in-package #:lisptex.print.tests)

(define-test eqtb-traces-reach-the-transcript
  (let* ((p (printer-for (make-instance 'test-host)))
         (eqtb (lisptex.eqtb:make-eqtb
                :host (make-instance 'printing-host :printer p))))
    (lisptex.eqtb:host-diagnostic (lisptex.eqtb:eqtb-host eqtb) "{changing \\count1=0}" nil)
    (is string= "" (utf8 (terminal-sink p)))
    (is string= (text "{changing \\count1=0}" "") (utf8 (log-sink p)))))

(defclass reporting-env (printing-env lisptex.tokens:standalone-env) ())

(define-test tokenizer-errors-are-reported
  (let* ((p (printer-for (make-instance 'test-host) :interaction +nonstop-mode+))
         (in (lisptex.tokens:make-input (make-instance 'reporting-env :printer p))))
    (lisptex.tokens:push-file in (lisptex.tokens:make-octets-source
                                  (coerce #(97 255 98 99 100 127 101) 'octets)))
    (lisptex.tokens:collect-tokens in)
    (let ((terminal (utf8 (terminal-sink p))))
      (true (search "! String contains an invalid utf-8 sequence." terminal))
      (true (search "! Text line contains an invalid character." terminal)))
    (is = 2 (printer-error-count p))
    (true (printer-deletions-allowed p))))

(define-test eqtb-trace-operations-keep-their-line-breaking
  (flet ((lines (kind)
           (let* ((p (printer-for (make-instance 'test-host)))
                  (host (make-instance 'printing-host :printer p)))
             (lisptex.eqtb:host-diagnostic-operations
              host
              (list (cons :print (make-string 70 :initial-element #\x))
                    (cons kind (make-string 20 :initial-element #\y))
                    (cons :code 122))
              nil)
             (mapcar #'length (uiop:split-string (utf8 (log-sink p)) :separator '(#\Newline))))))
    (is equal '(79 12 0) (lines :print))
    (is equal '(80 11 0) (lines :tprint))))
