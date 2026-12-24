(in-package :lisptex.fontlib)

;;; lfontlib.c: the Lua table vf, for the lua commands of virtual characters

(defvar *vf-functions* '() "Names and functions of the shipper, the font table and the Lua state.")

(defmacro define-vf (name (shipper table state) (&optional (shown name)) &body body)
  "A function of the library, which may run only while a lua command does. SHOWN is its name in the
error outside of one."
  `(setf *vf-functions*
         (acons ,name
                (lambda (,shipper ,table ,state)
                  (declare (ignorable ,table ,state))
                  (unless (and ,shipper (shipout:lua-packet ,shipper))
                    (fail ,table "vf" "vf.~a() outside virtual font" ,shown))
                  ,@body
                  0)
                (remove ,name *vf-functions* :key #'car :test #'string=))))

(define-vf "char" (shipper table state) ()
  (shipout:lua-packet-char shipper (font-number state 1)))

(define-vf "down" (shipper table state) ()
  (shipout:lua-packet-down shipper (font-number state 1)))

(define-vf "fontid" (shipper table state) ()
  (setf (shipout:packet-current (shipout:lua-packet shipper)) (font-number state 1)))

(define-vf "image" (shipper table state) ()
  (let ((reference (font-number state 1)))
    (lua:lua-push-raw-ref state reference)
    (check-image state)
    (lua:lua-pop state 1)
    (shipout:place-packet-command (shipout:shipper-backend shipper) shipper
                                  (list :image reference))))

(define-vf "node" (shipper table state) ()
  (let ((node (nodelib:numbered-node (font-table-node-library table) (font-number state 1))))
    (when node (shipout:hlist-out shipper node))))

(define-vf "nop" (shipper table state) ())

(define-vf "pop" (shipper table state) () (shipout:lua-packet-pop shipper))
(define-vf "push" (shipper table state) () (shipout:lua-packet-push shipper))

(define-vf "right" (shipper table state) ()
  (shipout:lua-packet-right shipper (font-number state 1)))

(define-vf "rule" (shipper table state) ()
  (let ((width (font-number state 1)) (height (font-number state 2)))
    (shipout:lua-packet-rule shipper width height)))

(define-vf "special" (shipper table state) ()
  (let ((octets (nodelib:octets-argument state 1)))
    (when octets
      (shipout:place-packet-command (shipout:shipper-backend shipper) shipper
                                    (list :special octets)))))

(define-vf "pdf" (shipper table state) ("special")
  (let ((count (lua:lua-get-top state)))
    (unless (and (plusp count)
                 (or (lua:lua-string-p state count) (lua:lua-number-p state count)))
      (raise "no string to print"))
    (unless (<= count 2) (raise "invalid number of arguments"))
    (let ((mode (if (= count 1)
                    +set-origin+
                    (or (and (= (lua:lua-type-code state 1) lua:+lua-tstring+)
                             (position (text-at state 1) *literal-modes* :test #'string= :end 5))
                        (raise "invalid first argument for print literal mode")))))
      (when (dvi-output-p table)
        (fail table "pdf backend" "pdf.print() not allowed in DVI mode (outputmode = ~d)"
              (shipout:parameter (shipout:shipper-host shipper) :output-mode)))
      (print-literal shipper (nth mode *literal-modes*) mode
                     (nodelib:octets-argument state count)))))

(defun print-literal (shipper name mode octets)
  "luapdfprint. Unlike a literal, text stays in text mode, and after direct the text matrix is not set
again."
  (flet ((command (&rest command)
           (shipout:place-packet-command (shipout:shipper-backend shipper) shipper command))
         (is (word) (string= name word)))
    (let ((raw (position "raw" *literal-modes* :test #'string=)))
      (when (is "text") (command :pdf-mode mode))
      (command :pdf (if (or (is "text") (is "direct")) raw mode) octets))))

(defun vf-library-function-names () (sort (mapcar #'car *vf-functions*) #'string<))

(defmacro with-fatal-shipping-errors ((table) &body body)
  "Errors of shipping and of the back ends end the run. As plain conditions they would become Lua
errors, which Lua code can catch."
  `(handler-case (progn ,@body)
     (shipout:shipout-error (condition)
       (fail-shipping ,table (shipout:shipout-error-kind condition)
                      (shipout:shipout-error-message condition)))
     (pdf:pdfbackend-error (condition)
       (let* ((text (princ-to-string condition)) (end (search ": " text)))
         (fail-shipping ,table (subseq text 0 end) (subseq text (+ 2 end)))))
     (page:pdfpage-error (condition)
       (fail-shipping ,table "pdf backend" (princ-to-string condition)))))

(defun fail-shipping (table kind message)
  (fail table (if (stringp kind) kind (string-downcase kind)) "~a" message))

(defun open-vf-library (table state shipper &key (wrapper #'identity))
  "Install the table vf in the Lua STATE for the fonts of TABLE. SHIPPER is a function without
arguments that returns the shipper. WRAPPER is as in OPEN-FONT-LIBRARY."
  (declare (type function shipper wrapper))
  (lua:lua-new-table state)
  (loop for (name . function) in *vf-functions*
        do (let ((function function))
             (push-library-function
              state wrapper
              (lambda (state)
                (with-fatal-shipping-errors (table)
                  (funcall function (funcall shipper) table state))))
             (lua:lua-set-field state -2 name)))
  (finish-library state "vf")
  table)
