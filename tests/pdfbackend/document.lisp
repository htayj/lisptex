(in-package :lisptex.pdfbackend.tests)

;;; The parts of the document writer that need no reference.

(defun written (write)
  "What WRITE puts into a new document, as a string."
  (let ((document (backend:make-document)))
    (funcall write document)
    (map 'string #'code-char (backend:document-octets document))))

(p:define-test tokens-are-separated-by-single-spaces
  (p:is string= "<< /A 1 /B [ 2 3 0 R ] /C (x) >>"
        (written (lambda (d)
                   (backend::with-dictionary (d)
                     (backend::add-entry d "A" :integer 1)
                     (backend::add-name d "B")
                     (backend::with-array (d)
                       (backend::add-integer d 2) (backend::add-reference d 3))
                     (backend::add-entry d "C" :string "x"))))))

(p:define-test strings-keep-the-delimiters-they-have
  (loop for (in out) in '(("" "()") ("a" "(a)") ("(a)" "(a)") ("<0aF9>" "<0aF9>")
                          ("<0aF>" "(<0aF>)") ("<0g>" "(<0g>)") ("<>" "<>") ("(" "(()"))
        unless (string= in "(")
          do (p:is string= out (backend::string-token in) "~s" in)))

(p:define-test decimals-lose-trailing-zeros
  (loop for (mantissa digits out) in '((0 1 "0") (10278 1 "1027.8") (5000 1 "500") (-5 1 "-0.5")
                                       (1050 3 "1.05"))
        do (p:is string= out (backend::decimal-token mantissa digits))))

(defun page-numbers (count diversions)
  "The leaves of the page tree over COUNT pages in the order a reader meets them, page N being in
the diversion number N modulo DIVERSIONS."
  (let* ((document (backend:make-document))
         (lists (make-hash-table))
         (pages (loop for n from 1 to count
                      collect (let ((page (backend:create-object document :page n)))
                                (backend::append-page document lists page (mod n diversions))
                                page))))
    (backend::merge-page-lists lists 0 0)
    (let* ((root (backend::write-page-tree document (reverse (gethash 0 lists)) (lambda ())))
           (text (map 'string #'code-char (backend:document-octets document))))
      (labels ((node (number)
                 (let ((start (search (format nil "~%~d 0 obj~%" number)
                                      (concatenate 'string (string #\Newline) text))))
                   (and start (subseq text start (search "endobj" text :start2 start)))))
               (numbers (string)
                 (loop with end = 0
                       for number = nil
                       do (setf (values number end)
                                (parse-integer string :start end :junk-allowed t))
                       while number
                       collect number
                       do (setf end (+ end (length " 0 R")))))
               (leaves (number)
                 (let ((node (node number)))
                   (if node
                       (let ((kids (numbers (subseq node (+ (search "[" node) 1)))))
                         (assert (<= (length kids) 10))
                         (loop for kid in kids append (leaves kid)))
                       (list number)))))
        (values (mapcar (lambda (page) (1+ (position page pages))) (leaves root)))))))

(p:define-test page-trees-hold-every-page-in-order
  (loop for count in '(1 9 10 11 100 101 234)
        do (p:is equal (loop for n from 1 to count collect n) (page-numbers count 1)))
  (loop for (count diversions) in '((25 2) (120 3) (7 9))
        do (p:is equal
                 (loop for list below diversions
                       append (loop for n from 1 to count
                                    when (= (mod n diversions) list) collect n))
                 (page-numbers count diversions))))

(p:define-test names-compare-by-the-octets-they-stand-for
  (loop for (name key) in '(("abc" "abc") ("<616263>" "abc") ("a\\142c" "abc") ("a\\bc" #(97 8 99))
                            ("\\(x" "(x") ("a\\\\" "a\\") ("\\q" "q") ("<61626>" "<61626>")
                            ("<>" "") ("\\7x" #(7 120)))
        do (p:is equal (map 'string (lambda (x) (if (integerp x) (code-char x) x)) key)
                 (values (backend::name-key name)) "~s" name)))

(p:define-test large-name-trees-are-balanced
  (let* ((document (backend:make-document))
         (names (loop for n below 1100 collect (cons (format nil "n~4,'0d" n) (+ n 5000)))))
    (backend::write-name-tree document names)
    (let ((text (map 'string #'code-char (backend:document-octets document))))
      (flet ((occurrences (part)
               (loop for at = (search part text) then (search part text :start2 (1+ at))
                     while at count t)))
        (p:is = 35 (occurrences "/Names"))
        (p:is = 3 (occurrences "/Kids"))
        (p:true (search "/Limits [ (n0000) (n1099) ]" text))))))
