(in-package #:lisptex.tokens.tests)

(defun tokens-of (env string &rest keys)
  (describe-tokens env (apply #'tokenize-string env string keys)))

(define-test tokenizer-examples
  :parent tokens
  (let ((env (plain-env)))
    (is equal `(,(word "foo") ,@(chars 11 "bar") ,*space*) (tokens-of env "\\foo  bar"))
    (is equal `(,@(chars 11 "a") ,*space* ,(word "par") ,@(chars 11 "b") ,*space*)
        (tokens-of env (format nil "a~%  ~%b")))
    (is equal `(,@(chars 11 "ac") ,*space*) (tokens-of env (format nil "a%b~%   c")))
    (is equal `((:char 1 123) (:char 2 125) (:char 3 36) (:char 4 38) (:char 6 35)
                (:char 7 94) (:char 8 95) (:active 126) (:char 12 49) ,*space*)
        (tokens-of env "{}$&#^_~1"))
    (is equal `((:cs 49) ,@(chars 12 "2") ,*space* ,@(chars 11 "x") ,*space*)
        (tokens-of env "\\12 x"))
    (is equal `((:cs 32) ,@(chars 11 "x") ,*space*) (tokens-of env "\\   x"))
    (is equal `((:cs 13)) (tokens-of env "\\"))
    (is equal `((:cs #x3BB) (:char 12 #x3BB) ,*space*) (tokens-of env "\\λλ"))
    (is equal '() (standalone-errors env))))

(define-test empty-file-is-one-blank-line
  :parent tokens
  (let ((env (plain-env)))
    (is equal `(,(word "par")) (tokens-of env ""))
    (is equal '() (tokens-of env "" :kind :scantokens))))

(define-test end-line-char-is-sampled-when-a-file-opens
  :parent tokens
  (let* ((env (plain-env))
         (in (make-input env)))
    (push-file in (make-string-source (format nil "a~%b")))
    (setf (end-line-char env) -1)
    (is equal `(,@(chars 11 "a") ,*space* ,@(chars 11 "b"))
        (describe-tokens env (collect-tokens in)))))

(define-test end-line-char
  :parent tokens
  (let ((env (plain-env :end-line-char -1)))
    (is equal (chars 11 "ab") (tokens-of env (format nil "a~%~%b")))
    (is equal '((:cs)) (tokens-of env "\\")))
  (let ((env (plain-env :end-line-char 200)))
    (is equal (chars 11 "ab") (tokens-of env (format nil "a~%b"))))
  (let ((env (plain-env :end-line-char 33)))
    (is equal `(,@(chars 11 "a") ,@(chars 12 "!") ,@(chars 12 "!")) (tokens-of env (format nil "a~%~%")))))

(define-test hat-notation-examples
  :parent tokens
  (let ((env (plain-env)))
    (is equal `(,@(chars 11 "A") ,*space*) (tokens-of env "^^41"))
    (is equal `(,@(chars 11 "A") ,*space*) (tokens-of env "^^^^0041"))
    (is equal `((:char 12 #x1F600) ,*space*) (tokens-of env "^^^^^^01f600"))
    (is equal `((:char 12 #x3BB) ,*space*) (tokens-of env "^^^^03bb"))
    (is equal `(,@(chars 11 "z") ,*space*) (tokens-of env "^^:"))
    (is equal `(,(word "foo") ,@(chars 11 "x") ,*space*) (tokens-of env "^^5cfoo x"))
    (is equal `(,(word "Ab") ,@(chars 12 "1") ,*space*) (tokens-of env "\\^^41b1"))
    (is equal `(,(word "aAb")) (tokens-of env "\\a^^41b "))
    (is equal `((:cs 97 #x3BB 98))
        (progn (set-catcode (env-catcodes env) 0 #x3BB 11)
               (tokens-of env "\\a^^^^03bbb")))
    (is equal '() (standalone-errors env))))

(define-test hat-notation-quirks
  :parent tokens
  (let ((env (plain-env)))
    (is equal `((:char 7 94) (:char 7 94) (:char 12 #xE9) ,*space*) (tokens-of env "^^5e^é"))
    (is equal `((:char 12 #x1E) ,@(chars 12 "5") ,@(chars 11 "e") ,*space*)
        (tokens-of env "^^5e^^5e"))
    (is equal `(,(word "par")) (tokens-of env "^^M"))
    (is equal `(,@(chars 11 "a") ,*space*) (tokens-of env "a^^MA")))
  (let ((env (plain-env :end-line-char -1)))
    (is equal `(,@(chars 11 "x") (:char 12 96)) (tokens-of env "x^^"))
    (is equal `((:char 12 #x1E) (:char 7 94) ,@(chars 11 "zz")) (tokens-of env "^^^^zz"))
    (is equal '((:four-hex-digits-end-of-input)) (standalone-errors env))))

(define-test invalid-input
  :parent tokens
  (let ((env (plain-env)))
    (is equal `(,@(chars 11 "ab") ,*space*) (tokens-of env (format nil "a~Cb" (code-char 127))))
    (is equal '((:invalid-character 127)) (standalone-errors env)))
  (let ((env (plain-env)))
    (is equal `((:char 12 #xFFFD) ,@(chars 11 "c") ,*space*)
        (describe-tokens env (tokenize env (to-octets '(#xFF 97 98 99)))))
    (is equal '((:invalid-utf8)) (standalone-errors env))))

(define-test catcode-table-switching
  :parent tokens
  (let* ((env (plain-env))
         (in (make-input env)))
    (init-catcode-table (env-catcodes env) 3)
    (set-catcode (env-catcodes env) 3 98 13)
    (push-file in (make-string-source "abb"))
    (is equal '(:char 11 97) (describe-token env (get-token in)))
    (is equal '(:char 11 98) (describe-token env (get-token in)))
    (setf (current-catcode-table env) 3)
    (is equal '(:active 98) (describe-token env (get-token in)))
    (setf (current-catcode-table env) 0)
    (is equal *space* (describe-token env (get-token in)))
    (false (get-token in)))
  (let* ((env (plain-env))
         (in (make-input env)))
    (push-file in (make-string-source "\\a b{") :catcode-table :detokenized)
    (is equal `(,@(chars 12 "\\a") ,*space* ,@(chars 12 "b{") (:char 12 13))
        (describe-tokens env (collect-tokens in)))))

(defun random-env (table-spec eol-spec)
  (make-env (pool-overrides table-spec) :end-line-char (end-line-spec eol-spec)))

(define-test tokenizer-matches-model
  :parent tokens
  (true (holds (generator (tuple (table-generator) (lines-generator)
                                 (tuple (integer 0 2) (integer 0 (1- *pool-size*)))))
               (lambda (x)
                 (destructuring-bind (table-spec line-spec eol-spec) x
                   (let* ((env (random-env table-spec eol-spec))
                          (eol (end-line-char env))
                          (lines (mapcar (lambda (line) (mapcar #'pool line)) line-spec))
                          (cat (lambda (code) (catcode (env-catcodes env) 0 code))))
                     (or (doubled-sup-p lines cat eol)
                         (multiple-value-bind (expected invalid) (model-tokenize lines cat eol)
                           (and (equal expected
                                       (describe-tokens env (tokenize env (lines-to-octets lines))))
                                (= invalid (length (standalone-errors env))))))))))))

(defun hat-form (code form)
  (flet ((hex (digits) (map 'list #'char-code (format nil "~(~v,'0x~)" digits code)))
         (hats (n) (make-list n :initial-element 94)))
    (let ((flipped (if (< code 64) (+ code 64) (- code 64))))
      (cond ((= code 32) (list code))
            ((and (= form 1) (< code 128)
                  (not (or (<= 48 flipped 57) (<= 97 flipped 102) (= flipped 94))))
             (append (hats 2) (list flipped)))
            ((and (= form 2) (< code 256)) (append (hats 2) (hex 2)))
            ((and (= form 3) (< code #x10000)) (append (hats 4) (hex 4)))
            ((= form 4) (append (hats 6) (hex 6)))
            (t (list code))))))

(define-test hat-notation-is-transparent
  :parent tokens
  (true (holds (generator (tuple (table-generator)
                                 (list (list (tuple (integer 0 (1- *pool-size*)) (integer 0 4))
                                             :max-length 12)
                                       :max-length 5)
                                 (integer 0 1)))
               (lambda (x)
                 (destructuring-bind (table-spec line-spec eol-choice) x
                   (let* ((overrides (append (remove 7 (pool-overrides table-spec) :key #'second)
                                             '((94 7))))
                          (eol (if (zerop eol-choice) 13 -1))
                          (atoms (mapcar (lambda (line)
                                           (mapcar (lambda (atom)
                                                     (list (if (= 94 (pool (first atom)))
                                                               97
                                                               (pool (first atom)))
                                                           (second atom)))
                                                   line))
                                         line-spec))
                          (plain (mapcar (lambda (line) (mapcar #'first line)) atoms))
                          (hatted (mapcar (lambda (line)
                                            (loop for (code form) in line
                                                  append (hat-form code form)))
                                          atoms))
                          (env-a (make-env overrides :end-line-char eol))
                          (env-b (make-env overrides :end-line-char eol)))
                     (equal (describe-tokens env-a (tokenize env-a (lines-to-octets plain)))
                            (describe-tokens env-b (tokenize env-b (lines-to-octets hatted))))))))))

(defun stream-invariants-hold (env octets)
  (let ((in (make-input env))
        (previous-space t)
        (previous-skip nil)
        (allowed '(1 2 3 4 6 7 8 10 11 12)))
    (push-file in (make-octets-source octets))
    (loop while (get-token in)
          always (let* ((cs (input-cur-cs in))
                        (cmd (input-cur-cmd in))
                        (space (and (zerop cs) (= cmd 10))))
                   (prog1 (and (or (plusp cs) (member cmd allowed))
                               (or (not space) (= 32 (input-cur-chr in)))
                               (not (and space (or previous-space previous-skip))))
                     (setf previous-space space
                           previous-skip (and (plusp cs)
                                              (eql (input-state in) +state-skip-blanks+))))))))

(define-test stream-invariants-on-arbitrary-bytes
  :parent tokens
  (true (holds (generator (tuple (list (tuple (integer 0 (1- (length *byte-pool*))) (integer 0 15))
                                       :max-length 12)
                                 (bytes-generator)
                                 (integer 0 2)))
               (lambda (x)
                 (destructuring-bind (table-spec indices eol-choice) x
                   (let ((env (make-env (loop for (index cat) in table-spec
                                              collect (list (aref *byte-pool* index) cat))
                                        :end-line-char (aref #(13 -1 94) eol-choice))))
                     (stream-invariants-hold env (pool-bytes indices))))))))

(define-test tokens-independent-of-chunking
  :parent tokens
  (true (holds (generator (tuple (list (tuple (integer 0 (1- (length *byte-pool*))) (integer 0 15))
                                       :max-length 12)
                                 (bytes-generator)
                                 (list (integer 1 7) :max-length 5)))
               (lambda (x)
                 (destructuring-bind (table-spec indices sizes) x
                   (let* ((overrides (loop for (index cat) in table-spec
                                           collect (list (aref *byte-pool* index) cat)))
                          (octets (pool-bytes indices))
                          (env-a (make-env overrides))
                          (env-b (make-env overrides)))
                     (equal (describe-tokens env-a (tokenize env-a octets))
                            (describe-tokens env-b (tokenize env-b octets :chunks sizes)))))))))

(define-test tokens-independent-of-file-boundaries
  :parent tokens
  (true (holds (generator (tuple (table-generator) (lines-generator) (integer 0 6)))
               (lambda (x)
                 (destructuring-bind (table-spec line-spec cut) x
                   (let* ((lines (mapcar (lambda (line) (mapcar #'pool line)) line-spec))
                          (cut (min cut (length lines)))
                          (env-a (make-env (pool-overrides table-spec)))
                          (env-b (make-env (pool-overrides table-spec)))
                          (in (make-input env-b)))
                     (dolist (part (list (subseq lines cut) (subseq lines 0 cut)))
                       (when part
                         (push-file in (make-octets-source (lines-to-octets part)))))
                     (or (null lines)
                         (equal (describe-tokens env-a (tokenize env-a (lines-to-octets lines)))
                                (describe-tokens env-b (collect-tokens in))))))))))
