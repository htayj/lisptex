(in-package #:lisptex.tokens.tests)

(defun letters (string)
  (make-token-list (map 'list (lambda (c) (make-token 11 (char-code c))) string)))

(define-test macro-parameters
  :parent tokens
  (let* ((env (plain-env))
         (in (make-input env))
         (body (make-token-list (list (make-token 11 97) (make-token +out-param-cmd+ 1)
                                      (make-token 11 98) (make-token +out-param-cmd+ 2)
                                      (make-token +out-param-cmd+ 1))))
         (inner (make-token-list (list (make-token +out-param-cmd+ 1) (make-token 11 122)))))
    (push-macro in body (list (letters "xy") (letters "")))
    (is equal (chars 11 "a") (describe-tokens env (list (get-token in))))
    (push-macro in inner (list (letters "q")))
    (is equal (chars 11 "qzxybxy") (describe-tokens env (collect-tokens in)))
    (is = 0 (input-depth in))
    (is = 0 (lisptex.tokens::input-param-count in))))

(define-test every-eof-and-pseudo-files
  :parent tokens
  (let* ((env (plain-env))
         (in (make-input env)))
    (setf (every-eof env) (letters "E"))
    (push-file in (make-string-source "a"))
    (is equal `(,@(chars 11 "a") ,*space* ,@(chars 11 "E")) (describe-tokens env (collect-tokens in)))
    (push-file in (make-pseudo-file (list (string-to-octets "a  ") (string-to-octets "b")))
               :kind :scantokens)
    (is equal `(,@(chars 11 "a") ,*space* ,@(chars 11 "b") ,*space* ,@(chars 11 "E"))
        (describe-tokens env (collect-tokens in)))
    (push-file in (make-pseudo-file (list (string-to-octets "a") (string-to-octets "b")))
               :kind :scantextokens)
    (is equal `(,@(chars 11 "a") ,*space* ,@(chars 11 "b"))
        (describe-tokens env (collect-tokens in)))))

(define-test end-input-and-file-ended
  :parent tokens
  (let* ((ended '())
         (env (plain-env))
         (in (make-input env)))
    (defmethod file-ended ((e (eql env)) kind) (push kind ended))
    (push-file in (make-string-source (format nil "a~%b~%c")))
    (get-token in)
    (end-input in)
    (is equal `(,*space*) (describe-tokens env (collect-tokens in)))
    (is equal '(:file) ended)))

(define-test read-lines
  :parent tokens
  (let* ((env (plain-env))
         (in (make-input env)))
    (push-file in (make-string-source (format nil "ab~%c")) :kind :read)
    (is equal `(,@(chars 11 "ab") ,*space*)
        (describe-tokens env (list (get-token in) (get-token in) (get-token in))))
    (is = 0 (get-token in))
    (is = 0 (get-token in))
    (end-file-reading in)
    (false (get-token in))))

(define-test no-new-control-sequences
  :parent tokens
  (let* ((env (plain-env))
         (in (make-input env)))
    (push-file in (make-string-source "\\known\\unknown~"))
    (get-token in)
    (true (get-next in))
    (is = (undefined-cs env) (input-cur-cs in))
    (true (get-next in))
    (is = (undefined-cs env) (input-cur-cs in))))

(define-test alignment-template-end
  :parent tokens
  (let* ((env (plain-env))
         (in (make-input env)))
    (setf (input-align-state in) 1000000)
    (push-token-list in (letters "u") +token-type-u-template+)
    (collect-tokens in)
    (is = 0 (input-align-state in))
    (push-token-list in (letters "u") +token-type-u-template+)
    (collect-tokens in)
    (is equal '((:interwoven-alignment-preambles)) (standalone-errors env))))

(define-test input-stack-is-full-past-its-size
  :parent tokens
  (let* ((env (plain-env))
         (in (make-input env)))
    (dotimes (i 10001) (push-token-list in (letters "u") +token-type-inserted+))
    (is equal '() (standalone-errors env))
    (is = 10000 (input-max-depth in))
    (push-token-list in (letters "u") +token-type-inserted+)
    (is equal '((:input-stack-full 10000)) (standalone-errors env))
    (is = 10001 (input-max-depth in))))

(define-test reinsert-token-shares-backed-up-level
  :parent tokens
  (let* ((env (plain-env))
         (in (make-input env))
         (tok-a (make-token 11 (char-code #\a)))
         (tok-b (make-token 11 (char-code #\b)))
         (tok-c (make-token 11 (char-code #\c)))
         (tok-l (make-token 1 (char-code #\{)))
         (tok-r (make-token 2 (char-code #\}))))
    (setf (input-align-state in) 1000000)
    (reinsert-token in tok-c nil)
    (reinsert-token in tok-r t)
    (reinsert-token in tok-b t)
    (reinsert-token in tok-l t)
    (reinsert-token in tok-a t)
    (is = 1 (input-depth in))
    (is = 1000000 (input-align-state in))
    (is = (level-start (current-level in)) (level-loc (current-level in)))
    (is equal (list tok-a tok-l tok-b tok-r tok-c) (collect-tokens in))
    (is = 1000000 (input-align-state in))))

(define-test param-stack-overflows-at-configured-size
  :parent tokens
  (let* ((env (plain-env))
         (in (make-input env)))
    (setf (input-param-size in) 2)
    (push-macro in (letters "x") (list (letters "a") (letters "b")))
    (is equal '() (standalone-errors env))
    (push-macro in (letters "y") (list (letters "c")))
    (is equal '((:param-stack-full 2)) (standalone-errors env))
    (is = 3 (input-max-params in))))

(define-test back-input-keeps-v-template-level
  :parent tokens
  (let* ((env (plain-env))
         (in (make-input env)))
    (push-token-list in (letters "v") +token-type-v-template+)
    (get-token in)
    (back-input in)
    (is = 2 (input-depth in))
    (push-token-list in (letters "w") +token-type-inserted+)
    (get-token in)
    (back-input in)
    (is = 3 (input-depth in))
    (is equal (chars 11 "wv") (describe-tokens env (collect-tokens in)))))

(define-test input-stack-matches-pushback-model
  :parent tokens
  (true (holds (generator (tuple (table-generator) (lines-generator)
                                 (list (integer 0 4) :max-length 40)))
               (lambda (x)
                 (destructuring-bind (table-spec line-spec ops) x
                   (let* ((lines (mapcar (lambda (line) (mapcar #'pool line)) line-spec))
                          (octets (lines-to-octets lines))
                          (env (make-env (pool-overrides table-spec)))
                          (base (tokenize env octets))
                          (in (make-input env))
                          (inserted (make-token-list (list (make-token 11 120) (make-token 1 123)
                                                           (make-token 2 125) (make-token 2 125))))
                          (pending '())
                          (last nil)
                          (align 1000000))
                     (push-file in (make-octets-source octets))
                     (flet ((expect ()
                              (let ((token (if pending (pop pending) (pop base))))
                                (when token
                                  (case (token-cmd token)
                                    (1 (unless (cs-token-p token) (incf align)))
                                    (2 (unless (cs-token-p token) (decf align)))))
                                token)))
                       (and (loop for op in ops
                                  always (case op
                                           (3 (when last
                                                (back-input in last)
                                                (push last pending)
                                                (unless (cs-token-p last)
                                                  (case (token-cmd last)
                                                    (1 (decf align))
                                                    (2 (incf align))))
                                                (setf last nil))
                                            t)
                                           (4 (push-token-list in inserted +token-type-inserted+)
                                            (setf pending (append (coerce inserted 'list) pending))
                                            t)
                                           (t (eql (setf last (get-token in)) (expect)))))
                            (loop for expected = (expect)
                                  always (eql expected (get-token in))
                                  while expected)
                            (= align (input-align-state in))))))))))
