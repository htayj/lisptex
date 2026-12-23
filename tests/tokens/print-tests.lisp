(in-package #:lisptex.tokens.tests)

(define-test detokenize-examples
  :parent tokens
  (let* ((env (plain-env))
         (show (lambda (string) (tokens-to-string env (tokenize-string env string)))))
    (is string= "\\foo bar{##1}\\1\\a b~ " (funcall show "\\foo   bar{#1}\\1\\a b~"))
    (is string= "##" (tokens-to-string env (list (make-token 6 35))))
    (is string= "#" (tokens-to-string env (list (make-token 6 35)) :double-params nil))
    (is string= "\\csname\\endcsname " (tokens-to-string env (list (cs-token (null-cs env)))))
    (is string= "\\NONEXISTENT." (tokens-to-string env (list (cs-token 9999))))
    (is string= "#1#2->#2#!"
        (tokens-to-string env (list (make-token +match-cmd+ 35) (make-token +match-cmd+ 35)
                                    (make-token +end-match-cmd+ 0)
                                    (make-token +out-param-cmd+ 2)
                                    (make-token +out-param-cmd+ 10)
                                    (make-token 11 97))))
    (is string= "\\BAD." (tokens-to-string env (list (make-token 15 0))))
    (setf (escape-char env) -1)
    (is string= "foo " (funcall show "\\foo"))
    (is equal `(,@(chars 12 "a") ,*space* ,@(chars 12 "λ{"))
        (describe-tokens env (coerce (octets-to-other-tokens (string-to-octets "a λ{")) 'list)))))

(defun printable-tokens (env spec)
  "Builds from SPEC a token list whose printed form re-tokenizes to itself under ENV's table. Returns (values tokens expected)."
  (let ((store (env-catcodes env))
        (tokens '())
        (blocks-space t))
    (flet ((cat (code) (catcode store 0 code))
           (cs (codes)
             (let ((name (codes-to-octets codes)))
               (cs-token (cs-intern env name 0 (length name) t)))))
      (loop for (kind index name) in spec
            for code = (pool index)
            do (case kind
                 (0 (when (and (member (cat code) '(1 2 3 4 8 11 12)) (/= code 32))
                      (push (make-token (cat code) code) tokens)
                      (setf blocks-space nil)))
                 (1 (let ((letters (remove 11 (mapcar #'pool name) :key #'cat :test #'/=)))
                      (when letters
                        (push (cs letters) tokens)
                        (setf blocks-space t))))
                 (2 (unless (or (= code 32) (= 7 (cat code)))
                      (push (cs (list code)) tokens)
                      (setf blocks-space (and (member (cat code) '(10 11)) t))))
                 (3 (unless blocks-space
                      (push +space-token+ tokens)
                      (setf blocks-space t)))
                 (4 (when (= 13 (cat code))
                      (push (cs-token (active-cs env code t)) tokens)
                      (setf blocks-space nil)))
                 (5 (when (= 6 (cat code))
                      (push (make-token 6 code) tokens)
                      (setf blocks-space nil))))))
    (when (eql (first tokens) +space-token+) (pop tokens))
    (let ((tokens (reverse tokens)))
      (values tokens
              (loop for token in tokens
                    collect token
                    when (and (not (cs-token-p token)) (= 6 (token-cmd token)))
                      collect token)))))

(define-test detokenize-then-tokenize-round-trips
  :parent tokens
  (true (holds (generator (tuple (table-generator)
                                 (list (tuple (integer 0 5) (integer 0 (1- *pool-size*))
                                              (list (integer 0 (1- *pool-size*)) :max-length 4))
                                       :max-length 20)))
               (lambda (x)
                 (destructuring-bind (table-spec spec) x
                   (let ((env (make-env (append (pool-overrides table-spec) '((32 10) (92 0)))
                                        :end-line-char -1)))
                     (multiple-value-bind (tokens expected) (printable-tokens env spec)
                       (equal expected (tokenize env (tokens-to-octets env tokens))))))))))
