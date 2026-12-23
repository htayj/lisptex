(in-package #:lisptex.tokens.tests)

(defparameter *trials*
  (let ((value (uiop:getenv "LISPTEX_TRIALS")))
    (if value (parse-integer value) 300)))

;; check-it caps bounded integers at *size*, which defaults to 10 and would
;; keep most catcodes and most of the character pool out of every generator.
(defparameter *generator-size* #x200000)

(defun holds (generator test &optional (trials *trials*))
  (let ((check-it:*num-trials* trials)
        (check-it:*size* *generator-size*)
        (check-it:*list-size* 40)
        (check-it:*check-it-output* *standard-output*))
    (check-it generator test)))

(defparameter *pool*
  (vector 97 98 102 90 49 48 92 37 123 125 36 38 35 94 95 126 32 9 0 127 64 33
          #xE9 #x3BB #x20AC #x1F600))

(defparameter *pool-size* (length *pool*))

(defun pool (index) (aref *pool* index))

(defparameter *byte-pool*
  (vector 10 13 32 92 94 37 97 98 49 102 123 125 0 127 #xC3 #xA9 #xE2 #x82 #xAC
          #xF0 #x9F #x98 #x80 #xFF #xBF 35 126 36 9 65 94 10))

(defun make-env (overrides &key (end-line-char 13) (escape-char 92))
  "A standalone env whose table 0 is the initex table plus OVERRIDES, a list of (code catcode)."
  (let ((env (make-instance 'standalone-env :end-line-char end-line-char
                                            :escape-char escape-char)))
    (loop for (code cat) in overrides
          do (set-catcode (env-catcodes env) 0 code cat))
    env))

(defparameter *plain-overrides*
  '((123 1) (125 2) (36 3) (38 4) (35 6) (94 7) (95 8) (126 13) (9 10)))

(defun plain-env (&rest keys)
  (apply #'make-env *plain-overrides* keys))

(defun pool-overrides (spec)
  (loop for (index cat) in spec collect (list (pool index) cat)))

(defun tokenize (env octets &key chunks (kind :file))
  (let ((in (make-input env)))
    (push-file in (if chunks
                      (make-chunked-source (split-octets octets chunks))
                      (make-octets-source octets))
               :kind kind)
    (collect-tokens in)))

(defun tokenize-string (env string &rest keys)
  (apply #'tokenize env (string-to-octets string) keys))

(defun split-octets (octets sizes)
  (let ((sizes (or sizes '(1))))
    (loop with position = 0
          for size in (let ((cycle (copy-list sizes))) (setf (cdr (last cycle)) cycle))
          while (< position (length octets))
          collect (subseq octets position (min (length octets) (+ position size)))
          do (incf position size))))

(defun describe-token (env token)
  (if (cs-token-p token)
      (let ((name (cs-name env (token-cs token))))
        (cond ((null name) (list :cs))
              ((active-cs-name-char name) (list :active (active-cs-name-char name)))
              (t (cons :cs (octets-to-codes name)))))
      (list :char (token-cmd token) (token-chr token))))

(defun describe-tokens (env tokens)
  (mapcar (lambda (token) (describe-token env token)) tokens))

(defun word (string)
  (cons :cs (map 'list #'char-code string)))

(defun chars (cat string)
  (map 'list (lambda (c) (list :char cat (char-code c))) string))

(defparameter *space* (list :char 10 32))

(defun lines-to-octets (lines)
  (let ((out (make-octet-buffer)))
    (dolist (line lines)
      (dolist (code line) (push-utf8 code out))
      (vector-push-extend 10 out))
    (to-octets out)))

(defun table-generator ()
  (generator (list (tuple (integer 0 (1- *pool-size*)) (integer 0 15)) :max-length 12)))

(defun lines-generator ()
  (generator (list (list (integer 0 (1- *pool-size*)) :max-length 12) :max-length 6)))

(defun end-line-spec (spec)
  "SPEC is (choice pool-index): 0 keeps ^^M, 1 disables the end-of-line character, 2 picks an ASCII pool character."
  (destructuring-bind (choice index) spec
    (case choice
      (0 13)
      (1 -1)
      (t (if (< (pool index) 128) (pool index) 13)))))
