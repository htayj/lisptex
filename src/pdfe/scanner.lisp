(in-package :lisptex.pdfe)

;;; pdfscanner. Operands stay on the stack of the scanner up to the next operator. The functions
;;; that push arrays and dictionaries work on the stacks just as in C, since what they make of
;;; nested and unbalanced ones depends on it.

(defparameter *scanner* "pdfscanner")

(defun operand (scanner index) (svref (scanner-operands scanner) index))

(defun clear-operands (scanner from)
  (fill (scanner-operands scanner) nil :start from :end (max from (scanner-next scanner)))
  (setf (scanner-next scanner) from))

(defun push-operand (scanner token)
  (when (>= (scanner-next scanner) +most-operands+) (raise "out of operand stack space"))
  (setf (svref (scanner-operands scanner) (scanner-next scanner)) token)
  (incf (scanner-next scanner)))

(defun take-operand (scanner)
  (prog1 (operand scanner (scanner-next scanner)) (incf (scanner-next scanner))))

(defun push-token-string (state token)
  (lua:lua-push-bytes state (or (token-string token) *nothing*)))

(defun push-items (scanner state start stop push)
  "Call PUSH with each token up to the end of the array or dictionary."
  (let ((balance 1))
    (lua:lua-new-table state)
    (loop for token = (take-operand scanner)
          while token
          do (when (eq (token-type token) stop) (decf balance))
             (when (eq (token-type token) start) (incf balance))
             (when (zerop balance) (return))
             (funcall push token))))

(defun push-array-token (scanner state)
  (let ((index 0))
    (push-items scanner state :start-array :stop-array
                (lambda (token)
                  (declare (ignore token))
                  (push-token scanner state)
                  (lua:lua-raw-set-i state -2 (incf index))))))

(defun push-dictionary-token (scanner state)
  (let ((key-p t))
    (push-items scanner state :start-dict :stop-dict
                (lambda (token)
                  (cond (key-p (push-token-string state token))
                        (t (push-token scanner state)
                           (lua:lua-raw-set state -3)))
                  (setf key-p (not key-p))))))

(defun type-text (type)
  (case type
    ((:start-array :stop-array) "array")
    ((:start-dict :stop-dict) "dict")
    (t (string-downcase type))))

(defun push-token (scanner state)
  "A table of the type and value of the last operand taken"
  (let ((token (operand scanner (1- (scanner-next scanner)))))
    (lua:lua-check-stack state 8)
    (lua:lua-create-table state 2 0)
    (lua:lua-push-string state (type-text (token-type token)))
    (lua:lua-raw-set-i state -2 1)
    (case (token-type token)
      ((:string :name) (push-token-string state token))
      ((:real :integer) (lua:lua-push-number state (token-value token)))
      (:boolean (lua:lua-push-boolean state (/= 0 (token-value token))))
      (:start-array (push-array-token scanner state))
      (:start-dict (push-dictionary-token scanner state))
      (t (lua:lua-push-nil state)))
    (lua:lua-raw-set-i state -2 2)))

(defun back-up (scanner)
  "Go back to the start of the array or dictionary that ends the operands. False if it has none."
  (let* ((stop (token-type (operand scanner (1- (scanner-next scanner)))))
         (start (if (eq stop :stop-dict) :start-dict :start-array))
         (balance 0))
    (loop for i from (1- (scanner-next scanner)) downto 0
          do (let ((type (token-type (operand scanner i))))
               (cond ((eq type stop) (incf balance))
                     ((eq type start) (decf balance))))
             (when (zerop balance)
               (setf (scanner-next scanner) (1+ i))
               (return t)))))

(defun check-scanner (state)
  (or (values (lua:lua-test-userdata state 1 *scanner*))
      (argument-error state 1 (format nil "~a expected, got ~a"
                                      (if (lua:lua-userdata-p state 1) *scanner* "userdata")
                                      (type-error-name state 1)))))

(defun pop-operand (state types)
  "Push the last operand if its type is in TYPES, or if TYPES is T a table of it, else nil."
  (let* ((scanner (check-scanner state)) (next (scanner-next scanner))
         (end next) (token (and (plusp next) (operand scanner (1- next))))
         (type (and token (token-type token)))
         (compound-p (member type '(:stop-array :stop-dict))))
    (cond ((or (null token)
               (not (or (eq types t) (member type types)))
               (and compound-p (not (back-up scanner))))
           (lua:lua-push-nil state))
          (t
           (let ((start (1- (scanner-next scanner))))
             (cond ((or compound-p (eq types t))
                    (push-token scanner state)
                    (unless (eq types t) (lua:lua-raw-get-i state -1 2)))
                   ((eq type :boolean) (lua:lua-push-boolean state (/= 0 (token-value token))))
                   ((member type '(:real :integer))
                    (lua:lua-push-number state (token-value token)))
                   (t (push-token-string state token)))
             (setf (scanner-next scanner) (max end (scanner-next scanner)))
             (clear-operands scanner start))))
    1))

(defparameter *scanner-methods*
  (append
   (list (cons "done" (lambda (state)
                        (let ((scanner (check-scanner state)))
                          (loop until (minusp (get-char scanner)))
                          0))))
   (loop for (types . names) in '((t "pop") ((:real :integer) "popnumber" "popNumber")
                                  ((:name) "popname" "popName") ((:string) "popstring" "popString")
                                  ((:stop-array) "poparray" "popArray")
                                  ((:stop-dict) "popdictionary" "popDict")
                                  ((:boolean) "popboolean" "popBool"))
         append (loop for name in names
                      collect (let ((types types))
                                (cons name (lambda (state) (pop-operand state types))))))))

(defun scanner-method-names () (sort (mapcar #'car *scanner-methods*) #'string<))

(defun check-type-argument (state index test expected)
  (unless (funcall test state index)
    (argument-error state index
                    (format nil "~a expected, got ~a" expected (type-error-name state index)))))

(defun check-stream-argument (state index)
  (let ((stream (object-of-kind state index :stream)))
    (unless stream
      (argument-error state index (format nil "~a expected, got ~a" (metatable-name :stream)
                                          (type-error-name state index))))
    (stream-reader-source stream)))

(defun stream-arguments (state)
  "The streams in the first argument, a stream or a table of streams."
  (cond ((lua:lua-table-p state 1)
         (or (loop for i from 1
                   while (progn (lua:lua-raw-get-i state 1 i)
                                (lua:lua-userdata-p state -1))
                   collect (check-stream-argument state -1)
                   do (lua:lua-pop state 1)
                   finally (lua:lua-pop state 1))
             (raise "no streams to scan")))
        (t (check-type-argument state 1 #'lua:lua-userdata-p "userdata")
           (list (check-stream-argument state 1)))))

(defun run-operator (state token)
  "Call the function for the operator TOKEN with the scanner and the third argument."
  (push-token-string state token)
  (lua:lua-raw-get state 2)
  (cond ((lua:lua-function-p state -1)
         (lua:lua-push-value state 4)
         (lua:lua-push-value state 3)
         (lua:lua-pcall state 2 0))
        (t (lua:lua-pop state 1))))

(defun scan (library state)
  (unless (= (lua:lua-get-top state) 3) (return-from scan 0))
  (check-type-argument state 2 #'lua:lua-table-p "table")
  (check-type-argument state 3 #'lua:lua-table-p "table")
  (let ((scanner (if (exact-string-p state 1)
                     (make-scanner (coerce (lua:lua-to-bytes state 1) 'lua:octets))
                     (make-scanner *nothing* nil (stream-arguments state)))))
    (lua:lua-push-userdata state scanner *scanner*)
    (with-pplib-log (library)
      (unwind-protect
           (progn
             (when (scanner-sources scanner) (next-source scanner))
             (loop for token = (parse-token scanner)
                   while token
                   do (cond ((eq (token-type token) :operator)
                             (run-operator state token)
                             (clear-operands scanner 0))
                            (t (push-operand scanner token)))))
        (when (scanner-source scanner) (stop-reading (scanner-source scanner)))
        (clear-operands scanner 0)))
    0))
