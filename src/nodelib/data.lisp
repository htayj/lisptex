(in-package :lisptex.nodelib)

;;; Token lists, strings and Lua references that nodes hold.

(defun token-argument (library state)
  "token_from_lua: the token at the stack top, or NIL."
  (cond ((lua:lua-table-p state -1)
         (let ((size (lua:lua-raw-len state -1)))
           (when (<= 2 size 3)
             (flet ((part (i)
                      (lua:lua-raw-get-i state -1 i)
                      (prog1 (to-halfword state -1) (lua:lua-pop state 1))))
               (let ((cmd (part 1)) (chr (part 2)) (cs (if (= size 3) (part 3) 0)))
                 (if (zerop cs)
                     (tokens:make-token cmd chr)
                     (tokens:cs-token cs)))))))
        ((lua:lua-userdata-p state -1) (call-hook library :userdata-token state -1))
        (t (fatal-error library "token lib" "lua <token> expected, not an object with type ~a"
                        (type-name state -1)))))

(defun tokens-argument (library state index)
  "tokenlist_from_lua"
  (cond ((lua:lua-table-p state index)
         (tokens:make-token-list
          (loop for i from 1 to (lua:lua-raw-len state index)
                for token = (progn (lua:lua-raw-get-i state index i)
                                   (token-argument library state))
                do (lua:lua-pop state 1)
                when token collect token)))
        ((string-p state index)
         (tokens:octets-to-other-tokens (lua:lua-to-bytes state index)))))

(defun token-data (value)
  "VALUE if it is a token list: a field may still hold what it had as another kind of data."
  (and (typep value 'tokens:token-list) value))

(defun push-token-table (library state value)
  "tokenlist_to_lua, which shows the reference count of the list as its first token."
  (let ((tokens (token-data value)) (i 0) (environment (library-environment library)))
    (lua:lua-create-table state (1+ (length tokens)) 0)
    (flet ((add (cmd chr cs)
             (lua:lua-create-table state 3 0)
             (loop for part in (list cmd chr cs)
                   for j from 1
                   do (push-integer state part)
                      (lua:lua-raw-set-i state -2 j))
             (lua:lua-raw-set-i state -2 (incf i))))
      (when tokens
        (add 0 (gethash tokens (library-token-references library) 0) 0)
        (loop for token across tokens
              do (if (tokens:cs-token-p token)
                     (let ((cs (tokens:token-cs token)))
                       (multiple-value-bind (cmd chr) (tokens:cs-meaning environment cs)
                         (add cmd chr cs)))
                     (add (tokens:token-cmd token) (tokens:token-chr token) 0)))))))

(defun push-token-string (library state value)
  "tokenlist_to_luastring, which leaves out \\par."
  (let ((tokens (token-data value)) (environment (library-environment library)))
    (lua:lua-push-bytes
     state
     (if tokens
         (tokens:tokens-to-octets
          environment
          (remove (tokens:cs-token (tokens:par-cs environment)) tokens))
         #()))))

(defun push-expanded-tokens (library state value)
  (let ((tokens (token-data value)))
    (push-token-string library state
                       (if (find-if #'tokens:cs-token-p tokens)
                           (call-hook library :expand-tokens tokens)
                           tokens))))

;;; TeX strings are octets, while the node structures hold Lisp strings. Valid UTF-8 is decoded; an
;;; octet above 127 of any other string becomes a character from U+DC80 on, so nothing is lost.

(defun decode-string (octets)
  (handler-case (lua:lua-text octets)
    (lua:lua-argument-error ()
      (map 'string (lambda (octet) (code-char (if (< octet 128) octet (+ #xDC00 octet)))) octets))))

(defun encode-string (string)
  (if (find-if (lambda (char) (<= #xDC80 (char-code char) #xDCFF)) string)
      (map 'lua:octets (lambda (char) (logand #xFF (char-code char))) string)
      (lua:lua-octets string)))

(defun string-argument (state index)
  (let ((octets (octets-argument state index)))
    (if octets (decode-string octets) "")))

(defun push-tex-string (state value)
  "nodelib_pushstring. A number below 2^21 is the string of that character."
  (let ((octets (etypecase value
                  (string (encode-string value))
                  (integer (if (< -1 value #x110000)
                               (lua:lua-octets (string (code-char value)))
                               #())))))
    (lua:lua-push-bytes state (subseq octets 0 (or (position 0 octets) (length octets))))))

(defun data-integer (library value)
  "VALUE where LuaTeX would show the word it is stored in."
  (typecase value
    (integer value)
    (node (node-number library value))
    (t 0)))

(defun data-node (library value)
  (typecase value
    (node value)
    ((integer 1) (numbered-node library value))))

(defun make-reference (state index)
  (lua:lua-push-value state index)
  (lua:lua-raw-ref state))

(defun copy-datum (library kind value)
  "*COPY-DATUM* for the engine that LIBRARY belongs to."
  (ecase kind
    (:tokens (when (token-data value)
               (incf (gethash value (library-token-references library) 0)))
     value)
    (:lua (let ((state (library-state library)))
            (cond ((integerp value)
                   (lua:lua-check-stack state 1)
                   (lua:lua-push-raw-ref state value)
                   (lua:lua-raw-ref state))
                  (t value))))))

(defun release-datum (library kind value)
  (ecase kind
    (:tokens (let ((table (library-token-references library)))
               (when (plusp (gethash value table 0)) (decf (gethash value table)))))
    (:lua (when (integerp value) (lua:lua-raw-unref (library-state library) value)))))

;;; Words of LuaTeX's nodes the node structures leave out: the SyncTeX fields, and two of the glue
;;; fields of an insertion.

(defstruct (extra (:copier copy-extra))
  (tag 0 :type halfword)
  (line 0 :type halfword)
  (shrink 0 :type halfword)
  (stretch-order 0 :type halfword))

(defmacro define-extra (name accessor)
  `(progn
     (defun ,name (library node)
       (let ((extra (gethash node (library-extras library))))
         (if extra (,accessor extra) 0)))
     (defun (setf ,name) (value library node)
       (let ((table (library-extras library)))
         (setf (,accessor (or (gethash node table) (setf (gethash node table) (make-extra))))
               value)))))

(define-extra synctex-tag extra-tag)
(define-extra synctex-line extra-line)
(define-extra ins-shrink extra-shrink)
(define-extra ins-stretch-order extra-stretch-order)

(defun copy-extras (library copy original)
  (let* ((table (library-extras library)) (extra (gethash original table)))
    (when extra (setf (gethash copy table) (copy-extra extra)))))
