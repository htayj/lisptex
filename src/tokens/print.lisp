(in-package #:lisptex.tokens)

(defun push-ascii (string out)
  (loop for c across string do (vector-push-extend (char-code c) out)))

(defun push-escape (env out)
  (let ((escape (escape-char env)))
    (when (and (>= escape 0) (< escape +chr-limit+))
      (push-utf8 escape out))))

(defun single-char-name-p (name)
  (and (plusp (length name))
       (= (length name) (utf8-size (first (octets-to-codes name))))))

(defun push-cs (env cs out)
  "LuaTeX's print_cs."
  (if (= cs (null-cs env))
      (progn (push-escape env out) (push-ascii "csname" out)
             (push-escape env out) (push-ascii "endcsname " out))
      (let ((name (cs-name env cs)))
        (cond ((null name)
               (push-escape env out) (push-ascii "NONEXISTENT." out))
              ((active-cs-name-char name)
               (push-utf8 (active-cs-name-char name) out))
              (t
               (push-escape env out)
               (loop for b across name do (vector-push-extend b out))
               (when (or (not (single-char-name-p name))
                         (= +cat-letter+
                            (catcode (env-catcodes env) (current-catcode-table env)
                                     (first (octets-to-codes name)))))
                 (vector-push-extend 32 out)))))))

(defun tokens-to-octets (env tokens &key (start 0) (end (length tokens)) (double-params t))
  "The text \\detokenize and \\showtokens print for TOKENS (LuaTeX's show_token_list without length limits)."
  (let ((out (make-octet-buffer))
        (match-chr (char-code #\#))
        (n (char-code #\0)))
    (loop for i from start below end
          for token = (elt tokens i)
          do (if (cs-token-p token)
                 (push-cs env (token-cs token) out)
                 (let ((cmd (token-cmd token))
                       (chr (token-chr token)))
                   (case cmd
                     ((#.+cat-left-brace+ #.+cat-right-brace+ #.+cat-math-shift+
                       #.+cat-tab-mark+ #.+cat-sup-mark+ #.+cat-sub-mark+
                       #.+cat-spacer+ #.+cat-letter+ #.+cat-other+)
                      (push-utf8 chr out))
                     (#.+cat-mac-param+
                      (when double-params (push-utf8 chr out))
                      (push-utf8 chr out))
                     (#.+out-param-cmd+
                      (push-utf8 match-chr out)
                      (cond ((<= chr 9) (vector-push-extend (+ chr 48) out))
                            (t (vector-push-extend 33 out) (return))))
                     (#.+match-cmd+
                      (setf match-chr chr)
                      (push-utf8 chr out)
                      (incf n)
                      (vector-push-extend n out)
                      (when (> n 57) (return)))
                     (#.+end-match-cmd+
                      (when (zerop chr) (push-ascii "->" out)))
                     (t (push-escape env out) (push-ascii "BAD." out))))))
    (to-octets out)))

(defun tokens-to-string (env tokens &rest keys)
  (octets-to-string (apply #'tokens-to-octets env tokens keys)))

(defun octets-to-other-tokens (octets)
  "LuaTeX's str_toks: every character becomes an other_char token, spaces become space tokens."
  (make-token-list
   (mapcar (lambda (code)
             (if (= code 32) +space-token+ (make-token +cat-other+ code)))
           (octets-to-codes octets))))
