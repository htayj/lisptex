(in-package #:lisptex.print)

(defun single-letter-name-p (name)
  (case (length name)
    (1 t)
    (2 (>= (aref name 0) #xC0))
    (3 (>= (aref name 0) #xE0))
    (4 (>= (aref name 0) #xF0))))

(defun sprint-cs (p cs)
  "The name of control sequence CS, never followed by a space."
  (let ((host (printer-host p)))
    (if (= cs (null-cs host))
        (progn (tprint-esc p "csname")
               (tprint-esc p "endcsname"))
        (let* ((name (cs-name host cs))
               (active (and name (lisptex.tokens:active-cs-name-char name))))
          (cond ((null name) (print-escape-char p) (print-code p 0))
                (active (print-code p active))
                (t (print-esc p name)))))))

(defun impossible-cs-p (cs)
  "Whether CS is a location outside the hash table, such as that of all undefined names."
  (or (< cs lisptex.eqtb:+null-cs+)
      (<= lisptex.eqtb:+undefined-control-sequence+ cs lisptex.eqtb:+eqtb-size+)))

(defun print-cs (p cs)
  "The name of control sequence CS, followed by a space unless it is active or a single nonletter."
  (if (impossible-cs-p cs)
      (tprint-esc p "IMPOSSIBLE.")
      (let* ((host (printer-host p))
             (null-cs-p (= cs (null-cs host)))
             (name (and (not null-cs-p) (cs-name host cs))))
        (sprint-cs p cs)
        (when (or null-cs-p
                  (and name
                       (not (lisptex.tokens:active-cs-name-char name))
                       (or (not (single-letter-name-p name))
                           (= lisptex.tokens:+cat-letter+
                              (lisptex.tokens:catcode
                               (env-catcodes host) (current-catcode-table host)
                               (first (lisptex.tokens:octets-to-codes name)))))))
          (print-char p 32))))
  (values))

(defun set-trick-count (p)
  "Mark the current pseudoprinting position as the split between the two context lines."
  (setf (printer-first-count p) (printer-tally p)
        (printer-trick-count p) (max (printer-error-line p)
                                     (- (+ (printer-tally p) 1 (printer-error-line p))
                                        (printer-half-error-line p))))
  (values))

(defun show-token-list (p tokens &key (start 0) (end (length tokens)) mark (limit #x3FFFFFFF)
                                   (double-parameters t))
  "LuaTeX's show_token_list. MARK is the index at which SET-TRICK-COUNT is called; \\ETC. is
printed when the text reaches LIMIT."
  (declare (type printer p))
  (let ((match-char 35)
        (parameter 48)
        (host (printer-host p)))
    (setf (printer-tally p) 0)
    (loop for i from start below end
          while (< (printer-tally p) limit)
          do (when (eql i mark)
               (set-trick-count p))
             (let ((token (elt tokens i)))
               (if (lisptex.tokens:cs-token-p token)
                   (let ((cs (lisptex.tokens:token-cs token)))
                     (unless (and (printer-inhibit-par-tokens p)
                                  (= cs (lisptex.tokens:par-cs host)))
                       (print-cs p cs)))
                   (let ((command (lisptex.tokens:token-cmd token))
                         (chr (lisptex.tokens:token-chr token)))
                     (case command
                       ((#.lisptex.tokens:+cat-left-brace+ #.lisptex.tokens:+cat-right-brace+
                         #.lisptex.tokens:+cat-math-shift+ #.lisptex.tokens:+cat-tab-mark+
                         #.lisptex.tokens:+cat-sup-mark+ #.lisptex.tokens:+cat-sub-mark+
                         #.lisptex.tokens:+cat-spacer+ #.lisptex.tokens:+cat-letter+
                         #.lisptex.tokens:+cat-other+)
                        (print-code p chr))
                       (#.lisptex.tokens:+cat-mac-param+
                        (when double-parameters (print-code p chr))
                        (print-code p chr))
                       (#.lisptex.tokens:+out-param-cmd+
                        (print-code p match-char)
                        (cond ((<= chr 9) (print-char p (+ chr 48)))
                              (t (print-char p 33)
                                 (return-from show-token-list (values)))))
                       (#.lisptex.tokens:+match-cmd+
                        (setf match-char chr)
                        (print-code p chr)
                        (incf parameter)
                        (print-char p parameter)
                        (when (> parameter 57)
                          (return-from show-token-list (values))))
                       (#.lisptex.tokens:+end-match-cmd+
                        (when (zerop chr) (tprint p "->")))
                       (t
                        (let ((text (internal-token-text host command chr)))
                          (when text (tprint p text))))))))
          finally (when (< i end)
                    (tprint-esc p "ETC.")))
    (values)))

(defun token-show (p tokens)
  "Print TOKENS, a token list or NIL."
  (when tokens
    (show-token-list p tokens :limit 10000000)))
