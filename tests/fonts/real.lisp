(in-package :lisptex.fonts.tests)

(defun tex-file (name)
  (when (program-path "kpsewhich")
    (let ((path (string-trim '(#\Newline #\Space)
                             (uiop:run-program (list "kpsewhich" name)
                                               :output :string :ignore-error-status t))))
      (when (plusp (length path)) path))))

(defun read-property-list (text)
  (let ((stack (list '()))
        (word (make-string-output-stream)))
    (flet ((flush ()
             (let ((w (get-output-stream-string word)))
               (when (plusp (length w)) (push w (first stack))))))
      (loop for ch across text
            do (case ch
                 (#\( (flush) (push '() stack))
                 (#\) (flush) (let ((done (nreverse (pop stack)))) (push done (first stack))))
                 ((#\Space #\Newline #\Tab) (flush))
                 (t (write-char ch word))))
      (nreverse (first stack)))))

(defun property-number (tokens)
  "Decode a PL number given as (kind value ...)."
  (destructuring-bind (kind value &rest rest) tokens
    (declare (ignore rest))
    (cond ((string= kind "O") (parse-integer value :radix 8))
          ((string= kind "D") (parse-integer value))
          ((string= kind "H") (parse-integer value :radix 16))
          ((string= kind "C") (char-code (char value 0)))
          ((string= kind "R")
           (let* ((negative (char= (char value 0) #\-))
                  (digits (string-left-trim "-" value))
                  (dot (position #\. digits))
                  (fraction (if dot (subseq digits (1+ dot)) ""))
                  (magnitude (+ (parse-integer digits :end dot)
                                (if (plusp (length fraction))
                                    (/ (parse-integer fraction) (expt 10 (length fraction)))
                                    0))))
             (* (if negative -1 1) (round (* magnitude (ash 1 20))))))
          (t (error "unknown PL number kind ~a" kind)))))

(defun scaled-at-design (fix size)
  (exact-scaled (ldb (byte 32 0) fix) size))

(defun property (name list)
  (find name (remove-if-not #'consp list) :key #'first :test #'equal))

(defun pl-character-metrics (entry size)
  (flet ((dimension (name)
           (let ((p (property name entry)))
             (if p (scaled-at-design (property-number (rest p)) size) 0))))
    (list (property-number (rest entry))
          (dimension "CHARWD") (dimension "CHARHT") (dimension "CHARDP") (dimension "CHARIC"))))

(defun pl-programs (table size)
  "Map each LABEL of a LIGTABLE to its kern and ligature steps, in order."
  (let ((open '())
        (programs (make-hash-table :test #'equal)))
    (dolist (step table)
      (when (consp step)
        (let ((head (first step)))
          (cond ((string= head "LABEL")
                 (push (if (equal (second step) "BOUNDARYCHAR")
                           +left-boundary+
                           (property-number (rest step)))
                       open))
                ((string= head "STOP") (setf open '()))
                (t
                 (let ((item (if (string= head "KRN")
                                 (list :kern (property-number (subseq step 1 3))
                                       (scaled-at-design (property-number (subseq step 3 5)) size))
                                 (list :lig (property-number (subseq step 1 3))
                                       head (property-number (subseq step 3 5))))))
                   (dolist (label open)
                     (setf (gethash label programs)
                           (append (gethash label programs) (list item))))))))))
    programs))

(defparameter *ligature-names*
  #("LIG" "LIG/" "/LIG" "/LIG/" nil "LIG/>" "/LIG>" "/LIG/>" nil nil nil "/LIG/>>"))

(defun our-steps (metric bchar)
  (flet ((actual (next) (if (= next +right-boundary+) nil next)))
    (values
     (loop for k in (metric-kerns metric)
           when (actual (kern-pair-next k))
             collect (list :kern (kern-pair-next k) (kern-pair-amount k)))
     (loop for l in (metric-ligatures metric)
           when (actual (lig-next l))
             collect (list :lig (lig-next l) (svref *ligature-names* (lig-op l))
                           (lig-replacement l)))
     bchar)))

(defun check-against-tftopl (name)
  (let* ((path (tex-file (format nil "~a.tfm" name)))
         (pl (read-property-list
              (uiop:run-program (list (namestring (program-path "tftopl"))
                                      "-charcode-format=octal" path)
                                :output :string)))
         (font (load-tfm (read-octets path)))
         (size (font-design-size font))
         (characters (remove "CHARACTER" (remove-if-not #'consp pl)
                             :key #'first :test-not #'string=))
         (programs (pl-programs (rest (property "LIGTABLE" pl)) size))
         (parameters (remove "COMMENT" (rest (property "FONTDIMEN" pl))
                             :key (lambda (x) (and (consp x) (first x))) :test #'equal)))
    (p:is = (length characters) (hash-table-count (font-chars font)) "~a character count" name)
    (p:is equal '()
          (loop for entry in characters
                for expected = (pl-character-metrics entry size)
                for m = (find-char font (first expected))
                unless (and m (equal (rest expected)
                                     (list (metric-width m) (metric-height m)
                                           (metric-depth m) (metric-italic m))))
                  collect (first expected))
          "~a metrics" name)
    (p:is equal '()
          (loop for code being the hash-keys of programs using (hash-value steps)
                for metric = (find-char font code)
                for (kerns ligs) = (multiple-value-list
                                    (our-steps metric (font-right-boundary-code font)))
                unless (and (equal kerns (remove :lig steps :key #'first))
                            (equal ligs (remove :kern steps :key #'first)))
                  collect code)
          "~a lig/kern" name)
    (p:is equal '()
          (loop for entry in parameters
                for i from 1
                for fix = (property-number (last entry 2))
                unless (= (font-param font i)
                          (if (= i 1) (floor fix 16) (scaled-at-design fix size)))
                  collect i)
          "~a parameters" name)))

(defparameter *real-fonts*
  '("cmr10" "cmbx10" "cmti10" "cmtt10" "cmmi10" "cmsy10" "cmex10" "cmr5" "lasy10"
    "msam10" "msbm10" "ptmr7t" "phvb8r" "ecrm1000" "tcrm1000"))

(p:define-test real-fonts-agree-with-tftopl
  (if (and (program-path "tftopl") (program-path "kpsewhich"))
      (let ((found (remove-if-not (lambda (name) (tex-file (format nil "~a.tfm" name)))
                                  *real-fonts*)))
        (format *error-output* "~&tftopl comparison over ~a~%" found)
        (p:true (>= (length found) 7))
        (mapc #'check-against-tftopl found))
      (p:skip "tftopl or kpsewhich not on PATH" (p:true nil))))

(defparameter *vf-dump-lua* "
local out = io.open('out.txt', 'w')
for line in io.lines('cases') do
  local name, size = line:match('(%S+) (%S+)')
  local t = font.read_vf(name, tonumber(size))
  if not t then out:write(name, ' fail\\n') else
    local codes = {}
    for k in pairs(t.characters) do codes[#codes+1] = k end
    table.sort(codes)
    for _, code in ipairs(codes) do
      out:write(name, ' ', code)
      for _, cmd in ipairs(t.characters[code].commands) do
        if cmd[1] ~= 'font' then
          out:write(' ', cmd[1])
          for i = 2, #cmd do out:write(' ', tostring(cmd[i])) end
        end
      end
      out:write('\\n')
    end
  end
end
out:close()
")

(defun dump-vf (name vf font codes)
  (let ((scaler (make-scaler (font-size font))))
    (flet ((scaled (word) (scale-fix (ldb (byte 32 0) word) scaler)))
      (loop for code in codes
            collect (format nil "~a ~d~{ ~a~}" name code
                            (loop for command in (gethash code (vf-packets vf))
                                  unless (eq (first command) :font)
                                    collect (ecase (first command)
                                              (:char (format nil "char ~d" (second command)))
                                              (:push "push")
                                              (:pop "pop")
                                              (:rule (format nil "rule ~d ~d"
                                                             (scaled (second command))
                                                             (scaled (third command))))
                                              (:right (format nil "right ~d"
                                                              (scaled (second command))))
                                              (:down (format nil "down ~d"
                                                             (scaled (second command))))
                                              (:special
                                               (format nil "special ~a"
                                                       (map 'string #'code-char
                                                            (second command)))))))))))

(defun compare-vfs-with-luatex (cases)
  "CASES are (name vf-octets size font)."
  (with-scratch (directory)
    (loop for (name octets) in cases
          do (write-octets octets (merge-pathnames (format nil "~a.vf" name) directory)))
    (write-text (format nil "~:{~a ~d~%~}" (mapcar (lambda (c) (list (first c) (third c))) cases))
                (merge-pathnames "cases" directory))
    (run-luatex directory *vf-dump-lua*)
    (let* ((theirs (read-lines (merge-pathnames "out.txt" directory)))
           (ours (loop for (name octets nil font) in cases
                       for vf = (handler-bind ((vf-warning #'muffle-warning))
                                  (parse-vf octets font (fake-loader (plain-font '(65)))))
                       append (dump-vf name vf font
                                       (sort (loop for code being the hash-keys of (vf-packets vf)
                                                   collect code)
                                             #'<))))
           (at (mismatch theirs ours :test #'equal)))
      (when at
        (list :line at :luatex (nth at theirs) :lisptex (nth at ours))))))

(p:define-test luatex-reads-generated-virtual-fonts-identically
  (p:is equal nil
        (compare-vfs-with-luatex
         (loop for spec in (generate-specs (vf-generator) 300)
               for i from 0
               collect (multiple-value-bind (font packets octets) (build-vf spec)
                         (declare (ignore packets))
                         (list (format nil "v~d" i) octets (font-size font) font))))))

(p:define-test real-virtual-fonts-agree-with-luatex
  (let ((found (loop for name in '("ptmr7t" "phvb7t" "pcrr7t" "pplr7t" "ptmri7t" "zptmcm7m")
                     for vf = (tex-file (format nil "~a.vf" name))
                     for tfm = (tex-file (format nil "~a.tfm" name))
                     when (and vf tfm)
                       collect (let ((font (load-tfm (read-octets tfm) :size 655360)))
                                 (list name (read-octets vf) 655360 font)))))
    (if found
        (progn
          (format *error-output* "~&VF comparison over ~a~%" (mapcar #'first found))
          (p:is equal nil (compare-vfs-with-luatex found)))
        (p:skip "no virtual fonts found" (p:true nil)))))
