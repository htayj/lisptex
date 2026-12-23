(in-package #:lisptex.commands.tests)

(define-test oracle)

(defun lua-list (names)
  (format nil "{~{'~a'~^,~%~}}" names))

(defun lua-report (expression)
  (format nil "\\directlua{~a}" expression))

(defun luatex-list (expression)
  (mapcar #'first
          (luatex-records
           (lua-report (format nil "for _,n in ipairs(~a) do texio.write_nl('log','@ '..n) end"
                               expression)))))

(define-test "command names match token.commands"
  :parent oracle
  (luatex-only
   (lambda ()
     (let ((theirs (luatex-records
                    (lua-report "for i,n in pairs(token.commands()) do texio.write_nl('log','@ '..i..'\\string\\t'..n) end"))))
       (is = (length *command-names*) (length theirs))
       (loop for (code name) in theirs
             do (is equal name (command-name (parse-integer code))))))))

(define-test "primitive lists match tex.primitives and tex.extraprimitives"
  :parent oracle
  (luatex-only
   (lambda ()
     (is equal (luatex-list "tex.primitives()") (primitive-names))
     (is equal (luatex-list "tex.extraprimitives()") (extra-primitives))
     (dolist (set '(:tex :core :etex :luatex))
       (is equal
           (luatex-list (format nil "tex.extraprimitives('~(~a~)')" set))
           (extra-primitives set))))))

(defun luatex-entries (names setup)
  "For each name: defined, token id, command and mode."
  (loop for record in (luatex-records
                       (format nil "~a~%~a" setup
                               (lua-report
                                (format nil "for _,n in ipairs~a do local d=token.is_defined(n) ~
                                             local t=token.create(n) ~
                                             texio.write_nl('log','@ '..tostring(d)..'\\string\\t'..(t.tok-0x1FFFFFFF)..'\\string\\t'..t.command..'\\string\\t'..t.mode) end"
                                        (lua-list names)))))
        collect (destructuring-bind (defined id command mode) record
                  (list (string= defined "true") (parse-integer id)
                        (parse-integer command) (parse-integer mode)))))

(defun our-entry (eqtb name)
  (let ((location (lookup-cs eqtb name nil)))
    (if (= (eq-type eqtb location) +undefined-cs-cmd+)
        nil
        (list location (eq-type eqtb location) (equiv eqtb location)))))

(defun check-entries (eqtb names theirs)
  (is = (length names) (length theirs))
  (loop for name in names
        for (defined id command mode) in theirs
        for ours = (our-entry eqtb name)
        do (if defined
               (is equal (list id command mode) ours "\\~a" name)
               (is eq nil ours "\\~a should be undefined" name))))

(define-test "before enabling, the same primitives exist under the same ids"
  :parent oracle
  (luatex-only
   (lambda ()
     (let ((eqtb (fresh-eqtb))
           (names (primitive-names)))
       (check-entries eqtb names (luatex-entries names ""))))))

(define-test "after enabling, ids and meanings match token.create"
  :parent oracle
  (luatex-only
   (lambda ()
     (dolist (prefix '("" "zz"))
       (let ((eqtb (fresh-eqtb))
             (extra (extra-primitives :etex :luatex)))
         (enable-primitives eqtb extra prefix)
         (let ((names (mapcar (lambda (name)
                                (if (eql 0 (search prefix name))
                                    name
                                    (concatenate 'string prefix name)))
                              (primitive-names))))
           (check-entries eqtb names
                          (luatex-entries
                           names
                           (lua-report (format nil "tex.enableprimitives('~a',tex.extraprimitives('etex','luatex'))"
                                               prefix))))))))))

(defun tex-csname (name)
  (format nil "\\csname ~a\\endcsname" (if (string= name " ") "\\space" name)))

(defun meaning-command (name)
  (format nil "\\immediate\\write-1{@ \\expandafter\\meaning~a}" (tex-csname name)))

(define-test "every primitive prints as luatex's meaning of it"
  :parent oracle
  (luatex-only
   (lambda ()
     (let ((eqtb (fresh-eqtb)))
       (enable-primitives eqtb (extra-primitives))
       (let* ((names (remove-if-not (lambda (name) (our-entry eqtb name)) (primitive-names)))
              (theirs (luatex-records
                       (format nil "~a~%~{~a~%~}" *enable* (mapcar #'meaning-command names)))))
         (is = 726 (length names))
         (is = (length names) (length theirs))
         (loop for name in names
               for (meaning) in theirs
               for primitive = (find-primitive eqtb name)
               do (is equal meaning
                      (with-output-to-string (stream)
                        (print-meaning eqtb (primitive-command primitive)
                                       (primitive-chr primitive) stream))
                      "\\~a" name)))))))
