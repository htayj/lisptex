(in-package #:lisptex.lua)

(defvar *defined-libraries* (make-hash-table :test #'equal))

(defstruct (table-spec (:constructor %make-table-spec))
  (name "" :type string)
  (functions nil :type list)
  (constants nil :type list)
  (metamethods nil :type list)
  (subtables nil :type list))

(defstruct (library-spec (:constructor %make-library-spec))
  (name "" :type string)
  (global-p t :type boolean)
  (package-loaded-p t :type boolean)
  (metatables nil :type list)
  (table nil :type (or null table-spec)))

(defun %push-table-from-spec (state spec)
  (declare (type lua-state state)
           (type table-spec spec))
  (let* ((l (%state-ptr state))
         (fns (table-spec-functions spec))
         (consts (table-spec-constants spec))
         (subs (table-spec-subtables spec))
         (mms (table-spec-metamethods spec))
         (nrec (+ (length fns) (length consts) (length subs))))
    (unless (lua-check-stack state 6)
      (error 'lua-memory-error :state state :message "Lua stack overflow building library table"))
    (%lua-createtable l 0 nrec)
    (dolist (entry fns)
      (lua-push-string state (car entry))
      (lua-push-function state (cdr entry))
      (%lua-rawset l -3))
    (dolist (entry consts)
      (lua-push-string state (car entry))
      (lua-push-lisp state (let ((v (cdr entry)))
                             (if (functionp v) (funcall v state) v)))
      (%lua-rawset l -3))
    (dolist (sub subs)
      (lua-push-string state (table-spec-name sub))
      (%push-table-from-spec state sub)
      (%lua-rawset l -3))
    (when mms
      (%lua-createtable l 0 (length mms))
      (dolist (entry mms)
        (lua-push-string state (car entry))
        (lua-push-function state (cdr entry))
        (%lua-rawset l -3))
      (%lua-setmetatable l -2)))
  (values))

(defun %install-library-spec (state spec)
  (declare (type lua-state state)
           (type library-spec spec))
  (let ((l (%state-ptr state))
        (lib-name (library-spec-name spec)))
    (dolist (mt (library-spec-metatables spec))
      (install-lua-metatable state mt))
    (with-lua-stack-guard (state 0)
      (%push-table-from-spec state (library-spec-table spec))
      (when (library-spec-package-loaded-p spec)
        (%lual-getsubtable l +lua-registryindex+ "_LOADED")
        (lua-push-string state lib-name)
        (%lua-pushvalue l -3)
        (%lua-rawset l -3)
        (%lua-pop l 1))
      (if (library-spec-global-p spec)
          (lua-set-global state lib-name)
          (%lua-pop l 1))))
  state)

(defun install-lua-library (state name)
  (declare (type lua-state state))
  (let ((spec (gethash name *defined-libraries*)))
    (unless spec
      (error 'lua-argument-error
             :state state
             :message (format nil "Unknown declarative Lua library ~S" name)))
    (%install-library-spec state spec)))

(defun lua-register-library (state name &key functions constants metamethods subtables
                                             (global t) (package-loaded t) metatables)
  (declare (type lua-state state)
           (type string name))
  (labels ((build-table-spec (tname fns consts mms subs)
             (%make-table-spec
              :name tname
              :functions fns
              :constants consts
              :metamethods mms
              :subtables (mapcar (lambda (s)
                                   (destructuring-bind (sname &key functions constants metamethods subtables) s
                                     (build-table-spec sname functions constants metamethods subtables)))
                                 subs))))
    (%install-library-spec
     state
     (%make-library-spec
      :name name
      :global-p (not (null global))
      :package-loaded-p (not (null package-loaded))
      :metatables metatables
      :table (build-table-spec name functions constants metamethods subtables)))))

(defun %compile-lib-fn-clause (kind rest strings)
  (ecase kind
    ((:function :metamethod)
     (destructuring-bind (lua-key &rest body) rest
       (if (%fn-ref-form-p body)
           `(cons ,lua-key (lua-wrap-lisp-function ,(first body) :strings ,strings))
           (destructuring-bind (lambda-list &body fn-body) body
             `(cons ,lua-key
                    (lua-wrap-lisp-function (lambda ,lambda-list ,@fn-body)
                                            :strings ,strings))))))
    ((:state-function :state-metamethod)
     (destructuring-bind (lua-key lambda-list &body fn-body) rest
       `(cons ,lua-key
              (lua-wrap-lisp-function (lambda ,lambda-list ,@fn-body)
                                      :pass-state t :strings ,strings))))
    ((:raw-function :raw-metamethod)
     (destructuring-bind (lua-key &rest body) rest
       (if (%fn-ref-form-p body)
           `(cons ,lua-key ,(first body))
           (destructuring-bind (lambda-list &body fn-body) body
             `(cons ,lua-key (lambda ,lambda-list ,@fn-body))))))))

(defun %compile-table-clauses (table-name clauses strings)
  (let ((fn-forms nil)
        (const-forms nil)
        (mm-forms nil)
        (sub-forms nil))
    (dolist (clause clauses)
      (ecase (first clause)
        ((:function :state-function :raw-function)
         (push (%compile-lib-fn-clause (first clause) (rest clause) strings) fn-forms))
        ((:metamethod :state-metamethod :raw-metamethod)
         (push (%compile-lib-fn-clause (first clause) (rest clause) strings) mm-forms))
        (:constant
         (destructuring-bind (lua-key value-form) (rest clause)
           (push `(cons ,lua-key (lambda (state)
                                   (declare (ignorable state))
                                   ,value-form))
                 const-forms)))
        (:subtable
         (destructuring-bind (sub-name &rest sub-clauses) (rest clause)
           (push (%compile-table-clauses sub-name sub-clauses strings) sub-forms)))))
    `(%make-table-spec
      :name ,table-name
      :functions (list ,@(nreverse fn-forms))
      :constants (list ,@(nreverse const-forms))
      :metamethods (list ,@(nreverse mm-forms))
      :subtables (list ,@(nreverse sub-forms)))))

(defmacro define-lua-library (name options &body clauses)
  (let ((lib-name (getf options :name (string-downcase (symbol-name name))))
        (global-p (getf options :global t))
        (package-loaded-p (getf options :package-loaded t))
        (strings (getf options :strings :octets))
        (metatables nil)
        (table-clauses nil))
    (dolist (clause clauses)
      (if (eq (first clause) :metatable)
          (dolist (mt (rest clause))
            (push `',mt metatables))
          (push clause table-clauses)))
    (setf table-clauses (nreverse table-clauses)
          metatables (nreverse metatables))
    `(eval-when (:load-toplevel :execute)
       (let ((spec (%make-library-spec
                    :name ,lib-name
                    :global-p ,(not (null global-p))
                    :package-loaded-p ,(not (null package-loaded-p))
                    :metatables (list ,@metatables)
                    :table ,(%compile-table-clauses lib-name table-clauses strings))))
         (setf (gethash ',name *defined-libraries*) spec
               (gethash ,lib-name *defined-libraries*) spec)
         ',name))))
