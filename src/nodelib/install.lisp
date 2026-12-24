(in-package :lisptex.nodelib)

(defun library-callback (library function)
  "FUNCTION as a Lua function. Errors and warnings of the node memory go to the hooks."
  (declare (type function function))
  (lambda (state)
    (handler-bind ((node-warning
                     (lambda (condition)
                       (call-hook library :warning "nodes" (princ-to-string condition))
                       (muffle-warning condition)))
                   (node-error
                     (lambda (condition)
                       (fatal-error library "nodes" "~a" condition))))
      (funcall function library state))))

(defun set-functions (library state functions)
  "Store FUNCTIONS, a hash table from names, in the table on the stack top."
  (loop for name being the hash-keys of functions using (hash-value function)
        do (push-library-function state (library-wrapper-ref library)
                                  (library-callback library function))
           (lua:lua-set-field state -2 name)))

(defun make-metatable (library state name &rest entries)
  "Push a new metatable registered as NAME."
  (lua:lua-new-table state)
  (lua:lua-push-string state name)
  (lua:lua-set-field state -2 "__name")
  (loop for (key function) on entries by #'cddr
        do (push-library-function state (library-wrapper-ref library)
                                  (library-callback library function))
           (lua:lua-set-field state -2 key))
  (lua:lua-push-value state -1)
  (lua:lua-set-field state lua:+lua-registryindex+ name))

(defun metamethod-equal (library state)
  (declare (ignore library))
  (push-boolean state (eql (userdata-number state 1) (userdata-number state 2)))
  1)

(defun reference-top (state)
  "A registry reference to the value on the stack top, which stays there."
  (lua:lua-push-value state -1)
  (lua:lua-raw-ref state))

(defun install-tables (library state)
  (setf (library-wrapper-ref library) (make-function-wrapper state))
  (make-metatable library state "luatex.node"
                  "__index" #'metamethod-index "__newindex" #'metamethod-newindex
                  "__tostring" (gethash "tostring" *node-functions*) "__eq" #'metamethod-equal)
  (setf (library-metatable-ref library) (lua:lua-raw-ref state))
  (lua:lua-new-table state)
  (setf (library-properties-ref library) (reference-top state))
  (lua:lua-set-field state lua:+lua-registryindex+ "node.properties")
  (lua:lua-new-table state)
  (make-metatable library state "node.properties.indirect.meta"
                  "__index" #'indirect-index "__newindex" #'indirect-newindex)
  (lua:lua-set-metatable state -2)
  (setf (library-indirect-properties-ref library) (reference-top state))
  (lua:lua-set-field state lua:+lua-registryindex+ "node.properties.indirect")
  (lua:lua-new-table state)
  (set-functions library state *node-functions*)
  (lua:lua-new-table state)
  (set-functions library state *direct-functions*)
  (lua:lua-set-field state -2 "direct")
  (lua:lua-get-field state lua:+lua-registryindex+ "_LOADED")
  (when (lua:lua-table-p state -1)
    (lua:lua-push-value state -2)
    (lua:lua-set-field state -2 "node"))
  (lua:lua-pop state 1)
  (lua:lua-set-global state "node"))

(defun set-default-hooks (library)
  (install-standalone-list library)
  (setf (library-hook library :fatal-error)
        (lambda (tag message) (raise "~a: ~a" tag message))
        (library-hook library :warning)
        (lambda (tag message) (warn "~a: ~a" tag message))
        (library-hook library :named-box) (constantly -1)))

(defun open-node-library (state &key hooks environment (first-number 100) (ini-version-p t))
  "Install the tables node and node.direct in the Lua STATE. HOOKS is a property list of functions
for HOOK-NAMES; (setf LIBRARY-HOOK) can set them later. The numbers of nodes start at FIRST-NUMBER;
those below are for REGISTER-STATIC-NODE. This sets the hooks for copying and freeing nodes of
LISPTEX.NODES, which serve one library at a time."
  (let ((library (%make-node-library :state state :numbers (make-numbers first-number)
                                     :ini-version-p ini-version-p)))
    (when environment (setf (library-environment library) environment))
    (set-default-hooks library)
    (loop for (name function) on hooks by #'cddr
          do (setf (library-hook library name) function))
    (install-tables library state)
    (setf *copy-datum* (lambda (kind value) (copy-datum library kind value))
          *release-datum* (lambda (kind value) (release-datum library kind value))
          *node-copied* (lambda (copy original) (note-copy library copy original))
          *node-flushed* (lambda (node) (note-flush library node)))
    library))

(defun close-node-library (library)
  "Undo what OPEN-NODE-LIBRARY did outside the Lua state, which is to be closed next."
  (setf (library-state library) nil
        *copy-datum* nil *release-datum* nil *node-copied* nil *node-flushed* nil))

(defun library-function-names (table)
  "The sorted names in the table :NODE or :DIRECT. The former includes \"direct\"."
  (sort (append (loop for name being the hash-keys of (ecase table
                                                        (:node *node-functions*)
                                                        (:direct *direct-functions*))
                      collect name)
                (and (eq table :node) (list "direct")))
        #'string<))
