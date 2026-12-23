(in-package :lisptex.nodelib)

;;; Properties are kept in a Lua table indexed by node numbers.

(defun push-properties (library state)
  (lua:lua-push-raw-ref state (library-properties-ref library)))

(defun property-number (state index)
  "The number in the userdata at INDEX, for functions that accept no other value."
  (or (userdata-number state index)
      (raise "node library: node expected, got ~a" (type-name state index))))

(defun push-property (library state number)
  (cond ((zerop number) (push-nil state))
        (t (push-properties library state)
           (lua:lua-raw-get-i state -1 number)))
  1)

(defun set-property (library state number)
  "Set the property of node NUMBER to the value on the stack top."
  (unless (zerop number)
    (push-properties library state)
    (lua:lua-insert state -2)
    (lua:lua-raw-set-i state -2 number))
  0)

(defnode "getproperty" (push-property library state (property-number state 1)))
(defdirect "getproperty" (push-property library state (to-halfword state 1)))

(defnode "setproperty"
  (let ((number (property-number state 1)))
    (lua:lua-set-top state 2)
    (set-property library state number)))

(defdirect "setproperty"
  (let ((number (to-halfword state 1)))
    (lua:lua-set-top state 2)
    (set-property library state number)))

(defnode "get_properties_table"
  (lua:lua-push-raw-ref state (library-indirect-properties-ref library))
  1)

(defdirect "get_properties_table"
  (push-properties library state)
  1)

(defboth "flush_properties_table" (api)
  (push-properties library state)
  (let ((table (top state)))
    (push-nil state)
    (loop while (lua:lua-next state table)
          do (lua:lua-pop state 1)
             (lua:lua-push-value state -1)
             (push-nil state)
             (lua:lua-raw-set state table))
    1))

(defboth "set_properties_mode" (api)
  (when (lua:lua-boolean-p state 1)
    (setf (library-properties-enabled-p library) (lua:lua-to-boolean state 1)))
  (when (lua:lua-boolean-p state 2)
    (setf (library-properties-use-metatable-p library) (lua:lua-to-boolean state 2)))
  0)

(defun indirect-index (library state)
  (push-property library state (property-number state 2)))

(defun indirect-newindex (library state)
  (set-property library state (property-number state 2)))

(defun copy-property (library copy original)
  (let ((number (known-number library original)) (state (library-state library)))
    (when number
      (lua:lua-check-stack state 5)
      (push-properties library state)
      (lua:lua-raw-get-i state -1 number)
      (cond ((lua:lua-table-p state -1)
             (when (library-properties-use-metatable-p library)
               (lua:lua-new-table state)
               (lua:lua-new-table state)
               (lua:lua-push-string state "__index")
               (lua:lua-push-value state -4)
               (lua:lua-raw-set state -3)
               (lua:lua-set-metatable state -2)
               (lua:lua-replace state -2))
             (lua:lua-raw-set-i state -2 (node-number library copy)))
            (t (lua:lua-pop state 1)))
      (lua:lua-pop state 1))))

(defun forget-property (library node)
  (let ((number (known-number library node)) (state (library-state library)))
    (when number
      (lua:lua-check-stack state 2)
      (push-properties library state)
      (push-nil state)
      (lua:lua-raw-set-i state -2 number)
      (lua:lua-pop state 1))))

(defun note-copy (library copy original)
  "*NODE-COPIED* for the engine that LIBRARY belongs to."
  (when (plusp (hash-table-count (library-extras library)))
    (copy-extras library copy original))
  (when (library-properties-enabled-p library)
    (copy-property library copy original)))

(defun note-flush (library node)
  "*NODE-FLUSHED* for the engine that LIBRARY belongs to."
  (when (library-properties-enabled-p library)
    (forget-property library node)))
