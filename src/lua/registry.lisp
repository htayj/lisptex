(in-package #:lisptex.lua)

(defstruct (lua-ref-object (:constructor %make-lua-ref-object)
                           (:predicate lua-ref-p))
  (core nil :type (or null state-core))
  (id +lua-noref+ :type fixnum)
  (released-p nil :type boolean))

(defun lua-ref-id (ref)
  (declare (type lua-ref-object ref))
  (lua-ref-object-id ref))

(defun lua-ref-valid-p (ref)
  (and (lua-ref-p ref)
       (not (lua-ref-object-released-p ref))
       (let ((core (lua-ref-object-core ref)))
         (and core (state-core-open-p core)))
       (/= (lua-ref-object-id ref) +lua-noref+)))

(defun lua-ref (state)
  (declare (type lua-state state))
  (let* ((l (%state-ptr state))
         (id (%lual-ref l +lua-registryindex+)))
    (%make-lua-ref-object :core (lua-state-core state)
                          :id id
                          :released-p nil)))

(defun lua-unref (state ref)
  (declare (type lua-state state)
           (type lua-ref-object ref))
  (unless (lua-ref-object-released-p ref)
    (let ((core (lua-state-core state)))
      (unless (eq core (lua-ref-object-core ref))
        (error 'lua-argument-error
               :state state
               :message "Registry reference belongs to a different Lua state"))
      (when (state-core-open-p core)
        (let ((id (lua-ref-object-id ref)))
          (unless (or (= id +lua-noref+) (= id +lua-refnil+))
            (%lual-unref (lua-state-ptr state) +lua-registryindex+ id))))
      (setf (lua-ref-object-released-p ref) t
            (lua-ref-object-id ref) +lua-noref+)))
  (values))

(defun lua-push-ref (state ref)
  (declare (type lua-state state)
           (type lua-ref-object ref))
  (let ((l (%state-ptr state)))
    (unless (eq (lua-state-core state) (lua-ref-object-core ref))
      (error 'lua-argument-error
             :state state
             :message "Registry reference belongs to a different Lua state"))
    (when (lua-ref-object-released-p ref)
      (error 'lua-argument-error
             :state state
             :message "Attempt to push a released Lua registry reference"))
    (let ((id (lua-ref-object-id ref)))
      (cond
        ((= id +lua-refnil+)
         (%lua-pushnil l))
        ((= id +lua-noref+)
         (error 'lua-argument-error
                :state state
                :message "Attempt to push LUA_NOREF"))
        (t
         (%lua-rawgeti l +lua-registryindex+ id)))))
  (values))

(defmacro with-lua-ref ((var state) &body body)
  (let ((s (gensym "STATE")))
    `(let* ((,s ,state)
            (,var (lua-ref ,s)))
       (unwind-protect
           (progn ,@body)
         (when (lua-state-open-p ,s)
           (lua-unref ,s ,var))))))

(defun lua-raw-ref (state)
  (declare (type lua-state state))
  (the fixnum (%lual-ref (%state-ptr state) +lua-registryindex+)))

(defun lua-raw-unref (state ref-id)
  (declare (type lua-state state)
           (type fixnum ref-id))
  (%lual-unref (%state-ptr state) +lua-registryindex+ ref-id)
  (values))

(defun lua-push-raw-ref (state ref-id)
  (declare (type lua-state state)
           (type fixnum ref-id))
  (let ((l (%state-ptr state)))
    (if (= ref-id +lua-refnil+)
        (%lua-pushnil l)
        (%lua-rawgeti l +lua-registryindex+ ref-id)))
  (values))
