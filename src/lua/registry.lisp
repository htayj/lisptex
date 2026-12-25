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

;;; LuaTeX shows registry references in \showbox (<lua data reference N>), so the numbers that
;;; luaL_ref hands out in the registry have to be LuaTeX's. References that only this
;;; implementation takes while a program runs therefore live in a table of their own, kept in
;;; the registry under a light userdata key: LUA-REF objects and LUA-PRIVATE-REF. LUA-RAW-REF
;;; is the registry itself, for the places where LuaTeX calls luaL_ref too.

(defun %push-private-table (l)
  (let ((key (cffi:make-pointer 1)))
    (when (zerop (%lua-rawgetp l +lua-registryindex+ key))
      (%lua-pop l 1)
      (%lua-createtable l 0 0)
      (%lua-pushvalue l -1)
      (%lua-rawsetp l +lua-registryindex+ key))))

(defun %private-ref (l)
  "Pop the value on the stack top into the private table; return its number there."
  (%push-private-table l)
  (%lua-rotate l -2 1)
  (prog1 (%lual-ref l -2)
    (%lua-pop l 1)))

(defun %private-unref (l id)
  (%push-private-table l)
  (%lual-unref l -1 id)
  (%lua-pop l 1))

(defun %push-private (l id)
  (%push-private-table l)
  (%lua-rawgeti l -1 id)
  (%lua-rotate l -2 1)
  (%lua-pop l 1))

(defun lua-private-ref (state)
  (declare (type lua-state state))
  (the fixnum (%private-ref (%state-ptr state))))

(defun lua-private-unref (state ref-id)
  (declare (type lua-state state) (type fixnum ref-id))
  (%private-unref (%state-ptr state) ref-id)
  (values))

(defun lua-push-private-ref (state ref-id)
  (declare (type lua-state state) (type fixnum ref-id))
  (%push-private (%state-ptr state) ref-id)
  (values))

(defun lua-registry-state (state)
  "The length of the registry's array and the list of free references, first to be reused first."
  (declare (type lua-state state))
  (let ((l (%state-ptr state)))
    (values (%lua-rawlen l +lua-registryindex+)
            (loop with free = '()
                  for index = 0 then (first free)
                  do (%lua-rawgeti l +lua-registryindex+ index)
                     (let ((next (if (= (%lua-type l -1) +lua-tnumber+)
                                     (%lua-tointegerx l -1 (cffi:null-pointer))
                                     0)))
                       (%lua-pop l 1)
                       (when (or (zerop next) (> (length free) 100000))
                         (return (nreverse free)))
                       (push next free))))))

(defun lua-pad-registry (state length free)
  "Take and release references until the registry's array has LENGTH entries and FREE is its
list of free references, first to be reused first. Does nothing if the array is longer already."
  (declare (type lua-state state))
  (let ((l (%state-ptr state))
        (top (reduce #'max free :initial-value length)))
    (when (<= (%lua-rawlen l +lua-registryindex+) length)
      (loop while (< (%lua-rawlen l +lua-registryindex+) top)
            do (%lua-pushboolean l 1)
               (%lual-ref l +lua-registryindex+))
      (dolist (id (reverse free))
        (%lual-unref l +lua-registryindex+ id)))
    (values)))

(defun lua-ref (state)
  (declare (type lua-state state))
  (let* ((l (%state-ptr state))
         (id (%private-ref l)))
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
            (%private-unref (lua-state-ptr state) id))))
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
         (%push-private l id)))))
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
