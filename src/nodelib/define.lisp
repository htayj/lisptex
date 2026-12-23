(in-package :lisptex.nodelib)

;;; Definitions of library functions. The body of a function gets the Lua stack as a C function of
;;; LuaTeX does, pushes its results and returns their number.

(defvar *node-functions* (make-hash-table :test 'equal) "The table node: names to functions.")
(defvar *direct-functions* (make-hash-table :test 'equal) "The table node.direct.")

(defmacro define-functions (table names &body body)
  `(let ((function (lambda (library state)
                     (declare (ignorable library state))
                     ,@body)))
     ,@(loop for name in (if (listp names) names (list names))
             collect `(setf (gethash ,name ,table) function))))

(defmacro defnode (names &body body)
  "A function of the table node."
  `(define-functions *node-functions* ,names ,@body))

(defmacro defdirect (names &body body)
  "A function of the table node.direct."
  `(define-functions *direct-functions* ,names ,@body))

(defmacro defboth (names (api) &body body)
  "A function of both tables that differs only in how it takes and returns nodes."
  `(progn
     (defnode ,names (let ((,api :node)) (declare (ignorable ,api)) ,@body))
     (defdirect ,names (let ((,api :direct)) (declare (ignorable ,api)) ,@body))))

(defun required-node (library state index api)
  "The node argument of a function that does not accept nil."
  (if (eq api :direct)
      (or-null-node library (direct-node library state index))
      (check-node library state index)))

(defmacro results (&body forms)
  "Evaluate FORMS, each of which pushes one result, and return their number."
  `(progn ,@forms ,(length forms)))

(defmacro push-nils (count)
  `(results ,@(loop repeat count collect '(push-nil state))))
