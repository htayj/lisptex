(in-package :lisptex.nodelib)

(defboth "has_attribute" (api)
  (let ((node (if (eq api :node) (check-node library state 1) (direct-node library state 1))))
    (if node
        (let* ((wanted (wrap-halfword (optional-integer state 3 +unused-attribute+)))
               (value (has-attribute node (to-halfword state 2) wanted)))
          (push-integer-or-nil state (and (> value +unused-attribute+) value)))
        (push-nil state))
    1))

(defun set-attribute-value (node number)
  "The value get_attribute and find_attribute see: any value but the one that means unset."
  (and (has-attributes-p node)
       (let ((value (has-attribute node number)))
         (and (/= value +unused-attribute+) value))))

(defboth "get_attribute" (api)
  (let ((node (required-node library state 1 api)))
    (push-integer-or-nil state
                         (set-attribute-value node (if (> (top state) 1) (to-halfword state 2) 0)))
    1))

(defboth "find_attribute" (api)
  (let ((number (to-halfword state 2)))
    (loop for node = (if (eq api :node) (check-node library state 1) (direct-node library state 1))
            then (node-next node)
          for value = (and node (set-attribute-value node number))
          while node
          when value
            do (push-integer state value)
               (push-link library state node api)
               (return 2)
          finally (return 0))))

(defun wrong-argument-count () (raise "incorrect number of arguments"))

(defnode "set_attribute"
  (unless (= (top state) 3) (wrong-argument-count))
  (let ((number (to-halfword state 2)) (value (to-halfword state 3)))
    (assign-attribute (check-node library state 1) number value)
    0))

(defdirect "set_attribute"
  (let ((node (direct-node library state 1)))
    (when node
      (unless (= (top state) 3) (wrong-argument-count))
      (assign-attribute node (to-halfword state 2) (to-halfword state 3)))
    0))

(defun unset-and-push (state node number value)
  (let ((old (unset-attribute node number value)))
    (push-integer-or-nil state (and (> old +unused-attribute+) old))
    1))

(defboth "unset_attribute" (api)
  (cond ((and (eq api :direct) (null-direct-p library state 1)) (push-nils 1))
        ((> (top state) 3) (wrong-argument-count))
        (t (let ((number (truncate-to-int (check-number state 2)))
                 (value (truncate-to-int
                         (optional-number state 3 (float +unused-attribute+ 1d0)))))
             (unset-and-push state (required-node library state 1 api) number value)))))

(defnode "current_attr"
  (cond ((zerop (top state)) (push-node library state (current-attributes)) 1)
        (t (call-hook library :warning "node lib"
                      "assignment via node.current_attr(<list>) is not supported (yet)")
           0)))

(defdirect "current_attr"
  (push-direct library state (current-attributes))
  1)
