(in-package :lisptex.nodelib)

(defun null-direct-p (library state index)
  (null (direct-node library state index)))

(defun no-argument-p (state) (or (< (top state) 1) (lua:lua-nil-p state 1)))

(defun last-node (node)
  (loop while (node-next node) do (setf node (node-next node)))
  node)

;;; Copying and freeing. Functions of node given nil return the top of the stack, that is their
;;; last argument.

(defboth "copy" (api)
  (unless (lua:lua-nil-p state 1)
    (push-link library state (copy-node (required-node library state 1 api)) api))
  1)

(defnode "copy_list"
  (unless (lua:lua-nil-p state 1)
    (let ((head (check-node library state 1))
          (end (and (> (top state) 1) (not (lua:lua-nil-p state 2))
                    (check-node library state 2))))
      (push-node library state (copy-node-list head end))))
  1)

(defdirect "copy_list"
  (let ((head (direct-node library state 1)))
    (if head
        (push-integer state (node-number library
                                         (copy-node-list head (direct-node library state 2))))
        (push-nil state))
    1))

(defun check-live (library node)
  (when (node-freed node)
    (fatal-error library "nodes" "attempt to double-free ~a~@[ (~a)~] node ~d, ignored"
                 (if (whatsit-p node)
                     (whatsit-name (node-subtype node))
                     (node-type-name (node-id node)))
                 (and (glyph-p node) (code-char (logand #xFF (glyph-char node))))
                 (node-number library node))))

(defun free-node (library node)
  (when node
    (check-live library node)
    (flush-node node)))

(defun free-node-list (library head)
  (when head
    (check-live library head)
    (flush-node-list head)))

(defnode "free"
  (cond ((< (top state) 1) (push-nil state))
        ((lua:lua-nil-p state 1))
        (t (let* ((node (check-node library state 1)) (next (node-next node)))
             (free-node library node)
             (push-node library state next))))
  1)

(defdirect "free"
  (let* ((node (direct-node library state 1)) (next (and node (node-next node))))
    (free-node library node)
    (push-direct library state next)
    1))

(defnode "flush_node"
  (unless (no-argument-p state) (free-node library (check-node library state 1)))
  0)
(defdirect "flush_node"
  (free-node library (direct-node library state 1))
  0)
(defnode "flush_list"
  (unless (no-argument-p state) (free-node-list library (check-node library state 1)))
  0)
(defdirect "flush_list"
  (free-node-list library (direct-node library state 1))
  0)

;;; Changing lists

(defun find-previous (head current)
  "The node before CURRENT, or NIL. Unless CURRENT is linked to it already, this sets the previous
nodes of the list from HEAD on."
  (let ((previous (node-prev current)))
    (if (and previous (eq (node-next previous) current))
        previous
        (loop for node = head then (node-next node)
              until (or (null node) (eq (node-next node) current))
              do (when (node-next node) (setf (node-prev (node-next node)) node))
              finally (return node)))))

(defun remove-node (head current function-name)
  "The new head and the node after CURRENT."
  (let ((next (node-next current)))
    (cond ((eq head current)
           (when (node-prev current) (setf (node-next (node-prev current)) next))
           (when next (setf (node-prev next) (node-prev current)))
           (values next next))
          (t
           (let ((previous (or (find-previous head current)
                               (raise "Attempt to ~a() a non-existing node" function-name))))
             (setf (node-next previous) next)
             (when next (setf (node-prev next) previous))
             (values head next))))))

(defnode "remove"
  (when (< (top state) 2) (raise "Not enough arguments for node.remove()"))
  (let ((head (check-node library state 1)))
    (unless (lua:lua-nil-p state 2)
      (multiple-value-bind (head next)
          (remove-node head (check-node library state 2) "node.remove")
        (push-node library state head)
        (push-node library state next)))
    2))

(defdirect "remove"
  (let ((head (direct-node library state 1)))
    (if (null head)
        (push-nils 2)
        (let ((current (direct-node library state 2)))
          (multiple-value-bind (head next)
              (if current (remove-node head current "node.direct.remove") head)
            (results (push-direct library state head) (push-direct library state next)))))))

(defun insert-alone (library state new api)
  (uncouple-node new)
  (push-link library state new api)
  (lua:lua-push-value state -1)
  2)

(defun insert-node-before (library head current new api)
  "The new head."
  (let ((current (or current (last-node head))))
    (unless (eq head current)
      (let ((previous (find-previous head current)))
        (when (and (null previous) (eq api :node))
          (raise "Attempt to node.insert_before() a non-existing node"))
        (couple-nodes (or-null-node library previous) new)))
    (couple-nodes new current)
    (if (eq head current) new head)))

(defun insert-node-after (library head current new)
  (let ((current (or current (last-node head))))
    (try-couple library new (node-next current))
    (couple-nodes current new)))

(defnode "insert_before"
  (when (< (top state) 3) (raise "Not enough arguments for node.insert_before()"))
  (cond ((lua:lua-nil-p state 3) (lua:lua-pop state 1) 2)
        (t
         (let ((new (check-node library state 3)))
           (if (lua:lua-nil-p state 1)
               (insert-alone library state new :node)
               (let* ((head (check-node library state 1))
                      (current (and (not (lua:lua-nil-p state 2)) (check-node library state 2))))
                 (push-node library state (insert-node-before library head current new :node))
                 (push-node library state new)
                 2))))))

(defdirect "insert_before"
  (let ((new (direct-node library state 3))
        (head (direct-node library state 1))
        (current (direct-node library state 2)))
    (cond ((null new) (lua:lua-set-top state 2) 2)
          ((null head) (insert-alone library state new :direct))
          (t (results
               (push-direct library state (insert-node-before library head current new :direct))
               (push-direct library state new))))))

(defnode "insert_after"
  (when (< (top state) 3) (raise "Not enough arguments for node.insert_after()"))
  (cond ((lua:lua-nil-p state 3) (lua:lua-pop state 1) 2)
        (t
         (let ((new (check-node library state 3)))
           (if (lua:lua-nil-p state 1)
               (insert-alone library state new :node)
               (let ((head (check-node library state 1))
                     (current (and (not (lua:lua-nil-p state 2)) (check-node library state 2))))
                 (insert-node-after library head current new)
                 (lua:lua-pop state 2)
                 (push-node library state new)
                 2))))))

(defdirect "insert_after"
  (let ((new (direct-node library state 3))
        (head (direct-node library state 1))
        (current (direct-node library state 2)))
    (cond ((null new) (lua:lua-set-top state (max 2 (top state))) 2)
          ((null head) (insert-alone library state new :direct))
          (t (insert-node-after library head current new)
             (lua:lua-pop state 2)
             (push-direct library state new)
             2))))

;;; Walking lists

(defboth "slide" (api)
  (if (and (eq api :node) (lua:lua-nil-p state 1))
      1
      (let ((head (if (eq api :node) (check-node library state 1) (direct-node library state 1))))
        (push-link library state (fix-node-list head) api)
        1)))

(defboth "tail" (api)
  (if (and (eq api :node) (lua:lua-nil-p state 1))
      1
      (let ((head (if (eq api :node) (check-node library state 1) (direct-node library state 1))))
        (push-link library state (and head (last-node head)) api)
        1)))

(defboth "end_of_math" (api)
  (let ((head (cond ((eq api :direct) (direct-node library state 1))
                    ((lua:lua-nil-p state 1) nil)
                    (t (check-node library state 1)))))
    (loop for node = head then (node-next node)
          while node
          when (and (math-p node) (= (node-subtype node) 1))
            do (push-link library state node api)
               (return 1)
          finally (return 0))))

(defun count-nodes (state head end id)
  "Push the number of nodes from HEAD up to END, of type ID unless that is negative."
  (let ((count 0))
    (declare (type fixnum count id))
    (loop for node = head then (node-next node)
          until (eq node end)
          do (when (null node) (raise "node library: the last node is not in the list"))
             (when (or (minusp id) (= (node-id node) id)) (incf count)))
    (push-integer state count)
    1))

(defnode "length"
  (if (lua:lua-nil-p state 1)
      (results (push-integer state 0))
      (let ((head (check-node library state 1)))
        (count-nodes state head (and (= (top state) 2) (check-node library state 2)) -1))))

(defdirect "length"
  (let ((head (direct-node library state 1)))
    (if head
        (count-nodes state head (direct-node library state 2) -1)
        (results (push-integer state 0)))))

(defnode "count"
  (if (lua:lua-nil-p state 2)
      (results (push-integer state 0))
      (let ((head (check-node library state 2)))
        (count-nodes state head (and (= (top state) 3) (check-node library state 3))
                     (to-halfword state 1)))))

(defdirect "count"
  (count-nodes state (direct-node library state 2) (direct-node library state 3)
               (to-halfword state 1)))

(defun simple-character-p (node)
  (and (glyph-p node) (character-glyph-p node)
       (not (ligature-glyph-p node)) (not (ghost-glyph-p node))))

(defun find-first-glyph (head end)
  (loop for node = head then (node-next node)
        while node
        when (simple-character-p node) return node
        until (eq node end)))

(defnode "first_glyph"
  (if (< (top state) 1)
      (results (push-nil state) (push-boolean state nil))
      (let* ((head (check-node library state 1))
             (end (and (> (top state) 1) (check-node library state 2)))
             (glyph (find-first-glyph head end)))
        (results (push-node library state glyph) (push-boolean state glyph)))))

(defdirect "first_glyph"
  (let ((head (direct-node library state 1)))
    (if head
        (push-integer state (node-number library
                                         (find-first-glyph head (direct-node library state 2))))
        (push-nil state))
    1))

(defboth "has_glyph" (api)
  (let ((head (if (eq api :node) (check-node library state 1) (direct-node library state 1))))
    (push-link library state
               (loop for node = head then (node-next node)
                     while node
                     when (or (glyph-p node) (disc-p node)) return node)
               api)
    1))

(defboth "is_char" (api)
  (let ((node (required-node library state 1 api)))
    (cond ((not (glyph-p node))
           (results (push-nil state) (push-integer state (node-id node))))
          ((or (>= (node-subtype node) 256)
               (and (number-p state 2)
                    (let ((font (to-halfword state 2)))
                      (or (zerop font) (/= font (glyph-font node))))))
           (results (push-boolean state nil)))
          (t (results (push-integer state (glyph-char node)))))))

(defboth "is_glyph" (api)
  (let ((node (required-node library state 1 api)))
    (if (glyph-p node)
        (results (push-integer state (glyph-char node)) (push-integer state (glyph-font node)))
        (results (push-boolean state nil) (push-integer state (node-id node))))))

(defmacro do-disc-lists ((node disc) &body body)
  "Run BODY for the nodes of the three lists of DISC."
  `(dolist (head (list (disc-pre-head ,disc) (disc-post-head ,disc) (disc-replace-head ,disc)))
     (do-nodes (,node (node-next head)) ,@body)))

(defboth "uses_font" (api)
  (let ((node (required-node library state 1 api)) (font (to-halfword state 2)) (found nil))
    (flet ((test (node) (when (and (glyph-p node) (= (glyph-font node) font)) (setf found t))))
      (if (disc-p node) (do-disc-lists (part node) (test part)) (test node)))
    (push-boolean state found)
    1))

;;; Protecting glyphs. Subtype 1 becomes 256, which unprotect_glyph leaves alone, and inside a
;;; discretionary unprotecting lowers just the subtypes that are not protected.

(defun protect-glyph (glyph)
  (let ((subtype (node-subtype glyph)))
    (when (<= subtype 256)
      (setf (node-subtype glyph) (if (= subtype 1) 256 (+ 256 subtype))))))

(defun protect (node)
  (cond ((glyph-p node) (protect-glyph node))
        ((disc-p node) (do-disc-lists (part node) (when (glyph-p part) (protect-glyph part))))))

(defun unprotect (node)
  (cond ((glyph-p node)
         (when (> (node-subtype node) 256) (decf (node-subtype node) 256)))
        ((disc-p node)
         (do-disc-lists (part node)
           (when (and (glyph-p part) (<= (node-subtype part) 256))
             (setf (node-subtype part) (wrap-quarterword (- (node-subtype part) 256))))))))

(defun apply-to-range (function library state api)
  (let ((head (if (eq api :node) (check-node library state 1) (direct-node library state 1)))
        (tail (if (eq api :node)
                  (and (> (top state) 1) (check-node library state 2))
                  (direct-node library state 2))))
    (loop for node = head then (node-next node)
          while node
          do (funcall function node)
          until (eq node tail))
    0))

(defboth "protect_glyph" (api) (protect (required-node library state 1 api)) 0)
(defboth "unprotect_glyph" (api) (unprotect (required-node library state 1 api)) 0)
(defboth "protect_glyphs" (api) (apply-to-range #'protect library state api))
(defboth "unprotect_glyphs" (api) (apply-to-range #'unprotect library state api))

;;; Discretionaries

(defun check-disc (disc)
  "Set the tails of the three lists."
  (dolist (head (list (disc-pre-head disc) (disc-post-head disc) (disc-replace-head disc)))
    (setf (nesting-tail head) (and (node-next head) (last-node (node-next head))))))

(defboth "check_discretionary" (api)
  (let ((node (if (eq api :node) (check-node library state 1) (direct-node library state 1))))
    (when (disc-p node) (check-disc node))
    0))

(defboth "check_discretionaries" (api)
  (loop for node = (if (eq api :node) (check-node library state 1) (direct-node library state 1))
          then (node-next node)
        while node
        when (disc-p node) do (check-disc node))
  0)

(defun flatten-discs (library head)
  "Replace discretionaries by their replacement text. Return the new head and how many there were."
  (let ((new-head head) (count 0))
    (do-nodes (node head (values new-head count))
      (when (disc-p node)
        (incf count)
        (let* ((next (node-next node)) (replace (disc-replace-head node))
               (first (node-next replace)))
          (when first (try-couple library (nesting-tail replace) next))
          (if (eq node new-head)
              (setf new-head (or first next))
              (try-couple library (node-prev node) (or first next)))
          (setf (node-next replace) nil)
          (flush-node node))))))

(defboth "flatten_discretionaries" (api)
  (multiple-value-bind (head count)
      (flatten-discs library
                     (if (eq api :node) (check-node library state 1) (direct-node library state 1)))
    (results (push-link library state head api) (push-integer state count))))

;;; Traversal

(defun iterator-node (library state api)
  "The node an iterator continues with; its first call has nil as second argument."
  (let ((first-p (lua:lua-nil-p state 2)))
    (prog1 (if first-p
               (required-node library state 1 api)
               (node-next (required-node library state 2 api)))
      (lua:lua-set-top state (if first-p 1 2)))))

(defun make-iterator (library api test results)
  "TEST selects nodes; RESULTS pushes what an iteration returns after the node, and how much."
  (declare (type function test results))
  (lambda (state)
    (let ((node (iterator-node library state api)))
      (loop until (or (null node) (funcall test node)) do (setf node (node-next node)))
      (push-link library state node api)
      (if node (1+ (the fixnum (funcall results state node))) 1))))

(defun push-iterator (library state key make)
  "Push the function that MAKE returns, reusing the one made for KEY before."
  (let ((reference (gethash key (library-iterator-refs library))))
    (cond (reference (lua:lua-push-raw-ref state reference))
          (t (push-library-function state (library-wrapper-ref library) (funcall make))
             (lua:lua-push-value state -1)
             (setf (gethash key (library-iterator-refs library)) (lua:lua-raw-ref state))))))

(defun push-empty-iterator (library state)
  (push-iterator library state :empty (lambda () (lambda (state) (push-nil state) 1)))
  1)

(defun push-traversal (library state api key head test results)
  (push-iterator library state (list api key) (lambda () (make-iterator library api test results)))
  (push-link library state head api)
  (push-nil state)
  3)

(defmacro define-traverser (name key test &body results)
  "A traverser over the nodes for which TEST is true. RESULTS is evaluated with STATE and NODE."
  `(defboth ,name (api)
     (let ((head (cond ((eq api :direct) (direct-node library state 1))
                       ((lua:lua-nil-p state 1) nil)
                       (t (check-node library state 1)))))
       (if head
           (push-traversal library state api ,key head ,test
                           (lambda (state node) (declare (ignorable node)) ,@results))
           (push-empty-iterator library state)))))

(define-traverser "traverse" :all (constantly t)
  (results (push-integer state (node-id node)) (push-integer state (node-subtype node))))

(define-traverser "traverse_char" :char
    (lambda (node) (and (glyph-p node) (< (node-subtype node) 256)))
  (results (push-integer state (glyph-char node)) (push-integer state (glyph-font node))))

(define-traverser "traverse_glyph" :glyph #'glyph-p
  (results (push-integer state (glyph-char node)) (push-integer state (glyph-font node))))

(define-traverser "traverse_list" :list (lambda (node) (<= (node-id node) +vlist+))
  (results (push-integer state (node-id node)) (push-integer state (node-subtype node))
    (push-link library state (box-list node) api)))

(defboth "traverse_id" (api)
  (if (lua:lua-nil-p state 2)
      (push-empty-iterator library state)
      (let ((head (if (eq api :node) (check-node library state 2) (direct-node library state 2))))
        (if (null head)
            0
            (let ((id (to-halfword state (1- (top state)))))
              (push-traversal library state api id head
                              (lambda (node) (= (node-id node) id))
                              (lambda (state node)
                                (results (push-integer state (node-subtype node))))))))))

;;; Tests and conversions

(defnode "is_node"
  (let ((number (and (lua:lua-userdata-p state 1)
                     (userdata-node-p library state 1)
                     (userdata-number state 1))))
    (if number (push-integer state number) (push-boolean state nil))
    1))

(defdirect "is_node"
  (unless (userdata-node-p library state 1) (push-boolean state nil))
  1)

(defdirect "is_direct"
  (unless (number-p state 1) (push-boolean state nil))
  1)

(defdirect "todirect"
  (unless (number-p state 1) (push-integer-or-nil state (userdata-number state 1)))
  1)

(defdirect "tonode"
  (let ((number (to-halfword state 1)))
    (unless (zerop number) (push-userdata library state number))
    1))

(defboth "usedlist" (api)
  (let ((head nil) (tail nil))
    (dolist (node (live-numbered-nodes library))
      (let ((copy (copy-node node)))
        (if tail (setf (node-next tail) copy) (setf head copy))
        (setf tail copy)))
    (if (eq api :direct)
        (push-integer state (node-number library head))
        (push-node library state head))
    1))

(defnode "fix_node_lists"
  (cond ((lua:lua-boolean-p state -1)
         (setf (library-fix-node-lists library) (if (lua:lua-to-boolean state -1) 1 0)))
        ((number-p state -1) (setf (library-fix-node-lists library) (to-halfword state -1))))
  0)

;;; The current list

(defun append-to-current-list (library node api)
  "Append the list NODE. node.direct.write gives attributes to its first node only."
  (loop for current = node then (node-next current)
        while current
        do (call-hook library :append-node current)
           (let ((target (if (eq api :node) current node)))
             (when (and (has-attributes-p target) (null (node-attr target)))
               (build-attribute-list target)))))

(defboth "write" (api)
  (loop for i from 1 to (top state)
        do (append-to-current-list library
                                   (if (eq api :node)
                                       (check-node library state i)
                                       (direct-node library state i))
                                   api))
  0)

(defnode "last_node"
  (push-node library state (call-hook library :pop-tail))
  1)

(defdirect "last_node"
  (push-integer state (node-number library (call-hook library :pop-tail)))
  1)

(defun install-standalone-list (library)
  "A current list for a library without an engine."
  (let* ((head (new-node +temp+)) (tail head))
    (setf (library-hook library :append-node)
          (lambda (node) (couple-nodes tail node) (setf tail node))
          (library-hook library :pop-tail)
          (lambda ()
            (unless (eq tail head)
              (let* ((node tail)
                     (previous (node-prev node))
                     (previous (if (and previous (eq (node-next previous) node))
                                   previous
                                   (loop for previous = head then (node-next previous)
                                         until (eq (node-next previous) node)
                                         finally (return previous)))))
                (setf tail previous
                      (node-prev node) nil
                      (node-next previous) nil)
                node))))))
