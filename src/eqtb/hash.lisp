(in-package #:lisptex.eqtb)

(defun compute-hash (name)
  "LuaTeX's hash of the UTF-8 bytes of NAME, which fixes the ids control sequences get."
  (declare (type (simple-array character (*)) name))
  (let ((hash 0))
    (declare (type (unsigned-byte 32) hash))
    (flet ((add (byte)
             (declare (type (unsigned-byte 8) byte))
             (setf hash (+ hash hash byte))
             (loop while (>= hash +hash-prime+) do (decf hash +hash-prime+))))
      (declare (inline add))
      (loop for char across name
            for code of-type (unsigned-byte 21) = (char-code char)
            do (flet ((continuation (position)
                        (add (logior #x80 (ldb (byte 6 position) code)))))
                 (cond ((< code #x80) (add code))
                       ((< code #x800)
                        (add (logior #xC0 (ldb (byte 5 6) code)))
                        (continuation 0))
                       ((< code #x10000)
                        (add (logior #xE0 (ldb (byte 4 12) code)))
                        (continuation 6)
                        (continuation 0))
                       (t
                        (add (logior #xF0 (ldb (byte 3 18) code)))
                        (continuation 12)
                        (continuation 6)
                        (continuation 0))))))
    hash))

(declaim (inline name-slot))
(defun name-slot (location)
  "Position in the name array, which skips every location that is not a control sequence."
  (declare (type location location))
  (if (> location +eqtb-size+)
      (+ +glue-base+ (- location +eqtb-size+ 1))
      location))

(defun cs-location-p (eqtb location)
  (or (< 0 location +glue-base+)
      (< +eqtb-size+ location (+ +eqtb-size+ 1 (%hash-high eqtb)))))

(defun cs-text (eqtb location)
  "The name of the control sequence at LOCATION, or NIL if it has none."
  (declare (type eqtb eqtb) (type location location))
  (and (cs-location-p eqtb location)
       (svref (%names eqtb) (name-slot location))))

(defun (setf cs-text) (name eqtb location)
  (declare (type eqtb eqtb) (type location location) (type string name))
  (setf (svref (%names eqtb) (name-slot location)) name))

(defun grow-high-region (eqtb)
  (declare (type eqtb eqtb))
  (when (>= (slot (+ +eqtb-size+ (%hash-high eqtb))) (length (%types eqtb)))
    (let* ((old (length (%types eqtb)))
           (extra (min (max 1024 (- old +int-base+)) (- (%hash-extra eqtb) (- old +int-base+))))
           (size (+ old extra))
           (name-size (+ (length (%names eqtb)) extra)))
      (setf (%types eqtb) (replace (make-array size :element-type 'command
                                                    :initial-element +undefined-cs-cmd+)
                                   (%types eqtb))
            (%levels eqtb) (replace (make-array size :element-type 'level
                                                     :initial-element +level-zero+)
                                    (%levels eqtb))
            (%equivs eqtb) (replace (make-array size :initial-element nil) (%equivs eqtb))
            (%names eqtb) (replace (make-array name-size :initial-element nil) (%names eqtb))))))

(defun insert-id (eqtb name)
  "Enter NAME where LuaTeX would: at its hash, or if that is taken in the next unused high
location, or once HASH-EXTRA is used up in the highest unused low one."
  (declare (type eqtb eqtb))
  (let ((location (+ +hash-base+ (compute-hash name))))
    (declare (type location location))
    (when (cs-text eqtb location)
      (cond ((< (%hash-high eqtb) (%hash-extra eqtb))
             (incf (%hash-high eqtb))
             (grow-high-region eqtb)
             (setf location (+ +eqtb-size+ (%hash-high eqtb))))
            (t
             (loop
               (when (= (%hash-used eqtb) +hash-base+)
                 (error 'capacity-exceeded :name "hash size"
                                           :size (+ +hash-size+ (%hash-extra eqtb))))
               (decf (%hash-used eqtb))
               (unless (cs-text eqtb (%hash-used eqtb))
                 (return)))
             (setf location (%hash-used eqtb)))))
    (setf (cs-text eqtb location) name)
    (incf (%cs-count eqtb))
    (setf (gethash name (%ids eqtb)) location)))

(defun lookup-cs (eqtb name &optional (create (not (no-new-control-sequence eqtb))))
  "The location of the control sequence NAME. An unknown name is entered when CREATE is
true and is +UNDEFINED-CONTROL-SEQUENCE+ otherwise. The empty name is +NULL-CS+."
  (declare (type eqtb eqtb) (type string name))
  (cond ((zerop (length name)) +null-cs+)
        ((gethash name (%ids eqtb)))
        (create (insert-id eqtb (coerce name '(simple-array character (*)))))
        (t +undefined-control-sequence+)))

(defconstant +active-prefix+ (code-char #xFFFF))

(defun lookup-active (eqtb code &optional (create (not (no-new-control-sequence eqtb))))
  "The location of active character CODE. As in LuaTeX it shares the hash table under the
name U+FFFF followed by the character."
  (let ((name (make-string 2)))
    (setf (schar name 0) +active-prefix+
          (schar name 1) (code-char code))
    (lookup-cs eqtb name create)))

(defun active-name-p (name)
  (declare (type string name))
  (and (> (length name) 1) (char= (char name 0) +active-prefix+)))

(defun active-char (name)
  (declare (type string name))
  (char-code (char name 1)))

(defun single-letter-name-p (name)
  (declare (type string name))
  (= (length name) 1))

(defun make-csname (eqtb name)
  "\\csname: the location of NAME, made locally equal to \\relax if it is undefined."
  (declare (type eqtb eqtb))
  (let ((location (lookup-cs eqtb name t)))
    (setf (last-cs-name eqtb) location)
    (when (= (eq-type eqtb location) +undefined-cs-cmd+)
      (eq-define eqtb location +relax-cmd+ +too-big-char+))
    location))

(defun lookup-csname (eqtb name)
  "\\begincsname: the location of NAME if it has a meaning, else NIL. Defines nothing."
  (declare (type eqtb eqtb))
  (let ((location (lookup-cs eqtb name nil)))
    (setf (last-cs-name eqtb) location)
    (and (/= location +null-cs+)
         (/= (eq-type eqtb location) +undefined-cs-cmd+)
         location)))
