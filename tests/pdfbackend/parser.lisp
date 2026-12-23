(in-package :lisptex.pdfbackend.tests)

;;; Enough of a PDF reader to say which objects of two files differ. It takes the files as strings
;;; and relies on the layout LuaTeX gives them.

(defun object-start (text from)
  "Where the next \"N 0 obj\" line starts, N, and where the object itself starts."
  (loop for at = (search (format nil " 0 obj~%") text :start2 from)
          then (search (format nil " 0 obj~%") text :start2 (1+ at))
        while at
        do (let ((start (or (position-if-not #'digit-char-p text :end at :from-end t) -1)))
             (when (and (> (- at start) 1) (>= start 0) (char= (char text start) #\Newline))
               (return (values (1+ start) (parse-integer text :start (1+ start) :end at)
                               (+ at 7)))))))

(defun pdf-objects (text)
  "Pairs of a number and the text of an object, in the order of the file."
  (let ((starts '()) (from 0))
    (loop
      (multiple-value-bind (start number body) (object-start text from)
        (unless start (return))
        (push (list start number body) starts)
        (setf from body)))
    (setf starts (nreverse starts))
    (loop for ((nil number body) next) on starts
          collect (cons number (subseq text body
                                       (or (first next) (search "startxref" text :from-end t)
                                           (length text)))))))

(defun shortened (text)
  (and text (if (> (length text) 700) (concatenate 'string (subseq text 0 700) "...") text)))

(defun around-mismatch (a b)
  (let* ((at (or (mismatch a b) 0)) (start (max 0 (- at 150))))
    (flet ((part (s) (subseq s (min start (length s)) (min (length s) (+ at 200)))))
      (list (part a) (part b)))))

(defun document-difference (ours theirs)
  "NIL if the files are equal, or a description of the first few objects that differ."
  (unless (string= ours theirs)
    (let* ((a (pdf-objects ours)) (b (pdf-objects theirs))
           (order (mismatch (mapcar #'car a) (mapcar #'car b)))
           (different (loop for (number . text) in a
                            for other = (cdr (assoc number b))
                            unless (equal text other) collect (list* number text other))))
      (list :sizes (list (length ours) (length theirs))
            :order (and order (list :at order
                                    :ours (subseq (mapcar #'car a) (min order (length a))
                                                  (min (length a) (+ order 6)))
                                    :luatex (subseq (mapcar #'car b) (min order (length b))
                                                    (min (length b) (+ order 6)))))
            :objects (mapcar #'first different)
            :first (loop for (number text . other) in different
                         repeat 2
                         collect (cons number (if other
                                                  (around-mismatch text other)
                                                  (list (shortened text) nil))))
            :rest (unless different (around-mismatch ours theirs))))))
