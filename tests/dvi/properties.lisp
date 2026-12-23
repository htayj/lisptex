(in-package #:lisptex.dvi.tests)

(c:def-generator coordinate ()
  (c:generator (or (c:tuple (integer -4 4) (integer 0 5))
                   (c:tuple (integer -2147483648 2147483647) (integer 0 0)))))

(c:def-generator leaf ()
  (c:generator (c:tuple (integer 0 5) (coordinate) (coordinate) (integer 0 100000))))

(c:def-generator box1 () (c:generator (list (leaf) :max-length 8)))
(c:def-generator box2 () (c:generator (list (or (leaf) (box1)) :max-length 8)))
(c:def-generator box3 () (c:generator (list (or (leaf) (leaf) (box2)) :max-length 12)))
(c:def-generator pages () (c:generator (list (box3) :max-length 3)))

(defparameter *font-numbers* #(0 5 63 64 300))

(defun test-fonts ()
  (loop for n across *font-numbers*
        collect (make-dvi-font :number n :checksum (* n 12345) :scale 655360
                               :design-size 655360 :name (format nil "font~d" n))))

(defun coordinate-value (raw)
  (destructuring-bind (n scale) raw
    (wrap-s32 (* n (aref #(1 100 40 70000 9000000 65536) scale)))))

(defun code-value (n)
  (cond ((< n 90000) (mod n 300))
        ((< n 95000) n)
        (t (* n 200))))

(defun leaf-command (leaf)
  (destructuring-bind (kind raw-x raw-y n) leaf
    (let ((x (coordinate-value raw-x))
          (y (coordinate-value raw-y)))
      (ecase kind
        ((0 1) (make-glyph :font (aref *font-numbers* (mod n (length *font-numbers*)))
                           :code (code-value n) :x x :y y
                           :width (* (- (mod n 7) 2) 100)
                           :advance-p (= kind 0)))
        ((2 3) (make-rule :x x :y y :width (- (mod n 9) 1) :height (- (mod (floor n 9) 9) 1)
                          :advance-p (= kind 2)))
        (4 (make-dvi-special :x x :y y
                         :bytes (make-array (mod n 600) :element-type '(unsigned-byte 8)
                                                        :initial-element (mod n 256))))
        (5 (make-move :x x :y y))))))

(defun tree-commands (tree)
  (loop for item in tree
        if (integerp (first item))
          collect (leaf-command item)
        else
          append (append (list +push+) (tree-commands item) (list +pop+))))

(defun tree-document (trees)
  (make-document
   :fonts (test-fonts)
   :pages (loop for tree in trees
                for i from 1
                collect (make-page :counts (list i 0 0 0 0 0 0 0 0 (- i))
                                   :commands (tree-commands tree)
                                   :width (* i 1000) :height-plus-depth (* i 2000)))))

(defun visible-commands (commands)
  "Drops what a DVI file cannot or need not preserve: moves, invisible rules, empty groups."
  (let ((out '()))
    (dolist (command commands (nreverse out))
      (cond ((move-p command))
            ((and (rule-p command)
                  (not (and (plusp (rule-width command)) (plusp (rule-height command))))))
            ((and (pop-group-p command) out (push-group-p (first out)))
             (pop out))
            (t (push command out))))))

(defun parse-with-widths (bytes document)
  (let ((widths (make-hash-table :test #'equal)))
    (dolist (page (document-pages document))
      (dolist (command (page-commands page))
        (when (glyph-p command)
          (setf (gethash (cons (glyph-font command) (glyph-code command)) widths)
                (glyph-width command)))))
    (parse-dvi bytes
               :char-width (lambda (font code)
                             (gethash (cons (dvi-font-number font) code) widths)))))

(defun consistent-widths (document)
  (let ((widths (make-hash-table :test #'equal)))
    (make-document
     :fonts (document-fonts document)
     :pages (loop for page in (document-pages document)
                  collect (make-page
                           :counts (page-counts page)
                           :width (page-width page)
                           :height-plus-depth (page-height-plus-depth page)
                           :commands
                           (loop for command in (page-commands page)
                                 collect (if (glyph-p command)
                                             (let ((copy (copy-structure command))
                                                   (key (cons (glyph-font command)
                                                              (glyph-code command))))
                                               (setf (lisptex.dvi::glyph-width copy)
                                                     (or (gethash key widths)
                                                         (setf (gethash key widths)
                                                               (glyph-width command))))
                                               copy)
                                             command)))))))

(defun generated-document (trees)
  (consistent-widths (tree-document trees)))

(defun pages-visible (document)
  (loop for page in (document-pages document)
        collect (list (page-counts page) (visible-commands (page-commands page)))))

(defun round-trips-p (trees &key (optimization :tex) (buffer-size 16384))
  (let* ((document (generated-document trees))
         (bytes (write-dvi document :optimization optimization :buffer-size buffer-size)))
    (or (null trees)
        (equalp (pages-visible document)
                (pages-visible (parse-with-widths bytes document))))))

(defun rewrites-identically-p (trees &key (optimization :tex) (buffer-size 16384))
  (let* ((document (generated-document trees))
         (bytes (write-dvi document :optimization optimization :buffer-size buffer-size)))
    (equalp bytes
            (write-dvi (parse-with-widths bytes document)
                       :optimization optimization :buffer-size buffer-size))))

(defun optimization-preserves-positions-p (trees)
  (let* ((document (generated-document trees))
         (optimized (write-dvi document :optimization :tex))
         (plain (write-dvi document :optimization :none)))
    (and (<= (length optimized) (length plain))
         (equalp (pages-visible (parse-with-widths optimized document))
                 (pages-visible (parse-with-widths plain document))))))

(defmacro holds (predicate &key (trials 600))
  `(let ((c:*num-trials* ,trials)
         (c:*list-size* 12))
     (p:true (c:check-it (c:generator (pages)) ,predicate
                         :regression-file nil))))

(p:define-test write-parse-round-trip
  (holds #'round-trips-p))

(p:define-test round-trip-without-optimization
  (holds (lambda (trees) (round-trips-p trees :optimization :none))))

(p:define-test round-trip-with-tiny-output-window
  (holds (lambda (trees) (round-trips-p trees :buffer-size 16))))

(p:define-test parse-then-write-is-byte-identical
  (holds #'rewrites-identically-p)
  (holds (lambda (trees) (rewrites-identically-p trees :optimization :none)))
  (holds (lambda (trees) (rewrites-identically-p trees :buffer-size 64))))

(p:define-test optimization-never-moves-anything
  (holds #'optimization-preserves-positions-p))

(c:def-generator dense-steps ()
  (c:generator (list (c:tuple (integer 0 11) (integer 0 4) (integer 0 4))
                     :min-length 20 :max-length 80)))

(defun dense-commands (steps)
  "Few distinct positions and many commands, so that w/x/y/z reuse is frequent."
  (let ((depth 0)
        (commands '()))
    (loop for (kind x y) in steps
          do (cond ((= kind 0) (incf depth) (push +push+ commands))
                   ((and (= kind 1) (plusp depth)) (decf depth) (push +pop+ commands))
                   (t (push (make-glyph :font 0 :code 65 :x (* x 10) :y (* y 1000) :width 10)
                            commands))))
    (append (nreverse commands) (make-list depth :initial-element +pop+))))

(defun dense-preserved-p (steps)
  (let* ((document (make-document :fonts (test-fonts)
                                  :pages (list (make-page :commands (dense-commands steps)))))
         (bytes (write-dvi document)))
    (equalp (pages-visible document)
            (pages-visible (parse-with-widths bytes document)))))

(p:define-test dense-movement-reuse-preserves-positions
  (let ((c:*num-trials* 2000)
        (c:*list-size* 80))
    (p:true (c:check-it (c:generator (dense-steps)) #'dense-preserved-p
                        :regression-file nil))))
