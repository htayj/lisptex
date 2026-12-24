(in-package :lisptex.pdfbackend.tests)

(defun random-settings ()
  (append (list :compress-level (pick 0 0 0 1 9)
                :decimal-digits (pick 0 3 4 5))
          (when (chance 0.4)
            (list :minor-version (pick 5 7) :object-compress-level (between 0 3)))
          (when (chance 0.3) (list :h-origin (st::random-length 0 80)))
          (when (chance 0.3) (list :v-origin (st::random-length 0 80)))
          (loop for name in '(:link-margin :destination-margin :thread-margin :form-margin)
                when (chance 0.3) append (list name (st::random-length -2 9)))
          (loop for name in '(:linking :omit-charset :omit-infodict :omit-mediabox :omit-procset
                              :unique-resource-names :ptex-prefix :recompress :image-hicolor)
                when (chance 0.1) append (list name 1))
          (when (chance 0.2) (list :image-resolution (pick 72 300)))
          (when (chance 0.2) (list :page-box (between 1 5)))
          (when (chance 0.1) (list :suppress-optional-info (between 0 1023)))
          (when (chance 0.1) (list :major-version 2))
          (loop for (name text) in '((:page-attributes "/Rotate 90")
                                     (:page-resources "/ColorSpace << /A /DeviceRGB >>")
                                     (:pages-attributes "/Lang (en)")
                                     (:form-attributes "/Name /N")
                                     (:form-resources "/ExtGState << >>")
                                     (:trailer-id "[ <00> <01> ]"))
                when (chance 0.1) append (list name text))))

(defun drawing (item)
  "ITEM with marks that may be in a form."
  (if (eq (first item) :box)
      (with-items item
        (let ((items (mapcar #'drawing (sixth item))))
          (if (chance 0.3)
              (insert-at items (random (1+ (length items)))
                         (marker "literal" (random-mode) (random-operators)))
              items)))
      (decorated-rules item)))

(defun random-object-command ()
  (append
   (list :object (pick "<< /X 1 >>" "[ 1 2 ]" "(text)" "stream data"))
   (when (chance 0.4) (list :stream t :attributes (pick nil "/Type /Thing")))
   (list :immediate (chance 0.3) :uncompressed (chance 0.15))))

(defun random-form-command ()
  (list :form (drawing (st::random-box 2))
        :type (pick nil nil 0 1 2 3) :attributes (pick nil "/PieceInfo << >>")
        :resources (pick nil "/Pattern << >>") :margin (pick nil 65536)
        :immediate (chance 0.2)))

(defun random-outline-command ()
  (list :outline (pick "One" "(Two)" "<616263>" "") (random-action) (pick 0 0 1 2 -1 -2 3)
        (pick nil nil "/F 1")))

(defun random-commands ()
  (append (loop repeat (random 4) collect (random-object-command))
          (loop repeat (random 3) collect (random-form-command))
          (loop repeat (random 6) collect (random-outline-command))
          (loop for (name text) in '((:info "/Title (t)") (:info "/Creator (c)")
                                     (:catalog "/PageMode /UseNone") (:names "/JavaScript 1 0 R")
                                     (:trailer "/Extra true"))
                when (chance 0.15) collect (list :tokens name text))))

(defun count-commands (kind commands) (count kind commands :key #'first))

(defun random-pdf-page (commands)
  (destructuring-bind (parameters counts box) (st::random-page)
    (let ((parameters (copy-list parameters)))
      (setf (getf parameters :tracing-output) 0 (getf parameters :tracing-online) 0)
      (list parameters counts
            (decorated box (count-commands :form commands) (count-commands :object commands)
                       (count-commands :image commands))))))

(defun random-pdf-run ()
  (let* ((settings (random-settings))
         (commands (append (random-commands) (random-image-commands settings))))
    (without-wrong-splits
     (list* settings commands
            (loop repeat (between 1 (st::trials "LISPTEX_PDFBACKEND_PAGES" "14"))
                  collect (random-pdf-page commands))))))

(defun without-settings (settings)
  (loop for (name) on settings by #'cddr
        collect (loop for (other value) on settings by #'cddr
                      unless (eq name other) append (list other value))))

(defun simpler-command (command)
  (case (first command)
    (:form (loop for box in (st::simpler-item (second command))
                 collect (list* :form box (cddr command))))
    (:image (simpler-image-command command))))

(defun simpler-pdf-run (run)
  "Forms, objects and images are known by position, so those commands are only simplified in place."
  (destructuring-bind (settings commands &rest pages) run
    (append (loop for fewer in (shorter-lists pages) when fewer collect (list* settings commands
                                                                               fewer))
            (loop for i from 0 for command in commands
                  unless (member (first command) '(:form :object :image))
                    collect (list* settings (append (subseq commands 0 i)
                                                    (nthcdr (1+ i) commands))
                                   pages))
            (loop for simpler in (without-settings settings)
                  collect (without-wrong-splits (list* simpler commands pages)))
            (loop for simpler in (simpler-elements pages #'st::simpler-page)
                  collect (list* settings commands simpler))
            (loop for simpler in (simpler-elements commands #'simpler-command)
                  collect (list* settings simpler pages)))))

(defun pdf-run-agrees-p (run)
  (let ((difference (run-difference run)))
    (or (null difference)
        (progn (setf *difference* (list :run run :difference difference)) nil))))

(p:define-test random-documents-are-those-of-luatex
  (loop with lisptex.nodes.tests::*shrink-seconds* = 30
        repeat (st::trials "LISPTEX_PDFBACKEND_RUNS" "25")
        do (agrees (lambda (runs) (every #'pdf-run-agrees-p runs))
                   (make-instance 'batch-generator :make #'random-pdf-run
                                                   :simplify #'simpler-pdf-run :size 1))))
