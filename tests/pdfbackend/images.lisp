(in-package :lisptex.pdfbackend.tests)

;;; Image files for the documents. The source of an image is a file name or (kind . spec), the spec
;;; being that of a generator of lisptex-pdfimage/tests; both sides find the file in the directory
;;; of the run.
;;;
;;; Left out is what LuaTeX makes of memory it has not written to or overwrites by mistake: PNG rows
;;; that end within an octet, unless they are copied, and JBIG2 segments of page 0 that refer to
;;; others of that page. An immediate 16-bit image with alpha before the header is left out too:
;;; LuaTeX prepares its samples for one value of imagehicolor and splits them for another.

(defparameter *image-kinds* '((:png "png") (:jpeg "jpg") (:jp2 "jp2") (:jbig2 "jb2") (:pdf "pdf")))

(defun image-octets (source)
  (destructuring-bind (kind . spec) source
    (ecase kind
      (:png (it::serialize-png-spec spec))
      (:jpeg (it::serialize-jpeg-spec spec))
      (:jp2 (it::serialize-jp2-spec spec))
      (:jbig2 (it::serialize-jbig2-spec spec))
      (:pdf (it::build-source-pdf-from-spec spec)))))

(defun image-sources (commands)
  "The different sources in COMMANDS that are not file names."
  (remove-duplicates (loop for command in commands
                           when (and (eq (first command) :image) (consp (second command)))
                             collect (second command))
                     :test #'equalp :from-end t))

(defun image-file-name (source commands)
  (if (stringp source)
      source
      (format nil "image~d.~a" (position source (image-sources commands) :test #'equalp)
              (second (assoc (first source) *image-kinds*)))))

(defun write-image-files (commands directory)
  (dolist (source (image-sources commands))
    (st::write-octets (image-octets source)
                      (merge-pathnames (image-file-name source commands) directory))))

(defun with-size-below (limit spec)
  (append (list :width (1+ (mod (getf spec :width) limit))
                :height (1+ (mod (getf spec :height) limit)))
          spec))

(defun whole-octets-p (spec)
  (zerop (mod (* (getf spec :width) (getf spec :bit-depth)) 8)))

(defun with-whole-octets (spec)
  "SPEC with no sub-octet samples if its rows end within an octet."
  (if (whole-octets-p spec)
      spec
      (it::make-deterministic-png-spec
       :width (getf spec :width) :height (getf spec :height) :color-type (getf spec :color-type)
       :bit-depth 8 :interlace (getf spec :interlace) :filter-modes (getf spec :filter-modes)
       :idat-splits (getf spec :idat-splits) :phys (getf spec :phys) :gama (getf spec :gama)
       :extra-chunks (getf spec :extra-chunks) :trns (and (getf spec :trns) t))))

(defun random-image-source (minor-version)
  (flet ((spec (generator) (check-it:generate generator)))
    (ecase (if (< minor-version 5)
               (pick :png :png :jpeg :pdf)
               (pick :png :png :jpeg :jp2 :jbig2 :pdf :pdf))
      (:png (cons :png (with-whole-octets (spec (check-it:generator (it::png-spec-gen))))))
      (:jpeg (cons :jpeg (with-size-below 300 (spec (check-it:generator (it::jpeg-spec-gen))))))
      (:jp2 (cons :jp2 (with-size-below 300 (spec (check-it:generator (it::jp2-spec-gen))))))
      (:jbig2 (list* :jbig2 :chained-globals nil
                     (spec (check-it:generator (it::jbig2-spec-gen)))))
      (:pdf (cons :pdf (spec (check-it:generator (it::epdf-spec-gen))))))))

(defun page-count (source)
  (if (member (first source) '(:jbig2 :pdf)) (length (getf (rest source) :pages)) 1))

(defun random-image-command (source)
  (list :image source (pick nil nil 3000000) (pick nil nil 2000000) (pick nil nil 500000)
        :page (between 1 (page-count source))
        :pagebox (pick nil nil :media :crop :bleed :trim :art)
        :attributes (pick nil nil "/Interpolate true")
        :immediate (chance 0.2)))

(defun random-image-commands (settings)
  "Commands that sometimes use one file again."
  (let ((sources (loop repeat (random 4)
                       collect (random-image-source (getf settings :minor-version 0)))))
    (loop for source in (append sources (when (and sources (chance 0.4)) (list (first sources))))
          collect (random-image-command source))))

(defun split-wrongly-p (command)
  (destructuring-bind (kind source &rest options) command
    (and (eq kind :image) (consp source) (eq (first source) :png)
         (getf (nthcdr 3 options) :immediate)
         (= (getf (rest source) :bit-depth) 16)
         (member (getf (rest source) :color-type) '(4 6)))))

(defun without-wrong-splits (run)
  "RUN with such images not immediate unless imagehicolor is set."
  (destructuring-bind (settings commands &rest pages) run
    (if (plusp (getf settings :image-hicolor 0))
        run
        (list* settings
               (loop for command in commands
                     collect (if (split-wrongly-p command)
                                 (append (subseq command 0 5)
                                         (list* :immediate nil (nthcdr 5 command)))
                                 command))
               pages))))

(defparameter *simple-images*
  (list (cons :png (it::make-deterministic-png-spec :width 2 :height 2))
        '(:jpeg :width 16 :height 12) '(:jp2 :width 16 :height 12)
        '(:jbig2 :pages ((16 12 2835 2835 nil) (16 12 2835 2835 nil) (16 12 2835 2835 nil)))
        '(:pdf :pages ((:media (0 0 200 100)) (:media (0 0 200 100)) (:media (0 0 200 100))))))

(defun simpler-image-command (command)
  (destructuring-bind (source width height depth &rest options) (rest command)
    (append
     (let ((simple (and (consp source) (assoc (first source) *simple-images*))))
       (when (and simple (not (equalp simple source)))
         (list (list* :image simple width height depth options))))
     (when (or width height depth) (list (list* :image source nil nil nil options)))
     (loop for (name value) on options by #'cddr
           when (and value (not (eq name :page)))
             collect (list* :image source width height depth
                            (loop for (other its-value) on options by #'cddr
                                  unless (eq other name) append (list other its-value)))))))
