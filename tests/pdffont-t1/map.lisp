(in-package :lisptex.pdffont-t1.tests)

(defun parse-quietly (line)
  (collecting-warnings (parse-map-line line)))

(defun entry-summary (entry)
  (and entry
       (list (map-entry-tfm-name entry) (map-entry-ps-name entry) (map-entry-flags entry)
             (map-entry-slant entry) (map-entry-extend entry) (map-entry-encoding entry)
             (map-entry-file entry) (map-entry-format entry)
             (map-entry-included-p entry) (map-entry-subsetted-p entry))))

(p:define-test map-line-fields
  (loop for (line summary) in
        '(("cmr10 CMR10 <cmr10.pfb" ("cmr10" "CMR10" nil 0 1000 nil "cmr10.pfb" :type1 t t))
          ("cmr10 <cmr10.pfb" ("cmr10" nil nil 0 1000 nil "cmr10.pfb" :type1 t t))
          ("cmr10 CMR10 <<cmr10.pfb" ("cmr10" "CMR10" nil 0 1000 nil "cmr10.pfb" :type1 t nil))
          ("cmr10 CMR10 << cmr10.pfb" ("cmr10" "CMR10" nil 0 1000 nil "cmr10.pfb" :type1 t nil))
          ("cmr10 CMR10 < cmr10.pfb" ("cmr10" "CMR10" nil 0 1000 nil "cmr10.pfb" :type1 t t))
          ("cmr10 CMR10 34 <x.ttf" ("cmr10" "CMR10" 34 0 1000 nil "x.ttf" :truetype t t))
          ("cmr10 4 <X.OTF" ("cmr10" nil 4 0 1000 nil "X.OTF" :opentype t t))
          ("a B 8r.enc" ("a" "B" nil 0 1000 "8r.enc" nil :type1 nil nil))
          ("a B \" -.167 SlantFont 0.85 ExtendFont 2ExtendFont Foo ReEncodeFont \" <[8r.enc <b.pfa"
           ("a" "B" nil -167 850 "8r.enc" "b.pfa" :type1 t t))
          ("a B 8rfoo <b.pfb" ("a" "B" nil 0 1000 nil "b.pfb" :type1 t t))
          ("a B 0.5ExtendFont\" <b.pfb" nil)
          ("a B b.pfb" ("a" "B" nil 0 1000 nil nil :type1 nil nil))
          ("a \"2.1 SlantFont\" <b.pfb" nil)
          ("a \"5.1 ExtendFont\" <b.pfb" nil)
          ("a <8r.enc <<b.ttf" nil)
          ("a PidEid=3,1 <b.ttf" ("a" "PidEid=3,1" nil 0 1000 nil "b.ttf" :truetype t t))
          ("a B PidEid=3,1 <b.ttf" nil)
          ("a" nil) ("" nil) ("% a B" nil) ("* a B" nil) ("# a" nil) ("; a" nil))
        do (p:is equal summary (entry-summary (parse-quietly line)) "~s" line)))

(defun test-table (&rest files)
  (make-map-table :reader (lambda (name)
                            (let ((text (second (assoc name files :test #'string=))))
                              (and text (latin1 text))))))

(defun ps-name-of (table name)
  (let ((entry (find-map-entry table name)))
    (and entry (map-entry-ps-name entry))))

(p:define-test map-operations
  (flet ((result (&rest items)
           (let ((table (test-table (list "pdftex.map" (format nil "a A~%b B"))
                                    (list "more.map" (format nil "a A2~%c~aC~%" #\Tab)))))
             (values (collecting-warnings
                       (loop for (item type) in items do (process-map-item table item type))
                       (mapcar (lambda (name) (ps-name-of table name)) '("a" "b" "c")))))))
    (p:is equal '("A" "B" nil) (result))
    (p:is equal '("A" "B" "C") (result '("+more.map" :file)))
    (p:is equal '("A2" "B" "C") (result '("= more.map junk" :file)))
    (p:is equal '(nil "B" nil) (result '("-more.map" :file)))
    (p:is equal '("A2" nil "C") (result '("more.map" :file)))
    (p:is equal '(nil nil nil) (result '("" :file)))
    (p:is equal '("Z" "B" nil) (result '("=a Z" :line)))
    (p:is equal '("A" "B" nil) (result '("+a Z" :line)))
    (p:is equal '(nil nil "Z") (result '(" c Z" :line)))
    (p:is equal '("A" "B" nil) (result '("-a" :line)))
    (p:is equal '(nil "B" nil) (result '("-a X" :line)))))

(p:define-test used-entries-cannot-change
  (let ((table (test-table '("pdftex.map" "a A"))))
    (find-map-entry table "a")
    (multiple-value-bind (value warnings)
        (collecting-warnings (process-map-item table "=a Z" :line) (ps-name-of table "a"))
      (p:is string= "A" value)
      (p:is equal '("(map file): entry for 'a' has been used, replace/delete not allowed")
            warnings))))
