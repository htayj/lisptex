(in-package :lisptex.engine.tests)

(defparameter *vertical-dirs* #("TLT" "TRT" "LTL" "RTT"))

(defvar *vertical-warm-ref* nil)
(defvar *vertical-warm-sub* nil)

(defun copy-directory-tree (from to &key link-readonly)
  (let ((root (uiop:native-namestring (uiop:ensure-directory-pathname from)))
        (dest (uiop:ensure-directory-pathname to)))
    (ensure-directories-exist dest)
    (dolist (path (directory (merge-pathnames
                              (make-pathname :name :wild :type :wild
                                             :directory '(:relative :wild-inferiors))
                              (uiop:ensure-directory-pathname from))
                             :resolve-symlinks nil))
      (unless (uiop:directory-pathname-p path)
        (let* ((rel (subseq (uiop:native-namestring path) (length root)))
               (target (merge-pathnames (uiop:parse-unix-namestring rel) dest)))
          (ensure-directories-exist target)
          (if (and link-readonly (not (search "lookup-cache" rel)))
              (handler-case (sb-posix:link path target)
                (sb-posix:syscall-error () (uiop:copy-file path target)))
              (uiop:copy-file path target)))))))

(defun cache-tree-entries (directory)
  (let* ((dir (uiop:ensure-directory-pathname directory))
         (root (uiop:native-namestring dir)))
    (sort (loop for path in (directory
                             (merge-pathnames
                              (make-pathname :name :wild :type :wild
                                             :directory '(:relative :wild-inferiors))
                              dir)
                             :resolve-symlinks nil)
                unless (uiop:directory-pathname-p path)
                  collect (cons (subseq (uiop:native-namestring path) (length root)) path))
          #'string< :key #'car)))

(defun cache-file-content (name path)
  (if (uiop:string-suffix-p name ".gz")
      (harness::tool-text (list "gzip" "-dc" (uiop:native-namestring path)))
      (harness::read-octets path)))

(defun cache-trees-identical-p (left-dir right-dir)
  (let ((left (cache-tree-entries left-dir))
        (right (cache-tree-entries right-dir)))
    (and (equal (mapcar #'car left) (mapcar #'car right))
         (loop for a in left
               for b in right
               for name = (car a)
               for same = (or (search "luaotfload-names." name)
                              (string= (cache-file-content name (cdr a))
                                       (cache-file-content name (cdr b))))
               unless same
                 do (format t "~&cache file differs: ~A~%" name)
               always same))))

(defun compare-with-separate-caches (source &key (format "lualatex") (level 1)
                                              (accept :same-structure) (passes 1)
                                              (timeout 90) ref-cache sub-cache
                                              save-ref-cache save-sub-cache
                                              extra-inputs)
  (let ((fmt (if (stringp format) (harness:find-document-format format) format))
        (env '("TEXMFVAR=cache" "TEXMFCACHE=cache"))
        (jobs '())
        (cache-ok t))
    (harness::call-with-scratch-directory
     (lambda (base)
       (let* ((r0-work (format nil "~A/run0" base))
              (r1-work (format nil "~A/run1" base))
              (r0-cache (format nil "~A/cache" r0-work))
              (r1-cache (format nil "~A/cache" r1-work)))
         (ensure-directories-exist (harness::native r0-cache ""))
         (ensure-directories-exist (harness::native r1-cache ""))
         (when ref-cache (copy-directory-tree ref-cache r0-cache :link-readonly t))
         (when sub-cache (copy-directory-tree sub-cache r1-cache :link-readonly t))
         (unwind-protect
              (let ((j0 (harness::start-job (harness:reference-engine) source r0-work
                                            :level level :format fmt :passes passes
                                            :environment env :timeout timeout
                                            :inputs extra-inputs))
                    (j1 (harness::start-job (harness:subject-engine) source r1-work
                                            :level level :format fmt :passes passes
                                            :environment env :timeout timeout
                                            :inputs extra-inputs)))
                (setf jobs (list j0 j1))
                (let* ((runs (harness::finish-jobs jobs))
                       (comp (harness::compare-runs (first runs) (second runs)
                                                    :level level :accept accept)))
                  (when save-ref-cache (copy-directory-tree r0-cache save-ref-cache))
                  (when save-sub-cache (copy-directory-tree r1-cache save-sub-cache))
                  (when (or (null ref-cache) (null sub-cache))
                    (setf cache-ok (cache-trees-identical-p r0-cache r1-cache)))
                  (values comp cache-ok)))
           (mapc #'harness::abandon-job jobs)))))))

(defparameter *vertical-warm-doc*
  (format nil "~{~A~%~}"
          '("\\documentclass{ltjtarticle}"
            "\\usepackage{luatexja-fontspec}"
            "\\usepackage{luatexja-ruby}"
            "\\usepackage{luatexja-adjust}"
            "\\usepackage{lltjext}"
            "\\setmainjfont[BoldFont=HaranoAjiMincho-Bold.otf,"
            "  TateFont=HaranoAjiMincho-Regular.otf,"
            "  TateFeatures={RawFeature=+vert;+vrt2}]{HaranoAjiMincho-Regular.otf}"
            "\\setsansjfont[BoldFont=HaranoAjiGothic-Medium.otf,"
            "  TateFont=HaranoAjiGothic-Regular.otf,"
            "  TateFeatures={RawFeature=+vert;+vrt2}]{HaranoAjiGothic-Regular.otf}"
            "\\newjfontfamily\\zhsong[BoldFont=FandolSong-Bold.otf,"
            "  TateFont=FandolSong-Regular.otf,"
            "  TateFeatures={JFM=zh_CN/{vert,quanjiao},RawFeature=+vert;+vrt2}]"
            "  {FandolSong-Regular.otf}"
            "\\newjfontfamily\\zhhei[TateFont=FandolHei-Regular.otf,"
            "  TateFeatures={JFM=zh_CN/{vert,kaiming},RawFeature=+vert;+vrt2}]"
            "  {FandolHei-Regular.otf}"
            "\\newjfontfamily\\zhkai[TateFont=FandolKai-Regular.otf,"
            "  TateFeatures={JFM=zh_CN/{vert,banjiao},RawFeature=+vert}]"
            "  {FandolKai-Regular.otf}"
            "\\newjfontfamily\\zhfang[TateFont=FandolFang-Regular.otf,"
            "  TateFeatures={JFM=zh_CN/{vert,quanjiao},RawFeature=+vert}]"
            "  {FandolFang-Regular.otf}"
            "\\begin{document}"
            "{\\Large\\textbf{\\textsf{見出し}}} {\\large 見出し} {\\small 小} {\\footnotesize 脚} {\\scriptsize 添}"
            "日本語\\textbf{太字}\\textsf{ゴシック\\textbf{中太}}\\ruby{漢字}{かんじ}\\rensuji{12}\\texttt{tt}\\textit{it}abc123"
            "{\\zhsong 宋体\\textbf{粗宋}}{\\zhhei 黑体}{\\zhkai 楷体}{\\zhfang 仿宋}"
            "\\hbox{\\yoko 横組\\textbf{太字}\\textsf{ゴシック}{\\zhsong 中文}{\\zhhei 黑}{\\zhkai 楷}{\\zhfang 仿}}"
            "\\end{document}")))

(defun ensure-vertical-warm-caches ()
  (unless (and *vertical-warm-ref* *vertical-warm-sub*)
    (let* ((base (uiop:ensure-directory-pathname
                  (sb-posix:mkdtemp
                   (uiop:native-namestring
                    (merge-pathnames "lisptex-vwarm-XXXXXX" (uiop:temporary-directory))))))
           (ref-dir (merge-pathnames "ref/" base))
           (sub-dir (merge-pathnames "sub/" base)))
      (multiple-value-bind (comp cache-ok)
          (compare-with-separate-caches *vertical-warm-doc*
                                        :format "lualatex" :level 1 :timeout 180
                                        :save-ref-cache ref-dir :save-sub-cache sub-dir)
        (unless (and (harness:clean-p comp) cache-ok)
          (harness:report-comparison comp)
          (error "vertical warm cache initialization diverged (cache-ok=~A)" cache-ok))
        (setf *vertical-warm-ref* ref-dir
              *vertical-warm-sub* sub-dir))))
  (values *vertical-warm-ref* *vertical-warm-sub*))

(defun run-log-text (run)
  (or (cdr (assoc "main.log" (harness:run-files run) :test #'string=)) ""))

(defun verify-cold-and-warm (label source)
  (let* ((base (uiop:ensure-directory-pathname
                (sb-posix:mkdtemp
                 (uiop:native-namestring
                  (merge-pathnames "lisptex-vcw-XXXXXX" (uiop:temporary-directory))))))
         (ref-cache (merge-pathnames "ref-cache/" base))
         (sub-cache (merge-pathnames "sub-cache/" base)))
    (unwind-protect
         (progn
           (multiple-value-bind (cold cache-ok)
               (compare-with-separate-caches source :format "lualatex" :level 3 :accept :identical
                                             :passes 1 :timeout 180
                                             :save-ref-cache ref-cache :save-sub-cache sub-cache)
             (unless (and (harness:clean-p cold) cache-ok)
               (format t "~&--- ~A (cold)~%" label)
               (harness:report-comparison cold))
             (true (harness:clean-p cold) "~A cold clean" label)
             (true cache-ok "~A cold cache files identical" label)
             (is = 0 (harness:run-code (harness:comparison-reference cold)) "~A cold ref exit 0" label)
             (true (search "(save cache:" (run-log-text (harness:comparison-reference cold)))
                   "~A cold ref saved cache" label)
             (true (search "(save cache:" (run-log-text (harness:comparison-subject cold)))
                   "~A cold sub saved cache" label))
           (multiple-value-bind (warm cache-ok)
               (compare-with-separate-caches source :format "lualatex" :level 3 :accept :identical
                                             :passes 1 :timeout 120
                                             :ref-cache ref-cache :sub-cache sub-cache)
             (unless (harness:clean-p warm)
               (format t "~&--- ~A (warm)~%" label)
               (harness:report-comparison warm))
             (true (harness:clean-p warm) "~A warm clean" label)
             (true cache-ok "~A warm ok" label)
             (is = 0 (harness:run-code (harness:comparison-reference warm)) "~A warm ref exit 0" label)
             (true (search "(load cache:" (run-log-text (harness:comparison-reference warm)))
                   "~A warm ref loaded cache" label)
             (true (search "(load cache:" (run-log-text (harness:comparison-subject warm)))
                   "~A warm sub loaded cache" label)
             (false (search "(save cache:" (run-log-text (harness:comparison-reference warm)))
                    "~A warm ref did not re-save cache" label)
             (false (search "(save cache:" (run-log-text (harness:comparison-subject warm)))
                    "~A warm sub did not re-save cache" label)))
      (uiop:delete-directory-tree base :validate t))))

(define-test vertical-cache-cold-and-warm
  (if (and (selected-p "VERTICAL-CACHE-COLD-AND-WARM") (engines-available-p) (latex-format-ready-p "lualatex"))
      (progn
        (verify-cold-and-warm
         "ltjtarticle"
         (format nil "~{~A~%~}"
                 '("\\documentclass{ltjtarticle}"
                   "\\usepackage[haranoaji]{luatexja-preset}"
                   "\\usepackage{luatexja-ruby}"
                   "\\usepackage{luatexja-adjust}"
                   "\\usepackage{lltjext}"
                   "\\ltjenableadjust[lineend=extended,priority=true]"
                   "\\begin{document}"
                   "\\section{縦組キャッシュ検証}"
                   "これは\\ruby{縦|組}{たて|ぐみ}と\\rensuji{2026}年、「括弧」と\\hbox{\\yoko 横組123}です。"
                   "\\end{document}")))
        (verify-cold-and-warm
         "jlreq-tate"
         (format nil "~{~A~%~}"
                 '("\\documentclass[tate,hanging_punctuation]{jlreq}"
                   "\\usepackage[haranoaji]{luatexja-preset}"
                   "\\begin{document}"
                   "あ。\\tatechuyoko{2026}年\\warichu{割注確認}。"
                   "\\begin{table}[tb]\\caption{表}\\begin{tabular}{ll}甲 & 乙 \\\\ \\end{tabular}\\end{table}"
                   "\\end{document}")))
        (verify-cold-and-warm
         "ctexart-fandol"
         (format nil "~{~A~%~}"
                 '("\\documentclass{ctexart}"
                   "\\tfont\\zhvt={file:FandolSong-Regular.otf:jfm=zh_CN/{vert,quanjiao};+vert;+vrt2} at 10pt"
                   "\\begin{document}"
                   "默认全角：「引号」、《书名号》，句号。"
                   "\\fbox{\\vbox{\\hsize=4cm\\tate\\zhvt 床前明月光，疑是地上霜。「竖排」}}"
                   "\\end{document}")))
        (dolist (punct '("quanjiao" "kaiming" "banjiao" "plain"))
          (sb-ext:gc :full t)
          (multiple-value-bind (ref-cache sub-cache) (ensure-vertical-warm-caches)
            (let* ((doc (format nil "\\documentclass[punct=~A]{ctexart}~%\\begin{document}~%~
                                     标点风格（~A）：「引号」、《书名号》，逗号。句号！~%\\end{document}~%"
                                punct punct))
                   (comp (compare-with-separate-caches doc :format "lualatex" :level 3
                                                       :accept :identical :timeout 120
                                                       :ref-cache ref-cache :sub-cache sub-cache)))
              (unless (harness:clean-p comp)
                (format t "~&--- ctexart punct=~A~%" punct)
                (harness:report-comparison comp))
              (true (harness:clean-p comp) "ctexart punct=~A" punct)
              (is = 0 (harness:run-code (harness:comparison-reference comp))
                  "ctexart punct=~A exit 0" punct)))))
      (skip "luatex or build/lisptex is not available, or lualatex format was not dumped")))

;;; Generated family VERTICAL-TEXT: random direction nesting and random luatexja content.

(defun vdir (n)
  (pick *vertical-dirs* n))

(defparameter *jp-phrases*
  #("春の海ひねもすのたり。"
    "「括弧」と『二重括弧』、（丸括弧）、【隅付き括弧】。"
    "小さな仮名「ぁぃぅぇぉっゃゅょ」と——ダッシュ、……リーダー。"
    "吾輩は猫である。名前はまだ無い。どこで生れたかとんと見当がつかぬ。"
    "祇園精舎の鐘の声、諸行無常の響きあり。沙羅双樹の花の色。"
    "欧文 LuaLaTeX と数字 2026、および記号 !? の混植確認です。"
    "禁則処理の確認：「行頭禁則」や、句読点。閉じ括弧」が続きます。"))

(defparameter *zh-phrases*
  #("床前明月光，疑是地上霜。举头望明月，低头思故乡。"
    "「引号」、《书名号》、（括号）、顿号、逗号，句号。感叹号！"
    "春江潮水连海平，海上明月共潮生。数字2026与English混排。"
    "日照香炉生紫烟，遥看瀑布挂前川。——破折号与……省略号。"))

(defparameter *jp-rubies*
  #("\\ruby{日|本|語}{に|ほん|ご}"
    "\\ruby{縦|組}{たて|ぐみ}"
    "\\ruby{漢|字}{かん|じ}"
    "\\ruby{東京}{とうきょう}"
    "\\ruby{組|版}{くみ|はん}"))

(defparameter *px-rubies*
  #("\\ruby[m]{日本語}{に|ほん|ご}"
    "\\ruby[g]{漢字}{かんじ}"
    "\\ruby[j]{熟語}{じゅく|ご}"
    "\\truby[g]{東京}{とうきょう}{Tokyo}"
    "\\aruby[g]{組版}{type}"
    "\\kenten{強調}"))

(defun random-nested-dir-box (atom depth &optional (content-fn nil))
  (destructuring-bind (i a b) atom
    (let* ((d (vdir (+ i depth)))
           (kind (pick #("hbox" "vbox" "vtop") (+ a depth)))
           (shift (if (string= kind "hbox")
                      (pick #("" "\\raise2pt" "\\lower2pt" "") b)
                      ""))
           (inner (if (<= depth 0)
                      (if content-fn
                          (funcall content-fn i a b)
                          (format nil "d~D ~A" (mod a 10) d))
                      (let ((c1 (random-nested-dir-box (list (+ i 3) (+ a 5) (+ b 7))
                                                       (1- depth) content-fn))
                            (c2 (random-nested-dir-box (list (+ i 11) (+ a 13) (+ b 17))
                                                       (1- depth) content-fn)))
                        (if (string= kind "hbox")
                            (format nil "~A\\kern2pt ~A" c1 c2)
                            (format nil "\\hbox dir ~A{~A}\\hbox dir ~A{~A}"
                                    (vdir (+ a 1)) c1 (vdir (+ b 2)) c2))))))
      (if (string= kind "hbox")
          (format nil "~A\\hbox dir ~A{~A}" shift d inner)
          (format nil "\\~A dir ~A{\\hsize=~Dpt ~A}" kind d (+ 45 (mod a 40)) inner)))))

(defun render-engine-dir-item (atom pdf-p)
  (destructuring-bind (i a b) atom
    (let ((d (vdir i))
          (d2 (vdir (+ a 1))))
      (case (mod (+ i a) (if pdf-p 9 8))
        (0 (format nil "\\noindent ~A: ~A\\par"
                   d (random-nested-dir-box atom (1+ (mod b 2)))))
        (1 (format nil "\\setbox0=\\vbox dir ~A{\\hsize=~Dpt ~A}\\boxdir0=~A \\noindent\\copy0\\kern3pt\\box0\\par"
                   d (+ 40 (mod a 50))
                   (format nil "\\hbox dir ~A{A~D}\\moveright ~Dpt\\hbox dir ~A{B~D}"
                           d (mod a 10) (mod b 6) d2 (mod b 10))
                   d2))
        (2 (format nil "\\noindent \\vrule width ~Dpt height ~Dpt depth ~Dpt\\kern2pt ~A\\hskip ~Dpt\\par"
                   (1+ (mod a 6)) (+ 4 (mod b 7)) (mod a 3)
                   (pick #("\\leaders\\hrule height 1pt"
                           "\\cleaders\\hbox{*}"
                           "\\xleaders\\hbox dir TRT{x}"
                           "\\gleaders\\hbox dir RTT{g}")
                         (+ i b))
                   (+ 16 (mod a 24))))
        (3 (format nil "\\hrule height 1pt width ~Dpt\\vskip 2pt \\vbox to ~Dpt{\\hsize=36pt \\hbox{t}\\leaders\\vbox{\\hbox{.}}\\vfill\\hbox{b}}\\par"
                   (+ 30 (mod a 50)) (+ 22 (mod b 20))))
        (4 (format nil "\\mathdir ~A \\noindent $a^~D + b_~D = {x+1 \\over y+2} + \\mathaccent\"7016 x + \\radical\"270370{x+y}$\\par"
                   d (1+ (mod a 3)) (1+ (mod b 3))))
        (5 (format nil "\\mathdir ~A $$a + b = \\left({1\\over ~D}\\right) ~A(~D)$$"
                   d (+ 2 (mod a 4)) (if (evenp b) "\\eqno" "\\leqno") (1+ (mod i 9))))
        (6 (format nil "\\halign{#\\hfil&\\quad#\\hfil\\cr c~D&d~D\\cr\\noalign{\\hrule}e&\\span\\omit s~D\\hfil\\cr}"
                   (mod a 10) (mod b 10) (mod i 10)))
        (7 (format nil "\\hbox{\\valign{#\\vfil&\\kern3pt#\\vfil\\cr \\hbox{v~D}&\\hbox{w~D}\\cr\\noalign{\\vrule}\\hbox{x}&\\hbox{y}\\cr}}\\par"
                   (mod a 10) (mod b 10)))
        (t (format nil "\\setbox0=\\hbox dir ~A{F~D}\\saveboxresource 0 \\noindent\\useboxresource\\lastsavedboxresourceindex\\kern2pt ~
                        \\pdfextension dest name {d~D-~D} xyz ~
                        \\pdfextension startlink attr{/Border[0 0 1]} goto name {d~D-~D} ~
                        link ~A text \\pdfextension endlink ~
                        \\pdfextension annot{/Subtype /Text /Contents (n~D)}\\par"
                   d (mod a 10) i a i a d (mod b 10)))))))

(defun render-engine-dir-program (seed-a seed-b atoms)
  (let* ((pdf-p (oddp seed-a))
         (d (vdir seed-a))
         (d2 (vdir (+ seed-a seed-b 1)))
         (lines
           (append
            (list "\\catcode`\\{=1 \\catcode`\\}=2 \\catcode`\\#=6 \\catcode`\\&=4 \\catcode`\\$=3 \\catcode`\\^=7 \\catcode`\\_=8"
                  "\\directlua{tex.enableprimitives('', tex.extraprimitives())}"
                  (if pdf-p
                      "\\outputmode=1 \\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0"
                      "\\outputmode=0")
                  "\\def\\hfil{\\hskip 0pt plus 1fil }\\def\\vfil{\\vskip 0pt plus 1fil }\\def\\vfill{\\vskip 0pt plus 1fill }"
                  "\\def\\quad{\\hskip 10pt }\\def\\eject{\\penalty-10000 }"
                  "\\font\\tenrm=cmr10 \\font\\sevenrm=cmr7 \\font\\fiverm=cmr5"
                  "\\font\\teni=cmmi10 \\font\\seveni=cmmi7 \\font\\fivei=cmmi5"
                  "\\font\\tensy=cmsy10 \\font\\sevensy=cmsy7 \\font\\fivesy=cmsy5 \\font\\tenex=cmex10"
                  "\\textfont0=\\tenrm \\scriptfont0=\\sevenrm \\scriptscriptfont0=\\fiverm"
                  "\\textfont1=\\teni \\scriptfont1=\\seveni \\scriptscriptfont1=\\fivei"
                  "\\textfont2=\\tensy \\scriptfont2=\\sevensy \\scriptscriptfont2=\\fivesy"
                  "\\textfont3=\\tenex \\scriptfont3=\\tenex \\scriptscriptfont3=\\tenex"
                  "\\mathcode`a=\"7161 \\mathcode`b=\"7162 \\mathcode`x=\"7178 \\mathcode`y=\"7179"
                  "\\mathcode`+=\"202B \\mathcode`==\"303D \\mathcode`1=\"7031 \\mathcode`2=\"7032"
                  "\\delcode`(=\"028300 \\delcode`)=\"029301"
                  (format nil "\\tenrm \\baselineskip=13pt \\hsize=~Dpt \\vsize=~Dpt \\pagewidth=240pt \\pageheight=240pt"
                          (+ 120 (mod seed-b 60)) (+ 120 (mod seed-a 60)))
                  (format nil "\\pagedir ~A \\bodydir ~A \\pardir ~A \\textdir ~A \\mathdir ~A"
                          d d d d d))
            (loop for atom in atoms collect (render-engine-dir-item atom pdf-p))
            (list (format nil "\\vfill\\eject\\pagedir ~A \\bodydir ~A \\pardir ~A \\textdir ~A"
                          d2 d2 d2 d2)
                  (render-engine-dir-item (first atoms) pdf-p)
                  "\\vfill\\eject\\end"))))
    (format nil "%% vertical-mode: ini~%~{~A~%~}" lines)))

(defun luatexja-dir-box (atom kind-set)
  (destructuring-bind (i a b) atom
    (let ((dir-cmd (pick kind-set i))
          (phrase (pick *jp-phrases* a))
          (inner-dir (vdir b)))
      (format nil "\\fbox{\\vbox{\\hsize=~Dmm~A ~A \\hbox dir ~A{dir-~A ~D}}}"
              (+ 28 (mod a 24)) dir-cmd phrase inner-dir inner-dir (mod b 100)))))

(defun render-ltjt-item (atom)
  (destructuring-bind (i a b) atom
    (case (mod (+ i a) 8)
      (0 (format nil "~A ~A \\rensuji{~D}年。"
                 (pick *jp-phrases* i) (pick *jp-rubies* a) (+ 10 (mod b 90))))
      (1 (format nil "~A\\footnote{脚注~D：\\rensuji{~D}とABC。}"
                 (pick *jp-phrases* a) (mod i 10) (+ 10 (mod b 80))))
      (2 (format nil "\\noindent ~A\\quad ~A\\par"
                 (luatexja-dir-box atom #("\\yoko" "\\dtou" "\\tate"))
                 (luatexja-dir-box (list (+ i 1) (+ a 2) (+ b 3)) #("\\dtou" "\\yoko"))))
      (3 (format nil "\\begin{minipage}<~A>{~Dmm}~A ~A \\rensuji{~D}\\end{minipage}\\par"
                 (pick #("y" "d" "t") i) (+ 32 (mod a 25))
                 (pick #("\\yoko" "\\dtou" "\\tate") i)
                 (pick *jp-phrases* b) (1+ (mod a 99))))
      (4 (format nil "\\begin{tabular}<~A>{ll}項目~D & \\rensuji{~D} \\\\ 値 & ~A \\\\ \\end{tabular}\\par"
                 (pick #("y" "t") a) (mod i 10) (1+ (mod b 99)) (pick *jp-rubies* b)))
      (5 (format nil "\\noindent ~A\\par"
                 (random-nested-dir-box atom 1 (lambda (x y z)
                                                 (declare (ignore z))
                                                 (format nil "~A ~D" (if (evenp x) "漢字" "ABC") (mod y 10))))))
      (6 (format nil "数式 $a^~D + b_~D = \\frac{~D}{~D}$ と~A"
                 (1+ (mod a 3)) (1+ (mod b 3)) (1+ (mod i 5)) (+ 2 (mod a 4)) (pick *jp-phrases* b)))
      (t (format nil "\\begin{table}[tb]\\centering\\caption{表~D}\\begin{tabular}<y>{ll}甲 & ~D \\\\ 乙 & 縦組 \\\\ \\end{tabular}\\end{table}"
                 (mod i 20) (mod a 100))))))

(defun render-ltjt-program (seed-a seed-b atoms)
  (let* ((twocol (zerop (mod seed-a 3)))
         (adjust-opts (pick #("lineend=extended,priority=true,profile=true"
                              "lineend=true,priority=true"
                              "lineend=extended"
                              "priority=true")
                            seed-b))
         (lines
           (append
            (list (if twocol "\\documentclass[twocolumn]{ltjtarticle}" "\\documentclass{ltjtarticle}")
                  "\\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0"
                  "\\usepackage[haranoaji]{luatexja-preset}"
                  "\\usepackage{luatexja-ruby}"
                  "\\usepackage{luatexja-adjust}"
                  "\\usepackage{lltjext}"
                  (format nil "\\ltjenableadjust[~A]" adjust-opts)
                  (if (evenp seed-b)
                      "\\ltjsetparameter{prebreakpenalty={`、,10000},prebreakpenalty={`。,10000},postbreakpenalty={`「,10000}}"
                      "\\ltjsetparameter{prebreakpenalty={`」,10000}}")
                  "\\begin{document}"
                  (format nil "\\section{縦組試験~D}" (mod seed-a 50)))
            (loop for atom in atoms collect (render-ltjt-item atom) collect "")
            (list "\\end{document}"))))
    (format nil "%% vertical-mode: lualatex~%~{~A~%~}" lines)))

(defun render-ltjs-item (atom)
  (destructuring-bind (i a b) atom
    (case (mod (+ i a) 6)
      (0 (format nil "~A ~A \\textbf{太字} \\textsf{ゴシック}。"
                 (pick *jp-phrases* i) (pick *jp-rubies* a)))
      (1 (format nil "\\noindent ~A\\quad ~A\\par"
                 (luatexja-dir-box atom #("\\tate" "\\dtou"))
                 (luatexja-dir-box (list (+ i 2) (+ a 3) (+ b 5)) #("\\yoko" "\\tate"))))
      (2 (format nil "\\begin{minipage}<~A>{~Dmm}~A ~A \\rensuji{~D}\\end{minipage}\\par"
                 (pick #("t" "d" "y") i) (+ 34 (mod a 24))
                 (pick #("\\tate" "\\dtou" "\\yoko") i)
                 (pick *jp-phrases* b) (+ 10 (mod a 89))))
      (3 (format nil "\\noindent\\fbox{\\vbox{\\hsize=40mm\\tate\\zhsong ~A \\hbox{\\yoko ~D}}}\\par"
                 (pick *zh-phrases* a) (+ 2000 (mod b 30))))
      (4 (format nil "\\noindent ~A\\par"
                 (random-nested-dir-box atom 1 (lambda (x y z)
                                                 (declare (ignore z))
                                                 (format nil "~A ~D" (if (evenp x) "日本語" "XYZ") (mod y 10))))))
      (t (format nil "~A\\footnote{横組脚注~D：\\hbox{\\tate 縦組注}。}"
                 (pick *jp-phrases* b) (mod i 10))))))

(defun render-ltjs-program (seed-a seed-b atoms)
  (let ((lines
          (append
           (list "\\documentclass{ltjsarticle}"
                 "\\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0"
                 "\\usepackage{luatexja-fontspec}"
                 "\\usepackage{luatexja-ruby}"
                 "\\usepackage{luatexja-adjust}"
                 "\\usepackage{lltjext}"
                 "\\setmainjfont[BoldFont=HaranoAjiMincho-Bold.otf,TateFont=HaranoAjiMincho-Regular.otf,TateFeatures={RawFeature=+vert;+vrt2}]{HaranoAjiMincho-Regular.otf}"
                 "\\setsansjfont[TateFont=HaranoAjiGothic-Regular.otf,TateFeatures={RawFeature=+vert;+vrt2}]{HaranoAjiGothic-Regular.otf}"
                 "\\newjfontfamily\\zhsong[TateFont=FandolSong-Regular.otf,TateFeatures={JFM=zh_CN/{vert,quanjiao},RawFeature=+vert;+vrt2}]{FandolSong-Regular.otf}"
                 (if (evenp seed-b) "\\ltjenableadjust[lineend=extended,priority=true]" "")
                 "\\begin{document}"
                 (format nil "\\section{横縦混在~D}" (mod seed-a 50)))
           (loop for atom in atoms collect (render-ltjs-item atom) collect "")
           (list "\\end{document}"))))
    (format nil "%% vertical-mode: lualatex~%~{~A~%~}" lines)))

(defun render-jlreq-item (atom)
  (destructuring-bind (i a b) atom
    (case (mod (+ i a) 6)
      (0 (format nil "~A \\tatechuyoko{~D}年\\warichu{割注~Dを確認します。}"
                 (pick *jp-phrases* i) (+ 10 (mod a 89)) (mod b 10)))
      (1 (format nil "\\jidori{~D\\zw}{字取り}と~A\\ruby{日本}{にほん}。"
                 (+ 4 (mod a 4)) (pick *jp-phrases* b)))
      (2 (format nil "~A\\footnote{jlreq脚注~D：\\tatechuyoko{~D}。}"
                 (pick *jp-phrases* a) (mod i 10) (1+ (mod b 99))))
      (3 (format nil "\\begin{table}[tb]\\centering\\caption{表~D}\\begin{tabular}{ll}種別 & \\tatechuyoko{~D}日 \\\\ 備考 & 縦組 \\\\ \\end{tabular}\\end{table}"
                 (mod i 20) (1+ (mod a 28))))
      (4 (format nil "\\noindent ~A\\par"
                 (random-nested-dir-box atom 1 (lambda (x y z)
                                                 (declare (ignore z))
                                                 (format nil "~A~D" (if (evenp x) "縦" "AB") (mod y 10))))))
      (t (format nil "\\noindent\\fbox{\\vbox{\\hsize=36mm\\yoko 横入子~DとABC}}\\quad\\fbox{\\vbox{\\hsize=36mm\\dtou 下上入子~D}}\\par"
                 (mod a 10) (mod b 10))))))

(defun render-jlreq-program (seed-a seed-b atoms)
  (let* ((opts (pick #("tate" "tate,hanging_punctuation" "tate,twocolumn"
                       "tate,twocolumn,hanging_punctuation")
                     seed-a))
         (lines
           (append
            (list (format nil "\\documentclass[~A]{jlreq}" opts)
                  "\\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0"
                  "\\usepackage[haranoaji]{luatexja-preset}"
                  "\\usepackage{luatexja-ruby}"
                  "\\begin{document}"
                  (format nil "\\section{jlreq試験~D}" (mod seed-b 50)))
            (loop for atom in atoms collect (render-jlreq-item atom) collect "")
            (list "\\end{document}"))))
    (format nil "%% vertical-mode: lualatex~%~{~A~%~}" lines)))

(defun render-ctex-or-bxjs-program (seed-a seed-b atoms)
  (if (evenp seed-a)
      (let* ((punct (pick #("quanjiao" "kaiming" "banjiao" "plain") seed-b))
             (vt-style (pick #("quanjiao" "kaiming" "banjiao") (+ seed-a seed-b)))
             (lines
               (append
                (list (format nil "\\documentclass[fontset=fandol,punct=~A]{ctexart}" punct)
                      "\\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0"
                      (format nil "\\tfont\\zhvt={file:FandolSong-Regular.otf:jfm=zh_CN/{vert,~A};+vert;+vrt2} at 10pt"
                              vt-style)
                      "\\tfont\\zhvth={file:FandolHei-Regular.otf:jfm=zh_CN/{vert,kaiming};+vert;+vrt2} at 10pt"
                      "\\begin{document}"
                      (format nil "\\section{中文测试~D}" (mod seed-a 50)))
                (loop for atom in atoms
                      for (i a b) = atom
                      collect (case (mod (+ i a) 4)
                                (0 (format nil "~A {\\heiti 黑体} {\\kaishu 楷体} {\\fangsong 仿宋}。"
                                           (pick *zh-phrases* i)))
                                (1 (format nil "\\noindent\\fbox{\\vbox{\\hsize=~Dmm\\tate\\zhvt {\\zhvth 竖排}\\par ~A \\hbox{\\yoko ~D}}}\\par"
                                           (+ 34 (mod a 24)) (pick *zh-phrases* b) (+ 2000 (mod a 30))))
                                (2 (format nil "\\noindent\\fbox{\\vbox{\\hsize=36mm\\dtou\\zhvt ~A}}\\par"
                                           (pick *zh-phrases* a)))
                                (t (format nil "\\noindent ~A\\footnote{中文脚注~D。}\\par"
                                           (random-nested-dir-box atom 1
                                                                  (lambda (x y z)
                                                                    (declare (ignore z))
                                                                    (format nil "~A~D" (if (evenp x) "中文" "EN") (mod y 10))))
                                           (mod b 10))))
                      collect "")
                (list "\\end{document}"))))
        (format nil "%% vertical-mode: lualatex~%~{~A~%~}" lines))
      (let ((lines
              (append
               (list "\\documentclass[lualatex,ja=standard]{bxjsarticle}"
                     "\\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0"
                     "\\usepackage[haranoaji]{luatexja-preset}"
                     "\\usepackage{pxrubrica}"
                     "\\usepackage{lltjext}"
                     "\\begin{document}"
                     (format nil "\\section{bxjs試験~D}" (mod seed-b 50)))
               (loop for atom in atoms
                     for (i a b) = atom
                     collect (case (mod (+ i a) 4)
                               (0 (format nil "~A ~A ~A。"
                                          (pick *jp-phrases* i) (pick *px-rubies* a) (pick *px-rubies* b)))
                               (1 (format nil "\\begin{minipage}<t>{~Dmm}\\tate ~A ~A \\rensuji{~D}\\end{minipage}\\par"
                                          (+ 36 (mod a 22)) (pick *jp-phrases* b) (pick *px-rubies* i) (1+ (mod b 99))))
                               (2 (format nil "\\begin{minipage}<d>{38mm}\\dtou ~A ~A\\end{minipage}\\par"
                                          (pick *jp-phrases* a) (pick *px-rubies* b)))
                               (t (format nil "\\noindent ~A\\footnote{bxjs脚注~D。}\\par"
                                          (random-nested-dir-box atom 1
                                                                 (lambda (x y z)
                                                                   (declare (ignore z))
                                                                   (format nil "~A~D" (if (evenp x) "仮名" "OK") (mod y 10))))
                                          (mod i 10))))
                     collect "")
               (list "\\end{document}"))))
        (format nil "%% vertical-mode: lualatex~%~{~A~%~}" lines))))

(def-generator vertical-spec ()
  (generator (tuple (integer 0 5)
                    (integer 0 999)
                    (integer 0 999)
                    (list (builder-atom) :min-length 1 :max-length 5))))

(defun render-vertical-text (spec)
  (destructuring-bind (mode seed-a seed-b atoms) spec
    (ecase mode
      ((0 1) (render-engine-dir-program seed-a seed-b atoms))
      (2 (render-ltjt-program seed-a seed-b atoms))
      (3 (render-ltjs-program seed-a seed-b atoms))
      (4 (render-jlreq-program seed-a seed-b atoms))
      (5 (render-ctex-or-bxjs-program seed-a seed-b atoms)))))

(defun vertical-text-verdict (source)
  (if (uiop:string-prefix-p "%% vertical-mode: ini" source)
      (verdict source)
      (progn
        (sb-ext:gc :full t)
        (multiple-value-bind (ref-cache sub-cache) (ensure-vertical-warm-caches)
          (let* ((comp (compare-with-separate-caches
                        source :format "lualatex" :level 1 :passes 1
                        :timeout (max 90 *program-timeout*)
                        :ref-cache ref-cache :sub-cache sub-cache
                        :extra-inputs (list (cons "luaotfload.conf" *otf-configuration*))))
                 (ref (harness:comparison-reference comp))
                 (sub (harness:comparison-subject comp)))
            (values (cond ((eq :timeout (harness:run-status ref)) :timed-out)
                          ((and (eq :signaled (harness:run-status ref))
                                (or (eq :signaled (harness:run-status sub))
                                    (and (eq :exited (harness:run-status sub))
                                         (not (eql 0 (harness:run-code sub))))))
                           :crashed)
                          ((and (harness:clean-p comp) (same-opaque-files-p comp)) :agreed)
                          (t :diverged))
                    comp))))))

(define-test vertical-text
  :parent parity
  (cond ((and *only-families*
              (not (member "VERTICAL-TEXT" *only-families* :test #'string=)))
         (skip "not among LISPTEX_ENGINE_FAMILIES"))
        ((and (engines-available-p) (latex-format-ready-p "lualatex"))
         (is = 0 (tally-diverged
                  (check-generated 'vertical-text
                                   (generator (vertical-spec))
                                   #'render-vertical-text
                                   #'vertical-text-verdict))))
        (t (skip "luatex or build/lisptex is not available, or lualatex format was not dumped"))))
