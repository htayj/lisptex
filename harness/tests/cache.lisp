(in-package :lisptex.harness.tests)

(define-test cache :parent harness)

(defun call-with-cache (function)
  (lisptex.harness::call-with-scratch-directory
   (lambda (directory)
     (let ((*cache-directory* (concatenate 'string directory "/cache")))
       (funcall function directory)))))

(defun counting-engine (log)
  "A reference that notes in the file LOG that it ran."
  (make-engine :name "reference"
               :command (list "sh" "-c"
                              (format nil "echo run >> ~A; echo out; cat main.tex > main.aux; mkdir sub; echo x > sub/f; exit 3" log))))

(defun lines-of (path)
  (if (uiop:file-exists-p path) (length (uiop:read-file-lines path)) 0))

(define-test a-cached-run-is-the-run
  :parent cache
  (call-with-cache
   (lambda (directory)
     (let ((log (concatenate 'string directory "/log")))
       (flet ((run (source cache &rest options)
                (apply #'run-engine (counting-engine log) source :cache cache options)))
         (let ((fresh (run "a" :use))
               (cached (run "a" :use)))
           (is = 1 (lines-of log))
           (is = 3 (run-code cached))
           (is equal (run-terminal fresh) (run-terminal cached))
           (is equal (run-files fresh) (run-files cached))
           (is equal (run-directory fresh) (run-directory cached)))
         (run "b" :use)
         (is = 2 (lines-of log))
         (run "a" :use :stdin "x")
         (is = 3 (lines-of log))
         (run "a" :refresh)
         (is = 4 (lines-of log))
         (run "a" nil)
         (is = 5 (lines-of log)))))))

(define-test a-damaged-entry-counts-as-missing
  :parent cache
  (call-with-cache
   (lambda (directory)
     (let* ((log (concatenate 'string directory "/log"))
            (engine (counting-engine log)))
       (run-engine engine "a" :cache :use)
       (dolist (path (directory (concatenate 'string *cache-directory* "/*/files/main.aux")))
         (with-open-file (stream path :direction :output :if-exists :supersede)
           (write-string "damaged entry" stream)))
       (is equal "a" (cdr (assoc "main.aux" (run-files (run-engine engine "a" :cache :use))
                                 :test #'string=)))
       (is = 2 (lines-of log))))))

(define-test the-cache-stays-within-its-limit
  :parent cache
  (call-with-cache
   (lambda (directory)
     (let ((engine (counting-engine (concatenate 'string directory "/log")))
           (*cache-limit* 5000))
       (dotimes (i 8)
         (run-engine engine (format nil "~D~A" i (make-string 1000 :initial-element #\x)) :cache :use))
       (let ((entries (lisptex.harness::cache-entries)))
         (true (<= 1 (length entries) 4))
         (true (<= (reduce #'+ entries :key #'third) 5000)))))))

(define-test concurrent-runs-share-the-cache
  :parent cache
  (call-with-cache
   (lambda (directory)
     (let* ((engine (counting-engine (concatenate 'string directory "/log")))
            (cache *cache-directory*)
            (threads (loop repeat 4
                           collect (sb-thread:make-thread
                                    (lambda ()
                                      (let ((*cache-directory* cache)
                                            (*cache-limit* 3000))
                                        (loop for i below 12
                                              for source = (format nil "~D" (mod i 3))
                                              always (equal source
                                                            (cdr (assoc "main.aux"
                                                                        (run-files (run-engine engine source :cache :use))
                                                                        :test #'string=))))))))))
       (true (every #'sb-thread:join-thread threads))
       (is equal '() (directory (concatenate 'string cache "/new-*/")))
       (is equal '() (directory (concatenate 'string cache "/old-*/")))))))

(define-test passes-stop-when-the-auxiliary-files-are-stable
  :parent cache
  (flet ((passes (script &optional (limit 5))
           (run-passes (run-engine (make-engine :name "sh" :command (list "sh" "-c" script)) ""
                                   :passes limit))))
    (is = 1 (passes "echo $$ > main.log"))
    (is = 2 (passes "echo a > main.aux"))
    (is = 3 (passes "test -f main.toc && echo b > main.lot; echo a > main.toc"))
    (is = 4 (passes "date +%N > main.aux" 4))
    (is = 1 (passes "date +%N > main.aux; exit 1"))))
