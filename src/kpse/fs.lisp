(in-package #:lisptex.kpse)

(declaim (inline kpse-space-p kpse-sep-p dir-sep-p var-char-p))

(defun kpse-space-p (ch)
  (declare (type character ch))
  (or (char= ch #\Space)
      (char= ch #\Tab)
      (char= ch #\Newline)
      (char= ch #\Return)
      (char= ch #\Page)
      (char= ch (code-char 11))))

(defun kpse-sep-p (ch)
  (declare (type character ch))
  (or (char= ch #\:)
      (char= ch #\;)))

(defun dir-sep-p (ch)
  (declare (type character ch))
  (char= ch #\/))

(defun var-char-p (ch)
  (declare (type character ch))
  (let ((code (char-code ch)))
    (declare (type fixnum code))
    (or (<= #.(char-code #\a) code #.(char-code #\z))
        (<= #.(char-code #\A) code #.(char-code #\Z))
        (<= #.(char-code #\0) code #.(char-code #\9))
        (char= ch #\_))))

(defun kpse-absolute-p (filename &optional relative-ok-p)
  (declare (type string filename))
  (let ((len (length filename)))
    (declare (type fixnum len))
    (and (> len 0)
         (or (char= (char filename 0) #\/)
             (and relative-ok-p
                  (char= (char filename 0) #\.)
                  (or (and (> len 1) (char= (char filename 1) #\/))
                      (and (> len 2)
                           (char= (char filename 1) #\.)
                           (char= (char filename 2) #\/))))))))

(defun normalize-path (elt)
  (declare (type string elt))
  (let ((len (length elt)))
    (declare (type fixnum len))
    (if (and (>= len 2)
             (char= (char elt 0) #\/)
             (char= (char elt 1) #\/))
        (let ((i 2))
          (declare (type fixnum i))
          (loop while (and (< i len) (char= (char elt i) #\/))
                do (incf i))
          (concatenate 'string "/" (subseq elt i)))
        elt)))

(defun xbasename (name)
  (declare (type string name))
  (let ((pos (position #\/ name :from-end t)))
    (if pos
        (subseq name (1+ pos))
        name)))

(defun xdirname (name)
  (declare (type string name))
  (let ((loc (length name)))
    (declare (type fixnum loc))
    (loop while (and (> loc 0) (not (char= (char name (1- loc)) #\/)))
          do (decf loc))
    (if (= loc 0)
        "."
        (progn
          (loop while (and (> loc 1) (char= (char name (1- loc)) #\/))
                do (decf loc))
          (subseq name 0 loc)))))

(defun find-suffix (name)
  (declare (type string name))
  (let ((dot (position #\. name :from-end t)))
    (when (and dot (not (position #\/ name :start (1+ dot))))
      (subseq name (1+ dot)))))

(defun remove-suffix (name)
  (declare (type string name))
  (let ((dot (position #\. name :from-end t)))
    (if (and dot (not (position #\/ name :start (1+ dot))))
        (subseq name 0 dot)
        name)))

(defun os-path-for-kpse (kpse path)
  (declare (type kpse-instance kpse)
           (type string path))
  (let ((cwd (%kpse-cwd kpse)))
    (if (or (null cwd) (char= (char path 0) #\/))
        path
        (concatenate 'string (string-right-trim "/" cwd) "/" path))))

(defun same-file-p (path1 path2)
  (declare (type string path1 path2))
  (handler-case
      (let ((s1 (sb-posix:stat path1))
            (s2 (sb-posix:stat path2)))
        (and (= (sb-posix:stat-dev s1) (sb-posix:stat-dev s2))
             (= (sb-posix:stat-ino s1) (sb-posix:stat-ino s2))))
    (sb-posix:syscall-error () nil)))

(defun kpse-readable-file-raw (kpse name)
  (declare (type kpse-instance kpse)
           (type string name))
  (when (zerop (length name))
    (return-from kpse-readable-file-raw nil))
  (let* ((norm (normalize-path name))
         (os-path (os-path-for-kpse kpse norm)))
    (handler-case
        (when (zerop (sb-posix:access os-path sb-posix:r-ok))
          (let ((st (sb-posix:stat os-path)))
            (unless (sb-posix:s-isdir (sb-posix:stat-mode st))
              norm)))
      (sb-posix:syscall-error () nil))))

(defun casefold-readable-file (kpse name)
  (declare (type kpse-instance kpse)
           (type string name))
  (when (zerop (length name))
    (return-from casefold-readable-file nil))
  (let* ((norm (normalize-path name))
         (base (xbasename norm))
         (dir (xdirname norm))
         (os-dir (os-path-for-kpse kpse dir))
         (dp (handler-case (sb-posix:opendir os-dir)
               (sb-posix:syscall-error () nil))))
    (when dp
      (unwind-protect
           (loop for ent = (sb-posix:readdir dp)
                 until (sb-alien:null-alien ent)
                 for dname = (sb-posix:dirent-name ent)
                 when (string-equal dname base)
                   do (let* ((cand (concatenate 'string dir "/" dname))
                             (ok (kpse-readable-file-raw kpse cand)))
                        (when ok
                          (return ok))))
        (sb-posix:closedir dp)))))

(defun dir-links (kpse fn)
  (declare (type kpse-instance kpse)
           (type string fn))
  (let ((table (%kpse-link-table kpse)))
    (multiple-value-bind (cached present-p)
        (gethash fn table)
      (if present-p
          (the fixnum cached)
          (let* ((os-fn (os-path-for-kpse kpse fn))
                 (nlinks
                   (handler-case
                       (if (zerop (sb-posix:access os-fn sb-posix:r-ok))
                           (let ((st (sb-posix:stat os-fn)))
                             (if (sb-posix:s-isdir (sb-posix:stat-mode st))
                                 (the fixnum (sb-posix:stat-nlink st))
                                 -1))
                           -1)
                     (sb-posix:syscall-error () -1))))
            (setf (gethash fn table) nlinks)
            nlinks)))))

(defun kpse-dir-p (kpse fn)
  (declare (type kpse-instance kpse)
           (type string fn))
  (and (plusp (length fn))
       (>= (dir-links kpse fn) 0)))

(defun executable-file-p (path)
  (declare (type string path))
  (handler-case
      (let ((st (sb-posix:stat path)))
        (and (not (sb-posix:s-isdir (sb-posix:stat-mode st)))
             (plusp (logand (sb-posix:stat-mode st) #o111))))
    (sb-posix:syscall-error () nil)))

(defun user-home-directory (username)
  (declare (type string username))
  (handler-case
      (let ((pw (sb-posix:getpwnam username)))
        (when pw
          (sb-posix:passwd-dir pw)))
    (error () nil)))

(defun extract-nix-wrapper-texmfcnf (script-path)
  (declare (type string script-path))
  (handler-case
      (with-open-file (in script-path
                          :direction :input
                          :element-type '(unsigned-byte 8)
                          :if-does-not-exist nil)
        (when in
          (let* ((buf (make-array 4096 :element-type '(unsigned-byte 8)))
                 (n (read-sequence buf in)))
            (when (and (>= n 2)
                       (= (aref buf 0) #.(char-code #\#))
                       (= (aref buf 1) #.(char-code #\!)))
              (let ((text (map 'string #'code-char (subseq buf 0 n)))
                    (marker "TEXMFCNF=${TEXMFCNF-'"))
                (let ((pos (search marker text)))
                  (when pos
                    (let* ((start (+ pos (length marker)))
                           (end (position #\' text :start start)))
                      (when end
                        (subseq text start end))))))))))
    (error () nil)))

(defun split-simple (str sep-pred)
  (declare (type string str)
           (type function sep-pred))
  (let ((len (length str))
        (start 0)
        (acc nil))
    (declare (type fixnum len start))
    (loop for i fixnum from 0 below len
          when (funcall sep-pred (char str i))
            do (push (subseq str start i) acc)
               (setf start (1+ i))
          finally (push (subseq str start len) acc))
    (nreverse acc)))

(defun expand-symlinks-safe (path)
  (declare (type string path))
  (let ((components (remove "" (split-simple path #'dir-sep-p) :test #'string=))
        (acc (if (and (plusp (length path)) (char= (char path 0) #\/))
                 "/"
                 ""))
        (hops 0))
    (declare (type fixnum hops))
    (loop while components
          for comp = (pop components)
          for cur = (cond
                      ((string= acc "") comp)
                      ((string= acc "/") (concatenate 'string "/" comp))
                      (t (concatenate 'string acc "/" comp)))
          do (let ((st (handler-case (sb-posix:lstat cur)
                         (sb-posix:syscall-error () nil))))
               (unless st
                 (return-from expand-symlinks-safe path))
               (if (sb-posix:s-islnk (sb-posix:stat-mode st))
                   (progn
                     (incf hops)
                     (when (> hops 40)
                       (return-from expand-symlinks-safe path))
                     (let ((target (handler-case (sb-posix:readlink cur)
                                     (sb-posix:syscall-error () nil))))
                       (unless target
                         (return-from expand-symlinks-safe path))
                       (if (and (plusp (length target)) (char= (char target 0) #\/))
                           (progn
                             (setf acc "/")
                             (setf components
                                   (append (remove "" (split-simple target #'dir-sep-p)
                                                   :test #'string=)
                                           components)))
                           (let ((parent (xdirname cur)))
                             (setf acc (if (string= parent ".") "" parent))
                             (setf components
                                   (append (remove "" (split-simple target #'dir-sep-p)
                                                   :test #'string=)
                                           components))))))
                   (setf acc cur))))
    (if (string= acc "") "." acc)))

(defun remove-dots (path &optional cwd)
  (declare (type string path))
  (let ((base-cwd (or cwd
                      (namestring (uiop:getcwd))))
        (parts (split-simple path #'dir-sep-p))
        (stack nil))
    (let ((abs-p (and (plusp (length path)) (char= (char path 0) #\/))))
      (unless abs-p
        (dolist (c (remove "" (split-simple (string-right-trim "/" base-cwd) #'dir-sep-p)
                           :test #'string=))
          (push c stack)))
      (dolist (p parts)
        (cond
          ((or (string= p "") (string= p ".")) nil)
          ((string= p "..") (when stack (pop stack)))
          (t (push p stack))))
      (if (null stack)
          "/"
          (format nil "/~{~A~^/~}" (nreverse stack))))))

(defun find-executable-on-path (exe-name path-str)
  (declare (type string exe-name)
           (type (or null string) path-str))
  (when path-str
    (dolist (dir (split-simple path-str #'kpse-sep-p))
      (let* ((d (if (string= dir "") "." dir))
             (cand (concatenate 'string (string-right-trim "/" d) "/" exe-name)))
        (when (executable-file-p cand)
          (return cand))))))

(defun resolve-self-dirs (argv0 &key path-env texlive-root cwd)
  (declare (type string argv0))
  (let* ((found-exe
           (cond
             ((kpse-absolute-p argv0 t) argv0)
             ((find-executable-on-path argv0 path-env))
             ((and texlive-root
                   (let ((c (concatenate 'string
                                         (string-right-trim "/" texlive-root)
                                         "/bin/" argv0)))
                     (and (executable-file-p c) c))))
             ((find-executable-on-path "luatex" path-env))
             ((find-executable-on-path "kpsewhich" path-env))
             (t (concatenate 'string "./" argv0))))
         (wrapper-cnf
           (or (extract-nix-wrapper-texmfcnf found-exe)
               (and texlive-root
                    (extract-nix-wrapper-texmfcnf
                     (concatenate 'string
                                  (string-right-trim "/" texlive-root)
                                  "/bin/kpsewhich")))))
         (unlinked (expand-symlinks-safe found-exe))
         (clean (remove-dots unlinked cwd))
         (selfautoloc (xdirname clean))
         (selfautodir (xdirname selfautoloc))
         (selfautoparent (xdirname selfautodir))
         (selfautograndparent (xdirname selfautoparent)))
    (values selfautoloc selfautodir selfautoparent selfautograndparent wrapper-cnf)))
