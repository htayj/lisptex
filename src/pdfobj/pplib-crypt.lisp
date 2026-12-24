(in-package #:lisptex.pdfobj)

;;; The standard security handler, as in ppcrypt.c

(defparameter *password-padding*
  (coerce #(#x28 #xBF #x4E #x5E #x4E #x75 #x8A #x41 #x64 #x00 #x4E #x56 #xFF #xFA #x01 #x08
            #x2E #x2E #x00 #xB6 #xD0 #x68 #x3E #x80 #x2F #x0C #xA9 #xFE #x64 #x53 #x69 #x7A)
          'octet-vector))

(defparameter *pdf-doc-codes*
  '((32 32 95) (161 161 12) (174 174 82) (305 154 1) (321 149 1) (322 155 1) (338 150 1)
    (339 156 1) (352 151 1) (353 157 1) (376 152 1) (381 153 1) (382 158 1) (402 134 1)
    (710 26 1) (711 25 1) (728 24 1) (729 27 1) (730 30 1) (731 29 1) (732 31 1) (733 28 1)
    (8211 133 1) (8212 132 1) (8216 143 3) (8220 141 2) (8222 140 1) (8224 129 2) (8226 128 1)
    (8230 131 1) (8240 139 1) (8249 136 2) (8260 135 1) (8364 160 1) (8482 146 1) (8722 138 1)
    (64257 147 2))
  "Runs of characters: the first, its code in PDFDocEncoding and how many there are.")

(defun octets (&rest parts)
  (apply #'concatenate 'octet-vector parts))

(defun low-octets (n count)
  (loop for i below count collect (ldb (byte 8 (* 8 i)) n)))

(defun encode-password (password)
  "The UTF-8 PASSWORD in PDFDocEncoding, or NIL. Four octet sequences are read as pplib does it."
  (let ((at 0) (end (length password)))
    (flet ((unicode ()
             (let* ((lead (aref password at))
                    (size (cond ((< lead #x80) 1) ((< lead #xC0) 0) ((< lead #xE0) 2)
                                ((< lead #xF0) 3) (t 4))))
               (flet ((tail (i) (logand 63 (aref password (+ at i)))))
                 (when (or (zerop size)
                           (> (+ at size) end)
                           (and (= size 4) (= (+ at size) end)))
                   (return-from encode-password nil))
                 (prog1 (case size
                          (1 lead)
                          (2 (+ (ash (logand lead 31) 6) (tail 1)))
                          (t (+ (ash (logand lead 15) 12) (ash (tail 1) 6) (tail 2))))
                   (incf at size))))))
      (octets (loop while (< at end)
                    collect (let* ((char (unicode))
                                   (run (find-if (lambda (run)
                                                   (< -1 (- char (first run)) (third run)))
                                                 *pdf-doc-codes*)))
                              (unless run (return-from encode-password nil))
                              (+ (second run) (- char (first run)))))))))

(defun store-password (buffer password variant)
  "Put PASSWORD into BUFFER and return its length and whether it can be used."
  (let ((password (subseq password 0 (min 127 (length password)))))
    (replace buffer password)
    (if (>= variant 5)
        (values (length password) t)
        (let ((encoded (encode-password password)))
          (cond ((null encoded) (values (length password) nil))
                (t (replace buffer encoded)
                   (when (< (length encoded) 32)
                     (replace buffer *password-padding* :start1 (length encoded) :end1 32))
                   (values (min 32 (length encoded)) t)))))))

(defun set-passwords (crypt user owner)
  (with-accessors ((variant pp-crypt-variant)) crypt
    (when user
      (multiple-value-bind (length usable-p)
          (store-password (pp-crypt-user-password crypt) user variant)
        (setf (pp-crypt-user-length crypt) length)
        (when usable-p (setf (pp-crypt-user-p crypt) t))))
    (when owner
      (multiple-value-bind (length usable-p)
          (store-password (pp-crypt-owner-password crypt) owner variant)
        (setf (pp-crypt-owner-length crypt) length)
        (when usable-p (setf (pp-crypt-owner-p crypt) t))))))

(defun first-octets (data count)
  "COUNT octets of DATA, with zeros after its end."
  (let ((out (make-array count :element-type 'octet :initial-element 0)))
    (replace out data)))

(defun rehash-key (key length)
  (loop repeat 50 do (setf key (md5-octets (first-octets key length))))
  key)

(defun rc4-rounds (key data rounds)
  (dolist (round rounds data)
    (setf data (rc4 (map 'octet-vector (lambda (c) (logxor c round)) key) data))))

(defun user-password-from-owner (crypt owner-key)
  (with-accessors ((revision pp-crypt-revision) (length pp-crypt-key-length)) crypt
    (let ((key (md5-octets (subseq (pp-crypt-owner-password crypt) 0 32))))
      (when (>= revision 3) (setf key (rehash-key key 16)))
      (setf key (first-octets key length))
      (replace (pp-crypt-user-password crypt)
               (rc4-rounds key (subseq owner-key 0 32)
                           (cons 0 (when (>= revision 3) (loop for i from 1 to 19 collect i)))))
      (setf (pp-crypt-user-p crypt) t))))

(defun check-old-password (crypt user-key owner-key id)
  (when (and (pp-crypt-owner-p crypt) (not (pp-crypt-user-p crypt)))
    (user-password-from-owner crypt owner-key))
  (with-accessors ((revision pp-crypt-revision) (length pp-crypt-key-length)) crypt
    (let ((key (md5-octets (octets (subseq (pp-crypt-user-password crypt) 0 32)
                                   owner-key
                                   (low-octets (pp-crypt-permissions crypt) 4)
                                   id
                                   (and (>= revision 4)
                                        (pp-crypt-plain-metadata-p crypt)
                                        '(255 255 255 255))))))
      (when (>= revision 3) (setf key (rehash-key key length)))
      (setf key (first-octets key length)
            (pp-crypt-file-key crypt) key)
      (if (if (<= revision 2)
              (not (mismatch (rc4 key *password-padding*) user-key :end2 32))
              (not (mismatch (rc4-rounds key (md5-octets (octets *password-padding* id))
                                         (loop for i from 0 to 19 collect i))
                             user-key :end2 16)))
          :done
          :pass))))

(defun stretched-hash (password hash user-key)
  (loop for round from 1
        do (let* ((once (octets password hash user-key))
                  (data (aes-cbc-encrypt (subseq hash 0 16) (subseq hash 16 32)
                                         (apply #'octets
                                                (make-list 64 :initial-element once)))))
             (setf hash (ecase (mod (reduce #'+ data :end 16) 3)
                          (0 (sha-256 data))
                          (1 (sha-384 data))
                          (2 (sha-512 data))))
             (when (and (>= round 64) (>= round (+ 32 (aref data (1- (length data))))))
               (return hash)))))

(defun hash-password (crypt password salt user-key)
  (let ((hash (sha-256 (octets password salt user-key))))
    (subseq (if (>= (pp-crypt-revision crypt) 6) (stretched-hash password hash user-key) hash)
            0 32)))

(defparameter *zero-vector* (make-array 16 :element-type 'octet :initial-element 0))

(defun check-new-password (crypt password key encrypted-key user-key permissions)
  "KEY is /U or /O, and USER-KEY goes into the hashes of the owner's password."
  (cond ((mismatch (hash-password crypt password (subseq key 32 40) user-key) key :end2 32) :pass)
        (t
         (setf (pp-crypt-file-key crypt)
               (aes-cbc-decrypt (hash-password crypt password (subseq key 40 48) user-key)
                                *zero-vector* (subseq encrypted-key 0 32)))
         (when (member (pp-crypt-key-length crypt) '(16 24 32))
           (let ((text (aes-cbc-decrypt (subseq (pp-crypt-file-key crypt) 0
                                                (pp-crypt-key-length crypt))
                                        *zero-vector* permissions)))
             (when (equalp (subseq text 9 12) #(97 100 98))
               (case (aref text 8)
                 (84 (setf (pp-crypt-plain-metadata-p crypt) nil))
                 (70 (setf (pp-crypt-plain-metadata-p crypt) t))))))
         :done)))

(defun filter-cipher (crypt name)
  "The cipher, key length and value of EncryptMetadata of the crypt filter NAME, or NIL."
  (let* ((filter (of-type pp-dict (and (pp-crypt-map crypt)
                                       (pp-dict-resolve (pp-crypt-map crypt) (pp-name-data name)))))
         (method (of-type pp-name (and filter (pp-dict-get filter "CFM"))))
         (kind (and method
                    (cond ((pp-name-starts-p method "V2") '(:rc4 5))
                          ((pp-name-starts-p method "AESV2") '(:aes 16))
                          ((pp-name-starts-p method "AESV3") '(:aes 32))))))
    (when kind
      (values (first kind)
              (or (of-type unsigned-byte (pp-dict-get filter "Length")) (second kind))
              (of-type (member :true :false) (pp-dict-get filter "EncryptMetadata"))))))

(defun read-crypt-filters (crypt dict)
  "Whether the entries of DICT are usable."
  (let ((stream-length 0) (string-length 0))
    (when (eq :false (pp-dict-get dict "EncryptMetadata"))
      (setf (pp-crypt-plain-metadata-p crypt) t))
    (let ((name (of-type pp-name (pp-dict-get dict "StmF"))))
      (multiple-value-bind (cipher length metadata) (and name (filter-cipher crypt name))
        (when cipher
          (setf stream-length length
                (pp-crypt-stream-cipher crypt) cipher)
          (when metadata (setf (pp-crypt-plain-metadata-p crypt) (eq metadata :false))))))
    (let ((name (of-type pp-name (pp-dict-get dict "StrF"))))
      (multiple-value-bind (cipher length) (and name (filter-cipher crypt name))
        (when cipher
          (setf string-length length
                (pp-crypt-string-cipher crypt) cipher))))
    (setf (pp-crypt-key-length crypt) (if (plusp stream-length) stream-length string-length))
    (let ((stream (pp-crypt-stream-cipher crypt)) (string (pp-crypt-string-cipher crypt)))
      (and (or (not (and stream string)) (= stream-length string-length))
           (or (not (or stream string)) (<= 1 (pp-crypt-key-length crypt) 32))))))

(defun preload-values (document dict)
  (loop for value across (pp-dict-values dict)
        when (and (pp-ref-p value) (null (pp-ref-object value)))
          do (load-entry document value)))

(defun open-crypt (document user owner)
  "Read /Encrypt and try the passwords USER and OWNER, which are octets or NIL. The result is the
new status of DOCUMENT."
  (let* ((trailer (pp-trailer document))
         (entry (or (pp-dict-get trailer "Encrypt") (return-from open-crypt :none)))
         (dict (if (pp-ref-p entry)
                   (or (pp-ref-object entry) (load-entry document entry))
                   entry)))
    (flet ((fail () (return-from open-crypt :fail))
           (text (key) (let ((value (of-type pp-string (pp-dict-get dict key))))
                         (and value (pp-string-decoded value))))
           (natural (key) (of-type unsigned-byte (pp-dict-get dict key))))
      (unless (pp-dict-p dict) (fail))
      (preload-values document dict)
      (let ((filter (of-type pp-name (pp-dict-get dict "Filter"))))
        (when (and filter (not (pp-name-starts-p filter "Standard"))) (fail)))
      (let* ((crypt (or (pp-document-crypt document)
                        (setf (pp-document-crypt document) (make-pp-crypt))))
             (variant (or (natural "V") 0)) (old-p (< variant 5)))
        (setf (pp-crypt-variant crypt) variant)
        (unless (<= 1 variant 5) (fail))
        (setf (pp-crypt-revision crypt) (or (natural "R") (fail))
              (pp-crypt-permissions crypt) (or (of-type integer (pp-dict-get dict "P")) (fail)))
        (let ((u (text "U")) (o (text "O")) (size (if old-p 32 48)) (ue (text "UE"))
              (oe (text "OE")) (permissions (text "Perms"))
              (id (let ((ids (of-type pp-array (pp-dict-get trailer "ID"))))
                    (of-type pp-string (and ids (pp-array-get ids 0))))))
          (unless (and u o (>= (length u) size) (>= (length o) size)) (fail))
          (unless (if old-p
                      id
                      (and ue oe (>= (length ue) 32) (>= (length oe) 32)
                           permissions (= (length permissions) 16)))
            (fail))
          (case (pp-crypt-revision crypt)
            ((1 2 3)
             (setf (pp-crypt-key-length crypt)
                   (or (and (/= 1 (pp-crypt-revision crypt))
                            (natural "Length")
                            (ash (natural "Length") -3))
                       5)
                   (pp-crypt-stream-cipher crypt) :rc4
                   (pp-crypt-string-cipher crypt) :rc4)
             (unless (<= 1 (pp-crypt-key-length crypt) 32) (fail)))
            ((4 5 6)
             (setf (pp-crypt-map crypt)
                   (or (of-type pp-dict (pp-dict-resolve dict "CF")) (fail)))
             (preload-values document (pp-crypt-map crypt))
             (unless (read-crypt-filters crypt dict) (fail)))
            (t (fail)))
          (set-passwords crypt user owner)
          (flet ((password (buffer length) (subseq buffer 0 length)))
            (cond ((not (or (pp-crypt-user-p crypt) (pp-crypt-owner-p crypt))) :pass)
                  (old-p (check-old-password crypt u o (pp-string-decoded id)))
                  ((and (pp-crypt-user-p crypt)
                        (eq :done (check-new-password
                                   crypt (password (pp-crypt-user-password crypt)
                                                   (pp-crypt-user-length crypt))
                                   u ue nil permissions)))
                   :done)
                  ((pp-crypt-owner-p crypt)
                   (check-new-password crypt (password (pp-crypt-owner-password crypt)
                                                       (pp-crypt-owner-length crypt))
                                       o oe (subseq u 0 48) permissions))
                  (t :pass))))))))

(defun object-key (crypt ref cipher)
  (if (< (pp-crypt-variant crypt) 5)
      (first-octets (md5-octets (octets (pp-crypt-file-key crypt)
                                        (low-octets (pp-ref-number ref) 3)
                                        (low-octets (pp-ref-version ref) 2)
                                        (and (eq cipher :aes) '(#x73 #x41 #x6C #x54))))
                    (min 16 (+ 5 (pp-crypt-key-length crypt))))
      (first-octets (pp-crypt-file-key crypt) 32)))

(defun decipher (cipher key data)
  "The text, and whether DATA is damaged."
  (cond ((eq cipher :rc4) (values (rc4 key data) nil))
        ((member (length key) '(16 24 32)) (decrypt-aes-text key data))
        (t (values (make-array 0 :element-type 'octet) t))))

(defun decrypt-string (crypt data)
  (let ((cipher (pp-crypt-string-cipher crypt)))
    (if cipher
        (values (decipher cipher (object-key crypt (pp-crypt-ref crypt) cipher) data))
        data)))

(defun decrypt-stream-data (stream data)
  (cond ((null (pp-stream-key stream)) (values data nil))
        (t (multiple-value-bind (text error-p)
               (decipher (pp-stream-cipher stream) (pp-stream-key stream) data)
             (values text (and error-p (filter-error "aes")))))))
