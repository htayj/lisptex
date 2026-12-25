(defpackage #:lisptex.pdfobj
  (:use #:cl)
  (:export
   #:pdf-error
   #:pdf-parse-error
   #:pdf-write-error
   #:pdf-zlib-error

   #:zlib-version
   #:zlib-compress
   #:zlib-decompress

   #:md5-octets
   #:md5-string
   #:octets-to-hex

   #:format-pdf-real-scaled
   #:format-pdf-real

   #:pdf-object
   #:pdf-object-p
   #:pdf-null
   #:+pdf-null+
   #:pdf-null-p
   #:pdf-bool
   #:+pdf-true+
   #:+pdf-false+
   #:pdf-bool-p
   #:pdf-bool-value
   #:pdf-int
   #:pdf-int-p
   #:pdf-int-value
   #:pdf-real
   #:pdf-real-p
   #:pdf-real-value
   #:pdf-real-digits
   #:pdf-name
   #:pdf-name-p
   #:pdf-name-value
   #:pdf-name-bytes
   #:pdf-string
   #:pdf-string-p
   #:pdf-string-bytes
   #:pdf-string-hex-p
   #:pdf-string-text
   #:pdf-array
   #:pdf-array-p
   #:pdf-array-elements
   #:make-pdf-array
   #:pdf-dict
   #:pdf-dict-p
   #:pdf-dict-entries
   #:make-pdf-dict
   #:pdf-dict-get
   #:pdf-dict-set
   #:pdf-dict-remove
   #:pdf-dict-keys
   #:pdf-dict-count
   #:pdf-stream
   #:pdf-stream-p
   #:pdf-stream-dict
   #:pdf-stream-data
   #:pdf-stream-compress
   #:pdf-ref
   #:pdf-ref-p
   #:pdf-ref-num
   #:pdf-ref-gen
   #:pdf-equal

   #:write-pdf-object-to-octets
   #:write-pdf-object-to-string
   #:pdf-writer
   #:make-pdf-writer
   #:pdf-writer-major-version
   #:pdf-writer-minor-version
   #:pdf-writer-compress-level
   #:pdf-writer-obj-compress-level
   #:pdf-writer-decimal-digits
   #:pdf-writer-id
   #:pdf-new-objnum
   #:pdf-reserve-objnum
   #:pdf-begin-obj
   #:pdf-write-obj-value
   #:pdf-write-raw-bytes
   #:pdf-end-obj
   #:pdf-write-indirect-object
   #:pdf-write-stream-object
   #:pdf-flush-objstm
   #:pdf-set-root
   #:pdf-set-info
   #:pdf-set-trailer-entry
   #:pdf-finish
   #:pdf-write-to-file

   #:object-sink
   #:pdf-writer-sink
   #:allocate-object-number
   #:open-object
   #:finish-object
   #:stream-compression-level

   #:tokens
   #:write-tokens-object
   #:add-name-token
   #:add-integer-token
   #:add-real-token
   #:add-reference-token
   #:add-raw-token
   #:add-attributes
   #:open-dictionary
   #:close-dictionary
   #:open-array
   #:close-array
   #:add-entry-tokens
   #:finish-tokens-stream

   #:pp-name
   #:make-pp-name
   #:pp-name-p
   #:pp-name-data
   #:pp-name-decoded
   #:pp-name-exec-p
   #:pp-string
   #:pp-string-p
   #:pp-string-data
   #:pp-string-decoded
   #:pp-string-kind
   #:pp-array
   #:pp-array-p
   #:pp-array-items
   #:pp-array-size
   #:pp-array-get
   #:pp-dict
   #:pp-dict-p
   #:pp-dict-keys
   #:pp-dict-values
   #:pp-dict-size
   #:pp-dict-get
   #:pp-dict-resolve
   #:pp-stream
   #:pp-stream-p
   #:pp-stream-document
   #:pp-stream-dict
   #:pp-stream-filters
   #:pp-stream-external-p
   #:pp-stream-reading
   #:pp-stream-octets
   #:full-buffers
   #:+filter-buffer+
   #:pp-ref
   #:pp-ref-p
   #:pp-ref-number
   #:pp-ref-version
   #:pp-ref-offset
   #:pp-ref-document
   #:pp-dict-position
   #:pp-ref-object
   #:pp-kind
   #:pp-resolve
   #:pp-name-starts-p
   #:pp-number
   #:*pp-log*
   #:pp-document
   #:pp-document-p
   #:pp-document-version
   #:pp-document-bytes
   #:pp-document-status
   #:pp-document-crypt
   #:pp-document-xref
   #:pp-load-file
   #:pp-load-octets
   #:pp-unlock
   #:pp-permissions
   #:pp-object-count
   #:pp-trailer
   #:pp-catalog
   #:pp-info
   #:pp-pages
   #:pp-page-count
   #:pp-page
   #:pp-first-page
   #:pp-next-page
   #:pp-first-contents
   #:pp-next-contents
   #:pp-rectangle
   #:pp-box
   #:pp-find-ref
   #:of-type

   #:parse-pdf-object
   #:xref-entry
   #:xref-entry-type
   #:xref-entry-offset
   #:xref-entry-gen
   #:xref-entry-objstm
   #:xref-entry-index
   #:parsed-pdf
   #:parsed-pdf-p
   #:parsed-pdf-major-version
   #:parsed-pdf-minor-version
   #:parsed-pdf-trailer
   #:parsed-pdf-xref
   #:parsed-pdf-id
   #:parsed-pdf-recovered-p
   #:parse-pdf
   #:parse-pdf-file
   #:parsed-pdf-object-numbers
   #:parsed-pdf-get-object
   #:parsed-pdf-resolve
   #:decode-pdf-stream))

(in-package #:lisptex.pdfobj)

(define-condition pdf-error (error)
  ((message :initarg :message :reader pdf-error-message :initform "PDF error"))
  (:report (lambda (c s) (write-string (pdf-error-message c) s))))

(define-condition pdf-parse-error (pdf-error)
  ((position :initarg :position :reader pdf-parse-error-position :initform nil))
  (:report (lambda (c s)
             (if (pdf-parse-error-position c)
                 (format s "PDF parse error at byte ~D: ~A"
                         (pdf-parse-error-position c)
                         (pdf-error-message c))
                 (format s "PDF parse error: ~A" (pdf-error-message c))))))

(define-condition pdf-write-error (pdf-error) ())

(define-condition pdf-zlib-error (pdf-error)
  ((code :initarg :code :reader pdf-zlib-error-code :initform nil))
  (:report (lambda (c s)
             (if (pdf-zlib-error-code c)
                 (format s "PDF zlib error (~D): ~A"
                         (pdf-zlib-error-code c)
                         (pdf-error-message c))
                 (format s "PDF zlib error: ~A" (pdf-error-message c))))))
