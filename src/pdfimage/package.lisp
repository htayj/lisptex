(defpackage #:lisptex.pdfimage
  (:use #:cl)
  (:import-from #:lisptex.pdfobj
                #:pdf-error
                #:zlib-compress
                #:zlib-decompress
                #:format-pdf-real
                #:format-pdf-real-scaled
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
                #:pdf-writer
                #:pdf-writer-major-version
                #:pdf-writer-minor-version
                #:pdf-writer-compress-level
                #:pdf-writer-obj-compress-level
                #:pdf-writer-decimal-digits
                #:pdf-new-objnum
                #:pdf-reserve-objnum
                #:pdf-write-indirect-object
                #:pdf-write-stream-object
                #:pdf-writer-sink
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
                #:of-type
                #:pp-name
                #:pp-name-data
                #:pp-string
                #:pp-string-data
                #:pp-string-kind
                #:pp-array
                #:pp-array-items
                #:pp-dict
                #:pp-dict-keys
                #:pp-dict-values
                #:pp-dict-get
                #:pp-dict-resolve
                #:pp-stream
                #:pp-stream-dict
                #:pp-stream-octets
                #:pp-ref
                #:pp-ref-number
                #:pp-ref-object
                #:pp-resolve
                #:pp-document
                #:pp-document-version
                #:pp-document-status
                #:pp-load-file
                #:pp-load-octets
                #:pp-unlock
                #:pp-find-ref
                #:pp-info
                #:pp-page-count
                #:pp-first-page
                #:pp-next-page
                #:pp-box)
  (:export
   #:image-error
   #:image-error-message
   #:image-read-error
   #:image-write-error
   #:image-format-error

   #:+null-flag+
   #:+one-hundred-inch+
   #:+one-hundred-bp+
   #:+procset-image-b+
   #:+procset-image-c+
   #:+procset-image-i+
   #:+suppress-ptex-filename+
   #:+suppress-ptex-pagenumber+
   #:+suppress-ptex-infodict+

   #:ext-xn-over-d
   #:do-zround
   #:bp-to-sp
   #:sp-to-bp

   #:image-context
   #:image-context-p
   #:make-image-context
   #:image-context-gamma
   #:image-context-image-gamma
   #:image-context-image-apply-gamma
   #:image-context-image-hicolor
   #:image-context-image-resolution
   #:image-context-image-add-filename
   #:image-context-suppress-optional-info
   #:image-context-recompress
   #:image-context-ptex-prefix
   #:image-context-pdf-major-version
   #:image-context-pdf-minor-version
   #:image-context-inclusion-error-level
   #:image-context-ignore-unknown-images
   #:image-context-pagebox
   #:image-context-find-file-hook
   #:image-context-warning-hook
   #:image-context-ximage-count

   #:scaled-whd
   #:make-scaled-whd
   #:scaled-whd-wd
   #:scaled-whd-ht
   #:scaled-whd-dp
   #:running-dimension-p

   #:image-dict
   #:image-dict-p
   #:new-image-dict
   #:image-dict-objnum
   #:image-dict-index
   #:image-dict-width
   #:image-dict-height
   #:image-dict-depth
   #:image-dict-transform
   #:image-dict-xsize
   #:image-dict-ysize
   #:image-dict-xorig
   #:image-dict-yorig
   #:image-dict-xres
   #:image-dict-yres
   #:image-dict-rotation
   #:image-dict-orientation
   #:image-dict-colorspace
   #:image-dict-group-ref
   #:image-dict-total-pages
   #:image-dict-page-num
   #:image-dict-page-name
   #:image-dict-filename
   #:image-dict-visible-filename
   #:image-dict-filepath
   #:image-dict-attr
   #:image-dict-user-password
   #:image-dict-owner-password
   #:image-dict-image-type
   #:image-dict-procset
   #:image-dict-color-depth
   #:image-dict-pagebox
   #:image-dict-bbox
   #:image-dict-bbox-set-p
   #:image-dict-group-p
   #:image-dict-state
   #:image-dict-keepopen
   #:image-dict-nolength
   #:image-dict-notype
   #:image-dict-nobbox
   #:image-dict-errorlevel
   #:image-dict-pdf-major-version
   #:image-dict-pdf-minor-version
   #:image-dict-stream-data
   #:image-dict-format-data

   #:image
   #:image-p
   #:new-image
   #:copy-image
   #:image-width
   #:image-height
   #:image-depth
   #:image-transform
   #:image-dict-of
   #:image-effective-xsize
   #:image-effective-ysize
   #:image-effective-bbox
   #:image-set-field
   #:image-get-field
   #:image-valid-types
   #:image-valid-boxes
   #:image-valid-fields

   #:tex-scale
   #:scale-image
   #:compute-image-placement

   #:detect-image-type-by-header
   #:detect-image-type-by-extension
   #:detect-image-type
   #:read-image-info
   #:scan-image
   #:prepare-image
   #:write-image
   #:write-image-object
   #:flush-image
   #:flush-pending-images
   #:register-pdf-memstream

   #:png-info
   #:png-info-p
   #:png-info-width
   #:png-info-height
   #:png-info-bit-depth
   #:png-info-color-type
   #:png-info-interlace
   #:png-info-has-phys
   #:png-info-has-trns
   #:png-info-has-gama
   #:png-info-gama-int
   #:png-can-direct-copy-p
   #:read-png-info
   #:write-png

   #:jpeg-info
   #:jpeg-info-p
   #:jpeg-info-color-space
   #:jpeg-info-length
   #:jpeg-info-sof-marker
   #:jpeg-info-adobe-marker-p
   #:jpeg-info-adobe-color-transform
   #:jpeg-info-jfif-p
   #:jpeg-info-exif-p
   #:read-jpg-info
   #:write-jpg

   #:jp2-info
   #:jp2-info-p
   #:jp2-info-length
   #:read-jp2-info
   #:write-jp2

   #:jbig2-file-info
   #:jbig2-file-info-p
   #:jbig2-file-info-sequential-p
   #:jbig2-file-info-num-pages
   #:read-jbig2-info
   #:write-jbig2
   #:flush-jbig2-page0-objects

   #:epdf-document
   #:epdf-document-p
   #:read-pdf-info
   #:write-epdf
   #:write-epdf-object
   #:write-pdfstream
   #:flush-pdf-info
   #:epdf-free))

(in-package #:lisptex.pdfimage)

(deftype octet () '(unsigned-byte 8))
(deftype octet-vector () '(simple-array (unsigned-byte 8) (*)))
(deftype scaled () '(signed-byte 32))

(define-condition image-error (error)
  ((message :initarg :message :reader image-error-message :initform "PDF image error"))
  (:report (lambda (c s) (write-string (image-error-message c) s))))

(define-condition image-read-error (image-error) ())
(define-condition image-write-error (image-error) ())
(define-condition image-format-error (image-error) ())

(defconstant +null-flag+ -1073741824)
(defconstant +one-hundred-inch+ 473628672)
(defconstant +one-hundred-bp+ 6578176)

(defconstant +procset-image-b+ 4)
(defconstant +procset-image-c+ 8)
(defconstant +procset-image-i+ 16)

(defconstant +suppress-ptex-filename+ 2)
(defconstant +suppress-ptex-pagenumber+ 4)
(defconstant +suppress-ptex-infodict+ 8)
