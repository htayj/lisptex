(defpackage :lisptex.fonts
  (:use :common-lisp)
  (:export
   #:octets
   #:font-error #:font-error-reason #:tfm-error #:vf-error #:vf-error-font
   #:vf-fatal-error #:font-size-too-large #:vf-warning #:vf-warning-reason #:vf-warning-message
   #:ligature-loop

   #:xn-over-d #:make-scaler #:scale-fix #:+unity+

   #:tfm-file #:make-tfm-file #:tfm-file-ofm-p #:tfm-file-checksum #:tfm-file-design-size
   #:tfm-file-header-extra #:tfm-file-bc #:tfm-file-ec #:tfm-file-char-infos
   #:tfm-file-widths #:tfm-file-heights #:tfm-file-depths #:tfm-file-italics
   #:tfm-file-lig-kerns #:tfm-file-kerns #:tfm-file-extens #:tfm-file-params
   #:tfm-file-direction
   #:char-word #:make-char-word #:char-word-width #:char-word-height #:char-word-depth
   #:char-word-italic #:char-word-tag #:char-word-remainder
   #:lk #:make-lk #:lk-skip #:lk-next #:lk-op #:lk-rem
   #:parse-tfm #:write-tfm

   #:font #:make-font #:font-name #:font-checksum #:font-design-size #:font-size #:font-bc #:font-ec
   #:font-direction #:font-chars #:font-left-boundary #:font-right-boundary
   #:font-right-boundary-code #:font-params #:font-param #:font-vf
   #:metric #:metric-width #:metric-height #:metric-depth #:metric-italic
   #:metric-tag #:metric-remainder #:metric-extensible #:metric-ligatures #:metric-kerns
   #:recipe #:recipe-top #:recipe-mid #:recipe-bot #:recipe-rep
   #:lig #:lig-next #:lig-op #:lig-replacement #:kern-pair #:kern-pair-next #:kern-pair-amount
   #:find-char #:char-exists-p #:next-larger
   #:recipe-variants #:font-error-detail
   #:+no-tag+ #:+lig-tag+ #:+list-tag+ #:+ext-tag+
   #:+left-boundary+ #:+right-boundary+
   #:load-tfm

   #:glyph #:make-glyph #:glyph-code #:glyph-components #:kern #:make-kern #:kern-amount
   #:find-ligature #:find-kern #:apply-ligatures #:apply-kerns #:apply-lig-kern

   #:vf #:vf-packets #:vf-local-fonts #:vf-header-comment #:local-font
   #:local-font-number #:local-font-id #:local-font-name #:local-font-area
   #:local-font-size #:local-font-checksum #:local-font-design-size
   #:parse-vf #:run-packet

   #:char-info #:make-char-info #:char-info-name #:char-info-index #:char-info-vertical-italic
   #:char-info-top-accent #:char-info-bottom-accent #:char-info-expansion-factor
   #:char-info-left-protrusion #:char-info-right-protrusion #:char-info-used
   #:char-info-to-unicode #:char-info-vertical-variants #:char-info-horizontal-variants
   #:char-info-math-kerns #:math-kerns-at #:+no-accent+
   #:texfont #:make-texfont #:texfont-area #:texfont-file-name #:texfont-full-name
   #:texfont-ps-name #:texfont-encoding-name #:texfont-units-per-em #:texfont-encoding-bytes
   #:texfont-stream-provider #:texfont-old-math #:texfont-to-unicode #:texfont-slant
   #:texfont-extend #:texfont-squeeze #:texfont-line-width #:texfont-mode #:texfont-hyphen-char
   #:texfont-skew-char #:texfont-used #:texfont-touched #:texfont-attributes #:texfont-type
   #:texfont-format #:texfont-writing-mode #:texfont-identity #:texfont-embedding
   #:texfont-sub-font #:texfont-cid-registry #:texfont-cid-ordering #:texfont-cid-version
   #:texfont-cid-supplement #:texfont-math-constants #:texfont-max-stretch #:texfont-max-shrink
   #:texfont-step #:texfont-cache #:texfont-ligatures-disabled #:texfont-notdef
   #:+unknown-font+ #:+virtual-font+ #:+real-font+
   #:complete-font #:ensure-char #:char-packet #:make-vf #:make-lig #:make-kern-pair #:make-metric
   #:set-param-count #:set-param #:set-math-constant #:sp-to-fix
   #:copy-texfont-data #:letter-space-font #:remove-ligatures #:fix-expand-value
   #:set-expand-limits #:tag-code #:set-tag-code))
(in-package :lisptex.fonts)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(define-condition font-error (error)
  ((reason :initarg :reason :reader font-error-reason)
   (detail :initarg :detail :initform nil :reader font-error-detail))
  (:report (lambda (c s)
             (format s "~(~a~)~@[: ~a~]" (font-error-reason c) (font-error-detail c)))))

(define-condition tfm-error (font-error) ())

(define-condition vf-error (font-error)
  ((font :initarg :font :initform nil :reader vf-error-font)))

(define-condition vf-fatal-error (font-error) ())

(define-condition font-size-too-large (warning) ()
  (:report "Font scaled to 2048pt or higher"))

(define-condition vf-warning (warning)
  ((reason :initarg :reason :reader vf-warning-reason)
   (message :initarg :message :initform nil :reader vf-warning-message))
  (:documentation "MESSAGE is what LuaTeX prints.")
  (:report (lambda (c s)
             (format s "virtual font: ~a"
                     (or (vf-warning-message c) (string-downcase (vf-warning-reason c)))))))

(define-condition ligature-loop (error) ()
  (:report "ligature program does not terminate"))
