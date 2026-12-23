(in-package :lisptex.nodelib)

;;; Hooks that LISPTEX.PACK, LISPTEX.SHAPE and LISPTEX.LINEBREAK can serve

(defun current-value (source)
  (if (functionp source) (funcall source) source))

(defun horizontal-pack-mode (mode)
  ;; Any other number means "exactly" in LuaTeX.
  (if (<= 0 mode 3) (pack:pack-mode mode) :exactly))

(defun packing-error (library condition)
  "End the run with the CONDITION of LISPTEX.PACK, whose text mostly has LuaTeX's tag in front."
  (let* ((text (princ-to-string condition)) (colon (search ": " text)))
    (fatal-error library (if colon (subseq text 0 colon) "pack") "~a"
                 (if colon (subseq text (+ colon 2)) text))))

(defun wire-packer (library packer)
  "Serve node.hpack, node.vpack, node.dimensions, node.rangedimensions and the dimensions of glyphs
with PACKER, a LISPTEX.PACK packer or a function that returns one with its parameters up to date."
  (flet ((pack (function)
           (lambda (&rest arguments)
             (let ((packer (current-value packer)))
               (handler-case (apply function packer arguments)
                 (pack:pack-error (condition) (packing-error library condition)))))))
    (setf (library-hook library :hpack)
          (pack (lambda (packer list width mode direction)
                  (values (pack:hpack packer list :size width :direction direction
                                                  :mode (horizontal-pack-mode mode))
                          (pack:packer-last-badness packer))))
          (library-hook library :vpack)
          (pack (lambda (packer list height mode direction)
                  (values (pack:vpack packer list :size height :direction direction
                                                  :mode (if (= mode 1) :additional :exactly))
                          (pack:packer-last-badness packer))))
          (library-hook library :natural-sizes)
          (pack (lambda (packer first end set sign order direction)
                  (pack:natural-sizes packer first end :ratio set :sign sign :order order
                                                       :direction direction)))
          (library-hook library :char-dimensions)
          (lambda (font char)
            (pack:char-dimensions (pack:packer-fonts (current-value packer)) font char))))
  library)

(defun wire-shaper (library shaper)
  "Serve node.ligaturing, node.kerning and node.hyphenating with SHAPER, a LISPTEX.SHAPE shaper or a
function that always returns the same one with its parameters up to date."
  ;; What one of them writes to the node at address 0 the other reads.
  (setf (library-null-node library) (shape::shaper-origin (current-value shaper)))
  (flet ((shape (function)
           (lambda (first last) (funcall function (current-value shaper) first last))))
    (setf (library-hook library :ligaturing) (shape #'shape:ligature)
          (library-hook library :kerning) (shape #'shape:kern-list)
          (library-hook library :hyphenating) (shape #'shape:hyphenate)))
  library)

(defun wire-interline-glue (library parameters)
  "Serve node.prepend_prevdepth. PARAMETERS is a function that returns the glue specifications
\\baselineskip and \\lineskip and the integer \\lineskiplimit."
  (setf (library-hook library :interline-glue)
        (lambda (depth height)
          (multiple-value-bind (baseline-skip line-skip limit) (funcall parameters)
            (let ((distance (wrap-halfword (- (spacing-width baseline-skip) depth height))))
              (if (< distance limit)
                  (new-parameter-glue line-skip 0)
                  (let ((glue (new-parameter-glue baseline-skip 1)))
                    (setf (spacing-width glue) distance)
                    glue))))))
  library)
