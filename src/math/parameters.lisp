(in-package :lisptex.math)

;;; Styles and sizes

(defconstant +display-style+ 0)
(defconstant +cramped-display-style+ 1)
(defconstant +text-style+ 2)
(defconstant +cramped-text-style+ 3)
(defconstant +script-style+ 4)
(defconstant +cramped-script-style+ 5)
(defconstant +script-script-style+ 6)
(defconstant +cramped-script-script-style+ 7)

(defconstant +text-size+ 0)
(defconstant +script-size+ 1)
(defconstant +script-script-size+ 2)

(defparameter *style-names*
  #("display" "crampeddisplay" "text" "crampedtext" "script" "crampedscript" "scriptscript"
    "crampedscriptscript"))

(defun style-name (style) (svref *style-names* style))

(declaim (inline cramped-style sub-style sup-style num-style denom-style style-size))
(defun cramped-style (style) (+ (* 2 (floor style 2)) 1))
(defun sub-style (style) (+ (* 2 (floor style 4)) +script-style+ 1))
(defun sup-style (style) (+ (* 2 (floor style 4)) +script-style+ (mod style 2)))
(defun num-style (style) (- (+ style 2) (* 2 (floor style 6))))
(defun denom-style (style) (- (+ (* 2 (floor style 2)) 1 2) (* 2 (floor style 6))))

(defun style-size (style)
  (case style
    ((#.+script-style+ #.+cramped-script-style+) +script-size+)
    ((#.+script-script-style+ #.+cramped-script-script-style+) +script-script-size+)
    (t +text-size+)))

(defun size-style (size)
  (cond ((= size +script-size+) +script-style+)
        ((= size +script-script-size+) +script-script-style+)
        (t +text-style+)))

;;; The \Umath parameters, in the order of LuaTeX's math_parameters

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *classes* '(:ord :op :bin :rel :open :close :punct :inner))

  (defparameter *parameter-keys*
    (coerce
     (append
      '(:quad :axis :operator-size :overbar-kern :overbar-rule :overbar-vgap :underbar-kern
        :underbar-rule :underbar-vgap :radical-kern :radical-rule :radical-vgap
        :radical-degree-before :radical-degree-after :radical-degree-raise :stack-vgap
        :stack-num-up :stack-denom-down :fraction-rule :fraction-num-vgap :fraction-num-up
        :fraction-denom-vgap :fraction-denom-down :fraction-del-size :skewed-fraction-hgap
        :skewed-fraction-vgap :limit-above-vgap :limit-above-bgap :limit-above-kern
        :limit-below-vgap :limit-below-bgap :limit-below-kern :nolimit-sub-factor
        :nolimit-sup-factor :under-delimiter-vgap :under-delimiter-bgap :over-delimiter-vgap
        :over-delimiter-bgap :sub-shift-drop :sup-shift-drop :sub-shift-down
        :sub-sup-shift-down :sub-top-max :sup-shift-up :sup-bottom-min :sup-sub-bottom-max
        :subsup-vgap :space-after-script :connector-overlap-min)
      (loop for left in *classes*
            append (loop for right in *classes*
                         collect (intern (format nil "~a-~a-SPACING" left right) :keyword))))
     'simple-vector))

  (defun parameter-code (key)
    (or (position key *parameter-keys*)
        (error "~s is not a math parameter." key))))

(defconstant +parameter-count+ 113)
(defconstant +first-spacing-parameter+ 49)
(defconstant +undefined-math-parameter+ arith:+max-dimen+)

(defconstant +thin-mu-skip-code+ 16)
(defconstant +med-mu-skip-code+ 17)
(defconstant +thick-mu-skip-code+ 18)

(defun math-parameter-keys () (coerce *parameter-keys* 'list))

(defun math-parameter-name (code)
  "LuaTeX's name of parameter CODE, which follows \\Umath in the primitive."
  (remove #\- (string-downcase (svref *parameter-keys* code))))

(defun math-parameter-code (designator)
  "The number of a parameter given as a keyword or by LuaTeX's name."
  (etypecase designator
    (integer designator)
    (keyword (parameter-code designator))
    (string (or (position designator *parameter-keys*
                          :test (lambda (name key)
                                  (string= name (remove #\- (string-downcase key)))))
                (error "~s is not a math parameter." designator)))))

(defun spacing-parameter (left right)
  "The parameter for the space between classes LEFT and RIGHT, numbered from ord = 0."
  (+ +first-spacing-parameter+ (* 8 left) right))

;;; OpenType MATH constants, numbered as in LuaTeX's MATH_param_codes

(defparameter *math-constant-names*
  #("nil" "ScriptPercentScaleDown" "ScriptScriptPercentScaleDown" "DelimitedSubFormulaMinHeight"
    "DisplayOperatorMinHeight" "MathLeading" "AxisHeight" "AccentBaseHeight"
    "FlattenedAccentBaseHeight" "SubscriptShiftDown" "SubscriptTopMax"
    "SubscriptBaselineDropMin" "SuperscriptShiftUp" "SuperscriptShiftUpCramped"
    "SuperscriptBottomMin" "SuperscriptBaselineDropMax" "SubSuperscriptGapMin"
    "SuperscriptBottomMaxWithSubscript" "SpaceAfterScript" "UpperLimitGapMin"
    "UpperLimitBaselineRiseMin" "LowerLimitGapMin" "LowerLimitBaselineDropMin"
    "StackTopShiftUp" "StackTopDisplayStyleShiftUp" "StackBottomShiftDown"
    "StackBottomDisplayStyleShiftDown" "StackGapMin" "StackDisplayStyleGapMin"
    "StretchStackTopShiftUp" "StretchStackBottomShiftDown" "StretchStackGapAboveMin"
    "StretchStackGapBelowMin" "FractionNumeratorShiftUp" "FractionNumeratorDisplayStyleShiftUp"
    "FractionDenominatorShiftDown" "FractionDenominatorDisplayStyleShiftDown"
    "FractionNumeratorGapMin" "FractionNumeratorDisplayStyleGapMin" "FractionRuleThickness"
    "FractionDenominatorGapMin" "FractionDenominatorDisplayStyleGapMin"
    "SkewedFractionHorizontalGap" "SkewedFractionVerticalGap" "OverbarVerticalGap"
    "OverbarRuleThickness" "OverbarExtraAscender" "UnderbarVerticalGap" "UnderbarRuleThickness"
    "UnderbarExtraDescender" "RadicalVerticalGap" "RadicalDisplayStyleVerticalGap"
    "RadicalRuleThickness" "RadicalExtraAscender" "RadicalKernBeforeDegree"
    "RadicalKernAfterDegree" "RadicalDegreeBottomRaisePercent" "MinConnectorOverlap"
    "SubscriptShiftDownWithSuperscript" "FractionDelimiterSize"
    "FractionDelimiterDisplayStyleSize" "NoLimitSubFactor" "NoLimitSupFactor"))

(defun math-constant-names () (coerce *math-constant-names* 'list))

(defun math-constant-code (name)
  "The number of the MATH constant NAME, 0 for an unknown name."
  (or (position name *math-constant-names* :test #'string=) 0))

(defmacro constant-code (name)
  (let ((code (position (remove #\- (string name)) *math-constant-names* :test #'string-equal)))
    (or code (error "~s is not a MATH constant." name))))

;;; Noad subtypes and option bits, from texnodes.h

(defconstant +ord-noad+ 0)
(defconstant +op-noad+ 1)
(defconstant +op-limits-noad+ 2)
(defconstant +op-no-limits-noad+ 3)
(defconstant +bin-noad+ 4)
(defconstant +rel-noad+ 5)
(defconstant +open-noad+ 6)
(defconstant +close-noad+ 7)
(defconstant +punct-noad+ 8)
(defconstant +inner-noad+ 9)
(defconstant +under-noad+ 10)
(defconstant +over-noad+ 11)
(defconstant +vcenter-noad+ 12)

(defconstant +left-side+ 1)
(defconstant +middle-side+ 2)
(defconstant +right-side+ 3)

(defconstant +option-axis+ #x0a)
(defconstant +option-no-axis+ #x0c)
(defconstant +option-exact+ #x18)
(defconstant +option-left+ #x19)
(defconstant +option-middle+ #x1a)
(defconstant +option-right+ #x1c)
(defconstant +option-no-sub-script+ #x29)
(defconstant +option-no-super-script+ #x2a)
(defconstant +option-no-script+ #x2b)
(defconstant +option-no-rule+ #x2c)

(declaim (inline option-p))
(defun option-p (options option)
  (= (logand options option) option))

;;; Subtypes of the nodes this module makes

(defconstant +math-list-list+ 8)
(defconstant +math-char-list+ 9)
(defconstant +math-h-extensible-list+ 10)
(defconstant +math-v-extensible-list+ 11)
(defconstant +math-h-delimiter-list+ 12)
(defconstant +math-v-delimiter-list+ 13)
(defconstant +math-over-delimiter-list+ 14)
(defconstant +math-under-delimiter-list+ 15)
(defconstant +math-numerator-list+ 16)
(defconstant +math-denominator-list+ 17)
(defconstant +math-limits-list+ 18)
(defconstant +math-fraction-list+ 19)
(defconstant +math-nucleus-list+ 20)
(defconstant +math-sup-list+ 21)
(defconstant +math-sub-list+ 22)
(defconstant +math-degree-list+ 23)
(defconstant +math-scripts-list+ 24)
(defconstant +math-over-list+ 25)
(defconstant +math-under-list+ 26)
(defconstant +math-accent-list+ 27)
(defconstant +math-radical-list+ 28)

(defconstant +normal-rule+ 0)
(defconstant +math-over-rule+ 5)
(defconstant +math-under-rule+ 6)
(defconstant +math-fraction-rule+ 7)
(defconstant +math-radical-rule+ 8)

(defconstant +font-kern+ 0)
(defconstant +italic-kern+ 3)
(defconstant +cond-math-glue+ 98)
(defconstant +mu-glue+ 99)
(defconstant +noad-penalty+ 5)
(defconstant +user-boundary+ 1)
(defconstant +protected-glyph+ 256)

(defconstant +delimiter-mode-no-shift+ #x01)
(defconstant +delimiter-mode-italics+ #x02)
(defconstant +delimiter-mode-ordinal+ #x04)
(defconstant +delimiter-mode-same-nos+ #x08)
(defconstant +delimiter-mode-char-nos+ #x10)

(defconstant +inf-penalty+ 10000)
(defconstant +dir-trt+ 1)
