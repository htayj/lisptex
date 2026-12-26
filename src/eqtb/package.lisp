(defpackage #:lisptex.eqtb
  (:use #:cl)
  (:import-from #:lisptex.arith #:format-scaled #:xn-over-d #:+unity+)
  (:export
   #:host #:host-diagnostic #:host-diagnostic-operations #:host-line #:host-destroy #:host-reinsert-token
   #:host-group-ending #:host-print-token-list #:host-print-glue #:host-print-box
   #:host-print-shape #:host-print-font-selector #:host-print-font-identifier
   #:host-protected-macro-p #:host-math-family-changed #:host-error
   #:capacity-exceeded #:capacity-exceeded-name #:capacity-exceeded-size
   #:confusion #:confusion-place
   #:eqtb #:make-eqtb #:eqtb-host #:*primitive-rows*
   #:eq-type #:eq-level #:equiv #:eq-word #:eq-word-level #:word-index-p
   #:int-par #:dimen-par #:glue-par #:count-register #:dimen-register #:skip-register
   #:mu-skip-register #:toks-register #:box-register #:attribute-register
   #:lookup-cs #:lookup-active #:lookup-csname #:make-csname #:cs-text #:cs-count
   #:no-new-control-sequence #:last-cs-name #:active-name-p #:active-char #:single-letter-name-p
   #:install-primitive #:enable-primitive #:find-primitive #:primitive-meaning-p
   #:primitive #:primitive-name #:primitive-command #:primitive-chr #:primitive-origin
   #:print-esc #:print-cs #:sprint-cs #:print-cmd-chr #:print-spec #:show-eqtb #:show-eqtb-meaning
   #:print-group #:print-math-code
   #:call-with-print-operations #:write-print-operations #:tprint-text #:print-code-point
   #:write-save-groups #:nest-level #:make-nest-level #:nest-level-mode #:nest-level-left-p
   #:prepare-magnification #:true-inch
   #:cur-level #:cur-group #:cur-boundary #:save-ptr #:max-save-stack #:save-size
   #:hash-extra #:hash-high
   #:current-group-level #:current-group-type
   #:saved-type #:saved-level #:saved-value #:set-saved-record
   #:new-save-level #:unsave #:save-for-after
   #:eq-define #:geq-define #:eq-word-define #:geq-word-define #:assign #:assign-word
   #:resolve-global
   #:cat-code #:set-cat-code #:copy-cat-codes #:initex-cat-codes #:valid-cat-code-table-p
   #:lc-code #:set-lc-code #:map-changed-lc-codes #:uc-code #:set-uc-code #:sf-code #:set-sf-code
   #:hj-code #:set-hj-code #:hj-codes-from-lc-codes
   #:math-code #:math-code-number #:set-math-code #:del-code #:del-code-number #:set-del-code
   #:family-font #:set-family-font #:math-param #:set-math-param
   ;; begin generated codes
   #:+relax-cmd+ #:+left-brace-cmd+ #:+right-brace-cmd+
   #:+math-shift-cmd+ #:+tab-mark-cmd+ #:+car-ret-cmd+
   #:+mac-param-cmd+ #:+sup-mark-cmd+ #:+sub-mark-cmd+
   #:+endv-cmd+ #:+spacer-cmd+ #:+letter-cmd+
   #:+other-char-cmd+ #:+par-end-cmd+ #:+stop-cmd+
   #:+delim-num-cmd+ #:+char-num-cmd+ #:+math-char-num-cmd+
   #:+mark-cmd+ #:+node-cmd+ #:+xray-cmd+
   #:+make-box-cmd+ #:+hmove-cmd+ #:+vmove-cmd+
   #:+un-hbox-cmd+ #:+un-vbox-cmd+ #:+remove-item-cmd+
   #:+hskip-cmd+ #:+vskip-cmd+ #:+mskip-cmd+
   #:+kern-cmd+ #:+mkern-cmd+ #:+leader-ship-cmd+
   #:+halign-cmd+ #:+valign-cmd+ #:+no-align-cmd+
   #:+vrule-cmd+ #:+hrule-cmd+ #:+no-vrule-cmd+
   #:+no-hrule-cmd+ #:+insert-cmd+ #:+vadjust-cmd+
   #:+ignore-spaces-cmd+ #:+after-assignment-cmd+ #:+after-group-cmd+
   #:+partoken-name-cmd+ #:+break-penalty-cmd+ #:+start-par-cmd+
   #:+ital-corr-cmd+ #:+accent-cmd+ #:+math-accent-cmd+
   #:+discretionary-cmd+ #:+eq-no-cmd+ #:+left-right-cmd+
   #:+math-comp-cmd+ #:+limit-switch-cmd+ #:+above-cmd+
   #:+math-style-cmd+ #:+math-choice-cmd+ #:+non-script-cmd+
   #:+vcenter-cmd+ #:+case-shift-cmd+ #:+message-cmd+
   #:+normal-cmd+ #:+extension-cmd+ #:+option-cmd+
   #:+lua-function-call-cmd+ #:+lua-bytecode-call-cmd+ #:+lua-call-cmd+
   #:+in-stream-cmd+ #:+begin-group-cmd+ #:+end-group-cmd+
   #:+omit-cmd+ #:+ex-space-cmd+ #:+boundary-cmd+
   #:+radical-cmd+ #:+super-sub-script-cmd+ #:+no-super-sub-script-cmd+
   #:+math-shift-cs-cmd+ #:+end-cs-name-cmd+ #:+char-ghost-cmd+
   #:+assign-local-box-cmd+ #:+char-given-cmd+ #:+math-given-cmd+
   #:+xmath-given-cmd+ #:+last-item-cmd+ #:+toks-register-cmd+
   #:+assign-toks-cmd+ #:+assign-int-cmd+ #:+assign-attr-cmd+
   #:+assign-dimen-cmd+ #:+assign-glue-cmd+ #:+assign-mu-glue-cmd+
   #:+assign-font-dimen-cmd+ #:+assign-font-int-cmd+ #:+assign-hang-indent-cmd+
   #:+set-aux-cmd+ #:+set-prev-graf-cmd+ #:+set-page-dimen-cmd+
   #:+set-page-int-cmd+ #:+set-box-dimen-cmd+ #:+set-tex-shape-cmd+
   #:+set-etex-shape-cmd+ #:+def-char-code-cmd+ #:+def-del-code-cmd+
   #:+extdef-math-code-cmd+ #:+extdef-del-code-cmd+ #:+def-family-cmd+
   #:+set-math-param-cmd+ #:+set-font-cmd+ #:+def-font-cmd+
   #:+register-cmd+ #:+assign-box-direction-cmd+ #:+assign-box-dir-cmd+
   #:+assign-direction-cmd+ #:+assign-dir-cmd+ #:+combine-toks-cmd+
   #:+advance-cmd+ #:+multiply-cmd+ #:+divide-cmd+
   #:+prefix-cmd+ #:+let-cmd+ #:+shorthand-def-cmd+
   #:+def-lua-call-cmd+ #:+read-to-cs-cmd+ #:+def-cmd+
   #:+set-box-cmd+ #:+hyph-data-cmd+ #:+set-interaction-cmd+
   #:+letterspace-font-cmd+ #:+expand-font-cmd+ #:+copy-font-cmd+
   #:+set-font-id-cmd+ #:+undefined-cs-cmd+ #:+expand-after-cmd+
   #:+no-expand-cmd+ #:+input-cmd+ #:+lua-expandable-call-cmd+
   #:+lua-local-call-cmd+ #:+if-test-cmd+ #:+fi-or-else-cmd+
   #:+cs-name-cmd+ #:+convert-cmd+ #:+variable-cmd+
   #:+feedback-cmd+ #:+the-cmd+ #:+top-bot-mark-cmd+
   #:+call-cmd+ #:+long-call-cmd+ #:+outer-call-cmd+
   #:+long-outer-call-cmd+ #:+end-template-cmd+ #:+dont-expand-cmd+
   #:+glue-ref-cmd+ #:+shape-ref-cmd+ #:+box-ref-cmd+
   #:+data-cmd+ #:+escape-cmd+ #:+out-param-cmd+
   #:+ignore-cmd+ #:+active-char-cmd+ #:+match-cmd+
   #:+comment-cmd+ #:+end-match-cmd+ #:+invalid-char-cmd+
   #:+max-char-code-cmd+ #:+min-internal-cmd+ #:+max-non-prefixed-command-cmd+
   #:+max-internal-cmd+ #:+max-command-cmd+ #:+last-cmd+
   #:+bottom-level+ #:+simple-group+ #:+hbox-group+
   #:+adjusted-hbox-group+ #:+vbox-group+ #:+vtop-group+
   #:+align-group+ #:+no-align-group+ #:+output-group+
   #:+math-group+ #:+disc-group+ #:+insert-group+
   #:+vcenter-group+ #:+math-choice-group+ #:+semi-simple-group+
   #:+math-shift-group+ #:+math-left-group+ #:+local-box-group+
   #:+split-off-group+ #:+split-keep-group+ #:+preamble-group+
   #:+align-set-group+ #:+fin-row-group+
   #:+hash-size+ #:+hash-prime+ #:+font-base+
   #:+biggest-reg+ #:+number-regs+ #:+number-attrs+
   #:+biggest-char+ #:+too-big-char+ #:+special-char+
   #:+number-fonts+ #:+null-cs+ #:+hash-base+
   #:+frozen-control-sequence+ #:+frozen-protection+ #:+frozen-cr+
   #:+frozen-end-group+ #:+frozen-right+ #:+frozen-fi+
   #:+frozen-end-template+ #:+frozen-endv+ #:+frozen-relax+
   #:+end-write+ #:+frozen-dont-expand+ #:+frozen-primitive+
   #:+frozen-special+ #:+frozen-null-font+ #:+font-id-base+
   #:+undefined-control-sequence+ #:+glue-base+ #:+glue-pars+
   #:+skip-base+ #:+mu-skip-base+ #:+local-base+
   #:+par-shape-loc+ #:+output-routine-loc+ #:+every-par-loc+
   #:+every-math-loc+ #:+every-display-loc+ #:+every-hbox-loc+
   #:+every-vbox-loc+ #:+every-job-loc+ #:+every-cr-loc+
   #:+err-help-loc+ #:+every-eof-loc+ #:+backend-toks-base+
   #:+backend-toks-last+ #:+toks-base+ #:+etex-pen-base+
   #:+inter-line-penalties-loc+ #:+club-penalties-loc+ #:+widow-penalties-loc+
   #:+display-widow-penalties-loc+ #:+etex-pens+ #:+local-left-box-base+
   #:+local-right-box-base+ #:+box-base+ #:+cur-font-loc+
   #:+internal-math-param-base+ #:+cat-code-base+ #:+lc-code-base+
   #:+uc-code-base+ #:+sf-code-base+ #:+math-code-base+
   #:+int-base+ #:+tex-int-pars+ #:+mathoption-int-base+
   #:+backend-int-base+ #:+backend-int-last+ #:+int-pars+
   #:+dir-base+ #:+count-base+ #:+attribute-base+
   #:+del-code-base+ #:+dimen-base+ #:+backend-dimen-base+
   #:+backend-dimen-last+ #:+dimen-pars+ #:+scaled-base+
   #:+eqtb-size+ #:+level-zero+ #:+level-one+
   #:+restore-old-value+ #:+restore-zero+ #:+insert-token+
   #:+level-boundary+ #:+saved-line+ #:+saved-adjust+
   #:+saved-insert+ #:+saved-disc+ #:+saved-boxtype+
   #:+saved-textdir+ #:+saved-eqno+ #:+saved-choices+
   #:+saved-math+ #:+saved-boxcontext+ #:+saved-boxspec+
   #:+saved-boxdir+ #:+saved-boxattr+ #:+saved-boxpack+
   #:+saved-attrlist+ #:+saved-eqtb+
   #:+line-skip-code+ #:+baseline-skip-code+ #:+par-skip-code+
   #:+above-display-skip-code+ #:+below-display-skip-code+ #:+above-display-short-skip-code+
   #:+below-display-short-skip-code+ #:+left-skip-code+ #:+right-skip-code+
   #:+top-skip-code+ #:+split-top-skip-code+ #:+tab-skip-code+
   #:+space-skip-code+ #:+xspace-skip-code+ #:+par-fill-skip-code+
   #:+math-skip-code+ #:+thin-mu-skip-code+ #:+med-mu-skip-code+
   #:+thick-mu-skip-code+ #:+pretolerance-code+ #:+tolerance-code+
   #:+line-penalty-code+ #:+hyphen-penalty-code+ #:+ex-hyphen-penalty-code+
   #:+club-penalty-code+ #:+widow-penalty-code+ #:+display-widow-penalty-code+
   #:+broken-penalty-code+ #:+bin-op-penalty-code+ #:+rel-penalty-code+
   #:+pre-display-penalty-code+ #:+post-display-penalty-code+ #:+inter-line-penalty-code+
   #:+double-hyphen-demerits-code+ #:+final-hyphen-demerits-code+ #:+adj-demerits-code+
   #:+mag-code+ #:+delimiter-factor-code+ #:+looseness-code+
   #:+time-code+ #:+day-code+ #:+month-code+
   #:+year-code+ #:+show-box-breadth-code+ #:+show-box-depth-code+
   #:+hbadness-code+ #:+vbadness-code+ #:+pausing-code+
   #:+tracing-online-code+ #:+tracing-macros-code+ #:+tracing-stats-code+
   #:+tracing-paragraphs-code+ #:+tracing-pages-code+ #:+tracing-output-code+
   #:+tracing-lost-chars-code+ #:+tracing-commands-code+ #:+tracing-restores-code+
   #:+uc-hyph-code+ #:+output-penalty-code+ #:+max-dead-cycles-code+
   #:+hang-after-code+ #:+floating-penalty-code+ #:+global-defs-code+
   #:+cur-fam-code+ #:+escape-char-code+ #:+default-hyphen-char-code+
   #:+default-skew-char-code+ #:+end-line-char-code+ #:+new-line-char-code+
   #:+language-code+ #:+left-hyphen-min-code+ #:+right-hyphen-min-code+
   #:+holding-inserts-code+ #:+error-context-lines-code+ #:+local-inter-line-penalty-code+
   #:+local-broken-penalty-code+ #:+no-local-whatsits-code+ #:+no-local-dirs-code+
   #:+disable-lig-code+ #:+disable-kern-code+ #:+disable-space-code+
   #:+cat-code-table-code+ #:+output-box-code+ #:+cur-lang-code+
   #:+ex-hyphen-char-code+ #:+hyphenation-min-code+ #:+adjust-spacing-code+
   #:+protrude-chars-code+ #:+output-mode-code+ #:+draft-mode-code+
   #:+tracing-fonts-code+ #:+tracing-assigns-code+ #:+tracing-groups-code+
   #:+tracing-ifs-code+ #:+tracing-scan-tokens-code+ #:+tracing-nesting-code+
   #:+pre-display-direction-code+ #:+last-line-fit-code+ #:+saving-vdiscards-code+
   #:+saving-hyph-codes-code+ #:+suppress-fontnotfound-error-code+ #:+suppress-long-error-code+
   #:+suppress-ifcsname-error-code+ #:+suppress-outer-error-code+ #:+suppress-mathpar-error-code+
   #:+math-eqno-gap-step-code+ #:+math-display-skip-mode-code+ #:+math-scripts-mode-code+
   #:+math-nolimits-mode-code+ #:+math-rules-mode-code+ #:+math-rules-fam-code+
   #:+math-italics-mode-code+ #:+synctex-code+ #:+shape-mode-code+
   #:+first-valid-language-code+ #:+hyphenation-bounds-code+ #:+math-skip-mode-code+
   #:+math-pre-display-gap-factor-code+ #:+hyphen-penalty-mode-code+ #:+automatic-hyphen-penalty-code+
   #:+explicit-hyphen-penalty-code+ #:+automatic-hyphen-mode-code+ #:+compound-hyphen-mode-code+
   #:+break-after-dir-mode-code+ #:+exception-penalty-code+ #:+pre-bin-op-penalty-code+
   #:+pre-rel-penalty-code+ #:+math-penalties-mode-code+ #:+math-delimiters-mode-code+
   #:+math-script-box-mode-code+ #:+math-script-char-mode-code+ #:+math-rule-thickness-mode-code+
   #:+math-flatten-mode-code+ #:+copy-lua-input-nodes-code+ #:+suppress-primitive-error-code+
   #:+fixup-boxes-code+ #:+glyph-dimensions-code+ #:+math-defaults-mode-code+
   #:+discretionary-ligature-mode-code+ #:+partoken-context-code+ #:+show-stream-code+
   #:+math-eq-dir-mode-code+ #:+var-fam-code+ #:+ignore-primitive-error-code+
   #:+math-empty-display-mode-code+ #:+math-option-code+ #:+mathoption-int-base-code+
   #:+mathoption-int-last-code+ #:+backend-int-base-code+ #:+backend-int-last-code+
   #:+page-direction-code+ #:+body-direction-code+ #:+par-direction-code+
   #:+text-direction-code+ #:+math-direction-code+ #:+line-direction-code+
   #:+par-indent-code+ #:+math-surround-code+ #:+line-skip-limit-code+
   #:+hsize-code+ #:+vsize-code+ #:+max-depth-code+
   #:+split-max-depth-code+ #:+box-max-depth-code+ #:+hfuzz-code+
   #:+vfuzz-code+ #:+delimiter-shortfall-code+ #:+null-delimiter-space-code+
   #:+script-space-code+ #:+pre-display-size-code+ #:+display-width-code+
   #:+display-indent-code+ #:+overfull-rule-code+ #:+hang-indent-code+
   #:+h-offset-code+ #:+v-offset-code+ #:+emergency-stretch-code+
   #:+page-left-offset-code+ #:+page-top-offset-code+ #:+page-right-offset-code+
   #:+page-bottom-offset-code+ #:+px-dimen-code+ #:+page-width-code+
   #:+page-height-code+ #:+max-group-code+ #:+math-use-current-family-code+
   #:+math-param-quad+ #:+math-param-axis+ #:+math-param-operator-size+
   #:+math-param-overbar-kern+ #:+math-param-overbar-rule+ #:+math-param-overbar-vgap+
   #:+math-param-underbar-kern+ #:+math-param-underbar-rule+ #:+math-param-underbar-vgap+
   #:+math-param-radical-kern+ #:+math-param-radical-rule+ #:+math-param-radical-vgap+
   #:+math-param-radical-degree-before+ #:+math-param-radical-degree-after+ #:+math-param-radical-degree-raise+
   #:+math-param-stack-vgap+ #:+math-param-stack-num-up+ #:+math-param-stack-denom-down+
   #:+math-param-fraction-rule+ #:+math-param-fraction-num-vgap+ #:+math-param-fraction-num-up+
   #:+math-param-fraction-denom-vgap+ #:+math-param-fraction-denom-down+ #:+math-param-fraction-del-size+
   #:+math-param-skewed-fraction-hgap+ #:+math-param-skewed-fraction-vgap+ #:+math-param-limit-above-vgap+
   #:+math-param-limit-above-bgap+ #:+math-param-limit-above-kern+ #:+math-param-limit-below-vgap+
   #:+math-param-limit-below-bgap+ #:+math-param-limit-below-kern+ #:+math-param-nolimit-sub-factor+
   #:+math-param-nolimit-sup-factor+ #:+math-param-under-delimiter-vgap+ #:+math-param-under-delimiter-bgap+
   #:+math-param-over-delimiter-vgap+ #:+math-param-over-delimiter-bgap+ #:+math-param-sub-shift-drop+
   #:+math-param-sup-shift-drop+ #:+math-param-sub-shift-down+ #:+math-param-sub-sup-shift-down+
   #:+math-param-sub-top-max+ #:+math-param-sup-shift-up+ #:+math-param-sup-bottom-min+
   #:+math-param-sup-sub-bottom-max+ #:+math-param-subsup-vgap+ #:+math-param-space-after-script+
   #:+math-param-connector-overlap-min+ #:+math-param-ord-ord-spacing+ #:+math-param-ord-op-spacing+
   #:+math-param-ord-bin-spacing+ #:+math-param-ord-rel-spacing+ #:+math-param-ord-open-spacing+
   #:+math-param-ord-close-spacing+ #:+math-param-ord-punct-spacing+ #:+math-param-ord-inner-spacing+
   #:+math-param-op-ord-spacing+ #:+math-param-op-op-spacing+ #:+math-param-op-bin-spacing+
   #:+math-param-op-rel-spacing+ #:+math-param-op-open-spacing+ #:+math-param-op-close-spacing+
   #:+math-param-op-punct-spacing+ #:+math-param-op-inner-spacing+ #:+math-param-bin-ord-spacing+
   #:+math-param-bin-op-spacing+ #:+math-param-bin-bin-spacing+ #:+math-param-bin-rel-spacing+
   #:+math-param-bin-open-spacing+ #:+math-param-bin-close-spacing+ #:+math-param-bin-punct-spacing+
   #:+math-param-bin-inner-spacing+ #:+math-param-rel-ord-spacing+ #:+math-param-rel-op-spacing+
   #:+math-param-rel-bin-spacing+ #:+math-param-rel-rel-spacing+ #:+math-param-rel-open-spacing+
   #:+math-param-rel-close-spacing+ #:+math-param-rel-punct-spacing+ #:+math-param-rel-inner-spacing+
   #:+math-param-open-ord-spacing+ #:+math-param-open-op-spacing+ #:+math-param-open-bin-spacing+
   #:+math-param-open-rel-spacing+ #:+math-param-open-open-spacing+ #:+math-param-open-close-spacing+
   #:+math-param-open-punct-spacing+ #:+math-param-open-inner-spacing+ #:+math-param-close-ord-spacing+
   #:+math-param-close-op-spacing+ #:+math-param-close-bin-spacing+ #:+math-param-close-rel-spacing+
   #:+math-param-close-open-spacing+ #:+math-param-close-close-spacing+ #:+math-param-close-punct-spacing+
   #:+math-param-close-inner-spacing+ #:+math-param-punct-ord-spacing+ #:+math-param-punct-op-spacing+
   #:+math-param-punct-bin-spacing+ #:+math-param-punct-rel-spacing+ #:+math-param-punct-open-spacing+
   #:+math-param-punct-close-spacing+ #:+math-param-punct-punct-spacing+ #:+math-param-punct-inner-spacing+
   #:+math-param-inner-ord-spacing+ #:+math-param-inner-op-spacing+ #:+math-param-inner-bin-spacing+
   #:+math-param-inner-rel-spacing+ #:+math-param-inner-open-spacing+ #:+math-param-inner-close-spacing+
   #:+math-param-inner-punct-spacing+ #:+math-param-inner-inner-spacing+
   #:+display-style+ #:+cramped-display-style+ #:+text-style+
   #:+cramped-text-style+ #:+script-style+ #:+cramped-script-style+
   #:+script-script-style+ #:+cramped-script-script-style+
   ;; end generated codes
   ))
