(defpackage #:lisptex.lua
  (:use #:cl)
  (:export
   ;; Constants
   #:+lua-version-num+
   #:+lua-multret+
   #:+lua-registryindex+
   #:+lua-ridx-mainthread+
   #:+lua-ridx-globals+
   #:+lua-ok+
   #:+lua-yield+
   #:+lua-errrun+
   #:+lua-errsyntax+
   #:+lua-errmem+
   #:+lua-errgcmm+
   #:+lua-errerr+
   #:+lua-errfile+
   #:+lua-tnone+
   #:+lua-tnil+
   #:+lua-tboolean+
   #:+lua-tlightuserdata+
   #:+lua-tnumber+
   #:+lua-tstring+
   #:+lua-ttable+
   #:+lua-tfunction+
   #:+lua-tuserdata+
   #:+lua-tthread+
   #:+lua-gcstop+
   #:+lua-gcrestart+
   #:+lua-gccollect+
   #:+lua-gccount+
   #:+lua-gccountb+
   #:+lua-gcstep+
   #:+lua-gcsetpause+
   #:+lua-gcsetstepmul+
   #:+lua-gcisrunning+
   #:+lua-noref+
   #:+lua-refnil+

   ;; Conditions & signaling
   #:lua-condition
   #:lua-condition-state
   #:lua-condition-status
   #:lua-condition-message
   #:lua-condition-traceback
   #:lua-condition-error-object
   #:lua-syntax-error
   #:lua-runtime-error
   #:lua-memory-error
   #:lua-gc-error
   #:lua-handler-error
   #:lua-file-error
   #:lua-argument-error
   #:lua-state-closed-error
   #:lua-raise-error
   #:lua-error
   #:lua-raise

   ;; State lifecycle
   #:lua-state
   #:lua-state-p
   #:lua-state-ptr
   #:lua-state-open-p
   #:make-lua-state
   #:close-lua-state
   #:with-lua-state
   #:lua-version
   #:lua-gc
   #:lua-collect-garbage
   #:lua-handle-count

   ;; Stack manipulation
   #:lua-get-top
   #:lua-set-top
   #:lua-pop
   #:lua-push-value
   #:lua-rotate
   #:lua-copy
   #:lua-insert
   #:lua-remove
   #:lua-replace
   #:lua-abs-index
   #:lua-check-stack
   #:with-lua-stack-guard

   ;; Type inspection
   #:lua-type
   #:lua-type-code
   #:lua-type-name
   #:lua-nil-p
   #:lua-boolean-p
   #:lua-number-p
   #:lua-integer-p
   #:lua-string-p
   #:lua-table-p
   #:lua-function-p
   #:lua-userdata-p
   #:lua-lightuserdata-p
   #:lua-thread-p
   #:lua-none-p
   #:lua-none-or-nil-p

   ;; Push primitives
   #:lua-push-nil
   #:lua-push-boolean
   #:lua-push-integer
   #:lua-push-number
   #:lua-push-string
   #:lua-push-bytes
   #:lua-push-lightuserdata
   #:lua-push-global-table
   #:lua-create-table
   #:lua-new-table

   ;; Access primitives
   #:lua-to-boolean
   #:lua-to-integer
   #:lua-to-number
   #:lua-to-string
   #:lua-to-bytes
   #:lua-to-pointer
   #:lua-raw-len

   ;; Table, global, and metatable operations
   #:lua-raw-get
   #:lua-raw-set
   #:lua-raw-get-i
   #:lua-raw-set-i
   #:lua-get-table
   #:lua-set-table
   #:lua-get-field
   #:lua-set-field
   #:lua-get-i
   #:lua-set-i
   #:lua-get-global
   #:lua-set-global
   #:lua-next
   #:lua-get-metatable
   #:lua-set-metatable
   #:lua-get-uservalue
   #:lua-set-uservalue
   #:lua-raw-equal-p
   #:lua-equal-p
   #:lua-less-than-p
   #:lua-len

   ;; Registry references
   #:lua-ref-object
   #:lua-ref-p
   #:lua-ref-id
   #:lua-ref-valid-p
   #:lua-ref
   #:lua-unref
   #:lua-push-ref
   #:with-lua-ref
   #:lua-raw-ref
   #:lua-raw-unref
   #:lua-push-raw-ref
   #:lua-private-ref #:lua-private-unref #:lua-push-private-ref
   #:lua-registry-state #:lua-pad-registry

   ;; Lisp <-> Lua conversion
   #:lua-push-lisp
   #:lua-to-lisp

   ;; Octet strings
   #:octets
   #:lua-string-designator
   #:lua-octets
   #:lua-text
   #:lua-key-equal
   #:make-lua-table

   ;; Callbacks / Lisp functions in Lua
   #:lua-push-function #:+library-function-level+
   #:lua-push-lisp-function
   #:lua-register-function
   #:lua-wrap-lisp-function

   ;; Userdata with metatables
   #:lua-register-metatable
   #:define-lua-metatable
   #:install-lua-metatable
   #:lua-push-userdata
   #:lua-check-userdata
   #:lua-test-userdata
   #:lua-userdata-object
   #:lua-userdata-valid-p

   ;; Loading, calling, and evaluating chunks
   #:lua-load-string
   #:lua-load-bytes
   #:lua-load-file
   #:lua-pcall #:lua-raw-pcall #:*return-to-lua-hook*
   #:lua-call
   #:lua-eval
   #:lua-do-string
   #:lua-do-file
   #:lua-call-global
   #:lua-call-ref

   ;; Declarative library macro
   #:define-lua-library
   #:install-lua-library
   #:lua-register-library))
