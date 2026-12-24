;;;; A C function in machine code. Library functions have to be C functions for Lua: a tail call of a
;;;; Lua function takes the frame of its caller, and luaL_error then has no position to report. A
;;;; Lisp callback cannot raise the error itself, as lua_error must not jump over Lisp frames.
(in-package #:lisptex.lua)

(defconstant +page-size+ 4096)
(defconstant +library-function-level+ #+x86-64 0 #-x86-64 1
  "The level lua_getstack gives the function made by LUA-PUSH-FUNCTION while it runs.")

#+x86-64
(defun %trampoline-code (dispatch raise)
  "int f(lua_State *L) { int n = dispatch(L); return n < 0 ? raise(L) : n; }"
  (flet ((address (pointer)
           (loop with address = (cffi:pointer-address pointer)
                 for position from 0 below 64 by 8 collect (ldb (byte 8 position) address))))
    `(#x53                              ; push rbx
      #x48 #x89 #xFB                    ; mov rbx, rdi
      #x48 #xB8 ,@(address dispatch)    ; mov rax, dispatch
      #xFF #xD0                         ; call rax
      #x85 #xC0                         ; test eax, eax
      #x78 #x02                         ; js +2
      #x5B #xC3                         ; pop rbx; ret
      #x48 #x89 #xDF                    ; mov rdi, rbx
      #x48 #xB8 ,@(address raise)       ; mov rax, raise
      #xFF #xD0)))                      ; call rax

(defun %make-trampoline (dispatch raise)
  "A page with the C function, or NIL on a processor there is no code for."
  (declare (ignorable dispatch raise))
  #-x86-64 nil
  #+x86-64
  (let ((page (sb-posix:mmap nil +page-size+ (logior sb-posix:prot-read sb-posix:prot-write)
                             (logior sb-posix:map-private sb-posix:map-anon) -1 0)))
    (loop for octet in (%trampoline-code dispatch raise)
          for offset from 0
          do (setf (sb-sys:sap-ref-8 page offset) octet))
    (sb-posix:mprotect page +page-size+ (logior sb-posix:prot-read sb-posix:prot-exec))
    page))

(defun %free-trampoline (page)
  (when page (sb-posix:munmap page +page-size+)))
