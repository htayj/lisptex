(in-package #:lisptex.lualibs.tests)

(defmacro define-call-property (name generator &key (setup "") clear trials)
  `(define-test ,name
     :parent lisptex-lualibs-suite
     (with-bench ()
       (true (check-calls ,generator
                          (lambda (calls) (lua-steps calls :setup ,setup))
                          :clear ,clear
                          ,@(when trials `(:trials ,trials)))))))

(define-call-property prop-string-extensions (gen-string-extension-steps))
(define-call-property prop-string (gen-string-steps))
(define-call-property prop-utf8 (gen-utf8-steps))
(define-call-property prop-unicode (gen-unicode-steps))
(define-call-property prop-math (gen-math-steps))
(define-call-property prop-bit32 (gen-bit32-steps))
(define-call-property prop-base (gen-base-steps))
(define-call-property prop-digests (gen-digest-steps))
(define-call-property prop-zlib (gen-zlib-steps))
(define-call-property prop-zlib-streams (gen-stream-steps) :setup *stream-setup*)
(define-call-property prop-gzip (gen-gzip-steps) :setup *gzip-setup* :clear t
  :trials (ceiling *trials* 2))
(define-call-property prop-sio (gen-sio-steps))
(define-call-property prop-lua (gen-lua-steps) :setup *lua-setup*)
(define-call-property prop-lfs (gen-lfs-steps) :setup *lfs-setup* :clear t
  :trials (ceiling *trials* 2))
(define-call-property prop-os (gen-os-steps) :setup *os-setup* :clear t
  :trials (ceiling *trials* 4))
(define-call-property prop-lpeg (gen-lpeg-steps))

(define-test prop-fio
  :parent lisptex-lualibs-suite
  (with-bench ()
    (true (check-calls (gen-fio-case)
                       (lambda (case)
                         (destructuring-bind (contents calls) case
                           (lua-steps calls
                                      :setup (format nil "write('data', ~A)
local closed = io.open('data') closed:close()
local f = io.open('data', 'rb')"
                                                     (lua-string-literal contents)))))))))
