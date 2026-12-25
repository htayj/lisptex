(in-package #:lisptex.texlib)

(defun install-libraries ()
  "Make every run of the engine open the tex, token, callback, status and texio libraries."
  (register-lua-library "tex" #'install-tex-library)
  (register-lua-library "token" #'install-token-library)
  (register-lua-library "callback" #'install-callback-library)
  (register-lua-library "status" #'install-status-library)
  (register-lua-library "texio" #'install-texio-library)
  (register-lua-library "pdf" #'install-pdf-library)
  (register-lua-library "img" #'install-img-library))

(install-libraries)
