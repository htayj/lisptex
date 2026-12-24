(in-package :lisptex.main)

(defun install-pdfe-libraries (state libraries)
  (declare (ignore libraries))
  (lisptex.pdfe:open-pdfe-library state :warning #'lisptex.engine::normal-warning))

(lisptex.engine:register-lua-library "pdfe" 'install-pdfe-libraries)
