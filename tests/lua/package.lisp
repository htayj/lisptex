(defpackage #:lisptex.lua.tests
  (:use #:cl #:parachute #:lisptex.lua)
  (:shadowing-import-from #:parachute #:true #:false)
  (:import-from #:check-it #:tuple)
  (:export #:lisptex-lua-suite))
