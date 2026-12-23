(in-package #:lisptex.luakpse.tests)

;;; What TeX Live's patches change in Lua 5.3.6: lctype.h makes every byte above 127 a letter.

(defun gen-identifier ()
  (generator
   (map (lambda (head tail)
          (map 'string #'code-char (cons head tail)))
        (one-of (pick 97 95 90) (generator (integer 128 255)))
        (generator (list (one-of (pick 97 48 95) (generator (integer 128 255)))
                         :max-length 5)))))

(defun gen-chunk ()
  "Source as raw bytes, one character per byte."
  (one-of
   (formatted "local ~A = 1 return ~A" (gen-identifier) (gen-identifier))
   (formatted "~A = 2 return _G[\"~A\"], ~A" (gen-identifier) (gen-identifier) (gen-identifier))
   (formatted "local t = {~A = 3} return t.~A" (gen-identifier) (gen-identifier))
   (formatted "goto ~A ::~A:: return 4" (gen-identifier) (gen-identifier))
   (formatted "local function ~A(~A) return ~A end return ~A(5)"
              (gen-identifier) (gen-identifier) (gen-identifier) (gen-identifier))
   (formatted "return ~A~A" (pick "3" "0x1" "3." "3e2") (gen-identifier))
   (formatted "return 1 ~A" (gen-identifier))
   (formatted "local x <~A> = 1" (gen-identifier))
   (formatted "return tonumber(\"~A~A\")" (pick "3" "0x1" "") (gen-identifier))
   (formatted "return~Alocal" (pick (string (code-char 160))
                                    (map 'string #'code-char '(194 160))))
   (formatted "return ('~A'):find('%f[%a]'), ('~A'):match('^%w*')"
              (gen-identifier) (gen-identifier))))

(defun byte-literal (bytes)
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for char across bytes
          do (format out "\\~3,'0D" (char-code char)))
    (write-char #\" out)))

(define-test prop-lua-patches
  :parent lisptex-luakpse-suite
  (with-scratch
    (true (check-cases :texlua (generator (list (gen-chunk)))
                       (lambda (chunks)
                         (steps (loop for chunk in chunks
                                      collect (format nil "assert(load(~A, '=chunk'))()"
                                                      (byte-literal chunk)))))))))
