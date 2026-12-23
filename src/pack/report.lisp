(in-package :lisptex.pack)

(defgeneric put-fresh-line (printer)
  (:documentation "print_nlp: a line break unless the output is at the start of a line.")
  (:method ((printer stream-printer)) (fresh-line (printer-stream printer))))

(defgeneric begin-diagnostic (printer)
  (:documentation "Send what follows only to the log unless \\tracingonline is positive.")
  (:method (printer) (declare (ignore printer)) nil))

(defgeneric end-diagnostic (printer blank-line)
  (:documentation "Undo BEGIN-DIAGNOSTIC after ending the line, adding an empty one if BLANK-LINE.")
  (:method (printer blank-line)
    (put-fresh-line printer)
    (when blank-line (put-line-break printer))))

(defun put-problem (printer kind amount box-name excess-name)
  (put-line-break printer)
  (put-fresh-line printer)
  (put-text printer (format nil "~:(~a~) \\~a (~:[badness ~;~]" kind box-name
                            (eq kind :overfull)))
  (cond ((eq kind :overfull) (put-scaled printer amount) (put-text printer excess-name))
        (t (put-integer printer amount))))

(defun put-line-numbers (packer paragraphs)
  "Where the problem is. PARAGRAPHS says whether a positive first line means a paragraph."
  (let ((printer (packer-printer packer)) (first (packer-begin-line packer)))
    (cond ((zerop first) (put-text printer ") detected at line "))
          (t
           (put-text printer (if (and paragraphs (plusp first))
                                 ") in paragraph at lines "
                                 ") in alignment at lines "))
           (put-integer printer (abs first))
           (put-text printer "--")))
    (put-integer printer (packer-line packer))))

(defun put-output-active (printer)
  (put-text printer ") has occurred while \\output is active"))

(defun put-diagnostic-box (printer box)
  (begin-diagnostic printer)
  (show-box printer box)
  (end-diagnostic printer t))

(defun report-hbox (packer box kind amount)
  (let ((printer (packer-printer packer)))
    (when printer
      (put-problem printer kind amount "hbox" "pt too wide")
      (if (packer-output-active packer)
          (put-output-active printer)
          (put-line-numbers packer t))
      (put-line-break printer)
      (setf (printer-short-display-font printer) 0)
      (short-display printer (box-list box))
      (put-line-break printer)
      (put-diagnostic-box printer box))))

(defun report-vbox (packer box kind amount)
  (let ((printer (packer-printer packer)))
    (when printer
      (put-problem printer kind amount "vbox" "pt too high")
      (cond ((packer-output-active packer) (put-output-active printer))
            (t (put-line-numbers packer nil) (put-line-break printer)))
      (put-diagnostic-box printer box))))

(defun reportable-p (kind amount bad-limit fuzz)
  (if (eq kind :overfull)
      (or (> amount fuzz) (< bad-limit 100))
      (> amount bad-limit)))

(defun call-quality-hook (packer hook box kind amount)
  (funcall hook kind amount box (abs (packer-begin-line packer)) (packer-line packer)))
