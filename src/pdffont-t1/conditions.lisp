(in-package :lisptex.pdffont-t1)

(define-condition message ()
  ((category :initarg :category :reader message-category)
   (text :initarg :text :reader message-text))
  (:report (lambda (condition stream)
             (format stream "(~a): ~a" (message-category condition) (message-text condition)))))

(define-condition pdffont-error (message error) ())

(define-condition pdffont-warning (message warning) ())

(defun fail (category control &rest arguments)
  (error 'pdffont-error :category category :text (apply #'format nil control arguments)))

(defun complain (category control &rest arguments)
  (warn 'pdffont-warning :category category :text (apply #'format nil control arguments)))
