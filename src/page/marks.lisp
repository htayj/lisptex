(in-package :lisptex.page)

(deftype mark-kind () '(member :top :first :bot :split-first :split-bot))

(defstruct (marks (:constructor %make-marks))
  "The five marks of every class in use. A mark that is set may hold an empty token list, which
is not the same as a mark that is not set."
  (host nil)
  (top (make-hash-table) :type hash-table)
  (first (make-hash-table) :type hash-table)
  (bot (make-hash-table) :type hash-table)
  (split-first (make-hash-table) :type hash-table)
  (split-bot (make-hash-table) :type hash-table))

(defun make-marks (&optional host)
  "HOST counts the references to token lists, if it cares."
  (%make-marks :host host))

(defun marks-table (marks kind)
  (declare (type mark-kind kind))
  (ecase kind
    (:top (marks-top marks))
    (:first (marks-first marks))
    (:bot (marks-bot marks))
    (:split-first (marks-split-first marks))
    (:split-bot (marks-split-bot marks))))

(defun mark-text (marks kind class)
  "The token list of the mark and whether it is set."
  (gethash class (marks-table marks kind)))

(defun delete-mark (marks kind class)
  (let ((table (marks-table marks kind)))
    (multiple-value-bind (tokens present) (gethash class table)
      (when present
        (release-tokens (marks-host marks) tokens)
        (remhash class table)))))

(defun set-mark (marks kind class tokens)
  (delete-mark marks kind class)
  (retain-tokens (marks-host marks) tokens)
  (setf (gethash class (marks-table marks kind)) tokens))

(defun mark-classes (marks kind)
  (sort (loop for class being the hash-keys of (marks-table marks kind) collect class) #'<))

(defun clear-marks (marks &rest kinds)
  (dolist (kind kinds)
    (dolist (class (mark-classes marks kind))
      (delete-mark marks kind class))))
