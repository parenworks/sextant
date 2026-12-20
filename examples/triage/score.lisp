;;;; A deliberately small import format: issue states and a priority label.
(defpackage #:triage
  (:use #:cl))
(in-package #:triage)

(defun open-count (states)
  (count :open states))

(declaim (notinline priority-weight))
(defun priority-weight (label)
  (case label
    (:normal 1)
    (:high 2)
    (:critical 4)))
