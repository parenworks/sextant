(in-package #:triage)

(defun publish-priority (priority label)
  (fx:with-transaction
    (setf (fx:cell-value priority) :normal)
    (setf (fx:cell-value priority) label)))

(defun deferred-import (board label)
  (let* ((priority (fx:make-cell :high))
         (jobs (sb-concurrency:make-mailbox))
         (effect (fx:make-effect
                  (list priority) (lambda (value) (import-project board value))
                  :scheduler (sextant.lattice:effect-scheduler
                              (lambda (job) (sb-concurrency:send-message jobs job))))))
    (unwind-protect
         (progn
           (sextant.runtime:with-trace-request () (publish-priority priority label))
           ;; The writer has returned before the worker starts.
           (sb-thread:join-thread
            (sb-thread:make-thread
             (lambda ()
               (sextant.runtime:with-debugging
                 (funcall (sb-concurrency:receive-message jobs))))
             :name "Triage effect")))
      (fx:dispose effect))))
