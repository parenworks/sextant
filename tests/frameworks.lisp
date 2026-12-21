(in-package :cl-user)

(defun framework-objects ()
  (let ((cell (fluxion.cells:make-cell 41)))
    (vector (kairos/datom:make-datom 17 :project/title "Test" 92)
            (fluxion.cells:make-computed (lambda () (1+ (fluxion.cells:cell-value cell))))
            (make-instance 'fluxion.components:component :id "demo"))))

(defun effect-write (source value)
  (fluxion.cells:with-transaction
    (setf (fluxion.cells:cell-value source) :intermediate)
    (setf (fluxion.cells:cell-value source) value)))

(defun effect-delivery (value)
  (values value :delivered))

(defun exercise-effects ()
  (let* ((source (fluxion.cells:make-cell nil))
         (owner (fluxion.cells:make-resource-scope))
         (jobs nil)
         (seen nil)
         (handle (fluxion.cells:make-effect
                  (list source)
                  (lambda (v) (push (multiple-value-list (effect-delivery v)) seen))
                  :owner owner :scheduler (sextant.lattice:effect-scheduler
                                           (lambda (job) (push job jobs))))))
    (dolist (value '(:first :second :cancelled))
      (sextant.runtime:with-trace-request () (effect-write source value)))
    (assert (= (length jobs) 3))
    (funcall (second jobs))
    (funcall (third jobs))
    (fluxion.cells:dispose owner)
    (funcall (first jobs))
    (assert (and (fluxion.cells:disposed-p handle)
                 (equal seen '((:first :delivered) (:second :delivered)))))
    :effects-checked))
