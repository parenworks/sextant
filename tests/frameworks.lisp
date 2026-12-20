(in-package :cl-user)

(defun framework-objects ()
  (let ((cell (fluxion.cells:make-cell 41)))
    (vector (kairos/datom:make-datom 17 :project/title "Test" 92)
            (fluxion.cells:make-computed (lambda () (1+ (fluxion.cells:cell-value cell))))
            (make-instance 'fluxion.components:component :id "demo"))))
