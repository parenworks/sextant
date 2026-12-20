(in-package :cl-user)

(defun step-demo (x)
  (declare (optimize (debug 3) (speed 0)))
  (let ((n (1+ x)))
    (* 2 n)))

(format t "Stepped: ~D~%" (step (+ (step-demo 10) 1)))
