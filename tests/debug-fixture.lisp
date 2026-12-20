(in-package :cl-user)

(defclass fixture-project ()
  ((name :initform "Project")
   (items :initarg :items)))

(defun fixture-failure (project weight)
  (declare (optimize (debug 3) (speed 0) (safety 3)))
  (let ((issues 12))
    (restart-case
        (progn
          (unless (numberp weight)
            (error 'type-error :datum weight :expected-type 'number))
          (list (* issues weight) project))
      (use-weight (value) :report "Supply a numeric weight."
        (format t "Recovered: ~D~%" (* issues value))))))

(defmethod fixture-score ((project fixture-project) &key (weight 1))
  (declare (optimize (debug 3) (speed 0)))
  (fixture-failure project weight))

(defun fixture-run (index)
  (declare (optimize (debug 3) (speed 0)))
  (let ((table (make-hash-table)))
    (setf (gethash :self table) table)
    (fixture-score (make-instance 'fixture-project :items (vector index table)) :weight nil)))

(fixture-run 42)
