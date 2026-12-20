(in-package #:triage)

(fx:defcomponent triage-board
  :id "triage"
  :slots ((score :cell t :initform 0 :accessor current-score))
  :render (spinneret:with-html-string
            (:section :id "triage"
              (:h2 "Project triage")
              (:p (format nil "Priority score: ~D" (current-score self)))
              (:button :data-on-click "/action/triage/rescore" "Recalculate"))))

(defun rescore (board states label)
  (declare (optimize (debug 3) (speed 0) (safety 3)))
  (let ((issues (open-count states))
        (weight (priority-weight label)))
    (setf (current-score board)
          (restart-case
              (* issues weight)
            (use-normal-priority ()
              :report "Score this import at normal priority without changing the mapping."
              issues)
            (keep-previous-score ()
              :report "Reject this import and retain the last score."
              (current-score board))))))

(fx:defaction triage-board :rescore (board params)
  (rescore board (cdr (assoc :states params)) (cdr (assoc :priority params)))
  nil)

(defun import-project (board label)
  (let ((params (list (cons :states #(:open :closed :open :open))
                      (cons :priority label))))
    (fx:handle-action board :rescore params)
    (format t "~A: ~A~%" label (fx:render board))
    (finish-output)))
