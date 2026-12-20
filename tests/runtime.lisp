;;; Fresh application process. No LSP, Swank, editor or global debugger hook.
(push (truename "./") asdf:*central-registry*)
(dolist (dir (uiop:subdirectories "extensions/"))
  (push (truename dir) asdf:*central-registry*))
(let ((*standard-output* *error-output*))
  (ql:quickload :sextant/runtime :silent t)
  (when (uiop:getenv "SEXTANT_TEST_FRAMEWORKS")
    (ql:quickload '(:sextant-kairos/runtime :sextant-lattice/runtime :sextant-fluxion/runtime)
                  :silent t)
    (load "tests/frameworks.lisp")))

(defun application-request (payload)
  (declare (optimize (debug 3) (speed 0)))
  (sextant.runtime:pause)
  (format t "resumed ~A~%" (length payload))
  (finish-output))

(declaim (notinline fixture-weight))
(defun fixture-weight (project)
  (declare (ignore project))
  (values nil :missing))

(defun read-weight (project)
  (multiple-value-bind (value status) (fixture-weight project)
    (assert (and (null value) (eq status :missing)))
    value))

(defun history-echo (ignored payload)
  (declare (ignore ignored))
  (values :ignored payload (copy-seq payload)))

(defun history-abort ()
  (throw 'cancel :cancelled))

(defun history-run (hidden payload)
  (declare (optimize (debug 3) (speed 0)))
  (multiple-value-bind (status same copy) (history-echo hidden payload)
    (declare (ignore status))
    (catch 'cancel (history-abort))
    (setf (aref same 0) #\Z)
    (sextant.runtime:pause)
    (assert (and (eq payload same) (not (eq copy same))))
    :done))

(defun history-depth (n)
  (if (zerop n) 0 (1+ (history-depth (1- n)))))

(let ((path (sextant.runtime:start))
      (hook sb-ext:*invoke-debugger-hook*))
  (unwind-protect
       (progn
         (format t "~A~%" path)
         (finish-output)
         (loop until (sextant.runtime:attached-p) do (sleep 0.02))
         (application-request (if (fboundp 'framework-objects)
                                  (funcall 'framework-objects) #(17)))
         (assert (eq hook sb-ext:*invoke-debugger-hook*)))
    (sextant.runtime:stop)))
