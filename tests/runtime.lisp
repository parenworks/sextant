;;; Fresh application process. No LSP, Swank, editor or global debugger hook.
(load "scripts/quicklisp.lisp")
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

(defvar *saved-context* nil)

(defun async-submit (payload)
  (values payload (sextant.runtime:capture-trace-context)))

(defun async-work (payload)
  (async-submit payload)
  (sextant.runtime:capture-trace-context))

(defun async-finish (payload)
  (declare (optimize (debug 3) (speed 0)))
  (sextant.runtime:pause)
  (length payload))

(defun async-flow ()
  ;; Both requests deliberately use the exact same object. Finish the second
  ;; first, then reuse the same worker for another turn and for unscoped work.
  (let* ((payload (copy-seq "shared"))
         (first (sextant.runtime:with-trace-request () (nth-value 1 (async-submit payload))))
         (second (sextant.runtime:with-trace-request () (nth-value 1 (async-submit payload)))))
    (setf *saved-context* first)
    (sb-thread:join-thread
     (sb-thread:make-thread
      (lambda ()
        (catch 'cancel
          (sextant.runtime:with-trace-context (second)
            (async-work payload)
            (throw 'cancel nil)))
        (assert (not (sextant.runtime:capture-trace-context)))
        (let ((next (sextant.runtime:with-trace-context (first) (async-work payload))))
          (sextant.runtime:with-trace-context (next) (async-finish payload)))
        (assert (not (sextant.runtime:capture-trace-context)))
        (async-finish payload)
        :finished)))))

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
