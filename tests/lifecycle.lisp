;;; A long-lived application. Its control pipe remains available without DAP.
(load "scripts/quicklisp.lisp")
(push (truename "./") asdf:*central-registry*)
(let ((*standard-output* *error-output*))
  (ql:quickload :sextant/runtime :silent t))

(in-package :cl-user)

(defvar *jobs* (sb-concurrency:make-mailbox))
(defvar *results* (sb-concurrency:make-mailbox))
(defvar *workers* 4)
(defvar *serial* 0)
(defvar *saved-callback* nil)
(defvar *witnesses* nil)
(defvar *release* (sb-thread:make-semaphore))
(defvar *waiting* (sb-thread:make-semaphore))
(defvar *pending-event* nil)

(declaim (notinline lifecycle-target lifecycle-submit lifecycle-work lifecycle-echo))
(defun lifecycle-target (x)
  (+ x 1))

(defun lifecycle-echo (object) object)

(defun lifecycle-late ()
  (setf *pending-event* (sb-ext:make-weak-pointer (first (sextant::trace-records))))
  (sb-thread:signal-semaphore *waiting*)
  (sb-thread:wait-on-semaphore *release*)
  (unwind-protect
       (lifecycle-target 91)
    (sb-thread:signal-semaphore *waiting*)))

(defun lifecycle-large ()
  (declare (optimize (debug 3) (speed 0)))
  (let ((payload (coerce (loop for i below 4352 collect (vector i)) 'vector)))
    (sextant.runtime:pause)
    (length payload)))

(sextant::index-file (truename "tests/lifecycle.lisp"))

(defun lifecycle-work (payload)
  (declare (optimize (debug 3) (speed 0)))
  ;; Detaching must neither select a restart nor swallow the application's error.
  (if (evenp (aref payload 0))
      (sextant.runtime:pause)
      (handler-case
          (sextant.runtime:with-debugging
            (error 'type-error :datum payload :expected-type 'integer))
        (type-error (c) (assert (eq payload (type-error-datum c))))))
  (aref payload 0))

(defun lifecycle-submit (payload)
  (sb-concurrency:send-message
   *jobs* (sextant.runtime:trace-callback (lambda () (lifecycle-work payload))
                                          :boundary "test.queue")))

(defun lifecycle-worker ()
  (loop for job = (sb-concurrency:receive-message *jobs*) until (eq job :quit)
        do (sb-concurrency:send-message
            *results* (handler-case (funcall job)
                        (error (c) (format *error-output* "~&Worker error: ~A~%" c) :failed)))
           (assert (not (sextant.runtime:capture-trace-context)))))

(defun lifecycle-retention ()
  ;; Let the allocating thread exit before GC so its stack cannot pin the last
  ;; payload. Keep one queued callback alive even after the debugger is gone.
  (setf *witnesses* (list (sb-ext:make-weak-pointer sextant::*trace-log*)))
  (dotimes (i 512)
    (sextant.runtime:with-trace-request ()
      (let ((payload (make-array 4096 :element-type '(unsigned-byte 8))))
        (push (sb-ext:make-weak-pointer payload) *witnesses*)
        (push (sb-ext:make-weak-pointer sextant::*trace-context*) *witnesses*)
        (lifecycle-target (length payload))
        (lifecycle-echo payload)
        (setf *saved-callback* (sextant.runtime:trace-callback
                                #'sextant.runtime:capture-trace-context))))))

(defun lifecycle-clean-p ()
  (and (not sextant::*debug-client*) (not sextant::*dap-peer*)
       (not sextant::*trace-log*)
       (every (lambda (table) (zerop (hash-table-count table)))
              (list sextant::*owners* sextant::*stops* sextant::*dap-breakpoints*
                    sextant::*dap-function-breakpoints* sextant::*dap-installed-fn-bps*
                    sextant::*dap-installed-bp-symbols*))
       (not (sb-int:encapsulated-p 'lifecycle-target 'sextant::sextant-dap-bp))
       (not (sb-int:encapsulated-p 'lifecycle-target 'sextant::sextant-trace))))

(defun reply (value)
  (format t "~A~%" value)
  (finish-output))

(let ((pool (loop repeat *workers* collect (sb-thread:make-thread #'lifecycle-worker))))
  (unwind-protect
       (progn
         (reply (sextant.runtime:start))
         (loop for cmd = (read-line *standard-input* nil) while cmd do
           (cond
             ((equal cmd "submit")
              (dotimes (i *workers*)
                (sextant.runtime:with-trace-request ()
                  (lifecycle-submit (vector (incf *serial*)))))
              (reply *serial*))
             ((equal cmd "join")
              (let ((values (loop repeat *workers*
                                  collect (sb-concurrency:receive-message *results* :timeout 5))))
                (assert (every #'integerp values))
                (assert (equal (sort values #'>) (loop for i below *workers* collect (- *serial* i))))
                (reply "done")))
             ((equal cmd "wait")
              (assert (sb-thread:wait-on-semaphore *waiting* :timeout 5))
              (reply "waiting"))
             ((equal cmd "release")
              ;; The old wrapper is still on the stack, but its history
              ;; should have been cleared before this client attached.
              (sb-ext:gc :full t)
              (assert (not (sb-ext:weak-pointer-value *pending-event*)))
              (sb-thread:signal-semaphore *release*)
              (assert (sb-thread:wait-on-semaphore *waiting* :timeout 5))
              (reply "finished"))
             ((equal cmd "retain")
              (sb-thread:join-thread (sb-thread:make-thread #'lifecycle-retention))
              (reply "ready"))
             ((equal cmd "gc")
              (sb-ext:gc :full t)
              (reply (count-if #'sb-ext:weak-pointer-value *witnesses*)))
             ((equal cmd "stale")
              (assert (not (funcall *saved-callback*)))
              (reply "expired"))
             ((equal cmd "clean")
              (reply (loop repeat 500 when (lifecycle-clean-p) return "clean" do (sleep 0.01)
                           finally (return "still attached"))))
             ((equal cmd "restart")
              (sextant.runtime:stop)
              (reply (sextant.runtime:start)))
             ((equal cmd "quit") (return))
             (t (error "Unexpected command ~S" cmd)))))
    (sextant.runtime:stop)
    (loop repeat *workers* do (sb-concurrency:send-message *jobs* :quit))
    (mapc #'sb-thread:join-thread pool)))
