(in-package :sextant)

;;; Store bounded text snapshots, never the caller's objects or physical frames.
(defstruct trace-log
  (lock (bt:make-lock "sextant-trace"))
  (events (make-array 256 :initial-element nil))
  (cursor 0) (next-call 0) functions)

(defvar *trace-log* nil)
(defvar *parent-call* nil)
(defvar *tracing-internal* nil)

(defun trace-label (value)
  (let ((s (handler-case (value-preview value) (error () "?"))))
    (subseq s 0 (min (length s) 160))))

(defun record-trace (log symbol kind values &optional call)
  (let* ((*tracing-internal* t)
         (thread (thread-id sb-thread:*current-thread*))
         (labels (loop for value in values repeat 12 collect (trace-label value))))
    (bt:with-lock-held ((trace-log-lock log))
      (let* ((ring (trace-log-events log))
             (i (trace-log-cursor log))
             (id (or call (incf (trace-log-next-call log)))))
        (setf (aref ring (mod i (length ring)))
              (make-json-object "seq" (1+ i) "threadId" thread "callId" id
                                "parentId" *parent-call* "kind" kind
                                "function" (format nil "~A::~A" (package-name (symbol-package symbol))
                                                   (symbol-name symbol))
                                "values" (or labels (json-empty-array))))
        (incf (trace-log-cursor log))
        id))))

(defun tracing-wrapper (symbol log)
  (lambda (original &rest args)
    (if (or *in-debugger* *tracing-internal* (not (eq log *trace-log*)))
        (apply original args)
        (let ((call (record-trace log symbol "call" args))
              (normal nil))
          (unwind-protect
               (let ((results (let ((*parent-call* call))
                                (multiple-value-list (apply original args)))))
                 (setf normal t)
                 (record-trace log symbol "return" results call)
                 (values-list results))
            (unless normal (record-trace log symbol "unwind" nil call)))))))

(defun stop-tracing ()
  (let ((log (shiftf *trace-log* nil)))
    (when log
      (dolist (symbol (trace-log-functions log))
        (ignore-errors (sb-int:unencapsulate symbol 'sextant-trace))))))

(defun set-traced-functions (names)
  (let ((symbols (remove-duplicates
                  (loop for name in names for symbol = (find-symbol-in-packages name)
                        unless (breakable-p symbol) do (error "Cannot trace ~A" name)
                        collect symbol))))
    (stop-tracing)
    (when symbols
      (let ((log (make-trace-log)))
        (setf *trace-log* log)
        (handler-case
            (dolist (symbol symbols)
              (sb-int:encapsulate symbol 'sextant-trace (tracing-wrapper symbol log))
              (push symbol (trace-log-functions log)))
          (error (e) (stop-tracing) (error e)))))
    (make-json-object "functions" (or names (json-empty-array)))))

(defun trace-events (&optional thread)
  (let ((log *trace-log*))
    (when log
      (bt:with-lock-held ((trace-log-lock log))
        (loop with ring = (trace-log-events log)
              with end = (trace-log-cursor log)
              for i from (max 0 (- end (length ring))) below end
              for entry = (aref ring (mod i (length ring)))
              when (or (null thread) (eql (json-get entry "threadId") thread))
                collect entry)))))

(defun trace-report (thread)
  (with-output-to-string (stream)
    (dolist (event (trace-events thread))
      (let ((labels (json-get event "values")))
        (format stream "~D [~D] #~D ~A ~A ~{~A~^, ~}~%"
                (json-get event "seq") (json-get event "threadId")
                (json-get event "callId") (json-get event "kind")
                (json-get event "function") (when (listp labels) labels))))))
