(in-package :sextant)

;;; ============================================================
;;; DAP Request/Event Handlers
;;; Implements the Debug Adapter Protocol message handling
;;; ============================================================


;;; --- DAP Message Construction ---

(defun make-dap-response (request-seq command &key body (success t) message)
  "Create a DAP response message."
  (let ((resp (make-json-object
               "type" "response"
               "request_seq" request-seq
               "success" (if success t :false)
               "command" command)))
    (when body
      (push (cons "body" body) resp))
    (when (and message (not success))
      (push (cons "message" message) resp))
    resp))

(defun make-dap-event (event &optional body)
  "Create a DAP event message."
  (let ((evt (make-json-object
              "type" "event"
              "event" event)))
    (when body
      (push (cons "body" body) evt))
    evt))

(defun write-dap (client message)
  (bt:with-lock-held ((debug-client-writer client))
    (when (and (eq client *debug-client*) (not (debug-client-failed client)))
      (push (cons "seq" (incf (debug-client-sequence client))) message)
      (let ((*lsp-log* nil))
        (handler-case
            (progn (write-lsp-message message (debug-client-output client)) t)
          (stream-error ()
            ;; A worker may discover a dead peer before the reader sees EOF.
            ;; Wake that session's reader to detach; never signal into the app.
            (setf (debug-client-failed client) t)
            (when (debug-client-socket client)
              (ignore-errors
                (sb-bsd-sockets:socket-shutdown (debug-client-socket client) :direction :io)))
            nil))))))

(defun send-dap-event (event &optional body (client (or *worker-client* *debug-client*)))
  (when client (write-dap client (make-dap-event event body))))

(defun send-dap-output (category text)
  (send-dap-event "output" (make-json-object "category" category "output" text)))

;;; --- Breakpoint Handlers ---

(defun handle-dap-set-breakpoints (seq arguments)
  "Handle DAP setBreakpoints request."
  (let* ((source (json-get arguments "source"))
         (path (json-get source "path"))
         (breakpoints (json-get arguments "breakpoints"))
         (result-bps nil)
         (lines nil))
    (when path
      (dolist (bp breakpoints)
        (let ((line (json-get bp "line")))
          (push line lines)
          (push (make-json-object
                 "verified" :false
                 "line" line
                 "source" source)
                result-bps)))
      (setf lines (nreverse lines))
      ;; Install/remove breakpoints to match the requested set
      (when *dap-debugger-active*
        (sync-line-breakpoints path lines)
        (dolist (bp result-bps)
          (when (gethash (cons path (json-get bp "line")) *dap-installed-bp-symbols*)
            (setf (cdr (assoc "verified" bp :test #'equal)) t))))
      ;; Always store the requested breakpoints so they can be
      ;; installed when the debugger activates
      (setf (gethash path *dap-breakpoints*) lines))
    (make-dap-response seq "setBreakpoints"
      :body (make-json-object
             "breakpoints" (or (nreverse result-bps) (json-empty-array))))))

(defun handle-dap-set-function-breakpoints (seq arguments)
  "Handle DAP setFunctionBreakpoints request."
  (let ((breakpoints (json-get arguments "breakpoints"))
        (result-bps nil)
        (names nil))
    (dolist (bp breakpoints)
      (let ((name (json-get bp "name")))
        (push name names)
        (push (make-json-object
               "verified" :false)
              result-bps)))
    (setf names (nreverse names))
    ;; Install/remove function breakpoints to match
    (when *dap-debugger-active*
      (sync-function-breakpoints names)
      (loop for name in names for bp in (reverse result-bps)
            when (gethash name *dap-installed-fn-bps*) do
              (setf (cdr (assoc "verified" bp :test #'equal)) t)))
    ;; Store for later activation
    (clrhash *dap-function-breakpoints*)
    (dolist (name names)
      (setf (gethash name *dap-function-breakpoints*) t))
    (make-dap-response seq "setFunctionBreakpoints"
      :body (make-json-object
             "breakpoints" (or (nreverse result-bps) (json-empty-array))))))

(defun handle-dap-set-exception-breakpoints (seq arguments)
  "Handle DAP setExceptionBreakpoints request."
  (let ((filters (json-get arguments "filters")))
    (setf *dap-break-on-exceptions*
          (or (member "all" filters :test #'string=)
              (member "errors" filters :test #'string=)))
    (lsp-log "DAP exception breakpoints: ~a (active: ~a)" filters *dap-break-on-exceptions*)
    (make-dap-response seq "setExceptionBreakpoints")))

;;; --- Inspection Handlers ---

(defun initialize-adapter (client args)
  (when (eq (json-get args "linesStartAt1") :false) (setf (debug-client-line-base client) 0))
  (when (eq (json-get args "columnsStartAt1") :false) (setf (debug-client-column-base client) 0))
  (make-json-object
   "supportsConfigurationDoneRequest" t "supportsFunctionBreakpoints" t
   "supportsExceptionInfoRequest" t "supportsEvaluateForHovers" t
   "supportsSingleThreadExecutionRequests" t "supportsRestartFrame" t
   "exceptionBreakpointFilters"
   (list (make-json-object "filter" "errors" "label" "Lisp errors" "default" t))))

(defun run-debug-worker (client function &key launch)
  (bt:make-thread
   (lambda ()
     (let* ((*worker-client* client) (*package* (find-package :cl-user))
            (*standard-output* (make-string-output-stream))
            (*trace-output* *standard-output*) (*error-output* *standard-output*)
            (*standard-input* (make-string-input-stream "")))
       (unwind-protect
            (handler-case
                (sextant.runtime:with-debugging (funcall function))
              (error (err) (send-dap-output "stderr" (format nil "~A~%" (condition-summary err)))))
         (let ((out (get-output-stream-string *standard-output*)))
           (unless (zerop (length out)) (send-dap-output "stdout" out)))
         (when launch (send-dap-event "terminated")))))
   :name (if launch "Sextant launch" "Sextant REPL")))

(defun launch-file (client args)
  (let ((path (truename (json-get args "program"))))
    (run-debug-worker
     client
     (lambda ()
       (when (eq t (json-get args "stopOnEntry")) (dap-stop :entry))
       (load path :verbose nil :print nil))
     :launch t)))

(defun stop-for-request (args)
  (let ((frame (json-get args "frameId")) (thread (json-get args "threadId")))
    (cond (frame
           (let ((stop (stop-owner frame)))
             (when (and thread (not (eql thread (suspension-id stop))))
               (error "Frame does not belong to this thread"))
             (get-live-frame stop frame)
             stop))
          (thread (stop-owner thread t))
          (t (bt:with-lock-held (*debug-lock*)
               (unless (= 1 (hash-table-count *stops*)) (error "Select a suspended frame"))
               (first (hash-table-values *stops*)))))))

(defun resumed (stop action)
  (send-dap-event "continued" (make-json-object "threadId" (suspension-id stop)
                                                "allThreadsContinued" :false)
                  (suspension-client stop))
  (values nil action))

(defun restart-frame-action (frame)
  (let ((raw (live-frame-raw frame)))
    (unless (sb-debug:frame-has-debug-tag-p raw) (error "Frame is not restartable"))
    (multiple-value-bind (name args) (sb-debug::frame-call raw)
      (unless (and (sb-int:legal-fun-name-p name) (fboundp name))
        (error "Frame does not have a callable definition"))
      (lambda ()
        (sb-debug:unwind-to-frame-and-call raw (lambda () (apply (fdefinition name) args)))))))

(defun console-restart (expression)
  ;; Parse data before releasing the stop. Never evaluate forms to obtain arguments.
  (cl-ppcre:register-groups-bind (index arguments)
      ("^:r(?:estart)? +([0-9]+)(?: +(\\[.*\\]))? *\\z" expression)
    (return-from console-restart
      (make-json-object "index" (parse-integer index)
                        "arguments" (when arguments (json-parse arguments :require-end t)))))
  (error "Use :restart N or :restart N [arg, ...] with a JSON array"))

(defun request-in-stop (stop cmd args)
  (let ((id (json-get args "frameId")) (condition (suspension-condition stop)))
    (cond
      ((equal cmd "stackTrace") (stack-trace stop args))
      ((equal cmd "scopes") (frame-scopes stop id))
      ((equal cmd "variables") (variables-page stop args))
      ((equal cmd "sextant/inspectionTrace") (inspection-trace stop args))
      ((equal cmd "sextant/inlineValues")
       (make-json-object "values"
                         (or (inline-values stop id (json-get args "path") (json-get args "text")
                                            (json-get args "range"))
                             (json-empty-array))))
      ((equal cmd "exceptionInfo")
       (unless condition (error "Not an exception stop"))
       (make-json-object "exceptionId" (debug-type condition)
                         "description" (condition-summary condition) "breakMode" "always"))
      ((equal cmd "restartFrame")
       (resumed stop (restart-frame-action (get-live-frame stop id))))
      ((member cmd '("stepIn" "next" "stepOut") :test #'equal)
       (unless (suspension-stepping stop)
         (error "Use (step ...) in debug-compiled code to enable SBCL step stops"))
       (resumed stop (cond ((equal cmd "stepIn") :into)
                           ((equal cmd "next") :next)
                           (t :out))))
      ((equal cmd "sextant/restarts")
       (make-json-object "restarts"
                         (or (loop for r in (suspension-restarts stop) for i from 0
                                   collect (make-json-object "index" i "name" (string (restart-name r))
                                                             "description" (princ-to-string r)))
                             (json-empty-array))))
      ((equal cmd "sextant/invokeRestart")
       (let ((restart (nth (json-get args "index") (suspension-restarts stop))))
         (unless restart (error "No such restart"))
         (resumed stop (lambda () (apply #'invoke-restart restart (json-get args "arguments"))))))
      ((equal cmd "evaluate")
       (let ((expr (json-get args "expression")))
         (cond
           ((and (equal (json-get args "context") "repl") (equal expr ":restarts"))
            (make-json-object "result" (with-output-to-string (out)
                                         (loop for r in (suspension-restarts stop) for i from 0
                                               do (format out "~D: ~A - ~A~%" i (or (restart-name r) "anonymous") r)))
                              "variablesReference" 0))
           ((and (equal (json-get args "context") "repl")
                 (cl-ppcre:scan "^:r(?:estart)?(?: |$)" expr))
            (when id (get-live-frame stop id))
            (multiple-value-bind (body action)
                (request-in-stop stop "sextant/invokeRestart" (console-restart expr))
              (declare (ignore body))
              (values (make-json-object "result" "Restart requested" "variablesReference" 0) action)))
           (t (evaluate-in-stop stop (get-live-frame stop id) args)))))
      ((equal cmd "continue") (resumed stop :continue))
      (t (error "Unsupported request ~A" cmd)))))

(defun dap-request-body (client cmd args)
  (cond
    ((equal cmd "initialize") (initialize-adapter client args))
    ((member cmd '("launch" "attach") :test #'equal)
     (when (equal cmd "launch")
       (unless (probe-file (json-get args "program")) (error "Program does not exist"))
       (setf (debug-client-launch client) args))
     (setf *dap-debugger-active* t)
     (install-pending-breakpoints)
     nil)
    ((equal cmd "configurationDone") (setf (debug-client-configured client) t) nil)
    ((equal cmd "disconnect") (detach-debugger) nil)
    ((equal cmd "sextant/setTrace")
     (unless (sextant.runtime:attached-p) (error "Not attached"))
     (when (and (assoc "capture" args :test #'equal) (not (json-get args "capture")))
       (error "Specify capture.arguments or capture.returns, even when empty"))
     (set-traced-functions (json-get args "functions") (json-get args "capture")))
    ((member cmd '("sextant/traceTree" "sextant/trace") :test #'equal)
     (let ((records (trace-records (json-get args "threadId") (json-get args "requestId"))))
       (if (equal cmd "sextant/traceTree") (trace-tree records)
           (make-json-object "events" (or (mapcar #'trace-record-event records) (json-empty-array))))))
    ((and (equal cmd "evaluate") (equal (json-get args "context") "repl")
          (cl-ppcre:scan "^:(trace( .*)?|untrace)$" (json-get args "expression")))
     (unless (sextant.runtime:attached-p) (error "Not attached"))
     (let* ((expr (json-get args "expression"))
            (frame (json-get args "frameId"))
            (text (cond ((equal expr ":trace")
                         (if frame
                             (on-owner (stop-owner frame)
                                       (lambda (stop)
                                         (get-live-frame stop frame)
                                         (trace-report (suspension-id stop))))
                             (trace-report)))
                        ((equal expr ":untrace") (stop-tracing) "Trace cleared")
                        (t (trace-command (rest (cl-ppcre:split " +" expr)))
                           "Tracing enabled"))))
       (make-json-object "result" text "variablesReference" 0)))
    ((equal cmd "threads")
     (make-json-object "threads"
                       (loop for thread in (sb-thread:list-all-threads)
                             collect (make-json-object "id" (thread-id thread)
                                                       "name" (or (sb-thread:thread-name thread) "unnamed")))))
    ((equal cmd "continue")
     (let* ((selected (stop-for-request args))
            (single (eq t (json-get args "singleThread")))
            (stops (if single (list selected)
                       (bt:with-lock-held (*debug-lock*) (hash-table-values *stops*)))))
       (dolist (stop stops) (on-owner stop (lambda (s) (resumed s :continue))))
       (make-json-object "allThreadsContinued" (if single :false t))))
    ((and (equal cmd "evaluate") (not (json-get args "frameId"))
          (equal (json-get args "context") "repl")
          (not (starts-with-subseq ":r" (json-get args "expression"))))
     (unless (sextant.runtime:attached-p) (error "Not attached"))
     (run-debug-worker client (lambda ()
                                (let ((*read-eval* nil))
                                  (format t "~S~%" (eval (read-from-string (json-get args "expression")))))))
     (make-json-object "result" "" "variablesReference" 0))
    (t
     (let ((stop (if (equal cmd "variables") (stop-owner (json-get args "variablesReference"))
                     (stop-for-request args))))
       (on-owner stop (lambda (s) (request-in-stop s cmd args)))))))

(defun handle-dap-message (client message)
  (let* ((seq (json-get message "seq")) (cmd (json-get message "command"))
         (args (json-get message "arguments"))
         (response
           (handler-case
               (cond ((equal cmd "setBreakpoints") (handle-dap-set-breakpoints seq args))
                     ((equal cmd "setFunctionBreakpoints") (handle-dap-set-function-breakpoints seq args))
                     ((equal cmd "setExceptionBreakpoints") (handle-dap-set-exception-breakpoints seq args))
                     (t (make-dap-response seq cmd :body (dap-request-body client cmd args))))
             (error (e) (make-dap-response seq cmd :success nil :message (princ-to-string e))))))
    (write-dap client response)
    (when (eq t (json-get response "success"))
      (cond ((equal cmd "initialize") (send-dap-event "initialized"))
            ((and (equal cmd "configurationDone") (debug-client-launch client))
             (launch-file client (shiftf (debug-client-launch client) nil)))))))
