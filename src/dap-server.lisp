(in-package :sextant)

;;; ============================================================
;;; DAP Server
;;; TCP listener that runs alongside the LSP server
;;; Reuses the same Content-Length JSON-RPC transport
;;; ============================================================

;;; sb-bsd-sockets is an SBCL contrib, not always present in the core
(eval-when (:compile-toplevel :load-toplevel :execute)
  #+sbcl (require :sb-bsd-sockets))

(defvar *dap-port* 6009
  "TCP port for the DAP server.")

(defvar *dap-server-socket* nil
  "The DAP server's listening socket.")

(defvar *dap-thread* nil
  "The thread running the DAP server.")

(defvar *dap-session-lock* (bt:make-lock "dap-session"))

(defun claim-dap-session (stream)
  (bt:with-lock-held (*dap-session-lock*)
    (unless *dap-output-stream*
      (setf *dap-output-stream* stream))))

(defun start-dap-server (&key (port *dap-port*))
  "Start the DAP TCP server on PORT in a background thread.
Called from the LSP server's start-server function."
  (setf *dap-port* port)
  (setf *dap-thread*
        (bt:make-thread
         (lambda ()
           (lsp-log "DAP server starting on port ~d..." port)
           (handler-case
               (let ((server (make-instance 'sb-bsd-sockets:inet-socket
                                            :type :stream :protocol :tcp)))
                 (setf (sb-bsd-sockets:sockopt-reuse-address server) t)
                 (sb-bsd-sockets:socket-bind server #(127 0 0 1) port)
                 (sb-bsd-sockets:socket-listen server 1)
                 (setf *dap-server-socket* server)
                 (lsp-log "DAP server listening on localhost:~d" port)
                 ;; Accept loop: handle one client at a time
                 (loop
                   (handler-case
                       (let ((client (sb-bsd-sockets:socket-accept server)))
                         (lsp-log "DAP client connected")
                         (bt:make-thread
                          (lambda ()
                            (handle-dap-connection client))
                          :name "dap-client-handler"))
                     (error (e)
                       (lsp-log "DAP accept error: ~a" e)
                       (return)))))
             (error (e)
               (lsp-log "DAP server error: ~a" e))))
         :name "dap-server")))

(defun stop-dap-server ()
  "Stop the DAP TCP server."
  (when *dap-server-socket*
    (handler-case
        (sb-bsd-sockets:socket-close *dap-server-socket*)
      (error () nil))
    (setf *dap-server-socket* nil))
  (when (and *dap-thread* (bt:thread-alive-p *dap-thread*))
    (handler-case
        (bt:destroy-thread *dap-thread*)
      (error () nil))
    (setf *dap-thread* nil))
  (lsp-log "DAP server stopped"))

(defun handle-dap-connection (socket)
  "Handle a single DAP client connection on SOCKET."
  (let* ((stream (sb-bsd-sockets:socket-make-stream
                  socket :input t :output t
                  :element-type 'character
                  :external-format :utf-8
                  :buffering :line)))
    ;; One DAP session at a time: the global output stream and stopped
    ;; callback would be clobbered by concurrent clients
    (if (not (claim-dap-session stream))
        (progn
          (lsp-log "DAP client refused: a session is already active")
          (handler-case (sb-bsd-sockets:socket-close socket) (error () nil)))
        (progn
          ;; Set up the stopped callback to send DAP events
          (setf *dap-stopped-callback*
                (lambda (reason thread)
                  (declare (ignore thread))
                  (lsp-log "DAP stopped: ~a" reason)
                  (cond
                    ((eq reason :breakpoint)
                     (send-dap-event "stopped"
                                     (make-json-object
                                      "reason" "breakpoint"
                                      "description" "Breakpoint hit"
                                      "threadId" 1
                                      "allThreadsStopped" t)))
                    ((eq reason :step)
                     (send-dap-event "stopped"
                                     (make-json-object
                                      "reason" "step"
                                      "description" "Step"
                                      "threadId" 1
                                      "allThreadsStopped" t)))
                    ((eq reason :entry)
                     (send-dap-event "stopped"
                                     (make-json-object
                                      "reason" "entry"
                                      "description" "Paused on entry"
                                      "threadId" 1
                                      "allThreadsStopped" t)))
                    (t
                     ;; :exception — condition is in *dap-current-condition*
                     (let ((condition *dap-current-condition*))
                       (send-dap-event "stopped"
                                       (make-json-object
                                        "reason" "exception"
                                        "description" (format nil "~a" condition)
                                        "threadId" 1
                                        "allThreadsStopped" t
                                        "text" (format nil "~a" (type-of condition))))
                       ;; Show restarts in debug console
                       (let ((restarts (get-condition-restarts)))
                         (send-dap-output "console"
                                          (format nil "~%Condition: ~a~%~%" condition))
                         (send-dap-output "console" "Available restarts:~%")
                         (dolist (r restarts)
                           (send-dap-output "console"
                                            (format nil "  :restart ~d  [~a] ~a~%"
                                                    (getf r :index)
                                                    (getf r :name)
                                                    (getf r :description))))))))))
          (unwind-protect
               (loop
                 (let ((msg (handler-case
                                (read-lsp-message stream)
                              (error (e)
                                (lsp-log "DAP read error: ~a" e)
                                nil))))
                   (cond
                     ;; Malformed messages are skipped, not fatal
                     ((eq msg :parse-error))
                     ((null msg)
                      (lsp-log "DAP client disconnected")
                      (return))
                     (t (handle-dap-message msg)))))
            ;; Cleanup
            (unwind-protect
                 (progn
                   (setf *dap-stopped-callback* nil)
                   (uninstall-dap-debugger-hook))
              (bt:with-lock-held (*dap-session-lock*)
                (setf *dap-output-stream* nil)))
            (handler-case
                (sb-bsd-sockets:socket-close socket)
              (error () nil))
            (lsp-log "DAP connection closed"))))))
