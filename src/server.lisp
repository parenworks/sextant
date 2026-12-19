(in-package :sextant)

;;; ============================================================
;;; LSP Server Main Loop
;;; Reads messages from stdin, dispatches, writes responses
;;; ============================================================

(defun start-server (&key (log-file nil) (dap-port 6009))
  "Start the Sextant LSP server on stdio with DAP server on TCP."
  (when log-file
    (setf *lsp-log* (open log-file :direction :output
                                    :if-exists :append
                                    :if-does-not-exist :create)))
  (lsp-log "Sextant LSP server starting...")
  ;; Start DAP server on TCP in background
  (when dap-port (start-dap-server :port dap-port))
  (unwind-protect
      (loop
        (let ((msg (read-lsp-message *lsp-input*)))
          (unless msg
            (lsp-log "EOF on input, exiting")
            (return))
          (let ((method (json-get msg "method"))
                (id (json-get msg "id"))
                (params (json-get msg "params")))
            (cond
              ((equal method "exit") (return))
              ;; Request (has id and method)
              ((and id method)
               (let ((response (handle-request method id params)))
                 (write-lsp-message response *lsp-output*)))
              ;; Response to our request (has id, no method) - ignore for now
              ((and id (not method))
               (lsp-log "Got response for id ~a" id))
              ;; Notification (has method, no id)
              (method
               (handle-notification method params))
              (t
               (lsp-log "Unknown message format"))))))
    (stop-diagnostics)
    (stop-extensions)
    (when dap-port (stop-dap-server))
    (when *lsp-log*
      (lsp-log "Sextant LSP server shutting down")
      (close *lsp-log*)
      (setf *lsp-log* nil))))
