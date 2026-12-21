(in-package :sextant)

;;; ============================================================
;;; DAP Server
;;; TCP listener that runs alongside the LSP server
;;; Reuses the same Content-Length JSON-RPC transport
;;; ============================================================

(defvar *dap-port* 6009
  "TCP port for the DAP server.")

(defvar *dap-server-socket* nil
  "The DAP server's listening socket.")

(defvar *dap-thread* nil
  "The thread running the DAP server.")

(defvar *dap-socket-path* nil)
(defvar *dap-peer* nil)

(defun serve-dap (input output &optional socket)
  (let ((client (make-debug-client :output output :socket socket))
        (*lsp-log* nil)
        (*standard-output* *error-output*))
    (bt:with-lock-held (*debug-lock*)
      (when *debug-client* (error "A debugger is already connected"))
      (setf *debug-client* client *dap-break-on-exceptions* t))
    (unwind-protect
         (loop for message = (read-lsp-message input) while message
               when (equal (json-get message "type") "request")
                 do (handle-dap-message client message)
               until (or (debug-client-failed client)
                         (equal (json-get message "command") "disconnect")))
      (detach-debugger)
      (bt:with-lock-held ((debug-client-writer client))
        (bt:with-lock-held (*debug-lock*) (setf *debug-client* nil))))))

(defun debug-stream (socket)
  (sb-bsd-sockets:socket-make-stream socket :input t :output t :element-type 'character
                                    :external-format :utf-8 :buffering :full))

(defun listen-for-debugger (server)
  (sb-bsd-sockets:socket-listen server 1)
  (setf *dap-server-socket* server)
  (setf *dap-thread*
        (bt:make-thread
         (lambda ()
           (loop while (eq *dap-server-socket* server) do
             (handler-case
                 (let ((peer (sb-bsd-sockets:socket-accept server)))
                   (setf *dap-peer* peer)
                   (unwind-protect
                        (when (eq *dap-server-socket* server)
                          (let ((stream (debug-stream peer)))
                            (serve-dap stream stream peer)))
                     ;; Each DAP write flushes. Retrying a failed flush in CLOSE
                     ;; can signal EPIPE again before SBCL releases the descriptor.
                     (unwind-protect (sb-bsd-sockets:socket-close peer :abort t)
                       (setf *dap-peer* nil))))
               (error (e) (lsp-log "Debug connection ended: ~A" e)))))
         :name "Sextant DAP listener")))

(defun start-dap-server (&key (port 6009))
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (handler-case
        (progn
          (sb-bsd-sockets:socket-bind socket #(127 0 0 1) port)
          (setf *dap-port* (nth-value 1 (sb-bsd-sockets:socket-name socket)))
          (listen-for-debugger socket))
      (error (e)
        (sb-bsd-sockets:socket-close socket)
        (lsp-log "DAP unavailable: ~A" e)))))

(defun sextant.runtime:start ()
  "Start an opt-in local debug endpoint in this image. Return its socket path."
  (when *dap-server-socket* (error "A debug listener already exists"))
  (let* ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream))
         (dir (sb-posix:mkdtemp "/tmp/sextant-runtime-XXXXXX"))
         (path (concatenate 'string dir "/dap")))
    (handler-case
        (progn
          (sb-bsd-sockets:socket-bind socket path)
          (listen-for-debugger socket)
          (setf *dap-socket-path* path))
      (error (e)
        (sb-bsd-sockets:socket-close socket)
        (ignore-errors (sb-posix:unlink path))
        (sb-posix:rmdir dir)
        (error e)))))

(defun stop-dap-server ()
  (let ((server (shiftf *dap-server-socket* nil)))
    (when server
      (dolist (socket (list *dap-peer* server))
        (when socket (ignore-errors (sb-bsd-sockets:socket-shutdown socket :direction :io))))
      (sb-bsd-sockets:socket-close server)
      (when *dap-thread*
        (sb-thread:join-thread *dap-thread* :timeout 2 :default nil)
        (setf *dap-thread* nil))
      (when *dap-socket-path*
        (sb-posix:unlink *dap-socket-path*)
        (sb-posix:rmdir (subseq *dap-socket-path* 0 (position #\/ *dap-socket-path* :from-end t)))
        (setf *dap-socket-path* nil)))))

(defun sextant.runtime:stop ()
  "Close the local endpoint and release suspended threads."
  (when *dap-socket-path* (stop-dap-server)))

(defun bridge-runtime (path)
  ;; Forward octets unchanged, including UTF-8 and Content-Length headers.
  (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (sb-bsd-sockets:socket-connect socket path)
    (with-open-stream (remote (sb-bsd-sockets:socket-make-stream
                               socket :input t :output t :element-type '(unsigned-byte 8)
                               :buffering :none))
      (let ((in (sb-sys:make-fd-stream 0 :input t :element-type '(unsigned-byte 8)))
            (out (sb-sys:make-fd-stream 1 :output t :element-type '(unsigned-byte 8)
                                        :buffering :none)))
        (bt:make-thread
         (lambda ()
           (ignore-errors
             (loop for byte = (read-byte in nil nil) while byte do (write-byte byte remote))
             (sb-bsd-sockets:socket-shutdown socket :direction :output)))
         :name "Sextant runtime bridge")
        (loop for byte = (read-byte remote nil nil) while byte do (write-byte byte out))))))
