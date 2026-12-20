(in-package :sextant)

;;; ============================================================
;;; SBCL Debugger Integration
;;; Hooks into SBCL's condition system and debug internals
;;; ============================================================

(defvar *dap-debugger-active* nil
  "Whether the DAP debugger is currently active.")

(defvar *dap-breakpoints* (make-hash-table :test 'equal)
  "Hash of file-path -> list of line numbers for breakpoints.")

(defvar *dap-function-breakpoints* (make-hash-table :test 'equal)
  "Hash of function-name -> t for function breakpoints.")

(defvar *dap-break-on-exceptions* t)

(defstruct debug-client
  output (reader sb-thread:*current-thread*) (sequence 0) (writer (bt:make-lock "dap-writer"))
  launch configured (line-base 1) (column-base 1))

(defstruct suspension
  client thread id condition frames restarts stepping
  (commands (sb-concurrency:make-mailbox))
  (sources (make-hash-table :test 'equal))
  (objects (make-hash-table)) (identities (make-hash-table :test 'eq)))

(defstruct live-frame id raw name source arguments)
(defvar *debug-client* nil)
(defvar *debug-lock* (bt:make-lock "dap-sessions"))
(defvar *stops* (make-hash-table))
(defvar *owners* (make-hash-table))
(defvar *thread-ids* (make-hash-table :test 'eq :weakness :key))
(defvar *last-handle* 0)
(defvar *in-debugger* nil)
(defvar *worker-client* nil)

(defun handle-id ()
  ;; Never reuse a frame or object ID from a prior stop.
  (bt:with-lock-held (*debug-lock*) (incf *last-handle*)))

(defun thread-id (thread)
  (bt:with-lock-held (*debug-lock*)
    (or (gethash thread *thread-ids*)
        (setf (gethash thread *thread-ids*) (incf *last-handle*)))))

(defun sextant.runtime:attached-p ()
  (and *debug-client* *dap-debugger-active* (debug-client-configured *debug-client*)))

(defun frame-function-name (frame)
  (let ((name (live-frame-name frame)))
    (cond ((symbolp name) name)
          ((and (consp name) (member (first name) '(sb-pcl::fast-method sb-pcl::slow-method)))
           (let ((gf (second name))) (if (consp gf) (second gf) gf))))))

(defun application-frame-p (frame)
  (let* ((name (frame-function-name frame))
         (package (and (symbolp name) name (symbol-package name))))
    (and package (not (member package (list (find-package :cl) (find-package :sextant))))
         (not (starts-with-subseq "SB-" (package-name package))))))

(defun capture-frames (&optional stepping)
  (let (frames)
    (sb-debug:map-backtrace
     (lambda (frame)
       (let ((name (ignore-errors (sb-di:debug-fun-name (sb-di:frame-debug-fun frame)))))
         (push (make-live-frame :id (handle-id) :raw frame :name name) frames)))
     :from (if stepping (sb-di::find-stepped-frame) :current-frame) :count 128)
    ;; Leave the application's first frame at the top, not our own
    ;; capture routine or the condition signalling machinery.
    (let ((ordered (nreverse frames)))
      (or (when stepping ordered)
          (member-if #'application-frame-p ordered)
          ;; A REPL expression may have only primitive and evaluator frames.
          ;; Start at the operation, not the debugger's own CAPTURE-FRAMES.
          (rest (member 'error ordered :key #'live-frame-name))
          (rest (member 'sb-kernel::%signal ordered :key #'live-frame-name))
          (rest (member 'dap-stop ordered :key #'live-frame-name))
          ordered))))

(defun forget-stop (stop)
  (bt:with-lock-held (*debug-lock*)
    (when (eq (gethash (suspension-id stop) *stops*) stop)
      (remhash (suspension-id stop) *stops*))
    (maphash (lambda (id owner) (when (eq stop owner) (remhash id *owners*))) *owners*)))

(defun stop-owner (id &optional thread-p)
  (bt:with-lock-held (*debug-lock*)
    (or (gethash id (if thread-p *stops* *owners*))
        (error "Unknown or expired debug handle ~S" id))))

(defun on-owner (stop function)
  ;; The reader never dereferences an SB-DI frame. A resume action runs
  ;; after replying, since a restart can transfer control out of this loop.
  (let ((reply (sb-concurrency:make-mailbox)))
    (bt:with-lock-held (*debug-lock*)
      (unless (eq (gethash (suspension-id stop) *stops*) stop)
        (error "Expired suspension"))
      (sb-concurrency:send-message (suspension-commands stop) (cons function reply)))
    (let ((answer (sb-concurrency:receive-message reply :timeout 10)))
      (unless answer (error "Suspended thread did not respond"))
      (if (car answer) (cdr answer) (error "~A" (cdr answer))))))

(defun service-stop (stop)
  (loop for job = (sb-concurrency:receive-message (suspension-commands stop))
        until (eq job :detach) do
          (let ((resume nil))
            (handler-case
                (multiple-value-bind (body action) (funcall (car job) stop)
                  (setf resume action)
                  (when resume (forget-stop stop))
                  (sb-concurrency:send-message (cdr job) (cons t body)))
              (error (e)
                (sb-concurrency:send-message (cdr job) (cons nil (princ-to-string e)))))
            (when resume (return resume)))))

(defun dap-stop (reason &optional condition entry)
  (let ((client *debug-client*))
    (when (and (sextant.runtime:attached-p) (not *in-debugger*)
               (or (null *worker-client*) (eq client *worker-client*)))
      (let* ((*in-debugger* t)
             (owner sb-thread:*current-thread*)
             (id (thread-id owner))
             (stepping (eq :step reason))
             (stop (make-suspension :client client :thread owner :id id :stepping stepping
                                    :condition condition :frames (let ((frames (capture-frames stepping)))
                                                                  (if entry (cons entry frames) frames))
                                    :restarts (when condition (compute-restarts condition))))
             (action nil))
        (bt:with-lock-held (*debug-lock*)
          (unless (and (eq client *debug-client*) *dap-debugger-active*)
            (return-from dap-stop))
          (setf (gethash id *stops*) stop)
          (dolist (frame (suspension-frames stop))
            (setf (gethash (live-frame-id frame) *owners*) stop)))
        (unwind-protect
             (progn
               (send-dap-event "stopped"
                               (make-json-object "reason" (string-downcase reason)
                                                 "threadId" id "allThreadsStopped" :false
                                                 "description" (if condition
                                                                   (condition-summary condition)
                                                                   (string-downcase reason)))
                               client)
               (setf action (service-stop stop)))
          (forget-stop stop))
        (if (functionp action)
            (let ((*in-debugger* nil)) (funcall action))
            action)))))

(defun debug-step (condition)
  (when (typep condition 'sb-ext:step-form-condition)
    (case (dap-stop :step)
      (:into (sb-ext:step-into condition))
      (:next (sb-ext:step-next condition))
      (:out (invoke-restart 'sb-ext:step-out))
      (otherwise (sb-ext:step-continue condition)))))

(defun sextant.runtime:pause ()
  "Cooperative stop at a point chosen by the application."
  (dap-stop :breakpoint))

(defmacro sextant.runtime:with-debugging (&body body)
  "Inspect errors before unwinding, only within this dynamic extent."
  `(let ((sb-ext:*stepper-hook* #'debug-step))
     (handler-bind ((error (lambda (condition)
                             (when *dap-break-on-exceptions* (dap-stop :exception condition)))))
       ,@body)))

(defun detach-debugger ()
  (bt:with-lock-held (*debug-lock*)
    (setf *dap-debugger-active* nil)
    (maphash (lambda (id stop)
               (declare (ignore id))
               (sb-concurrency:send-message (suspension-commands stop) :detach))
             *stops*)
    (clrhash *stops*)
    (clrhash *owners*))
  (stop-tracing)
  (remove-all-breakpoints)
  (clrhash *dap-breakpoints*)
  (clrhash *dap-function-breakpoints*))

(defvar *dap-installed-bp-symbols* (make-hash-table :test 'equal)
  "Map of encapsulation key -> function symbol, for cleanup.
Key is (file-path . line) for line breakpoints, or function name string
for function breakpoints.")

(defvar *dap-installed-fn-bps* (make-hash-table :test 'equal)
  "Set of function names (strings) that currently have a breakpoint
encapsulation installed.")

;;; --- Breakpoint Installation ---

(defun find-function-for-breakpoint (file-path line)
  "Find the function symbol whose definition encloses LINE in FILE-PATH.
LINE is 1-based (DAP convention). Returns a symbol or NIL."
  (let ((entry (index-find-enclosing-definition file-path (1- line))))
    (when entry
      (let ((name (index-entry-name entry)))
        (find-symbol-in-packages name)))))

(defun make-breakpoint-wrapper (fn-sym)
  "Create a breakpoint wrapper function for FN-SYM.
The wrapper signals a breakpoint stop when the debugger is active,
then calls the original function."
  (lambda (original &rest args)
    (let ((client *debug-client*))
      (when (and client (not *in-debugger*)
                 (not (eq sb-thread:*current-thread* (debug-client-reader client))))
        ;; Encapsulation runs before the callee has a physical frame.
        (dap-stop :breakpoint nil
                  (make-live-frame :id (handle-id) :name fn-sym
                                   :arguments
                                   (loop for value in args for i from 0
                                         collect (cons (format nil "ARG~D" i) value))))))
    (apply original args)))

(defun breakable-p (symbol)
  (and symbol (fboundp symbol) (not (macro-function symbol))
       (not (special-operator-p symbol))
       (not (eq (symbol-package symbol) (find-package :sextant)))
       (not (sb-ext:package-locked-p (symbol-package symbol)))))

(defun install-line-breakpoint (file-path line)
  "Install a breakpoint at FILE-PATH:LINE by encapsulating the
enclosing function. Returns T if a breakpoint was installed, NIL
if no enclosing function was found."
  (let ((fn-sym (find-function-for-breakpoint file-path line)))
    (when (breakable-p fn-sym)
      (let ((key (cons file-path line)))
        ;; Don't double-install on the same function
        (unless (gethash key *dap-installed-bp-symbols*)
          (handler-case
              (progn
                (sb-int:encapsulate fn-sym 'sextant-dap-bp
                  (make-breakpoint-wrapper fn-sym))
                (setf (gethash key *dap-installed-bp-symbols*) fn-sym)
                (lsp-log "Breakpoint installed: ~a:~d -> ~a" file-path line fn-sym)
                t)
            (error (e)
              (lsp-log "Failed to install breakpoint ~a:~d: ~a" file-path line e)
              nil)))))))

(defun remove-line-breakpoint (file-path line)
  "Remove a breakpoint at FILE-PATH:LINE."
  (let ((key (cons file-path line)))
    (let ((fn-sym (gethash key *dap-installed-bp-symbols*)))
      (when fn-sym
        (handler-case
            (sb-int:unencapsulate fn-sym 'sextant-dap-bp)
          (error () nil))
        (remhash key *dap-installed-bp-symbols*)
        (lsp-log "Breakpoint removed: ~a:~d" file-path line)))))

(defun install-function-breakpoint (fn-name)
  "Install a function breakpoint on the function named FN-NAME (string).
Returns T if installed, NIL if the function was not found."
  (multiple-value-bind (sym) (find-symbol-in-packages fn-name)
    (when (breakable-p sym)
      (unless (gethash fn-name *dap-installed-fn-bps*)
        (handler-case
            (progn
              (sb-int:encapsulate sym 'sextant-dap-fn-bp
                (make-breakpoint-wrapper sym))
              (setf (gethash fn-name *dap-installed-fn-bps*) sym)
              (lsp-log "Function breakpoint installed: ~a" fn-name)
              t)
          (error (e)
            (lsp-log "Failed to install function breakpoint ~a: ~a" fn-name e)
            nil))))))

(defun remove-function-breakpoint (fn-name)
  "Remove a function breakpoint on the function named FN-NAME."
  (let ((sym (gethash fn-name *dap-installed-fn-bps*)))
    (when sym
      (handler-case
          (sb-int:unencapsulate sym 'sextant-dap-fn-bp)
        (error () nil))
      (remhash fn-name *dap-installed-fn-bps*)
      (lsp-log "Function breakpoint removed: ~a" fn-name))))

(defun remove-all-breakpoints ()
  "Remove all installed line and function breakpoints."
  (maphash (lambda (key fn-sym)
             (declare (ignore key))
             (handler-case
                 (sb-int:unencapsulate fn-sym 'sextant-dap-bp)
               (error () nil)))
           *dap-installed-bp-symbols*)
  (clrhash *dap-installed-bp-symbols*)
  (maphash (lambda (fn-name sym)
             (declare (ignore fn-name))
             (handler-case
                 (sb-int:unencapsulate sym 'sextant-dap-fn-bp)
               (error () nil)))
           *dap-installed-fn-bps*)
  (clrhash *dap-installed-fn-bps*))

(defun sync-line-breakpoints (file-path lines)
  "Synchronize line breakpoints for FILE-PATH to match the given LINES list.
Installs new breakpoints and removes ones that are no longer present."
  (let ((old-lines (gethash file-path *dap-breakpoints*))
        (new-lines (sort (copy-list lines) #'<)))
    ;; Remove breakpoints that are no longer present
    (dolist (old-line old-lines)
      (unless (member old-line new-lines)
        (remove-line-breakpoint file-path old-line)))
    ;; Install new breakpoints
    (dolist (new-line new-lines)
      (unless (member new-line old-lines)
        (install-line-breakpoint file-path new-line)))
    ;; Update the stored hash
    (setf (gethash file-path *dap-breakpoints*) new-lines)))

(defun sync-function-breakpoints (fn-names)
  "Synchronize function breakpoints to match FN-NAMES (list of strings)."
  ;; Remove breakpoints no longer present
  (maphash (lambda (fn-name sym)
             (declare (ignore sym))
             (unless (member fn-name fn-names :test #'string=)
               (remove-function-breakpoint fn-name)))
           *dap-installed-fn-bps*)
  ;; Install new breakpoints
  (dolist (fn-name fn-names)
    (unless (gethash fn-name *dap-installed-fn-bps*)
      (install-function-breakpoint fn-name))))

(defun install-pending-breakpoints ()
  "Install all breakpoints that have been requested via setBreakpoints
and setFunctionBreakpoints but not yet installed (e.g. because the
debugger was not active when they were set)."
  (maphash (lambda (path lines)
             (dolist (line lines)
               (install-line-breakpoint path line)))
           *dap-breakpoints*)
  (maphash (lambda (fn-name dummy)
             (declare (ignore dummy))
             (install-function-breakpoint fn-name))
           *dap-function-breakpoints*))
