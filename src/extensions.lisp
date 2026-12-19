(in-package :sextant.extensions)

(defclass extension () ()
  (:documentation "One instance per initialized Sextant server, not per document."))

(defgeneric start-extension (extension root-uri)
  (:documentation "Initialize workspace state. ROOT-URI may be NIL.")
  (:method ((extension extension) root-uri) nil))

(defgeneric stop-extension (extension)
  (:documentation "Release workspace resources, including any open documents.")
  (:method ((extension extension)) nil))

(defgeneric update-document (extension uri text)
  (:documentation "Index the complete text after open/change. NIL means closed.")
  (:method ((extension extension) uri text) nil))

(defgeneric completion-triggers (extension)
  (:documentation "Additional single-character strings advertised during initialize.")
  (:method ((extension extension)) nil))

(defgeneric at-point (extension operation uri text line column)
  (:documentation "Answer :HOVER, :DEFINITION, :REFERENCES or :COMPLETION with an
LSP result. NIL defers to the next extension, then to Common Lisp.")
  (:method ((extension extension) operation uri text line column) nil))

(defgeneric diagnostics (extension uri text)
  (:documentation "Return a list of LSP diagnostics. May run on a worker thread.")
  (:method ((extension extension) uri text) nil))

(defgeneric code-actions (extension uri text range context)
  (:documentation "Return a list of LSP code actions in addition to the core actions.")
  (:method ((extension extension) uri text range context) nil))

(defun make-range (text start end)
  "Convert a half-open span of character offsets to a Sextant LSP range."
  (flet ((position-at (offset)
           (let ((pos (offset-to-line-col text offset)))
             (make-json-object "line" (car pos) "character" (cdr pos)))))
    (make-json-object "start" (position-at start) "end" (position-at end))))

(defparameter *token*
  (cl-ppcre:create-scanner
   ";[^\\n]*|#\\||\\|#|#\\\\.|\"(?:\\\\.|[^\"\\\\])*\"?|[()]|[^\\s();\"#|]+"))

(defun next-token (text cursor)
  "Return START, END of the next simple source token, or NIL at EOF.
Skips comments without invoking the Lisp reader. Not a full readtable."
  (loop
    (multiple-value-bind (start end) (cl-ppcre:scan *token* text :start cursor)
      (unless start (return))
      (cond
        ((char= (char text start) #\;) (setf cursor end))
        ((and (char= (char text start) #\#) (char= (char text (1+ start)) #\|))
         (let ((level 1))
           (cl-ppcre:do-matches (a b "#\\||\\|#" text nil :start end)
             (incf level (if (char= (char text a) #\#) 1 -1))
             (when (zerop level) (setf cursor b) (return)))
           (when (plusp level) (return))))
        (t (return (values start end)))))))

(defvar *registry* nil)

(defun register-extension (name class &key (api-version 1))
  "Register a provider class at module load time. No instance is started yet."
  (unless (and (eql api-version 1) (stringp name)
               (cl-ppcre:scan "^[a-z][a-z0-9-]*$" name)
               (symbolp class) (find-class class nil) (subtypep class 'extension))
    (error "Invalid Sextant extension ~S (~S, API ~S)" name class api-version))
  (let ((old (assoc name *registry* :test #'equal)))
    (cond ((not old) (setf *registry* (append *registry* (list (cons name class)))))
          ((not (eq (cdr old) class)) (error "Duplicate Sextant extension: ~A" name))))
  name)

(defun registered-extensions ()
  "Names in registration order. Registration does not imply activation."
  (mapcar #'car *registry*))

(in-package :sextant)

(defvar *active-extensions* nil)
(defvar *source-cache* nil)

(defun invoke-extension (entry function &rest args)
  ;; In particular, FORMAT T in a module must not corrupt the stdio stream.
  (let ((*standard-output* *error-output*))
    (handler-case (values (apply function (cdr entry) args) t)
      (error (condition)
        (lsp-log "Extension ~A failed in ~A: ~A" (car entry) function condition)
        (values nil nil)))))

(defun stop-extensions ()
  (dolist (entry (reverse (shiftf *active-extensions* nil)))
    (invoke-extension entry 'sextant.ext:stop-extension)))

(defun activate-extensions (params)
  (let* ((options (json-get params "initializationOptions"))
         (selection (and (json-alist-p options)
                         (assoc "sextantExtensions" options :test #'equal)))
         (names (if selection (cdr selection) (sextant.ext:registered-extensions)))
         (root (json-get params "rootUri")))
    (unless (and (listp names) (every #'stringp names))
      (error "sextantExtensions must be an array of registered names"))
    (stop-extensions)
    (dolist (name (remove-duplicates names :test #'equal :from-end t))
      (let ((class (cdr (assoc name sextant.ext::*registry* :test #'equal))))
        (if (not class)
            (lsp-log "Ignoring unregistered extension ~S" name)
            (handler-case
                (let* ((*standard-output* *error-output*)
                       (entry (cons name (make-instance class))))
                  (if (nth-value 1 (invoke-extension entry 'sextant.ext:start-extension root))
                      (push entry *active-extensions*)
                      (invoke-extension entry 'sextant.ext:stop-extension)))
              (error (e) (lsp-log "Cannot create extension ~A: ~A" name e))))))
    (setf *active-extensions* (nreverse *active-extensions*))))

(defun extensions-update (uri text)
  (let ((*source-cache* nil))
    (dolist (entry *active-extensions*)
      (invoke-extension entry 'sextant.ext:update-document uri text))))

(defun extension-at-point (operation uri text line column)
  (let ((*source-cache* nil))
    (loop for entry in *active-extensions*
          thereis (invoke-extension entry 'sextant.ext:at-point operation uri text line column))))

(defun extension-results (function &rest args)
  (let ((*source-cache* nil))
    (loop for entry in *active-extensions*
          for result = (apply #'invoke-extension entry function args)
          when (alexandria:proper-list-p result) append result)))

(defun describe-extension (name)
  (let ((class (cdr (assoc name sextant.ext::*registry* :test #'equal))))
    (when class
      (make-json-object "name" name
                        "description" (or (documentation class 'type) "No documentation.")
                        "active" (if (assoc name *active-extensions* :test #'equal) t :false)))))

(defun extension-status ()
  (make-json-object "available" (or (sextant.ext:registered-extensions) (json-empty-array))
                    "active" (or (mapcar #'car *active-extensions*) (json-empty-array))))
