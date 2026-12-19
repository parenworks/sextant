(defpackage :sextant-parenscript
  (:use :cl :sextant.ext :sextant.source))
(in-package :sextant-parenscript)

(defclass parenscript (extension) ()
  (:documentation "Browser binding completion and JavaScript names in PS forms; static macro checks supplement normal SBCL compiler diagnostics."))

(defparameter *browser*
  '(("document" "query-selector" "query-selector-all" "get-element-by-id" "create-element"
     "body" "title" "add-event-listener" "remove-event-listener")
    ("window" "location" "history" "document" "request-animation-frame" "fetch"
     "set-timeout" "clear-timeout" "add-event-listener" "remove-event-listener")
    ("console" "log" "debug" "warn" "error" "table" "time" "time-end")
    ("navigator" "clipboard" "language" "on-line" "user-agent")
    ("local-storage" "get-item" "set-item" "remove-item" "clear")
    ("-json" "parse" "stringify") ("-math" "random" "floor" "ceil" "max" "min")))

(defun ps-context (node)
  (inside node "ps:ps" "parenscript:ps" "ps:ps-doc" "parenscript:ps-doc"
          "ps:ps-to-stream" "parenscript:ps-to-stream"))

(defun javascript-name (name)
  (with-output-to-string (out)
    (loop with upper = nil for char across name do
      (unless (char= char #\-)
        (write-char (if upper (char-upcase char) char) out))
      (setf upper (char= char #\-)))))

(defmethod at-point ((provider parenscript) operation uri text line column)
  (let ((node (node-at text (line-col-to-offset text line column))))
    (when (and node (ps-context node) (not (literal node)))
      (let* ((chain (inside node "chain" "ps:chain" "@" "ps:@"))
             (receiver (argument chain 1))
             (object (and (not (eq receiver node)) (assoc (word receiver) *browser* :test #'equal)))
             (candidates (if object (cdr object)
                             (append (mapcar #'car *browser*)
                                     '("fetch" "set-timeout" "clear-timeout" "request-animation-frame")))))
        (case operation
          (:completion (choices text node candidates "Parenscript browser binding" :kind 2))
          (:hover (when (member (word node) candidates :test #'equal)
                    (hover "JavaScript: `~A~A`"
                           (if object (concatenate 'string (javascript-name (car object)) ".") "")
                           (javascript-name (word node))))))))))

(defmethod diagnostics ((provider parenscript) uri text)
  (loop for form in (nodes text) for op = (head form) for size = (length (children form))
        ;; A list inside CHAIN denotes a JS method call, e.g. Object.create(null).
        when (and op (closed-p form) (ps-context form)
                  (not (member (head (parent form)) '("chain" "ps:chain") :test #'equal))
                  (or (and (member op '("@" "ps:@" "chain" "ps:chain") :test #'equal) (< size 3))
                      (and (member op '("setf" "ps:setf" "create" "ps:create") :test #'equal)
                           (evenp size))
                      (and (equal op "if") (not (<= 3 size 4)))))
          collect (issue "Parenscript" "malformed-form" text (argument form 0)
                         "Check ~A: ~A." op
                         (cond ((equal op "if") "expected test, then and optional else")
                               ((search "@" op) "expected object and property")
                               ((search "chain" op) "expected receiver and member")
                               (t "expected paired names and values")))))

(register-extension "parenscript" 'parenscript)
