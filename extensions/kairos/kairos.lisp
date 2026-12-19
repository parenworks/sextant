(defpackage :sextant-kairos
  (:use :cl :sextant.ext))
(in-package :sextant-kairos)

(defclass kairos (extension) ())
(defstruct token word start end)

(defun variable-p (token)
  (and (token-p token) (char= #\? (char (token-word token) 0))))

(defun token-range (text token)
  (make-range text (token-start token) (token-end token)))

(defun query-forms (text)
  "Collect only complete qualified query forms, without interning or reading source."
  (unless (search "kairos:q" text :test #'char-equal)
    (return-from query-forms nil))
  (let ((cursor 0) (after-open nil) (stack nil) (queries nil))
    (loop for (start end) = (multiple-value-list (next-token text cursor))
          while start do
      (let ((word (subseq text start end)))
        (cond
          ((equal word "(") (when stack (push nil stack)))
          ((equal word ")")
           (when stack
             (let ((form (nreverse (pop stack))))
               (if stack (push form (first stack)) (push form queries)))))
          (stack (push (make-token :word word :start start :end end) (first stack)))
          ((and after-open (member word '("kairos:q" "kairos:q-first" "kairos:q-all")
                                   :test #'string-equal))
           (push nil stack)))
        (setf cursor end after-open (equal word "("))))
    (nreverse queries)))

(defun query-variables (form)
  ;; Do not infer bindings for disjunctions, negations, rules, aggregates
  ;; or computed clauses. An unknown query is not an erroneous query.
  (let (selected patterns inputs)
    (loop for (key value) on form by #'cddr do
      (unless (token-p key) (return-from query-variables nil))
      (let ((word (token-word key)))
        (cond ((string-equal word ":select") (setf selected value))
              ((string-equal word ":where") (setf patterns value))
              ((string-equal word ":in") (setf inputs value)))))
    (when (and (consp selected) (every #'variable-p selected)
               (consp patterns)
               (every (lambda (pattern)
                        (and (consp pattern) (= 3 (length pattern))
                             (every #'token-p pattern)
                             (let ((entity (first pattern)))
                               (or (variable-p entity)
                                   (string-equal "nil" (token-word entity))
                                   (every #'digit-char-p (token-word entity))))))
                      patterns)
               (listp inputs))
      (let ((bindings (loop for pattern in patterns append (remove-if-not #'variable-p pattern))))
        (loop while inputs for input = (pop inputs) do
          (cond ((variable-p input) (push input bindings))
                ((and (token-p input) inputs
                      (member (token-word input) '(":as-of" ":at-time" ":since" ":history")
                              :test #'string-equal))
                 (pop inputs))
                (t (return-from query-variables nil))))
        (values selected bindings)))))

(defun binding-for (token bindings)
  (find (token-word token) bindings :key #'token-word :test #'string-equal))

(defmethod diagnostics ((provider kairos) uri text)
  (loop for form in (query-forms text) append
    (multiple-value-bind (selected bindings) (query-variables form)
      (loop for token in selected unless (binding-for token bindings)
            collect (make-json-object
                     "source" "Kairos" "code" "unbound-projection" "severity" 2
                     "range" (token-range text token)
                     "message" (format nil "~A is selected but not bound in :where or :in."
                                       (token-word token)))))))

(defmethod at-point ((provider kairos) operation uri text line column)
  (unless (eq operation :definition) (return-from at-point nil))
  (let ((offset (line-col-to-offset text line column)))
    (dolist (form (query-forms text))
      (multiple-value-bind (selected bindings) (query-variables form)
        (dolist (token selected)
          (when (<= (token-start token) offset (token-end token))
            (let ((binding (binding-for token bindings)))
              (when binding
                (return-from at-point
                  (make-json-object "uri" uri "range" (token-range text binding)))))))))))

(register-extension "kairos" 'kairos)
