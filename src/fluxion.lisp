(in-package :sextant)

;;; Index only literal declarations. A buffer may be incomplete, and the
;;; package nicknames used by the application need not exist in Sextant.
(defstruct fx-action class name uri range)
(defstruct fx-route id name start end)
(defstruct fx-index components actions routes)
(defvar *fx-documents* (make-hash-table :test 'equal))
(defvar *fx-lock* (bt:make-lock "fluxion-index"))

(defun fx-range (text start end)
  (flet ((position-at (offset)
           (let ((pos (offset-to-line-col text offset)))
             (make-json-object "line" (car pos) "character" (cdr pos)))))
    (make-json-object "start" (position-at start) "end" (position-at end))))

(defparameter *fx-token*
  (cl-ppcre:create-scanner
   ";[^\\n]*|#\\||\\|#|#\\\\.|\"(?:\\\\.|[^\"\\\\])*\"?|[()]|[^\\s();\"#|]+"))

(defun fx-next-token (text cursor)
  ;; Skip whole comments before tokenizing their contents: quotation marks
  ;; inside a nested block comment need not balance.
  (loop
    (multiple-value-bind (start end) (cl-ppcre:scan *fx-token* text :start cursor)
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

(defun fx-scan (uri text)
  (let ((index (make-fx-index))
        (depth 0) (operator nil) (class nil) (previous nil)
        (cursor 0))
    (unless (or (search "defaction" text :test #'char-equal)
                (search "defcomponent" text :test #'char-equal)
                (search "/action/" text))
      (return-from fx-scan index))
    (loop for (start end) = (multiple-value-list (fx-next-token text cursor))
          while start do
      (setf cursor end)
      (let* ((token (subseq text start end))
             (first (char token 0)))
        (cond
          ((char= first #\()
           (incf depth)
           (when (= depth 1) (setf operator nil class nil))
           (setf previous nil))
          ((char= first #\))
           (setf depth (max 0 (1- depth)) previous nil))
          ((char= first #\")
           (let* ((closed (and (> (length token) 1) (char= #\" (char token (1- (length token))))))
                  (literal (subseq token 1 (when closed (1- (length token))))))
             (cond
               ((and class (equal previous ":id") closed
                     (or (and (= depth 1) (equal operator "defcomponent"))
                         (and (= depth 2) (equal operator "defclass"))))
                (setf (assoc-value (fx-index-components index) class :test #'equal) literal))
               ((and previous (starts-with-subseq ":data-on-" previous)
                     (starts-with-subseq "/action/" literal))
                (cl-ppcre:register-groups-bind (id name)
                    ("^/action/([A-Za-z0-9_-]+)/([A-Za-z0-9_-]*)(?:[?#].*)?$" literal)
                  (let ((offset (+ start 10 (length id))))
                    (push (make-fx-route :id id :name name :start offset :end (+ offset (length name)))
                          (fx-index-routes index)))))))
           (setf previous nil))
          (t
           (let ((word (string-downcase token)))
             (when (= depth 1)
               (cond
                 ((null operator)
                  (setf operator (subseq word (1+ (or (position #\: word :from-end t) -1)))))
                 ((null class)
                  (setf class word)
                  (when (equal operator "defcomponent")
                    (push (cons class class) (fx-index-components index))))
                 ((and (equal operator "defaction") (equal previous class)
                       (cl-ppcre:scan "^:[a-z0-9_-]+$" word))
                  (push (make-fx-action :class class :name (subseq word 1) :uri uri
                                        :range (fx-range text (1+ start) end))
                        (fx-index-actions index)))))
             (setf previous word))))))
    index))

(defun fx-update (uri text)
  (let ((index (and text (fx-scan uri text))))
    (bt:with-lock-held (*fx-lock*)
      (if index (setf (gethash uri *fx-documents*) index)
          (remhash uri *fx-documents*)))))

(defun fx-actions-for (id indices)
  (loop for index in indices append
        (loop for action in (fx-index-actions index)
              for class = (fx-action-class action)
              for key = (or (loop for source in indices
                                  thereis (assoc-value (fx-index-components source) class :test #'equal))
                            class)
              when (equal key id) collect action)))

(defun fx-at-point (uri text line col operation)
  (let* ((local (bt:with-lock-held (*fx-lock*) (gethash uri *fx-documents*)))
         (routes (and local (fx-index-routes local)))
         (offset (and routes (line-col-to-offset text line col)))
         (route (find-if (lambda (r) (<= (fx-route-start r) offset (fx-route-end r))) routes)))
    (when route
      (let* ((indices (bt:with-lock-held (*fx-lock*)
                        (cons local (remove local (hash-table-values *fx-documents*)))))
             (actions (fx-actions-for (fx-route-id route) indices))
             (action (find (fx-route-name route) actions :key #'fx-action-name :test #'string-equal)))
        (case operation
          (:definition
           (when action
             (make-json-object "uri" (fx-action-uri action) "range" (fx-action-range action))))
          (:hover
           (when action
             (make-json-object "contents"
                               (format nil "Fluxion: `(defaction ~a :~a ...)`"
                                       (fx-action-class action) (fx-action-name action)))))
          (:completion
           (when actions
             (let ((range (fx-range text (fx-route-start route) (fx-route-end route))))
               (make-json-object
                "isIncomplete" :false
                "items" (loop for name in (remove-duplicates (mapcar #'fx-action-name actions)
                                                             :test #'equal)
                              collect (make-json-object
                                       "label" name "kind" 2 "detail" "Fluxion action"
                                       "textEdit" (make-json-object "range" range "newText" name))))))))))))

(defun fx-diagnostics (uri text)
  (let* ((local (fx-scan uri text))
         (others (bt:with-lock-held (*fx-lock*)
                   (loop for key being the hash-keys of *fx-documents* using (hash-value index)
                         unless (equal key uri) collect index)))
         (indices (cons local others)))
    (loop for route in (fx-index-routes local)
          for actions = (fx-actions-for (fx-route-id route) indices)
          for name = (fx-route-name route)
          when (and actions (plusp (length name))
                    (not (find name actions :key #'fx-action-name :test #'string-equal)))
            collect (make-json-object
                     "range" (fx-range text (fx-route-start route) (fx-route-end route))
                     "source" "Fluxion" "severity" 2 "code" "unresolved-action"
                     "message" (format nil "No :~a handler for ~a in open buffers. Known: ~{~a~^, ~}."
                                       name (fx-route-id route) (mapcar #'fx-action-name actions))))))
