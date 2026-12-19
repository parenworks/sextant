(defpackage :sextant-fluxion
  (:use :cl :sextant.ext :sextant.source)
  (:import-from :alexandria #:assoc-value #:starts-with-subseq #:hash-table-values))
(in-package :sextant-fluxion)

(defclass fluxion (extension)
  ((documents :initform (make-hash-table :test 'equal) :reader documents)
   (lock :initform (bt:make-lock "fluxion-index") :reader index-lock))
  (:documentation "Navigate action routes, components, lifecycle methods and reactive accessors. Suggest repairs for unknown actions."))

(defmethod completion-triggers ((provider fluxion)) '("/"))

;;; Index only literal declarations. A buffer may be incomplete, and the
;;; package nicknames used by the application need not exist in Sextant.
(defstruct fx-action class name uri range)
(defstruct fx-route id name start end)
(defstruct fx-index components actions routes symbols)
(defstruct fx-symbol name class role location)

(defun index-symbols (index uri text)
  (labels ((record (node class role)
             (when (word node)
               (push (make-fx-symbol :name (word node) :class class :role role
                                     :location (location uri text node))
                     (fx-index-symbols index)))))
    (loop for form in (nodes text) for op = (head form) when op do
      (let ((short (subseq op (1+ (or (position #\: op :from-end t) -1))))
            (name (argument form 1)))
        (cond
          ((and (equal short "defcomponent") (word name))
           (record name (word name) :component)
           (let ((slots (option form ":slots")))
             (when slots
               (dolist (slot (children slots))
                 (when (equal (word (option slot ":cell")) "t")
                   (record (or (option slot ":accessor") (argument slot 0)) (word name) :cell))))))
          ((equal short "defaction") (record name (word name) :action))
          ((and (equal short "defmethod") (word name)
                (cl-ppcre:scan "(^|:)component-(mounted|unmounted|connected)$" (word name)))
           (let ((class (argument (argument (argument form 2) 0) 1)))
             (record class (word class) (word name))
             (record name (word class) :hook))))))))

(defun fx-scan (uri text)
  (let ((index (make-fx-index))
        (depth 0) (operator nil) (class nil) (previous nil)
        (cursor 0))
    (unless (or (search "defaction" text :test #'char-equal)
                (search "defcomponent" text :test #'char-equal)
                (search "/action/" text)
                (search "component-" text))
      (return-from fx-scan index))
    (index-symbols index uri text)
    (loop for (start end) = (multiple-value-list (next-token text cursor))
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
                                        :range (make-range text (1+ start) end))
                        (fx-index-actions index)))))
             (setf previous word))))))
    index))

(defmethod update-document ((provider fluxion) uri text)
  (let ((index (and text (fx-scan uri text))))
    (bt:with-lock-held ((index-lock provider))
      (if index (setf (gethash uri (documents provider)) index)
          (remhash uri (documents provider))))))

(defun fx-actions-for (id indices)
  (loop for index in indices append
        (loop for action in (fx-index-actions index)
              for class = (fx-action-class action)
              for key = (or (loop for source in indices
                                  thereis (assoc-value (fx-index-components source) class :test #'equal))
                            class)
              when (equal key id) collect action)))

(defun component-info (provider operation text offset)
  (let* ((node (node-at text offset))
         (name (word node))
         (all (bt:with-lock-held ((index-lock provider))
                (loop for index being the hash-values of (documents provider)
                      append (fx-index-symbols index))))
         (hit (find name all :key #'fx-symbol-name :test #'equal)))
    (when hit
      (let* ((class (fx-symbol-class hit))
             (related (remove-if-not (lambda (s) (equal class (fx-symbol-class s))) all))
             (accessor (eq :cell (fx-symbol-role hit))))
        (case operation
          (:definition
           (let ((target (if accessor hit (find :component related :key #'fx-symbol-role))))
             (when target (fx-symbol-location target))))
          (:references
           (loop for s in related unless (member (fx-symbol-role s) '(:hook :cell))
                 collect (fx-symbol-location s)))
          (:hover
           (if accessor (hover "Fluxion: `~A` reads/writes a reactive cell on `~A`." name class)
               (hover "Fluxion component `~A`~%~%Reactive cells: ~{~A~^, ~}~%~%Lifecycle: ~{~A~^, ~}"
                      class (loop for s in related when (eq (fx-symbol-role s) :cell)
                                    collect (fx-symbol-name s))
                      (loop for s in related when (stringp (fx-symbol-role s))
                              collect (fx-symbol-role s))))))))))

(defmethod at-point ((provider fluxion) operation uri text line col)
  (let* ((local (bt:with-lock-held ((index-lock provider)) (gethash uri (documents provider))))
         (routes (and local (fx-index-routes local)))
         (offset (line-col-to-offset text line col))
         (route (find-if (lambda (r) (<= (fx-route-start r) offset (fx-route-end r))) routes)))
    (unless route
      (return-from at-point (component-info provider operation text offset)))
    (when route
      (let* ((indices (bt:with-lock-held ((index-lock provider))
                        (cons local (remove local (hash-table-values (documents provider))))))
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
             (let ((range (make-range text (fx-route-start route) (fx-route-end route))))
               (make-json-object
                "isIncomplete" :false
                "items" (loop for name in (remove-duplicates (mapcar #'fx-action-name actions)
                                                             :test #'equal)
                              collect (make-json-object
                                       "label" name "kind" 2 "detail" "Fluxion action"
                                       "textEdit" (make-json-object "range" range "newText" name))))))))))))

(defmethod diagnostics ((provider fluxion) uri text)
  (let* ((local (fx-scan uri text))
         (others (bt:with-lock-held ((index-lock provider))
                   (loop for key being the hash-keys of (documents provider) using (hash-value index)
                         unless (equal key uri) collect index)))
         (indices (cons local others)))
    (loop for route in (fx-index-routes local)
          for actions = (fx-actions-for (fx-route-id route) indices)
          for name = (fx-route-name route)
          when (and actions (plusp (length name))
                    (not (find name actions :key #'fx-action-name :test #'string-equal)))
            collect (make-json-object
                     "range" (make-range text (fx-route-start route) (fx-route-end route))
                     "source" "Fluxion" "severity" 2 "code" "unresolved-action"
                     "message" (format nil "No :~a handler for ~a in open buffers. Known: ~{~a~^, ~}."
                                       name (fx-route-id route) (mapcar #'fx-action-name actions))))))

(defmethod code-actions ((provider fluxion) uri text range context)
  (let* ((pos (json-get range "start"))
         (offset (line-col-to-offset text (json-get pos "line") (json-get pos "character")))
         (local (fx-scan uri text))
         (indices (bt:with-lock-held ((index-lock provider))
                    (hash-table-values (documents provider))))
         (kinds (json-get context "only")))
    (when (or (null kinds) (member "quickfix" kinds :test #'equal))
      (loop for route in (fx-index-routes local)
            for names = (remove-duplicates (mapcar #'fx-action-name
                                                   (fx-actions-for (fx-route-id route) indices))
                                          :test #'equal)
            when (and (<= (fx-route-start route) offset (fx-route-end route))
                      (not (member (fx-route-name route) names :test #'string-equal)))
              append
                (loop for name in names
                      for edit = (make-json-object "range" (make-range text (fx-route-start route)
                                                                       (fx-route-end route))
                                                   "newText" name)
                      collect (make-json-object
                               "title" (format nil "Use Fluxion action :~A" name)
                               "kind" "quickfix"
                               "edit" (make-json-object "changes" (list (cons uri (list edit))))))))))

(register-extension "fluxion" 'fluxion)
