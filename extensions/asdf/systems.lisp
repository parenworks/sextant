(defpackage :sextant-asdf
  (:use :cl :sextant.ext :sextant.source))
(in-package :sextant-asdf)

(defclass systems (indexed-extension) ()
  (:documentation "ASDF systems, dependency and sibling component lookup. Checks literal files and the source registry without loading workspace .asd files."))

(defun system-form (node)
  (inside node "asdf:defsystem" "defsystem" "asdf/system:defsystem"))

(defun designator (node)
  (when (word node) (string-downcase (or (literal node) (string-left-trim ":" (word node))))))

(defmethod index-document ((provider systems) uri text)
  (loop for form in (nodes text) for name = (argument form 1)
        when (and (form-p form) (eq form (system-form form)) (designator name))
          collect (cons (designator name) (location uri text name))))

(defun dependency-owner (node)
  (let ((container (parent node)))
    (when (and container (parent container)
               (or (eq container (option (parent container) ":depends-on"))
                   (eq container (option (parent container) ":defsystem-depends-on"))))
      (parent container))))

(defun registry-file (name)
  ;; FIND-SYSTEM can execute a system definition. Only ask for its pathname.
  (when (and name (cl-ppcre:scan "^[a-z0-9_.+-]+(?:/[a-z0-9_.+-]+)*$" name))
    (asdf/system-registry:sysdef-source-registry-search (asdf:primary-system-name name))))

(defun component-path (uri form)
  (let ((node (argument form 1)) (parts nil))
    (when (and node (literal node) (closed-p node) (alexandria:starts-with-subseq "file:///" uri)
               (not (find #\% uri)))
      (loop for ancestor = form then (parent ancestor) while ancestor do
        (when (option ancestor ":pathname") (return-from component-path nil))
        (when (equal (head ancestor) ":module")
          (let ((module (argument ancestor 1)))
            (unless (and module (literal module)) (return-from component-path nil))
            (push (literal module) parts))))
      (let ((path (format nil "~{~A/~}~A.lisp" parts (literal node))))
        (when (and (cl-ppcre:scan "^[a-zA-Z0-9_.+-]+(?:/[a-zA-Z0-9_.+-]+)*$" path)
                   (not (search ".." path)))
          (merge-pathnames path (uiop:pathname-directory-pathname (subseq uri 7))))))))

(defun file-location (path)
  (when (and path (probe-file path))
    (make-json-object "uri" (concatenate 'string "file://" (namestring path))
                      "range" (make-range "" 0 0))))

(defun siblings (owner)
  (loop for item in (children (option owner ":components"))
        when (member (head item) '(":file" ":module" ":static-file") :test #'equal)
          collect (argument item 1)))

(defmethod at-point ((provider systems) operation uri text line column)
  (let* ((node (node-at text (line-col-to-offset text line column)))
         (system (system-form node)))
    (when system
      (let* ((owner (dependency-owner node)) (name (designator node))
             (records (workspace-records provider))
             (group (and owner (not (eq owner system)) (parent (parent owner))))
             (local (and group (option group ":components") (siblings group))))
        (cond
          (owner
           (case operation
             (:completion
              (let ((names (if local (mapcar #'designator local)
                               (append (mapcar #'car records) (asdf:registered-systems)))))
                (choices text node (if (literal node) names
                                       (loop for n in names collect (concatenate 'string ":" n)))
                         "ASDF dependency" :kind 9)))
             (:definition
              (if local
                  (let ((item (find name local :key #'designator :test #'equal)))
                    (when item (location uri text item)))
                  (or (cdr (assoc name records :test #'equal)) (file-location (registry-file name)))))
             (:hover (hover "ASDF ~A: `~A`" (if local "component" "system") name))))
          ((and (equal (head (parent node)) ":file") (eq operation :definition))
           (file-location (component-path uri (parent node)))))))))

(defmethod diagnostics ((provider systems) uri text)
  (when (search "defsystem" text :test #'char-equal)
    (let ((records (workspace-records provider)) (known (asdf:registered-systems)))
      (loop for form in (nodes text) for system = (and (form-p form) (system-form form))
            when (and system (closed-p form)) append
              (cond
                ((eq form system)
                 (loop for dep in (when (option form ":depends-on")
                                     (children (option form ":depends-on")))
                       for name = (designator dep)
                       when (and name (not (assoc name records :test #'equal))
                                 (not (member name known :test #'equal))
                                 (not (registry-file name)))
                         collect (issue "ASDF" "unknown-system" text dep
                                        "~A not found in open or registered systems." name)))
                ((equal (head form) ":file")
                 (let ((path (component-path uri form)))
                   (when (and path (not (probe-file path)))
                     (list (issue "ASDF" "missing-component" text (argument form 1)
                                  "No component file at ~A." path))))))))))

(register-extension "asdf" 'systems)
