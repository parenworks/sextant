;;; sextant.el --- Manage Sextant workspace extensions -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: MIT
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:
;; Use `sextant-contact' as the Eglot contact for `lisp-mode'.  Only the
;; trusted modules named in the user's configuration are loaded.  Profiles
;; select providers, not files, and are stored outside the project.

;;; Code:
(require 'cl-lib)
(require 'eglot)
(require 'json)
(require 'project)
(require 'tabulated-list)

(defgroup sextant nil "Sextant language intelligence." :group 'eglot)

(defcustom sextant-program "sextant"
  "Sextant executable to run for Common Lisp."
  :type 'string)

(defcustom sextant-arguments nil
  "Additional server arguments, such as --no-dap."
  :type '(repeat string))

(defcustom sextant-module-directory
  (expand-file-name "~/.local/share/sextant/modules/")
  "Trusted installation root containing NAME/sextant-NAME.asd."
  :type 'directory)

(defcustom sextant-modules
  '("kairos" "fluxion" "spinneret" "parenscript" "asdf" "postgresql" "lattice")
  "Ordered names of trusted installed modules to register."
  :type '(repeat string))

(defcustom sextant-profile-file
  (locate-user-emacs-file "sextant-profiles.json")
  "Local JSON map of project roots to ordered lists of active extensions."
  :type 'file)

(defvar-local sextant--origin nil)

(defun sextant--qualified-completion ()
  "Let Eglot filter a qualified name on its symbol part only."
  (when-let* ((bounds (bounds-of-thing-at-point 'symbol))
              ((save-excursion (search-backward ":" (car bounds) t))))
    ;; Eglot captures the symbol bounds for both filtering and insertion.
    ;; Sextant's text edit starts after the package separator.
    (with-syntax-table (copy-syntax-table (syntax-table))
      (modify-syntax-entry ?: ".")
      (eglot-completion-at-point))))

(defun sextant--setup-completion ()
  (if (and (derived-mode-p 'lisp-mode) (eglot-managed-p)
           (plist-get (plist-get (eglot--capabilities (eglot-current-server)) :experimental)
                      :sextant))
      (add-hook 'completion-at-point-functions #'sextant--qualified-completion -10 t)
    (remove-hook 'completion-at-point-functions #'sextant--qualified-completion t)))

(add-hook 'eglot-managed-mode-hook #'sextant--setup-completion)

(defun sextant--root (server)
  (file-truename (file-name-as-directory (project-root (eglot--project server)))))

(defun sextant--profiles ()
  (if (file-exists-p sextant-profile-file)
      (with-temp-buffer
        (insert-file-contents sextant-profile-file)
        (goto-char (point-min))
        (let ((profiles (json-parse-buffer)))
          (unless (hash-table-p profiles) (user-error "Invalid Sextant profile file"))
          profiles))
    (make-hash-table :test #'equal)))

(defun sextant--options (server)
  (let ((names (gethash (sextant--root server) (sextant--profiles))))
    (if names
        (progn
          (unless (and (vectorp names) (seq-every-p #'stringp names))
            (user-error "Invalid Sextant extension list"))
          (list :sextantExtensions names))
      (make-hash-table :test #'equal))))

;;;###autoload
(defun sextant-contact (&optional _interactive _project)
  "Return an Eglot contact using only the configured, trusted modules."
  (cons sextant-program
        (append sextant-arguments
                (cl-loop for name in sextant-modules
                         unless (string-match-p "\\`[a-z][a-z0-9-]*\\'" name)
                         do (user-error "Invalid module name: %s" name)
                         append (list "--module"
                                      (expand-file-name
                                       (format "%s/sextant-%s.asd" name name)
                                       sextant-module-directory)))
                (list :initializationOptions #'sextant--options))))

(defun sextant--server ()
  (or (if (derived-mode-p 'sextant-extensions-mode)
          (and (buffer-live-p sextant--origin)
               (with-current-buffer sextant--origin (eglot-current-server)))
        (eglot-current-server))
      (user-error "Open an Eglot-managed Common Lisp buffer first")))

(defun sextant--status ()
  (jsonrpc-request (sextant--server) :sextant/extensions nil))

(defun sextant--describe (name)
  (jsonrpc-request (sextant--server) :sextant/describeExtension (list :name name)))

(defun sextant--apply (names)
  (let* ((server (sextant--server))
         (root (sextant--root server))
         (profiles (sextant--profiles))
         (file (expand-file-name sextant-profile-file)))
    (if (eq names :default) (remhash root profiles)
      (puthash root (vconcat names) profiles))
    (make-directory (file-name-directory file) t)
    (let ((temp (make-nearby-temp-file file)))
      (unwind-protect
          (progn
            (with-temp-file temp (insert (json-serialize profiles) "\n"))
            (rename-file temp file t))
        (when (file-exists-p temp) (delete-file temp))))
    ;; Eglot re-evaluates the initialization function on reconnect.
    (let ((eglot-sync-connect 10)) (eglot-reconnect server))
    (when (derived-mode-p 'sextant-extensions-mode) (sextant-list-extensions))
    (message "Updated Sextant profile for %s" root)))

(defun sextant--pick (prompt active)
  (let* ((status (sextant--status))
         (enabled (append (plist-get status :active) nil))
         (names (if active enabled
                  (seq-difference (plist-get status :available) enabled #'equal)))
         (current (and (derived-mode-p 'sextant-extensions-mode) (tabulated-list-get-id))))
    (unless names (user-error "No matching extensions"))
    (if (member current names) current (completing-read prompt names nil t))))

;;;###autoload
(defun sextant-enable-extension (name)
  "Enable registered extension NAME in this project and reconnect."
  (interactive (list (sextant--pick "Enable extension: " nil)))
  (let* ((status (sextant--status)) (names (append (plist-get status :active) nil)))
    (unless (seq-contains-p (plist-get status :available) name #'equal)
      (user-error "Extension not registered: %s" name))
    (unless (member name names) (sextant--apply (append names (list name))))))

;;;###autoload
(defun sextant-disable-extension (name)
  "Disable NAME in this project and reconnect."
  (interactive (list (sextant--pick "Disable extension: " t)))
  (let ((names (append (plist-get (sextant--status) :active) nil)))
    (when (member name names) (sextant--apply (delete name names)))))

;;;###autoload
(defun sextant-describe-extension (name)
  "Describe registered extension NAME."
  (interactive
   (list (or (and (derived-mode-p 'sextant-extensions-mode) (tabulated-list-get-id))
             (completing-read "Describe extension: "
                              (append (plist-get (sextant--status) :available) nil) nil t))))
  (let ((details (sextant--describe name)))
    (unless details (user-error "No extension named %s" name))
    (with-help-window "*Sextant Help*"
      (princ (format "%s (%s)\n\n%s\n" name
                     (if (eq (plist-get details :active) t) "active" "inactive")
                     (plist-get details :description))))))

;;;###autoload
(defun sextant-project-profile (names)
  "Select ordered extension NAMES for this workspace.
An empty selection means Common Lisp only.  With a prefix argument,
restore the launcher default for this project."
  (interactive
   (list (if current-prefix-arg :default
           (let ((status (sextant--status)))
             (completing-read-multiple
              "Extensions (comma-separated; empty for core): "
              (append (plist-get status :available) nil) nil t
              (mapconcat #'identity (plist-get status :active) ","))))))
  (unless (eq names :default)
    (let ((available (plist-get (sextant--status) :available)))
      (dolist (name names)
        (unless (seq-contains-p available name #'equal)
          (user-error "Extension not registered: %s" name)))))
  (sextant--apply (if (eq names :default) names (delete-dups (copy-sequence names)))))

(defvar-keymap sextant-extensions-mode-map
  :parent tabulated-list-mode-map
  "e" #'sextant-enable-extension
  "d" #'sextant-disable-extension
  "RET" #'sextant-describe-extension
  "p" #'sextant-project-profile
  "g" #'sextant-list-extensions)

(define-derived-mode sextant-extensions-mode tabulated-list-mode "Sextant"
  "View Sextant extensions.
Use e/d to enable/disable, RET for help, p for profiles."
  (setq tabulated-list-format [("Extension" 18 t) ("State" 12 t) ("Description" 0 nil)])
  (tabulated-list-init-header))

;;;###autoload
(defun sextant-list-extensions ()
  "List the current project's registered and active extensions."
  (interactive)
  (let* ((origin (or sextant--origin (current-buffer)))
         (root (sextant--root (sextant--server)))
         (status (sextant--status))
         (entries
          (cl-loop for name across (plist-get status :available)
                   collect (list name
                                 (vector name
                                         (if (seq-contains-p (plist-get status :active) name #'equal)
                                             "active" "inactive")
                                         (plist-get (sextant--describe name) :description))))))
    (with-current-buffer (get-buffer-create "*Sextant Extensions*")
      (unless (derived-mode-p 'sextant-extensions-mode) (sextant-extensions-mode))
      (setq sextant--origin origin
            tabulated-list-entries entries
            mode-line-process (list " " root))
      (tabulated-list-print t)
      (pop-to-buffer (current-buffer)))))

(provide 'sextant)
;;; sextant.el ends here
