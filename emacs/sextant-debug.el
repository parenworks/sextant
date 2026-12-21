;;; sextant-debug.el --- Sextant source values with Dape -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: MIT
;; Package-Requires: ((emacs "29.1") (dape "0.28.0"))

;;; Commentary:
;; Optional DAP client.  No SLY or Eglot connection is needed.

;;; Code:
(require 'dape)
(require 'sextant)
(require 'sextant-trace)

(defvar sextant-debug--overlays nil)
(defvar sextant-debug--generation 0)

(defun sextant-debug--clear (&rest _)
  (cl-incf sextant-debug--generation)
  (mapc #'delete-overlay sextant-debug--overlays)
  (setq sextant-debug--overlays nil)
  (sextant-trace--clear))

(defun sextant-debug--show (values)
  (save-excursion
    (seq-doseq (item values)
      (goto-char (point-min))
      (forward-line (plist-get (plist-get (plist-get item :range) :start) :line))
      (let* ((pos (line-end-position))
             (ov (make-overlay pos pos))
             (text (plist-get item :text)))
        (overlay-put ov 'after-string
                     (propertize (concat "  " text) 'face
                                 (if (string-match-p "matches error datum" text)
                                     'error 'font-lock-comment-face)))
        (push ov sextant-debug--overlays)))))

(defun sextant-debug--refresh ()
  (sextant-debug--clear)
  (when-let* ((file buffer-file-name)
              (conn (dape--live-connection 'stopped t))
              ((equal "sextant" (plist-get (dape--config conn) :type)))
             (frame (dape--current-stack-frame conn))
              (path (plist-get (plist-get frame :source) :path))
              ((file-equal-p file path)))
    (when sextant-trace-auto-show
      (sextant-trace--request conn frame t))
    (let ((buffer (current-buffer))
          (generation sextant-debug--generation)
          (tick (buffer-chars-modified-tick)))
      (save-restriction
        (widen)
        (dape-request
         conn :sextant/inlineValues
         (list :frameId (plist-get frame :id) :path path
               :text (buffer-substring-no-properties (point-min) (point-max)))
         (lambda (body err)
           (when (and (not err) (= generation sextant-debug--generation)
                      (buffer-live-p buffer))
             (with-current-buffer buffer
               (when (= tick (buffer-chars-modified-tick))
                 (save-restriction
                   (widen)
                   (add-hook 'after-change-functions #'sextant-debug--clear nil t)
                   (sextant-debug--show (plist-get body :values))))))))))))

(add-hook 'dape-display-source-hook #'sextant-debug--refresh)
(advice-add 'dape--stack-frame-cleanup :after #'sextant-debug--clear)

;;;###autoload
(defun sextant-debug-launch (file)
  "Load trusted Lisp FILE in a new Sextant debugger."
  (interactive (list (or buffer-file-name (read-file-name "Program: "))))
  (when (or (not (file-readable-p file))
            (and buffer-file-name (file-equal-p file buffer-file-name) (buffer-modified-p)))
    (user-error "Save the Lisp file before debugging"))
  (unless (executable-find sextant-program)
    (user-error "Cannot run %s. Build Sextant and set sextant-program to its absolute path" sextant-program))
  (dape `(command ,sextant-program command-args ("--dap")
          :type "sextant" :request "launch" :program ,(expand-file-name file))))

;;;###autoload
(defun sextant-debug-attach (socket)
  "Attach to a trusted Sextant runtime SOCKET."
  (interactive "fSextant runtime socket: ")
  (dape `(command ,sextant-program command-args ("--connect-runtime" ,(expand-file-name socket))
          :type "sextant" :request "attach")))

(provide 'sextant-debug)
;;; sextant-debug.el ends here
