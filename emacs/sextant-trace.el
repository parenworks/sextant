;;; sextant-trace.el --- Inspect a live Lisp stack in Dape -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: MIT

;;; Code:
(require 'button)
(require 'dape)
(require 'sextant)

(defcustom sextant-trace-auto-show t
  "Display the live trace when Dape visits a Sextant exception."
  :type 'boolean :group 'sextant)

(defconst sextant-trace--buffer "*Sextant Trace*")
(defvar sextant-trace--generation 0)
(defvar-local sextant-trace--connection nil)
(defvar-local sextant-trace--body nil)
(defvar-local sextant-trace--condition nil)

(define-derived-mode sextant-trace-mode special-mode "Live Trace"
  "RET selects a frame or toggles a value.  TAB visits the next button."
  (setq-local truncate-lines t)
  (buffer-disable-undo))

(define-key sextant-trace-mode-map (kbd "g") #'sextant-debug-trace)
(define-key sextant-trace-mode-map (kbd "TAB") #'forward-button)
(define-key sextant-trace-mode-map (kbd "<backtab>") #'backward-button)

(defun sextant-trace--clear ()
  (cl-incf sextant-trace--generation)
  (when-let* ((buffer (get-buffer sextant-trace--buffer))
              ((with-current-buffer buffer (derived-mode-p 'sextant-trace-mode))))
    (kill-buffer buffer)))

(defun sextant-trace--toggle (item)
  (if (plist-get item :children)
      (progn (plist-put item :children nil) (sextant-trace--render))
    (let ((buffer (current-buffer))
          (generation sextant-trace--generation))
      (dape-request
       sextant-trace--connection :variables
       (list :variablesReference (plist-get item :variablesReference) :count 33)
       (lambda (body err)
         (when (and (buffer-live-p buffer) (= generation sextant-trace--generation))
           (if err (message "Sextant: %s" err)
             (with-current-buffer buffer
               (plist-put item :children (plist-get body :variables))
               (sextant-trace--render)))))))))

(defun sextant-trace--value (item indent)
  (let* ((children (plist-get item :children))
         (expand (> (plist-get item :variablesReference) 0))
         (match (eq t (plist-get item :matchesDatum)))
         (label (format "%s%s%s = %s%s" (make-string indent ?\s)
                        (cond (children "[-] ") (expand "[+] ") (t "    "))
                        (plist-get item :name) (plist-get item :value)
                        (if match " (matches error datum)" ""))))
    (if expand
        (insert-text-button label 'follow-link t
                            'face (if (or match (eq item sextant-trace--condition)) 'error 'link)
                            'action (lambda (_) (sextant-trace--toggle item)))
      (insert (propertize label 'face (if match 'error 'default))))
    (insert "\n")
    (when children
      (seq-doseq (child (seq-take children 32))
        (sextant-trace--value child (+ indent 4)))
      (when (> (length children) 32)
        (insert "      More children in Dape's variable view\n")))))

(defun sextant-trace--frame (frame)
  (let ((id (plist-get frame :id))
        (source (plist-get frame :source)))
    (insert "\n")
    (insert-text-button
     (format "%s  %s" (plist-get frame :name)
             (if source (format "%s:%s" (plist-get source :name) (plist-get frame :line))
               "[no source]"))
     'face 'font-lock-function-name-face 'follow-link t
     'action (lambda (_) (dape-select-stack sextant-trace--connection id)))
    (insert "\n")
    (when-let* ((expr (plist-get frame :expression)))
      (insert "  " (propertize (replace-regexp-in-string "[\n\r\t ]+" " " expr)
                               'face 'font-lock-comment-face) "\n"))
    (seq-doseq (item (plist-get frame :bindings)) (sextant-trace--value item 2))
    (when (plist-get frame :moreBindings) (insert "  More locals in Dape\n"))))

(defun sextant-trace--render ()
  (let* ((inhibit-read-only t)
         (row (line-number-at-pos))
         (body sextant-trace--body)
         (events (plist-get body :events))
         (restarts (plist-get body :restarts)))
    (erase-buffer)
    (insert (propertize (format "LIVE  Thread %d" (plist-get body :threadId)) 'face 'bold)
            "    RET inspect   g refresh   q close\n")
    (when sextant-trace--condition (sextant-trace--value sextant-trace--condition 0))
    (seq-doseq (frame (plist-get body :frames)) (sextant-trace--frame frame))
    (when (> (plist-get body :hiddenFrames) 0)
      (insert (format "\n%d other frames in Dape\n" (plist-get body :hiddenFrames))))
    (when (seq-some #'identity events)
      (insert "\n" (propertize "Recorded calls (snapshots)" 'face 'bold) "\n")
      (seq-doseq (event events)
        (insert (format "  #%s %s %s  %s\n" (plist-get event :callId) (plist-get event :kind)
                        (plist-get event :function) (string-join (plist-get event :values) ", ")))))
    (when (seq-some #'identity restarts)
      (insert "\nRestarts  "
              (mapconcat (lambda (r) (format "[%d] %s" (plist-get r :index) (plist-get r :name)))
                         restarts "  ") "\n"))
    (goto-char (point-min))
    (forward-line (1- row))))

(defun sextant-trace--request (conn frame auto)
  (let ((generation (cl-incf sextant-trace--generation)))
    (dape-request
     conn :sextant/inspectionTrace (list :frameId (plist-get frame :id))
     (lambda (body err)
       (when (= generation sextant-trace--generation)
         (cond (err (unless auto (message "Sextant: %s" err)))
               ((or (not auto) (plist-get body :condition))
                (let ((buffer (get-buffer-create sextant-trace--buffer)))
                  (with-current-buffer buffer
                    (sextant-trace-mode)
                    (setq sextant-trace--connection conn sextant-trace--body body)
                    (when-let* ((summary (plist-get body :condition)))
                      (setq sextant-trace--condition
                            (list :name "Condition" :value summary
                                  :variablesReference (plist-get body :conditionReference))))
                    (goto-char (point-min))
                    (sextant-trace--render))
                  (let ((window (display-buffer-in-side-window
                                 buffer '((side . bottom) (slot . 1) (window-height . 0.36)))))
                    (when (and window (not auto)) (select-window window)))))))))))

;;;###autoload
(defun sextant-debug-trace ()
  "Inspect the current stopped Sextant thread without evaluating forms."
  (interactive)
  (let ((conn (dape--live-connection 'stopped)))
    (unless (equal "sextant" (plist-get (dape--config conn) :type))
      (user-error "Select a Sextant session"))
    (sextant-trace--request conn (dape--current-stack-frame conn) nil)))

(provide 'sextant-trace)
;;; sextant-trace.el ends here
