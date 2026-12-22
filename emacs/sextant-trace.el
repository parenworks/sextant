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
(defvar-local sextant-trace--locations nil)

(define-derived-mode sextant-trace-mode special-mode "Live Trace"
  "RET selects a frame or toggles a value.  TAB visits the next button."
  (setq-local truncate-lines t)
  (buffer-disable-undo))

(define-key sextant-trace-mode-map (kbd "g") #'sextant-debug-trace)
(define-key sextant-trace-mode-map (kbd "TAB") #'forward-button)
(define-key sextant-trace-mode-map (kbd "<backtab>") #'backward-button)
(define-key sextant-trace-mode-map (kbd "o") #'sextant-trace-definition)
(define-key sextant-trace-mode-map (kbd "^") #'sextant-trace-parent)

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

(defun sextant-trace--follow (target)
  "Find TARGET in this inspection only, without selecting another DAP frame."
  (when-let* ((id (and (not (eq (car target) 'binding)) (car target)))
              (call (seq-find (lambda (row) (equal (plist-get row :callId) id))
                              (plist-get sextant-trace--body :calls)))
              ((not (plist-get call :open))))
    (plist-put call :open t)
    (sextant-trace--render))
  (let ((pos (gethash target sextant-trace--locations)))
    (unless pos (user-error "Matched value is outside this inspection"))
    (goto-char pos)))

(defun sextant-trace--insert-matches (item)
  (seq-doseq (match (plist-get item :matches))
    (let* ((frame (plist-get match :frameId))
           (name (plist-get match :name))
           (id (plist-get match :callId))
           (role (plist-get match :role))
           (index (plist-get match :index))
           (target (if frame (list 'binding frame name) (list id role index))))
      (insert "  ")
      (insert-text-button
       (format "[%s: %s]"
               (if (equal (plist-get match :evidence) "sameObject") "same object" "possible")
               (if frame (format "%s in frame %d" name frame)
                 (format "#%d %s[%d]" id role index)))
       'follow-link t 'help-echo "Go to this observation in the trace"
       'action (lambda (_) (sextant-trace--follow target))))))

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
    (sextant-trace--insert-matches item)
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
     (format "Frame %d  %s  %s" id (plist-get frame :name)
             (if source (format "%s:%s" (plist-get source :name) (plist-get frame :line))
               "[no source]"))
     'face 'font-lock-function-name-face 'follow-link t
     'action (lambda (_) (dape-select-stack sextant-trace--connection id)))
    (insert "\n")
    (when-let* ((expr (plist-get frame :expression)))
      (insert "  " (propertize (replace-regexp-in-string "[\n\r\t ]+" " " expr)
                               'face 'font-lock-comment-face) "\n"))
    (seq-doseq (item (plist-get frame :bindings))
      (puthash (list 'binding id (plist-get item :name)) (point) sextant-trace--locations)
      (sextant-trace--value item 2))
    (when (plist-get frame :moreBindings) (insert "  More locals in Dape\n"))))

(defun sextant-trace--call-at-point ()
  (or (get-text-property (line-beginning-position) 'sextant-call)
      (user-error "Select a recorded call")))

(defun sextant-trace-definition ()
  "Visit the definition recorded when tracing started, without changing frames."
  (interactive)
  (let* ((site (plist-get (sextant-trace--call-at-point) :definition))
         (path (and site (dape--file-name-local sextant-trace--connection (plist-get site :path)))))
    (unless (and path (file-readable-p path)) (user-error "No recorded definition available"))
    (pop-to-buffer (find-file-noselect path) '(display-buffer-reuse-window display-buffer-pop-up-window))
    (goto-char (point-min))
    (forward-line (1- (plist-get site :line)))
    (move-to-column (1- (plist-get site :column)))))

(defun sextant-trace-parent ()
  "Move to the recorded parent of this call."
  (interactive)
  (let* ((item (sextant-trace--call-at-point))
         (parent (plist-get item :parentId))
         (pos (when parent (text-property-any (point-min) (point-max) 'sextant-call-id parent))))
    (unless pos (user-error "No parent in this window of history"))
    (goto-char pos)))

(defun sextant-trace--call (call)
  (let* ((start (point))
         (indent (make-string (* 2 (plist-get call :depth)) ?\s))
         (open (plist-get call :open))
         (duration (plist-get call :durationUs))
         (site (plist-get call :definition))
         (id (plist-get call :callId)))
    (insert-text-button
     (format "%s%s #%d %s  %s%s%s%s%s%s"
             indent (if open "[-]" "[+]") id (plist-get call :function)
             (plist-get call :status)
             (mapconcat (lambda (item) (concat " " (plist-get item :value))) (plist-get call :returns) "")
             (if duration (format "  %d us" duration) "")
             (if (plist-get call :requestId)
                 (format "  [%s%sthread %d%s]"
                         (if-let* ((name (plist-get call :boundary))) (concat name " ") "")
                         (if (plist-get call :handoff) "handoff to " "")
                         (plist-get call :threadId)
                         (if-let* ((delay (plist-get call :handoffDelayUs)))
                             (format ", delay %d us" delay) "")) "")
             (if (plist-get call :entryMissing) "  [entry expired]" "")
             (if (plist-get call :parentMissing) "  [parent outside view]" ""))
     'face 'font-lock-function-name-face 'follow-link t
     'action (lambda (_) (plist-put call :open (not open)) (sextant-trace--render)))
    (insert "\n")
    (when open
      (insert (format "%s    +%d us  %s\n" indent (plist-get call :startUs)
                      (if site (format "%s:%d" (plist-get site :path) (plist-get site :line))
                        "No definition available")))
      (dolist (group '((:arguments . "argument") (:returns . "return")))
        (seq-doseq (item (plist-get call (car group)))
          (puthash (list id (cdr group) (plist-get item :index)) (point) sextant-trace--locations)
          (insert (format "%s    %s[%d] = %s" indent (cdr group) (plist-get item :index)
                          (plist-get item :value)))
          (sextant-trace--insert-matches item)
          (insert "\n"))))
    (add-text-properties start (point) (list 'sextant-call call 'sextant-call-id id))))

(defun sextant-trace--render ()
  (let* ((inhibit-read-only t)
         (row (line-number-at-pos))
         (body sextant-trace--body)
         (calls (plist-get body :calls))
         (restarts (plist-get body :restarts)))
    (erase-buffer)
    (setq sextant-trace--locations (make-hash-table :test #'equal))
    (insert (propertize (format "LIVE  Thread %d" (plist-get body :threadId)) 'face 'bold)
            (if (plist-get body :requestId) (format "  Request %d" (plist-get body :requestId)) "")
            "    RET inspect   g refresh   q close\n")
    (when sextant-trace--condition (sextant-trace--value sextant-trace--condition 0))
    (seq-doseq (frame (plist-get body :frames)) (sextant-trace--frame frame))
    (when (> (plist-get body :hiddenFrames) 0)
      (insert (format "\n%d other frames in Dape\n" (plist-get body :hiddenFrames))))
    (when (seq-some #'identity calls)
      (insert "\n" (propertize "Recorded calls" 'face 'bold)
              "    RET snapshots   o definition   ^ parent\n")
      (seq-doseq (call calls) (sextant-trace--call call)))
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
