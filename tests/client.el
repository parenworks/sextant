;;; client.el --- Optional headless Dape integration test -*- lexical-binding: t; -*-
(require 'sextant-debug)
(require 'ert)

(defun sextant-test-wait (predicate)
  (let ((end (+ 10 (float-time))))
    (while (and (not (funcall predicate)) (< (float-time) end))
      (accept-process-output nil 0.05))
    (should (funcall predicate))))

(ert-deftest sextant-inspection-links ()
  (with-temp-buffer
    (sextant-trace-mode)
    (setq sextant-trace--body
          (copy-tree
           '(:threadId 2 :hiddenFrames 0
             :frames ((:id 4 :name "CONSUME"
                       :bindings ((:name "DATA" :value "NIL" :variablesReference 0
                                   :matches ((:evidence "possible" :callId 4 :role "return" :index 2)
                                             (:evidence "sameObject" :frameId 7 :name "QUEUE")))))
                      (:id 7 :name "WORKER"
                       :bindings ((:name "QUEUE" :value "#<QUEUE>" :variablesReference 0))))
             :calls ((:callId 4 :depth 0 :function "FIND" :status "return" :startUs 3
                      :arguments ((:index 2 :value "NIL"))
                      :returns ((:index 2 :value "NIL")))))))
    (sextant-trace--render)
    (search-forward "[possible:")
    (push-button)
    (should (looking-at-p " +return\\[2\\] = NIL"))
    (goto-char (point-min))
    (search-forward "[same object:")
    (push-button)
    (should (looking-at-p " +QUEUE ="))
    ;; A refreshed inspection cannot use the previous buffer's row positions.
    (plist-put sextant-trace--body :calls nil)
    (sextant-trace--render)
    (goto-char (point-min))
    (search-forward "[possible:")
    (should-error (push-button) :type 'user-error)))

(ert-deftest sextant-dape-live-frame ()
  (let ((sextant-program (getenv "SEXTANT"))
        (dape-stopped-hook nil)
        (dape-start-hook nil)
        (dape-update-ui-hook nil))
    (find-file "tests/debug-fixture.lisp")
    (sextant-debug-launch buffer-file-name)
    (sextant-test-wait (lambda () sextant-debug--overlays))
    (let* ((conn (dape--live-connection 'stopped))
           (frame (dape--current-stack-frame conn))
           (result nil))
      (should (equal "FIXTURE-FAILURE" (plist-get frame :name)))
      (should (seq-some (lambda (ov)
                          (string-match-p "WEIGHT = NIL (matches error datum)"
                                          (overlay-get ov 'after-string)))
                        sextant-debug--overlays))
      (dape-request conn :evaluate
                    (list :frameId (plist-get frame :id) :context "repl"
                          :expression "(+ issues 7)")
                    (lambda (body err) (setq result (or err (plist-get body :result)))))
      (sextant-test-wait (lambda () result))
      (should (equal result "19"))
      (sextant-test-wait (lambda () (get-buffer sextant-trace--buffer)))
      (with-current-buffer sextant-trace--buffer
        (should (string-match-p "FIXTURE-RUN" (buffer-string)))
        (should (string-match-p "USE-WEIGHT" (buffer-string)))
        (goto-char (point-min))
        (search-forward "PROJECT =")
        (push-button))
      (sextant-test-wait (lambda ()
                           (with-current-buffer sextant-trace--buffer
                             (string-match-p "NAME = \"Project\"" (buffer-string)))))
      (with-current-buffer sextant-trace--buffer
        (goto-char (point-min))
        (search-forward "FIXTURE-SCORE")
        (push-button))
      (sextant-test-wait (lambda ()
                           (string-match-p "FIXTURE-SCORE"
                                           (plist-get (dape--current-stack-frame conn) :name))))
      (dape-continue conn)
      (sextant-test-wait (lambda () (and (not sextant-debug--overlays)
                                        (not (get-buffer sextant-trace--buffer))))))))
