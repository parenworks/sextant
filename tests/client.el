;;; client.el --- Optional headless Dape integration test -*- lexical-binding: t; -*-
(require 'sextant-debug)
(require 'ert)

(defun sextant-test-wait (predicate)
  (let ((end (+ 10 (float-time))))
    (while (and (not (funcall predicate)) (< (float-time) end))
      (accept-process-output nil 0.05))
    (should (funcall predicate))))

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
