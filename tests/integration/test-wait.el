;;; Shared polling utilities for integration tests.
;;; Load with (load-file "../test-wait.el") from any test directory.
;;;
;;; These replace fixed (sleep-for N) calls with adaptive polling,
;;; so tests don't flake under heavy parallel server load.

(defun skg-test-fontify-before-save (&rest _ignored)
  "Materialize the same Org text properties interactive buffers carry.
Batch Emacs does not fontify undisplayed buffers on its own.  Without this,
save integrations exercise only unpropertized strings and miss wire-format
bugs caused by normal interactive fontification."
  (when (derived-mode-p 'org-mode)
    (font-lock-ensure (point-min) (point-max))))

;; Every Emacs integration runs in its own process, but guard this so the
;; shared helper also remains safe to reload while debugging a test.
(unless (advice-member-p #'skg-test-fontify-before-save
                         'skg-request-save-buffer)
  (advice-add 'skg-request-save-buffer
              :before #'skg-test-fontify-before-save))

(defun skg-test-use-test-port ()
  "Point the client at the test server: when $SKG_TEST_PORT is set,
make it 'skg-port' and say so. The analog of what
'test-nvim-lib.lua' does on load."
  (let ((test-port (getenv "SKG_TEST_PORT")))
    (when test-port
      (setq skg-port (string-to-number test-port))
      (message "Using test port: %d" skg-port))))

(defun skg-test-arm-timeout (timeout-secs &optional phase-variable)
  "Fail the test after TIMEOUT-SECS if it has not ended: say
\"TIMEOUT: Integration test timed out!\", then, when PHASE-VARIABLE
(a symbol, usually 'integration-test-phase') is given, its value as
the last phase, and exit 1. Returns the timer. The analog of
'arm_timeout' in 'test-nvim-lib.lua'."
  (run-at-time timeout-secs nil
               #'skg-test--time-out phase-variable))

(defun skg-test--time-out (phase-variable)
  "The end of a test that 'skg-test-arm-timeout' armed."
  (message "TIMEOUT: Integration test timed out!")
  (when phase-variable
    (message "Last phase: %s" (symbol-value phase-variable)))
  (kill-emacs 1))

(defun skg-test-fail (format-string &rest args)
  "Fail the test: say \"✗ FAIL: \" and FORMAT-STRING formatted with
ARGS, then exit 1. The analog of 'fail' in 'test-nvim-lib.lua'.
FORMAT-STRING is formatted as 'message' formats its own (by
'format-message', which may print a quote as a curved one), so a
'(message \"✗ FAIL: ...\")' becomes a call without changing what it
prints."
  (message "✗ FAIL: %s" (apply #'format-message format-string args))
  (kill-emacs 1))

(defun skg-test-fail-at (where format-string &rest args)
  "Fail the test at WHERE (a phase, \"phase 2\", or a section of the
spec, \"§20.2a\"): say \"✗ FAIL [WHERE]: \" and FORMAT-STRING
formatted with ARGS as 'skg-test-fail' formats it, then exit 1."
  (message "✗ FAIL [%s]: %s"
           where (apply #'format-message format-string args))
  (kill-emacs 1))

(defun skg-test-without-viewnode-ids (text)
  "TEXT without its viewnode IDs: every '(vnid X)' atom, and the space
before it. A literal of expected buffer text does not spell them."
  (replace-regexp-in-string " ?(vnid [a-z0-9]+)" "" text t t))

(defun skg-test-wait-for (predicate &optional timeout-secs)
  "Poll PREDICATE every 0.1s, processing network I/O between polls.
Returns the first non-nil value from PREDICATE, or nil after
TIMEOUT-SECS (default 15) seconds."
  (let ((deadline (+ (float-time) (or timeout-secs 15)))
        result)
    (while (and (not (setq result (funcall predicate)))
                (< (float-time) deadline))
      (accept-process-output nil 0.1))
    result))

(defun skg-test-herald-of (metadata &optional timeout-secs)
  "The herald the server's herald script draws for METADATA, a
headline's metadata, by the current buffer's scheme, with no context:
a display string, or nil for none. Waits for it, up to TIMEOUT-SECS
\(default 30) seconds, the server building the script first."
  (heralds-from-metadata metadata)
  (skg-test-wait-for
   (lambda () (not (eq (gethash (list heralds-scheme metadata nil)
                                heralds--rendered 'absent)
                       'absent)))
   (or timeout-secs 30))
  (heralds-from-metadata metadata))

(defun skg-test-wait-for-heralds (&optional timeout-secs)
  "Wait until no herald of the current buffer is pending: the server's
herald script has answered for every headline drawn
\(`heralds-apply-to-line'). Returns non-nil, or nil after TIMEOUT-SECS
\(default 30) seconds."
  (let ((buffer (current-buffer)))
    (skg-test-wait-for
     (lambda ()
       (with-current-buffer buffer
         (not (seq-some (lambda (ov) (overlay-get ov 'heralds-pending))
                        (overlays-in (point-min) (point-max))))))
     (or timeout-secs 30))))

(defun skg-test-wait-for-buffer (buffer-name &optional timeout-secs)
  "Wait for a buffer named BUFFER-NAME to exist.
Returns the buffer, or nil on timeout."
  (skg-test-wait-for
   (lambda () (get-buffer buffer-name))
   timeout-secs))

(defun skg-test-wait-for-response (&optional timeout-secs)
  "Wait for the current request's response to be fully processed.
Polls until no one-shot handlers are pending and the LP machine
is idle. Returns t on success, nil on timeout."
  (skg-test-wait-for
   (lambda () (and (= 0 skg-lp--pending-count)
                   (null skg-lp--bytes-left)
                   (= 0 (length skg-lp--buf))))
   timeout-secs))

;; `skg-diffView-open' asks for its four buffers one after another,
;; each from a timer the answer to the one before sets. A test that
;; sends a request before the last is answered loses that answer:
;; its one-shot handler then stays, `skg-lp--pending-count' stays 1,
;; and every later `skg-test-wait-for-response' runs out its time.
(defun skg-test-wait-for-diffView-opened (&optional timeout-secs)
  "Wait until the sequence `skg-diffView-open' began has ended: no
answer to a request for one of its buffers is awaited, and no timer
is about to request the next. Returns t on success, nil on timeout."
  (skg-test-wait-for
   (lambda ()
     (and (not (assq 'diff-view skg-response-handler-map))
          (not (cl-some (lambda (timer)
                          (eq (timer--function timer)
                              #'skg--request-diffView-buffers))
                        timer-list))))
   timeout-secs))

(provide 'test-wait)
