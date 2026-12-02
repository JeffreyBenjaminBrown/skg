;;; test-skg-warning-channel.el --- Tests for structured error/warning responses.

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'skg-request-single-root-content-view)
(require 'skg-request-rerender-all-views)

(ert-deftest test-content-view-success-with-warnings-opens-content-and-shows-warning ()
  (let ((opened nil)
        (shown nil))
    (cl-letf (((symbol-function 'skg-open-org-buffer-from-text)
               (lambda (_tcp-proc content buffer-name view-id)
                 (setq opened (list content buffer-name view-id))))
              ((symbol-function 'skg-big-nonfatal-message)
               (lambda (buffer-name message-text content)
                 (setq shown (list buffer-name message-text content)))))
      (skg-handle-content-view-sexp
       nil
       (prin1-to-string
        '((content "* root\n")
          (errors ())
          (warnings ("audit warning"))))
       "view-1")
      (should (equal (car opened) "* root\n"))
      (should (equal (nth 2 opened) "view-1"))
      (should (equal (car shown) "*SKG Content View Messages*"))
      (should (string-match-p "^\\* warnings\n\\*\\* audit warning"
                              (nth 2 shown))))))

(ert-deftest test-content-view-failure-with-errors-shows-error_without_opening ()
  (let ((opened nil)
        (shown nil))
    (cl-letf (((symbol-function 'skg-open-org-buffer-from-text)
               (lambda (&rest _args)
                 (setq opened t)))
              ((symbol-function 'skg-big-nonfatal-message)
               (lambda (buffer-name message-text content)
                 (setq shown (list buffer-name message-text content)))))
      (skg-handle-content-view-sexp
       nil
       (prin1-to-string
        '((content "")
          (errors ("restricted repo"))
          (warnings ())))
       "view-1")
      (should-not opened)
      (should (equal (car shown) "*SKG Content View Messages*"))
      (should (string-match-p "^\\* errors\n\\*\\* restricted repo"
                              (nth 2 shown))))))

(ert-deftest test-switch-to-view-is-displayed-by-deferred-callback ()
  (let ((target (generate-new-buffer " *skg-switch-target*"))
        displayed timer-called)
    (unwind-protect
        (progn
          (with-current-buffer target
            (setq skg-view-id "existing-view-id"))
          (cl-letf (((symbol-function 'run-at-time)
                     (lambda (_secs _repeat function &rest args)
                       (setq timer-called t)
                       (apply function args)))
                    ((symbol-function 'pop-to-buffer)
                     (lambda (buffer &rest _args)
                       (setq displayed buffer))))
            (skg-handle-content-view-sexp
             nil "((switch-to-view existing-view-id))" "unused-view-id" "node-x")
            (should timer-called)
            (should (eq displayed target))))
      (when (buffer-live-p target) (kill-buffer target)))))

(defmacro test-skg--with-switch-target (target said &rest body)
  "Run BODY with TARGET bound to a buffer that holds the view
\"existing-view-id\", three headlines deep, with timers run at once,
`pop-to-buffer' made `set-buffer', and the last message in SAID."
  (declare (indent 2))
  `(let (( ,target (generate-new-buffer " *skg-switch-target*") )
         ( ,said nil ))
     (unwind-protect
         (progn
           (with-current-buffer ,target
             (insert "* (skg (vnid 0a) node (gnid a)) a\n"
                     "** (skg (vnid 0b) node (gnid b)) b\n"
                     "b's body\n"
                     "*** (skg (vnid 0c) node (gnid c)) c\n")
             (setq skg-view-id "existing-view-id")
             (goto-char (point-min)))
           (cl-letf (( (symbol-function 'run-at-time)
                       (lambda (_secs _repeat function &rest args)
                         (apply function args)) )
                     ( (symbol-function 'pop-to-buffer)
                       (lambda (buffer &rest _args) (set-buffer buffer)) )
                     ( (symbol-function 'message)
                       (lambda (format-string &rest args)
                         (setq ,said (apply #'format format-string args))) ))
             ,@body))
       (when (buffer-live-p ,target) (kill-buffer ,target)))))

(ert-deftest test-switch-to-view-lands-on-the-headline-the-server-names ()
  "A switch that names a viewnode ID shows that view with point at the
start of the headline carrying it."
  (test-skg--with-switch-target target said
    (with-temp-buffer
      (skg-handle-content-view-sexp
       nil "((switch-to-view existing-view-id) (viewnode-id 0c))"
       "unused-view-id" "c" nil nil 'most-focused)
      (should (eq (current-buffer) target))
      (should (looking-at-p "\\*\\*\\* (skg (vnid 0c)")))))

(ert-deftest test-switch-to-the-headline-point-is-on-says-so ()
  "When point is already on the headline the server names, or in its
body, nothing moves, and the message says why, for each kind of goto."
  (dolist (case '(( most-focused  . "Already at its most focused open occurrence. C-c g r opens it as a root." )
                  ( least-focused . "Already at its least focused open occurrence." )
                  ( nil           . "Already viewing this node (it is a root of this view)" )))
    (test-skg--with-switch-target target said
      (with-current-buffer target
        (search-forward "b's body")
        (let (( before (point) ))
          (skg-handle-content-view-sexp
           nil "((switch-to-view existing-view-id) (viewnode-id 0b))"
           "unused-view-id" "b" nil nil (car case))
          (should (= (point) before))
          (should (equal said (cdr case))))))))

(ert-deftest test-switch-to-a-headline-that-is-gone-shows-the-view-and-says-so ()
  "When the view no longer has the headline the server names (an
unsaved edit removed it), the view is shown and the message says so."
  (test-skg--with-switch-target target said
    (with-temp-buffer
      (skg-handle-content-view-sexp
       nil "((switch-to-view existing-view-id) (viewnode-id 0z))"
       "unused-view-id" "z" nil nil 'most-focused)
      (should (eq (current-buffer) target))
      (should (string-match-p "a headline that is gone" said)))))

(ert-deftest test-missing-switch-view-id-closes-and-retries-only-once ()
  (let (closed retried visible)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat function &rest args)
                 (apply function args)))
              ((symbol-function 'skg-send-close-view-id)
               (lambda (tcp view-id) (setq closed (list tcp view-id))))
              ((symbol-function 'skg-request-single-root-content-view-from-id)
               (lambda (&rest args) (setq retried args)))
              ((symbol-function 'message)
               (lambda (format-string &rest args)
                 (setq visible (apply #'format format-string args)))))
      (skg-handle-content-view-sexp
       'test-tcp "((switch-to-view stale-view-id))" "unused-view-id"
       "node-x" '("approved-pid") nil)
      (should (equal closed '(test-tcp "stale-view-id")))
      (should (equal retried
                     '("node-x" test-tcp ("approved-pid") nil t nil)))
      (setq closed nil retried nil)
      ;; The retry asks to reuse what the first request did.
      (skg-handle-content-view-sexp
       'test-tcp "((switch-to-view stale-view-id) (viewnode-id 0b))"
       "unused-view-id" "node-x" nil nil 'most-focused)
      (should (equal retried
                     '("node-x" test-tcp nil nil t most-focused)))
      (setq closed nil retried nil)
      (skg-handle-content-view-sexp
       'test-tcp "((switch-to-view still-stale))" "unused-view-id"
       "node-x" nil t)
      (should-not closed)
      (should-not retried)
      (should (string-match-p
               "server twice returned a missing view (still-stale)"
               visible)))))

(ert-deftest test-rerender-done-with-errors-and-warnings-shows-both ()
  (let ((shown nil)
        (ended nil)
        (unlocked nil)
        (skg-response-handler-map '((rerender-view . ignore))))
    (cl-letf (((symbol-function 'skg--end-stream)
               (lambda () (setq ended t)))
              ((symbol-function 'skg--unlock-all-save-locked)
               (lambda () (setq unlocked t)))
              ((symbol-function 'skg-big-nonfatal-message)
               (lambda (buffer-name message-text content)
                 (setq shown (list buffer-name message-text content)))))
      (skg--register-rerender-stream-handlers)
      (let ((handler (cadr (assoc 'rerender-done skg-response-handler-map))))
        (funcall handler
                 nil
                 (prin1-to-string
                  '((errors ("view failed"))
                    (warnings ("audit warning"))))))
      (should ended)
      (should unlocked)
      (should-not (assoc 'rerender-view skg-response-handler-map))
      (should (equal (car shown) "*skg rerender messages*"))
      (should (string-match-p "^\\* errors\n\\*\\* view failed"
                              (nth 2 shown)))
      (should (string-match-p "^\\* warnings\n\\*\\* audit warning"
                              (nth 2 shown))))))

(provide 'test-skg-warning-channel)

(defconst test-skg-message-naming-a-headline-error
  (concat "NOTHING WAS SAVED\n\nValidation errors found in buffer.\n\n"
          "** Error 1\nLocal structure violation:\n- ID: p\n"
          "*** a stray alias\n- viewnode ID: 0f. To find it: C-c g v 0f\n")
  "A save refusal as the server writes it, naming one headline.")

(defconst test-skg-message-naming-a-headline-warning
  (concat "A processed request names no current change; it was dropped.\n"
          "*** b\n- graphnode ID: b\n"
          "- viewnode ID: 0z. To find it: C-c g v 0z\n")
  "A warning as the server writes it, naming one headline.")

(ert-deftest test-messages-nest-the-headlines-they-name ()
  "Each message is a level-2 headline of its section, and a headline
it names is a subheadline of the message, or of its error
\('docs/api-and-formats.org', \"How a message names a headline\")."
  (with-temp-buffer
    (insert (skg-errors-and-warnings-to-org-string
             (list test-skg-message-naming-a-headline-error)
             (list test-skg-message-naming-a-headline-warning)))
    (org-mode)
    (dolist (case '(("*** a stray alias" . "** Error 1")
                    ("*** b" . "** A processed request names no current change")
                    ("** Error 1" . "* errors")
                    ("** NOTHING WAS SAVED" . "* errors")))
      (goto-char (point-min))
      (search-forward (concat "\n" (car case)))
      (should (org-up-heading-safe))
      (should (string-prefix-p (cdr case)
                               (buffer-substring (point)
                                                 (line-end-position)))))))
