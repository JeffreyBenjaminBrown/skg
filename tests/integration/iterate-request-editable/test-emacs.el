;;; Integration test for C-c i c: a command at each child (skg-iterate.el)
;;; See run-test.sh for the fixtures and the steps.

(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defvar integration-test-phase "starting")

(defun skg-iterate-test--lines-matching (regexp)
  "The headline lines of the current buffer that match REGEXP."
  (save-excursion
    (goto-char (point-min))
    (let ((lines nil))
      (while (re-search-forward regexp nil t)
        (push (buffer-substring-no-properties
               (line-beginning-position) (line-end-position))
              lines)
        (forward-line 1))
      (nreverse lines))))

(defun skg-iterate-test--child-line (level title)
  "The headline line of LEVEL stars titled TITLE, or nil."
  (car (skg-iterate-test--lines-matching
        (format "^%s (skg .*) %s$"
                (regexp-quote (make-string level ?*))
                (regexp-quote title)))))

(defun skg-iterate-test--goto-mirror ()
  (goto-char (point-min))
  (unless (re-search-forward "^\\*\\* (skg .*) Mirror$" nil t)
    (skg-test-fail-at integration-test-phase "no Mirror headline in:\n%s"
                      (buffer-string)))
  (beginning-of-line))

(defun skg-iterate-test--wait-for-saves ()
  (unless (skg-test-wait-for
           (lambda () (and (not skg--stream-in-progress)
                           (= 0 skg-lp--pending-count)))
           30)
    (skg-test-fail-at integration-test-phase "the save did not end")))

(defun skg-iterate-test--check-each-child (level pattern present-p what)
  "Check that each of Child a, b and c at LEVEL stars does (PRESENT-P)
or does not match PATTERN, WHAT naming it."
  (dolist (title '("Child a" "Child b" "Child c"))
    (let ((line (skg-iterate-test--child-line level title)))
      (unless line
        (skg-test-fail-at integration-test-phase "no %s at level %d in:\n%s"
                          title level (buffer-string)))
      (unless (eq present-p (and (string-match-p pattern line) t))
        (skg-test-fail-at integration-test-phase "%s %s %s: %s"
                          title (if present-p "lacks" "has") what line)))))

(defun skg-iterate-test--run ()
  (skg-test-use-test-port)
  (setq integration-test-phase "open the view of Top")
  (skg-request-single-root-content-view-from-id "top")
  (let ((view (skg-test-wait-for-buffer "*Top*")))
    (unless view (skg-test-fail-at integration-test-phase "no view of Top"))
    (skg-test-wait-for-response)
    (switch-to-buffer view)
    (message "The view:\n%s" (buffer-string))
    (skg-iterate-test--check-each-child 2 "writeProtected" nil
                                        "writeProtected under Top")
    (skg-iterate-test--check-each-child 3 "writeProtected" t
                                        "writeProtected under Mirror")

    (setq integration-test-phase "C-c i c C-c s e on Mirror")
    (skg-iterate-test--goto-mirror)
    (execute-kbd-macro (kbd "C-c i c C-c s e"))
    (skg-iterate-test--check-each-child 3 "(viewRequests editableView)" t
                                        "an editable-view request")
    (unless (string-match-p "^(skg (vnid [a-z0-9]+) node (gnid mirror)"
                            (substring (skg-get-current-headline-text) 3))
      (skg-test-fail-at integration-test-phase "point left Mirror: %s"
                        (skg-get-current-headline-text)))

    (setq integration-test-phase "save the requests")
    (skg-request-save-buffer)
    (skg-iterate-test--wait-for-saves)
    (message "After the save:\n%s" (buffer-string))
    (skg-iterate-test--check-each-child 3 "writeProtected" nil
                                        "writeProtected under Mirror")
    (skg-iterate-test--check-each-child 2 "writeProtected" t
                                        "writeProtected under Top")

    (setq integration-test-phase "C-c i c C-c l a on Mirror, then one save")
    (skg-iterate-test--goto-mirror)
    (let ((shown nil))
      (cl-letf* ((real-message (symbol-function 'message))
                 ((symbol-function 'message)
                  (lambda (format-string &rest args)
                    (when format-string
                      (setq shown (apply #'format format-string args)))
                    (apply real-message format-string args))))
        (execute-kbd-macro (kbd "C-c i c C-c l a")))
      (unless (buffer-modified-p)
        (skg-test-fail-at integration-test-phase
                          "the folder requests left the view saved"))
      (skg-request-save-buffer)
      (skg-iterate-test--wait-for-saves)
      (message "After the folder requests:\n%s" (buffer-string))
      (when (get-buffer "*SKG Save Warnings*")
        (message "Warnings:\n%s" (with-current-buffer "*SKG Save Warnings*" (buffer-string))))
      (unless (equal shown "Ran skg-show-folderOf-aliases on 3 children")
        (skg-test-fail-at integration-test-phase "it said: %s" shown)))
    (let ((folders (skg-iterate-test--lines-matching
                    "^\\*\\*\\*\\* (skg (vnid [a-z0-9]+) aliasFolder")))
      (unless (= 3 (length folders))
        (skg-test-fail-at integration-test-phase
                          "%d alias folders under Mirror's children, not 3"
                          (length folders))))
    (when (buffer-modified-p)
      (skg-test-fail-at integration-test-phase "the view is not saved"))
    (message "✓ PASS: C-c i c made each child editable, then asked for three folders, which one save drew")
    (kill-emacs 0)))

(progn
  (skg-test-arm-timeout 60 'integration-test-phase)
  (skg-iterate-test--run))
