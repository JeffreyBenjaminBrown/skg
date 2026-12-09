;;; test-skg-search-results.el --- The search buffer, from one message

(require 'ert)
(require 'skg-client)
(require 'skg-request-text-search)
(require 'skg-search-make-link)

(ert-deftest test-skg-local-search-send-failure-unwinds-handlers ()
  (let ((skg-response-handler-map nil)
        (skg-lp--pending-count 0))
    (cl-letf (((symbol-function 'skg-tcp-connect-to-rust)
               (lambda () 'fake-process))
              ((symbol-function 'process-send-string)
               (lambda (&rest _) (error "synthetic send failure"))))
      (should-error
       (skg--request-text-search "fails" '(nil nil nil))
       :type 'error))
    (should (= skg-lp--pending-count 0))
    (dolist (response-type
             '(search-results overPrivateText-telescope-confirmation))
      (should-not (assoc response-type skg-response-handler-map)))))

(ert-deftest test-skg-search-leaves-the-stream-in-progress-guard-alone ()
  "A search neither waits for a streaming request nor blocks one."
  (let ((skg-response-handler-map nil)
        (skg-lp--pending-count 0)
        (sent nil)
        (skg--stream-in-progress "save"))
    (cl-letf (((symbol-function 'skg-tcp-connect-to-rust)
               (lambda () 'fake-process))
              ((symbol-function 'process-send-string)
               (lambda (_process string) (push string sent))))
      (skg--request-text-search "while saving" '(nil nil nil))
      (should sent)
      (should (equal skg--stream-in-progress "save"))
      (setq skg--stream-in-progress nil)
      (skg--request-text-search "then" '(nil nil nil))
      (should-not skg--stream-in-progress))))

(ert-deftest test-skg-search-results-establish-a-clean-baseline ()
  "The one message makes the search buffer, clean, with its baseline."
  (let ((buffer-name (skg-search-buffer-name "clean-test")))
    (unwind-protect
        (progn
          (skg--display-search-results
           "((response-type search-results) (content \"* (skg node (gnid a)) a hit\") (warnings ()))"
           "clean-test")
          (with-current-buffer buffer-name
            (should (equal "search:clean-test" skg-view-id))
            (should-not (buffer-modified-p))
            (should (equal "* (skg node (gnid a)) a hit\n" skg-clean-baseline))))
      (when (get-buffer buffer-name)
        (with-current-buffer buffer-name
          (remove-hook 'kill-buffer-hook #'skg-send-close-view t)
          (set-buffer-modified-p nil))
        (kill-buffer buffer-name)))))

(ert-deftest test-skg-search-run-again-shows-its-root-homes ()
  "A search run again redraws its buffer as a fresh view, which is drawn
from its root homes, so a perspective chosen in that buffer before does
not survive into it, in the mode line or in saves."
  (let ((buffer-name (skg-search-buffer-name "again-test"))
        (payload "((response-type search-results) (content \"* (skg node (gnid a)) a hit\") (warnings ()))"))
    (unwind-protect
        (progn
          (skg--display-search-results payload "again-test")
          (with-current-buffer buffer-name
            (skg--set-perspective "skgrepo main" "the perspective of main"))
          (skg--display-search-results payload "again-test")
          (with-current-buffer buffer-name
            (should-not skg-perspective)
            (should-not skg-perspective-name)))
      (when (get-buffer buffer-name)
        (with-current-buffer buffer-name
          (remove-hook 'kill-buffer-hook #'skg-send-close-view t)
          (set-buffer-modified-p nil))
        (kill-buffer buffer-name)))))

(defun test-skg-search--sent-by (search answers)
  "The request line the function SEARCH sends when called with no
arguments, its prompts answered in order by ANSWERS."
  (let ((skg-response-handler-map nil)
        (skg-lp--pending-count 0)
        (sent nil))
    (cl-letf (((symbol-function 'skg-tcp-connect-to-rust)
               (lambda () 'fake-process))
              ((symbol-function 'process-send-string)
               (lambda (_process string) (push string sent)))
              ((symbol-function 'read-string)
               (lambda (&rest _) (pop answers)))
              ((symbol-function 'read-from-minibuffer)
               (lambda (&rest _) (pop answers))))
      (funcall search))
    (should (= 1 (length sent)))
    (car sent)))

(ert-deftest test-skg-search-sends-the-default-options ()
  "The default search asks for the server's default search, naming no
axis, and no threshold, so the server's default one. So does the
search that makes a link."
  (let ((default (concat "((request . \"text search\") (terms . \"dog\")"
                         " (default . \"true\"))\n")))
    (should (equal default
                   (test-skg-search--sent-by
                    (lambda () (skg-find-menu "dog")) '())))
    (should (equal default
                   (test-skg-search--sent-by
                    (lambda () (skg-mention-menu "dog")) '())))
    (setq skg--link-from-search-pending nil)))

(ert-deftest test-skg-find-menu-asks-for-the-options ()
  "C-c f m asks for the options after the terms: with some, it sends
those axes; with none, the server's default search."
  (should (equal
           (concat "((request . \"text search\") (terms . \"dog\")"
                   " (regex . \"true\") (body . \"true\")"
                   " (operators . \"true\"))\n")
           (test-skg-search--sent-by
            (lambda () (call-interactively 'skg-find-menu))
            '("dog" "tbr"))))
  (should (equal
           (concat "((request . \"text search\") (terms . \"dog\")"
                   " (default . \"true\"))\n")
           (test-skg-search--sent-by
            (lambda () (call-interactively 'skg-find-menu))
            '("dog" "")))))

(ert-deftest test-skg-find-advanced-option-n-asks-for-the-threshold ()
  "Option n asks for the threshold until the answer is a whole number,
0 or more, and sends its digits; without n no threshold is sent."
  (should (equal
           (concat "((request . \"text search\") (terms . \"dog\")"
                   " (regex . \"true\") (body . \"false\")"
                   " (operators . \"true\")"
                   " (title-length-threshold . \"12\"))\n")
           (test-skg-search--sent-by
            (lambda () (call-interactively 'skg-find-advanced))
            '("dog" "rtn" "twelve" "-1" "2.5" "" " 12 "))))
  (should (equal
           (concat "((request . \"text search\") (terms . \"dog\")"
                   " (regex . \"false\") (body . \"true\")"
                   " (operators . \"false\"))\n")
           (test-skg-search--sent-by
            (lambda () (call-interactively 'skg-find-advanced))
            '("dog" "b")))))

(ert-deftest test-skg-search-asked-about-overPrivateText-keeps-its-threshold ()
  "Answering the server's overPrivateText question sends the search
again with the axes and threshold it was first sent with, and the
answer."
  (let ((skg-response-handler-map nil)
        (skg-lp--pending-count 0)
        (sent nil))
    (cl-letf (((symbol-function 'skg-tcp-connect-to-rust)
               (lambda () 'fake-process))
              ((symbol-function 'process-send-string)
               (lambda (_process string) (push string sent)))
              ((symbol-function 'y-or-n-p)
               (lambda (&rest _) nil)))
      (skg--request-text-search "dog" '(t nil t) "12")
      (funcall (cadr (assoc 'overPrivateText-telescope-confirmation
                            skg-response-handler-map))
               'fake-process
               "((response-type overPrivateText-telescope-confirmation) (prompt \"Include it?\"))"))
    (should (equal (concat "((request . \"text search\") (terms . \"dog\")"
                           " (regex . \"true\") (body . \"false\")"
                           " (operators . \"true\")"
                           " (title-length-threshold . \"12\")"
                           " (overPrivateText-telescopes . \"exclude\"))\n")
                   (car sent)))
    (should (= 2 (length sent)))))

(ert-deftest test-skg-search-results-show-their-notices ()
  "The notices of how the search went are shown in the echo area, after
what the setup hook says (the link search's instruction), so neither
hides the other."
  (let ((buffer-name (skg-search-buffer-name "notice-test"))
        (shown nil))
    (unwind-protect
        (cl-letf (((symbol-function 'message)
                   (lambda (format-string &rest arguments)
                     (setq shown (apply #'format format-string arguments)))))
          (skg--display-search-results
           (concat "((response-type search-results)"
                   " (content \"* (skg node (gnid a)) a hit\")"
                   " (warnings ()) (notices (\"Left out 2 hits.\")))")
           "notice-test")
          (should (equal "Left out 2 hits." shown))
          (let ((skg--search-buffer-setup-hook
                 (list (lambda () "Pick a result.") (lambda () nil))))
            (skg--display-search-results
             (concat "((response-type search-results)"
                     " (content \"* (skg node (gnid a)) a hit\")"
                     " (warnings ()) (notices (\"Left out 2 hits.\")))")
             "notice-test"))
          (should (equal "Pick a result.\nLeft out 2 hits." shown)))
      (when (get-buffer buffer-name)
        (with-current-buffer buffer-name
          (remove-hook 'kill-buffer-hook #'skg-send-close-view t)
          (set-buffer-modified-p nil))
        (kill-buffer buffer-name)))))

(ert-deftest test-skg-search-results-act-on-their-fold-atoms ()
  "The search buffer opens as a view does: what the server folds under
a hit is folded, and the buffer and its baseline hold no fold atom."
  (let ((buffer-name (skg-search-buffer-name "fold-test"))
        (org-startup-folded nil))
    (unwind-protect
        (progn
          (skg--display-search-results
           (concat "((response-type search-results) (content \""
                   "* (skg (vnid 0a) node (gnid a)) a hit\n"
                   "** (skg (vnid 0b) folded containerFolder)\n"
                   "*** (skg (vnid 0c) node (gnid b)) its container\")"
                   " (warnings ()))")
           "fold-test")
          (with-current-buffer buffer-name
            (let ((stripped
                   (concat "* (skg (vnid 0a) node (gnid a)) a hit\n"
                           "** (skg (vnid 0b) containerFolder)\n"
                           "*** (skg (vnid 0c) node (gnid b)) its container\n")))
              (should (equal stripped (buffer-substring-no-properties
                                       (point-min) (point-max))))
              (should (equal stripped skg-clean-baseline)))
            (should-not (buffer-modified-p))
            (goto-char (point-min))
            (should-not (invisible-p (point)))
            (forward-line 1)
            (should (invisible-p (point)))))
      (when (get-buffer buffer-name)
        (with-current-buffer buffer-name
          (remove-hook 'kill-buffer-hook #'skg-send-close-view t)
          (set-buffer-modified-p nil))
        (kill-buffer buffer-name)))))

(ert-deftest test-skg-search-results-mark-broken-links ()
  "The search buffer marks broken links, as every view does: its link
annotations are on."
  (let ((buffer-name (skg-search-buffer-name "link-test")))
    (unwind-protect
        (progn
          (skg--display-search-results
           "((response-type search-results) (content \"* (skg node (gnid a)) a hit\") (warnings ()))"
           "link-test")
          (with-current-buffer buffer-name
            (should skg-link-annotations-mode)))
      (when (get-buffer buffer-name)
        (with-current-buffer buffer-name
          (remove-hook 'kill-buffer-hook #'skg-send-close-view t)
          (set-buffer-modified-p nil))
        (kill-buffer buffer-name)))))

(provide 'test-skg-search-results)
