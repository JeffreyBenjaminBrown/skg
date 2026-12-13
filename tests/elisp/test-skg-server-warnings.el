;;; test-skg-server-warnings.el --- The server's startup warnings, client side -*- lexical-binding: t; -*-

(defconst test-skg-server-warnings--this-dir
  (file-name-directory load-file-name))

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             test-skg-server-warnings--this-dir))
(require 'cl-lib)
(require 'ert)
(load-file (expand-file-name "../../elisp/skg-init.el"
                             test-skg-server-warnings--this-dir))

(defun test-skg-server-warnings--kill-buffer ()
  (when (get-buffer skg-report-buffer-name)
    (kill-buffer skg-report-buffer-name)))

(ert-deftest test-skg-a-new-connection-asks-for-the-server-warnings ()
  "The request goes out once, when the connection is made, and the
herald rule table's after it, and then the request for the views'
heralds."
  (let* ((server (make-network-process
                  :name "test-skg-warnings-server" :server t
                  :host "127.0.0.1" :service t))
         (skg-port (process-contact server :service))
         (skg-rust-tcp-proc nil)
         (skg-response-handler-map nil)
         (skg-lp--pending-count 0)
         (sent nil))
    (unwind-protect
        (cl-letf (((symbol-function 'process-send-string)
                   (lambda (_proc text) (push text sent))))
          (skg-tcp-connect-to-rust)
          (skg-tcp-connect-to-rust) ; already connected: sends nothing
          (should (equal (reverse sent)
                         '("((request . \"server warnings\"))\n"
                           "((request . \"herald rules\"))\n"
                           "((request . \"heralds on\") (on . \"true\"))\n")))
          (should (assoc 'server-warnings skg-response-handler-map))
          (should (assoc 'herald-rules skg-response-handler-map)))
      (when (process-live-p skg-rust-tcp-proc)
        (delete-process skg-rust-tcp-proc))
      (delete-process server))))

(ert-deftest test-skg-nonempty-server-warnings-go-to-the-report-buffer ()
  (test-skg-server-warnings--kill-buffer)
  (unwind-protect
      (progn
        (skg--server-warnings-handler
         nil
         (prin1-to-string
          '((response-type server-warnings)
            (warnings ("skgconfig.toml sets 'max_role_tree_depth', a key skg does not know, so it has no effect. Its current spelling is 'max_roleTree_depth'.")))))
        (with-current-buffer skg-report-buffer-name
          (should (derived-mode-p 'org-mode))
          (should (string-match-p
                   "\\`\\* Warnings\n\\*\\* Startup: skgconfig.toml sets 'max_role_tree_depth'"
                   (buffer-string)))
          (should (string-match-p "max_roleTree_depth" (buffer-string)))))
    (test-skg-server-warnings--kill-buffer)))

(ert-deftest test-skg-startup-warnings-go-above-what-the-buffer-held ()
  "Startup warnings that a reconnect brings go first under the
warnings headline: the earlier connection's stay, below them."
  (test-skg-server-warnings--kill-buffer)
  (unwind-protect
      (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) nil)))
        (skg-report "Startup" :warnings '("an earlier warning"))
        (skg--server-warnings-handler
         nil
         (prin1-to-string
          '((response-type server-warnings)
            (warnings ("first warning" "second warning")))))
        (with-current-buffer skg-report-buffer-name
          (should
           (equal (buffer-string)
                  (concat "* Warnings\n"
                          "** Startup: first warning\n"
                          "** Startup: second warning\n"
                          "** Startup: an earlier warning\n")))
          (should (looking-at-p "\\*\\* Startup: first warning"))))
    (test-skg-server-warnings--kill-buffer)))

(ert-deftest test-skg-empty-server-warnings-open-nothing ()
  (test-skg-server-warnings--kill-buffer)
  (skg--server-warnings-handler
   nil "((response-type server-warnings) (warnings ()))")
  (should-not (get-buffer skg-report-buffer-name)))

(provide 'test-skg-server-warnings)
