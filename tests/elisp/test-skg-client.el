;;; test-skg-client.el --- Tests for SKG client connection behavior.

(defconst test-skg-client--this-dir
  (file-name-directory load-file-name))

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             test-skg-client--this-dir))
(require 'ert)
(load-file (expand-file-name "../../elisp/skg-init.el"
                             test-skg-client--this-dir))

(ert-deftest test-skg-connect-failure-points-to-startup-logs ()
  (let* ((tmp-dir (make-temp-file "skg-client-test" t))
         (config-file (expand-file-name "skgconfig.toml" tmp-dir))
         (skg-config-file-path config-file)
         (skg-port 1731)
         (skg-rust-tcp-proc nil))
    (write-region "port = 1731\n" nil config-file nil 'silent)
    (cl-letf (((symbol-function 'make-network-process)
               (lambda (&rest _args)
                 (error "connection refused"))))
      (let* ((err
              (should-error (skg-tcp-connect-to-rust)
                            :type 'user-error))
             (message (error-message-string err)))
        (should (string-match-p
                 "Could not connect to the SKG server on port 1731"
                 message))
        (should (string-match-p
                 (regexp-quote (concat config-file ".running/"))
                 message))
        (should (string-match-p "server-to-user.log" message))
        (should (string-match-p
                 (regexp-quote "start-servers.*.log") message))
        (should-not (string-match-p "logs/" message))
        (should (string-match-p "connection refused" message))))
    (delete-directory tmp-dir t)))

(ert-deftest test-skg-connect-failure-without-config-names-run-folder-in-words ()
  (let ((skg-config-file-path nil)
        (skg-port 1731))
    (let ((message (skg--server-unavailable-message
                    '(error "connection refused"))))
      (should (string-match-p
               (regexp-quote "CONFIG.running/, beside the config file")
               message))
      (should-not (string-match-p "logs/" message)))))

(ert-deftest test-skg-connect-before-init-says-so ()
  "A request before `skg-client-init' has set the port refuses, saying
how to initialize, and tries no connection."
  (let ((skg-port nil)
        (skg-rust-tcp-proc nil)
        (tried nil))
    (cl-letf (((symbol-function 'make-network-process)
               (lambda (&rest _args) (setq tried t) nil)))
      (should (equal (cadr (should-error (skg-tcp-connect-to-rust)
                                         :type 'user-error))
                     "skg: not initialized; run (skg-client-init \"<skgconfig.toml>\")")))
    (should-not tried)))

(provide 'test-skg-client)

(defmacro test-skg-client--with-live-connection (port-var &rest body)
  "Connect `skg-rust-tcp-proc' to a throwaway local server around BODY,
binding PORT-VAR to that server's port."
  (declare (indent 1))
  `(let* (( server (make-network-process
                    :name "test-skg-server" :server t
                    :host "127.0.0.1" :service t) )
          ( ,port-var (process-contact server :service) )
          ( skg-rust-tcp-proc (make-network-process
                               :name "test-skg-client"
                               :host "127.0.0.1" :service ,port-var) ))
     (unwind-protect (progn ,@body)
       (when (process-live-p skg-rust-tcp-proc)
         (delete-process skg-rust-tcp-proc))
       (delete-process server))))

(ert-deftest test-skg-init-keeps-a-connection-to-the-same-port ()
  (test-skg-client--with-live-connection port
    (skg--end-connection-to-another-port port)
    (should (process-live-p skg-rust-tcp-proc))))

(ert-deftest test-skg-init-ends-a-connection-to-another-port ()
  "With no skg buffers open, switching ports ends the old connection."
  (test-skg-client--with-live-connection port
    (let (( process skg-rust-tcp-proc ))
      (cl-letf (( (symbol-function 'skg-buffer-p) #'ignore ))
        (skg--end-connection-to-another-port (1+ port)))
      (should-not (process-live-p process))
      (should-not skg-rust-tcp-proc))))

(ert-deftest test-skg-init-refuses-another-port-while-skg-buffers-are-open ()
  "Views from the old server must not be saved into the new one."
  (test-skg-client--with-live-connection port
    (let (( view (generate-new-buffer "*test-port-switch*") ))
      (with-current-buffer view (setq skg-view-id "test-view"))
      (unwind-protect
          (progn
            (should-error (skg--end-connection-to-another-port (1+ port))
                          :type 'user-error)
            (should (process-live-p skg-rust-tcp-proc)))
        (kill-buffer view)))))

(ert-deftest test-skg-send-request-line-refuses-an-inner-newline ()
  "A request holding a newline before its end is refused, nothing sent:
the server reads one request per line. One without its final newline
gets one."
  (let ((sent nil))
    (cl-letf (((symbol-function 'process-send-string)
               (lambda (_proc text) (push text sent))))
      (skg-send-request-line 'proc "((request . \"a\"))")
      (skg-send-request-line 'proc "((request . \"b\"))\n")
      (should-error (skg-send-request-line 'proc "((terms . \"x\ny\"))\n")))
    (should (equal (nreverse sent)
                   '("((request . \"a\"))\n" "((request . \"b\"))\n")))))
