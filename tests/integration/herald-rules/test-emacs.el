;;; Integration test for the heralds a server draws: the herald-rules
;;; fetch, which brings the skgrepo labels and the server's 'shared/'
;;; files, and the "render heralds" and "herald schemes" requests,
;;; answered by the herald script the server builds and runs
;;; ('server/herald_schemes.rs').

;; Load the project elisp configuration
(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defun integration-test-herald-rules ()
  "Fetch the labels, then have the server's script draw heralds."
  (message "Starting heralds integration test...")
  (skg-test-use-test-port)
  (skg-request-herald-rules)
  (message "Sent herald rules request...")
  (unless (skg-test-wait-for-response 10)
    (skg-test-fail "no herald rules reply arrived"))
  (unless (equal heralds--skgrepo-labels '(("main" . "m")))
    (skg-test-fail "the label table was not installed: %S" heralds--skgrepo-labels))
  (let ((herald (skg-test-herald-of
                 "(skg node (gnid 1) (skgRepos (nodeRepo main)) writeProtected)"))
        ;; The script labels a boundary by the config's labels.
        (boundary (skg-test-herald-of
                   "(skg node (gnid 1) (skgRepos (nodeRepo main)) (view repoBoundary))")))
    (unless (and herald (string-match-p "☮" herald))
      (skg-test-fail "the script did not draw the writeProtected herald: %S" herald))
    (unless (and boundary (string-match-p "⌂:m" boundary))
      (skg-test-fail "the script did not label the repo boundary: %S" boundary)))
  (let ((names (skg-heralds-scheme-names)))
    (unless (equal (car names) "default")
      (skg-test-fail "the script's first scheme is not \"default\": %S" names)))
  (with-temp-buffer
    (setq-local heralds-scheme "relationships")
    (let ((herald (skg-test-herald-of
                   "(skg node (gnid 1) (editRequest delete) (view (rels (contains (out 3)))))")))
      (unless (equal herald "C3")
        (skg-test-fail "the scheme \"relationships\" drew %S" herald))))
  (message "PASS: Integration test successful!")
  (kill-emacs 0))

;; Set a timeout in case things hang
(skg-test-arm-timeout 60)

;; Run the test
(integration-test-herald-rules)
