;;; Integration test: literal search of titles with Tantivy operator
;;; chars, and the default search (C-c f RET) of punctuated text, which
;;; finds the literal hit first.

(load-file "../../../elisp/skg-init.el")
(load-file "../../../elisp/skg-test-utils.el")
(load-file "../test-wait.el")

(defvar integration-test-phase "starting")

(defun test-one-escape-query (query expected-gnid)
  "Run QUERY and verify the search buffer contains (gnid EXPECTED-ID)."
  (message "=== Searching literal: %s ===" query)
  (setq integration-test-phase (format "searching %s" query))
  (skg--request-text-search query '(nil nil nil))
  (skg-test-wait-for-buffer (skg-search-buffer-name query))
  ;; The next query must not replace the snapshot being drawn.
  (skg-test-wait-for-response)
  (let ((search-buffer (get-buffer (skg-search-buffer-name query))))
    (if search-buffer
        (with-current-buffer search-buffer
          (let* ((content (buffer-substring-no-properties
                           (point-min) (point-max)))
                 (needle (format "(gnid %s)" expected-gnid)))
            (if (string-match-p (regexp-quote needle) content)
                (message "✓ PASS: found %s for query %S" needle query)
              (progn
                (message "✗ FAIL: expected %s not found for query %S"
                         needle query)
                (message "Content: %s" content)
                (kill-emacs 1)))))
      (progn
        (skg-test-fail "no search buffer for query %S" query)))))

(defun test-one-default-query (query expected-gnid)
  "Run the default search of QUERY and verify the first hit of its
search buffer is (gnid EXPECTED-GNID)."
  (message "=== Searching by default: %s ===" query)
  (setq integration-test-phase (format "searching %s by default" query))
  (skg-search query)
  (skg-test-wait-for-buffer (skg-search-buffer-name query))
  (skg-test-wait-for-response)
  (let ((search-buffer (get-buffer (skg-search-buffer-name query))))
    (unless search-buffer
      (skg-test-fail "no search buffer for the default search of %S" query))
    (with-current-buffer search-buffer
      (let ((content (buffer-substring-no-properties (point-min) (point-max))))
        (if (string-match-p
             (concat "\\`\\* .*" (regexp-quote (format "(gnid %s)" expected-gnid)))
             content)
            (message "✓ PASS: %s first for the default search of %S"
                     expected-gnid query)
          (message "✗ FAIL: %s not first for the default search of %S"
                   expected-gnid query)
          (message "Content: %s" content)
          (kill-emacs 1))))))

(defun integration-test-escape-chars ()
  "Run each of the three escape-character literal searches."
  (message "=== SKG Search Escape-Chars Integration Test ===")
  (skg-test-use-test-port)
  (test-one-escape-query "C++ tips"     "c_plus")
  (test-one-escape-query "[draft] plan" "brackets")
  (test-one-escape-query "cat:dog"      "colons")
  (test-one-default-query "C++"         "c_plus")
  (test-one-default-query "[draft]"     "brackets")
  (test-one-default-query "cat:"        "colons")
  (message "✓ PASS: all escape-char searches succeeded")
  (kill-emacs 0))

(progn
  (run-at-time
   20 nil
   (lambda ()
     (message "TIMEOUT: integration test timed out at phase: %s"
              integration-test-phase)
     (kill-emacs 1)))
  (integration-test-escape-chars))
