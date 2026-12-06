;;; Regression test: an ordinary visit to followed Z opens Z raw.
;;; It must not inject Z's follower R as an independent sibling. Z and R
;;; deliberately share the title "cooking", come from different
;;; skgrepos, and R follows Z.

;; Load the project elisp configuration
(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defun integration-test-followed-direct-visit ()
  "Keep same-title raw views distinct, then revisit Z."
  (message "Starting followed direct-visit integration test...")
  (skg-test-use-test-port)
  (let (public-buf cheese-buf reopened-public)
    (skg-request-single-root-content-view-from-id "Z")
    (setq public-buf
          (skg-test-wait-for
           (lambda ()
             (seq-find
              (lambda (buf)
                (with-current-buffer buf
                  (and (boundp 'skg-view-id) skg-view-id
                       (equal skg-contentView-initialRoot-repo
                              "public"))))
              (buffer-list)))
           10))
    (unless public-buf
      (skg-test-fail "raw public view of Z did not open"))
    (with-current-buffer public-buf
      (let ((content (buffer-substring-no-properties
                      (point-min) (point-max))))
        (unless (string-match-p (regexp-quote "(gnid Z)") content)
          (skg-test-fail "raw view lacks requested root Z:\n%s" content))
        (when (string-match-p
               "^\\*\\* (skg node (gnid R) .*noClaim"
               content)
          (skg-test-fail
           "ordinary visit injected the follower R as an independent sibling:\n%s"
           content))))
    ;; Opening same-titled R must not overwrite Z's raw view.
    (skg-request-single-root-content-view-from-id "R")
    (setq cheese-buf
          (skg-test-wait-for
           (lambda ()
             (seq-find
              (lambda (buf)
                (with-current-buffer buf
                  (and (boundp 'skg-view-id) skg-view-id
                       (equal skg-contentView-initialRoot-repo
                              "Cheese"))))
              (buffer-list)))
           10))
    (unless cheese-buf
      (skg-test-fail "same-titled Cheese view did not open"))
    (unless (equal (buffer-name public-buf) "*[public] cooking*")
      (skg-test-fail "unexpected public buffer name: %s" (buffer-name public-buf)))
    (unless (equal (buffer-name cheese-buf) "*[Cheese] cooking*")
      (skg-test-fail "unexpected Cheese buffer name: %s" (buffer-name cheese-buf)))
    ;; A repeat visit receives switch-to-view and displays the old raw view.
    (skg-request-single-root-content-view-from-id "Z")
    (unless (skg-test-wait-for
             (lambda ()
               (eq (window-buffer (selected-window)) public-buf))
             10)
      (skg-test-fail "revisiting Z did not display its existing raw buffer"))
    (message "✓ same-title views remained distinct and Z was revisited")

    ;; Killing both views must close both server registrations.
    (kill-buffer public-buf)
    (kill-buffer cheese-buf)
    (skg-request-single-root-content-view-from-id "Z")
    (setq reopened-public
          (skg-test-wait-for
           (lambda ()
             (seq-find
              (lambda (buf)
                (with-current-buffer buf
                  (and (boundp 'skg-view-id) skg-view-id
                       (equal skg-contentView-initialRoot-repo
                              "public"))))
              (buffer-list)))
           10))
    (unless (and reopened-public (not (eq reopened-public public-buf)))
      (skg-test-fail "Z's raw view did not reopen after both views were closed"))
    (kill-buffer reopened-public)
    (message "✓ close-view lifecycle allowed the raw view to reopen"))
  (message "PASS: Integration test successful!")
  (kill-emacs 0))

;; Set a timeout in case things hang
(skg-test-arm-timeout 30)

;; Run the test
(integration-test-followed-direct-visit)
