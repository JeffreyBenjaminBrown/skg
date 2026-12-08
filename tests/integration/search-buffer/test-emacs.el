;;; Integration test: a search is answered in one message.
;;;
;;; Searches for "bravo" (matches leaf-b). The search buffer, when it
;;; first appears, already shows leaf-b's containers folder, folded,
;;; holding container-a, and leaf-b's node relationship stats.

(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defvar integration-test-phase "starting")

(defun search-root-line (content)
  (let ((text (skg-test-without-viewnode-ids content)))
    (and (string-match "^\\* (skg node (gnid leaf-b) .*$" text)
         (match-string 0 text))))

(defun assert-leaf-b-root-is-content (content)
  (let ((line (search-root-line content)))
    (unless line
      (message "✗ FAIL: leaf-b search root not found")
      (message "Buffer content:\n%s" content)
      (kill-emacs 1))
    (when (string-match-p "noClaim" line)
      (skg-test-fail "leaf-b search root is false: %S" line))
    (when (string-match-p "noClaim writeProtected (view (rels (contains (out 1 (ancestors 1)))) (birth (contains out 1)))" line)
      (skg-test-fail "leaf-b search root is content: %S" line))
    (when (string-match-p "noClaim writeProtected (view (rels (mentions (out (ancestors 1)))) (birth (mentions out 1)))" line)
      (skg-test-fail "leaf-b search root is mentionsParent: %S" line))))

(defun integration-test-search-buffer ()
  (message "=== SKG Search In One Message Integration Test ===")

  (skg-test-use-test-port)

  (message "=== search for 'bravo' ===")
  (skg--request-text-search "bravo" '(nil nil nil))
  (setq integration-test-phase "search-sent")

  (let ((buf (skg-test-wait-for-buffer
              (skg-search-buffer-name "bravo"))))
    (unless buf
      (skg-test-fail "search buffer never created"))
    (setq integration-test-phase "buffer-created")
    (let ((content (with-current-buffer buf
                     (buffer-substring-no-properties
                      (point-min) (point-max)))))
      (assert-leaf-b-root-is-content content)
      (unless (string-match-p "(skgRepos (nodeRepo \"Mr Cheese\"))" content)
        (skg-test-fail "spaced repo name was not quoted"))
      ;; The opened buffer acts on the server's 'folded' atom: the
      ;; folder hides in leaf-b's fold, and the atom is gone.
      (unless (and (string-match-p
                    "^\\* (skg node (gnid leaf-b) .*\n\\*\\* (skg containerFolder.*\n\\*\\*\\* (skg node (gnid container-a) (skgRepos (nodeRepo \"Mr Cheese\")) writeProtected "
                    (skg-test-without-viewnode-ids content))
                   (with-current-buffer buf
                     (goto-char (point-min))
                     (re-search-forward "^\\*\\* (skg (vnid [^)]*) containerFolder")
                     (invisible-p (line-beginning-position))))
        (message "✗ FAIL: the first search buffer lacks leaf-b's folded containers folder holding container-a")
        (message "Buffer content:\n%s" content)
        (kill-emacs 1))
      ;; leaf-b has one container, so its line should include
      ;; (rels (contains (in 1))).
      (if (string-match-p "(rels (contains (in 1)))" content)
          (progn
            (message "✓ PASS: the first search buffer holds what the enrichment draws, with node relationship stats")
            (message "Buffer content:\n%s" content)
            (kill-emacs 0))
        (progn
          (message "✗ FAIL: node relationship stats not found in the search buffer")
          (message "Buffer content:\n%s" content)
          (kill-emacs 1))))))

(progn
  (run-at-time
   45 nil
   (lambda ()
     (message "TIMEOUT: test timed out at phase: %s"
              integration-test-phase)
     (kill-emacs 1)))
  (integration-test-search-buffer))
