;;; Integration test for the follow-confirmation buffer's editable clone
;;; skgrepo. Open owned P (whose content is foreign N); make N editable
;;; and edit its title; save -> a follow-confirmation buffer. The clone's
;;; skgrepo is inferred as "owned"; rotate it to "owned2" in the
;;; confirmation buffer, then approve. The clone must land in "owned2"
;;; (the rotated skgrepo), not in "owned".

(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defun follow-repo-test--buffer-showing (gnid)
  "Return a live skg view buffer whose text mentions (gnid ID)."
  (seq-find
   (lambda (b)
     (and (buffer-live-p b)
          (with-current-buffer b
            (and (boundp 'skg-view-id) skg-view-id
                 (string-match-p (regexp-quote (format "(gnid %s)" gnid))
                                 (buffer-substring-no-properties
                                  (point-min) (point-max)))))))
   (buffer-list)))

(defun follow-repo-test--skg-files (dir)
  "Names of .skg files in DIR (relative to the test working directory)."
  (and (file-directory-p dir)
       (directory-files dir nil "\\.skg\\'")))

(defun integration-test-follow-repo ()
  "Drive edit -> confirm -> rotate clone repo -> approve, then assert
the clone landed in the rotated repo."
  (message "Starting follow repo-rotation integration test...")
  (skg-test-use-test-port)

  ;; 1. Open owned P; its content is the foreign node N.
  (skg-request-single-root-content-view-from-id "P")
  (let ((p-buf (skg-test-wait-for
                (lambda () (follow-repo-test--buffer-showing "P")) 10)))
    (unless p-buf (skg-test-fail "P's view never appeared"))
    (with-current-buffer p-buf
      ;; 2. Edit the title of N, which P's view draws editable -- the
      ;; follow gesture.
      (goto-char (point-min))
      (unless (re-search-forward "^.*(gnid N) (skgRepos (nodeRepo foreign)).*$" nil t)
        (skg-test-fail "could not find N's headline:\n%s" (buffer-string)))
      (let* ((line (match-string 0))
             (edited (replace-regexp-in-string "N-original" "N-edited" line)))
        (when (string-match-p "writeProtected" line)
          (skg-test-fail "N, P's content, should be drawn editable: %s" line))
        (replace-match edited t t))
      ;; 3. Save -> follow-confirmation (nothing committed).
      (skg-request-save-buffer)))

  ;; 4. The confirmation buffer appears. Rotate the clone-to-be's skgrepo
  ;;    from the inferred "owned" to "owned2", then approve.
  (let ((confirm-buf (skg-test-wait-for
                      (lambda () (get-buffer "*SKG Follow Confirmation*")) 10)))
    (unless confirm-buf (skg-test-fail "no follow-confirmation buffer appeared"))
    (with-current-buffer confirm-buf
      ;; The server pre-fills the PICK-A-REPO placeholder and only
      ;; suggests the inferred skgrepo in a comment line (follow.rs;
      ;; documented in docs/COMMANDS.org and glossary.org).
      (unless (string-match-p "(skgRepos (nodeRepo PICK-A-REPO))" (buffer-string))
        (skg-test-fail "clone-to-be should carry the PICK-A-REPO placeholder:\n%s"
                       (buffer-string)))
      (unless (string-match-p "Suggested repo for the clone below: owned"
                              (buffer-string))
        (skg-test-fail "the inferred repo 'owned' should be suggested:\n%s"
                       (buffer-string)))
      ;; Move to the clone-to-be parent (the first, level-1 headline) and
      ;; rotate its skgrepo -- what C-c s s does interactively.
      (goto-char (point-min))
      (unless (re-search-forward "^\\* (skg" nil t)
        (skg-test-fail "could not find the clone-to-be headline:\n%s"
                       (buffer-string)))
      (beginning-of-line)
      (skg--change-repo-at-point "owned2")
      (unless (string-match-p "(skgRepos (nodeRepo owned2))" (buffer-string))
        (skg-test-fail "rotation did not set repo owned2:\n%s" (buffer-string)))
      (message "✓ rotated the clone's repo to owned2")
      ;; 5. Approve: re-save the source buffer with the chosen skgrepo.
      (skg-approve-follow)))

  ;; 6. The clone must land in owned2 (rotated), not owned (inferred).
  (let ((committed (skg-test-wait-for
                    (lambda ()
                      (let ((clones (follow-repo-test--skg-files "data/owned/owned2")))
                        (and clones (= (length clones) 1))))
                    10)))
    (unless committed
      (skg-test-fail "no clone appeared in owned2; owned2=%S owned=%S"
                     (follow-repo-test--skg-files "data/owned/owned2")
                     (follow-repo-test--skg-files "data/owned/owned")))
    (let ((owned-files (follow-repo-test--skg-files "data/owned/owned")))
      (unless (equal owned-files '("P.skg"))
        (skg-test-fail "owned should still hold only P.skg (the clone went to owned2), got %S"
                       owned-files)))
    (let* ((clone-file (car (directory-files "data/owned/owned2" t "\\.skg\\'")))
           (content (with-temp-buffer
                      (insert-file-contents clone-file)
                      (buffer-string))))
      (unless (string-match-p "^follows:" content)
        (skg-test-fail "the clone in owned2 should follow N:\n%s" content))
      (unless (and (string-match-p "^- N1$" content)
                   (string-match-p "^- N2$" content))
        (skg-test-fail "the clone should keep N's content N1 and N2:\n%s" content)))
    (message "✓ the clone landed in the rotated repo owned2 and follows N"))

  (message "PASS: Follow repo-rotation integration test successful!")
  (kill-emacs 0))

(run-at-time 40 nil (lambda ()
                      (message "TIMEOUT: follow repo-rotation test timed out!")
                      (kill-emacs 1)))

(integration-test-follow-repo)
