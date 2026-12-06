;;; Integration test for a structural follow gesture in Emacs.
;;; Open foreign F as the view root; insert a new content node N and
;;; move F's existing content O beneath N.  Approve the follower and verify
;;; the resulting F/K/N/O graph, that the same buffer immediately has K
;;; as its root, and the absence of an Emacs-visible save failure.

(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defun follow-test--buffer-showing (gnid)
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

(defun follow-test--root-buffer (gnid)
  "Return a live skg view buffer whose first headline is ID."
  (seq-find
   (lambda (b)
     (and (buffer-live-p b)
          (with-current-buffer b
            (and (boundp 'skg-view-id) skg-view-id
                 (save-excursion
                   (goto-char (point-min))
                   (let ((line (buffer-substring-no-properties
                                (line-beginning-position)
                                (line-end-position))))
                     (string-match-p
                      (regexp-quote (format "(gnid %s)" gnid)) line)))))))
   (buffer-list)))

(defun follow-test--line-containing (needle)
  "Return the current buffer's whole line containing NEEDLE, or nil."
  (save-excursion
    (goto-char (point-min))
    (when (search-forward needle nil t)
      (buffer-substring-no-properties
       (line-beginning-position) (line-end-position)))))

(defun integration-test-follow ()
  "Drive the structural edit -> confirm -> approve -> follow flow."
  (message "Starting structural follow integration test...")
  (let ((test-port (getenv "SKG_TEST_PORT"))
        (k-gnid nil)
        (n-gnid nil)
        (follow-buffer nil))
    (when test-port (setq skg-port (string-to-number test-port)))

    ;; 1. Open foreign F itself, with its existing child O visible.
    (skg-request-single-root-content-view-from-id "F")
    (setq follow-buffer
           (skg-test-wait-for
            (lambda () (follow-test--root-buffer "F")) 10))
    (unless follow-buffer (skg-test-fail "F's root view never appeared"))
    (with-current-buffer follow-buffer
      (unless (string-match-p "(gnid O)" (buffer-string))
        (skg-test-fail "F's view does not expose its existing child O:\n%s"
                       (buffer-string))))

    ;; 2. Insert bare N under F, and move the existing O headline from
    ;; F to N.  The bare node must inherit the eventual clone skgrepo.
    (with-current-buffer follow-buffer
      (goto-char (point-min))
      (unless (re-search-forward "^\\*\\* .*?(gnid O).*$" nil t)
        (skg-test-fail "could not find O directly under F:\n%s"
                       (buffer-string)))
      (let ((o-line (buffer-substring-no-properties
                     (line-beginning-position) (line-end-position))))
        (delete-region (line-beginning-position)
                       (min (point-max) (1+ (line-end-position))))
        (goto-char (point-min))
        (forward-line 1)
        (insert "** N-new\n"
                "*** "
                (replace-regexp-in-string "^\\*+ " "" o-line)
                "\n"))
      (goto-char (point-min))
      (skg-request-save-buffer))

    ;; 3. The confirmation names F; choose the owned skgrepo and approve.
    (let ((confirm-buf
           (skg-test-wait-for
            (lambda () (get-buffer "*SKG Follow Confirmation*")) 10)))
      (unless confirm-buf (skg-test-fail "no follow-confirmation buffer appeared"))
      (with-current-buffer confirm-buf
        (unless (string-match-p "(gnid F)" (buffer-string))
          (skg-test-fail "confirmation buffer does not list F:\n%s"
                         (buffer-string)))
        (goto-char (point-min))
        (unless (re-search-forward "^\\* (skg node (skgRepos (nodeRepo " nil t)
          (skg-test-fail "could not find clone-to-be repo headline:\n%s"
                         (buffer-string)))
        (beginning-of-line)
        (skg--change-repo-at-point "owned")
        (skg-approve-follow)))

    ;; 4. Approval must finish cleanly.  In particular, the checked
    ;; telescope writer must not reject N with a home/first-section mismatch.
    ;; Success is reported in the echo area; no buffer is opened for it.
    (unless (skg-test-wait-for
             (lambda ()
               (with-current-buffer follow-buffer
                 (null skg--pending-follow-result)))
             10)
      (skg-test-fail "follow approval produced no terminal result"))
    (when (get-buffer "*SKG Follow Result*")
      (skg-test-fail "Emacs opened a follow-result buffer"))
    (when (get-buffer "*SKG Follow Confirmation*")
      (skg-test-fail "the follow-confirmation buffer survived approval"))
    (let ((error-buf
           (get-buffer "*SKG Save Errors - Inconsistencies Found*")))
      (when error-buf
        (skg-test-fail "Emacs displayed a save-error buffer:\n%s"
                       (with-current-buffer error-buf (buffer-string)))))

    ;; 5. The exact buffer used for the gesture is immediately re-rooted at
    ;; K, which stands for nothing (no inPlaceOf).  K contains N, and N
    ;; contains O.
    (unless
        (skg-test-wait-for
         (lambda ()
           (and (buffer-live-p follow-buffer)
                (with-current-buffer follow-buffer
                  (save-excursion
                    (goto-char (point-min))
                    (let ((root-line (buffer-substring-no-properties
                                      (line-beginning-position)
                                      (line-end-position))))
                      (and (not (string-match-p "(gnid F)" root-line))
                           (string-match-p "(follows (out 1))" root-line)
                           (string-match-p "N-new" (buffer-string))))))))
         10)
      (skg-test-fail "F's original buffer did not replace root F with K:\n%s"
                     (if (buffer-live-p follow-buffer)
                         (with-current-buffer follow-buffer (buffer-string))
                       "<buffer was killed>")))
    (with-current-buffer follow-buffer
      (goto-char (point-min))
      (let ((k-line (buffer-substring-no-properties
                     (line-beginning-position) (line-end-position))))
          (unless (and k-line
                       (string-match "(gnid \\([^ )]+\\))" k-line)
                       (not (string-match-p "inPlaceOf" k-line))
                       (string-match-p "(follows (out 1))" k-line))
            (skg-test-fail "K lacks its expected F relationships:\n%s"
                           (buffer-string)))
        (setq k-gnid (match-string 1 k-line)))
      (unless (re-search-forward
               "^\\*\\* .*?(gnid \\([^ )]+\\)).* N-new$" nil t)
        (skg-test-fail "K does not contain the new N:\n%s" (buffer-string)))
      (setq n-gnid (match-string 1))
      (unless (re-search-forward "^\\*\\*\\* .*?(gnid O).* O-original$"
                                 nil t)
        (skg-test-fail "N does not contain O:\n%s" (buffer-string)))
      (goto-char (point-min))
      (when (re-search-forward "^\\*\\* .*?(gnid O).* O-original$" nil t)
        (skg-test-fail "K still contains O directly:\n%s" (buffer-string))))

    ;; 6. Fresh graph-derived views verify all three nodes independently:
    ;; F still contains O and now has one incoming follower;
    ;; K follows F and contains N; N contains O.
    (skg-request-single-root-content-view-from-id "F")
    (let ((f-buf
           (skg-test-wait-for (lambda () (follow-test--root-buffer "F")) 10)))
      (unless f-buf (skg-test-fail "fresh F view never appeared"))
      (with-current-buffer f-buf
        (let ((f-line (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))))
          (unless (and (string-match-p "(follows (in 1))" f-line)
                       (string-match-p "(contains (out 1))" f-line))
            (skg-test-fail "F's post-follow graph relationships are wrong:\n%s"
                           (buffer-string))))))

    ;; The original buffer is now K's registered root view; reuse it rather
    ;; than issuing a request which would merely switch back to the same view.
    (let ((k-buf follow-buffer))
      (unless (and (buffer-live-p k-buf)
                   (eq k-buf (follow-test--root-buffer k-gnid)))
        (skg-test-fail "the follow buffer is not registered as K's root view"))
      (with-current-buffer k-buf
        (unless (and (string-match-p "F-original" (buffer-string))
                     (string-match-p "^\\*\\* .* N-new$" (buffer-string))
                     (not (string-match-p "^\\*\\* .*?(gnid O).* O-original$"
                                          (buffer-string))))
          (skg-test-fail "K is not F-with-N-in-place-of-O:\n%s"
                         (buffer-string)))))

    (skg-request-single-root-content-view-from-id n-gnid)
    (let ((n-buf
           (skg-test-wait-for (lambda () (follow-test--root-buffer n-gnid)) 10)))
      (unless n-buf (skg-test-fail "fresh N view never appeared"))
      (with-current-buffer n-buf
        (unless (string-match-p "^\\*\\* .*?(gnid O).* O-original$"
                                (buffer-string))
          (skg-test-fail "N's graph view does not contain O:\n%s"
                         (buffer-string)))))

    (message "PASS: Structural follow integration test successful!")
    (kill-emacs 0)))

(run-at-time 60 nil (lambda ()
                      (message "TIMEOUT: structural follow integration test timed out!")
                      (kill-emacs 1)))

(integration-test-follow)
