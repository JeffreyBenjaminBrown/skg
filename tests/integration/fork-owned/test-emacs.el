;;; Integration test for the explicit fork gesture (skg-fork-node).
;;; Open owned container Q (whose content is the owned M):
;;;  - skg-fork-node on M only writes the request: no confirmation
;;;    appears until the buffer is saved;
;;;  - the save -> a fork-confirmation buffer; APPROVE -> the
;;;    clone is created (forks M) and, M standing as itself in the one
;;;    skgrepo that holds both, shown in M's forks folder on reopen;
;;;  - on a second node M2, skg-fork-node and a save -> DECLINE strips the lingering
;;;    (viewRequests fork) atom and commits nothing.

(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defun fork-test--buffer-showing (gnid)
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

(defun fork-test--goto-headline (gnid)
  "Move point onto the headline carrying (gnid ID) in the current buffer.
Fails the test if it is not found."
  (goto-char (point-min))
  (unless (re-search-forward
           (regexp-quote (format "(gnid %s) (skgRepos (nodeRepo owned))" gnid)) nil t)
    (skg-test-fail "could not find %s's headline:\n%s" gnid (buffer-string))))

(defun integration-test-fork-owned ()
  "Drive the explicit fork: dirty-refusal, approve, and decline."
  (message "Starting explicit-fork integration test...")
  (skg-test-use-test-port)

  ;; 1. Open the owned container Q; its content is the owned node M.
  (skg-request-single-root-content-view-from-id "Q")
  (let ((q-buf (skg-test-wait-for (lambda () (fork-test--buffer-showing "Q")) 10)))
    (unless q-buf (skg-test-fail "Q's view never appeared"))
    (with-current-buffer q-buf
      (unless (string-match-p "(gnid M)" (buffer-string))
        (skg-test-fail "Q's view does not show its content M:\n%s" (buffer-string)))

      ;; 2. skg-fork-node only writes the request, leaving the buffer
      ;; modified: no confirmation appears.
      (fork-test--goto-headline "M")
      (skg-fork-node)
      (unless (and (buffer-modified-p)
                   (string-match-p "(viewRequests fork)" (buffer-string)))
        (skg-test-fail "skg-fork-node did not leave its request in a modified buffer:\n%s"
                       (buffer-string)))
      (sit-for 0.5)
      (when (get-buffer "*SKG Fork Confirmation*")
        (skg-test-fail "skg-fork-node must not save: a fork confirmation appeared"))
      (message "✓ skg-fork-node wrote its request and saved nothing")

      ;; 3. The save sends the request -> fork-confirmation.
      (skg-request-save-buffer)))

  ;; 4. The confirmation buffer appears and lists M; APPROVE it.
  (let ((confirm-buf (skg-test-wait-for
                      (lambda () (get-buffer "*SKG Fork Confirmation*")) 10)))
    (unless confirm-buf (skg-test-fail "no fork-confirmation buffer appeared"))
    (with-current-buffer confirm-buf
      (unless (string-match-p "(gnid M)" (buffer-string))
        (skg-test-fail "confirmation buffer does not list M:\n%s" (buffer-string)))
      (message "✓ skg-fork-node produced a fork-confirmation listing M")
      ;; Approving before picking a skgrepo is refused.
      (condition-case nil
          (progn (skg-approve-fork)
                 (skg-test-fail "approve must be refused until a repo is picked"))
        (error nil))
      (message "✓ approve refused until a repo is picked")
      ;; Pick the clone's skgrepo, then approve.
      (goto-char (point-min))
      (re-search-forward "^\\* (skg node (skgRepos (nodeRepo ")
      (beginning-of-line)
      (skg--change-repo-at-point "owned")
      (skg-approve-fork)))

  ;; 5. Reopen Q fresh: the clone, in M's skgrepo, where M stands as
  ;;    itself, is shown in M's forks folder, forking it.
  (let ((q-buf (fork-test--buffer-showing "Q")))
    (when (buffer-live-p q-buf) (kill-buffer q-buf)))
  (skg-request-single-root-content-view-from-id "Q")
  (let ((shown (skg-test-wait-for
                (lambda ()
                  (let ((q-buf (fork-test--buffer-showing "Q")))
                    (and q-buf
                         (with-current-buffer q-buf
                           (and (string-match-p "(birth (forks out 2))"
                                                (buffer-string))
                                (not (string-match-p "(inPlaceOf M)"
                                                     (buffer-string))))))))
                10)))
    (unless shown
      (let ((q-buf (fork-test--buffer-showing "Q")))
        (skg-test-fail "the clone was not shown in M's forks folder on reopen:\n%s"
                       (if q-buf (with-current-buffer q-buf (buffer-string)) "<no Q buffer>"))))
    (message "✓ approve: M stands as itself, the clone in its forks folder"))

  ;; 6. DECLINE on a second node M2 (in Q2): the lingering fork atom is
  ;;    stripped and nothing is committed.
  (skg-request-single-root-content-view-from-id "Q2")
  (let ((q2-buf (skg-test-wait-for (lambda () (fork-test--buffer-showing "Q2")) 10)))
    (unless q2-buf (skg-test-fail "Q2's view never appeared"))
    (with-current-buffer q2-buf
      (fork-test--goto-headline "M2")
      (skg-fork-node)
      (skg-request-save-buffer)))
  (let ((confirm-buf (skg-test-wait-for
                      (lambda () (get-buffer "*SKG Fork Confirmation*")) 10)))
    (unless confirm-buf (skg-test-fail "no fork-confirmation buffer for M2 appeared"))
    (with-current-buffer confirm-buf
      (skg-decline-fork)))
  ;; The source buffer's M2 headline no longer carries a fork request.
  (let ((q2-buf (fork-test--buffer-showing "Q2")))
    (unless (buffer-live-p q2-buf) (skg-test-fail "Q2's buffer vanished after decline"))
    (with-current-buffer q2-buf
      (when (string-match-p "(viewRequests" (buffer-string))
        (skg-test-fail "decline must strip the (viewRequests fork) atom:\n%s"
                       (buffer-string))))
    (message "✓ decline stripped the lingering fork atom"))
  ;; Reopen Q2 fresh: no clone forks M2 (decline committed nothing).
  (let ((q2-buf (fork-test--buffer-showing "Q2")))
    (when (buffer-live-p q2-buf) (kill-buffer q2-buf)))
  (skg-request-single-root-content-view-from-id "Q2")
  (let ((q2-buf (skg-test-wait-for (lambda () (fork-test--buffer-showing "Q2")) 10)))
    (unless q2-buf (skg-test-fail "Q2's view never reappeared"))
    ;; Give the view a beat, then assert no fork of M2 is drawn.
    (skg-test-wait-for (lambda () nil) 1)
    (with-current-buffer q2-buf
      (when (string-match-p "(birth (forks out 2))" (buffer-string))
        (skg-test-fail "decline must not commit a clone forking M2:\n%s"
                       (buffer-string))))
    (message "✓ decline committed nothing (no clone forks M2)"))

  ;; 7. Killing the confirmation buffer directly (not via C-c C-k) must
  ;;    also strip the lingering fork atom from the source buffer.
  (skg-request-single-root-content-view-from-id "Q3")
  (let ((q3-buf (skg-test-wait-for (lambda () (fork-test--buffer-showing "Q3")) 10)))
    (unless q3-buf (skg-test-fail "Q3's view never appeared"))
    (with-current-buffer q3-buf
      (fork-test--goto-headline "M3")
      (skg-fork-node)
      (skg-request-save-buffer)))
  ;; The M2 decline left a confirmation buffer open (it reuses one name),
  ;; so wait until it actually shows M3 before dismissing it.
  (let ((confirm-buf (skg-test-wait-for
                      (lambda ()
                        (let ((b (get-buffer "*SKG Fork Confirmation*")))
                          (and b
                               (with-current-buffer b
                                 (string-match-p "(gnid M3)" (buffer-string)))
                               b)))
                      10)))
    (unless confirm-buf (skg-test-fail "no fork-confirmation for M3 appeared"))
    ;; Dismiss by killing the buffer directly -- no approve, no decline.
    (let ((kill-buffer-query-functions nil))
      (kill-buffer confirm-buf)))
  (let ((q3-buf (fork-test--buffer-showing "Q3")))
    (unless (buffer-live-p q3-buf) (skg-test-fail "Q3's buffer vanished after kill"))
    (with-current-buffer q3-buf
      (when (string-match-p "(viewRequests" (buffer-string))
        (skg-test-fail "killing the confirmation must strip the fork atom:\n%s"
                       (buffer-string))))
    (message "✓ killing the confirmation buffer stripped the fork atom"))

  (message "PASS: Explicit-fork integration test successful!")
  (kill-emacs 0))

(run-at-time 60 nil (lambda ()
                      (message "TIMEOUT: explicit-fork integration test timed out!")
                      (kill-emacs 1)))

(integration-test-fork-owned)
