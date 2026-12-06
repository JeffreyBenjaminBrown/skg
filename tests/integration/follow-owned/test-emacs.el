;;; Integration test for the explicit follow gesture (skg-follow-node).
;;; Open owned container Q (whose content is the owned M):
;;;  - skg-follow-node on M only writes the request: no confirmation
;;;    appears until the buffer is saved;
;;;  - the save -> a follow-confirmation buffer; APPROVE -> the
;;;    clone is created (follows M) and, M standing as itself in the one
;;;    skgrepo that holds both, shown in M's followed-and-followers folder on reopen;
;;;  - on a second node M2, skg-follow-node and a save -> DECLINE strips the lingering
;;;    (viewRequests follow) atom and commits nothing.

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

(defun follow-test--goto-headline (gnid)
  "Move point onto the headline carrying (gnid ID) in the current buffer.
Fails the test if it is not found."
  (goto-char (point-min))
  (unless (re-search-forward
           (regexp-quote (format "(gnid %s) (skgRepos (nodeRepo owned))" gnid)) nil t)
    (skg-test-fail "could not find %s's headline:\n%s" gnid (buffer-string))))

(defun integration-test-follow-owned ()
  "Drive the explicit follower: dirty-refusal, approve, and decline."
  (message "Starting explicit-follow integration test...")
  (skg-test-use-test-port)

  ;; 1. Open the owned container Q; its content is the owned node M.
  (skg-request-single-root-content-view-from-id "Q")
  (let ((q-buf (skg-test-wait-for (lambda () (follow-test--buffer-showing "Q")) 10)))
    (unless q-buf (skg-test-fail "Q's view never appeared"))
    (with-current-buffer q-buf
      (unless (string-match-p "(gnid M)" (buffer-string))
        (skg-test-fail "Q's view does not show its content M:\n%s" (buffer-string)))

      ;; 2. skg-follow-node only writes the request, leaving the buffer
      ;; modified: no confirmation appears.
      (follow-test--goto-headline "M")
      (skg-follow-node)
      (unless (and (buffer-modified-p)
                   (string-match-p "(viewRequests follow)" (buffer-string)))
        (skg-test-fail "skg-follow-node did not leave its request in a modified buffer:\n%s"
                       (buffer-string)))
      (sit-for 0.5)
      (when (get-buffer "*SKG Follow Confirmation*")
        (skg-test-fail "skg-follow-node must not save: a follow confirmation appeared"))
      (message "✓ skg-follow-node wrote its request and saved nothing")

      ;; 3. The save sends the request -> follow-confirmation.
      (skg-request-save-buffer)))

  ;; 4. The confirmation buffer appears and lists M; APPROVE it.
  (let ((confirm-buf (skg-test-wait-for
                      (lambda () (get-buffer "*SKG Follow Confirmation*")) 10)))
    (unless confirm-buf (skg-test-fail "no follow-confirmation buffer appeared"))
    (with-current-buffer confirm-buf
      (unless (string-match-p "(gnid M)" (buffer-string))
        (skg-test-fail "confirmation buffer does not list M:\n%s" (buffer-string)))
      (message "✓ skg-follow-node produced a follow-confirmation listing M")
      ;; Approving before picking a skgrepo is refused.
      (condition-case nil
          (progn (skg-approve-follow)
                 (skg-test-fail "approve must be refused until a repo is picked"))
        (error nil))
      (message "✓ approve refused until a repo is picked")
      ;; Pick the clone's skgrepo, then approve.
      (goto-char (point-min))
      (re-search-forward "^\\* (skg node (skgRepos (nodeRepo ")
      (beginning-of-line)
      (skg--change-repo-at-point "owned")
      (skg-approve-follow)))

  ;; 5. Reopen Q fresh: the clone, in M's skgrepo, where M stands as
  ;;    itself, is shown in M's followed-and-followers folder, following it.
  (let ((q-buf (follow-test--buffer-showing "Q")))
    (when (buffer-live-p q-buf) (kill-buffer q-buf)))
  (skg-request-single-root-content-view-from-id "Q")
  (let ((shown (skg-test-wait-for
                (lambda ()
                  (let ((q-buf (follow-test--buffer-showing "Q")))
                    (and q-buf
                         (with-current-buffer q-buf
                           (and (string-match-p "(birth (follows out 2))"
                                                (buffer-string))
                                (not (string-match-p "(inPlaceOf M)"
                                                     (buffer-string))))))))
                10)))
    (unless shown
      (let ((q-buf (follow-test--buffer-showing "Q")))
        (skg-test-fail "the clone was not shown in M's followed-and-followers folder on reopen:\n%s"
                       (if q-buf (with-current-buffer q-buf (buffer-string)) "<no Q buffer>"))))
    (message "✓ approve: M stands as itself, the clone in its followed-and-followers folder"))

  ;; 6. DECLINE on a second node M2 (in Q2): the lingering follow atom is
  ;;    stripped and nothing is committed.
  (skg-request-single-root-content-view-from-id "Q2")
  (let ((q2-buf (skg-test-wait-for (lambda () (follow-test--buffer-showing "Q2")) 10)))
    (unless q2-buf (skg-test-fail "Q2's view never appeared"))
    (with-current-buffer q2-buf
      (follow-test--goto-headline "M2")
      (skg-follow-node)
      (skg-request-save-buffer)))
  (let ((confirm-buf (skg-test-wait-for
                      (lambda () (get-buffer "*SKG Follow Confirmation*")) 10)))
    (unless confirm-buf (skg-test-fail "no follow-confirmation buffer for M2 appeared"))
    (with-current-buffer confirm-buf
      (skg-decline-follow)))
  ;; The source buffer's M2 headline no longer carries a follow request.
  (let ((q2-buf (follow-test--buffer-showing "Q2")))
    (unless (buffer-live-p q2-buf) (skg-test-fail "Q2's buffer vanished after decline"))
    (with-current-buffer q2-buf
      (when (string-match-p "(viewRequests" (buffer-string))
        (skg-test-fail "decline must strip the (viewRequests follow) atom:\n%s"
                       (buffer-string))))
    (message "✓ decline stripped the lingering follow atom"))
  ;; Reopen Q2 fresh: no clone follows M2 (decline committed nothing).
  (let ((q2-buf (follow-test--buffer-showing "Q2")))
    (when (buffer-live-p q2-buf) (kill-buffer q2-buf)))
  (skg-request-single-root-content-view-from-id "Q2")
  (let ((q2-buf (skg-test-wait-for (lambda () (follow-test--buffer-showing "Q2")) 10)))
    (unless q2-buf (skg-test-fail "Q2's view never reappeared"))
    ;; Give the view a beat, then assert no follower of M2 is drawn.
    (skg-test-wait-for (lambda () nil) 1)
    (with-current-buffer q2-buf
      (when (string-match-p "(birth (follows out 2))" (buffer-string))
        (skg-test-fail "decline must not commit a clone following M2:\n%s"
                       (buffer-string))))
    (message "✓ decline committed nothing (no clone follows M2)"))

  ;; 7. Killing the confirmation buffer directly (not via C-c C-k) must
  ;;    also strip the lingering follow atom from the source buffer.
  (skg-request-single-root-content-view-from-id "Q3")
  (let ((q3-buf (skg-test-wait-for (lambda () (follow-test--buffer-showing "Q3")) 10)))
    (unless q3-buf (skg-test-fail "Q3's view never appeared"))
    (with-current-buffer q3-buf
      (follow-test--goto-headline "M3")
      (skg-follow-node)
      (skg-request-save-buffer)))
  ;; The M2 decline left a confirmation buffer open (it reuses one name),
  ;; so wait until it actually shows M3 before dismissing it.
  (let ((confirm-buf (skg-test-wait-for
                      (lambda ()
                        (let ((b (get-buffer "*SKG Follow Confirmation*")))
                          (and b
                               (with-current-buffer b
                                 (string-match-p "(gnid M3)" (buffer-string)))
                               b)))
                      10)))
    (unless confirm-buf (skg-test-fail "no follow-confirmation for M3 appeared"))
    ;; Dismiss by killing the buffer directly -- no approve, no decline.
    (let ((kill-buffer-query-functions nil))
      (kill-buffer confirm-buf)))
  (let ((q3-buf (follow-test--buffer-showing "Q3")))
    (unless (buffer-live-p q3-buf) (skg-test-fail "Q3's buffer vanished after kill"))
    (with-current-buffer q3-buf
      (when (string-match-p "(viewRequests" (buffer-string))
        (skg-test-fail "killing the confirmation must strip the follow atom:\n%s"
                       (buffer-string))))
    (message "✓ killing the confirmation buffer stripped the follow atom"))

  (message "PASS: Explicit-follow integration test successful!")
  (kill-emacs 0))

(run-at-time 60 nil (lambda ()
                      (message "TIMEOUT: explicit-follow integration test timed out!")
                      (kill-emacs 1)))

(integration-test-follow-owned)
