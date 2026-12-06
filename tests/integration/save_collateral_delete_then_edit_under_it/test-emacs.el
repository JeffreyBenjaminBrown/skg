;;; Integration test: a save deletes a node another buffer shows, and
;;; that buffer, from which the node vanished, is edited and saved.
;;;
;;; Buffer 1: a view of node 1, plus a second root, subee.
;;; Buffer 2: written by hand (write-protected 11, subee, subee-1).
;;;
;;; Phase 4: delete 11 from buffer 2; in buffer 1 its occurrence
;;;   vanishes, with its folders and what stood under them.
;;; Phase 6: add subee-2 under buffer 1's root subee; buffer 2 shows
;;;   it too.
;;; Phase 8: add a root, new-root, to buffer 1; the rest of it
;;;   round-trips through the save unchanged.
;;;
;;; README/detail.org says what each phase checks.

;; Load the project elisp configuration
(load-file "../../../elisp/skg-init.el")
(load-file "../save_collateral_break_cycle/test-helpers.el")
(load-file "../test-wait.el")

;; Test result tracking
(defvar integration-test-phase "starting")
(defvar integration-test-completed nil)

;; ——— helpers ———

(defun goto-nth-headline-with-title (title n)
  "Move point to the Nth headline (1-based) with title TITLE.
Uses headline-titles style parsing. Returns t if found, nil otherwise."
  (goto-char (point-min))
  (let ((count 0)
        (found nil))
    (while (and (not found) (not (eobp)))
      (let* ((line (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position)))
             (parts (skg-split-as-stars-metadata-title line)))
        (when (and parts (string= (nth 2 parts) title))
          (setq count (1+ count))
          (when (= count n)
            (setq found t))))
      (unless found (forward-line 1)))
    found))

;; ——— phases ———

(defun phase-1-open-buffer-1 ()
  "Open buffer 1: request single-root content view from id \"1\"."
  (message "=== PHASE 1: Open buffer 1 (content view of node 1) ===")
  (setq integration-test-phase "phase-1-open-buffer-1")
  (skg-request-single-root-content-view-from-id "1")
  (skg-test-wait-for-buffer "*1*")
  (let ((buf (get-buffer "*1*")))
    (unless buf
      (skg-test-fail-at "phase 1" "Buffer *1* was not created"))
    (message "Buffer 1 initial content:\n%s"
             (with-current-buffer buf
               (buffer-substring-no-properties (point-min) (point-max))))
    (message "✓ PASS [phase 1]: Buffer *1* created successfully")))

(defun phase-2-extend-buffer-1-with-second-root-and-alias ()
  "Add an aliases view request to node 11, append a standalone
subee root with its child subee-1, and save.
The child must be supplied explicitly: the standalone subee root
is editable, so the save pipeline generates a save instruction
for it. Without subee-1 in the buffer, that instruction would set
contains to [], overwriting subee.skg on disk."
  (message "=== PHASE 2: Extend buffer 1 with second root and alias ===")
  (setq integration-test-phase "phase-2-extend-buffer-1")
  (with-current-buffer "*1*"
    ;; Add aliases view request to node 11.
    (goto-nth-headline-with-title "11" 1)
    (skg-edit-metadata-at-point
     '(skg node (viewRequests (folder aliases))))
    ;; subee stands in 11's followed-and-followers folder editable, as a followee as such
    ;; is drawn. The root appended below takes its editability (a node
    ;; has one editable occurrence in a buffer), so the folder's subee
    ;; becomes write-protected, without what it showed.
    (goto-nth-headline-with-title "subee" 1)
    (skg-edit-metadata-at-point '(skg node writeProtected))
    (let ((start (line-beginning-position 2)))
      (org-end-of-subtree t t)
      (delete-region start (point)))
    ;; Append standalone subee root with child.
    (goto-char (point-max))
    (unless (bolp) (insert "\n"))
    (insert "* (skg node (gnid subee) (skgRepos (nodeRepo main))) subee\n")
    (insert "** (skg node (gnid subee-1) (skgRepos (nodeRepo main))) subee-1")
    (skg-request-save-buffer))
  (skg-test-wait-for-response)
  (let ((buf (get-buffer "*1*")))
    (message "Buffer 1 after multi-root save:\n%s"
             (with-current-buffer buf
               (buffer-substring-no-properties (point-min) (point-max))))
    (assert-headline-types-and-titles
     buf
     '((1 node "1")
       (2 node "11")
       (3 aliasFolder "")
       (4 alias "eleven")
       (3 followsFolder "")
       (4 node "subee")
       (4 hiddenOutsideOfFollowPartnersFolder "")
       (5 node "also-hidden")
       (1 node "subee")
       (2 node "subee-1"))
     "phase 2: buffer 1 after multi-root save")))

(defun phase-3-open-buffer-2 ()
  "Create buffer 2 manually with two roots: writeProtected 11 and subee.
subee-1 must be supplied explicitly: the save pipeline's in-memory
node map (built from nodeInstructions) gives subee empty contains,
which takes priority over subee.skg on disk."
  (message "=== PHASE 3: Create and save buffer 2 ===")
  (setq integration-test-phase "phase-3-open-buffer-2")
  (let ((buf (get-buffer-create "*skg-test-buf2*")))
    (with-current-buffer buf
      (erase-buffer)
      (org-mode)
      (setq skg-view-id (org-id-uuid))
      (setq skg-clean-baseline "") ; the baseline of a new empty view, which a hand-built view stands in for
      (insert "* (skg node (gnid 11) (skgRepos (nodeRepo main)) writeProtected) 11\n")
      (insert "* (skg node (gnid subee) (skgRepos (nodeRepo main))) subee\n")
      (insert "** (skg node (gnid subee-1) (skgRepos (nodeRepo main))) subee-1")
      (skg-request-save-buffer))
    (skg-test-wait-for-response)
    (message "Buffer 2 after save:\n%s"
             (with-current-buffer buf
               (buffer-substring-no-properties (point-min) (point-max))))
    (assert-headline-types-and-titles
     buf
     '((1 node "11")
       (1 node "subee")
       (2 node "subee-1"))
     "phase 3: buffer 2 initial")))

(defun phase-4-delete-11-from-buffer-2 ()
  "Ask for an editable view of 11 (C-c s e) and save buffer 2; then
mark 11 for deletion and save. Removing its writeProtected mark by
hand instead is refused, since the view drew it write-protected."
  (message "=== PHASE 4: Delete 11 from buffer 2 ===")
  (setq integration-test-phase "phase-4-delete-11")
  (with-current-buffer "*skg-test-buf2*"
    (goto-char (point-min))
    (skg-request-editable-view)
    (skg-request-save-buffer))
  (skg-test-wait-for-response)
  (with-current-buffer "*skg-test-buf2*"
    (goto-char (point-min))
    (let ((line (buffer-substring-no-properties
                 (line-beginning-position) (line-end-position))))
      (unless (and (string-match-p "(gnid 11)" line)
                   (not (string-match-p "writeProtected" line)))
        (skg-test-fail-at "phase 4" "11 is not drawn editable:\n%s"
                          (buffer-string))))
    (skg-delete)
    (message "Buffer 2 after metadata edit:\n%s"
             (buffer-substring-no-properties (point-min) (point-max)))
    (skg-request-save-buffer))
  (skg-test-wait-for-response))

(defun phase-5-verify-after-delete ()
  "Verify both buffers after deleting 11."
  (message "=== PHASE 5: Verify both buffers after delete ===")
  (setq integration-test-phase "phase-5-verify-after-delete")

  ;; Verify buffer 2: '11', a root the save deleted, vanished;
  ;; 'subee' is unchanged
  (let ((buf2 (get-buffer "*skg-test-buf2*")))
    (unless buf2
      (skg-test-fail-at "phase 5" "Buffer 2 no longer exists"))
    (message "Buffer 2 after delete:\n%s"
             (with-current-buffer buf2
               (buffer-substring-no-properties (point-min) (point-max))))
    (assert-headline-types-and-titles
     buf2
     '((1 node "subee")
       (2 node "subee-1"))
     "phase 5: buffer 2 after delete"))

  ;; Verify buffer 1 (collateral): the delete of 11 propagates to
  ;; node 1 (which contained it). 1.skg's contains has had 11
  ;; stripped, so on rerender 11's occurrence vanishes, with what
  ;; stood under it: its folders, and the subee and also-hidden
  ;; drawn there.
  (let ((buf1 (get-buffer "*1*")))
    (unless buf1
      (skg-test-fail-at "phase 5" "Buffer 1 no longer exists"))
    (message "Buffer 1 after collateral delete:\n%s"
             (with-current-buffer buf1
               (buffer-substring-no-properties (point-min) (point-max))))
    (assert-headline-types-and-titles
     buf1
     '((1 node "1")
       (1 node "subee")
       (2 node "subee-1"))
     "phase 5: buffer 1 after collateral delete")))

(defun phase-6-add-subee-2-from-buffer-1 ()
  "Add subee-2 as a child of the standalone subee root in buffer 1 and save."
  (message "=== PHASE 6: Add subee-2 in buffer 1 ===")
  (setq integration-test-phase "phase-6-add-subee-2")
  (with-current-buffer "*1*"
    ;; Find the standalone subee root, the only headline so titled.
    (when (goto-nth-headline-with-title "subee" 1)
      (let ((subee-depth
             (let* ((line (buffer-substring-no-properties
                           (line-beginning-position) (line-end-position)))
                    (parts (skg-split-as-stars-metadata-title line)))
               (length (string-trim-right (nth 0 parts))))))
        ;; Move forward past all children (deeper headlines)
        (forward-line 1)
        (while (and (not (eobp))
                    (let* ((line (buffer-substring-no-properties
                                  (line-beginning-position) (line-end-position)))
                           (parts (skg-split-as-stars-metadata-title line)))
                      (and parts
                           (> (length (string-trim-right (nth 0 parts)))
                              subee-depth))))
          (forward-line 1))
        ;; Insert subee-2 as a child of the standalone subee root.
        (let ((child-stars (make-string (1+ subee-depth) ?*)))
          (insert (format "%s subee-2\n" child-stars)))))
    (message "Buffer 1 after inserting subee-2:\n%s"
             (buffer-substring-no-properties (point-min) (point-max)))
    (skg-request-save-buffer))
  (skg-test-wait-for-response))

(defun phase-7-verify-after-add ()
  "Verify both buffers after adding subee-2."
  (message "=== PHASE 7: Verify both buffers after adding subee-2 ===")
  (setq integration-test-phase "phase-7-verify-after-add")

  ;; Verify buffer 1: subee-2 appears under the standalone subee root
  (let ((buf1 (get-buffer "*1*")))
    (unless buf1
      (skg-test-fail-at "phase 7" "Buffer 1 no longer exists"))
    (message "Buffer 1 after adding subee-2:\n%s"
             (with-current-buffer buf1
               (buffer-substring-no-properties (point-min) (point-max))))
    (assert-headline-types-and-titles
     buf1
     '((1 node "1")
       (1 node "subee")
       (2 node "subee-1")
       (2 node "subee-2"))
     "phase 7: buffer 1 after adding subee-2"))

  ;; Verify buffer 2: gains subee-2 from collateral update
  (let ((buf2 (get-buffer "*skg-test-buf2*")))
    (unless buf2
      (skg-test-fail-at "phase 7" "Buffer 2 no longer exists"))
    (message "Buffer 2 after collateral update:\n%s"
             (with-current-buffer buf2
               (buffer-substring-no-properties
                (point-min) (point-max))))
    (assert-headline-types-and-titles
     buf2
     '((1 node "subee")
       (2 node "subee-1")
       (2 node "subee-2"))
     "phase 7: buffer 2 after updating collateral view")))

(defun phase-8-add-new-root ()
  "Add new-root as a root after the standalone subee in buffer 1, and
save the buffer. A root inherits no skgrepo, so
the headline carries (skgRepos (nodeRepo main))."
  (message "=== PHASE 8: Add new-root in buffer 1 ===")
  (setq integration-test-phase "phase-8-add-new-root")
  (with-current-buffer "*1*"
    (when (goto-nth-headline-with-title "subee" 1)
      (let ((subee-depth
             (let* ((line (buffer-substring-no-properties
                           (line-beginning-position) (line-end-position)))
                    (parts (skg-split-as-stars-metadata-title line)))
               (length (string-trim-right (nth 0 parts))))))
        ;; Move forward past all children (deeper headlines).
        (forward-line 1)
        (while (and (not (eobp))
                    (let* ((line (buffer-substring-no-properties
                                  (line-beginning-position) (line-end-position)))
                           (parts (skg-split-as-stars-metadata-title line)))
                      (and parts
                           (> (length (string-trim-right (nth 0 parts)))
                              subee-depth))))
          (forward-line 1))
        ;; Insert new-root as a sibling of subee.
        (let ((stars (make-string subee-depth ?*)))
          (insert (format "%s (skg node (skgRepos (nodeRepo main))) new-root\n"
                          stars)))))
    (message "Buffer 1 after inserting new-root:\n%s"
             (buffer-substring-no-properties (point-min) (point-max)))
    (skg-request-save-buffer))
  (skg-test-wait-for-response))

(defun phase-9-verify-after-new-root ()
  "Verify buffer 1 after saving it with new-root."
  (message "=== PHASE 9: Verify both buffers after new-root ===")
  (setq integration-test-phase "phase-9-verify-after-new-root")

  ;; Verify buffer 1: new-root appears at the top level, everything
  ;; else unchanged from phase 7.
  (let ((buf1 (get-buffer "*1*")))
    (unless buf1
      (skg-test-fail-at "phase 9" "Buffer 1 no longer exists"))
    (message "Buffer 1 after new-root save:\n%s"
             (with-current-buffer buf1
               (buffer-substring-no-properties (point-min) (point-max))))
    (assert-headline-types-and-titles
     buf1
     '((1 node "1")
       (1 node "subee")
       (2 node "subee-1")
       (2 node "subee-2")
       (1 node "new-root"))
     "phase 9: buffer 1 after new-root"))

  ;; We could also verify that buffer 2 is unchanged, but meh.
  )

(defun run-all-tests ()
  "Main orchestrator."
  (message "=== SKG Collateral Delete Then Edit Under It Integration Test ===")

  (skg-test-use-test-port)

  (phase-1-open-buffer-1)
  (phase-2-extend-buffer-1-with-second-root-and-alias)
  (phase-3-open-buffer-2)
  (phase-4-delete-11-from-buffer-2)
  (phase-5-verify-after-delete)
  (phase-6-add-subee-2-from-buffer-1)
  (phase-7-verify-after-add)
  (phase-8-add-new-root)
  (phase-9-verify-after-new-root)

  (message "✓ PASS: All phases completed successfully!")
  (setq integration-test-completed t)
  (kill-emacs 0))

(progn ;; Run the test with a timeout in case things hang.
  (skg-test-arm-timeout 40 'integration-test-phase)
  ( ;; the test
   run-all-tests))
