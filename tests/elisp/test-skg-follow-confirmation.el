;;; test-skg-follow-confirmation.el --- Tests for the follow-confirmation client -*- lexical-binding: t; -*-

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'cl-lib)
(require 'skg-request-save)

(ert-deftest test-save-request-sexp-omits-approved-follows-by-default ()
  "Without approval, the save request carries no approved-follows field."
  (let ((sexp (skg--save-request-sexp
               "view-id-1"
               '(:point-lines-below-focused-headline 0
                 :point-column 0
                 :point-screen-lines-below-window-start 0))))
    (should (equal (cdr (assoc 'request sexp)) "save buffer"))
    (should-not (assoc 'approved-follows sexp))))

(ert-deftest test-save-request-sexp-includes-approved-follows-when-set ()
  "With approval, the save request carries (approved-follows . \"true\")."
  (let ((sexp (skg--save-request-sexp
               "view-id-1"
               '(:point-lines-below-focused-headline 0
                 :point-column 0
                 :point-screen-lines-below-window-start 0)
               t)))
    (should (equal (cdr (assoc 'approved-follows sexp)) "true"))))

(ert-deftest test-save-request-sexp-omits-follow-repos-by-default ()
  "Without chosen repos, the save request carries no follow-repos field."
  (let ((sexp (skg--save-request-sexp
               "view-id-1"
               '(:point-lines-below-focused-headline 0
                 :point-column 0
                 :point-screen-lines-below-window-start 0)
               t)))
    (should-not (assoc 'follow-repos sexp))))

(ert-deftest test-save-request-sexp-includes-follow-repos-when-set ()
  "With chosen repos, the request carries (follow-repos ((N . X) ...))."
  (let* ((sexp (skg--save-request-sexp
                "view-id-1"
                '(:point-lines-below-focused-headline 0
                  :point-column 0
                  :point-screen-lines-below-window-start 0)
                t
                '(("N" . "owned2") ("M" . "owned"))))
         (entry (assoc 'follow-repos sexp)))
    (should entry)
    ;; The field is (follow-repos ((N . X) (M . Y))) -- a list, not a
    ;; dotted pair -- so the alist is the cadr.
    (should (equal (cadr entry)
                   '(("N" . "owned2") ("M" . "owned"))))))

(ert-deftest test-save-request-sexp-carries-exact-hoist-pids ()
  "Hoist authority is a proper PID list, never a broad boolean."
  (let* ((sexp (skg--save-request-sexp
                "view-id-1"
                '(:point-lines-below-focused-headline 0
                  :point-column 0
                  :point-screen-lines-below-window-start 0)
                nil nil '("A" "B")))
         (entry (assoc 'approved-hoist-pids sexp)))
    (should (equal entry '(approved-hoist-pids "A" "B")))))

(ert-deftest test-hoist-confirmation-balances-save-and-retries-exact-pids ()
  "Approving Hoist terminates the first save and preserves follow authority."
  (let ((source (generate-new-buffer "*hoist-origin*"))
        (skg-response-handler-map
         '((save-result ignore . t)
           (collateral-view ignore)
           (save-relax-lock ignore)
           (follow-confirmation ignore)
           (telescope-hoist-confirmation ignore)))
        (skg-lp--pending-count 1)
        called)
    (unwind-protect
        (cl-letf (((symbol-function 'skg--end-stream) #'ignore)
                  ((symbol-function 'skg--unlock-all-save-locked) #'ignore)
                  ((symbol-function 'yes-or-no-p) (lambda (_) t))
                  ((symbol-function 'skg-request-save-buffer)
                   (lambda (&rest args) (setq called args))))
          (let ((noninteractive nil))
            (skg--telescope-hoist-confirmation-handler
             source
             "((response-type telescope-hoist-confirmation) (telescopes (((pid \"A\") (home \"public\")) ((pid \"B\") (home \"private\")))) (prompt \"Hoist?\"))"
             t '(("N" . "owned")))))
      (kill-buffer source))
    (should (equal called
                   '(t (("N" . "owned")) ("A" "B") nil nil)))
    (should (= skg-lp--pending-count 0))
    (should-not (assoc 'save-result skg-response-handler-map))))

(ert-deftest test-save-request-sexp-carries-no-text-release-pids ()
  "A save carries no text-release approval: a withheld rerender is
released by a rerender of its views, not by the save again."
  (let ((sexp (skg--save-request-sexp
               "view-id-1"
               '(:point-lines-below-focused-headline 0
                 :point-column 0
                 :point-screen-lines-below-window-start 0)
               t '(("N" . "owned")) '("H") '(reviewed) "visible")))
    (should-not (assoc 'approved-overPrivateText-pids sexp))))

(ert-deftest test-save-text-release-balances-and-rerenders-the-withheld-views ()
  "The save was written, but its rerender withheld. Approval asks for
a rerender of the views the challenge names, with its exact PIDs; it
does not save again."
  (let ((skg-response-handler-map
         '((save-result ignore . t)
           (collateral-view ignore)
           (save-relax-lock ignore)
           (overPrivateText-telescope-confirmation ignore)))
        (skg-lp--pending-count 1)
        rerendered saved)
    (cl-letf (((symbol-function 'skg--end-stream) #'ignore)
              ((symbol-function 'skg--unlock-all-save-locked) #'ignore)
              ((symbol-function 'yes-or-no-p) (lambda (_) t))
              ((symbol-function 'skg-request-save-buffer)
               (lambda (&rest args) (setq saved args)))
              ((symbol-function 'skg--request-rerender-views)
               (lambda (&rest args) (setq rerendered args))))
      (let ((noninteractive nil))
        (skg--save-text-release-confirmation-handler
         "((response-type overPrivateText-telescope-confirmation) (operation save-rerender) (pids (U1 U2)) (prompt \"Include?\") (view-ids (saved-view other-view)))")))
    (should (equal rerendered
                   '(("saved-view" "other-view") ("U1" "U2"))))
    (should-not saved)
    (should (= skg-lp--pending-count 0))
    (should-not (assoc 'save-result skg-response-handler-map))
    (should-not (assoc 'overPrivateText-telescope-confirmation
                       skg-response-handler-map))))

(ert-deftest test-follow-repos-from-confirmation-buffer-walks-two-levels ()
  "skg--follow-repos-from-confirmation-buffer pairs each clone-to-be
parent's (skgRepos (nodeRepo X)) with each child's (gnid N)."
  (with-temp-buffer
    (insert "# FOLLOW CONFIRMATION\n")
    (insert "* (skg node (skgRepos (nodeRepo owned2)) (view repoBoundary)) N-edited\n")
    (insert "** (skg node (gnid N) (skgRepos (nodeRepo foreign)) noClaim writeProtected (view (rels \"aO\"))) N-original\n")
    (org-mode)
    (should (equal (skg--follow-repos-from-confirmation-buffer)
                   '(("N" . "owned2"))))))

(ert-deftest test-follow-repos-walk-does-not-leak-repo-across-clones ()
  "A metadata-less level-1 headline must not leak the previous clone's
repo to a later follower's child (parent-repo resets on every level 1)."
  (with-temp-buffer
    (insert "* (skg node (skgRepos (nodeRepo ownedA))) A-edited\n")
    (insert "** (skg node (gnid N1) (skgRepos (nodeRepo foreign)) writeProtected) N1-original\n")
    ;; A stray/garbled level-1 headline with no skg metadata.
    (insert "* plain headline, no metadata\n")
    (insert "** (skg node (gnid N2) (skgRepos (nodeRepo foreign)) writeProtected) N2-original\n")
    (org-mode)
    ;; N1 -> ownedA; N2 must not inherit ownedA (its parent has no skgrepo).
    (should (equal (skg--follow-repos-from-confirmation-buffer)
                   '(("N1" . "ownedA"))))))

(ert-deftest test-show-follow-confirmation-builds-editable-navigable-buffer ()
  "skg--show-follow-confirmation inserts the content into an editable
content-view buffer (so the user can rotate each clone's repo), records
the source buffer, leaves skg-view-id nil, and binds approve/decline plus an
ordinary-save refusal on C-x C-s."
  (let ((source (generate-new-buffer "*follow-origin*")))
    (unwind-protect
        (let ((buf (skg--show-follow-confirmation
                    "# FOLLOW CONFIRMATION\n* (skg node (skgRepos (nodeRepo owned))) N-edited\n** (skg node (gnid N) (skgRepos (nodeRepo foreign)) noClaim writeProtected (view (rels \"aO\"))) N-original\n"
                    source)))
          (unwind-protect
              (with-current-buffer buf
                (should-not buffer-read-only)
                (should (null skg-view-id))
                (should (eq skg--follow-source-buffer source))
                (should (derived-mode-p 'skg-content-view-mode))
                (should (string-match-p "(gnid N)" (buffer-string)))
                ;; approve / decline / save-refusal are reachable
                (should (eq (key-binding (kbd "C-c C-c")) #'skg-approve-follow))
                (should (eq (key-binding (kbd "C-c C-k")) #'skg-decline-follow))
                (should (eq (key-binding (kbd "C-x C-s"))
                            #'skg--follow-confirmation-refuse-save)))
            (kill-buffer buf)))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest test-approve-follow-closes-confirmation-and-reports-in-echo-area ()
  "Approval deletes the window `display-buffer' made for the
confirmation, opens no other buffer, and reports the save's outcome in
the echo area, naming the skgrepo the follower went into."
  (let ((source (generate-new-buffer "*follow-result-origin*"))
        confirm confirm-window called messages)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer source)
          (setq confirm
                (skg--show-follow-confirmation
                 "* (skg node (skgRepos (nodeRepo owned))) N-edited\n** (skg node (gnid N) (skgRepos (nodeRepo foreign)) writeProtected) N-original\n"
                 source))
          (setq confirm-window (get-buffer-window confirm t))
          (should (window-live-p confirm-window))
          (should (= (length (window-list)) 2))
          (cl-letf (((symbol-function 'skg-request-save-buffer)
                     (lambda (&rest args) (setq called args)))
                    ((symbol-function 'message)
                     (lambda (format-string &rest args)
                       (push (apply #'format format-string args) messages))))
            (with-current-buffer confirm
              (let ((noninteractive t))
                (skg-approve-follow)))
            (should-not (buffer-live-p confirm))
            (should-not (window-live-p confirm-window))
            (should (equal (mapcar #'window-buffer (window-list))
                           (list source)))
            (should (equal (car messages)
                           "Follow approved; saving 1 node into skgrepo owned..."))
            (should (equal called '(t (("N" . "owned")) nil nil nil)))
            (skg--finish-pending-follow-result
             source "((content \"saved\") (errors ()) (warnings ()))")
            (should (equal (car messages)
                           "Followed 1 node into skgrepo owned."))
            (should (equal (mapcar #'window-buffer (window-list))
                           (list source)))
            (with-current-buffer source
              (should-not skg--pending-follow-result))))
      (when (buffer-live-p confirm) (kill-buffer confirm))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest test-finish-pending-follow-result-reports-failure-and-warnings ()
  "A failed follow save says so in the echo area (its errors are in the
save-errors buffer); a successful one with warnings or hides says so
too, naming every skgrepo once.  The pending follower is cleared."
  (let ((source (generate-new-buffer "*follow-result-failure*"))
        (follows '(("A" . "owned") ("B" . "owned2") ("C" . "owned")))
        messages)
    (unwind-protect
        (cl-letf (((symbol-function 'message)
                   (lambda (format-string &rest args)
                     (push (apply #'format format-string args) messages))))
          (with-current-buffer source
            (setq skg--pending-follow-result follows))
          (skg--finish-pending-follow-result
           source "((content nil) (errors (\"bad\")) (warnings ()))")
          (should (equal (car messages)
                         "Following 3 nodes into skgrepos owned, owned2 failed; the errors are shown in their own buffer."))
          (with-current-buffer source
            (should-not skg--pending-follow-result)
            (setq skg--pending-follow-result follows))
          (skg--finish-pending-follow-result
           source "((content \"saved\") (errors ()) (warnings (\"w\")) (hides (\"Hid X.\")))")
          (should (equal (car messages)
                         "Followed 3 nodes into skgrepos owned, owned2, with warnings (shown in their own buffer).\nHid X."))
          ;; With nothing pending, a save result reports nothing.
          (setq messages nil)
          (skg--finish-pending-follow-result
           source "((content \"saved\") (errors ()) (warnings ()))")
          (should-not messages))
      (when (buffer-live-p source) (kill-buffer source)))))

(ert-deftest test-follow-confirmation-does-not-mutate-shared-mode-map ()
  "The buffer-local key overrides must not leak into the shared
skg-content-view-mode-map (which would break C-x C-s in real views)."
  (let ((source (generate-new-buffer "*follow-origin-3*")))
    (let ((buf (skg--show-follow-confirmation
                "* (skg node (skgRepos (nodeRepo owned))) N-edited\n"
                source)))
      (unwind-protect
          (should (eq (lookup-key skg-content-view-mode-map (kbd "C-x C-s"))
                      #'skg-request-save-buffer))
        (kill-buffer buf)
        (when (buffer-live-p source) (kill-buffer source))))))

(ert-deftest test-follow-choose-placeholder-repos-prompts-with-suggestion ()
  "skg--follow-choose-placeholder-repos prompts once per placeholder
clone, offering the server's suggested repo (the comment above the
clone) as the default, and writes the choice into the metadata,
leaving the derived '(view repoBoundary)' for the save to recompute."
  (with-temp-buffer
    (insert "* Follow confirmation -- what this buffer is\n")
    (insert "Some explanation.\n")
    (insert "# Suggested repo for the clone below: owned2\n")
    (insert "* (skg node (skgRepos (nodeRepo PICK-A-REPO)) (view repoBoundary)) N-edited\n")
    (insert "** (skg node (gnid N) (skgRepos (nodeRepo foreign)) noClaim writeProtected) N-original\n")
    (org-mode)
    (let ((offered-defaults nil))
      (cl-letf (((symbol-function 'skg--owned-repos)
                 (lambda () '("owned" "owned2")))
                ((symbol-function 'skg--completing-read-with-cycle)
                 (lambda (_prompt _collection _pred _req _init _hist def
                                  &rest _)
                   (push def offered-defaults)
                   def))) ;; the user accepts the default
        (skg--follow-choose-placeholder-repos))
      (should (equal offered-defaults '("owned2")))
      (should (string-match-p "(skgRepos (nodeRepo owned2))" (buffer-string)))
      (should (string-match-p "(skgRepos (nodeRepo owned2)) (view repoBoundary)"
                              (buffer-string)))
      (should-not (string-match-p "(skgRepos (nodeRepo PICK-A-REPO))"
                                  (buffer-string))))))

(ert-deftest test-follow-choose-placeholder-repos-skips-specified-clones ()
  "A clone whose repo is already real (the user specified it in the
saved metadata, so the server omitted the placeholder) prompts nothing."
  (with-temp-buffer
    (insert "* (skg node (skgRepos (nodeRepo owned2)) (view repoBoundary)) N-edited\n")
    (insert "** (skg node (gnid N) (skgRepos (nodeRepo foreign)) noClaim writeProtected) N-original\n")
    (org-mode)
    (cl-letf (((symbol-function 'skg--completing-read-with-cycle)
               (lambda (&rest _)
                 (error "must not prompt for a specified repo"))))
      (skg--follow-choose-placeholder-repos))
    (should (string-match-p "(skgRepos (nodeRepo owned2))" (buffer-string)))))

(ert-deftest test-approve-follow-errors-when-origin-is-gone ()
  "skg-approve-follow refuses when the originating buffer is dead."
  (let ((source (generate-new-buffer "*follow-origin-2*")))
    (let ((buf (skg--show-follow-confirmation "* (skg node (gnid N) (skgRepos (nodeRepo foreign)) writeProtected) N\n"
                                            source)))
      (kill-buffer source) ;; source dies before approval
      (unwind-protect
          (with-current-buffer buf
            (should-error (skg-approve-follow)))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(provide 'test-skg-follow-confirmation)
