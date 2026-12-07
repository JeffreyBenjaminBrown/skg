;;; test-skg-metadata.el --- Tests for skg metadata parsing

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'cl-lib)
(require 'ert)
(require 'heralds-minor-mode)
(require 'org)
(require 'skg-keymaps-and-aliases)
(require 'skg-metadata)
(require 'skg-change-facts)
(require 'skg-restore-requests)
(require 'skg-request-repo)
(require 'skg-request-views)
(require 'skg-id-search)
(require 'skg-linkstack)
(require 'skg-modify-graph)
(require 'skg-compare-sexpr)
(require 'skg-sexpr-cycling)
(skg-test-install-herald-rules)

(defun test-skg--extract-metadata-sexp ()
  "Extract and parse the (skg ...) metadata from current buffer's first line.
Returns the parsed s-expression or nil if not found."
  (goto-char (point-min))
  (when (re-search-forward "(skg[^)]*)" nil t)
    (goto-char (point-min))
    (when (search-forward "(skg" nil t)
      (let* ((start (- (point) 4))
             (text (buffer-substring-no-properties start (point-max)))
             (end-pos (skg-find-sexp-end text)))
        (when end-pos
          (read (substring text 0 end-pos)))))))

(defun test-skg--all-metadata-sexps ()
  "Return every parsed (skg ...) metadata sexp in the current buffer."
  (let (result)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "(skg" nil t)
        (let* ((start (- (point) 4))
               (text (buffer-substring-no-properties start
                                                      (line-end-position)))
               (end-pos (skg-find-sexp-end text)))
          (when end-pos
            (push (read (substring text 0 end-pos))
                  result)))))
    (nreverse result)))

(defun test-skg--metadata-sexp-by-id (gnid)
  "Return the first metadata sexp whose node id is ID."
  (cl-find-if
   (lambda (sexp)
     (equal (skg-sexp-cdr-at-path sexp '(skg gnid))
            (list (intern gnid))))
   (test-skg--all-metadata-sexps)))

(ert-deftest test-skg-request-write-protected ()
  "The write-protect commands add their view request without saving,
and leave the headline's own metadata alone."
  (dolist (pair '((skg-request-write-protected . writeProtectedView)
                  (skg-request-write-protected-recursive
                   . writeProtectedSubtreeView)))
    (cl-letf (((symbol-function 'skg-request-save-buffer)
               (lambda () (error "The command must not save"))))
      (with-temp-buffer
        (org-mode)
        (insert "* (skg node (gnid 1)) title")
        (goto-char (point-min))
        (funcall (car pair))
        (let ((result (test-skg--extract-metadata-sexp)))
          (should (skg-sexp-subtree-p
                   result `(skg node (viewRequests ,(cdr pair)))))
          (should (skg-sexp-subtree-p result '(skg node (gnid 1))))
          (should-not (skg-sexp-subtree-p
                       result '(skg node writeProtected))))))))

(ert-deftest test-skg-write-protect-keybindings ()
  "C-c s w and C-c s W request write-protection."
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c s w"))
              'skg-request-write-protected))
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c s W"))
              'skg-request-write-protected-recursive)))

(ert-deftest test-skg-strip-metadata-from-org-text ()
  "Test stripping skg metadata from every headline in org text."
  (should
   (equal
    (skg-strip-metadata-from-org-text
     (concat
      "* (skg node (gnid 1) (skgRepos (nodeRepo public))) root\n"
      "body line\n"
      "** (skg alias (diff (rel added))) alias title\n"
      "** plain child\n"))
    (concat
     "* root\n"
     "body line\n"
     "** alias title\n"
     "** plain child\n"))))

(ert-deftest test-skg-view-without-metadata-does-nothing-without-region ()
  "Test skg-view-without-metadata does not open a buffer without a region."
  (with-temp-buffer
    (let ((before (buffer-list)))
      (insert "* (skg node (gnid 1)) root")
      (goto-char (point-min))
      (skg-view-without-metadata)
      (should (equal before (buffer-list))))))

(ert-deftest test-skg-view-without-metadata-opens-stripped-region ()
  "Test skg-view-without-metadata opens a new buffer with stripped text."
  (let ((source-buffer (generate-new-buffer " *skg-test-repo*"))
        (projection-buffer nil))
    (unwind-protect
        (with-current-buffer source-buffer
          (switch-to-buffer source-buffer)
          (insert
           (concat
            "* (skg node (gnid 1)) root\n"
            "** (skg node (gnid 2)) child\n"))
          (goto-char (point-min))
          (push-mark (point-max) nil t)
          (activate-mark)
          (skg-view-without-metadata)
          (setq projection-buffer (current-buffer))
          (should (equal (buffer-string)
                         "* root\n** child\n"))
          (should (derived-mode-p 'org-mode)))
      (when (buffer-live-p projection-buffer)
        (kill-buffer projection-buffer))
      (when (buffer-live-p source-buffer)
        (kill-buffer source-buffer)))))

(ert-deftest test-skg-request-merge-keybinding ()
  "Test C-c s m is bound to skg-request-merge."
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c s m"))
              'skg-request-merge)))

(ert-deftest test-skg-folder-keybindings ()
  "A sample of the C-c l (folders) bindings. No C-c p prefix is bound:
the folder commands are the way to show a node's partners."
  (dolist (pair '(("C-c l a" . skg-show-folderOf-aliases)
                  ("C-c l f" . skg-show-foldersOf-flock)
                  ("C-c l c" . skg-show-folderOf-containers)
                  ("C-c l m" . skg-show-folderOf-mentioners)))
    (should (eq (lookup-key skg-content-view-mode-map (kbd (car pair)))
                (cdr pair))))
  (should-not (lookup-key skg-content-view-mode-map (kbd "C-c l u")))
  (should-not (lookup-key skg-content-view-mode-map (kbd "C-c l o")))
  (should-not (lookup-key skg-content-view-mode-map (kbd "C-c l s")))
  (should-not (lookup-key skg-content-view-mode-map (kbd "C-c p"))))

(ert-deftest test-skg-follow-refuses-a-folder ()
  "M-x skg-follow-node on a folder refuses, as on any headline that is no node's
occurrence: it writes no follow request and does not save."
  (with-temp-buffer
    (org-mode)
    (insert "* (skg (vnid p) node (gnid p) (skgRepos (nodeRepo r))) parent\n"
            "** (skg (vnid f) aliasFolder) its aliases\n")
    (set-buffer-modified-p nil)
    (let ((before (buffer-string))
          (saved nil))
      (cl-letf (((symbol-function 'skg-request-save-buffer)
                 (lambda () (setq saved t))))
        (should (equal
                 (cadr (should-error (skg-follow-node) :type 'user-error))
                 "Only a node's occurrence can be followed; this headline's kind is folder")))
      (should (equal (buffer-string) before))
      (should-not saved))))

(ert-deftest test-skg-folder-change-processed ()
  "A folder is changed when a member carries a change of its
relationship to the folder's viewparent, and processed when every such
change is. The cases the server pinned when it computed this."
  (let ((processed-member '(skg node (gnid m) (diff (rel added) (leaves 2 node rel) (processed rel))))
        (unprocessed-member '(skg node (gnid m) (diff (rel added) (leaves 2 node rel) (processed node))))
        (processed-unknown '(skg unknown (gnid u) (diff (rel added) (leaves 1) (processed))))
        (unprocessed-alias '(skg alias noClaim (view ghostWarrant) (diff (rel removed))))
        (unchanged '(skg node (gnid n) (diff (node added) (processed node)))))
    (cl-flet ((processed (&rest member-sexps)
                (skg--folder-change-processed
                 (mapcar #'list member-sexps))))
      (should (eq (processed processed-member) 'processed))
      (should (eq (processed unprocessed-member) 'unprocessed))
      (should (eq (processed processed-unknown) 'processed))
      (should (eq (processed unprocessed-alias) 'unprocessed))
      (should (null (processed unchanged)))
      (should (eq (processed processed-member processed-unknown unchanged) 'processed))
      (should (eq (processed processed-member unprocessed-member processed-unknown
                             unprocessed-alias)
                  'unprocessed))))
  ;; A '(relRepoMove ...)' child changes its member's relationship too.
  (let ((member '(skg node (gnid m))))
    (should (eq (skg--folder-change-processed
                 (list (list member '(skg (relRepoMove (old a) (new b))
                                          (diff (leaves 1) (processed))))))
                'processed))
    (should (eq (skg--folder-change-processed
                 (list (list member '(skg (relRepoMove (old a) (new b))
                                          (diff (leaves 1))))))
                'unprocessed))
    ;; Both must be processed.
    (should (eq (skg--folder-change-processed
                 (list (list '(skg node (gnid m) (diff (rel added) (leaves 1 rel) (processed rel)))
                             '(skg (relRepoMove (old a) (new b))
                                   (diff (leaves 1))))))
                'unprocessed))))

(ert-deftest test-skg-request-repo ()
  "Test skg-request-repo replaces the node repo field, and marks the
headline '(view repoBoundary)', so that its herald shows the pending
move until the save recomputes the boundary."
  (with-temp-buffer
    (org-mode)
    (insert "* (skg node (gnid 1) (skgRepos (nodeRepo public))) title")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'skg--prompt-for-repo-change)
               (lambda (current-skgrepo)
                 (should (equal current-skgrepo "public"))
                 "private")))
      (skg-request-repo))
    (let ((result (test-skg--extract-metadata-sexp)))
      (should (skg-sexp-subtree-p
               result
               '(skg node (gnid 1) (skgRepos (nodeRepo private)))))
      (should (equal (assq 'view (cdr result)) '(view repoBoundary)))
      (should-not (skg-sexp-subtree-p
                   result
                   '(skg node (skgRepos (nodeRepo public))))))))

(ert-deftest test-skg-change-repo-at-point-without-skgRepos ()
  "A skgrepo move on a headline without '(skgRepos ...)' writes the
skgrepo, never the edit's ENSURE."
  (with-temp-buffer
    (org-mode)
    (insert "* (skg node (gnid a)) a")
    (goto-char (point-min))
    (skg--change-repo-at-point "pub")
    (should (equal (buffer-string)
                   "* (skg node (gnid a) (skgRepos (nodeRepo pub)) (view repoBoundary)) a"))))

(ert-deftest test-skg-request-repo-keeps-one-repo-boundary ()
  "Test skg-request-repo on a node already at a home skgrepo boundary keeps
its one '(view repoBoundary)', its herald naming the new skgrepo."
  (with-temp-buffer
    (org-mode)
    (insert "* (skg node (gnid 1) (skgRepos (nodeRepo public)) (view repoBoundary)) title")
    (goto-char (point-min))
    (heralds-minor-mode 1)
    (cl-letf (((symbol-function 'skg--prompt-for-repo-change)
               (lambda (_current-skgrepo)
                 "private")))
      (skg-request-repo))
    (let* ((metadata-start (save-excursion
                             (goto-char (point-min))
                             (search-forward "(skg")
                             (match-beginning 0)))
           (display-overlay
            (cl-find-if (lambda (ov) (overlay-get ov 'display))
                        (overlays-at metadata-start))))
      (should display-overlay)
      (should (equal (test-skg--extract-metadata-sexp)
                     '(skg node (gnid 1) (skgRepos (nodeRepo private))
                           (view repoBoundary))))
      (should (equal (substring-no-properties
                      (overlay-get display-overlay 'display))
                     "⌂:private")))))

(ert-deftest test-skg-request-merge-with-bare-id ()
  "Test skg-request-merge adds a merge editRequest."
  (with-temp-buffer
    (org-mode)
    (insert "* (skg node (gnid acquirer) (skgRepos (nodeRepo public))) title")
    (goto-char (point-min))
    (skg-request-merge "acquiree")
    (let ((result (test-skg--extract-metadata-sexp)))
      (should (skg-sexp-subtree-p
               result
               '(skg node (gnid acquirer) (skgRepos (nodeRepo public))
                     (editRequest (merge acquiree))))))))

(ert-deftest test-skg-request-merge-with-link-replaces-editrequest ()
  "Test skg-request-merge accepts org links and replaces old editRequests."
  (with-temp-buffer
    (org-mode)
    (insert "* (skg node (gnid acquirer) (skgRepos (nodeRepo public)) (editRequest delete)) title")
    (goto-char (point-min))
    (skg-request-merge "[[id:acquiree][Acquiree title]]")
    (let ((result (test-skg--extract-metadata-sexp)))
      (should (skg-sexp-subtree-p
               result
               '(skg node (editRequest (merge acquiree)))))
      (should-not (skg-sexp-subtree-p
                   result
                   '(skg node (editRequest delete)))))))

;; skg-strip-attribution asks the next save to remove the follower's
;; attribution, as its edit request, in place of any other.
(ert-deftest test-skg-strip-attribution-writes-its-request ()
  (with-temp-buffer
    (org-mode)
    (insert "* (skg node (gnid follow) (skgRepos (nodeRepo public)) (editRequest delete) (view (attribution theirs) repoBoundary)) title")
    (goto-char (point-min))
    (skg-strip-attribution)
    (let ((result (test-skg--extract-metadata-sexp)))
      (should (skg-sexp-subtree-p
               result '(skg node (editRequest stripAttribution))))
      (should-not (skg-sexp-subtree-p
                   result '(skg node (editRequest delete)))))))

(ert-deftest test-skg-strip-attribution-refuses-off-a-headline ()
  (with-temp-buffer
    (org-mode)
    (insert "* (skg node (gnid 1)) title\nbody")
    (should (equal (cadr (should-error (skg-strip-attribution)
                                       :type 'user-error))
                   "Not on a headline"))
    (should (equal (buffer-string) "* (skg node (gnid 1)) title\nbody"))))

(ert-deftest test-skg-install-linkstack-minibuffer-bindings ()
  "Test merge-request prompts install linkstack bindings."
  (with-temp-buffer
    (use-local-map (make-sparse-keymap))
    (skg--install-linkstack-minibuffer-bindings)
    (should (eq (key-binding (kbd "C-c o i") t) 'skg-paste-id))
    (should (eq (key-binding (kbd "C-c o l") t) 'skg-paste-link))
    (should (eq (key-binding (kbd "C-c O i") t) 'skg-pop-id))
    (should (eq (key-binding (kbd "C-c O l") t) 'skg-pop-link))))

(ert-deftest test-skg-pop-link-in-minibuffer-uses-stack-title ()
  "Test popping a link in a minibuffer does not prompt for a label."
  (with-temp-buffer
    (let ((skg-linkstack '(("acquiree" "Acquiree title"))))
      (cl-letf (((symbol-function 'minibufferp)
                 (lambda (&optional _buffer) t))
                ((symbol-function 'read-string)
                 (lambda (&rest _args)
                   (error "Should not prompt for a label"))))
        (skg-pop-link))
      (should (equal (buffer-string)
                     "[[id:acquiree][Acquiree title]]"))
      (should (null skg-linkstack)))))

(ert-deftest test-skg-request-repo-recursive-prunes-noClaim-children ()
  "Test recursive repo change follows only container org relationships."
  (with-temp-buffer
    (org-mode)
    (insert
     (concat
      "* (skg node (gnid root) (skgRepos (nodeRepo public))) root\n"
      "** (skg node (gnid content-child) (skgRepos (nodeRepo public))) content child\n"
      "*** (skg node (gnid content-grandchild) (skgRepos (nodeRepo public))) content grandchild\n"
      "** (skg node (gnid mismatched-content) (skgRepos (nodeRepo foreign))) mismatched content\n"
      "*** (skg node (gnid public-under-mismatch) (skgRepos (nodeRepo public))) public under mismatch\n"
      "** (skg node (gnid link-child) (skgRepos (nodeRepo public)) noClaim) link child\n"
      "*** (skg node (gnid under-link) (skgRepos (nodeRepo public))) under link\n"
      "** (skg aliasFolder) aliases\n"
      "*** (skg node (gnid under-non-vognode) (skgRepos (nodeRepo public))) under non-vognode\n"))
    (goto-char (point-min))
    (cl-letf (((symbol-function 'skg--prompt-for-repo-change)
               (lambda (current-skgrepo)
                 (should (equal current-skgrepo "public"))
                 "private")))
      (skg-request-repo-recursive))
    (dolist (gnid '("root"
                  "content-child"
                  "content-grandchild"
                  "public-under-mismatch"))
      (should (skg-sexp-subtree-p
               (test-skg--metadata-sexp-by-id gnid)
               '(skg node (skgRepos (nodeRepo private)))))
      (should (equal (assq 'view (cdr (test-skg--metadata-sexp-by-id gnid)))
                     '(view repoBoundary))))
    (should (skg-sexp-subtree-p
             (test-skg--metadata-sexp-by-id "mismatched-content")
             '(skg node (skgRepos (nodeRepo foreign)))))
    (should-not (skg-sexp-subtree-p
                 (test-skg--metadata-sexp-by-id "mismatched-content")
                 '(skg node (skgRepos (nodeRepo private)))))
    (dolist (gnid '("link-child"
                  "under-link"
                  "under-non-vognode"))
      (should (skg-sexp-subtree-p
               (test-skg--metadata-sexp-by-id gnid)
               '(skg node (skgRepos (nodeRepo public)))))
      (should-not (skg-sexp-subtree-p
                   (test-skg--metadata-sexp-by-id gnid)
                   '(skg node (skgRepos (nodeRepo private))))))))

(ert-deftest test-skg-replace-content-with-link-from-body ()
  "Test replacing the current branch from point in the node body."
  (with-temp-buffer
    (org-mode)
    (insert
     (concat
      "* (skg node (gnid r) (skgRepos (nodeRepo public))) R\n"
      "** (skg node (gnid p) (skgRepos (nodeRepo public))) P\n"
      "body point starts here\n"
      "*** (skg aliasFolder) aliases\n"
      "*** (skg node (gnid c) (skgRepos (nodeRepo public)) writeProtected) child\n"
      "** (skg node (gnid p) (skgRepos (nodeRepo public)) writeProtected) P elsewhere\n"))
    (goto-char (point-min))
    (search-forward "body point")
    (let ((save-count 0))
      (cl-letf (((symbol-function 'skg--owned-repos)
                 (lambda () '("public")))
                ((symbol-function 'skg-request-save-buffer)
                 (lambda () (setq save-count (1+ save-count)))))
        (skg-replace-content-with-link))
      (should (= save-count 0))
      (should
       (equal
        (buffer-string)
        (concat
         "* (skg node (gnid r) (skgRepos (nodeRepo public))) R\n"
         "** [[id:p][P]]\n"
         "** (skg node (gnid p) (skgRepos (nodeRepo public)) writeProtected) P elsewhere\n"))))))

(ert-deftest test-skg-replace-content-with-link-confirms-linked-headline ()
  "Test link-bearing headlines ask for confirmation and simplify labels."
  (with-temp-buffer
    (org-mode)
    (insert
     (concat
      "* (skg node (gnid r) (skgRepos (nodeRepo public))) R\n"
      "** (skg node (gnid p) (skgRepos (nodeRepo public))) P has [[https://x][X]] and [[id:y]]\n"))
    (goto-char (point-min))
    (forward-line 1)
    (let ((save-count 0))
      (cl-letf (((symbol-function 'skg--owned-repos)
                 (lambda () '("public")))
                ((symbol-function 'skg-request-save-buffer)
                 (lambda () (setq save-count (1+ save-count))))
                ((symbol-function 'y-or-n-p)
                 (lambda (prompt)
                   (should (equal prompt "Are you sure you want to make that title, which contains a link, into a link? (There's nothing wrong with that, and sometimes it's appropriate, but it can be confusing.) "))
                   t)))
        (skg-replace-content-with-link))
      (should (= save-count 0))
      (should
       (equal
        (buffer-string)
        (concat
         "* (skg node (gnid r) (skgRepos (nodeRepo public))) R\n"
         "** [[id:p][P has X and id:y]]\n"))))))

(ert-deftest test-skg-replace-content-with-link-cancel-linked-headline ()
  "Test declining the confirmation leaves the buffer untouched."
  (with-temp-buffer
    (org-mode)
    (let ((original
           (concat
            "* (skg node (gnid r) (skgRepos (nodeRepo public))) R\n"
            "** (skg node (gnid p) (skgRepos (nodeRepo public))) P has [[id:x][X]]\n")))
      (insert original)
      (goto-char (point-min))
      (forward-line 1)
      (let ((save-count 0))
        (cl-letf (((symbol-function 'skg--owned-repos)
                   (lambda () '("public")))
                  ((symbol-function 'skg-request-save-buffer)
                   (lambda () (setq save-count (1+ save-count))))
                  ((symbol-function 'y-or-n-p)
                   (lambda (_prompt) nil)))
          (should-error (skg-replace-content-with-link)
                        :type 'user-error))
        (should (= save-count 0))
        (should (equal (buffer-string) original))))))

(ert-deftest test-skg-replace-content-with-link-rejects-missing-id ()
  "Test replacing a new node fails because it has no link dest ID."
  (with-temp-buffer
    (org-mode)
    (insert
     (concat
      "* (skg node (gnid r) (skgRepos (nodeRepo public))) R\n"
      "** (skg node (skgRepos (nodeRepo public))) P\n"))
    (goto-char (point-min))
    (forward-line 1)
    (let ((save-count 0))
      (cl-letf (((symbol-function 'skg--owned-repos)
                 (lambda () '("public")))
                ((symbol-function 'skg-request-save-buffer)
                 (lambda () (setq save-count (1+ save-count)))))
        (should-error (skg-replace-content-with-link)
                      :type 'user-error))
      (should (= save-count 0)))))

(ert-deftest test-skg-replace-content-with-link-rejects-foreign-container ()
  "Test replacement fails under a container repo not owned by the user."
  (with-temp-buffer
    (org-mode)
    (insert
     (concat
      "* (skg node (gnid r) (skgRepos (nodeRepo foreign))) R\n"
      "** (skg node (gnid p) (skgRepos (nodeRepo public))) P\n"))
    (goto-char (point-min))
    (forward-line 1)
    (let ((save-count 0))
      (cl-letf (((symbol-function 'skg--owned-repos)
                 (lambda () '("public")))
                ((symbol-function 'skg-request-save-buffer)
                 (lambda () (setq save-count (1+ save-count)))))
        (should-error (skg-replace-content-with-link)
                      :type 'user-error))
      (should (= save-count 0)))))

(ert-deftest test-skg-replace-content-with-link-rejects-write-protected-container ()
  "Test replacement fails under a write-protected container."
  (with-temp-buffer
    (org-mode)
    (insert
     (concat
      "* (skg node (gnid r) (skgRepos (nodeRepo public)) writeProtected) R\n"
      "** (skg node (gnid p) (skgRepos (nodeRepo public))) P\n"))
    (goto-char (point-min))
    (forward-line 1)
    (let ((save-count 0))
      (cl-letf (((symbol-function 'skg--owned-repos)
                 (lambda () '("public")))
                ((symbol-function 'skg-request-save-buffer)
                 (lambda () (setq save-count (1+ save-count)))))
        (should-error (skg-replace-content-with-link)
                      :type 'user-error))
      (should (= save-count 0)))))

(ert-deftest test-skg-replace-link-with-content-from-body ()
  "Test replacing a link leaf from point in the body."
  (with-temp-buffer
    (org-mode)
    (insert
     (concat
      "* (skg node (gnid r) (skgRepos (nodeRepo public))) R\n"
      "** note\n"
      "see [[id:p][P]]\n"
      "** (skg node (gnid s) (skgRepos (nodeRepo public))) sibling\n"))
    (goto-char (point-min))
    (search-forward "[[id:p][P]]")
    (let ((save-count 0))
      (cl-letf (((symbol-function 'skg--owned-repos)
                 (lambda () '("public")))
                ((symbol-function 'skg-request-save-buffer)
                 (lambda () (setq save-count (1+ save-count)))))
        (skg-replace-link-with-content))
      (should (= save-count 0))
      (should
       (equal
        (buffer-string)
        (concat
         "* (skg node (gnid r) (skgRepos (nodeRepo public))) R\n"
         "** (skg node (gnid p) writeProtected (viewRequests editableView)) P\n"
         "** (skg node (gnid s) (skgRepos (nodeRepo public))) sibling\n"))))))

(ert-deftest test-skg-replace-link-with-content-warns-for-existing-node ()
  "Test replacing an existing node warns because it might leave an orphan graphnode."
  (with-temp-buffer
    (org-mode)
    (insert
     (concat
      "* (skg node (gnid r) (skgRepos (nodeRepo public))) R\n"
      "** (skg node (gnid old) (skgRepos (nodeRepo public))) see [[id:p][P]]\n"))
    (goto-char (point-min))
    (forward-line 1)
    (let ((save-count 0)
          (messages nil))
      (cl-letf (((symbol-function 'skg--owned-repos)
                 (lambda () '("public")))
                ((symbol-function 'skg-request-save-buffer)
                 (lambda () (setq save-count (1+ save-count))))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (push (apply #'format format-string args) messages))))
        (skg-replace-link-with-content))
      (should (= save-count 0))
      (should
       (member
        "Warning: replacing existing node old may have created an orphan graphnode"
        messages)))))

(ert-deftest test-skg-replace-link-with-content-rejects-multiple-links ()
  "Test replacement requires exactly one link in title plus body."
  (with-temp-buffer
    (org-mode)
    (insert
     (concat
      "* (skg node (gnid r) (skgRepos (nodeRepo public))) R\n"
      "** [[id:a][A]]\n"
      "[[id:b][B]]\n"))
    (goto-char (point-min))
    (forward-line 1)
    (let ((save-count 0))
      (cl-letf (((symbol-function 'skg--owned-repos)
                 (lambda () '("public")))
                ((symbol-function 'skg-request-save-buffer)
                 (lambda () (setq save-count (1+ save-count)))))
        (should-error (skg-replace-link-with-content)
                      :type 'user-error))
      (should (= save-count 0)))))

(ert-deftest test-skg-replace-link-with-content-counts-a-repeated-link ()
  "A link repeated counts each time it stands, and the link is checked
before the container: under a write-protected container, the refusal
is the link's. The Neovim twin is in
tests/nvim/command_families_spec.lua."
  (with-temp-buffer
    (org-mode)
    (insert
     (concat
      "* (skg node (gnid r) (skgRepos (nodeRepo public)) writeProtected) R\n"
      "** [[id:a]] and [[id:a]]\n"))
    (goto-char (point-min))
    (forward-line 1)
    (cl-letf (((symbol-function 'skg--owned-repos)
               (lambda () '("public")))
              ((symbol-function 'skg-request-save-buffer)
               (lambda () (error "Saved"))))
      (should (equal (cadr (should-error (skg-replace-link-with-content)
                                         :type 'user-error))
                     "Cannot replace link with content: expected exactly one link, found 2")))))

(ert-deftest test-skg-replace-link-with-content-rejects-non-id-link ()
  "Test replacement requires the single link to be an id link."
  (with-temp-buffer
    (org-mode)
    (insert
     (concat
      "* (skg node (gnid r) (skgRepos (nodeRepo public))) R\n"
      "** [[https://example.com][web]]\n"))
    (goto-char (point-min))
    (forward-line 1)
    (let ((save-count 0))
      (cl-letf (((symbol-function 'skg--owned-repos)
                 (lambda () '("public")))
                ((symbol-function 'skg-request-save-buffer)
                 (lambda () (setq save-count (1+ save-count)))))
        (should-error (skg-replace-link-with-content)
                      :type 'user-error))
      (should (= save-count 0)))))

(ert-deftest test-skg-replace-link-with-content-rejects-descendents ()
  "Test replacement requires a leaf node."
  (with-temp-buffer
    (org-mode)
    (insert
     (concat
      "* (skg node (gnid r) (skgRepos (nodeRepo public))) R\n"
      "** [[id:p][P]]\n"
      "*** child\n"))
    (goto-char (point-min))
    (forward-line 1)
    (let ((save-count 0))
      (cl-letf (((symbol-function 'skg--owned-repos)
                 (lambda () '("public")))
                ((symbol-function 'skg-request-save-buffer)
                 (lambda () (setq save-count (1+ save-count)))))
        (should-error (skg-replace-link-with-content)
                      :type 'user-error))
      (should (= save-count 0)))))

(ert-deftest test-skg-replace-link-with-content-rejects-write-protected-container ()
  "Test replacement requires a editable container."
  (with-temp-buffer
    (org-mode)
    (insert
     (concat
      "* (skg node (gnid r) (skgRepos (nodeRepo public)) writeProtected) R\n"
      "** [[id:p][P]]\n"))
    (goto-char (point-min))
    (forward-line 1)
    (let ((save-count 0))
      (cl-letf (((symbol-function 'skg--owned-repos)
                 (lambda () '("public")))
                ((symbol-function 'skg-request-save-buffer)
                 (lambda () (setq save-count (1+ save-count)))))
        (should-error (skg-replace-link-with-content)
                      :type 'user-error))
      (should (= save-count 0)))))

(provide 'test-skg-metadata)

;;; The diff view's restore requests

(ert-deftest test-skg-restore-keybindings ()
  "C-c s n and C-c s l are bound to the two restore commands."
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c s n"))
              'skg-restore-deleted-node))
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c s l"))
              'skg-restore-removed-membership)))

(defun test-skg--metadata-after (headlines command)
  "The metadata of the last of HEADLINES after COMMAND runs on it;
the command must not save, so the buffer is all there is. The
headlines before the last give it the place it stands in."
  (with-temp-buffer
    (org-mode)
    (insert headlines)
    (goto-char (point-max))
    (beginning-of-line)
    (funcall command)
    (skg--metadata-sexp-at-point-or-nil)))

(defun test-skg--refusal-of (headlines command)
  "The message with which COMMAND refuses the last of HEADLINES,
leaving the buffer as it was."
  (with-temp-buffer
    (org-mode)
    (insert headlines)
    (goto-char (point-max))
    (beginning-of-line)
    (let ((refusal (condition-case err (progn (funcall command) nil)
                     (user-error (cadr err)))))
      (should (equal (buffer-string) headlines))
      refusal)))

(ert-deftest test-skg-restore-deleted-node-marks-a-ghost ()
  "The request goes inside the ghost's form."
  (should (skg-sexp-subtree-p
           (test-skg--metadata-after
            "* (skg (vnid 0d) ghost (gnid g) (skgRepos (nodeRepo main)) (diff (node removed) (rel removed))) g"
            #'skg-restore-deleted-node)
           '(skg ghost (gnid g) (editRequest restoreNode)))))

(ert-deftest test-skg-restore-removed-membership-marks-a-removed-member ()
  "An editable removed member, under a node or a ghost,
and a write-protected folder member carrying '(rel removed)' all take
the request."
  (dolist (headline
           '("* (skg node (gnid r) (skgRepos (nodeRepo main))) r
** (skg (vnid 0c) node (gnid x) (skgRepos (nodeRepo main)) noClaim (diff (rel removed) (leaves 1 rel))) x"
             "* (skg ghost (gnid g) (skgRepos (nodeRepo main)) (diff (node removed))) g
** (skg (vnid 0c) node (gnid x) (skgRepos (nodeRepo main)) noClaim (diff (rel removed) (leaves 1 rel))) x"
             "* (skg node (gnid r) (skgRepos (nodeRepo main))) r
** (skg node (gnid c) (skgRepos (nodeRepo main))) c
*** (skg containerFolder) containers
**** (skg (vnid 0o) node (gnid d) (skgRepos (nodeRepo main)) noClaim writeProtected (diff (rel removed) (properties changed) (leaves 1 rel all))) d"))
    (should (skg-sexp-subtree-p
             (test-skg--metadata-after
              headline #'skg-restore-removed-membership)
             '(skg node (editRequest restoreRel))))))

(ert-deftest test-skg-edit-request-commands-keep-the-processed-request ()
  "The merge and restore commands replace the edit request in
'(editRequest ...)' and keep the processed request pending there."
  (should (equal (test-skg--metadata-after
                  "* (skg node (gnid a) (skgRepos (nodeRepo main)) (editRequest delete (processed node)) (diff (node added) (leaves 1 node))) a"
                  (lambda () (skg-request-merge "b")))
                 '(skg node (gnid a) (skgRepos (nodeRepo main))
                       (editRequest (merge b) (processed node))
                       (diff (node added) (leaves 1 node)))))
  (should (equal (test-skg--metadata-after
                  "* (skg ghost (gnid g) (skgRepos (nodeRepo main)) (editRequest (unprocessed node)) (diff (node removed) (rel removed) (leaves 1 node) (processed node))) g"
                  #'skg-restore-deleted-node)
                 '(skg ghost (gnid g) (skgRepos (nodeRepo main))
                       (editRequest restoreNode (unprocessed node))
                       (diff (node removed) (rel removed) (leaves 1 node) (processed node)))))
  (should (equal (test-skg--metadata-after
                  "* (skg node (gnid r) (skgRepos (nodeRepo main))) r
** (skg node (gnid x) (skgRepos (nodeRepo main)) noClaim (editRequest (processed rel)) (view noWarrant) (diff (rel removed) (leaves 1 rel))) x"
                  #'skg-restore-removed-membership)
                 '(skg node (gnid x) (skgRepos (nodeRepo main)) noClaim
                       (editRequest restoreRel (processed rel))
                       (view noWarrant) (diff (rel removed) (leaves 1 rel))))))

(ert-deftest test-skg-restore-commands-refuse-the-wrong-kind ()
  "Each command refuses a headline of the wrong kind at once."
  (should (equal (test-skg--refusal-of
                  "* (skg ghost (gnid g) (skgRepos (nodeRepo main)) (diff (node removed) (rel removed))) g"
                  #'skg-restore-removed-membership)
                 "This node is deleted; restore it first (skg-restore-deleted-node)"))
  (dolist (headline
           '("* (skg node (gnid x) (skgRepos (nodeRepo main)) (diff (rel added))) x"
             "* (skg node (gnid x) (skgRepos (nodeRepo main))) x"
             ;; a root stands for no relationship
             "* (skg node (gnid d) (skgRepos (nodeRepo main)) noClaim writeProtected (diff (rel removed))) d"
             ;; a member is no removed member
             "* (skg node (gnid r) (skgRepos (nodeRepo main))) r
** (skg node (gnid x) (skgRepos (nodeRepo main)) (diff (rel removed))) x"
             ;; a node of the containerward chain
             "* (skg node (gnid r) (skgRepos (nodeRepo main))) r
** (skg containerFolder) containers
*** (skg node (gnid c) (skgRepos (nodeRepo main)) writeProtected) c
**** (skg node (gnid d) (skgRepos (nodeRepo main)) noClaim writeProtected (diff (rel removed))) d"
             ;; a node of the chain under another folder's member
             "* (skg node (gnid r) (skgRepos (nodeRepo main))) r
** (skg hiderFolder) hiders
*** (skg node (gnid s) (skgRepos (nodeRepo main)) writeProtected) s
**** (skg node (gnid d) (skgRepos (nodeRepo main)) noClaim writeProtected (diff (rel removed))) d"))
    (should (equal (test-skg--refusal-of
                    headline #'skg-restore-removed-membership)
                   "Only a removed membership can be restored")))
  (dolist (headline
           '("* (skg node (gnid x) (skgRepos (nodeRepo main)) (diff (rel removed))) x"
             "* (skg unknown (gnid u))"
             "* (skg tombstone)"))
    (should (equal (test-skg--refusal-of headline #'skg-restore-deleted-node)
                   "Only a node deleted since HEAD can be restored; restoreNode belongs on a ghost (skg-restore-deleted-node)"))))

(defun test-skg--with-metadata-editor-on (headline body-fn)
  "Open the metadata editor on HEADLINE, the only line of an org
buffer, and call BODY-FN in the edit buffer with the source buffer.
Kills both buffers after."
  (let ((source (generate-new-buffer " *source*")))
    (unwind-protect
        (progn
          (with-current-buffer source
            (insert headline "\n")
            (org-mode)
            (goto-char (point-min))
            (skg-view-metadata))
          (with-current-buffer
              (cl-find-if (lambda (buffer)
                            (eq (buffer-local-value
                                 'skg-sexp-edit--source-buffer buffer)
                                source))
                          (buffer-list))
            (funcall body-fn source)))
      (dolist (buffer (buffer-list))
        (when (eq (buffer-local-value 'skg-sexp-edit--source-buffer buffer)
                  source)
          (kill-buffer buffer)))
      (kill-buffer source))))

(defun test-skg--cycle-values-of-shown-field (field)
  "The cycle values of FIELD in the current edit buffer, which must
show FIELD."
  (goto-char (point-min))
  (should (re-search-forward (concat "^\\*+ " field "$") nil t))
  (skg-sexp-edit--cycle-values-for-field field))

(ert-deftest test-skg-metadata-editor-offers-each-kind-its-fields ()
  "The metadata editor, opened on each kind of headline, shows the
fields 'shared/metadata-fields.json' gives that kind, each at its
default when absent; cycles each through the values the headline may
take (a write-protected node is offered no delete, merge or flag, a
removed member restoreRel, a ghost restoreNode); shows
no field on a kind that has none; and saves an untouched view
unchanged."
  (require 'skg-sexpr-edit)
  (let ((view-requests '("none (default)" "editableView"
                         "writeProtectedView" "writeProtectedSubtreeView"
                         "follow" "flags" "folder"))
        (atom-values '("false (default)" "true")))
    (dolist (case
             `(("* (skg node (gnid x) (skgRepos (nodeRepo main))) x"
                ("writeProtected" . ,atom-values)
                ("noClaim" . ,atom-values)
                ("editRequest" . ("none (default)" "delete" "merge"
                                  "relRepo" "flag" "stripAttribution"))
                ("viewRequests" . ,view-requests))
               ("* (skg node (gnid x) (skgRepos (nodeRepo main)) writeProtected) x"
                ("editRequest" . ("none (default)" "relRepo"))
                ("writeProtected" . ("true" "editableView")))
               ("* (skg node (gnid x) (skgRepos (nodeRepo main)) noClaim (diff (rel removed))) x"
                ("editRequest" . ("none (default)" "delete" "merge"
                                  "relRepo" "flag" "stripAttribution" "restoreRel")))
               ("* (skg ghost (gnid g) (skgRepos (nodeRepo main)) (diff (node removed))) g"
                ("editRequest" . ("none (default)" "restoreNode")))
               ("* (skg unknown (gnid u))"
                ("editRequest" . ("none (default)" "relRepo")))
               ("* (skg alias) an alias"
                ("editRequest" . ("none (default)" "relRepo")))
               ("* (skg tombstone)")
               ("* (skg followsFolder)")
               ("* (skg (flag noSearchMatching)) no search matching")))
      (test-skg--with-metadata-editor-on
       (car case)
       (lambda (source)
         (dolist (field (cdr case))
           (should (equal (test-skg--cycle-values-of-shown-field (car field))
                          (cdr field))))
         (unless (cdr case)
           (goto-char (point-min))
           (should-not (re-search-forward
                        "^\\*+ \\(editRequest\\|viewRequests\\|writeProtected\\|noClaim\\)$"
                        nil t)))
         (skg-sexp-edit--apply)
         (should (equal (with-current-buffer source
                          (string-trim (buffer-string)))
                        (car case))))))))

(ert-deftest test-skg-metadata-editor-cycles-and-saves-values-with-arguments ()
  "Cycling to a value that takes arguments prompts for each and saves
the value as a list; an untouched default is stripped on every kind."
  (require 'skg-sexpr-edit)
  (dolist (case
           '(("* (skg alias) an alias" ("editRequest") 1
              "* (skg alias (editRequest (relRepo r))) an alias")
             ("* (skg unknown (gnid u))" ("editRequest") 1
              "* (skg unknown (gnid u) (editRequest (relRepo r)))")
             ("* (skg ghost (gnid g) (skgRepos (nodeRepo main))) g" ("editRequest") 1
              "* (skg ghost (gnid g) (skgRepos (nodeRepo main)) (editRequest restoreNode)) g")
             ("* (skg node (gnid x) (skgRepos (nodeRepo main))) x" ("viewRequests") 6
              "* (skg node (gnid x) (skgRepos (nodeRepo main)) (viewRequests (folder containers))) x")
             ("* (skg node (gnid x) (skgRepos (nodeRepo main))) x" ("editRequest") 4
              "* (skg node (gnid x) (skgRepos (nodeRepo main)) (editRequest (flag noSearchMatching true))) x")))
    (test-skg--with-metadata-editor-on
     (car case)
     (lambda (source)
       (goto-char (point-min))
       (re-search-forward (concat "^\\*+ " (car (nth 1 case)) "$"))
       (forward-line 1)
       (let ((answers '("containers" "noSearchMatching" "true")))
         (cl-letf (((symbol-function 'skg--repo-names)
                    (lambda () '("r" "main")))
                   ((symbol-function 'read-string)
                    (lambda (&rest _) "[[id:m][a target]]"))
                   ((symbol-function 'completing-read)
                    (lambda (_prompt collection &rest _)
                      (if (member "r" collection) "r"
                        (let ((answer (cl-find-if
                                       (lambda (a) (member a collection))
                                       answers)))
                          (setq answers (remove answer answers))
                          answer)))))
           (dotimes (_ (nth 2 case))
             (skg-sexp-edit-cycle-right))))
       (skg-sexp-edit--apply)
       (should (equal (with-current-buffer source
                        (string-trim (buffer-string)))
                      (nth 3 case)))))))

(ert-deftest test-skg-edit-metadata-at-point-places-new-parts-by-rank ()
  "A part the edit adds lands where the server writes it
\(`skg--metadata-with-part-at-its-rank'): a focus or fold atom before
the kind atom, '(viewRequests ...)' before the derived facts. A part
the headline had keeps its place."
  (cl-flet ((edit (line edits)
              (with-temp-buffer
                (org-mode)
                (insert line "\n")
                (goto-char (point-min))
                (skg-edit-metadata-at-point edits)
                (car (split-string (buffer-string) "\n" t)))))
    (should (equal (edit "* (skg (vnid 1) node (gnid k) (view cycle) (diff (node added))) k"
                         '(skg focused (viewRequests editableView)))
                   "* (skg (vnid 1) focused node (gnid k) (viewRequests editableView) (view cycle) (diff (node added))) k"))
    (should (equal (edit "* (skg node (gnid k) (viewRequests editableView) (view cycle)) k"
                         '(skg (viewRequests definitiveView)))
                   "* (skg node (gnid k) (viewRequests editableView definitiveView) (view cycle)) k"))
    (should (equal (edit "* (skg node (gnid k) (editRequest delete) (diff (node added))) k"
                         '(skg noClaim))
                   "* (skg node (gnid k) noClaim (editRequest delete) (diff (node added))) k"))))

(ert-deftest test-skg-write-edit-request-places-it-as-the-server-does ()
  "An edit request goes first in the headline's '(editRequest ...)',
before its processed request, and a new '(editRequest ...)' stands
where the server writes one: before the view requests and the derived
facts."
  (cl-flet ((write (line request &optional kind)
              (with-temp-buffer
                (org-mode)
                (insert line "\n")
                (goto-char (point-min))
                (skg--write-edit-request request kind)
                (car (split-string (buffer-string) "\n" t)))))
    (should (equal (write "* (skg node (gnid k) (viewRequests editableView) (view cycle) (diff (node added))) k"
                          'delete)
                   "* (skg node (gnid k) (editRequest delete) (viewRequests editableView) (view cycle) (diff (node added))) k"))
    (should (equal (write "* (skg node (gnid k) (editRequest (processed node)) (view cycle)) k"
                          '(merge j))
                   "* (skg node (gnid k) (editRequest (merge j) (processed node)) (view cycle)) k"))
    (should (equal (write "* (skg node (gnid k) (editRequest (merge j) (processed node))) k"
                          nil)
                   "* (skg node (gnid k) (editRequest (processed node))) k"))
    (should (equal (write "* k" 'delete 'node)
                   "* (skg node (editRequest delete)) k"))))

(ert-deftest test-skg-metadata-a-title-opening-with-skg-is-no-metadata ()
  "Metadata opens with '(skg' and then a space or ')'
\(`skg--metadata-opening-regexp'), so a title such as '(skgrepos are
cool)' is read as a title by the splitter, the reader and the writers,
which put metadata before it."
  (should (equal (skg-split-as-stars-metadata-title
                  "* (skgrepos are cool) title")
                 '("* " "" "(skgrepos are cool) title")))
  (should (equal (skg-extract-top-headline-title
                  "* (skgrepos are cool) title\nbody")
                 "(skgrepos are cool) title"))
  (with-temp-buffer
    (insert "* (skgrepos are cool) title")
    (org-mode)
    (goto-char (point-min))
    (should-not (skg--metadata-sexp-at-point-or-nil))
    (should (skg--headline-metadata-empty-p))
    (skg--write-edit-request 'delete 'node)
    (should (equal (buffer-string)
                   "* (skg node (editRequest delete)) (skgrepos are cool) title"))
    (should (equal (skg--metadata-sexp-at-point-or-nil)
                   '(skg node (editRequest delete)))))
  (with-temp-buffer
    (insert "* (skgrepos are cool) title")
    (org-mode)
    (goto-char (point-min))
    (skg-edit-metadata-at-point '(skg node))
    (should (equal (buffer-string)
                   "* (skg node) (skgrepos are cool) title"))))

(ert-deftest test-skg-metadata-editor-cycle-a-blank-answer-changes-nothing-more ()
  "In the metadata editor's cycle, a blank answer to an argument's
prompt leaves the value without arguments
\(`skg-sexp-edit--read-arguments'), and a blank 'Repo:' leaves the
nodeRepo as it was, as in Neovim."
  (let ((answers (list " a " "  " "c")))
    (cl-letf (((symbol-function 'skg-sexp-edit--read-argument)
               (lambda (&rest _) (pop answers))))
      (should-not (skg-sexp-edit--read-arguments "merge" '(1 2 3)))))
  (cl-letf (((symbol-function 'skg-sexp-edit--read-argument)
             (lambda (&rest _) " x ")))
    (should (equal (skg-sexp-edit--read-arguments "merge" '(1 2))
                   '("x" "x"))))
  (with-temp-buffer
    (org-mode)
    (insert "* nodeRepo\n** main")
    (cl-letf (((symbol-function 'skg--owned-repos) (lambda () nil))
              ((symbol-function 'read-string) (lambda (&rest _) "  ")))
      (skg-sexp-edit-cycle-right))
    (should (equal (buffer-string) "* nodeRepo\n** main"))
    (cl-letf (((symbol-function 'skg--owned-repos) (lambda () nil))
              ((symbol-function 'read-string) (lambda (&rest _) " other ")))
      (skg-sexp-edit-cycle-right))
    (should (equal (buffer-string) "* nodeRepo\n** other"))))

(ert-deftest test-skg-metadata-editor-cycle-keeps-a-todo-keyword-and-tags ()
  "S-left/S-right in the metadata editor read a value without the TODO
keyword or tags typed on its headline, and keep them. The Neovim twin
is in tests/nvim/metadata_spec.lua."
  (with-temp-buffer
    (org-mode)
    (insert "* nodeRepo\n** TODO main  :tag:")
    (let ((org-auto-align-tags nil)
          (skg-sexp-edit--kind nil))
      (cl-letf (((symbol-function 'skg--owned-repos)
                 (lambda () '("main" "other"))))
        (skg-sexp-edit-cycle-right)))
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   "* nodeRepo\n** TODO other  :tag:"))))

(ert-deftest test-skg-org-todo-keeps-the-metadata ()
  "Org's TODO commands write the keyword after a headline's metadata,
which the advice on org-todo keeps. The Neovim twin is
tests/nvim/todo_cycle_spec.lua."
  (with-temp-buffer
    (org-mode)
    (insert "* (skg node (gnid a)) a title  :tag:")
    (goto-char (point-min))
    (let ((org-auto-align-tags nil))
      (org-todo 'right)
      (should (equal (buffer-string)
                     "* (skg node (gnid a)) TODO a title  :tag:"))
      (org-todo 'right)
      (org-todo 'right))
    (should (equal (buffer-string) "* (skg node (gnid a)) a title  :tag:"))))

(ert-deftest test-skg-org-todo-from-a-body-line-keeps-the-metadata ()
  "From a body line, org-todo cycles the headline above, whose metadata
the advice on org-todo keeps after the stars; point stays in the body."
  (with-temp-buffer
    (org-mode)
    (insert "* (skg node (gnid a)) a title\nbody line\n")
    (goto-char (point-min))
    (forward-line 1)
    (forward-char 4)
    (org-todo 'right)
    (should (equal (buffer-string)
                   "* (skg node (gnid a)) TODO a title\nbody line\n"))
    (should (looking-at-p " line"))
    (org-todo 'right)
    (org-todo 'right)
    (should (equal (buffer-string)
                   "* (skg node (gnid a)) a title\nbody line\n"))))

(ert-deftest test-skg-org-todo-past-a-keyword-upcases-nothing-above ()
  "Cycling a headline past a TODO keyword, with the heralds on, leaves
the text above it as it was. org-todo replaces the old keyword with
`replace-match', which gives the new text the case of the old, all
capitals, between the match's start and point; the heralds' function
of `after-change-functions' used to change the match data under it,
so that everything from the buffer's start to the keyword was
upcased. From no keyword there was nothing to see: the old text has
no capitals."
  (require 'heralds-minor-mode)
  (with-temp-buffer
    (org-mode)
    (insert "* (skg node (gnid a)) parent Title\nbody Line\n"
            "** (skg node (gnid b)) child Title\nchild body\n")
    (heralds-minor-mode 1)
    (goto-char (point-min))
    (forward-line 2)
    (let ((org-auto-align-tags nil))
      (org-todo 'right)
      (should (equal (buffer-string)
                     (concat "* (skg node (gnid a)) parent Title\nbody Line\n"
                             "** (skg node (gnid b)) TODO child Title\nchild body\n")))
      (org-todo 'right)
      (should (equal (buffer-string)
                     (concat "* (skg node (gnid a)) parent Title\nbody Line\n"
                             "** (skg node (gnid b)) DONE child Title\nchild body\n")))
      (org-todo 'left)
      (should (equal (buffer-string)
                     (concat "* (skg node (gnid a)) parent Title\nbody Line\n"
                             "** (skg node (gnid b)) TODO child Title\nchild body\n"))))))

(ert-deftest test-skg-metadata-a-line-of-bare-stars-is-no-headline ()
  "A headline is stars and then a space or a tab
\(`skg--headline-level-on-line'), as for `org-at-heading-p', in
Neovim and in the server's parse."
  (with-temp-buffer
    (insert "** two\n***\n***\tthree")
    (goto-char (point-min))
    (should (equal (skg--headline-level-on-line) 2))
    (forward-line 1)
    (should-not (skg--headline-level-on-line))
    (should (equal (skg--ancestor-headline-starts-on-line 1) '(nil)))
    (forward-line 1)
    (should (equal (skg--headline-level-on-line) 3))
    (should (equal (skg--ancestor-headline-starts-on-line 1) '(1)))))

(ert-deftest test-skg-metadata-a-rewrite-keeps-a-numeric-looking-vnid ()
  "A viewnode ID such as 01 or 1e5 survives a rewrite as written: Lisp's
reader alone would make them the numbers 1 and 100000.0, and the server,
comparing viewnode IDs as text, would take them for other viewnodes."
  (dolist (vnid '("01" "1e5" "0c" "99"))
    (with-temp-buffer
      (org-mode)
      (insert (format "* (skg (vnid %s) node (gnid a)) title" vnid))
      (goto-char (point-min))
      (should (equal (skg--metadata-vnid (skg--metadata-sexp-at-point-or-nil))
                     vnid))
      (skg--rewrite-metadata-at-point
       (lambda (sexp) (skg--metadata-with-part-at-its-rank sexp 'writeProtected)))
      (should (equal (buffer-substring-no-properties (point-min) (point-max))
                     (format "* (skg (vnid %s) node (gnid a) writeProtected) title"
                             vnid))))))
