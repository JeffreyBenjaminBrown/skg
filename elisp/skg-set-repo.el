;;; skg-set-repo.el --- Move a node to another skgrepo  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Move a node to another skgrepo, its home: 'skg-set-repo' (C-c s s)
;;; prompts for the new skgrepo of the node at point, and
;;; 'skg-set-repo-recursive' (C-c s S; or 'skg-set-repo' with a prefix
;;; argument) also moves each member descendant that shared its old
;;; one. Neither saves; each marks the moved headline a home skgrepo
;;; boundary, so its herald shows the pending move. On a headline
;;; without metadata, 'skg-set-repo' writes a node's minimal metadata
;;; instead ('skg--populate-minimal-node-metadata', which
;;; 'skg-sexpr-edit.el' also uses). 'skg--change-repo-at-point' is the
;;; one edit every move makes (the save's fork confirmation,
;;; 'skg-request-save/skg-save-confirmations.el', uses it too). The
;;; prompts are 'skg-picker.el's; reading and editing the metadata is
;;; 'skg-metadata.el's; the relRepo gestures are
;;; 'skg-request-relRepo-info.el's. Its Neovim twin is
;;; 'nvim/lua/skg/set_repo.lua'.
;;;
;;; Code:

(require 'org)
(require 'seq)
(require 'skg-metadata)
(require 'skg-picker)

(defun skg--populate-minimal-node-metadata ()
  "Write minimal occurrence metadata onto the metadata-less headline at point.
Prompts for an owned repo (no prompt when only one repo is owned)
and inserts (skg node (skgRepos (nodeRepo REPO))).  Returns the chosen repo.
Reuses `skg-edit-metadata-at-point', which formats and spaces the sexp
correctly relative to the existing title."
  (let (( skgrepo (skg--prompt-for-owned-repo) ))
    (skg-edit-metadata-at-point
     `(skg node (skgRepos (nodeRepo ,(intern skgrepo)))))
    skgrepo))

(defun skg-set-repo (&optional recursive)
  "Prompt for and change the repo of the node at point.
Starts with the current repo as minibuffer text.  S-left/S-right cycle
through owned repos, C-? displays all configured repos and
their paths, and typed repo names are accepted directly.
With a prefix argument RECURSIVE, changes every true content
descendent whose repo matches the repo at point.
Only member descendents (no noClaim atom) are traversed.
On a headline that has no metadata yet, instead populates it minimally
via `skg--populate-minimal-node-metadata' (RECURSIVE is then moot).

What the move strands, the save decides: relationships it would leave
at their old, more private repos come back for review before anything
is written (see `skg--strandeds-confirmation-handler'), and those it would
leave more public than a node's new home are raised automatically.

Write-protected occurrences are not changed -- the save would refuse
their repo edits -- and produce a loud warning, with the
full ID list in *Messages*.

Does not save; call `skg-request-save-buffer' afterward."
  (interactive "P")
  (if (skg--headline-metadata-empty-p)
      (skg--populate-minimal-node-metadata)
    (skg--require-occurrence-at-point "move to another skgrepo")
    (let* ((current-skgrepo (skg--current-node-repo))
           (new-skgrepo (string-trim
                        (skg--prompt-for-repo-change current-skgrepo))))
      (unless (string-empty-p new-skgrepo)
        (skg--validate-repo-name new-skgrepo)
        (if (string= current-skgrepo new-skgrepo)
            (message "Repo unchanged: %s" current-skgrepo)
          (skg--change-repo-and-report
           current-skgrepo new-skgrepo recursive))))))

(defun skg-set-repo-recursive ()
  "Prompt for and recursively change the repo of the node at point.
This is the recursive form of `skg-set-repo': it changes every
content-descendent whose repo matches the repo at point.
Only member descendents (no noClaim atom) are traversed.
Does not save; call `skg-request-save-buffer' afterward."
  (interactive)
  (skg-set-repo t))

(defun skg--change-repo-and-report (old-skgrepo new-skgrepo recursive)
  "The body of `skg-set-repo' once a real move is requested: retarget
the repos (skipping write-protected occurrences) and report -- loudly,
when write-protected occurrences were skipped."
  (let* ((change-result (if recursive
                            (skg--change-repo-recursive old-skgrepo
                                                          new-skgrepo)
                          (skg--change-repo-at-point-unless-write-protected
                           new-skgrepo)))
         (changed-count (car change-result))
         (write-protected-gnids (cdr change-result)))
    (dolist (gnid write-protected-gnids)
      (message "skg-set-repo: write-protected occurrence not changed (the save would refuse its edit): %s"
               gnid))
    (message "%s"
             (concat
              (format "Repo changed from %s to %s on %d node%s. Save to apply."
                      old-skgrepo new-skgrepo changed-count
                      (if (= changed-count 1) "" "s"))
              (when write-protected-gnids
                (format "  WARNING: %d write-protected node%s not changed -- the save would refuse their edits. See *Messages* for the ID list."
                        (length write-protected-gnids)
                        (if (= (length write-protected-gnids) 1) "" "s")))))))

(defun skg--change-repo-at-point-unless-write-protected (new-skgrepo)
  "Set the repo at point to NEW-SKGREPO, unless the occurrence is
write-protected -- the save would refuse that edit. Returns
(CHANGED-COUNT . WRITE-PROTECTED-IDS), matching `skg--change-repo-recursive'."
  (let ((meta (skg--metadata-sexp-at-point-or-nil)))
    (if (skg--node-write-protected-p meta)
        (cons 0 (list (or (skg--node-id meta) "(no id)")))
      (cons (skg--change-repo-at-point new-skgrepo) nil))))

(defun skg--validate-repo-name (skgrepo)
  "Signal an error if SKGREPO cannot be represented in skg metadata."
  (when (string-match-p "[[:space:]]" skgrepo)
    (user-error "Repo names cannot contain whitespace")))

(defun skg--change-repo-recursive (old-skgrepo new-skgrepo)
  "Change OLD-SKGREPO to NEW-SKGREPO in this content subtree.
Returns (CHANGED-COUNT . WRITE-PROTECTED-IDS).  The root node is inclusive;
only member descendents (no noClaim atom) are traversed.
A write-protected occurrence is not edited -- the save would refuse
its repo edit -- and its ID is
collected into WRITE-PROTECTED-IDS instead, for the caller to warn about,
unless the walk also changed that ID's editable occurrence: that one
carries the move, and the rerender after the save shows it everywhere.
Its viewdescendants are still traversed: they are self-writers, so
their repo edits take effect even under a write-protected parent."
  (let* ((changed-count 0)
         (changed-gnids '())
         (write-protected-gnids '()))
    (skg--do-at-recursive-repo-move-occurrences
     old-skgrepo
     (lambda ()
       (let ((meta (skg--metadata-sexp-at-point-or-nil)))
         (if (skg--node-write-protected-p meta)
             (push (or (skg--node-id meta) "(no id)")
                   write-protected-gnids)
           (push (skg--node-id meta) changed-gnids)
           (setq changed-count
                 (+ changed-count
                    (skg--change-repo-at-point new-skgrepo)))))))
    (cons changed-count
          (nreverse (seq-remove
                     (lambda (gnid) (member gnid changed-gnids))
                     write-protected-gnids)))))

(defun skg--do-at-recursive-repo-move-occurrences (old-skgrepo fn)
  "Call FN, with point on each headline a recursive repo move from
the headline at point covers: that root, and every viewdescendant
reached through member occurrences whose repo is
OLD-SKGREPO. Restores point afterward."
  (save-excursion
    (let ((start-level (org-outline-level)))
      (funcall fn) ;; the root
      (outline-next-heading)
      (while (and (not (eobp))
                  (> (org-outline-level) start-level))
        (let ((metadata-sexp (skg--metadata-sexp-at-point-or-nil)))
          (if (not (and (skg--occurrence-sexp-p metadata-sexp)
                        (skg--claims-membership-p metadata-sexp)))
              (skg--goto-next-headline-after-subtree)
            (when (equal (skg--node-repo metadata-sexp) old-skgrepo)
              (save-excursion (funcall fn)))
            (outline-next-heading)))))))

(defun skg--change-repo-at-point (new-skgrepo)
  "Set the repo at point to NEW-SKGREPO, and mark the headline a home
skgrepo boundary ('(view repoBoundary)'), so that until the save its
herald shows the pending move as \"⌂:NEW\". The server skips '(view
...)' when it reads a buffer, and the save redraws the headline with
the boundary it computes. Returns 1 if the current line was edited."
  (skg-edit-metadata-at-point
   `(skg (skgRepos)
         (skgRepos (ENSURE (nodeRepo ,(intern new-skgrepo))))
         (view)
         (view (ENSURE repoBoundary))))
  1)

(provide 'skg-set-repo)
