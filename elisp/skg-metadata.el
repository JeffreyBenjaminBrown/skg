;;; skg-metadata.el --- Read and edit a headline's (skg ...) metadata  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Read and edit the '(skg ...)' metadata a view's headline carries
;;; after its stars, and the commands that are only such an edit, each
;;; asking the next save to do something, none saving: 'skg-delete'
;;; (C-c <backspace>; with a prefix argument 'skg-delete-recursive'),
;;; 'skg-strip-attribution', 'skg-detach' (C-c s t) and 'skg-attach'
;;; (C-c s a), 'skg-set-repo' (C-c s s) and 'skg-set-repo-recursive'
;;; (C-c s S), and 'skg-set-merge-request' (C-c s m). Also
;;; 'skg-view-without-metadata' (C-c v w: the region, metadata
;;; stripped, in a new buffer), 'skg-beginning-of-line' (C-a: line
;;; start or title start), and 'skg--around-org-todo', advice that
;;; lets 'org-todo' cycle a headline that carries metadata.
;;;
;;; For code: 'skg-split-as-stars-metadata-title' and
;;; 'skg--metadata-sexp-at-point-or-nil' read a headline's metadata;
;;; 'skg-edit-metadata-at-point' merges an edit
;;; ('skg-sexpr-dsl-for-edits.el') into it, each part it adds landing
;;; where the server writes it; 'skg--write-edit-request' sets its edit
;;; request, and 'skg--metadata-with-processed-request' its processed
;;; request (for 'skg-processed.el'); 'skg--pending-detachment-p' tells
;;; the heralds a 'noClaim' child leaves its parent's list at the next
;;; save; 'skg-strip-fork-requests-in-buffer' serves the save's fork
;;; confirmation.
;;;
;;; Elsewhere: reading the '(diff ...)' change facts is
;;; 'skg-change-facts.el's; the diff view's restore requests
;;; ('skg-restore-deleted-node', 'skg-restore-removed-membership') are
;;; 'skg-restore-requests.el's; the relRepo gestures ('skg-set-relRepo',
;;; 'skg-set-relRepo-recursive') are 'skg-request-relRepo-info.el's.
;;; Marking a change processed is 'skg-processed.el's; editing the
;;; metadata as an org tree ('skg-view-metadata') is
;;; 'skg-sexpr-edit.el's; drawing it as heralds is
;;; 'heralds-minor-mode.el's.
;;;
;;; PITFALL: rewrite a headline line only through
;;; 'skg-replace-current-line', which runs inside
;;; 'org-fold-core-ignore-fragility-checks'; a raw edit of a folded
;;; headline line can corrupt the fold below it ('elisp/PITFALLs.org',
;;; "Programmatic metadata edits must be performed ignoring fragility
;;; checks").
;;;
;;; Code:

(require 'org)
(require 'org-fold-core)
(require 'seq)
(require 'skg-config)
(require 'skg-picker)
(require 'skg-metadata-fields)
(require 'skg-sexpr-search)
(require 'skg-shared)

(defun skg-delete (&optional recursive)
  "Mark the headline at point for deletion.
With a prefix argument RECURSIVE, also mark every occurrence
viewdescendant (equivalent to `skg-delete-recursive').
Edits the metadata to include `delete` in the `editRequest` section.
Does not save; call `skg-request-save-buffer' afterward."
  (interactive "P")
  (if recursive
      (skg-delete-recursive)
    (skg--write-edit-request 'delete 'node)
    (forward-line)
    (message "This change will only be applied when you save the buffer.")))

(defun skg-delete-recursive ()
  "Mark the headline at point, and every occurrence viewdescendant of it,
for deletion. Descendent headlines that are not occurrences (ghosts,
unknown viewnodes, aliasFolder, id-folder, etc.) are skipped. Does not save;
call `skg-request-save-buffer' afterward."
  (interactive)
  (unless (org-at-heading-p)
    (user-error "Not on a headline"))
  (save-excursion
    (let ((start-level (org-outline-level)))
      (skg--write-edit-request 'delete 'node) ;; mark this one
      (outline-next-heading)
      (while (and (not (eobp))
                  (> (org-outline-level) start-level))
        (when (skg--occurrence-sexp-p (skg--metadata-sexp-at-point-or-nil))
          (skg--write-edit-request 'delete 'node)) ;; mark a descendent
        (outline-next-heading))))
  (message "This change will only be applied when you save the buffer."))

(defun skg-strip-attribution ()
  "Ask the next save to remove the attribution of the node at point: the
record a fork keeps of the note it was forked from, which its herald
shows as \"⌂:<HOME/ORIGINAL>\" ('docs/forks.org', \"Attribution\").
Writes `stripAttribution' as the headline's edit request. Does not
save; call `skg-request-save-buffer' afterward."
  (interactive)
  (unless (org-at-heading-p)
    (user-error "Not on a headline"))
  (skg--write-edit-request 'stripAttribution 'node)
  (message "The attribution goes when you save the buffer."))

;;; Detach and attach
;;; Under a parent that reads claims, to detach a child is to write
;;; 'noClaim' on it, so that the next save takes it out of the
;;; parent's list; to attach it is to remove the atom, so that the
;;; next save puts it in ('docs/glossary.org', "claims membership").

(defun skg-detach ()
  "Write 'noClaim' on the headline at point, so that the next save
takes it out of its parent's list. Refuses a headline whose parent
reads no claims (`skg--reads-claims-p'), and one that claims
nothing already. Does not save; call `skg-request-save-buffer'
afterward."
  (interactive)
  (message "%s" (skg--set-claim nil)))

(defun skg-attach ()
  "Remove 'noClaim' from the headline at point, so that the next save
puts it in its parent's list, or, on a pending detachment
\(`skg--pending-detachment-p'), keeps it there. Refuses a headline whose parent reads
no claims (`skg--reads-claims-p'), and one that claims
membership already. Does not save; call `skg-request-save-buffer'
afterward."
  (interactive)
  (message "%s" (skg--set-claim t)))

(defun skg--set-claim (claims)
  "Make the headline at point claim membership of its parent's list
when CLAIMS is non-nil, else claim nothing, by removing or writing
'noClaim'. Returns the message saying what the next save will do, or
that nothing changed. Signals `user-error' off a headline, on a
headline whose kind cannot carry 'noClaim', and under a parent that
reads no claims."
  (unless (org-at-heading-p)
    (user-error "Not on a headline"))
  (let* ((verb (if claims "attach" "detach"))
         (metadata-sexp (skg--metadata-sexp-at-point-or-nil))
         (kind (skg-metadata-fields-kind-of-sexp (or metadata-sexp '(skg))))
         (ancestors (skg--ancestor-metadata-sexps-on-line 2)))
    (unless (member "noClaim" (skg-metadata-fields-field-names kind))
      (user-error "Cannot %s: a headline of this kind (%s) claims no membership"
                  verb (alist-get 'kind kind)))
    (unless (skg--reads-claims-p (nth 0 ancestors) (nth 1 ancestors))
      (user-error "Cannot %s: the parent reads no claims (it is write-protected, or no editable node), so no child claims membership of it"
                  verb))
    (cond ((eq claims (skg--claims-membership-p metadata-sexp))
           (if claims
               "This headline claims membership already; nothing to attach."
             "This headline claims nothing already; nothing to detach."))
          (claims
           (let ((pending (skg--pending-detachment-p
                           metadata-sexp (nth 0 ancestors) (nth 1 ancestors))))
             (skg-edit-metadata-at-point '(skg (DELETE noClaim)))
             (if pending
                 "Attached: the detachment is cancelled; the next save keeps this headline in its parent's list."
               "Attached: the next save puts this headline in its parent's list.")))
          (t
           (skg-edit-metadata-at-point
            (if metadata-sexp '(skg noClaim) '(skg node noClaim)))
           "Detached: the next save takes this headline out of its parent's list."))))

(defun skg-view-without-metadata ()
  "Copy the active region to a new org buffer, stripping skg metadata.
If there is no active region, do nothing."
  (interactive)
  (when (use-region-p)
    (let ((buffer (generate-new-buffer "*skg-without-metadata*"))
          (text
           (skg-strip-metadata-from-org-text
            (buffer-substring-no-properties
             (region-beginning)
             (region-end)))))
      (with-current-buffer buffer
        (insert text)
        (org-mode)
        (setq-local org-adapt-indentation nil)
        (set-buffer-modified-p nil)
        (goto-char (point-min)))
      (switch-to-buffer buffer))))

(defun skg-strip-metadata-from-org-text (org-text)
  "Return ORG-TEXT with all skg headline metadata removed."
  (with-temp-buffer
    (insert org-text)
    (goto-char (point-min))
    (while (not (eobp))
      (let* ((line-start (line-beginning-position))
             (line-end (line-end-position))
             (line-text
              (buffer-substring-no-properties line-start line-end))
             (parts (skg-split-as-stars-metadata-title line-text)))
        (when (and parts
                   (not (string-empty-p (nth 1 parts))))
          (delete-region line-start line-end)
          (insert (concat (nth 0 parts)
                          (nth 2 parts)))))
      (forward-line 1))
    (buffer-string)))

(defun skg--current-headline-metadata-sexp ()
  "Return the parsed skg metadata sexp for the headline at point."
  (unless (org-at-heading-p)
    (user-error "Not on a headline"))
  (or (skg--metadata-sexp-at-point-or-nil)
      (user-error "Headline has no skg metadata")))

(defun skg--current-node-repo ()
  "Return the repo string for the occurrence headline at point."
  (or (skg--node-repo (skg--current-headline-metadata-sexp))
      (user-error "Node has no repo")))

(defun skg--headline-metadata-empty-p ()
  "Return non-nil if the headline at point has no skg metadata."
  (let* (( headline (skg-get-current-headline-text) )
         ( split (skg-split-as-stars-metadata-title headline) ))
    (or (null split)
        (string-empty-p (cadr split)))))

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

(defun skg--node-edit-request-p (metadata-sexp)
  "Whether METADATA-SEXP is an occurrence's that already holds an edit
request (delete, merge or a flag): its '(editRequest ...)' holds a
part that is neither a relRepo request nor a processed request. Every
command that asks whether a headline holds an edit request asks this."
  (let ((values (and (skg--occurrence-sexp-p metadata-sexp)
                     (skg-sexp-cdr-at-path metadata-sexp '(skg editRequest)))))
    (seq-some (lambda (part)
                (not (or (eq (car-safe part) 'relRepo)
                         (skg--processed-request-p part))))
              values)))

(defun skg-set-merge-request (acquiree-id-or-link)
  "Prompt for ACQUIREE-ID-OR-LINK and mark the node at point to merge it.
The command is run from the acquirer.  The prompt accepts either a
bare ID or an org id link like [[id:ID][label]].
Does not save; call `skg-request-save-buffer' afterward."
  (interactive
   (list (skg--read-id-or-link "Acquiree ID or link: ")))
  (let ((acquiree-gnid (skg-metadata-fields--extract-id-from-text
                        acquiree-id-or-link)))
    (when (string-empty-p acquiree-gnid)
      (user-error "Acquiree ID cannot be empty"))
    (skg--write-edit-request `(merge ,(intern acquiree-gnid)) 'node)
    (message "Merge request set for acquiree %s. Save to apply."
             acquiree-gnid)))

;;; Folders and removed relationships, which the diff view's
;;; restore requests ('skg-restore-requests.el') and change facts
;;; ('skg-change-facts.el') read, as do the heralds and the pending
;;; detachment below.

(defun skg--relationship-removed-p (metadata-sexp)
  "Non-nil when METADATA-SEXP's '(diff ...)' says its relationship was
removed, by a '(rel removed)'."
  (equal (skg-sexp-cdr-at-path metadata-sexp '(skg diff rel))
         '(removed)))

(defconst skg--property-folder-atoms
  '(aliasFolder idFolder flagsFolder)
  "The atoms of the property folders, whose members are a node's
aliases, IDs and flags. Every other folder is a partner folder.")

(defun skg--partner-folder-atom (metadata-sexp)
  "The partner folder's atom if METADATA-SEXP is a partner folder's
\(`skg--folder-atom', but for the property folders), else nil."
  (let ((folder (skg--folder-atom metadata-sexp)))
    (and folder
         (not (memq folder skg--property-folder-atoms))
         folder)))

(defun skg--folder-atom (metadata-sexp)
  "The folder's atom if METADATA-SEXP is a folder's (a kind 'folder'
in 'shared/metadata-fields.json'), else nil."
  (and (consp metadata-sexp)
       (seq-some (lambda (item)
                   (and (symbolp item)
                        (equal (alist-get 'kind (skg-shared-metadata-kind
                                                 (symbol-name item)))
                               "folder")
                        item))
                 (cdr metadata-sexp))))


;;; A pending detachment
;;; A child the user marked 'noClaim' under an editable parent stays
;;; in the buffer but leaves the parent's list at the next save. Until
;;; then it is warranted and claims nothing, which no part of its own
;;; metadata says, so the heralds ask here and render it as a request.

(defun skg--pending-detachment-p (metadata-sexp parent-sexp grandparent-sexp)
  "Non-nil when METADATA-SEXP, under a parent with PARENT-SEXP whose own
parent has GRANDPARENT-SEXP, is a pending detachment: it carries
'noClaim', the graph warrants it, and its parent is editable. In a
forks folder, where a forker the viewparent does not fork claims
nothing too, it must also be a note the viewparent still forks
\(`skg--forked-by-its-folders-viewparent-p'): a detached forkee or
mutual."
  (and (consp metadata-sexp)
       (memq 'noClaim (cdr metadata-sexp))
       (skg--warranted-by-the-graph-p metadata-sexp)
       (skg--reads-claims-p parent-sexp grandparent-sexp)
       (or (not (eq (skg--folder-atom parent-sexp) 'forksFolder))
           (skg--forked-by-its-folders-viewparent-p metadata-sexp))))

(defun skg--forked-by-its-folders-viewparent-p (metadata-sexp)
  "Non-nil when METADATA-SEXP, a member of a folder, names its folder's
viewparent (ancestor generation 2) among the notes forking it:
'(view (rels (forks (in N (ancestors ... 2 ...)))))'."
  (let ((in-side (skg-sexp-cdr-at-path metadata-sexp '(skg view rels forks in))))
    (memq 2 (cdr (assq 'ancestors in-side)))))

(defun skg--warranted-by-the-graph-p (metadata-sexp)
  "Non-nil unless METADATA-SEXP's '(view ...)' carries 'noWarrant' or
'ghostWarrant', or its '(diff ...)' a '(rel removed)': what HEAD alone
warrants is no detachment."
  (let ((view (cdr (assq 'view (cdr metadata-sexp)))))
    (not (or (memq 'noWarrant view)
             (memq 'ghostWarrant view)
             (skg--relationship-removed-p metadata-sexp)))))

(defun skg--reads-claims-p (parent-sexp grandparent-sexp)
  "Non-nil when a parent with PARENT-SEXP, whose own parent has
GRANDPARENT-SEXP, reads its children's claims: a node that is not
write-protected, or a folder 'shared/herald-styles.json' does not list
as write-protected whose viewparent is such a node."
  (let ((folder (skg--folder-atom parent-sexp)))
    (if folder
        (and (not (member (symbol-name folder)
                          (skg-shared-folder-heralds 'write_protected)))
             (skg--editable-occurrence-sexp-p grandparent-sexp))
      (skg--editable-occurrence-sexp-p parent-sexp))))

(defun skg--pending-detachment-at-point-p ()
  "`skg--pending-detachment-p' of the headline on the line at point.
Reads headline levels by their stars, so it works in any buffer, and
looks for the parents only of a headline carrying 'noClaim'."
  (let ((metadata (skg--metadata-sexp-at-point-or-nil)))
    (when (memq 'noClaim (cdr-safe metadata))
      (let ((ancestors (skg--ancestor-metadata-sexps-on-line 2)))
        (skg--pending-detachment-p metadata (nth 0 ancestors)
                                   (nth 1 ancestors))))))

(defun skg--ancestor-metadata-sexps-on-line (count)
  "The metadata of the COUNT nearest ancestor headlines of the headline
on the line at point, nearest first, nil where one has none or there
is none. Reads headline levels by their stars."
  (mapcar (lambda (ancestor-start)
            (and ancestor-start
                 (save-excursion
                   (goto-char ancestor-start)
                   (skg--metadata-sexp-at-point-or-nil))))
          (skg--ancestor-headline-starts-on-line count)))

(defun skg--ancestor-headline-starts-on-line (count)
  "Where the COUNT nearest ancestor headlines of the headline on the
line at point begin, nearest first, nil where there is none. Reads
headline levels by their stars, so it works in any buffer."
  (save-excursion
    (beginning-of-line)
    (let ((level (skg--headline-level-on-line))
          (ancestor-starts '()))
      (dotimes (_ count)
        (if (and level
                 (> level 1)
                 (re-search-backward
                  (format "^\\*\\{1,%d\\}[ \t]" (1- level))
                  nil t))
            (progn (setq level (skg--headline-level-on-line))
                   (push (point) ancestor-starts))
          (setq level nil)
          (push nil ancestor-starts)))
      (nreverse ancestor-starts))))

(defun skg--folder-ancestor-starts-on-line ()
  "Where the folders among the two nearest ancestor headlines of the
headline on the line at point begin: the folders whose herald reads
that headline's metadata."
  (save-excursion
    (seq-filter
     (lambda (ancestor-start)
       (and ancestor-start
            (progn (goto-char ancestor-start)
                   (skg--folder-atom (skg--metadata-sexp-at-point-or-nil)))))
     (skg--ancestor-headline-starts-on-line 2))))

(defun skg--descendant-headline-starts-on-line (depth)
  "Where the headlines at most DEPTH levels below the headline on the
line at point begin, in buffer order: those of its subtree, which ends
at the next headline of its level or above. Nil when the line is no
headline. Reads headline levels by their stars, so it works in any
buffer."
  (save-excursion
    (let ((level (skg--headline-level-on-line))
          (starts '())
          (subtree-ended nil))
      (when level
        (end-of-line)
        (while (and (not subtree-ended)
                    (re-search-forward
                     (format "^\\*\\{1,%d\\}[ \t]" (+ level depth)) nil t))
          (if (<= (skg--headline-level-on-line) level)
              (setq subtree-ended t)
            (push (line-beginning-position) starts)
            (end-of-line))))
      (nreverse starts))))

(defun skg--headline-level-on-line ()
  "The number of stars of the headline on the line at point, or nil
when the line is no headline: a headline is stars and then a space or
a tab, as for `org-at-heading-p', so a line of bare stars is none."
  (save-excursion
    (beginning-of-line)
    (when (looking-at "\\(\\*+\\)[ \t]")
      (length (match-string 1)))))

(defconst skg--metadata-opening-regexp "(skg[ )]"
  "How a headline's '(skg ...)' metadata opens, after the stars: '(skg'
then a space or the closing parenthesis, so that a title such as
'(skgrepos are cool)' is not read as metadata. The one test both
`skg--metadata-on-line' and `skg-split-as-stars-metadata-title' make.")

(defun skg--metadata-on-line (&optional start)
  "The '(skg ...)' metadata on the line at point: (START END SEXP),
END the position after its closing parenthesis and SEXP what it reads
as; or nil when there is none, its parentheses do not close on that
line, or it does not read. Without START, it is the metadata of the
headline on the line, read by its stars, so it works in any buffer;
with START, the '(skg ...)' that begins there. Finds END by counting
parentheses (`skg-find-sexp-end'; see 'elisp/PITFALLs.org')."
  (save-excursion
    (unless start
      (beginning-of-line)
      (when (looking-at (concat "\\*+ +" skg--metadata-opening-regexp))
        (setq start (- (match-end 0) 5))))
    (when start
      (let* ((text (buffer-substring-no-properties
                    start (progn (goto-char start) (line-end-position))))
             (end (skg-find-sexp-end text))
             (sexp (and end
                        (ignore-errors
                          (car (read-from-string (substring text 0 end)))))))
        (when sexp
          (list start (+ start end) sexp))))))

(defun skg--vognode-sexp-p (metadata-sexp)
  "Non-nil iff METADATA-SEXP is a vognode's: an occurrence,
a ghost, an unknown viewnode or a restricted viewnode."
  (and (consp metadata-sexp)
       (or (skg--occurrence-sexp-p metadata-sexp)
           (skg--ghost-sexp-p metadata-sexp)
           (skg--gnid-only-vognode-sexp-p metadata-sexp))))

(defun skg--ghost-sexp-p (metadata-sexp)
  "Non-nil iff METADATA-SEXP is a ghost's: a node of the diff view that
HEAD has and the worktree lacks, '(skg ghost (gnid X) ...)'."
  (and (consp metadata-sexp)
       (skg-sexp-subtree-p metadata-sexp '(skg ghost))))

(defun skg--read-id-or-link (prompt)
  "Read an ID or link with linkstack paste/pop bindings in the minibuffer."
  (minibuffer-with-setup-hook #'skg--install-linkstack-minibuffer-bindings
    (read-string prompt)))

(defun skg--install-linkstack-minibuffer-bindings ()
  "Install linkstack paste/pop bindings in the active minibuffer."
  (let ((map (copy-keymap (current-local-map))))
    (define-key map (kbd "C-c o i") #'skg-paste-id)
    (define-key map (kbd "C-c o l") #'skg-paste-link)
    (define-key map (kbd "C-c O i") #'skg-pop-id)
    (define-key map (kbd "C-c O l") #'skg-pop-link)
    (use-local-map map)))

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

(defun skg--goto-next-headline-after-subtree ()
  "Move to the next headline after the current subtree."
  (let ((prune-level (org-outline-level)))
    (outline-next-heading)
    (while (and (not (eobp))
                (> (org-outline-level) prune-level))
      (outline-next-heading))))

(defun skg--metadata-sexp-at-point-or-nil ()
  "The '(skg ...)' metadata of the headline on the line at point, read,
or nil when the line is no headline, its headline carries none, or it
does not read (`skg--metadata-on-line')."
  (nth 2 (skg--metadata-on-line)))

(defun skg--occurrence-sexp-p (metadata-sexp)
  "Return non-nil if METADATA-SEXP describes an occurrence."
  (and metadata-sexp
       (skg-sexp-subtree-p metadata-sexp '(skg node))))

(defun skg--claims-membership-p (metadata-sexp)
  "Return non-nil unless METADATA-SEXP carries the bare noClaim atom:
whether the headline claims membership of its parent's list, where
its parent reads claims (`skg--reads-claims-p')."
  (not (skg-sexp-subtree-p metadata-sexp '(skg noClaim))))

(defun skg--metadata-string-at-path (metadata-sexp path)
  "The first value at PATH (as for `skg-sexp-cdr-at-path') in
METADATA-SEXP, as a string, or nil when there is none."
  (let ((values (skg-sexp-cdr-at-path metadata-sexp path)))
    (when values
      (format "%s" (car values)))))

(defun skg--node-repo (metadata-sexp)
  "Return METADATA-SEXP's node repo as a string, or nil."
  (skg--metadata-string-at-path metadata-sexp '(skg skgRepos nodeRepo)))

(defun skg--metadata-gnid (metadata-sexp)
  "Return METADATA-SEXP's '(gnid X)' value as a string, whatever the
headline's kind, or nil."
  (skg--metadata-string-at-path metadata-sexp '(skg gnid)))

(defun skg--metadata-vnid (metadata-sexp)
  "Return METADATA-SEXP's '(vnid X)' value (its viewnode ID) as a
string, or nil."
  (skg--metadata-string-at-path metadata-sexp '(skg vnid)))

(defun skg--node-id (metadata-sexp)
  "Return METADATA-SEXP's node ID as a string, or nil (also when
METADATA-SEXP is not an occurrence's)."
  (and (skg--occurrence-sexp-p metadata-sexp)
       (skg--metadata-gnid metadata-sexp)))

(defun skg--unknown-headline-p (metadata-sexp)
  "Return non-nil when METADATA-SEXP is an unknown viewnode's."
  (and metadata-sexp
       (skg-sexp-subtree-p metadata-sexp '(skg unknown))))

(defun skg--restricted-headline-p (metadata-sexp)
  "Return non-nil when METADATA-SEXP is a restricted viewnode's: one
standing for a node the skgrepo restriction keeps out, which a visible
record names."
  (and metadata-sexp
       (skg-sexp-subtree-p metadata-sexp '(skg restricted))))

(defun skg--gnid-only-vognode-sexp-p (metadata-sexp)
  "Return non-nil when METADATA-SEXP is a vognode's that shows only
its gnid: an unknown viewnode or a restricted viewnode.
Either takes a relRepo request, as a relationship member."
  (or (skg--unknown-headline-p metadata-sexp)
      (skg--restricted-headline-p metadata-sexp)))

(defun skg--relationship-member-id (metadata-sexp)
  "Return the raw member ID for an occurrence, an unknown viewnode
or a restricted viewnode."
  (and (or (skg--occurrence-sexp-p metadata-sexp)
           (skg--gnid-only-vognode-sexp-p metadata-sexp))
       (skg--metadata-gnid metadata-sexp)))

(defun skg--unknown-node-id-at-point ()
  "The ID of the unknown viewnode at point, or nil."
  (let ((metadata (skg--metadata-sexp-at-point-or-nil)))
    (when (skg--unknown-headline-p metadata)
      (skg--metadata-gnid metadata))))

(defun skg--editable-occurrence-sexp-p (metadata-sexp)
  "Non-nil when METADATA-SEXP is an occurrence's that is not
write-protected."
  (and (skg--occurrence-sexp-p metadata-sexp)
       (not (skg--node-write-protected-p metadata-sexp))))

(defun skg--node-write-protected-p (metadata-sexp)
  "Return non-nil if METADATA-SEXP has the bare occurrence writeProtected atom."
  (skg-sexp-subtree-p metadata-sexp '(skg node writeProtected)))

(defun skg--omitted-body-p (metadata-sexp)
  "Return non-nil if the view omits a body the node has: if
METADATA-SEXP carries '(view omittedBody)'."
  (skg-sexp-subtree-p metadata-sexp '(skg (view omittedBody))))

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

(defun skg--remove-fork-from-viewrequests (host-sexp)
  "Return HOST-SEXP with the `fork' symbol removed from its
\(viewRequests ...) form, dropping that form entirely if it becomes empty.
HOST-SEXP is a (skg ...) sexp. The result is `equal' to
HOST-SEXP when there was no fork request, so callers can detect a no-op."
  (cons
   'skg
   (delq nil
         (mapcar
          (lambda (elem)
            (if (and (consp elem) (eq (car elem) 'viewRequests))
                (let ((kept (delq 'fork (copy-sequence (cdr elem)))))
                  (and kept (cons 'viewRequests kept)))
              elem))
          (cdr host-sexp)))))

(defun skg-strip-fork-requests-in-buffer ()
  "Remove every (viewRequests ... fork ...) fork request from the headlines
of the current buffer. Used on fork-decline so a lingering explicit-fork
atom does not silently re-fork on the next save."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward org-heading-regexp nil t)
      (beginning-of-line)
      (let ((sexp (skg--metadata-sexp-at-point-or-nil)))
        (when sexp
          (let ((stripped (skg--remove-fork-from-viewrequests sexp)))
            (unless (equal stripped sexp)
              (skg--rewrite-metadata-at-point
               (lambda (_metadata-sexp) stripped))))))
      (forward-line 1))))

(defun skg-edit-metadata-at-point (edits)
  "Use EDITS to edit the metadata of the headline at point.
If there is metadata, merges it with existing metadata; a part the
merge adds lands where the server writes it
\(`skg--metadata-with-new-parts-at-their-ranks').
If there is no metadata, creates new metadata from EDITS.
If the current line is not a headline, no effect.
Routes the rewrite through `skg-replace-current-line' so that editing
a folded headline does not fire org-fold's fragility check — see the
\"Programmatic metadata edits must be performed ignoring fragility
checks\" entry in PITFALLs.org."
  (when (org-at-heading-p) ;; otherwise this does nothing
    (let* ((headline-text (skg-get-current-headline-text))
           (match-result ;; could be nil
            (skg-split-as-stars-metadata-title
             headline-text)))
      (if (and match-result
               (not (string-empty-p (nth 1 match-result))))
          (skg--rewrite-metadata-at-point
           (lambda (host-sexp)
             (skg--metadata-with-new-parts-at-their-ranks
              host-sexp
              (skg-edit-nested-sexp host-sexp edits))))
        (progn ;; Headline has no metadata.
          (when (string-match "^\\(\\*+\\s-+\\)\\(.*\\)" headline-text)
          (let* ((stars (match-string 1 headline-text))
                 (title (match-string 2 headline-text))
                 (metadata-sexp (substring-no-properties
                                 (format "%S" edits))))
            (skg-replace-current-line
             (skg-format-headline stars metadata-sexp title)))))))))

(defun skg--processed-request-p (part)
  "Non-nil when PART, an element of an '(editRequest ...)', is a
processed request, '(processed OBJECT...)' or '(unprocessed OBJECT...)'."
  (memq (car-safe part) '(processed unprocessed)))

(defun skg--metadata-with-processed-request (metadata-sexp request)
  "METADATA-SEXP with REQUEST as the processed request of its
'(editRequest ...)' (`skg--metadata-with-editRequest-parts'): any
processed request there replaced, the edit request kept."
  (skg--metadata-with-editRequest-parts
   metadata-sexp #'skg--processed-request-p request))

(defun skg--metadata-with-edit-request (metadata-sexp request)
  "METADATA-SEXP with REQUEST as the edit request of its
'(editRequest ...)' (`skg--metadata-with-editRequest-parts'): any edit
request there replaced, the processed request kept."
  (skg--metadata-with-editRequest-parts
   metadata-sexp
   (lambda (part) (not (skg--processed-request-p part)))
   request))

(defun skg--metadata-with-editRequest-parts (metadata-sexp replaced-p request)
  "METADATA-SEXP with REQUEST in place of each part of its
'(editRequest ...)' that REPLACED-P accepts, the other parts kept. In
the form the edit request comes before the processed request, as the
server writes them. A nil REQUEST removes the replaced parts, and with
them an '(editRequest ...)' left empty. A headline without
'(editRequest ...)' gets one where the server writes it
\(`skg-shared-metadata-parts'): before its '(viewRequests ...)' and
its derived facts."
  (let* ((parts (cdr metadata-sexp))
         (old (assq 'editRequest parts))
         (requests (append (seq-remove replaced-p (cdr old))
                           (and request (list request))))
         (new (when requests
                (append '(editRequest)
                        (seq-remove #'skg--processed-request-p requests)
                        (seq-filter #'skg--processed-request-p requests)))))
    (cons 'skg
          (cond ((and old new)
                 (mapcar (lambda (part) (if (eq part old) new part)) parts))
                (old (remq old parts))
                (new (cdr (skg--metadata-with-part-at-its-rank
                           metadata-sexp new)))
                (t parts)))))

(defun skg--write-edit-request (request &optional kind)
  "Make REQUEST the edit request of the headline at point, keeping the
processed request its '(editRequest ...)' holds
\(`skg--metadata-with-edit-request'). A nil REQUEST removes the edit
request. KIND, when given, is the kind atom a headline without
metadata gets."
  (skg--rewrite-metadata-at-point
   (lambda (metadata-sexp)
     (skg--metadata-with-edit-request metadata-sexp request))
   kind))

(defun skg--rewrite-metadata-at-point (rewrite &optional kind)
  "Rewrite the metadata of the headline at point as REWRITE, a function
of the metadata sexp, gives it. KIND, when given, is the kind atom a
headline without metadata gets. Off a headline, does nothing. Routes
the rewrite through `skg-replace-current-line' (see
'elisp/PITFALLs.org')."
  (when (org-at-heading-p)
    (let* ((split (skg-split-as-stars-metadata-title
                   (skg-get-current-headline-text)))
           (metadata-text (nth 1 split))
           (metadata-sexp (if (string-empty-p metadata-text)
                              (cons 'skg (and kind (list kind)))
                            (skg--current-headline-metadata-sexp))))
      (skg-replace-current-line
       (skg-format-headline
        (nth 0 split)
        (substring-no-properties
         (format "%S" (funcall rewrite metadata-sexp)))
        (nth 2 split))))))

(defun skg--metadata-part-rank (part)
  "The position in `skg-shared-metadata-parts' of the name
'shared/metadata-fields.json' gives PART, a part of '(skg ...)': a
list's head, or an atom's name, a kind's atom standing at \"KIND\"'s
\(`skg-metadata-fields--part-rank'). Nil when the list does not name
it."
  (let ((name (cond ((consp part)
                     (and (symbolp (car part)) (symbol-name (car part))))
                    ((symbolp part) (symbol-name part)))))
    (and name
         (let ((rank (skg-metadata-fields--part-rank name)))
           ;; that function ranks an unlisted name after every listed one
           (and (< rank (length skg-shared-metadata-parts)) rank)))))

(defun skg--metadata-with-part-at-its-rank (metadata-sexp part)
  "METADATA-SEXP with PART, a part of '(skg ...)' it lacks, where the
server writes it (`skg-shared-metadata-parts'): before the first part
the server writes after it, else last. The one placement every writer
of a part uses."
  (let* ((rank (skg--metadata-part-rank part))
         (after-it ;; the parts the server writes after it
          (and rank
               (seq-drop-while
                (lambda (element)
                  (let ((element-rank (skg--metadata-part-rank element)))
                    (not (and element-rank (> element-rank rank)))))
                (cdr metadata-sexp)))))
    (cons (car metadata-sexp)
          (append (butlast (cdr metadata-sexp) (length after-it))
                  (list part)
                  after-it))))

(defun skg--metadata-with-new-parts-at-their-ranks (host-sexp edited-sexp)
  "EDITED-SEXP, an edit of HOST-SEXP, with each part HOST-SEXP lacked
moved to where the server writes it
\(`skg--metadata-with-part-at-its-rank'), since the edit appends a
part it adds. A part HOST-SEXP had keeps its place, and so does an
element 'shared/metadata-fields.json' does not name."
  (let* ((host-ranks (delq nil (mapcar #'skg--metadata-part-rank
                                       (cdr-safe host-sexp))))
         (new-part-p (lambda (element)
                       (let ((rank (skg--metadata-part-rank element)))
                         (and rank (not (memql rank host-ranks)))))))
    (if (not (consp edited-sexp))
        edited-sexp
      (seq-reduce #'skg--metadata-with-part-at-its-rank
                  (seq-filter new-part-p (cdr edited-sexp))
                  (cons (car edited-sexp)
                        (seq-remove new-part-p (cdr edited-sexp)))))))

(defun skg-replace-current-line (new-content)
  "Replace the current line with NEW-CONTENT.
Moves to beginning of line, deletes the line, and inserts NEW-CONTENT.
The `delete-region' + `insert' pair below runs inside
`org-fold-core-ignore-fragility-checks' to protect against corrupting
a folded subtree beneath the edited headline line — see the
\"Programmatic metadata edits must be performed ignoring fragility
checks\" entry in PITFALLs.org for the full explanation. Do not
bypass this helper when rewriting a headline line in place; call it
instead of raw `delete-region' + `insert'."
  (beginning-of-line)
  (org-fold-core-ignore-fragility-checks
    (delete-region (line-beginning-position)
                   (line-end-position))
    (insert new-content)))

(defun skg-split-as-stars-metadata-title (headline-text)
  "Match HEADLINE-TEXT and extract stars, metadata sexp, and title.
Returns (STARS METADATA-SEXP TITLE) or nil if no match.
METADATA-SEXP is the complete (skg ...) s-expression, or empty string if no metadata.
Handles nested parentheses in metadata correctly."
  (let ((trimmed (string-trim-left headline-text)))
    (when (string-match "^\\(\\*+\\s-+\\)" trimmed)
      (let* ((stars (match-string 1 trimmed))
             (after-stars (substring trimmed (match-end 1))))
        (if (string-match-p (concat "\\`" skg--metadata-opening-regexp)
                            after-stars)
            ;; Has metadata - find matching close paren
            (let ((sexp-end-pos (skg-find-sexp-end after-stars)))
              (when sexp-end-pos
                (let* ((skg-sexp (substring after-stars 0 sexp-end-pos))
                       (title-start sexp-end-pos)
                       (len (length after-stars))
                       (title (string-trim (if (< title-start len)
                                               (substring after-stars title-start)
                                             ""))))
                  (list stars skg-sexp title))))
          ;; No metadata
          (list stars "" after-stars))))))

(defun skg-get-current-headline-text ()
  "ASSUMES
point is already on a headline - does not move point.
.
Returns the current headline in its entirety,
including asterisks and metadata, but not the trailing newline."
  (save-excursion
    (beginning-of-line)
    (let ((start (point)))
      (end-of-line)
      (buffer-substring-no-properties start (point)))))

(defun skg-beginning-of-line ()
  "Toggle point between the start of the line and the start of the title.
On a headline, the title is the text following the stars and skg
metadata: press once to jump there, again to return to the true
beginning of the line. On a non-headline, just move to the beginning
of the line. Reuses `skg-split-as-stars-metadata-title' to locate the
title, so it never re-implements metadata parsing."
  (interactive)
  (let* ((parts (and (org-at-heading-p)
                     (skg-split-as-stars-metadata-title
                      (skg-get-current-headline-text))))
         (title-pos
          (and parts
               (save-excursion
                 (goto-char (+ (line-beginning-position)
                               (length (nth 0 parts))
                               (length (nth 1 parts))))
                 (skip-chars-forward " \t")
                 (point)))))
    (if (and title-pos (/= (point) title-pos))
        (goto-char title-pos)
      (beginning-of-line))))

(defun skg-format-headline
    (stars metadata-sexp title)
  "Format a headline with STARS, METADATA-SEXP, and TITLE.
METADATA-SEXP should be the complete (skg ...) s-expression,
or the empty string.
Handles empty metadata correctly."
  (if (string-empty-p metadata-sexp)
      (format "%s(skg) %s" stars title)
    (format "%s%s %s" stars metadata-sexp title)))

(defun skg--around-org-todo (orig-fn &rest args)
  "Around advice for `org-todo'.
Strip (skg ...) metadata before cycling, re-insert after."
  (let* ((on-headline (org-at-heading-p))
         (parts (when on-headline
                  (save-excursion
                    (beginning-of-line)
                    (skg-split-as-stars-metadata-title
                     (buffer-substring-no-properties
                      (line-beginning-position)
                      (line-end-position))))))
         (has-metadata (and parts
                            (not (string-empty-p (nth 1 parts))))))
    (when has-metadata
      ;; Remove metadata from the line so org sees a plain headline.
      (save-excursion
        (skg-replace-current-line
         (concat (nth 0 parts) (nth 2 parts)))))
    (apply orig-fn args)
    (when has-metadata
      ;; Re-insert metadata after stars (and any new TODO keyword).
      (save-excursion
        (beginning-of-line)
        (let* ((new-line (buffer-substring-no-properties
                          (line-beginning-position)
                          (line-end-position)))
               (new-parts (when (string-match
                                 "^\\(\\*+\\s-+\\)\\(.*\\)" new-line)
                            (list (match-string 1 new-line)
                                  (match-string 2 new-line)))))
          (when new-parts
            (skg-replace-current-line
             (concat (nth 0 new-parts)
                     (nth 1 parts)
                     " "
                     (nth 1 new-parts)))))))))

(advice-add 'org-todo :around #'skg--around-org-todo)

(provide 'skg-metadata)
