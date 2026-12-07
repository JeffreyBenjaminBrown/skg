;;; skg-metadata.el --- Read and edit a headline's (skg ...) metadata  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Read and edit the '(skg ...)' metadata a view's headline carries
;;; after its stars, and the commands that are only such an edit, each
;;; asking the next save to do something, none saving: 'skg-delete'
;;; (C-c <backspace>; with a prefix argument 'skg-delete-recursive'),
;;; 'skg-strip-attribution' and 'skg-request-merge' (C-c s m). Also
;;; 'skg-view-without-metadata' (C-c v w: the region, metadata
;;; stripped, in a new buffer), 'skg-beginning-of-line' (C-a: line
;;; start or title start), and 'skg--around-org-todo', advice that
;;; lets 'org-todo' cycle a headline that carries metadata.
;;; A command that would do nothing at the headline at point, or write
;;; what the save refuses (a node's request on a ghost, say), refuses
;;; through 'skg--refuse-at-this-headline' (or
;;; 'skg--require-occurrence-at-point'), which C-c i c counts as a skip.
;;;
;;; For code: 'skg-split-as-stars-metadata-title' and
;;; 'skg--metadata-sexp-at-point-or-nil' read a headline's metadata;
;;; 'skg-edit-metadata-at-point' merges an edit
;;; ('skg-sexpr-dsl-for-edits.el') into it, each part it adds landing
;;; where the server writes it; 'skg--write-edit-request' sets its edit
;;; request, and 'skg--metadata-with-processed-request' its processed
;;; request (for 'skg-processed.el');
;;; 'skg--ancestor-headline-starts-on-line' and
;;; 'skg--descendant-headline-starts-on-line' find the headlines around
;;; one; 'skg-strip-follow-requests-in-buffer' serves the save's follow
;;; confirmation.
;;;
;;; Elsewhere: detaching and attaching ('skg-detach', 'skg-attach') and
;;; the pending detachment the heralds draw are
;;; 'skg-detach-attach.el's; moving a node to another skgrepo
;;; ('skg-request-repo', 'skg-request-repo-recursive') is 'skg-request-repo.el's;
;;; reading the '(diff ...)' change facts is
;;; 'skg-change-facts.el's; the diff view's restore requests
;;; ('skg-restore-deleted-node', 'skg-restore-removed-membership') are
;;; 'skg-restore-requests.el's; the relRepo gestures ('skg-request-relRepo',
;;; 'skg-request-relRepo-recursive') are 'skg-request-relRepo-info.el's.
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
(require 'skg-metadata-fields)
(require 'skg-sexpr-search)
(require 'skg-shared)

;; Defined in skg-linkstack.el, which requires this file, so we cannot
;; require it back (circular); 'skg-request-merge' runs it only
;; when called, after the client has loaded both.
(declare-function skg--read-id-or-link "skg-linkstack" (prompt))

;;; Refusing at one headline

(defvar skg--headline-refusals-skip nil
  "Non-nil while C-c i c or C-c i s runs a command ('skg-iterate.el'):
a refusal through `skg--refuse-at-this-headline' then signals
`skg-refused-at-this-headline', which the iteration counts as a
skipped headline, instead of a `user-error', which would stop it.")

(define-error 'skg-refused-at-this-headline
  "A command refused at this headline")

(defun skg--refuse-at-this-headline (skip-phrase message)
  "Refuse the command at the headline at point, before it edits
anything, because it would do nothing there, or write what the save
would refuse. By hand, signal a `user-error' saying MESSAGE. Under an
iteration (`skg--headline-refusals-skip'), signal
`skg-refused-at-this-headline' with SKIP-PHRASE, which completes
\"skipped N ...\" in what the iteration says when it ends."
  (if skg--headline-refusals-skip
      (signal 'skg-refused-at-this-headline (list skip-phrase))
    (user-error "%s" message)))

(defun skg--require-occurrence-at-point (verb-phrase)
  "Refuse (`skg--refuse-at-this-headline') unless the headline at point
is a node's occurrence, or carries no metadata yet (which the command
writes as an occurrence's). A ghost, an unknown or a restricted
viewnode, a folder or an alias takes no request of a node's: the save
refuses a headline that names two kinds, or a request its kind does
not take. VERB-PHRASE completes \"Only a node's occurrence can ...\"."
  (let ((kind (skg-metadata-fields-kind-of-sexp
               (or (skg--metadata-sexp-at-point-or-nil) '(skg)))))
    (unless (equal (alist-get 'kind kind) "occurrence")
      (skg--refuse-at-this-headline
       (concat "that cannot " verb-phrase)
       (format "Only a node's occurrence can %s; this headline's kind is %s"
               verb-phrase (alist-get 'kind kind))))))

(defun skg-delete (&optional recursive)
  "Mark the headline at point for deletion.
With a prefix argument RECURSIVE, also mark every occurrence
viewdescendant (equivalent to `skg-delete-recursive').
Edits the metadata to include `delete` in the `editRequest` section.
Does not save; call `skg-request-save-buffer' afterward."
  (interactive "P")
  (if recursive
      (skg-delete-recursive)
    (skg--require-occurrence-at-point "be deleted")
    (skg--write-edit-request 'delete 'node)
    (forward-line)
    (message "This change will only be applied when you save the buffer.")))

;; A recursive gesture (C-u C-c <backspace>, C-c s S, C-u C-c m ...)
;; reaches the headlines below the one at point content-ward, and
;; follower-ward and followee-ward through the followed-and-followers folders, whoever owns
;; what stands between; each also passes through the folders it always
;; passed through. Where it passes through a followed-and-followers folder,
;; `skg--recursive-reach-enters-mirror-p' alone says.

(defun skg--recursive-reach-enters-mirror-p (metadata-sexp parent-sexp)
  "Non-nil where a recursive gesture passes follower-ward or followee-ward
into what stands below the headline with METADATA-SEXP, whose
viewparent's metadata is PARENT-SEXP: a followed-and-followers folder, and an editable
occurrence standing directly in one (a mirror of the folder's
viewparent, which shows its content there) that is not a removed
member (a follower only HEAD has). A write-protected member of a followed-and-followers
folder holds its containerward chain or nothing, so no gesture passes
below it, though each may act on it by its own rule."
  (or (eq (skg--folder-atom metadata-sexp) 'followsFolder)
      (and (eq (skg--folder-atom parent-sexp) 'followsFolder)
           (skg--occurrence-sexp-p metadata-sexp)
           (not (skg--node-write-protected-p metadata-sexp))
           (not (skg--relationship-removed-p metadata-sexp)))))

(defun skg--walk-subtree-with-ancestors (fn)
  "Call FN with point on the headline at point and on each headline
below it, in buffer order, passing its metadata (or nil) and the
metadata of the headlines above it up to the one at point, nearest
first. Where FN returns nil, skip what stands below that headline.
FN must not edit the buffer. Restores point."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (org-end-of-subtree t t) (point)))
          (above '()) ;; ((LEVEL . METADATA-SEXP) ...), nearest first
          (pruned-level nil))
      (while (< (point) end)
        (let ((level (org-outline-level)))
          (unless (and pruned-level (> level pruned-level))
            (setq pruned-level nil)
            (while (and above (>= (caar above) level))
              (pop above))
            (let ((metadata-sexp (skg--metadata-sexp-at-point-or-nil)))
              (if (save-excursion
                    (funcall fn metadata-sexp (mapcar #'cdr above)))
                  (push (cons level metadata-sexp) above)
                (setq pruned-level level)))))
        (outline-next-heading)))))

(defun skg--reached-through-mirror-p (above)
  "Non-nil when a headline whose ABOVE (from
`skg--walk-subtree-with-ancestors': the metadata of the headlines above
it, nearest first, the gesture's own headline last) passes a followed-and-followers
folder below the gesture's headline: it is a mirror, or stands under
one."
  (let ((found nil))
    (while (and (cdr above) (not found))
      (setq found (skg--recursive-reach-enters-mirror-p
                   (car above) (cadr above)))
      (setq above (cdr above)))
    found))

(defun skg--stands-containerward-p (above)
  "Non-nil when a headline whose ABOVE is as for
`skg--reached-through-mirror-p' stands, below the gesture's headline,
in a containers folder or a containerward chain: under a
containerFolder, or under a write-protected occurrence standing
directly in a folder (a partner folder's member, which holds its
chain)."
  (let ((found nil))
    (while (and (cdr above) (not found))
      (setq found (or (eq (skg--folder-atom (car above)) 'containerFolder)
                      (and (skg--node-write-protected-p (car above))
                           (skg--folder-atom (cadr above)))))
      (setq above (cdr above)))
    found))

(defun skg--recursive-delete-stops-above-p (metadata-sexp above)
  "Non-nil where a recursive delete stops above the headline with
METADATA-SEXP, whose ABOVE is as for `skg--reached-through-mirror-p',
neither marking it nor going below it: a containers folder, a
mentioners folder or a hiders folder, which show what contains, links
to or hides the note above them; and a headline of a containerward
chain (`skg--stands-containerward-p'). A delete goes only from a note
to what it contains or hides, and through follows."
  (or (memq (skg--folder-atom metadata-sexp)
            '(containerFolder mentionerFolder hiderFolder))
      (skg--stands-containerward-p above)))

(defun skg--gnids-shown-outside-subtree ()
  "The IDs of the occurrences this buffer shows outside the subtree
at point, as a hash table."
  (let ((gnids (make-hash-table :test #'equal))
        (start (save-excursion (org-back-to-heading t) (point)))
        (end (save-excursion (org-back-to-heading t)
                             (org-end-of-subtree t t) (point))))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward org-heading-regexp nil t)
        (beginning-of-line)
        (unless (and (>= (point) start) (< (point) end))
          (let ((gnid (skg--node-id (skg--metadata-sexp-at-point-or-nil))))
            (when gnid (puthash gnid t gnids))))
        (end-of-line)))
    gnids))

(defun skg--count-noun (count noun)
  "COUNT and NOUN, made plural unless COUNT is one: \"1 note\", \"2 notes\"."
  (format "%d %s%s" count noun (if (= count 1) "" "s")))

(defun skg--recursive-reach-question (verb-phrase count parts)
  "The question a recursive gesture asks before it acts on COUNT notes,
VERB-PHRASE saying how (\"Mark %s for deletion\"), when PARTS, its
(COUNT . WORDS) of the cases a careful user might not expect, holds a
COUNT above zero; else nil."
  (let ((named (seq-filter (lambda (part) (> (car part) 0)) parts)))
    (when named
      (concat (format verb-phrase (skg--count-noun count "note"))
              "? Of them, "
              (mapconcat (lambda (part) (format "%d %s" (car part) (cdr part)))
                         named "; ")
              ". "))))

(defconst skg--recursive-reach-through-mirror-words
  "reached through a followed-and-followers folder (a mirror, or what stands under one)"
  "How a recursive gesture's question names the notes it reaches
through a followed-and-followers folder.")

(defconst skg--recursive-reach-outside-subtree-words
  "also shown in this buffer outside this subtree"
  "How a recursive gesture's question names the notes it acts on that
the buffer also shows outside the subtree.")

(defun skg-delete-recursive ()
  "Mark the headline at point for deletion, and every occurrence below it
of a note you own that the walk reaches by going from a note to what it
contains, from a note to what it hides, and through each followed-and-followers folder
to the mirrors and what stands under them
\(`skg--recursive-reach-enters-mirror-p'). It enters no containers
folder, containerward chain, mentioners folder or hiders folder
\(`skg--recursive-delete-stops-above-p'): those show what contains,
links to or hides a note, which a delete of the note is no reason to
delete. A foreign occurrence is
passed through untouched, and a write-protected one whose node the walk
marks at an editable occurrence is skipped, the delete standing there.
Other headlines (ghosts, unknown viewnodes, aliasFolder, idFolder,
etc.) are skipped. Before marking, asks yes or no when among the notes
are some a careful user might not expect: reached through a followed-and-followers
folder, or also shown in the buffer outside the subtree. Does not
save; call `skg-request-save-buffer' afterward."
  (interactive)
  (unless (org-at-heading-p)
    (user-error "Not on a headline"))
  (skg--require-occurrence-at-point "be deleted")
  (let* ((reach (skg--recursive-delete-reach))
         (targets (plist-get reach :targets))
         (outside (skg--gnids-shown-outside-subtree))
         (question
          (skg--recursive-reach-question
           "Mark %s for deletion" (length targets)
           (list (cons (seq-count (lambda (target) (nth 2 target)) targets)
                       skg--recursive-reach-through-mirror-words)
                 (cons (seq-count (lambda (target)
                                    (and (nth 1 target)
                                         (gethash (nth 1 target) outside)))
                                  targets)
                       skg--recursive-reach-outside-subtree-words)))))
    (if (and question (not (yes-or-no-p question)))
        (progn (skg--release-recursive-reach-markers targets)
               (message "Nothing marked for deletion."))
      (save-excursion
        (dolist (target targets)
          (goto-char (car target))
          (skg--write-edit-request 'delete 'node)))
      (skg--release-recursive-reach-markers targets)
      (message "%s"
               (concat
                (format "Marked %s for deletion"
                        (skg--count-noun (length targets) "note"))
                (let ((foreign (plist-get reach :foreign-count)))
                  (when (> foreign 0)
                    (format "; %s passed through untouched"
                            (skg--count-noun foreign "foreign note"))))
                (let ((write-protected
                       (seq-count (lambda (target) (nth 3 target)) targets)))
                  (when (> write-protected 0)
                    (format "; %d of them write-protected here, which the save refuses"
                            write-protected)))
                ". This change will only be applied when you save the buffer.")))))

(defun skg--recursive-delete-reach ()
  "What `skg-delete-recursive' marks from the headline at point:
\(:targets TARGETS :foreign-count F). Each target is (MARKER GNID
THROUGH-MIRROR WRITE-PROTECTED), in buffer order: the
headline at point, and each occurrence the walk reaches below it
\(`skg--recursive-delete-stops-above-p' says where it stops) of a note
that is not foreign, but a write-protected one whose node an editable
target stands for. F counts the foreign occurrences passed through."
  (let ((foreign-skgrepos (skg--foreign-repo-names))
        (candidates '())
        (foreign-count 0)
        (root t))
    (skg--walk-subtree-with-ancestors
     (lambda (metadata-sexp above)
       (let ((reached (or root
                          (not (skg--recursive-delete-stops-above-p
                                metadata-sexp above)))))
         (when (and reached (skg--occurrence-sexp-p metadata-sexp))
           (if (and (not root)
                    (member (skg--node-repo metadata-sexp) foreign-skgrepos))
               (setq foreign-count (1+ foreign-count))
             (push (list (copy-marker (line-beginning-position))
                         (skg--node-id metadata-sexp)
                         (skg--reached-through-mirror-p above)
                         (skg--node-write-protected-p metadata-sexp))
                   candidates)))
         (setq root nil)
         reached)))
    (let* ((candidates (nreverse candidates))
           (editable-gnids
            (delq nil (mapcar (lambda (target)
                                (and (not (nth 3 target)) (nth 1 target)))
                              candidates)))
           (targets '()))
      (dolist (target candidates)
        (if (and (nth 3 target) (member (nth 1 target) editable-gnids))
            (set-marker (car target) nil)
          (push target targets)))
      (list :targets (nreverse targets) :foreign-count foreign-count))))

(defun skg--release-recursive-reach-markers (targets)
  "Release the marker each of TARGETS begins with."
  (dolist (target targets)
    (set-marker (car target) nil)))

(defun skg-strip-attribution ()
  "Ask the next save to remove the attribution of the node at point: the
record a follower keeps of the note it was followed from, which its herald
shows as \"⌂:<HOME/ORIGINAL>\" ('docs/follows.org', \"Attribution\").
Writes `stripAttribution' as the headline's edit request. Does not
save; call `skg-request-save-buffer' afterward."
  (interactive)
  (unless (org-at-heading-p)
    (user-error "Not on a headline"))
  (skg--require-occurrence-at-point "have its attribution stripped")
  (skg--write-edit-request 'stripAttribution 'node)
  (message "The attribution goes when you save the buffer."))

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

(defun skg-request-merge (acquiree-id-or-link)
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
;;; detachment ('skg-detach-attach.el').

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


;;; The headlines around a headline, read by their stars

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

(defun skg--read-metadata (text)
  "TEXT, an '(skg ...)' metadata, read. Its viewnode ID reads as the
symbol it is written as: Lisp's reader would read 01 as the number 1,
which the server takes for another viewnode, since it compares viewnode
IDs as text. `skg--print-metadata' prints it back as written."
  (car (read-from-string
        (replace-regexp-in-string "(vnid \\([^\\\\]\\)" "(vnid \\\\\\1" text))))

(defun skg--print-metadata (sexp)
  "SEXP, an '(skg ...)' metadata, as the text the server reads: as
`format' with %S prints it, but a viewnode ID that would read as a
number (`skg--read-metadata') is written bare, as the server wrote it."
  (replace-regexp-in-string "(vnid \\\\" "(vnid " (format "%S" sexp) t t))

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
                          (skg--read-metadata (substring text 0 end))))))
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

(defun skg--remove-follow-from-viewrequests (host-sexp)
  "Return HOST-SEXP with the `follow' symbol removed from its
\(viewRequests ...) form, dropping that form entirely if it becomes empty.
HOST-SEXP is a (skg ...) sexp. The result is `equal' to
HOST-SEXP when there was no follow request, so callers can detect a no-op."
  (cons
   'skg
   (delq nil
         (mapcar
          (lambda (elem)
            (if (and (consp elem) (eq (car elem) 'viewRequests))
                (let ((kept (delq 'follow (copy-sequence (cdr elem)))))
                  (and kept (cons 'viewRequests kept)))
              elem))
          (cdr host-sexp)))))

(defun skg-strip-follow-requests-in-buffer ()
  "Remove every (viewRequests ... follow ...) follow request from the headlines
of the current buffer, narrowed or not, since a save sends the whole
view. Used on follow-decline so a lingering explicit-follow atom does not
silently re-follow on the next save."
  (save-restriction
    (widen)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward org-heading-regexp nil t)
        (beginning-of-line)
        (let ((sexp (skg--metadata-sexp-at-point-or-nil)))
          (when sexp
            (let ((stripped (skg--remove-follow-from-viewrequests sexp)))
              (unless (equal stripped sexp)
                (skg--rewrite-metadata-at-point
                 (lambda (_metadata-sexp) stripped))))))
        (forward-line 1)))))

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
                                 (skg--print-metadata edits))))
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
         (skg--print-metadata (funcall rewrite metadata-sexp)))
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
Strip (skg ...) metadata from the headline `org-todo' cycles -- the one
at point, or above point in its body -- before cycling, and re-insert
it after the stars."
  (let* ((headline-start
          (save-excursion
            (when (ignore-errors (org-back-to-heading t) t)
              (point-marker))))
         (parts (when headline-start
                  (save-excursion
                    (goto-char headline-start)
                    (skg-split-as-stars-metadata-title
                     (buffer-substring-no-properties
                      (line-beginning-position)
                      (line-end-position))))))
         (has-metadata (and parts
                            (not (string-empty-p (nth 1 parts))))))
    (when has-metadata
      ;; Remove metadata from the line so org sees a plain headline.
      (save-excursion
        (goto-char headline-start)
        (skg-replace-current-line
         (concat (nth 0 parts) (nth 2 parts)))))
    (apply orig-fn args)
    (when has-metadata
      ;; Re-insert metadata after stars (and any new TODO keyword).
      (save-excursion
        (goto-char headline-start)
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
                     (nth 1 new-parts)))))))
    (when headline-start
      (set-marker headline-start nil))))

(advice-add 'org-todo :around #'skg--around-org-todo)

(provide 'skg-metadata)
