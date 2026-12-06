;;; skg-request-views.el --- View requests: folders, editability, follows  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Commands that ask the server to show more of the headline at
;;; point, or to show it differently, by adding a (viewRequests ...)
;;; atom to its metadata, which the next save fulfills. None of them
;;; saves: each leaves the buffer modified, for the user's save. The
;;; folder commands ('skg--request-view') are
;;; 'skg-show-folderOf-aliases' (C-c l a), 'skg-show-folderOf-hides'
;;; (C-c l h), 'skg-show-folderOf-follows' (C-c l f),
;;; 'skg-show-folderOf-flags' (C-c l p),
;;; 'skg-show-folderOf-containers' (C-c l c),
;;; 'skg-show-folderOf-mentioners' (C-c l m) and
;;; 'skg-show-folderOf-mirroredContent' (C-c l u). (folder RELNAME)
;;; builds both folders of the relation (one for containers,
;;; mentioners and follows; aliases and flags are no relation and build
;;; one; mirroredContent builds the followed-and-followers folder, drawn afresh, its
;;; members write-protected, and right after it the mirrored-content
;;; folder). A containers folder carries, under each member, that
;;; member's containerward chain: its containers, theirs under them,
;;; up to the roots. See docs/COMMANDS.org, "C-c l".
;;;
;;; The others are the editable-view and write-protect requests,
;;; 'skg-request-editable-view' (C-c s e, alias 'skg-set-editable'),
;;; 'skg-request-write-protected' (C-c s w) and
;;; 'skg-request-write-protected-recursive' (C-c s W), and the explicit
;;; follow, 'skg-follow-node' (C-c m f, alias 'skg-follow').
;;; Writing the atom is 'skg-metadata.el's
;;; ('skg-edit-metadata-at-point').
;;;
;;; Code:

(require 'skg-metadata)
(require 'org)
(require 'org-element)

(defun skg--request-view (view-request)
  "Request VIEW-REQUEST for the headline at point, which the next save
fulfills. VIEW-REQUEST is a request form -- (folder RELNAME), or a bare
symbol such as flags -- spliced into a (viewRequests ...) atom via
`skg-edit-metadata-at-point'."
  (save-excursion
    (org-back-to-heading t)
    (skg--require-occurrence-at-point "show a folder")
    (skg-edit-metadata-at-point
     `(skg node (viewRequests ,view-request)))))

(defmacro skg--define-view-request-commands (&rest rows)
  "Define a command per ROW. Each ROW is (NAME REQUEST-FORM DOCSTRING):
an interactive command NAME that requests REQUEST-FORM, for the next
save to fulfill."
  `(progn
     ,@(mapcar
        (lambda (row)
          (let ((name (nth 0 row))
                (form (nth 1 row))
                (doc  (nth 2 row)))
            `(defun ,name ()
               ,doc
               (interactive)
               (skg--request-view ',form))))
        rows)))

(skg--define-view-request-commands
  ;; Folders ('C-c l'): the relation's folders.
  ;; Each asks; the next save draws what it asked for.
  (skg-show-folderOf-aliases       (folder aliases)
    "Ask for the aliases folder of the headline at point.")
  (skg-show-folderOf-hides (folder hides)
    "Ask for the hide folders (hiderFolder + hiddenFolder).")
  (skg-show-folderOf-follows         (folder follows)
    "Ask for the followsFolder: the notes this one followers, then those that follow it.")
  (skg-show-folderOf-flags flags
    "Ask for the write-protected flags folder of the node at point.")
  (skg-show-folderOf-containers    (folder containers)
    "Ask for the write-protected containerFolder: the nodes that contain this one.
Under each member hangs its containerward chain: its containers, theirs
under them, up to the roots.")
  (skg-show-folderOf-mentioners    (folder mentioners)
    "Ask for the write-protected mentionerFolder: the nodes that link to this one.")
  (skg-show-folderOf-mirroredContent (folder mirroredContent)
    "Ask for the mirroredContentFolder, right after the followsFolder, which is
drawn afresh, its members write-protected: what the node's mirrors
contain that it neither contains nor hides and that you keep nowhere
else, each node once. Last in it, when any, the folder of those the
node hides."))

(defun skg-request-editable-view ()
  "Edit metadata to request a editable view for the headline at point.
On a write-protected headline, the save makes it the node's editable
occurrence and write-protects the one that was, which keeps what it
shows. On an editable headline, the save extends its content editable,
up to the server's initial_node_limit extensions. A buffer may carry
one such request per node."
  (interactive)
  (save-excursion
    (org-back-to-heading t)
    (skg--require-occurrence-at-point "be made editable")
    (when (skg--another-headline-requests-editable-view-p
           (skg--node-id (skg--metadata-sexp-at-point-or-nil)))
      (skg--refuse-at-this-headline
       "whose node already requests an editable view here"
       "Another occurrence of this node already requests an editable view here; the save takes one per node"))
    (skg-edit-metadata-at-point
     `(skg node (viewRequests editableView)))))

(defun skg--another-headline-requests-editable-view-p (gnid)
  "Non-nil when a headline of the current buffer other than the one at
point is an occurrence of GNID that requests an editable view. The
save refuses two such requests for one node."
  (and gnid
       (let ((here (line-beginning-position)))
         (save-excursion
           (save-restriction
             (widen)
             (goto-char (point-min))
             (let ((found nil))
               (while (and (not found)
                           (re-search-forward "^\\*+ (skg" nil t))
                 (let ((sexp (skg--metadata-sexp-at-point-or-nil)))
                   (when (and (/= (line-beginning-position) here)
                              (equal (skg--node-id sexp) gnid)
                              (skg-sexp-subtree-p
                               sexp '(skg (viewRequests editableView))))
                     (setq found t)))
                 (forward-line 1))
               found))))))

(defun skg-request-write-protected ()
  "Edit metadata to request write-protection for the headline at point.
At the next save, the occurrence's own edits are saved first; then the
server makes it write-protected, resyncing its title from the graph,
and makes each of its direct children not affect it, keeping their own
editability and subtrees. A no-op on a write-protected headline.
Requesting an editable view (\\[skg-request-editable-view]) of another
occurrence of the node in the same save moves editability there."
  (interactive)
  (save-excursion
    (org-back-to-heading t)
    (skg--require-occurrence-at-point "be write-protected")
    (skg-edit-metadata-at-point
     `(skg node (viewRequests writeProtectedView)))))

(defun skg-request-write-protected-recursive ()
  "Edit metadata to request write-protection for the headline at point
and its whole content subtree. At the next save, after the subtree's
own edits are saved, the server makes the occurrence and every node of
its content subtree write-protected, each child under them not
affecting its parent."
  (interactive)
  (save-excursion
    (org-back-to-heading t)
    (skg--require-occurrence-at-point "be write-protected")
    (skg-edit-metadata-at-point
     `(skg node (viewRequests writeProtectedSubtreeView)))))

(defun skg-follow-node ()
  "Follow the (owned) node at point: create a private clone that follows it.
This is the explicit counterpart to the implicit foreign follower: it follows a
node you already own, deepening a chain of followers (e.g. E follows D follows C
follows N).

Refuses a headline that is no node's occurrence (a folder, say).
Otherwise stamps (viewRequests follow) into the headline's own (skg node ...) --
targeting the headline's own id, never an (inPlaceOf N) fact it may
carry. The next save answers with the usual follow-confirmation buffer;
Emacs prompts for the clone's repo (unless already specified), then
approve with C-c C-c or decline with C-c C-k. The clone is the node as
it was last saved: edits of the node that the same save carries go to
the node, not to its clone."
  (interactive)
  (save-excursion
    (org-back-to-heading t)
    (skg--require-occurrence-at-point "be followed")
    (skg-edit-metadata-at-point
     `(skg node (viewRequests follow)))))

(provide 'skg-request-views)
