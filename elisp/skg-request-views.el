;;; skg-request-views.el --- View requests: folders, editability  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Commands that ask the server to show more of the headline at
;;; point, or to show it differently, by adding a (viewRequests ...)
;;; atom to its metadata, which the next save fulfills. None of them
;;; saves: each leaves the buffer modified, for the user's save. The
;;; folder commands ('skg--request-view') are
;;; 'skg-show-folderOf-aliases' (C-c l a), 'skg-show-folderOf-hides'
;;; (C-c l h), 'skg-show-foldersOf-flock' (C-c l f),
;;; 'skg-show-folderOf-flags' (C-c l p),
;;; 'skg-show-folderOf-containers' (C-c l c) and
;;; 'skg-show-folderOf-mentioners' (C-c l m). (folder RELNAME)
;;; builds both folders of the relation (one for containers and
;;; mentioners; aliases and flags are no relation and build one; the
;;; flock's request, (folder mirroredContent), builds the
;;; flock folder, drawn afresh, its members
;;; write-protected, and right after it the mirrored-content folder). A containers folder carries, under each member, that
;;; member's containerward chain: its containers, theirs under them,
;;; up to the roots. See docs/COMMANDS.org, "C-c l".
;;;
;;; The others are the editable-view and write-protect requests,
;;; 'skg-request-editable-view' (C-c s e, alias 'skg-request-editable'),
;;; 'skg-request-write-protected' (C-c s w) and
;;; 'skg-request-write-protected-recursive' (C-c s W).
;;; Writing the atom is 'skg-metadata.el's
;;; ('skg-edit-metadata-at-point').
;;;
;;; Code:

(require 'skg-metadata)
(require 'skg-buffer)
(require 'org)
(require 'org-element)

(defconst skg--diffView-flock-only-message
  "In the diff view the save draws the flock folder alone, without the mirrored-content folder it would draw elsewhere."
  "Said when the flock is asked for in a buffer of the diff view.")

(defun skg--request-view (view-request)
  "Request VIEW-REQUEST for the headline at point, which the next save
fulfills. VIEW-REQUEST is a request form -- (folder RELNAME), or a bare
symbol such as flags -- spliced into a (viewRequests ...) atom via
`skg-edit-metadata-at-point'. Asking for the flock in a buffer of the
diff view says that the save will draw no mirrored-content folder."
  (save-excursion
    (org-back-to-heading t)
    (skg--require-occurrence-at-point "show a folder")
    (skg-edit-metadata-at-point
     `(skg node (viewRequests ,view-request))))
  (when (and skg-diffView-buffer-kind
             (equal view-request '(folder mirroredContent)))
    (message "%s" skg--diffView-flock-only-message)))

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
  (skg-show-folderOf-flags flags
    "Ask for the write-protected flags folder of the node at point.")
  (skg-show-folderOf-containers    (folder containers)
    "Ask for the write-protected containerFolder: the nodes that contain this one.
Under each member hangs its containerward chain: its containers, theirs
under them, up to the roots.")
  (skg-show-folderOf-mentioners    (folder mentioners)
    "Ask for the write-protected mentionerFolder: the nodes that mention this one.")
  (skg-show-foldersOf-flock (folder mirroredContent)
    "Ask for the node's flock: the flockFolder, drawn afresh even when
empty, its members write-protected, and right after it the
mirroredContentFolder, what the node's mirrors contain that it neither
contains nor hides and that you keep nowhere else, each node once.
Last in that, when any, the folder of those the node hides."))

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

(provide 'skg-request-views)
