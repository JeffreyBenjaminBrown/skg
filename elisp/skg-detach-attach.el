;;; skg-detach-attach.el --- Detach a headline from its parent's list, or attach it  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Take a headline out of its parent's list, or put it back, at the
;;; next save: 'skg-detach' (C-c s t) writes 'noClaim' on the headline
;;; at point, 'skg-attach' (C-c s a) removes it ('skg--set-claim' does
;;; both). Neither saves. Until the save, a detached child is a pending
;;; detachment ('skg--pending-detachment-p',
;;; 'skg--pending-detachment-at-point-p'), which the heralds
;;; ('heralds-minor-mode.el') and the herald descriptions
;;; ('skg-request-describe-heralds.el') ask about;
;;; 'skg--reads-claims-p' says whether a parent reads its children's
;;; claims at all. Reading and writing the metadata itself is
;;; 'skg-metadata.el's ('skg--claims-membership-p' says whether a
;;; headline claims). Its Neovim twin is
;;; 'nvim/lua/skg/detach_attach.lua'.
;;;
;;; Code:

(require 'org)
(require 'skg-metadata)
(require 'skg-metadata-fields)
(require 'skg-sexpr-search)
(require 'skg-shared)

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

;;; A pending detachment
;;; A child the user marked 'noClaim' under an editable parent stays
;;; in the buffer but leaves the parent's list at the next save. Until
;;; then it is warranted and claims nothing, which no part of its own
;;; metadata says, so the heralds ask here and render it as a request.

(defun skg--pending-detachment-p (metadata-sexp parent-sexp grandparent-sexp)
  "Non-nil when METADATA-SEXP, under a parent with PARENT-SEXP whose own
parent has GRANDPARENT-SEXP, is a pending detachment: it carries
'noClaim', the graph warrants it, and its parent is editable. In a
followed-and-followers folder, where a follower the viewparent does not follow claims
nothing too, it must also be a note the viewparent still follows
\(`skg--followed-by-its-folders-viewparent-p'): a detached followee or
mutual."
  (and (consp metadata-sexp)
       (memq 'noClaim (cdr metadata-sexp))
       (skg--warranted-by-the-graph-p metadata-sexp)
       (skg--reads-claims-p parent-sexp grandparent-sexp)
       (or (not (eq (skg--folder-atom parent-sexp) 'followsFolder))
           (skg--followed-by-its-folders-viewparent-p metadata-sexp))))

(defun skg--followed-by-its-folders-viewparent-p (metadata-sexp)
  "Non-nil when METADATA-SEXP, a member of a folder, names its folder's
viewparent (ancestor generation 2) among the notes following it:
'(view (rels (follows (in N (ancestors ... 2 ...)))))'."
  (let ((in-side (skg-sexp-cdr-at-path metadata-sexp '(skg view rels follows in))))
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

(provide 'skg-detach-attach)
