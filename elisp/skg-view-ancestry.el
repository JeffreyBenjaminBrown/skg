;;; skg-view-ancestry.el --- Show the outline ancestry of a headline  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; 'skg-view-ancestry' (C-c v a) shows, in a new view, only the
;;; outline ancestry of the headline at point: its parent, grandparent,
;;; etc. up to the top level, plus the headline itself. The view,
;;; *Ancestry: TITLE* (or *Ancestry (vnid X): TITLE*), is an ordinary
;;; skg view, opened as an empty one is ('skg-open-org-buffer-from-text'),
;;; with each node in it write-protected, so a save there changes
;;; nothing of them. For the graph edges that join those notes, see
;;; 'skg-push-ancestry.el'.
;;;
;;; It works from any org buffer; a headline with no metadata stands in
;;; the view as a new one would, which a save there would create.
;;; For instance, if you called this function from "e" in the
;;; following buffer:
;;;   * a
;;;   ** b
;;;   ** c
;;;   *** d
;;;   *** e
;;;   *** f
;;; it would leave that buffer unchanged,
;;; but open a new one containing only this:
;;;   * a
;;;   ** c
;;;   *** e
;;;
;;; Code:

(require 'org)
(require 'skg-buffer)

(defun skg-view-ancestry--buffer-name (headline-text)
  "The name of the ancestry buffer of the headline HEADLINE-TEXT:
'*Ancestry (vnid X): TITLE*' when its skg metadata carries (vnid X),
else '*Ancestry: TITLE*'. TITLE excludes the metadata."
  (let* ((parts (skg-split-as-stars-metadata-title headline-text))
         (metadata-text (nth 1 parts))
         (title (if parts (nth 2 parts) headline-text))
         (vnid (and parts (not (string-empty-p metadata-text))
                    (skg--metadata-vnid
                     (ignore-errors (skg--read-metadata metadata-text))))))
    (if vnid
        (format "*Ancestry (vnid %s): %s*" vnid title)
      (format "*Ancestry: %s*" title))))

(defun skg-view-ancestry--write-protected (heading)
  "HEADING, the text of a headline after its stars, with the atom
`writeProtected' in its metadata, where the server writes it, when that
metadata names a node. Any other headline's text is returned as it is."
  (let* ((split (skg-split-as-stars-metadata-title (concat "* " heading)))
         (sexp (and split (not (string-empty-p (nth 1 split)))
                    (ignore-errors (skg--read-metadata (nth 1 split))))))
    (if (not (and (eq (car-safe sexp) 'skg) (memq 'node sexp)
                  (not (memq 'writeProtected sexp))))
        heading
      (concat (skg--print-metadata
               (skg--metadata-with-part-at-its-rank sexp 'writeProtected))
              " " (nth 2 split)))))

(defun skg-view-ancestry ()
  "Open a new view showing only the ancestry of the headline at point:
the headline and all its ancestors, from the root down, each node
write-protected (`skg-view-ancestry--write-protected')."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in an org-mode buffer"))
  (let ((ancestry '())
        (buffer-name nil))
    (save-excursion
      (condition-case nil
          (unless (org-at-heading-p)
            (org-back-to-heading t))
        (error (user-error "Not on a headline")))
      (setq buffer-name (skg-view-ancestry--buffer-name
                         (skg-get-current-headline-text)))
      ;; Collect current headline and all ancestors
      (while (progn
               (push (cons (org-current-level)
                           (org-get-heading t t t t))
                     ancestry)
               (condition-case nil
                   (progn (outline-up-heading 1 t) t)
                 (error nil)))))
    (skg-open-org-buffer-from-text
     nil
     (mapconcat (lambda (item)
                  (concat (make-string (car item) ?*) " "
                          (skg-view-ancestry--write-protected (cdr item))
                          "\n"))
                ancestry "")
     buffer-name)))

(provide 'skg-view-ancestry)
