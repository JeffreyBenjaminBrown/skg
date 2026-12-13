;;; skg-link-edit.el --- Edit the skg link at point  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; The link editor. 'skg-edit-link' opens the skg link at
;;; point, [[id:ID][LABEL]], in a buffer of its own
;;; ('skg-link-edit-mode'), the ID on one line and the label on the
;;; next, each editable. C-c C-c ('skg-link-edit--apply') writes the
;;; link back in place of the old one, asking first if the ID changed,
;;; since a link to another node is no longer the same link; C-c C-k,
;;; or killing the buffer, cancels. It works in any buffer that can
;;; hold a skg link: a content view, the diff view, the report buffer
;;; (whose read-only text it writes through) and a .skg file. It finds
;;; the link by its text, not through Org, so a .skg file, which is
;;; not in org-mode, serves too. A link with no label gets one if the
;;; label line is filled in; an emptied label line leaves [[id:ID]].
;;; It is on C-c v m: in a view, 'skg-view-metadata-or-link' opens the
;;; link editor on a link and the metadata editor anywhere else; in the
;;; report buffer and a .skg file, which have no metadata editor, C-c v m
;;; runs 'skg-edit-link' itself.
;;;
;;; Code:

(require 'skg-keymaps-and-aliases) ; for skg-link-edit-mode-map
(require 'subr-x)
(require 'thingatpt)

(defconst skg-link-edit--link-re
  "\\[\\[id:\\([^]\n]*\\)\\]\\(?:\\[\\([^]\n]*\\)\\]\\)?\\]"
  "An id link: group 1 its ID, group 2 its label, if it has one.")

(defconst skg-link-edit--buffer-name "*skg link editor*")

(defvar-local skg-link-edit--source nil
  "The buffer the link came from.")

(defvar-local skg-link-edit--start nil
  "A marker at the start of the link in the source buffer.")

(defvar-local skg-link-edit--end nil
  "A marker at the end of the link in the source buffer.")

(defvar-local skg-link-edit--old-id nil
  "The ID the link had when the editor opened.")

(defvar-local skg-link-edit--old-text nil
  "The link's text when the editor opened.")


(define-minor-mode skg-link-edit-mode
  "Minor mode of the link editor.
\\<skg-link-edit-mode-map>
\\[skg-link-edit--apply] writes the link back; \\[skg-link-edit--cancel] cancels."
  :lighter " Link-Edit"
  :keymap skg-link-edit-mode-map)

(defun skg-link-edit--link-at-point ()
  "The id link point is on, as (START END ID LABEL), LABEL nil when
it has none; else nil."
  (save-match-data
    (when (thing-at-point-looking-at skg-link-edit--link-re
                                     (max 1 (- (line-end-position)
                                               (line-beginning-position))))
      (list (match-beginning 0) (match-end 0)
            (match-string-no-properties 1)
            (match-string-no-properties 2)))))

(defun skg-link-edit--text (id label)
  "The link to ID labeled LABEL; with an empty LABEL, no label."
  (if (string-empty-p label)
      (format "[[id:%s]]" id)
    (format "[[id:%s][%s]]" id label)))

(defun skg-edit-link ()
  "Edit the skg link at point: its ID on one line, its label on the
next. C-c C-c writes it back, asking first if the ID changed; C-c C-k
cancels."
  (interactive)
  (let (( link (skg-link-edit--link-at-point) ))
    (unless link
      (user-error "Point is on no skg link ([[id:...]])"))
    (let* (( source (current-buffer) )
           ( start (copy-marker (nth 0 link)) )
           ( end (copy-marker (nth 1 link) t) )
           ( id (nth 2 link) )
           ( label (or (nth 3 link) "") )
           ( old-text (buffer-substring-no-properties (nth 0 link) (nth 1 link)) )
           ( editor (get-buffer-create skg-link-edit--buffer-name) ))
      (with-current-buffer editor
        (let (( inhibit-read-only t ))
          (erase-buffer)
          (fundamental-mode)
          (insert "ID: " id "\n" "Label: " label "\n"))
        (skg-link-edit-mode 1)
        (setq skg-link-edit--source source
              skg-link-edit--start start
              skg-link-edit--end end
              skg-link-edit--old-id id
              skg-link-edit--old-text old-text
              header-line-format
              (substitute-command-keys
               "\\<skg-link-edit-mode-map>Edit the ID or the label. \\[skg-link-edit--apply] writes the link back, \\[skg-link-edit--cancel] cancels."))
        (goto-char (point-min))
        (search-forward "Label: " nil t))
      (pop-to-buffer editor))))

(declare-function skg-view-metadata "skg-sexpr-edit" ())

(defun skg-view-metadata-or-link ()
  "On a skg link, edit the link (`skg-edit-link'); anywhere else on a
headline, edit the headline's metadata (`skg-view-metadata')."
  (interactive)
  (if (skg-link-edit--link-at-point)
      (skg-edit-link)
    (skg-view-metadata)))

(defun skg-link-edit--field (name)
  "The text after NAME's prefix in the editor, trimmed; nil if the
line is missing."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward (format "^%s:[ \t]*\\(.*\\)$" name) nil t)
      (string-trim (match-string-no-properties 1)))))

(defun skg-link-edit--apply ()
  "Write the edited link back in place of the old one, asking first
if its ID changed. Refuses when the source buffer is gone, or its link
changed meanwhile, or the ID is empty or holds whitespace or brackets."
  (interactive)
  (let (( id (skg-link-edit--field "ID") )
        ( label (skg-link-edit--field "Label") )
        ( source skg-link-edit--source )
        ( start skg-link-edit--start )
        ( end skg-link-edit--end ))
    (unless (and id label)
      (user-error "Keep the \"ID:\" and \"Label:\" lines"))
    (unless (string-match-p "\\`[^][ \t\n]+\\'" id)
      (user-error "An ID cannot be empty, nor hold whitespace or brackets"))
    (when (string-match-p "[][]" label)
      (user-error "A label cannot hold brackets"))
    (unless (buffer-live-p source)
      (user-error "The buffer this link came from is no longer open"))
    (unless (equal skg-link-edit--old-text
                   (with-current-buffer source
                     (buffer-substring-no-properties start end)))
      (user-error "The link changed in its buffer since the editor opened"))
    (when (and (not (equal id skg-link-edit--old-id))
               (not (yes-or-no-p
                     (format "Change the link's ID from %s to %s? "
                             skg-link-edit--old-id id))))
      (user-error "Not written; the editor is still open"))
    (let (( text (skg-link-edit--text id label) ))
      (with-current-buffer source
        ;; The report buffer is read-only as a whole; a view's
        ;; read-only text properties are still respected.
        (let (( inhibit-read-only buffer-read-only ))
          (save-excursion
            (goto-char start)
            (delete-region start end)
            (insert text)))))
    (skg-link-edit--close)))

(defun skg-link-edit--cancel ()
  "Close the link editor, writing nothing."
  (interactive)
  (skg-link-edit--close))

(defun skg-link-edit--close ()
  (let (( editor (current-buffer) ))
    (quit-window nil)
    (kill-buffer editor)))

(provide 'skg-link-edit)

;;; skg-link-edit.el ends here
