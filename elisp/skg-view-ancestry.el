;;; skg-view-ancestry.el --- Show the outline ancestry of a headline  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; 'skg-view-ancestry' (C-c v a) shows, in a new view, only the
;;; outline ancestry of the headline at point: its parent, grandparent,
;;; etc. up to the top level, plus the headline itself. The view,
;;; *Ancestry: TITLE* (or *Ancestry (vnid X): TITLE*), is an ordinary
;;; skg view, with each node in it write-protected, so a save there
;;; changes nothing of them. For the graph edges that join those notes,
;;; see 'skg-push-ancestry.el'.
;;;
;;; From a view the server holds, where the headline and each of its
;;; ancestors has a viewnode ID, the server draws the view ("ancestry
;;; view", 'server/serve/handlers/ancestry_view.rs') from its copy of
;;; the view, and holds it, so its heralds are drawn as any view's are.
;;; It shows the ancestry as the server last drew it: an unsaved edit
;;; is not in it, and when the buffer has one, a message says so
;;; ('skg-view-ancestry--dirty-warning'). Otherwise, or when the server cannot (an unsaved edit
;;; moved a headline of the chain), the view is built from this
;;; buffer's text, opened as an empty one is
;;; ('skg-open-org-buffer-from-text'), and its heralds are drawn from
;;; each headline's metadata alone ('heralds--draw-without-a-view').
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
(require 'skg-client)
(require 'heralds-minor-mode)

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

(defun skg-view-ancestry--vnid (heading)
  "The viewnode ID HEADING carries, a string, or nil. HEADING is the
text of a headline after its stars."
  (let* ((split (skg-split-as-stars-metadata-title (concat "* " heading)))
         (metadata (and split (not (string-empty-p (nth 1 split)))
                        (ignore-errors (skg--read-metadata (nth 1 split)))))
         (vnid (and metadata (skg--metadata-vnid metadata))))
    (and vnid (format "%s" vnid))))

(defun skg-view-ancestry ()
  "Open a new view showing only the ancestry of the headline at point:
the headline and all its ancestors, from the root down, each node
write-protected. The server draws it when it can
\(`skg-view-ancestry--request'); else it is built from this buffer's
text (`skg-view-ancestry--from-text')."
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
    (let ((vnids (mapcar (lambda (item) (skg-view-ancestry--vnid (cdr item)))
                         ancestry)))
      (if (and (bound-and-true-p skg-view-id)
               (not (memq nil vnids))
               (condition-case nil (skg-tcp-connect-to-rust) (error nil)))
          (skg-view-ancestry--request skg-view-id vnids ancestry buffer-name
                                      (buffer-modified-p))
        (skg-view-ancestry--from-text ancestry buffer-name)))))

(defconst skg-view-ancestry--dirty-warning
  "Dirty edits not reflected; this view is from the server."
  "What `skg-view-ancestry' says when the server drew the view and the
buffer it came from has unsaved edits, which the server's copy lacks.")

(defun skg-view-ancestry--request (source-view vnids ancestry buffer-name
                                               &optional dirty)
  "Ask the server for the ancestry view of the headlines VNIDS name in
SOURCE-VIEW, from the top level down, and open it as BUFFER-NAME,
warning (`skg-view-ancestry--dirty-warning') when DIRTY, the source
buffer having unsaved edits, which the server's view lacks. When
the server cannot draw it, build it from ANCESTRY, the (LEVEL . HEADING)
of each, instead (`skg-view-ancestry--from-text'). The reply opens the
buffer as soon as it comes, before the view's heralds, which need it."
  (let ((view-id (org-id-uuid)))
    (skg-register-response-handler
     'content-view
     (lambda (_tcp-proc payload)
       (let* ((answer (condition-case nil (car (read-from-string payload))
                        (error nil)))
              (content (cadr (assq 'content answer)))
              (errors (cadr (assq 'errors answer))))
         (if (and (stringp content) (not (string-empty-p content)) (null errors))
             (progn
               (skg-open-org-buffer-from-text nil content buffer-name view-id)
               (when dirty (message "%s" skg-view-ancestry--dirty-warning)))
           (skg-view-ancestry--from-text ancestry buffer-name))))
     t)
    (skg-send-request-line
     (skg-tcp-connect-to-rust)
     (concat (prin1-to-string `((request . "ancestry view")
                                (source-view . ,source-view)
                                (view-id . ,view-id)
                                (vnids ,@vnids)))
             "\n"))))

(defun skg-view-ancestry--from-text (ancestry buffer-name)
  "Open BUFFER-NAME, a view the server does not hold, of ANCESTRY: each
headline's (LEVEL . HEADING), from the top level down, each node
write-protected (`skg-view-ancestry--write-protected'), its heralds
drawn from its metadata alone (`heralds--draw-without-a-view')."
  (skg-open-org-buffer-from-text
   nil
   (mapconcat (lambda (item)
                (concat (make-string (car item) ?*) " "
                        (skg-view-ancestry--write-protected (cdr item))
                        "\n"))
              ancestry "")
   buffer-name)
  (heralds--draw-without-a-view))

(provide 'skg-view-ancestry)
