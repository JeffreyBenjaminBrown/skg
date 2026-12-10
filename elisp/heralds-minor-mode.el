;;; heralds-minor-mode.el --- Draw headline metadata as heralds  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Draw the heralds -- the short colored tokens a view shows in place
;;; of each headline's '(skg ...)' metadata. 'skg-open-org-buffer-from-text'
;;; ('skg-buffer.el') turns 'heralds-minor-mode' on in every view;
;;; 'skg-view-heralds-mode' (C-c v h), its alias, turns it off and on.
;;;
;;; The server draws them, by a scheme of the Haskell herald script it
;;; runs ('server/serve/view_heralds.rs', 'heralds/'; 'docs/heralds.org',
;;; "Herald schemes"), and sends each view's heralds, unprompted,
;;; whenever they change ('heralds--receive-view-heralds'). This file
;;; keeps them by the metadata of the headline each belongs to, which
;;; holds its viewnode ID ('heralds--drawn'), and puts each in an
;;; overlay over its metadata ('heralds-apply-to-line'). The script may
;;; give a headline a color too, which the overlay carries as
;;; `skg-headline-color' and 'skg-buffer.el' draws its stars and title
;;; in ('skg--headline-color-face'). Until a view's
;;; first heralds come, its metadata is hidden by pending overlays. A
;;; headline whose metadata the user edits shows it as it is, until
;;; the save or redraw that sends its herald again; an undo brings the
;;; herald back. 'heralds-after-change' redraws the lines an edit
;;; touches, never letting a quit or an error escape, since Emacs
;;; answers that by dropping all of a buffer's change hooks;
;;; 'heralds-ensure-intact', run after each command, restores them if
;;; anything else's failure did. Choosing a buffer's scheme is
;;; 'skg-request-view-heralds.el's. The faces of the herald styles, from
;;; 'shared/herald-styles.json', are defined here
;;; ('heralds--define-style-faces'). The skgrepo label table, which link
;;; annotations use, arrives with the herald rules
;;; ('skg-request-herald-rules.el'). Saying what each herald means is
;;; 'skg-request-describe-heralds.el's. Covering what a flock-folder
;;; member restates is 'skg-follow-dedup.el's, which this file refreshes
;;; beside its own overlays. Rewriting only the changed headlines is
;;; 'skg-redraw-delta.el's, which re-heralds the lines itself. The
;;; metadata editor ('skg-sexpr-edit.el') draws its per-field hints
;;; with 'heralds-draw-metadata'.
;;;
;;; PITFALL: ORPHANED OVERLAYS
;;; Switching major modes (e.g. org -> text -> org) kills all
;;; buffer-local variables. But the overlay objects themselves are
;;; attached to the buffer and survive it, still setting 'display'
;;; properties on the text. So no list of them is kept: every overlay
;;; we create is tagged with (overlay-put ov 'heralds t), and the
;;; clearing functions find them by that property
;;; ('skg-delete-overlays-tagged', 'skg-overlays.el'). Finding them so is
;;; also fast: 'overlays-in' reads only the overlays of its region,
;;; where a list would be scanned whole at every edit.
;;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'skg-metadata)
(require 'skg-shared)
(require 'skg-overlays)
(require 'skg-follow-dedup)

(defvar heralds--skgrepo-labels nil
  "The skgrepo label table, an alist of (REPO . LABEL) strings, which
the server sends beside the herald rule table as `(skgrepoLabels
(\"REPO\" \"LABEL\")...)'. A `repoBoundary' renders as \"⌂:LABEL\",
LABEL looked up by the node's nodeRepo, or the nodeRepo itself when
the table lacks it.")

(defvar heralds--foreign-skgrepos nil
  "The skgrepos the user does not own, a list of name strings: those
whose entry in the label table ends in `foreign'. A home herald styles
the label of each such skgrepo `foreignSkgrepo', and so does a link
annotation (`skg-link-annotations--paint').")

(defun heralds-install-skgrepo-labels (labels-form)
  "Install LABELS-FORM, `(skgrepoLabels (REPO LABEL [foreign])...)', as
the skgrepo label table and `heralds--foreign-skgrepos'. Called with
the herald rule table by the connect-time fetch, and by tests."
  (unless (eq (car-safe labels-form) 'skgrepoLabels)
    (error "heralds-install-skgrepo-labels: not a label table: %S"
           labels-form))
  (setq heralds--skgrepo-labels
        (mapcar (lambda (entry)
                  (cons (format "%s" (car entry)) (format "%s" (cadr entry))))
                (cdr labels-form)))
  (setq heralds--foreign-skgrepos
        (delq nil (mapcar (lambda (entry)
                            (and (memq 'foreign (cddr entry))
                                 (format "%s" (car entry))))
                          (cdr labels-form)))))

(defun heralds-foreign-skgrepo-p (repo)
  "Whether the skgrepo named REPO, a string or symbol, is one the user
does not own. A skgrepo a nonempty label table lacks counts as
foreign: the config names every owned one."
  (let ((repo (format "%s" repo)))
    (and (or (member repo heralds--foreign-skgrepos)
             (and heralds--skgrepo-labels
                  (not (assoc repo heralds--skgrepo-labels))))
         t)))

;;; The heralds the server draws

(defvar-local heralds-scheme "default"
  "The herald scheme this buffer's heralds are drawn by: the name of a
scheme of the herald script the server runs ('docs/heralds.org',
\"Herald schemes\"). `skg-heralds-cycle-scheme' and
`skg-heralds-choose-scheme' set it, for this buffer only.")
(put 'heralds-scheme 'permanent-local t) ;; a buffer keeps it through a change of major mode

(defvar-local heralds--drawn nil
  "The heralds the server drew for this buffer, by the metadata of the
headline each belongs to, a string: each a display string, or nil for
a headline drawn as its metadata. Nil until the first come.")
(put 'heralds--drawn 'permanent-local t)

(defvar-local heralds--by-vnid nil
  "The last herald the server drew for each headline of this buffer
with a viewnode ID: a hash table from the ID, a string, to (METADATA .
DISPLAY), METADATA the text it was drawn for. A headline whose metadata
the user changed keeps it, with its requests made current
\(`heralds--while-edited'), until the server draws it anew.")
(put 'heralds--by-vnid 'permanent-local t)

(defvar-local heralds--colors nil
  "The color the server gave each headline of this buffer, \"#rrggbb\",
by its metadata, a string; and by its viewnode ID, for while the user
edits the metadata: (BY-METADATA . BY-VNID), two hash tables.")
(put 'heralds--colors 'permanent-local t)

(defvar-local heralds--color-by-level nil
  "The color of each level of this buffer's headlines, as the server
last gave a headline of that level one: a hash table from a level, the
count of its stars, to \"#rrggbb\". The default coloring depends on
depth alone, so a headline the server has not drawn yet, one the user
just typed, takes its level's color (`heralds--color-of-level').")
(put 'heralds--color-by-level 'permanent-local t)

(defun heralds--color-of-level (level)
  "The color of LEVEL's headlines (`heralds--color-by-level'), or, when
none of them has one, that of the deepest shallower level that has
one; nil if none does."
  (when heralds--color-by-level
    (or (gethash level heralds--color-by-level)
        (let ((best nil))
          (maphash (lambda (other color)
                     (when (and (< other level) (or (null best) (> other (car best))))
                       (setq best (cons other color))))
                   heralds--color-by-level)
          (cdr best)))))

(defun heralds--color-of (text)
  "The color the server gave the headline whose metadata is TEXT, or
that had TEXT's viewnode ID; nil if none."
  (when heralds--colors
    (or (gethash text (car heralds--colors))
        (let ((vnid (heralds--vnid-of-text text)))
          (and vnid (gethash vnid (cdr heralds--colors)))))))

(defun heralds--vnid-of-text (text)
  "The viewnode ID in TEXT, a headline's metadata, as a string, or nil."
  (and (string-match "(vnid \"?\\([^ )\"]+\\)" text)
       (match-string 1 text)))

(defun heralds--request-texts (sexp)
  "The text of each request in SEXP's '(editRequest ...)', SEXP a
headline's metadata, as the default scheme draws it: \"request:delete\",
\"request:~REPO\", \"request:processed:node\", ... A request to mark
changes processed or unprocessed is one text for each object it names."
  (mapcan
   (lambda (part)
     (pcase part
       (`(,(and kind (or 'processed 'unprocessed)) . ,objects)
        (if objects
            (mapcar (lambda (object) (format "request:%s:%s" kind object)) objects)
          (list (format "request:%s" kind))))
       (_ (list (heralds--request-text part)))))
   (cdr (assq 'editRequest (cdr-safe sexp)))))

(defun heralds--request-text (part)
  "The text of PART, one request of an '(editRequest ...)' other than
to mark changes processed or unprocessed (`heralds--request-texts')."
  (pcase part
    ('delete "request:delete")
    ('restoreRel "request:restore membership")
    ('restoreNode "request:restore node")
    ('stripAttribution "request:strip attribution")
    (`(merge ,id) (format "request:merge:%s" id))
    (`(relRepo ,repo) (format "request:~%s" repo))
    (`(flag noSearchMatching true) "request:no search matching")
    (`(flag noSearchMatching false) "request:search matching")
    ((pred consp) (concat "request:" (mapconcat (lambda (x) (format "%s" x)) part ":")))
    (_ (format "request:%s" part))))

(defun heralds--view-request-texts (sexp)
  "The text of each request in SEXP's '(viewRequests ...)', SEXP a
headline's metadata, as the default scheme draws it: \"req:folder:NAME\",
\"req:flags\", \"req:editable\", ..."
  (mapcan
   (lambda (part)
     (pcase part
       (`(folder . ,names) (mapcar (lambda (name) (format "req:folder:%s" name)) names))
       ('flags (list "req:flags"))
       ('editableView (list "req:editable"))
       ('writeProtectedView (list "req:write-protected"))
       ('writeProtectedSubtreeView (list "req:write-protected-subtree"))
       (_ (list (format "req:%s" part)))))
   (cdr (assq 'viewRequests (cdr-safe sexp)))))

(declare-function skg--pending-detachment-at-point-p "skg-detach-attach" ())

(defun heralds--requests-on-line (sexp)
  "The requests SEXP, the metadata of the headline at point, makes, as
the default scheme draws them: \"detach\" when it is a pending
detachment (`skg--pending-detachment-at-point-p'), its edit requests
and its view requests."
  (append (and (memq 'noClaim (cdr-safe sexp))
               (fboundp 'skg--pending-detachment-at-point-p)
               (skg--pending-detachment-at-point-p)
               (list "detach"))
          (heralds--request-texts sexp)
          (heralds--view-request-texts sexp)))

(defun heralds--without-text (display text)
  "DISPLAY, a herald's display string, without its first TEXT and the
space beside it; DISPLAY when it lacks TEXT."
  (let ((at (string-search text display)))
    (if (not at)
        display
      (let ((before (substring display 0 at))
            (after (substring display (+ at (length text)))))
        (cond ((string-suffix-p " " before) (concat (substring before 0 -1) after))
              ((string-prefix-p " " after) (concat before (substring after 1)))
              (t (concat before after)))))))

(defun heralds--while-edited (text sexp)
  "What the headline at point, whose metadata the user changed to TEXT,
reading as SEXP, shows until the server draws it anew: the herald it
last had, its old requests taken out and its current ones appended
\(`heralds--requests-on-line'), in the style nonstandard. Nil, to show
the metadata, when it had none and asks nothing."
  (let* ((vnid (heralds--vnid-of-text text))
         (old (and vnid heralds--by-vnid (gethash vnid heralds--by-vnid)))
         (base (or (cdr old) ""))
         (requests (heralds--requests-on-line sexp))
         (face (heralds--style-face "nonstandard")))
    (when old
      (condition-case nil
          (let ((old-sexp (car (read-from-string (car old)))))
            (dolist (request (append (and (memq 'noClaim (cdr-safe old-sexp)) (list "detach"))
                                     (heralds--request-texts old-sexp)
                                     (heralds--view-request-texts old-sexp)))
              (setq base (heralds--without-text base request))))
        (error nil)))
    (let ((shown (string-join
                  (seq-remove #'string-empty-p
                              (cons base (mapcar (lambda (r) (if face (propertize r 'face face) r))
                                                 requests)))
                  " ")))
      (and (not (string-empty-p shown)) shown))))

(defvar heralds--failures-reported nil
  "The failure messages already shown, so that each shows once.")

(defun heralds-install (buffer drawn &optional complete of-headlines colors)
  "Keep DRAWN, an alist of (METADATA . RUNS), as heralds of BUFFER, and
redraw its heralds. METADATA is a headline's metadata as a string, and
RUNS its herald's runs, each (TEXT STYLE), STYLE nil for plain text,
or nil for a headline drawn as its metadata. With COMPLETE, DRAWN
replaces every herald BUFFER had. With OF-HEADLINES, DRAWN is of
headlines of a view, each kept by its viewnode ID too, for while the
user edits it (`heralds--by-vnid'). COLORS, an alist of (METADATA
. COLOR), are the colors of those headlines the server gave one."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (or complete (not heralds--drawn))
        (setq heralds--drawn (make-hash-table :test 'equal)
              heralds--by-vnid (make-hash-table :test 'equal)
              heralds--colors (cons (make-hash-table :test 'equal)
                                    (make-hash-table :test 'equal))
              heralds--color-by-level (make-hash-table)
              heralds--edits-asked nil))
      (dolist (entry drawn) ;; a headline drawn anew loses its old color
        (remhash (car entry) (car heralds--colors))
        (let ((vnid (heralds--vnid-of-text (car entry))))
          (when vnid (remhash vnid (cdr heralds--colors)))))
      (dolist (entry colors)
        (puthash (car entry) (cdr entry) (car heralds--colors))
        (let ((vnid (heralds--vnid-of-text (car entry))))
          (when vnid (puthash vnid (cdr entry) (cdr heralds--colors)))))
      (dolist (entry drawn)
        (let ((display (heralds--display-string (cdr entry)))
              (vnid (heralds--vnid-of-text (car entry))))
          (puthash (car entry) display heralds--drawn)
          (when (and vnid of-headlines)
            (puthash vnid (cons (car entry) display) heralds--by-vnid))))
      (when (bound-and-true-p heralds-minor-mode)
        (heralds--redraw-buffer)
        (when colors ;; the headlines typed meanwhile take their levels' colors
          (font-lock-flush))))))

(defun heralds--receive-view-heralds (_tcp-proc payload)
  "Keep the heralds of PAYLOAD, a view-heralds message the server sends
unprompted ('server/serve/view_heralds.rs'), in the buffer of its view.
Each herald is keyed by the metadata of the headline whose viewnode ID
it names, as the buffer shows it now. A failure is reported once, and
the buffer's metadata shown."
  (let* ((message (condition-case nil (car (read-from-string payload))
                    (error nil)))
         (view (cadr (assq 'view message)))
         (buffer (and view (heralds--buffer-of-view (format "%s" view)))))
    (when buffer
      (if (assq 'error message)
          (progn
            (heralds--report-failure (format "%s" (cadr (assq 'error message))))
            (heralds-install buffer nil t))
        (let ((by-vnid (make-hash-table :test 'equal))
              (color-by-vnid (make-hash-table :test 'equal)))
          (dolist (entry (cdr (assq 'heralds message)))
            (puthash (format "%s" (car entry)) (cadr entry) by-vnid)
            (when (stringp (nth 2 entry))
              (puthash (format "%s" (car entry)) (nth 2 entry) color-by-vnid)))
          (heralds-install
           buffer
           (with-current-buffer buffer
             (heralds--metadata-by-vnid
              (lambda (vnid metadata)
                (let ((runs (gethash vnid by-vnid 'absent)))
                  (unless (eq runs 'absent) (cons metadata runs))))))
           (eq (cadr (assq 'complete message)) t)
           t
           (with-current-buffer buffer
             (heralds--metadata-by-vnid
              (lambda (vnid metadata)
                (let ((color (gethash vnid color-by-vnid)))
                  (and color (cons metadata color))))))))))))

(defvar skg-view-id) ;; skg-buffer.el

(defun heralds--buffer-of-view (view)
  "The live buffer whose `skg-view-id' is VIEW, a string, or nil."
  (and (boundp 'skg-view-id)
       (seq-find (lambda (buffer)
                   (equal (buffer-local-value 'skg-view-id buffer) view))
                 (buffer-list))))

(defun heralds--metadata-by-vnid (f)
  "Of each headline of this buffer with a viewnode ID, what F makes of
its ID and its metadata, both strings, the nil ones left out."
  (let ((found nil))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^\\*+ +(skg" nil t)
        (let ((metadata (skg--metadata-on-line)))
          (when metadata
            (let ((vnid (cadr (assq 'vnid (cdr (nth 2 metadata))))))
              (when vnid
                (let ((it (funcall f (format "%s" vnid)
                                   (buffer-substring-no-properties
                                    (nth 0 metadata) (nth 1 metadata)))))
                  (when it (push it found)))))))
        (forward-line 1)))
    (nreverse found)))

;;; Edited metadata, and buffers of no view

(defvar-local heralds--edited nil
  "The metadata of this buffer's headlines that the server drew no
herald for, as when the user edited it, not yet asked for: a hash table
from the metadata, a string, to its viewnode ID, a string, or nil.")

(defvar-local heralds--edits-asked nil
  "The metadata, by text, whose heralds were asked for since the
server last sent the buffer's heralds whole: a hash table.")

(defvar-local heralds--edits-timer nil
  "The timer that asks for the heralds of edited metadata, if one is set.")

(defvar heralds-edit-drawer #'skg-request-draw-edited
  "The function `heralds-flush-edits' asks: called with a buffer and a
list of (VNID . METADATA), headlines of it whose metadata the server
drew no herald for, VNID nil for one without a viewnode ID, it has
their heralds drawn and sent (`heralds-install'). The server's is
`skg-request-draw-edited'; the tests' draws the buffer anew from its
text.")

(declare-function skg-request-draw-edited "skg-request-view-heralds" (buffer edits))

(defun heralds--note-edited (text sexp headline)
  "Note that the metadata TEXT, reading as SEXP, has no herald, and ask
for it once Emacs is idle (`heralds-flush-edits'). HEADLINE is non-nil
when TEXT is a headline's; other metadata, as the old text a diff
view quotes in a body, is drawn alone, never as the headline whose
viewnode ID it repeats."
  (let ((vnid (and headline (cadr (assq 'vnid (cdr-safe sexp))))))
    (unless heralds--edited
      (setq heralds--edited (make-hash-table :test 'equal)))
    (puthash text (and vnid (format "%s" vnid)) heralds--edited)
    (unless heralds--edits-timer
      (let ((buffer (current-buffer)))
        (setq heralds--edits-timer
              (run-with-idle-timer
               0.3 nil
               (lambda ()
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (setq heralds--edits-timer nil)
                     (heralds-flush-edits))))))))))

(defun heralds-flush-edits ()
  "Ask for the heralds of this buffer's metadata that has none
\(`heralds--edited') and is still in the buffer, each once. Waiting
until Emacs is idle lets the heralds the server sends after it redraws
a view arrive first, so that only the user's edits are asked for."
  (when (and heralds--edited heralds--drawn)
    (let ((wanted heralds--edited)
          (edits nil))
      (setq heralds--edited nil)
      (unless heralds--edits-asked
        (setq heralds--edits-asked (make-hash-table :test 'equal)))
      (dolist (text (heralds--metadata-in-buffer))
        (when (and (not (eq (gethash text wanted 'absent) 'absent))
                   (eq (gethash text heralds--drawn 'absent) 'absent)
                   (not (gethash text heralds--edits-asked)))
          (puthash text t heralds--edits-asked)
          (push (cons (gethash text wanted) text) edits)))
      (when edits
        (funcall heralds-edit-drawer (current-buffer) (nreverse edits))))))

(defun heralds--metadata-in-buffer ()
  "The metadata of each line of this buffer that has some, as strings."
  (let ((found nil))
    (save-excursion
      (goto-char (point-min))
      (while (search-forward "(skg" nil t)
        (let ((metadata (skg--metadata-on-line (- (point) 4))))
          (when metadata
            (push (buffer-substring-no-properties (nth 0 metadata) (nth 1 metadata))
                  found)))
        (forward-line 1)))
    (nreverse found)))

(defun heralds--draw-without-a-view ()
  "Draw this buffer's heralds when it shows no view the server holds,
as the linkstack does: each metadata drawn as a headline of no view
\(`heralds-draw-metadata')."
  (heralds-install (current-buffer)
                   (heralds--runs-of-metadata
                    (delete-dups (heralds--metadata-in-buffer)))
                   t))

(defvar heralds-metadata-drawer #'skg-request-draw-metadata
  "The function `heralds-draw-metadata' asks: called with SCHEME and a
list of metadata strings, it returns one herald per string, each a list
of runs (TEXT STYLE) or nil, or (error MESSAGE). The server's,
`skg-request-draw-metadata', waits for its answer; the tests' asks the
herald script itself.")

(declare-function skg-request-draw-metadata "skg-request-view-heralds"
                  (scheme metadata))

(defun heralds--runs-of-metadata (metadata)
  "The heralds of METADATA, a list of metadata strings, each drawn by
this buffer's `heralds-scheme' as a headline of no view, as
\(METADATA . RUNS) each, RUNS nil for none. Waits for the server's
answer; a failure is reported, and draws none."
  (let ((answer (condition-case err
                    (funcall heralds-metadata-drawer heralds-scheme metadata)
                  (error (list 'error (error-message-string err))))))
    (when (eq (car-safe answer) 'error)
      (heralds--report-failure (format "%s" (cadr answer)))
      (setq answer nil))
    (cl-loop for text in metadata
             for rest = answer then (cdr rest)
             collect (cons text (car rest)))))

(defun heralds-draw-metadata (metadata)
  "The heralds of METADATA, a list of metadata strings, each drawn by
this buffer's `heralds-scheme' as a headline of no view: a display
string each, or nil for none. Waits for the server's answer."
  (mapcar (lambda (drawn) (heralds--display-string (cdr drawn)))
          (heralds--runs-of-metadata metadata)))

(defun heralds--report-failure (why)
  "Say WHY the heralds could not be drawn, once per reason."
  (unless (member why heralds--failures-reported)
    (push why heralds--failures-reported)
    (message "Heralds: %s" why)))

(defun heralds--display-string (runs)
  "The display string of RUNS, each (TEXT STYLE), STYLE nil for plain
text; nil when there are none."
  (and (consp runs)
       (mapconcat (lambda (run)
                    (let ((face (and (cadr run) (heralds--style-face (cadr run)))))
                      (if face
                          (propertize (format "%s" (car run)) 'face face)
                        (format "%s" (car run)))))
                  runs "")))

(defun heralds--style-face (style)
  "The face of STYLE, a style's name, heralds-STYLE-face, or nil if
it names no style."
  (let ((face (intern (format "heralds-%s-face" (downcase (format "%s" style))))))
    (and (facep face) face)))

(defun heralds--node-herald-style (key)
  "The style 'node_heralds' in 'shared/herald-styles.json' gives KEY."
  (intern (alist-get key (alist-get 'node_heralds skg-shared-herald-styles))))

(defvar-local heralds--change-hooks nil
  "The buffer's `after-change-functions' as `heralds-minor-mode' left
them on turning on, which `heralds-ensure-intact' restores.")

;;;###autoload
(define-minor-mode heralds-minor-mode
  "Display skg metadata as a short list of \"heralds\".
Each org headline the server sends starts with `(skg ...)` metadata.
The server draws each headline's herald by the buffer's herald scheme
\(`heralds-scheme'), and sends it when it changes (`heralds--drawn')."
  :lighter " ⟪Y⟫"
  (if heralds-minor-mode
      (progn
        (cond ((bound-and-true-p skg-view-id)
               (unless heralds--drawn (heralds--ask-again-if-none-come))
               (heralds-apply-to-buffer))
              ((not heralds--drawn) (heralds--draw-without-a-view)) ;; draws them
              (t (heralds-apply-to-buffer)))
        (add-hook ;; When a user edits some lines, redisplay heralds only for those lines.
         'after-change-functions
         #'heralds-after-change nil t)
        (add-hook ;; In this case, re-render the entire file. (This might never happen, since a skg view corresponds to no file on disk.)
         'after-revert-hook
         #'heralds-apply-to-buffer nil t)
        (setq heralds--change-hooks (copy-sequence after-change-functions))
        (add-hook 'post-command-hook #'heralds-ensure-intact nil t))
    (progn
      (remove-hook 'after-change-functions #'heralds-after-change t)
      (remove-hook 'after-revert-hook #'heralds-apply-to-buffer t)
      (remove-hook 'post-command-hook #'heralds-ensure-intact t)
      (setq heralds--change-hooks nil)
      (heralds-clear-overlays)
      (skg-follow-dedup--clear (point-min) (point-max)))))

(defconst heralds--patience 3
  "Seconds a view waits for its first heralds before it asks for them.")

(declare-function skg-heralds-use-scheme "skg-request-view-heralds" (scheme))
(defvar skg-rust-tcp-proc) ;; skg-state.el

(defun heralds--ask-again-if-none-come ()
  "Ask the server to send this buffer's heralds again if none have come
within `heralds--patience' seconds. The server sends a view's heralds
after it draws the view, and then only when they change; a buffer that
missed them, as one does when `skg-reload' unloads the code that kept
them, asks."
  (let ((buffer (current-buffer)))
    (run-with-timer
     heralds--patience nil
     (lambda ()
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (when (and heralds-minor-mode (not heralds--drawn)
                      (boundp 'skg-rust-tcp-proc)
                      (process-live-p skg-rust-tcp-proc)
                      (fboundp 'skg-heralds-use-scheme))
             (skg-heralds-use-scheme heralds-scheme))))))))

(defun heralds-apply-to-buffer ()
  "Do `heralds-apply-to-line` to each line, and draw the overlays over
what flock-folder members restate (`skg-follow-dedup-refresh-buffer')."
  (save-excursion
    (goto-char (point-min))
    (while (< (point) (point-max))
      (heralds-apply-to-line)
      (forward-line 1)))
  (skg-follow-dedup-refresh-buffer))

(defun heralds-ensure-intact ()
  "Restore the buffer's change hooks if Emacs dropped them, and redraw
the heralds. When a function on `after-change-functions' exits by an
error or a quit, Emacs sets the buffer's list to nil, taking every
other function with it: the heralds stopped following edits, and
looked turned off, after a C-g during a save's redraw. Run after each
command (`post-command-hook'); does nothing while the hook is in place."
  (when (and heralds-minor-mode
             (not (memq #'heralds-after-change after-change-functions)))
    (dolist (hook (reverse heralds--change-hooks))
      (unless (eq hook t)
        (add-hook 'after-change-functions hook nil t)))
    (when (and (memq t heralds--change-hooks) ;; the global hooks run too
               (not (memq t after-change-functions)))
      (setq after-change-functions (append after-change-functions '(t))))
    (heralds--redraw-buffer)
    (message "Heralds: an edit hook failed, so Emacs had dropped this buffer's edit hooks; restored them and redrew the heralds.")))

(defun heralds--redraw-buffer ()
  "Redraw every herald of the buffer, the overlays first cleared. A
quit or an error stops it without escaping (it runs from a change
hook's repair, where escaping would drop the hooks again); the heralds
it did not reach are redrawn at the next idle moment."
  (condition-case err
      (let ((inhibit-quit nil))
        (heralds-clear-overlays)
        (heralds-apply-to-buffer))
    (quit (heralds--redraw-when-idle))
    (error (message "Heralds: could not redraw: %S" err))))

(defun heralds--redraw-when-idle ()
  "Redraw the current buffer's heralds whole at the next idle moment
\(`heralds--redraw-buffer'), if the mode is still on then."
  (let ((buffer (current-buffer)))
    (run-with-idle-timer
     0.2 nil
     (lambda ()
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (when heralds-minor-mode (heralds--redraw-buffer))))))))

(defun heralds-after-change (beg end _len)
  "Refresh overlays only on lines touched by the edit from BEG to END.
It keeps the match data, as a function of `after-change-functions'
must: the command that made the edit may go on to use its own.
`replace-match' does, to give its replacement the case of what it
replaced: org-todo replaces a keyword so, and with the match data
changed under it, it upcased the buffer from its start to the
keyword. A quit or an error ends it without escaping, since Emacs
answers an escape from a change hook by dropping every change hook of
the buffer; a quit leaves the redraw to the next idle moment
\(`heralds--redraw-when-idle'), and an error is reported."
  (when heralds-minor-mode
    (condition-case err
        (let ((inhibit-quit nil))
          (heralds--redraw-lines beg end))
      (quit (heralds--redraw-when-idle))
      (error (message "Heralds: could not redraw the edited lines: %S" err)
             (heralds--redraw-when-idle)))))

(defun heralds--redraw-lines (beg end)
  "Redraw the heralds of the lines from BEG's to END's."
  (save-match-data
    (save-excursion
      (let* ((lbeg (progn (goto-char beg) (line-beginning-position)) )
             (lend (progn (goto-char end) (line-end-position)) ) )
        (heralds-clear-overlays-in-region lbeg lend)
        (goto-char lbeg)
        ;; Each line from LBEG's to LEND's, counted by moving through
        ;; them, not by line numbers, which count from the buffer's
        ;; start at every edit.
        (while (progn (heralds-apply-to-line)
                      (and (< (line-end-position) lend)
                           (zerop (forward-line 1)))))
        (skg-follow-dedup-refresh-region lbeg lend) )) ))

(defun heralds-apply-to-line ()
  "Draw the herald of the first (skg ...) on the current line: one
overlay, tagged with the property `heralds', over its metadata. Until
the server's first heralds for the buffer come, a pending overlay
hides the metadata; after, metadata the server drew no herald for, as
when the user edited it, shows the line's last herald with its
requests made current (`heralds--while-edited'), or itself when there
is none."
  (save-excursion
    (let ((bol (line-beginning-position))
          (eol (line-end-position)))
      (goto-char bol)
      (when (search-forward "(skg" eol t)
        (let ((metadata (skg--metadata-on-line (- (point) 4))))
          (when metadata
            (let* ((start (nth 0 metadata))
                   (end (nth 1 metadata))
                   (text (buffer-substring-no-properties start end))
                   (found (if heralds--drawn
                              (gethash text heralds--drawn 'absent)
                            'pending))
                   (headline (eql start (save-excursion
                                        (goto-char bol)
                                        (and (looking-at "\\*+ +(skg")
                                             (- (match-end 0) 4)))))
                   (herald (if (eq found 'absent)
                               (and headline (heralds--while-edited text (nth 2 metadata)))
                             found)))
              (when (eq found 'absent)
                (heralds--note-edited text (nth 2 metadata) headline))
              (when herald
                (let ((ov (make-overlay start end)))
                  (overlay-put ov 'display (if (eq herald 'pending) "" herald))
                  (overlay-put ov 'heralds t)
                  (when (eq herald 'pending)
                    (overlay-put ov 'heralds-pending t))
                  (overlay-put ov 'evaporate t)))
              (when-let* ((color (and headline (heralds--color-of text))))
                (let ((ov (make-overlay start end)))
                  (overlay-put ov 'heralds t)
                  (overlay-put ov 'skg-headline-color color)
                  (overlay-put ov 'evaporate t))
                (unless heralds--color-by-level
                  (setq heralds--color-by-level (make-hash-table)))
                (puthash (save-excursion (goto-char bol) (skip-chars-forward "*"))
                         color heralds--color-by-level)
                (font-lock-flush bol eol)))))))))

(defun heralds-reapply-to-line ()
  "Redraw the heralds of the current line: delete its herald overlays,
then `heralds-apply-to-line'."
  (heralds-clear-overlays-in-region (line-beginning-position)
                                    (line-end-position))
  (heralds-apply-to-line))

(defun heralds-clear-overlays ()
  "Remove all heralds overlays from buffer, orphans among them (see
the PITFALL at the top of this file)."
  (heralds-clear-overlays-in-region (point-min) (point-max)))

(defun heralds-clear-overlays-in-region (start end)
  "Delete heralds overlays that overlap [START, END)."
  (skg-delete-overlays-tagged 'heralds start end))

;; One face per herald style, heralds-STYLE-face, defined from
;; shared/herald-styles.json, which the Neovim client also reads.
(defun heralds--define-style-faces ()
  "Define the face heralds-STYLE-face for each style in
'shared/herald-styles.json'."
  (dolist (style (skg-shared-styles))
    (let* ((name (symbol-name (car style)))
           (look (cdr style))
           (foreground (alist-get 'foreground look))
           (background (alist-get 'background look))
           (underline (alist-get 'underline look)))
      (custom-declare-face
       (intern (format "heralds-%s-face" name))
       `((t ,@(and foreground (list :foreground foreground))
            ,@(and background (list :background background))
            ,@(and underline (list :underline t))))
       (format "The herald style %s; see shared/herald-styles.json." name)
       :group 'faces))))

(heralds--define-style-faces)

(provide 'heralds-minor-mode)
