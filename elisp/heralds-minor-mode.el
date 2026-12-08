;;; heralds-minor-mode.el --- Draw headline metadata as heralds  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Draw the heralds -- the short colored tokens a view shows in place
;;; of each headline's '(skg ...)' metadata -- and keep them current
;;; while the user edits. 'skg-open-org-buffer-from-text'
;;; ('skg-buffer.el') turns 'heralds-minor-mode' on in every view;
;;; 'skg-view-heralds-mode' (C-c v h), its alias, turns it off and on.
;;;
;;; A herald scheme draws them: a scheme of the Haskell herald script
;;; the server runs ('server/herald_schemes.rs', 'heralds/'), "default"
;;; unless the buffer's 'heralds-scheme' names another, which
;;; 'skg-heralds-cycle-scheme' (C-c v H) and 'skg-heralds-choose-scheme'
;;; set ('docs/heralds.org', "Herald schemes"). This file draws what
;;; the script answers: 'heralds-apply-to-line' puts one headline's
;;; herald in an overlay over its metadata. The heralds are kept in
;;; 'heralds--rendered', by scheme, metadata and context (what the
;;; headlines around it say of a headline: 'heralds--context-at-point');
;;; one not there yet is asked for ('heralds--want'), its line hidden by
;;; a pending overlay meanwhile, and the lines waiting are drawn when
;;; the answer comes ('heralds--received'). 'heralds-renderer' asks:
;;; the server ('skg-request-render-heralds.el'), or in the tests the
;;; script itself ('skg-test-install-herald-script').
;;; 'heralds-after-change' redraws the lines an edit touches, and the
;;; folders above them ('heralds--refresh-folders-above'), never letting
;;; a quit or an error escape, since Emacs answers that by dropping all
;;; of a buffer's change hooks; 'heralds-ensure-intact', run after each
;;; command, restores them if anything else's failure did. The faces of
;;; the herald styles, from 'shared/herald-styles.json', are defined
;;; here ('heralds--define-style-faces'). The skgrepo label table,
;;; which link annotations use, arrives with the herald rules
;;; ('skg-request-herald-rules.el'). Saying what each herald means is
;;; 'skg-request-describe-heralds.el's. Covering what a flock-folder
;;; member restates is 'skg-follow-dedup.el's, which this file refreshes
;;; beside its own overlays. Rewriting only the changed headlines is
;;; 'skg-redraw-delta.el's, which re-heralds the lines itself. The
;;; metadata editor ('skg-sexpr-edit.el') draws its per-field hints
;;; with 'heralds-herald-for'.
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
(require 'skg-detach-attach) ;; for skg--pending-detachment-at-point-p
(require 'skg-change-facts) ;; for skg--folder-change-processed-at-point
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

;;; The heralds the scheme draws

(defvar-local heralds-scheme "default"
  "The herald scheme this buffer's heralds are drawn by: the name of a
scheme of the herald script the server runs ('docs/heralds.org',
\"Herald schemes\"). `skg-heralds-cycle-scheme' and
`skg-heralds-choose-scheme' set it, for this buffer only.")
(put 'heralds-scheme 'permanent-local t) ;; a buffer keeps it through a change of major mode

(defvar heralds-renderer #'skg-request-render-heralds
  "The function that draws heralds, called with SCHEME, a scheme's
name, HEADLINES, each (METADATA . CONTEXT) (`heralds--context-at-point'),
and CALLBACK. It calls CALLBACK, at once or later, with one herald per
headline, each a list of runs (TEXT STYLE) -- STYLE a style of
'shared/herald-styles.json', or nil for plain text -- or nil for a
headline drawn as its metadata; or with (error MESSAGE). The server's,
`skg-request-render-heralds', answers later; the tests' answers at once.")

(declare-function skg-request-render-heralds "skg-request-render-heralds"
                  (scheme headlines callback))

(defvar heralds-render-at-once nil
  "Non-nil when `heralds-renderer' answers before it returns, as the
tests' does: each herald is then asked for as it is wanted. Else the
heralds wanted are asked for together, once the command that wants
them is done.")

(defconst heralds--rendered-limit 50000
  "How many heralds `heralds--rendered' keeps before it starts over.")

(defvar heralds--rendered (make-hash-table :test 'equal)
  "The heralds drawn, by (SCHEME METADATA CONTEXT): each a display
string, or nil for a headline drawn as its metadata. Forgotten when a
connection begins (`heralds-forget-rendered'), since the server's
script may have changed.")

(defvar heralds--wanted nil
  "The keys of `heralds--rendered' wanted and not yet asked for, the
newest first.")

(defvar heralds--unanswered (make-hash-table :test 'equal)
  "The keys wanted or asked for and not yet answered, as a set.")

(defvar heralds--asked nil
  "The keys the request in flight asks for, with the time it was sent,
as (TIME . KEYS); nil when none is in flight.")

(defconst heralds--answer-timeout 30
  "Seconds after which a request unanswered counts as lost.")

(defvar heralds--waiting nil
  "The buffers waiting for heralds, each with the function that draws
them once they come, as (BUFFER . FUNCTION).")

(defvar heralds--flush-timer nil
  "The timer that sends the wanted keys, if one is set.")

(defvar heralds--failures-reported nil
  "The failure messages already shown, so that each shows once.")

(defun heralds-forget-rendered ()
  "Forget every herald drawn and every request: the script that drew
them may have changed. The buffers redraw from the next answers."
  (clrhash heralds--rendered)
  (clrhash heralds--unanswered)
  (setq heralds--wanted nil
        heralds--asked nil
        heralds--failures-reported nil))

(defun heralds-herald-for (metadata context &optional redraw)
  "The herald of the headline whose metadata is METADATA, a string,
and whose context is CONTEXT, by this buffer's `heralds-scheme': a
display string, or nil for none, or `pending' while it is asked for.
When it is pending, REDRAW (by default `heralds--draw-pending-lines')
runs in this buffer once the answer comes."
  (let* ((key (list heralds-scheme metadata context))
         (found (gethash key heralds--rendered 'absent)))
    (if (not (eq found 'absent))
        found
      (heralds--want key (or redraw #'heralds--draw-pending-lines))
      (let ((now (gethash key heralds--rendered 'absent)))
        (if (eq now 'absent) 'pending now)))))

(defun heralds--want (key redraw)
  "Ask for KEY's herald, and run REDRAW in this buffer when it comes.
A renderer that answers at once has answered when this returns."
  (unless (gethash key heralds--unanswered)
    (puthash key t heralds--unanswered)
    (push key heralds--wanted))
  (unless (assoc (current-buffer) heralds--waiting)
    (push (cons (current-buffer) redraw) heralds--waiting))
  (if heralds-render-at-once
      (heralds--flush)
    (heralds--flush-soon)))

(defun heralds--flush-soon ()
  "Ask for the wanted heralds once the current command is done, so
that the heralds a command wants go in one request."
  (unless heralds--flush-timer
    (setq heralds--flush-timer
          (run-at-time 0 nil (lambda ()
                               (setq heralds--flush-timer nil)
                               (heralds--flush))))))

(defun heralds--flush ()
  "Ask for the wanted heralds of one scheme, unless a request is in
flight. A request older than `heralds--answer-timeout' counts as lost."
  (when (and heralds--asked
             (> (- (float-time) (car heralds--asked)) heralds--answer-timeout))
    (heralds--received (cdr heralds--asked)
                       '(error "the server did not answer the request for heralds")))
  (when (and heralds--wanted (not heralds--asked))
    (let* ((scheme (car (car (last heralds--wanted))))
           (keys (reverse (seq-filter (lambda (key) (equal (car key) scheme))
                                      heralds--wanted))))
      (setq heralds--wanted (seq-remove (lambda (key) (equal (car key) scheme))
                                        heralds--wanted))
      (setq heralds--asked (cons (float-time) keys))
      (condition-case err
          (funcall heralds-renderer scheme
                   (mapcar (lambda (key) (cons (nth 1 key) (nth 2 key))) keys)
                   (lambda (answer) (heralds--received keys answer)))
        (error (heralds--received keys (list 'error (error-message-string err))))))))

(defun heralds--received (keys answer)
  "Keep ANSWER, the renderer's, as the heralds of KEYS, and draw the
buffers that wait for them. A failure draws each as its metadata,
and is reported once."
  (when (equal keys (cdr heralds--asked))
    (setq heralds--asked nil))
  (dolist (key keys) (remhash key heralds--unanswered))
  (when (> (hash-table-count heralds--rendered) heralds--rendered-limit)
    (clrhash heralds--rendered))
  (if (eq (car-safe answer) 'error)
      (progn
        (heralds--report-failure (format "%s" (cadr answer)))
        (dolist (key keys) (puthash key nil heralds--rendered)))
    ;; A key the answer is short of draws as its metadata, rather
    ;; than being asked for again and again.
    (cl-loop for key in keys
             for rest = (and (listp answer) answer) then (cdr rest)
             do (puthash key (heralds--display-string (car rest))
                         heralds--rendered)))
  (let ((waiting heralds--waiting))
    (setq heralds--waiting nil)
    (dolist (entry waiting)
      (when (buffer-live-p (car entry))
        (with-current-buffer (car entry)
          (condition-case err
              (funcall (cdr entry))
            (error (message "Heralds: could not draw: %S" err)))))))
  (when heralds--wanted
    (heralds--flush-soon)))

(defun heralds-from-metadata (metadata &optional folder-change pending-detachment)
  "The herald of METADATA, a headline's metadata as a string, by this
buffer's `heralds-scheme', if it is drawn already or the renderer
answers at once; else nil, and it is asked for. FOLDER-CHANGE is nil,
`processed' or `unprocessed', and PENDING-DETACHMENT non-nil for a
pending detachment, as `heralds--context-at-point' would say."
  (let ((herald (heralds-herald-for
                 metadata
                 (append (and pending-detachment '(pendingDetachment))
                         (and folder-change
                              (list (list 'folderChange folder-change))))
                 #'ignore)))
    (and (stringp herald) herald)))

(defun heralds--report-failure (why)
  "Say WHY the heralds could not be drawn, once per reason."
  (unless (member why heralds--failures-reported)
    (push why heralds--failures-reported)
    (message "Heralds: %s" why)))

(defun heralds--display-string (runs)
  "The display string of RUNS, each (TEXT STYLE), STYLE nil for plain
text; nil when there are none."
  (and runs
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

(defun heralds--context-at-point ()
  "What the headlines around the one at point say of it, which its
metadata cannot: `pendingDetachment' when it is a pending detachment
\(`skg--pending-detachment-at-point-p'), and (folderChange processed)
or (folderChange unprocessed) when it is a folder some member of which
carries a change of its relationship (`skg--folder-change-processed-at-point')."
  (let ((folder-change (skg--folder-change-processed-at-point)))
    (append (and (skg--pending-detachment-at-point-p) '(pendingDetachment))
            (and folder-change (list (list 'folderChange folder-change))))))

(defun heralds--draw-pending-lines ()
  "Draw the lines whose heralds were pending, now that some came."
  (when (bound-and-true-p heralds-minor-mode)
    (save-excursion
      (dolist (ov (overlays-in (point-min) (point-max)))
        (when (and (overlay-buffer ov) (overlay-get ov 'heralds-pending))
          (goto-char (overlay-start ov))
          (heralds-reapply-to-line))))))

(defvar-local heralds--change-hooks nil
  "The buffer's `after-change-functions' as `heralds-minor-mode' left
them on turning on, which `heralds-ensure-intact' restores.")

;;;###autoload
(define-minor-mode heralds-minor-mode
  "Display skg metadata as a short list of \"heralds\".
Each org headline the server sends starts with `(skg ...)` metadata.
The buffer's herald scheme (`heralds-scheme') draws each from it,
with what the headlines around it say (`heralds--context-at-point').
A folder's herald depends on its members' metadata, so editing a
headline also refreshes the herald of each folder above it, up to two
levels (a member's '(relRepoMove ...)' child counts)."
  :lighter " ⟪Y⟫"
  (if heralds-minor-mode
      (progn
        (heralds-apply-to-buffer)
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
  "Redraw the heralds of the lines from BEG's to END's, and of the
folders above them."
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
        (heralds--refresh-folders-above lbeg)
        (skg-follow-dedup-refresh-region lbeg lend) )) ))

(defun heralds--refresh-folders-above (pos)
  "Re-apply the herald of each folder headline among the two headlines
enclosing the one at POS, since a folder's herald depends on its
members and on their children."
  (save-excursion
    (goto-char pos)
    (dolist (folder-start (skg--folder-ancestor-starts-on-line))
      (goto-char folder-start)
      (heralds-reapply-to-line))))

(defun heralds-apply-to-line ()
  "Draw the herald of the first (skg ...) on the current line: one
overlay, tagged with the property `heralds', over its metadata. While
the herald is asked for, a pending overlay hides the metadata."
  (save-excursion
    (let ((bol (line-beginning-position))
          (eol (line-end-position)))
      (goto-char bol)
      (when (search-forward "(skg" eol t)
        (let ((metadata (skg--metadata-on-line (- (point) 4))))
          (when metadata
            (let* ((start (nth 0 metadata))
                   (end (nth 1 metadata))
                   (herald (heralds-herald-for
                            (buffer-substring-no-properties start end)
                            (heralds--context-at-point))))
              (when herald
                (let ((ov (make-overlay start end)))
                  (overlay-put ov 'display (if (eq herald 'pending) "" herald))
                  (overlay-put ov 'heralds t)
                  (when (eq herald 'pending)
                    (overlay-put ov 'heralds-pending t))
                  (overlay-put ov 'evaporate t))))))))))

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
