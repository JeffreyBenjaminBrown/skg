;;; heralds-minor-mode.el --- Draw headline metadata as heralds  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Draw the heralds -- the short colored tokens a view shows in place
;;; of each headline's '(skg ...)' metadata -- and keep them current
;;; while the user edits. 'skg-open-org-buffer-from-text'
;;; ('skg-buffer.el') turns 'heralds-minor-mode' on in every view;
;;; 'skg-view-heralds-mode' (C-c v h), its alias, turns it off and on.
;;; 'heralds-apply-to-line' draws one headline's heralds, an overlay
;;; whose 'display' is the string 'heralds-from-metadata' builds;
;;; 'heralds-after-change' redraws the lines an edit touches, and the
;;; folders above them ('heralds--refresh-folders-above'), never letting
;;; a quit or an error escape, since Emacs answers that by dropping all
;;; of a buffer's change hooks; 'heralds-ensure-intact', run after each
;;; command, restores them if anything else's failure did. The faces of
;;; the herald styles, from 'shared/herald-styles.json', are defined
;;; here ('heralds--define-style-faces').
;;;
;;; The rule table, which 'skg-request-herald-rules.el' fetches from
;;; the server (server/heralds.rs) and installs here
;;; ('heralds-install-rules', cached in 'heralds--transform-rules', with
;;; the skgrepo labels in 'heralds--skgrepo-labels'), places the tokens
;;; other than the relationship heralds, through 'skg-lens.el'
;;; ('skg-transform-sexp-flat'); this client renders the relationship
;;; heralds and property counts itself, from the semantic facts of
;;; '(view ...)' ('heralds--render-rel-facts', 'heralds-relationships.el'),
;;; and this file splices them in where the rule table's sentinel
;;; stands ('heralds--splice-rel-spans'). Three heralds need what
;;; the headline's own metadata cannot say, so this client supplies it:
;;; a 'repoBoundary' gets its skgrepo's label
;;; ('heralds--with-repoBoundary-label'), a pending detachment the atom
;;; 'pendingDetachment', and a changed folder its label in place of the
;;; lens's ('heralds--changed-folder-text'). Saying what each herald
;;; means is 'skg-request-describe-heralds.el's. Covering what a
;;; flock-folder member restates is 'skg-follow-dedup.el's, which this
;;; file refreshes beside its own overlays. Rewriting only the changed
;;; headlines is 'skg-redraw-delta.el's, which re-heralds the lines
;;; itself. The metadata editor ('skg-sexpr-edit.el') borrows the rule
;;; table and 'heralds--tokens->text' for its per-field hints.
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

(require 'skg-metadata)
(require 'skg-detach-attach) ;; for skg--pending-detachment-at-point-p
(require 'skg-change-facts) ;; for skg--folder-change-processed-at-point
(require 'skg-sexpr-search)
(require 'skg-shared)
(require 'heralds-relationships)
(require 'skg-overlays)
(require 'skg-follow-dedup)

;; Defined in skg-request-herald-rules.el, which requires this file, so
;; we cannot require it back (circular). `heralds--ensure-rules' reaches
;; it through `fboundp' instead; this declaration is just for the
;; byte-compiler.
(declare-function skg-herald-rules-ensure "skg-request-herald-rules" ())

(defvar heralds--transform-rules nil
  "Rules for lensing `(skg ...)` metadata into a line of herald tokens.

The table itself lives in Rust (`server/heralds.rs`) and supplies
non-relationship match atoms, labels, styles, and placement. This
client renders semantic relationship facts and their styles. Emacs fetches it
over the \"herald rules\" endpoint at connect time
(`skg-request-herald-rules', called by `skg-client-init') and caches
it here; re-running `skg-client-init' re-fetches it. (A lazy
reconnect by a request function does not re-fetch -- the cached
table survives, which is correct unless the server binary changed
under the session.) Tests inject a table directly via
`heralds-install-rules' (see `skg-test-install-herald-rules'), so
batch-mode tests need no server.

While this is nil (fetch failed, or not yet connected), enabling
`heralds-minor-mode' first tries to self-heal -- re-fetching the
table via `skg-herald-rules-ensure' (bounded retries, then give up)
-- and only disables itself, with an informative message, if that
fails. There is deliberately no vendored fallback table, which
would re-create the two-homes problem the Rust move ended.

The table is interpreted by the generic engine in skg-lens.el
\(`skg-transform-sexp-flat'), whose full semantics for styles
directives, ANY/IT, ABUT, and INTERC are documented there. The rule
patterns the table uses are documented on `herald_rule_table` in
server/heralds.rs.

A member carries no membership atom and so no membership herald of
its own. Its relationship facts arrive in `(view (rels ...))', its
birth facts in `(view (birth ...))' and its property counts in `(view
(props ...))'. Three heralds need what the headline's own metadata
cannot say, so this client supplies it: a `repoBoundary' gets its
skgrepo's label (`heralds--with-repoBoundary-label'), a pending
detachment the atom `pendingDetachment' (`heralds-from-metadata'),
and a changed folder its label in place of the lens's
\(`heralds--changed-folder-text').")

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

(defun heralds-install-rules (rules)
  "Install RULES (a list whose car is `skg') as the herald rule table.
Called by the connect-time fetch (`skg-request-herald-rules') and by
tests. Signals an error if RULES does not look like a rule table."
  (unless (and (listp rules)
               (eq (car-safe rules) 'skg))
    (error "heralds-install-rules: not a rule table: %S" rules))
  (setq heralds--transform-rules rules))

(defun heralds--tokens->text (tokens)
  "Convert list of TOKENS (propertized strings) to a display string.
Tokens carry `skg-style' on character ranges (single-style tokens
propertize the whole string; INTERC-built tokens carry per-segment
styles). Tokens separated by a space, except tokens whose position
0 has an `skg-abut' property are joined to the preceding token
with no separator (used to glue e.g. ☮ onto its noClaim character).
Structural colons added by the transform (like `3:{' -> `3{') are
stripped when either side is non-alphanumeric."
  (when tokens
    (let ((out ""))
      (dolist (tok tokens)
        (let* ((abut    (get-text-property 0 'skg-abut tok))
               (cleaned (heralds--strip-structural-colons tok))
               (faced   (heralds--apply-faces-per-region cleaned)))
          (setq out
                (concat out
                        (if (or (string-empty-p out) abut) "" " ")
                        faced))))
      out)))

(defun heralds--strip-structural-colons (s)
  "Return a copy of S with structural colons removed.
A colon is structural when either the character before or after
it is non-alphanumeric (and not `-', `+', or space, which we keep
since they often appear as label values or separators), except a
colon after `⌂', which reads as in \"⌂:LABEL\", and a colon before
`~', which reads as in \"request:~NAME\".
`replace-regexp-in-string' preserves text properties of the kept
characters, which is what we need so ranges' styles survive."
  (replace-regexp-in-string
   "\\([^[:alnum:]+ ⌂-]\\):\\|\\([^⌂]\\|\\`\\):\\([^[:alnum:]+ ~-]\\)"
   "\\1\\2\\3"
   s))

(defun heralds--apply-faces-per-region (s)
  "For each region in S where `skg-style' is non-nil, set `face'
to the corresponding herald face. Works for both single-style
tokens and per-segment-styled INTERC tokens."
  (let ((len (length s))
        (pos 0))
    (while (< pos len)
      (let* ((style (get-text-property pos 'skg-style s))
             (next  (or (next-single-property-change pos 'skg-style s)
                        len)))
        (when style
          (put-text-property pos next 'face
                             (heralds--style-to-face style) s))
        (setq pos next)))
    s))

(defun heralds--style-to-face
  (style-keyword)
  "Map STYLE-KEYWORD, a style name in capitals (e.g. GO), to its face
heralds-STYLE-face, or nil if it names no style."
  (and (memq style-keyword (skg-shared-style-keywords))
       (intern (format "heralds-%s-face"
                       (downcase (symbol-name style-keyword))))))

(defun heralds--ensure-rules ()
  "Return non-nil when the herald rule table is available for display.
The table is session state fetched from the skg server (it lives only
in Rust; see `heralds--transform-rules'). When it is missing -- the
connect-time fetch was dropped, or a botched reload wiped it -- try to
self-heal by re-fetching via `skg-herald-rules-ensure', which retries a
bounded number of times and then gives up rather than spin.

On failure show an informative message and return nil, so the caller
disables heralds cleanly. Never signals."
  (cond
   (heralds--transform-rules t)
   ((not (fboundp 'skg-herald-rules-ensure))
    ;; The fetcher lives in skg-request-herald-rules, loaded with the
    ;; rest of the client; without it we have no way to recover.
    (message "Heralds disabled: not connected to the skg server, \
so no herald rule table is available.")
    nil)
   (t
    (condition-case err
        (or (skg-herald-rules-ensure)
            (progn
              (message "Heralds disabled: the skg server sent no herald \
rule table after repeated attempts.")
              nil))
      (error
       (message "Heralds disabled: could not fetch the herald rule table: %s"
                (error-message-string err))
       nil)))))

;;;###autoload
(define-minor-mode heralds-minor-mode
  "Display skg metadata as a short list of \"heralds\".
Each org headline the server sends starts with `(skg ...)` metadata.
This mode lenses that tree via `skg-transform-sexp-flat`, producing
coloured tokens that summarise view and code information. The served
rules place non-relationship tokens; this client renders the
relationship heralds from `(view (rels ...) (props ...) (birth ...))'.
A folder's herald depends on its members' metadata, so editing a
headline also refreshes the herald of each folder above it, up to two
levels (a member's '(relRepoMove ...)' child counts)."
  :lighter " ⟪Y⟫"
  (if heralds-minor-mode
      (if (not (heralds--ensure-rules))
          ;; No rule table, and self-heal could not get one: heralds
          ;; cannot display, so stay off. `heralds--ensure-rules' has
          ;; already shown an informative message explaining why.
          (setq heralds-minor-mode nil)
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

(defvar-local heralds--change-hooks nil
  "The buffer's `after-change-functions' as `heralds-minor-mode' left
them on turning on, which `heralds-ensure-intact' restores.")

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
  "On the current line, lens only the first (skg ...) occurrence.
Creates one overlay (at most), tagged with the property `heralds'."
  (save-excursion
    (let ((bol (line-beginning-position))
          (eol (line-end-position)))
      (goto-char bol)
      (when (search-forward "(skg" eol t)
        (let ((metadata (skg--metadata-on-line (- (point) 4))))
          (when metadata
            (let* ((start (nth 0 metadata))
                   (end (nth 1 metadata))
                   (heralds (heralds-from-metadata
                             (buffer-substring-no-properties start end)
                             (skg--folder-change-processed-at-point)
                             (skg--pending-detachment-at-point-p))))
              (when heralds
                (let ((ov (make-overlay start end)))
                  (overlay-put ov 'display heralds)
                  (overlay-put ov 'heralds t)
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

(defconst heralds--rels-sentinel "__RELS_SPANS__"
  "Placeholder token the server's `rels' and `props' rules emit
\(RELS_SPANS_SENTINEL in server/heralds.rs). The relationship heralds are
per-character styled spans -- more than the rule table's atom-level
coloring can express -- so the rules only position them by emitting this
sentinel, and `heralds-from-metadata' swaps the first for the spans it
renders itself from `(view (rels ...) (props ...) (birth ...))'.")

(defun heralds-from-metadata
    (metadata-sexp ;; Begins with '(skg ' and ends with ')'.
     &optional folder-change pending-detachment)
  "Return a display-ready herald string for METADATA-SEXP.
Most composition lives in `heralds--transform-rules' (the served rule
table); the exception is the relationship heralds, whose semantic
facts in `(view ...)' the rule table only positions with a sentinel
token that this function replaces with `heralds--render-rel-facts'
output. A `repoBoundary' reaches the lens with its skgrepo's label
\(`heralds--with-repoBoundary-label').
FOLDER-CHANGE is what `skg--folder-change-processed' says of the
headline when it is a folder: nil, `processed' or `unprocessed'; a changed
folder's herald is `heralds--changed-folder-text'.
PENDING-DETACHMENT non-nil says the headline is a pending detachment
\(`skg--pending-detachment-p'): the lens gets the atom
`pendingDetachment', which it renders as a request.
Returns nil if METADATA-SEXP doesn't parse as an `(skg ...)' form."
  (let* ((sexp (heralds--read-metadata metadata-sexp))
         (is-skg (and (listp sexp) (eq (car sexp) 'skg)))
         (folder (and is-skg folder-change (skg--folder-atom sexp))))
    (if (and folder (heralds--changed-folder-label folder))
        (heralds--changed-folder-text folder folder-change)
      (let* ((lensed (and is-skg
                          (append (heralds--with-repoBoundary-label sexp)
                                  (and pending-detachment
                                       '(pendingDetachment)))))
             (tokens (when is-skg
                       (skg-transform-sexp-flat
                        lensed heralds--transform-rules)))
             (rel-str (when is-skg (heralds--render-rel-facts sexp))))
        (heralds--tokens->text
         (heralds--splice-rel-spans tokens rel-str))))))

(defun heralds--with-repoBoundary-label (sexp)
  "SEXP, a headline's metadata, with the atom `repoBoundary' in its
`(view ...)' replaced by `(repoBoundary (HOME LABEL))': LABEL is the
label `heralds--skgrepo-labels' gives the nodeRepo of its `(skgRepos
...)', or that nodeRepo when the table lacks it, and HOME is `home',
or `foreignHome' when the user does not own that skgrepo
\(`heralds-foreign-skgrepo-p'). On an attributed follower, whose `(view
...)' holds `(attribution NAME [unverified])', it is `(repoBoundary
\(HOME \"<LABEL\") (ORIGINAL \"/ORIG>\"))': ORIG is NAME's label,
followed by \"?\" when unverified, and ORIGINAL is `original' or
`foreignOriginal' by NAME's owner. The rule renders
\"⌂:<LABEL/ORIG>\", each part styled by its own skgrepo
\('docs/heralds.org'). A headline naming no nodeRepo keeps the bare
atom, which renders \"⌂\" alone."
  (let ((node-repo (car (skg-sexp-cdr-at-path sexp '(skg skgRepos nodeRepo)))))
    (if (not node-repo)
        sexp
      (let* ((label-of (lambda (repo)
                         (let ((repo (format "%s" repo)))
                           (or (cdr (assoc repo heralds--skgrepo-labels)) repo))))
             (home (if (heralds-foreign-skgrepo-p node-repo) 'foreignHome 'home))
             (home-label (funcall label-of node-repo)))
        (mapcar (lambda (part)
                  (if (eq (car-safe part) 'view)
                      (let* ((attribution (assq 'attribution (cdr part)))
                             (parts
                              (if attribution
                                  (list (list home (concat "<" home-label))
                                        (list (if (heralds-foreign-skgrepo-p
                                                   (cadr attribution))
                                                  'foreignOriginal 'original)
                                              (format "/%s%s>"
                                                      (funcall label-of (cadr attribution))
                                                      (if (memq 'unverified (cddr attribution))
                                                          "?" ""))))
                                (list (list home home-label)))))
                        (mapcar (lambda (fact)
                                  (if (eq fact 'repoBoundary)
                                      (cons 'repoBoundary parts)
                                    fact))
                                part))
                    part))
                sexp)))))

(defun heralds--changed-folder-label (folder)
  "The label 'shared/herald-styles.json' gives FOLDER, a folder's atom,
when the diff view shows it because of a change, or nil."
  (alist-get folder (skg-shared-folder-heralds 'changed_labels)))

(defun heralds--node-herald-style (key)
  "The style 'node_heralds' in 'shared/herald-styles.json' gives KEY."
  (intern (alist-get key (alist-get 'node_heralds skg-shared-herald-styles))))

(defun heralds--changed-folder-text (folder folder-change)
  "The herald of FOLDER, a folder's atom, shown because a member's
relationship changed: its ☮ when it is write-protected, its changed
label styled as its ordinary one, then ✓ when FOLDER-CHANGE is `processed'."
  (concat (when (member (symbol-name folder)
                        (skg-shared-folder-heralds 'write_protected))
            (concat (heralds--styled "☮" (heralds--node-herald-style
                                         'writeProtected))
                    " "))
          (heralds--styled (heralds--changed-folder-label folder)
                           (heralds--node-herald-style folder))
          (when (eq folder-change 'processed)
            (heralds--styled "✓" (heralds--node-herald-style 'processed)))))

(defun heralds--splice-rel-spans (tokens rel-str)
  "Return TOKENS with the first sentinel token replaced by REL-STR and
every other sentinel dropped: a headline with both `(rels ...)' and
`(props ...)' draws two, and REL-STR renders both. When REL-STR is nil
\(nothing to render, so the sentinel should be absent anyway) the first
is dropped too."
  (when tokens
    (let ((spliced nil))
      (delq nil
            (mapcar
             (lambda (tok)
               (cond ((not (equal (substring-no-properties tok)
                                  heralds--rels-sentinel))
                      tok)
                     (spliced nil)
                     (t (setq spliced t)
                        rel-str))) ;; may be nil -> removed by delq
             tokens)))))

(defun heralds--read-metadata (metadata-sexp)
  "Read METADATA-SEXP string into a Lisp object.
Returns nil if parsing fails. A member carries no membership atom
and so no membership herald of its own; relationship, birth and
property facts are rendered from `(view ...)'."
  (condition-case nil
      (car (read-from-string metadata-sexp))
    (error nil)))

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
