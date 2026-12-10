;;; skg-buffer.el --- The view buffer: its mode, state, opening, closing  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; What makes a buffer an skg view, from the server's text to its
;;; closing. 'skg-open-org-buffer-from-text' opens a view (for
;;; 'skg-request-single-root-content-view.el', 'skg-request-diff-view.el'
;;; and, through 'skg-open-empty-content-view', 'skg-view-new-empty.el'):
;;; it names the buffer ('skg-content-view-buffer-name'; views with one
;;; title from several skgrepos get the skgrepo before the title:
;;; 'skg--name-contentView-buffers'), enters 'skg-content-view-mode' (an org-mode
;;; whose faces 'skg--dictate-view-faces' takes from
;;; 'shared/herald-styles.json'), turns on the heralds and link
;;; annotations, and records the view's ID ('skg-view-id') and its
;;; clean baseline ('skg--capture-clean-baseline'). Text search fills
;;; its own buffer ('skg-search-buffer-name'). Killing a view tells the
;;; server ('skg-send-close-view'); M-x skg-close-all-skg-buffers
;;; kills every view ('skg-buffer-p'). A view's first edit while
;;; another view holds unsaved edits asks first
;;; ('skg--confirm-before-dirtying-another-view'). The buffer also keeps
;;; its perspective ('skg--set-perspective', shown in the mode line).
;;; Redrawing an open view is 'skg-redraw-whole-view.el's and
;;; 'skg-redraw-delta.el's; the keys (C-x C-s saves) are
;;; 'skg-keymaps-and-aliases.el's; cycling the perspective (C-c v p)
;;; is 'skg-request-perspective.el's.
;;;
;;; 'skg-view-id' and the other view variables are permanent-local, to
;;; survive major-mode changes. 'skg-reload' does not unload this file
;;; but re-reads it with 'load-file': 'unload-feature' would kill the
;;; mode and the view ID of every open view.
;;;
;;; Code:

(require 'org-id)
(require 'cl-lib)
(require 'subr-x)
(require 'heralds-minor-mode)
(require 'skg-link-annotations)
(require 'skg-metadata)
(require 'skg-sexpr-search)
(require 'skg-keymaps-and-aliases)
(require 'skg-shared)

;; Both files require this one, so it cannot require them; 'skg-client.el'
;; loads them (through 'skg-request-save.el') before any view opens.
(declare-function skg--stripped-text-and-atom-headlines "skg-redraw-delta" (text))
(declare-function skg--fold-and-focus-by-atom-headlines "skg-redraw-whole-view"
                  (atom-headlines))

(defun skg--org-mode-with-options ()
  "Activate org-mode with skg-appropriate buffer-local settings."
  (org-mode)
  (setq-local org-adapt-indentation nil))

(define-derived-mode skg-content-view-mode org-mode "SKG"
  "Major mode for skg content view buffers, derived from org-mode.
Rebinds C-x C-s to save via the skg server,
and provides C-c prefix keybindings for skg commands."
  (setq-local org-adapt-indentation nil)
  (setq-local mode-line-process '(:eval (skg--perspective-mode-line)))
  (skg--dictate-view-faces)
  (add-hook 'first-change-hook
            #'skg--confirm-before-dirtying-another-view nil t))

(defun skg--view-face-attributes (entry default-background)
  "The face attributes of ENTRY, one of the view_faces in
'shared/herald-styles.json'. Every attribute the entry leaves out gets
a fixed value, so nothing of the user's theme shows through: the
background is DEFAULT-BACKGROUND, the weight normal, and so on."
  (list :foreground (alist-get 'foreground entry)
        :background (or (alist-get 'background entry) default-background)
        :weight (intern (or (alist-get 'weight entry) "normal"))
        :slant 'normal
        :underline (and (alist-get 'underline entry) t)
        :overline nil :strike-through nil :box nil :inverse-video nil))

(defcustom skg-rainbow-headlines t
  "Whether a view colors its headlines: each in the color the herald
script gives it ('heralds/Main.hs', `rainbow'), or, where it gives
none, in its level's, the headline_level_N view faces of
'shared/herald-styles.json'. When nil, a headline's stars and text
take the view's default face; the heralds keep their colors.
`skg-toggle-rainbow-headlines' (C-c v r) flips it in every view."
  :type 'boolean
  :group 'faces)

(defun skg--headline-color-face (face)
  "FACE, the one Org gives a headline's stars or title for its level,
with the color the herald script gave the headline over it
\(`heralds-apply-to-line' leaves it on the line's overlays as
`skg-headline-color'), or, for a headline the server has not drawn
yet, such as one just typed, its level's (`heralds--color-of-level').
Org calls this as font-lock matches the headline, so the match begins
at it.

PITFALL: `:inherit' comes first. Emacs merges an anonymous face's
attributes in order, so an `:inherit' after `:foreground' would put the
level face's own color back over the headline's, and every view would
show its levels' colors, whatever the herald script said."
  (or (and skg-rainbow-headlines
           (derived-mode-p 'skg-content-view-mode)
           (memq face org-level-faces)
           (let ((color (save-excursion
                          (goto-char (match-beginning 0))
                          (or (seq-some (lambda (ov) (overlay-get ov 'skg-headline-color))
                                        (overlays-in (line-beginning-position)
                                                     (line-end-position)))
                              (heralds--color-of-level
                               (save-excursion (skip-chars-forward "*")))))))
             (and color (list :inherit face :foreground color))))
      face))

(with-eval-after-load 'org
  (advice-add 'org-get-level-face :filter-return #'skg--headline-color-face))

(defvar-local skg--view-face-cookies nil
  "The `face-remap-add-relative' cookies `skg--dictate-view-faces'
made in this buffer, so that it can undo them.")

(defun skg--dictate-view-faces ()
  "Remap, in this buffer, the faces a view uses to Skg's own, from the
view_faces of 'shared/herald-styles.json'. Colors and weights only; the
typeface stays the user's. While `skg-rainbow-headlines' is nil, the
headline levels take the default view face. Undoes whatever an earlier
call remapped, so it can run again on a live view."
  (mapc #'face-remap-remove-relative skg--view-face-cookies)
  (setq skg--view-face-cookies nil)
  (let* ((entries (alist-get 'view_faces skg-shared-herald-styles))
         (default-entry (cl-find "default" entries
                                 :key (lambda (entry) (alist-get 'name entry))
                                 :test #'equal))
         (default-background (alist-get 'background default-entry)))
    (dolist (entry entries)
      (let ((attributes
             (skg--view-face-attributes
              (if (and (not skg-rainbow-headlines)
                       (string-prefix-p "headline_level_"
                                        (alist-get 'name entry)))
                  default-entry
                entry)
              default-background)))
        (dolist (face (alist-get 'emacs entry))
          (push (face-remap-add-relative (intern face) attributes)
                skg--view-face-cookies))))))

(defun skg-toggle-rainbow-headlines ()
  "Turn the rainbow of headline colors off in every view, or back on
\=(`skg-rainbow-headlines'). Off, a headline's stars and text are drawn
in the view's default face; the heralds keep their colors."
  (interactive)
  (setq skg-rainbow-headlines (not skg-rainbow-headlines))
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'skg-content-view-mode)
        (skg--dictate-view-faces)
        (font-lock-flush))))
  (message "skg: rainbow headlines %s" (if skg-rainbow-headlines "on" "off")))

(defvar skg--inhibit-dirty-view-confirmation nil
  "Non-nil while skg itself edits view text (re-rendering, save
buffer snapshots), so `skg--confirm-before-dirtying-another-view' stays quiet.")

(defun skg--unsaved-view-buffers (&optional except)
  "Return every live view with unsaved edits, other than EXCEPT.
A view is a buffer with a non-nil `skg-view-id': a content view or
search results, but not the follow-confirmation buffer."
  (cl-remove-if-not
   (lambda (buf)
     (and (not (eq buf except))
          (buffer-local-value 'skg-view-id buf)
          (buffer-modified-p buf)))
   (buffer-list)))

(defvar skg--dirtying-view-question-forbidden nil
  "Non-nil while C-c i c or C-c i s runs ('skg-iterate.el'): an edit
that `skg--confirm-before-dirtying-another-view' cancels is then not
followed by its question, whose yes would replay the last keys read
at wherever point is.")

(defvar skg--dirtying-view-approved nil
  "The view whose next first edit the user approved despite another
view's unsaved edits, or nil.  That edit consumes the approval, and
point leaving the view revokes it (see
`skg--revoke-dirtying-view-approval-if-point-left').")

(defun skg--confirm-before-dirtying-another-view ()
  "On `first-change-hook': if another view already has unsaved edits,
cancel this view's first edit, then ask whether to make it anyway.
The question waits until the editing command has finished, because a
prompt opened mid-edit inherits that command's temporary state.  (E.g.
`newline' adds a function to `post-self-insert-hook' that returns point
to the start of the line, so an answer typed there came out reversed.)"
  (cond
   ((eq skg--dirtying-view-approved (current-buffer))
    (skg--forget-dirtying-view-approval))
   ((and skg-view-id
         (not skg--inhibit-dirty-view-confirmation)
         (skg--unsaved-view-buffers (current-buffer)))
    (unless skg--dirtying-view-question-forbidden
      (run-at-time 0 nil #'skg--ask-to-dirty-another-view
                   (current-buffer)
                   (and this-command ;; nil when no command made the edit
                        (this-command-keys-vector))))
    (user-error "Edit paused: another skg buffer has unsaved edits"))))

(defun skg--ask-to-dirty-another-view (buffer keys)
  "Ask whether to edit BUFFER despite another view's unsaved edits.
On yes, approve BUFFER's next first edit, and replay KEYS (the keys of
the cancelled command) if they would reach BUFFER."
  (when (and (buffer-live-p buffer)
             (not (buffer-modified-p buffer)))
    (if (not (yes-or-no-p "WARNING: Another buffer has unsaved edits. If you edit this one as well, your edits could clobber each other. Edit anyway? "))
        (message "Edit cancelled")
      (setq skg--dirtying-view-approved buffer)
      (add-hook 'post-command-hook
                #'skg--revoke-dirtying-view-approval-if-point-left)
      (if (and (> (length keys) 0)
               (eq buffer (window-buffer (selected-window))))
          (setq unread-command-events
                (append (listify-key-sequence keys) unread-command-events))
        (message "Approved: repeat your edit.")))))

(defun skg--revoke-dirtying-view-approval-if-point-left ()
  "On `post-command-hook': revoke the approval once point is in another
buffer, even if the approved view is still visible.  While the
minibuffer is active, the window it will return to is what counts, so
an edit command typed via M-x keeps the approval."
  (unless (eq skg--dirtying-view-approved
              (window-buffer (if (minibufferp)
                                 (minibuffer-selected-window)
                               (selected-window))))
    (skg--forget-dirtying-view-approval)))

(defun skg--forget-dirtying-view-approval ()
  (setq skg--dirtying-view-approved nil)
  (remove-hook 'post-command-hook
               #'skg--revoke-dirtying-view-approval-if-point-left))

(defvar-local skg-view-id nil
  "Unique view ID for this skg buffer.")
(put 'skg-view-id
     'permanent-local ; to survive major-mode changes
     t)

(defvar-local skg-diffView-buffer-kind nil
  "Which buffer of the diff view this skg buffer is, by the name its
\"diff view\" request gave (\"all changes\", say); nil for any other
view. A save sends it as (diff-view-buffer . NAME), so that a server
that does not hold the view (after a restart) re-renders the save as
that buffer of the diff view.")
(put 'skg-diffView-buffer-kind 'permanent-local t)

(defvar-local skg-perspective nil
  "This view's perspective, as the server names it on the wire: nil
for its root homes (each tree is drawn from its root's home
skgrepo), as every fresh view is; \"skgrepo NAME\" for the skgrepo
NAME's, in every tree.
`skg-cycle-perspective' sets it once the server has switched the
view. A save sends it as (perspective . NAME), so that the
server checks and redraws the buffer as it was drawn, and keeps it for
the redraws it starts itself, even after a restart.")
(put 'skg-perspective 'permanent-local t)

(defvar-local skg-perspective-name nil
  "How the server named this view's perspective, for the mode line:
\"the perspective of tracy\", say. Nil while the view shows its root
homes.")
(put 'skg-perspective-name 'permanent-local t)

(defun skg--set-perspective (perspective name)
  "Record that this view shows the PERSPECTIVE, the server's
wire name, which the server calls NAME. The root homes are recorded
as nil, so that they stay unmarked and unsaid."
  (let ((default (or (null perspective) (equal perspective "root homes"))))
    (setq skg-perspective (unless default perspective))
    (setq skg-perspective-name (unless default name))))

(defun skg--perspective-mode-line ()
  "The mode line's mark for a view shown from a perspective other
than its root homes: the mode name reads \"SKG:the perspective of
tracy\", say, there, and \"SKG\" elsewhere."
  (when skg-perspective
    (concat ":" (or skg-perspective-name skg-perspective))))

(defvar-local skg-clean-baseline nil
  "Exact normalized text received at the last clean view replacement.")
(put 'skg-clean-baseline 'permanent-local t)

(defvar-local skg-clean-baseline-context nil
  "Context recorded with `skg-clean-baseline'.")
(put 'skg-clean-baseline-context 'permanent-local t)

(defvar-local skg-contentView-initialRoot-repo nil
  "Repo of the initial first root in this skg content view.
Captured when the view opens and retained only to tell its buffer
name from another's if a content view with the same title is open.  Later
view-forest edits do not change it.")
(put 'skg-contentView-initialRoot-repo 'permanent-local t)

(defun skg--capture-clean-baseline ()
  "Record the current normalized view text, whole, narrowed or not, and
available context."
  ;; A baseline is protocol/recovery data, not display data.  Interactive
  ;; fontification can attach face and other text properties to the buffer;
  ;; retaining them makes `prin1-to-string' emit Emacs's #(...) syntax when
  ;; this baseline later travels in a save envelope.
  (setq skg-clean-baseline
        (save-restriction
          (widen)
          (buffer-substring-no-properties (point-min) (point-max))))
  (setq skg-clean-baseline-context
        (list :skgrepo-restriction "unavailable")))

(defun skg-content-view-buffer-name (org-text)
  "Generate buffer name for content view from ORG-TEXT."
  (let ((title (skg-extract-top-headline-title org-text)))
    (if title
        (concat "*" (skg-sanitize-buffer-name
                     (skg-normalize-id-links title)) "*")
      (error "skg: content view has no headline (first 200 chars: %s)"
             (substring (or org-text "") 0 (min 200 (length (or org-text ""))))))))

(defun skg-content-view-repo-name (org-text)
  "Return the initial first root's repo from ORG-TEXT, or nil.
The first headline of a content view begins with a skg metadata sexp.
Malformed or absent metadata is tolerated here because it should not
prevent a view from opening."
  (condition-case nil
      (when (and org-text
                 (string-match "^\\*+ +(skg\\_>" org-text))
        (let* ((start (match-beginning 0))
               (sexp-start (string-match "(skg\\_>" org-text start))
               (sexp (car (read-from-string org-text sexp-start)))
               (skgrepo (car (skg-sexp-cdr-at-path
                              sexp '(skg skgRepos nodeRepo)))))
          (when skgrepo (format "%s" skgrepo))))
    (error nil)))

(defvar-local skg-contentView-base-name nil
  "The name this skg content view asked for when it opened: its title
between asterisks, before any skgrepo prefix or numeric suffix. Views
with the same one are named apart by `skg--name-contentView-buffers'.")
(put 'skg-contentView-base-name 'permanent-local t)

(defvar-local skg-contentView-open-sequence nil
  "A number growing with each content view opened, so that views with
one base name are named in the order they opened.")
(put 'skg-contentView-open-sequence 'permanent-local t)

(defvar skg--contentView-open-count 0
  "How many content views have been opened; see
`skg-contentView-open-sequence'.")

(defun skg--repo-prefixed-buffer-name (buffer-name skgrepo)
  "BUFFER-NAME with SKGREPO in square brackets before its title:
\"*title*\" becomes \"*[skgrepo] title*\"."
  (let ((prefix (format "[%s] " (skg-sanitize-buffer-name skgrepo))))
    (if (string-prefix-p "*" buffer-name)
        (concat "*" prefix (substring buffer-name 1))
      (concat prefix buffer-name))))

(defun skg--contentView-buffers-of-base-name (base-name &optional except)
  "The live content views whose base name is BASE-NAME, but EXCEPT, in
the order they opened."
  (sort (cl-remove-if-not
         (lambda (buffer)
           (and (not (eq buffer except))
                (equal (buffer-local-value 'skg-contentView-base-name buffer)
                       base-name)))
         (buffer-list))
        (lambda (one other)
          (< (or (buffer-local-value 'skg-contentView-open-sequence one) 0)
             (or (buffer-local-value 'skg-contentView-open-sequence other)
                 0)))))

(defun skg--name-contentView-buffers (base-name &optional except)
  "Name the content views whose base name is BASE-NAME, but EXCEPT (one
about to be killed). Where their first roots are homed in more than one
skgrepo, each is named with its skgrepo before its title
\(`skg--repo-prefixed-buffer-name'); otherwise each is named BASE-NAME.
Views left with one name get Emacs's numeric suffixes, in the order
they opened. A view whose name is already right, suffix or not, keeps
it, so opening or closing one view renames only those it must."
  (let* ((views (skg--contentView-buffers-of-base-name base-name except))
         (skgrepo-of
          (lambda (view)
            (buffer-local-value 'skg-contentView-initialRoot-repo view)))
         (skgrepos (delete-dups (delq nil (mapcar skgrepo-of views))))
         (several (cdr skgrepos)))
    (dolist (view views)
      (let* ((skgrepo (funcall skgrepo-of view))
             (wanted (if (and several skgrepo)
                         (skg--repo-prefixed-buffer-name base-name skgrepo)
                       base-name)))
        (unless (string-match-p
                 (concat "\\`" (regexp-quote wanted) "\\(?:<[0-9]+>\\)?\\'")
                 (buffer-name view))
          (with-current-buffer view
            (rename-buffer wanted t)))))))

(defun skg--name-the-other-contentView-buffers ()
  "On `kill-buffer-hook': name the views that share this one's base
name as they are named without it, so that a skgrepo prefix goes when
the titles it told apart no longer meet."
  (when skg-contentView-base-name
    (skg--name-contentView-buffers
     skg-contentView-base-name (current-buffer))))

(defun skg--generate-contentView-buffer (buffer-name skgrepo)
  "Generate a new content-view buffer named from BUFFER-NAME, whose
first root is homed in SKGREPO (nil when unknown). When another open
view asked for BUFFER-NAME and the two are homed in different skgrepos,
each is named with its skgrepo before its title; otherwise a taken name
gets Emacs's conventional numeric suffix
\(`skg--name-contentView-buffers'). Never reuse or erase an existing
buffer."
  (let ((buffer (generate-new-buffer buffer-name)))
    (with-current-buffer buffer
      (setq skg-contentView-base-name buffer-name)
      (setq skg-contentView-initialRoot-repo skgrepo)
      (setq skg-contentView-open-sequence
            (cl-incf skg--contentView-open-count)))
    (skg--name-contentView-buffers buffer-name)
    buffer))

(defun skg-search-buffer-name (search-terms)
  "Generate buffer name for title search with SEARCH-TERMS."
  (concat "*?" (skg-sanitize-buffer-name search-terms) "*"))

(defun skg-normalize-id-links (text)
  "Return TEXT with org id links shortened for display.
Every [[id:ID][LABEL]] link is rendered as [[LABEL]], which keeps a
buffer name readable when a title starts with a link, and lets a
title annotation (`skg-readable-ids-mode') read as links without
exposing the ids. Plain text passes through unchanged."
  (replace-regexp-in-string
   ;; The label runs to the first "]]", so it may hold a single "]".
   "\\[\\[id:[^]]+\\]\\[\\(.+?\\)\\]\\]"
   "[[\\1]]"
   text))

(defun skg-extract-top-headline-title (org-text)
  "Extract the title from the first headline in ORG-TEXT.
Strips any leading (skg ...) metadata from the title.
Returns nil if no headline is found."
  (when (and org-text (string-match "^\\*+ +\\(.+\\)$" org-text))
    (let ((split (skg-split-as-stars-metadata-title
                  (match-string 0 org-text))))
      (if split (nth 2 split)
        (match-string 1 org-text))))) ;; metadata whose parentheses do not close

(defun skg-sanitize-buffer-name (name)
  "Sanitize NAME for use as a buffer name.
Removes null characters and newlines, trims whitespace,
and truncates to a reasonable length."
  (let* ((no-nulls (replace-regexp-in-string "\0" "" name))
         (no-newlines (replace-regexp-in-string "[\n\r]" " " no-nulls))
         (trimmed (string-trim no-newlines))
         (max-len 80))
    (if (> (length trimmed) max-len)
        (concat (substring trimmed 0 (- max-len 3)) "...")
      trimmed)))

(defun skg-open-empty-content-view ()
  "Open a new, empty skg content view buffer."
  (skg-open-org-buffer-from-text
   nil "" "*skg-empty*"))

(defun skg-open-org-buffer-from-text (_tcp-proc org-text buffer-name &optional view-id)
  "Open a new buffer and insert ORG-TEXT, enabling org-mode.
If VIEW-ID is provided, set it as the buffer's skg-view-id;
otherwise generate a new UUID. The fold and focus atoms ORG-TEXT
carries are acted on as a save's redraw acts on them
\(`skg-insert-acting-on-fold-and-focus-atoms'): the buffer and its
baseline get the text without them."
  (let* ((skgrepo (skg-content-view-repo-name org-text))
         (buffer (skg--generate-contentView-buffer buffer-name skgrepo))
        (view-id (or view-id (org-id-uuid))))
    (with-current-buffer buffer
      ;; The view's ID comes first: so 'heralds-minor-mode' knows the
      ;; buffer for a view, whose heralds, with their colors, the server
      ;; sends, and the heralds that come while the modes are entered
      ;; find their buffer. (It is permanent-local, so the modes keep it.)
      (setq skg-view-id view-id)
      (let ((inhibit-read-only t)
            (skg--inhibit-dirty-view-confirmation t))
        (erase-buffer)
        (skg-insert-acting-on-fold-and-focus-atoms
         org-text
         (lambda ()
           (skg-content-view-mode)
           (heralds-minor-mode)
           (skg-link-annotations-mode 1))))
      (setq skg-contentView-initialRoot-repo skgrepo)
      (add-hook 'kill-buffer-hook #'skg-send-close-view nil t)
      (add-hook 'kill-buffer-hook
                #'skg--name-the-other-contentView-buffers nil t)
      (set-buffer-modified-p nil)
      (skg--capture-clean-baseline))
    (switch-to-buffer buffer)))

(defun skg-insert-acting-on-fold-and-focus-atoms (org-text enter-modes)
  "Insert ORG-TEXT without its fold and focus atoms
\(`skg--stripped-text-and-atom-headlines'), call ENTER-MODES, then fold
the headlines the atoms marked and put point on the focused one, else
at the buffer's start (`skg--fold-and-focus-by-atom-headlines'). The
folds come after the modes, since org folds need org-mode; what
org-mode's own startup folds (`org-startup-folded') stays folded. The
buffer should be empty: the atoms' offsets count from its start."
  (let ((stripped-and-atom-headlines
         (skg--stripped-text-and-atom-headlines org-text)))
    (insert (car stripped-and-atom-headlines))
    (funcall enter-modes)
    (skg--fold-and-focus-by-atom-headlines
     (cdr stripped-and-atom-headlines))))

(defun skg-send-close-view-id (tcp-proc view-id)
  "Send a close-view message for VIEW-ID over TCP-PROC."
  (when (and view-id tcp-proc (process-live-p tcp-proc))
    (let ((request (concat (prin1-to-string
                            `((request . "close view")
                              (view-id . ,view-id)))
                           "\n")))
      (skg-send-request-line tcp-proc request))))

(defun skg-send-close-view ()
  "Send a close-view message to the server for this buffer's view ID."
  (when (boundp 'skg-rust-tcp-proc)
    (skg-send-close-view-id skg-rust-tcp-proc skg-view-id)))

(defun skg-find-buffer-by-view-id (view-id)
  "Find the buffer whose skg-view-id matches VIEW-ID."
  (cl-find-if (lambda (buf)
                (string= view-id (buffer-local-value 'skg-view-id buf)))
              (buffer-list)))

(defun skg-buffer-p (buf)
  "Return non-nil if BUF is a skg view buffer.
A buffer qualifies if it carries the buffer-local `skg-view-id'
or derives from `skg-content-view-mode'. Both are set solely by
skg's own view code (`skg-open-org-buffer-from-text') and both
survive `skg-reload' (which deliberately leaves `skg-buffer'
loaded), so they never match a file the user merely opened --
e.g. a real .skg.org file whose first headline begins with
`(skg', which must never be reaped by
`skg-close-all-skg-buffers'."
  (and (buffer-live-p buf)
       (with-current-buffer buf
         (or (and (boundp 'skg-view-id) skg-view-id)
             (derived-mode-p 'skg-content-view-mode)))))

(defun skg-close-all-skg-buffers ()
  "Kill all skg buffers (see `skg-buffer-p' for what counts).
Clears each buffer's modified flag first, since stale views
are not worth saving. Each kill triggers `skg-send-close-view'
via the buffer's `kill-buffer-hook' (which is a no-op after
`skg-reload' has stripped the hook)."
  (interactive)
  (let ((bufs (cl-remove-if-not #'skg-buffer-p (buffer-list))))
    (dolist (buf bufs)
      (with-current-buffer buf
        (set-buffer-modified-p nil))
      (kill-buffer buf))
    (message "Closed %d skg buffer(s)." (length bufs))))

(provide 'skg-buffer)
