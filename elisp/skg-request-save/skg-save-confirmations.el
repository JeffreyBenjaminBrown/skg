;;; skg-save-confirmations.el --- Handle a save's confirmation requests  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; What the client does when the server stops a save to ask. Each
;;; handler here answers one of the alternatives to save-result that
;;; 'skg--send-save-buffer' registers: a follow-confirmation
;;; ('skg--follow-confirmation-handler'), a delete-from-confirmation
;;; ('skg--delete-from-confirmation-handler'), a strandeds-confirmation
;;; ('skg--strandeds-confirmation-handler'), a
;;; telescope-hoist-confirmation
;;; ('skg--telescope-hoist-confirmation-handler'), or an
;;; overPrivateText-telescope-confirmation, a text release
;;; ('skg--save-text-release-confirmation-handler'). All but the last
;;; ask the user and re-issue the same save
;;; ('skg-request-save-buffer') with the answer; the last asks the
;;; server to rerender the withheld views, since the save was written.
;;;
;;; A follower shows the *SKG Follow Confirmation* buffer, where
;;; 'skg-approve-follow' (C-c C-c) re-saves with the followers approved,
;;; 'skg-decline-follow' (C-c C-k) declines, and C-c s s sets a clone's
;;; skgrepo. Its Neovim twin is 'nvim/lua/skg/save/confirmations.lua'.
;;;
;;; Code:

(require 'cl-lib)
(require 'skg-log)
(require 'skg-length-prefix) ; for skg-tell-answer-not-applied
(require 'skg-buffer)
(require 'skg-metadata)
(require 'skg-request-repo)          ; for skg--change-repo-at-point
(require 'skg-config)        ; for skg--owned-repos
(require 'skg-picker)        ; for skg--completing-read-with-cycle
;; skg-request-save requires this file, so these are defined by the
;; time any handler here runs.
(declare-function skg-request-save-buffer "skg-request-save"
                  (&optional approved-follows follow-skgrepos approved-hoist-pids
                             strandeds-review delete-from))
(declare-function skg--end-save-without-save-result "skg-request-save" ())
(declare-function skg-big-nonfatal-message "skg-messages"
                  (buffer-name message-text content))
(declare-function skg--message-list-nonempty-p "skg-messages"
                  (message-list))
(declare-function skg--save-hides-message "skg-request-save"
                  (hides &optional shown))
(declare-function skg--request-rerender-views "skg-request-rerender-all-views"
                  (view-ids approved-pids))

(defconst skg-follow-repo-placeholder "PICK-A-REPO"
  "Sentinel repo the server pre-fills for a clone-to-be whose repo
the user has not specified (in the saved metadata or a prior round).
`skg--follow-choose-placeholder-repos' prompts for a replacement per
carrying clone (the user can also set one with C-c s s);
`skg-approve-follow' refuses while any remains. Must match
FOLLOW_REPO_PLACEHOLDER in server/from_text/follow.rs.")

(defvar-local skg--follow-source-buffer nil
  "In a follow-confirmation buffer, the source buffer whose save raised the
followers. `skg-approve-follow' re-saves it (approved); `skg-decline-follow'
leaves things untouched.")

(defvar-local skg--follow-suppress-strip-on-kill nil
  "When non-nil, `skg--follow-confirmation-on-kill' does not strip the
source's follow atom. `skg-approve-follow' sets it before killing this
buffer, because its re-save still needs the atom to skgsave-commit the follower.")

(defvar-local skg--follow-delete-from nil
  "In a follow-confirmation buffer, the delete-from choice the following save
carried, which `skg-approve-follow' carries again.")

(defvar-local skg--follow-strandeds-review nil
  "In a follow-confirmation buffer, the strandeds review the following save
carried, for `skg-approve-follow' to carry again.")

(defvar-local skg--pending-follow-result nil
  "On a follower's source buffer, while the approved re-save is pending, the
alist ((N . SKGREPO) ...) it carries: each followed node's ID and the
owned skgrepo its clone goes into.  The save-result handler reports the
save's outcome against them.")

(defun skg--follow-confirmation-on-kill ()
  "`kill-buffer-hook' for a follow-confirmation buffer: dismissing it
without approving strips the lingering (viewRequests follow) atom from the
source buffer, so the next save does not silently re-follow. This covers
killing the buffer directly (C-x k, q, etc.); `skg-decline-follow' already
strips explicitly, and `skg-approve-follow' suppresses this (its re-save
needs the atom, and the server drops it on re-render). Stripping is
idempotent, so a redundant call after a decline is a harmless no-op."
  (unless skg--follow-suppress-strip-on-kill
    (when (buffer-live-p skg--follow-source-buffer)
      (with-current-buffer skg--follow-source-buffer
        (skg-strip-follow-requests-in-buffer)))))

(defun skg--follows-phrase (follow-skgrepos)
  "Describe FOLLOW-SKGREPOS, an alist ((N . SKGREPO) ...), as in
\"1 node into skgrepo A\" or \"2 nodes into skgrepos A, B\"."
  (let ((count (length follow-skgrepos))
        (skgrepos (delete-dups (mapcar #'cdr follow-skgrepos))))
    (format "%d %s into %s %s"
            count (if (= count 1) "node" "nodes")
            (if (cdr skgrepos) "skgrepos" "skgrepo")
            (string-join skgrepos ", "))))

(defun skg--close-follow-confirmation (confirmation source follow-skgrepos)
  "Close CONFIRMATION once its followers are approved, and record
FOLLOW-SKGREPOS on SOURCE as its pending follow result.  Each window
showing CONFIRMATION is quit as by `quit-window': a window
`display-buffer' made for it is deleted, and one it borrowed shows
its earlier buffer again, so no split is left unexplained.  The echo
area says the save is under way."
  (dolist (window (get-buffer-window-list confirmation nil t))
    (when (window-live-p window)
      (quit-restore-window window)))
  (with-current-buffer source
    (setq skg--pending-follow-result follow-skgrepos))
  (let ((kill-buffer-query-functions nil))
    (kill-buffer confirmation))
  (message "Follow approved; saving %s..." (skg--follows-phrase follow-skgrepos)))

(defun skg--finish-pending-follow-result (save-buffer payload)
  "Report the outcome of SAVE-BUFFER's approved follow save, from its
save-result PAYLOAD.  Success goes to the echo area, followed by any
hides the save reports.  A failure says so there too; its errors, and
any warnings, are in the buffer `skg-handle-save-sexp' showed.  A result
that cannot be read gets a buffer of its own."
  (when (buffer-live-p save-buffer)
    (let ((follow-skgrepos
           (buffer-local-value 'skg--pending-follow-result save-buffer)))
      (when follow-skgrepos
        (with-current-buffer save-buffer
          (setq skg--pending-follow-result nil))
        (let ((follows (skg--follows-phrase follow-skgrepos)))
          (condition-case err
              (let* ((response (read payload))
                     (errors (cadr (assoc 'errors response)))
                     (warnings (cadr (assoc 'warnings response)))
                     (hides (cadr (assq 'hides response))))
                (if (skg--message-list-nonempty-p errors)
                    (message "Following %s failed; the errors are shown in their own buffer."
                             follows)
                  (message "%s"
                           (skg--save-hides-message
                            hides
                            (format "Followed %s%s." follows
                                    (if (skg--message-list-nonempty-p warnings)
                                        ", with warnings (shown in their own buffer)"
                                      ""))))))
            (error
             (skg-big-nonfatal-message
              "*SKG Follow Result*"
              (format "Following %s: could not read the save result." follows)
              (format "* Following %s: could not read the save result.\n%S\n"
                      follows err)))))))))

(defun skg--follow-confirmation-handler (save-buffer payload &optional strandeds-review
                                                     delete-from)
  "Handle a `follow-confirmation' LP message: the save edited foreign
node(s) and was not pre-approved, so nothing was skgsave-committed. Show the
confirmation buffer (which lists the nodes that would be followed) and,
interactively, prompt for any clone repo not yet specified, then ask
whether to approve.

Terminal, like `skg--save-result-handler': remove the streaming handlers
and the unfired save-result one-shot (decrementing the pending count for
it), end the stream, and unlock. STRANDEDS-REVIEW and DELETE-FROM are the
review and the delete-from choice the save carried, which the approving
re-save carries again."
  (skg--end-save-without-save-result)
  (let ((confirm-buf
         ;; The condition-case guards only response parsing/display.
         ;; The interactive flow below runs outside it: a refusal
         ;; (user-error) from `skg-approve-follow' must reach the user,
         ;; not the log -- nesting it here used to swallow the
         ;; \"pick a repo first\" refusal, so approving with a
         ;; placeholder skgrepo silently did nothing.
         (condition-case err
             (let* ((response (read payload))
                    (content (cadr (assoc 'content response)))
                    (to-minibuffer (cadr (assoc 'to-minibuffer response)))
                    (buf (skg--show-follow-confirmation content save-buffer)))
               (with-current-buffer buf
                 (setq skg--follow-strandeds-review strandeds-review)
                 (setq skg--follow-delete-from delete-from))
               (when to-minibuffer (message "%s" to-minibuffer))
               buf)
           (error
            (skg-log 'error 'save "follow-confirmation handler error: %S" err)
            (skg-tell-answer-not-applied
             "follow-confirmation" err
             "nothing was saved, and the follow confirmation was not shown")
            nil))))
    (when (and confirm-buf (not noninteractive))
      ;; In batch (tests) the caller drives skg-approve-follow /
      ;; skg-decline-follow directly; interactively, ask now. Quitting
      ;; (C-g) any prompt leaves the confirmation buffer open: set
      ;; skgrepos with C-c s s and approve with C-c C-c, or decline
      ;; with C-c C-k.
      (with-current-buffer confirm-buf
        (skg--follow-choose-placeholder-repos)
        (if (yes-or-no-p "Follow the listed node(s)? ")
            (skg-approve-follow)
          (skg-decline-follow))))))

;;; Delete-from confirmation: under a skgrepo restriction, the save's deletes
;;; would strip records the skgrepo restriction keeps out. The user chooses
;;; whether those go too.

(defun skg--delete-from-confirmation-handler
    (save-buffer payload approved-follows follow-skgrepos
                 approved-hoist-pids strandeds-review)
  "Handle a `delete-from-confirmation' message for SAVE-BUFFER: records the
skgrepo restriction keeps out name a graphnode the save deletes, and
nothing was skgsave-committed. Ask \"Delete from: (c)ancel, (v)isible
records only, (a)ll owned records\", and re-issue the same save with the
choice, carrying the other approvals along. Cancel saves nothing."
  (skg--end-save-without-save-result)
  (condition-case err
      (let* ((response (read payload))
             (count (cadr (assoc 'count response)))
             (prompt (or (cadr (assoc 'prompt response))
                         "Records the skgrepo restriction keeps out name a deleted graphnode.")))
        (if noninteractive
            (message "%s restricted record(s) name a deleted graphnode; nothing was saved"
                     count)
          (let ((delete-from
                 (skg--delete-from-of-choice
                  (read-char-choice
                   (concat prompt
                           " Delete from: (c)ancel, (v)isible records only, (a)ll owned records ")
                   '(?c ?v ?a)))))
            (if (not delete-from)
                (message "Nothing was saved.")
              (with-current-buffer save-buffer
                (skg-request-save-buffer
                 approved-follows follow-skgrepos approved-hoist-pids
                 strandeds-review delete-from))))))
    (error
     (skg-log 'error 'save "delete-from-confirmation handler error: %S" err)
     (skg-tell-answer-not-applied
      "delete-from-confirmation" err
      "the save stopped for a confirmation, which failed, so it may not have saved"))))

(defun skg--delete-from-of-choice (choice)
  "The delete-from field's value for CHOICE, a key of the delete-from
prompt: \"visible\" for ?v, \"all\" for ?a, nil (cancel) otherwise."
  (pcase choice
    (?v "visible")
    (?a "all")
    (_ nil)))

;;; Strandeds confirmation: a home skgrepo move would leave relationships at their
;;; old, more private skgrepos. The server decides which
;;; (server/from_text/strandeds.rs); the user chooses which to reset to default.

(defun skg--strandeds-confirmation-handler
    (save-buffer payload approved-follows follow-skgrepos
                 approved-hoist-pids &optional delete-from)
  "Handle a `strandeds-confirmation' message for SAVE-BUFFER: the save's home
skgrepo moves would strand the relationships it lists, and nothing was
skgsave-committed. Show them, ask which to reset to default, and re-issue the
same save with that review, carrying the other approvals along."
  (skg--end-save-without-save-result)
  (condition-case err
      (let* ((response (read payload))
             (strandeds (skg--strandeds-from-response response))
             (prompt (or (cadr (assoc 'prompt response))
                         "Reset the stranded relationships to default? ")))
        (if noninteractive
            (message "%d relationship(s) would be stranded; nothing was saved"
                     (length strandeds))
          (skg--show-strandeds strandeds)
          (let ((review (skg--strandeds-review-from-choice
                         strandeds
                         (car (read-multiple-choice
                               prompt
                               '((?a "all" "reset every listed relationship to default")
                                 (?n "none" "save, leaving them where they are")
                                 (?c "choose" "ask about each")
                                 (?q "quit" "save nothing"))))
                         #'y-or-n-p)))
            (if (not review)
                (message "Nothing was saved.")
              (with-current-buffer save-buffer
                (skg-request-save-buffer
                 approved-follows follow-skgrepos approved-hoist-pids
                 review delete-from))))))
    (error
     (skg-log 'error 'save "strandeds-confirmation handler error: %S" err)
     (skg-tell-answer-not-applied
      "strandeds-confirmation" err
      "the save stopped for a confirmation, which failed, so it may not have saved"))))

(defun skg--strandeds-from-response (response)
  "The stranded relationships in a strandeds-confirmation RESPONSE, each a
plist (:relation :recorder :member :relRepo :default) of strings."
  (mapcar (lambda (entry)
            (let ((field (lambda (key)
                           (format "%s" (cadr (assoc key entry))))))
              (list :relation (funcall field 'relation)
                    :recorder (funcall field 'recorder)
                    :member   (funcall field 'member)
                    :relRepo  (funcall field 'relRepo)
                    :default  (funcall field 'default))))
          (cadr (assoc 'strandeds response))))

(defun skg--stranded-description (stranded)
  "One line describing STRANDED, a plist from `skg--strandeds-from-response'."
  (format "%s %s %s: stays at %s; its default is now %s"
          (plist-get stranded :recorder) (plist-get stranded :relation)
          (plist-get stranded :member) (plist-get stranded :relRepo)
          (plist-get stranded :default)))

(defun skg--show-strandeds (strandeds)
  "List STRANDEDS in the *SKG Stranded Relationships* buffer."
  (with-current-buffer (get-buffer-create "*SKG Stranded Relationships*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert "These relationships would stay in their old, more private skgrepos:\n")
      (dolist (stranded strandeds)
        (insert "- " (skg--stranded-description stranded) "\n"))
      (goto-char (point-min))
      (special-mode))
    (display-buffer (current-buffer))))

(defun skg--strandeds-review-from-choice (strandeds choice ask)
  "The strandeds review CHOICE (a key from the strandeds prompt) makes of
STRANDEDS: (reviewed . TRIPLES), each TRIPLE (RELATION RECORDER MEMBER)
a relationship to reset to default; or nil, to save nothing. For ?c, ASK is
called with a prompt per relationship, and resets to default those it accepts."
  (let ((triple (lambda (stranded)
                  (list (plist-get stranded :relation)
                        (plist-get stranded :recorder)
                        (plist-get stranded :member)))))
    (pcase choice
      (?a (cons 'reviewed (mapcar triple strandeds)))
      (?n (list 'reviewed))
      (?c (cons 'reviewed
                (delq nil
                      (mapcar (lambda (stranded)
                                (when (funcall ask
                                               (format "Reset %s to default? "
                                                       (skg--stranded-description
                                                        stranded)))
                                  (funcall triple stranded)))
                              strandeds))))
      (_ nil))))

(defun skg--telescope-hoist-confirmation-handler
    (save-buffer payload approved-follows follow-skgrepos
                 &optional strandeds-review delete-from)
  "Handle the text-free terminal Hoist challenge for SAVE-BUFFER.
The server has skgsave-committed nothing.  On approval, reissue the same save with
the exact candidate PIDs; on Abort, leave the buffer and every .skg file
untouched.  FOLLOW-APPROVED and FOLLOW-REPOS survive if this challenge arose
on a retry that had already received follow authority, STRANDEDS-REVIEW
if it had already been reviewed, and DELETE-FROM if it had been chosen."
  (skg--end-save-without-save-result)
  (condition-case err
      (let* ((response (read payload))
             (telescopes (cadr (assoc 'telescopes response)))
             (approved-pids
              (mapcar (lambda (entry)
                        (format "%s" (cadr (assoc 'pid entry))))
                      telescopes))
             (prompt (or (cadr (assoc 'prompt response))
                         "Hoist lower title/body text to home? ")))
        (if noninteractive
            (message "Hoist required for %s; nothing was saved"
                     (mapconcat #'identity approved-pids ", "))
          (if (yes-or-no-p prompt)
              (with-current-buffer save-buffer
                (skg-request-save-buffer
                 approved-follows follow-skgrepos approved-pids
                 strandeds-review delete-from))
            (message
             "Hoist aborted; nothing was saved. Repair the .skg sections manually."))))
    (error
     (skg-log 'error 'save
              "telescope-hoist-confirmation handler error: %S" err)
     (skg-tell-answer-not-applied
      "telescope-hoist-confirmation" err
      "the save stopped for a confirmation, which failed, so it may not have saved"))))

(defun skg--save-text-release-confirmation-handler (payload)
  "Handle a save-rerender text release challenge, the terminal message
of a save whose rerender would show text from overPrivateText
telescopes under the skgrepo restriction. The save has been written,
but the server has sent none of the rerendered text; its challenge
names the views withheld, the saved one first. Approval asks the
server to rerender those views, approving the PIDs the challenge
lists (`skg--request-rerender-views'); the save is not sent again,
since it would apply a second time (creating a new root of the view
again, or refused because a container it gave a new child would be an
edited stale graphnode).
Declining leaves the buffers as they are."
  (skg--end-save-without-save-result)
  (condition-case err
      (let* ((response (read payload))
             (approved-pids
              (mapcar (lambda (pid) (format "%s" pid))
                      (cadr (assoc 'pids response))))
             (withheld-view-ids
              (mapcar (lambda (view-id) (format "%s" view-id))
                      (cadr (assoc 'view-ids response))))
             (prompt (or (cadr (assoc 'prompt response))
                         "Display staged text from overPrivateText telescopes? ")))
        (if noninteractive
            (message "Saved, but protected rerender text was withheld for %s"
                     (mapconcat #'identity approved-pids ", "))
          (if (yes-or-no-p prompt)
              (skg--request-rerender-views withheld-view-ids approved-pids)
            (message
             "Save succeeded; protected rerender text remains withheld and buffers are unchanged."))))
    (error
     (skg-log 'error 'save
              "save text-release confirmation handler error: %S" err)
     (skg-tell-answer-not-applied
      "overPrivateText-telescope-confirmation" err
      "the server saved, but the views it withheld were not redrawn"))))

(defun skg--follow-suggested-repo-above-point ()
  "Return the suggested repo named by the comment directly above the
headline at point, or nil. The server writes that comment above each
clone-to-be whose repo the user has not yet specified."
  (save-excursion
    (forward-line -1)
    (when (looking-at
           "^# Suggested repo for the clone below: \\(.+\\)$")
      (string-trim (match-string 1)))))

(defun skg--follow-choose-placeholder-repos ()
  "Prompt for an owned repo for each clone-to-be still carrying
`skg-follow-repo-placeholder', writing the choice into the buffer.
The server's suggested repo (the comment above the clone) is the
default; S-left/S-right cycle through the repos you own. A no-op
when every clone's repo is already specified -- notably when the
saved metadata itself specified it (the server then omits the
placeholder): no redundant ask."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward org-heading-regexp nil t)
      (beginning-of-line)
      (let ((sexp (skg--metadata-sexp-at-point-or-nil)))
        (when (and (= (org-current-level) 1)
                   sexp
                   (equal (skg--node-repo sexp)
                          skg-follow-repo-placeholder))
          (let* ((title (nth 2 (skg-split-as-stars-metadata-title
                                (skg-get-current-headline-text))))
                 (suggested (skg--follow-suggested-repo-above-point))
                 (owned (skg--owned-repos))
                 (default (or suggested (car owned)))
                 (choice (skg--completing-read-with-cycle
                          (format "Repo for the clone \"%s\" (default %s): "
                                  title default)
                          owned nil t nil nil default nil owned)))
            (skg--change-repo-at-point
             (if (string-empty-p choice) default choice)))))
      (forward-line 1))))

(defun skg--show-follow-confirmation (content save-buffer)
  "Show CONTENT in the *SKG Follow Confirmation* buffer, recording
SAVE-BUFFER as its source, and return the buffer. The buffer is a
navigable content view (so id-push / search work). It is editable so
each clone's repo can be set (the handler's minibuffer prompts write
into it; C-c s s on a clone-to-be works too), but it is not an ordinary
save target: skg-view-id is left nil (tripping the nil-view-id save
guard) and C-x C-s is rebound to refuse, because a stray normal save of
its id-less clone-to-be parents would create bare nodes. Only C-c C-c
\(approve) and C-c C-k (decline) act on it."
  (let ((buf (get-buffer-create "*SKG Follow Confirmation*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (or content ""))
        (skg-content-view-mode)
        (setq mode-name ;; not "SKG": this is not a savable view
              "skg-follow-ask")
        (when (fboundp 'heralds-minor-mode) (heralds-minor-mode))
        (goto-char (point-min)))
      ;; nil view-id: not a registered view, and the ordinary-save guard
      ;; rejects M-x skg-request-save-buffer on it.
      (setq skg-view-id nil)
      (setq skg--follow-source-buffer save-buffer)
      (setq skg--follow-suppress-strip-on-kill nil)
      ;; Dismissing this buffer without approving (killing it directly,
      ;; not via C-c C-k) must still strip the source's follow atom.
      (add-hook 'kill-buffer-hook #'skg--follow-confirmation-on-kill nil t)
      ;; Copy the mode map first so these overrides stay buffer-local --
      ;; local-set-key mutates (current-local-map) in place, which is the
      ;; shared skg-content-view-mode-map; rebinding C-x C-s on the shared
      ;; map would break saving in every content view.
      (use-local-map (copy-keymap (current-local-map)))
      ;; C-c C-c skgsave-commits the followers; C-c C-k declines; C-x C-s refuses
      ;; (this buffer must not be saved as ordinary content).
      (local-set-key (kbd "C-c C-c") #'skg-approve-follow)
      (local-set-key (kbd "C-c C-k") #'skg-decline-follow)
      (local-set-key (kbd "C-x C-s") #'skg--follow-confirmation-refuse-save)
      (set-buffer-modified-p nil))
    (display-buffer buf)
    buf))

(defun skg--follow-confirmation-refuse-save ()
  "Refuse an ordinary save of the follow-confirmation buffer.
Its clone-to-be parents are id-less owned-repo nodes; saving them as
ordinary content would create bare nodes. Approve with C-c C-c (skgsave-commits
the followers) or decline with C-c C-k."
  (interactive)
  (user-error
   "This is the follow-confirmation buffer; use C-c C-c to approve or C-c C-k to decline"))

(defun skg--follow-repos-from-confirmation-buffer ()
  "Walk the follow-confirmation buffer; return an alist ((N . REPO) ...).
Each level-1 headline is a clone-to-be carrying (skgRepos (nodeRepo
REPO)) and no gnid; each of its level-2 children is an original
carrying (gnid N). The
clone's REPO (rotated by the user, or the default) is paired with each
child's id N -- the key by which the server applies the chosen repo."
  (let ((pairs nil)
        (parent-skgrepo nil))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward org-heading-regexp nil t)
        (beginning-of-line)
        (let ((level (org-current-level))
              (sexp (skg--metadata-sexp-at-point-or-nil)))
          (cond
           ((= level 1)
            ;; Always rebind on a level-1 headline -- even a
            ;; metadata-less or garbled one -- so it cannot leak a prior
            ;; clone-to-be's repo to a later follower's child.
            (setq parent-skgrepo (and sexp (skg--node-repo sexp))))
           ((and (= level 2) sexp parent-skgrepo)
            (let ((gnid (skg--node-id sexp)))
              (when gnid
                (push (cons gnid parent-skgrepo) pairs))))))
        (forward-line 1)))
    (nreverse pairs)))

(defun skg-approve-follow ()
  "Approve the follow operations listed in this *SKG Follow Confirmation* buffer:
extract each clone's chosen repo, close the confirmation, and re-save
the source buffer with the follow operations approved (carrying those
repos).  When the approved save finishes, the echo area says where the
followers went, or that the save failed
\(`skg--finish-pending-follow-result').

Interactively, first prompts for any clone repo still at
`skg-follow-repo-placeholder' (as the confirmation handler already did
when the buffer appeared -- this catches placeholders that survived,
e.g. after quitting those prompts). Refuses if any placeholder remains
anyway; the confirmation buffer is left open so you can set repos by
hand (C-c s s)."
  (interactive)
  (unless noninteractive
    (skg--follow-choose-placeholder-repos))
  (let ((source skg--follow-source-buffer)
        (strandeds-review skg--follow-strandeds-review)
        (delete-from skg--follow-delete-from)
        (follow-skgrepos (skg--follow-repos-from-confirmation-buffer)))
    (unless (buffer-live-p source)
      (error "The buffer that requested these followers is no longer open"))
    (when (seq-some (lambda (pair)
                      (string= (cdr pair) skg-follow-repo-placeholder))
                    follow-skgrepos)
      (user-error
       "Pick a repo for each clone first: point on a clone-to-be headline, then C-c s s"))
    ;; The atom must survive to the re-save (which skgsave-commits the follower; the
    ;; server then drops it on re-render), so suppress the kill-hook strip.
    (setq skg--follow-suppress-strip-on-kill t)
    (skg--close-follow-confirmation (current-buffer) source follow-skgrepos)
    (with-current-buffer source
      (skg-request-save-buffer t follow-skgrepos nil strandeds-review
                               delete-from))))

(defun skg-decline-follow ()
  "Decline the followers; nothing was written. Strip any lingering explicit
\(viewRequests follow) atom from the source buffer -- otherwise the next save
of that buffer would silently re-follow -- then leave this confirmation
buffer open (it is navigable -- search it for relevant IDs).

Stripping is a no-op for an implicit (foreign) follower, whose source headline
carries no follow atom."
  (interactive)
  (when (buffer-live-p skg--follow-source-buffer)
    (with-current-buffer skg--follow-source-buffer
      (skg-strip-follow-requests-in-buffer)))
  (message
   "Follow declined; nothing was saved. This buffer is left open for reference."))

(provide 'skg-save-confirmations)
