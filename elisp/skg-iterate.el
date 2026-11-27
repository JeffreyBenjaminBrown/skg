;;; skg-iterate.el --- Run a command at each child, or each sibling, of a headline  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; 'skg-iterate-over-children' (C-c i c) reads the next key sequence
;;; and runs the command it names once at each child of the headline
;;; at point; 'skg-iterate-over-siblings' (C-c i s) runs it at each
;;; sibling, the headline at point among them. So C-c i c C-c s e
;;; makes every write-protected node child the editable occurrence of
;;; its node at the next save (and extends an editable one's content,
;;; as C-c s e there does). The rules (what a child is, the order,
;;; refusals, prompts, saves, where point ends) are docs/COMMANDS.org's,
;;; "C-c i c"; in short:
;;; - The targets are the vognode headlines ('skg--vognode-sexp-p')
;;;   among the direct children (or the siblings), in buffer order;
;;;   folders, aliases and change viewnodes are skipped, not looked
;;;   through. On a folder's headline the targets are its members:
;;;   C-c i c C-c s e on the mirrored-content folder (C-c l u) marks
;;;   each member, passing over the folder of those the note hides.
;;; - Each target is named by its viewnode ID, found before the first
;;;   run and looked for again before each, so that a run that changes
;;;   the buffer (a save's redraw) cannot misdirect the next. A target
;;;   no longer found is skipped and counted. A target with no
;;;   viewnode ID yet (pasted since the last save) refuses the whole
;;;   iteration before anything runs.
;;; - Only the commands of 'skg-iterate--command-kinds' run; any other
;;;   is refused. An 'edit' command only edits the buffer; after a
;;;   'save' command the iteration waits until its save is over, and
;;;   stops unless the save left the view saved.
;;; - A command that refuses at a target as it would by hand, before
;;;   editing anything ('skg--refuse-at-this-headline': a ghost for
;;;   C-c s e, say), skips that target, counted in the closing message.
;;;   Any other signal, or a quit, stops the iteration; the message says
;;;   how many ran, of how many.
;;; - While another view has unsaved edits, it refuses when a run's
;;;   edit would pause to ask: in a view without unsaved edits, and for
;;;   a command that saves. No run ever asks ('skg--dirtying-view-
;;;   question-forbidden').
;;; Its Neovim twin is 'nvim/lua/skg/iterate.lua'.
;;;
;;; Code:

(require 'cl-lib)
(require 'org)
(require 'skg-buffer)        ; for skg--unsaved-view-buffers
(require 'skg-id-search)     ; for skg--viewnode-id-headline-regex
(require 'skg-lock-buffers)  ; for skg--stream-in-progress
(require 'skg-metadata)

(defconst skg-iterate--command-kinds
  '( ;; edit: they only edit the buffer, at the headline at point
     ( skg-request-editable-view              . edit )
     ( skg-request-write-protected            . edit )
     ( skg-request-write-protected-recursive  . edit )
     ( skg-delete                             . edit )
     ( skg-delete-recursive                   . edit )
     ( skg-strip-attribution                  . edit )
     ( skg-detach                             . edit )
     ( skg-attach                             . edit )
     ( skg-restore-deleted-node               . edit )
     ( skg-restore-removed-membership         . edit )
     ( skg-set-repo                           . edit )
     ( skg-set-repo-recursive                 . edit )
     ( skg-org-body-toggle                    . edit )
     ;; save: they edit the headline at point, then save the view
     ( skg-show-folderOf-aliases              . save )
     ( skg-show-folderOf-hides                . save )
     ( skg-show-folderOf-forks                . save )
     ( skg-show-folderOf-flags                . save )
     ( skg-show-folderOf-containers           . save )
     ( skg-show-folderOf-mentioners           . save )
     ( skg-show-folderOf-mirroredContent      . save )
     ( skg-mark-node-processed                . save )
     ( skg-mark-node-unprocessed              . save )
     ( skg-mark-rel-processed                 . save )
     ( skg-mark-rel-unprocessed               . save )
     ( skg-mark-both-processed                . save )
     ( skg-mark-both-unprocessed              . save )
     ( skg-mark-homeSkgrepo-move-processed    . save )
     ( skg-mark-homeSkgrepo-move-unprocessed  . save ))
  "The commands C-c i c and C-c i s run, each with how it runs: `edit'
\(it only edits the buffer) or `save' (it edits, then saves the view).
Each acts on the headline at point alone, and leaves the current buffer
current. Any other command is refused: one that acts on the whole
buffer, opens or kills a buffer, asks the server outside a save, or
whose save ends in a confirmation buffer. A command bound under an
alias (skg-set-editable) is listed by the name the alias stands for.")

(defun skg-iterate-over-children (&optional prefix-argument)
  "Read a key sequence, and run its command once at each child of the
headline at point, passing on PREFIX-ARGUMENT. The children are the
direct child headlines that stand for a graphnode, in buffer order.
See docs/COMMANDS.org, \"C-c i c\"."
  (interactive "P")
  (skg-iterate--run "children" "C-c i c" prefix-argument
                    (skg-iterate--child-starts)))

(defun skg-iterate--child-starts ()
  "Where each direct child headline of the headline at point starts,
in buffer order."
  (save-excursion
    (skg-iterate--back-to-headline)
    (when (org-goto-first-child)
      (skg-iterate--sibling-chain-starts))))

(defun skg-iterate-over-siblings (&optional prefix-argument)
  "Read a key sequence, and run its command once at each sibling of the
headline at point, the headline at point among them, passing on
PREFIX-ARGUMENT. The siblings of a view root are the other roots.
See docs/COMMANDS.org, \"C-c i c\"."
  (interactive "P")
  (skg-iterate--run "siblings" "C-c i s" prefix-argument
                    (save-excursion
                      (skg-iterate--back-to-headline)
                      (skg-iterate--sibling-chain-starts))))

(defun skg-iterate--back-to-headline ()
  "Move to the start of the headline at point (the one whose body point
is in), or refuse before the first headline."
  (condition-case nil
      (org-back-to-heading t)
    (error (user-error "Not on a headline"))))

(defun skg-iterate--sibling-chain-starts ()
  "Where each headline of the sibling chain of the headline at point
starts, that headline included, in buffer order: the headlines of its
level between its parent's other children, or, for a root, the roots."
  (save-excursion
    (let ((first (point)))
      ;; A failing 'org-get-previous-sibling' moves to the parent.
      (while (org-get-previous-sibling)
        (setq first (point)))
      (goto-char first))
    (let ((starts (list (point))))
      (while (org-get-next-sibling)
        (push (point) starts))
      (nreverse starts))))

(defun skg-iterate--run (targets-word prefix-keys prefix-argument headline-starts)
  "Find the vognode targets among HEADLINE-STARTS, read the command to
run from the next key sequence (PREFIX-KEYS named it), and run it at
each target with PREFIX-ARGUMENT. TARGETS-WORD, \"children\" or
\"siblings\", names the targets in what the user is told."
  (when skg--stream-in-progress
    (user-error "skg: %s is in progress; try again when it ends"
                skg--stream-in-progress))
  (let* ((target-vnids (skg-iterate--target-viewnode-ids
                        headline-starts targets-word))
         (origin-vnid (save-excursion
                        (skg-iterate--back-to-headline)
                        (skg--metadata-vnid
                         (skg--metadata-sexp-at-point-or-nil))))
         (command-name (skg-iterate--read-command-name
                        prefix-keys targets-word (length target-vnids)))
         (kind (cdr (assq (skg-iterate--command-named command-name)
                          skg-iterate--command-kinds))))
    (skg-iterate--refuse-if-a-run-would-ask kind)
    (skg-iterate--run-at-each
     command-name kind target-vnids targets-word prefix-argument
     origin-vnid)))

(defun skg-iterate--refuse-if-a-run-would-ask (kind)
  "Refuse when another view has unsaved edits and a run's edit would
make this view go from saved to unsaved, which pauses the edit to ask
\(`skg--confirm-before-dirtying-another-view'): when this view is
saved, or when the command, of KIND, saves it after each run. In a
buffer with view keys that is no view (the fork confirmation), no
edit asks, and a command of KIND `save' is refused: such a buffer is
not saved."
  (cond
   ((not skg-view-id)
    (when (eq kind 'save)
      (user-error "C-c i c runs a saving command only in a view")))
   ((and (or (not (buffer-modified-p))
             (eq kind 'save))
         (skg--unsaved-view-buffers (current-buffer)))
    (user-error "Another skg view has unsaved edits: save or revert it first"))))

(defun skg-iterate--target-viewnode-ids (headline-starts targets-word)
  "The viewnode ID of each vognode headline among HEADLINE-STARTS, in
order. Refuses when there is none, and when one has no viewnode ID:
it could not be found again after a run changed the buffer."
  (let* ((vognode-metadatas
          (save-excursion
            (cl-loop for start in headline-starts
                     for metadata = (progn
                                      (goto-char start)
                                      (skg--metadata-sexp-at-point-or-nil))
                     when (skg--vognode-sexp-p metadata)
                     collect metadata)))
         (vnids (mapcar #'skg--metadata-vnid vognode-metadatas))
         (unnamed (cl-count nil vnids)))
    (cond ((null vnids)
           (user-error "No %s here to run a command on" targets-word))
          ((> unnamed 0)
           (user-error "Save first: %d of the %d %s have no viewnode ID yet, so they could not be found again after each run"
                       unnamed (length vnids) targets-word)))
    vnids))

(defun skg-iterate--read-command-name (prefix-keys targets-word count)
  "Read a key sequence and return the command it is bound to, as the
symbol it is bound to (an alias stays an alias). M-x reads a command
name instead. Refuses an unbound key sequence, C-c i c and C-c i s
themselves (PREFIX-KEYS is the one typed), and any command that
`skg-iterate--command-kinds' does not list. TARGETS-WORD and COUNT
make the prompt."
  (let* ((keys (read-key-sequence
                (format "%s: the command to run at each of %d %s: "
                        prefix-keys count
                        (skg-iterate--number-agreeing targets-word count))))
         (bound (key-binding keys t))
         (command (if (eq bound 'execute-extended-command)
                      (intern (read-extended-command))
                    bound)))
    (cond ((not (commandp command))
           (user-error "%s is undefined"
                       (if (eq bound 'execute-extended-command)
                           command
                         (key-description keys))))
          ((memq (skg-iterate--command-named command)
                 '(skg-iterate-over-children skg-iterate-over-siblings))
           (user-error "%s cannot run C-c i c or C-c i s" prefix-keys))
          ((not (assq (skg-iterate--command-named command)
                      skg-iterate--command-kinds))
           (user-error "%s does not run %s: it runs only a command that acts on the headline at point alone (docs/COMMANDS.org, \"C-c i c\")"
                       prefix-keys command)))
    command))

(defun skg-iterate--command-named (command)
  "The command that COMMAND, a symbol, stands for: itself, or the end of
its chain of aliases."
  (while (and (symbolp command)
              (fboundp command)
              (symbolp (symbol-function command)))
    (setq command (symbol-function command)))
  command)

(defun skg-iterate--run-at-each (command kind target-vnids targets-word
                                         prefix-argument origin-vnid)
  "Run COMMAND, of KIND (see `skg-iterate--command-kinds'), at the
headline of each of TARGET-VNIDS in turn, looked for again before each
run, with PREFIX-ARGUMENT as its prefix argument; then return point to
the headline of ORIGIN-VNID, if it is still there. A target no longer
found is skipped, and so is one where the command refuses as it would
by hand, before editing anything (`skg--refuse-at-this-headline'). A
run that signals otherwise, or a quit, stops the iteration. Says what
happened, naming the targets TARGETS-WORD."
  (let ((buffer (current-buffer))
        (total (length target-vnids))
        (ran 0)
        (gone 0)
        (skips nil) ;; (PHRASE . COUNT), the latest phrase first
        (stopped nil))
    (condition-case condition
        (dolist (vnid target-vnids)
          (let ((start (skg-iterate--headline-start-of vnid)))
            (if (not start)
                (cl-incf gone)
              (goto-char start)
              (condition-case refusal
                  (let ((current-prefix-arg prefix-argument)
                        (skg--headline-refusals-skip t)
                        (skg--dirtying-view-question-forbidden t))
                    (call-interactively command)
                    (skg-iterate--wait-for-the-run kind buffer)
                    (cl-incf ran))
                (skg-refused-at-this-headline
                 (let ((entry (assoc (cadr refusal) skips)))
                   (if entry
                       (cl-incf (cdr entry))
                     (push (cons (cadr refusal) 1) skips))))))))
      (quit (let ((in-flight skg--stream-in-progress)) ;; its run's save
              (setq stopped (format "Stopped at %s %d of %d, after %s ran on %d%s"
                                    (skg-iterate--singular targets-word)
                                    (+ ran gone (skg-iterate--skipped skips) 1)
                                    total command
                                    (if in-flight (1+ ran) ran)
                                    (if in-flight
                                        "; its save is still running"
                                      "")))))
      (error (setq stopped (format "%s failed at %s %d of %d, after it ran on %d: %s"
                                   command (skg-iterate--singular targets-word)
                                   (+ ran gone (skg-iterate--skipped skips) 1)
                                   total ran
                                   (error-message-string condition)))))
    (when (buffer-live-p buffer)
      (set-buffer buffer)
      (let ((origin-start (and origin-vnid
                               (skg-iterate--headline-start-of origin-vnid))))
        (when origin-start (goto-char origin-start))))
    (message "%s"
             (or stopped
                 (skg-iterate--ran-message
                  command ran total targets-word gone (reverse skips))))))

(defun skg-iterate--skipped (skips)
  "How many targets SKIPS, ((PHRASE . COUNT) ...), counts."
  (apply #'+ (mapcar #'cdr skips)))

(defun skg-iterate--ran-message (command ran total targets-word gone skips)
  "What an iteration that ran to its end says: that COMMAND ran on RAN
of TOTAL targets, named TARGETS-WORD, then how many were GONE when
their turn came, and, for each (PHRASE . COUNT) of SKIPS in order, how
many it skipped, as \"skipped COUNT PHRASE\"."
  (if (and (= gone 0) (null skips))
      (format "Ran %s on %d %s" command ran
              (skg-iterate--number-agreeing targets-word ran))
    (concat
     (format "Ran %s on %d of %d %s" command ran total targets-word)
     (if (= gone 0) ""
       (format ": %d %s gone when its turn came"
               gone (if (= gone 1) "was" "were")))
     (if (null skips) ""
       (concat "; skipped "
               (mapconcat (lambda (skip) (format "%d %s" (cdr skip) (car skip)))
                          skips ", "))))))

(defun skg-iterate--headline-start-of (vnid)
  "Where the headline carrying viewnode ID VNID starts in the current
buffer, or nil."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search nil))
      (when (re-search-forward (skg--viewnode-id-headline-regex vnid) nil t)
        (line-beginning-position)))))

(defun skg-iterate--wait-for-the-run (kind buffer)
  "Wait until no request a run began is in flight, so the next run
sees the buffer it left. After a run of KIND `save', signal unless
BUFFER is still there and saved: its save was refused, or ended in a
confirmation."
  (while skg--stream-in-progress
    (accept-process-output nil 0.05))
  (unless (buffer-live-p buffer)
    (error "Its buffer is gone"))
  (set-buffer buffer)
  (when (and (eq kind 'save) (buffer-modified-p))
    (error "Its save did not finish (it was refused, or awaits a confirmation)")))

(defun skg-iterate--singular (targets-word)
  "\"child\" for \"children\", \"sibling\" for \"siblings\"."
  (if (string= targets-word "children") "child" "sibling"))

(defun skg-iterate--number-agreeing (targets-word count)
  "TARGETS-WORD, or its singular when COUNT is 1."
  (if (= count 1) (skg-iterate--singular targets-word) targets-word))

(provide 'skg-iterate)
