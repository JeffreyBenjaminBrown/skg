;;; skg-keymaps-and-aliases.el --- Every skg key binding and M-x alias  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Every skg key, and which command it runs; what each command does
;;; is its own file's. The global keys (C-c f RET, C-c f m, C-c f a,
;;; C-c e RET, C-c e l,
;;; C-c h d, C-c g i, C-c g I, C-c v l), the keys in magit, dired, the
;;; minibuffer and shell buffers, and the maps of the skg modes:
;;; 'skg-content-view-mode-map' (a view), 'skg-file-minor-mode-map' (a
;;; .skg file), 'skg-report-mode-map' (a report buffer),
;;; 'skg-linkstack-mode-map', 'skg-sexp-edit-mode-map' and
;;; 'skg-link-edit-mode-map'. The modes themselves are defined
;;; elsewhere ('skg-buffer.el', 'skg-file-minor-mode.el',
;;; 'skg-messages.el', 'skg-linkstack.el', 'skg-sexpr-edit.el',
;;; 'skg-link-edit.el').
;;; 'skg-alias' gives an internal command a user-facing name ('skg-save'
;;; for 'skg-request-save-buffer', say) and hides the internal one from
;;; M-x.
;;;
;;; No requires here: the underlying functions are loaded by
;;; 'skg-client.el', which also requires this file. Adding requires
;;; here would create a cycle. 'skg-reload' does not unload this file
;;; but re-reads it with 'load-file', since 'define-minor-mode'
;;; consults these maps when the modes are defined: unloaded, they
;;; would be void there.
;;;
;;; Code:

(setq ;; By default M-x shows every interactive command, ignoring `completion-predicate'. This passage makes Emacs actually consult each command's `completion-predicate' property — thus letting `skg-alias' hides internal names. This setting is global (not skg-specific), and it enables Emacs's own mode-aware filtering for built-in commands.
 read-extended-command-predicate
 #'command-completion-default-include-p)

(defmacro skg-alias (alias internal)
  "Define ALIAS as a user-facing name for INTERNAL,
and hide INTERNAL from M-x completion."
  `(progn
     (defalias ',alias ',internal)
     (put ',internal 'completion-predicate #'ignore)) )

;;
;; Aliases
;;

(skg-alias skg-save                   skg-request-save-buffer)
(skg-alias skg-request-editable     skg-request-editable-view)
(skg-alias skg-view-heralds-mode      heralds-minor-mode)

;;
;; Keymaps
;;

  (progn ;; Global
  (global-set-key (kbd "C-c f RET") #'skg-find-fast)
  (global-set-key (kbd "C-c f m")   #'skg-find-menu)
  (global-set-key (kbd "C-c f a")   #'skg-find-advanced)
  (global-set-key (kbd "C-c e RET") #'skg-mention-fast)
  (global-set-key (kbd "C-c e l")   #'skg-mention-menu)
  (global-set-key (kbd "C-c h d")   #'skg-define) ;; Global because a term is met in any buffer: messages, other docs.
  (global-set-key (kbd "C-c g i")   #'skg-goto-by-id) ;; Global because it works from any buffer: it only reads a typed/pasted ID.
  (global-set-key (kbd "C-c g I")   #'skg-goto-by-id-as-root)
  (global-set-key (kbd "C-c v l")   #'skg-restrict-repo-set))

(defvar magit-mode-map) ;; defined by magit, which loads after this file
(defvar shell-mode-map) ;; defined by shell, likewise
(defvar dired-mode-map) ;; defined by dired, likewise

(with-eval-after-load 'magit ;; Magit
  ;; Popping to the linkstack would make no sense here,
  ;; because magit buffers cannot be written to.
  ;; Pushing to it could be done from magit, but would be tricky,
  ;; requiring extracting titles from overlays.
  (define-key magit-mode-map (kbd "C-c g RET") #'skg-goto-most-focused)
  (define-key magit-mode-map (kbd "C-c G RET") #'skg-goto-most-focused-and-close-this)
  (define-key magit-mode-map (kbd "C-c g l")   #'skg-goto-least-focused)
  (define-key magit-mode-map (kbd "C-c g r")   #'skg-goto-as-root)
  (define-key magit-mode-map (kbd "C-c G r")   #'skg-goto-as-root-and-close-this)
  (define-key magit-mode-map (kbd "C-c n i")   #'skg-next-id)
  (define-key magit-mode-map (kbd "C-c p i")   #'skg-prev-id))

(with-eval-after-load 'dired ;; Dired
  ;; Only the goto keys, as in magit: the linkstack keys need a title,
  ;; which a dired line lacks.
  (define-key dired-mode-map (kbd "C-c g RET") #'skg-dired-goto)
  (define-key dired-mode-map (kbd "C-c G RET") #'skg-dired-goto-and-close-this)
  (define-key dired-mode-map (kbd "C-c g r")   #'skg-dired-goto-as-root)
  (define-key dired-mode-map (kbd "C-c G r")   #'skg-dired-goto-as-root-and-close-this))

(progn ;; Minibuffer
  (define-key minibuffer-local-map (kbd "C-c o i") #'skg-paste-id)
  (define-key minibuffer-local-map (kbd "C-c o l") #'skg-paste-link)
  (define-key minibuffer-local-map (kbd "C-c O i") #'skg-pop-id)
  (define-key minibuffer-local-map (kbd "C-c O l") #'skg-pop-link))

(with-eval-after-load 'shell ;; M-x shell
  ;; A shell buffer is writable (you can type at the prompt), so
  ;; insert-from-stack ops make sense here, just like in the
  ;; minibuffer.
  (define-key shell-mode-map (kbd "C-c o i") #'skg-paste-id)
  (define-key shell-mode-map (kbd "C-c o l") #'skg-paste-link)
  (define-key shell-mode-map (kbd "C-c O i") #'skg-pop-id)
  (define-key shell-mode-map (kbd "C-c O l") #'skg-pop-link))

;; Pattern used for every mode-map below: a `defvar' declares the
;; variable with an empty `make-sparse-keymap', and a separate
;; top-level form clears-and-repopulates it. Clearing is done by
;; `setcdr … nil' (mutating the keymap list's tail), which preserves
;; the keymap object identity captured by `define-derived-mode' /
;; `define-minor-mode' while ensuring that new bindings added to
;; this file take effect on reload. A naive `(defvar MAP (let ((m
;; (make-sparse-keymap))) …bindings… m))' does not re-run its
;; initialiser on a second load, so edits to the bindings would
;; silently do nothing.

(defvar skg-file-minor-mode-map (make-sparse-keymap)
  ;; The minor mode itself is defined in skg-file-minor-mode.el.
  ;; Ops to push to the linkstack are omitted, like in magit,
  ;; because associating a title with each ID is tricky.
  "Keymap for `skg-file-minor-mode'.")

(let ((map skg-file-minor-mode-map))
  (setcdr map nil)
  (define-key map (kbd "C-c g RET") #'skg-goto-most-focused)
  (define-key map (kbd "C-c G RET") #'skg-goto-most-focused-and-close-this)
  (define-key map (kbd "C-c g l")   #'skg-goto-least-focused)
  (define-key map (kbd "C-c g r")   #'skg-goto-as-root)
  (define-key map (kbd "C-c G r")   #'skg-goto-as-root-and-close-this)
  (define-key map (kbd "C-c n i")   #'skg-next-id)
  (define-key map (kbd "C-c p i")   #'skg-prev-id)
  (define-key map (kbd "C-c o i")   #'skg-paste-id)
  (define-key map (kbd "C-c o l")   #'skg-paste-link)
  (define-key map (kbd "C-c o n")   #'skg-paste-node)
  (define-key map (kbd "C-c O n")   #'skg-pop-node)
  (define-key map (kbd "C-c O i")   #'skg-pop-id)
  (define-key map (kbd "C-c O l")   #'skg-pop-link)
  (define-key map (kbd "C-c v m")   #'skg-edit-link) ;; the link editor; a .skg file has no metadata editor
  (progn;; The global keys, here so that zippy mode reaches them: it reads this map, not the global one.
    (define-key map (kbd "C-c f RET") #'skg-find-fast)
    (define-key map (kbd "C-c f m")   #'skg-find-menu)
    (define-key map (kbd "C-c f a")   #'skg-find-advanced)
    (define-key map (kbd "C-c e RET") #'skg-mention-fast)
    (define-key map (kbd "C-c e l")   #'skg-mention-menu)
    (define-key map (kbd "C-c h d")   #'skg-define)
    (define-key map (kbd "C-c g i")   #'skg-goto-by-id)
    (define-key map (kbd "C-c g I")   #'skg-goto-by-id-as-root)
    (define-key map (kbd "C-c v l")   #'skg-restrict-repo-set))
  (define-key map (kbd "C-c z")     #'skg-zippy-mode))

(defvar skg-content-view-mode-map (make-sparse-keymap)
  "Keymap for `skg-content-view-mode'.")

(let ((map skg-content-view-mode-map))
  (setcdr map nil)
  (progn;; save
    (define-key map (kbd "C-x C-s") #'skg-request-save-buffer))
  (progn;; C-a toggles between line start and title start (after metadata)
    (define-key map (kbd "C-a") #'skg-beginning-of-line))
  (progn;; delete (prefix arg => recursive)
    (define-key map (kbd "C-c <backspace>") #'skg-delete))
  (progn;; text search
    (define-key map (kbd "C-c f RET") #'skg-find-fast)
    (define-key map (kbd "C-c f m")   #'skg-find-menu)
    (define-key map (kbd "C-c f a")   #'skg-find-advanced)
    (define-key map (kbd "C-c e RET") #'skg-mention-fast)
    (define-key map (kbd "C-c e l")   #'skg-mention-menu)
    (define-key map (kbd "C-c h d")   #'skg-define)) ;; global too; here so that zippy mode reaches it
  (progn;; goto. Capital-G variants kill the buffer they were called from.
    (define-key map (kbd "C-c C-o")   #'skg-goto-most-focused) ;; Shadows org-open-at-point, which cannot follow skg links.
    (define-key map (kbd "C-c g RET") #'skg-goto-most-focused)
    (define-key map (kbd "C-c G RET") #'skg-goto-most-focused-and-close-this)
    (define-key map (kbd "C-c g l")   #'skg-goto-least-focused)
    (define-key map (kbd "C-c g r")   #'skg-goto-as-root)
    (define-key map (kbd "C-c G r")   #'skg-goto-as-root-and-close-this)
    (define-key map (kbd "C-c g b")   #'skg-goto-biggest-branch)
    (define-key map (kbd "C-c g i")   #'skg-goto-by-id)
    (define-key map (kbd "C-c g I")   #'skg-goto-by-id-as-root)
    (define-key map (kbd "C-c G i")   #'skg-goto-by-id-and-close-this)
    (define-key map (kbd "C-c g m")   #'skg-goto-in-magit)
    (define-key map (kbd "C-c G m")   #'skg-goto-in-magit-and-close-this)
    (define-key map (kbd "C-c g M")   #'skg-goto-in-magit-parent)
    (define-key map (kbd "C-c G M")   #'skg-goto-in-magit-parent-and-close-this)
    (define-key map (kbd "C-c g v")   #'skg-goto-viewnode-id)) ;; the headline a message names
  (progn;; show folders (C-c l): request a local
    ;; view change the server fulfills on save. No command here saves.
    (define-key map (kbd "C-c l a") #'skg-show-folderOf-aliases)
    (define-key map (kbd "C-c l h") #'skg-show-folderOf-hides)
    (define-key map (kbd "C-c l p") #'skg-show-folderOf-flags)
    (define-key map (kbd "C-c l c") #'skg-show-folderOf-containers)
    (define-key map (kbd "C-c l m") #'skg-show-folderOf-mentioners)
    (define-key map (kbd "C-c l f") #'skg-show-foldersOf-flock)) ;; the flock folder, then the mirrored-content folder
  (progn;; properties
    (define-key map (kbd "C-c s e") #'skg-request-editable)
    (define-key map (kbd "C-c s w") #'skg-request-write-protected)
    (define-key map (kbd "C-c s W") #'skg-request-write-protected-recursive)
    (define-key map (kbd "C-c s m") #'skg-request-merge)
    (define-key map (kbd "C-c s n") #'skg-restore-deleted-node)
    (define-key map (kbd "C-c s l") #'skg-restore-removed-membership)
    (define-key map (kbd "C-c s r") #'skg-request-relRepo)
    (define-key map (kbd "C-c s R") #'skg-request-relRepo-recursive)
    (define-key map (kbd "C-c s x") #'skg-request-flag-search-matching)
    (define-key map (kbd "C-c s s") #'skg-request-repo)
    (define-key map (kbd "C-c s S") #'skg-request-repo-recursive)
    (define-key map (kbd "C-c s t") #'skg-detach)
    (define-key map (kbd "C-c s a") #'skg-attach))
  (progn;; the diff view: extend, motions. Committing has no key (M-x skg-stage-and-commit).
    (define-key map (kbd "C-c d e") #'skg-diffView-extend)
    (define-key map (kbd "C-c n c c") #'skg-diffView-goto-next-change)
    (define-key map (kbd "C-c n c u") #'skg-diffView-goto-next-unprocessed-change)
    (define-key map (kbd "C-c n c p") #'skg-diffView-goto-next-processed-change)
    (define-key map (kbd "C-c p c c") #'skg-diffView-goto-previous-change)
    (define-key map (kbd "C-c p c u") #'skg-diffView-goto-previous-unprocessed-change)
    (define-key map (kbd "C-c p c p") #'skg-diffView-goto-previous-processed-change)
    ;; a capital last letter: the same motion, folders of other files included
    (define-key map (kbd "C-c n c C") #'skg-diffView-goto-next-change-anywhere)
    (define-key map (kbd "C-c n c U") #'skg-diffView-goto-next-unprocessed-change-anywhere)
    (define-key map (kbd "C-c n c P") #'skg-diffView-goto-next-processed-change-anywhere)
    (define-key map (kbd "C-c p c C") #'skg-diffView-goto-previous-change-anywhere)
    (define-key map (kbd "C-c p c U") #'skg-diffView-goto-previous-unprocessed-change-anywhere)
    (define-key map (kbd "C-c p c P") #'skg-diffView-goto-previous-processed-change-anywhere))
  (progn;; processed marks, in the diff view: C-c m, what, which way
        ;; (prefix arg => recursive)
    (define-key map (kbd "C-c m n p") #'skg-mark-node-processed)
    (define-key map (kbd "C-c m n u") #'skg-mark-node-unprocessed)
    (define-key map (kbd "C-c m r p") #'skg-mark-rel-processed)
    (define-key map (kbd "C-c m r u") #'skg-mark-rel-unprocessed)
    (define-key map (kbd "C-c m b p") #'skg-mark-both-processed)
    (define-key map (kbd "C-c m b u") #'skg-mark-both-unprocessed)
    (define-key map (kbd "C-c m m p") #'skg-mark-homeSkgrepo-move-processed)
    (define-key map (kbd "C-c m m u") #'skg-mark-homeSkgrepo-move-unprocessed)
    ;; every new reply from one skgrepo to another, with its new content
    (define-key map (kbd "C-c m s") #'skg-mark-reply-swaths-processed))
  (progn;; graph modifications
    (define-key map (kbd "C-c m c") #'skg-replace-link-with-content)
    (define-key map (kbd "C-c m f") #'skg-follow-empty) ;; a follower that takes none of the node's content
    (define-key map (kbd "C-c m l") #'skg-replace-content-with-link))
  (progn;; view (buffer-level view state)
    (define-key map (kbd "C-c v b") #'skg-org-body-toggle)
    (define-key map (kbd "C-c v d") #'skg-diffView-transform-view) ;; this view, as a diff
    (define-key map (kbd "C-c v D A") #'skg-diffView-open) ;; all changes, both sides
    (define-key map (kbd "C-c v D a") #'skg-diffView-open-owning-side) ;; all changes, owning side
    (define-key map (kbd "C-c v D U") #'skg-diffView-open-unprocessed) ;; the unprocessed, both sides
    (define-key map (kbd "C-c v D u") #'skg-diffView-open-unprocessed-owning-side) ;; the unprocessed, owning side
    (define-key map (kbd "C-c v e") #'skg-view-new-empty)
    (define-key map (kbd "C-c v h") #'skg-view-heralds-mode)
    (define-key map (kbd "C-c v H") #'skg-heralds-cycle-scheme) ;; the herald script's next scheme
    (define-key map (kbd "C-c v l") #'skg-restrict-repo-set)
    (define-key map (kbd "C-c v L") #'skg-toggle-repo-overlay-on-links)
    (define-key map (kbd "C-c v m") #'skg-view-metadata-or-link) ;; the link editor on a link
    (define-key map (kbd "C-c v a") #'skg-view-ancestry)
    (define-key map (kbd "C-c v p") #'skg-cycle-perspective)
    (define-key map (kbd "C-c v i") #'skg-readable-ids-mode)
    (define-key map (kbd "C-c v I") #'skg-readable-ids-refresh)
    (define-key map (kbd "C-c v r") #'skg-toggle-rainbow-headlines)
    (define-key map (kbd "C-c v s") #'skg-view-linkstack)
    (define-key map (kbd "C-c v u") #'skg-toggle-follow-dedup-overlay)
    (define-key map (kbd "C-c v w") #'skg-view-without-metadata))
  (progn;; help (skg-define, C-c h d, is with the global keys)
    (define-key map (kbd "C-c h p") #'skg-describe-at-point))
  (progn;; iterate: run the next command at each child or sibling
    (define-key map (kbd "C-c i c") #'skg-iterate-over-children)
    (define-key map (kbd "C-c i s") #'skg-iterate-over-siblings))
  (progn;; id navigation (moving among IDs in the current buffer)
    (define-key map (kbd "C-c n i") #'skg-next-id)
    (define-key map (kbd "C-c p i") #'skg-prev-id))
  (progn;; linkstack operations (push and pop, u and o)
    (define-key map (kbd "C-c u") #'skg-push-id)
    (define-key map (kbd "C-c U") #'skg-push-ancestry)
    (define-key map (kbd "C-c o i") #'skg-paste-id)
    (define-key map (kbd "C-c o l") #'skg-paste-link)
    (define-key map (kbd "C-c o n") #'skg-paste-node)
    (define-key map (kbd "C-c O n") #'skg-pop-node)
    (define-key map (kbd "C-c O i") #'skg-pop-id)
    (define-key map (kbd "C-c O l") #'skg-pop-link))
  (progn;; git history
    (define-key map (kbd "C-c t u") #'skg-investigate-unknown-node))
  (progn;; zippy: typing K runs C-c K, in every skg buffer, until z
    (define-key map (kbd "C-c z") #'skg-zippy-mode)))

(defvar skg-linkstack-mode-map (make-sparse-keymap)
  "Keymap for `skg-linkstack-mode'.")

(let ((map skg-linkstack-mode-map))
  (setcdr map nil)
  (define-key map (kbd "C-x C-s") #'skg--save-linkstack-buffer)
  (define-key map (kbd "C-c v h") #'skg-view-heralds-mode))

(defvar skg-report-mode-map (make-sparse-keymap)
  "Keymap for `skg-report-mode'.")

(let ((map skg-report-mode-map))
  (setcdr map nil)
  (progn;; text search
    (define-key map (kbd "C-c f RET") #'skg-find-fast)
    (define-key map (kbd "C-c f m")   #'skg-find-menu)
    (define-key map (kbd "C-c f a")   #'skg-find-advanced) ;; no C-c e RET or C-c e l: a report takes no new link
    (define-key map (kbd "C-c h d")   #'skg-define)) ;; global too; here so that zippy mode reaches it
  (progn;; goto. Capital-G variants kill the buffer they were called from.
    (define-key map (kbd "C-c C-o")   #'skg-goto-most-focused) ;; Shadows org-open-at-point, which cannot follow skg links.
    (define-key map (kbd "C-c g RET") #'skg-goto-most-focused)
    (define-key map (kbd "C-c G RET") #'skg-goto-most-focused-and-close-this)
    (define-key map (kbd "C-c g l")   #'skg-goto-least-focused)
    (define-key map (kbd "C-c g r")   #'skg-goto-as-root)
    (define-key map (kbd "C-c G r")   #'skg-goto-as-root-and-close-this)
    (define-key map (kbd "C-c g i")   #'skg-goto-by-id)
    (define-key map (kbd "C-c g I")   #'skg-goto-by-id-as-root)
    (define-key map (kbd "C-c G i")   #'skg-goto-by-id-and-close-this)
    (define-key map (kbd "C-c g m")   #'skg-goto-in-magit)
    (define-key map (kbd "C-c G m")   #'skg-goto-in-magit-and-close-this)
    (define-key map (kbd "C-c g M")   #'skg-goto-in-magit-parent)
    (define-key map (kbd "C-c G M")   #'skg-goto-in-magit-parent-and-close-this))
  (progn;; view
    (define-key map (kbd "C-c v e") #'skg-view-new-empty)
    (define-key map (kbd "C-c v l") #'skg-restrict-repo-set)
    (define-key map (kbd "C-c v s") #'skg-view-linkstack))
  (define-key map (kbd "C-c v m") #'skg-edit-link) ;; the link editor; a report has no metadata
  (progn;; id navigation
    (define-key map (kbd "C-c n i") #'skg-next-id)
    (define-key map (kbd "C-c p i") #'skg-prev-id))
  (progn;; linkstack operations
    (define-key map (kbd "C-c u")   #'skg-push-id)
    (define-key map (kbd "C-c U")   #'skg-push-ancestry)
    (define-key map (kbd "C-c o i") #'skg-paste-id)
    (define-key map (kbd "C-c o l") #'skg-paste-link)
    (define-key map (kbd "C-c o n") #'skg-paste-node)
    (define-key map (kbd "C-c O n") #'skg-pop-node)
    (define-key map (kbd "C-c O i") #'skg-pop-id)
    (define-key map (kbd "C-c O l") #'skg-pop-link))
  (define-key map (kbd "C-c z") #'skg-zippy-mode))

(defvar skg-sexp-edit-mode-map (make-sparse-keymap)
  "Keymap for skg-sexp-edit-mode.")

(let ((map skg-sexp-edit-mode-map))
  (setcdr map nil)
  (define-key map (kbd "C-c C-c")   #'skg-sexp-edit--apply)
  (define-key map (kbd "S-<left>")  #'skg-sexp-edit-cycle-left)
  (define-key map (kbd "S-<right>") #'skg-sexp-edit-cycle-right))

(defvar skg-link-edit-mode-map (make-sparse-keymap)
  "Keymap for `skg-link-edit-mode'.")

(let ((map skg-link-edit-mode-map))
  (setcdr map nil)
  (define-key map (kbd "C-c C-c") #'skg-link-edit--apply)
  (define-key map (kbd "C-c C-k") #'skg-link-edit--cancel))

(provide 'skg-keymaps-and-aliases)
