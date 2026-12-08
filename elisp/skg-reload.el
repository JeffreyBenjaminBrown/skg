;;; skg-reload.el --- Reload the client from disk, no restart  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; 'skg-reload' (M-x skg-reload) reloads every skg module from disk,
;;; to pick up code changes without restarting Emacs. Nothing in the
;;; client requires this file; load it with 'load-file' first (as
;;; docs/setup.org does). It closes the connection first
;;; ('skg-connection-end'), unloads every feature the session loaded
;;; from the client's folder ('skg--reload-loaded-client-features'),
;;; then loads 'skg-init.el' again ('skg--reload-modules').
;;;
;;; It carries across the reload what would otherwise be lost: the
;;; settings 'skg-client-init' made and the linkstack
;;; ('skg--reload-preserved-vars'), and the herald rule table and
;;; skgrepo labels fetched from the server, restored inside an
;;; 'unwind-protect' so a load error cannot lose them. It never unloads
;;; 'skg--reload-kept-features': 'skg-buffer.el' and
;;; 'skg-keymaps-and-aliases.el' it re-reads with 'load-file' instead,
;;; and 'skg-log.el' it leaves as first loaded. The docstring of
;;; 'skg-reload' says why.
;;;
;;; Code:

(defconst skg--reload-preserved-vars
  '( skg-port
     skg-config-file-path
     skg-config-dir
     skg-linkstack )
  "Variables from `skg-state' whose values `skg-reload' carries across
the unload. See `skg-reload'.")

(defun skg-reload ()
  "Unload *almost* all skg features and reload from disk.

Two files are deliberately absent from the unload list:

- `skg-buffer' defines `skg-content-view-mode' and the
  permanent-local `skg-view-id'. `unload-feature' would
  destroy both for every already-open skg buffer: the mode
  degrades to org-mode and the buffer-local var is cleared.

- `skg-keymaps-and-aliases' defines minor-mode maps that
  `define-minor-mode' consults at load time. Unloading it and
  then re-loading dependent modules (via the transitive require
  chain) makes those maps void at the define site. Re-reading it
  before `skg-init' also handles newly added map variables in a
  long-running Emacs session where the feature was already
  provided by older code.

Both files are idempotent on re-evaluation (no top-level
hooks, no advice, just `defvar', `define-derived-mode',
`define-key', and `defun's), so we pick up edits to them via
plain `load-file' instead.

The herald rule table (`heralds--transform-rules', fetched from
the server at connect time) and the skgrepo label table served
beside it (`heralds--skgrepo-labels', `heralds--foreign-skgrepos')
are captured before the unload
and re-installed after, since `unload-feature' on
`heralds-minor-mode' would otherwise wipe them until the next
connect.

PITFALL: the re-install is wrapped in `unwind-protect'. The herald
table is session-only state with no on-disk repo, so once
`unload-feature' wipes it the only way back is the captured copy.
If a reloaded file signals (e.g. a stray edit-in-progress), an
unprotected re-install would be skipped and the table lost for the
rest of the session -- the user then sees \"Heralds disabled: no
herald rule table from the server\" on every `heralds-minor-mode'
toggle, even though the server is fine. `unwind-protect' restores
the table whether or not the reload itself succeeds; the reload
error still propagates so the user can fix it.

The client settings `skg-client-init' makes (`skg-port',
`skg-config-file-path', `skg-config-dir') and the user's navigation
history (`skg-linkstack') are carried across the same way, inside
the same `unwind-protect', since `unload-feature' on `skg-state'
would otherwise wipe them. Without the first three, the next request
after a reload could not reconnect (it has no port), and every
request failed until the user ran `skg-client-init' again. Everything
else in `skg-state' (the TCP process, the response handler maps, the
length-prefix receiver state) is rebuilt, not carried: the connection
is closed anyway, and the next request opens a fresh one.

The open connection to the server is closed first
\(`skg-connection-end'), so that the reloaded client does not leave
the old one open beside the one it makes on its next request."
  (interactive)
  (when (fboundp 'skg-connection-end)
    (skg-connection-end))
  (let* ((client-settings
          ;; Captured as (SYMBOL . VALUE); see the docstring.
          (mapcar (lambda (sym)
                    (cons sym (and (boundp sym) (symbol-value sym))))
                  skg--reload-preserved-vars))
         (herald-rules (and (boundp 'heralds--transform-rules)
                            heralds--transform-rules))
         (skgrepo-labels (and (boundp 'heralds--skgrepo-labels)
                              heralds--skgrepo-labels))
         (foreign-skgrepos (and (boundp 'heralds--foreign-skgrepos)
                                heralds--foreign-skgrepos))
         (elisp-dir
          (file-name-directory
           (symbol-file 'skg-reload 'defun))))
    (unwind-protect
        (skg--reload-modules elisp-dir)
      (dolist (pair client-settings)
        (set (car pair) (cdr pair)))
      (when herald-rules
        ;; A load error may have aborted the reload before
        ;; `heralds-minor-mode' was re-loaded, leaving
        ;; `heralds-install-rules' undefined; pull it back in so we can
        ;; still restore the captured table.
        (unless (fboundp 'heralds-install-rules)
          (load-file (expand-file-name "heralds-minor-mode.el" elisp-dir)))
        (heralds-install-rules herald-rules)
        (setq heralds--skgrepo-labels skgrepo-labels
              heralds--foreign-skgrepos foreign-skgrepos))))
  (message "skg: all modules reloaded"))

(defconst skg--reload-kept-features
  '( skg-buffer               ; reloaded by `load-file'; see `skg-reload'
     skg-keymaps-and-aliases  ; reloaded by `load-file'; see `skg-reload'
     skg-reload               ; the code running the reload
     skg-log )                ; keeps the user's log settings
  "The client features `skg--reload-modules' does not unload.")

;; The features to unload are read from 'load-history' at each reload,
;; not listed here: a list in this file would be the one the session
;; first loaded, and so miss any file added since. A file it missed
;; stayed loaded, its old definitions outliving every reload, and a
;; key bound to a command renamed since found nothing.
(defun skg--reload-loaded-client-features (elisp-dir)
  "The features that files under ELISP-DIR provided in this session,
as `load-history' records them, but for `skg--reload-kept-features'.
Requiring one again after it is unloaded loads the file on disk; a
feature left loaded is a no-op to require, so its old definitions
outlive the reload."
  (let (( root (file-name-as-directory (file-truename elisp-dir)) )
        ( features nil ))
    (dolist (entry load-history)
      (when (and (stringp (car entry))
                 (string-prefix-p root (file-truename (car entry))))
        (dolist (item (cdr entry))
          (when (and (consp item) (eq (car item) 'provide)
                     (not (memq (cdr item) skg--reload-kept-features)))
            (push (cdr item) features)))))
    (delete-dups (nreverse features))))

(defun skg--reload-modules (elisp-dir)
  "Unload every skg feature and reload the client from ELISP-DIR.
The destructive half of `skg-reload', kept separate so the
herald-table preservation in `skg-reload' can be exercised without
actually unloading the world.  See `skg-reload' for why
`skg-buffer' and `skg-keymaps-and-aliases' are reloaded by hand
rather than via `unload-feature'."
  (dolist (feat (skg--reload-loaded-client-features elisp-dir))
    (when (featurep feat)
      (unload-feature feat t)))
  (load-file (expand-file-name "skg-keymaps-and-aliases.el" elisp-dir))
  (load-file (expand-file-name "skg-init.el"                elisp-dir))
  (load-file (expand-file-name "skg-buffer.el"              elisp-dir)))

(provide 'skg-reload)
