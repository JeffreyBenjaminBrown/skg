;;; skg-reload.el --- Reload the client from disk, no restart  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; 'skg-reload' (M-x skg-reload) reloads every skg module from disk,
;;; to pick up code changes without restarting Emacs. 'skg-init.el'
;;; loads this file (so does docs/setup.org, before the client is
;;; loaded). The command first reads this file again
;;; ('skg--reload-read-self') and then runs the reload it defines
;;; ('skg--reload-everything'), so that a reload never runs the reload
;;; code of an older session: code that might call what is gone. It closes the connection first
;;; ('skg-connection-end'), unloads every feature the session loaded
;;; from the client's folder ('skg--reload-loaded-client-features'),
;;; then loads 'skg-init.el' again ('skg--reload-modules').
;;;
;;; It carries across the reload what would otherwise be lost: the
;;; settings 'skg-client-init' made and the linkstack
;;; ('skg--reload-preserved-vars'), and the skgrepo labels fetched
;;; from the server, restored inside an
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
     skg-linkstack
     heralds-renderer
     heralds-render-at-once )
  "Variables whose values `skg-reload' carries across the unload: from
`skg-state', the settings `skg-client-init' made and the linkstack;
from `heralds-minor-mode', what draws the heralds, which a user or a
test may have set. See `skg-reload'.")

(defun skg-reload ()
  "Unload *almost* all skg features and reload from disk.

It reads this file, `skg-reload.el', again before anything else
\(`skg--reload-read-self'), and runs the reload that defines
\(`skg--reload-everything'): the code of a reload is always the code
on disk, never an older session's, which might call what is gone.
`skg-init.el' loads this file, so that even a session whose
`skg-reload' predates this loads the current one by reloading once.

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

The skgrepo label table, fetched from the server at connect time
beside the herald rules (`heralds--skgrepo-labels',
`heralds--foreign-skgrepos'), is captured before the unload and
re-installed after, since `unload-feature' on `heralds-minor-mode'
would otherwise wipe it until the next connect, leaving link
annotations without their skgrepos' owners.

PITFALL: the re-install is wrapped in `unwind-protect'. The labels
are session-only state with no on-disk copy, so once
`unload-feature' wipes them the only way back is the captured copy.
If a reloaded file signals (e.g. a stray edit-in-progress), an
unprotected re-install would be skipped and the labels lost until
the next connection. `unwind-protect' restores them whether or not
the reload itself succeeds; the reload error still propagates so the
user can fix it.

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
  (skg--reload-read-self)
  (skg--reload-everything))

(defun skg--reload-read-self ()
  "Load `skg-reload.el' from disk, redefining the reload's code.
The source, not a compiled copy, which could be older; a separate
function so that a test that stubs the reload's parts can keep this
from redefining them."
  (load (expand-file-name "skg-reload.el"
                          (file-name-directory
                           (symbol-file 'skg-reload 'defun)))
        nil t t))

(defun skg--reload-everything ()
  "The reload `skg-reload' runs, once it has read this file anew."
  (when (fboundp 'skg-connection-end)
    (skg-connection-end))
  (let* ((client-settings
          ;; Captured as (SYMBOL . VALUE); see the docstring.
          (mapcar (lambda (sym)
                    (cons sym (and (boundp sym) (symbol-value sym))))
                  skg--reload-preserved-vars))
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
      (when skgrepo-labels
        (setq heralds--skgrepo-labels skgrepo-labels
              heralds--foreign-skgrepos foreign-skgrepos))))
  (message "skg: all modules reloaded"))

(defconst skg--reload-kept-features
  '( skg-buffer               ; reloaded by `load-file'; see `skg-reload'
     skg-keymaps-and-aliases  ; reloaded by `load-file'; see `skg-reload'
     skg-reload               ; the code running the reload
     skg-log                  ; keeps the user's log settings
     skg-test-utils )         ; the test harness a test may reload the client under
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
label preservation in `skg-reload' can be exercised without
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
