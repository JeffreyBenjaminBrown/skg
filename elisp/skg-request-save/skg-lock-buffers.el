;;; skg-lock-buffers.el --- Lock views while a save or rerender runs  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; While a save or a rerender stream runs, the views refuse edits,
;;; and a second such request is refused. 'skg--lock-all-skg-buffers'
;;; locks every view; 'skg--unlock-non-collateral-buffers'
;;; (save-relax-lock) and 'skg--unlock-buffers-not-in-view-id-list'
;;; (rerender-lock) narrow the lock to the views the server will
;;; redraw; 'skg--unlock-after-save' and 'skg--unlock-all-save-locked'
;;; release it. 'skg--begin-stream' and 'skg--end-stream' keep
;;; 'skg--stream-in-progress', the single-flight guard.
;;; 'skg-request-save.el' and 'skg-request-rerender-all-views.el' drive
;;; these. Its Neovim twin is 'nvim/lua/skg/lock.lua'.
;;;
;;; Uses overlays rather than buffer-read-only because:
;;; - Custom error message ("skg: buffer locked -- save in progress")
;;;   instead of the generic "Buffer is read-only".
;;; - inhibit-read-only (used by 'skg-replace-buffer-with-new-content')
;;;   does not suppress overlay hooks, so we must explicitly remove
;;;   overlays before updating buffer content -- which is what we want.
;;;
;;; Code:

(defvar skg--stream-in-progress nil
  "Client-side bookkeeping: non-nil while a streaming request
\(save, rerender, diff-toggle) is in flight.  The server handles
requests sequentially, so responses never interleave -- but Emacs
can send a second request before the first finishes.  This guard
prevents that, because overlapping operations would corrupt each
other's lock/unlock state.  Value is nil or a label string
describing the operation (shown in the error message).
Cleared by terminal handlers (save-result, rerender-done),
the TCP sentinel, and the busy-initializing handler.")

(defvar-local skg--save-lock-overlay nil
  "Overlay that blocks edits while a save is in progress.")

(defun skg--save-lock-signal (&rest _)
  "Signal an error when the user tries to edit a save-locked buffer."
  (error "skg: buffer locked -- save in progress"))

(defun skg--lock-for-save ()
  "Lock the current buffer, all of it, narrowed or not, against edits
using an overlay."
  (unless skg--save-lock-overlay
    (let ((ov (save-restriction
                (widen)
                (make-overlay (point-min) (point-max)))))
      (overlay-put ov 'modification-hooks       '(skg--save-lock-signal))
      (overlay-put ov 'insert-in-front-hooks    '(skg--save-lock-signal))
      (overlay-put ov 'insert-behind-hooks      '(skg--save-lock-signal))
      (setq skg--save-lock-overlay ov)) ))

(defun skg--unlock-after-save ()
  "Remove the save-lock overlay from the current buffer."
  (when skg--save-lock-overlay
    (delete-overlay skg--save-lock-overlay)
    (setq skg--save-lock-overlay nil)) )

(defun skg--unlock-all-save-locked ()
  "Remove save-lock overlays from every buffer that has one."
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (skg--unlock-after-save)) )) )

(defun skg--lock-all-skg-buffers ()
  "Lock every skg content-view buffer against edits."
  (dolist (buf (buffer-list))
    (when (and (buffer-live-p buf)
               (buffer-local-value 'skg-view-id buf))
      (with-current-buffer buf
        (skg--lock-for-save)) )) )

(defun skg--unlock-buffers-not-in-view-id-list (view-id-list)
  "Unlock skg buffers whose view ID is not in VIEW-ID-LIST."
  (dolist (buf (buffer-list))
    (when (and (buffer-live-p buf)
               (buffer-local-value 'skg-view-id buf)
               (buffer-local-value 'skg--save-lock-overlay buf))
      (let ((view-id (buffer-local-value 'skg-view-id buf)))
        (unless (member view-id view-id-list)
          (with-current-buffer buf
            (skg--unlock-after-save)) )) )) )

(defun skg--unlock-non-collateral-buffers (saved-view-id collateral-view-ids)
  "Unlock buffers outside SAVED-VIEW-ID and the server's narrowed keep-set.
COLLATERAL-VIEW-IDS is historical naming: it can also contain dirty views whose
buffer snapshots were inputs to the conflict check."
  (skg--unlock-buffers-not-in-view-id-list (cons saved-view-id collateral-view-ids)))

(defun skg--begin-stream (label)
  "Mark a streaming operation as in progress.
LABEL is a string describing the operation (for the error message).
Signals an error if another stream is already in flight."
  (when skg--stream-in-progress
    (error "skg: %s blocked -- %s already in progress"
           label skg--stream-in-progress))
  (setq skg--stream-in-progress label))

(defun skg--end-stream ()
  "Clear the streaming-in-progress guard."
  (setq skg--stream-in-progress nil))

(provide 'skg-lock-buffers)
