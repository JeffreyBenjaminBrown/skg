;;; skg-overlays.el --- Delete the overlays one feature drew  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Each feature that draws overlays in a buffer (the heralds, the
;;; follow-dedup covers, the link annotations, the readable IDs) tags
;;; every overlay it makes with a property of its own, and finds them
;;; again by that tag, never by a list it keeps: a list is a variable,
;;; which a change of major mode kills while the overlays live on
;;; ('heralds-minor-mode.el', PITFALL: ORPHANED OVERLAYS).
;;; 'skg-delete-overlays-tagged' deletes one feature's overlays. The
;;; Neovim client needs no twin: its features draw extmarks, each in a
;;; namespace of its own, and 'nvim_buf_clear_namespace' clears one.
;;;
;;; Code:

(defun skg-delete-overlays-tagged (tag start end)
  "Delete the overlays overlapping [START, END) whose property TAG is
non-nil."
  (dolist (ov (overlays-in start end))
    (when (overlay-get ov tag)
      (delete-overlay ov))))

(provide 'skg-overlays)
