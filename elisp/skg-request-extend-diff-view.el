;;; skg-request-extend-diff-view.el --- Extend a diff-view buffer, or make a view one  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; 'skg-diffView-extend' (C-c d e) extends the current buffer of the
;;; diff view to the changes it does not make editable
;;; ('docs/diff-view.org', "Extending the diff view"). A save never
;;; makes an occurrence editable or appends a root on its own; this
;;; command asks the server to, refusing while the buffer has unsaved
;;; edits. The answer carries the processed summary, as a save's does
;;; ('skg--extend-diff-view-handler'), and a rerender stream follows
;;; it, carrying the rerendered buffer ('skg--send-streaming-request',
;;; in 'skg-request-rerender-all-views.el'). Opening the diff view is
;;; 'skg-request-diff-view.el's. Its Neovim twin is
;;; 'nvim/lua/skg/extend_diff_view.lua'.
;;;
;;; 'skg-diffView-transform-view' (C-c v d) makes the current view,
;;; whatever its roots, a buffer of the diff view ('docs/diff-view.org',
;;; "A view transformed into the diff view"): the server rerenders it
;;; so, and does so at every rerender until it is closed. It keeps its
;;; roots, and shows the changes of the nodes it draws. Its handler
;;; ('skg--transform-view-to-diff-view-handler') names the buffer's
;;; kind ('skg-diffView-buffer-kind'), which its saves then send.
;;;
;;; DATA USED/ASSUMED: See 'docs/api-and-formats.org',
;;; "Extend diff view" and "Transform view to diff view".
;;;
;;; Code:

(require 'skg-buffer)
(require 'skg-processed) ; for skg--processed-summary-message
(require 'skg-request-rerender-all-views)

(defun skg-diffView-extend ()
  "In a buffer of the diff view, make every changed node that
has no editable occurrence editable at its first occurrence, and
append as roots the origins of changes the buffer shows nowhere.
Refuses while the buffer has unsaved changes."
  (interactive)
  (unless skg-view-id
    (user-error "Not in a skg view"))
  (when (buffer-modified-p)
    (user-error "Save the buffer first."))
  (skg--send-streaming-request
   "extend diff view"
   'extend-diff-view
   `((request . "extend diff view")
     (view-id . ,skg-view-id))
   (lambda (_tcp payload)
     (skg--extend-diff-view-handler payload))))

(defun skg--extend-diff-view-handler (payload)
  "Show the processed summary in PAYLOAD, or its errors."
  (condition-case err
      (let* ((response (read payload))
             (errors-line (skg--response-errors-line response))
             (summary (assq 'processed-summary response)))
        (cond (errors-line
               (message "%s" errors-line))
              (summary
               (message "%s" (skg--processed-summary-message summary)))))
    (error (message "skg: extend-diff-view handler error: %S" err))))

(defconst skg--transformed-view-buffer-kind "transformed view"
  "The `skg-diffView-buffer-kind' of a view `skg-diffView-transform-view'
made a buffer of the diff view.")

(defun skg-diffView-transform-view ()
  "Make this view a buffer of the diff view: it keeps its roots, and
shows the changes since the last commits of the nodes it draws, as the
buffers C-c v D a and C-c v D u open do. Refuses while the buffer has unsaved changes,
and in a buffer of the diff view."
  (interactive)
  (unless skg-view-id
    (user-error "Not in a skg view"))
  (when skg-diffView-buffer-kind
    (user-error "This buffer is already in the diff view"))
  (when (buffer-modified-p)
    (user-error "Save the buffer first."))
  (let ((buffer (current-buffer)))
    (skg--send-streaming-request
     "transform view to diff view"
     'transform-view-to-diff-view
     `((request . "transform view to diff view")
       (view-id . ,skg-view-id))
     (lambda (_tcp payload)
       (skg--transform-view-to-diff-view-handler buffer payload)))))

(defun skg--transform-view-to-diff-view-handler (buffer payload)
  "Show the errors in PAYLOAD, or else mark BUFFER a transformed view of
the diff view and show the processed summary."
  (condition-case err
      (let* ((response (read payload))
             (errors-line (skg--response-errors-line response))
             (summary (assq 'processed-summary response)))
        (cond (errors-line
               (message "%s" errors-line))
              (t
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (setq skg-diffView-buffer-kind
                         skg--transformed-view-buffer-kind)))
               (when summary
                 (message "%s" (skg--processed-summary-message summary))))))
    (error (message "skg: transform-view-to-diff-view handler error: %S" err))))

(provide 'skg-request-extend-diff-view)
