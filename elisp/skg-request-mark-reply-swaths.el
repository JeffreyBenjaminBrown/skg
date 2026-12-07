;;; skg-request-mark-reply-swaths.el --- Mark reply swaths processed  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; 'skg-mark-reply-swaths-processed' (C-c m s) asks for two skgrepos
;;; and marks processed, at once, the swath of every reply from the
;;; first to the second ('docs/diff-view.org', "Marking reply swaths"):
;;; each new note homed in the first that follows a note homed in the
;;; second, with the new content homed in the first, recursively,
;;; leaving out content homed elsewhere and all beneath it. Then
;;; M-x skg-stage-and-commit commits them. Unlike the gestures of
;;; 'skg-processed.el', it writes no request into a buffer: the server
;;; marks them in its store, and rerenders the open buffers of the diff
;;; view. Its Neovim twin is 'nvim/lua/skg/mark_reply_swaths.lua'.
;;;
;;; DATA USED/ASSUMED: See 'docs/api-and-formats.org', "Mark reply
;;; swaths processed".
;;;
;;; Code:

(require 'skg-buffer)
(require 'skg-config)
(require 'skg-picker)
(require 'skg-processed) ; for skg--processed-summary-message
(require 'skg-request-rerender-all-views)

(defun skg-mark-reply-swaths-processed (follower-skgrepo followee-skgrepo)
  "Mark processed every new note homed in FOLLOWER-SKGREPO that follows
a note homed in FOLLOWEE-SKGREPO, with every new node homed in
FOLLOWER-SKGREPO in its content, recursively: every change each of them
records. Content homed elsewhere is left out, with all beneath it. Then M-x
skg-stage-and-commit commits them. Refuses while a view has unsaved
edits, since the open buffers of the diff view are rerendered."
  (interactive
   (progn
     (skg--mark-reply-swaths-require-saved-views)
     (let* ((follower (skg--prompt-for-owned-repo "Replies homed in: "))
            (foreign (skg--foreign-repo-names))
            (others (append foreign
                            (cl-remove-if (lambda (name) (member name foreign))
                                          (skg--repo-names)))))
       (list follower
             (skg--completing-read-with-cycle
              (format "Replies from %s to notes homed in: " follower)
              others nil t nil nil (car others) nil others)))))
  (skg--mark-reply-swaths-require-saved-views)
  (skg--send-streaming-request
   "mark reply swaths"
   'mark-reply-swaths
   `((request . "mark reply swaths processed")
     (follower-skgrepo . ,follower-skgrepo)
     (followee-skgrepo . ,followee-skgrepo))
   (lambda (_tcp payload)
     (condition-case err
         (message "%s" (skg--mark-reply-swaths-message (read payload)))
       (error (message "skg: mark-reply-swaths handler error: %S" err))))))

(defun skg--mark-reply-swaths-require-saved-views ()
  "Refuse while some skg view has unsaved edits: the rerender of the
buffers of the diff view that follows would discard them."
  (when (skg--unsaved-view-buffers)
    (user-error "Save or revert every skg view before marking reply swaths")))

(defun skg--mark-reply-swaths-message (response)
  "The line for RESPONSE, the answer to \"mark reply swaths processed\":
its errors, or what it marked, its warnings and the processed summary."
  (or (skg--response-errors-line response)
      (let ((count (lambda (key) (or (cadr (assq key response)) 0)))
            (warnings (cadr (assq 'warnings response))))
        (concat
         (if (skg--message-list-nonempty-p warnings)
             (concat (mapconcat (lambda (w) (format "%s" w)) warnings " ") " ")
           "")
         (format "%d %s, %d %s in their swaths: %d %s newly marked processed. "
                 (funcall count 'replies)
                 (if (= 1 (funcall count 'replies)) "reply" "replies")
                 (funcall count 'nodes)
                 (if (= 1 (funcall count 'nodes)) "node" "nodes")
                 (funcall count 'marked)
                 (if (= 1 (funcall count 'marked)) "change" "changes"))
         (skg--processed-summary-message
          (assq 'processed-summary response))))))

(provide 'skg-request-mark-reply-swaths)
