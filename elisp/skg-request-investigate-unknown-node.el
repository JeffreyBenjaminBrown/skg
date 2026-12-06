;;; skg-request-investigate-unknown-node.el --- Look up an unknown node  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; 'skg-investigate-unknown-node' (C-c t r) asks the server what an
;;; unknown node is ('docs/diff-view.org', "Investigating an unknown
;;; graphnode"): the node its ID resolves to, if any, or else what the
;;; git history of every skgrepo says it used to be. It takes the ID
;;; from the unknown viewnode at point ('skg--unknown-node-id-at-point'),
;;; or asks for one, and shows the answer, Org text, in the read-only
;;; buffer *skg unknown node* with 'skg-report-mode'
;;; ('skg--investigate-unknown-node-handler'). Removing references to
;;; the unknown node is 'skg-request-delete-references-to-absent-node.el's.
;;; Its Neovim twin is 'nvim/lua/skg/investigate_unknown_node.lua'.
;;;
;;; DATA USED/ASSUMED: See 'docs/api-and-formats.org',
;;; "Investigate unknown node".
;;;
;;; Code:

(require 'skg-length-prefix)
(require 'skg-metadata) ; for skg--unknown-node-id-at-point
(require 'skg-messages) ; for skg-big-nonfatal-message, skg-report-mode

(defun skg-investigate-unknown-node ()
  "Show what git history says about an unknown graphnode.
The ID is the one of the unknown viewnode at point; elsewhere, it is
read from the minibuffer."
  (interactive)
  (let ((gnid (or (skg--unknown-node-id-at-point)
                   (read-string "Investigate ID: ")))
        (tcp-proc (skg-tcp-connect-to-rust)))
    (when (string-empty-p gnid)
      (user-error "No ID to investigate"))
    (skg-register-response-handler
     'investigate-unknown-node
     #'skg--investigate-unknown-node-handler
     t)
    (skg-lp-reset)
    (skg-send-request-line
     tcp-proc
     (skg--investigate-unknown-node-request-string gnid))))

(defun skg--investigate-unknown-node-request-string (gnid)
  "The request sexp string investigating GNID."
  (concat (prin1-to-string
           `((request . "investigate unknown node")
             (id . ,gnid)))
          "\n"))

(defun skg--investigate-unknown-node-handler (_tcp-proc payload)
  "Show an investigate-unknown-node response PAYLOAD."
  (condition-case err
      (let* ((response (read payload))
             (content (cadr (assoc 'content response)))
             (errors-list (cadr (assoc 'errors response)))
             (buffer
              (skg-big-nonfatal-message
               "*skg unknown node*"
               (if (skg--message-list-nonempty-p errors-list)
                   "The investigation failed"
                 "Investigation complete")
               (or content "* investigation failed\n** Empty response\n"))))
        (with-current-buffer buffer
          (skg-report-mode 1)
          (read-only-mode 1)))
    (error
     (message "skg: investigate-unknown-node handler error: %S" err))))

(provide 'skg-request-investigate-unknown-node)
