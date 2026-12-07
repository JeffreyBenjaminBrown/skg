;;; skg-request-diff-view.el --- Open the diff view's buffers  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; 'skg-diffView-open' (C-c v D A) opens the diff view: every change in
;;; the owned skgrepos since their last git-commits, in up to four
;;; buffers ('docs/diff-view.org', "The four buffers";
;;; 'skg-diffView-buffers'), each named "diff-view: " followed by its
;;; name. 'skg-diffView-open-unprocessed' (C-c v D U) opens their
;;; unprocessed twins ('skg-diffView-unprocessed-buffers'), which span
;;; only the changes not yet processed ("The unprocessed buffers").
;;; C-c v D a and C-c v D u ('skg-diffView-open-owning-side',
;;; 'skg-diffView-open-unprocessed-owning-side') do the same over the
;;; owning side of each change alone ("The owning-side buffers"). It sends one "diff view" request per buffer, in order
;;; ('skg--request-diffView-buffers'), and opens each the server does
;;; not answer with '(empty . t)', showing its processed summary
;;; ('skg--handle-diffView-response'). Each is an ordinary registered
;;; content view, which 'skg-diffView-buffer-kind' names.
;;;
;;; Marking changes processed and moving between them are
;;; 'skg-processed.el's; extending a buffer to the changes it does not
;;; make editable, 'skg-request-extend-diff-view.el's; saving a buffer
;;; of the diff view, 'skg-request-save.el's; git-committing,
;;; 'skg-request-stage-and-commit.el's. Its Neovim twin is
;;; 'nvim/lua/skg/diff_view.lua'.
;;;
;;; DATA USED/ASSUMED: See 'docs/api-and-formats.org', "Diff view".
;;;
;;; Code:

(require 'org-id)
(require 'skg-log)
(require 'skg-length-prefix)
(require 'skg-buffer)
(require 'skg-messages) ; For message formatting/display helpers
(require 'skg-processed) ; for skg--processed-summary-message

(defconst skg-diffView-buffers
  '("all changes" "merges" "skgrepo changes" "order-only changes")
  "The buffers of the diff view, in the order they open.")

(defconst skg-diffView-unprocessed-buffers
  '("unprocessed changes" "unprocessed merges"
    "unprocessed skgrepo changes" "unprocessed order-only changes")
  "The unprocessed buffers of the diff view, in the order they open.")

(defconst skg-diffView-owning-side-buffers
  '("owning-side changes" "merges" "skgrepo changes" "order-only changes")
  "The buffers of the diff view over the owning side of each change.")

(defconst skg-diffView-unprocessed-owning-side-buffers
  '("unprocessed owning-side changes" "unprocessed merges"
    "unprocessed skgrepo changes" "unprocessed order-only changes")
  "The unprocessed buffers of the diff view over the owning side of
each change.")

(defun skg--diffView-request-string (buffer view-id)
  "The request sexp string for the diff view's BUFFER."
  (concat (prin1-to-string
           `((request . "diff view")
             (buffer . ,buffer)
             (view-id . ,view-id)))
          "\n"))

(defun skg-diffView-open (&optional tcp-proc)
  "Open the diff view: every change in the owned skgrepos
since their last commits, in up to four buffers. Buffers that would
be empty are not opened."
  (interactive)
  (skg--request-diffView-buffers
   (or tcp-proc (skg-tcp-connect-to-rust))
   skg-diffView-buffers
   0))

(defun skg-diffView-open-unprocessed (&optional tcp-proc)
  "Open the diff view over the unprocessed changes only: each buffer
spans just the changes not yet marked processed, in up to four
buffers. Buffers that would be empty are not opened."
  (interactive)
  (skg--request-diffView-buffers
   (or tcp-proc (skg-tcp-connect-to-rust))
   skg-diffView-unprocessed-buffers
   0
   "Nothing is unprocessed: every change since the last commits is processed."))

(defun skg-diffView-open-owning-side (&optional tcp-proc)
  "As `skg-diffView-open', but the changed nodes are only those whose
own files record a change: the other side of a changed relationship
(a member, a followee) is drawn where it stands, but is not itself
counted as changed."
  (interactive)
  (skg--request-diffView-buffers
   (or tcp-proc (skg-tcp-connect-to-rust))
   skg-diffView-owning-side-buffers
   0))

(defun skg-diffView-open-unprocessed-owning-side (&optional tcp-proc)
  "As `skg-diffView-open-unprocessed', over the owning side of each
change alone, as `skg-diffView-open-owning-side'."
  (interactive)
  (skg--request-diffView-buffers
   (or tcp-proc (skg-tcp-connect-to-rust))
   skg-diffView-unprocessed-owning-side-buffers
   0
   "Nothing is unprocessed: every change since the last commits is processed."))

(defun skg--request-diffView-buffers (tcp-proc buffers opened &optional empty-message)
  "Request the first of BUFFERS over TCP-PROC. Its answer opens it,
unless empty, and then requests the rest. OPENED counts the buffers
opened so far. When none opens, show EMPTY-MESSAGE, or else say the
diff view is empty."
  (if (null buffers)
      (when (= opened 0)
        (message "%s" (or empty-message
                          "The diff view is empty: nothing changed since the last commits.")))
    (let ((buffer (car buffers))
          (view-id (org-id-uuid)))
      (skg-register-response-handler
       'diff-view
       (lambda (tcp-proc payload)
         (let ((outcome
                (skg--handle-diffView-response
                 tcp-proc payload buffer view-id)))
           ;; A refusal applies to every buffer, so it ends the
           ;; sequence. The dispatcher drops this one-shot handler
           ;; after it returns, so the next request is sent afterward.
           (unless (eq outcome 'failed)
             (run-at-time
              0 nil #'skg--request-diffView-buffers
              tcp-proc (cdr buffers)
              (if (eq outcome 'opened) (1+ opened) opened)
              empty-message))))
       t)
      (skg-send-request-line
       tcp-proc (skg--diffView-request-string buffer view-id)))))

(defun skg--handle-diffView-response (tcp-proc payload buffer view-id)
  "Open the diff view's BUFFER from PAYLOAD under VIEW-ID,
unless the server answered '(empty . t)'. Shows its processed
summary, as a save does, and any errors and warnings. Returns
'opened, 'empty, or 'failed (no buffer, and errors)."
  (condition-case err
      (let* ((response (read payload))
             (empty (cdr (assoc 'empty response)))
             (content (cadr (assoc 'content response)))
             (errors-list (cadr (assoc 'errors response)))
             (warnings-list (cadr (assoc 'warnings response)))
             (opened (and (not empty)
                          content
                          (not (string= content "")))))
        (when opened
          (skg-open-org-buffer-from-text
           tcp-proc content (concat "diff-view: " buffer) view-id)
          (let ((opened-buffer (skg-find-buffer-by-view-id view-id)))
            (when opened-buffer
              (with-current-buffer opened-buffer
                (setq skg-diffView-buffer-kind buffer))))
          (let ((summary (assq 'processed-summary response)))
            (when summary
              (message "%s" (skg--processed-summary-message summary)))))
        (when (or (skg--message-list-nonempty-p errors-list)
                  (skg--message-list-nonempty-p warnings-list))
          (skg-big-nonfatal-message
           "*SKG Diff View Messages*"
           (format "The diff view's \"%s\" buffer reported problems"
                   buffer)
           (skg-errors-and-warnings-to-org-string
            errors-list warnings-list)))
        (cond (opened 'opened)
              (empty 'empty)
              ((skg--message-list-nonempty-p errors-list) 'failed)
              (t 'empty)))
    (error
     (skg-log 'error 'view "parsing diff view response: %S" err)
     (skg-tell-answer-not-applied
      "diff-view" err "the diff view was not shown")
     'failed)))

(provide 'skg-request-diff-view)
