;;; skg-request-single-root-content-view.el --- Open a view of one node  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Open a view of one node: 'skg-request-single-root-content-view-from-id'
;;; asks the server for a single-root content view of it, and
;;; 'skg-handle-content-view-sexp' opens the reply as a view buffer, or,
;;; when an open view already holds the occurrence of the node that
;;; the request would reuse (a root; or, when the request says so, the
;;; most or the least focused occurrence), switches to that buffer and
;;; moves point to that headline (once repairing the server's
;;; bookkeeping when that buffer is gone). Errors and warnings go to
;;; *SKG Content View Messages*; a privacy challenge asks, then sends
;;; again with the approval. The workhorse behind
;;; 'skg-goto-most-focused' (C-c g RET), 'skg-goto-as-root' (C-c g r)
;;; and 'skg-goto-by-id' (C-c g i), whose commands, finding the ID,
;;; are 'skg-id-search.el's; setting up the buffer is 'skg-buffer.el's
;;; ('skg-open-org-buffer-from-text').
;;;
;;; DATA USED/ASSUMED: See docs/api-and-formats.org, "Single-root
;;; content view from ID".
;;;
;;; Code:

(require 'skg-log)
(require 'skg-length-prefix)
(require 'skg-buffer)
(require 'skg-messages) ; For message formatting/display helpers
(require 'skg-state)

(declare-function skg-goto-viewnode-id "skg-id-search")
(declare-function skg--viewnode-id-headline-regex "skg-id-search")

(defun skg--single-root-view-request-string (clean-gnid view-id
                                                      &optional approved-pids
                                                      reuse-occurrence)
  "The request sexp string for a single root content view of CLEAN-ID.
REUSE-OCCURRENCE, the symbol `most-focused' or `least-focused', is
sent as the request's reuse-occurrence; nil sends none."
  (concat (prin1-to-string
           (append
            `((request . "single root content view")
              (id . ,clean-gnid)
              (view-id . ,view-id))
            (when reuse-occurrence
              `((reuse-occurrence . ,(symbol-name reuse-occurrence))))
            (when approved-pids
              `((approved-overPrivateText-pids ,@approved-pids)))))
          "\n"))

(defun skg-request-single-root-content-view-from-id
    (node-gnid &optional tcp-proc approved-pids view-id
             stale-view-id-retry-p reuse-occurrence)
  "Ask Rust for a single-root content view of NODE-ID.
Registers a response handler in the dispatch map.
Optional TCP-PROC allows reusing an existing connection.
The server opens NODE-ID itself; recursive content beneath the root may
still substitute.
When an open content view already has NODE-ID as a root, the server
names that view instead, and no view opens. REUSE-OCCURRENCE widens
that: with the symbol `most-focused' (`least-focused') an occurrence of
NODE-ID anywhere in an open content view will do, and the server
names the one fewest (most) levels below a root.
APPROVED-PIDS and VIEW-ID preserve an overPrivateText-telescope approval retry.
STALE-VIEW-ID-RETRY-P is an internal guard that prevents repeated recovery.
Not a command: C-c g i ('skg-goto-by-id') is the user's way to open a
node by its ID."
  (let* ((tcp-proc (or tcp-proc (skg-tcp-connect-to-rust)))
         (view-id (or view-id (org-id-uuid)))
         (clean-gnid (if (stringp node-gnid)
                       (substring-no-properties node-gnid)
                     node-gnid))
         (request-s-exp
          (skg--single-root-view-request-string
           clean-gnid view-id approved-pids reuse-occurrence)))
    ;; Register handler in dispatch map (one-shot)
    (skg-register-response-handler
     'content-view
     (lambda (tcp-proc payload)
       (skg--unregister-response-handlers '(overPrivateText-telescope-confirmation))
       (skg-handle-content-view-sexp
        tcp-proc payload view-id clean-gnid approved-pids
        stale-view-id-retry-p reuse-occurrence))
     t)
    (skg--register-overPrivateText-confirmation-instead-of
     'content-view
     (lambda (tcp-proc pids) ;; the connection that brought the confirmation
       (skg-request-single-root-content-view-from-id
        clean-gnid tcp-proc pids view-id
        stale-view-id-retry-p reuse-occurrence)))
    (skg-send-request-line tcp-proc request-s-exp)) )

(defun skg--finish-switchToContentView
    (tcp-proc switch-view-id node-gnid approved-pids
              stale-view-id-retry-p &optional viewnode-id reuse-occurrence)
  "Display SWITCH-VIEW-ID with point on the headline whose viewnode ID
is VIEWNODE-ID, or repair stale server bookkeeping once.
REUSE-OCCURRENCE is what the request asked to reuse."
  (let ((buf (skg-find-buffer-by-view-id switch-view-id)))
    (cond
     ((not buf)
      (skg-log 'warn 'view
               "server said switch to view %s, but no buffer found"
               switch-view-id)
      (if stale-view-id-retry-p
          (message
           "skg: could not visit %s: server twice returned a missing view (%s)"
           node-gnid switch-view-id)
        (skg-send-close-view-id tcp-proc switch-view-id)
        (skg-request-single-root-content-view-from-id
         node-gnid tcp-proc approved-pids nil t reuse-occurrence)))
     (t (skg--go-to-open-occurrence buf viewnode-id reuse-occurrence)))))

(defun skg--go-to-open-occurrence (buf viewnode-id reuse-occurrence)
  "Show BUF with point on the headline whose viewnode ID is
VIEWNODE-ID: the occurrence the server chose for REUSE-OCCURRENCE.
When point is on that headline already, say so and move nothing. When
BUF has no such headline (an unsaved edit removed it), show BUF and
say so. BUF is shown in the window an -and-close-this goto came from
(`skg--goto-window'), else as `pop-to-buffer' shows it."
  (let* (( window (prog1 skg--goto-window (setq skg--goto-window nil)) )
         ( headline-start
           (and viewnode-id
                (with-current-buffer buf
                  (save-excursion
                    (goto-char (point-min))
                    (when (re-search-forward
                           (skg--viewnode-id-headline-regex viewnode-id)
                           nil t)
                      (line-beginning-position))))) )
         ( already-there
           (and headline-start
                (eq buf (current-buffer))
                (eql headline-start
                     (save-excursion ;; the headline point is on or under
                       (end-of-line)
                       (re-search-backward "^\\*+ " nil t)))) ))
    (cond
     (already-there
      (message
       (pcase reuse-occurrence
         ('most-focused "Already at its most focused open occurrence. C-c g r opens it as a root.")
         ('least-focused "Already at its least focused open occurrence.")
         (_ "Already viewing this node (it is a root of this view)"))))
     (t
      (unless (eq buf (current-buffer))
        (if (window-live-p window)
            (progn (select-window window)
                   (switch-to-buffer buf))
          (pop-to-buffer buf)))
      (cond
       (headline-start (skg-goto-viewnode-id viewnode-id))
       (viewnode-id
        (message "This view showed it at a headline that is gone (an unsaved edit?). C-c g r opens it as a root.")))))))

(defun skg--defer-switch-to-content-view
    (tcp-proc switch-view-id node-gnid approved-pids
              stale-view-id-retry-p &optional viewnode-id reuse-occurrence)
  "Handle a switch response outside the network process filter."
  (run-at-time
   0 nil #'skg--finish-switchToContentView
   tcp-proc switch-view-id node-gnid approved-pids
   stale-view-id-retry-p viewnode-id reuse-occurrence))

(defun skg-handle-content-view-sexp
    (tcp-proc sexp-string view-id
              &optional node-gnid approved-pids
              stale-view-id-retry-p reuse-occurrence)
  "Parse and handle content view response s-exp.
Expected shape: ((content ...) (errors ...) (warnings ...)).
If the server returns ((switch-to-view ID) (viewnode-id X)) instead,
switch to the existing buffer for that view, with point on that
headline, rather than opening a new one.
VIEW-ID is the pre-generated UUID to assign to the new buffer.
NODE-ID, APPROVED-PIDS and REUSE-OCCURRENCE reproduce the request during
one stale-view-ID recovery attempt; STALE-VIEW-ID-RETRY-P prevents an infinite
retry."
  (condition-case err
      (let* ((response (read sexp-string))
             (switch-view-id (cadr (assoc 'switch-to-view response)))
             (viewnode-id (cadr (assoc 'viewnode-id response))))
        (if switch-view-id
            ;; An open view holds the occurrence the request would reuse.
            (skg--defer-switch-to-content-view
             tcp-proc (format "%s" switch-view-id) node-gnid approved-pids
             stale-view-id-retry-p
             (and viewnode-id (format "%s" viewnode-id))
             reuse-occurrence)
          ;; Normal content view response: it opens in the selected
          ;; window, so a pending goto's window is not needed.
          (setq skg--goto-window nil)
          (let* ((content-value (cadr (assoc 'content response)))
                 (errors-list (cadr (assoc 'errors response)))
                 (warnings-list (cadr (assoc 'warnings response)))
                 (has-errors (skg--message-list-nonempty-p errors-list))
                 (has-warnings (skg--message-list-nonempty-p warnings-list))
                 (has-content (and content-value
                                   (not (string= content-value "")))))
            (when has-content
              (let ((buf-name (skg-content-view-buffer-name
                               content-value)))
                (skg-open-org-buffer-from-text
                 tcp-proc content-value buf-name view-id)))
            (when (or has-errors has-warnings)
              (skg-big-nonfatal-message
               "*SKG Content View Messages*"
               (cond
                ((and has-errors has-warnings)
                 "Content view reported errors and warnings")
                (has-errors
                 "Content view failed")
                (t
                 "Content view completed with warnings"))
               (skg-errors-and-warnings-to-org-string
                errors-list warnings-list))))))
    (error
     (message "skg content view error: %S" err)
     (skg-log 'error 'view "parsing content view response: %S" err)
     (skg-log 'error 'view "sexp string was: %S" sexp-string))))

(provide 'skg-request-single-root-content-view)
