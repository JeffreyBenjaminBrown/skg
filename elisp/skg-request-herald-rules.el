;;; skg-request-herald-rules.el --- Fetch the herald rule table  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Fetch what the server serves beside its herald rule table: the
;;; skgrepo label table, which link annotations read (cached in
;;; 'heralds--skgrepo-labels' and 'heralds--foreign-skgrepos', in
;;; 'heralds-minor-mode.el'), and the server's copies of the 'shared/'
;;; files, which it compares with this Emacs's, warning when they
;;; differ ('skg-shared-warn-of-differences'). The rule table itself
;;; is the Neovim client's: Emacs draws its heralds by the server's
;;; herald script ('skg-request-render-heralds.el'). 'skg-request-herald-rules'
;;; sends the request and installs the reply when it lands;
;;; 'skg-herald-rules-ensure' sends it, a bounded number of times,
;;; until a reply is installed. Each new connection sends the request
;;; ('skg-tcp-connect-to-rust'), so a restarted or rebuilt server,
;;; whose script may draw otherwise, has the heralds drawn before it
;;; forgotten ('heralds-forget-rendered') and the open buffers redrawn
;;; ('skg--redraw-heralds-everywhere'). 'skg-client-init' calls
;;; 'skg-herald-rules-ensure', so the labels are the current server's
;;; when it returns; a rebuild of the session-lifetime stores
;;; re-fetches with 'skg-request-herald-rules'.
;;;
;;; There is deliberately no user-facing command here. A missing reply
;;; is recovered automatically (see 'skg-herald-rules-ensure'), and a
;;; hard failure surfaces an informative message at that point, so a
;;; manual re-fetch command is unnecessary.
;;;
;;; Code:

(require 'heralds-minor-mode)
(require 'skg-length-prefix)
(require 'skg-shared)
(require 'skg-state)

(defconst skg-herald-rules-max-attempts 3
  "How many times `skg-herald-rules-ensure' re-requests the tables.
After this many empty replies it gives up, so a silent or wedged
server cannot freeze Emacs with fruitless retries.")

(defconst skg-herald-rules-attempt-timeout 1.0
  "Seconds `skg-herald-rules-ensure' waits for the reply to each attempt.")

(defvar skg-herald-rules-received nil
  "Non-nil once a herald-rules reply from the current connection's
server is installed. `skg-client-init' clears it before it asks.")

(defun skg-request-herald-rules ()
  "Send a herald-rules request and install the reply asynchronously.
A one-shot handler installs the skgrepo label table
\(`heralds-install-skgrepo-labels'), warns if the server's 'shared/'
files differ from this Emacs's, and forgets the heralds drawn so far
\(`heralds-forget-rendered'), since a new connection may reach a
server whose herald script draws otherwise; when some were drawn, or
the labels changed, the heralds of every open buffer are redrawn
\(`skg--redraw-heralds-everywhere'). A malformed reply leaves the
caches untouched and logs why.

This is the low-level fetch, sent on each new connection
\(`skg-tcp-connect-to-rust') and per-attempt by
`skg-herald-rules-ensure'; it sends nothing while an earlier request
awaits its reply. It does not wait for or guarantee a result, and is
intentionally not an interactive command: callers that need the labels
should go through `skg-herald-rules-ensure'."
  (let ((tcp-proc (skg-tcp-connect-to-rust)))
    ;; A request already waiting for its reply asks enough: that reply
    ;; installs the tables. A second would replace the first's one-shot
    ;; handler, leaving one reply with none. (The connection that
    ;; `skg-tcp-connect-to-rust' just made sends one itself; a lost
    ;; connection clears every handler.)
    (unless (assoc 'herald-rules skg-response-handler-map)
      (skg-register-response-handler
       'herald-rules
       (lambda (_tcp-proc payload)
	 (condition-case err
             (let* ((response (read payload))
                    (labels (assoc 'skgrepoLabels response)))
               (skg-shared-warn-of-differences (assoc 'sharedData response))
               (let ((before (list heralds--skgrepo-labels
                                   heralds--foreign-skgrepos))
                     (had-heralds (> (hash-table-count heralds--rendered) 0)))
		 (heralds-install-skgrepo-labels labels)
                 (heralds-forget-rendered)
                 (setq skg-herald-rules-received t)
		 (when (or had-heralds
                           (not (equal before (list heralds--skgrepo-labels
                                                    heralds--foreign-skgrepos))))
                   (skg--redraw-heralds-everywhere))))
           (error
            (message
             "Heralds: could not read the herald rules reply from the server: %S"
             err))))
       t)
      ;; PITFALL: No `skg-lp-reset' here, unlike most request functions.
      ;; This request is sent immediately after `skg-connection-verify'
      ;; during `skg-client-init'; resetting the LP machine could drop a
      ;; partially received verify-connection response.
      (skg-send-request-line
       tcp-proc
       "((request . \"herald rules\"))\n"))))

(defun skg-herald-rules-ensure ()
  "Return non-nil once a herald-rules reply is installed, fetching it
from the server if none is. If `skg-herald-rules-received' is set,
return at once. Otherwise re-request up to
`skg-herald-rules-max-attempts' times -- waiting up to
`skg-herald-rules-attempt-timeout' seconds for each reply -- and
return whether a reply was installed by the end.

The attempt cap is the point: it stops a silent or wedged server from
freezing Emacs by retrying forever. A connection failure propagates (as
the `user-error' from `skg-tcp-connect-to-rust') on the first attempt
rather than being retried, so the caller can report it."
  (or skg-herald-rules-received
      (let ((attempt 0))
        (while (and (null skg-herald-rules-received)
                    (< attempt skg-herald-rules-max-attempts))
          (setq attempt (1+ attempt))
          (skg-request-herald-rules)
          (let ((deadline (+ (float-time) skg-herald-rules-attempt-timeout)))
            (while (and (null skg-herald-rules-received)
                        (process-live-p skg-rust-tcp-proc)
                        (< (float-time) deadline))
              (accept-process-output skg-rust-tcp-proc 0.05))))
        skg-herald-rules-received)))

(defun skg--redraw-heralds-everywhere ()
  "Redraw the heralds of every buffer whose `heralds-minor-mode' is on,
asking the server's herald script anew."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (bound-and-true-p heralds-minor-mode)
        ;; `heralds-apply-to-buffer' draws on a buffer without herald
        ;; overlays, as turning the mode on leaves it; so clear first.
        (heralds-clear-overlays)
        (heralds-apply-to-buffer)))))

(provide 'skg-request-herald-rules)
