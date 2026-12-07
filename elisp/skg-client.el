;;; skg-client.el --- The TCP connection to the server; the require hub  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; The one TCP connection to the skg server, which every request
;;; travels on. The user starts it with 'skg-client-init' (given the
;;; path to skgconfig.toml; see docs/setup.org), which reads the port,
;;; connects, verifies ('skg-connection-verify') and fetches the herald
;;; rules ('skg-herald-rules-ensure'); it refuses to switch to another
;;; port while skg buffers from the old one are open. Every request
;;; calls 'skg-tcp-connect-to-rust', which connects only when there is
;;; no live connection, and then asks for the startup warnings
;;; ('skg-request-server-warnings'). Each chunk read goes to
;;; 'skg-handle-rust-response', thence to 'skg-length-prefix.el'
;;; ('skg-lp-handle-generic-chunk'), which splits and dispatches the
;;; messages. 'skg--tcp-sentinel' unlocks save-locked buffers and drops
;;; the handlers when the connection is lost. M-x skg-connection-end
;;; closes it. This file also requires every request module, so that
;;; 'skg-init.el' loading it loads them.
;;;
;;; Code:

(require 'cl-lib)

(require 'heralds-minor-mode)
(require 'skg-link-annotations)
(require 'skg-config)
(require 'skg-length-prefix)
(require 'skg-lock-buffers)
(require 'skg-metadata)
(require 'skg-modify-graph)
(require 'skg-view-new-empty)
(require 'skg-request-file-path)
(require 'skg-request-herald-rules)
(require 'skg-request-investigate-unknown-node)
(require 'skg-request-delete-references-to-absent-node)
(require 'skg-request-describe-heralds)
(require 'skg-request-relRepo-info)
(require 'skg-request-flag-state)
(require 'skg-request-export-org)
(require 'skg-request-import-md-and-org)
(require 'skg-request-diff-view)
(require 'skg-processed)
(require 'skg-diff-view-motions)
(require 'skg-request-rebuild-session-lifetime-stores)
(require 'skg-request-rerender-all-views)
(require 'skg-request-perspective)
(require 'skg-request-follow-empty)
(require 'skg-recovery)
(require 'skg-request-save)
(require 'skg-repo-files-reloaded)
(require 'skg-request-server-warnings)
(require 'skg-request-repo-sets)
(require 'skg-request-extend-diff-view)
(require 'skg-request-stage-and-commit)
(require 'skg-request-mark-reply-swaths)
(require 'skg-request-strip-body-whitespace)
(require 'skg-search-make-link)
(require 'skg-request-single-root-content-view)
(require 'skg-request-verify-connection)
(require 'skg-request-views)
(require 'skg-state)
(require 'skg-keymaps-and-aliases)

(defun skg-client-init (file)
  (let ((port (skg-port-from-toml file)))
    (skg--end-connection-to-another-port port)
    (setq skg-port port))
  (setq skg-config-file-path (expand-file-name file))
  (setq skg-config-dir (file-name-directory skg-config-file-path))
  (skg-tcp-connect-to-rust)
  (skg-connection-verify)
  ;; Re-fetch the herald rule table from the (possibly rebuilt) server,
  ;; discarding any cached table first and waiting for the reply. So a
  ;; reconnect -- including one right after `skg-reload', which
  ;; deliberately preserves the previous table across the unload -- ends
  ;; up with the current server's table, ready before this returns. The
  ;; bare async `skg-request-herald-rules' left the stale table in place
  ;; until its reply happened to land, so a server whose rule table had
  ;; changed (e.g. the styled-span heralds) rendered raw metadata.
  (setq heralds--transform-rules nil)
  (let ((rules (skg-herald-rules-ensure)))
    ;; Report the outcome in a short string, rather than returning the
    ;; rule table: `skg-herald-rules-ensure' returns the (large) table,
    ;; and as the last form it would otherwise become
    ;; `skg-client-init''s value -- which an interactive eval echoes in
    ;; full into the minibuffer. This returned a bare nil for that
    ;; reason, but nil in the echo area reads as failure when in fact
    ;; everything worked. `message' returns the string it prints, so
    ;; the echoed value and the echoed message now agree, and they say
    ;; which port was reached -- worth stating, since several skg
    ;; instances (different configs, different ports) can be up at once.
    ;; The rule count is the evidence that the round trip landed: the
    ;; table is `(skg RULE ...)', hence the 1-.
    (if rules
        (message "skg ready on port %s -- %d herald rules loaded."
                 skg-port (1- (length rules)))
      (message
       (concat "skg connected on port %s, but the herald rule table"
               " came back empty, so heralds will not render."
               " See server-to-user.log in the newest folder of %s .")
       skg-port (skg--run-folder-for-messages)))))
  ;; Skg, magit and global keybindings are in skg-keymaps-and-aliases.el.

(defun skg--end-connection-to-another-port (port)
  "Before connecting to PORT, end a live connection to another port.
Refuse instead while any skg buffer is open: its views came from the
other server, and saving one would write it into this server's graph."
  (when (process-live-p skg-rust-tcp-proc)
    (let ((connected-port (process-contact skg-rust-tcp-proc :service)))
      (unless (equal connected-port port)
        (when (cl-some #'skg-buffer-p (buffer-list))
          (user-error
           (concat "skg is connected to the server on port %s, and skg buffers"
                   " from it are open. Close them all"
                   " (M-x skg-close-all-skg-buffers) before connecting"
                   " to the server on port %s.")
           connected-port port))
        (skg-connection-end)))))

(defun skg-send-request-line (tcp-proc line)
  "Send LINE to TCP-PROC as one request: the request's printed sexp,
with or without its final newline, which this adds when missing. The
server reads one request per line, so a LINE that holds a newline
before its end is refused, and nothing is sent: sent, it would reach
the server as several broken requests, and a command waiting on their
answer would wait until the connection ends. (A save's length-prefixed
body is not a line; it goes by `process-send-string'.)"
  (let ((request (string-remove-suffix "\n" line)))
    (when (string-match-p "\n" request)
      (error "skg: a request holding a newline was not sent: %s"
             (truncate-string-to-width request 80 nil nil "...")))
    (process-send-string tcp-proc (concat request "\n"))))

(defun skg-tcp-connect-to-rust ()
  "Connect, persistently, to the Rust TCP server.
Refuses before `skg-client-init' has given it a port."
  (unless ;; create a new connection only if one doesn't exist
          ;; or the existing one is dead
      (and                 skg-rust-tcp-proc
           (process-live-p skg-rust-tcp-proc ))
    (unless skg-port
      (user-error
       "skg: not initialized; run (skg-client-init \"<skgconfig.toml>\")"))
    (condition-case err
        (setq skg-rust-tcp-proc
              (make-network-process
               :name "skg-doc"
               :buffer nil
               :host "127.0.0.1"
               :service skg-port
               :filter ;; handles the response
               #'skg-handle-rust-response
               :coding 'binary
               :nowait nil ))
      (error
       (setq skg-rust-tcp-proc nil)
       (user-error "%s" (skg--server-unavailable-message err))))
    (set-process-sentinel
     ;; What sentinels do: When Emacs detects that a process changes state — it exits, is killed, the TCP connection closes (maybe abnormally), etc. — Emacs calls that process's sentinel function with the process and a string describing the event (e.g. "deleted\n", "connection broken by remote peer\n").
     ;; What this sentinel does: If the server crashes or the connection drops mid-save, skg--tcp-sentinel fires and unlocks all save-locked buffers. Without it, a server crash would leave buffers permanently locked.
     skg-rust-tcp-proc
     #'skg--tcp-sentinel)
    (skg-request-server-warnings skg-rust-tcp-proc) ; once per connection, before any view request
    ;; Likewise the herald rule table: the server now answering may be
    ;; another build than the one whose table is cached (a restart, or
    ;; a reconnect after `skg-reload'), and a client drawing with an
    ;; older server's table shows raw forms, such as "⌂:(home LABEL)".
    ;; Its reply comes before that of any view this connection asks for.
    (skg-request-herald-rules)
    (skg-link-annotations-invalidate-all) )
  skg-rust-tcp-proc)

(defun skg--server-unavailable-message (err)
  "Return a user-facing message for a failed Rust server connection ERR."
  (format
   (concat
    "Could not connect to the SKG server on port %s.\n"
    "The server may have failed during startup.\n"
    "Look for the startup error in the run folder\n"
    "  %s\n"
    "where the newest folder holds server-to-user.log,\n"
    "and the start-servers.*.log files beside it"
    " hold the start script's output.\n"
    "Connection error: %s")
   (or skg-port "[unknown]")
   (skg--run-folder-for-messages)
   (error-message-string err)))

(defun skg--run-folder-for-messages ()
  "The run folder, CONFIG.running/ beside the config, as messages name it.
It is the config file's path plus \".running/\". The newest folder in it
holds the server's logs, one folder per server run; the client cannot
know which run is current, so this names no timestamp. When the config
file is unknown, this says so in words instead of guessing a path."
  (let ((config-file (skg-config-file)))
    (if config-file
        (concat config-file ".running/")
      (concat "CONFIG.running/, beside the config file the server"
              " was started with (its path is unknown here)"))))

(defun skg-handle-rust-response (tcp-proc string)
  "Route the response from Rust to the LP handler.
All server responses are length-prefixed with response-type tags.
The client's LP machine reassembles each message
and dispatches by type via `skg-response-handler-map'."
  (let ((trimmed (string-trim-left string)))
    (if (string-prefix-p "((busy-initializing" trimmed)
        (let ((parsed (car (read-from-string trimmed))))
          (message "%s" (cdr (assq 'busy-initializing parsed)))
          (skg--end-stream)
          (skg--unlock-all-save-locked)
          (setq skg-response-handler-map nil
                skg-lp--pending-count     0)
          (skg-lp-reset))
      (skg-lp-handle-generic-chunk tcp-proc string) )) )

(defun skg--tcp-sentinel (_proc event)
  "Clean up when the TCP connection closes.
Unlocks all save-locked buffers and clears the handler map
to prevent stale non-one-shot handlers (like collateral-view
or rerender-view) from lingering after a server crash, and empties
the reader (`skg-lp-reset'): a reply cut off with the connection
must not be read as the start of the next one's."
  (when (not (string-prefix-p "open" event))
    (skg--end-stream)
    (skg--unlock-all-save-locked)
    (skg-link-annotations-connection-reset)
    (setq skg-response-handler-map nil
          skg-lp--pending-count     0)
    (skg-lp-reset)) )

(defun skg-connection-end ()
  "Manually close the connection to the Rust server."
  (interactive)
  (when (process-live-p skg-rust-tcp-proc)
    (delete-process skg-rust-tcp-proc)
    (setq skg-rust-tcp-proc nil )) )

(provide 'skg-client)
