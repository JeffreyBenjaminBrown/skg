;;; skg-state.el --- Session-wide state: connection, handlers  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; The skg client's session-wide state: the TCP process
;;; ('skg-rust-tcp-proc') and port ('skg-port'); the maps from
;;; response-type to the handler awaiting it ('skg-response-handler-map',
;;; 'skg-unprompted-response-handler-map'), with
;;; 'skg-register-response-handler' and
;;; 'skg--unregister-response-handlers'; the length-prefix receiver's
;;; buffer and counts ('skg-lp-reset'); the config file's path and
;;; directory ('skg-config-file-path', 'skg-config-dir'); and the
;;; linkstack ('skg-linkstack'). Using them is other files'
;;; ('skg-client.el', 'skg-length-prefix.el', 'skg-linkstack.el').
;;; 'skg-reload' keeps the port, the config path and directory, and
;;; the linkstack; the rest it rebuilds.
;;;
;;; TODO: Can these globals be avoided?
;;;
;;; Code:

(defvar skg-rust-tcp-proc nil
  "Persistent TCP connection to the Rust backend. See
https://www.gnu.org/software/emacs/manual/html_node/elisp/Network-Processes.html")

(defvar skg-port nil
  "TCP port of the skg server, read from skgconfig.toml by `skg-client-init'.")

(defvar skg-response-handler-map nil
  "Alist from response-type symbols to handler entries.
Each entry is (TYPE . (HANDLER . ONE-SHOT-P)).
HANDLER is called as (funcall HANDLER tcp-proc payload).
If ONE-SHOT-P is non-nil, the entry is removed after use.

PITFALL: Keyed by response-type, not by request instance.
If the user fires two requests of the same type in rapid
succession, the second registration replaces the first's
handler. In practice this hasn't been a problem because
responses are fast. If it ever matters, the fix is a
per-request token or a queue.")

(defvar skg-unprompted-response-handler-map nil
  "Alist from response-type symbols to handlers for the messages the
server sends unprompted, between responses (\='repo-files-reloaded\=').
Consulted when `skg-response-handler-map' has no handler for a type.
Each handler is called as (funcall HANDLER tcp-proc payload). Set as
each file defining one loads; a lost connection does not clear it.")

(defun skg-register-response-handler (response-type handler &optional one-shot)
  "Register HANDLER for RESPONSE-TYPE in `skg-response-handler-map'.
If ONE-SHOT is non-nil, the handler is removed after first use
and `skg-lp--pending-count' is incremented.
Replaces any existing handler for the same type."
  (setq skg-response-handler-map
        (cons (cons response-type (cons handler one-shot))
              (assoc-delete-all response-type
                               skg-response-handler-map)))
  (when one-shot
    (setq skg-lp--pending-count (1+ skg-lp--pending-count))))

(defun skg--unregister-response-handlers (response-types)
  "Remove the handler of each of RESPONSE-TYPES, balancing the pending
count for each one-shot handler removed.
PITFALL: The dispatcher removes a one-shot handler, and decrements the
count, after calling it; so a handler must not name its own type here."
  (dolist (type response-types)
    (let ((entry (assoc type skg-response-handler-map)))
      (when entry
        (when (cddr entry)
          (setq skg-lp--pending-count
                (max 0 (1- skg-lp--pending-count))))
        (setq skg-response-handler-map
              (assoc-delete-all type skg-response-handler-map))))))

(progn ;; Length-prefixed (Content-Length) receiver state
  (defvar skg-lp--buf (unibyte-string)
    "Unibyte byte accumulator for length-prefixed responses.")
  (defvar skg-lp--bytes-left nil
    "If nil, expecting header. If an integer, number of body bytes remaining.")
  (defvar skg-lp--pending-count 0
    "Number of one-shot responses still expected.
Incremented by `skg-register-response-handler' for one-shot handlers,
decremented by the dispatcher after processing one."))

(defun skg-lp-reset ()
  "Reset the LP state machine to expect a fresh message.
Called only where the connection ends or starts over: the sentinel,
and a server that answers it is still initializing. Never before a
request: a reply to an earlier request may be half read, and a reset
would drop it and read its rest as a header (TODO/DONE/problems.org,
\"A request's 'skg-lp-reset' can drop another request's reply\").
Does not reset `skg-lp--pending-count' — that is managed
by `skg-register-response-handler' and the dispatcher."
  (setq skg-lp--buf        (unibyte-string)
        skg-lp--bytes-left nil))

(defvar skg--goto-window nil
  "The window a pending -and-close-this goto lands in, or nil.
`skg--goto-then-close' sets it once its goto has sent a request and
it has closed the buffer it was called from; the answer takes it
(`skg--go-to-open-occurrence') or drops it (a new view opens in the
selected window anyway). So with the frame split, the goto changes
one window, the one it was called from, and not the other too.")

(defvar skg-config-file-path nil
  "Absolute path of the config file the client was started with.
Set by `skg-client-init' from its FILE argument, whatever that file
is named. Read through `skg-config-file'.")

(defvar skg-config-dir nil
  "Directory containing the config file (`skg-config-file-path').
Set by `skg-client-init'. Used to resolve relative paths
returned by the server (e.g. for get-file-path responses).")

(defvar skg-linkstack nil
  "The linkstack ('skg-linkstack.el'): a stack of trees, the top first.
Each is (GNID LABEL EDGE CHILDREN), a note, how it joins the note above
it (nil at a root), and the trees below it, trailing nils dropped, so
that a tree of one note is (GNID LABEL) (`skg--linkstack-tree').")

(provide 'skg-state)
