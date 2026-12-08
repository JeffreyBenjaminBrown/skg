;;; skg-request-view-heralds.el --- The requests about heralds  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; The server draws the heralds, by a scheme of the Haskell herald
;;; script it runs ('server/serve/view_heralds.rs', 'heralds/';
;;; 'docs/heralds.org', "Herald schemes"), and sends each view's,
;;; unprompted, when they change; 'heralds-minor-mode.el' keeps and
;;; draws them. This file holds the requests: 'skg-request-heralds-on',
;;; which asks the server to send them, once per connection;
;;; 'skg-heralds-cycle-scheme' (C-c v H), which draws this buffer by the
;;; script's next scheme, and 'skg-heralds-choose-scheme', by one the
;;; user names, both asking the server for the script's schemes ("herald
;;; schemes"), which builds the script again first, so that a script the
;;; user changed is the one that answers; and
;;; 'skg-request-draw-metadata', which the metadata editor's hints ask
;;; for heralds of metadata no view holds.
;;;
;;; Code:

(require 'heralds-minor-mode)
(require 'skg-state)

(declare-function skg-tcp-connect-to-rust "skg-client" ())
(declare-function skg-send-request-line "skg-client" (tcp-proc line))

(defvar skg-view-id) ;; skg-buffer.el

(defconst skg-heralds-schemes-timeout 120
  "Seconds to wait for the script's schemes: the server builds the
script again first, which takes GHC a while when it changed.")

(defconst skg-heralds-draw-timeout 20
  "Seconds to wait for the heralds of metadata no view holds.")

(setf (alist-get 'view-heralds skg-unprompted-response-handler-map)
      #'heralds--receive-view-heralds)

(defun skg--request-text (request)
  "REQUEST printed on one line, a newline in a string escaped."
  (let ((print-escape-newlines t))
    (prin1-to-string request)))

(defun skg-request-heralds-on (tcp-proc)
  "Ask the server, on TCP-PROC, to send the heralds of this
connection's views whenever they change. Sent once per connection."
  (skg-register-response-handler 'heralds-on #'ignore t)
  (skg-send-request-line tcp-proc "((request . \"heralds on\") (on . \"true\"))\n"))

(defun skg--wait-for-answer (tcp-proc response-type request timeout)
  "Send REQUEST on TCP-PROC and wait up to TIMEOUT seconds for its
answer of RESPONSE-TYPE, read; nil if none came."
  (let ((answer nil))
    (skg-register-response-handler
     response-type
     (lambda (_tcp-proc payload)
       (setq answer (condition-case err
                        (car (read-from-string payload))
                      (error (list (list 'error (format "%S" err)))))))
     t)
    (skg-send-request-line tcp-proc request)
    (let ((deadline (+ (float-time) timeout)))
      (while (and (null answer)
                  (process-live-p tcp-proc)
                  (< (float-time) deadline))
        (accept-process-output tcp-proc 0.05)))
    answer))

(defun skg-request-draw-edited (buffer edits)
  "Have the heralds of EDITS drawn, each (VNID . METADATA), headlines of
BUFFER whose metadata the server drew no herald for. Those of a view
the server holds, with a viewnode ID, it draws in place in the view,
with their parents, and sends as a view-heralds message; the others,
as a headline of no view (`heralds-draw-metadata'), at once. The usual
`heralds-edit-drawer'; asks nothing without a connection."
  (let ((view (buffer-local-value 'skg-view-id buffer))
        (in-view (seq-filter #'car edits))
        (alone nil))
    (if (and view in-view (process-live-p skg-rust-tcp-proc))
        (progn
          (setq alone (seq-remove #'car edits))
          (skg-send-request-line
           skg-rust-tcp-proc
           (skg--request-text `((request . "draw edited")
                                (view . ,view)
                                (headlines ,@(mapcar (lambda (edit) (list (car edit) (cdr edit)))
                                                     in-view))))))
      (setq alone edits))
    (when alone
      (heralds-install buffer (with-current-buffer buffer
                                (heralds--runs-of-metadata (mapcar #'cdr alone)))))))

(defun skg-request-draw-metadata (scheme metadata)
  "The heralds the server draws of METADATA, a list of metadata
strings, by SCHEME, each as a headline of no view: one per string, each
a list of runs (TEXT STYLE) or nil; or (error MESSAGE). Waits up to
`skg-heralds-draw-timeout' seconds. The usual `heralds-metadata-drawer'."
  (let ((answer (skg--wait-for-answer
                 (skg-tcp-connect-to-rust) 'drawn-metadata
                 (skg--request-text `((request . "draw metadata")
                                    (scheme . ,scheme)
                                    (metadata ,@metadata)))
                 skg-heralds-draw-timeout)))
    (cond ((null answer) '(error "the server did not draw the heralds"))
          ((assq 'error answer) (list 'error (format "%s" (cadr (assq 'error answer)))))
          (t (cdr (assq 'heralds answer))))))

(defun skg-heralds-scheme-names ()
  "The names of the herald script's schemes, asked of the server,
which builds the script again first. Waits for the answer, up to
`skg-heralds-schemes-timeout' seconds; signals a `user-error' when the
script has no schemes to give."
  (let* ((answer (skg--wait-for-answer
                  (skg-tcp-connect-to-rust) 'herald-schemes
                  "((request . \"herald schemes\"))"
                  skg-heralds-schemes-timeout))
         (failure (assq 'error answer))
         (names (cdr (assq 'schemes answer))))
    (cond (failure (user-error "Heralds: %s" (cadr failure)))
          ((null answer) (user-error "Heralds: the server did not name the herald schemes"))
          ((null names) (user-error "Heralds: the herald script has no schemes"))
          (t (mapcar (lambda (name) (format "%s" name)) names)))))

(defun skg-heralds-use-scheme (scheme)
  "Draw this buffer's heralds by the scheme SCHEME, a name: the server
draws them anew, and sends them."
  (setq-local heralds-scheme scheme)
  (when skg-view-id
    (skg-register-response-handler 'herald-scheme-set #'ignore t)
    (skg-send-request-line
     (skg-tcp-connect-to-rust)
     (skg--request-text `((request . "set herald scheme")
                        (view . ,skg-view-id)
                        (scheme . ,scheme))))))

(defun skg-heralds-cycle-scheme ()
  "Draw this buffer's heralds by the herald script's next scheme, after
the one it uses, or by its first; other buffers keep theirs. The
script is built again first, so a change to it shows."
  (interactive)
  (let* ((names (skg-heralds-scheme-names))
         (next (or (cadr (member heralds-scheme names)) (car names))))
    (skg-heralds-use-scheme next)
    (message "Heralds: scheme \"%s\" (%d of %d: %s)"
             next (1+ (cl-position next names :test #'equal)) (length names)
             (string-join names ", "))))

(defun skg-heralds-choose-scheme (scheme)
  "Draw this buffer's heralds by SCHEME, a scheme of the herald script,
read with completion; other buffers keep theirs."
  (interactive
   (list (completing-read
          (format "Herald scheme (now %s): " heralds-scheme)
          (skg-heralds-scheme-names) nil t)))
  (skg-heralds-use-scheme scheme))

(provide 'skg-request-view-heralds)
