;;; skg-request-render-heralds.el --- Ask the server's herald script for heralds  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; The heralds are drawn by a scheme of the Haskell herald script the
;;; server runs ('server/herald_schemes.rs', 'heralds/'; 'docs/heralds.org',
;;; "Herald schemes"). 'skg-request-render-heralds', the usual
;;; 'heralds-renderer', sends the "render heralds" request and hands the
;;; answer to 'heralds-minor-mode.el', which keeps and draws it.
;;; 'skg-heralds-cycle-scheme' (C-c v H) draws this buffer by the
;;; script's next scheme, and 'skg-heralds-choose-scheme' by one the
;;; user names; both ask the server for the script's schemes ("herald
;;; schemes"), which builds the script again first, so that a script
;;; the user changed is the one that answers.
;;;
;;; Code:

(require 'heralds-minor-mode)
(require 'skg-state)

(declare-function skg-tcp-connect-to-rust "skg-client" ())
(declare-function skg-send-request-line "skg-client" (tcp-proc line))

(defconst skg-heralds-schemes-timeout 120
  "Seconds to wait for the script's schemes: the server builds the
script again first, which takes GHC a while when it changed.")

(defun skg-request-render-heralds (scheme headlines callback)
  "Ask the server to draw HEADLINES, each (METADATA . CONTEXT), by the
scheme SCHEME, and call CALLBACK with its answer: one herald per
headline, each a list of runs (TEXT STYLE) or nil, or (error MESSAGE).
The `heralds-renderer' of a client connected to a server."
  (let ((tcp-proc (skg-tcp-connect-to-rust)))
    (skg-register-response-handler
     'rendered-heralds
     (lambda (_tcp-proc payload)
       (funcall callback (skg--rendered-heralds-of-response payload)))
     t)
    (skg-send-request-line
     tcp-proc
     (prin1-to-string `((request . "render heralds")
                        (scheme . ,scheme)
                        (headlines ,@headlines))))))

(defun skg--rendered-heralds-of-response (payload)
  "The heralds of PAYLOAD, a rendered-heralds response, as
`heralds-renderer' answers them."
  (condition-case err
      (let* ((response (car (read-from-string payload)))
             (failure (assq 'error response)))
        (if failure
            (list 'error (format "%s" (cadr failure)))
          (cdr (assq 'heralds response))))
    (error (list 'error (format "could not read the server's heralds: %S" err)))))

(defun skg-heralds-scheme-names ()
  "The names of the herald script's schemes, asked of the server,
which builds the script again first. Waits for the answer, up to
`skg-heralds-schemes-timeout' seconds; signals a `user-error' when the
script has no schemes to give."
  (let ((tcp-proc (skg-tcp-connect-to-rust))
        (answer nil))
    (skg-register-response-handler
     'herald-schemes
     (lambda (_tcp-proc payload)
       (setq answer (condition-case err
                        (car (read-from-string payload))
                      (error (list (list 'error (format "%S" err)))))))
     t)
    (skg-send-request-line tcp-proc "((request . \"herald schemes\"))")
    (let ((deadline (+ (float-time) skg-heralds-schemes-timeout)))
      (while (and (null answer)
                  (process-live-p tcp-proc)
                  (< (float-time) deadline))
        (accept-process-output tcp-proc 0.1)))
    (let ((failure (assq 'error answer))
          (names (cdr (assq 'schemes answer))))
      (cond (failure (user-error "Heralds: %s" (cadr failure)))
            ((null answer) (user-error "Heralds: the server did not name the herald schemes"))
            ((null names) (user-error "Heralds: the herald script has no schemes"))
            (t (mapcar (lambda (name) (format "%s" name)) names))))))

(defun skg-heralds-use-scheme (scheme)
  "Draw this buffer's heralds by the scheme SCHEME, a name. The script
may have been rebuilt, so every herald drawn is forgotten first."
  (heralds-forget-rendered)
  (setq-local heralds-scheme scheme)
  (when (bound-and-true-p heralds-minor-mode)
    (heralds-clear-overlays)
    (heralds-apply-to-buffer)))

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

(provide 'skg-request-render-heralds)
