;;; skg-request-server-warnings.el --- Show the server's startup warnings  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Show what the server warned about as it started (unknown
;;; skgconfig.toml keys, say), in the buffer named by
;;; 'skg-server-warnings-buffer-name'. 'skg-tcp-connect-to-rust' calls
;;; 'skg-request-server-warnings' once per connection, as soon as the
;;; connection is up and so before any view is requested.
;;; 'skg--server-warnings-handler' appends a non-empty answer to that
;;; buffer under a headline "Startup warnings", keeping what it held
;;; (the warnings of an earlier connection); an empty one opens
;;; nothing. 'skg-repo-files-reloaded.el' appends to the same buffer,
;;; through 'skg--append-to-server-warnings'.
;;;
;;; DATA USED/ASSUMED: See docs/api-and-formats.org, "Server warnings".
;;;
;;; Code:

(require 'skg-length-prefix)
(require 'skg-messages) ; for skg--message-list-nonempty-p
(require 'skg-buffer) ; for skg--org-mode-with-options
(require 'skg-state)

(defconst skg-server-warnings-buffer-name "*SKG Server Warnings*"
  "The buffer that shows the server's startup warnings.")

(defun skg-request-server-warnings (tcp-proc)
  "Ask the server on TCP-PROC for its startup warnings.
A one-shot handler shows a non-empty answer.
PITFALL: No `skg-lp-reset' here, unlike most request functions.
This request is sent from inside `skg-tcp-connect-to-rust', and the
caller's own request follows it at once."
  (skg-register-response-handler
   'server-warnings
   #'skg--server-warnings-handler
   t)
  (skg-send-request-line
   tcp-proc
   "((request . \"server warnings\"))\n"))

(defun skg--server-warnings-handler (_tcp-proc payload)
  "Append the warnings in a server-warnings response PAYLOAD, if any,
to `skg-server-warnings-buffer-name': a level-1 headline \"Startup
warnings\", each warning a level-2 headline under it."
  (condition-case err
      (let ((warnings (cadr (assoc 'warnings (read payload)))))
        (when (skg--message-list-nonempty-p warnings)
          (skg--append-to-server-warnings
           (concat "* Startup warnings\n"
                   (mapconcat (lambda (warning)
                                (concat "** " warning "\n"))
                              warnings ""))
           (format "The skg server reported %d startup warning%s - see %s"
                   (length warnings)
                   (if (= 1 (length warnings)) "" "s")
                   skg-server-warnings-buffer-name))))
    (error
     (message "skg: server-warnings handler error: %S" err))))

(defun skg--append-to-server-warnings (org-text message-text)
  "Append ORG-TEXT to `skg-server-warnings-buffer-name', keeping what
it held; show the buffer with point at the appended text, and
MESSAGE-TEXT in the echo area."
  (let* ((buffer (get-buffer-create skg-server-warnings-buffer-name))
         (appended-start ;; where the new text begins
          (with-current-buffer buffer
            (unless (derived-mode-p 'org-mode)
              (skg--org-mode-with-options))
            (let ((inhibit-read-only t))
              (goto-char (point-max))
              (unless (bolp) (insert "\n"))
              (prog1 (point)
                (insert org-text)
                (set-buffer-modified-p nil)))))
         (window (display-buffer buffer)))
    (with-current-buffer buffer
      (goto-char appended-start))
    (when window
      (set-window-point window appended-start))
    (message "%s" message-text)))

(provide 'skg-request-server-warnings)
