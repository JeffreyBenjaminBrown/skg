;;; skg-request-server-warnings.el --- Show the server's startup warnings  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Show what the server warned about as it started (unknown
;;; skgconfig.toml keys, say), in the report buffer ('skg-report').
;;; 'skg-tcp-connect-to-rust' calls 'skg-request-server-warnings' once
;;; per connection, as soon as the connection is up and so before any
;;; view is requested. 'skg--server-warnings-handler' adds a non-empty
;;; answer to the report buffer, as warnings raised by the startup;
;;; an empty one adds nothing.
;;;
;;; DATA USED/ASSUMED: See docs/api-and-formats.org, "Server warnings".
;;;
;;; Code:

(require 'skg-length-prefix)
(require 'skg-messages) ; for skg-report, skg--message-list-nonempty-p
(require 'skg-state)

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
  "Add the warnings in a server-warnings response PAYLOAD, if any, to
the report buffer, each raised by the server's startup."
  (condition-case err
      (let ((warnings (cadr (assoc 'warnings (read payload)))))
        (when (skg--message-list-nonempty-p warnings)
          (skg-report
           "Startup" :warnings warnings
           :restatement
           (format "The skg server reported %d startup warning%s - see %s"
                   (length warnings)
                   (if (= 1 (length warnings)) "" "s")
                   skg-report-buffer-name))))
    (error
     (message "skg: server-warnings handler error: %S" err))))

(provide 'skg-request-server-warnings)
