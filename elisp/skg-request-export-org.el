;;; skg-request-export-org.el --- Export skg data to plain .org files  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; M-x 'skg-export-some-to-org' (no key) exports skg data to plain
;;; .org files, under 'org-exports/' by default. All the logic is in
;;; Rust; this command picks a skgrepo restriction (client-side, with
;;; the cycling selector 'skg--prompt-for-repo-set') and an output dir,
;;; sends the "export to org" request, asks before including
;;; overPrivateText telescopes when the server asks
;;; ('skg--register-overPrivateText-confirmation-instead-of'), and
;;; shows the server's report in *skg export to org*
;;; ('skg--export-to-org-handler'). Its Neovim twin is
;;; 'nvim/lua/skg/export_org.lua'.
;;;
;;; DATA USED/ASSUMED: See 'docs/api-and-formats.org', "Export to org".
;;;
;;; Code:

(require 'skg-config)
(require 'skg-picker)         ; skg--prompt-for-repo-set
(require 'skg-length-prefix)
(require 'skg-messages)       ; skg-report, skg--message-list-nonempty-p
(require 'skg-state)

(defun skg-export-some-to-org (repo-set output-dir &optional approved-pids)
  "Export Skg data to .org files under OUTPUT-DIR.
Prompts for a REPO-SET, the most private owned repo to export
(S-left/S-right cycle, tab completion); only nodes from it, the more
public owned repos and the foreign repos are included, so choose a
public-facing repo to avoid exporting private notes.  Then prompts for
OUTPUT-DIR.

OUTPUT-DIR is interpreted *by the server*, relative to the project
root the server runs from -- which may be inside a Docker
container, so this prompt has no tab completion (the host
filesystem would not match).  An absolute path is used as-is.  The
default is `org-exports'.

The Rust server finds every export root -- a node with a child
whose title links to the export-instruction node and whose body
gives a `target_filepath' -- and writes each to
OUTPUT-DIR/<target_filepath>.org as a recursive content view,
stripped of skg metadata, with links rewritten to relative org
links.  Broken links point to a \"some links might be broken\"
note.  Existing files are overwritten in place; others are left
untouched."
  (interactive
   (list (skg--prompt-for-repo-set)
         (read-string
          "Export to dir (relative to the server's project root) [org-exports]: "
          nil nil "org-exports")))
  (when (equal repo-set (car (last (skg--owned-repos))))
    (message
     "Exporting with no skgrepo restriction; consider a more public repo so private notes are not exported."))
  (let ((tcp-proc (skg-tcp-connect-to-rust)))
    (skg-register-response-handler
     'export-to-org
     (lambda (tcp-proc payload)
       (skg--unregister-response-handlers '(overPrivateText-telescope-confirmation))
       (skg--export-to-org-handler tcp-proc payload))
     t)
    (skg--register-overPrivateText-confirmation-instead-of
     'export-to-org
     (lambda (_tcp-proc pids)
       (skg-export-some-to-org repo-set output-dir pids)))
    (skg-send-request-line
     tcp-proc
     (concat
      (prin1-to-string
       (append
        `((request . "export to org")
          (repo-set . ,repo-set)
          (output-dir . ,output-dir))
        (when approved-pids
          `((approved-overPrivateText-pids ,@approved-pids)))))
      "\n"))))

(defun skg--export-to-org-handler (_tcp-proc payload)
  "Display an export-to-org response PAYLOAD."
  (condition-case err
      (let* ((response (read payload))
             (content (cadr (assoc 'content response)))
             (errors-list (cadr (assoc 'errors response)))
             (warnings-list (cadr (assoc 'warnings response)))
             (has-errors (skg--message-list-nonempty-p errors-list))
             (has-warnings (skg--message-list-nonempty-p warnings-list)))
        ;; What the export wrote is its success, or, where it also
        ;; failed somewhere, a notice beside the errors.
        (let ((wrote (list (skg-report-document
                            "What the export wrote"
                            (or content "Export produced no output.")))))
          (skg-report
           "Export" :errors errors-list :warnings warnings-list
           :notices (when has-errors wrote)
           :successes (unless has-errors wrote)
           :restatement
           (cond
            (has-errors "Export to org completed with errors")
            (has-warnings "Export to org completed with warnings")
            (t "Export to org complete")))))
    (error
     (message "skg: export-to-org handler error: %S" err))))

(provide 'skg-request-export-org)
