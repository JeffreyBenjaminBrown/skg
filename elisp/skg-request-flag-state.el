;;; skg-request-flag-state.el --- Stage a node's noSearchMatching flag  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Stage whether the node at point may match text searches, its
;;; user-mutable noSearchMatching flag. 'skg-set-flag-search-matching'
;;; (C-c s x) asks the server for the flag's value (a "flag state"
;;; request), offers "search matching" or "no search matching", and
;;; writes the choice as the headline's edit request, replacing a
;;; pending relRepo request there ('skg--relRepo-requested-value', from
;;; 'skg-request-relRepo-info.el'). With a prefix argument it does the
;;; same to the occurrences below that claim membership of their
;;; viewparents ('skg--flag-recursive-targets'), skipping one that is
;;; foreign, write-protected, unsaved or holds an edit request. It does
;;; not save; the flag changes at the next save. Writing the request
;;; is 'skg-metadata.el's ('skg--write-edit-request').
;;;
;;; Code:

(require 'cl-lib)
(require 'org)
(require 'skg-config)
(require 'skg-picker)
(require 'skg-length-prefix)
(require 'skg-metadata)
(require 'skg-request-relRepo-info) ; for skg--relRepo-requested-value

(defconst skg--search-matching-choices
  '("search matching" "no search matching"))

(defun skg-set-flag-search-matching (&optional recursive)
  "Stage whether the node at point may match text searches.
With prefix argument RECURSIVE, apply the selected desired state to the
true-content subtree.  This modifies metadata but does not save."
  (interactive "P")
  (unless (org-at-heading-p) (user-error "Not on a headline"))
  (let* ((metadata (skg--metadata-sexp-at-point-or-nil))
         (gnid (skg--flag-eligible-root-id metadata))
         (buffer (current-buffer))
         (marker (point-marker)))
    (skg-register-response-handler
     'flag-state
     (lambda (_tcp-proc payload)
       (skg--set-flag-search-matching-from-state
        buffer marker gnid recursive payload))
     t)
    (skg-lp-reset)
    (skg-send-request-line
     (skg-tcp-connect-to-rust)
     (concat
      (prin1-to-string
       `((request . "flag state")
         (id . ,gnid)
         (flag . "noSearchMatching")))
      "\n"))))

(defun skg--flag-eligible-root-id (metadata)
  "Validate root METADATA and return its saved graph ID."
  (unless (skg--occurrence-sexp-p metadata)
    (user-error "Search matching can be set only on an occurrence"))
  (when (skg--node-write-protected-p metadata)
    (user-error "Cannot set search matching on a write-protected node"))
  (when (skg--node-edit-request-p metadata)
    (user-error "This node already has an editRequest"))
  (or (skg--node-id metadata)
      (user-error "Save the node first; it has no graph ID")))

(defun skg--set-flag-search-matching-from-state
    (buffer marker expected-gnid recursive payload)
  "Handle a flag-state PAYLOAD, guarding BUFFER/MARKER against staleness."
  (let* ((response (read payload))
         (string-value (lambda (key)
                         (let ((entry (assoc key response)))
                           (and entry (format "%s" (cadr entry))))))
         (error-message (funcall string-value 'error))
         (canonical-gnid (funcall string-value 'id))
         (value (funcall string-value 'value))
         (owned (funcall string-value 'owned)))
    (run-at-time
     0 nil
     (lambda ()
       (unless (buffer-live-p buffer)
         (user-error "skg: buffer vanished before the search-matching prompt"))
       (with-current-buffer buffer
         (save-excursion
           (unless (and (marker-buffer marker)
                        (<= (point-min) marker) (<= marker (point-max)))
             (user-error "skg: headline vanished before the search-matching prompt"))
           (goto-char marker)
           (let* ((metadata (skg--metadata-sexp-at-point-or-nil))
                  (current-gnid (and metadata (skg--node-id metadata))))
             (when error-message
               (user-error "flag state: %s" error-message))
             (unless (and current-gnid
                          (or (string= current-gnid expected-gnid)
                              (and canonical-gnid
                                   (string= current-gnid canonical-gnid))))
               (user-error "The headline changed while flag state was loading"))
             (unless (string= owned "true")
               (user-error "Cannot set search matching on a foreign node"))
             ;; Re-run the local refusal after the network round trip.
             (skg--flag-eligible-root-id metadata)
             (let* ((initial (if (string= value "true")
                                 "no search matching"
                               "search matching"))
                    (choice (skg--completing-read-with-cycle
                             "Search behavior (S-left/right cycle): "
                             skg--search-matching-choices nil t initial
                             nil nil nil skg--search-matching-choices))
                    (desired (string= choice "no search matching")))
               (if recursive
                   (skg--stage-flag-search-matching-recursive desired)
                 (message "Search matching staged for 1 node%s. Save to apply."
                          (skg--flag-replaced-relRepo-requests-phrase
                           (if (skg--stamp-search-matching-request desired)
                               1 0))))))))))))

(defun skg--stamp-search-matching-request (no-search-matching)
  "Make the flag request the edit request of the headline at point.
It replaces a pending relRepo request there, as the delete and merge
commands do. Returns non-nil when it replaced one."
  (let ((replaced-relRepo-request (skg--relRepo-requested-value)))
    (skg--write-edit-request
     `(flag noSearchMatching ,(if no-search-matching 'true 'false))
     'node)
    (and replaced-relRepo-request t)))

(defun skg--flag-replaced-relRepo-requests-phrase (count)
  "The part of the flag command's message that says it replaced COUNT
pending relRepo requests: empty when COUNT is zero."
  (cond ((= count 0) "")
        ((= count 1) "; replaced a pending relRepo request")
        (t (format "; replaced %d pending relRepo requests" count))))

(defun skg--stage-flag-search-matching-recursive (desired)
  "Stage DESIRED uniformly through the true-content subtree at point."
  (let ((targets (skg--flag-recursive-targets))
        (seen (make-hash-table :test #'equal))
        (changed 0)
        (replaced 0)
        (skipped nil))
    (dolist (marker targets)
      (save-excursion
        (goto-char marker)
        (let* ((meta (skg--metadata-sexp-at-point-or-nil))
               (gnid (and meta (skg--node-id meta)))
               (reason
                (cond
                 ((not gnid) "no saved ID")
                 ((gethash gnid seen) "duplicate occurrence")
                 ((skg--node-write-protected-p meta) "write-protected")
                 ((skg--node-edit-request-p meta)
                  "already has an editRequest")
                 ((not (member (skg--node-repo meta)
                               (skg--owned-repos))) "foreign repo"))))
          (cond
           ((equal reason "duplicate occurrence") nil)
           (reason (push (format "%s (%s)" (or gnid "no-id") reason) skipped))
           (t (puthash gnid t seen)
              (when (skg--stamp-search-matching-request desired)
                (setq replaced (1+ replaced)))
              (setq changed (1+ changed))))))
      (set-marker marker nil))
    (message "Search matching staged for %d node%s%s; skipped: %s. Save to apply."
             changed (if (= changed 1) "" "s")
             (skg--flag-replaced-relRepo-requests-phrase replaced)
             (if skipped (mapconcat #'identity (nreverse skipped) ", ") "none"))))

(defun skg--flag-recursive-targets ()
  "Return markers for root and occurrence true-content descendants only."
  (save-excursion
    (org-back-to-heading t)
    (let ((targets (list (copy-marker (line-beginning-position))))
          (root-level (org-outline-level)))
      (outline-next-heading)
      (while (and (not (eobp)) (> (org-outline-level) root-level))
        (let ((meta (skg--metadata-sexp-at-point-or-nil)))
          (if (and (skg--occurrence-sexp-p meta)
                   (skg--claims-membership-p meta))
              (progn
                (push (copy-marker (line-beginning-position)) targets)
                (outline-next-heading))
            (skg--goto-next-headline-after-subtree))))
      (nreverse targets))))

(provide 'skg-request-flag-state)
