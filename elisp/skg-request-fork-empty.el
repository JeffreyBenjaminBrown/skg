;;; skg-request-fork-empty.el --- Fork a note, taking none of its content  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; 'skg-fork-empty' (C-c m e): fork the node at point into a new note
;;; of yours that has its title and body but contains and hides
;;; nothing, so that all of the node's content stands under it in the
;;; new note's forks folder, to take one child at a time; then open a
;;; view of the new note. The server makes the fork in one write and
;;; redraws the views that show the node. It first refuses, naming the
;;; owned skgrepos and the one the fork operation would suggest;
;;; 'skg--fork-empty-handler' asks, as the fork-confirmation prompt
;;; does, and 'skg--fork-empty-send' sends again with the choice.
;;; Sending the request and receiving the redraws are
;;; 'skg-request-rerender-all-views.el's ('skg--send-streaming-request').
;;; The Neovim twin is 'nvim/lua/skg/fork_empty.lua'.
;;;
;;; DATA USED/ASSUMED: See docs/api-and-formats.org, "Fork empty", and
;;; docs/forks.org, "The empty fork".
;;;
;;; Code:

(require 'org)
(require 'subr-x)
(require 'skg-buffer)    ; for skg--unsaved-view-buffers
(require 'skg-metadata)  ; for skg--metadata-sexp-at-point-or-nil, skg--node-id
(require 'skg-picker)    ; for skg--completing-read-with-cycle
(require 'skg-request-rerender-all-views) ; for skg--send-streaming-request
(require 'skg-request-single-root-content-view)

(defun skg-fork-empty ()
  "Fork the node at point into a new note of yours with its title and
body, containing and hiding nothing, so that all of the node's content
stands under it in the new note's forks folder; then show the new
note. Asks for the skgrepo, as the fork confirmation does. Refuses
while this buffer has unsaved edits, which the redraw would replace;
other buffers with unsaved edits are left as they are."
  (interactive)
  (unless skg-view-id
    (user-error "Not in a skg view"))
  (when (buffer-modified-p)
    (user-error "Save or revert this buffer first: the empty fork redraws it, which would lose its unsaved edits"))
  (save-excursion
    (org-back-to-heading t)
    (let ((id (skg--node-id (skg--metadata-sexp-at-point-or-nil))))
      (unless id
        (user-error "Point must be on a node's headline"))
      (skg--fork-empty-send
       id
       (nth 2 (skg-split-as-stars-metadata-title
               (skg-get-current-headline-text)))
       (skg--fork-empty-context)
       nil))))

(defun skg--fork-empty-context ()
  "The ID of the nearest node above the headline at point, folders
skipped, or nil: the server suggests its skgrepo for a foreign node,
as the fork operation does."
  (save-excursion
    (let ((found nil))
      (while (and (not found) (org-up-heading-safe))
        (setq found (skg--node-id (skg--metadata-sexp-at-point-or-nil))))
      found)))

(defun skg--fork-empty-send (id title context into)
  "Ask the server for an empty fork of ID (titled TITLE, for the
prompt) into the skgrepo INTO, or, when INTO is nil, for the choices,
CONTEXT being the node above it. The views with unsaved edits are not
redrawn."
  (skg--send-streaming-request
   "fork-empty" 'fork-empty
   (append `((request . "fork-empty")
             (id . ,id))
           (when into `((into . ,into)))
           (when context `((context . ,context)))
           `((exclude-view-ids
              ,@(mapcar (lambda (buffer) (buffer-local-value 'skg-view-id buffer))
                        (skg--unsaved-view-buffers)))))
   (lambda (_tcp-proc payload)
     (skg--fork-empty-handler id title context payload))
   nil t))

(defun skg--fork-empty-handler (id title context payload)
  "Show what the empty fork PAYLOAD says it wrote, and once the
rerender stream after it is done, open a view of the fork. A refusal
naming skgrepos asks for one once the empty stream after it is done,
the suggested one the default, and sends the empty fork of ID again
with it (TITLE and CONTEXT as before); any other refusal is shown."
  (let* ((response (read payload))
         (refusal (cadr (assq 'refusal response)))
         (strings (lambda (key)
                    (mapcar (lambda (x) (format "%s" x))
                            (cadr (assq key response)))))
         (fork-id (cadr (assq 'fork-id response)))
         (choices (funcall strings 'choose-skgrepo))
         (suggested (cadr (assq 'suggested-skgrepo response))))
    (cond
     ((not refusal)
      (message "%s" (mapconcat #'identity (funcall strings 'lines) "\n"))
      (when fork-id
        (setq skg--rerender-after-empty-stream
              (lambda ()
                (skg-request-single-root-content-view-from-id
                 (format "%s" fork-id))))))
     (choices
      (setq skg--rerender-after-empty-stream
            (lambda ()
              (let* ((default (if suggested (format "%s" suggested) (car choices)))
                     (choice (skg--completing-read-with-cycle
                              (format "Repo for the clone \"%s\" (default %s): "
                                      title default)
                              choices nil t nil nil default nil choices)))
                (skg--fork-empty-send
                 id title context
                 (if (string-empty-p choice) default choice))))))
     (t (message "skg fork-empty: %s" refusal)))))

(provide 'skg-request-fork-empty)
