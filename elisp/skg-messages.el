;;; skg-messages.el --- One buffer for everything skg tells the user  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; 'skg-report' adds what an event raised (a save, a search, a
;;; reload, the server's startup ...) to one org buffer,
;;; 'skg-report-buffer-name'. Its level-1 headlines are the kinds of
;;; message, in a fixed order ('skg--report-kinds'): errors, then
;;; warnings, then notices, then successes. Under each, a level-2
;;; headline per message says which event raised it, newest first: a
;;; report is prepended under its kinds, and nothing is ever replaced.
;;; The echo area only restates: the caller passes what to restate.
;;; skg's language says the same ('Skg.Lang.Report', in dsl/).
;;;
;;; Buffers that wait for the user's answer (a follow confirmation, an
;;; import preview) are not reports, and stay their own, as does the
;;; answer to a question the user asked (an unknown node's
;;; investigation): 'skg-big-nonfatal-message' shows such a text in a
;;; named buffer. 'skg-report-mode', the minor mode of read-only
;;; report buffers, has keys ('skg-report-mode-map', in
;;; 'skg-keymaps-and-aliases.el') that follow links and use IDs.
;;;
;;; Code:

(require 'cl-lib)
(require 'skg-buffer)              ; for skg--org-mode-with-options
(require 'skg-keymaps-and-aliases) ; for skg-report-mode-map

(defconst skg-report-buffer-name "*skg report*"
  "The buffer holding everything skg tells the user.")

(defconst skg--report-kinds
  '((error . "Errors") (warning . "Warnings")
    (notice . "Notices") (success . "Successes"))
  "The kinds of message, each with its headline, in buffer order.")

(cl-defun skg-report (event &key errors warnings notices successes restatement)
  "Prepend to `skg-report-buffer-name' the messages EVENT raised.
EVENT names what raised them, such as \"Save\" or \"Search\".
ERRORS, WARNINGS, NOTICES and SUCCESSES are lists of messages, each an
org text whose first line says the message and whose other lines, if
any, detail it, as the server writes them: a headline among its
details is already a level-2 or a level-3 headline
\('docs/api-and-formats.org', \"How a message names a headline\").
Each message becomes a level-2 headline, \"EVENT: first line\", at the
top of the level-1 headline of its kind, its details beneath it. A
whole org document goes in as `skg-report-document' makes it.

The buffer is shown when an error or a warning arrives, or a message
with details, with point at the first new message. RESTATEMENT, if
non-nil, is shown in the echo area. Return the buffer, or nil when
there was no message."
  (let ((by-kind (list (cons 'error errors) (cons 'warning warnings)
                       (cons 'notice notices) (cons 'success successes)))
        (first-new nil) (show nil) (buffer nil))
    (when (cl-some #'cdr by-kind)
      (setq buffer (skg--report-buffer))
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (dolist (kind-and-messages by-kind)
            (when (cdr kind-and-messages)
              (goto-char (skg--report-kind-start (car kind-and-messages)))
              (unless first-new (setq first-new (point)))
              (dolist (text (cdr kind-and-messages))
                (let ((lines (split-string (format "%s" text) "\n")))
                  (when (or (memq (car kind-and-messages) '(error warning))
                            (cl-some (lambda (l) (not (string-empty-p l)))
                                     (cdr lines)))
                    (setq show t))
                  (insert (skg--report-entry event lines))))))
          (set-buffer-modified-p nil)))
      (when show
        (let ((window (display-buffer buffer)))
          (when window (set-window-point window first-new))))
      (with-current-buffer buffer (goto-char first-new)))
    (when restatement (message "%s" restatement))
    buffer))

(defun skg--report-buffer ()
  "The report buffer, made read-only org if new."
  (or (get-buffer skg-report-buffer-name)
      (with-current-buffer (get-buffer-create skg-report-buffer-name)
        (skg--org-mode-with-options)
        (skg-report-mode 1)
        (setq buffer-read-only t)
        (current-buffer))))

(defun skg--report-kind-start (kind)
  "Where KIND's newest message goes in the current buffer: just below
KIND's level-1 headline, which is made, in its place among the kinds,
if absent."
  (let* ((entry (assq kind skg--report-kinds))
         (find (lambda (title)
                 (save-excursion
                   (goto-char (point-min))
                   (when (re-search-forward
                          (concat "^\\* " (regexp-quote title) "$") nil t)
                     (line-beginning-position)))))
         (here (funcall find (cdr entry))))
    (if here
        (save-excursion (goto-char here) (forward-line 1) (point))
      (goto-char (or (cl-some (lambda (later) (funcall find (cdr later)))
                              (cdr (memq entry skg--report-kinds)))
                     (point-max)))
      (unless (bolp) (insert "\n"))
      (insert "* " (cdr entry) "\n")
      (point))))

(defun skg--report-entry (event lines)
  "The org text of one message raised by EVENT, whose text is LINES."
  (concat "** " event ": " (or (car lines) "") "\n"
          (mapconcat (lambda (line) (concat line "\n"))
                     (let ((rest (cdr lines)))
                       ;; A trailing newline leaves one empty line.
                       (if (equal (car (last rest)) "") (butlast rest) rest))
                     "")))

(defun skg-report-document (title document)
  "A message saying TITLE, detailed by DOCUMENT, an org text with
headlines of its own from level 1, which go two levels down, under
the message's level-2 headline."
  (concat title "\n"
          (replace-regexp-in-string "^\\(\\*+ \\)" "**\\1" (or document "") t)))

(defun skg--message-list-nonempty-p (message-list)
  "Return non-nil when MESSAGE-LIST has at least one message."
  (and (listp message-list)
       message-list))

(define-minor-mode skg-report-mode
  "Minor mode for read-only skg report buffers, such as the report
buffer and an unknown node's investigation: links in them can be
followed, and IDs used."
  :lighter " skg-report"
  :keymap skg-report-mode-map)

(defun skg-big-nonfatal-message (buffer-name message-text content)
  "Display CONTENT in BUFFER-NAME and show MESSAGE-TEXT in minibuffer.
Return the buffer."
  (with-current-buffer (get-buffer-create buffer-name)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert content)
      (skg--org-mode-with-options)
      (set-buffer-modified-p nil)
      (goto-char (point-min)))
    (display-buffer buffer-name)
    (message "%s" message-text)
    (current-buffer)))

(provide 'skg-messages)
