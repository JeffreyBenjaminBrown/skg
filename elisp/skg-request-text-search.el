;;; skg-request-text-search.el --- Text search and its results buffer  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Text search. 'skg-find-menu' (C-c f m) asks for options -- regex,
;;; body text, Tantivy syntax -- and with none asks the server for its
;;; default search (docs/COMMANDS.org, "the default search": the
;;; literal search of the titles, then their pattern search's other
;;; hits, leaving out long titles); 'skg-find-advanced' (C-c f a)
;;; first asks for options: regex, body text, Tantivy syntax, a
;;; title-length threshold, or help (which opens docs/COMMANDS.org).
;;; Both send the request through 'skg--request-text-search', which
;;; asks again when the server asks whether to include overPrivateText
;;; telescopes. One 'search-results' message carries the search
;;; buffer, each hit with what the enrichment draws under it, and the
;;; notices of how the search went; 'skg--display-search-results' opens
;;; it as a view under the view ID "search:TERMS" and shows the notices,
;;; with what the setup hook says. Inserting a link to a hit is
;;; 'skg-search-make-link.el's, through 'skg--search-buffer-setup-hook'.
;;;
;;; DATA USED/ASSUMED: See docs/api-and-formats.org, "Text search".
;;;
;;; Code:

(require 'skg-client)
(require 'skg-buffer)
(require 'skg-length-prefix)
(require 'skg-messages) ; Shared warning presentation.
(require 'heralds-minor-mode)

(defconst skg--project-root
  (when (or load-file-name buffer-file-name)
    (file-name-directory
     (directory-file-name
      (file-name-directory
       (or load-file-name buffer-file-name)))))
  "Repo root, derived from this file's location at load time.
Used to locate docs/COMMANDS.org for `skg-find-advanced' help.")

(defconst skg--find-menu-options-prompt
  "Options, or none for the default search: (r)egex, (b)ody, (t)antivy syntax: "
  "The prompt for the options of `skg-find-menu'.")

(defun skg-find-menu (search-terms &optional options)
  "Text search. After SEARCH-TERMS it asks for OPTIONS, one character
each: \"r\" for per-token regex, \"b\" to include body text, \"t\"
for Tantivy phrase and operator syntax, as `skg-find-advanced' takes
them; other characters are ignored. With none of them (an empty
answer, or called from Lisp without OPTIONS) it is the default text
search, which the server defines: titles only
(no body), first as `skg-find-advanced' with no option searches
them (literally), then the other hits of searching them as regex
with Tantivy syntax; text that is no pattern is searched literally
only, and a notice says why. Each balanced pair of double quotes,
whether around all of the terms or a part, encloses a phrase, its
words adjacent and in order, searched literally in both readings,
and the operators outside the quotes combine it with the rest:
\"love and happiness\" OR \"sex and drugs\" finds the titles holding
either phrase. It leaves out each hit
whose title has at least the server's default title-length
threshold (8) of words more than the search. Searches all nodes; prominent ones (roots,
cycle members, link targets, hadID) are bumped in the ranking via
their prominence multiplier."
  (interactive (list (read-string "Search terms: ")
                     (read-string skg--find-menu-options-prompt)))
  (skg--request-text-search
   search-terms
   (if (and options (string-match-p "[rbt]" options))
       (list (and (string-search "r" options) t)
             (and (string-search "b" options) t)
             (and (string-search "t" options) t))
     'default)))

(defun skg-find-advanced (search-terms options
                                            &optional title-length-threshold)
  "Text search, choosing axes by typing option characters.
After the terms, type one character per desired option:
\"r\" for per-token regex, \"b\" to include body text, \"t\" for
Tantivy phrase and operator syntax, \"n\" to be asked for the
title-length threshold, TITLE-LENGTH-THRESHOLD (a string of digits;
without \"n\" the server's default, 8). Type \"h\" to open the docs
for this command (which abandons the search); unrecognized
characters are ignored. An empty answer is a literal title search,
leaving out long titles by the default threshold."
  (interactive
   (let* ((search-terms (read-string "Search terms: "))
          (options
           (read-string
            "Type a character for each search option: (r)egex, (b)ody, (t)antivy syntax, title le(n)gth threshold, (h)elp: ")))
     (list search-terms options
           (and (string-search "n" options)
                (not (string-search "h" options))
                (skg--read-title-length-threshold)))))
  (if (string-search "h" options)
      (skg--search-interactive-help)
    (skg--request-text-search
     search-terms
     (list (and (string-search "r" options) t)
           (and (string-search "b" options) t)
           (and (string-search "t" options) t))
     title-length-threshold)))

(defconst skg--title-length-threshold-prompt
  "Title-length threshold: leave out titles with at least this many words more than the search (a huge number leaves none out): "
  "The prompt of `skg--read-title-length-threshold'.")

(defun skg--read-title-length-threshold ()
  "Ask for the title-length threshold until the answer is a whole
number, 0 or more; return its digits, as the request sends them."
  (let ((answer (string-trim
                 (read-string skg--title-length-threshold-prompt))))
    (while (not (string-match-p "\\`[0-9]+\\'" answer))
      (setq answer
            (string-trim
             (read-string
              (concat "Type a whole number, 0 or more. "
                      skg--title-length-threshold-prompt)))))
    answer))

(defun skg--search-interactive-help ()
  "Open docs/COMMANDS.org, unfold it, and put point on the
headline documenting `skg-find-advanced'."
  (unless skg--project-root
    (user-error "Cannot locate the repo root to find docs/COMMANDS.org"))
  (let ((doc (expand-file-name "docs/COMMANDS.org" skg--project-root)))
    (unless (file-exists-p doc)
      (user-error "Help file not found: %s" doc))
    (find-file doc)
    (org-fold-show-all)
    (goto-char (point-min))
    (if (re-search-forward "^\\*+.*skg-find-advanced" nil t)
        (goto-char (match-beginning 0))
      (message
       "Couldn't find the skg-find-advanced headline; showing the whole file."))))

(defun skg--bool-to-string (b)
  "Serialize B as the wire-format \"true\" or \"false\"."
  (if b "true" "false"))

;; A search is answered by one 'search-results' message, whose content
;; is the search buffer: the hits, each with what the enrichment draws
;; under it (docs/api-and-formats.org, "Text search"). The search
;; buffer is an ordinary view from that message on.

(defun skg--request-text-search (search-terms axes
                                              &optional title-length-threshold
                                              overPrivateText-choice)
  "Request a text search from the Rust server.
AXES is the symbol `default', for the server's default search, or a
list (REGEX BODY OPERATORS) of booleans, each sent as
\"true\"/\"false\". TITLE-LENGTH-THRESHOLD, a string of digits, is
sent when non-nil; without it the server applies its default."
  (condition-case err
      (skg--send-text-search-request
       search-terms axes title-length-threshold overPrivateText-choice)
    (error
     (skg--cancel-locally-failed-search)
     (signal (car err) (cdr err)))))

(defun skg--search-axes-fields (axes)
  "The request's fields saying which search AXES asks for: see
`skg--request-text-search'."
  (if (eq axes 'default)
      '((default . "true"))
    (pcase-let ((`(,regex ,body ,operators) axes))
      `((regex     . ,(skg--bool-to-string regex))
        (body      . ,(skg--bool-to-string body))
        (operators . ,(skg--bool-to-string operators))))))

(defun skg--send-text-search-request (search-terms axes
                                                   title-length-threshold
                                                   overPrivateText-choice)
  "Register handlers and send one text-search request."
  (let* ((tcp-proc (skg-tcp-connect-to-rust))
         ;; A pasted query may span lines; a request may not.
         (clean-terms (if (stringp search-terms)
                          (replace-regexp-in-string
                           "[\n\r]+" " "
                           (substring-no-properties search-terms))
                        search-terms))
         (request-s-exp
          (concat (prin1-to-string
                   (append
                    `((request   . "text search")
                      (terms     . ,clean-terms))
                    (skg--search-axes-fields axes)
                    (when title-length-threshold
                      `((title-length-threshold . ,title-length-threshold)))
                    (when overPrivateText-choice
                      `((overPrivateText-telescopes . ,overPrivateText-choice)))))
                  "\n")))
    (skg-register-response-handler
     'search-results
     (lambda (_tcp-proc payload)
       (skg--unregister-response-handlers '(overPrivateText-telescope-confirmation))
       (skg--display-search-results payload clean-terms))
     t)
    (skg-register-response-handler
     'overPrivateText-telescope-confirmation
     (lambda (_tcp-proc payload)
       (skg--unregister-response-handlers '(overPrivateText-telescope-confirmation))
       (skg--forget-search-results-handler)
       (let* ((response (read payload))
              (prompt (format "%s" (cadr (assoc 'prompt response))))
              (choice (if (y-or-n-p
                           (concat prompt " (No means exclude.) "))
                          "include"
                        "exclude")))
         (skg--request-text-search
          clean-terms axes title-length-threshold choice)))
     nil)
    (skg-send-request-line tcp-proc request-s-exp)))

(defun skg--forget-search-results-handler ()
  "Drop the one-shot `search-results' handler, if it is still waiting,
and the response it was counted as."
  (skg--unregister-response-handlers '(search-results)))

(defun skg--cancel-locally-failed-search ()
  "Unwind the search handlers after a local send failure."
  (skg--forget-search-results-handler)
  (skg--unregister-response-handlers '(overPrivateText-telescope-confirmation)))

(defvar skg--search-buffer-setup-hook nil
  "Hook run inside a freshly populated search buffer.
Each function is called with no arguments, with the search buffer
as `current-buffer', and may return a string to show the user, which
`skg--display-search-results' shows with the search's notices. Used
by `skg-mention-menu' to upgrade the buffer to link-creation
mode.")

(defun skg--display-search-results (payload search-terms)
  "Display the search buffer.
Sets skg-view-id to \"search:TERMS\" and registers a
kill-buffer-hook to send close-view to the server. The notices,
which say how the search went, are shown last, in the echo area,
after what the setup hook's functions return, so that neither hides
the other."
  (let* ((response (read payload))
         (content (skg--as-string (cadr (assoc 'content response))))
         (warnings (cadr (assoc 'warnings response)))
         (notices (cadr (assoc 'notices response)))
         (view-id (concat "search:" search-terms))
         (hook-messages nil))
    (when content
      (with-current-buffer
          (get-buffer-create (skg-search-buffer-name search-terms))
        (setq skg-view-id view-id) ;; first, as 'skg-open-org-buffer-from-text' says
        (let ((inhibit-read-only t))
          (skg--replace-search-content
           content
           (lambda ()
             (skg-content-view-mode)
             (heralds-minor-mode)
             (skg-link-annotations-mode 1))))
        ;; The server draws a search afresh, from its root homes,
        ;; even into a buffer an earlier search of the same terms
        ;; switched to another perspective.
        (skg--set-perspective nil nil)
        (skg--capture-clean-baseline)
        (add-hook 'kill-buffer-hook #'skg-send-close-view nil t)
        (run-hook-wrapped
         'skg--search-buffer-setup-hook
         (lambda (hook)
           (let ((said (funcall hook)))
             (when (stringp said) (push said hook-messages)))
           nil))
        (switch-to-buffer (current-buffer)) ))
    (when warnings
      (skg-big-nonfatal-message
       "*SKG Search Warnings*"
       "Search completed with warnings"
       (skg-errors-and-warnings-to-org-string nil warnings)))
    (let ((shown (append (nreverse hook-messages)
                         (when notices
                           (list (mapconcat #'identity notices " "))))))
      (when shown
        (message "%s" (mapconcat #'identity shown "\n"))))))

(defun skg--as-string (value)
  "Convert VALUE to a string. Symbols become their name."
  (cond ((stringp value) value)
        ((symbolp value) (symbol-name value))
        ((null value) nil)
        (t (format "%s" value))))

(defun skg--replace-search-content (content enter-modes)
  "Replace current buffer text with CONTENT, trimmed, with trailing
newline, call ENTER-MODES, and leave the buffer unmodified. The fold
and focus atoms CONTENT carries are acted on as a view's opening acts
on them (`skg-insert-acting-on-fold-and-focus-atoms')."
  (let ((inhibit-read-only t)
        (skg--inhibit-dirty-view-confirmation t))
    (erase-buffer)
    (skg-insert-acting-on-fold-and-focus-atoms
     (concat (string-trim content)
             (if (> (length content) 0) "\n" ""))
     enter-modes))
  (set-buffer-modified-p nil))

(provide 'skg-request-text-search)
