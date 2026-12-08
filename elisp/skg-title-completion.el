;;; skg-title-completion.el --- Go to, or link to, a node by its completed title  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; The fast search, beside the menu search (C-c f m): type a title in
;;; the minibuffer, completing it with TAB, and RET goes to its node
;;; ('skg-search-fast', C-c f RET) or inserts a link to it where point
;;; was ('skg-mention-fast', C-c e RET). See docs/COMMANDS.org,
;;; "C-c f RET".
;;;
;;; TAB asks the server to complete the text ("complete title",
;;; 'server/title_completion.rs'): it extends the text as far as every
;;; title offered agrees, and lists the others, one per line, in the
;;; buffer `skg--title-completion-list-buffer', where RET or a click on
;;; one puts it in the minibuffer. A title is offered when the text
;;; stands in it starting where one of its words starts, case ignored:
;;; rightward within a word, in both directions across words. Titles
;;; of more than five words are never offered. After the text TAB
;;; writes, in the nonstandard herald style, "(Matched. C-f for yet
;;; more.)" when a node has it as its title and longer titles are
;;; offered, "(No match. C-f for yet more.)" when no node has it and
;;; others are offered, and "(No match.)" when none are; C-f lists
;;; them again.
;;;
;;; RET: when one node has the text as its title, it goes there (or
;;; links to it, labelled with its title); when several do, it runs
;;; the menu search on it (C-c f m, or for a link C-c e l); when none
;;; does, it asks for a skgrepo and makes a node with that title
;;; ("create titled node"), then goes there (or links to it, then goes
;;; there). The requests are answered at once; this file waits for each
;;; answer (`skg--title-request').
;;;
;;; Code:

(require 'cl-lib)
(require 'skg-client)
(require 'skg-state)
(require 'skg-id-search)
(require 'skg-search-make-link)
(require 'skg-request-text-search)
(require 'skg-picker)
(require 'heralds-minor-mode) ; for heralds-nonstandard-face

(defconst skg--title-matched-note "(Matched. C-f for yet more.)"
  "Written after a completed title when longer titles are offered too.")

(defconst skg--title-no-match-note "(No match. C-f for yet more.)"
  "Written after a completed text no node has as its title, when titles
holding it are offered.")

(defconst skg--title-no-match-alone-note "(No match.)"
  "Written after a completed text no node has as its title, when no
title holds it.")

(defconst skg--title-completion-list-buffer "*skg titles*"
  "Where TAB lists the titles offered.")

(defvar skg-title-request-timeout 10
  "Seconds to wait for the server's answer to a title request.")

(defvar skg--title-completion-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map minibuffer-local-map)
    (define-key map (kbd "TAB") #'skg-title-complete)
    (define-key map (kbd "C-f") #'skg-title-show-offered)
    map)
  "The minibuffer's keys while a title is read.")

(defvar-local skg--title-note-overlay nil
  "The overlay after the minibuffer's text that says what TAB found.")

(defvar skg--title-offered nil
  "The titles TAB last listed, and how many were offered: (LISTED . COUNT).")

;;;; Commands

(defun skg-search-fast ()
  "Read a title, completing with TAB, and go to its node; see
docs/COMMANDS.org, \"C-c f RET\"."
  (interactive)
  (skg--title-act (skg--read-title "Go to title: ") nil))

(defun skg-mention-fast ()
  "Read a title, completing with TAB, and insert at point a link to its
node; see docs/COMMANDS.org, \"C-c e RET\"."
  (interactive)
  (let ((target (cons (current-buffer) (point))))
    (skg--title-act (skg--read-title "Link to title: ") target)))

;;;; Reading

(defun skg--read-title (prompt)
  "Read a title in the minibuffer with PROMPT, TAB completing it."
  (setq skg--title-offered nil)
  (minibuffer-with-setup-hook
      (lambda ()
        (add-hook 'after-change-functions #'skg--title-clear-note nil t))
    (unwind-protect
        (string-trim (read-from-minibuffer prompt nil skg--title-completion-map))
      (when-let* ((window (get-buffer-window skg--title-completion-list-buffer)))
        (quit-window nil window)))))

(defun skg-title-complete ()
  "Complete the title in the minibuffer as far as every title offered
agrees; list the others; say whether a node has the result as its title."
  (interactive)
  (let* ((text (minibuffer-contents))
         (answer (skg--complete-title text t))
         (completed (skg--title-field answer 'completed))
         (exact (skg--title-list answer 'exact-ids))
         (listed (skg--title-list answer 'listed))
         (count (string-to-number (or (skg--title-field answer 'offered-count) "0"))))
    (when (string-blank-p text)
      (user-error "Type the start of a title first"))
    (unless (equal completed text)
      (delete-minibuffer-contents)
      (insert completed))
    (setq skg--title-offered (cons listed count))
    (skg--title-set-note
     (cond ((and (null exact) (> count 0)) skg--title-no-match-note)
           ((null exact) skg--title-no-match-alone-note)
           ((> count 0) skg--title-matched-note)))
    (if listed (skg--title-show-list listed count)
      (when-let* ((window (get-buffer-window skg--title-completion-list-buffer)))
        (save-current-buffer (quit-window nil window))) ; it can change the current buffer
      (when (and exact (equal completed text))
        (minibuffer-message "Sole completion")))))

(defun skg-title-show-offered ()
  "List again the titles TAB last offered."
  (interactive)
  (if (car skg--title-offered)
      (skg--title-show-list (car skg--title-offered) (cdr skg--title-offered))
    (minibuffer-message "No titles offered; TAB completes")))

(defun skg--title-show-list (listed count)
  "Show LISTED, one title per line, saying how many of COUNT are not."
  (let ((minibuffer (current-buffer)))
    (with-current-buffer (get-buffer-create skg--title-completion-list-buffer)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (dolist (title listed)
          (insert-text-button
           title 'follow-link t 'skg-title title 'skg-minibuffer minibuffer
           'action #'skg--title-choose)
          (insert "\n"))
        (when (> count (length listed))
          (insert (format "... and %d more; type more of the title\n"
                          (- count (length listed))))))
      (goto-char (point-min))
      (special-mode)
      (local-set-key (kbd "RET") #'push-button))
    (display-buffer skg--title-completion-list-buffer)))

(defun skg--title-choose (button)
  "Put BUTTON's title in the minibuffer it was listed for."
  (let ((minibuffer (button-get button 'skg-minibuffer)))
    (when (buffer-live-p minibuffer)
      (select-window (or (get-buffer-window minibuffer) (minibuffer-window)))
      (with-current-buffer minibuffer
        (delete-minibuffer-contents)
        (insert (button-get button 'skg-title))))))

(defun skg--title-set-note (note)
  "Write NOTE after the minibuffer's text; nil erases it."
  (when skg--title-note-overlay (delete-overlay skg--title-note-overlay))
  (setq skg--title-note-overlay nil)
  (when note
    (setq skg--title-note-overlay (make-overlay (point-max) (point-max) nil t t))
    (overlay-put skg--title-note-overlay 'after-string
                 (concat " " (propertize note 'face 'heralds-nonstandard-face)))))

(defun skg--title-clear-note (&rest _)
  "Erase the note, which spoke of text since changed."
  (skg--title-set-note nil))

;;;; Acting

(defun skg--title-act (text link-target)
  "Go to the node titled TEXT, or with LINK-TARGET, (BUFFER . POSITION),
link to it there."
  (when (string-blank-p text) (user-error "No title given"))
  (let* ((answer (skg--complete-title text nil))
         (exact (skg--title-list answer 'exact-ids)))
    (cond
     ((= (length exact) 1)
      (let ((gnid (car exact)))
        (if link-target
            (skg--title-insert-link
             link-target gnid (or (skg--title-field answer 'exact-title) text))
          (skg-goto-by-id gnid))))
     (exact
      (message "%d nodes have that title; searching" (length exact))
      (if link-target
          (with-current-buffer (car link-target)
            (save-excursion (goto-char (cdr link-target))
                            (skg-mention-menu text)))
        (skg-search-menu text)))
     (t
      (let ((gnid (skg--title-create-node text)))
        (when link-target
          (skg--title-insert-link link-target gnid text))
        (skg-goto-by-id gnid))))))

(defun skg--title-insert-link (link-target gnid title)
  "Insert [[id:GNID][TITLE]] at LINK-TARGET, (BUFFER . POSITION)."
  (let ((buffer (car link-target)))
    (unless (buffer-live-p buffer)
      (user-error "Cannot insert the link: its buffer no longer exists"))
    (switch-to-buffer buffer)
    (goto-char (min (cdr link-target) (point-max)))
    (insert (format "[[id:%s][%s]]" gnid (skg-replace-links-with-labels title)))
    (message "Inserted link to %s" gnid)))

(defun skg--title-create-node (title)
  "Make a node titled TITLE, asking for its skgrepo; return its ID."
  (let* ((asked (skg--title-request 'create-titled-node
                                    `((request . "create titled node")
                                      (title . ,title))))
         (choices (skg--title-list asked 'choose-skgrepo)))
    (unless choices
      (user-error "skg: %s" (or (skg--title-field asked 'refusal)
                                "the server made no node")))
    (let* ((default (or (skg--title-field asked 'suggested-skgrepo) (car choices)))
           (choice (skg--completing-read-with-cycle
                    (format "Repo for the new node \"%s\" (default %s): " title default)
                    choices nil t nil nil default nil choices))
           (into (if (string-empty-p choice) default choice))
           (made (skg--title-request 'create-titled-node
                                     `((request . "create titled node")
                                       (title . ,title)
                                       (into . ,into))))
           (gnid (skg--title-field made 'node-id)))
      (unless gnid
        (user-error "skg: %s" (or (skg--title-field made 'refusal)
                                  "the server made no node")))
      (message "Made the node \"%s\" in %s" title into)
      gnid)))

;;;; Asking the server

(defun skg--complete-title (text extend)
  "The server's completion of TEXT, extended when EXTEND is non-nil."
  (skg--title-request 'complete-title
                      `((request . "complete title")
                        (text . ,text)
                        (extend . ,(if extend "true" "false")))))

(defun skg--title-request (response-type request)
  "Send REQUEST, an alist, and return the answer of RESPONSE-TYPE, read
as a list of (KEY VALUE) entries, waiting at most
`skg-title-request-timeout' seconds."
  (let ((answer nil)
        (deadline (+ (float-time) skg-title-request-timeout))
        (tcp-proc (skg-tcp-connect-to-rust)))
    (skg-register-response-handler
     response-type (lambda (_tcp-proc payload) (setq answer (read payload))) t)
    (skg-send-request-line tcp-proc (concat (prin1-to-string request) "\n"))
    (while (and (null answer) (process-live-p tcp-proc) (< (float-time) deadline))
      (accept-process-output tcp-proc 0.05))
    (or answer (user-error "skg: the server did not answer"))))

(defun skg--title-field (answer key)
  "The string value of KEY in ANSWER, or nil."
  (let ((value (cadr (assq key answer))))
    (and value (format "%s" value))))

(defun skg--title-list (answer key)
  "The list value of KEY in ANSWER, as strings."
  (mapcar (lambda (x) (format "%s" x)) (cadr (assq key answer))))

(provide 'skg-title-completion)

;;; skg-title-completion.el ends here
