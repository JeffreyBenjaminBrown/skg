;;; skg-title-completion.el --- Go to, or link to, a node by its completed title  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; The fast search, beside the menu search (C-c f m): type a title in
;;; the minibuffer, completing it with TAB, and RET goes to its node
;;; ('skg-find-fast', C-c f RET) or inserts a link to it where point
;;; was ('skg-mention-fast', C-c e RET). See docs/COMMANDS.org,
;;; "C-c f RET".
;;;
;;; An alias counts as a title throughout: it is offered, completed
;;; and matched as a title is, and names its node.
;;;
;;; TAB asks the server to complete the text ("complete title",
;;; 'server/title_completion.rs'): it extends the text as far as every
;;; title offered agrees, and lists the others, one per line, in the
;;; buffer `skg--title-completion-list-buffer', the menu. A title is
;;; offered when the text stands in it starting where one of its
;;; words starts, case ignored: rightward within a word, in both
;;; directions across words; or when each typed word begins a different word
;;; of it, in any order ("re skg-" offers "skg-system: the README"). Titles
;;; of more than five words are never offered. After the text TAB
;;; writes, in the nonstandard herald style, "(Matched. C-f for yet
;;; more.)" when a node has it as its title and longer titles are
;;; offered, "(No match. C-f for yet more.)" when no node has it and
;;; others are offered, and "(No match.)" when none are.
;;;
;;; The other keys of the minibuffer (`skg--title-completion-map'):
;;; C-n and C-p (or the arrows) step to the next or previous title
;;; the menu shows, marking it there and putting it in the minibuffer;
;;; C-f moves into the menu; RET, when one node or several have the
;;; text as a title, ends the reading, and otherwise moves into the
;;; menu, as C-f does. In the menu (`skg--title-menu-map'), RET or a
;;; click on a title takes it; n and p move; C-f, or RET on its last
;;; line but one, is the bigger menu: the menu search (C-c f m, or for
;;; a link C-c e l) on what was typed; RET on its last line makes a
;;; node with what was typed as its title; q goes back to the
;;; minibuffer.
;;;
;;; Taking a text: when one node has it as a title, it goes there (or
;;; links to it, labelled with that title); when several do, it runs
;;; the menu search on it; when none does, it asks for a skgrepo and
;;; makes a node with that title ("create titled node"), then goes
;;; there (or links to it, then goes there). The requests are answered
;;; at once; this file waits for each answer (`skg--title-request').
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
    (define-key map (kbd "C-f") #'skg-title-goto-menu)
    (define-key map (kbd "C-n") #'skg-title-next)
    (define-key map (kbd "<down>") #'skg-title-next)
    (define-key map (kbd "C-p") #'skg-title-previous)
    (define-key map (kbd "<up>") #'skg-title-previous)
    (define-key map (kbd "RET") #'skg-title-ret)
    map)
  "The minibuffer's keys while a title is read.")

(defvar skg--title-menu-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "RET") #'push-button)
    (define-key map (kbd "n") #'forward-line)
    (define-key map (kbd "p") (lambda () (interactive) (forward-line -1)))
    (define-key map (kbd "C-f") #'skg-title-bigger-menu)
    (define-key map (kbd "q") #'skg-title-back-to-minibuffer)
    map)
  "The keys of the menu of offered titles.")

(defconst skg--title-menu-header
  " RET: take it   n/p: move   C-f: search everything   q: back to typing"
  "The menu's header line.")

(defvar skg--title-exit-action nil
  "How the reading ended, for `skg--title-act': nil, by taking the
text; `search', by the bigger menu; `create', by making a node.")

(defvar skg--title-index nil
  "Which listed title C-n and C-p last put in the minibuffer, or nil.")

(defvar-local skg--title-menu-minibuffer nil
  "In the menu, the minibuffer it lists titles for.")

(defvar skg--title-highlight nil
  "The overlay that marks, in the menu, the title C-n or C-p chose.")

(defvar-local skg--title-note-overlay nil
  "The overlay after the minibuffer's text that says what TAB found.")

(defvar skg--title-offered nil
  "The nodes TAB last listed, and how many titles were offered:
(NODES . COUNT), each node (TITLE GNID SKGREPO), one per menu line.")

(defvar skg--title-chosen-gnid nil
  "The node chosen from the menu, or by C-n or C-p, whose title the
minibuffer holds: the reading goes there, though other nodes share the
title. Typing forgets it.")

;;;; Commands

(defun skg-find-fast ()
  "Read a title, completing with TAB, and go to its node; see
docs/COMMANDS.org, \"C-c f RET\"."
  (interactive)
  (let ((text (skg--read-title "Go to title: ")))
    (skg--title-act text nil skg--title-exit-action skg--title-chosen-gnid)))

(defun skg-mention-fast ()
  "Read a title, completing with TAB, and insert at point a link to its
node; see docs/COMMANDS.org, \"C-c e RET\"."
  (interactive)
  (let ((target (cons (current-buffer) (point))))
    (let ((text (skg--read-title "Link to title: ")))
      (skg--title-act text target skg--title-exit-action skg--title-chosen-gnid))))

;;;; Reading

(defun skg--read-title (prompt)
  "Read a title in the minibuffer with PROMPT, TAB completing it; how
the reading ended is left in `skg--title-exit-action'."
  (setq skg--title-offered nil
        skg--title-exit-action nil
        skg--title-chosen-gnid nil
        skg--title-index nil)
  (minibuffer-with-setup-hook
      (lambda ()
        (add-hook 'after-change-functions #'skg--title-clear-note nil t)
        (add-hook 'after-change-functions #'skg--title-forget-choice nil t))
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
         (listed (skg--title-nodes answer))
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

(defun skg--title-list-current ()
  "List the nodes offered for the minibuffer's text, unextended,
unless some are listed already; return them."
  (unless (car skg--title-offered)
    (let* ((text (minibuffer-contents))
           (answer (and (not (string-blank-p text))
                        (skg--complete-title text nil)))
           (listed (skg--title-nodes answer))
           (count (string-to-number
                   (or (skg--title-field answer 'offered-count) "0"))))
      (setq skg--title-offered (cons listed count))
      (skg--title-show-list listed count)))
  (car skg--title-offered))

(defun skg-title-goto-menu ()
  "Move into the menu of offered titles, listing them first if need be."
  (interactive)
  (skg--title-list-current)
  (unless (get-buffer-window skg--title-completion-list-buffer)
    (skg--title-show-list (car skg--title-offered) (cdr skg--title-offered)))
  (select-window (get-buffer-window skg--title-completion-list-buffer))
  (when skg--title-index
    (goto-char (point-min))
    (forward-line skg--title-index)))

(defun skg-title-ret ()
  "End the reading when C-n or C-p chose a node, or one node or several
have the text as a title; else move into the menu."
  (interactive)
  (let ((text (minibuffer-contents)))
    (when (string-blank-p text)
      (user-error "Type the start of a title first"))
    (if (or skg--title-chosen-gnid
            (skg--title-list (skg--complete-title text nil) 'exact-ids))
        (exit-minibuffer)
      (skg-title-goto-menu))))

(defun skg-title-next (&optional step)
  "Put the title of the next node the menu shows in the minibuffer,
marking it there, and choose that node; with STEP, move that many
lines instead (-1 is the previous)."
  (interactive)
  (let* ((listed (skg--title-list-current))
         (step (or step 1)))
    (unless listed (user-error "No titles offered"))
    (setq skg--title-index
          (if skg--title-index
              (mod (+ skg--title-index step) (length listed))
            (if (< step 0) (1- (length listed)) 0)))
    (let ((node (nth skg--title-index listed)))
      (delete-minibuffer-contents)
      (insert (car node))
      (setq skg--title-chosen-gnid (nth 1 node)) ; after the insertion forgot it
      (skg--title-mark-line skg--title-index))))

(defun skg-title-previous ()
  "Put the previous title the menu shows in the minibuffer."
  (interactive)
  (skg-title-next -1))

(defun skg--title-mark-line (index)
  "Mark, in the menu, the title on line INDEX (from 0), and show it."
  (when-let* ((buffer (get-buffer skg--title-completion-list-buffer)))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (forward-line index)
        (unless skg--title-highlight
          (setq skg--title-highlight (make-overlay 1 1))
          (overlay-put skg--title-highlight 'face 'highlight))
        (move-overlay skg--title-highlight (line-beginning-position)
                      (line-end-position) buffer)
        (when-let* ((window (get-buffer-window buffer)))
          (set-window-point window (point)))))))

(defun skg--title-show-list (listed count)
  "Show LISTED, one node per line by its title, saying how many of COUNT
titles are not, then the lines that search everything or make a node.
A title several listed nodes share is followed by each one's home
skgrepo, and where that too is shared, by the start of its ID."
  (let ((minibuffer (current-buffer))
        (titles (delete-dups (mapcar (lambda (node) (downcase (car node))) listed))))
    (setq skg--title-index nil)
    (with-current-buffer (get-buffer-create skg--title-completion-list-buffer)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (dolist (node listed)
          (insert-text-button
           (concat (car node) (skg--title-tell-apart node listed))
           'follow-link t 'skg-title (car node) 'skg-gnid (nth 1 node)
           'skg-minibuffer minibuffer 'action #'skg--title-choose)
          (insert "\n"))
        (when (> count (length titles))
          (insert (format "... and %d more; type more of the title\n"
                          (- count (length titles)))))
        (insert "\n")
        (insert-text-button "Search everything for what you typed (C-f)"
                            'follow-link t 'skg-minibuffer minibuffer
                            'action #'skg--title-choose-search)
        (insert "\n")
        (insert-text-button "Make a node with what you typed as its title"
                            'follow-link t 'skg-minibuffer minibuffer
                            'action #'skg--title-choose-create)
        (insert "\n"))
      (goto-char (point-min))
      (special-mode)
      (use-local-map skg--title-menu-map)
      (setq-local skg--title-menu-minibuffer minibuffer)
      (setq header-line-format skg--title-menu-header))
    (display-buffer skg--title-completion-list-buffer)))

(defun skg--title-tell-apart (node listed)
  "What follows NODE's title on its menu line: nothing, unless another
of LISTED has that title; then its home skgrepo, and where another of
those has that home too, the start of its ID."
  (let* ((title (downcase (car node)))
         (sharing (seq-filter (lambda (other) (equal (downcase (car other)) title))
                              listed)))
    (if (< (length sharing) 2) ""
      (propertize
       (concat "  ⌂:" (nth 2 node)
               (if (> (seq-count (lambda (other) (equal (nth 2 other) (nth 2 node)))
                                 sharing)
                      1)
                   (concat " " (substring (nth 1 node) 0 (min 8 (length (nth 1 node)))))
                 ""))
       'face 'shadow))))

(defun skg--title-exit-with (minibuffer text action &optional gnid)
  "End the reading in MINIBUFFER with TEXT (nil keeps what it holds),
ACTION in `skg--title-exit-action', and GNID, a node chosen, in
`skg--title-chosen-gnid'."
  (unless (buffer-live-p minibuffer)
    (user-error "The title is no longer being read"))
  (setq skg--title-exit-action action)
  (select-window (or (get-buffer-window minibuffer) (minibuffer-window)))
  (with-current-buffer minibuffer
    (when text
      (delete-minibuffer-contents)
      (insert text)
      (setq skg--title-chosen-gnid gnid))
    (when (string-blank-p (minibuffer-contents))
      (user-error "Type the start of a title first")))
  (exit-minibuffer))

(defun skg--title-choose (button)
  "Take BUTTON's node: go to it, or link to it."
  (skg--title-exit-with (button-get button 'skg-minibuffer)
                        (button-get button 'skg-title) nil
                        (button-get button 'skg-gnid)))

(defun skg--title-choose-search (button)
  "Run the menu search on what was typed."
  (skg--title-exit-with (button-get button 'skg-minibuffer) nil 'search))

(defun skg--title-choose-create (button)
  "Make a node with what was typed as its title."
  (skg--title-exit-with (button-get button 'skg-minibuffer) nil 'create))

(defun skg-title-bigger-menu ()
  "From the menu, run the menu search on what was typed."
  (interactive)
  (skg--title-exit-with skg--title-menu-minibuffer nil 'search))

(defun skg-title-back-to-minibuffer ()
  "From the menu, go back to typing."
  (interactive)
  (if (buffer-live-p skg--title-menu-minibuffer)
      (select-window (or (get-buffer-window skg--title-menu-minibuffer)
                         (minibuffer-window)))
    (quit-window)))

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

(defun skg--title-forget-choice (&rest _)
  "Forget the node chosen: the text that named it changed."
  (setq skg--title-chosen-gnid nil))

;;;; Acting

(defun skg--title-act (text link-target &optional action gnid)
  "Go to the node titled TEXT, or with LINK-TARGET, (BUFFER . POSITION),
link to it there. GNID, a node chosen from the menu, is that node,
whatever else shares its title. ACTION `search' runs the menu search
on TEXT instead, and `create' makes a node titled TEXT."
  (when (string-blank-p text) (user-error "No title given"))
  (let* ((answer (unless (or action gnid) (skg--complete-title text nil)))
         (exact (if gnid (list gnid) (skg--title-list answer 'exact-ids))))
    (cond
     ((eq action 'search)
      (if link-target
          (with-current-buffer (car link-target)
            (save-excursion (goto-char (cdr link-target))
                            (skg-mention-menu text)))
        (skg-find-menu text)))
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
        (skg-find-menu text)))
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

(defun skg--title-nodes (answer)
  "The nodes ANSWER lists, each (TITLE GNID SKGREPO), as strings; from
a server that names none, each listed title, with no node."
  (if (assq 'listed-nodes answer)
      (mapcar (lambda (node) (mapcar (lambda (x) (format "%s" x)) node))
              (cadr (assq 'listed-nodes answer)))
    (mapcar (lambda (title) (list title nil nil))
            (skg--title-list answer 'listed))))

(provide 'skg-title-completion)

;;; skg-title-completion.el ends here
