;;; skg-linkstack.el --- The linkstack: push, paste, pop, view  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; The linkstack, 'skg-linkstack' (defined in 'skg-state.el'), is a
;;; stack of trees of (ID LABEL) notes. 'skg-push-id' (C-c u) pushes
;;; the link or headline at point as a tree of one; 'skg-push-ancestry'
;;; ('skg-push-ancestry.el', C-c U) pushes a chain. C-c o then i, l
;;; or n ('skg-paste-id', 'skg-paste-link', 'skg-paste-node') inserts
;;; the top's ID, a link (a chain of links for a tree), or a
;;; write-protected headline; C-c O ('skg-pop-id', 'skg-pop-link',
;;; 'skg-pop-node') does the same and pops. A chain pastes with a
;;; fork shown by one side where a content step follows it, "N / M ~/
;;; O" ('skg--linkstack-chain-display'); a tree that is no chain (not
;;; connected, or not a line) is refused ('skg--linkstack-tree-malformation').
;;; 'skg-view-linkstack' (C-c v s) opens the stack as the editable
;;; buffer *skg-linkstack*, each note a headline of ordinary metadata
;;; (its ID, writeProtected, and its one relation to the headline above
;;; it, in '(view (rels ...))') drawn by 'heralds-minor-mode', whose
;;; C-x C-s ('skg--save-linkstack-buffer') replaces the stack.
;;; 'skg--read-id-or-link' reads an ID or link in a minibuffer where
;;; C-c o and C-c O paste and pop the stack ('skg-set-merge-request',
;;; in 'skg-metadata.el', prompts with it).
;;; Finding the ID or link at point is 'skg-id-search.el's
;;; ('skg--point-in-link-p', 'skg--extract-id-from-metadata-sexp').
;;; Its Neovim twin is 'nvim/lua/skg/linkstack.lua'.
;;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'skg-buffer)
(require 'heralds-minor-mode)
(require 'skg-id-search)
(require 'skg-metadata)
(require 'skg-sexpr-search)
(require 'skg-state)

(defun skg-push-id ()
  "Push an ID and its title/label to `skg-linkstack', as a tree of one
note (see `skg-linkstack').
If point is on an inline [[id:X][label]] link, push that link's
ID and label. Otherwise push the headline's metadata ID and title.
`skg-push-ancestry' pushes the headline's whole view-ancestry instead."
  (interactive)
  (let (( link-hit (skg--point-in-link-p) ))
    (if link-hit
        (let (( gnid    (car link-hit) )
              ( label (cdr link-hit) ))
          (push (list gnid label) skg-linkstack)
          (message "pushed to stack: %s" label) )
      (let* (( sexp (skg--metadata-sexp-at-point-or-nil) )
             ( title (caddr (skg-split-as-stars-metadata-title
                             (skg-get-current-headline-text))) ))
        (if sexp
            (if (skg--metadata-sexp-contains-id-p sexp)
                (let (( gnid (skg--extract-id-from-metadata-sexp sexp) ))
                  (push (list gnid title) skg-linkstack)
                  (message "pushed to stack: %s" title) )
              (message "No ID in metadata on this line") )
          (message "No metadata on this line") )) )))

(define-obsolete-function-alias 'skg-id-push #'skg-push-id "2026-11-22")

;;
;; The linkstack's trees
;;

(defun skg--linkstack-tree (gnid label &optional edge children)
  "A tree of `skg-linkstack': the note GNID labelled LABEL, joined to
its tree-parent by EDGE (nil at a root), with the trees CHILDREN.
Trailing nils are dropped, so a tree of one note is (GNID LABEL)."
  (cond (children (list gnid label edge children))
        (edge     (list gnid label edge))
        (t        (list gnid label))))

(defun skg--linkstack-tree-edge (tree)
  "The edge joining TREE's root to its tree-parent, or nil."
  (nth 2 tree))

(defun skg--linkstack-tree-children (tree)
  "The trees under TREE's root."
  (nth 3 tree))

(defun skg--linkstack-tree-chain (tree)
  "TREE's chain: its root, then each first child, down to a leaf."
  (cons tree (let (( first-child (car (skg--linkstack-tree-children tree)) ))
               (when first-child
                 (skg--linkstack-tree-chain first-child)) )))

(defun skg--linkstack-tree-leaf (tree)
  "The last note of TREE's chain: the one its push started from."
  (car (last (skg--linkstack-tree-chain tree))))

(defconst skg--ancestry-relations '(contains forks linksTo hides)
  "The relations an ancestry edge can be, in the order
`skg--ancestry-edge' prefers them when no birth fact chooses one:
those `skg--linkstack-edge-text' has a text for.")

(defun skg--linkstack-edge-text (edge)
  "What EDGE, joining a tree-parent (written first) to its child, reads
as between their links in a pasted chain: \"/\" the parent contains
the child, \"\\\" the child contains the parent; \"~\" one forks the
other; \"->\" the parent links to the child, \"<-\" the child to
the parent; \"hides\" the parent hides the child, \"is hidden by\"
the child hides the parent."
  (let (( in (memq 'in (cdr edge)) ))
    (pcase (car edge)
      ('contains (if in "/" "\\"))
      ('forks    "~")
      ('linksTo  (if in "->" "<-"))
      ('hides    (if in "hides" "is hidden by"))
      (_ (error "No text for the relation %s" (car edge))) )))

(defun skg--linkstack-forks-lead-to-content-p (nodes)
  "Whether the first of NODES, a chain's notes from one joined to the
note before it by a fork, is followed by notes joined by forks alone
and then by one its predecessor contains (\"/\"): the notes a chain's
display leaves out (`skg--linkstack-chain-display')."
  (let (( rest (cdr nodes) ))
    (while (and rest (eq (car (skg--linkstack-tree-edge (car rest))) 'forks))
      (setq rest (cdr rest)))
    (and rest
         (skg--linkstack-tree-edge (car rest))
         (equal (skg--linkstack-edge-text (skg--linkstack-tree-edge (car rest)))
                "/")) ))

(defun skg--linkstack-chain-display (tree)
  "TREE's chain as a paste shows it: a list of (NOTE . JOINER), the root
first, JOINER the text before NOTE's link (nil at the root, \"\" where
NOTE records no edge). A run of forks followed by a note its
predecessor contains shows only the run's first note, then a \"~\" for
each fork and the \"/\": \"N / M ~ M' / O\" shows as \"N / M ~/ O\",
\"M ~ M' ~ M'' / O\" as \"M ~~/ O\". A fork that ends the chain, or
is followed by another edge, shows both its sides. TREE keeps every
note; only the display shortens."
  (let* (( chain (skg--linkstack-tree-chain tree) )
         ( shown (list (cons (car chain) nil)) )
         ( forks "" )
         ( rest (cdr chain) ))
    (while rest
      (let* (( node (car rest) )
             ( edge (skg--linkstack-tree-edge node) ))
        (if (and (eq (car edge) 'forks)
                 (skg--linkstack-forks-lead-to-content-p rest))
            (setq forks (concat forks "~"))
          (push (cons node (concat forks
                                   (if edge (skg--linkstack-edge-text edge) "")))
                shown)
          (setq forks "")) )
      (setq rest (cdr rest)))
    (nreverse shown) ))

(defun skg--linkstack-tree-text (tree leaf-label)
  "TREE as a paste inserts it: each note its display shows
\(`skg--linkstack-chain-display') a link, joined by its edge's text
\(`skg--linkstack-edge-text'), the root first, the leaf labelled
LEAF-LABEL. A tree of one note is just its link."
  (let (( leaf (skg--linkstack-tree-leaf tree) ))
    (mapconcat
     (lambda (step)
       (let (( link (format "[[id:%s][%s]]"
                            (car (car step))
                            (if (eq (car step) leaf)
                                leaf-label (cadr (car step)))) )
             ( joiner (cdr step) ))
         (if (and joiner (> (length joiner) 0))
             (concat joiner " " link)
           link) ))
     (skg--linkstack-chain-display tree) " " )))

(defun skg--linkstack-tree-prefix-for-prompt (tree)
  "TREE's displayed chain (`skg--linkstack-chain-display') but its
leaf, as labels and edge texts, ending in the leaf's edge text and a
space: \"a / b ~ \". Empty for a tree of one note."
  (let (( leaf (skg--linkstack-tree-leaf tree) ))
    (mapconcat
     (lambda (step)
       (let (( joiner (cdr step) ))
         (concat (if (and joiner (> (length joiner) 0)) (concat joiner " ") "")
                 (if (eq (car step) leaf)
                     ""
                   (concat (cadr (car step)) " ")) )))
     (skg--linkstack-chain-display tree) "" )))

;;
;; Refusing a malformed chain
;;

(defun skg--linkstack-tree-malformation (tree)
  "Why TREE is no chain a paste can insert, or nil when it is one. A
chain is connected (its root records no edge, as nothing is above it,
and every other note records one, to the note above it) and a line (no
note has more than one note below it, and no note appears twice). Only
a hand-edited stack (`skg-view-linkstack') or an ancestry that
revisits a note (`skg-push-ancestry') holds anything else."
  (let (( seen nil )
        ( problem nil )
        ( node tree )
        ( above nil ))
    (when (skg--linkstack-tree-edge tree)
      (setq problem
            (format "it is not connected: its first note, \"%s\", records a relation to a note above it, which the stack does not hold"
                    (cadr tree))))
    (while (and node (not problem))
      (let (( children (skg--linkstack-tree-children node) ))
        (cond
         ((and above (not (skg--linkstack-tree-edge node)))
          (setq problem
                (format "it is not connected: \"%s\" records no relation to \"%s\", the note above it"
                        (cadr node) (cadr above))))
         ((member (car node) seen)
          (setq problem
                (format "it is not a line: it reaches %s (\"%s\") twice"
                        (car node) (cadr node))))
         ((> (length children) 1)
          (setq problem
                (format "it is not a line: %d notes are below \"%s\""
                        (length children) (cadr node)))))
        (push (car node) seen)
        (setq above node
              node (car children)) ))
    problem ))

(defun skg--linkstack-require-chain (tree what)
  "Signal a `user-error' naming what is wrong when TREE is malformed
\(`skg--linkstack-tree-malformation'), WHAT saying what is refused:
\"paste\" or \"push this ancestry\"."
  (let (( problem (skg--linkstack-tree-malformation tree) ))
    (when problem
      (user-error "Cannot %s: %s%s" what problem
                  (if (equal what "paste")
                      " (C-c v s edits the stack)" ;; the only remedy
                    ""))) ))

;;
;; Choosing the tree to paste, and its leaf's label
;;

(defun skg--linkstack-label-prompt (index)
  "The prompt for the leaf label of the INDEXth tree of `skg-linkstack'
(0 is the top): its position when the stack holds more than one, then
its chain but the leaf (`skg--linkstack-tree-prefix-for-prompt')."
  (let (( count (length skg-linkstack) ))
    (concat "Link label"
            (if (> count 1)
                (format " (%d/%d; S-left/right: another tree)" (1+ index) count)
              "")
            ": "
            (skg--linkstack-tree-prefix-for-prompt (nth index skg-linkstack)) )))

(defun skg--linkstack-read-leaf-label (index)
  "Read, in the minibuffer, the leaf label of the INDEXth tree of
`skg-linkstack', its own as the initial input. S-left and S-right
throw -1 or 1 to the tag `skg--linkstack-cycle', for
`skg--linkstack-choose-tree-and-label' to show another tree."
  (minibuffer-with-setup-hook
      (lambda ()
        (let (( map (copy-keymap (current-local-map)) ))
          (define-key map (kbd "S-<left>")
                      (lambda () (interactive) (throw 'skg--linkstack-cycle -1)))
          (define-key map (kbd "S-<right>")
                      (lambda () (interactive) (throw 'skg--linkstack-cycle 1)))
          (use-local-map map) ))
    (read-string (skg--linkstack-label-prompt index)
                 (cadr (skg--linkstack-tree-leaf (nth index skg-linkstack)))) ))

(defun skg--linkstack-choose-tree-and-label ()
  "Return (INDEX . LABEL): which tree of `skg-linkstack' to paste (0 is
the top) and its leaf's label. In the minibuffer, the top tree and its
leaf's own label, unasked. Elsewhere it asks for the label, starting at
the top tree; S-left and S-right show the tree above or below it,
cycling, and start the label over from that tree's leaf."
  (if (minibufferp)
      (cons 0 (cadr (skg--linkstack-tree-leaf (car skg-linkstack))))
    (let (( index 0 )
          ( chosen nil ))
      (while (not chosen)
        (let (( answer (catch 'skg--linkstack-cycle
                         (list (skg--linkstack-read-leaf-label index))) ))
          (if (consp answer)
              (setq chosen (cons index (car answer)))
            (setq index (mod (+ index answer) (length skg-linkstack)))) ))
      chosen )))

(defun skg--linkstack-top-or-message ()
  "If possible, return the leaf (id title) of the top tree of
`skg-linkstack': for a tree of one note, that note.
Othewrise (because the stack is empty) print a message and return nil.
Refuses a malformed top tree (`skg--linkstack-require-chain')."
  (if (null skg-linkstack)
      (progn (message "Linkstack is empty") nil)
    (skg--linkstack-require-chain (car skg-linkstack) "paste")
    (skg--linkstack-tree-leaf (car skg-linkstack)) ))

(defun skg--insert-link-from-stack (pop)
  "Insert at point a tree of `skg-linkstack' as links
\=(`skg--linkstack-tree-text'), asking which tree and its leaf's label
\=(`skg--linkstack-choose-tree-and-label'). If POP, remove that tree
from the stack. Refuses a malformed tree, changing nothing
\=(`skg--linkstack-require-chain')."
  (let* (( choice (skg--linkstack-choose-tree-and-label) )
         ( tree (nth (car choice) skg-linkstack) )
         ( text (progn (skg--linkstack-require-chain tree "paste")
                       ;; before the pop, so that a tree whose text
                       ;; cannot be made stays on the stack
                       (skg--linkstack-tree-text tree (cdr choice))) ))
    (when pop
      (setq skg-linkstack (append (seq-take skg-linkstack (car choice))
                                  (nthcdr (1+ (car choice)) skg-linkstack))))
    (insert text) ))

(defun skg--org-stars-for-node-insertion ()
  "Return headline stars for inserting a node at point."
  (if (derived-mode-p 'org-mode)
      (save-excursion
        (condition-case nil
            (progn
              (org-back-to-heading t)
              (make-string (org-outline-level) ?*))
          (error "*")))
    "*"))

(defun skg--insert-node-from-entry (entry)
  "Insert a write-protected occurrence headline from ENTRY, an (id title) pair.
In a view whose buffer has no writable occurrence of the node, the
headline also requests a editable view, so the next save makes it
writable with its real title, body and content.  (Saving a bare
writable headline would instead erase that body and content.)
If point is already after headline stars at the start of a line,
insert only the metadata and title.  Otherwise insert a full same-level
headline."
  (let* (( gnid (car entry) )
         ( title (cadr entry) )
         ( request-editable-view
           (and (bound-and-true-p skg-view-id)
                (if (skg--buffer-has-editable-occurrence-p gnid)
                    (progn (message "NOTE: Pasting node write-protected because a writable occurrence is already present in this same buffer.")
                           nil)
                  t )) )
         ( node-text
           (format (if request-editable-view
                       "(skg node (gnid %s) writeProtected (viewRequests editableView)) %s"
                     "(skg node (gnid %s) writeProtected) %s")
                   gnid title )) )
    (if (save-excursion
          (let ((pos (point)))
            (beginning-of-line)
            (and (looking-at "\\*+[ \t]*")
                 (<= (match-end 0) pos)
                 (string-blank-p
                  (buffer-substring-no-properties (match-end 0) pos)))))
        (insert node-text)
      (insert (format "%s %s\n"
                      (skg--org-stars-for-node-insertion)
                      node-text)))))

(defun skg--buffer-has-editable-occurrence-p (gnid)
  "Return non-nil if the current buffer has a headline for node ID that
is writable, or that will become writable at the next save because it
requests a editable view.  The server allows only one of those per ID."
  (save-excursion
    (goto-char (point-min))
    (let (( found nil ))
      (while (and (not found)
                  (re-search-forward org-heading-regexp nil t))
        (beginning-of-line)
        (let (( sexp (ignore-errors ;; a half-edited headline is not an occurrence
                       (skg--metadata-sexp-at-point-or-nil)) ))
          (when (and (skg--occurrence-sexp-p sexp)
                     (equal (skg--node-id sexp) gnid)
                     (or (not (skg--node-write-protected-p sexp))
                         (skg-sexp-subtree-p
                          sexp '(skg (viewRequests editableView)))))
            (setq found t)))
        (forward-line 1))
      found)))

(defun skg-paste-id ()
  "Insert the ID at the top of `skg-linkstack' at point.
Does not modify the stack."
  (interactive)
  (let (( entry (skg--linkstack-top-or-message) ))
    (when entry
      (insert (car entry)) )))

(defun skg-paste-link ()
  "Insert an org link at point, using the top of `skg-linkstack'.
Does not modify the stack.
Prompts for the link label, defaulting to the title from the stack.
A tree that `skg-push-ancestry' pushed pastes as a chain of links,
the root first, joined by what joins them in the graph, a fork shown
by one side where a content step follows it, \"M ~/ O\"
\=(`skg--linkstack-tree-text'); only the last link's label is asked for.
In the prompt, S-left and S-right paste another tree of the stack
instead (`skg--linkstack-choose-tree-and-label'). A malformed tree is
refused (`skg--linkstack-tree-malformation')."
  (interactive)
  (if (null skg-linkstack)
      (message "Linkstack is empty")
    (skg--insert-link-from-stack nil) ))

(defun skg-paste-node ()
  "Insert a write-protected occurrence headline from the top of `skg-linkstack'.
Does not modify the stack.  The inserted metadata contains the node ID
and `writeProtected`, and maybe a editable view request (see
`skg--insert-node-from-entry'); the headline title comes from the stack entry."
  (interactive)
  (let (( entry (skg--linkstack-top-or-message) ))
    (when entry
      (skg--insert-node-from-entry entry) )))

(defun skg-pop-id ()
  "Pop the top of `skg-linkstack' and insert the ID at point."
  (interactive)
  (let (( entry (skg--linkstack-top-or-message) ))
    (when entry
      (pop skg-linkstack)
      (insert (car entry)) )))

(defun skg-pop-link ()
  "Pop the top of `skg-linkstack' and insert an org link at point.
Prompts for the link label, defaulting to the title from the stack.
Like `skg-paste-link', a chain pastes as one, and S-left and S-right
choose another tree: the tree pasted is the one popped."
  (interactive)
  (if (null skg-linkstack)
      (message "Linkstack is empty")
    (skg--insert-link-from-stack t) ))

(defun skg-pop-node ()
  "Pop the top of `skg-linkstack' and insert a write-protected occurrence headline.
The inserted metadata contains the node ID and `writeProtected`, and maybe a
editable view request (see `skg--insert-node-from-entry'); the headline
title comes from the stack entry."
  (interactive)
  (let (( entry (skg--linkstack-top-or-message) ))
    (when entry
      (pop skg-linkstack)
      (skg--insert-node-from-entry entry) )))

(defun skg--read-id-or-link (prompt)
  "Read an ID or link with linkstack paste/pop bindings in the minibuffer."
  (minibuffer-with-setup-hook #'skg--install-linkstack-minibuffer-bindings
    (read-string prompt)))

(defun skg--install-linkstack-minibuffer-bindings ()
  "Install linkstack paste/pop bindings in the active minibuffer."
  (let ((map (copy-keymap (current-local-map))))
    (define-key map (kbd "C-c o i") #'skg-paste-id)
    (define-key map (kbd "C-c o l") #'skg-paste-link)
    (define-key map (kbd "C-c O i") #'skg-pop-id)
    (define-key map (kbd "C-c O l") #'skg-pop-link)
    (use-local-map map)))

(defun skg-replace-linkstack-from-buffer ()
  "Replace `skg-linkstack' with contents parsed from current buffer.
Uses `skg-validate-linkstack-buffer' to parse and validate.
On success, sets `skg-linkstack' to the parsed result.
On failure, prints error message and leaves `skg-linkstack' unchanged."
  (let (( validation-result (skg-validate-linkstack-buffer) ))
    (if (eq (car validation-result) 'success)
        (setq skg-linkstack (cadr validation-result))
      (message "Invalid ID buffer: %s" (cadr validation-result)) )))

(defun skg--save-linkstack-buffer ()
  "Save handler for the linkstack buffer.
Validates and replaces `skg-linkstack' with buffer contents, and
names each tree so read that no paste would take
\(`skg--linkstack-tree-malformation'), keeping it.
Bound to C-x C-s (which normally calls `save-buffer')
by `skg-linkstack-mode'."
  (interactive)
  (let (( validation-result (skg-validate-linkstack-buffer) ))
    (if (eq (car validation-result) 'success)
        (progn
          (setq skg-linkstack (cadr validation-result))
          (set-buffer-modified-p nil)
          (message "Linkstack updated (%d items)%s"
                   (length skg-linkstack)
                   (skg--linkstack-malformations-text skg-linkstack)) )
      (message "Invalid ID buffer: %s" (cadr validation-result)) )))

(defun skg--linkstack-malformations-text (trees)
  "\". Item N will not paste: WHY\" for each of TREES, the stack, that
no paste would take (`skg--linkstack-tree-malformation'), N counting
from 1 at the top; \"\" when every one would paste."
  (let (( position 0 ))
    (mapconcat
     (lambda (tree)
       (setq position (1+ position))
       (let (( problem (skg--linkstack-tree-malformation tree) ))
         (if problem
             (format ". Item %d will not paste: %s" position problem)
           "")))
     trees "")))

(defun skg-validate-linkstack-buffer ()
  "Read the current buffer, the linkstack's (`skg-view-linkstack'), as
the stack. Each headline is an element: ordinary metadata naming its
note, (skg node (gnid ID) ...), then its label. A headline below
another is a child of the nearest one above it at a lesser level, and
the one relation its metadata records to it, in the (view (rels ...))
heralds draw (an ancestor generation, `ancestors', counting levels, as
in a view; `skg--linkstack-relations-naming'), is its edge. Whether
the trees so read are chains is asked only when one is pasted
\(`skg--linkstack-tree-malformation').
Returns (success RESULT) where RESULT is a list of trees,
with the first top-level headline's first in the list.
Returns (error MESSAGE) if the buffer holds anything else: text before
the first headline or below one, a headline naming no note or with no
label, or one recording more than one relation to the headline above
it, or a relation no paste prints (none of `skg--ancestry-relations').
A narrowed buffer is read whole, as a view's save reads it."
  (save-excursion
   (save-restriction
    (widen)
    (goto-char (point-min))
    (let ( ( headlines nil ) ;; (LEVEL ID LABEL EDGE), the last first
           ( error-msg nil ))
      (while (and (not error-msg) (not (eobp)))
        (cond
         ((looking-at "^\\(\\*+\\)\\(?: \\|$\\)")
          (let* (( level (length (match-string 1)) )
                 ( parent (cl-find-if (lambda (headline) (< (car headline) level))
                                      headlines) )
                 ( split (skg-split-as-stars-metadata-title
                          (skg-get-current-headline-text)) )
                 ( title (or (nth 2 split) "") )
                 ( gnid (skg--node-id (skg--metadata-sexp-at-point-or-nil)) )
                 ( edges (and gnid
                              (skg--linkstack-relations-naming
                               (skg--metadata-sexp-at-point-or-nil)
                               (and parent (- level (car parent))))) ))
            (cond
             ((string-empty-p title)
              (setq error-msg "headline with empty title"))
             ((not gnid)
              (setq error-msg
                    (format "headline '%s' names no note: its metadata must be (skg node (gnid ID) ...)"
                            title)))
             ((> (length edges) 1)
              (setq error-msg
                    (format "headline '%s' records %d relations to the headline above it; an element records one"
                            title (length edges))))
             ((and edges (not (memq (car (car edges)) skg--ancestry-relations)))
              (setq error-msg
                    (format "headline '%s' records the relation %s to the headline above it; a chain's relation is one of %s"
                            title (car (car edges))
                            (mapconcat #'symbol-name skg--ancestry-relations ", "))))
             (t (push (list level gnid title (car edges)) headlines)) )))
         ((looking-at "^[ \t]*$"))
         (headlines
          (setq error-msg
                (format "headline '%s' has text below it; an element is its headline alone"
                        (nth 2 (car headlines)))))
         (t (setq error-msg "content before first headline")) )
        (forward-line 1))
      (if error-msg
          (list 'error error-msg)
        ;; nreverse so first headline in buffer = head of stack
        (list 'success (skg--linkstack-forest-of-headlines
                        (nreverse headlines) )) )) )))

(defun skg--linkstack-relations-naming (sexp generation)
  "The edges (RELATION SIDE...) of the relations in SEXP's (view (rels
...)) whose sides name the ancestor GENERATION levels up, or, when
GENERATION is nil, any ancestor. SIDE is \\='in where the ancestor
relates to the headline's note and \\='out the reverse, as
`skg--ancestry-edge' reads them."
  (let (( rels (cdr (assq 'rels (skg-sexp-cdr-at-path sexp '(skg view))))) )
    (delq nil
          (mapcar
           (lambda (relation-form)
             (let (( sides (skg--rels-sides-naming relation-form generation) ))
               (when sides (cons (car relation-form) sides)) ))
           rels)) ))

(defun skg--rels-sides-naming (relation-form generation)
  "The sides, of \\='in and \\='out, of RELATION-FORM, one relation's
form in a (view (rels ...)) such as (contains (in 1 (ancestors 1))),
that name GENERATION among their ancestors (any ancestor, when
GENERATION is nil)."
  (cl-remove-if-not
   (lambda (side)
     (let (( ancestors (assq 'ancestors (cdr (assq side (cdr relation-form))))) )
       (if generation
           (memql generation (cdr ancestors))
         (cdr ancestors)) ))
   '(in out)) )

(defun skg--linkstack-forest-of-headlines (headlines)
  "The trees of HEADLINES, (LEVEL ID LABEL EDGE) in buffer order, each
headline the child of the nearest one above it at a lesser level."
  (let (( trees nil ))
    (while headlines
      (let* (( headline (pop headlines) )
             ( below nil ))
        (while (and headlines (> (car (car headlines)) (car headline)))
          (push (pop headlines) below))
        (push (skg--linkstack-tree
               (nth 1 headline) (nth 2 headline) (nth 3 headline)
               (skg--linkstack-forest-of-headlines (nreverse below)))
              trees) ))
    (nreverse trees) ))

;; skg-linkstack-mode-map is defined in skg-keymaps-and-aliases.el.

(defun skg-view-linkstack ()
  "Open a buffer to edit `skg-linkstack'.
The buffer displays the stack in org format
\(`skg--format-linkstack-as-org'), its metadata drawn as heralds by
`heralds-minor-mode', as in a view.
Saving (C-x C-s) validates and updates `skg-linkstack'
without writing to disk. When the buffer is open with unsaved edits,
asks before redrawing it over them."
  (interactive)
  (let (( buf (get-buffer-create "*skg-linkstack*") ))
    (switch-to-buffer buf)
    (if (and (buffer-modified-p)
             (not (yes-or-no-p "The linkstack buffer has unsaved edits. Discard them? ")))
        (message "Kept the linkstack buffer's unsaved edits. C-x C-s saves them.")
      (heralds-minor-mode -1) ;; so that its overlays go with the text
      (erase-buffer)
      (insert (skg--format-linkstack-as-org))
      (goto-char (point-min))
      (skg--org-mode-with-options)
      (heralds-minor-mode 1)
      (skg-linkstack-mode 1)
      (set-buffer-modified-p nil)
      (message "Edit the linkstack. C-x C-s to save changes.") )))

(defun skg--format-linkstack-as-org ()
  "Format `skg-linkstack' as org-mode text.
Each tree's note becomes a headline: its ordinary metadata
\(`skg--linkstack-element-metadata'), then its label. A child's
headline is one level below its parent's.
Head of stack (most recently pushed) appears at top of buffer."
  (mapconcat (lambda (tree) (skg--format-linkstack-tree-as-org tree 1))
             skg-linkstack
             "\n" ))

(defun skg--format-linkstack-tree-as-org (tree level)
  "TREE as `skg--format-linkstack-as-org' writes it, its root a headline
of LEVEL."
  (mapconcat
   #'identity
   (cons (format "%s %s %s"
                 (make-string level ?*)
                 (skg--linkstack-element-metadata
                  (car tree) (skg--linkstack-tree-edge tree))
                 (cadr tree))
         (mapcar (lambda (child)
                   (skg--format-linkstack-tree-as-org child (1+ level)))
                 (skg--linkstack-tree-children tree)))
   "\n" ))

(defun skg--linkstack-element-metadata (gnid edge)
  "The metadata of the linkstack buffer's headline for the note GNID,
joined to its parent by EDGE (nil at a root): only its ID, that it is
write-protected, and EDGE as the one relation of its (view (rels
...)), the parent its ancestor 1. So (contains in), the parent
contains it, is (contains (in 1 (ancestors 1))), which heralds draw
as aC; (forks in out), a mutual fork, draws as aKa."
  (format "(skg node (gnid %s) writeProtected%s)"
          gnid
          (if edge
              (format " (view (rels (%s %s)))"
                      (car edge)
                      (mapconcat (lambda (side)
                                   (format "(%s 1 (ancestors 1))" side))
                                 (cdr edge) " "))
            "")))

(define-minor-mode skg-linkstack-mode
  "Minor mode for editing the skg linkstack.
Overrides save to update `skg-linkstack' instead of writing to a file."
  :lighter " Linkstack"
  :keymap skg-linkstack-mode-map)

;; Hide from M-x: this mode is only activated
;; programmatically by 'skg-view-linkstack'.
(put 'skg-linkstack-mode 'completion-predicate #'ignore)

(provide 'skg-linkstack)
