;;; skg-push-ancestry.el --- Push the ancestry at point to the linkstack  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; 'skg-push-ancestry' (C-c U) pushes the view-ancestry of the
;;; headline at point to 'skg-linkstack', as a tree of the notes above
;;; it, each joined to the next by the graph edge that justifies its
;;; place in the view ('skg--ancestry-edge', read from the headline's
;;; (view (birth ...) (rels ...)) metadata). Folder headlines are
;;; skipped. A mirror shown in place of a note (its '(inPlaceOf N)')
;;; is joined to the note above it through N, which the tree gains
;;; ('skg--ancestry-steps-through-the-original'). It refuses, naming
;;; the two notes, when a note has no edge to the note above it, and
;;; refuses a chain that reaches a note twice, which no paste takes
;;; ('skg--linkstack-require-chain').
;;; 'skg-paste-link' (C-c o l) then pastes the
;;; tree as a chain of links joined by those edges, a fork shown by one
;;; side where a content step follows ('skg--linkstack-chain-display'). The linkstack's
;;; trees, and pasting them, are 'skg-linkstack.el's
;;; ('skg--linkstack-tree'). The pushed tree records the graph when it
;;; was pushed; it is not kept current.
;;;
;;; DATA USED/ASSUMED: See docs/api-and-formats.org, "Stats metadata".
;;;
;;; Code:

(require 'cl-lib)
(require 'org)
(require 'skg-id-search)
(require 'skg-linkstack)
(require 'skg-metadata)
(require 'skg-sexpr-search)
(require 'skg-state)

(defconst skg--ancestry-relations '(contains forks linksTo hides)
  "The relations an ancestry edge can be, in the order
`skg--ancestry-edge' prefers them when no birth fact chooses one.")

(defun skg-push-ancestry ()
  "Push to `skg-linkstack' the view-ancestry of the headline at point:
a tree whose root is the view's top-level note above it, and whose
chain runs down through each note above it to the headline's own,
folder headlines skipped. Each note is joined to the one above it by
the graph edge its metadata records between them
\(`skg--ancestry-edge'); a mirror shown in place of a note N is
joined to it through N (`skg--ancestry-steps-through-the-original').
Refuses, naming the two notes, when some note has no edge to the note
above it, and, naming it, when the chain reaches a note twice, as an
ancestry through a cycle or back to a note's own fork partner does
\(`skg--linkstack-tree-malformation'), since no paste would take it.
Paste it with `skg-paste-link': links joined by those edges, as
\"[[id:A][a]] / [[id:B][b]] ~ [[id:C][c]]\".
The pushed tree records the graph when it was pushed; it is not
kept current."
  (interactive)
  (let (( tree (skg--ancestry-tree-at-point) ))
    (skg--linkstack-require-chain tree "push this ancestry")
    (push tree skg-linkstack)
    (message "pushed to stack: %s%s"
             (skg--linkstack-tree-prefix-for-prompt tree)
             (cadr (skg--linkstack-tree-leaf tree))) ))

(defun skg--ancestry-tree-at-point ()
  "The tree `skg-push-ancestry' pushes from the headline at point."
  (save-excursion
    (condition-case nil (org-back-to-heading t)
      (error (user-error "Not on a headline")))
    (let (( note (skg--ancestry-note-at-point) ))
      (unless note
        (user-error "No ID in metadata on this headline"))
      (let (( chain (list (cons note nil)) ))
        ;; CHAIN: (NOTE . EDGE) pairs, the root's first once complete;
        ;; each EDGE joins its NOTE to the note before it.
        (while (let (( found (skg--ancestry-nearest-note-above) ))
                 (when found
                   (setq chain (skg--ancestry-chain-up-to
                                chain (car found) (cdr found))) )))
        (skg--ancestry-tree-of-chain chain) ))))

(defun skg--ancestry-chain-up-to (chain above generation)
  "CHAIN extended up to ABOVE, the nearest note above its first note,
GENERATION levels up (`skg--ancestry-nearest-note-above'): the first
note gets the edge joining it to ABOVE, or, shown in place of a note,
the steps through that note (`skg--ancestry-steps-through-the-original');
then ABOVE, with no edge yet, comes first. Refuses, naming the two
notes, when nothing joins them."
  (let* (( below (caar chain) )
         ( through-the-original
           (skg--ancestry-steps-through-the-original below generation) )
         ( edge (or (car through-the-original)
                    (skg--ancestry-edge (nth 2 below) generation)) ))
    (unless edge
      (user-error "Cannot push this ancestry: no edge of the graph joins \"%s\" to \"%s\", the note above it in this view"
                  (cadr below) (cadr above)))
    (setcdr (car chain) edge)
    (cons (cons above nil)
          (if through-the-original
              (cons (cdr through-the-original) chain)
            chain)) ))

(defun skg--ancestry-steps-through-the-original (note generation)
  "For NOTE (as `skg--ancestry-note-at-point' gives it) shown in place
of a note N, the steps joining it to its viewparent through N:
\(EDGE . PAIR), EDGE the fork joining NOTE to N, read from its birth
fact (`(forks out)' where NOTE forks N, `(forks in)' where N forks
it), and PAIR (N . (contains in)), N joined to the viewparent, which
contains it: only content stands in another's place
\(docs/mirrors.org, \"Mirror substitution\"). N's title is not in the
buffer, so N is labelled with NOTE's, the title shown where N stands.
Nil when NOTE stands for itself, when the note above it, GENERATION
levels up, is not its viewparent, or when no one fork joins NOTE to
N (a mirror reaching N only through other mirrors has no birth fact)."
  (let* (( sexp (nth 2 note) )
         ( original (car (skg-sexp-cdr-at-path sexp '(skg inPlaceOf))) )
         ( fork-birth
           (cl-find-if (lambda (fact) (and (eq (car fact) 'forks)
                                           (null (nth 2 fact))))
                       (skg-sexp-cdr-at-path sexp '(skg view birth))) ))
    (when (and original fork-birth (eql generation 1))
      (cons (list 'forks (cadr fork-birth))
            (cons (list (format "%s" original) (cadr note) nil)
                  '(contains in)))) ))

(defun skg--ancestry-note-at-point ()
  "(ID TITLE METADATA-SEXP) of the headline at point, or nil if its
metadata names no node."
  (let (( sexp (skg--metadata-sexp-at-point-or-nil) ))
    (when (and sexp (skg--metadata-sexp-contains-id-p sexp))
      (list (skg--extract-id-from-metadata-sexp sexp)
            (caddr (skg-split-as-stars-metadata-title
                    (skg-get-current-headline-text)))
            sexp)) ))

(defun skg--ancestry-nearest-note-above ()
  "Move up from the headline at point to the nearest ancestor headline
that names a node, and return (NOTE . GENERATION): NOTE as
`skg--ancestry-note-at-point' gives it, GENERATION how many headline
levels up it is (folders and other headlines that name no node
count, as ancestor generations do in metadata). Nil at the top."
  (let (( generation 0 )
        ( note nil ))
    (while (and (not note) (org-up-heading-safe))
      (setq generation (1+ generation))
      (setq note (skg--ancestry-note-at-point)))
    (when note (cons note generation)) ))

(defun skg--ancestry-tree-of-chain (chain)
  "The linkstack tree (`skg--linkstack-tree') of CHAIN, a list of
\(NOTE . EDGE) pairs, the root's first."
  (let* (( pair (car chain) )
         ( note (car pair) ))
    (skg--linkstack-tree
     (car note) (cadr note) (cdr pair)
     (when (cdr chain)
       (list (skg--ancestry-tree-of-chain (cdr chain))))) ))

(defun skg--ancestry-edge (sexp generation)
  "The edge (RELATION SIDE...) that joins the headline whose metadata
is SEXP to its ancestor GENERATION levels up, read from its
`(view (birth ...) (rels ...))' (docs/api-and-formats.org, \"Stats
metadata\"); nil if none does. SIDE is \\='in where the ancestor
relates to the headline's note (it contains, forks, links to or hides
it) and \\='out where the note relates to the ancestor. A birth fact
for that GENERATION, the relation that put the note there, chooses the
relation; otherwise the first of `skg--ancestry-relations' whose
`(rels ...)' sides name GENERATION among their ancestors. Only forks
keeps both sides, a mutual fork; another relation holding both ways
keeps the side its birth fact names, else \\='in."
  (let* (( view (skg-sexp-cdr-at-path sexp '(skg view)) )
         ( born (cl-find-if (lambda (fact) (eql (nth 2 fact) generation))
                            (cdr (assq 'birth view))) )
         ( relation (or (car born)
                        (cl-find-if (lambda (relation)
                                      (skg--ancestry-sides
                                       view relation generation))
                                    skg--ancestry-relations)) )
         ( sides (and relation
                      (or (skg--ancestry-sides view relation generation)
                          (and born (list (cadr born))))) ))
    (when sides
      (cons relation
            (cond ((eq relation 'forks) sides)
                  (born (list (cadr born)))
                  (t (list (car sides))))) )))

(defun skg--ancestry-sides (view relation generation)
  "The sides, of \\='in and \\='out, of RELATION in VIEW's `(rels ...)'
that name GENERATION among their ancestors (`skg--rels-sides-naming')."
  (skg--rels-sides-naming (assq relation (cdr (assq 'rels view)))
                          generation))

(provide 'skg-push-ancestry)
