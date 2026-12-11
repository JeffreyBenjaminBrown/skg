;;; skg-id-search.el --- Find and visit the ID near point  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Find the ID at or near point and go to its node.
;;; 'skg-goto-most-focused' (C-c g RET, or C-c C-o in a view) visits
;;; the nearest ID on the line ('skg-nearest-id': a UUID, headline
;;; metadata, an [[id:..]] link or a .skg filename), or, with point on
;;; an Org link of another type, follows it if it is a file: or web
;;; link and refuses any other ('skg--follow-non-id-link'). It goes to
;;; the node where an open content view shows it nearest a root, and
;;; opens a view of it only when none shows it;
;;; 'skg-goto-least-focused' (C-c g l) goes to where one shows it
;;; farthest from a root; 'skg-goto-as-root' (C-c g r) goes to a view
;;; that has it as a root, opening one if none does. 'skg-goto-by-id'
;;; (C-c g i) visits a typed ID, as 'skg-goto-most-focused' would; with
;;; G for g ('skg-goto-most-focused-and-close-this',
;;; 'skg-goto-as-root-and-close-this',
;;; 'skg-goto-by-id-and-close-this') each also kills the buffer left
;;; behind, once the goto has sent a request, asking before the goto
;;; if that buffer has unsaved edits ('skg--goto-then-close'). In dired,
;;; 'skg-dired-goto' (C-c g RET) and 'skg-dired-goto-as-root'
;;; (C-c g r) visit the node of the .skg file on the line, and
;;; 'skg-dired-goto-and-close-this' (C-c G RET) and
;;; 'skg-dired-goto-as-root-and-close-this' (C-c G r) also
;;; kill the dired buffer. 'skg-next-id' and 'skg-prev-id' (C-c n i,
;;; C-c p i) hop between IDs; 'skg-goto-viewnode-id' (C-c g v) moves to
;;; the headline a message names by its viewnode ID. Requesting the
;;; view is 'skg-request-single-root-content-view.el's
;;; ('skg-request-single-root-content-view-from-id').
;;; An [[id:..]] link in any Org buffer, not only a view, goes to its
;;; node when Org itself does not know the ID
;;; ('skg--org-id-open-or-skg', around Org's 'org-id-open').
;;;
;;; Also here: 'skg-replace-links-with-labels', used by
;;; 'skg-search-make-link.el'. The linkstack, which pushes and pastes
;;; the IDs found here, is 'skg-linkstack.el's.
;;;
;;; todo ? speed : This could be more efficient.
;;; It re-reads the same text a few times.
;;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org-id)
(require 'skg-buffer)
(require 'skg-metadata)
(require 'skg-request-single-root-content-view)
(require 'skg-sexpr-search)
(require 'skg-state)

(defconst skg--link-label-regex
  "\\(?:.\\|\n[ \t]*[^ \t\n]\\)+?"
  "Regex matching the label of a link, up to the first \"]]\" after it.
A label may hold a single \"]\", as in [[id:X][[Claude] a title]]: Org
and the server read it so (`LINK_WITH_WRAPPED_LABEL_PATTERN' in
server/types/links.rs). It may wrap, each line break followed by a line
that is not blank.")

(defconst skg-link-regex
  (concat "\\[\\[id:[^]]+\\]\\[" skg--link-label-regex "\\]\\]")
  "Regex matching org-mode links of the form [[id:X][label]].")

(defconst skg--link-with-label-group-regex
  (concat "\\[\\[id:[^]]+\\]\\[\\(" skg--link-label-regex "\\)\\]\\]")
  "Like `skg-link-regex' but with the label captured as group 1.
Used by `skg-replace-links-with-labels' to replace each link with its label.")

(defconst skg--link-with-id-and-label-groups-regex
  (concat "\\[\\[id:\\([^]]+\\)\\]\\[\\(" skg--link-label-regex
          "\\)\\]\\]")
  "Like `skg-link-regex' but with the ID captured as group 1 and the
label as group 2.")

(defun skg-replace-links-with-labels (text)
  "Return TEXT with each [[id:X][LABEL]] replaced by LABEL.
Mirrors the Rust-side `replace_each_link_with_its_label'."
  (replace-regexp-in-string
   skg--link-with-label-group-regex "\\1" text))

(defun skg-visit-link ()
  "If point is on an org-mode link like [[id:THE_ID][label]],
request a single root content view from that ID.
If that ID is already a root of an open view,
switch to that view's buffer instead of opening a new one.
(The server figures that out.)
If point is not on a link, print a message and do nothing."
  (let* ( ( pos ( point ))
          ( line-start ( line-beginning-position ))
          ( line-end ( line-end-position ))
          ( link-regex skg--link-with-id-and-label-groups-regex )
          ( found-link nil ) ;; mutates
          ( link-gnid nil ))   ;; mutates
    (save-excursion
      ;; Search for links in the current line
      (goto-char line-start)
      (while ( and ( not found-link )
                   ( re-search-forward link-regex line-end t ))
        (let ( ( match-start ( match-beginning 0 ))
               ( match-end ( match-end 0 ))
               ( gnid ( match-string-no-properties 1 )) )
          (when ( and ;; Check if point is within this link
                  ( >= pos match-start )
                  ( <= pos match-end ))
            (setq found-link t)
            (setq link-gnid gnid )) )) )
    (if found-link
        (progn
          (message "Visiting node: %s" link-gnid)
          (skg-request-single-root-content-view-from-id link-gnid))
      (message "Point not on a link")) ))

(defun skg--id-at-point ()
  "Return (id . label) if point is on a UUID, metadata, link, or .skg filename.
Otherwise nil."
  (or (skg--point-on-uuid-v4-p)
      (skg--point-in-metadata-p)
      (skg--point-in-link-p)
      (skg--point-on-skg-filename-p)) )

(defun skg-nearest-id ()
  "Return (id . label) for the nearest ID on the current line, or nil,
or the symbol `ambiguous'.
In a buffer visiting a raw .skg file (`skg-file-minor-mode'), IDs are
the line's bare UUIDs and nearest means literally nearest:
point on an ID wins; a single-ID line needs no proximity; when every
ID sits on one side of point, the closest one; IDs on both sides are
`ambiguous' -- the caller should say so and visit nothing.
Elsewhere (content views, magit, search buffers) the prior behavior
stands: point on an ID, else the first ID after point on this line,
else the nearest one before it. Point is always restored."
  (if (bound-and-true-p skg-file-minor-mode)
      (skg--nearest-uuid-on-line-by-proximity)
    (let (( result (skg--id-at-point) ))
      (unless result
        (let (( start-pos (point) )
              ( current-line (line-number-at-pos) ))
          (save-excursion ;; Is there an ID after point on this line?
            (skg-next-id)
            (when (and (/= (point) start-pos)
                       (= (line-number-at-pos) current-line))
              (setq result (skg--id-at-point)) ))
          (unless result
            (save-excursion ;; There's definitely an ID before point.
              (skg-prev-id)
              (when (= (line-number-at-pos) current-line)
                (setq result (skg--id-at-point)) )) )) )
      result )))

(defun skg--uuid-occurrences-on-line ()
  "Return each v4 UUID on the current line as (ID START END), in order."
  (let (( case-fold-search t )
        ( line-start (line-beginning-position) )
        ( line-end (line-end-position) )
        ( occurrences nil ))
    (save-excursion
      (goto-char line-start)
      (while (re-search-forward skg--uuid-v4-regex line-end t)
        (push (list (match-string-no-properties 0)
                    (match-beginning 0)
                    (match-end 0))
              occurrences)))
    (nreverse occurrences)))

(defun skg--nearest-uuid-on-line-by-proximity ()
  "The `skg-nearest-id' rule for raw .skg files. Return (id . id),
nil (no ID on the line), or `ambiguous' (IDs on both sides of point)."
  (or (skg--id-at-point) ;; point directly on an ID always wins
      (let* ((occurrences (skg--uuid-occurrences-on-line))
             (pos (point))
             (left (cl-remove-if-not
                    (lambda (o) (<= (nth 2 o) pos)) occurrences))
             (right (cl-remove-if-not
                     (lambda (o) (>= (nth 1 o) pos)) occurrences))
             (id-of (lambda (o) (cons (nth 0 o) (nth 0 o)))))
        (cond
         ((null occurrences) nil)
         ((null (cdr occurrences)) ;; exactly one: proximity is moot
          (funcall id-of (car occurrences)))
         ((null right) ;; all left of point: the last is the closest
          (funcall id-of (car (last left))))
         ((null left) ;; all right of point: the first is the closest
          (funcall id-of (car right)))
         (t 'ambiguous)))))

(defun skg-goto-most-focused ()
  "Go to the node of the nearest ID on the current line, where an
open content view shows it nearest a root: the occurrence fewest
levels below a root, in any open content view (a line among a node's
containers does not count, and neither does a buffer of the diff
view). When no open content view shows the node, open a view of it,
in which the node itself is the raw root; recursive content may
still use mirror substitution. In a raw .skg file, IDs on both
sides of point are ambiguous: it says so and visits nothing.
When point is inside an Org bracket link whose type is not id, it
follows that link instead ('skg--follow-non-id-link'): a file: or
web link only; any other type it refuses.
Return non-nil exactly when it sent a request or opened a link."
  (interactive)
  (skg--goto 'most-focused))

(defun skg-goto-least-focused ()
  "Like `skg-goto-most-focused', but go to where an open content
view shows the node farthest from a root."
  (interactive)
  (skg--goto 'least-focused))

(defun skg-goto-as-root ()
  "Like `skg-goto-most-focused', but go to the node only where it
is a root of an open content view, and open a view of it when it is
a root of none, however many views show it elsewhere."
  (interactive)
  (skg--goto nil))

(defun skg--goto (reuse-occurrence)
  "What the three goto commands share: follow the non-id link at
point, or else go to the node of the nearest ID on the line, asking
the server to reuse REUSE-OCCURRENCE
('skg-request-single-root-content-view-from-id')."
  (let (( link (skg--non-id-bracket-link-at-point) ))
    (if link
        (skg--follow-non-id-link link)
      (skg--goto-nearest-id reuse-occurrence))))

(defun skg--non-id-bracket-link-at-point ()
  "The Org link at point, when point is between the [[ and ]] of a
bracket link whose type is not id, in an Org buffer; else nil."
  (when (derived-mode-p 'org-mode)
    (let (( context (save-match-data (org-element-context)) ))
      (when (and (eq (org-element-type context) 'link)
                 (eq (org-element-property :format context) 'bracket)
                 (not (equal (org-element-property :type context) "id"))
                 (< (point) (- (org-element-property :end context)
                               (org-element-property :post-blank context))))
        context))))

(defun skg--follow-non-id-link (link)
  "Follow LINK, an Org link element whose type is not id, and return
non-nil exactly when it opened something. A file: link (or a bare
path, which Org reads as one) is visited in Emacs with `find-file',
its :: search ignored, never through Org's opener, which can hand a
file to an outside program ('org-file-apps'). file+sys: and
file+emacs:, which Org also reads as file links, are refused. An http: or https: link
goes to `browse-url'. Any other type (shell:, elisp:, a heading or
fuzzy search, which Org may answer by creating a headline, a custom
type) is refused with a message: notes can come from other people's
skgrepos, so text in them must not run or edit anything."
  (let (( type (org-element-property :type link) ))
    (cond
     ((and (equal type "file")
           ;; file+sys: and file+emacs: parse as type file
           (null (org-element-property :application link)))
      (find-file (expand-file-name (org-element-property :path link)))
      t)
     ((member type '("http" "https"))
      (browse-url (org-element-property :raw-link link))
      t)
     (t (message "skg follows id:, file: and web links only.")
        nil))))

(defun skg--goto-nearest-id (reuse-occurrence)
  "The part of `skg--goto' that visits the nearest ID on the line.
Return non-nil exactly when it sent a request."
  (let (( result (skg-nearest-id) ))
    (cond
     ((eq result 'ambiguous)
      (message "Point sits between IDs; move onto (or nearer to) one.")
      nil)
     (result
      (let (( gnid (car result) ))
        (message "Visiting node: %s" gnid)
        (skg-request-single-root-content-view-from-id
         gnid nil nil nil nil reuse-occurrence)
        t))
     (t (message "No ID found on this line")
        nil) )))

(defun skg-goto-by-id (gnid &optional as-root)
  "Go to the node ID, prompting when called interactively, as
`skg-goto-most-focused' goes to the node of an ID at point (which is
usually more convenient); with AS-ROOT non-nil, as `skg-goto-as-root'
does.
A blank ID sends nothing. Return non-nil exactly when it sent a request."
  (interactive "sNode ID: ")
  (unless (string-blank-p gnid)
    (message "Visiting node: %s" gnid)
    (skg-request-single-root-content-view-from-id
     gnid nil nil nil nil (unless as-root 'most-focused))
    t))

;; Following an [[id:..]] link from any Org buffer

(defun skg--org-knows-id-p (id)
  "Whether Org can find ID itself: its ID database names a file for
it, or a heading of the current buffer has it as its ID property."
  (unless org-id-locations (org-id-locations-load))
  (or (and (hash-table-p org-id-locations)
           (gethash id org-id-locations))
      (and (derived-mode-p 'org-mode)
           (org-find-entry-with-id id))))

(defun skg--org-id-open-or-skg (open link &rest args)
  "Around `org-id-open' (OPEN, given LINK and ARGS): follow an
[[id:..]] link as Org does when Org knows the ID (`skg--org-knows-id-p'),
and otherwise, once `skg-client-init' has run, as a skg link: go to
the node, as `skg-goto-by-id' does. So an id: link to a skg node can
be followed (C-c C-o, or a click) from any Org buffer. A link's
\"::SEARCH\" suffix is ignored for a skg node."
  (let (( id (if (string-match "::" link)
                 (substring link 0 (match-beginning 0))
               link) ))
    (if (or (null skg-config-file-path)
            (skg--org-knows-id-p id))
        (apply open link args)
      (skg-goto-by-id id))))

(advice-add 'org-id-open :around #'skg--org-id-open-or-skg)

(defun skg-id-search-unload-function ()
  "Take `skg--org-id-open-or-skg' off `org-id-open' when this feature
is unloaded (as `skg-reload' does), so that no advice outlives its
function; return nil, so the rest of the unload proceeds."
  (advice-remove 'org-id-open #'skg--org-id-open-or-skg)
  nil)

(defun skg-goto-by-id-as-root (gnid)
  "Open a view rooted at the node ID, prompting when called
interactively, even where an open view shows it: only a view already
rooted at it is reused. As `skg-goto-as-root' is to
`skg-goto-most-focused', this is to `skg-goto-by-id'.
A blank ID sends nothing. Return non-nil exactly when it sent a request."
  (interactive "sNode ID: ")
  (skg-goto-by-id gnid t))

;; Find a headline by its viewnode ID

(defun skg--viewnode-id-headline-regex (viewnode-id)
  "Regex matching a headline whose metadata carries (vnid VIEWNODE-ID)."
  (concat "^\\*+ (skg .*(vnid " (regexp-quote viewnode-id) ")"))

(defun skg-goto-viewnode-id (viewnode-id)
  "Move point to the headline carrying VIEWNODE-ID, prompting for it.
A message names a headline by its viewnode ID, which the headline's
metadata carries as (vnid X). The search reads the buffer text, so it
finds the ID while heralds hide the metadata. Returns the headline's
position, or nil (with a message) when no headline carries the ID."
  (interactive "sViewnode ID: ")
  (let* (( viewnode-id (string-trim viewnode-id) )
         ( headline-start
           (save-excursion
             (goto-char (point-min))
             (when (re-search-forward
                    (skg--viewnode-id-headline-regex viewnode-id) nil t)
               (line-beginning-position)) )))
    (if (not headline-start)
        (progn (message "No headline here carries viewnode ID %s"
                        viewnode-id)
               nil)
      (push-mark)
      (goto-char headline-start)
      (when (derived-mode-p 'org-mode)
        (org-reveal)) ;; open the folds hiding it
      headline-start)))

(defun skg--goto-then-close (goto-fn)
  "Call GOTO-FN; when it returns non-nil (it sent a request), kill
the buffer it was called from, if that is still live. When that
buffer has unsaved edits, ask BEFORE the goto whether to close it, so
that no view arrives while the question waits (it would open in
another window); on no, the goto still runs and the buffer stays.
When the goto went nowhere, the buffer stays, and the goto's own
message says why. When it closed the buffer, the answer lands in the
window the buffer was in (`skg--goto-window'), even if another window
already shows the target: with the frame split, the goto changes one
window, not both. The commands whose names end in -and-close-this
use it."
  (let* (( buf (current-buffer) )
         ( window (selected-window) )
         ( close (skg--may-close-buffer-p buf) ))
    (setq skg--goto-window nil)
    (when (funcall goto-fn)
      (if close
          (progn (skg--kill-buffer-keeping-its-edits-if-refused buf)
                 (setq skg--goto-window window))
        (message "Kept %s: it has unsaved edits" (buffer-name buf))))))

(defun skg--may-close-buffer-p (buf)
  "Whether BUF may be closed: t when it has no unsaved edits worth
asking about, else the answer to a question. Only a view or a buffer
visiting a file has edits to lose; another buffer (dired with a mark,
say) can be modified with nothing to save, and is not asked about."
  (or (not (buffer-modified-p buf))
      (not (or (buffer-local-value 'skg-view-id buf)
               (buffer-file-name buf)))
      (yes-or-no-p
       (format "This %s has unsaved edits. Close it anyway? "
               (if (buffer-local-value 'skg-view-id buf)
                   "view" "buffer")))))

(defun skg--kill-buffer-keeping-its-edits-if-refused (buf)
  "Kill BUF if it is live, discarding its edits without a second
question. If the kill is refused (a `kill-buffer-query-functions'
entry, such as server.el's for a buffer with clients, says no), BUF
keeps its modified flag, so Emacs still offers to save it."
  (when (buffer-live-p buf)
    (let (( modified (buffer-modified-p buf) ))
      (with-current-buffer buf
        (set-buffer-modified-p nil)) ;; so a file's buffer asks no more
      (unless (kill-buffer buf)
        (with-current-buffer buf
          (set-buffer-modified-p modified))))))

(defun skg-goto-most-focused-and-close-this ()
  "Like `skg-goto-most-focused', but also kill the buffer it was
called from once the goto request has been issued (see
`skg--goto-then-close')."
  (interactive)
  (skg--goto-then-close #'skg-goto-most-focused))

(defun skg-goto-as-root-and-close-this ()
  "Like `skg-goto-as-root', but also kill the buffer it was called
from once the goto request has been issued (see
`skg--goto-then-close')."
  (interactive)
  (skg--goto-then-close #'skg-goto-as-root))

(defun skg-goto-by-id-and-close-this (gnid)
  "Like `skg-goto-by-id', but also kill the buffer it was called
from once the goto request has been issued (see `skg--goto-then-close')."
  (interactive "sNode ID: ")
  (skg--goto-then-close (lambda () (skg-goto-by-id gnid))))

(declare-function dired-get-filename "dired")

(defconst skg--skg-filename-regex "\\`\\([a-zA-Z0-9_-]+\\)\\.skg\\'"
  "A .skg file's name, ID.skg, as `skg--point-on-skg-filename-p'
reads one; group 1 is the ID.")

(defun skg-dired-goto (&optional as-root)
  "In dired, go to the node whose .skg file is on this line, wherever
point is on it, as `skg-goto-most-focused' goes to a node; with
AS-ROOT non-nil, as `skg-goto-as-root' does. On any other line, say
\"Not a .skg file\". Return non-nil exactly when it sent a request."
  (interactive)
  (let* (( file (dired-get-filename nil t) )
         ( name (and file (file-name-nondirectory file)) ))
    (if (and name (string-match skg--skg-filename-regex name))
        (skg-goto-by-id (match-string 1 name) as-root)
      (message "Not a .skg file")
      nil)))

(defun skg-dired-goto-as-root ()
  "Like `skg-dired-goto', but as `skg-goto-as-root' goes to a node."
  (interactive)
  (skg-dired-goto t))

(defun skg-dired-goto-and-close-this ()
  "Like `skg-dired-goto', but also kill the dired buffer once the
goto request has been issued (see `skg--goto-then-close')."
  (interactive)
  (skg--goto-then-close #'skg-dired-goto))

(defun skg-dired-goto-as-root-and-close-this ()
  "Like `skg-dired-goto-as-root', but also kill the dired buffer once
the goto request has been issued (see `skg--goto-then-close')."
  (interactive)
  (skg--goto-then-close #'skg-dired-goto-as-root))

(defun skg-next-id ()
  "Move point to the next ID occurrence.
An ID can appear in metadata like (skg node (gnid X) ...),
  in which case point moves to the opening paren of (skg ...),
or in a link like [[id:X][label]],
  in which case point moves to the opening bracket of [[id:..."
  (interactive)
  (let ( ( start-pos (point) )
         ( next-link nil )
         ( next-metadata nil ))
    (save-excursion ;; Find next link
      (forward-char 1)
      (when (re-search-forward skg-link-regex nil t)
        (setq next-link (match-beginning 0)) ))
    (save-excursion ;; Find next metadata
      (beginning-of-line)
      (cl-loop while (not (eobp))
               for md-pos = (skg--find-metadata-start-on-line)
               when (and md-pos (> md-pos start-pos))
               return (setq next-metadata md-pos)
               do (forward-line 1) ))
    (let (( candidates (delq nil (list next-link next-metadata)) ))
      (when candidates
        (goto-char (apply #'min candidates)) )) ))

(defun skg-prev-id ()
  "Move point to the previous ID occurrence.
An ID can appear in metadata like (skg node (gnid X) ...),
  in which case point moves to the opening paren of (skg ...),
or in a link like [[id:X][label]],
  in which case point moves to the opening bracket of [[id:..."
  (interactive)
  (let ( ( start-pos (point) )
         ( prev-link nil )
         ( prev-metadata nil ))
    (save-excursion ;; Find previous link
      (backward-char 1)
      (when (re-search-backward skg-link-regex nil t)
        (setq prev-link (match-beginning 0)) ))
    (save-excursion ;; Find previous metadata
      (beginning-of-line)
      (cl-loop for md-pos = (skg--find-metadata-start-on-line)
               when (and md-pos (< md-pos start-pos))
               return (setq prev-metadata md-pos)
               while (zerop (forward-line -1)) ))
    (let (( candidates (delq nil (list prev-link prev-metadata)) ))
      (when candidates
        (goto-char (apply #'max candidates)) )) ))

(defun skg--find-metadata-start-on-line ()
  "If current line has metadata with id, return position of its opening paren.
Otherwise return nil."
  ;; todo ? speed : Is verifying that it has an ID over-cautious?
  (let (( metadata (skg--metadata-on-line) ))
    (when (and metadata
               (skg--metadata-sexp-contains-id-p (nth 2 metadata)) )
      (nth 0 metadata) )))

(defun skg--point-in-metadata-p ()
  "If point is within metadata, return (id . title). Otherwise nil."
  (let* (( pos (point) )
         ( metadata (skg--metadata-on-line) )
         ( skg-start (nth 0 metadata) )
         ( skg-end (nth 1 metadata) )
         ( sexp (nth 2 metadata) ))
    (when (and metadata
               (>= pos skg-start)
               (< pos skg-end)
               (skg--metadata-sexp-contains-id-p sexp) )
      (cons (skg--extract-id-from-metadata-sexp sexp)
            (string-trim
             (buffer-substring-no-properties
              skg-end (line-end-position) )) )) ))

(defun skg--metadata-sexp-contains-id-p
    (sexp)
  "Return t if SEXP is an occurrence's or a ghost's carrying
an id: (skg node (gnid ...) ...) or (skg ghost (gnid ...) ...)."
  (or (skg-sexp-subtree-p sexp '(skg node (gnid)))
      (skg-sexp-subtree-p sexp '(skg ghost (gnid)))))

(defun skg--extract-id-from-metadata-sexp
    (sexp)
  "Extract the id value from SEXP, an occurrence's
\(skg node (gnid X) ...) or a ghost's (skg ghost (gnid X) ...).
Returns the id as a string, or nil."
  (let ((val (and (skg--metadata-sexp-contains-id-p sexp)
                  (car (skg-sexp-cdr-at-path sexp '(skg gnid))))))
    (when val (format "%s" val))))

(defun skg--extract-repo-from-metadata-sexp (sexp)
  "Extract the repo value from SEXP, an occurrence's
\(skg node (skgRepos (nodeRepo X)) ...) or a ghost's
\(skg ghost (skgRepos (nodeRepo X)) ...). Returns the repo as a
string, or nil."
  (let ((val (car (skg-sexp-cdr-at-path sexp '(skg skgRepos nodeRepo)))))
    (when val (format "%s" val))))

(defun skg--point-in-link-p ()
  "If point is within a link, return (id . label). Otherwise nil."
  (let ( ( pos (point) )
         ( line-start (line-beginning-position) )
         ( line-end (line-end-position) )
         ( link-regex skg--link-with-id-and-label-groups-regex )
         ( result nil ))
    (save-excursion
      (goto-char line-start)
      (while (and (not result)
                  (re-search-forward link-regex line-end t) )
        (when (and (>= pos (match-beginning 0))
                   (< pos (match-end 0)) )
          (setq result (cons (match-string 1)
                             (match-string 2) )) )) )
    result ))

(defconst skg--uuid-v4-regex
  "[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4[0-9a-f]\\{3\\}-[89ab][0-9a-f]\\{3\\}-[0-9a-f]\\{12\\}"
  "Regex matching a UUID v4 (lowercase hex).")

(defun skg--point-on-uuid-v4-p ()
  "If point is on a UUID v4 string, return (uuid . uuid). Otherwise nil."
  (let (( case-fold-search t )
        ( line-start (line-beginning-position) )
        ( line-end (line-end-position) )
        ( pos (point) )
        ( result nil ))
    (save-excursion
      (goto-char line-start)
      (while (and (not result)
                  (re-search-forward skg--uuid-v4-regex line-end t) )
        (when (and (>= pos (match-beginning 0))
                   (<= pos (match-end 0)) )
          (setq result (cons (match-string-no-properties 0)
                             (match-string-no-properties 0) )) )) )
    result ))

(defun skg--point-on-skg-filename-p ()
  "If point is on a .skg filename, return (basename . filename).
The basename (filename without .skg extension) is the ID.
A .skg filename is a word-boundary-delimited string ending in .skg,
e.g. \"557a869b-02ba-4c59-a5d3-5fb469a12353.skg\" or \"a.skg\"."
  (let (( line-start (line-beginning-position) )
        ( line-end (line-end-position) )
        ( pos (point) )
        ;; Match valid ID characters (alphanum, dash, underscore) ending in .skg
        ( skg-file-regex "\\([a-zA-Z0-9_-]+\\)\\.skg\\b" )
        ( result nil ))
    (save-excursion
      (goto-char line-start)
      (while (and (not result)
                  (re-search-forward skg-file-regex line-end t) )
        (when (and (>= pos (match-beginning 0))
                   (<= pos (match-end 0)) )
          (setq result (cons (match-string-no-properties 1)
                             (match-string-no-properties 0) )) )) )
    result ))

(provide 'skg-id-search)
