;;; test-skg-follow-dedup.el --- Covering what a followed-and-followers-folder member restates -*- lexical-binding: t; -*-

;; 'elisp/skg-follow-dedup.el': overlays say what a followed-and-followers-folder member
;; restates of its note, its title, its body or both; the text stays as
;; it is.

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'org)
(require 'skg-follow-dedup)
(require 'heralds-minor-mode)
(require 'skg-org-fold)
(require 'skg-redraw-whole-view)

(defconst test-skg-follow-dedup--buffer
  (concat
   "* (skg node (gnid F) (skgRepos (nodeRepo main))) Same words\n"
   "A long body\nthat its followers restate.\n"
   "** (skg followsFolder)\n"
   "*** (skg node (gnid G) (skgRepos (nodeRepo main)) contentInPart) Same words\n"
   "A long body\nthat its followers restate.\n\n"
   "*** (skg node (gnid K) (skgRepos (nodeRepo theirs)) contentInPart) Same words\n"
   "Their own body.\n"
   "*** (skg node (gnid L) (skgRepos (nodeRepo main)) contentInPart) Other words\n"
   "A long body\nthat its followers restate.\n"
   "*** (skg node (gnid M) (skgRepos (nodeRepo main)) contentInPart) More words\n"
   "** (skg node (gnid C) (skgRepos (nodeRepo main))) Same words\n"
   "A long body\nthat its followers restate.\n")
  "F, whose followed-and-followers folder holds G (its title and body), K (its title),
L (its body) and M (neither), and whose content C restates it outside
the folder.")

(defun test-skg-follow-dedup--shown (display)
  "The string a restatement overlay's DISPLAY draws when nothing folds
it: DISPLAY itself, or the string of a (when CONDITION . STRING) spec."
  (substring-no-properties (if (eq (car-safe display) 'when)
                               (cddr display)
                             display)))

(defun test-skg-follow-dedup--covers ()
  "Each restatement overlay, in buffer order, as (COVERED-TEXT . SHOWN)."
  (mapcar (lambda (ov)
            (cons (buffer-substring-no-properties (overlay-start ov)
                                                  (overlay-end ov))
                  (test-skg-follow-dedup--shown (overlay-get ov 'display))))
          (sort (seq-filter (lambda (ov) (overlay-get ov 'skg-follow-dedup))
                            (overlays-in (point-min) (point-max)))
                (lambda (a b) (< (overlay-start a) (overlay-start b))))))

(defmacro test-skg-follow-dedup--in-buffer (text &rest body)
  "Run BODY in a temporary buffer holding TEXT, its overlays drawn."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (skg-follow-dedup-refresh-buffer)
     ,@body))

(defun test-skg-follow-dedup--visible-text ()
  "The buffer's text as a window draws it, read as redisplay reads it:
where a `display' string begins, that string is drawn once and the
text under it skipped; else an invisible run is skipped whole (a
display string beginning inside it is not drawn), and drawn as
\"...\" when its invisibility has an ellipsis, as an Org fold's does.
A (when CONDITION . STRING) display spec is STRING where CONDITION,
evaluated with `position' bound, is non-nil, and nothing otherwise."
  (let ((pos (point-min))
        (out '()))
    (while (< pos (point-max))
      (let ((display (let ((spec (get-char-property pos 'display)))
                       (if (eq (car-safe spec) 'when)
                           (and (eval (cadr spec)
                                      `((position . ,pos) (object . nil)))
                                (cddr spec))
                         spec)))
            (invisible (invisible-p pos)))
        (cond ((stringp display)
               (push (substring-no-properties display) out)
               (setq pos (next-single-char-property-change pos 'display)))
              (invisible
               (unless (eq invisible t) (push "..." out))
               (setq pos (next-single-char-property-change pos 'invisible)))
              (t (push (buffer-substring-no-properties pos (1+ pos)) out)
                 (setq pos (1+ pos))))))
    (apply #'concat (nreverse out))))

(defconst test-skg-follow-dedup--folded-buffer
  (concat
   "* (skg node (gnid A)) a move would record a hide\n"
   "Up to now it has recorded none.\n"
   "** (skg followsFolder) Its mirrors are these.\n"
   "*** (skg node (gnid B) contentInPart) a move would record a hide\n"
   "Up to now it has recorded none.\n"
   "** (skg node (gnid X)) There might be multiple justifications.\n"
   "There might be several.\n"
   "*** (skg followsFolder) Its mirrors are these.\n"
   "**** (skg node (gnid C) contentInPart) Its own title\n"
   "There might be several.\n"
   "* (skg node (gnid Y)) a reason in a view\n")
  "A, whose followed-and-followers folder holds B (its title and body), and X, whose
followed-and-followers folder, the last thing under X, holds C (its body).")

(defconst test-skg-follow-dedup--drawn-lines
  '((A . "* (skg node (gnid A)) a move would record a hide")
    (A-body . "Up to now it has recorded none.")
    (F1 . "** (skg followsFolder) Its mirrors are these.")
    (B . "*** (skg node (gnid B) contentInPart) <b unchanged>")
    (X . "** (skg node (gnid X)) There might be multiple justifications.")
    (X-body . "There might be several.")
    (F2 . "*** (skg followsFolder) Its mirrors are these.")
    (C . "**** (skg node (gnid C) contentInPart) Its own title")
    (C-body . "<b's body unchanged>")
    (Y . "* (skg node (gnid Y)) a reason in a view"))
  "Each line of `test-skg-follow-dedup--folded-buffer' as a window draws
it, the overlays applied, by a short name. B's body is never drawn.")

(defun test-skg-follow-dedup--drawn (names)
  "The text a window draws holding the lines NAMES, from
`test-skg-follow-dedup--drawn-lines', one per line. A name ending in
\"...\", as A..., is that line followed by Org's ellipsis."
  (mapconcat
   (lambda (name)
     (let* ((name (symbol-name name))
            (ellipsis (string-suffix-p "..." name))
            (key (intern (string-remove-suffix "..." name))))
       (concat (or (alist-get key test-skg-follow-dedup--drawn-lines)
                   (error "No drawn line %s" key))
               (if ellipsis "..." ""))))
   names "\n"))

(defun test-skg-follow-dedup--drawn-now ()
  "The visible text of the buffer, its last newline dropped."
  (string-remove-suffix "\n" (test-skg-follow-dedup--visible-text)))

(defun test-skg-follow-dedup--goto (target)
  "Point to the start of the line holding TARGET."
  (goto-char (point-min))
  (search-forward target)
  (beginning-of-line))

(defun test-skg-follow-dedup--cycles (arg presses)
  "Press TAB (`org-cycle' with ARG) PRESSES times at point, as the
command loop would, one press after another; the drawn text after each."
  (let ((last-command nil)
        (drawn '()))
    (dotimes (_ presses)
      (let ((this-command 'org-cycle))
        (org-cycle arg))
      (setq last-command 'org-cycle)
      (push (test-skg-follow-dedup--drawn-now) drawn))
    (nreverse drawn)))

(defun test-skg-follow-dedup--with-atoms (atoms)
  "`test-skg-follow-dedup--folded-buffer' as the server would send it,
each (GNID . ATOM) of ATOMS put on that node's headline."
  (let ((text test-skg-follow-dedup--folded-buffer))
    (pcase-dolist (`(,gnid . ,atom) atoms)
      (setq text (replace-regexp-in-string
                  (regexp-quote (format "(skg node (gnid %s)" gnid))
                  (format "(skg %s node (gnid %s)" atom gnid)
                  text t t)))
    text))

(defmacro test-skg-follow-dedup--in-org (&rest body)
  "Run BODY in an Org buffer holding `test-skg-follow-dedup--folded-buffer',
its overlays drawn."
  (declare (indent 0))
  `(test-skg-follow-dedup--in-buffer test-skg-follow-dedup--folded-buffer
     (org-mode)
     ,@body))

(ert-deftest test-skg-follow-dedup-a-folded-folder-keeps-its-own-line ()
  "Fold a followed-and-followers folder whose member restates its note's title and body:
the folder's line still ends, and the next headline is drawn on its own
line. Unfolded, the member's line is followed by the next headline,
with no blank line between. A member restating the body alone, and a
member folded itself, end their lines too, with Org's ellipsis."
  (test-skg-follow-dedup--in-org
    (should (equal (test-skg-follow-dedup--drawn-now)
                   (test-skg-follow-dedup--drawn
                    '(A A-body F1 B X X-body F2 C C-body Y))))
    (dolist (member '("gnid B" "gnid C"))
      (test-skg-follow-dedup--goto member)
      (org-fold-hide-subtree))
    (should (equal (test-skg-follow-dedup--drawn-now)
                   (test-skg-follow-dedup--drawn
                    '(A A-body F1 B... X X-body F2 C... Y))))
    (goto-char (point-min))
    (while (search-forward "(skg followsFolder)" nil t)
      (org-fold-hide-subtree))
    (should (equal (test-skg-follow-dedup--drawn-now)
                   (test-skg-follow-dedup--drawn
                    '(A A-body F1... X X-body F2... Y))))))

(ert-deftest test-skg-follow-dedup-a-hidden-body-keeps-lines-apart ()
  "The body toggle (C-c v b), on the note above a followed-and-followers folder, on each
kind of member, and on a note after the folder, hides that body alone,
each headline on its own line, ending in Org's ellipsis where its body
is folded."
  (dolist (case '(("gnid A" A... F1 B X X-body F2 C C-body Y)
                  ("gnid B" A A-body F1 B... X X-body F2 C C-body Y)
                  ("gnid X" A A-body F1 B X... F2 C C-body Y)
                  ("gnid C" A A-body F1 B X X-body F2 C... Y)))
    (test-skg-follow-dedup--in-org
      (test-skg-follow-dedup--goto (car case))
      (skg-org-body-toggle)
      (should (equal (list (car case) (test-skg-follow-dedup--drawn-now))
                     (list (car case)
                           (test-skg-follow-dedup--drawn (cdr case))))))))

(ert-deftest test-skg-follow-dedup-the-org-cycles-keep-lines-apart ()
  "C-u TAB cycles the view through OVERVIEW, CONTENTS (every headline,
no body) and SHOW ALL; TAB cycles a headline through FOLDED, CHILDREN
and SUBTREE: on the note above a followed-and-followers folder, on the folder, and on a
note whose folder is the last thing under it. In each state each
headline is on its own line, ending in Org's ellipsis where its body
or children are folded."
  (let ((all '(A A-body F1 B X X-body F2 C C-body Y)))
    (test-skg-follow-dedup--in-org
      (should (equal (test-skg-follow-dedup--cycles '(4) 3)
                     (mapcar #'test-skg-follow-dedup--drawn
                             `((A... Y)
                               (A... F1 B... X... F2 C... Y)
                               ,all)))))
    (dolist (case `(("gnid A"
                     (A... Y)
                     (A A-body F1... X... Y)
                     ,all)
                    ("followsFolder) Its"
                     (A A-body F1... X X-body F2 C C-body Y)
                     (A A-body F1 B... X X-body F2 C C-body Y)
                     ,all)
                    ("gnid X"
                     (A A-body F1 B X... Y)
                     (A A-body F1 B X X-body F2... Y)
                     ,all)))
      (test-skg-follow-dedup--in-org
        (test-skg-follow-dedup--goto (car case))
        (should (equal (cons (car case) (test-skg-follow-dedup--cycles nil 3))
                       (cons (car case)
                             (mapcar #'test-skg-follow-dedup--drawn
                                     (cdr case)))))))))

(ert-deftest test-skg-follow-dedup-folds-from-the-server-keep-lines-apart ()
  "A view whose folds come from the server's atoms ('folded' on a
member folds its folder; 'bodyFolded' hides a body) draws each headline
on its own line, as the folds a user makes do, with Org's ellipsis
where a body or children are folded."
  (dolist (case '((((B . folded) (C . folded))
                   A A-body F1... X X-body F2... Y)
                  (((B . folded))
                   A A-body F1... X X-body F2 C C-body Y)
                  (((B . folded) (X . folded))
                   A... Y)
                  (((A . bodyFolded) (B . bodyFolded)
                    (X . bodyFolded) (C . bodyFolded))
                   A... F1 B... X... F2 C... Y)))
    (with-temp-buffer
      (org-mode)
      (skg-replace-buffer-with-new-content
       nil (test-skg-follow-dedup--with-atoms (car case)))
      (skg-follow-dedup-refresh-buffer)
      (should (equal (list (car case) (test-skg-follow-dedup--drawn-now))
                     (list (car case)
                           (test-skg-follow-dedup--drawn (cdr case))))))))

(ert-deftest test-skg-follow-dedup-every-kind-of-folded-member-shows-an-ellipsis ()
  "Each member whose body is folded ends its line in Org's ellipsis,
whatever its title shows: G (\"<b unchanged>\"), K (\"<b with a
different body>\") and L (\"<b's body unchanged>\"). Unfolded, G shows
none: the overlay, not a fold, hides its body, as its title says."
  (test-skg-follow-dedup--in-buffer test-skg-follow-dedup--buffer
    (org-mode)
    (should (string-match-p "^\\*\\*\\* .*<b unchanged>\n\\*\\*\\* "
                            (test-skg-follow-dedup--visible-text)))
    (dolist (member '("gnid G" "gnid K" "gnid L"))
      (test-skg-follow-dedup--goto member)
      (org-fold-hide-entry))
    (should (equal (test-skg-follow-dedup--drawn-now)
                   (concat
                    "* (skg node (gnid F) (skgRepos (nodeRepo main))) Same words\n"
                    "A long body\nthat its followers restate.\n"
                    "** (skg followsFolder)\n"
                    "*** (skg node (gnid G) (skgRepos (nodeRepo main)) contentInPart) <b unchanged>...\n"
                    "*** (skg node (gnid K) (skgRepos (nodeRepo theirs)) contentInPart) <b with a different body>...\n"
                    "*** (skg node (gnid L) (skgRepos (nodeRepo main)) contentInPart) Other words...\n"
                    "*** (skg node (gnid M) (skgRepos (nodeRepo main)) contentInPart) More words\n"
                    "** (skg node (gnid C) (skgRepos (nodeRepo main))) Same words\n"
                    "A long body\nthat its followers restate.")))))

(ert-deftest test-skg-follow-dedup-a-folded-member-whose-body-is-not-shown-shows-an-ellipsis ()
  "A member whose body the view omits, folded over its child, ends its
line, \"<b, body not shown>\", in Org's ellipsis."
  (test-skg-follow-dedup--in-buffer
      (concat "* (skg node (gnid F)) Same words\n"
              "** (skg followsFolder)\n"
              "*** (skg node (gnid G) writeProtected (view omittedBody)) Same words\n"
              "**** (skg node (gnid D)) G's child\n"
              "* (skg node (gnid Y)) Next\n")
    (org-mode)
    (test-skg-follow-dedup--goto "gnid G")
    (org-fold-hide-subtree)
    (should (equal (test-skg-follow-dedup--drawn-now)
                   (concat "* (skg node (gnid F)) Same words\n"
                           "** (skg followsFolder)\n"
                           "*** (skg node (gnid G) writeProtected (view omittedBody)) <b, body not shown>...\n"
                           "* (skg node (gnid Y)) Next")))))

(ert-deftest test-skg-follow-dedup-a-folded-member-with-children-shows-an-ellipsis ()
  "A member restating title and body, folded over its own child, shows
Org's ellipsis after \"<b unchanged>\", and the next headline on its
own line."
  (test-skg-follow-dedup--in-buffer
      (concat "* (skg node (gnid A)) Same words\n"
              "A body.\n"
              "** (skg followsFolder)\n"
              "*** (skg node (gnid B)) Same words\n"
              "A body.\n"
              "**** (skg node (gnid D)) B's child\n"
              "** (skg node (gnid X)) Next\n")
    (org-mode)
    (test-skg-follow-dedup--goto "gnid B")
    (org-fold-hide-subtree)
    (should (equal (test-skg-follow-dedup--drawn-now)
                   (concat "* (skg node (gnid A)) Same words\n"
                           "A body.\n"
                           "** (skg followsFolder)\n"
                           "*** (skg node (gnid B)) <b unchanged>...\n"
                           "** (skg node (gnid X)) Next")))))

(ert-deftest test-skg-follow-dedup-says-what-members-restate ()
  "G restates F's title and body: its title says so, and the lines
under it, up to K, are hidden, the newline ending its headline's line
hidden with them and the last one before K left. K restates the title alone, L the body
alone; M, and C outside the folder, restate nothing. The text is
unchanged."
  (test-skg-follow-dedup--in-buffer test-skg-follow-dedup--buffer
   (should (equal (test-skg-follow-dedup--covers)
                  '(("Same words" . "<b unchanged>")
                    ("\nA long body\nthat its followers restate.\n" . "")
                    ("Same words" . "<b with a different body>")
                    ("A long body\nthat its followers restate." . "<b's body unchanged>"))))
   (should (equal (buffer-string) test-skg-follow-dedup--buffer))
   (should (eq (get-text-property 0 'face
                                  (overlay-get (car (seq-filter
                                                     (lambda (ov)
                                                       (and (overlay-get ov 'skg-follow-dedup)
                                                            (stringp (overlay-get ov 'display))))
                                                     (overlays-in (point-min) (point-max))))
                                               'display))
               'heralds-message-face))))

(ert-deftest test-skg-follow-dedup-trailing-spaces ()
  "A title's trailing spaces count; a body's do not. The Neovim twin is
in tests/nvim/follow_dedup_spec.lua."
  (test-skg-follow-dedup--in-buffer
      (concat "* (skg node (gnid F)) Same words\n"
              "A long body\n"
              "** (skg followsFolder)\n"
              "*** (skg node (gnid G)) Same words   \n"
              "A long body  \n")
    (should (equal (test-skg-follow-dedup--covers)
                   '(("A long body" . "<b's body unchanged>"))))))

(ert-deftest test-skg-follow-dedup-empty-bodies-are-equal ()
  "A member and its note both without a body: the title says the
member is unchanged, and nothing is hidden."
  (test-skg-follow-dedup--in-buffer
      (concat "* (skg node (gnid F)) Same words\n"
              "** (skg followsFolder)\n"
              "*** (skg node (gnid G)) Same words\n")
    (should (equal (test-skg-follow-dedup--covers)
                   '(("Same words" . "<b unchanged>"))))))

(ert-deftest test-skg-follow-dedup-an-omitted-body-equals-none ()
  "A write-protected member whose body the view omits ('omittedBody')
draws none, which says nothing of its body: its title is said to be
the note's, and its body not shown, though the note has no body
either."
  (test-skg-follow-dedup--in-buffer
      (concat "* (skg node (gnid F)) Same words\n"
              "** (skg followsFolder)\n"
              "*** (skg node (gnid G) writeProtected (view omittedBody)) Same words\n")
    (should (equal (test-skg-follow-dedup--covers)
                   '(("Same words" . "<b, body not shown>"))))))

(ert-deftest test-skg-follow-dedup-toggles-per-buffer ()
  "The command takes the overlays away and puts them back."
  (test-skg-follow-dedup--in-buffer test-skg-follow-dedup--buffer
   (skg-toggle-follow-dedup-overlay)
   (should-not skg-follow-dedup-overlay)
   (should (null (test-skg-follow-dedup--covers)))
   (skg-toggle-follow-dedup-overlay)
   (should (= 4 (length (test-skg-follow-dedup--covers))))))

(ert-deftest test-skg-follow-dedup-an-edit-that-breaks-equality-uncovers ()
  "Edit G's title: G then restates F's body alone. Edit F's body: G
and L then restate nothing, and K still restates F's title."
  (test-skg-follow-dedup--in-buffer test-skg-follow-dedup--buffer
   (goto-char (point-min))
   (search-forward "(gnid G)")
   (end-of-line)
   (insert "!")
   (skg-follow-dedup-refresh-lines (list (point)))
   (should (equal (mapcar #'cdr (test-skg-follow-dedup--covers))
                  '("<b's body unchanged>" "<b with a different body>"
                    "<b's body unchanged>")))
   (goto-char (point-min))
   (forward-line 1)
   (end-of-line)
   (insert " More.")
   (skg-follow-dedup-refresh-lines (list (point)))
   (should (equal (mapcar #'cdr (test-skg-follow-dedup--covers))
                  '("<b with a different body>")))))

(ert-deftest test-skg-follow-dedup-a-whole-view-inserted-at-once-is-covered ()
  "A redraw of the whole view inserts it in one edit, whose change hook
reports its first and last lines. A followed-and-followers folder far from both, here
under a note that is not the view's root, is drawn too."
  (skg-test-install-herald-rules)
  (with-temp-buffer
    (org-mode)
    (heralds-minor-mode 1)
    (insert (concat
             "* (skg node (gnid R)) Root\n"
             (replace-regexp-in-string
              "^\\*" "**" test-skg-follow-dedup--buffer)
             "* (skg node (gnid Z)) Last\n"))
    (should (equal (mapcar #'cdr (test-skg-follow-dedup--covers))
                   '("<b unchanged>" "" "<b with a different body>"
                     "<b's body unchanged>")))))
