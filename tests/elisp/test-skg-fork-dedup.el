;;; test-skg-fork-dedup.el --- Covering what a forks-folder member restates -*- lexical-binding: t; -*-

;; 'elisp/skg-fork-dedup.el': overlays say what a forks-folder member
;; restates of its note, its title, its body or both; the text stays as
;; it is.

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'org)
(require 'skg-fork-dedup)
(require 'heralds-minor-mode)

(defconst test-skg-fork-dedup--buffer
  (concat
   "* (skg node (gnid F) (skgRepos (nodeRepo main))) Same words\n"
   "A long body\nthat its forks restate.\n"
   "** (skg forksFolder)\n"
   "*** (skg node (gnid G) (skgRepos (nodeRepo main)) contentInPart) Same words\n"
   "A long body\nthat its forks restate.\n\n"
   "*** (skg node (gnid K) (skgRepos (nodeRepo theirs)) contentInPart) Same words\n"
   "Their own body.\n"
   "*** (skg node (gnid L) (skgRepos (nodeRepo main)) contentInPart) Other words\n"
   "A long body\nthat its forks restate.\n"
   "*** (skg node (gnid M) (skgRepos (nodeRepo main)) contentInPart) More words\n"
   "** (skg node (gnid C) (skgRepos (nodeRepo main))) Same words\n"
   "A long body\nthat its forks restate.\n")
  "F, whose forks folder holds G (its title and body), K (its title),
L (its body) and M (neither), and whose content C restates it outside
the folder.")

(defun test-skg-fork-dedup--covers ()
  "Each restatement overlay, in buffer order, as (COVERED-TEXT . SHOWN)."
  (mapcar (lambda (ov)
            (cons (buffer-substring-no-properties (overlay-start ov)
                                                  (overlay-end ov))
                  (substring-no-properties (overlay-get ov 'display))))
          (sort (seq-filter (lambda (ov) (overlay-get ov 'skg-fork-dedup))
                            (overlays-in (point-min) (point-max)))
                (lambda (a b) (< (overlay-start a) (overlay-start b))))))

(defmacro test-skg-fork-dedup--in-buffer (text &rest body)
  "Run BODY in a temporary buffer holding TEXT, its overlays drawn."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (skg-fork-dedup-refresh-buffer)
     ,@body))

(defun test-skg-fork-dedup--visible-text ()
  "The buffer's text as a window draws it, read as redisplay reads it:
where a `display' string begins, that string is drawn once and the
text under it skipped; else an invisible run is skipped whole (a
display string beginning inside it is not drawn), and drawn as
\"...\" when its invisibility has an ellipsis, as an Org fold's does."
  (let ((pos (point-min))
        (out '()))
    (while (< pos (point-max))
      (let ((display (get-char-property pos 'display))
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

(defconst test-skg-fork-dedup--folded-buffer
  (concat
   "* (skg node (gnid A)) a move would record a hide\n"
   "Up to now it has recorded none.\n"
   "** (skg forksFolder) Its mirrors are these.\n"
   "*** (skg node (gnid B) contentInPart) a move would record a hide\n"
   "Up to now it has recorded none.\n"
   "** (skg node (gnid X)) There might be multiple justifications.\n"
   "There might be several.\n"
   "*** (skg forksFolder) Its mirrors are these.\n"
   "**** (skg node (gnid C) contentInPart) Its own title\n"
   "There might be several.\n"
   "* (skg node (gnid Y)) a reason in a view\n")
  "A, whose forks folder holds B (its title and body), and X, whose
forks folder, the last thing under X, holds C (its body).")

(ert-deftest test-skg-fork-dedup-a-folded-folder-keeps-its-own-line ()
  "Fold a forks folder whose member restates its note's title and body:
the folder's line still ends, and the next headline is drawn on its own
line. Unfolded, the member's line is followed by the next headline,
with no blank line between. A member restating the body alone, and a
member folded itself, end their lines too."
  (test-skg-fork-dedup--in-buffer test-skg-fork-dedup--folded-buffer
    (org-mode)
    (should (equal (test-skg-fork-dedup--visible-text)
                   (concat
                    "* (skg node (gnid A)) a move would record a hide\n"
                    "Up to now it has recorded none.\n"
                    "** (skg forksFolder) Its mirrors are these.\n"
                    "*** (skg node (gnid B) contentInPart) <b unchanged>\n"
                    "** (skg node (gnid X)) There might be multiple justifications.\n"
                    "There might be several.\n"
                    "*** (skg forksFolder) Its mirrors are these.\n"
                    "**** (skg node (gnid C) contentInPart) Its own title\n"
                    "<b's body unchanged>\n"
                    "* (skg node (gnid Y)) a reason in a view\n")))
    (goto-char (point-min))
    (while (search-forward "(skg node (gnid " nil t)
      (when (member (char-after) '(?B ?C))
        (org-fold-hide-subtree)))
    (should (equal (test-skg-fork-dedup--visible-text)
                   (concat
                    "* (skg node (gnid A)) a move would record a hide\n"
                    "Up to now it has recorded none.\n"
                    "** (skg forksFolder) Its mirrors are these.\n"
                    "*** (skg node (gnid B) contentInPart) <b unchanged>\n"
                    "** (skg node (gnid X)) There might be multiple justifications.\n"
                    "There might be several.\n"
                    "*** (skg forksFolder) Its mirrors are these.\n"
                    "**** (skg node (gnid C) contentInPart) Its own title...\n"
                    "* (skg node (gnid Y)) a reason in a view\n")))
    (goto-char (point-min))
    (while (search-forward "(skg forksFolder)" nil t)
      (org-fold-hide-subtree))
    (should (equal (test-skg-fork-dedup--visible-text)
                   (concat
                    "* (skg node (gnid A)) a move would record a hide\n"
                    "Up to now it has recorded none.\n"
                    "** (skg forksFolder) Its mirrors are these....\n"
                    "** (skg node (gnid X)) There might be multiple justifications.\n"
                    "There might be several.\n"
                    "*** (skg forksFolder) Its mirrors are these....\n"
                    "* (skg node (gnid Y)) a reason in a view\n")))))

(ert-deftest test-skg-fork-dedup-says-what-members-restate ()
  "G restates F's title and body: its title says so, and the lines
under it, up to K, are hidden, the newline ending its headline's line
hidden with them and the last one before K left. K restates the title alone, L the body
alone; M, and C outside the folder, restate nothing. The text is
unchanged."
  (test-skg-fork-dedup--in-buffer test-skg-fork-dedup--buffer
   (should (equal (test-skg-fork-dedup--covers)
                  '(("Same words" . "<b unchanged>")
                    ("\nA long body\nthat its forks restate.\n" . "")
                    ("Same words" . "<b with a different body>")
                    ("A long body\nthat its forks restate." . "<b's body unchanged>"))))
   (should (equal (buffer-string) test-skg-fork-dedup--buffer))
   (should (eq (get-text-property 0 'face
                                  (overlay-get (car (seq-filter
                                                     (lambda (ov)
                                                       (and (overlay-get ov 'skg-fork-dedup)
                                                            (not (string-empty-p
                                                                  (overlay-get ov 'display)))))
                                                     (overlays-in (point-min) (point-max))))
                                               'display))
               'heralds-message-face))))

(ert-deftest test-skg-fork-dedup-empty-bodies-are-equal ()
  "A member and its note both without a body: the title says the
member is unchanged, and nothing is hidden."
  (test-skg-fork-dedup--in-buffer
      (concat "* (skg node (gnid F)) Same words\n"
              "** (skg forksFolder)\n"
              "*** (skg node (gnid G)) Same words\n")
    (should (equal (test-skg-fork-dedup--covers)
                   '(("Same words" . "<b unchanged>"))))))

(ert-deftest test-skg-fork-dedup-an-omitted-body-equals-none ()
  "A write-protected member whose body the view omits ('omittedBody')
draws none, which says nothing of its body: its title is said to be
the note's, and its body not shown, though the note has no body
either."
  (test-skg-fork-dedup--in-buffer
      (concat "* (skg node (gnid F)) Same words\n"
              "** (skg forksFolder)\n"
              "*** (skg node (gnid G) writeProtected (view omittedBody)) Same words\n")
    (should (equal (test-skg-fork-dedup--covers)
                   '(("Same words" . "<b, body not shown>"))))))

(ert-deftest test-skg-fork-dedup-toggles-per-buffer ()
  "The command takes the overlays away and puts them back."
  (test-skg-fork-dedup--in-buffer test-skg-fork-dedup--buffer
   (skg-toggle-fork-dedup-overlay)
   (should-not skg-fork-dedup-overlay)
   (should (null (test-skg-fork-dedup--covers)))
   (skg-toggle-fork-dedup-overlay)
   (should (= 4 (length (test-skg-fork-dedup--covers))))))

(ert-deftest test-skg-fork-dedup-an-edit-that-breaks-equality-uncovers ()
  "Edit G's title: G then restates F's body alone. Edit F's body: G
and L then restate nothing, and K still restates F's title."
  (test-skg-fork-dedup--in-buffer test-skg-fork-dedup--buffer
   (goto-char (point-min))
   (search-forward "(gnid G)")
   (end-of-line)
   (insert "!")
   (skg-fork-dedup-refresh-lines (list (point)))
   (should (equal (mapcar #'cdr (test-skg-fork-dedup--covers))
                  '("<b's body unchanged>" "<b with a different body>"
                    "<b's body unchanged>")))
   (goto-char (point-min))
   (forward-line 1)
   (end-of-line)
   (insert " More.")
   (skg-fork-dedup-refresh-lines (list (point)))
   (should (equal (mapcar #'cdr (test-skg-fork-dedup--covers))
                  '("<b with a different body>")))))

(ert-deftest test-skg-fork-dedup-a-whole-view-inserted-at-once-is-covered ()
  "A redraw of the whole view inserts it in one edit, whose change hook
reports its first and last lines. A forks folder far from both, here
under a note that is not the view's root, is drawn too."
  (skg-test-install-herald-rules)
  (with-temp-buffer
    (org-mode)
    (heralds-minor-mode 1)
    (insert (concat
             "* (skg node (gnid R)) Root\n"
             (replace-regexp-in-string
              "^\\*" "**" test-skg-fork-dedup--buffer)
             "* (skg node (gnid Z)) Last\n"))
    (should (equal (mapcar #'cdr (test-skg-fork-dedup--covers))
                   '("<b unchanged>" "" "<b with a different body>"
                     "<b's body unchanged>")))))
