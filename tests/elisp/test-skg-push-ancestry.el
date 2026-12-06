;;; test-skg-push-ancestry.el --- Tests for pushing an ancestry to the linkstack -*- lexical-binding: t; -*-

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'skg-push-ancestry)

(defconst test-skg-push-ancestry-buffer
  (concat
   "* (skg node (gnid a)) a\n"
   "** (skg node (gnid b) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) b\n"
   "*** (skg followsFolder)\n"
   "**** (skg node (gnid c) (view (rels (follows (in 1 (ancestors 2)))) (birth (follows in 2)))) c\n"
   "***** (skg node (gnid d) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) d\n")
  "Jeff's example: a contains b, whose followed-and-followers folder holds c, which b
follows; c contains d.")

(defconst test-skg-push-ancestry-tree
  '("a" "a" nil (("b" "b" (contains in) (("c" "c" (follows in)))))))

(defun test-skg-push-ancestry--from (buffer-text search)
  "Push the ancestry of the headline of BUFFER-TEXT holding SEARCH."
  (with-temp-buffer
    (org-mode)
    (insert buffer-text)
    (goto-char (point-min))
    (search-forward search)
    (skg-push-ancestry)))

(ert-deftest test-skg-push-ancestry-of-jeffs-example ()
  "Pushing from c pushes a / b ~ c, the followed-and-followers folder skipped."
  (let (( skg-linkstack '(("old" "old")) ))
    (test-skg-push-ancestry--from test-skg-push-ancestry-buffer "gnid c")
    (should (equal skg-linkstack
                   (list test-skg-push-ancestry-tree '("old" "old"))))))

(ert-deftest test-skg-push-ancestry-from-a-root-pushes-one-note ()
  (let (( skg-linkstack nil ))
    (test-skg-push-ancestry--from test-skg-push-ancestry-buffer "gnid a")
    (should (equal skg-linkstack '(("a" "a"))))))

(ert-deftest test-skg-push-ancestry-refuses-a-step-no-edge-joins ()
  "A note no edge joins to the note above it (an indirect mirror, here)
refuses the push, naming both notes, and pushes nothing."
  (let (( skg-linkstack nil ))
    (let (( err (should-error
                 (test-skg-push-ancestry--from
                  (concat "* (skg node (gnid a)) a\n"
                          "** (skg followsFolder)\n"
                          "*** (skg node (gnid m) (view (rels (follows (in 1))))) m\n")
                  "gnid m")
                 :type 'user-error) ))
      (should (string-match-p "\"m\" to \"a\"" (cadr err))))
    (should (null skg-linkstack))))

(defconst test-skg-push-ancestry-mirror-buffer
  (concat
   "* (skg node (gnid r)) r\n"
   "** (skg node (gnid p) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) p\n"
   "*** (skg node (gnid n2) (inPlaceOf n) (view (rels (follows (out 1))) (birth (follows out)))) n's follower\n"
   "**** (skg node (gnid c) (view (rels (contains (in 1 (ancestors 1)))) (birth (contains in 1)))) c\n"
   "*** (skg node (gnid s) (inPlaceOf t) (view (rels (follows (out 1))))) a sibling of t\n")
  "r contains p, which contains n. n2, which follows n, is shown in n's
place, and contains c. s, shown in place of t, is a mirror of t
joined to it only through other mirrors: it has no birth fact.")

(ert-deftest test-skg-push-ancestry-through-a-mirror-shown-in-place ()
  "No edge joins n2 to p, but p contains n, which n2 follows: from c
the chain runs r / p / n ~ n2 / c, n labelled with the title shown
in its place, and pastes as r / p / n ~/ c. From n2 it ends at n2."
  (let (( skg-linkstack nil ))
    (test-skg-push-ancestry--from test-skg-push-ancestry-mirror-buffer
                                  "gnid c")
    (test-skg-push-ancestry--from test-skg-push-ancestry-mirror-buffer
                                  "gnid n2")
    (should (equal skg-linkstack
                   '(("r" "r" nil
                      (("p" "p" (contains in)
                        (("n" "n's follower" (contains in)
                          (("n2" "n's follower" (follows out))))))))
                     ("r" "r" nil
                      (("p" "p" (contains in)
                        (("n" "n's follower" (contains in)
                          (("n2" "n's follower" (follows out)
                            (("c" "c" (contains in)))))))))))))
    (should (equal (skg--linkstack-tree-text (cadr skg-linkstack) "c")
                   (concat "[[id:r][r]] / [[id:p][p]] / [[id:n][n's follower]]"
                           " ~/ [[id:c][c]]")))
    (should (equal (skg--linkstack-tree-text (car skg-linkstack) "n2")
                   (concat "[[id:r][r]] / [[id:p][p]] / [[id:n][n's follower]]"
                           " ~ [[id:n2][n2]]")))))

(ert-deftest test-skg-linkstack-paste-never-nests-a-link ()
  "A title that links elsewhere is pasted with each of its links
replaced by its label: Org cannot read a link inside another's label."
  (let ((tree (skg--linkstack-tree
               "m" "Markets can aim [[id:s][selfishness]] toward efficiency.")))
    (should (equal (skg--linkstack-tree-text
                    tree "Markets can aim [[id:s][selfishness]] toward efficiency.")
                   "[[id:m][Markets can aim selfishness toward efficiency.]]"))))

(ert-deftest test-skg-push-ancestry-refuses-a-chain-reaching-a-note-twice ()
  "An ancestry through a cycle reaches a note twice: it is no line, so
the push is refused, naming the note, and pushes nothing."
  (let (( skg-linkstack '(("old" "old")) ))
    (let (( err (should-error
                 (test-skg-push-ancestry--from
                  (concat "* (skg node (gnid a)) a\n"
                          "** (skg node (gnid b) (view (rels (contains (in 1 (ancestors 1)))))) b\n"
                          "*** (skg node (gnid a) (view (rels (contains (in 1 (ancestors 1)))))) a again\n")
                  "a again")
                 :type 'user-error) ))
      (should (equal (cadr err)
                     "Cannot push this ancestry: it is not a line: it reaches a (\"a again\") twice")))
    (should (equal skg-linkstack '(("old" "old"))))))

(ert-deftest test-skg-push-ancestry-refuses-a-mirror-no-one-follow-joins ()
  "s stands in t's place, but no one follower joins them, nor any edge s
to p: the push is refused, naming both."
  (let (( skg-linkstack nil ))
    (let (( err (should-error
                 (test-skg-push-ancestry--from
                  test-skg-push-ancestry-mirror-buffer "gnid s")
                 :type 'user-error) ))
      (should (string-match-p "\"a sibling of t\" to \"p\"" (cadr err))))
    (should (null skg-linkstack))))

(ert-deftest test-skg-push-ancestry-refuses-a-folder ()
  (let (( skg-linkstack nil ))
    (should-error (test-skg-push-ancestry--from test-skg-push-ancestry-buffer
                                                "followsFolder")
                  :type 'user-error)
    (should (null skg-linkstack))))

(ert-deftest test-skg-ancestry-edge-each-kind-and-direction ()
  "Each relation, each way, read from the sides' ancestors."
  (dolist (case '( ((contains (in 1 (ancestors 1)))  1 (contains in))
                   ((contains (out 1 (ancestors 2))) 2 (contains out))
                   ((linksTo (in 3 (ancestors 1) (substantive 1 (ancestors 1)))) 1 (linksTo in))
                   ((linksTo (out 1 (ancestors 2))) 2 (linksTo out))
                   ((follows (in 1 (ancestors 2)))     2 (follows in))
                   ((follows (out 1 (ancestors 2)))    2 (follows out))
                   ((follows (in 1 (ancestors 2)) (out 1 (ancestors 2))) 2 (follows in out))
                   ((hides (in 1 (ancestors 3)))     3 (hides in))
                   ((hides (out 1 (ancestors 2)))    2 (hides out))
                   ((contains (in 1 (ancestors 4)))  2 nil) ))
    (should (equal (skg--ancestry-edge
                    `(skg node (gnid x) (view (rels ,(car case))))
                    (nth 1 case))
                   (nth 2 case)))))

(ert-deftest test-skg-ancestry-edge-prefers-the-birth-fact ()
  "A member of a hidden-in-follow-partner folder: the partner two up
contains it, the note four up hides it; at generation 2 the birth
fact chooses contains over the relation order."
  (let (( sexp '(skg node (gnid x)
                     (view (rels (contains (in 1 (ancestors 2)))
                                 (hides (in 1 (ancestors 4))))
                           (birth (hides in 4) (contains in 2)))) ))
    (should (equal (skg--ancestry-edge sexp 2) '(contains in)))
    (should (equal (skg--ancestry-edge sexp 4) '(hides in))))
  (should (equal (skg--ancestry-edge
                  '(skg node (gnid x)
                        (view (rels (contains (in 1 (ancestors 1)))
                                    (linksTo (in 1 (ancestors 1))))
                              (birth (linksTo in 1))))
                  1)
                 '(linksTo in))))

(ert-deftest test-skg-linkstack-edge-text-and-metadata ()
  "Each edge's text in a paste, and the ordinary metadata the stack
buffer writes for it, which reads back as the same edge and which
heralds draw as the edge's herald."
  (skg-test-install-herald-rules)
  (dolist (case '( ((contains in)     "/"            "aC")
                   ((contains out)    "\\"           "Ca")
                   ((linksTo in)      "->"           "aL")
                   ((linksTo out)     "<-"           "La")
                   ((follows in)        "~"            "aK")
                   ((follows out)       "~"            "Ka")
                   ((follows in out)    "~"            "aKa")
                   ((hides in)        "hides"        "aH")
                   ((hides out)       "is hidden by" "Ha") ))
    (let* (( text (skg--linkstack-element-metadata "x" (car case)) )
           ( sexp (car (read-from-string text)) ))
      (should (equal (skg--linkstack-edge-text (car case)) (nth 1 case)))
      (should (equal (skg--linkstack-relations-naming sexp 1) (list (car case))))
      (should (equal (skg--node-id sexp) "x"))
      (should (skg--node-write-protected-p sexp))
      (should (string-match-p (regexp-quote (nth 2 case))
                              (substring-no-properties
                               (heralds-from-metadata text)))))))

(ert-deftest test-skg-linkstack-tree-text-is-a-chain-of-links ()
  (should (equal (skg--linkstack-tree-text test-skg-push-ancestry-tree "c, edited")
                 "[[id:a][a]] / [[id:b][b]] ~ [[id:c][c, edited]]"))
  (should (equal (skg--linkstack-tree-text '("x" "x") "y")
                 "[[id:x][y]]"))
  (should (equal (skg--linkstack-tree-prefix-for-prompt test-skg-push-ancestry-tree)
                 "a / b ~ ")))

(ert-deftest test-skg-paste-and-pop-link-of-a-chain ()
  "Pasting a chain asks only the leaf's label, starting from its own;
popping removes the tree pasted. ID and node pastes use the leaf."
  (let (( skg-linkstack (list test-skg-push-ancestry-tree '("x" "x")) )
        ( asked nil ))
    (cl-letf (((symbol-function 'read-string)
               (lambda (prompt initial &rest _)
                 (push (list prompt initial) asked)
                 "c2")))
      (with-temp-buffer
        (skg-paste-link)
        (should (equal (buffer-string)
                       "[[id:a][a]] / [[id:b][b]] ~ [[id:c][c2]]"))
        (should (equal asked
                       '(("Link label (1/2; S-left/right: another tree): a / b ~ " "c"))))
        (should (= (length skg-linkstack) 2))
        (erase-buffer)
        (skg-pop-link)
        (should (equal skg-linkstack '(("x" "x"))))))
    (with-temp-buffer
      (let (( skg-linkstack (list test-skg-push-ancestry-tree) ))
        (skg-paste-id)
        (should (equal (buffer-string) "c"))))))

(ert-deftest test-skg-paste-link-cycles-the-trees ()
  "S-right and S-left in the label prompt show another tree, cycling;
the tree pasted, and popped, is the one shown when the label is given."
  (let* (( skg-linkstack (list '("x" "x") test-skg-push-ancestry-tree '("y" "y")) )
         ( keys '(1 1 1 -1) ) ;; to the 2nd, the 3rd, round to the 1st, back to the 3rd
         ( prompts nil ))
    (cl-letf (((symbol-function 'read-string)
               (lambda (prompt initial &rest _)
                 (push (cons prompt initial) prompts)
                 (if keys
                     (throw 'skg--linkstack-cycle (pop keys))
                   initial))))
      (with-temp-buffer
        (skg-pop-link)
        (should (equal (buffer-string) "[[id:y][y]]"))))
    (should (equal (mapcar #'cdr (reverse prompts)) '("x" "c" "y" "x" "y")))
    (should (string-match-p "(2/3; .*: a / b ~ \\'" (car (nth 3 prompts))))
    (should (equal skg-linkstack (list '("x" "x") test-skg-push-ancestry-tree)))))

(ert-deftest test-skg-linkstack-cycle-keys-throw ()
  "The label prompt's S-left and S-right throw to the cycle tag."
  (let (( skg-linkstack '(("x" "x")) )
        ( thrown nil ))
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _)
                 (with-temp-buffer
                   (use-local-map (make-sparse-keymap))
                   (run-hooks 'minibuffer-setup-hook)
                   (setq thrown
                         (list (catch 'skg--linkstack-cycle
                                 (call-interactively (key-binding (kbd "S-<left>"))))
                               (catch 'skg--linkstack-cycle
                                 (call-interactively (key-binding (kbd "S-<right>")))))))
                 "x")))
      (skg--linkstack-read-leaf-label 0))
    (should (equal thrown '(-1 1)))))

(ert-deftest test-skg-linkstack-view-round-trips-trees ()
  "The stack view draws a tree as nested headlines of ordinary metadata,
each child's naming its one relation to its parent; saving it reads the
same trees back."
  (let (( skg-linkstack (list test-skg-push-ancestry-tree '("x" "x")) ))
    (should (equal (skg--format-linkstack-as-org)
                   (concat "* (skg node (gnid a) writeProtected) a\n"
                           "** (skg node (gnid b) writeProtected (view (rels (contains (in 1 (ancestors 1)))))) b\n"
                           "*** (skg node (gnid c) writeProtected (view (rels (follows (in 1 (ancestors 1)))))) c\n"
                           "* (skg node (gnid x) writeProtected) x")))
    (with-temp-buffer
      (insert (skg--format-linkstack-as-org))
      (should (equal (skg-validate-linkstack-buffer)
                     (list 'success skg-linkstack))))))

(ert-deftest test-skg-linkstack-view-draws-heralds ()
  "The stack buffer is drawn by the ordinary herald mode: each
headline's metadata shows as its heralds, the relation to its parent
among them."
  (skg-test-install-herald-rules)
  (let (( skg-linkstack (list test-skg-push-ancestry-tree) ))
    (save-window-excursion
      (skg-view-linkstack)
      (unwind-protect
          (progn
            (should heralds-minor-mode)
            (should skg-linkstack-mode)
            (should (eq (key-binding (kbd "C-c v h")) 'skg-view-heralds-mode))
            (goto-char (point-min))
            (search-forward "gnid b")
            (let (( shown (cl-find-if (lambda (overlay) (overlay-get overlay 'heralds))
                                      (overlays-at (point))) ))
              (should shown)
              (should (string-match-p "aC" (substring-no-properties
                                            (overlay-get shown 'display))))))
        (kill-buffer "*skg-linkstack*")))))

(ert-deftest test-skg-linkstack-view-reads-what-it-cannot-hold-as-errors ()
  "Saving refuses text the stack cannot hold, a relation no paste
prints among it, and leaves chain shape to the paste: a child
recording no relation is read, with no edge."
  (dolist (text '("* a\na\n"                                         ;; the old form: no metadata, an ID body
                  "Hi\n* (skg node (gnid a)) a\n"                    ;; text before the first headline
                  "* (skg node (gnid a)) a\nbody\n"                  ;; text below a headline
                  "* (skg node (gnid a))\n"                          ;; no label
                  "* (skg folded) a\n"                               ;; names no note
                  "* (skg node (gnid a)) a\n** (skg node (gnid b) (view (rels (contains (in 1 (ancestors 1))) (linksTo (in 1 (ancestors 1)))))) b\n"))
    (with-temp-buffer
      (insert text)
      (should (eq (car (skg-validate-linkstack-buffer)) 'error))))
  (with-temp-buffer ;; a relation no paste prints, which a hand edit can write
    (insert "* (skg node (gnid a)) a\n** (skg node (gnid b) (view (rels (contain (in 1 (ancestors 1)))))) b\n")
    (should (equal (skg-validate-linkstack-buffer)
                   '(error "headline 'b' records the relation contain to the headline above it; a chain's relation is one of contains, follows, linksTo, hides"))))
  (with-temp-buffer
    (insert "* (skg node (gnid a)) a\n** (skg node (gnid b)) b\n")
    (should (equal (skg-validate-linkstack-buffer)
                   '(success (("a" "a" nil (("b" "b"))))))))
  (with-temp-buffer ;; two levels down: its relation must name its parent two levels up
    (insert (concat "* (skg node (gnid a)) a\n"
                    "*** (skg node (gnid b) (view (rels (contains (in 1 (ancestors 2)))))) b\n"
                    "*** (skg node (gnid c) (view (rels (contains (in 1 (ancestors 1)))))) c\n"))
    (should (equal (skg-validate-linkstack-buffer)
                   '(success (("a" "a" nil (("b" "b" (contains in))
                                            ("c" "c")))))))))

(ert-deftest test-skg-linkstack-save-names-the-trees-that-will-not-paste ()
  "Saving the stack buffer keeps a tree that is no chain, and says
which one, and why no paste would take it."
  (let (( skg-linkstack nil )
        ( said nil ))
    (with-temp-buffer
      (insert (concat "* (skg node (gnid x)) x\n"
                      "* (skg node (gnid a)) a\n"
                      "** (skg node (gnid b)) b\n"))
      (cl-letf (((symbol-function 'message)
                 (lambda (format-string &rest arguments)
                   (setq said (apply #'format format-string arguments)))))
        (skg--save-linkstack-buffer)))
    (should (equal skg-linkstack '(("x" "x") ("a" "a" nil (("b" "b"))))))
    (should (equal said
                   "Linkstack updated (2 items). Item 2 will not paste: it is not connected: \"b\" records no relation to \"a\", the note above it"))))

(ert-deftest test-skg-linkstack-chain-display-shortens-a-follow-before-content ()
  "A follower followed by a content step shows one side: its first note,
the one joined to the note before it, labelled and linked as itself.
The tree keeps both notes."
  (let (( tree '("n" "N" nil
                 (("m" "M" (contains in)
                   (("m2" "M" (follows out)
                     (("o" "O" (contains in)))))))) ))
    (should (equal (skg--linkstack-tree-text tree "O")
                   "[[id:n][N]] / [[id:m][M]] ~/ [[id:o][O]]"))
    (should (equal (skg--linkstack-tree-prefix-for-prompt tree) "N / M ~/ "))
    (should (equal (mapcar #'car (skg--linkstack-tree-chain tree))
                   '("n" "m" "m2" "o")))))

(defun test-skg-linkstack--chain (&rest notes)
  "The linkstack tree of NOTES, a chain: each (ID LABEL EDGE), the
root first, its EDGE nil."
  (let (( tree nil ))
    (dolist (note (reverse notes))
      (setq tree (skg--linkstack-tree (nth 0 note) (nth 1 note) (nth 2 note)
                                      (and tree (list tree)))))
    tree))

(ert-deftest test-skg-linkstack-chain-display-rules ()
  "Which follows a chain's display shortens: one followed by content,
whatever the titles; a chain of followers before content, to one '~' a
follower; not a follower that ends the chain, nor one followed by another
edge."
  (dolist (case
           (list
            ;; the two titles differ: still one side
            (list (test-skg-linkstack--chain
                   '("n" "N" nil) '("m" "M" (contains in))
                   '("m2" "M two" (follows in)) '("o" "O" (contains in)))
                  "[[id:n][N]] / [[id:m][M]] ~/ [[id:o][O]]")
            ;; a chain of followers, then content
            (list (test-skg-linkstack--chain
                   '("m" "M" nil) '("m2" "M" (follows in))
                   '("m3" "M" (follows in out)) '("o" "O" (contains in)))
                  "[[id:m][M]] ~~/ [[id:o][O]]")
            ;; the follower ends the chain
            (list (test-skg-linkstack--chain
                   '("n" "N" nil) '("m" "M" (contains in)) '("m2" "M" (follows out)))
                  "[[id:n][N]] / [[id:m][M]] ~ [[id:m2][M]]")
            ;; a chain of followers ends it
            (list (test-skg-linkstack--chain
                   '("m" "M" nil) '("m2" "M" (follows in)) '("m3" "M" (follows in)))
                  "[[id:m][M]] ~ [[id:m2][M]] ~ [[id:m3][M]]")
            ;; another edge follows the follower
            (list (test-skg-linkstack--chain
                   '("m" "M" nil) '("m2" "M" (follows in)) '("o" "O" (contains out)))
                  "[[id:m][M]] ~ [[id:m2][M]] \\ [[id:o][O]]")
            ;; two followers, each before content
            (list (test-skg-linkstack--chain
                   '("a" "A" nil) '("b" "B" (contains in)) '("b2" "B" (follows out))
                   '("c" "C" (contains in)) '("c2" "C" (follows out))
                   '("d" "D" (contains in)))
                  "[[id:a][A]] / [[id:b][B]] ~/ [[id:c][C]] ~/ [[id:d][D]]")))
    (let (( tree (car case) ))
      (should (equal (skg--linkstack-tree-text
                      tree (cadr (skg--linkstack-tree-leaf tree)))
                     (cadr case))))))

(ert-deftest test-skg-linkstack-tree-malformation ()
  "A chain must be connected and a line; each way to fail is named."
  (dolist (case
           '( (("a" "a") nil)
              (("a" "a" nil (("b" "b" (contains in)))) nil)
              (("a" "a" nil (("b" "b")))
               "it is not connected: \"b\" records no relation to \"a\", the note above it")
              (("b" "b" (contains in) (("c" "c" (follows in))))
               "it is not connected: its first note, \"b\", records a relation to a note above it, which the stack does not hold")
              (("a" "a" nil (("b" "b" (contains in)) ("c" "c" (contains in))))
               "it is not a line: 2 notes are below \"a\"")
              (("a" "a" nil (("b" "b" (contains in) (("a" "a, again" (contains in))))))
               "it is not a line: it reaches a (\"a, again\") twice") ))
    (should (equal (skg--linkstack-tree-malformation (car case)) (cadr case)))))

(ert-deftest test-skg-linkstack-paste-refuses-a-malformed-chain ()
  "Every paste and pop of a malformed tree is refused, naming what is
wrong, and changes neither the buffer nor the stack."
  (let* (( broken '("a" "a" nil (("b" "b" (contains in)) ("c" "c" (contains in)))) )
         ( skg-linkstack (list broken '("x" "x")) ))
    (dolist (command '(skg-paste-link skg-pop-link skg-paste-id skg-pop-id
                       skg-paste-node skg-pop-node))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "label")))
        (with-temp-buffer
          (org-mode)
          (insert "before")
          (let (( err (should-error (funcall command) :type 'user-error) ))
            (should (equal (cadr err)
                           "Cannot paste: it is not a line: 2 notes are below \"a\" (C-c v s edits the stack)")))
          (should (equal (buffer-string) "before"))
          (should (equal skg-linkstack (list broken '("x" "x")))))))))

(ert-deftest test-skg-linkstack-pop-link-whose-text-fails-keeps-the-tree ()
  "In the minibuffer, C-c O l on a tree whose text cannot be made (a
relation name typed by hand that the paste cannot print) signals, and
the tree stays on the stack."
  (let* (( tree '("a" "a" nil (("b" "b" (contain in))))) 
         ( skg-linkstack (list tree) ))
    (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _) t)))
      (with-temp-buffer
        (should-error (skg-pop-link))
        (should (equal (buffer-string) ""))))
    (should (equal skg-linkstack (list tree)))))

(ert-deftest test-skg-linkstack-hand-edited-stack-pastes-only-chains ()
  "A stack edited by hand: outdenting a chain's middle note splits it
into a tree of one note and a tree whose first note records a relation
to a note above it; deleting a relation disconnects a chain. Saving
keeps what was written; pasting the broken trees is refused, pasting
the sound one works."
  (let (( skg-linkstack (list test-skg-push-ancestry-tree) ))
    (with-temp-buffer
      (insert (skg--format-linkstack-as-org))
      (goto-char (point-min))
      (search-forward "** (skg node (gnid b)")
      (beginning-of-line)
      (delete-char 1)                            ;; b, now a root, keeps its relation to a
      (search-forward "*** (skg node (gnid c)")
      (beginning-of-line)
      (delete-char 1)                            ;; c stays below b
      (goto-char (point-max))
      (insert "\n* (skg node (gnid p) writeProtected) p"
              "\n** (skg node (gnid q) writeProtected) q") ;; q records no relation to p
      (skg--save-linkstack-buffer))
    (should (equal skg-linkstack
                   '(("a" "a")
                     ("b" "b" (contains in) (("c" "c" (follows in))))
                     ("p" "p" nil (("q" "q"))))))
    (with-temp-buffer
      (skg-paste-id)
      (should (equal (buffer-string) "a")))
    (setq skg-linkstack (cdr skg-linkstack))
    (with-temp-buffer
      (should (string-match-p "not connected: its first note, \"b\""
                              (cadr (should-error (skg-paste-id) :type 'user-error)))))
    (setq skg-linkstack (cdr skg-linkstack))
    (with-temp-buffer
      (should (string-match-p "not connected: \"q\" records no relation to \"p\""
                              (cadr (should-error (skg-paste-id) :type 'user-error)))))))

(ert-deftest test-skg-id-push-is-an-obsolete-alias-of-skg-push-id ()
  (should (eq (indirect-function 'skg-id-push) (indirect-function 'skg-push-id)))
  (should (get 'skg-id-push 'byte-obsolete-info))
  (let (( skg-linkstack nil ))
    (with-temp-buffer
      (org-mode)
      (insert "* (skg node (gnid q)) q\n")
      (goto-char (point-min))
      (with-no-warnings (skg-id-push)))
    (should (equal skg-linkstack '(("q" "q"))))))

(ert-deftest test-skg-push-ancestry-key ()
  (with-temp-buffer
    (skg-content-view-mode)
    (should (eq (key-binding (kbd "C-c U")) 'skg-push-ancestry))
    (should (eq (key-binding (kbd "C-c u")) 'skg-push-id))))

(provide 'test-skg-push-ancestry)
