;;; test-skg-recursive-reach.el --- What the recursive gestures reach through followed-and-followers folders.  -*- lexical-binding: t; -*-
;;;
;;; The recursive delete (C-u C-c <backspace>), the recursive home
;;; skgrepo move (C-c s S) and the recursive processed marks (C-u C-c
;;; m ...) reach the notes below the headline at point content-ward,
;;; and follower-ward and followee-ward through the followed-and-followers folders,
;;; whoever owns what stands between
;;; ('skg--recursive-reach-enters-mirror-p'). Its Neovim twin is
;;; tests/nvim/recursive_reach_spec.lua.

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'cl-lib)
(require 'ert)
(require 'org)
(require 'skg-metadata)
(require 'skg-request-repo)
(require 'skg-processed)

;; Jeff's example: his x; its followed-and-followers folder; your x', which follows x and
;; contains your y; y's followed-and-followers folder; his y', which follows y. Your x'
;; copied x's child a, which x shows editable, so under x' it is a
;; write-protected repeat.
(defconst test-skg-recursive-reach--example
  '("* (skg node (gnid x) (skgRepos (nodeRepo mine))) x"
    "** (skg node (gnid a) (skgRepos (nodeRepo mine))) a"
    "** (skg followsFolder)"
    "*** (skg node (gnid x2) (skgRepos (nodeRepo yours)) noClaim) x'"
    "**** (skg node (gnid a) (skgRepos (nodeRepo mine)) writeProtected) a"
    "**** (skg node (gnid y) (skgRepos (nodeRepo yours))) y"
    "***** (skg followsFolder)"
    "****** (skg node (gnid y2) (skgRepos (nodeRepo mine)) noClaim) y'"
    "* (skg node (gnid other) (skgRepos (nodeRepo mine))) other"))

(defun test-skg-recursive-reach--run (lines command &optional answer)
  "Insert LINES, run COMMAND on the first line with the foreign repo
\"yours\" configured, and return (LINES-AFTER QUESTION MESSAGES):
QUESTION is what COMMAND asked yes-or-no, answered ANSWER ('yes or
'no), or nil when it asked nothing (and ANSWER must then be nil)."
  (with-temp-buffer
    (org-mode)
    (insert (mapconcat #'identity lines "\n") "\n")
    (goto-char (point-min))
    (let ((question nil)
          (messages '()))
      (cl-letf (((symbol-function 'skg--foreign-repo-names)
                 (lambda () '("yours")))
                ((symbol-function 'skg--prompt-for-repo-change)
                 (lambda (_current) "private"))
                ((symbol-function 'skg-request-save-buffer)
                 (lambda (&rest _) nil))
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (when fmt (push (apply #'format fmt args) messages))))
                ((symbol-function 'yes-or-no-p)
                 (lambda (prompt)
                   (should answer)
                   (setq question prompt)
                   (eq answer 'yes))))
        (funcall command))
      (when answer (should question))
      (list (split-string (buffer-string) "\n" t)
            question
            (nreverse messages)))))

(defun test-skg-recursive-reach--marked-for-deletion (lines)
  "The IDs of the headlines among LINES marked for deletion."
  (delq nil (mapcar (lambda (line)
                      (and (string-match-p "(editRequest delete)" line)
                           (string-match "(gnid \\([^)]+\\))" line)
                           (match-string 1 line)))
                    lines)))

(defun test-skg-recursive-reach--moved (lines)
  "The IDs of the headlines among LINES moved to the repo private."
  (delq nil (mapcar (lambda (line)
                      (and (string-match-p "(nodeRepo private)" line)
                           (string-match "(gnid \\([^)]+\\))" line)
                           (match-string 1 line)))
                    lines)))

;;; The predicate

(ert-deftest test-skg-recursive-reach-enters-followed-and-followers-folders-and-editable-mirrors ()
  "A followed-and-followers folder, and an editable occurrence directly in one that is
no removed member; not a write-protected member, nor one HEAD alone
records, nor an occurrence elsewhere."
  (let ((folder '(skg followsFolder)))
    (should (skg--recursive-reach-enters-mirror-p folder nil))
    (should (skg--recursive-reach-enters-mirror-p
             '(skg node (gnid m) noClaim) folder))
    (should-not (skg--recursive-reach-enters-mirror-p
                 '(skg node (gnid m) writeProtected) folder))
    (should-not (skg--recursive-reach-enters-mirror-p
                 '(skg node (gnid m) noClaim (diff (rel removed))) folder))
    (should-not (skg--recursive-reach-enters-mirror-p
                 '(skg node (gnid m)) '(skg containerFolder)))
    (should-not (skg--recursive-reach-enters-mirror-p
                 '(skg node (gnid m)) '(skg node (gnid p))))))

;;; Delete

(ert-deftest test-skg-delete-recursive-reaches-his-mirror-through-yours ()
  "From x, the delete marks x, a and y', passing through x' and y
untouched; the write-protected repeat of a under x' is skipped, since
a is marked where it stands editable. It asks first, naming y',
reached through a followed-and-followers folder; declined, it marks nothing."
  (pcase-let ((`(,lines ,question ,messages)
               (test-skg-recursive-reach--run
                test-skg-recursive-reach--example
                #'skg-delete-recursive 'yes)))
    (should (equal (test-skg-recursive-reach--marked-for-deletion lines)
                   '("x" "a" "y2")))
    (should (equal question
                   "Mark 3 notes for deletion? Of them, 1 reached through a followed-and-followers folder (a mirror, or what stands under one). "))
    (should (member "Marked 3 notes for deletion; 2 foreign notes passed through untouched. This change will only be applied when you save the buffer."
                    messages)))
  (pcase-let ((`(,lines ,_question ,messages)
               (test-skg-recursive-reach--run
                test-skg-recursive-reach--example
                #'skg-delete-recursive 'no)))
    (should (equal lines test-skg-recursive-reach--example))
    (should (member "Nothing marked for deletion." messages))))

(ert-deftest test-skg-delete-recursive-names-each-unexpected-case ()
  "The question counts the notes reached through a followed-and-followers folder and
those also shown outside the subtree. A note in a containers folder is
not reached, so it is neither marked nor counted."
  (let ((lines '("* (skg node (gnid x) (skgRepos (nodeRepo mine))) x"
                 "** (skg node (gnid b) (skgRepos (nodeRepo mine))) b"
                 "*** (skg containerFolder)"
                 "**** (skg node (gnid c) (skgRepos (nodeRepo mine)) writeProtected noClaim) c"
                 "** (skg followsFolder)"
                 "*** (skg node (gnid x3) (skgRepos (nodeRepo mine)) noClaim) x3"
                 "* (skg node (gnid b) (skgRepos (nodeRepo mine)) writeProtected) b elsewhere")))
    (pcase-let ((`(,after ,question ,messages)
                 (test-skg-recursive-reach--run
                  lines #'skg-delete-recursive 'yes)))
      (should (equal (test-skg-recursive-reach--marked-for-deletion after)
                     '("x" "b" "x3")))
      (should (equal question
                     "Mark 3 notes for deletion? Of them, 1 reached through a followed-and-followers folder (a mirror, or what stands under one); 1 also shown in this buffer outside this subtree. "))
      (should (member "Marked 3 notes for deletion. This change will only be applied when you save the buffer."
                      messages)))))

(ert-deftest test-skg-delete-recursive-goes-only-to-what-a-note-contains-or-hides ()
  "From x the walk marks its content and what it hides, and their
content. It enters no containers folder, mentioners folder or hiders
folder, and no containerward chain, which hangs under a
write-protected member of a folder: what contains, links to or hides a
note is not deleted with it. Nothing there is counted, so nothing is
asked."
  (pcase-let ((`(,after ,question ,messages)
               (test-skg-recursive-reach--run
                '("* (skg node (gnid x) (skgRepos (nodeRepo mine))) x"
                  "** (skg containerFolder)"
                  "*** (skg node (gnid up) (skgRepos (nodeRepo mine)) writeProtected noClaim) contains x"
                  "**** (skg node (gnid upup) (skgRepos (nodeRepo mine)) writeProtected noClaim) contains that"
                  "** (skg mentionerFolder)"
                  "*** (skg node (gnid ln) (skgRepos (nodeRepo mine)) writeProtected noClaim) links to x"
                  "** (skg hiderFolder)"
                  "*** (skg node (gnid hr) (skgRepos (nodeRepo mine)) writeProtected noClaim) hides x"
                  "** (skg hiddenFolder)"
                  "*** (skg node (gnid hd) (skgRepos (nodeRepo mine)) writeProtected noClaim) x hides this"
                  "**** (skg node (gnid hdup) (skgRepos (nodeRepo mine)) writeProtected noClaim) contains what x hides"
                  "** (skg node (gnid c) (skgRepos (nodeRepo mine))) content"
                  "*** (skg node (gnid cc) (skgRepos (nodeRepo mine))) its content")
                #'skg-delete-recursive)))
    (should-not question)
    (should (equal (test-skg-recursive-reach--marked-for-deletion after)
                   '("x" "hd" "c" "cc")))
    (should (member "Marked 4 notes for deletion; 1 of them write-protected here, which the save refuses. This change will only be applied when you save the buffer."
                    messages))))

(ert-deftest test-skg-delete-recursive-asks-nothing-of-plain-content ()
  "Plain content, with a folder and a foreign note in it, is marked
without a question; the foreign note is passed through, and what it
contains of his is marked."
  (pcase-let ((`(,after ,question ,messages)
               (test-skg-recursive-reach--run
                '("* (skg node (gnid r) (skgRepos (nodeRepo mine))) r"
                  "** (skg node (gnid f) (skgRepos (nodeRepo yours))) f"
                  "*** (skg node (gnid g) (skgRepos (nodeRepo mine))) g"
                  "** (skg aliasFolder) aliases"
                  "*** some alias")
                #'skg-delete-recursive)))
    (should-not question)
    (should (equal (test-skg-recursive-reach--marked-for-deletion after)
                   '("r" "g")))
    (should (member "Marked 2 notes for deletion; 1 foreign note passed through untouched. This change will only be applied when you save the buffer."
                    messages))))

;;; Set repo

(ert-deftest test-skg-request-repo-recursive-reaches-his-mirror-through-yours ()
  "From x, the move takes x, a and y' to the new repo, through x' and
y, after asking, since y' is reached through a followed-and-followers folder; the
write-protected repeat of a is not edited, and raises no warning."
  (pcase-let ((`(,lines ,question ,messages)
               (test-skg-recursive-reach--run
                test-skg-recursive-reach--example
                (lambda () (skg-request-repo t)) 'yes)))
    (should (equal (test-skg-recursive-reach--moved lines) '("x" "a" "y2")))
    (should (equal question
                   "Move 3 notes from mine to private? Of them, 1 reached through a followed-and-followers folder (a mirror, or what stands under one). "))
    (should (member "Repo changed from mine to private on 3 nodes. Save to apply."
                    messages)))
  (pcase-let ((`(,lines ,_question ,messages)
               (test-skg-recursive-reach--run
                test-skg-recursive-reach--example
                (lambda () (skg-request-repo t)) 'no)))
    (should (equal lines test-skg-recursive-reach--example))
    (should (member "Nothing moved." messages))))

(ert-deftest test-skg-request-repo-recursive-passes-no-write-protected-mirror ()
  "A write-protected member of a followed-and-followers folder holds its containerward
chain: the move warns of the member, by its own rule, and reaches
nothing under it."
  (pcase-let ((`(,lines ,question ,messages)
               (test-skg-recursive-reach--run
                '("* (skg node (gnid x) (skgRepos (nodeRepo mine))) x"
                  "** (skg followsFolder)"
                  "*** (skg node (gnid z) (skgRepos (nodeRepo mine)) writeProtected) z"
                  "**** (skg node (gnid c) (skgRepos (nodeRepo mine)) writeProtected) c")
                (lambda () (skg-request-repo t)))))
    (should-not question)
    (should (equal (test-skg-recursive-reach--moved lines) '("x")))
    (should (seq-find (lambda (m) (string-match-p "not changed.*: z" m)) messages))
    (should-not (seq-find (lambda (m) (string-match-p ": c$" m)) messages))))

;;; Processed marks

(defun test-skg-recursive-reach--mark (lines)
  "LINES after C-u C-c m b p on their first line."
  (car (test-skg-recursive-reach--run
        lines (lambda () (skg-mark-both-processed '(4))))))

(ert-deftest test-skg-mark-processed-recursively-reaches-his-mirror-through-yours ()
  "From x, the recursive mark reaches y', past x' and y."
  (let ((after (test-skg-recursive-reach--mark
                '("* (skg node (gnid x) (skgRepos (nodeRepo mine)) (diff (properties changed) (leaves 1 node))) x"
                  "** (skg followsFolder)"
                  "*** (skg node (gnid x2) (skgRepos (nodeRepo yours)) noClaim) x'"
                  "**** (skg node (gnid y) (skgRepos (nodeRepo yours))) y"
                  "***** (skg followsFolder)"
                  "****** (skg node (gnid y2) (skgRepos (nodeRepo mine)) noClaim (diff (properties changed) (leaves 1 node))) y'"))))
    (should (string-match-p "(editRequest (processed node))" (nth 0 after)))
    (should (string-match-p "(editRequest (processed node))" (nth 5 after)))))

(ert-deftest test-skg-mark-processed-recursively-walks-followed-and-followers-folders-the-server-does-not ()
  "Under a new node handed to the server, the walk skips its content,
which the server marks, but walks its followed-and-followers folder, which the
server's walk does not follow: there it marks his new follower m, and
hands m's new content to the server in turn."
  (let ((after (test-skg-recursive-reach--mark
                '("* (skg node (gnid x) (skgRepos (nodeRepo mine)) (diff (properties changed) (leaves 1 node))) x"
                  "** (skg node (gnid n) (skgRepos (nodeRepo mine)) (diff (node added) (rel added) (leaves 2 node rel))) n"
                  "*** (skg node (gnid n2) (skgRepos (nodeRepo mine)) (diff (node added) (rel added) (leaves 2 node rel))) n2"
                  "*** (skg followsFolder)"
                  "**** (skg node (gnid m) (skgRepos (nodeRepo mine)) noClaim (diff (node added) (rel added) (leaves 2 node rel))) m"
                  "***** (skg node (gnid m2) (skgRepos (nodeRepo mine)) (diff (node added) (rel added) (leaves 2 node rel))) m2"
                  "****** (skg node (gnid m3) (skgRepos (nodeRepo mine)) (diff (node added) (rel added) (leaves 2 node rel))) m3"))))
    (should (string-match-p "(processed node rel newContent)" (nth 1 after)))
    (should-not (string-match-p "editRequest" (nth 2 after)))
    (should (string-match-p "(editRequest (processed node rel))" (nth 4 after)))
    (should (string-match-p "(processed node rel newContent)" (nth 5 after)))
    (should-not (string-match-p "editRequest" (nth 6 after)))))

;;; test-skg-recursive-reach.el ends here
