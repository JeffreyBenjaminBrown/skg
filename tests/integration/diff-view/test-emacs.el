;;; Integration test: the diff view, end to end. See run-test.sh
;;; for the data.
;;;
;;; Phase 1: Open the diff view; its buffers open, and C-c n c u,
;;;          walked from the top of the "all changes" buffer, reaches
;;;          every unprocessed change.
;;; Phase 1b: His example: alpha's new ym follows gamma's yt, which
;;;          gamma's xt contains, which follows alpha's xm. ym is drawn
;;;          under the root xm, through xm's flock folder, xt and yt's
;;;          flock folder, editable there and nowhere else, and
;;;          'C-u C-c m b p' on xm marks it.
;;; Phase 2: Mark and unmark with each letter and each prefix, and
;;;          see what the server says is processed: 5 of 10 changed
;;;          nodes (m, n, n2, n3 and ym).
;;; Phase 3: Commit the processed (M-x skg-stage-and-commit): those 5 go in, in alpha
;;;          and beta; the other 5 are left, and r keeps its mark on
;;;          its new child n.
;;; Phase 4: Mark every change processed, through 'C-u C-c m b p' on
;;;          each root of the "all changes" buffer, and see "Commit
;;;          ready"; then unmark t, so that not everything is.
;;; Phase 5: Commit everything (M-x skg-stage-and-commit-everything), typing "yes" when asked;
;;;          alpha is committed, the foreign skgrepo is not, and the
;;;          buffers keep their roots, which show no change any more.
;;; Phase 6: With d referenced again by hand, rebuild, which
;;;          rerenders every view; open a view of r beside the
;;;          buffers of the diff view, one of which r is a root of,
;;;          and investigate the unknown node d.
;;; Phase 7: Follow t empty (C-c m f) into beta from the "all changes"
;;;          buffer. The follower's redraw, which would otherwise show it
;;;          only in t's flock folder, appends it as a root, last and
;;;          editable; C-c n c u, walked from the top, visits it there
;;;          and skips its mention under t.

(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defvar integration-test-phase "starting")

(defvar test-messages nil
  "Every message shown, newest first.")

(advice-add 'message :around
            (lambda (original format-string &rest args)
              (when format-string
                (push (apply #'format format-string args) test-messages))
              (apply original format-string args)))

(defun test-pass (message &rest args)
  (apply #'message (concat "✓ PASS: " message) args))

(defconst test-data-dir
  (expand-file-name "data/" (file-name-directory load-file-name)))

(defun all-changes-buffer ()
  (cl-find-if
   (lambda (b) (string-match-p "diff-view: all changes" (buffer-name b)))
   (buffer-list)))

(defun diff-view-buffers ()
  (cl-remove-if-not
   (lambda (b) (string-match-p "diff-view: " (buffer-name b)))
   (buffer-list)))

(defun git-head-summary (skgrepo)
  "The summary line of SKGREPO's HEAD commit."
  (let ((default-directory (expand-file-name skgrepo test-data-dir)))
    (string-trim (shell-command-to-string "git log -1 --format=%s"))))

(defun phase-1-open-the-diff-view ()
  (setq integration-test-phase "phase-1")
  (skg-test-use-test-port)
  (setq skg-config-dir test-data-dir)
  (skg-diffView-open)
  (unless (skg-test-wait-for
           (lambda ()
             (let ((buf (all-changes-buffer)))
               (and buf
                    (with-current-buffer buf
                      (string-match-p "(gnid r)" (buffer-string)))
                    (skg-test-wait-for-response 1)))))
    (skg-test-fail "Timeout waiting for the \"all changes\" buffer"))
  ;; The sequence opens each nonempty buffer in turn, and asks for
  ;; the empty fourth too.
  (skg-test-wait-for
   (lambda () (>= (length (diff-view-buffers)) 3)) 10)
  (unless (skg-test-wait-for-diffView-opened 10)
    (skg-test-fail "The diff view's buffers never finished opening"))
  (let ((names (sort (mapcar #'buffer-name (diff-view-buffers))
                     #'string<))
        (all-changes (with-current-buffer (all-changes-buffer)
                       (buffer-string))))
    (unless (and (cl-some (lambda (n) (string-match-p "merges" n)) names)
                 (cl-some (lambda (n) (string-match-p "skgrepo changes" n)) names))
      (skg-test-fail "Expected the merges and skgrepo-changes buffers, got %S" names))
    (dolist (expected '("(oldText title)"        ; t's text edit
                        "(homeSkgrepoMove (old alpha) (new beta))" ; m's move
                        "ghost (gnid d)"        ; d's deletion
                        "acquiredFolder"         ; x's nodeMerge
                        "(gnid n3)"))            ; new content, three deep
      (unless (string-match-p (regexp-quote expected) all-changes)
        (skg-test-fail "The \"all changes\" buffer lacks %s:\n%s"
                       expected all-changes)))
    (test-pass "The diff view opened: %S" names))
  (with-current-buffer (all-changes-buffer)
    (check-the-walk-reaches-every-unprocessed-change
     "the \"all changes\" buffer as it opened")))

(defun phase-1b-a-follow-reached-through-someone-elses-notes ()
  (setq integration-test-phase "phase-1b")
  (switch-to-buffer (all-changes-buffer))
  (let ((outline nil))
    (save-excursion
      (goto-char (point-min))
      (unless (re-search-forward "^\\* (skg [^\n]*(gnid xm)" nil t)
        (skg-test-fail "xm is no root of the \"all changes\" buffer:\n%s" (buffer-string)))
      (beginning-of-line)
      (let ((end (save-excursion (org-end-of-subtree t t) (point))))
        (while (< (point) end)
          (when (looking-at "^\\(\\*+\\) (skg [^\n]*?\\(flockFolder\\|(gnid [a-z0-9]+)\\)")
            (push (format "%d %s" (length (match-string 1)) (match-string 2)) outline))
          (forward-line 1))))
    (unless (equal (nreverse outline)
                   '("1 (gnid xm)" "2 flockFolder" "3 (gnid xt)" "4 (gnid yt)"
                     "5 flockFolder" "6 (gnid ym)"))
      (skg-test-fail "xm's tree is not his example:\n%s" (buffer-string))))
  (unless (equal (length (editable-occurrence-lines "ym")) 1)
    (skg-test-fail "ym is not editable exactly once:\n%s" (buffer-string)))
  (when (save-excursion (goto-char (point-min))
                        (re-search-forward "^\\* (skg [^\n]*(gnid ym)" nil t))
    (skg-test-fail "ym is a root of its own:\n%s" (buffer-string)))
  (test-pass "ym is drawn under xm, through the flock folders, editable once")
  (mark-at "^\\* (skg [^\n]*(gnid xm)" #'skg-mark-both-processed '(4))
  (expect-processed "^\\*+ (skg [^\n]*(gnid ym)" "(processed node rel))"
                    "C-u C-c m b p on xm marks ym, reached through xt and yt"))

(defun unprocessed-change-lines ()
  "The lines of the current buffer that are headlines with change facts
not processed."
  (save-excursion
    (goto-char (point-min))
    (let ((found nil))
      (while (not (eobp))
        (when (looking-at "^\\*+ (skg")
          (let ((sexp (skg--metadata-sexp-at-point-or-nil)))
            (when (and (skg--processed-leaves sexp)
                       (not (skg--processed-p sexp)))
              (push (line-number-at-pos) found))))
        (forward-line 1))
      (nreverse found))))

(defun lines-the-walk-visits ()
  "The lines C-c n c u visits, run from the top of the current buffer
until it stops moving. The first line counts when it is an unprocessed
change the walk would not skip."
  (save-excursion
    (goto-char (point-min))
    (let ((visited (and (skg--diffView-change-start-on-line 'unprocessed nil)
                        (list 1)))
          (moved t))
      (while moved
        (let ((before (point)))
          (skg-diffView-goto-next-unprocessed-change)
          (setq moved (/= before (point)))
          (when moved (push (line-number-at-pos) visited))))
      (nreverse visited))))

(defun editable-occurrence-lines (gnid)
  "The lines of the current buffer that are occurrences of GNID that
are not write-protected."
  (save-excursion
    (goto-char (point-min))
    (let ((found nil))
      (while (re-search-forward
              (format "^\\*+ (skg .*(gnid %s)" (regexp-quote gnid)) nil t)
        (let ((sexp (save-excursion (beginning-of-line)
                                    (skg--metadata-sexp-at-point-or-nil))))
          (when (and (skg--occurrence-sexp-p sexp)
                     (not (skg--node-write-protected-p sexp)))
            (push (line-number-at-pos) found))))
      found)))

(defun check-the-walk-reaches-every-unprocessed-change (what)
  "Fail unless C-c n c u, walked from the top of the current buffer,
visits every unprocessed change but a ☮ member of a folder of other
files whose node stands editable elsewhere in the buffer. WHAT names
the buffer's state. Returns the lines visited."
  (let* ((visited (lines-the-walk-visits))
         (skipped (seq-difference (unprocessed-change-lines) visited)))
    (dolist (line skipped)
      (save-excursion
        (goto-char (point-min)) (forward-line (1- line))
        (let ((sexp (skg--metadata-sexp-at-point-or-nil)))
          (unless (and (skg--node-write-protected-p sexp)
                       (editable-occurrence-lines (skg--metadata-gnid sexp)))
            (skg-test-fail "In %s, C-c n c u skips line %d, an unprocessed change drawn editable nowhere:\n%s"
                           what line (buffer-string))))))
    (test-pass "In %s, C-c n c u visits every unprocessed change (%d), skipping %S"
               what (length visited) skipped)
    visited))

(defun root-headline-positions ()
  "The positions of the current buffer's root headlines."
  (save-excursion
    (goto-char (point-min))
    (let ((positions nil))
      (while (re-search-forward "^\\* " nil t)
        (push (line-beginning-position) positions))
      (nreverse positions))))

(defun line-matching (regexp)
  "The text of the first line of the current buffer matching REGEXP."
  (save-excursion
    (goto-char (point-min))
    (unless (re-search-forward regexp nil t)
      (skg-test-fail "No line matches %S:\n%s" regexp (buffer-string)))
    (buffer-substring (line-beginning-position) (line-end-position))))

(defun mark-at (regexp command &optional prefix)
  "Run COMMAND, with PREFIX, on the first headline matching REGEXP,
answering yes if it asks; save; and wait for the save's processed
summary."
  (goto-char (point-min))
  (re-search-forward regexp)
  (beginning-of-line)
  (setq test-messages nil)
  (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
    (funcall command prefix))
  (skg-request-save-buffer)
  (unless (skg-test-wait-for
           (lambda ()
             (cl-some (lambda (m) (string-match-p "changed nodes are processed" m))
                      test-messages))
           20)
    (skg-test-fail "No processed summary after %s at %S" command regexp)))

(defun expect-processed (regexp processed-regexp what)
  "Fail unless the headline matching REGEXP matches PROCESSED-REGEXP,
or, when that is nil, carries no '(processed ...)'."
  (let ((line (line-matching regexp)))
    (unless (if processed-regexp
                (string-match-p processed-regexp line)
              (not (string-match-p "(processed" line)))
      (skg-test-fail "After %s: %s" what line))
    (test-pass "%s" what)))

(defconst test-n-with-content "(gnid n) (skgRepos (nodeRepo alpha)) (view"
  "The editable occurrence of the new node n, under which the buffer
shows n2 and n3.")

(defun phase-2-mark-and-unmark ()
  (setq integration-test-phase "phase-2")
  (switch-to-buffer (all-changes-buffer))
  ;; Each letter, without a prefix, on the deleted node d.
  (mark-at "ghost (gnid d)" #'skg-mark-node-processed)
  (expect-processed "ghost (gnid d)" "(processed node))" "C-c m n p on d")
  (mark-at "ghost (gnid d)" #'skg-mark-rel-processed)
  (expect-processed "ghost (gnid d)" "(processed node rel))" "C-c m r p on d")
  (mark-at "ghost (gnid d)" #'skg-mark-both-unprocessed)
  (expect-processed "ghost (gnid d)" nil "C-c m b u on d")
  ;; The recursive gestures, on the new node n where the buffer shows
  ;; its content (its first occurrence, write-protected, shows none):
  ;; each marks every headline under n, n3, three deep, among them.
  (mark-at test-n-with-content #'skg-mark-rel-processed '(16))
  (expect-processed test-n-with-content "(processed rel))" "C-u C-u C-c m r p on n")
  (expect-processed "(gnid n3)" "(processed rel))" "C-u C-u C-c m r p on n, at n3")
  (mark-at test-n-with-content #'skg-mark-node-processed '(4))
  (expect-processed test-n-with-content "(processed node rel))" "C-u C-c m n p on n")
  (expect-processed "(gnid n3)" "(processed node rel))" "C-u C-c m n p on n, at n3")
  ;; t, edited, not new, is shown under n, so the gesture marked it too;
  ;; unmark it, for the commit to leave it.
  (expect-processed "(gnid t)" "(processed node))" "C-u C-c m n p on n, at t")
  (mark-at "(gnid t)" #'skg-mark-node-unprocessed)
  (expect-processed "(gnid t)" nil "C-c m n u on t")
  ;; m's home skgrepo move.
  (mark-at "(gnid m)" #'skg-mark-homeSkgrepo-move-processed)
  (expect-processed "(homeSkgrepoMove (old alpha) (new beta))" "(processed)"
                    "C-c m m p on m")
  ;; r's membership of n, one of r's two changes (it also lost d).
  (mark-at "^\\*\\* .*(gnid n)" #'skg-mark-rel-processed)
  (expect-processed "^\\*\\* .*(gnid n)" "(processed node rel))" "C-c m r p on r's n")
  (expect-summary "^5 of 10 changed nodes are processed, 1 node changed in foreign skgrepos$"
                  "m, n, n2, n3 and ym are the processed nodes; r is not"))

(defun expect-summary (regexp what)
  "Fail unless the newest processed summary shown matches REGEXP."
  (let ((summary (cl-find-if
                  (lambda (m) (string-match-p "changed nodes are processed" m))
                  test-messages)))
    (unless (and summary (string-match-p regexp summary))
      (skg-test-fail "%s: the summary is %S" what summary))
    (test-pass "%s: %s" what summary)))

(defvar test-prompts nil
  "Every prompt the last commit showed, newest first.")

(defun commit-from-the-message-buffer (command commit-message)
  "Open the commit-message buffer by COMMAND, send COMMIT-MESSAGE from
it, answering \"yes\" if asked (each prompt goes in `test-prompts'),
and return the line reporting what was committed."
  (setq test-messages nil test-prompts nil)
  (funcall command)
  (with-current-buffer skg--commit-message-buffer-name
    (erase-buffer)
    (insert commit-message "\n")
    (cl-letf (((symbol-function 'read-string)
               (lambda (prompt &rest _) (push prompt test-prompts) "yes")))
      (skg-commit-message-send)
      (unless (skg-test-wait-for
               (lambda ()
                 (cl-some (lambda (m) (string-match-p "^Committed " m))
                          test-messages))
               20)
        (skg-test-fail "No commit reported. Messages: %S" test-messages))))
  (skg-test-wait-for-response 20)
  (cl-find-if (lambda (m) (string-match-p "^Committed " m)) test-messages))

(defun git-modified-p (skgrepo file)
  "Whether FILE of SKGREPO differs from its HEAD, by content. Not by
'git status': the server's write of the git index after a commit loses
git's check of a file changed in the same second as the index was
last written, so a left-out file of unchanged size looks clean there."
  (let ((default-directory (expand-file-name skgrepo test-data-dir)))
    (not (string= (string-trim (shell-command-to-string
                                (concat "git rev-parse -q --verify HEAD:" file)))
                  (if (file-exists-p file)
                      (string-trim (shell-command-to-string
                                    (concat "git hash-object " file)))
                    "")))))

(defun phase-3-commit-the-processed ()
  (setq integration-test-phase "phase-3")
  (let ((line (commit-from-the-message-buffer
               #'skg-stage-and-commit "integration commit of the processed")))
    (unless (string-match-p
             "^Committed 5 nodes, in alpha ([0-9a-f]+), beta ([0-9a-f]+)\\. 5 changed nodes are left\\.$"
             line)
      (skg-test-fail "The commit of the processed reported %S" line))
    (when test-prompts
      (skg-test-fail "The commit of the processed asked %S" test-prompts))
    (test-pass "%s" line))
  (dolist (skgrepo '("owned/alpha" "owned/beta"))
    (unless (string= (git-head-summary skgrepo) "integration commit of the processed")
      (skg-test-fail "%s was not committed: HEAD is %S"
                     skgrepo (git-head-summary skgrepo))))
  (dolist (left '("t.skg" "r.skg" "x.skg"))
    (unless (git-modified-p "owned/alpha" left)
      (skg-test-fail "%s, not processed, was committed" left)))
  (dolist (committed '("n3.skg" "ym.skg"))
    (when (git-modified-p "owned/alpha" committed)
      (skg-test-fail "%s, processed, was not committed" committed)))
  (with-current-buffer (all-changes-buffer)
    (unless (skg-test-wait-for
             (lambda ()
               (not (string-match-p "homeSkgrepoMove" (buffer-string))))
             10)
      (skg-test-fail "The buffer was not rerendered after the commit:\n%s"
                     (buffer-string)))
    (expect-processed "^\\*\\* .*(gnid n)" "(processed rel))"
                      "r keeps its mark on its new child n after the commit"))
  (test-pass "Committed the processed nodes; the rest are left, with their marks"))

(defun phase-4-mark-everything-but-t ()
  (setq integration-test-phase "phase-4")
  (switch-to-buffer (all-changes-buffer))
  ;; Every root that holds a change, recursively: xm's tree, whose
  ;; change phase 3 committed, holds none. Each gesture saves, which
  ;; rerenders the buffer, so the i-th root is found afresh.
  (dotimes (i (length (root-headline-positions)))
    (goto-char (nth i (root-headline-positions)))
    (when (save-excursion
            (let ((end (save-excursion (org-end-of-subtree t t) (point))))
              (re-search-forward "(leaves " end t)))
    (setq test-messages nil)
    (skg-mark-both-processed '(4))
    (skg-request-save-buffer)
    (unless (skg-test-wait-for
             (lambda ()
               (cl-some (lambda (m) (string-match-p "changed nodes are processed" m))
                        test-messages))
             20)
      (skg-test-fail "No processed summary after the gesture on root %d" i))))
  (let ((summary (cl-find-if
                  (lambda (m) (string-match-p "changed nodes are processed" m))
                  test-messages)))
    (unless (string-match-p "^Commit ready\\." summary)
      (skg-test-fail "Not all processed after marking every root: %s\n%s"
                     summary (buffer-string)))
    (test-pass "%s" summary))
  (mark-at "(gnid t)" #'skg-mark-both-unprocessed)
  (expect-summary "^4 of 5 changed nodes are processed, 1 node changed in foreign skgrepos$" "C-c m b u on t"))

(defun phase-5-commit-everything ()
  (setq integration-test-phase "phase-5")
  (let ((line (commit-from-the-message-buffer
               #'skg-stage-and-commit-everything "integration commit of the rest")))
    (unless (string-match-p "^Committed 5 nodes, in alpha ([0-9a-f]+)\\.$" line)
      (skg-test-fail "The commit of everything reported %S" line))
    (unless (equal test-prompts
                   '("4 of 5 changed nodes are processed, 1 node changed in foreign skgrepos. Type yes to commit anyway: "))
      (skg-test-fail "The commit of everything asked %S" test-prompts))
    (test-pass "%s, after asking" line))
  (unless (string= (git-head-summary "owned/alpha") "integration commit of the rest")
    (skg-test-fail "alpha was not committed: HEAD is %S" (git-head-summary "owned/alpha")))
  (unless (string= (git-head-summary "owned/beta") "integration commit of the processed")
    (skg-test-fail "beta, with nothing left, was committed again: HEAD is %S"
                   (git-head-summary "owned/beta")))
  (unless (string= (git-head-summary "foreign/gamma") "Initial commit")
    (skg-test-fail "The foreign skgrepo was committed"))
  (unless (skg-test-wait-for
           (lambda ()
             (cl-every (lambda (b)
                         (let ((text (with-current-buffer b (buffer-string))))
                           (and (string-match-p "^\\* " text)
                                (not (string-match-p
                                      "(diff \\|changed)\\|changesetMarker\\|oldText\\|homeSkgrepoMove\\|acquiredFolder"
                                      text)))))
                       (diff-view-buffers)))
           10)
    (skg-test-fail "The buffers of the diff view did not keep their roots without their changes: %S"
                   (mapcar (lambda (b) (cons (buffer-name b)
                                             (with-current-buffer b (buffer-string))))
                           (diff-view-buffers))))
  (test-pass "Committed the rest in alpha, and the buffers keep their roots, unchanged"))

(defvar test-rerender-all-views-sent nil
  "Whether the rebuild's rerender of every view was asked for.")

(defun test-note-rerender-all-views-sent (&rest _)
  (setq test-rerender-all-views-sent t))

(defun phase-6-investigate-the-deleted-node ()
  (setq integration-test-phase "phase-6")
  ;; Reference d again, by hand, and have the server reread the files.
  (with-temp-file (expand-file-name "owned/alpha/r.skg" test-data-dir)
    (insert "pid: r\ntitle: the root\ncontains:\n- t\n- m\n- x\n- d\n"))
  (setq test-messages nil)
  (advice-add 'skg-request-rerender-all-views :after
              #'test-note-rerender-all-views-sent)
  (skg-rebuild-session-lifetime-stores)
  (unless (skg-test-wait-for
           (lambda ()
             (cl-some (lambda (m) (string-match-p "rebuilt successfully" m))
                      test-messages))
           30)
    (skg-test-fail "Timeout waiting for the rebuild"))
  (unless (skg-test-wait-for
           (lambda () (and test-rerender-all-views-sent
                           (not skg--stream-in-progress)))
           30)
    (skg-test-fail "Timeout waiting for the rerender of every view after the rebuild"))
  (advice-remove 'skg-request-rerender-all-views
                 #'test-note-rerender-all-views-sent)
  ;; The buffers of the diff view survive the rebuild, and r is a root
  ;; of one. A view request for r does not switch to it: a content
  ;; view of r opens beside them.
  (skg-request-single-root-content-view-from-id "r")
  (let ((view (skg-test-wait-for
               (lambda ()
                 (cl-find-if
                  (lambda (b)
                    (with-current-buffer b
                      (and (derived-mode-p 'skg-content-view-mode)
                           (not (string-match-p "diff-view: " (buffer-name b)))
                           (string-match-p "unknown (gnid d)" (buffer-string)))))
                  (buffer-list))))))
    (unless view (skg-test-fail "Timeout waiting for a view of r showing d as unknown"))
    (unless (diff-view-buffers)
      (skg-test-fail "The buffers of the diff view closed when the view of r opened"))
    (test-pass "A content view of r opened beside the buffers of the diff view")
    (switch-to-buffer view)
    (goto-char (point-min))
    (re-search-forward "unknown (gnid d)")
    (beginning-of-line)
    (skg-investigate-unknown-node))
  (let ((answer (skg-test-wait-for-buffer "*skg unknown node*" 20)))
    (unless answer (skg-test-fail "No investigation buffer"))
    (skg-test-wait-for
     (lambda () (with-current-buffer answer
                  (string-match-p "vanished at commit" (buffer-string)))))
    (let ((text (with-current-buffer answer (buffer-string))))
      (dolist (expected '("* d"
                          "title when last present: doomed"
                          "vanished at commit"
                          "integration commit"
                          "r (via contains)"))
        (unless (string-match-p (regexp-quote expected) text)
          (skg-test-fail "The investigation lacks %S:\n%s" expected text)))
      (test-pass "d's history:\n%s" text))))

;; The line of the current buffer that names a new node, or nil.
(defun new-node-line ()
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward "^\\*+ (skg [^\n]*(node added)" nil t)
      (line-number-at-pos))))

(defun phase-7-an-empty-follower-of-a-note-of-his-stands-in-its-flock-folder ()
  (setq integration-test-phase "phase-7")
  (switch-to-buffer (all-changes-buffer))
  (goto-char (point-min))
  (re-search-forward "(gnid t)")
  (beginning-of-line)
  (setq test-messages nil)
  (let ((roots-before (length (root-headline-positions))))
    (cl-letf (((symbol-function 'skg--completing-read-with-cycle)
               (lambda (&rest _) "beta")))
      (skg-follow-empty)
      (unless (skg-test-wait-for
               (lambda () (with-current-buffer (all-changes-buffer) (new-node-line)))
               20)
        (skg-test-fail "The new follower never appeared in the \"all changes\" buffer:\n%s"
                       (with-current-buffer (all-changes-buffer) (buffer-string)))))
    (skg-test-wait-for (lambda () (not skg--stream-in-progress)) 20)
    (set-buffer (all-changes-buffer))
    (let* ((follow-line (new-node-line))
           (follow-text (save-excursion (goto-char (point-min)) (forward-line (1- follow-line))
                                      (buffer-substring (line-beginning-position) (line-end-position))))
           (follow-gnid (progn (string-match "(gnid \\([^)]+\\))" follow-text)
                             (match-string 1 follow-text)))
           (occurrences (how-many (format "(gnid %s)" (regexp-quote follow-gnid))
                                  (point-min) (point-max)))
           (visited (check-the-walk-reaches-every-unprocessed-change
                     "the \"all changes\" buffer after an empty follower of t")))
      (unless (string-match-p "\\`\\*\\*+ " follow-text)
        (skg-test-fail "The new follower is a root, not a member of t's flock folder: %s" follow-text))
      (when (string-match-p "writeProtected" follow-text)
        (skg-test-fail "The new follower is write-protected in t's flock folder: %s" follow-text))
      (unless (= occurrences 1)
        (skg-test-fail "The new follower is drawn %d times, not once:\n%s" occurrences (buffer-string)))
      (unless (= (length (root-headline-positions)) roots-before)
        (skg-test-fail "The empty follower changed the roots:\n%s" (buffer-string)))
      (unless (memq follow-line visited)
        (skg-test-fail "C-c n c u passed the new follower on line %d, visiting %S:\n%s"
                       follow-line visited (buffer-string)))
      (test-pass "The new follower stands in t's flock folder, editable, its only occurrence, visited there"))))

(defun run-all-tests ()
  (message "=== SKG Diff View Integration Test ===")
  (phase-1-open-the-diff-view)
  (phase-1b-a-follow-reached-through-someone-elses-notes)
  (phase-2-mark-and-unmark)
  (phase-3-commit-the-processed)
  (phase-4-mark-everything-but-t)
  (phase-5-commit-everything)
  (phase-6-investigate-the-deleted-node)
  (phase-7-an-empty-follower-of-a-note-of-his-stands-in-its-flock-folder)
  (message "")
  (test-pass "All diff-view tests passed!")
  (kill-emacs 0))

(progn
  (skg-test-arm-timeout 180 'integration-test-phase)
  (run-all-tests))
