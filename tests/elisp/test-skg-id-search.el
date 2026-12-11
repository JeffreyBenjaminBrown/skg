;;; test-skg-id-search.el --- Tests for skg-id-search functions

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'skg-id-search)
(require 'skg-linkstack)

(defconst test-skg-id-navigation-buffer
  (concat "* no id\n"
          "* (skg node (gnid 1)) 1 has a [[id:2][link to 2]]\n"
          "* (skg node (gnid 2)) 2\n"
          "* no id\n")
  "Test buffer for skg-next-id and skg-prev-id tests.")

(defconst test-skg-id-navigation-line2-paren
  (with-temp-buffer
    (insert test-skg-id-navigation-buffer)
    (goto-char (point-min))
    (forward-line 1)
    (search-forward "(")
    (1- (point)))
  "Position of first paren on line 2 of test-skg-id-navigation-buffer.")

(defconst test-skg-id-navigation-line2-bracket
  (with-temp-buffer
    (insert test-skg-id-navigation-buffer)
    (goto-char (point-min))
    (forward-line 1)
    (search-forward "[")
    (1- (point)))
  "Position of first bracket on line 2 of test-skg-id-navigation-buffer.")

(defconst test-skg-id-navigation-line3-paren
  (with-temp-buffer
    (insert test-skg-id-navigation-buffer)
    (goto-char (point-min))
    (forward-line 2)
    (search-forward "(")
    (1- (point)))
  "Position of first paren on line 3 of test-skg-id-navigation-buffer.")

(ert-deftest test-skg-next-id ()
  "Test forward navigation between ID occurrences."
  (with-temp-buffer
    (insert test-skg-id-navigation-buffer)
    (goto-char (point-min))
    (skg-next-id)
    (should (equal (point) test-skg-id-navigation-line2-paren))
    (skg-next-id)
    (should (equal (point) test-skg-id-navigation-line2-bracket))
    (skg-next-id)
    (should (equal (point) test-skg-id-navigation-line3-paren))
    (let (( pos-before (point) ))
      (skg-next-id)
      (should (equal (point) pos-before)) )))

(ert-deftest test-skg-prev-id ()
  "Test backward navigation between ID occurrences."
  (with-temp-buffer
    (insert test-skg-id-navigation-buffer)
    (goto-char (point-max))
    (skg-prev-id)
    (should (equal (point) test-skg-id-navigation-line3-paren))
    (skg-prev-id)
    (should (equal (point) test-skg-id-navigation-line2-bracket))
    (skg-prev-id)
    (should (equal (point) test-skg-id-navigation-line2-paren))
    (let (( pos-before (point) ))
      (skg-prev-id)
      (should (equal (point) pos-before)) )))

(ert-deftest test-skg-push-id ()
  "Test that skg-push-id pushes the metadata ID from the current line."
  (setq skg-linkstack nil)
  (with-temp-buffer
    (insert "* (skg node (gnid 1)) [[id:2][link to 2]]\n")
    (insert "* (skg node (gnid 3)) [[id:2][link to 4]] hello [[id:2][link to 5]]\n")
    (insert "* (skg (fake metadata]] [[id:fake-link) (]]\n")
    (insert "* (skg node (gnid 6)) just a title\n")
    (insert "* (skg node (gnid 7)) [[id:8][link to 8]]\n")
    (let* (( line3-start
             (progn (goto-char (point-min))
                    (forward-line 2)
                    (point)) )
           ( line3-end (line-end-position) ))
      (progn ;; Anywhere on a metadata line pushes that line's metadata ID
        (dolist (gnid '("1" "3" "6" "7"))
          (let (( len-before (length skg-linkstack) ))
            (goto-char (point-min))
            (search-forward (format "(skg node (gnid %s))" gnid))
            (skg-push-id)
            (should (equal (length skg-linkstack) (1+ len-before)))
            (should (equal (caar skg-linkstack) gnid)) )) )
      (progn ;; From the title area, still finds metadata ID
        (let (( len-before (length skg-linkstack) ))
          (goto-char (point-min))
          (search-forward "just a title")
          (backward-char 5)
          (skg-push-id)
          (should (equal (length skg-linkstack) (1+ len-before)))
          (should (equal (car skg-linkstack) '("6" "just a title"))) ))
      (let (( len-before (length skg-linkstack) )) ;; Line 3: fake metadata — should not push
        (dotimes (_ 3)
          (goto-char (+ line3-start
                        (random (- line3-end line3-start))))
          (skg-push-id)
          (should (equal (length skg-linkstack) len-before)) )) )))

(ert-deftest test-skg-push-id-on-inline-link ()
  "When point is on an inline [[id:X][label]] link inside a headline,
skg-push-id should push the link's ID and the link's label,
not the headline's metadata ID and title."
  (setq skg-linkstack nil)
  (with-temp-buffer
    (org-mode)
    (insert "* (skg node (gnid outer-id)) outer headline with [[id:inner-id][inner label]] inside\n")
    ;; Move point onto the inline link.
    (goto-char (point-min))
    (search-forward "inner label")
    (backward-char 5) ;; somewhere inside the label
    (skg-push-id)
    (should (equal (length skg-linkstack) 1))
    (should (equal (car skg-linkstack)
                   '("inner-id" "inner label"))) ))

(ert-deftest test-skg-push-id-and-view-stack ()
  "Test pushing IDs from a buffer and viewing the stack."
  (setq skg-linkstack nil)
  (with-temp-buffer
    (org-mode)
    (insert "* (skg node (gnid a)) a\n")
    (insert "** (skg node (gnid b)) b has a [[id:a][link to a]]\n")
    (insert "* (skg node (gnid c)) c\n")
    (progn ;; Push from start of buffer (line 1, id=a)
      (goto-char (point-min))
      (skg-push-id))
    (progn ;; Push from last char of line 2 (id=b)
      (goto-char (point-min))
      (forward-line 1)
      (end-of-line)
      (skg-push-id))
    (should (equal (length skg-linkstack) 2))
    (should (equal (car skg-linkstack) '("b" "b has a [[id:a][link to a]]")))
    (should (equal (cadr skg-linkstack) '("a" "a"))) ))

(ert-deftest test-skg-validate-linkstack-buffer_valid-input ()
  "Test skg-validate-linkstack-buffer with valid inputs."
  (with-temp-buffer ;; Single headline
    (insert "* (skg node (gnid the-id) writeProtected) the label\n")
    (should (equal (skg-validate-linkstack-buffer)
                   '(success (("the-id" "the label"))) )))
  (dolist (content '( "*   (skg node (gnid id) writeProtected)   label\n" ;; spaces are ignored
                      "* (skg node (gnid id)) label" )) ;; no final newline
    (with-temp-buffer
      (insert content)
      (should (equal (skg-validate-linkstack-buffer)
                     '(success (("id" "label")))))))
  (dolist (content '( "" "\n" "\n\n" " \n" " \n \n" )) ;; an empty stack
    (with-temp-buffer
      (insert content)
      (should (equal (skg-validate-linkstack-buffer) '(success nil)))))
  (with-temp-buffer ;; Two headlines. First headline = head of stack.
    (insert "* (skg node (gnid the-id) writeProtected) the label\n")
    (insert "\n")
    (insert "* (skg node (gnid id-2)) label 2\n")
    (should (equal (skg-validate-linkstack-buffer)
                   '(success ( ("the-id" "the label")
                               ("id-2" "label 2") )))) ))

(ert-deftest test-skg-validate-linkstack-buffer_invalid-input ()
  "Test skg-validate-linkstack-buffer rejects invalid inputs."
  (with-temp-buffer ;; Text before first headline
    (insert "Hello!\n")
    (insert "* (skg node (gnid okay-id)) okay\n")
    (should (equal (skg-validate-linkstack-buffer)
                   '(error "content before first headline"))) )
  (with-temp-buffer ;; looks like a headline but has no title
    (insert "* \n")
    (should (eq (car (skg-validate-linkstack-buffer)) 'error)) )
  (with-temp-buffer ;; Headline whose metadata names no note
    (insert "* (skg node (gnid okay-id)) okay\n")
    (insert "* label without ID\n")
    (should (equal (skg-validate-linkstack-buffer)
                   '(error "headline 'label without ID' names no note: its metadata must be (skg node (gnid ID) ...)"))) )
  (with-temp-buffer ;; The ID in the body, as the stack once wrote it
    (insert "* (skg node (gnid okay-id)) okay\n")
    (insert "  an-id\n")
    (should (equal (skg-validate-linkstack-buffer)
                   '(error "headline 'okay' has text below it; an element is its headline alone"))) ))

(ert-deftest test-skg--format-linkstack-as-org ()
  "Test that skg--format-linkstack-as-org produces correct org format."
  (let (( skg-linkstack nil )) ;; Empty stack
    (should (equal (skg--format-linkstack-as-org) "")) )
  (let (( skg-linkstack '(("id-1" "label one")) )) ;; Single item
    (should (equal (skg--format-linkstack-as-org)
                   "* (skg node (gnid id-1) writeProtected) label one")) )
  (let (( skg-linkstack '(("id-2" "second") ("id-1" "first")) )) ;; Two items
    ;; Head of stack (most recent) appears first in buffer
    (should (equal (skg--format-linkstack-as-org)
                   (concat "* (skg node (gnid id-2) writeProtected) second\n"
                           "* (skg node (gnid id-1) writeProtected) first"))) ))

(ert-deftest test-skg-paste-node ()
  "Test that skg-paste-node inserts a write-protected node without popping."
  (let (( skg-linkstack '(("id-1" "Title from stack")) ))
    (with-temp-buffer
      (org-mode)
      (skg-paste-node)
      (should (equal (buffer-string)
                     "* (skg node (gnid id-1) writeProtected) Title from stack\n"))
      (should (equal skg-linkstack '(("id-1" "Title from stack")) )) )))

(ert-deftest test-skg-pop-node ()
  "Test that skg-pop-node inserts a write-protected node and pops the stack."
  (let (( skg-linkstack '(("id-2" "Second")
                         ("id-1" "First")) ))
    (with-temp-buffer
      (org-mode)
      (skg-pop-node)
      (should (equal (buffer-string)
                     "* (skg node (gnid id-2) writeProtected) Second\n"))
      (should (equal skg-linkstack '(("id-1" "First")) )) )))

(ert-deftest test-skg-paste-node-after-typed-stars ()
  "If point is after headline stars, insert only node metadata and title."
  (let (( skg-linkstack '(("id-1" "Title from stack")) ))
    (with-temp-buffer
      (org-mode)
      (insert "** ")
      (skg-paste-node)
      (should (equal (buffer-string)
                     "** (skg node (gnid id-1) writeProtected) Title from stack")) )))

;; In a view, paste-node requests an editable view unless the buffer
;; already has a writable (or editable-requesting) occurrence.
(defun skg-test--paste-node-in-view (existing-text)
  "Paste id-1 at the end of a view containing EXISTING-TEXT.
Return (BUFFER-TEXT . LAST-MESSAGE)."
  (let (( skg-linkstack '(("id-1" "Title from stack")) )
        ( last-message nil ))
    (with-temp-buffer
      (org-mode)
      (setq-local skg-view-id "test-view")
      (insert existing-text)
      (cl-letf (( (symbol-function 'message)
                  (lambda (fmt &rest args)
                    (setq last-message (apply #'format fmt args))) ))
        (skg-paste-node))
      (cons (buffer-string) last-message)) ))

(ert-deftest test-skg-paste-node-in-view-requests-editable-view ()
  "With no writable occurrence present, the paste requests a editable view."
  (let (( result (skg-test--paste-node-in-view
                  "* (skg node (gnid id-1) writeProtected) Elsewhere\n") ))
    (should (equal (car result)
                   (concat "* (skg node (gnid id-1) writeProtected) Elsewhere\n"
                           "* (skg node (gnid id-1) writeProtected (viewRequests editableView)) Title from stack\n")))
    (should (null (cdr result))) ))

(ert-deftest test-skg-paste-node-in-view-beside-writable-occurrence ()
  "With a writable occurrence present, the paste stays write-protected and says why."
  (let (( result (skg-test--paste-node-in-view
                  "* (skg node (gnid id-1) (skgRepos (nodeRepo main))) Writable\n") ))
    (should (equal (car result)
                   (concat "* (skg node (gnid id-1) (skgRepos (nodeRepo main))) Writable\n"
                           "* (skg node (gnid id-1) writeProtected) Title from stack\n")))
    (should (equal (cdr result)
                   "NOTE: Pasting node write-protected because a writable occurrence is already present in this same buffer.")) ))

(ert-deftest test-skg-paste-node-in-view-twice ()
  "A pending editable view request counts as a writable occurrence."
  (let (( result (skg-test--paste-node-in-view
                  "* (skg node (gnid id-1) writeProtected (viewRequests editableView)) First\n") ))
    (should (string-suffix-p
             "\n* (skg node (gnid id-1) writeProtected) Title from stack\n"
             (car result)))
    (should (string-prefix-p "NOTE:" (cdr result))) ))

(ert-deftest test-skg-view-linkstack ()
  "Test that skg-view-linkstack creates buffer with correct content."
  (let (( skg-linkstack '(("uuid-123" "My Node")) ))
    (skg-view-linkstack)
    (should (equal (buffer-name) "*skg-linkstack*"))
    (should (equal (buffer-string)
                   "* (skg node (gnid uuid-123) writeProtected) My Node"))
    (should skg-linkstack-mode)
    (kill-buffer "*skg-linkstack*") ))

(ert-deftest test-skg-view-linkstack-again-keeps-unsaved-edits-unless-told ()
  "Reopening the stack buffer while it has unsaved edits asks first: on
no it keeps them, on yes it redraws the stack. Reopening leaves one set
of herald overlays, not one per opening."
  (unless (eq heralds-metadata-drawer #'skg-test--draw-metadata)
    ;; the whole suite draws by the script already
    (skg-test-install-herald-script))
  (let (( skg-linkstack '(("uuid-123" "My Node")) ))
    (skg-view-linkstack)
    (should heralds-minor-mode)
    (let (( overlays-once (length (overlays-in (point-min) (point-max))) ))
      (should (> overlays-once 0))
      (skg-view-linkstack)
      (skg-view-linkstack)
      (should (= (length (overlays-in (point-min) (point-max)))
                 overlays-once)))
    (goto-char (point-max))
    (insert "\n* (skg node (gnid typed)) typed")
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil)))
      (skg-view-linkstack))
    (should (string-match-p "typed" (buffer-string)))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
      (skg-view-linkstack))
    (should (equal (buffer-string)
                   "* (skg node (gnid uuid-123) writeProtected) My Node"))
    (kill-buffer "*skg-linkstack*") ))

(ert-deftest test-skg--save-linkstack-buffer-is-a-command ()
  "skg--save-linkstack-buffer is bound to C-x C-s in skg-linkstack-mode.
For that binding to work, the function must satisfy `commandp'
(i.e. it must have an `interactive' form)."
  (should (commandp 'skg--save-linkstack-buffer)))

(ert-deftest test-skg--save-linkstack-buffer ()
  "Test that saving the linkstack buffer updates skg-linkstack."
  (let (( skg-linkstack '(("old-id" "old label")) ))
    (skg-view-linkstack)
    (erase-buffer)
    (insert "* (skg node (gnid new-id)) new label\n* (skg node (gnid another-id)) another\n")
    (skg--save-linkstack-buffer)
    ;; First headline = head of stack
    (should (equal skg-linkstack
                   '( ("new-id" "new label")
                      ("another-id" "another") )))
    (kill-buffer "*skg-linkstack*") ))

(ert-deftest test-skg--save-linkstack-buffer-narrowed-reads-the-whole-stack ()
  "Saving the linkstack buffer while it is narrowed to one tree (C-x n
s) reads every tree, not only the visible one, and keeps the narrowing."
  (let (( skg-linkstack nil ))
    (skg-view-linkstack)
    (erase-buffer)
    (insert "* (skg node (gnid a)) A\n* (skg node (gnid b)) B\n* (skg node (gnid c)) C\n")
    (goto-char (point-min))
    (search-forward "(gnid b)")
    (org-narrow-to-subtree)
    (skg--save-linkstack-buffer)
    (should (equal skg-linkstack '(("a" "A") ("b" "B") ("c" "C"))))
    (should (buffer-narrowed-p))
    (kill-buffer "*skg-linkstack*") ))

(progn ;; skg-nearest-id in a raw .skg file: bare
  ;; UUIDs count, and nearest means nearest, with ambiguity between.
  (defconst test-skg--uuid-a "11111111-1111-4111-8111-111111111111")
  (defconst test-skg--uuid-b "22222222-2222-4222-8222-222222222222")

  (defun test-skg--nearest-in-file-buffer (line after &optional before)
    "In a `skg-file-minor-mode' buffer holding LINE, put point after
the first occurrence of AFTER (or at buffer start), then return
`skg-nearest-id'. With BEFORE, point lands before that text instead."
    (with-temp-buffer
      (insert line)
      (setq-local skg-file-minor-mode t)
      (goto-char (point-min))
      (cond
       (before (search-forward before) (goto-char (match-beginning 0)))
       (after (search-forward after)))
      (skg-nearest-id)))

  (ert-deftest test-nearest-id-in-skg-file-single-id-anywhere ()
    "One ID on the line: found from anywhere on the line."
    (should (equal (test-skg--nearest-in-file-buffer
                    (concat "pid: " test-skg--uuid-a "\n") "pid:")
                   (cons test-skg--uuid-a test-skg--uuid-a)))
    (should (equal (test-skg--nearest-in-file-buffer
                    (concat "pid: " test-skg--uuid-a "\n") nil)
                   (cons test-skg--uuid-a test-skg--uuid-a))))

  (ert-deftest test-nearest-id-in-skg-file-picks-closest-side ()
    "All IDs on one side of point: the closest wins."
    ;; Point at end of line: both IDs are left; B (the later) is closer.
    (should (equal (test-skg--nearest-in-file-buffer
                    (concat "x " test-skg--uuid-a " " test-skg--uuid-b " tail")
                    "tail")
                   (cons test-skg--uuid-b test-skg--uuid-b)))
    ;; Point at start: both are right; A (the earlier) is closer.
    (should (equal (test-skg--nearest-in-file-buffer
                    (concat "x " test-skg--uuid-a " " test-skg--uuid-b " tail")
                    nil)
                   (cons test-skg--uuid-a test-skg--uuid-a))))

  (ert-deftest test-nearest-id-in-skg-file-between-two-is-ambiguous ()
    "Point strictly between two IDs: ambiguous, visit nothing."
    (should (eq (test-skg--nearest-in-file-buffer
                 (concat "x " test-skg--uuid-a " gap " test-skg--uuid-b)
                 nil "gap")
                'ambiguous)))

  (ert-deftest test-nearest-id-in-skg-file-on-id-wins ()
    "Point directly on an ID beats proximity and ambiguity."
    (should (equal (test-skg--nearest-in-file-buffer
                    (concat "x " test-skg--uuid-a " " test-skg--uuid-b)
                    "1111-1111")
                   (cons test-skg--uuid-a test-skg--uuid-a)))))

(provide 'test-skg-id-search)

(ert-deftest test-skg-id-and-repo-of-a-ghost ()
  "A ghost's metadata yields its id, from '(gnid X)', and its repo,
from '(skgRepos (nodeRepo R))'."
  (let ((sexp '(skg ghost (gnid gone) (skgRepos (nodeRepo main)) (diff (node removed) (rel removed)))))
    (should (skg--metadata-sexp-contains-id-p sexp))
    (should (equal (skg--extract-id-from-metadata-sexp sexp) "gone"))
    (should (equal (skg--extract-repo-from-metadata-sexp sexp) "main"))))

;;; Finding a headline by its viewnode ID

(defconst test-skg-goto-viewnode-id-buffer
  (concat "* (skg (vnid 0a) node (gnid 1) (skgRepos (nodeRepo main))) 1\n"
          "** (skg (vnid 0bc) node (gnid 2) (skgRepos (nodeRepo main))) 2\n"
          "** (skg (vnid 0b) node (gnid 3) (skgRepos (nodeRepo main))) 3\n"
          "body text mentioning (vnid 0d)\n"
          "* (skg node (gnid 4) (skgRepos (nodeRepo main))) 4 typed\n")
  "Test buffer for `skg-goto-viewnode-id'.")

(defun test-skg--line-start-of (text)
  "Where the line of the current buffer containing TEXT starts."
  (save-excursion
    (goto-char (point-min))
    (search-forward text)
    (line-beginning-position)))

(ert-deftest test-skg-goto-viewnode-id-finds-the-headline ()
  "Point moves to the start of the headline carrying the viewnode ID,
whose folded parent opens; an ID that a longer one begins with is
not matched by it, and heralds hiding the metadata do not hide it
from the search."
  (with-temp-buffer
    (org-mode)
    (insert test-skg-goto-viewnode-id-buffer)
    (skg-test-install-herald-script)
    (heralds-minor-mode 1)
    (goto-char (point-min))
    (org-cycle) ;; fold the first headline's subtree
    (let (( target (test-skg--line-start-of "(skg (vnid 0b) node") ))
      (should (equal (skg-goto-viewnode-id "0b") target))
      (should (equal (point) target))
      (should-not (invisible-p (point))))))

(ert-deftest test-skg-goto-viewnode-id-without-a-match-stays ()
  "An ID no headline carries leaves point where it was: a viewnode ID
in body text does not count."
  (with-temp-buffer
    (org-mode)
    (insert test-skg-goto-viewnode-id-buffer)
    (goto-char (point-max))
    (dolist (absent '("0d" "zz" "0"))
      (should-not (skg-goto-viewnode-id absent))
      (should (equal (point) (point-max))))))

(ert-deftest test-skg-goto-viewnode-id-keybinding ()
  "C-c g v finds the headline a message names."
  (require 'skg-keymaps-and-aliases)
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c g v"))
              'skg-goto-viewnode-id)))

(ert-deftest test-skg-goto-follows-a-link-whose-label-holds-a-bracket ()
  "A label may hold a single \"]\", as in a link to a note titled
\"[Claude] a title\". With point in such a label, the goto visits the
link's target, not the headline's own node; the label is read whole;
and `skg-next-id' and `skg-prev-id' stop at the link."
  (let (( asked nil ))
    (cl-letf (( (symbol-function 'skg-request-single-root-content-view-from-id)
                (lambda (gnid &rest _) (push gnid asked)) )
              ( (symbol-function 'message) #'ignore ))
      (with-temp-buffer
        (insert "* (skg node (gnid mentioner)) "
                "[[id:mentioned][[Claude] a title]] and [[id:other][o]]\n")
        (goto-char (point-min))
        (search-forward "a title")
        (backward-char 3)
        (should (equal (skg--point-in-link-p)
                       '("mentioned" . "[Claude] a title")))
        (should (skg-goto-most-focused))
        (search-forward "[[id:other][")
        (should (equal (skg--point-in-link-p) '("other" . "o")))
        (goto-char (point-min))
        (search-forward "(skg")
        (skg-next-id)
        (should (looking-at-p "\\[\\[id:mentioned\\]"))
        ;; A backward search finds no link that reaches point, so from
        ;; the line's end, where the second link ends, it finds the first.
        (end-of-line)
        (skg-prev-id)
        (should (looking-at-p "\\[\\[id:mentioned\\]"))))
    (should (equal asked '("mentioned")))))

;;; The three gotos differ in the occurrence they ask to reuse

(ert-deftest test-skg-gotos-ask-to-reuse-the-occurrence-they-name ()
  "skg-goto-most-focused, skg-goto-least-focused and skg-goto-by-id ask
the server to reuse an occurrence anywhere in an open view;
skg-goto-as-root asks for none, so only a root is reused. The request
string carries the choice."
  (let (( asked nil ))
    (cl-letf (( (symbol-function 'skg-request-single-root-content-view-from-id)
                (lambda (gnid &rest rest) (push (list gnid (nth 4 rest)) asked)) )
              ( (symbol-function 'message) #'ignore ))
      (with-temp-buffer
        (insert "* (skg node (gnid 1)) one\n")
        (goto-char (point-min))
        (should (skg-goto-most-focused))
        (should (skg-goto-least-focused))
        (should (skg-goto-as-root))
        (should (skg-goto-by-id "2"))
        (should (skg-goto-by-id "2" t))))
    (should (equal (reverse asked)
                   '(("1" most-focused) ("1" least-focused) ("1" nil)
                     ("2" most-focused) ("2" nil)))))
  (should (string-match-p
           "(reuse-occurrence \\. \"most-focused\")"
           (skg--single-root-view-request-string "1" "v" nil 'most-focused)))
  (should-not (string-match-p
               "reuse-occurrence"
               (skg--single-root-view-request-string "1" "v"))))

(ert-deftest test-skg-goto-keybindings ()
  "C-c g RET and C-c C-o go to the most focused occurrence, C-c g l to
the least focused, C-c g r to a root; with G, the buffer left is closed."
  (require 'skg-keymaps-and-aliases)
  (dolist (map (list skg-content-view-mode-map skg-file-minor-mode-map
                     skg-report-mode-map))
    (should (eq (lookup-key map (kbd "C-c g RET")) 'skg-goto-most-focused))
    (should (eq (lookup-key map (kbd "C-c G RET"))
                'skg-goto-most-focused-and-close-this))
    (should (eq (lookup-key map (kbd "C-c g l")) 'skg-goto-least-focused))
    (should (eq (lookup-key map (kbd "C-c g r")) 'skg-goto-as-root))
    (should (eq (lookup-key map (kbd "C-c G r"))
                'skg-goto-as-root-and-close-this)))
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c C-o"))
              'skg-goto-most-focused)))

;;; "And close this": close only when the goto went somewhere

(defmacro test-skg--with-requests-recorded (requested &rest body)
  "Run BODY with view requests recorded into the list REQUESTED
\(a symbol bound around BODY) instead of sent, and messages silenced."
  (declare (indent 1))
  `(let (( ,requested nil ))
     (cl-letf (( (symbol-function 'skg-request-single-root-content-view-from-id)
                 (lambda (gnid &rest _) (push gnid ,requested)) )
               ( (symbol-function 'message) #'ignore ))
       ,@body)))

(defun test-skg--view-buffer-with (text)
  "A fresh buffer holding TEXT, marked as a view, point at its start."
  (let (( buf (generate-new-buffer "test-skg-close-this") ))
    (with-current-buffer buf
      (insert text)
      (setq skg-view-id "test-view")
      (set-buffer-modified-p nil)
      (goto-char (point-min)))
    buf))

(ert-deftest test-skg-goto-most-focused-and-close-this-without-an-id-keeps-the-buffer ()
  "On a line with no ID (an alias headline, say) nothing is requested
and the buffer stays, though the line above has an ID."
  (let (( buf (test-skg--view-buffer-with
               (concat "* (skg node (gnid 0)) zero\n"
                       "** an alias, without metadata\n")) ))
    (unwind-protect
        (test-skg--with-requests-recorded requested
          (with-current-buffer buf
            (forward-line 1)
            (skg-goto-most-focused-and-close-this))
          (should (null requested))
          (should (buffer-live-p buf)))
      (kill-buffer buf))))

(ert-deftest test-skg-goto-most-focused-and-close-this-with-an-id-closes-a-clean-buffer ()
  "On a line with an ID the view is requested and a clean buffer is
closed without a question."
  (let (( buf (test-skg--view-buffer-with "* (skg node (gnid 1)) one\n") ))
    (test-skg--with-requests-recorded requested
      (cl-letf (( (symbol-function 'yes-or-no-p)
                  (lambda (&rest _) (error "Asked about a clean buffer")) ))
        (with-current-buffer buf (skg-goto-most-focused-and-close-this)))
      (should (equal requested '("1")))
      (should-not (buffer-live-p buf)))))

(ert-deftest test-skg-goto-most-focused-and-close-this-asks-about-unsaved-edits ()
  "A buffer with unsaved edits is closed only on yes; on no it stays,
and the view is requested either way."
  (dolist (answer '(nil t))
    (let (( buf (test-skg--view-buffer-with "* (skg node (gnid 1)) one\n") )
          ( asked nil ))
      (with-current-buffer buf
        (goto-char (point-max))
        (insert "typed")
        (goto-char (point-min)))
      (unwind-protect
          (test-skg--with-requests-recorded requested
            (cl-letf (( (symbol-function 'yes-or-no-p)
                        (lambda (prompt) (setq asked prompt) answer) ))
              (with-current-buffer buf (skg-goto-most-focused-and-close-this)))
            (should (equal requested '("1")))
            (should (equal asked
                           "This view has unsaved edits. Close it anyway? "))
            (should (eq (buffer-live-p buf) (not answer))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest test-skg-goto-most-focused-and-close-this-asks-before-the-request ()
  "The question about unsaved edits comes before the request is sent,
so no view can arrive while it waits; on no the request is still sent
and the buffer stays."
  (dolist (answer '(nil t))
    (let (( buf (test-skg--view-buffer-with "* (skg node (gnid 1)) one\n") )
          ( requested-when-asked 'not-asked ))
      (with-current-buffer buf
        (goto-char (point-max)) (insert "typed") (goto-char (point-min)))
      (unwind-protect
          (test-skg--with-requests-recorded requested
            (cl-letf (( (symbol-function 'yes-or-no-p)
                        (lambda (_) (setq requested-when-asked requested)
                          answer) ))
              (with-current-buffer buf (skg-goto-most-focused-and-close-this)))
            (should (null requested-when-asked))
            (should (equal requested '("1")))
            (should (eq (buffer-live-p buf) (not answer))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest test-skg-goto-most-focused-and-close-this-does-not-ask-about-a-buffer-with-nothing-to-save ()
  "A modified buffer that is neither a view nor visits a file (dired
after a mark, say) is closed without a question."
  (let (( buf (generate-new-buffer "test-skg-nothing-to-save") ))
    (with-current-buffer buf
      (insert "* (skg node (gnid 1)) one\n")
      (goto-char (point-min)))
    (should (buffer-modified-p buf))
    (unwind-protect
        (test-skg--with-requests-recorded requested
          (cl-letf (( (symbol-function 'yes-or-no-p)
                      (lambda (&rest _) (error "Asked about a buffer with nothing to save")) ))
            (with-current-buffer buf (skg-goto-most-focused-and-close-this)))
          (should (equal requested '("1")))
          (should-not (buffer-live-p buf)))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest test-skg-goto-most-focused-and-close-this-keeps-the-modified-flag-when-the-kill-is-refused ()
  "When something refuses the kill after yes (server.el for a buffer
with clients, say), the buffer keeps its edits marked unsaved."
  (let (( buf (test-skg--view-buffer-with "* (skg node (gnid 1)) one\n") ))
    (with-current-buffer buf
      (goto-char (point-max))
      (insert "typed")
      (goto-char (point-min))
      (add-hook 'kill-buffer-query-functions #'ignore nil t))
    (unwind-protect
        (test-skg--with-requests-recorded requested
          (cl-letf (( (symbol-function 'yes-or-no-p) (lambda (_) t) ))
            (with-current-buffer buf (skg-goto-most-focused-and-close-this)))
          (should (equal requested '("1")))
          (should (buffer-live-p buf))
          (should (buffer-modified-p buf)))
      (with-current-buffer buf
        (remove-hook 'kill-buffer-query-functions #'ignore t))
      (kill-buffer buf))))

(ert-deftest test-skg-goto-by-id-and-close-this-with-a-blank-id ()
  "A blank or whitespace ID sends nothing and closes nothing."
  (let (( buf (test-skg--view-buffer-with "* (skg node (gnid 1)) one\n") ))
    (unwind-protect
        (test-skg--with-requests-recorded requested
          (with-current-buffer buf
            (skg-goto-by-id-and-close-this "")
            (skg-goto-by-id-and-close-this "  "))
          (should (null requested))
          (should (buffer-live-p buf)))
      (kill-buffer buf))))

(ert-deftest test-skg-goto-in-magit-and-close-this-without-metadata-keeps-the-buffer ()
  "With no node metadata on the line, no file path is requested and
the buffer stays."
  (require 'skg-request-file-path)
  (let (( buf (test-skg--view-buffer-with "* an alias, without metadata\n") )
        ( path-requested nil ))
    (unwind-protect
        (cl-letf (( (symbol-function 'skg--request-file-path-with-handler)
                    (lambda (&rest _) (setq path-requested t)) )
                  ( (symbol-function 'message) #'ignore ))
          (with-current-buffer buf
            (skg-goto-in-magit-and-close-this)
            (skg-goto-in-magit-parent-and-close-this))
          (should-not path-requested)
          (should (buffer-live-p buf)))
      (kill-buffer buf))))

;;; skg-goto-most-focused on a file or web link

(ert-deftest test-skg-goto-on-a-file-link-opens-the-file ()
  "With point inside a file: link, skg-goto-most-focused opens the file and requests
no view; with point elsewhere on the same headline, it visits the
headline's node. C-c G RET on the link closes the view it left."
  (let* (( file (make-temp-file "test-skg-goto-file-link" nil ".txt" "linked\n") )
         ( text (format "* (skg node (gnid 1)) see [[file:%s][the file]] here\n"
                        file) )
         ( buf (test-skg--view-buffer-with text) ))
    (unwind-protect
        (test-skg--with-requests-recorded requested
          (with-current-buffer buf
            (org-mode)
            (setq skg-view-id "test-view")
            (search-forward "the file")
            (should (skg-goto-most-focused)))
          (should (null requested))
          (should (get-file-buffer file))
          (kill-buffer (get-file-buffer file))
          (with-current-buffer buf
            (goto-char (point-min))
            (search-forward "see")
            (should (skg-goto-most-focused)))
          (should (equal requested '("1")))
          (should-not (get-file-buffer file))
          (with-current-buffer buf
            (goto-char (point-min))
            (search-forward "[[file")
            (skg-goto-most-focused-and-close-this))
          (should (get-file-buffer file))
          (should-not (buffer-live-p buf)))
      (when (buffer-live-p buf) (kill-buffer buf))
      (when (get-file-buffer file) (kill-buffer (get-file-buffer file)))
      (delete-file file))))

(ert-deftest test-skg-goto-on-a-web-link-browses-it ()
  "With point inside an https: link, skg-goto-most-focused hands it to the browser;
an id: link is still visited as a node, and point just past a link
is not on it."
  (let (( buf (test-skg--view-buffer-with
               (concat "* (skg node (gnid 1)) [[https://example.com/x][web]] "
                       "[[id:2][two]] end\n")) )
        ( browsed nil ))
    (unwind-protect
        (test-skg--with-requests-recorded requested
          (cl-letf (( (symbol-function 'browse-url)
                      (lambda (url &rest _) (push url browsed)) ))
            (with-current-buffer buf
              (org-mode)
              (search-forward "web")
              (should (skg-goto-most-focused))
              (should (equal browsed '("https://example.com/x")))
              (should (null requested))
              (search-forward "two")
              (skg-goto-most-focused)
              (should (equal requested '("2")))
              (goto-char (point-min))
              (search-forward "[[https://example.com/x][web]]")
              (skg-goto-most-focused) ;; on the space after the link: the nearest ID
              (should (equal browsed '("https://example.com/x")))
              (should (equal (length requested) 2)))))
      (kill-buffer buf))))

;;; In dired, C-c g RET visits the note of a .skg file

(ert-deftest test-skg-dired-goto-visits-the-line-s-skg-file ()
  "On a .skg file's line, wherever point is on it, skg-dired-goto
visits the node its name names; on another file's line it says so and
visits nothing; C-c G RET also kills the dired buffer. Both keys are
bound in dired."
  (require 'dired)
  (require 'skg-keymaps-and-aliases)
  (let* (( dir (make-temp-file "test-skg-dired-goto" t) )
         ( gnid "557a869b-02ba-4c59-a5d3-5fb469a12353" )
         ( said nil )
         ( dired-buffer nil ))
    (unwind-protect
        (progn
          (write-region "" nil (expand-file-name (concat gnid ".skg") dir))
          (write-region "" nil (expand-file-name "notes.txt" dir))
          (setq dired-buffer (dired-noselect dir))
          (should (eq (lookup-key dired-mode-map (kbd "C-c g RET"))
                      'skg-dired-goto))
          (should (eq (lookup-key dired-mode-map (kbd "C-c G RET"))
                      'skg-dired-goto-and-close-this))
          (should (eq (lookup-key dired-mode-map (kbd "C-c g r"))
                      'skg-dired-goto-as-root))
          (should (eq (lookup-key dired-mode-map (kbd "C-c G r"))
                      'skg-dired-goto-as-root-and-close-this))
          (test-skg--with-requests-recorded requested
            (cl-letf (( (symbol-function 'message)
                        (lambda (format-string &rest args)
                          (setq said (apply #'format format-string args))) ))
              (with-current-buffer dired-buffer
                (goto-char (point-min))
                (search-forward "notes.txt")
                (should-not (skg-dired-goto))
                (should (equal said "Not a .skg file"))
                (skg-dired-goto-and-close-this)
                (should (null requested))
                (goto-char (point-min))
                (search-forward gnid)
                (beginning-of-line) ;; not on the name itself
                (should (skg-dired-goto))
                (should (equal requested (list gnid)))
                (skg-dired-goto-and-close-this)))
            (should (equal requested (list gnid gnid)))
            (should-not (buffer-live-p dired-buffer))))
      (when (buffer-live-p dired-buffer) (kill-buffer dired-buffer))
      (delete-directory dir t))))
;;; skg-goto-most-focused refuses link types other than file and web

(ert-deftest test-skg-goto-refuses-other-link-types ()
  "On a bracket link whose type is neither id, file nor web (shell:,
elisp:, a heading search, fuzzy text, file+sys:, a custom type),
skg-goto-most-focused says what it follows and does nothing: Org is not asked to
open the link, no headline is created, no view is requested, and C-c G
RET keeps the buffer."
  (dolist (link '("[[shell:echo hi][see the spec]]"
                  "[[elisp:(message \"x\")][label]]"
                  "[[*a1]]"
                  "[[some fuzzy text]]"
                  "[[file+sys:/tmp/x.pdf][pdf]]"
                  "[[mailto:a@b.c][mail]]"))
    (let (( buf (test-skg--view-buffer-with
                 (format "* (skg node (gnid 1)) %s here\n** (skg node (gnid 2)) a1\n"
                         link)) )
          ( said nil ))
      (unwind-protect
          (test-skg--with-requests-recorded requested
            (cl-letf (( (symbol-function 'org-open-at-point)
                        (lambda (&rest _) (error "Org was asked to open %s" link)) )
                      ( (symbol-function 'org-link-open)
                        (lambda (&rest _) (error "Org was asked to open %s" link)) )
                      ( (symbol-function 'yes-or-no-p)
                        (lambda (&rest _) (error "Asked a question")) )
                      ( (symbol-function 'message)
                        (lambda (format-string &rest args)
                          (setq said (apply #'format format-string args))) ))
              (with-current-buffer buf
                (org-mode)
                (setq skg-view-id "test-view")
                (set-buffer-modified-p nil)
                (search-forward "[[")
                (should-not (skg-goto-most-focused))
                (should (equal said "skg follows id:, file: and web links only."))
                (should-not (skg-goto-most-focused-and-close-this))
                (should-not (buffer-modified-p))))
            (should (null requested))
            (should (buffer-live-p buf)))
        (kill-buffer buf)))))

(ert-deftest test-skg-goto-on-a-file-link-only-visits-the-file ()
  "A file: link is visited in Emacs, never through Org's opener (which
can hand a file to an outside program): a .pdf, and a link with a
:: search, both just visit the file."
  (let* (( dir (make-temp-file "test-skg-goto-visit" t) )
         ( pdf (expand-file-name "x.pdf" dir) )
         ( txt (expand-file-name "y.txt" dir) )
         ( opened nil ))
    (write-region "not really a pdf\n" nil pdf)
    (write-region "one\ntwo\n" nil txt)
    (unwind-protect
        (dolist (link (list (format "[[file:%s][the pdf]]" pdf)
                            (format "[[file:%s::two][search]]" txt)))
          (let (( buf (test-skg--view-buffer-with
                       (format "* (skg node (gnid 1)) %s\n" link)) ))
            (unwind-protect
                (test-skg--with-requests-recorded requested
                  (cl-letf (( (symbol-function 'org-open-file)
                              (lambda (&rest _) (error "org-open-file")) )
                            ( (symbol-function 'org-open-at-point)
                              (lambda (&rest _) (error "org-open-at-point")) )
                            ( (symbol-function 'find-file)
                              (lambda (f &rest _) (push f opened)) ))
                    (with-current-buffer buf
                      (org-mode)
                      (search-forward "[[")
                      (should (skg-goto-most-focused))))
                  (should (null requested)))
              (kill-buffer buf))))
      (delete-directory dir t))
    (should (equal opened (list txt pdf)))))

(ert-deftest test-skg-goto-by-id-as-root-opens-a-root-view ()
  "C-c g I asks for no occurrence to reuse: it opens the node as a
root, where C-c g i asks for the most focused occurrence."
  (let (calls)
    (cl-letf (((symbol-function 'skg-request-single-root-content-view-from-id)
               (lambda (gnid &rest args) (push (cons gnid (nth 4 args)) calls)))
              ((symbol-function 'message) #'ignore))
      (should (skg-goto-by-id-as-root "abc"))
      (should (skg-goto-by-id "abc"))
      (should-not (skg-goto-by-id-as-root "  ")))
    (should (equal (nreverse calls) '(("abc" . nil) ("abc" . most-focused))))
    (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c g I"))
                'skg-goto-by-id-as-root))))

;; Following an [[id:..]] link from an ordinary Org buffer

(defmacro test-skg--following-id-link (buffer-text config link &rest body)
  "Follow LINK with `org-id-open' in an Org buffer of BUFFER-TEXT, with
`skg-config-file-path' CONFIG, recording in `org-opened' and
`skg-visited' which of Org and skg it reached, then run BODY.
Org's ID database is empty, and neither side does anything."
  (declare (indent 3))
  `(let (( org-opened nil )
         ( skg-visited nil )
         ( skg-config-file-path ,config )
         ( org-id-locations (make-hash-table :test 'equal) ))
     (cl-letf (( (symbol-function 'org-id-find)
                 (lambda (id &rest _) (push id org-opened) (point-marker)) )
               ( (symbol-function 'skg-goto-by-id)
                 (lambda (id &rest _) (push id skg-visited) t) ))
       (with-temp-buffer
         (org-mode)
         (insert ,buffer-text)
         (goto-char (point-min))
         (org-id-open ,link nil)))
     ,@body))

(ert-deftest test-skg-org-id-link-goes-to-skg ()
  "An id: link Org does not know goes to the skg node, its ::SEARCH
suffix dropped."
  (test-skg--following-id-link "* a heading\n" "/tmp/skgconfig.toml"
      "b4de6be6-0f1b-40b5-8a93-96ed0d429820::*a heading"
    (should (equal skg-visited '("b4de6be6-0f1b-40b5-8a93-96ed0d429820")))
    (should (null org-opened))))

(ert-deftest test-skg-org-id-link-org-knows-stays-org ()
  "An id: link to a heading of the buffer itself is Org's to follow."
  (test-skg--following-id-link
      "* here\n:PROPERTIES:\n:ID: local-id\n:END:\n" "/tmp/skgconfig.toml"
      "local-id"
    (should (null skg-visited))
    (should (equal org-opened '("local-id")))))

(ert-deftest test-skg-org-id-link-without-client-stays-org ()
  "Before `skg-client-init', every id: link is Org's to follow."
  (test-skg--following-id-link "* a heading\n" nil
      "b4de6be6-0f1b-40b5-8a93-96ed0d429820"
    (should (null skg-visited))
    (should (equal org-opened '("b4de6be6-0f1b-40b5-8a93-96ed0d429820")))))

