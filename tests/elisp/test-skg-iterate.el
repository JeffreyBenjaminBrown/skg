;;; test-skg-iterate.el --- C-c i c and C-c i s: a command at each child or sibling  -*- lexical-binding: t; -*-
;;;
;;; Keys are typed with 'execute-kbd-macro' into a content view shown
;;; in the selected window, so the iteration reads the command's keys
;;; through the real key lookup. Commands of the tests' own, bound
;;; under C-c ~ and listed in 'skg-iterate--command-kinds' for the
;;; test, change the buffer under the iteration, fail, or play a save.

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'cl-lib)
(require 'skg-buffer)
(require 'skg-keymaps-and-aliases)
(require 'skg-request-views)
(require 'skg-detach-attach)
(require 'skg-restore-requests)
(require 'skg-set-repo)
(require 'skg-org-fold)
(require 'skg-processed)
(require 'skg-request-text-search)
(require 'skg-iterate)

(defconst test-skg-iterate--view
  (concat
   "* (skg (vnid p) node (gnid p) (skgRepos (nodeRepo r))) parent\n"
   "** (skg (vnid a) node (gnid a) (skgRepos (nodeRepo r)) writeProtected) a\n"
   "** (skg (vnid f) forksFolder) forks\n"
   "*** (skg (vnid m) node (gnid m) (skgRepos (nodeRepo r)) writeProtected) member\n"
   "** (skg (vnid b) node (gnid b) (skgRepos (nodeRepo r)) writeProtected) b\n"
   "body of b\n"
   "*** (skg (vnid g) node (gnid g) (skgRepos (nodeRepo r)) writeProtected) grandchild\n"
   "** (skg (vnid c) node (gnid c) (skgRepos (nodeRepo r)) writeProtected) c\n"
   "* (skg (vnid q) node (gnid q) (skgRepos (nodeRepo r))) other root\n")
  "A parent whose children are three write-protected nodes and a forks
folder between them, then a second root.")

(defvar test-skg-iterate--visits nil
  "The viewnode ID at point each time a test command ran, latest first.")

(defvar test-skg-iterate--messages nil
  "What `message' showed during a test, latest first.")

(defmacro test-skg-iterate--in-view (text &rest body)
  "Run BODY in a content view (with a view ID) holding TEXT, shown in the selected
window, with `message' recorded in `test-skg-iterate--messages'.
Afterwards unbind C-c ~ and kill the view."
  (declare (indent 1))
  `(let ((view (generate-new-buffer "*test-skg-iterate*"))
         (test-skg-iterate--visits nil)
         (test-skg-iterate--messages nil)
         (skg--stream-in-progress nil))
     (unwind-protect
         (cl-letf (((symbol-function 'message)
                    (lambda (format-string &rest args)
                      (when format-string
                        (push (apply #'format format-string args)
                              test-skg-iterate--messages)))))
           (with-current-buffer view
             (skg-content-view-mode)
             (setq skg-view-id "test-iterate")
             (insert ,text)
             (goto-char (point-min)))
           (switch-to-buffer view)
           ,@body)
       (define-key skg-content-view-mode-map (kbd "C-c ~") nil t)
       (with-current-buffer view (set-buffer-modified-p nil))
       (kill-buffer view))))

(defun test-skg-iterate--type (keys)
  "Type KEYS, a `kbd' string, into the selected window's buffer."
  (execute-kbd-macro (kbd keys)))

(defun test-skg-iterate--goto-vnid (vnid)
  (goto-char (skg-iterate--headline-start-of vnid)))

(defun test-skg-iterate--line-of (vnid)
  "The text of the headline line carrying VNID."
  (save-excursion
    (test-skg-iterate--goto-vnid vnid)
    (buffer-substring-no-properties (point) (line-end-position))))

(defun test-skg-iterate--requests-editable-p (vnid)
  (string-match-p "(viewRequests editableView)"
                  (test-skg-iterate--line-of vnid)))

(defun test-skg-iterate--vnid-at-point ()
  (skg--metadata-vnid (skg--metadata-sexp-at-point-or-nil)))

(defmacro test-skg-iterate--with-test-command (key kind function &rest body)
  "Run BODY with FUNCTION, a command, bound to C-c ~ KEY and listed in
`skg-iterate--command-kinds' as KIND."
  (declare (indent 3))
  (let ((command (make-symbol "command")))
    `(let* ((,command ,function)
            (skg-iterate--command-kinds
             (cons (cons ,command ,kind) skg-iterate--command-kinds)))
       (define-key skg-content-view-mode-map (kbd (concat "C-c ~ " ,key))
                   ,command)
       ,@body)))

(ert-deftest test-skg-iterate-keys-are-bound-in-views ()
  "C-c i c and C-c i s run the two iterations in a content view, beside
C-c i n and C-c i p."
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c i c"))
              #'skg-iterate-over-children))
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c i s"))
              #'skg-iterate-over-siblings))
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c i n"))
              #'skg-id-next)))

(ert-deftest test-skg-iterate-every-listed-command-is-defined ()
  "Each command `skg-iterate--command-kinds' lists is defined, and is
of kind edit or save."
  (dolist (entry skg-iterate--command-kinds)
    (should (commandp (car entry)))
    (should (memq (cdr entry) '(edit save)))))

(ert-deftest test-skg-iterate-set-editable-on-each-child ()
  "C-c i c C-c s e on the parent writes the editable-view request on
each of its three node children, not on the forks folder, its member,
the grandchild or the parent; says so; and leaves point on the parent."
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--type "C-c i c C-c s e")
    (dolist (vnid '("a" "b" "c"))
      (should (test-skg-iterate--requests-editable-p vnid)))
    (dolist (vnid '("p" "f" "m" "g" "q"))
      (should-not (test-skg-iterate--requests-editable-p vnid)))
    (should (equal (car test-skg-iterate--messages)
                   "Ran skg-set-editable on 3 children"))
    (should (equal (test-skg-iterate--vnid-at-point) "p"))))

(ert-deftest test-skg-iterate-siblings-include-the-headline-at-point ()
  "C-c i s on the middle child runs at all three node children, in
buffer order, the one at point among them, and leaves point on it."
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--with-test-command "v" 'edit
        (lambda () (interactive)
          (push (test-skg-iterate--vnid-at-point) test-skg-iterate--visits))
      (test-skg-iterate--goto-vnid "b")
      (forward-line 1) ;; in b's body: b is the headline at point
      (test-skg-iterate--type "C-c i s C-c ~ v")
      (should (equal (reverse test-skg-iterate--visits) '("a" "b" "c")))
      (should (equal (test-skg-iterate--vnid-at-point) "b")))))

(ert-deftest test-skg-iterate-siblings-of-a-root-are-the-roots ()
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--type "C-c i s C-c s e")
    (should (test-skg-iterate--requests-editable-p "p"))
    (should (test-skg-iterate--requests-editable-p "q"))
    (should-not (test-skg-iterate--requests-editable-p "a"))
    (should (equal (car test-skg-iterate--messages)
                   "Ran skg-set-editable on 2 siblings"))))

(ert-deftest test-skg-iterate-folder-children-are-its-members ()
  "On a folder, the children are its members."
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--goto-vnid "f")
    (test-skg-iterate--type "C-c i c C-c s e")
    (should (test-skg-iterate--requests-editable-p "m"))
    (should (equal (car test-skg-iterate--messages)
                   "Ran skg-set-editable on 1 child"))))

(ert-deftest test-skg-iterate-set-editable-on-the-mirrored-content-folder ()
  "C-c i c C-c s e on the mirrored-content folder (C-c l u) marks each
member, passing over the folder of those the note hides and its
member, as the save after it needs to make every member editable."
  (test-skg-iterate--in-view
      (concat
       "* (skg (vnid x) node (gnid x) (skgRepos (nodeRepo r))) x\n"
       "** (skg (vnid f) forksFolder) forks\n"
       "*** (skg (vnid n) node (gnid n) (skgRepos (nodeRepo t)) writeProtected) N\n"
       "** (skg (vnid u) mirroredContentFolder) mirrored content\n"
       "*** (skg (vnid y) node (gnid y) (skgRepos (nodeRepo t)) writeProtected) y\n"
       "*** (skg (vnid z) node (gnid z) (skgRepos (nodeRepo t)) writeProtected) z\n"
       "*** (skg (vnid h) hiddenMirroredContentFolder) hidden\n"
       "**** (skg (vnid w) node (gnid w) (skgRepos (nodeRepo t)) writeProtected) w\n"
       "** (skg (vnid a) node (gnid a) (skgRepos (nodeRepo t))) a\n")
    (test-skg-iterate--goto-vnid "u")
    (test-skg-iterate--type "C-c i c C-c s e")
    (dolist (vnid '("y" "z"))
      (should (test-skg-iterate--requests-editable-p vnid)))
    (dolist (vnid '("x" "n" "u" "h" "w" "a"))
      (should-not (test-skg-iterate--requests-editable-p vnid)))
    (should (equal (car test-skg-iterate--messages)
                   "Ran skg-set-editable on 2 children"))
    (should (equal (test-skg-iterate--vnid-at-point) "u"))))

(ert-deftest test-skg-iterate-passes-the-prefix-argument-on ()
  "C-u C-c i c C-c <backspace> deletes each child recursively."
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--type "C-u C-c i c C-c <backspace>")
    (dolist (vnid '("a" "b" "g" "c"))
      (should (string-match-p "(editRequest delete)"
                              (test-skg-iterate--line-of vnid))))
    (should-not (string-match-p "editRequest"
                                (test-skg-iterate--line-of "p")))))

(ert-deftest test-skg-iterate-reads-a-command-name-after-M-x ()
  "M-x after C-c i c reads the name of a command that has no key."
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--type "C-c i c M-x skg-strip-attribution RET")
    (dolist (vnid '("a" "b" "c"))
      (should (string-match-p "(editRequest stripAttribution)"
                              (test-skg-iterate--line-of vnid))))
    (should (equal (car test-skg-iterate--messages)
                   "Ran skg-strip-attribution on 3 children"))))

(ert-deftest test-skg-iterate-finds-each-target-again-after-the-buffer-changed ()
  "A run that inserts text above every target, moving each one down,
does not misdirect the next: each run lands on its own child."
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--with-test-command "i" 'edit
        (lambda () (interactive)
          (push (test-skg-iterate--vnid-at-point) test-skg-iterate--visits)
          (save-excursion
            (goto-char (point-min))
            (insert "* a new root, two lines long\nwith a body\n")))
      (test-skg-iterate--type "C-c i c C-c ~ i")
      (should (equal (reverse test-skg-iterate--visits) '("a" "b" "c")))
      (should (equal (test-skg-iterate--vnid-at-point) "p")))))

(ert-deftest test-skg-iterate-skips-a-target-that-vanished ()
  "A run that removes a later target's headline: that target is
skipped, and the message counts it."
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--with-test-command "k" 'edit
        (lambda () (interactive)
          (push (test-skg-iterate--vnid-at-point) test-skg-iterate--visits)
          (when (equal (test-skg-iterate--vnid-at-point) "a")
            (save-excursion
              (test-skg-iterate--goto-vnid "b")
              (delete-region (point) (progn (forward-line 3) (point))))))
      (test-skg-iterate--type "C-c i c C-c ~ k")
      (should (equal (reverse test-skg-iterate--visits) '("a" "c")))
      (should (string-match-p
               "on 2 of 3 children: 1 was gone when its turn came\\'"
               (car test-skg-iterate--messages))))))

(ert-deftest test-skg-iterate-stops-at-a-failing-run ()
  "A run that signals stops the iteration there, and the message says
where and how many ran."
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--with-test-command "x" 'edit
        (lambda () (interactive)
          (push (test-skg-iterate--vnid-at-point) test-skg-iterate--visits)
          (when (equal (test-skg-iterate--vnid-at-point) "b")
            (user-error "Not here")))
      (test-skg-iterate--type "C-c i c C-c ~ x")
      (should (equal (reverse test-skg-iterate--visits) '("a" "b")))
      (should (string-match-p
               "failed at child 2 of 3, after it ran on 1: Not here\\'"
               (car test-skg-iterate--messages))))))

(ert-deftest test-skg-iterate-refuses-commands-it-does-not-list ()
  "A command not listed (a search), the iterations themselves, and an
unbound key are refused before anything runs."
  (test-skg-iterate--in-view test-skg-iterate--view
    (let ((before (buffer-string)))
      (should (string-match-p
               "C-c i c does not run skg-search"
               (cadr (should-error (test-skg-iterate--type "C-c i c C-c f RET")
                                   :type 'user-error))))
      (should (string-match-p
               "C-c i c cannot run C-c i c or C-c i s"
               (cadr (should-error (test-skg-iterate--type "C-c i c C-c i s")
                                   :type 'user-error))))
      (should (string-match-p
               "C-c s z is undefined"
               (cadr (should-error (test-skg-iterate--type "C-c i c C-c s z")
                                   :type 'user-error))))
      (should (equal (buffer-string) before)))))

(ert-deftest test-skg-iterate-refuses-a-target-without-a-viewnode-ID ()
  "A node child pasted since the last save has no viewnode ID; the
iteration refuses before reading a command."
  (test-skg-iterate--in-view
      (concat test-skg-iterate--view
              "** (skg node (gnid z) writeProtected) pasted\n")
    (test-skg-iterate--goto-vnid "q")
    (should (string-match-p
             "Save first: 1 of the 1 children have no viewnode ID yet"
             (cadr (should-error (skg-iterate-over-children)
                                 :type 'user-error))))))

(ert-deftest test-skg-iterate-refuses-a-headline-without-children ()
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--goto-vnid "c")
    (should-error (skg-iterate-over-children) :type 'user-error)))

(defun test-skg-iterate--play-save (redraw-p)
  "Mark the headline at point, then play a save: begin a stream that a
timer ends, redrawing the whole buffer with a new root above (and
marking it saved) when REDRAW-P, else leaving it unsaved, as a refused
save does."
  (push (test-skg-iterate--vnid-at-point) test-skg-iterate--visits)
  (skg-edit-metadata-at-point '(skg node (viewRequests (folder forks))))
  (setq skg--stream-in-progress "save")
  (let ((view (current-buffer)))
    (run-at-time
     0.1 nil
     (lambda ()
       (with-current-buffer view
         (when redraw-p
           (let ((text (buffer-string)))
             (erase-buffer)
             (insert "* (skg (vnid n) node (gnid n)) drawn by a save\n" text)
             (goto-char (point-min))
             (set-buffer-modified-p nil))))
       (setq skg--stream-in-progress nil)))))

(ert-deftest test-skg-iterate-waits-for-each-save ()
  "After a command that saves, the next run waits until the save's
redraw is done, and finds its target in the redrawn buffer."
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--with-test-command "s" 'save
        (lambda () (interactive)
          (should-not skg--stream-in-progress)
          (test-skg-iterate--play-save t))
      (test-skg-iterate--type "C-c i c C-c ~ s")
      (should (equal (reverse test-skg-iterate--visits) '("a" "b" "c")))
      (should (= 3 (how-many "drawn by a save" (point-min) (point-max))))
      (dolist (vnid '("a" "b" "c"))
        (should (string-match-p "(viewRequests (folder forks))"
                                (test-skg-iterate--line-of vnid))))
      (should (equal (test-skg-iterate--vnid-at-point) "p"))
      (should (string-match-p "on 3 children\\'"
                              (car test-skg-iterate--messages))))))

(ert-deftest test-skg-iterate-stops-when-a-save-does-not-finish ()
  "A save that leaves the view unsaved (refused, or awaiting a
confirmation) stops the iteration after its run."
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--with-test-command "u" 'save
        (lambda () (interactive) (test-skg-iterate--play-save nil))
      (test-skg-iterate--type "C-c i c C-c ~ u")
      (should (equal test-skg-iterate--visits '("a")))
      (should (string-match-p
               "failed at child 1 of 3, after it ran on 0: Its save did not finish"
               (car test-skg-iterate--messages))))))

(ert-deftest test-skg-iterate-quit-during-a-save-counts-the-run ()
  "C-g while a run's save is in flight stops the iteration; that run
counts as run, and the message says its save is still running."
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--with-test-command "w" 'save
        (lambda () (interactive)
          (push (test-skg-iterate--vnid-at-point) test-skg-iterate--visits)
          (setq skg--stream-in-progress "save")) ;; a save that never ends
      (cl-letf (((symbol-function 'accept-process-output)
                 (lambda (&rest _) (signal 'quit nil))))
        (test-skg-iterate--type "C-c i c C-c ~ w"))
      (should (equal test-skg-iterate--visits '("a")))
      (should (string-match-p
               "Stopped at child 1 of 3, after .* ran on 1; its save is still running\\'"
               (car test-skg-iterate--messages))))))

(ert-deftest test-skg-iterate-outside-a-view-runs-only-editing-commands ()
  "In a buffer with view keys that is no view (the fork confirmation,
whose source view is unsaved by construction), C-c i c runs a command
that only edits, since no edit there asks; a saving command it
refuses, since that buffer cannot be saved."
  (test-skg-iterate--in-view test-skg-iterate--view
    (setq skg-view-id nil)
    (set-buffer-modified-p nil)
    (test-skg-iterate--with-another-unsaved-view
      (test-skg-iterate--with-test-command "s" 'save
          (lambda () (interactive) (test-skg-iterate--play-save t))
        (should (string-match-p
                 "runs a saving command only in a view"
                 (cadr (should-error (test-skg-iterate--type "C-c i c C-c ~ s")
                                     :type 'user-error))))
        (should (null test-skg-iterate--visits)))
      (test-skg-iterate--type "C-c i c C-c s e")
      (dolist (vnid '("a" "b" "c"))
        (should (test-skg-iterate--requests-editable-p vnid))))))

(ert-deftest test-skg-iterate-refuses-while-a-stream-runs ()
  (test-skg-iterate--in-view test-skg-iterate--view
    (let ((skg--stream-in-progress "save"))
      (should-error (skg-iterate-over-children) :type 'user-error))))

(defmacro test-skg-iterate--with-another-unsaved-view (&rest body)
  "Run BODY while another view has unsaved edits."
  (declare (indent 0))
  `(let ((other (generate-new-buffer "*test-skg-iterate-other*")))
     (unwind-protect
         (progn
           (with-current-buffer other
             (setq skg-view-id "other")
             (insert "edited")
             (set-buffer-modified-p t))
           ,@body)
       (with-current-buffer other (set-buffer-modified-p nil))
       (kill-buffer other))))

(ert-deftest test-skg-iterate-refuses-while-another-view-is-unsaved ()
  "In a saved view, while another view has unsaved edits, the first
run's edit would pause and ask, so the iteration refuses, after
reading the command and before running it."
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--with-another-unsaved-view
      (set-buffer-modified-p nil)
      (let ((before (buffer-string)))
        (should (string-match-p
                 "Another skg view has unsaved edits"
                 (cadr (should-error (test-skg-iterate--type "C-c i c C-c s e")
                                     :type 'user-error))))
        (should (equal (buffer-string) before))))))

(ert-deftest test-skg-iterate-refuses-a-saving-command-while-both-views-are-unsaved ()
  "With unsaved edits here and in another view, a command that saves
would leave this view saved after its first run, and the second run's
edit would then pause and ask; so the iteration refuses before any
run. A command that only edits still runs: this view stays unsaved,
and nothing asks."
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--with-another-unsaved-view
      (set-buffer-modified-p t)
      (test-skg-iterate--with-test-command "s" 'save
          (lambda () (interactive) (test-skg-iterate--play-save t))
        (should (string-match-p
                 "Another skg view has unsaved edits"
                 (cadr (should-error (test-skg-iterate--type "C-c i c C-c ~ s")
                                     :type 'user-error))))
        (should (null test-skg-iterate--visits)))
      (test-skg-iterate--type "C-c i c C-c s e")
      (dolist (vnid '("a" "b" "c"))
        (should (test-skg-iterate--requests-editable-p vnid))))))

(ert-deftest test-skg-iterate-never-asks-to-dirty-a-view-mid-run ()
  "Should a run's edit meet another view's unsaved edits, the edit is
refused and the iteration stops there; no question is scheduled, so no
keys are replayed at the starting headline."
  (test-skg-iterate--in-view test-skg-iterate--view
    (setq skg-view-id "this")
    (add-hook 'first-change-hook #'skg--confirm-before-dirtying-another-view nil t)
    (set-buffer-modified-p nil)
    (let ((scheduled nil))
      (test-skg-iterate--with-test-command "d" 'edit
          (lambda () (interactive)
            (push (test-skg-iterate--vnid-at-point) test-skg-iterate--visits)
            ;; another view becomes dirty under the iteration
            (with-current-buffer (get-buffer-create "*test-skg-iterate-other*")
              (setq skg-view-id "other")
              (insert "x"))
            (end-of-line)
            (insert " edited"))
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (&rest _) (setq scheduled t))))
          (unwind-protect
              (test-skg-iterate--type "C-c i c C-c ~ d")
            (with-current-buffer "*test-skg-iterate-other*"
              (set-buffer-modified-p nil))
            (kill-buffer "*test-skg-iterate-other*"))))
      (should-not scheduled)
      (should (equal test-skg-iterate--visits '("a")))
      (should (string-match-p "failed at child 1 of 3"
                              (car test-skg-iterate--messages))))))

(defconst test-skg-iterate--mixed-view
  (concat
   "* (skg (vnid p) node (gnid p) (skgRepos (nodeRepo r))) parent\n"
   "** (skg (vnid a) node (gnid a) (skgRepos (nodeRepo r)) writeProtected) a\n"
   "** (skg (vnid u) unknown (gnid u)) unknown\n"
   "** (skg (vnid h) ghost (gnid h) (skgRepos (nodeRepo r))) ghost\n"
   "** (skg (vnid r) restricted (gnid r)) restricted\n"
   "** (skg (vnid a2) node (gnid a) (skgRepos (nodeRepo r)) writeProtected) a again\n")
  "A parent whose children are a write-protected node, an unknown
viewnode, a ghost, a restricted viewnode, and the first node again.")

(ert-deftest test-skg-iterate-set-editable-skips-what-cannot-be-made-editable ()
  "C-c i c C-c s e writes the request on the node child only. The
unknown, ghost and restricted children, which C-c s e refuses by hand,
are skipped and counted, and so is the second occurrence of a node
that already requests an editable view here, which the save would
refuse."
  (test-skg-iterate--in-view test-skg-iterate--mixed-view
    (let ((others (mapcar #'test-skg-iterate--line-of '("u" "h" "r"))))
      (test-skg-iterate--type "C-c i c C-c s e")
      (should (test-skg-iterate--requests-editable-p "a"))
      (should-not (test-skg-iterate--requests-editable-p "a2"))
      (should (equal (mapcar #'test-skg-iterate--line-of '("u" "h" "r"))
                     others))
      (should (equal (car test-skg-iterate--messages)
                     "Ran skg-set-editable on 1 of 5 children; skipped 3 that cannot be made editable, 1 whose node already requests an editable view here")))))

(ert-deftest test-skg-iterate-by-hand-view-requests-refuse-a-non-occurrence ()
  "By hand, C-c s e, C-c s w, C-c s W, a folder request and C-c d on an
unknown, ghost or restricted headline refuse and write nothing; C-c s
e refuses on a second occurrence of a node that already requests an
editable view."
  (test-skg-iterate--in-view test-skg-iterate--mixed-view
    (let ((before (buffer-string)))
      (dolist (vnid '("u" "h" "r"))
        (test-skg-iterate--goto-vnid vnid)
        (dolist (command '(skg-request-editable-view
                           skg-request-write-protected
                           skg-request-write-protected-recursive
                           skg-show-folderOf-containers
                           skg-delete
                           skg-strip-attribution))
          (should (string-match-p
                   "Only a node's occurrence can"
                   (cadr (should-error (funcall command) :type 'user-error))))))
      (should (equal (buffer-string) before))
      (test-skg-iterate--goto-vnid "a")
      (skg-request-editable-view)
      (test-skg-iterate--goto-vnid "a2")
      (should (string-match-p
               "already requests an editable view"
               (cadr (should-error (skg-request-editable-view)
                                   :type 'user-error))))
      (should-not (test-skg-iterate--requests-editable-p "a2")))))

(ert-deftest test-skg-iterate-a-refusal-at-one-headline-is-a-skip ()
  "A command that refuses at a headline through
`skg--refuse-at-this-headline' (nothing to do there) is skipped and
counted, and the iteration goes on; by hand it is a user-error."
  (test-skg-iterate--in-view test-skg-iterate--view
    (let ((command
           (lambda () (interactive)
             (when (equal (test-skg-iterate--vnid-at-point) "b")
               (skg--refuse-at-this-headline "with nothing to do" "Nothing to do here"))
             (push (test-skg-iterate--vnid-at-point) test-skg-iterate--visits))))
      (test-skg-iterate--with-test-command "n" 'edit command
        (test-skg-iterate--type "C-c i c C-c ~ n")
        (should (equal (reverse test-skg-iterate--visits) '("a" "c")))
        (should (string-match-p
                 " on 2 of 3 children; skipped 1 with nothing to do\\'"
                 (car test-skg-iterate--messages)))
        (test-skg-iterate--goto-vnid "b")
        (should (equal (cadr (should-error (funcall command) :type 'user-error))
                       "Nothing to do here"))))))

(ert-deftest test-skg-iterate-a-processed-mark-with-nothing-to-mark-is-a-skip ()
  "C-c m n p where the node has no change to mark refuses by hand and,
under an iteration, refuses as a skip."
  (test-skg-iterate--in-view test-skg-iterate--view
    (test-skg-iterate--goto-vnid "a")
    (should (string-match-p "no change to mark here"
                            (cadr (should-error (skg-mark-node-processed)
                                                :type 'user-error))))
    (let ((skg--headline-refusals-skip t))
      (should-error (skg-mark-node-processed)
                    :type 'skg-refused-at-this-headline))))

(provide 'test-skg-iterate)
