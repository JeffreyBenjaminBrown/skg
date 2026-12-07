;;; test-skg-set-relRepo.el --- Tests for skg-request-relRepo
;;;
;;; skg-request-relRepo (C-c s r; formerly skg-privatize-relationship, see
;;; docs/COMMANDS.org) classifies the relationship the headline at point
;;; represents, asks the server for that relationship's (default, current)
;;; relRepos, and offers the skgrepos at least as private as the default
;;; plus a no-override choice. These tests cover the pure pieces
;;; (relationship classification, menu slicing, choice application) and the
;;; response handler with the network and minibuffer stubbed out.

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'org)
(require 'skg-buffer)
(require 'skg-metadata)
(require 'skg-config)
(require 'skg-request-relRepo-info)

(defvar test--config-public-private-trusted
  (concat "[[repos]]\n"
          "name = \"public\"\n"
          "path = \"owned/public\"\n"
          "\n"
          "[[repos]]\n"
          "name = \"private\"\n"
          "path = \"owned/private\"\n"
          "\n"
          "[[repos]]\n"
          "name = \"trusted\"\n"
          "path = \"owned/trusted\"\n"
          "")
  "Config text with three owned repos, in this declared order:
public, private, trusted. (The names don't need to reflect an actual
privacy order for these tests -- only that `skg--repo-names'
returns them in this declaration order, which is all the client-side menu
depends on; the server enforces the real floor at save.)")

(defun test--with-skg-content-view (org-text config-text body-fn)
  "Run BODY-FN in a temp skg content-view buffer with ORG-TEXT.
CONFIG-TEXT is written to a temporary skgconfig.toml so that
skg-config-file-path is set and `skg--repo-names' works."
  (let* ((config-dir (make-temp-file "skg-test-config" t))
         (config-file (expand-file-name "skgconfig.toml" config-dir))
         (skg-config-file-path config-file))
    (with-temp-file config-file
      (insert config-text))
    (unwind-protect
        (with-temp-buffer
          (insert org-text)
          (skg-content-view-mode)
          (goto-char (point-min))
          (funcall body-fn))
      (delete-file config-file)
      (delete-directory config-dir))))

(defun test--buffer-line (n)
  "Return the text of line N (1-indexed) of the current buffer."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- n))
    (buffer-substring-no-properties
     (line-beginning-position) (line-end-position))))

;; --- Relationship classification: skg--rel-at-point ---

(ert-deftest test-rel-content-child ()
  "A content child's relationship: recorder = viewparent, relation = contains."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo public))) recorder\n"
    "** (skg node (gnid kid) (skgRepos (nodeRepo public))) kid\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (search-forward "(gnid kid)" nil t)
     (beginning-of-line)
     (should (equal (skg--rel-at-point)
                    '(:recorder "recorder" :member "kid"
                      :relation "contains"))))))

(ert-deftest test-rel-writable-folder-member ()
  "A followsFolder member's relationship: recorder = the folder's
viewparent, relation = the folder's relation."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid anchor) (skgRepos (nodeRepo public))) anchor\n"
    "** (skg followsFolder)\n"
    "*** (skg node (gnid seen) (skgRepos (nodeRepo public)) writeProtected) seen\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (search-forward "(gnid seen)" nil t)
     (beginning-of-line)
     (should (equal (skg--rel-at-point)
                    '(:recorder "anchor" :member "seen"
                      :relation "follows"))))))

(ert-deftest test-rel-writable-folder-member-refusals-name-the-folders-viewparent ()
  "A writable folder's member under a write-protected viewparent, or
with none, is refused in words that name the folder's viewparent."
  (dolist (case
           '(("* (skg node (gnid fv) (skgRepos (nodeRepo public)) writeProtected) fv\n"
              "The folder's viewparent is write-protected here, so the save would not write this relationship; set it from a view where the folder's viewparent is editable")
             ("* (skg aliasFolder) not a node\n"
              "Could not find the folder's viewparent")))
    (test--with-skg-content-view
     (concat (car case)
             "** (skg followsFolder)\n"
             "*** (skg node (gnid seen) (skgRepos (nodeRepo public))) seen\n")
     test--config-public-private-trusted
     (lambda ()
       (goto-char (point-min))
       (search-forward "(gnid seen)" nil t)
       (beginning-of-line)
       (let ((text-quoting-style 'straight))
         (should (equal (cadr (should-error (skg--rel-at-point)
                                            :type 'user-error))
                        (cadr case))))))))

(ert-deftest test-rel-write-protected-child-of-editable-parent ()
  "A write-protected child's relationship belongs to its editable parent,
so it can be set from the child."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo public))) recorder\n"
    "** (skg node (gnid kid) (skgRepos (nodeRepo public)) writeProtected) kid\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (search-forward "(gnid kid)" nil t)
     (beginning-of-line)
     (should (equal (skg--rel-at-point)
                    '(:recorder "recorder" :member "kid"
                      :relation "contains"))))))

(ert-deftest test-rel-refuses-under-write-protected-parent ()
  "Refuses (user-error) under a write-protected parent, which the save
would not let write the relationship."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo public)) writeProtected) recorder\n"
    "** (skg node (gnid kid) (skgRepos (nodeRepo public))) kid\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (search-forward "(gnid kid)" nil t)
     (beginning-of-line)
     (let ((err (should-error (skg--rel-at-point)
                              :type 'user-error)))
       (should (string-match-p "write-protected" (cadr err)))))))

(ert-deftest test-rel-refuses-on-write-protected-folder-member ()
  "Refuses (user-error) on a member of a write-protected folder."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo public))) recorder\n"
    "** (skg hiderFolder)\n"
    "*** (skg node (gnid sub) (skgRepos (nodeRepo public))) sub\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (search-forward "(gnid sub)" nil t)
     (beginning-of-line)
     (let ((err (should-error (skg--rel-at-point)
                              :type 'user-error)))
       (should (string-match-p "write-protected" (cadr err)))
       (should (string-match-p "hiderFolder" (cadr err)))))))

(ert-deftest test-rel-in-a-followed-and-followers-folder-needs-a-claim ()
  "In a followsFolder, a member claiming nothing (a follower the viewparent
does not follow, which records its follower in its own file) is refused; a
claiming member is the viewparent's follower."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo public))) recorder\n"
    "** (skg followsFolder)\n"
    "*** (skg node (gnid follower) (skgRepos (nodeRepo public)) noClaim) follower\n"
    "*** (skg node (gnid followee) (skgRepos (nodeRepo public))) followee\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (search-forward "(gnid follower)" nil t)
     (beginning-of-line)
     (let ((err (should-error (skg--rel-at-point)
                              :type 'user-error)))
       (should (string-match-p "claims nothing" (cadr err))))
     (search-forward "(gnid followee)" nil t)
     (beginning-of-line)
     (should (equal (skg--rel-at-point)
                    '(:recorder "recorder" :member "followee"
                      :relation "follows"))))))

(ert-deftest test-rel-refuses-on-root ()
  "Refuses on a root headline: with no viewparent there is no relationship."
  (test--with-skg-content-view
   "* (skg node (gnid x) (skgRepos (nodeRepo public))) x\n"
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (let ((err (should-error (skg--rel-at-point)
                              :type 'user-error)))
       (should (string-match-p "Root headline" (cadr err)))))))

(ert-deftest test-rel-refuses-off-occurrence ()
  "Refuses on a non-vognode headline (no (node ...) form)."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo public))) recorder\n"
    "** (skg aliasFolder) aliases\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (search-forward "(skg aliasFolder)" nil t)
     (beginning-of-line)
     (should-error (skg--rel-at-point)
                   :type 'user-error))))

;; --- Menu slicing: skg--relRepo-choices ---

(ert-deftest test-relRepo-choices-slices-at-default ()
  "The menu is the ladder's tail from the default onward."
  (should (equal (skg--relRepo-choices
                  '("public" "private" "trusted") "private")
                 '("private" "trusted")))
  (should (equal (skg--relRepo-choices
                  '("public" "private" "trusted") "public")
                 '("public" "private" "trusted")))
  (should (equal (skg--relRepo-choices
                  '("public" "private" "trusted") "trusted")
                 '("trusted"))))

(ert-deftest test-relRepo-choices-full-ladder-fallback ()
  "With no default (or one na from the ladder), the whole ladder
is offered; the server's save-time floor check backstops."
  (should (equal (skg--relRepo-choices
                  '("public" "private") nil)
                 '("public" "private")))
  (should (equal (skg--relRepo-choices
                  '("public" "private") "unknown")
                 '("public" "private"))))

;; --- Choice application: skg--apply-relRepo-choice ---

(ert-deftest test-apply-relRepo-sets-atom ()
  "Choosing a repo writes the (relRepo NAME) atom."
  (test--with-skg-content-view
   "* (skg node (gnid x) (skgRepos (nodeRepo public))) x\n"
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (skg--apply-relRepo-choice "trusted")
     (should (string-match-p "(relRepo trusted)"
                             (test--buffer-line 1))))))

(ert-deftest test-apply-relRepo-preserves-existing-view-facts ()
  "Setting relRepo must not disturb a pre-existing (view ...) sibling."
  (test--with-skg-content-view
   "* (skg node (gnid x) (skgRepos (nodeRepo public)) (view cycle)) x\n"
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (skg--apply-relRepo-choice "public")
     (should (string-match-p "cycle" (test--buffer-line 1)))
     (should (string-match-p "(relRepo public)"
                             (test--buffer-line 1))))))

(ert-deftest test-apply-relRepo-removes-override ()
  "The no-override choice removes only a pending request, preserving
the displayed relRepo fact; its message says the saved skgrepo survives
(sticky), not that anything resets to the default."
  (test--with-skg-content-view
   "* (skg node (gnid x) (skgRepos (nodeRepo public) (relRepo private)) (editRequest (relRepo trusted))) x\n"
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (let ((msg (skg--apply-relRepo-choice
                 skg--relRepo-no-override)))
       (should (string-match-p "sticky" msg))
       (should-not (string-match-p "editRequest" (test--buffer-line 1)))
       (should (string-match-p "(skgRepos (nodeRepo public) (relRepo private))"
                               (test--buffer-line 1)))))))

(ert-deftest test-apply-relRepo-keeps-the-processed-request ()
  "Setting a relRepo request, and removing one, keeps the processed
request pending in '(editRequest ...)'."
  (test--with-skg-content-view
   "* (skg node (gnid x) (skgRepos (nodeRepo public)) (editRequest (relRepo trusted) (processed rel))) x\n"
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (skg--apply-relRepo-choice "private")
     (should (string-match-p "(editRequest (relRepo private) (processed rel)))"
                             (test--buffer-line 1)))
     (skg--apply-relRepo-choice skg--relRepo-no-override)
     (should (string-match-p "(editRequest (processed rel)))"
                             (test--buffer-line 1))))))

(ert-deftest test-apply-relRepo-under-a-processed-request ()
  "A processed request alone in '(editRequest ...)' does not block a
relRepo request, as a delete does."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid x) (skgRepos (nodeRepo public)) (editRequest (processed rel))) x\n"
    "* (skg node (gnid y) (skgRepos (nodeRepo public)) (editRequest (unprocessed))) y\n"
    "* (skg node (gnid z) (skgRepos (nodeRepo public)) (editRequest delete (processed))) z\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (should-not (skg--node-edit-request-at-point-p))
     (skg--apply-relRepo-choice "private")
     (should (string-match-p "(editRequest (relRepo private) (processed rel)))"
                             (test--buffer-line 1)))
     (forward-line 1)
     (should-not (skg--node-edit-request-at-point-p))
     (forward-line 1)
     (should (skg--node-edit-request-at-point-p))
     (should-error (skg--apply-relRepo-choice "private")
                   :type 'user-error))))

(ert-deftest test-apply-relRepo-remove-without-atom-is-noop ()
  "The no-override choice without an atom changes nothing."
  (test--with-skg-content-view
   "* (skg node (gnid x) (skgRepos (nodeRepo public))) x\n"
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (let ((before (test--buffer-line 1))
           (msg (skg--apply-relRepo-choice
                 skg--relRepo-no-override)))
       (should (string-match-p "nothing to remove" msg))
       (should (equal (test--buffer-line 1) before))))))

(ert-deftest test-apply-relRepo-on-alias-uses-flat-metadata ()
  "Alias relRepo intent is a non-vognode editRequest, not a skgRepos fact."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo public))) recorder\n"
    "** (skg aliasFolder)\n"
    "*** (skg alias) nickname\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (forward-line 2)
     (skg--apply-relRepo-choice "trusted")
     (should (string-match-p
              "(skg alias (editRequest (relRepo trusted)))"
              (test--buffer-line 3)))
     (should-not (string-match-p "skgRepos" (test--buffer-line 3)))
     (should (equal (skg--relRepo-requested-value) "trusted"))
     (skg--apply-relRepo-choice
      skg--relRepo-no-override)
     (should (equal (test--buffer-line 3)
                    "*** (skg alias) nickname")))))

(ert-deftest test-apply-relRepo-on-unknown-keeps-fact-separate ()
  "An Unknown content member stores intent under its own editRequest."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo public))) recorder\n"
    "** (skg unknown (gnid na) (skgRepos (relRepo private)))\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (forward-line 1)
     (skg--apply-relRepo-choice "trusted")
     (should (string-match-p
              "unknown (gnid na) (skgRepos (relRepo private)) (editRequest (relRepo trusted))"
              (test--buffer-line 2)))
     (skg--apply-relRepo-choice
      skg--relRepo-no-override)
     (should (string-match-p "(skgRepos (relRepo private))"
                             (test--buffer-line 2)))
     (should-not (string-match-p "editRequest" (test--buffer-line 2))))))

(ert-deftest test-apply-relRepo-on-a-restricted-vognode-keeps-fact-separate ()
  "A Restricted vognode stores intent under its own editRequest, as an
unknown does."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo public))) recorder\n"
    "** (skg restricted (gnid h) (skgRepos (relRepo private)))\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (forward-line 1)
     (should (equal (plist-get (skg--rel-at-point) :member) "h"))
     (skg--apply-relRepo-choice "trusted")
     (should (string-match-p
              "restricted (gnid h) (skgRepos (relRepo private)) (editRequest (relRepo trusted))"
              (test--buffer-line 2))))))

(ert-deftest test-recursive-relRepo-preflights-edit-conflicts ()
  "A delete/merge target aborts the recursive operation before any write."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo public))) recorder\n"
    "** (skg node (gnid a) (skgRepos (nodeRepo public))) a\n"
    "** (skg node (gnid b) (skgRepos (nodeRepo public)) (editRequest delete)) b\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (should-error
      (skg--request-relRepo-recursive-walk 'content "trusted"))
     (should-not (string-match-p "relRepo" (test--buffer-line 2))))))

(ert-deftest test-alias-command-derives-default-locally ()
  "The alias gesture uses its owning node's home without an relationship-info request."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo private))) recorder\n"
    "** (skg aliasFolder)\n"
    "*** (skg alias) nickname\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (forward-line 2)
     (let (seen-choices)
       (cl-letf (((symbol-function 'run-at-time)
                  (lambda (_secs _repeat fn &rest args) (apply fn args)))
                 ((symbol-function 'completing-read)
                  (lambda (_prompt choices &rest _)
                    (setq seen-choices choices)
                    "trusted"))
                 ((symbol-function 'process-send-string)
                  (lambda (&rest _)
                    (ert-fail "alias command must not contact relationship endpoint"))))
         (skg--request-relRepo-at-point))
       (should (equal seen-choices
                      (list "private" "trusted"
                            skg--relRepo-no-override)))
       (should (string-match-p "(relRepo trusted)"
                               (test--buffer-line 3)))))))

;; --- The info request ---

(ert-deftest test-relRepo-info-request-names-the-recorder ()
  "The info request names the relationship's recorder, its member and
its relation, so the server can answer with the relationship's default."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo public))) recorder\n"
    "** (skg node (gnid kid) (skgRepos (nodeRepo public))) kid\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (search-forward "(gnid kid)" nil t)
     (beginning-of-line)
     (let ((skg-response-handler-map nil)
           (skg-lp--pending-count 0)
           sent)
       (cl-letf (((symbol-function 'skg-tcp-connect-to-rust)
                  (lambda () 'fake-proc))
                 ((symbol-function 'process-send-string)
                  (lambda (_proc string) (push string sent))))
         (skg--request-relRepo-at-point))
       (should (= 1 (length sent)))
       (let ((request (read (car sent))))
         (should (equal (cdr (assq 'recorder request)) "recorder"))
         (should (equal (cdr (assq 'member request)) "kid"))
         (should (equal (cdr (assq 'relation request)) "contains")))))))

;; --- The response handler, network and minibuffer stubbed ---

(defun test--run-info-handler (payload choice-fn)
  "Run `skg--request-relRepo-from-info' on PAYLOAD against
the buffer at point, with `run-at-time' made synchronous and
`completing-read' (which `skg--completing-read-with-cycle' wraps)
stubbed by CHOICE-FN, which receives (PROMPT CHOICES PREFILL) --
PREFILL being the initial minibuffer contents -- and returns the
choice."
  (let ((buffer (current-buffer))
        (marker (point-marker)))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat fn &rest args) (apply fn args)))
              ((symbol-function 'completing-read)
               (lambda (prompt choices &optional _pred _req init
                        _hist _def _inherit)
                 (funcall choice-fn prompt choices init))))
      (skg--request-relRepo-from-info buffer marker payload))))

(ert-deftest test-relRepo-handler-slices-and-applies ()
  "A (default, current) reply offers the slice from the default plus
the no-override entry, pre-fills the minibuffer with the current
repo, and applies the selection."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo public))) recorder\n"
    "** (skg node (gnid kid) (skgRepos (nodeRepo public))) kid\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (search-forward "(gnid kid)" nil t)
     (beginning-of-line)
     (let (seen-choices seen-prefill)
       (test--run-info-handler
        "((response-type relRepo-info) (default \"private\") (current \"trusted\"))"
        (lambda (_prompt choices prefill)
          (setq seen-choices choices
                seen-prefill prefill)
          "private"))
       (should (equal seen-choices
                      (list "private" "trusted"
                            skg--relRepo-no-override)))
       (should (equal seen-prefill "trusted"))
       (should (string-match-p "(relRepo private)"
                               (test--buffer-line 2)))))))

(ert-deftest test-relRepo-handler-more-public-current-prefills-default ()
  "A legacy current more public than the default is not among the
choices, so the prompt pre-fills with the default instead."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo public))) recorder\n"
    "** (skg node (gnid kid) (skgRepos (nodeRepo public))) kid\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (search-forward "(gnid kid)" nil t)
     (beginning-of-line)
     (let (seen-prefill)
       (test--run-info-handler
        "((response-type relRepo-info) (default \"private\") (current \"public\"))"
        (lambda (_prompt _choices prefill)
          (setq seen-prefill prefill)
          skg--relRepo-no-override))
       (should (equal seen-prefill "private"))))))

(ert-deftest test-relRepo-handler-error-offers-full-ladder ()
  "An error reply falls back to the full ladder (plus no-override)."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo public))) recorder\n"
    "** (skg node (gnid kid) (skgRepos (nodeRepo public))) kid\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (search-forward "(gnid kid)" nil t)
     (beginning-of-line)
     (let (seen-choices)
       (test--run-info-handler
        "((response-type relRepo-info) (error \"member 'kid' is not in the graph\"))"
        (lambda (_prompt choices _def)
          (setq seen-choices choices)
          skg--relRepo-no-override))
       (should (equal seen-choices
                      (list "public" "private" "trusted"
                            skg--relRepo-no-override)))
       (should-not (string-match-p "relRepo"
                                   (test--buffer-line 2)))))))

;; --- The recursive walk: skg--request-relRepo-recursive-walk ---

(defvar test--recursive-content-tree
  (concat
   "* (skg node (gnid r) (skgRepos (nodeRepo public))) r\n"
   "** (skg node (gnid a) (skgRepos (nodeRepo public))) a\n"
   "*** (skg node (gnid b) (skgRepos (nodeRepo public))) b\n"
   "** (skg node (gnid c) (skgRepos (nodeRepo public)) noClaim) c\n"
   "*** (skg node (gnid d) (skgRepos (nodeRepo public))) d\n"
   "** (skg node (gnid e) (skgRepos (nodeRepo public)) writeProtected) e\n"
   "*** (skg node (gnid f) (skgRepos (nodeRepo public))) f\n"
   "** (skg followsFolder)\n"
   "*** (skg node (gnid g) (skgRepos (nodeRepo public))) g\n"
   "**** (skg node (gnid h) (skgRepos (nodeRepo public))) h\n"
   "** (skg aliasFolder) aliases\n")
  "A view-root tree exercising the walk's qualification and pruning:
true content (a, b), an false branch (c, d), an
write-protected-but-true member (e) over content (f), a
followsFolder member (g) over followee-as-such content (h), and an
aliasFolder.")

(defun test--line-of-id (gnid)
  "Return the text of the buffer line whose metadata carries ID."
  (save-excursion
    (goto-char (point-min))
    (search-forward (format "(gnid %s)" gnid))
    (buffer-substring-no-properties
     (line-beginning-position) (line-end-position))))

(ert-deftest test-recursive-walk-content ()
  "Kind `content' hits true content children of editable
occurrence parents only: the root's own (na) relationship is skipped, the
false branch and everything below the write-protected node and the
followee-as-such member are pruned, and folder members are untouched."
  (test--with-skg-content-view
   test--recursive-content-tree
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (let ((count (skg--request-relRepo-recursive-walk
                   'content "trusted")))
       (should (= count 3)) ;; a, b, e
       (dolist (gnid '("a" "b" "e"))
         (should (string-match-p "(relRepo trusted)"
                                 (test--line-of-id gnid))))
       (dolist (gnid '("r" "c" "d" "f" "g" "h"))
         (should-not (string-match-p "relRepo"
                                     (test--line-of-id gnid))))))))

(ert-deftest test-recursive-walk-followee ()
  "Kind `followee' hits only the claiming followsFolder members, leaving content
children and followee-as-such content untouched."
  (test--with-skg-content-view
   test--recursive-content-tree
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (let ((count (skg--request-relRepo-recursive-walk
                   'followee "private")))
       (should (= count 1)) ;; g
       (should (string-match-p "(relRepo private)"
                               (test--line-of-id "g")))
       (dolist (gnid '("r" "a" "b" "c" "d" "e" "f" "h"))
         (should-not (string-match-p "relRepo"
                                     (test--line-of-id gnid))))))))

(ert-deftest test-recursive-walk-root-relationship-inclusive ()
  "Starting the walk below the view root includes the start node's
own relationship to its view-parent."
  (test--with-skg-content-view
   test--recursive-content-tree
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (search-forward "(gnid a)")
     (beginning-of-line)
     (let ((count (skg--request-relRepo-recursive-walk
                   'content "trusted")))
       (should (= count 2)) ;; a and b
       (should (string-match-p "(relRepo trusted)"
                               (test--line-of-id "a")))
       (should (string-match-p "(relRepo trusted)"
                               (test--line-of-id "b")))))))

(ert-deftest test-recursive-walk-prunes-write-protected-folder ()
  "A write-protected folder's whole branch is pruned: even a editable
member's content children are not reached."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid recorder) (skgRepos (nodeRepo public))) recorder\n"
    "** (skg hiderFolder)\n"
    "*** (skg node (gnid s) (skgRepos (nodeRepo public))) s\n"
    "**** (skg node (gnid sc) (skgRepos (nodeRepo public))) sc\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (should (= 0 (skg--request-relRepo-recursive-walk
                   'content "trusted")))
     (dolist (gnid '("s" "sc"))
       (should-not (string-match-p "relRepo"
                                   (test--line-of-id gnid)))))))

(ert-deftest test-recursive-walk-write-protected-folder-viewparent ()
  "A writable folder under a write-protected viewparent is not collected
at save, so its members do not match -- whether the walk starts at the
folder's viewparent (pruned below the write-protected node) or at the
folder itself (refused by `skg--folder-viewparent-editable-p')."
  (let ((tree (concat
               "* (skg node (gnid anchor) (skgRepos (nodeRepo public)) writeProtected) anchor\n"
               "** (skg followsFolder)\n"
               "*** (skg node (gnid g) (skgRepos (nodeRepo public))) g\n")))
    (test--with-skg-content-view
     tree test--config-public-private-trusted
     (lambda ()
       (goto-char (point-min))
       (should (= 0 (skg--request-relRepo-recursive-walk
                     'followee "trusted")))
       (should-not (string-match-p "relRepo"
                                   (test--line-of-id "g")))))
    (test--with-skg-content-view
     tree test--config-public-private-trusted
     (lambda ()
       (goto-char (point-min))
       (search-forward "followsFolder")
       (beginning-of-line)
       (should (= 0 (skg--request-relRepo-recursive-walk
                     'followee "trusted")))
       (should-not (string-match-p "relRepo"
                                   (test--line-of-id "g")))))))

(ert-deftest test-recursive-walk-removes-overrides ()
  "The no-override choice removes pending repo requests throughout
the subtree, while preserving derived facts."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid r) (skgRepos (nodeRepo public))) r\n"
    "** (skg node (gnid a) (skgRepos (nodeRepo public) (relRepo trusted)) (editRequest (relRepo trusted))) a\n"
    "*** (skg node (gnid b) (skgRepos (nodeRepo public) (relRepo private)) (editRequest (relRepo private))) b\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (should (= 2 (skg--request-relRepo-recursive-walk
                   'content skg--relRepo-no-override)))
     (dolist (gnid '("a" "b"))
       (should-not (string-match-p "editRequest"
                                   (test--line-of-id gnid)))))))

;; --- The kind menu: skg--select-relationship-kind ---

(ert-deftest test-relationship-kind-menu-settable-roles ()
  "The menu tree offers exactly the two writable kinds, one per
writable position, and covers all four schema relations."
  (should (equal (mapcar #'car (skg--relationship-kind-menu-tree))
                 '("contains" "linksTo" "follows" "hides")))
  (should (equal (delq nil
                       (mapcar (lambda (role) (nth 1 role))
                               (apply #'append
                                      (mapcar #'cdr
                                              (skg--relationship-kind-menu-tree)))))
                 '(content followee))))

(defun test--choose-menu-role (role-line)
  "In the relationship-kind menu buffer, move to ROLE-LINE and choose it."
  (with-current-buffer "*skg-relationship-kinds*"
    (goto-char (point-min))
    (search-forward role-line)
    (beginning-of-line)
    (skg--relationship-kind-menu-choose)))

(ert-deftest test-relationship-kind-menu-choose ()
  "RET on a settable role calls the continuation with its kind; RET
on a write-protected role refuses; RET on a relation (level-1) headline
does neither."
  (unwind-protect
      (progn
        (let (chosen)
          (cl-letf (((symbol-function 'pop-to-buffer)
                     (lambda (buffer &rest _) (set-buffer buffer))))
            (skg--select-relationship-kind
             (lambda (kind) (setq chosen kind))))
          (with-current-buffer "*skg-relationship-kinds*"
            (goto-char (point-min))
            (search-forward "* follows")
            (beginning-of-line)
            (skg--relationship-kind-menu-choose) ;; level-1: a no-op
            (should-not chosen)
            (should-error (test--choose-menu-role "** follower")
                          :type 'user-error))
          (test--choose-menu-role "** content")
          (should (eq chosen 'content))
          ;; Choosing killed the menu buffer.
          (should-not (get-buffer "*skg-relationship-kinds*"))))
    (when (get-buffer "*skg-relationship-kinds*")
      (kill-buffer "*skg-relationship-kinds*"))))

(ert-deftest test-set-relRepo-recursive-end-to-end ()
  "The full command: menu choice, repo prompt, walk. Point and
window plumbing are stubbed as in the other handler tests."
  (test--with-skg-content-view
   test--recursive-content-tree
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (let ((view-buffer (current-buffer)))
       (unwind-protect
           (progn
             (cl-letf (((symbol-function 'pop-to-buffer)
                        (lambda (buffer &rest _) (set-buffer buffer)))
                       ((symbol-function 'completing-read)
                        (lambda (&rest _) "trusted")))
               (skg-request-relRepo-recursive)
               (test--choose-menu-role "** content"))
             (with-current-buffer view-buffer
               (dolist (gnid '("a" "b" "e"))
                 (should (string-match-p "(relRepo trusted)"
                                         (test--line-of-id gnid))))
               (should-not (string-match-p "relRepo"
                                           (test--line-of-id "g")))))
         (when (get-buffer "*skg-relationship-kinds*")
           (kill-buffer "*skg-relationship-kinds*")))))))

;; --- set-repo and write-protected occurrences ---
;; (Here rather than in test-skg-metadata.el because these need the
;; config harness. What a move strands, the save decides; see
;; tests/strandeds.rs and tests/unit/strandeds.rs.)

(defun test--messages-during (fn)
  "Run FN with `message' captured; return (RESULT . MESSAGES)."
  (let (messages)
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (when fmt
                   (push (apply #'format fmt args) messages))
                 nil)))
      (cons (funcall fn) (nreverse messages)))))

(ert-deftest test-set-repo-recursive-warns-about-write-protected ()
  "A write-protected matching instance is not edited; its ID goes to
*Messages* and the summary carries a loud WARNING. Nothing is asked:
what a move strands, the save decides."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid r) (skgRepos (nodeRepo private))) r\n"
    "** (skg node (gnid e) (skgRepos (nodeRepo private)) writeProtected) e\n"
    "*** (skg node (gnid f) (skgRepos (nodeRepo private))) f\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (cl-letf (((symbol-function 'skg--prompt-for-repo-change)
                (lambda (_current) "public"))
               ((symbol-function 'y-or-n-p)
                (lambda (_prompt)
                  (error "set-repo should ask nothing"))))
       (let ((msgs (cdr (test--messages-during
                         (lambda () (skg-request-repo t))))))
         (should (seq-find (lambda (m)
                             (and (string-match-p "not changed" m)
                                  (string-match-p ": e" m)
                                  (string-match-p "refuse" m)))
                           msgs))
         (should (seq-find (lambda (m)
                             (and (string-match-p "WARNING" m)
                                  (string-match-p "\\*Messages\\*" m)
                                  (string-match-p "refuse" m)))
                           msgs))))
     (should (string-match-p "(skgRepos (nodeRepo private))" (test--line-of-id "e")))
     (dolist (gnid '("r" "f"))
       (should (string-match-p "(skgRepos (nodeRepo public))"
                               (test--line-of-id gnid)))))))

(ert-deftest test-set-repo-recursive-repeat-follows-its-editable-occurrence ()
  "A write-protected repeat of a node whose editable occurrence the move
changes is left as rendered (the save ignores it) and raises no warning:
the node does move."
  (test--with-skg-content-view
   (concat
    "* (skg node (gnid r) (skgRepos (nodeRepo private))) r\n"
    "** (skg node (gnid a) (skgRepos (nodeRepo private))) a\n"
    "*** (skg node (gnid x) (skgRepos (nodeRepo private))) x\n"
    "** (skg node (gnid b) (skgRepos (nodeRepo private))) b\n"
    "*** (skg node (gnid x) (skgRepos (nodeRepo private)) writeProtected) x again\n")
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (cl-letf (((symbol-function 'skg--prompt-for-repo-change)
                (lambda (_current) "trusted")))
       (let ((msgs (cdr (test--messages-during
                         (lambda () (skg-request-repo t))))))
         (should-not (seq-find (lambda (m)
                                 (or (string-match-p "not changed" m)
                                     (string-match-p "WARNING" m)))
                               msgs))))
     (should (string-match-p "(skgRepos (nodeRepo trusted))" (test--line-of-id "x")))
     (should (string-match-p
              "(skgRepos (nodeRepo private)) writeProtected"
              (save-excursion
                (goto-char (point-min))
                (search-forward "x again")
                (buffer-substring (line-beginning-position)
                                  (line-end-position))))))))

(ert-deftest test-set-repo-single-write-protected-warns-and-skips ()
  "A single move of a write-protected instance edits nothing and warns."
  (test--with-skg-content-view
   "* (skg node (gnid x) (skgRepos (nodeRepo private)) writeProtected) x\n"
   test--config-public-private-trusted
   (lambda ()
     (goto-char (point-min))
     (cl-letf (((symbol-function 'skg--prompt-for-repo-change)
                (lambda (_current) "public")))
       (let ((msgs (cdr (test--messages-during
                         (lambda () (skg-request-repo))))))
         (should (seq-find (lambda (m) (string-match-p "WARNING" m))
                           msgs))))
     (should (string-match-p "(skgRepos (nodeRepo private))" (test--line-of-id "x")))
     (should-not (string-match-p "(skgRepos (nodeRepo public))"
                                 (test--line-of-id "x"))))))

(ert-deftest test-set-repo-messages-word-for-word ()
  "Each message `skg-request-repo' shows, whole and in order: a move's
summary, singular and plural, with the write-protected ID and the
WARNING; a repo left as it was; and the refusals of a repo name with
whitespace and of a node with no repo."
  (let ((moved-with (lambda (text recursive answer)
                      (let (msgs)
                        (test--with-skg-content-view
                         text test--config-public-private-trusted
                         (lambda ()
                           (goto-char (point-min))
                           (cl-letf (((symbol-function 'skg--prompt-for-repo-change)
                                      (lambda (_current) answer)))
                             (setq msgs (condition-case err
                                            (cdr (test--messages-during
                                                  (lambda () (skg-request-repo recursive))))
                                          (user-error (list 'error (cadr err))))))))
                        msgs))))
    (should (equal (funcall moved-with
                            (concat
                             "* (skg node (gnid r) (skgRepos (nodeRepo private))) r\n"
                             "** (skg node (gnid e) (skgRepos (nodeRepo private)) writeProtected) e\n"
                             "*** (skg node (gnid f) (skgRepos (nodeRepo private))) f\n")
                            t "public")
                   '("skg-request-repo: write-protected occurrence not changed (the save would refuse its edit): e"
                     "Repo changed from private to public on 2 nodes. Save to apply.  WARNING: 1 write-protected node not changed -- the save would refuse their edits. See *Messages* for the ID list.")))
    (should (equal (funcall moved-with
                            "* (skg node (gnid r) (skgRepos (nodeRepo private))) r\n"
                            nil "public")
                   '("Repo changed from private to public on 1 node. Save to apply.")))
    (should (equal (funcall moved-with
                            "* (skg node (gnid r) (skgRepos (nodeRepo private))) r\n"
                            nil "private")
                   '("Repo unchanged: private")))
    (should (equal (funcall moved-with
                            "* (skg node (gnid r) (skgRepos (nodeRepo private))) r\n"
                            nil "pub lic")
                   '(error "Repo names cannot contain whitespace")))
    (should (equal (funcall moved-with
                            "* (skg node (gnid r)) r\n"
                            nil "public")
                   '(error "Node has no repo")))))

(provide 'test-skg-set-relRepo)
