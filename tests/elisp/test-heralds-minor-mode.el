(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'heralds-minor-mode)
(require 'skg-request-herald-rules) ;; skg-request-herald-rules, for the label tests
(require 'skg-request-views)      ;; the view-request gestures
(require 'skg-request-flag-state) ;; skg--stamp-search-matching-request
(require 'skg-request-repo)           ;; skg-request-repo, skg-request-repo-recursive
(require 'skg-restore-requests)       ;; skg-restore-deleted-node, skg-restore-removed-membership
(require 'skg-detach-attach)          ;; skg-detach
(require 'skg-request-view-heralds)
(skg-test-install-herald-script)

(ert-deftest test-heralds-the-label-table-says-which-skgrepos-are-foreign ()
  "An entry ending in `foreign' names a skgrepo the user does not own;
one the table lacks counts as foreign too, unless the table is empty."
  (let ((heralds--skgrepo-labels nil)
        (heralds--foreign-skgrepos nil))
    (should-not (heralds-foreign-skgrepo-p "anything"))
    (heralds-install-skgrepo-labels
     '(skgrepoLabels ("main" "m") ("theirs" "their" foreign)))
    (should (equal heralds--foreign-skgrepos '("theirs")))
    (should-not (heralds-foreign-skgrepo-p "main"))
    (should (heralds-foreign-skgrepo-p 'theirs))
    (should (heralds-foreign-skgrepo-p "unconfigured"))))

(defmacro test-heralds--drawing-edits-by-redrawing (&rest body)
  "Run BODY with the heralds of edited lines drawn as the server draws
them: the buffer's heralds drawn anew from its text."
  `(let ((heralds-edit-drawer (lambda (buffer _edits)
                                (with-current-buffer buffer (skg-test-draw-heralds)))))
     ,@body))

(defun test-heralds--folder-display (lines &optional edit)
  "The display text of the folder headline among LINES, with heralds
on, after EDIT (a function called with point at the buffer's start),
if given, and the heralds of the lines it edited drawn."
  (with-temp-buffer
    (org-mode)
    (insert (mapconcat #'identity lines "\n") "\n")
    (heralds-minor-mode 1)
    (when edit
      (goto-char (point-min))
      (test-heralds--drawing-edits-by-redrawing
       (funcall edit)
       (heralds-flush-edits)))
    (goto-char (point-min))
    (re-search-forward "(skg [a-zA-Z]*Folder)")
    (let ((ov (cl-find-if (lambda (ov) (overlay-get ov 'display))
                          (overlays-at (match-beginning 0)))))
      (should ov)
      (substring-no-properties (overlay-get ov 'display)))))

(ert-deftest test-heralds-a-folder-is-changed-by-its-members ()
  "The server writes a folder as its bare atom. Its headline renders
\"its ... changed ...\" when a member carries a change of its
relationship (a '(diff (rel ...))', or a '(relRepoMove ...)' child),
with ✓ when every such change is processed, and its ordinary label
otherwise. Editing a member rerenders the folder's herald."
  (let ((ordinary (substring-no-properties
                   (skg-test-herald-of-metadata "(skg containerFolder)")))
        (changed "☮ its other containers changed (other files)")
        (processed-member "*** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim writeProtected (diff (rel added) (leaves 1 rel) (processed rel))) c")
        (unprocessed-member "*** (skg (vnid 3) node (gnid d) (skgRepos (nodeRepo r)) noClaim writeProtected (diff (rel removed) (leaves 1 rel))) d"))
    (should (equal (test-heralds--folder-display
                    (list "* (skg node (gnid r) (skgRepos (nodeRepo r))) r"
                          "** (skg containerFolder)"
                          processed-member))
                   (concat changed "✓")))
    (should (equal (test-heralds--folder-display
                    (list "* (skg node (gnid r) (skgRepos (nodeRepo r))) r"
                          "** (skg containerFolder)"
                          processed-member
                          unprocessed-member))
                   changed))
    ;; A member whose relRepo moved: changed, processed once the move is.
    (should (equal (test-heralds--folder-display
                    '("** (skg containerFolder)"
                      "*** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim writeProtected) c"
                      "**** (skg (relRepoMove (old a) (new b)) (diff (leaves 1)))"))
                   changed))
    (should (equal (test-heralds--folder-display
                    '("** (skg containerFolder)"
                      "*** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim writeProtected) c"
                      "**** (skg (relRepoMove (old a) (new b)) (diff (leaves 1) (processed)))"))
                   (concat changed "✓")))
    ;; No member's relationship changed: the ordinary label. A
    ;; grandchild's '(rel ...)' is no member's.
    (should (equal (test-heralds--folder-display
                    '("** (skg containerFolder)"
                      "*** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim writeProtected (diff (node added) (leaves 1 node))) c"
                      "**** (skg node (gnid g) (skgRepos (nodeRepo r)) (diff (rel added) (leaves 1 rel))) g"
                      "** (skg node (gnid s) (skgRepos (nodeRepo r)) (diff (rel added) (leaves 1 rel))) sibling"))
                   ordinary))
    ;; Editing a member's line rerenders its folder.
    (should (equal (test-heralds--folder-display
                    (list "** (skg containerFolder)" unprocessed-member)
                    (lambda ()
                      (search-forward "(leaves 1 rel)")
                      (insert " (processed rel)")))
                   (concat changed "✓")))))

(defun test-heralds--last-line-display (lines)
  "The display text of the herald on the last of LINES, with heralds on."
  (with-temp-buffer
    (org-mode)
    (insert (mapconcat #'identity lines "\n") "\n")
    (heralds-minor-mode 1)
    (goto-char (point-max))
    (forward-line -1)
    (search-forward "(skg")
    (let ((ov (cl-find-if (lambda (ov) (overlay-get ov 'display))
                          (overlays-at (match-beginning 0)))))
      (and ov (substring-no-properties (overlay-get ov 'display))))))

(ert-deftest test-heralds-a-pending-detachment-renders-as-a-request ()
  "A child that is 'noClaim' and warranted under an editable parent (a
node that is not write-protected, or an editable folder whose
viewparent is one) shows \"detach\". Under a write-protected parent or folder, or
unwarranted, it shows no request."
  (let ((child "** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim) c")
        (editable "* (skg node (gnid r) (skgRepos (nodeRepo r))) r")
        (protected "* (skg node (gnid r) (skgRepos (nodeRepo r)) writeProtected) r"))
    (should (equal (test-heralds--last-line-display (list editable child))
                   "detach"))
    (should-not (test-heralds--last-line-display (list protected child)))
    (should (equal (test-heralds--last-line-display
                    (list editable
                          "** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim (view noWarrant)) c"))
                   "⊥"))
    (should-not (test-heralds--last-line-display
                 (list "** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim) a root")))
    (should (equal (test-heralds--last-line-display
                    (list editable "** (skg aliasFolder) aliases"
                          "*** (skg alias noClaim) an alias"))
                   "alias detach"))
    (should (equal (test-heralds--last-line-display
                    (list protected "** (skg aliasFolder) aliases"
                          "*** (skg alias noClaim) an alias"))
                   "alias"))
    (should (equal (test-heralds--last-line-display
                    (list editable "** (skg containerFolder) containers"
                          "*** (skg node (gnid c) (skgRepos (nodeRepo r)) noClaim writeProtected) c"))
                   "☮"))))

;; Every request a gesture stages for the next save shows in the
;; herald of its headline before the save ('docs/heralds.org',
;; "Other heralds"). Each test below runs the gesture itself on the last
;; headline of a buffer whose heralds are on, and reads that
;; headline's herald.

(defconst test-heralds--editable-root
  "* (skg (vnid 1) node (gnid r) (skgRepos (nodeRepo main)) (view repoBoundary)) r"
  "An editable root in the skgrepo 'main', labeled \"m\".")

(defconst test-heralds--child-at-home
  "** (skg (vnid 2) node (gnid c) (skgRepos (nodeRepo main))) c"
  "A child of `test-heralds--editable-root' in its skgrepo, so drawn
with no home herald.")

(defun test-heralds--last-line-display-after (lines gesture)
  "The herald of the last of LINES, with heralds on, before and after
GESTURE runs with point at the start of that line, as (BEFORE AFTER).
The gestures that save are kept from saving."
  (with-temp-buffer
    (org-mode)
    (insert (mapconcat #'identity lines "\n") "\n")
    (heralds-minor-mode 1)
    (let ((display
           (lambda ()
             (save-excursion
               (goto-char (point-max))
               (forward-line -1)
               (search-forward "(skg")
               (let ((ov (cl-find-if (lambda (ov) (overlay-get ov 'display))
                                     (overlays-at (match-beginning 0)))))
                 (and ov (substring-no-properties
                          (overlay-get ov 'display))))))))
      (list (funcall display)
            (progn
              (goto-char (point-max))
              (forward-line -1)
              (test-heralds--drawing-edits-by-redrawing
               (cl-letf (((symbol-function 'skg-request-save-buffer) #'ignore))
                 (funcall gesture))
               (heralds-flush-edits))
              (funcall display))))))

(defun test-heralds--shows-after (lines gesture expected)
  "Assert that GESTURE on the last of LINES makes its herald show
EXPECTED, which it did not show before."
  (let ((before-and-after
         (test-heralds--last-line-display-after lines gesture)))
    (should-not (and (car before-and-after)
                     (string-match-p (regexp-quote expected)
                                     (car before-and-after))))
    (should (cadr before-and-after))
    (should (string-match-p (regexp-quote expected)
                            (cadr before-and-after)))))

(ert-deftest test-heralds-a-pending-home-skgrepo-move-shows ()
  "C-c s s on a child in its parent's skgrepo, which the server drew with
no home herald, shows the move as \"⌂:LABEL\" before the save."
  (should (equal (test-heralds--last-line-display-after
                  (list test-heralds--editable-root test-heralds--child-at-home)
                  (lambda ()
                    (cl-letf (((symbol-function 'skg--prompt-for-repo-change)
                               (lambda (_current) "pub")))
                      (skg-request-repo))))
                 '(nil "⌂:public"))))

(ert-deftest test-heralds-a-pending-home-skgrepo-move-shows-on-a-boundary ()
  "C-c s s on a root, drawn at a home skgrepo boundary already, shows
the new skgrepo's label in place of the old."
  (should (equal (test-heralds--last-line-display-after
                  (list test-heralds--editable-root)
                  (lambda ()
                    (cl-letf (((symbol-function 'skg--prompt-for-repo-change)
                               (lambda (_current) "pub")))
                      (skg-request-repo))))
                 '("⌂:m" "⌂:public"))))

(ert-deftest test-heralds-a-pending-recursive-home-skgrepo-move-shows ()
  "C-c s S shows the move on every headline it moves."
  (with-temp-buffer
    (org-mode)
    (insert test-heralds--editable-root "\n"
            test-heralds--child-at-home "\n")
    (heralds-minor-mode 1)
    (goto-char (point-min))
    (test-heralds--drawing-edits-by-redrawing
     (cl-letf (((symbol-function 'skg--prompt-for-repo-change)
                (lambda (_current) "pub")))
       (skg-request-repo-recursive))
     (heralds-flush-edits))
    (goto-char (point-min))
    (dolist (_line '(root child))
      (search-forward "(skg")
      (should (equal (substring-no-properties
                      (overlay-get (cl-find-if (lambda (ov) (overlay-get ov 'display))
                                               (overlays-at (match-beginning 0)))
                                   'display))
                     "⌂:public"))
      (forward-line 1))))

(ert-deftest test-heralds-a-pending-attribution-strip-shows ()
  (test-heralds--shows-after
   (list test-heralds--editable-root test-heralds--child-at-home)
   #'skg-strip-attribution "request:strip attribution"))

(ert-deftest test-heralds-a-pending-delete-shows ()
  (test-heralds--shows-after
   (list test-heralds--editable-root test-heralds--child-at-home)
   #'skg-delete "delete"))

(ert-deftest test-heralds-a-pending-merge-shows ()
  (test-heralds--shows-after
   (list test-heralds--editable-root test-heralds--child-at-home)
   (lambda () (skg-request-merge "acquiree")) "merge:acquiree"))

(ert-deftest test-heralds-a-pending-relRepo-request-shows ()
  "The request 'skg-request-relRepo' writes, on a node, an alias and an
unknown viewnode."
  (let ((write (lambda () (skg--write-edit-request '(relRepo pub)))))
    (test-heralds--shows-after
     (list test-heralds--editable-root test-heralds--child-at-home)
     write "request:~pub")
    (test-heralds--shows-after
     (list test-heralds--editable-root "** (skg (vnid 2) aliasFolder) aliases"
           "*** (skg (vnid 3) alias) an alias")
     write "request:~pub")
    (test-heralds--shows-after
     (list test-heralds--editable-root "** (skg (vnid 2) unknown (gnid u)) u")
     write "request:~pub")))

(ert-deftest test-heralds-a-pending-flag-request-shows ()
  (test-heralds--shows-after
   (list test-heralds--editable-root test-heralds--child-at-home)
   (lambda () (skg--stamp-search-matching-request t))
   "request:no search matching")
  (test-heralds--shows-after
   (list test-heralds--editable-root test-heralds--child-at-home)
   (lambda () (skg--stamp-search-matching-request nil))
   "request:search matching"))

(ert-deftest test-heralds-a-pending-detach-shows ()
  (test-heralds--shows-after
   (list test-heralds--editable-root test-heralds--child-at-home)
   #'skg-detach "detach"))

(ert-deftest test-heralds-a-pending-restore-node-shows ()
  (test-heralds--shows-after
   (list test-heralds--editable-root
         "** (skg (vnid 2) ghost (gnid g) (skgRepos (nodeRepo main)) (diff (node removed) (rel removed) (leaves 2 node rel))) g")
   #'skg-restore-deleted-node "restore node"))

(ert-deftest test-heralds-a-pending-restore-membership-shows ()
  (test-heralds--shows-after
   (list test-heralds--editable-root
         "** (skg (vnid 2) node (gnid c) (skgRepos (nodeRepo main)) noClaim (diff (rel removed) (leaves 1 rel))) c")
   #'skg-restore-removed-membership "restore membership"))

(ert-deftest test-heralds-a-pending-processed-request-shows ()
  "What the processed gestures write, before the save they start."
  (test-heralds--shows-after
   (list test-heralds--editable-root
         "** (skg (vnid 2) node (gnid c) (skgRepos (nodeRepo main)) (diff (node added) (leaves 1 node))) c")
   (lambda () (skg-edit-metadata-at-point
               '(skg (editRequest (processed node)))))
   "request:processed:node"))

(ert-deftest test-heralds-a-pending-view-request-shows ()
  "Each view request, from the gesture that writes it."
  (dolist (gesture-and-text
           '((skg-request-editable-view . "req:editable")
             (skg-request-write-protected . "req:write-protected")
             (skg-request-write-protected-recursive . "req:write-protected-subtree")
             (skg-show-folderOf-containers . "req:folder:containers")
             (skg-show-folderOf-flags . "req:flags")))
    (test-heralds--shows-after
     (list test-heralds--editable-root test-heralds--child-at-home)
     (car gesture-and-text) (cdr gesture-and-text))))

(ert-deftest test-heralds-minor-mode-toggle ()
  "Test that heralds-minor-mode properly adds and removes overlays."
  (with-temp-buffer
    (progn ;; Insert test text with heralds
      (insert "Test line with (skg node (gnid 123) (view (rels (contains (out 2))) cycle)) herald\n")
      (insert "Another line (skg node (gnid 456) (editRequest delete) (view (rels (mentions (in 3 (substantive 3)))))) more text\n")
      (insert "Plain line without heralds\n"))
    (progn ;; what happens upon enabling heralds-minor-mode
      (heralds-minor-mode 1)
      (let ;; Check that overlays were created
          ((overlays-after-enable (overlays-in (point-min) (point-max))))
        (should (> (length overlays-after-enable) 0))
        (should (cl-some (lambda (ov) (overlay-get ov 'display))
                         overlays-after-enable))
        (message "After enabling: %d overlays found"
                 (length overlays-after-enable))))
    (progn ;; what happens upon disabling it
      (heralds-minor-mode -1) ;; disable
      (let ;; Check that overlays were removed
          ((overlays-after-disable
            (overlays-in (point-min) (point-max))))
        (setq overlays-after-disable ;; Filter to only overlays with 'display property
              (cl-remove-if-not (lambda (ov) (overlay-get ov 'display))
                                overlays-after-disable))
        (message "After disabling: %d overlays with display property found"
                 (length overlays-after-disable))
        (should (= (length overlays-after-disable) 0))))))

(ert-deftest test-heralds-props-render-with-or-without-rels ()
  "The property counts in '(view (props ...))' render after the
relation tokens, as one herald: the rule table draws a sentinel for
'(rels ...)' and another for '(props ...)', and the second leaves no
trace. Without '(rels ...)' the counts still show."
  (should (equal (substring-no-properties
                  (skg-test-herald-of-metadata
                   "(skg node (gnid x) (view (rels (contains (out 3))) (props (aliases 2) (flags 1))))"))
                 "C3 A2 F1"))
  (should (equal (substring-no-properties
                  (skg-test-herald-of-metadata
                   "(skg node (gnid x) (view (props (extraIds 1))))"))
                 "I1")))

(ert-deftest test-heralds-minor-mode-visual-check ()
  "The relationship heralds render from semantic facts with per-token
faces, the ⊥/⟳/delete heralds appear, the sentinel placeholder never
leaks, and the overlay clears on disable. The injected node's rels
payload -- (contains (in 2 (ancestors 1))), birth contains -- renders as
the C token 2aC: the in-side numeral \"2\" (medium), the ancestor \"a\"
at its floor (low), and the birth letter \"C\" (low)."
  (with-temp-buffer
    (insert "Line with (skg node (gnid 123) noClaim (editRequest delete) (view (rels (contains (in 2 (ancestors 1)))) (birth (contains in 1)) noWarrant cycle)) text")
    (progn ;; what happens upon enabling heralds-minor-mode
      (heralds-minor-mode 1)
      (let* ( ( herald-start
                ( save-excursion
                  ( goto-char ( point-min ))
                  ( search-forward "(skg " )
                  ( match-beginning 0 )) )
              ( display-overlay
                ( cl-find-if ( lambda ( ov ) ( overlay-get ov 'display ))
                             ( overlays-at herald-start ))) )
        (should display-overlay)
        (should ( stringp ( overlay-get display-overlay 'display )) )
        (let ( ( display-text ( overlay-get display-overlay 'display )) )
          ;; the sentinel placeholder must never reach the display
          ( should-not ( string-match-p "__RELS_SPANS__" display-text ))
          ( should ( string-match "⊥" display-text ))
          ( should ( string-match "2aC" display-text ))
          ( should ( string-match "⟳" display-text ))
          ( should ( string-match "delete" display-text ))
          ;; per-span faces on the 2aC relationship token
          (let ( ( i ( string-match "2aC" display-text )) )
            ( should ( eq ( get-text-property i 'face display-text )
                          'heralds-medium-face )) ;; the "2"
            ( should ( eq ( get-text-property (+ i 1) 'face display-text )
                          'heralds-low-face )) ;; the "a"
            ( should ( eq ( get-text-property (+ i 2) 'face display-text )
                          'heralds-low-face )) )))) ;; the "C"
    (progn ;; what happens upon disabling it
      (heralds-minor-mode -1)
      (let* ( ( herald-start
                ( save-excursion
                  ( goto-char ( point-min ))
                  ( search-forward "(skg " )
                  ( match-beginning 0 )) )
              ( display-overlay
                ( cl-find-if ( lambda ( ov ) ( overlay-get ov 'display ))
                             ( overlays-at herald-start ))) )
        ( should-not display-overlay )) )) )

(ert-deftest test-heralds-survive-major-mode-switch ()
  "After a major-mode switch orphans overlays, disabling heralds
should still remove them."
  (with-temp-buffer
    (insert "(skg node (gnid 1) (skgRepos (nodeRepo s)) (view (rels (contains (out 2)))))\n")
    (heralds-minor-mode 1)
    ;; Overlays exist
    (should (cl-some (lambda (ov) (overlay-get ov 'heralds))
                     (overlays-in (point-min) (point-max))))
    ;; Major-mode switch kills buffer-local variables but leaves
    ;; the actual overlay objects in the buffer.
    (text-mode)
    (should (cl-some (lambda (ov) (overlay-get ov 'heralds))
                     (overlays-in (point-min) (point-max))))
    ;; Switch back and disable — should clear orphans.
    (org-mode)
    (heralds-minor-mode 1)
    (heralds-minor-mode -1)
    (should-not (cl-some (lambda (ov) (overlay-get ov 'heralds))
                         (overlays-in (point-min) (point-max))))))

;; The server sends the heralds; the tests below stand in for it,
;; calling the handler of its unprompted view-heralds message.

(defun test-heralds--displays ()
  "The display of each herald overlay of the buffer, in order: a
string, or `pending' for one waiting for its herald."
  (mapcar (lambda (ov) (if (overlay-get ov 'heralds-pending)
                           'pending
                         (substring-no-properties (overlay-get ov 'display))))
          (sort (cl-remove-if-not (lambda (ov) (overlay-get ov 'heralds))
                                  (overlays-in (point-min) (point-max)))
                (lambda (a b) (< (overlay-start a) (overlay-start b))))))

(defmacro test-heralds--in-a-view (lines &rest body)
  "Run BODY in a buffer of the view \"v\" holding LINES, heralds on,
before the server has sent any, the test stand-in that draws them on
turning on put aside."
  (declare (indent 1))
  `(let ((heralds-minor-mode-hook
          (remove #'skg-test--draw-heralds-on-turning-on heralds-minor-mode-hook)))
     (with-temp-buffer
       (org-mode)
       (setq-local skg-view-id "v")
       (insert (mapconcat #'identity ,lines "\n") "\n")
       (heralds-minor-mode 1)
       ,@body)))

(defun test-heralds--send (message)
  "Have the view-heralds handler read MESSAGE, as the server sends it."
  (heralds--receive-view-heralds
   nil (prin1-to-string `((response-type view-heralds) ,@message))))

(ert-deftest test-heralds-a-view-is-pending-until-its-heralds-come ()
  "Until the server sends a view's heralds, each metadata is hidden;
then each headline shows the herald of its viewnode ID, styled, or its
metadata when the server drew none."
  (test-heralds--in-a-view
      '("* (skg (vnid 1) node (gnid a) (view cycle)) a"
        "* (skg (vnid 2) node (gnid b)) b"
        "* (skg (vnid 3) node (gnid c)) c")
    (should (equal (test-heralds--displays) '(pending pending pending)))
    (test-heralds--send '((view "v") (scheme "default") (complete t)
                          (heralds ("1" (("⟳" medium))) ("2" nil) ("3" (("x" nil) ("y" stop))))))
    (should (equal (test-heralds--displays) '("⟳" "xy")))
    (should (eq (get-text-property 0 'face (overlay-get (car (overlays-at 3)) 'display))
                'heralds-medium-face))))

(ert-deftest test-heralds-a-headline-takes-the-color-the-script-gives ()
  "A herald's color rides on an overlay of its line, and colors the
headline's level face; a partial message drawing a headline anew
without one takes it away."
  (require 'skg-buffer)
  (test-heralds--in-a-view
      '("* (skg (vnid 1) node (gnid a)) a"
        "** (skg (vnid 2) node (gnid b)) b")
    (test-heralds--send '((view "v") (complete t)
                          (heralds ("1" nil "#ff6060") ("2" (("x" nil)) "#60e660"))))
    (let ((color-on-line
           (lambda (line)
             (save-excursion
               (goto-char (point-min))
               (forward-line (1- line))
               (seq-some (lambda (ov) (overlay-get ov 'skg-headline-color))
                         (overlays-in (line-beginning-position) (line-end-position)))))))
      (should (equal (funcall color-on-line 1) "#ff6060"))
      (should (equal (funcall color-on-line 2) "#60e660"))
      (cl-letf (((symbol-function 'derived-mode-p) (lambda (&rest _) t)))
        (goto-char (point-min))
        (forward-line 1)
        (looking-at "\\*+ ")
        (should (equal (skg--headline-color-face 'org-level-2) ;; :inherit first: see the PITFALL
                       '(:inherit org-level-2 :foreground "#60e660")))
        (should (eq (skg--headline-color-face 'org-hide) 'org-hide))
        (let ((skg-rainbow-headlines nil))
          (should (eq (skg--headline-color-face 'org-level-2) 'org-level-2))))
      (test-heralds--send '((view "v") (complete nil) (heralds ("2" (("y" nil))))))
      (should-not (funcall color-on-line 2))
      (should (equal (funcall color-on-line 1) "#ff6060")))))

(ert-deftest test-heralds-a-new-headline-takes-its-levels-color ()
  "A headline the server has not drawn, as one just typed, takes the
color of its level's headlines; deeper than any colored level, that of
the deepest; and none when no headline has a color. A full redraw
forgets the levels' colors."
  (require 'skg-buffer)
  (test-heralds--in-a-view
      '("* (skg (vnid 1) node (gnid a)) a"
        "** (skg (vnid 2) node (gnid b)) b"
        "** typed, at level 2"
        "**** typed, at level 4")
    (let ((face-on-line
           (lambda (line level)
             (cl-letf (((symbol-function 'derived-mode-p) (lambda (&rest _) t)))
               (goto-char (point-min))
               (forward-line (1- line))
               (looking-at "\\*+ ")
               (skg--headline-color-face (intern (format "org-level-%d" level)))))))
      (should (eq (funcall face-on-line 3 2) 'org-level-2)) ;; no colors yet
      (test-heralds--send '((view "v") (complete t)
                            (heralds ("1" nil "#ff6060") ("2" nil "#60e660"))))
      (should (equal (funcall face-on-line 3 2) '(:inherit org-level-2 :foreground "#60e660")))
      (should (equal (funcall face-on-line 4 4) '(:inherit org-level-4 :foreground "#60e660")))
      (test-heralds--send '((view "v") (complete t) (heralds ("1" nil) ("2" nil))))
      (should (eq (funcall face-on-line 3 2) 'org-level-2)))))

(ert-deftest test-heralds-a-headline-is-drawn-in-its-color-over-its-level-face ()
  "On a terminal, a headline's title is drawn in the color the server
gave it, though its level's face has a color of its own: what the eye
sees, which the face's value alone does not settle (the PITFALL of
`skg--headline-color-face'). A second Emacs draws the view on a
terminal that 'script' records; the test reads the drawn color back."
  (skip-unless (and (executable-find "script") (executable-find "emacs")
                    (executable-find "timeout")))
  (let* ((elisp-dir (file-name-directory (locate-library "skg-test-utils.el")))
         (setup (make-temp-file "skg-color" nil ".el"))
         (record (make-temp-file "skg-color" nil ".out"))
         (process-environment (append '("TERM=xterm-256color" "COLORTERM=truecolor")
                                      process-environment)))
    (unwind-protect
        (progn
          (with-temp-file setup
            (prin1 `(progn ;; the timer first, so that an error below cannot keep it running
                      (run-with-timer 2 nil (lambda () (redisplay t) (kill-emacs)))
                      (setq load-prefer-newer t)
                      (load-file ,(expand-file-name "skg-test-utils.el" elisp-dir))
                      (require 'org) (require 'skg-buffer)
                      (custom-set-faces '(org-level-1 ((t (:foreground "#00ff00")))))
                      (switch-to-buffer (get-buffer-create "v"))
                      (insert "* (skg (vnid 1) node (gnid a)) ROOTTITLE\n")
                      (skg-content-view-mode)
                      (overlay-put (make-overlay 3 30) 'skg-headline-color "#ff0000"))
                   (current-buffer)))
          (call-process "timeout" nil nil nil "30" "script" "-qc"
                        (format "emacs -nw -Q -l %s" (shell-quote-argument setup))
                        record)
          (let* ((drawn (with-temp-buffer
                          (set-buffer-multibyte nil)
                          (insert-file-contents-literally record)
                          (buffer-string)))
                 (at (string-search "ROOTTITLE" drawn))
                 (colors nil))
            (should at)
            (let ((start 0) (before (substring drawn 0 at)))
              (while (string-match "\e\\[38;2;\\([0-9;]+\\)m" before start)
                (setq colors (match-string 1 before) start (match-end 0))))
            (should (equal colors "255;0;0"))))
      (delete-file setup)
      (delete-file record))))

(ert-deftest test-heralds-a-partial-message-replaces-only-the-headlines-it-names ()
  "A message with '(complete nil)' replaces the heralds it names, and
keeps the rest; one with '(complete t)' replaces them all."
  (test-heralds--in-a-view
      '("* (skg (vnid 1) node (gnid a)) a"
        "* (skg (vnid 2) node (gnid b)) b")
    (test-heralds--send '((view "v") (complete t) (heralds ("1" (("one" nil))) ("2" (("two" nil))))))
    (test-heralds--send '((view "v") (complete nil) (heralds ("2" (("TWO" nil))))))
    (should (equal (test-heralds--displays) '("one" "TWO")))
    (test-heralds--send '((view "v") (complete t) (heralds ("1" (("ONE" nil))))))
    (should (equal (test-heralds--displays) '("ONE")))))

(ert-deftest test-heralds-a-message-for-another-view-is-ignored ()
  (test-heralds--in-a-view '("* (skg (vnid 1) node (gnid a)) a")
    (test-heralds--send '((view "w") (complete t) (heralds ("1" (("one" nil))))))
    (should (equal (test-heralds--displays) '(pending)))))

(ert-deftest test-heralds-edited-metadata-keeps-its-herald-until-the-new-one-comes ()
  "A headline whose metadata the user edited keeps its herald, with the
request it now makes appended in the style nonstandard, and asks the
server, once Emacs is idle, for the herald of the edited metadata; an
undo brings the old herald back."
  (test-heralds--in-a-view '("* (skg (vnid 1) node (gnid a)) a")
    (test-heralds--send '((view "v") (complete t) (heralds ("1" (("old" nil))))))
    (let ((asked nil))
      (let ((heralds-edit-drawer (lambda (buffer edits) (push (list buffer edits) asked))))
        (goto-char (point-min))
        (search-forward "(gnid a)")
        (insert " (editRequest delete)")
        (should (equal (test-heralds--displays) '("old request:delete")))
        (let ((display (overlay-get (seq-find (lambda (ov) (overlay-get ov 'heralds))
                                              (overlays-in (point-min) (point-max)))
                                    'display)))
          (should (eq (get-text-property (- (length display) 1) 'face display)
                      'heralds-nonstandard-face)))
        (heralds-flush-edits)
        (should (equal asked `((,(current-buffer)
                                (("1" . "(skg (vnid 1) node (gnid a) (editRequest delete))"))))))
        (heralds-flush-edits) ;; asked once
        (should (= (length asked) 1)))
      (test-heralds--send '((view "v") (complete nil) (heralds ("1" (("new" stop))))))
      (should (equal (test-heralds--displays) '("new")))
      (delete-region (- (point) (length " (editRequest delete)")) (point))
      (should (equal (test-heralds--displays) '("old"))))))

(ert-deftest test-heralds-metadata-quoted-in-a-body-is-drawn-alone ()
  "A diff view's old text quotes old lines, metadata and all, in a
body, repeating the viewnode IDs of the view's own headlines. That
metadata is drawn alone, never as the headline whose ID it repeats,
and does not take the headline's herald."
  (test-heralds--in-a-view '("* (skg (vnid 1) flockFolder)"
                             "  ** (skg (vnid 1) forksFolder)")
    (test-heralds--send '((view "v") (complete t)
                          (heralds ("1" (("Its mirrors are these." nil))))))
    (should (equal (test-heralds--displays) '("Its mirrors are these.")))
    (let ((asked nil))
      (let ((heralds-edit-drawer (lambda (_buffer edits) (push edits asked))))
        (heralds-flush-edits))
      (should (equal asked '(((nil . "(skg (vnid 1) forksFolder)"))))))))

(ert-deftest test-heralds-a-withdrawn-request-leaves-the-kept-herald ()
  "When the user takes a request away, the herald the headline keeps
until the server draws it anew loses that request, and gains the one
that replaced it."
  (test-heralds--in-a-view '("* (skg (vnid 1) node (gnid a) (editRequest delete)) a")
    (test-heralds--send '((view "v") (complete t)
                          (heralds ("1" (("2C" nil) (" " nil) ("request:delete" nonstandard))))))
    (let ((heralds-edit-drawer #'ignore))
      (goto-char (point-min))
      (search-forward "(editRequest delete)")
      (replace-match "(editRequest (merge b))")
      (should (equal (test-heralds--displays) '("2C request:merge:b")))
      (search-backward " (editRequest (merge b))")
      (delete-region (point) (+ (point) (length " (editRequest (merge b))")))
      (should (equal (test-heralds--displays) '("2C"))))))

(ert-deftest test-heralds-the-request-texts ()
  "Each request reads as the default scheme draws it."
  (should (equal (heralds--request-texts
                  '(skg node (gnid a)
                        (editRequest delete (merge b) restoreRel restoreNode stripAttribution
                                     (relRepo priv) (flag noSearchMatching true)
                                     (flag noSearchMatching false) (unprocessed node)
                                     (processed node rel) (processed))))
                 '("request:delete" "request:merge:b" "request:restore membership"
                   "request:restore node" "request:strip attribution" "request:~priv"
                   "request:no search matching" "request:search matching"
                   "request:unprocessed:node" "request:processed:node"
                   "request:processed:rel" "request:processed"))))

(ert-deftest test-heralds-view-requests-and-detachments-show-at-once ()
  "A view request shows at once on an edited headline, and so does a
detachment under an editable parent."
  (require 'skg-detach-attach)
  (test-heralds--in-a-view '("* (skg (vnid 1) node (gnid p)) p"
                             "** (skg (vnid 2) node (gnid a)) a")
    (test-heralds--send '((view "v") (complete t) (heralds ("1" (("P" nil))) ("2" (("2C" nil))))))
    (let ((heralds-edit-drawer #'ignore))
      (goto-char (point-min))
      (search-forward "(gnid a)")
      (insert " (viewRequests (folder aliases) flags)")
      (should (equal (test-heralds--displays) '("P" "2C req:folder:aliases req:flags")))
      (insert " noClaim")
      (should (equal (test-heralds--displays)
                     '("P" "2C detach req:folder:aliases req:flags"))))))

(ert-deftest test-heralds-a-processed-request-shows-at-once ()
  "Marking a change processed shows its request at once, after the
herald the headline had, until the server draws it anew."
  (test-heralds--in-a-view '("* (skg (vnid 1) node (gnid a) (diff (rel added) (leaves 1 rel))) a")
    (test-heralds--send '((view "v") (complete t) (heralds ("1" (("~+" nonstandard))))))
    (let ((heralds-edit-drawer #'ignore))
      (goto-char (point-min))
      (search-forward "(gnid a)")
      (insert " (editRequest (processed rel))")
      (should (equal (test-heralds--displays) '("~+ request:processed:rel"))))))

(ert-deftest test-heralds-a-failure-shows-the-metadata-and-says-why-once ()
  "When the script cannot draw (it failed to build, say), each headline
shows its metadata, and the reason is shown once."
  (let ((messages nil)
        (heralds--failures-reported nil))
    (cl-letf (((symbol-function 'message)
               (lambda (format &rest args)
                 (push (apply #'format format args) messages))))
      (test-heralds--in-a-view '("* (skg (vnid 1) node (gnid a)) a")
        (test-heralds--send '((view "v") (error "GHC could not build it")))
        (test-heralds--send '((view "v") (error "GHC could not build it")))
        (should (null (test-heralds--displays)))
        (should (equal messages '("Heralds: GHC could not build it")))))))

(ert-deftest test-heralds-each-buffer-has-its-own-scheme ()
  "A buffer draws by its own `heralds-scheme'; another keeps the
default."
  (let ((one (generate-new-buffer "one"))
        (two (generate-new-buffer "two")))
    (unwind-protect
        (progn
          (dolist (buffer (list one two))
            (with-current-buffer buffer
              (org-mode)
              (insert "* (skg node (gnid x) (editRequest delete) (view (rels (contains (out 3))))) x\n")))
          (with-current-buffer one
            (setq-local heralds-scheme "relationships")
            (heralds-minor-mode 1)
            (should (equal (test-heralds--displays) '("C3"))))
          (with-current-buffer two
            (heralds-minor-mode 1)
            (should (equal (test-heralds--displays) '("C3 request:delete")))))
      (kill-buffer one)
      (kill-buffer two))))

(ert-deftest test-heralds-cycling-asks-the-server-for-the-next-scheme ()
  "`skg-heralds-cycle-scheme' sets the buffer's scheme to the one after
its own, and after the last to the first, and asks the server to draw
the view by it."
  (let ((sent nil)
        (skg-response-handler-map nil)
        (skg-lp--pending-count 0))
    (cl-letf (((symbol-function 'skg-heralds-scheme-names)
               (lambda () '("default" "relationships")))
              ((symbol-function 'skg-tcp-connect-to-rust) (lambda () 'fake))
              ((symbol-function 'skg-send-request-line)
               (lambda (_proc line) (push (car (read-from-string line)) sent)))
              ((symbol-function 'message) #'ignore))
      (with-temp-buffer
        (org-mode)
        (setq-local skg-view-id "v")
        (insert "* (skg node (gnid x) (editRequest delete) (view (rels (contains (out 3))))) x\n")
        (heralds-minor-mode 1)
        (should (equal (test-heralds--displays) '("C3 request:delete")))
        (skg-heralds-cycle-scheme)
        (should (equal heralds-scheme "relationships"))
        (should (equal (car sent) '((request . "set herald scheme") (view . "v")
                                    (scheme . "relationships"))))
        (skg-test-draw-heralds) ;; what the server sends
        (should (equal (test-heralds--displays) '("C3")))
        (skg-heralds-cycle-scheme)
        (should (equal heralds-scheme "default"))))))

(provide 'test-heralds-minor-mode)

(ert-deftest test-heralds-an-edit-reheralds-each-line-it-touched ()
  "An edit of several lines draws the herald of each, the last line of
the buffer included, and of no line it did not touch."
  (with-temp-buffer
    (let ((lines (concat "(skg node (gnid 2) (view (rels (contains (out 2))))) two\n"
                         "no herald here\n"
                         "(skg node (gnid 3) (view (rels (contains (out 2))))) three")))
      (insert "(skg node (gnid 1) (view (rels (contains (out 2))))) one\n" lines)
      (heralds-minor-mode 1) ;; the server draws every line
      (let ((heralded-lines
             (lambda ()
               (sort (delete-dups
                      (cl-loop for overlay in (overlays-in (point-min) (point-max))
                               when (overlay-get overlay 'heralds)
                               collect (line-number-at-pos (overlay-start overlay))))
                     #'<))))
        (goto-char (point-min))
        (delete-region (line-beginning-position 2) (point-max))
        (should (equal (funcall heralded-lines) '(1)))
        (goto-char (point-max))
        (insert lines)
        (should (equal (funcall heralded-lines) '(1 2 4)))
        (goto-char (point-min))
        (insert "plain\n")
        (should (equal (funcall heralded-lines) '(2 3 5)))))))

(defun test-heralds--rules-reply (labels)
  "A herald-rules reply carrying LABELS, a '(skgrepoLabels ...)' form,
as the server sends it."
  (prin1-to-string
   `((response-type herald-rules)
     (content "(skg)")
     ,labels)))

(ert-deftest test-heralds-a-reply-installs-the-labels ()
  "Each new connection asks for the herald rules, for the skgrepo
labels beside them: a restarted server may be another build."
  (let* ((heralds--skgrepo-labels nil)
         (heralds--foreign-skgrepos nil)
         (skg-herald-rules-received nil)
         (skg-response-handler-map nil)
         (skg-lp--pending-count 0))
    (cl-letf (((symbol-function 'skg-tcp-connect-to-rust) (lambda () 'fake))
              ((symbol-function 'skg-send-request-line) #'ignore))
      (dolist (reply (list (test-heralds--rules-reply '(skgrepoLabels ("pub" "public")))
                           (test-heralds--rules-reply '(skgrepoLabels ("pub" "PUB")))))
        (skg-request-herald-rules)
        (funcall (cadr (assoc 'herald-rules skg-response-handler-map))
                 nil reply))
      (should skg-herald-rules-received)
      (should (equal heralds--skgrepo-labels '(("pub" . "PUB")))))))

(ert-deftest test-heralds-a-reply-warns-when-the-shared-files-differ ()
  "The herald-rules reply carries the server's 'shared/' files. When
one differs from what this Emacs loaded, the reply warns, naming it:
an Emacs older than its server once dropped the renamed relation
\"mentions\" from every herald, saying nothing. Matching files warn of
nothing."
  (let* ((same (cons 'sharedData
                     (mapcar (lambda (entry) (list (car entry) (cdr entry)))
                             skg-shared--loaded-texts)))
         (newer (cons 'sharedData
                      (mapcar (lambda (entry)
                                (list (car entry)
                                      (if (equal (car entry) "relations.json")
                                          (concat (cdr entry) " ")
                                        (cdr entry))))
                              skg-shared--loaded-texts)))
         (heralds--skgrepo-labels nil)
         (heralds--foreign-skgrepos nil)
         (skg-herald-rules-received nil)
         (skg-response-handler-map nil)
         (skg-lp--pending-count 0)
         (warnings nil))
    (should (assoc "relations.json" skg-shared--loaded-texts))
    (cl-letf (((symbol-function 'skg-tcp-connect-to-rust) (lambda () 'fake))
              ((symbol-function 'skg-send-request-line) #'ignore)
              ((symbol-function 'display-warning)
               (lambda (_type message &rest _) (push message warnings))))
      (dolist (shared (list same newer))
        (skg-request-herald-rules)
        (funcall (cadr (assoc 'herald-rules skg-response-handler-map))
                 nil (prin1-to-string
                      `((response-type herald-rules)
                        (content "(skg)")
                        (skgrepoLabels)
                        ,shared)))))
    (should (= (length warnings) 1))
    (should (string-match-p "'relations.json'" (car warnings)))
    (should-not (string-match-p "herald-styles" (car warnings)))))

(ert-deftest test-heralds-a-quit-in-the-change-hook-keeps-the-hooks ()
  "Emacs drops every change hook of a buffer when one exits by a quit
or an error; a C-g while a save redrew a view so left its heralds
dead, the mode still on. The heralds' change hook keeps a quit from
escaping, so the hooks stay, and redraws when Emacs is next idle."
  (with-temp-buffer
    (org-mode)
    (insert "* (skg node (gnid x) (view (rels (mentions (out 1 (ancestors 1)))))) x\n")
    (heralds-minor-mode 1)
    (let ((hooks after-change-functions)
          (idle-redraws 0))
      (cl-letf (((symbol-function 'heralds-apply-to-line)
                 (lambda (&rest _) (signal 'quit nil)))
                ((symbol-function 'heralds--redraw-when-idle)
                 (lambda () (setq idle-redraws (1+ idle-redraws)))))
        (insert "* (skg node (gnid y)) y\n"))
      (should (equal after-change-functions hooks))
      (should (= idle-redraws 1)))))

(ert-deftest test-heralds-dropped-change-hooks-are-restored-after-a-command ()
  "Whatever dropped the buffer's change hooks (any hook's error or quit
does), the check after each command restores them, org's with the
heralds', and redraws the heralds; while they stand it does nothing."
  (with-temp-buffer
    (org-mode)
    (insert "* (skg node (gnid x) (view (rels (mentions (out 1 (ancestors 1)))))) x\n")
    (heralds-minor-mode 1)
    (let ((hooks after-change-functions)
          (heralded (lambda ()
                      (cl-some (lambda (ov) (overlay-get ov 'display))
                               (overlays-in (point-min) (point-max))))))
      (should (memq #'heralds-ensure-intact post-command-hook))
      (setq after-change-functions nil) ;; as Emacs leaves them
      (heralds-clear-overlays)
      (should-not (funcall heralded))
      (run-hooks 'post-command-hook)
      (should (equal after-change-functions hooks))
      (should (funcall heralded))
      (heralds-clear-overlays)
      (run-hooks 'post-command-hook) ;; intact: nothing to do
      (should-not (funcall heralded)))))

(ert-deftest test-heralds-a-fetch-sends-nothing-while-another-awaits-its-reply ()
  "A second request would replace the first's one-shot handler, leaving
one reply with none; so while one awaits its reply, a fetch sends nothing."
  (let ((skg-response-handler-map nil)
        (skg-lp--pending-count 0)
        (sent 0))
    (cl-letf (((symbol-function 'skg-tcp-connect-to-rust) (lambda () 'fake))
              ((symbol-function 'skg-send-request-line)
               (lambda (&rest _) (setq sent (1+ sent)))))
      (skg-request-herald-rules)
      (skg-request-herald-rules)
      (should (= sent 1))
      (should (= skg-lp--pending-count 1)))))
