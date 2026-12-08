;;; test-skg-metadata-editing.el --- Tests for skg metadata editing functions

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'org)
(require 'skg-metadata)
(require 'skg-sexpr-edit)

(ert-deftest test-sexp-edit-herald-hints-appear-as-overlays ()
  "The metadata view appends, per field/value headline, the herald it
produces -- as an overlay (never buffer text), colored tokens inside
plain parens. Fields producing no herald get none."
  (skg-test-install-herald-script)
  (with-temp-buffer
    (insert "* skg\n** node\n** skgRepos\n*** nodeRepo\n**** main\n** writeProtected\n"
            "** noClaim\n*** true\n")
    (org-mode)
    (skg-sexp-edit--decorate-with-heralds)
    (let ((hint-on-line
           (lambda (needle)
             (goto-char (point-min))
             (search-forward needle)
             (let ((ov (seq-find
                        (lambda (o)
                          (overlay-get o 'skg-sexp-edit-herald))
                        ;; 1+: an empty overlay sitting exactly at
                        ;; line-end is excluded by overlays-in when
                        ;; the range stops there.
                        (overlays-in (line-beginning-position)
                                     (min (point-max)
                                          (1+ (line-end-position)))))))
               (and ov (substring-no-properties
                        (overlay-get ov 'after-string)))))))
      (should (equal (funcall hint-on-line "** writeProtected") " (\u262e)"))
      (should-not (funcall hint-on-line "** noClaim"))
      (should-not (funcall hint-on-line "**** main"))
      (should-not (funcall hint-on-line "*** nodeRepo"))
      ;; The buffer text is untouched: applying must not see hints.
      (should-not (string-match-p "(\u262e)" (buffer-string))))))

(ert-deftest test-sexp-edit-untouched-round-trip-sends-back-what-the-server-wrote ()
  "Opening the metadata editor on a headline the server wrote and
applying it untouched leaves the headline as it was."
  (let ((headline (concat "** (skg (vnid 0b) focused folded node (gnid n)"
                          " (skgRepos (nodeRepo main) (relRepo pub)) noClaim writeProtected"
                          " (inPlaceOf o) (editRequest (relRepo pub) (processed node))"
                          " (viewRequests editableView) (view cycle)"
                          " (diff (rel added) (leaves 1 rel))) a title"))
        (source (generate-new-buffer "*test-sexp-edit-source*")))
    (unwind-protect
        (progn
          (switch-to-buffer source)
          (insert "* (skg node (gnid p)) p\n" headline "\n")
          (org-mode)
          (goto-char (point-min))
          (forward-line 1)
          (skg-view-metadata)
          (should-not (eq (current-buffer) source))
          (skg-sexp-edit--apply)
          (should (eq (current-buffer) source))
          (should (equal (buffer-string)
                         (concat "* (skg node (gnid p)) p\n" headline "\n")))
          ;; Point is left at the end of the metadata.
          (should (looking-at " a title$")))
      (kill-buffer source))))

(defun test-sexp-edit--herald-hints ()
  "Each herald hint in the current buffer, as (LINE-NUMBER . TEXT)."
  (sort (delq nil
              (mapcar (lambda (o)
                        (when (overlay-get o 'skg-sexp-edit-herald)
                          (cons (line-number-at-pos (overlay-start o))
                                (substring-no-properties
                                 (overlay-get o 'after-string)))))
                      (overlays-in (point-min) (point-max))))
        (lambda (a b) (< (car a) (car b)))))

(ert-deftest test-sexp-edit-herald-hints-follow-the-values ()
  "Cycling editRequest from delete to none removes the request:delete hint
once the command ends; point does not move, and an unchanged buffer
is not redrawn."
  (skg-test-install-herald-script)
  (let ((source (generate-new-buffer "*test-sexp-edit-source*")))
    (unwind-protect
        (progn
          (switch-to-buffer source)
          (insert "* (skg node (gnid p) (skgRepos (nodeRepo main))) p\n"
                  "** (skg (vnid 0b) node (gnid n) (skgRepos (nodeRepo main))"
                  " (editRequest delete)) a title\n")
          (org-mode)
          (goto-char (point-min))
          (forward-line 1)
          (skg-view-metadata)
          (let ((edit-buffer (current-buffer)))
            (should (rassoc " (request:delete)" (test-sexp-edit--herald-hints)))
            (goto-char (point-min))
            (search-forward "*** delete")
            (skg-sexp-edit-cycle-left)
            (should (looking-back "^\\*\\*\\* none (default)"
                                  (line-beginning-position)))
            (let ((point-after-cycling (point)))
              (run-hooks 'post-command-hook)
              (should (equal (point) point-after-cycling)))
            (should-not (rassoc " (request:delete)" (test-sexp-edit--herald-hints)))
            (should (rassoc " (\u262e)" (test-sexp-edit--herald-hints)))
            (let ((hint-overlays-before
                   (seq-filter (lambda (o) (overlay-get o 'skg-sexp-edit-herald))
                               (overlays-in (point-min) (point-max)))))
              (run-hooks 'post-command-hook) ;; no change: no redraw
              (should (cl-every #'overlay-buffer hint-overlays-before)))
            ;; The hints never become text that applying would read.
            (should-not (string-match-p "(\u262e)"
                                        (buffer-substring-no-properties
                                         (point-min) (point-max))))
            (kill-buffer edit-buffer)))
      (kill-buffer source))))

(defun test-sexp-edit--cycled-writeProtected (headline times)
  "HEADLINE, a view's second headline, after the metadata editor cycles
its writeProtected field right TIMES times and is applied: the
source buffer's text."
  (let ((source (generate-new-buffer "*test-sexp-edit-source*")))
    (unwind-protect
        (progn
          (switch-to-buffer source)
          (insert "* (skg node (gnid p) (skgRepos (nodeRepo main))) p\n" headline "\n")
          (org-mode)
          (goto-char (point-min))
          (forward-line 1)
          (skg-view-metadata)
          (goto-char (point-min))
          (re-search-forward "^\\*\\* writeProtected$")
          (forward-line 1)
          (dotimes (_ times) (skg-sexp-edit-cycle-right))
          (skg-sexp-edit--apply)
          (buffer-substring-no-properties (point-min) (point-max)))
      (kill-buffer source))))

(ert-deftest test-sexp-edit-a-write-protected-headline-cycles-to-the-editable-view-request ()
  "On a write-protected headline the writeProtected field cycles
between 'true' and the request for an editable view (C-c s e's), the
mark kept; never to the bare removal of the mark, which the save
refuses. On an editable headline it cycles as before: true, then the
default again."
  (let ((protected (concat "** (skg (vnid 0b) node (gnid n) (skgRepos (nodeRepo main))"
                           " writeProtected) n"))
        (editable "** (skg (vnid 0b) node (gnid n) (skgRepos (nodeRepo main))) n"))
    (should (string-suffix-p
             (concat "** (skg (vnid 0b) node (gnid n) (skgRepos (nodeRepo main))"
                     " writeProtected (viewRequests editableView)) n\n")
             (test-sexp-edit--cycled-writeProtected protected 1)))
    (should (string-suffix-p (concat protected "\n")
                             (test-sexp-edit--cycled-writeProtected protected 2)))
    (should (string-suffix-p
             (concat "** (skg (vnid 0b) node (gnid n) (skgRepos (nodeRepo main))"
                     " writeProtected) n\n")
             (test-sexp-edit--cycled-writeProtected editable 1)))
    (should (string-suffix-p (concat editable "\n")
                             (test-sexp-edit--cycled-writeProtected editable 2)))))

(provide 'test-skg-metadata-editing)

(ert-deftest test-sexp-edit-apply-after-the-source-is-gone-keeps-the-edits ()
  "Applying the metadata editor after its source buffer was killed
refuses, and keeps the edit buffer with its edits."
  (let ((source (generate-new-buffer "*test-sexp-edit-source*"))
        (edit nil))
    (unwind-protect
        (progn
          (switch-to-buffer source)
          (insert "* (skg node (gnid p) (skgRepos (nodeRepo main))) p\n")
          (org-mode)
          (goto-char (point-min))
          (skg-view-metadata)
          (setq edit (current-buffer))
          (goto-char (point-max))
          (insert "\n* an edit")
          (kill-buffer source)
          (should (equal (cadr (should-error (skg-sexp-edit--apply)
                                             :type 'user-error))
                         "The buffer this metadata came from is no longer open"))
          (should (buffer-live-p edit))
          (with-current-buffer edit
            (should (string-match-p "^\\* an edit$" (buffer-string)))))
      (when (buffer-live-p source) (kill-buffer source))
      (when (buffer-live-p edit) (kill-buffer edit)))))
