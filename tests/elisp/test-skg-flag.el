;;; test-skg-flag.el --- Tests for flag staging -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'org)
(require 'skg-compare-sexpr)
(require 'skg-metadata)
(require 'skg-request-flag-state)
(require 'skg-keymaps-and-aliases)

(defun test-skg-flag--metadata-at-line (line)
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- line))
    (skg--metadata-sexp-at-point-or-nil)))

(defun test-skg-flag--has-request-p (line value)
  (skg-sexp-subtree-p
   (test-skg-flag--metadata-at-line line)
   `(skg node (editRequest (flag noSearchMatching ,value)))))

(ert-deftest test-skg-flag-stamps-exact-set-and-clear-requests ()
  (dolist (case '((t true) (nil false)))
    (with-temp-buffer
      (insert "* (skg node (gnid root) (skgRepos (nodeRepo main))) root")
      (org-mode)
      (goto-char (point-min))
      (skg--stamp-search-matching-request (car case))
      (should (test-skg-flag--has-request-p 1 (cadr case))))))

(ert-deftest test-skg-flag-recursion-prunes-and-skips ()
  (with-temp-buffer
    (insert
     "* (skg node (gnid root) (skgRepos (nodeRepo main))) root\n"
     "** (skg node (gnid child) (skgRepos (nodeRepo main))) child\n"
     "** (skg node (gnid child) (skgRepos (nodeRepo main))) duplicate child\n"
     "** (skg node (gnid protected) (skgRepos (nodeRepo main)) writeProtected) protected\n"
     "** (skg node (gnid foreign) (skgRepos (nodeRepo elsewhere))) foreign\n"
     "** (skg node (gnid conflict) (skgRepos (nodeRepo main)) (editRequest delete)) conflict\n"
     "** (skg node (gnid link) (skgRepos (nodeRepo main)) noClaim) link\n"
     "*** (skg node (gnid under-link) (skgRepos (nodeRepo main))) under link\n"
     "** (skg aliasFolder) aliases\n"
     "*** (skg node (gnid under-folder) (skgRepos (nodeRepo main))) under folder\n"
     "* (skg node (gnid sibling) (skgRepos (nodeRepo main))) sibling")
    (org-mode)
    (goto-char (point-min))
    (cl-letf (((symbol-function 'skg--owned-repos)
               (lambda () '("main"))))
      (skg--stage-flag-search-matching-recursive t))
    (should (test-skg-flag--has-request-p 1 'true))
    (should (test-skg-flag--has-request-p 2 'true))
    (should-not (test-skg-flag--has-request-p 3 'true))
    (dolist (line '(4 5 6 7 8 9 10 11))
      (should-not (test-skg-flag--has-request-p line 'true)))))

(ert-deftest test-skg-flag-state-response-seeds-prompt-and-never-saves ()
  (dolist (case '(("false" "search matching" "no search matching" true)
                  ("true" "no search matching" "search matching" false)))
    (with-temp-buffer
      (insert "* (skg node (gnid root) (skgRepos (nodeRepo main))) root")
      (org-mode)
      (goto-char (point-min))
      (let ((buffer (current-buffer))
            (marker (point-marker))
            initial
            (save-count 0))
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (_secs _repeat function &rest args)
                     (apply function args)))
                  ((symbol-function 'skg--completing-read-with-cycle)
                   (lambda (&rest args)
                     (setq initial (nth 4 args))
                     (nth 2 case)))
                  ((symbol-function 'skg-request-save-buffer)
                   (lambda () (setq save-count (1+ save-count)))))
          (skg--set-flag-search-matching-from-state
           buffer marker "root" nil
           (format "((response-type flag-state) (id \"root\") (flag \"noSearchMatching\") (value \"%s\") (repo \"main\") (owned \"true\"))"
                   (car case))))
        (should (equal initial (cadr case)))
        (should (test-skg-flag--has-request-p 1 (nth 3 case)))
        (should (= save-count 0))))))

(ert-deftest test-skg-flag-state-response-refuses-a-vanished-buffer ()
  (let ((buffer (generate-new-buffer " *skg-flag-stale*")) marker)
    (with-current-buffer buffer
      (insert "* (skg node (gnid root) (skgRepos (nodeRepo main))) root")
      (org-mode)
      (goto-char (point-min))
      (setq marker (point-marker)))
    (kill-buffer buffer)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_secs _repeat function &rest args)
                 (apply function args))))
      (should-error
       (skg--set-flag-search-matching-from-state
        buffer marker "root" nil
        "((id \"root\") (value \"false\") (owned \"true\"))")
       :type 'user-error))))

(ert-deftest test-skg-flag-refuses-off-a-headline ()
  "From a body line the flag command refuses, sending nothing."
  (with-temp-buffer
    (org-mode)
    (insert "* (skg node (gnid root) (skgRepos (nodeRepo main))) root\nbody")
    (cl-letf (((symbol-function 'process-send-string)
               (lambda (&rest _) (error "Sent a request"))))
      (should (equal (cadr (should-error (skg-request-flag-search-matching)
                                         :type 'user-error))
                     "Not on a headline")))))

(ert-deftest test-skg-flag-root-refusals-and-key-bindings ()
  (dolist (metadata
           '((skg node (skgRepos (nodeRepo main)))
             (skg node (gnid root) (skgRepos (nodeRepo main)) writeProtected)
             (skg node (gnid root) (skgRepos (nodeRepo main)) (editRequest delete))))
    (should-error (skg--flag-eligible-root-id metadata)
                  :type 'user-error))
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c l p"))
              #'skg-show-folderOf-flags))
  (should-not (lookup-key skg-content-view-mode-map (kbd "C-c l b")))
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c s x"))
              #'skg-request-flag-search-matching)))

(ert-deftest test-skg-flag-a-processed-request-takes-the-flag-request ()
  "A headline whose '(editRequest ...)' holds only a processed request
holds no edit request (`skg--node-edit-request-p'): it takes the flag
request, alone and in a recursive staging, which keeps the processed
request after it."
  (should (equal (skg--flag-eligible-root-id
                  '(skg node (gnid root) (skgRepos (nodeRepo main))
                        (editRequest (processed node))))
                 "root"))
  (with-temp-buffer
    (insert
     "* (skg node (gnid root) (skgRepos (nodeRepo main)) (editRequest (processed node))) root\n"
     "** (skg node (gnid child) (skgRepos (nodeRepo main)) (editRequest (unprocessed rel)) (diff (rel added))) child")
    (org-mode)
    (goto-char (point-min))
    (cl-letf (((symbol-function 'skg--owned-repos)
               (lambda () '("main"))))
      (skg--stage-flag-search-matching-recursive t))
    (should (equal (buffer-string)
                   (concat
                    "* (skg node (gnid root) (skgRepos (nodeRepo main)) (editRequest (flag noSearchMatching true) (processed node))) root\n"
                    "** (skg node (gnid child) (skgRepos (nodeRepo main)) (editRequest (flag noSearchMatching true) (unprocessed rel)) (diff (rel added))) child")))))

(ert-deftest test-skg-flag-says-it-replaced-a-pending-relRepo-request ()
  "The flag request replaces a pending relRepo request, and the message
says so: once for the one headline, counted for the recursive form; a
headline without one gets the plain message."
  (with-temp-buffer
    (insert "* (skg node (gnid root) (skgRepos (nodeRepo main)) (editRequest (relRepo priv))) root")
    (org-mode)
    (goto-char (point-min))
    (let (shown)
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_secs _repeat function &rest args)
                   (apply function args)))
                ((symbol-function 'skg--completing-read-with-cycle)
                 (lambda (&rest _args) "no search matching"))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (setq shown (apply #'format format-string args)))))
        (skg--set-flag-search-matching-from-state
         (current-buffer) (point-marker) "root" nil
         "((response-type flag-state) (id \"root\") (flag \"noSearchMatching\") (value \"false\") (repo \"main\") (owned \"true\"))"))
      (should (equal shown "Search matching staged for 1 node; replaced a pending relRepo request. Save to apply."))
      (should (equal (buffer-string)
                     "* (skg node (gnid root) (skgRepos (nodeRepo main)) (editRequest (flag noSearchMatching true))) root"))))
  (dolist (case
           '(("** (skg node (gnid b) (skgRepos (nodeRepo main)) (editRequest (relRepo priv))) b\n"
              "Search matching staged for 3 nodes; replaced 2 pending relRepo requests; skipped: none. Save to apply.")
             ("** (skg node (gnid b) (skgRepos (nodeRepo main))) b\n"
              "Search matching staged for 3 nodes; replaced a pending relRepo request; skipped: none. Save to apply.")))
    (with-temp-buffer
      (insert "* (skg node (gnid root) (skgRepos (nodeRepo main)) (editRequest (relRepo priv))) root\n"
              (car case)
              "** (skg node (gnid c) (skgRepos (nodeRepo main))) c")
      (org-mode)
      (goto-char (point-min))
      (let (shown)
        (cl-letf (((symbol-function 'skg--owned-repos)
                   (lambda () '("main")))
                  ((symbol-function 'message)
                   (lambda (format-string &rest args)
                     (setq shown (apply #'format format-string args)))))
          (skg--stage-flag-search-matching-recursive t))
        (should (equal shown (cadr case))))))
  (with-temp-buffer
    (insert "* (skg node (gnid root) (skgRepos (nodeRepo main))) root")
    (org-mode)
    (goto-char (point-min))
    (let (shown)
      (cl-letf (((symbol-function 'skg--owned-repos)
                 (lambda () '("main")))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (setq shown (apply #'format format-string args)))))
        (skg--stage-flag-search-matching-recursive t))
      (should (equal shown "Search matching staged for 1 node; skipped: none. Save to apply.")))))

(provide 'test-skg-flag)
