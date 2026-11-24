;;; Integration test: pushing the ancestry of a headline under, or
;;; on, a mirror shown in place of its original ('skg-push-ancestry').
;;; See run-test.sh for the data. N2 stands in N's place under P, and
;;; N, in N2's forks folder, below it. From each of C, N2 and that N
;;; the push runs through N, which P contains and N2 forks.

(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defun test-fail (message &rest args)
  "Report test failure and exit."
  (apply #'message (concat "✗ FAIL: " message) args)
  (kill-emacs 1))

(defun test--text ()
  (buffer-substring-no-properties (point-min) (point-max)))

(defun test--chain-pushed-from (gnid)
  "Push the ancestry of the last headline showing GNID; the pushed
tree's text, pasted, its leaf keeping its label."
  (goto-char (point-max))
  (unless (search-backward (format "(gnid %s)" gnid) nil t)
    (test-fail "no headline shows %s:\n%s" gnid (test--text)))
  (let ((skg-linkstack nil))
    (condition-case err (skg-push-ancestry)
      (user-error (test-fail "the push from %s was refused: %s\n%s"
                             gnid (cadr err) (test--text))))
    (skg--linkstack-tree-text
     (car skg-linkstack)
     (cadr (skg--linkstack-tree-leaf (car skg-linkstack))))))

(defun integration-test-push-ancestry-through-a-mirror ()
  (skg-test-use-test-port)
  (skg-request-single-root-content-view-from-id "R")
  (let ((buf (skg-test-wait-for
              (lambda ()
                (seq-find (lambda (b)
                            (with-current-buffer b
                              (and (boundp 'skg-view-id) skg-view-id
                                   (string-match-p "(gnid C)" (test--text)))))
                          (buffer-list)))
              10)))
    (unless buf (test-fail "the view of R, showing C, did not open"))
    (with-current-buffer buf
      (unless (string-match-p "(gnid N2) .*(inPlaceOf N)" (test--text))
        (test-fail "N2 does not stand in N's place:\n%s" (test--text)))
      (dolist (case '(("C"  "[[id:R][R]] / [[id:P][P]] / [[id:N][N]] ~ [[id:N2][N]] / [[id:C][C]]")
                      ("N2" "[[id:R][R]] / [[id:P][P]] / [[id:N][N]] ~ [[id:N2][N]]")
                      ("N"  "[[id:R][R]] / [[id:P][P]] / [[id:N][N]] ~ [[id:N2][N]] ~ [[id:N][N]]")))
        (let ((pasted (test--chain-pushed-from (car case))))
          (unless (equal pasted (cadr case))
            (test-fail "the chain pushed from %s pastes as %s, not %s"
                       (car case) pasted (cadr case)))
          (message "✓ from %s: %s" (car case) pasted)))
      (goto-char (point-max))
      (search-backward "(gnid C)")
      (let ((skg-linkstack nil))
        (skg-push-ancestry)
        (unless (equal (car skg-linkstack)
                       '("R" "R" nil
                         (("P" "P" (contains in)
                           (("N" "N" (contains in)
                             (("N2" "N" (forks out)
                               (("C" "C" (contains in)))))))))))
          (test-fail "the tree pushed from C is %S" (car skg-linkstack))))
      (message "✓ N2 forks N, which P contains"))))

(skg-test-arm-timeout 60)

(integration-test-push-ancestry-through-a-mirror)
(kill-emacs 0)
