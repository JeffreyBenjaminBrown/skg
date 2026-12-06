;;; Integration test: pushing the ancestry of a headline under, or
;;; on, a mirror shown in place of its original ('skg-push-ancestry').
;;; See run-test.sh for the data. N2 stands in N's place under P, and
;;; N, in N2's followed-and-followers folder, below it. From C and N2 the push runs
;;; through N, which P contains and N2 follows, and the chain from C
;;; pastes with that follow shown by N alone, 'N ~/ C'. From that N it
;;; would reach N twice, which is no line: the push is refused.

(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defun test--text ()
  (buffer-substring-no-properties (point-min) (point-max)))

(defun test--chain-pushed-from (gnid)
  "Push the ancestry of the last headline showing GNID; the pushed
tree's text, pasted, its leaf keeping its label."
  (goto-char (point-max))
  (unless (search-backward (format "(gnid %s)" gnid) nil t)
    (skg-test-fail "no headline shows %s:\n%s" gnid (test--text)))
  (let ((skg-linkstack nil))
    (condition-case err (skg-push-ancestry)
      (user-error (skg-test-fail "the push from %s was refused: %s\n%s"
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
    (unless buf (skg-test-fail "the view of R, showing C, did not open"))
    (with-current-buffer buf
      (unless (string-match-p "(gnid N2) .*(inPlaceOf N)" (test--text))
        (skg-test-fail "N2 does not stand in N's place:\n%s" (test--text)))
      (dolist (case '(("C"  "[[id:R][R]] / [[id:P][P]] / [[id:N][N]] ~/ [[id:C][C]]")
                      ("N2" "[[id:R][R]] / [[id:P][P]] / [[id:N][N]] ~ [[id:N2][N]]")))
        (let ((pasted (test--chain-pushed-from (car case))))
          (unless (equal pasted (cadr case))
            (skg-test-fail "the chain pushed from %s pastes as %s, not %s"
                           (car case) pasted (cadr case)))
          (message "✓ from %s: %s" (car case) pasted)))
      (progn ;; From N, in N2's followed-and-followers folder, the chain reaches N twice.
        (goto-char (point-max))
        (search-backward "(gnid N)")
        (let ((skg-linkstack nil))
          (condition-case err
              (progn (skg-push-ancestry)
                     (skg-test-fail "the push from N, which reaches N twice, was not refused"))
            (user-error
             (unless (equal (cadr err)
                            "Cannot push this ancestry: it is not a line: it reaches N (\"N\") twice")
               (skg-test-fail "the push from N was refused as %S" (cadr err)))))
          (when skg-linkstack
            (skg-test-fail "the refused push from N pushed %S" skg-linkstack)))
        (message "✓ from N: refused, as it reaches N twice"))
      (goto-char (point-max))
      (search-backward "(gnid C)")
      (let ((skg-linkstack nil))
        (skg-push-ancestry)
        (unless (equal (car skg-linkstack)
                       '("R" "R" nil
                         (("P" "P" (contains in)
                           (("N" "N" (contains in)
                             (("N2" "N" (follows out)
                               (("C" "C" (contains in)))))))))))
          (skg-test-fail "the tree pushed from C is %S" (car skg-linkstack))))
      (message "✓ N2 follows N, which P contains"))))

(skg-test-arm-timeout 60)

(integration-test-push-ancestry-through-a-mirror)
(kill-emacs 0)
