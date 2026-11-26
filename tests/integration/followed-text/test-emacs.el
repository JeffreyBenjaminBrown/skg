;;; Integration test for a following fork, Emacs client.  -*- lexical-binding: t; -*-
;;; N is an original; C follows N's title and body, storing neither.
;;;  - A view of C shows N's title and body, and the view fact
;;;    '(followed title body)'.
;;;  - Retitling N in N's view and saving redraws C's view, which shows
;;;    the new title, with the herald "≡".
;;;  - A child typed under C saves; run-test.sh then checks that C's
;;;    file holds no title.

(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defvar integration-test-phase "starting")

(defun followed-text-test--view-rooted-at (gnid)
  "The live skg view buffer whose first headline is (gnid GNID), or nil."
  (seq-find
   (lambda (b)
     (and (buffer-live-p b)
          (with-current-buffer b
            (and (boundp 'skg-view-id) skg-view-id
                 (save-excursion
                   (goto-char (point-min))
                   (string-match-p
                    (regexp-quote (format "(gnid %s)" gnid))
                    (buffer-substring-no-properties
                     (line-beginning-position) (line-end-position))))))))
   (buffer-list)))

(defun followed-text-test--first-line (buf)
  "The first line of BUF, without text properties."
  (with-current-buffer buf
    (save-excursion
      (goto-char (point-min))
      (buffer-substring-no-properties
       (line-beginning-position) (line-end-position)))))

(defun followed-text-test--open (gnid)
  "Open a content view rooted at GNID; its buffer."
  (skg-request-single-root-content-view-from-id gnid)
  (or (skg-test-wait-for
       (lambda () (followed-text-test--view-rooted-at gnid)) 10)
      (skg-test-fail-at integration-test-phase "no view of %s appeared" gnid)))

(defun integration-test-followed-text ()
  (skg-test-use-test-port)
  (setq integration-test-phase "the herald rules")
  (skg-request-herald-rules)
  (unless (skg-test-wait-for-response 10)
    (skg-test-fail-at integration-test-phase "no herald rule table arrived"))

  (setq integration-test-phase "the views of N and C")
  (let* ((n-buf (followed-text-test--open "N"))
         (c-buf (followed-text-test--open "C"))
         (c-line (followed-text-test--first-line c-buf)))
    (unless (and (string-suffix-p " The original title" c-line)
                 (string-match-p (regexp-quote "(followed title body)") c-line))
      (skg-test-fail-at integration-test-phase
                        "C's view does not show N's title and the view fact:\n%s"
                        (with-current-buffer c-buf (buffer-string))))
    (unless (with-current-buffer c-buf
              (string-match-p "^The original body\\.$" (buffer-string)))
      (skg-test-fail-at integration-test-phase "C's view does not show N's body:\n%s"
                        (with-current-buffer c-buf (buffer-string))))
    (message "✓ C's view shows N's title and body, and (followed title body)")

    (setq integration-test-phase "retitling N")
    (with-current-buffer n-buf
      (goto-char (point-min))
      (end-of-line)
      (delete-region (- (point) (length "The original title")) (point))
      (insert "A new title")
      (skg-request-save-buffer))
    (unless (skg-test-wait-for-response 15)
      (skg-test-fail-at integration-test-phase "no response to the save of N"))
    (unless (skg-test-wait-for
             (lambda () (string-suffix-p " A new title"
                                         (followed-text-test--first-line c-buf)))
             10)
      (skg-test-fail-at integration-test-phase "C's view was not redrawn with N's new title:\n%s"
                        (with-current-buffer c-buf (buffer-string))))
    (let* ((parts (skg-split-as-stars-metadata-title
                   (followed-text-test--first-line c-buf)))
           (herald (heralds-from-metadata (nth 1 parts))))
      (unless (and herald (string-match-p "≡" herald))
        (skg-test-fail-at integration-test-phase "C's herald lacks ≡: %S" herald))
      (when (string-match-p "≡\\?" herald)
        (skg-test-fail-at integration-test-phase "C's herald says unreachable: %S" herald))
      (message "✓ C's view shows N's new title, with the herald %S" herald))

    (setq integration-test-phase "a child under C")
    (with-current-buffer c-buf
      (goto-char (point-min))
      (forward-line 1) ; past C's headline
      (while (and (not (eobp)) (not (looking-at-p "\\*")))
        (forward-line 1)) ; past C's body
      (insert "** A reply typed under C\n")
      (skg-request-save-buffer))
    (unless (skg-test-wait-for-response 15)
      (skg-test-fail-at integration-test-phase "no response to the save of C"))
    (unless (skg-test-wait-for
             (lambda () (with-current-buffer c-buf
                          (string-match-p "A reply typed under C" (buffer-string))))
             10)
      (skg-test-fail-at integration-test-phase "C's view lost the child"))
    (unless (string-suffix-p " A new title" (followed-text-test--first-line c-buf))
      (skg-test-fail-at integration-test-phase "C no longer shows N's title:\n%s"
                        (with-current-buffer c-buf (buffer-string))))
    (message "✓ the child under C saved"))
  (message "PASS: followed-text integration test")
  (kill-emacs 0))

(skg-test-arm-timeout 60 'integration-test-phase)
(integration-test-followed-text)
