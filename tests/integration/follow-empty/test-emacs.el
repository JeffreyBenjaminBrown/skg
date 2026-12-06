;;; Integration test for the empty follower (skg-follow-empty). Open P, in
;;; owned2, whose content is foreign N (holding N1 and N2); on N, run
;;; skg-follow-empty, which asks for the skgrepo, suggesting owned2, P's;
;;; take the suggestion. The follower F lands in owned2: it follows N, has
;;; N's title and body, contains and hides nothing, and is attributed.
;;; Emacs then shows F's view, where N stands in F's followed-and-followers folder with
;;; N1 and N2 under it, and F has no other child.

(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defvar follow-empty-test--prompts nil
  "The prompts the skgrepo choice showed.")

(defun follow-empty-test--buffer-rooted-at (gnid)
  "A live skg view buffer whose first headline is GNID's, or nil."
  (seq-find
   (lambda (b)
     (and (buffer-live-p b)
          (with-current-buffer b
            (and (boundp 'skg-view-id) skg-view-id
                 (save-excursion
                   (goto-char (point-min))
                   (looking-at
                    (format "^\\* .*(gnid %s)" (regexp-quote gnid))))))))
   (buffer-list)))

(defun follow-empty-test--follows-in-owned2 ()
  "The .skg files of owned2 but P's."
  (seq-remove (lambda (name) (equal name "P.skg"))
              (directory-files "data/owned/owned2" nil "\\.skg\\'")))

(defun follow-empty-test--line-of (gnid)
  "The (LINE-NUMBER . LEVEL) of the current buffer's headline of GNID."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward
           (format "^\\(\\*+\\) .*(gnid %s)" (regexp-quote gnid)) nil t)
      (cons (line-number-at-pos) (length (match-string 1))))))

(defun integration-test-follow-empty ()
  (message "Starting empty-follow integration test...")
  (skg-test-use-test-port)

  ;; 1. Open P; its content is the foreign node N.
  (skg-request-single-root-content-view-from-id "P")
  (let ((p-buf (skg-test-wait-for
                (lambda () (follow-empty-test--buffer-rooted-at "P")) 10)))
    (unless p-buf (skg-test-fail "P's view never appeared"))
    (switch-to-buffer p-buf)
    (goto-char (point-min))
    (unless (re-search-forward "^\\*\\* .*(gnid N)" nil t)
      (skg-test-fail "could not find N's headline:\n%s" (buffer-string)))
    ;; 2. The command; the skgrepo prompt takes its default.
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt &rest _)
                 (push prompt follow-empty-test--prompts)
                 "")))
      (skg-follow-empty)
      ;; 3. The follower lands in owned2, the suggestion.
      (unless (skg-test-wait-for
               (lambda () (follow-empty-test--follows-in-owned2)) 15)
        (skg-test-fail "no follower appeared in owned2; prompts %S; owned: %S"
                       follow-empty-test--prompts
                       (directory-files "data/owned/owned" nil "\\.skg\\'")))))
  (unless (equal follow-empty-test--prompts
                 '("Repo for the clone \"N-original\" (default owned2): "))
    (skg-test-fail "the prompts were %S" follow-empty-test--prompts))
  (message "✓ asked once, suggesting owned2, P's skgrepo")

  ;; 4. What the follower is, on disk.
  (let* ((files (follow-empty-test--follows-in-owned2))
         (follow-id (file-name-sans-extension (car files)))
         (content (with-temp-buffer
                    (insert-file-contents
                     (expand-file-name (car files) "data/owned/owned2"))
                    (buffer-string))))
    (unless (= (length files) 1)
      (skg-test-fail "one follower expected in owned2, got %S" files))
    (dolist (expected '("title: N-original" "N's own words."
                        "follows:\n- N" "attribution:"))
      (unless (string-match-p (regexp-quote expected) content)
        (skg-test-fail "the follower's file lacks %S:\n%s" expected content)))
    (dolist (absent '("contains:" "hides:"))
      (when (string-match-p (regexp-quote absent) content)
        (skg-test-fail "the follower's file has %S:\n%s" absent content)))
    (message "✓ the follower follows N, with its title and body, containing and hiding nothing")

    ;; 5. Emacs shows the follower's view: N in its followed-and-followers folder, N1 and N2
    ;;    under N, nothing else under the follower.
    (let ((f-buf (skg-test-wait-for
                  (lambda () (follow-empty-test--buffer-rooted-at follow-id)) 10)))
      (unless f-buf (skg-test-fail "the follower's view never appeared"))
      (unless (eq (window-buffer (selected-window)) f-buf)
        (skg-test-fail "the follower's view is not the one shown: %S"
                       (window-buffer (selected-window))))
      (with-current-buffer f-buf
        (let ((text (buffer-substring-no-properties (point-min) (point-max)))
              (n (follow-empty-test--line-of "N"))
              (n1 (follow-empty-test--line-of "N1"))
              (n2 (follow-empty-test--line-of "N2")))
          (unless (and n (= (cdr n) 3)
                       (save-excursion
                         (goto-char (point-min))
                         (forward-line (- (car n) 2))
                         (looking-at "^\\*\\* (skg.*followsFolder")))
            (skg-test-fail "N should stand in the follower's followed-and-followers folder:\n%s" text))
          (unless (and n1 n2 (= (cdr n1) 4) (= (cdr n2) 4)
                       (> (car n1) (car n) ) (> (car n2) (car n)))
            (skg-test-fail "N1 and N2 should stand under N:\n%s" text))
          (unless (= 1 (how-many "^\\*\\* " (point-min) (point-max)))
            (skg-test-fail "the follower's one child should be its followed-and-followers folder:\n%s"
                           text))))
      (message "✓ the follower's view shows N's children under N in its followed-and-followers folder")))

  (message "PASS: Empty-follow integration test successful!")
  (kill-emacs 0))

(skg-test-arm-timeout 40)

(integration-test-follow-empty)
