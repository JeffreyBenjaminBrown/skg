;;; Integration test for skg-goto-most-focused, skg-goto-least-focused
;;; and skg-goto-as-root. The graph is a chain: a contains b, b
;;; contains c, and b's body links to c.

;; Load the project elisp configuration
(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defvar goto-focus-said nil
  "What the client last said through `message'.")

(advice-add 'message :before
            (lambda (format-string &rest args)
              (when format-string
                (setq goto-focus-said
                      (apply #'format-message format-string args)))))

(defun goto-focus-views ()
  "The view buffers now open."
  (seq-filter (lambda (buf) (buffer-local-value 'skg-view-id buf))
              (buffer-list)))

(defun goto-focus-shown ()
  "The buffer the selected window shows."
  (window-buffer (selected-window)))

(defun goto-focus-put-point (buf text)
  "Show BUF with point at the start of the first TEXT in it."
  (switch-to-buffer buf)
  (goto-char (point-min))
  (unless (search-forward text nil t)
    (skg-test-fail "No %s in %s:\n%s" text (buffer-name buf) (buffer-string)))
  (goto-char (match-beginning 0)))

(defun goto-focus-on-headline-of-p (buf gnid)
  "Whether BUF is shown, with point at the start of a headline of the
node GNID."
  (and (eq (goto-focus-shown) buf)
       (with-current-buffer buf
         (and (bolp)
              (looking-at-p
               (format "\\*+ (skg (vnid [a-z0-9]+) node (gnid %s)" gnid))))))

(defun goto-focus-opens-view (where goto views-before)
  "Call GOTO, which must open one view more than VIEWS-BEFORE, and
return its buffer."
  (funcall goto)
  (let (( opened
          (skg-test-wait-for
           (lambda ()
             (car (seq-difference (goto-focus-views) views-before)))
           10) ))
    (unless opened
      (skg-test-fail-at where "no view opened; the client said: %s"
                        goto-focus-said))
    (skg-test-wait-for-response 10)
    opened))

(defun goto-focus-lands (where goto buf gnid views-before)
  "Call GOTO, which must show BUF with point on the headline of GNID
and open no view beyond VIEWS-BEFORE."
  (funcall goto)
  (unless (skg-test-wait-for
           (lambda () (goto-focus-on-headline-of-p buf gnid)) 10)
    (skg-test-fail-at
     where "expected point on the headline of %s in %s, but %s shows, at: %s\nThe client said: %s"
     gnid (buffer-name buf) (buffer-name (goto-focus-shown))
     (with-current-buffer (goto-focus-shown)
       (buffer-substring-no-properties
        (line-beginning-position) (line-end-position)))
     goto-focus-said))
  (skg-test-wait-for-response 10)
  (unless (= (length (goto-focus-views)) (length views-before))
    (skg-test-fail-at where "a view opened: %S" (goto-focus-views))))

(defun integration-test-goto-focus ()
  (message "Starting goto-focus integration test...")
  (skg-test-use-test-port)
  (let (view-a view-b view-c view-b-again)
    ;; 1. As root, a node no view shows gets a view.
    (setq view-a (goto-focus-opens-view
                  "1" (lambda () (skg-goto-by-id "a" t)) nil))
    (message "✓ 1: a view of a opened")

    ;; 2. From c's own headline, its most focused occurrence is that
    ;; headline: nothing moves, nothing opens, and a message says so.
    (goto-focus-put-point view-a "*** (skg")
    (setq goto-focus-said nil)
    (skg-goto-most-focused)
    (unless (skg-test-wait-for
             (lambda () (and goto-focus-said
                             (string-match-p "Already at its most focused"
                                             goto-focus-said)))
             10)
      (skg-test-fail-at "2" "expected \"Already at ...\", heard: %s"
                        goto-focus-said))
    (unless (and (goto-focus-on-headline-of-p view-a "c")
                 (= 1 (length (goto-focus-views))))
      (skg-test-fail-at "2" "point moved, or a view opened"))
    (message "✓ 2: most focused, from the only occurrence, stays put")

    ;; 3. As root, from b's headline in the view of a: b is a root of
    ;; no view, so a view of b opens, though a view shows b.
    (goto-focus-put-point view-a "** (skg")
    (setq view-b (goto-focus-opens-view
                  "3" #'skg-goto-as-root (list view-a)))
    (message "✓ 3: as root opened a view of b")

    ;; 4. Most focused, from c's headline in the view of a: c stands
    ;; two levels below a and one below b, so the view of b is shown.
    (goto-focus-put-point view-a "*** (skg")
    (goto-focus-lands "4" #'skg-goto-most-focused view-b "c"
                      (list view-a view-b))
    (message "✓ 4: most focused went to c under b")

    ;; 5. Least focused, from the link to c in b's body, in the view
    ;; of b: the view of a is shown.
    (goto-focus-put-point view-b "[[id:c]")
    (goto-focus-lands "5" #'skg-goto-least-focused view-a "c"
                      (list view-a view-b))
    (message "✓ 5: least focused went to c under a, from a link")

    ;; 6. As root, from c's headline: a view of c opens. From then
    ;; on, as root and most focused both go to that root.
    (setq view-c (goto-focus-opens-view
                  "6" #'skg-goto-as-root (list view-a view-b)))
    (goto-focus-put-point view-a "*** (skg")
    (goto-focus-lands "6, as root" #'skg-goto-as-root view-c "c"
                      (list view-a view-b view-c))
    (goto-focus-put-point view-b "[[id:c]")
    (goto-focus-lands "6, most focused" #'skg-goto-most-focused view-c "c"
                      (list view-a view-b view-c))
    (message "✓ 6: a root is the most focused occurrence")

    ;; 7. With only the view of c open, b stands there among c's
    ;; containers alone, which is no occurrence to reuse: most
    ;; focused, from that line, opens a view of b.
    (kill-buffer view-a)
    (kill-buffer view-b)
    (goto-focus-put-point view-c "(gnid b)")
    (setq view-b-again (goto-focus-opens-view
                        "7" #'skg-goto-most-focused (list view-c)))
    (with-current-buffer view-b-again
      (goto-char (point-min))
      (unless (looking-at-p "\\* (skg (vnid [a-z0-9]+) node (gnid b)")
        (skg-test-fail-at "7" "the view opened is not rooted at b:\n%s"
                          (buffer-string))))
    (message "✓ 7: a line among c's containers was not reused")

    ;; 8. Most focused and close this, from the root of the view of
    ;; b, the one occurrence of b to reuse: the view is closed, so
    ;; the goto cannot land in it, and a view of b opens anew.
    (goto-focus-put-point view-b-again "* (skg")
    (let (( reopened (goto-focus-opens-view
                      "8" #'skg-goto-most-focused-and-close-this
                      (list view-c view-b-again)) ))
      (when (buffer-live-p view-b-again)
        (skg-test-fail-at "8" "the view it was called from stayed open"))
      (with-current-buffer reopened
        (goto-char (point-min))
        (unless (looking-at-p "\\* (skg (vnid [a-z0-9]+) node (gnid b)")
          (skg-test-fail-at "8" "the view opened is not rooted at b:\n%s"
                            (buffer-string)))))
    (message "✓ 8: closing the view it would land in, the goto opened another"))
  (message "PASS: Integration test successful!")
  (kill-emacs 0))

;; Set a timeout in case things hang
(skg-test-arm-timeout 60)

;; Run the test
(integration-test-goto-focus)
