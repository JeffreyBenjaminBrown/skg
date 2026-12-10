;;; Integration test for the heralds a server draws: the herald-rules
;;; fetch, which brings the skgrepo labels and the server's 'shared/'
;;; files; the heralds of metadata drawn alone ("draw metadata"); the
;;; heralds of a view, which the server sends unprompted
;;; ('server/serve/view_heralds.rs'); and a scheme that asks about the
;;; graph, drawn after "set herald scheme". The herald script the
;;; server builds and runs ('server/herald_schemes.rs') draws them all.

;; Load the project elisp configuration
(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defun integration-test--herald-on-line (title)
  "The herald drawn over the metadata of the headline titled TITLE."
  (save-excursion
    (goto-char (point-min))
    (unless (re-search-forward (concat "^\\*+ (skg .*) " (regexp-quote title) "$") nil t)
      (skg-test-fail "no headline titled %s in:\n%s" title (buffer-string)))
    (beginning-of-line)
    (search-forward "(skg")
    (let ((ov (seq-find (lambda (ov) (overlay-get ov 'display))
                        (overlays-at (match-beginning 0)))))
      (and ov (substring-no-properties (overlay-get ov 'display))))))

(defun integration-test--title-is-colored (title)
  "Fail unless the headline titled TITLE, in this buffer, is drawn in
the color the herald script gave it: the heralds of a view, colors
and all, are not lost to the buffer's setup."
  (font-lock-ensure)
  (save-excursion
    (goto-char (point-min))
    (re-search-forward (concat "^\\*+ (skg .*) \\(" (regexp-quote title) "\\)$"))
    (let ((face (get-text-property (match-beginning 1) 'face)))
      (unless (and (consp face) (stringp (plist-get face :foreground)))
        (skg-test-fail "%s is not drawn in the color the script gave it: face %S, colors %S"
                       title face heralds--colors)))))

(defun integration-test-heralds-of-a-search ()
  "A search's headlines, as a content view's, are drawn in the colors
the script gives them."
  (skg--request-text-search "Integration" '(nil nil nil))
  (let ((buffer (skg-test-wait-for-buffer (skg-search-buffer-name "Integration") 15)))
    (unless buffer (skg-test-fail "no search buffer"))
    (with-current-buffer buffer
      (unless (skg-test-wait-for-heralds 60)
        (skg-test-fail "the server sent no heralds for the search"))
      (integration-test--title-is-colored "Integration Test Node"))))

(defun integration-test-heralds-of-a-view ()
  "The server sends a view's heralds once it draws the view; after
\"set herald scheme\" it sends them drawn by the new scheme, which
asks about the graph: 'test' contains 'a', which 'c' contains too, and
'a' contains 'b', whose title links to 'test'."
  (skg-request-single-root-content-view-from-id "test")
  (let ((buffer (skg-test-wait-for-buffer "*Integration Test Node*" 15)))
    (unless buffer (skg-test-fail "no view of the root"))
    (skg-test-wait-for-response 15)
    (with-current-buffer buffer
      (unless (skg-test-wait-for-heralds 60)
        (skg-test-fail "the server sent no heralds for the view"))
      (let ((root (integration-test--herald-on-line "Integration Test Node")))
        (unless (and root (string-match-p "C1" root))
          (skg-test-fail "the root's herald is %S" root)))
      (integration-test--title-is-colored "Integration Test Node")
      (skg-heralds-use-scheme "ownership")
      (unless (skg-test-wait-for
               (lambda () (let ((a (integration-test--herald-on-line "A")))
                            (and a (string-prefix-p "2/2C" a))))
               30)
        (skg-test-fail "the scheme \"ownership\" drew %S over A"
                       (integration-test--herald-on-line "A")))
      (let ((expected '(("Integration Test Node" . "0/0C0/1")
                        ("A" . "2/2C1/0")
                        ("B, which links to [[id:test][the root]]" . "1/1C0/0"))))
        (dolist (entry expected)
          (let ((herald (integration-test--herald-on-line (car entry))))
            (unless (and herald (string-prefix-p (cdr entry) herald))
              (skg-test-fail "the scheme \"ownership\" drew %S over %s, not %s..."
                             herald (car entry) (cdr entry)))))))))

(defun integration-test-herald-rules ()
  "Fetch the labels, then have the server's script draw heralds."
  (message "Starting heralds integration test...")
  (skg-test-use-test-port)
  (skg-request-herald-rules)
  (message "Sent herald rules request...")
  (unless (skg-test-wait-for-response 10)
    (skg-test-fail "no herald rules reply arrived"))
  (unless (equal heralds--skgrepo-labels '(("main" . "m")))
    (skg-test-fail "the label table was not installed: %S" heralds--skgrepo-labels))
  (let ((herald (skg-test-herald-of
                 "(skg node (gnid 1) (skgRepos (nodeRepo main)) writeProtected)"))
        ;; The script labels a boundary by the config's labels.
        (boundary (skg-test-herald-of
                   "(skg node (gnid 1) (skgRepos (nodeRepo main)) (view repoBoundary))")))
    (unless (and herald (string-match-p "☮" herald))
      (skg-test-fail "the script did not draw the writeProtected herald: %S" herald))
    (unless (and boundary (string-match-p "⌂:m" boundary))
      (skg-test-fail "the script did not label the repo boundary: %S" boundary)))
  (let ((names (skg-heralds-scheme-names)))
    (unless (equal (car names) "default")
      (skg-test-fail "the script's first scheme is not \"default\": %S" names)))
  (with-temp-buffer
    (setq-local heralds-scheme "relationships")
    (let ((herald (skg-test-herald-of
                   "(skg node (gnid 1) (editRequest delete) (view (rels (contains (out 3)))))")))
      (unless (equal herald "C3")
        (skg-test-fail "the scheme \"relationships\" drew %S" herald))))
  (integration-test-heralds-of-a-view)
  (integration-test-heralds-of-a-search)
  (message "PASS: Integration test successful!")
  (kill-emacs 0))

;; Set a timeout in case things hang
(skg-test-arm-timeout 180)

;; Run the test
(integration-test-herald-rules)
