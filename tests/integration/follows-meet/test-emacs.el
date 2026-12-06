;;; Integration test: followers of one note meet, in Emacs
;;; ('docs/follows.org', "Followers of one note meet"; run-test.sh gives the
;;; data). The user's own gestures, and what the user then sees:
;;; 1. R's view. R's followed-and-followers folder is flat. N stands editable in it,
;;;    its herald bK (a followee), its first child its folder of what
;;;    the user keeps elsewhere (X1 to X3, which R contains); T, which
;;;    follows N, stands there too,
;;;    an indirect member, editable, its herald with neither bK nor Kb,
;;;    showing Y and Z, what R neither contains nor hides; no member
;;;    shows a followed-and-followers folder; each containers folder's member (Shelf)
;;;    is folded.
;;; 2. X4, which N shows there, is cut (org-cut-subtree) and the view
;;;    saved: X4 stands in N's folder of what R hides in it, right
;;;    after N's folder of what the user keeps elsewhere.
;;; 3. N's view. Y is cut from T and pasted into N's own content
;;;    (org-paste-subtree), and the view saved: T stands first in N's
;;;    followed-and-followers folder, claiming, its herald bKb (a mutual); R follows;
;;;    Y stands in N's content, and so in T's folder of what the user
;;;    keeps elsewhere.

(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defun test-fail (message &rest args)
  "Report test failure and exit."
  (apply #'message (concat "✗ FAIL: " message) args)
  (message "Buffer:\n%s" (buffer-substring-no-properties (point-min) (point-max)))
  (kill-emacs 1))

;; ——— helpers ———

(defun follows-meet-goto-line-showing (gnid &optional nth)
  "Move point to the start of the NTH (from 0, default 0) line showing
GNID. Fail if there is none."
  (goto-char (point-min))
  (dotimes (_ (1+ (or nth 0)))
    (unless (re-search-forward
             (concat "^\\*+ (skg .*" (regexp-quote (format "(gnid %s)" gnid)))
             nil t)
      (test-fail "no line %d showing %s" (or nth 0) gnid)))
  (beginning-of-line))

(defun follows-meet-depth ()
  "The star count of the headline at point."
  (save-excursion
    (beginning-of-line)
    (skip-chars-forward "*")
    (- (point) (line-beginning-position))))

(defun follows-meet-line ()
  "The text of the line at point."
  (buffer-substring-no-properties (line-beginning-position) (line-end-position)))

(defun follows-meet-herald ()
  "The herald the user sees on the line at point."
  (let ((herald
         (seq-some (lambda (overlay)
                     (and (overlay-get overlay 'heralds)
                          (overlay-get overlay 'display)))
                   (overlays-in (line-beginning-position) (line-end-position)))))
    (and herald (substring-no-properties herald))))

(defun follows-meet-drawn-folded-p ()
  "Whether the headline at point is drawn folded: hidden, or, in a view
just opened, still carrying the server's 'folded' atom: the Emacs
client opens a view's text as the server sent it, folding nothing,
and acts on the atoms only when a save redraws the buffer."
  (or (invisible-p (point))
      (string-match-p "^\\*+ (skg \\((vnid [^)]*) \\)?folded " (follows-meet-line))))

(defun follows-meet-next-line ()
  "Move point to the next line, folded or not."
  (forward-line 1))

(defun follows-meet-wait-for-view (buffer-name)
  "Wait for BUFFER-NAME and the response that fills it; return it."
  (let ((buffer (skg-test-wait-for-buffer buffer-name 15)))
    (unless buffer (test-fail "no buffer %s" buffer-name))
    (skg-test-wait-for-response 15)
    buffer))

(defun follows-meet-save ()
  "Save the view in the current buffer and wait for its redrawing."
  (skg-request-save-buffer)
  (unless (skg-test-wait-for-response 20)
    (test-fail "the save got no response")))

;; ——— phases ———

(defun phase-1-rs-view ()
  "R's view as drawn."
  (message "=== PHASE 1: R's view ===")
  (skg-request-single-root-content-view-from-id "R")
  (with-current-buffer (follows-meet-wait-for-view "*R*")
    (message "R's view:\n%s" (buffer-substring-no-properties (point-min) (point-max)))
    (follows-meet-goto-line-showing "N")
    (let ((line (follows-meet-line)) (herald (follows-meet-herald)))
      (message "N's herald in R's followed-and-followers folder: %s" herald)
      (when (or (string-match-p "writeProtected" line)
                (not herald)
                (not (string-match-p "bK" herald))
                (string-match-p "Kb" herald))
        (test-fail "N should stand editable in R's followed-and-followers folder, a followee (bK); herald %S"
                   herald)))
    (goto-char (point-min))
    (let ((followed-and-followers-folders 0))
      (while (re-search-forward "^\\*+ (skg .*followsFolder" nil t)
        (setq followed-and-followers-folders (1+ followed-and-followers-folders)))
      (unless (= followed-and-followers-folders 1)
        (test-fail "R's view should hold one followed-and-followers folder; found %d" followed-and-followers-folders)))
    (follows-meet-goto-line-showing "T")
    (let ((t-depth (follows-meet-depth)) (herald (follows-meet-herald)))
      (message "T's herald in R's followed-and-followers folder: %s" herald)
      (when (or (string-match-p "writeProtected" (follows-meet-line))
                (not (string-match-p "noClaim" (follows-meet-line)))
                (not herald)
                (string-match-p "Kb" herald)
                (string-match-p "bK" herald))
        (test-fail "T should stand editable in R's followed-and-followers folder, an indirect member (no b); herald %S"
                   herald))
      (follows-meet-goto-line-showing "Y")
      (unless (and (= (follows-meet-depth) (1+ t-depth))
                   (not (invisible-p (point))))
        (test-fail "T should show Y"))
      (follows-meet-goto-line-showing "Z")
      (unless (and (= (follows-meet-depth) (1+ t-depth))
                   (not (invisible-p (point))))
        (test-fail "T should show Z, which R does not hide")))
    (goto-char (point-min))
    (let ((containers-folders 0))
      (while (re-search-forward "^\\*+ (skg .*containerFolder" nil t)
        (setq containers-folders (1+ containers-folders))
        (when (invisible-p (line-beginning-position))
          (test-fail "a containers folder's headline should show"))
        (forward-line 1)
        (unless (and (string-match-p "(gnid Shelf)" (follows-meet-line))
                     (follows-meet-drawn-folded-p))
          (test-fail "a containers folder's member, Shelf, should be folded")))
      (unless (= containers-folders 2)
        (test-fail "N and T should each carry a containers folder; found %d"
                   containers-folders)))
    (message "✓ PASS [phase 1]: R's view")))

(defun phase-2-cut-x4-from-n ()
  "Cut X4 from N in R's view; save."
  (message "=== PHASE 2: Cut X4 from N in R's view ===")
  (with-current-buffer "*R*"
    (follows-meet-goto-line-showing "X4")
    (org-cut-subtree)
    (follows-meet-save)
    (message "R's view after the save:\n%s"
             (buffer-substring-no-properties (point-min) (point-max)))
    (follows-meet-goto-line-showing "N")
    (let ((n-depth (follows-meet-depth)))
      (follows-meet-next-line)
      (unless (and (string-match-p "integratedElsewhereFolder" (follows-meet-line))
                   (= (follows-meet-depth) (1+ n-depth)))
        (test-fail "N's first child should be its folder of what the user keeps elsewhere"))
      (follows-meet-next-line)
      (while (> (follows-meet-depth) (1+ n-depth)) (follows-meet-next-line))
      (unless (and (string-match-p "hiddenInFollowPartnerFolder" (follows-meet-line))
                   (= (follows-meet-depth) (1+ n-depth)))
        (test-fail "N's second child should now be its folder of what R hides in it"))
      (follows-meet-next-line)
      (unless (and (string-match-p "(gnid X4)" (follows-meet-line))
                   (invisible-p (point)))
        (test-fail "that folder should hold X4, folded")))
    (goto-char (point-min))
    (while (re-search-forward "^\\*+ (skg .*containerFolder" nil t)
      (forward-line 1)
      (unless (and (string-match-p "(gnid Shelf)" (follows-meet-line))
                   (invisible-p (point)))
        (test-fail "after the redraw, a containers folder's member should be hidden")))
    (message "✓ PASS [phase 2]: X4 stands in N's folder of what R hides in it")))

(defun phase-3-move-y-from-t-into-n ()
  "In N's view, cut Y from T and paste it into N's content; save."
  (message "=== PHASE 3: Move Y from T into N, in N's view ===")
  (skg-request-single-root-content-view-from-id "N")
  (with-current-buffer (follows-meet-wait-for-view "*N*")
    (message "N's view:\n%s" (buffer-substring-no-properties (point-min) (point-max)))
    (follows-meet-goto-line-showing "Y")
    (org-cut-subtree)
    (goto-char (point-max))
    (unless (bolp) (insert "\n"))
    (org-paste-subtree 2)
    (follows-meet-save)
    (message "N's view after the save:\n%s"
             (buffer-substring-no-properties (point-min) (point-max)))
    (goto-char (point-min))
    (unless (re-search-forward "^\\*\\* (skg .*followsFolder" nil t)
      (test-fail "N should show its followed-and-followers folder"))
    (forward-line 1)
    (let ((line (follows-meet-line)) (herald (follows-meet-herald)))
      (message "T's herald, first in N's followed-and-followers folder: %s" herald)
      (unless (and (string-match-p "(gnid T)" line)
                   (not (string-match-p "noClaim" line))
                   (not (string-match-p "writeProtected" line))
                   herald
                   (string-match-p "bKb" herald))
        (test-fail "T should stand first in N's followed-and-followers folder, an editable mutual (bKb); herald %S"
                   herald)))
    (let ((member-depth (follows-meet-depth)))
      (forward-line 1)
      (while (> (follows-meet-depth) member-depth) (forward-line 1))
      (unless (and (= (follows-meet-depth) member-depth)
                   (string-match-p "(gnid R)" (follows-meet-line)))
        (test-fail "R should follow T in N's followed-and-followers folder")))
    (follows-meet-goto-line-showing "Y")
    (unless (= (follows-meet-depth) 5)
      (test-fail "Y should stand first in T's folder of what the user keeps elsewhere"))
    (follows-meet-goto-line-showing "Y" 1)
    (unless (= (follows-meet-depth) 2)
      (test-fail "Y should stand in N's own content"))
    (message "✓ PASS [phase 3]: T is a mutual, first, and Y is N's")))

(skg-test-use-test-port)

(skg-test-arm-timeout 60)

(skg-tcp-connect-to-rust)
(unless (skg-herald-rules-ensure)
  (test-fail "no herald rules from the integration server"))
(phase-1-rs-view)
(phase-2-cut-x4-from-n)
(phase-3-move-y-from-t-into-n)
(message "PASS: Integration test successful!")
(kill-emacs 0)
