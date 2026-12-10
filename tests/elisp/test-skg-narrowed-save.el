;;; test-skg-narrowed-save.el --- Saving and redrawing a narrowed view -*- lexical-binding: t; -*-

;; A narrowed view is saved whole, and every redraw of it widens it,
;; then narrows it again to the same headlines, found by viewnode ID
;; ('skg--call-with-view-widened', 'elisp/skg-redraw-delta.el').
;; 'tests/integration/narrowed-save/' drives the same against a server.

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'cl-lib)
(require 'org)
(require 'skg-request-save)
(require 'skg-recovery)

(defconst test-skg-narrowed-save--view
  (concat "* (skg (vnid 0a) node (gnid r) (skgRepos (nodeRepo main))) r\n"
          "** (skg (vnid 0b) node (gnid a) (skgRepos (nodeRepo main))) a\n"
          "a's body\n"
          "*** (skg (vnid 0c) node (gnid a1) (skgRepos (nodeRepo main))) a1\n"
          "** (skg (vnid 0d) node (gnid b) (skgRepos (nodeRepo main))) b\n")
  "A view: r contains a and b; a, with a body, contains a1.")

(defun test-skg-narrowed-save--a-edited (text)
  "TEXT with a's title edited."
  (replace-regexp-in-string "(gnid a) (skgRepos (nodeRepo main))) a$"
                            "(gnid a) (skgRepos (nodeRepo main))) a edited"
                            text t t))

(defmacro test-skg-narrowed-save--in-view (name &rest body)
  "Run BODY in a fresh view NAME showing `test-skg-narrowed-save--view',
clean, narrowed to a's subtree as C-x n s narrows it, point on a's
headline; kill the view after."
  (declare (indent 1))
  `(let ((view (generate-new-buffer ,name)))
     (unwind-protect
         (with-current-buffer view
           (insert test-skg-narrowed-save--view)
           (org-mode)
           (setq skg-view-id ,name)
           (skg--capture-clean-baseline)
           (set-buffer-modified-p nil)
           (test-skg-narrowed-save--narrow-to-headline "(gnid a)")
           ,@body)
       (kill-buffer view))))

(defun test-skg-narrowed-save--narrow-to-headline (needle)
  "Widen, then narrow to the subtree of the headline holding NEEDLE,
with point on it."
  (widen)
  (goto-char (point-min))
  (search-forward needle)
  (org-back-to-heading t)
  (org-narrow-to-subtree))

(defun test-skg-narrowed-save--visible ()
  "The text the narrowing shows."
  (buffer-substring-no-properties (point-min) (point-max)))

(defun test-skg-narrowed-save--whole ()
  "The buffer's whole text."
  (save-restriction (widen) (buffer-substring-no-properties
                             (point-min) (point-max))))

(defun test-skg-narrowed-save--a-subtree (text)
  "The text of a's subtree in TEXT, a view's whole text, as C-x n s
shows it (without the newline before b)."
  (string-match "^\\*\\* (skg (vnid 0b)[^\0]*?\\(?:\n\\)\\*\\* (skg (vnid 0d)" text)
  (substring text (match-beginning 0) (- (match-end 0) (length "\n** (skg (vnid 0d)"))))

(defun test-skg-narrowed-save--sent-envelope ()
  "Send a save of the current buffer to a stand-in for the server and
return what it received after the request line: the save envelope, read."
  (let ((sent nil))
    (cl-letf (((symbol-function 'skg-tcp-connect-to-rust) (lambda () 'fake))
              ((symbol-function 'process-send-string)
               (lambda (_process text) (push text sent)))
              ((symbol-function 'skg--register-save-response-handlers) #'ignore)
              ((symbol-function 'skg-lp-reset) #'ignore))
      (skg--send-save-buffer nil nil nil nil nil))
    (car (read-from-string (car sent)))))

(ert-deftest test-skg-narrowed-save-sends-the-whole-view ()
  "A save of a view narrowed to a's subtree sends the whole view, focus
on a, and the baseline; another view's unsaved text goes whole too. The
narrowing is as it was."
  (test-skg-narrowed-save--in-view "test-narrowed-saved"
    (let ((other (generate-new-buffer "test-narrowed-other")))
      (unwind-protect
          (progn
            (with-current-buffer other
              (insert test-skg-narrowed-save--view)
              (org-mode)
              (setq skg-view-id "test-narrowed-other")
              (skg--capture-clean-baseline)
              (test-skg-narrowed-save--narrow-to-headline "(gnid b)")
              (end-of-line)
              (insert " typed")) ;; an unsaved edit
            (end-of-line)
            (insert " edited")
            (let* ((narrowing-before (cons (point-min) (point-max)))
                   (envelope (test-skg-narrowed-save--sent-envelope))
                   (saved (cadr (assq 'saved-buffer envelope)))
                   (baseline (cadr (assq 'baseline envelope)))
                   (other-view (car (cadr (assq 'other-views envelope)))))
              (should (equal saved
                             (replace-regexp-in-string
                              "(vnid 0b) node" "(vnid 0b) focused node"
                              (test-skg-narrowed-save--a-edited
                               test-skg-narrowed-save--view)
                              t t)))
              (should (equal baseline test-skg-narrowed-save--view))
              (should (equal (cadr (assq 'current other-view))
                             (replace-regexp-in-string
                              ") b$" ") b typed"
                              test-skg-narrowed-save--view t t)))
              (should (equal (cons (point-min) (point-max))
                             narrowing-before))))
        (kill-buffer other)))))

(ert-deftest test-skg-narrowed-save-whole-redraw-keeps-the-narrowing ()
  "When the server's answer redraws the saved view whole, the buffer
holds the new view once, narrowed again to a's subtree."
  (test-skg-narrowed-save--in-view "test-narrowed-whole-redraw"
    (end-of-line)
    (insert " edited")
    (let ((new (test-skg-narrowed-save--a-edited
                test-skg-narrowed-save--view)))
      (skg--redraw-saved-buffer new nil nil)
      (should (equal (test-skg-narrowed-save--whole) new))
      (should (buffer-narrowed-p))
      (should (equal (test-skg-narrowed-save--visible)
                     (test-skg-narrowed-save--a-subtree new)))
      (should (equal skg-clean-baseline new))
      (should-not (buffer-modified-p)))))

(ert-deftest test-skg-narrowed-save-delta-redraw-keeps-the-narrowing ()
  "When the server's answer names the changed headline, the patch
rewrites it in the widened buffer; the narrowing is kept, and so is a
change the server made outside it."
  (test-skg-narrowed-save--in-view "test-narrowed-delta-redraw"
    (end-of-line)
    (insert " edited")
    (let ((new (replace-regexp-in-string
                ") b$" ") b renamed by the server"
                (test-skg-narrowed-save--a-edited
                 test-skg-narrowed-save--view)
                t t))
          (whole-redraws 0))
      (advice-add 'skg--replace-buffer-with-new-content-widened :before
                  (lambda (&rest _) (cl-incf whole-redraws))
                  '((name . test-skg-narrowed-save-count)))
      (unwind-protect
          (skg--redraw-saved-buffer new '(changed-headlines (0b 0d)) nil)
        (advice-remove 'skg--replace-buffer-with-new-content-widened
                       'test-skg-narrowed-save-count))
      (should (= whole-redraws 0))
      (should (equal (test-skg-narrowed-save--whole) new))
      (should (equal (test-skg-narrowed-save--visible)
                     (test-skg-narrowed-save--a-subtree new)))
      (should (equal skg-clean-baseline new)))))

(ert-deftest test-skg-narrowed-save-collateral-redraw-keeps-the-narrowing ()
  "A redraw the user did not ask for (a collateral view) of a clean
narrowed view keeps the narrowing, though the text above it grew."
  (test-skg-narrowed-save--in-view "test-narrowed-collateral"
    (let ((new (replace-regexp-in-string
                ") r$" ") r\nr's new body\nmore of it"
                test-skg-narrowed-save--view t t)))
      (skg--replace-buffer-keeping-viewnode-points-and-folds new)
      (should (equal (test-skg-narrowed-save--whole) new))
      (should (equal (test-skg-narrowed-save--visible)
                     (test-skg-narrowed-save--a-subtree new))))))

(defconst test-skg-narrowed-save--lost-message
  "skg: %s shows the whole view: the headlines its narrowing began or ended at cannot be found again."
  "What the echo area says, of buffer %s, when a narrowing is not restored.")

(defmacro test-skg-narrowed-save--saying (said &rest body)
  "Run BODY with the last message it shows put in SAID, a symbol."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'message)
              (lambda (format-string &rest args)
                (setq ,said (apply #'format format-string args)))))
     ,@body))

(ert-deftest test-skg-narrowed-save-start-headline-gone-shows-the-whole-view ()
  "When the headline the view was narrowed to is gone after a redraw,
the view stays widened, and the echo area says so."
  (test-skg-narrowed-save--in-view "test-narrowed-start-gone"
    (let ((new (concat "* (skg (vnid 0a) node (gnid r) (skgRepos (nodeRepo main))) r\n"
                       "** (skg (vnid 0d) node (gnid b) (skgRepos (nodeRepo main))) b\n"))
          (said nil))
      (test-skg-narrowed-save--saying said
        (skg--replace-buffer-keeping-viewnode-points-and-folds new))
      (should-not (buffer-narrowed-p))
      (should (equal (test-skg-narrowed-save--whole) new))
      (should (equal said (format test-skg-narrowed-save--lost-message
                                  "test-narrowed-start-gone"))))))

(ert-deftest test-skg-narrowed-save-end-headline-gone-shows-the-whole-view ()
  "When only the headline after the narrowing is gone, the view stays
widened, since running the narrowing on to some other headline would
show text it did not hold; the echo area says so, naming the buffer."
  (test-skg-narrowed-save--in-view "test-narrowed-end-gone"
    (let ((new (concat "* (skg (vnid 0a) node (gnid r) (skgRepos (nodeRepo main))) r\n"
                       "** (skg (vnid 0b) node (gnid a) (skgRepos (nodeRepo main))) a\n"
                       "a's body\n"
                       "** (skg (vnid 0e) node (gnid e) (skgRepos (nodeRepo main))) e\n"))
          (said nil))
      (test-skg-narrowed-save--saying said
        (skg--replace-buffer-keeping-viewnode-points-and-folds new))
      (should-not (buffer-narrowed-p))
      (should (equal said (format test-skg-narrowed-save--lost-message
                                  "test-narrowed-end-gone"))))))

(ert-deftest test-skg-narrowed-save-new-first-headline-shows-the-whole-view ()
  "A headline typed at the top of the narrowing (M-RET on a's headline)
has no viewnode ID to find it by after the save; the view is left
widened, and the echo area says so. The narrowing does not move to the
headline above."
  (test-skg-narrowed-save--in-view "test-narrowed-new-first"
    (goto-char (point-min))
    (insert "** typed above a\n")
    (should (equal (skg--narrowing-by-viewnode-ids) '(gone . "0d")))
    (let ((new (replace-regexp-in-string
                "^\\*\\* (skg (vnid 0b)"
                "** (skg (vnid 0n) node (gnid n) (skgRepos (nodeRepo main))) typed above a\n** (skg (vnid 0b)"
                test-skg-narrowed-save--view t t))
          (said nil))
      (test-skg-narrowed-save--saying said
        (skg--replace-buffer-keeping-viewnode-points-and-folds new))
      (should-not (buffer-narrowed-p))
      (should (equal said (format test-skg-narrowed-save--lost-message
                                  "test-narrowed-new-first"))))))

(ert-deftest test-skg-narrowed-save-emptied-narrowing-shows-the-whole-view ()
  "A narrowing whose text was all deleted holds no headline to find
again; the view is left widened, not narrowed to the headline above."
  (test-skg-narrowed-save--in-view "test-narrowed-emptied"
    (delete-region (point-min) (point-max))
    (let ((new (concat "* (skg (vnid 0a) node (gnid r) (skgRepos (nodeRepo main))) r\n"
                       "** (skg (vnid 0d) node (gnid b) (skgRepos (nodeRepo main))) b\n"))
          (said nil))
      (test-skg-narrowed-save--saying said
        (skg--replace-buffer-keeping-viewnode-points-and-folds new))
      (should-not (buffer-narrowed-p))
      (should (equal said (format test-skg-narrowed-save--lost-message
                                  "test-narrowed-emptied"))))))

(ert-deftest test-skg-narrowed-save-narrowing-by-viewnode-ids ()
  "The narrowing is recorded by the viewnode IDs of the headline at or
above its start and the first headline at or after its end; one of
those without a viewnode ID (typed since the view was drawn) is
recorded as `gone', never passed over; nil ends mean the buffer's
ends. A start on the newline that ends a line counts from the next
line."
  (with-temp-buffer
    (insert test-skg-narrowed-save--view
            "** typed, without a viewnode ID\n"
            "** (skg (vnid 0e) node (gnid e) (skgRepos (nodeRepo main))) e\n")
    (org-mode)
    (should-not (skg--narrowing-by-viewnode-ids))
    (goto-char (point-min))
    (search-forward "a's bo")
    (narrow-to-region (point) (progn (search-forward "a1") (point)))
    (should (equal (skg--narrowing-by-viewnode-ids) '("0b" . "0d")))
    (widen)
    (goto-char (point-min))
    (search-forward "a's body") ;; the newline that ends a's body
    (narrow-to-region (point) (progn (search-forward ") a1") (point)))
    (should (equal (skg--narrowing-by-viewnode-ids) '("0c" . "0d")))
    (widen)
    (goto-char (point-min))
    (search-forward "(vnid 0d)")
    (narrow-to-region (line-beginning-position) (line-end-position))
    (should (equal (skg--narrowing-by-viewnode-ids) '("0d" . gone)))
    (widen)
    (goto-char (point-min))
    (search-forward "typed")
    (narrow-to-region (line-beginning-position) (line-end-position))
    (should (equal (skg--narrowing-by-viewnode-ids) '(gone . "0e")))
    (widen)
    (goto-char (point-min))
    (search-forward "(vnid 0e)")
    (narrow-to-region (line-beginning-position) (point-max))
    (should (equal (skg--narrowing-by-viewnode-ids) '("0e")))))

(ert-deftest test-skg-narrowed-save-baseline-lock-and-recovery-read-it-whole ()
  "The baseline is captured from the whole view, the save lock covers
the whole view, and the recovery document archives the whole view."
  (test-skg-narrowed-save--in-view "test-narrowed-readers"
    (skg--capture-clean-baseline)
    (should (equal skg-clean-baseline test-skg-narrowed-save--view))
    (skg--lock-for-save)
    (should (equal (save-restriction
                     (widen)
                     (list (overlay-start skg--save-lock-overlay)
                           (overlay-end skg--save-lock-overlay)))
                   (save-restriction (widen) (list (point-min) (point-max)))))
    (skg--unlock-after-save)
    (let ((recovery (make-temp-file "test-skg-narrowed-recovery" nil ".org")))
      (unwind-protect
          (cl-letf (((symbol-function 'find-file) #'ignore))
            (skg-show-unsaved-changes recovery t)
            (with-temp-buffer
              (insert-file-contents recovery)
              (should (search-forward (json-encode test-skg-narrowed-save--view)
                                      nil t))))
        (delete-file recovery)))))

(provide 'test-skg-narrowed-save)

(ert-deftest test-skg-redraw-keeps-the-point-a-window-remembers ()
  "A view redrawn while another buffer shows in its window keeps the
point that window remembers for it: switching back lands where point
was, not at the view's top (Jeff's 'point jumping for no reason')."
  (let ((view (generate-new-buffer "test-view"))
        (other (generate-new-buffer "test-other"))
        (text (concat "* (skg (vnid 1) node (gnid r)) root\n"
                      "** (skg (vnid 2) node (gnid k)) kid one\nbody line\n"
                      "** (skg (vnid 3) node (gnid l)) kid two\n")))
    (unwind-protect
        (save-window-excursion
          (let ((switch-to-buffer-obey-display-actions nil)
                (switch-to-buffer-preserve-window-point t))
            (switch-to-buffer view)
            (insert text)
            (org-mode)
            (goto-char (point-min))
            (search-forward "kid tw")
            (switch-to-buffer other)
            (with-current-buffer view
              (skg--replace-buffer-keeping-viewnode-points-and-folds text))
            (switch-to-buffer view)
            (should (equal (buffer-substring (line-beginning-position) (point))
                           "** (skg (vnid 3) node (gnid l)) kid tw"))))
      (kill-buffer view)
      (kill-buffer other))))
