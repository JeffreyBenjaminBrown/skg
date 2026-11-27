;;; Integration test for saving a narrowed view (Emacs only).
;;;
;;; Graph: r contains a and b; a, with a body, contains a1.
;;; 1. Open *r*, narrow it to a's subtree, edit a's title, save. The
;;;    server must receive the whole view: r still contains a and b,
;;;    and a still contains a1. The buffer must hold the view once,
;;;    narrowed again to a's subtree.
;;; 2. Open a view of a, edit a's body there and save. *r*, clean and
;;;    narrowed, is redrawn as collateral: it must show the new body,
;;;    and stay narrowed to a's subtree.
;;; 3. Narrow *r* from its start to just before b, edit a's title and
;;;    save: r must still contain b. (Sent as shown, that text reads
;;;    as r without b, and the save would take b out of r.)
;;;
;;; File system operations (backup/cleanup) are handled by run-test.sh.

(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defvar integration-test-phase "starting")
(defvar integration-test-completed nil)

(defconst integration-test-skg-data
  (expand-file-name "data/owned/skg-data/"
                    (file-name-directory (or load-file-name default-directory)))
  "The skgrepo the test server owns.")

(defun integration-test-skg-file (gnid)
  "The text of GNID's .skg file."
  (with-temp-buffer
    (insert-file-contents (expand-file-name (concat gnid ".skg")
                                            integration-test-skg-data))
    (buffer-string)))

(defun integration-test-whole-text ()
  "The current buffer's whole text, ignoring any narrowing."
  (save-restriction
    (widen)
    (buffer-substring-no-properties (point-min) (point-max))))

(defun integration-test-count (regexp text)
  "How many times REGEXP matches in TEXT."
  (let ((count 0) (start 0))
    (while (string-match regexp text start)
      (setq count (1+ count) start (match-end 0)))
    count))

(defun integration-test-expect-narrowed-to-a (where)
  "The current buffer is narrowed to a's subtree: it begins with a's
headline, holds a1, and holds neither r's headline nor b's."
  (let ((visible (buffer-substring-no-properties (point-min) (point-max))))
    (message "Visible text [%s]:\n%s" where visible)
    (unless (buffer-narrowed-p)
      (skg-test-fail-at where "the view is no longer narrowed"))
    (unless (string-match-p "\\`\\*\\* (skg [^\n]*(gnid a) " visible)
      (skg-test-fail-at where "the narrowing does not begin at a's headline"))
    (unless (string-match-p "(gnid a1)" visible)
      (skg-test-fail-at where "the narrowing lacks a1"))
    (when (string-match-p "(gnid r)\\|(gnid b)" visible)
      (skg-test-fail-at where "the narrowing shows r or b"))))

(defun integration-test-expect-whole-view-once (where)
  "The current buffer, widened, holds r, a, a1 and b once each."
  (let ((whole (integration-test-whole-text)))
    (message "Whole text [%s]:\n%s" where whole)
    (dolist (gnid '("r" "a" "a1" "b"))
      (let ((count (integration-test-count
                    (format "(gnid %s) " gnid) whole)))
        (unless (= count 1)
          (skg-test-fail-at where "%s appears %d times in the buffer"
                            gnid count))))))

(defun phase-1-narrowed-save ()
  "Narrow *r* to a's subtree, edit a's title, save."
  (message "=== PHASE 1: Save *r* narrowed to a's subtree ===")
  (setq integration-test-phase "phase-1-narrowed-save")
  (skg-request-single-root-content-view-from-id "r")
  (skg-test-wait-for-buffer "*r*")
  (with-current-buffer "*r*"
    (goto-char (point-min))
    (re-search-forward "^\\*\\* (skg [^\n]*(gnid a) ")
    (org-narrow-to-subtree)
    (end-of-line)
    (insert " edited")
    (skg-request-save-buffer))
  (skg-test-wait-for-response)
  (dolist (name '("*SKG Save Errors - Inconsistencies Found*"
                  "*SKG Save Errors and Warnings*" "*SKG Save Warnings*"))
    (when (get-buffer name)
      (message "%s:\n%s" name (with-current-buffer name (buffer-string)))))
  (message "r.skg:\n%s\na.skg:\n%s\nb.skg:\n%s"
           (integration-test-skg-file "r")
           (integration-test-skg-file "a")
           (integration-test-skg-file "b"))
  (unless (string-match-p "contains:\n *- a\n *- b\n"
                          (integration-test-skg-file "r"))
    (skg-test-fail-at "phase 1" "r no longer contains a and b"))
  (unless (string-match-p "title: a edited\n" (integration-test-skg-file "a"))
    (skg-test-fail-at "phase 1" "a's title was not saved"))
  (unless (string-match-p "contains:\n *- a1\n" (integration-test-skg-file "a"))
    (skg-test-fail-at "phase 1" "a no longer contains a1"))
  (with-current-buffer "*r*"
    (when (buffer-modified-p)
      (skg-test-fail-at "phase 1" "*r* is still modified after the save"))
    (integration-test-expect-whole-view-once "phase 1")
    (integration-test-expect-narrowed-to-a "phase 1"))
  (message "✓ PASS [phase 1]: the narrowed save saved the whole view and kept the narrowing"))

(defun phase-2-collateral-redraw ()
  "Edit a's body in a view of a and save; *r* is redrawn as collateral."
  (message "=== PHASE 2: A collateral redraw of the narrowed *r* ===")
  (setq integration-test-phase "phase-2-collateral-redraw")
  (skg-request-single-root-content-view-from-id "a")
  (skg-test-wait-for-buffer "*a edited*")
  (with-current-buffer "*a edited*"
    (goto-char (point-min))
    (search-forward "a's body")
    (insert ", changed elsewhere")
    (skg-request-save-buffer))
  (skg-test-wait-for-response)
  (with-current-buffer "*r*"
    (unless (string-match-p "a's body, changed elsewhere"
                            (integration-test-whole-text))
      (skg-test-fail-at "phase 2" "*r* was not redrawn with a's new body"))
    (integration-test-expect-whole-view-once "phase 2")
    (integration-test-expect-narrowed-to-a "phase 2"))
  (message "✓ PASS [phase 2]: the collateral redraw kept the narrowing"))

(defun phase-3-narrowing-from-the-root ()
  "Narrow *r* from its start to just before b, edit a's title, save.
Sent as it is shown, that text would read as r without b."
  (message "=== PHASE 3: Save *r* narrowed from r to just before b ===")
  (setq integration-test-phase "phase-3-narrowing-from-the-root")
  (with-current-buffer "*r*"
    (widen)
    (goto-char (point-min))
    (re-search-forward "^\\*\\* (skg [^\n]*(gnid b) ")
    (narrow-to-region (point-min) (line-beginning-position))
    (goto-char (point-min))
    (re-search-forward "^\\*\\* (skg [^\n]*(gnid a) ")
    (end-of-line)
    (insert " again")
    (skg-request-save-buffer))
  (skg-test-wait-for-response)
  (message "r.skg:\n%s" (integration-test-skg-file "r"))
  (unless (string-match-p "contains:\n *- a\n *- b\n"
                          (integration-test-skg-file "r"))
    (skg-test-fail-at "phase 3" "r no longer contains a and b"))
  (unless (string-match-p "title: a edited again\n"
                          (integration-test-skg-file "a"))
    (skg-test-fail-at "phase 3" "a's title was not saved"))
  (with-current-buffer "*r*"
    (integration-test-expect-whole-view-once "phase 3")
    (let ((visible (buffer-substring-no-properties (point-min) (point-max))))
      (unless (and (buffer-narrowed-p)
                   (string-match-p "\\`\\* (skg [^\n]*(gnid r) " visible)
                   (not (string-match-p "(gnid b)" visible)))
        (skg-test-fail-at "phase 3" "not narrowed from r to before b:\n%s"
                          visible))))
  (message "✓ PASS [phase 3]: a narrowing that leaves b out did not remove b from r"))

(defun run-all-tests ()
  "Main orchestrator."
  (message "=== SKG Narrowed Save Integration Test ===")
  (skg-test-use-test-port)
  (phase-1-narrowed-save)
  (phase-2-collateral-redraw)
  (phase-3-narrowing-from-the-root)
  (message "✓ PASS: All phases completed successfully!")
  (setq integration-test-completed t)
  (kill-emacs 0))

(progn ;; Run the test with a timeout in case things hang.
  (skg-test-arm-timeout 30 'integration-test-phase)
  ( ;; the test
   run-all-tests))
