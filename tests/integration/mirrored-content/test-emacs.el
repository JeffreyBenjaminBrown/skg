;;; Integration test for the mirrored-content folder (C-c l f), Emacs client.  -*- lexical-binding: t; -*-
;;; See run-test.sh for the data and the steps.

(load-file "../../../elisp/skg-init.el")
(load-file "../test-wait.el")

(defvar integration-test-phase "starting")

(defun skg-mirrored-content-test--fail (format-string &rest args)
  (apply #'skg-test-fail-at integration-test-phase
         (concat format-string "\nThe buffer:\n%s")
         (append args (list (buffer-string)))))

(defun skg-mirrored-content-test--line (level pattern)
  "The one headline line of LEVEL stars whose metadata and title match
PATTERN (a regexp matched after the stars and a space), or nil."
  (save-excursion
    (goto-char (point-min))
    (let ((regexp (format "^%s %s" (regexp-quote (make-string level ?*))
                          pattern))
          (found nil))
      (while (re-search-forward regexp nil t)
        (push (buffer-substring-no-properties
               (line-beginning-position) (line-end-position))
              found)
        (forward-line 1))
      (when (> (length found) 1)
        (skg-mirrored-content-test--fail "%d lines match %s" (length found) regexp))
      (car found))))

(defun skg-mirrored-content-test--require-line (level pattern)
  (or (skg-mirrored-content-test--line level pattern)
      (skg-mirrored-content-test--fail "no line of %d stars matches %s"
                                       level pattern)))

(defun skg-mirrored-content-test--node-line (level title)
  "The headline line of the node titled TITLE at LEVEL stars."
  (skg-mirrored-content-test--require-line
   level (format "(skg .*) %s$" (regexp-quote title))))

(defun skg-mirrored-content-test--goto-line-of (level pattern)
  (goto-char (point-min))
  (re-search-forward (format "^%s %s" (regexp-quote (make-string level ?*))
                             pattern))
  (beginning-of-line))

(defun skg-mirrored-content-test--line-after (level pattern)
  "The text of the line after the headline of LEVEL stars matching
PATTERN."
  (save-excursion
    (skg-mirrored-content-test--goto-line-of level pattern)
    (forward-line 1)
    (buffer-substring-no-properties
     (line-beginning-position) (line-end-position))))

(defun skg-mirrored-content-test--wait-for-saves ()
  (unless (skg-test-wait-for
           (lambda () (and (not skg--stream-in-progress)
                           (= 0 skg-lp--pending-count)))
           30)
    (skg-mirrored-content-test--fail "the save did not end")))

(defun skg-mirrored-content-test--require (condition what)
  (unless condition
    (skg-mirrored-content-test--fail "%s" what)))

(defun skg-mirrored-content-test--x-file ()
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "x.skg" (getenv "SKG_TEST_MAIN_DIR")))
    (buffer-string)))

(defconst skg-mirrored-content-test--folder-pattern
  "(skg (vnid [a-z0-9]+) mirroredContentFolder)$"
  "The mirrored-content folder's headline, after its stars and a space.")

(defconst skg-mirrored-content-test--hidden-pattern
  "(skg (vnid [a-z0-9]+) hiddenMirroredContentFolder.*"
  "The hidden subfolder's headline, after its stars and a space.")

(defconst skg-mirrored-content-test--kept-pattern
  "(skg (vnid [a-z0-9]+) integratedMirroredContentFolder.*"
  "The headline of the folder of what the user keeps elsewhere, after
its stars and a space.")

(defun skg-mirrored-content-test--run ()
  (skg-test-use-test-port)
  (setq integration-test-phase "open the view of x")
  (skg-request-single-root-content-view-from-id "x")
  (let ((view (skg-test-wait-for-buffer "*x*")))
    (unless view (skg-test-fail-at integration-test-phase "no view of x"))
    (skg-test-wait-for-response)
    (switch-to-buffer view))
  (message "The view:\n%s" (buffer-string))
  (skg-mirrored-content-test--require
   (not (skg-mirrored-content-test--line 2 skg-mirrored-content-test--folder-pattern))
   "a fresh view draws the mirrored-content folder")

  (setq integration-test-phase "C-c l f on x")
  (goto-char (point-min))
  (execute-kbd-macro (kbd "C-c l f"))
  (skg-request-save-buffer)
  (skg-mirrored-content-test--wait-for-saves)
  (message "After C-c l f:\n%s" (buffer-string))
  (skg-mirrored-content-test--require (not (buffer-modified-p)) "the view is not saved")
  (skg-mirrored-content-test--require-line 2 "(skg (vnid [a-z0-9]+) followsFolder)$")
  (skg-mirrored-content-test--require-line 2 skg-mirrored-content-test--folder-pattern)
  (dolist (title '("N" "T" "y" "z"))
    (skg-mirrored-content-test--require
     (string-match-p "writeProtected" (skg-mirrored-content-test--node-line 3 title))
     (format "%s is not write-protected" title)))
  (skg-mirrored-content-test--require
   (not (skg-mirrored-content-test--line 4 "(skg .*) yc$"))
   "yc is drawn under the write-protected y")
  (skg-mirrored-content-test--require-line 3 skg-mirrored-content-test--hidden-pattern)
  (skg-mirrored-content-test--node-line 4 "w")
  (skg-mirrored-content-test--require
   (string-match-p "^\\*\\*\\* .*hiddenMirroredContentFolder"
                   (skg-mirrored-content-test--line-after
                    2 skg-mirrored-content-test--folder-pattern))
   "the hidden subfolder is not first in the folder")
  (skg-mirrored-content-test--require
   (string-match-p "^\\*\\*\\* .*integratedMirroredContentFolder"
                   (skg-mirrored-content-test--line-after 4 "(skg .*) w$"))
   "the folder of what you keep elsewhere does not follow the hidden subfolder")
  (skg-mirrored-content-test--require
   (string-match-p "^\\*\\*\\*\\* (skg .*writeProtected.*) v$"
                   (skg-mirrored-content-test--line-after
                    3 skg-mirrored-content-test--kept-pattern))
   "v, write-protected, does not stand in the folder of what you keep elsewhere")
  (skg-mirrored-content-test--require
   (not (skg-mirrored-content-test--line 3 "(skg .*) v$"))
   "v stands among the novel members")
  (skg-mirrored-content-test--require
   (string-match-p "^\\*\\*\\* (skg .*) y$"
                   (skg-mirrored-content-test--line-after 3 "(skg .*) z$"))
   "y does not follow z (reverse priority: T's z, then N's y)")
  (skg-mirrored-content-test--require
   (string-match-p "^\\*\\* (skg .*) a$"
                   (skg-mirrored-content-test--line-after 3 "(skg .*) y$"))
   "a, x's first child, does not follow y, the folder's last line")

  (setq integration-test-phase "C-c i c C-c s e on the folder")
  (let ((hidden-before (skg-mirrored-content-test--require-line
                        3 skg-mirrored-content-test--hidden-pattern))
        (shown nil))
    (skg-mirrored-content-test--goto-line-of
     2 skg-mirrored-content-test--folder-pattern)
    (cl-letf* ((real-message (symbol-function 'message))
               ((symbol-function 'message)
                (lambda (format-string &rest args)
                  (when format-string
                    (setq shown (apply #'format format-string args)))
                  (apply real-message format-string args))))
      (execute-kbd-macro (kbd "C-c i c C-c s e")))
    (skg-mirrored-content-test--require
     (equal shown "Ran skg-request-editable on 2 children")
     (format "it said: %s" shown))
    (dolist (title '("y" "z"))
      (skg-mirrored-content-test--require
       (string-match-p "(viewRequests editableView)"
                       (skg-mirrored-content-test--node-line 3 title))
       (format "%s carries no editable-view request" title)))
    (skg-mirrored-content-test--require
     (equal hidden-before (skg-mirrored-content-test--require-line
                           3 skg-mirrored-content-test--hidden-pattern))
     "the hidden subfolder's headline changed")

    (setq integration-test-phase "save: every member editable")
    (skg-request-save-buffer)
    (skg-mirrored-content-test--wait-for-saves)
    (message "After the save:\n%s" (buffer-string))
    (skg-mirrored-content-test--require (not (buffer-modified-p)) "the view is not saved")
    (dolist (title '("y" "z"))
      (skg-mirrored-content-test--require
       (not (string-match-p "writeProtected"
                            (skg-mirrored-content-test--node-line 3 title)))
       (format "%s is still write-protected" title)))
    (skg-mirrored-content-test--node-line 4 "yc")
    (skg-mirrored-content-test--require
     (string-match-p "^A reply of theirs\\.$"
                     (save-excursion
                       (skg-mirrored-content-test--goto-line-of 3 "(skg .*) y$")
                       (forward-line 1)
                       (buffer-substring-no-properties
                        (line-beginning-position) (line-end-position))))
     "y's body is not drawn under it")
    (skg-mirrored-content-test--require
     (equal hidden-before (skg-mirrored-content-test--require-line
                           3 skg-mirrored-content-test--hidden-pattern))
     "the hidden subfolder's headline changed"))

  (setq integration-test-phase "move y directly under x, and save")
  (skg-mirrored-content-test--goto-line-of 3 "(skg .*) y$")
  (org-cut-subtree)
  (goto-char (point-max))
  (unless (bolp) (insert "\n"))
  (org-paste-subtree 2)
  (message "Before the save:\n%s" (buffer-string))
  (skg-request-save-buffer)
  (skg-mirrored-content-test--wait-for-saves)
  (message "After the save:\n%s" (buffer-string))
  (skg-mirrored-content-test--require (not (buffer-modified-p)) "the view is not saved")
  (skg-mirrored-content-test--require
   (string-match-p "^contains:\n- a\n- y\n" (skg-mirrored-content-test--x-file))
   (format "x.skg does not contain y:\n%s" (skg-mirrored-content-test--x-file)))
  (skg-mirrored-content-test--node-line 2 "y")
  (skg-mirrored-content-test--require
   (not (skg-mirrored-content-test--line 3 "(skg .*) y$"))
   "the folder still lists y")

  (setq integration-test-phase "the folder deleted whole, and saved: dismissed")
  (skg-mirrored-content-test--goto-line-of
   2 skg-mirrored-content-test--folder-pattern)
  (org-cut-subtree)
  (skg-request-save-buffer)
  (skg-mirrored-content-test--wait-for-saves)
  (message "After the save:\n%s" (buffer-string))
  (skg-mirrored-content-test--require (not (buffer-modified-p)) "the view is not saved")
  (skg-mirrored-content-test--require
   (not (skg-mirrored-content-test--line 2 skg-mirrored-content-test--folder-pattern))
   "the folder is still drawn")
  (dolist (title '("N" "T"))
    (skg-mirrored-content-test--require
     (not (string-match-p "writeProtected"
                          (skg-mirrored-content-test--node-line 3 title)))
     (format "%s is still drawn bare, write-protected" title)))
  (skg-mirrored-content-test--require
   (string-match-p "^\\*\\*\\*\\* .* z$"
                   (save-excursion
                     (skg-mirrored-content-test--goto-line-of 3 "(skg .*) T$")
                     (forward-line 1)
                     (buffer-substring-no-properties
                      (line-beginning-position) (line-end-position))))
   "z, T's content, is not drawn under T")

  (setq integration-test-phase "C-c l f on x again")
  (goto-char (point-min))
  (execute-kbd-macro (kbd "C-c l f"))
  (skg-request-save-buffer)
  (skg-mirrored-content-test--wait-for-saves)
  (message "After C-c l f:\n%s" (buffer-string))
  (skg-mirrored-content-test--require-line 2 skg-mirrored-content-test--folder-pattern)
  (skg-mirrored-content-test--require
   (string-match-p "writeProtected" (skg-mirrored-content-test--node-line 3 "z"))
   "the folder does not list z, write-protected")

  ;; C-k alone would leave the line's newline, a blank line that the
  ;; folder above would take as its body, which a folder may not have:
  ;; that refusal names the folder, not z. C-k C-k deletes the line.
  (setq integration-test-phase "C-k C-k on z's folded line, and save: x hides z")
  (let ((said nil))
    (skg-mirrored-content-test--goto-line-of 3 "(skg .*) z$")
    (outline-hide-subtree)
    (execute-kbd-macro (kbd "C-k C-k"))
    (message "Before the save:\n%s" (buffer-string))
    (cl-letf* ((real-message (symbol-function 'message))
               ((symbol-function 'message)
                (lambda (format-string &rest args)
                  (when format-string
                    (push (apply #'format format-string args) said))
                  (apply real-message format-string args))))
      (skg-request-save-buffer)
      (skg-mirrored-content-test--wait-for-saves))
    (message "After the save:\n%s" (buffer-string))
    (skg-mirrored-content-test--require (not (buffer-modified-p)) "the view is not saved")
    (skg-mirrored-content-test--require
     (string-match-p "^hides:\n- w\n- z\n" (skg-mirrored-content-test--x-file))
     (format "x.skg does not hide z:\n%s" (skg-mirrored-content-test--x-file)))
    (skg-mirrored-content-test--require
     (cl-some (lambda (text)
                (string-match-p
                 (regexp-quote "Hides 'z' from 'x', as content of 'T'. If you moved 'z' into another view rather than deleting it, unhide it: open a mirror holding it in the followed-and-followers folder of 'x' for editing, and move 'z' out of the folder of what 'x' hides in that mirror.")
                 text))
              said)
     (format "the save did not report the hide; it said:\n%s"
             (mapconcat #'identity (reverse said) "\n")))
    (skg-mirrored-content-test--node-line 4 "z")
    (skg-mirrored-content-test--require
     (not (skg-mirrored-content-test--line 3 "(skg .*) z$"))
     "z still stands among the novel members"))

  (setq integration-test-phase "v cut from the folder of what you keep elsewhere, and save: refused")
  (let ((x-before (skg-mirrored-content-test--x-file)))
    (skg-mirrored-content-test--goto-line-of 4 "(skg .*) v$")
    (org-cut-subtree)
    (message "Before the save:\n%s" (buffer-string))
    (skg-request-save-buffer)
    (skg-test-wait-for-response)
    (let ((error-buffer (skg-test-wait-for-buffer
                         "*SKG Save Errors - Inconsistencies Found*")))
      (unless error-buffer
        (skg-mirrored-content-test--fail "no error buffer"))
      (let ((errors (with-current-buffer error-buffer
                      (buffer-substring-no-properties (point-min) (point-max)))))
        (message "The errors:\n%s" errors)
        (skg-mirrored-content-test--require
         (string-match-p "NOTHING WAS SAVED" errors) "the errors do not say nothing was saved")
        (skg-mirrored-content-test--require
         (string-match-p "'v' left the folder of the mirrored content of 'x' you keep elsewhere" errors)
         (format "the errors do not name v:\n%s" errors))))
    (skg-mirrored-content-test--require
     (equal x-before (skg-mirrored-content-test--x-file))
     "x.skg changed"))
  (message "✓ PASS: C-c l f drew the folders; C-c i c C-c s e and a save made every member editable; a member moved under x was integrated; the folder dismissed drew the followed-and-followers folder afresh; a member deleted was hidden, the save saying so; a deletion of what you keep elsewhere was refused, writing nothing")
  (kill-emacs 0))

(progn
  (skg-test-arm-timeout 90 'integration-test-phase)
  (skg-mirrored-content-test--run))
