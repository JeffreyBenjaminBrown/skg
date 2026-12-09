;;; Integration test: the fast search and mention (C-c f RET, C-c e RET).

(load-file "../../../elisp/skg-init.el")
(load-file "../../../elisp/skg-test-utils.el")
(load-file "../test-wait.el")
(require 'cl-lib)

(defvar integration-test-phase "starting")

(defun test-title--view-showing (needle)
  "A view buffer whose text holds NEEDLE, or nil."
  (cl-find-if (lambda (buffer)
                (with-current-buffer buffer
                  (and (bound-and-true-p skg-view-id)
                       (string-match-p (regexp-quote needle) (buffer-string)))))
              (buffer-list)))

(defun test-title--check (ok what &rest args)
  (if ok (message "✓ PASS: %s" (apply #'format what args))
    (skg-test-fail "%s" (apply #'format what args))))

(defun integration-test-title-completion ()
  (message "=== SKG Title Completion Integration Test ===")
  (skg-test-use-test-port)
  (setq integration-test-phase "TAB")
  (with-temp-buffer
    (add-hook 'after-change-functions #'skg--title-clear-note nil t)
    (insert "a")
    (skg-title-complete)
    (test-title--check (equal (buffer-string) "ax") "TAB completes a to ax: %S" (buffer-string))
    (test-title--check
     (equal (string-trim (overlay-get skg--title-note-overlay 'after-string))
            skg--title-matched-note)
     "ax is a title, and longer ones exist")
    (test-title--check
     (string-prefix-p "axb\nnj ax\n\n"
                      (with-current-buffer skg--title-completion-list-buffer (buffer-string)))
     "the longer titles are listed one per line, then the menu's own lines")
    (erase-buffer)
    (insert "n a")
    (skg-title-complete)
    (test-title--check (equal (buffer-string) "nj ax")
                       "TAB completes n a, its words beginning those of one title, to nj ax: %S"
                       (buffer-string))
    (erase-buffer)
    (insert "zeb")
    (skg-title-complete)
    (test-title--check (equal (buffer-string) "zebra crossing")
                       "TAB completes an alias as a title: %S" (buffer-string)))

  (setq integration-test-phase "RET on a title")
  (skg--title-act "AX" nil)
  (skg-test-wait-for (lambda () (test-title--view-showing "(gnid ax)")))
  (test-title--check (test-title--view-showing "(gnid ax)") "RET on AX visits ax")
  (setq integration-test-phase "point on the occurrence")
  (let ((view (test-title--view-showing "(gnid ax)")))
    (switch-to-buffer view)
    (goto-char (point-max))
    (skg--title-act "axb" nil)
    (skg-test-wait-for
     (lambda () (string-match-p "(gnid axb)" (or (thing-at-point 'line t) ""))))
    (test-title--check (and (eq (current-buffer) view)
                            (string-match-p "(gnid axb)" (thing-at-point 'line t)))
                       "RET on axb puts point on its occurrence in ax's view: %S"
                       (thing-at-point 'line t))
    (skg--title-act "ax" nil)
    (skg-test-wait-for
     (lambda () (string-match-p "(gnid ax)" (or (thing-at-point 'line t) ""))))
    (test-title--check (and (eq (current-buffer) view)
                            (string-match-p "(gnid ax)" (thing-at-point 'line t)))
                       "RET on ax, the view's root, puts point on the root: %S"
                       (thing-at-point 'line t)))
  (setq integration-test-phase "RET on a new title")
  (let ((source (generate-new-buffer "link source")))
    (with-current-buffer source (insert "see "))
    (cl-letf (((symbol-function 'skg--completing-read-with-cycle)
               (lambda (&rest _) "")))
      (skg--title-act "a brand new note" (cons source 5)))
    (let* ((text (with-current-buffer source (buffer-string)))
           (gnid (and (string-match "\\`see \\[\\[id:\\([^]]+\\)\\]\\[a brand new note\\]\\]\\'" text)
                      (match-string 1 text))))
      (test-title--check gnid "the new node is linked to: %S" text)
      (skg-test-wait-for (lambda () (test-title--view-showing (format "(gnid %s)" gnid))))
      (test-title--check (test-title--view-showing (format "(gnid %s)" gnid))
                         "RET on a new title visits the node it made")
      (test-title--check
       (file-exists-p (expand-file-name (concat gnid ".skg") "data/owned/skg-data"))
       "the new node is on disk")))
  (setq integration-test-phase "RET on an alias")
  (let ((visited nil))
    (cl-letf (((symbol-function 'skg-goto-by-id) (lambda (gnid &rest _) (setq visited gnid))))
      (skg--title-act "Zebra Crossing" nil))
    (test-title--check (equal visited "axb") "RET on an alias goes to its node: %S" visited))
  (message "✓ PASS: title completion")
  (kill-emacs 0))

(progn
  (run-at-time
   30 nil
   (lambda ()
     (message "TIMEOUT: integration test timed out at phase: %s"
              integration-test-phase)
     (kill-emacs 1)))
  (integration-test-title-completion))
