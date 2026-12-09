;;; test-skg-title-completion.el --- Tests for skg-title-completion  -*- lexical-binding: t; -*-

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'cl-lib)
(require 'skg-title-completion)

(defmacro test-skg-title--with-answers (answers &rest body)
  "Run BODY with the server answering, request by request, the next of
ANSWERS (lists as `read' makes of a payload); bind `requests' to what
was sent, newest first."
  (declare (indent 1))
  `(let ((pending ,answers)
         (requests '()))
     (cl-letf (((symbol-function 'skg--title-request)
                (lambda (_type request)
                  (push request requests)
                  (pop pending))))
       ,@body)))

(defun test-skg-title--note ()
  "The note written after the text, or nil."
  (and skg--title-note-overlay
       (overlay-buffer skg--title-note-overlay)
       (string-trim (overlay-get skg--title-note-overlay 'after-string))))

(defun test-skg-title--listed ()
  "The lines of the list of offered titles."
  (with-current-buffer skg--title-completion-list-buffer
    (split-string (buffer-string) "\n" t)))

(ert-deftest test-skg-title-complete-extends-lists-and-notes-superstrings ()
  "From a, TAB writes ax, lists axb and axc one per line, and says that
longer titles exist too."
  (test-skg-title--with-answers
      '(((response-type complete-title) (completed "ax") (exact-ids ("g0"))
         (exact-title "ax") (listed ("axb" "axc")) (offered-count "2")))
    (with-temp-buffer
      (add-hook 'after-change-functions #'skg--title-clear-note nil t)
      (insert "a")
      (skg-title-complete)
      (should (equal (buffer-string) "ax"))
      (should (equal (test-skg-title--note) "(Matched. C-f for yet more.)"))
      (should (equal (test-skg-title--listed) '("axb" "axc")))
      (should (equal (alist-get 'extend (car requests)) "true"))
      ;; Typing erases the note.
      (insert "b")
      (should-not (test-skg-title--note)))))

(ert-deftest test-skg-title-complete-says-no-match ()
  "A text no node has as its title: \"(No match. C-f for yet more.)\" when
titles holding it are offered, \"(No match.)\" when none are; drawn in
the nonstandard herald style."
  (test-skg-title--with-answers
      '(((response-type complete-title) (completed "ax") (exact-ids ())
         (listed ("axb" "axc")) (offered-count "2"))
        ((response-type complete-title) (completed "qq") (exact-ids ())
         (listed ()) (offered-count "0")))
    (with-temp-buffer
      (insert "a")
      (skg-title-complete)
      (should (equal (buffer-string) "ax"))
      (should (equal (test-skg-title--note) "(No match. C-f for yet more.)"))
      (let ((note (overlay-get skg--title-note-overlay 'after-string)))
        (should (eq (get-text-property 1 'face note) 'heralds-nonstandard-face)))
      (erase-buffer)
      (insert "qq")
      (skg-title-complete)
      (should (equal (test-skg-title--note) "(No match.)")))))

(ert-deftest test-skg-title-complete-says-how-many-more-there-are ()
  (test-skg-title--with-answers
      '(((response-type complete-title) (completed "t") (exact-ids ())
         (listed ("t1" "t2")) (offered-count "150")))
    (with-temp-buffer
      (insert "t")
      (skg-title-complete)
      (should (equal (test-skg-title--listed)
                     '("t1" "t2" "... and 148 more; type more of the title"))))))

(ert-deftest test-skg-title-act-goes-to-or-links-to-the-one-node ()
  "One node has the title: RET goes there, or links to it with its own title."
  (let ((visited nil))
    (cl-letf (((symbol-function 'skg-goto-by-id) (lambda (gnid &rest _) (setq visited gnid))))
      (test-skg-title--with-answers
          '(((response-type complete-title) (completed "ax") (exact-ids ("g0"))
             (exact-title "AX") (listed ()) (offered-count "0")))
        (skg--title-act "ax" nil)
        (should (equal visited "g0"))
        (should (equal (alist-get 'extend (car requests)) "false")))
      (setq visited nil)
      (test-skg-title--with-answers
          '(((response-type complete-title) (completed "ax") (exact-ids ("g0"))
             (exact-title "AX") (listed ()) (offered-count "0")))
        (with-temp-buffer
          (insert "before after")
          (skg--title-act "ax" (cons (current-buffer) 8))
          (should (equal (buffer-string) "before [[id:g0][AX]]after"))
          (should-not visited))))))

(ert-deftest test-skg-title-act-searches-a-title-several-nodes-share ()
  (let ((searched nil))
    (cl-letf (((symbol-function 'skg-find-menu) (lambda (terms &optional _options) (setq searched terms))))
      (test-skg-title--with-answers
          '(((response-type complete-title) (completed "ax") (exact-ids ("g0" "g1"))
             (exact-title "ax") (listed ()) (offered-count "0")))
        (skg--title-act "ax" nil)
        (should (equal searched "ax"))))))

(ert-deftest test-skg-title-act-makes-a-node-asking-for-its-skgrepo ()
  "No node has the title: RET asks for the skgrepo, the suggested one the
default, makes the node, links to it, and goes there."
  (let ((visited nil)
        (prompted nil))
    (cl-letf (((symbol-function 'skg-goto-by-id) (lambda (gnid &rest _) (setq visited gnid)))
              ((symbol-function 'skg--completing-read-with-cycle)
               (lambda (prompt &rest _) (setq prompted prompt) "")))
      (test-skg-title--with-answers
          '(((response-type complete-title) (completed "new one") (exact-ids ())
             (listed ()) (offered-count "0"))
            ((response-type create-titled-node)
             (refusal "Choose the skgrepo of the new node 'new one'.")
             (choose-skgrepo ("mine" "private")) (suggested-skgrepo "mine"))
            ((response-type create-titled-node) (node-id "n1")))
        (with-temp-buffer
          (insert "x ")
          (skg--title-act "new one" (cons (current-buffer) 3))
          (should (equal (buffer-string) "x [[id:n1][new one]]")))
        (should (equal prompted "Repo for the new node \"new one\" (default mine): "))
        (should (equal (car requests)
                       '((request . "create titled node") (title . "new one")
                         (into . "mine"))))
        (should (equal visited "n1"))))))

(ert-deftest test-skg-title-keys ()
  (dolist (map (list global-map skg-content-view-mode-map))
    (should (eq (lookup-key map (kbd "C-c f RET")) #'skg-find-fast))
    (should (eq (lookup-key map (kbd "C-c f m")) #'skg-find-menu))
    (should (eq (lookup-key map (kbd "C-c f a")) #'skg-find-advanced))
    (should (eq (lookup-key map (kbd "C-c e RET")) #'skg-mention-fast))
    (should (eq (lookup-key map (kbd "C-c e l")) #'skg-mention-menu)))
  (should (eq (lookup-key skg--title-completion-map (kbd "TAB")) #'skg-title-complete))
  (should (eq (lookup-key skg--title-completion-map (kbd "C-f"))
              #'skg-title-show-offered)))

(provide 'test-skg-title-completion)

;;; test-skg-title-completion.el ends here
