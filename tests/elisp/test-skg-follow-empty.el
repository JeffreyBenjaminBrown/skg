;;; test-skg-follow-empty.el --- The empty follower -*- lexical-binding: t; -*-

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'cl-lib)
(require 'ert)
(require 'org)
(require 'skg-buffer)
(require 'skg-request-save)
(require 'skg-request-follow-empty)
(require 'skg-keymaps-and-aliases)

(defun test--follow-empty-run (body)
  "Run BODY with the network faked. BODY receives a function giving
the sent requests (newest first) and the handlers."
  (let ((sent nil) (handlers (make-hash-table :test 'eq))
        (skg--rerender-after-empty-stream nil))
    (cl-letf (((symbol-function 'skg-tcp-connect-to-rust) (lambda () 'fake-proc))
              ((symbol-function 'process-send-string)
               (lambda (_proc text) (push text sent)))
              ((symbol-function 'skg--begin-stream) #'ignore)
              ((symbol-function 'skg--lock-all-skg-buffers) #'ignore)
              ((symbol-function 'skg--register-rerender-stream-handlers) #'ignore)
              ((symbol-function 'skg--wrap-rerender-done-with-after-empty-stream) #'ignore)
              ((symbol-function 'skg-lp-reset) #'ignore)
              ((symbol-function 'skg-register-response-handler)
               (lambda (type handler _one-shot) (puthash type handler handlers))))
      (funcall body (lambda () sent) handlers))))

(defmacro test--in-shelf-view (&rest body)
  "Run BODY in a clean view of a shelf of yours holding someone's
note N, under a followed-and-followers folder of nothing, point in N's body."
  (declare (indent 0))
  `(with-temp-buffer
     (skg-content-view-mode)
     (setq-local skg-view-id "shelf")
     (insert "* (skg node (gnid p) (skgRepos (nodeRepo mine))) my shelf\n"
             "** (skg followsFolder)\n"
             "*** (skg node (gnid n) (skgRepos (nodeRepo theirs))) their note\n"
             "Its body.\n")
     (set-buffer-modified-p nil)
     (goto-char (point-max))
     (forward-line -1)
     ,@body))

(defun test--follow-empty-message (thunk)
  "What THUNK shows in the echo area."
  (let ((shown nil))
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest args)
                 (setq shown (apply #'format format-string args)))))
      (funcall thunk))
    shown))

(ert-deftest test-follow-empty-refuses-a-buffer-with-unsaved-edits ()
  (test--in-shelf-view
    (set-buffer-modified-p t)
    (test--follow-empty-run
     (lambda (sent _handlers)
       (let ((err (should-error (skg-follow-empty) :type 'user-error)))
         (should (string-match-p "unsaved edits" (cadr err))))
       (should (null (funcall sent)))))))

(ert-deftest test-follow-empty-sends-the-node-at-point-and-the-node-above-it ()
  "From N's body, the node is N's; the context is the nearest node
above it, past the folder; no skgrepo is named, so the server says
which to choose among."
  (test--in-shelf-view
    (test--follow-empty-run
     (lambda (sent handlers)
       (skg-follow-empty)
       (should (string-match-p
                (regexp-quote "((request . \"follow-empty\") (id . \"n\") (context . \"p\") (exclude-view-ids))")
                (car (funcall sent))))
       (should (gethash 'follow-empty handlers))))))

(ert-deftest test-follow-empty-asks-for-a-skgrepo-suggesting-the-servers-and-sends-again ()
  "A refusal naming skgrepos asks for one after the empty stream, as
the follow confirmation's prompt does, the suggestion its default, and
sends the same request with it."
  (test--follow-empty-run
   (lambda (sent _handlers)
     (skg--follow-empty-handler
      "n" "their note" "p"
      "((response-type follow-empty) (refusal \"Choose the skgrepo.\") (choose-skgrepo (mine mine-private)) (suggested-skgrepo mine-private))")
     (should (null (funcall sent)))
     (should skg--rerender-after-empty-stream)
     (cl-letf (((symbol-function 'completing-read)
                (lambda (prompt choices &rest args)
                  (should (equal prompt "Repo for the clone \"their note\" (default mine-private): "))
                  (should (equal choices '("mine" "mine-private")))
                  (should (equal (nth 4 args) "mine-private")) ; the default
                  "")))
       (funcall skg--rerender-after-empty-stream))
     (should (string-match-p
              (regexp-quote "(id . \"n\") (into . \"mine-private\") (context . \"p\")")
              (car (funcall sent)))))))

(ert-deftest test-follow-empty-shows-what-it-wrote-then-opens-the-follow ()
  (let ((skg--rerender-after-empty-stream nil)
        (opened nil))
    (should (equal (test--follow-empty-message
                    (lambda ()
                      (skg--follow-empty-handler
                       "n" "their note" nil
                       "((response-type follow-empty) (preview false) (lines (\"Makes an empty follower.\" \"Records it.\")) (follow-id f1))")))
                   "Makes an empty follower.\nRecords it."))
    (cl-letf (((symbol-function 'skg-request-single-root-content-view-from-id)
               (lambda (id &rest _) (setq opened id))))
      (funcall skg--rerender-after-empty-stream))
    (should (equal opened "f1"))))

(ert-deftest test-follow-empty-shows-a-refusal-without-choices ()
  (let ((skg--rerender-after-empty-stream nil))
    (should (equal (test--follow-empty-message
                    (lambda ()
                      (skg--follow-empty-handler
                       "x" "x" nil
                       "((response-type follow-empty) (refusal \"No note has the ID x.\"))")))
                   "skg follow-empty: No note has the ID x."))
    (should (null skg--rerender-after-empty-stream))))

(ert-deftest test-follow-empty-is-on-C-c-m-e ()
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c m e"))
              #'skg-follow-empty)))

(provide 'test-skg-follow-empty)
