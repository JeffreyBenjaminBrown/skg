;;; test-skg-mark-reply-swaths.el --- Mark-reply-swaths client tests -*- lexical-binding: t; -*-

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'cl-lib)
(require 'ert)
(require 'skg-keymaps-and-aliases)
(require 'skg-request-mark-reply-swaths)

(defconst test--mark-reply-swaths-answer
  "((replies 2) (nodes 5) (marked 9) (processed-summary (processed 5) (changed 7) (foreign 0) (order-only 0) (waiting 0) (notEditable 0)) (errors ()) (warnings ()))")

(ert-deftest test-mark-reply-swaths-sends-both-skgrepos-and-says-what-it-marked ()
  "The request names both skgrepos; the answer's line counts the
replies, their nodes and the changes newly marked, then gives the
processed summary."
  (let ((sent nil) (handlers nil) (shown nil))
    (cl-letf (((symbol-function 'skg-tcp-connect-to-rust) (lambda () 'fake-proc))
              ((symbol-function 'process-send-string)
               (lambda (_proc text) (push text sent)))
              ((symbol-function 'skg--unsaved-view-buffers) (lambda () nil))
              ((symbol-function 'skg--begin-stream) #'ignore)
              ((symbol-function 'skg--lock-all-skg-buffers) #'ignore)
              ((symbol-function 'skg--register-rerender-stream-handlers) #'ignore)
              ((symbol-function 'skg--wrap-rerender-done-with-after-empty-stream) #'ignore)
              ((symbol-function 'skg-register-response-handler)
               (lambda (type handler _one-shot) (push (cons type handler) handlers)))
              ((symbol-function 'message)
               (lambda (format &rest args) (setq shown (apply #'format format args)))))
      (skg-mark-reply-swaths-processed "public" "theirs")
      (should (equal sent
                     '("((request . \"mark reply swaths processed\") (follower-skgrepo . \"public\") (followee-skgrepo . \"theirs\"))\n")))
      (funcall (cdr (assq 'mark-reply-swaths handlers))
               'fake-proc test--mark-reply-swaths-answer)
      (should (equal shown
                     "2 replies, 5 nodes in their swaths: 9 changes newly marked processed. 5 of 7 changed nodes are processed")))))

(ert-deftest test-mark-reply-swaths-message-gives-a-refusal-or-the-warnings ()
  (should (equal (skg--mark-reply-swaths-message
                  '((errors ("No skgrepo is named nowhere.")) (warnings ())))
                 "No skgrepo is named nowhere."))
  (should (equal (skg--mark-reply-swaths-message
                  '((replies 0) (nodes 0) (marked 0)
                    (processed-summary (processed 1) (changed 1) (foreign 0)
                                       (order-only 0) (waiting 0) (notEditable 0))
                    (errors ())
                    (warnings ("No new note homed in public follows a note homed in theirs."))))
                 "No new note homed in public follows a note homed in theirs. 0 replies, 0 nodes in their swaths: 0 changes newly marked processed. Commit ready. All 1 of 1 changed nodes are processed.")))

(ert-deftest test-mark-reply-swaths-is-on-C-c-m-s ()
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c m s"))
              #'skg-mark-reply-swaths-processed)))

(ert-deftest test-mark-reply-swaths-refuses-while-a-view-has-unsaved-edits ()
  (cl-letf (((symbol-function 'skg--unsaved-view-buffers) (lambda () '(some-buffer)))
            ((symbol-function 'skg-tcp-connect-to-rust)
             (lambda () (error "nothing should be sent"))))
    (should-error (skg-mark-reply-swaths-processed "public" "theirs")
                  :type 'user-error)))
