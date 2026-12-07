;;; test-skg-extend-diff-view.el --- Extend-diff-view client tests -*- lexical-binding: t; -*-

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'cl-lib)
(require 'ert)
(require 'org)
(require 'skg-buffer)
(require 'skg-request-extend-diff-view)

(defun test--extend-diff-view-run (body)
  "Run BODY with the network faked. BODY receives a function giving
the sent requests (newest first) and the handlers."
  (let ((sent nil) (handlers (make-hash-table :test 'eq)))
    (cl-letf (((symbol-function 'skg-tcp-connect-to-rust) (lambda () 'fake-proc))
              ((symbol-function 'process-send-string)
               (lambda (_proc text) (push text sent)))
              ((symbol-function 'skg--begin-stream) #'ignore)
              ((symbol-function 'skg--lock-all-skg-buffers) #'ignore)
              ((symbol-function 'skg--register-rerender-stream-handlers) #'ignore)
              ((symbol-function 'skg-lp-reset) #'ignore)
              ((symbol-function 'skg-register-response-handler)
               (lambda (type handler _one-shot) (puthash type handler handlers))))
      (funcall body (lambda () sent) handlers))))

(ert-deftest test-extend-diff-view-refuses-a-modified-buffer ()
  (with-temp-buffer
    (skg-content-view-mode)
    (setq-local skg-view-id "diff-view: all changes")
    (insert "* (skg node (gnid a)) a\n")
    (set-buffer-modified-p t)
    (test--extend-diff-view-run
     (lambda (sent _handlers)
       (let ((err (should-error (skg-diffView-extend)
                                :type 'user-error)))
         (should (equal (cadr err) "Save the buffer first.")))
       (should (null (funcall sent)))))))

(ert-deftest test-extend-diff-view-sends-the-request-for-a-clean-buffer ()
  (with-temp-buffer
    (skg-content-view-mode)
    (setq-local skg-view-id "diff-view: all changes")
    (insert "* (skg node (gnid a)) a\n")
    (set-buffer-modified-p nil)
    (test--extend-diff-view-run
     (lambda (sent handlers)
       (skg-diffView-extend)
       (should (= 1 (length (funcall sent))))
       (should (string-match-p
                (regexp-quote "(request . \"extend diff view\")")
                (car (funcall sent))))
       (should (string-match-p
                (regexp-quote "(view-id . \"diff-view: all changes\")")
                (car (funcall sent))))
       (should (gethash 'extend-diff-view handlers))))))

(ert-deftest test-extend-diff-view-shows-the-summary ()
  (let ((shown nil))
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest args)
                 (setq shown (apply #'format format-string args)))))
      (skg--extend-diff-view-handler
       "((processed-summary (processed 1) (changed 3) (foreign 0) (order-only 0) (notEditable 0)) (errors ()) (warnings ()))")
      (should (equal shown "1 of 3 changed nodes are processed"))
      (skg--extend-diff-view-handler
       "((errors (\"View x is not a buffer of the diff view.\")) (warnings ()))")
      (should (equal shown "View x is not a buffer of the diff view.")))))

(ert-deftest test-transform-view-sends-the-request-and-names-the-kind ()
  "C-c v d sends the request for the view, and on success names the
buffer's kind, which its saves then send; on a refusal it names none."
  (with-temp-buffer
    (skg-content-view-mode)
    (setq-local skg-view-id "content-view:a")
    (insert "* (skg node (gnid a)) a\n")
    (set-buffer-modified-p nil)
    (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c v d"))
                #'skg-diffView-transform-view))
    (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c v D a"))
                #'skg-diffView-open))
    (test--extend-diff-view-run
     (lambda (sent handlers)
       (cl-letf (((symbol-function 'message) #'ignore))
         (skg-diffView-transform-view)
         (should (equal (car (funcall sent))
                        "((request . \"transform view to diff view\") (view-id . \"content-view:a\"))\n"))
         (funcall (gethash 'transform-view-to-diff-view handlers) 'fake-proc
                  "((errors (\"View content-view:a is not open here; reopen it, then transform it.\")) (warnings ()))")
         (should (null skg-diffView-buffer-kind))
         (funcall (gethash 'transform-view-to-diff-view handlers) 'fake-proc
                  "((processed-summary (processed 1) (changed 3) (foreign 0) (order-only 0) (notEditable 0)) (errors ()) (warnings ()))")
         (should (equal skg-diffView-buffer-kind "transformed view")))))))

(ert-deftest test-transform-view-refuses-a-diff-view-buffer-and-a-modified-one ()
  (with-temp-buffer
    (skg-content-view-mode)
    (setq-local skg-view-id "content-view:a")
    (insert "* (skg node (gnid a)) a\n")
    (test--extend-diff-view-run
     (lambda (sent _handlers)
       (set-buffer-modified-p t)
       (should (equal (cadr (should-error (skg-diffView-transform-view) :type 'user-error))
                      "Save the buffer first."))
       (set-buffer-modified-p nil)
       (setq-local skg-diffView-buffer-kind "all changes")
       (should (equal (cadr (should-error (skg-diffView-transform-view) :type 'user-error))
                      "This buffer is already in the diff view"))
       (should (null (funcall sent)))))))
