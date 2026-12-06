;;; -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path (expand-file-name "../../elisp" default-directory))

(require 'skg-length-prefix)

(ert-deftest test-skg-lp-binary-chunk-with-nonascii-payload-dispatches ()
  "A binary process chunk is already bytes; encoding it again corrupts UTF-8."
  (let* ((skg-lp--buf (unibyte-string))
         (skg-lp--bytes-left nil)
         (skg-response-handler-map nil)
         (payload
          "((response-type titles-by-ids) (content ((id . \"Montoya ñó\"))))")
         (payload-bytes
          (encode-coding-string payload 'utf-8))
         (message-bytes
          (concat
           (format "Content-Length: %d\r\n\r\n"
                   (length payload-bytes))
           payload-bytes))
         (seen nil))
    (skg-register-response-handler
     'titles-by-ids
     (lambda (_tcp-proc payload)
       (setq seen payload))
     nil)
    (skg-lp-handle-generic-chunk nil (substring message-bytes 0 20))
    (skg-lp-handle-generic-chunk nil (substring message-bytes 20))
    (should (equal seen payload))))

(ert-deftest test-skg-lp-reset-only-where-the-connection-ends-or-starts-over ()
  "A reset before a request dropped a reply half read
(TODO/DONE/problems.org, \"A request's 'skg-lp-reset' can drop
another request's reply\"), so only the connection code resets."
  (let* ((dir (expand-file-name "../../elisp" default-directory))
         (callers nil))
    (dolist (file (directory-files-recursively dir "\\.el\\'"))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (re-search-forward "(skg-lp-reset)" nil t)
          (push (file-name-nondirectory file) callers))))
    (should (equal callers '("skg-client.el" "skg-client.el")))))

(ert-deftest test-skg-lp-a-closed-connection-empties-the-reader ()
  "A reply cut off with the connection is not read as the next one's start."
  (require 'skg-client)
  (let ((skg-lp--buf (string-to-unibyte "((response-type . collat"))
        (skg-lp--bytes-left 40)
        (skg-response-handler-map nil)
        (skg-lp--pending-count 1))
    (cl-letf (((symbol-function 'skg--end-stream) #'ignore)
              ((symbol-function 'skg--unlock-all-save-locked) #'ignore)
              ((symbol-function 'skg-link-annotations-connection-reset) #'ignore))
      (skg--tcp-sentinel nil "connection broken by remote peer\n"))
    (should (equal skg-lp--buf (unibyte-string)))
    (should (null skg-lp--bytes-left))
    (should (= skg-lp--pending-count 0))))
