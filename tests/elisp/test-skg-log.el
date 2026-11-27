;;; test-skg-log.el --- Tests for skg-log.el -*- lexical-binding: t; -*-

;;; Commentary:
;;; The Emacs twins of tests/nvim/log_spec.lua: one JSON object per
;;; entry, the caller named, and the file, level and category filters.

(require 'ert)
(require 'json)
(require 'skg-log)

(defmacro test-skg-log--with-log (&rest body)
  "Run BODY logging into a fresh temporary file, everything enabled.
In BODY, `test-skg-log--lines' reads the entries written."
  (declare (indent 0))
  `(let* ((skg-log-file (make-temp-file "skg-log-test"))
          (skg-log-categories '())
          (skg-log-min-level 'info))
     (unwind-protect
         (progn ,@body)
       (delete-file skg-log-file))))

(defun test-skg-log--lines ()
  "The entries in `skg-log-file', each a parsed alist."
  (with-temp-buffer
    (insert-file-contents skg-log-file)
    (mapcar (lambda (line) (json-read-from-string line))
            (split-string (buffer-string) "\n" t))))

(defun test-skg-log--named-caller ()
  "Log from a lambda, which the caller's name passes over."
  (funcall (lambda () (skg-log 'info 'tcp "from a lambda"))))

(ert-deftest test-skg-log-writes-one-json-object-per-entry ()
  "An entry is one line of JSON with its time, level, category,
caller and message."
  (test-skg-log--with-log
    (skg-log 'info 'tcp "received %d bytes" 42)
    (let ((entries (test-skg-log--lines)))
      (should (= 1 (length entries)))
      (let ((entry (car entries)))
        (should (equal "info" (alist-get 'level entry)))
        (should (equal "tcp" (alist-get 'cat entry)))
        (should (equal "received 42 bytes" (alist-get 'msg entry)))
        (should (stringp (alist-get 'ts entry)))
        (should (stringp (alist-get 'fn entry)))))))

(ert-deftest test-skg-log-names-the-nearest-named-caller ()
  "The caller named is the nearest named function, passing over a
lambda."
  (test-skg-log--with-log
    (test-skg-log--named-caller)
    (should (equal "test-skg-log--named-caller"
                   (alist-get 'fn (car (test-skg-log--lines)))))))

(ert-deftest test-skg-log-is-off-without-a-file ()
  "With no log file nothing is written."
  (test-skg-log--with-log
    (let ((file skg-log-file))
      (let ((skg-log-file nil))
        (skg-log 'error 'tcp "should not appear"))
      (should (= 0 (file-attribute-size (file-attributes file)))))))

(ert-deftest test-skg-log-drops-entries-below-the-minimum-level ()
  "An entry below the minimum level is dropped."
  (test-skg-log--with-log
    (let ((skg-log-min-level 'warn))
      (skg-log 'info 'tcp "dropped")
      (skg-log 'warn 'tcp "kept")
      (skg-log 'error 'tcp "kept too"))
    (should (= 2 (length (test-skg-log--lines))))))

(ert-deftest test-skg-log-filters-by-category ()
  "With categories named, an entry of another category is dropped."
  (test-skg-log--with-log
    (let ((skg-log-categories '(save)))
      (skg-log 'info 'tcp "dropped")
      (skg-log 'info 'save "kept"))
    (let ((entries (test-skg-log--lines)))
      (should (= 1 (length entries)))
      (should (equal "kept" (alist-get 'msg (car entries)))))))

(ert-deftest test-skg-log-json-escapes-the-message ()
  "Quotes, backslashes and newlines in a message survive the JSON."
  (test-skg-log--with-log
    (skg-log 'info 'parse "quote \" backslash \\ newline \n done")
    (should (equal "quote \" backslash \\ newline \n done"
                   (alist-get 'msg (car (test-skg-log--lines)))))))

(provide 'test-skg-log)

;;; test-skg-log.el ends here
