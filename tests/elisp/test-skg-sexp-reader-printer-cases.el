;;; test-skg-sexp-reader-printer-cases.el --- The reader and printer's shared cases  -*- lexical-binding: t; -*-

;; Each case of 'tests/shared/sexp-reader-printer-cases.txt' reads its
;; text with 'read' and prints it with 'prin1-to-string', as Emacs
;; does every request and every headline's metadata. The Neovim client
;; passes the same cases (tests/nvim/sexp_reader_printer_cases_spec.lua).

(require 'ert)

(defconst test-skg-sexp-reader-printer-cases-file
  (expand-file-name "../shared/sexp-reader-printer-cases.txt"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun test-skg-sexp-reader-printer-cases ()
  "The cases of the shared file, as (TEXT . PRINTED) pairs."
  (with-temp-buffer
    (insert-file-contents test-skg-sexp-reader-printer-cases-file)
    (let (cases text)
      (dolist (line (split-string (buffer-string) "\n"))
        (cond ((string-prefix-p "< " line) (setq text (substring line 2)))
              ((string-prefix-p "> " line)
               (push (cons text (substring line 2)) cases))))
      (nreverse cases))))

(ert-deftest test-skg-sexp-reader-printer-shared-cases ()
  (let ((cases (test-skg-sexp-reader-printer-cases)))
    (should (> (length cases) 10))
    (dolist (case cases)
      (should (equal (cons (car case)
                           (prin1-to-string (car (read-from-string (car case)))))
                     case)))))

(provide 'test-skg-sexp-reader-printer-cases)
