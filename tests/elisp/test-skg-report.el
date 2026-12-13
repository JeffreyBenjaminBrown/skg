;;; test-skg-report.el --- The one buffer for everything skg tells the user -*- lexical-binding: t; -*-

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'cl-lib)
(require 'ert)
(require 'skg-messages)

(defmacro test-skg-report--fresh (&rest body)
  "Run BODY with no report buffer, showing nothing, and kill the buffer after."
  (declare (indent 0))
  `(progn
     (when (get-buffer skg-report-buffer-name) (kill-buffer skg-report-buffer-name))
     (unwind-protect
         (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) nil)))
           ,@body)
       (when (get-buffer skg-report-buffer-name)
         (kill-buffer skg-report-buffer-name)))))

(defun test-skg-report--text ()
  (with-current-buffer skg-report-buffer-name (buffer-string)))

(ert-deftest test-skg-report-kinds-stand-in-their-order-newest-first ()
  "Errors, then warnings, then notices, then successes, whatever order
they arrive in; under each, the newest report first."
  (test-skg-report--fresh
    (skg-report "Search" :notices '("searched only literally"))
    (skg-report "Save" :successes '("Saved"))
    (skg-report "Reload" :warnings '("a file could not be read"))
    (skg-report "Save" :errors '("NOTHING WAS SAVED") :warnings '("w1" "w2"))
    (should (equal (test-skg-report--text)
                   (concat "* Errors\n"
                           "** Save: NOTHING WAS SAVED\n"
                           "* Warnings\n"
                           "** Save: w1\n"
                           "** Save: w2\n"
                           "** Reload: a file could not be read\n"
                           "* Notices\n"
                           "** Search: searched only literally\n"
                           "* Successes\n"
                           "** Save: Saved\n")))))

(ert-deftest test-skg-report-shows-problems-and-details-not-one-line-news ()
  (let ((shown 0))
    (test-skg-report--fresh
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (&rest _) (cl-incf shown) nil)))
        (skg-report "Save" :successes '("Saved"))
        (skg-report "Search" :notices '("searched only literally"))
        (should (= shown 0))
        (skg-report "Import" :successes
                    (list (skg-report-document "Import result" "* 3 files\n** a.org\n")))
        (should (= shown 1))
        (skg-report "Save" :warnings '("w"))
        (should (= shown 2))))))

(ert-deftest test-skg-report-document-goes-two-levels-down ()
  (test-skg-report--fresh
    (skg-report "Import" :successes
                (list (skg-report-document "Import result" "* 3 files\n** a.org\n*bold* text\n")))
    (should (equal (test-skg-report--text)
                   (concat "* Successes\n"
                           "** Import: Import result\n"
                           "*** 3 files\n"
                           "**** a.org\n"
                           "*bold* text\n")))))

(ert-deftest test-skg-report-restates-and-is-read-only ()
  (let ((echoed nil))
    (test-skg-report--fresh
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq echoed (apply #'format fmt args)))))
        (skg-report "Save" :warnings '("w") :restatement "Save reported warnings"))
      (should (equal echoed "Save reported warnings"))
      (with-current-buffer skg-report-buffer-name
        (should buffer-read-only)
        (should skg-report-mode)))))

(ert-deftest test-skg-report-with-no-message-makes-no-buffer ()
  (test-skg-report--fresh
    (should-not (skg-report "Save" :errors nil :warnings nil))
    (should-not (get-buffer skg-report-buffer-name))))

(provide 'test-skg-report)
