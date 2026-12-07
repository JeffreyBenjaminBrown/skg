;;; test-skg-view-ancestry.el --- Tests for skg-view-ancestry -*- lexical-binding: t; -*-

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'cl-lib)
(require 'org)
(require 'skg-view-ancestry)

(defun test-skg-view-ancestry--open (text line)
  "Call `skg-view-ancestry' from the LINEth line (counting from 1) of
an org buffer holding TEXT, and return the ancestry view, which the
caller kills (`test-skg-view-ancestry--kill')."
  (with-temp-buffer
    (org-mode)
    (insert text)
    (goto-char (point-min))
    (forward-line (1- line))
    (save-window-excursion
      (skg-view-ancestry)
      (current-buffer))))

(defun test-skg-view-ancestry--kill (buffer)
  "Kill BUFFER, an ancestry view, telling the server nothing."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (set-buffer-modified-p nil)
      (cl-letf (((symbol-function 'skg-send-close-view) #'ignore))
        (kill-buffer buffer)))))

(defmacro test-skg-view-ancestry--with (var text line &rest body)
  "Run BODY with VAR bound to the ancestry view opened from LINE of
TEXT (`test-skg-view-ancestry--open'), then kill it."
  (declare (indent 3))
  `(let ((,var (test-skg-view-ancestry--open ,text ,line)))
     (unwind-protect (with-current-buffer ,var ,@body)
       (test-skg-view-ancestry--kill ,var))))

(ert-deftest test-skg-view-ancestry-shows-only-the-ancestry ()
  "The docstring's example: from e, the view holds a, c and e."
  (test-skg-view-ancestry--with buffer
      "* a\n** b\n** c\n*** d\n*** e\n*** f\n" 5
    (should (equal (buffer-string) "* a\n** c\n*** e\n"))))

(ert-deftest test-skg-view-ancestry-is-a-view-of-write-protected-nodes ()
  "The ancestry is an ordinary view, its own view ID and baseline, its
heralds on, every node in it write-protected; a folder, and a headline
naming no node, are left as they were."
  (test-skg-view-ancestry--with buffer
      (concat "* (skg (vnid 01) node (gnid a) (skgRepos (nodeRepo main)) (view repoBoundary)) a\n"
              "** (skg followsFolder) Its mirrors are these.\n"
              "*** (skg (vnid 03) node (gnid c) writeProtected) c\n"
              "**** plain d\n")
      4
    (should (derived-mode-p 'skg-content-view-mode))
    (should (stringp skg-view-id))
    (should heralds-minor-mode)
    (should-not (buffer-modified-p))
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   (concat "* (skg (vnid 01) node (gnid a) (skgRepos (nodeRepo main)) writeProtected (view repoBoundary)) a\n"
                           "** (skg followsFolder) Its mirrors are these.\n"
                           "*** (skg (vnid 03) node (gnid c) writeProtected) c\n"
                           "**** plain d\n")))
    (should (equal skg-clean-baseline
                   (buffer-substring-no-properties (point-min) (point-max))))
    ;; A view's keys, among them C-c v r, which its faces follow.
    (should (eq (key-binding (kbd "C-c v r")) #'skg-toggle-rainbow-headlines))))

(defun test-skg-view-ancestry--name-from (headline)
  "The name of the view `skg-view-ancestry' opens from the second
of two headlines, HEADLINE being that second one."
  (test-skg-view-ancestry--with buffer
      (concat "* (skg node (vnid 01) (gnid p)) parent\n" headline "\n") 2
    (buffer-name buffer)))

(ert-deftest test-skg-view-ancestry-buffer-name ()
  "The buffer is named by the headline's vnid, when its metadata has
one, and its title, never by the raw metadata."
  (should (equal (test-skg-view-ancestry--name-from
                  "** (skg node (vnid 0c) (gnid abc) (source main)) the title")
                 "*Ancestry (vnid 0c): the title*"))
  (should (equal (test-skg-view-ancestry--name-from
                  "** (skg node (gnid abc)) no vnid here")
                 "*Ancestry: no vnid here*"))
  (should (equal (test-skg-view-ancestry--name-from
                  "** a plain org headline")
                 "*Ancestry: a plain org headline*")))

(provide 'test-skg-view-ancestry)
