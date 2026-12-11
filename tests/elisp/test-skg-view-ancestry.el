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
              "** (skg flockFolder) Its mirrors are these.\n"
              "*** (skg (vnid 03) node (gnid c) writeProtected) c\n"
              "**** plain d\n")
      4
    (should (derived-mode-p 'skg-content-view-mode))
    (should (stringp skg-view-id))
    (should heralds-minor-mode)
    (should-not (buffer-modified-p))
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   (concat "* (skg (vnid 01) node (gnid a) (skgRepos (nodeRepo main)) writeProtected (view repoBoundary)) a\n"
                           "** (skg flockFolder) Its mirrors are these.\n"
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

;; From a view the server holds: the "ancestry view" request

(defconst test-skg-view-ancestry--held
  (concat "* (skg (vnid va) node (gnid a) (skgRepos (nodeRepo main))) a\n"
          "** (skg (vnid vb) node (gnid b) (skgRepos (nodeRepo main))) b\n"
          "** (skg (vnid vc) node (gnid c) (skgRepos (nodeRepo main))) c\n"
          "*** (skg (vnid ve) node (gnid e) (skgRepos (nodeRepo main))) e\n")
  "A view the server holds, as the source of the requests below.")

(defvar test-skg-view-ancestry--dirty nil
  "Whether `test-skg-view-ancestry--asking' leaves its buffer with
unsaved edits.")

(defmacro test-skg-view-ancestry--asking (text line reply &rest body)
  "Call `skg-view-ancestry' from LINE of TEXT in a buffer showing the
view \"source\", with the server's REPLY to any request (nil: none),
then run BODY with `sent' the request lines sent, `opened' the buffer
the command opened (or nil), `drawn-alone' whether its heralds were
drawn from metadata alone, and `said' the messages shown. The buffer
has unsaved edits when `test-skg-view-ancestry--dirty' is non-nil.
Kills what it opened."
  (declare (indent 3))
  `(let ((sent nil) (handler nil) (opened nil) (drawn-alone nil) (said nil))
     (cl-letf (((symbol-function 'skg-tcp-connect-to-rust) (lambda () 'proc))
               ((symbol-function 'skg-send-request-line)
                (lambda (_proc line) (push line sent)))
               ((symbol-function 'skg-register-response-handler)
                (lambda (_type h &optional _one-shot) (setq handler h)))
               ((symbol-function 'heralds--draw-without-a-view)
                (lambda () (setq drawn-alone t)))
               ((symbol-function 'message)
                (lambda (format &rest args) (push (apply #'format format args) said))))
       (with-temp-buffer
         (org-mode)
         (insert ,text)
         (set-buffer-modified-p test-skg-view-ancestry--dirty)
         (setq-local skg-view-id "source")
         (goto-char (point-min))
         (forward-line (1- ,line))
         (save-window-excursion
           (let ((before (current-buffer)))
             (skg-view-ancestry)
             (when (and handler ,reply) (funcall handler 'proc ,reply))
             (unless (eq (current-buffer) before) (setq opened (current-buffer)))))))
     (unwind-protect (progn ,@body)
       (test-skg-view-ancestry--kill opened))))

(defconst test-skg-view-ancestry--drawn-reply
  "((response-type content-view) (content \"* (skg (vnid va) node (gnid a) writeProtected) a\\n\") (errors ()) (warnings ()))"
  "The server's ancestry view of the chain from va.")

(ert-deftest test-skg-view-ancestry-warns-of-dirty-edits-the-server-lacks ()
  "When the buffer has unsaved edits and the server draws the view, a
message says the view lacks them; without such edits, it says nothing."
  (let ((test-skg-view-ancestry--dirty t))
    (test-skg-view-ancestry--asking test-skg-view-ancestry--held 4
        test-skg-view-ancestry--drawn-reply
      (should opened)
      (should (member "Dirty edits not reflected; this view is from the server." said))))
  (let ((test-skg-view-ancestry--dirty nil))
    (test-skg-view-ancestry--asking test-skg-view-ancestry--held 4
        test-skg-view-ancestry--drawn-reply
      (should opened)
      (should-not (member "Dirty edits not reflected; this view is from the server." said)))))

(ert-deftest test-skg-view-ancestry-asks-the-server-and-opens-its-view ()
  "From a view the server holds, the server draws the ancestry: the
request names the view and the chain of viewnode IDs from the top
down, and the reply opens as a view under the ID the request gave it,
whose heralds the server then sends."
  (test-skg-view-ancestry--asking test-skg-view-ancestry--held 4
      "((response-type content-view) (content \"* (skg (vnid va) node (gnid a) writeProtected) a\\n\") (errors ()) (warnings ()))"
    (should (= (length sent) 1))
    (let ((request (car (read-from-string (car sent)))))
      (should (equal (cdr (assq 'request request)) "ancestry view"))
      (should (equal (cdr (assq 'source-view request)) "source"))
      (should (equal (cdr (assq 'vnids request)) '("va" "vc" "ve")))
      (should opened)
      (with-current-buffer opened
        (should (equal skg-view-id (cdr (assq 'view-id request))))
        (should (equal (buffer-substring-no-properties (point-min) (point-max))
                       "* (skg (vnid va) node (gnid a) writeProtected) a\n"))))
    (should-not drawn-alone)))

(ert-deftest test-skg-view-ancestry-falls-back-to-the-text-when-the-server-cannot ()
  "When the server answers with an error (an unsaved edit moved a
headline), the view is built from the buffer's text, its heralds drawn
from metadata alone."
  (test-skg-view-ancestry--asking test-skg-view-ancestry--held 4
      "((response-type content-view) (content \"\") (errors (\"no headline ve there\")) (warnings ()))"
    (should (= (length sent) 1))
    (should opened)
    (with-current-buffer opened
      (should (string-match-p "^\\*\\*\\* (skg (vnid ve) node (gnid e) (skgRepos (nodeRepo main)) writeProtected) e$"
                              (buffer-substring-no-properties (point-min) (point-max)))))
    (should drawn-alone)))

(ert-deftest test-skg-view-ancestry-asks-nothing-for-a-headline-without-a-vnid ()
  "A chain with a headline the server never drew (no viewnode ID) is
built from the text, asking the server nothing."
  (test-skg-view-ancestry--asking
      (concat test-skg-view-ancestry--held "**** typed, not saved\n") 5 nil
    (should (null sent))
    (should opened)
    (with-current-buffer opened
      (should (string-match-p "^\\*\\*\\*\\* typed, not saved$"
                              (buffer-substring-no-properties (point-min) (point-max)))))
    (should drawn-alone)))

(provide 'test-skg-view-ancestry)
