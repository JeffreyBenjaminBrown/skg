;;; test-skg-link-edit.el --- The link editor -*- lexical-binding: t; -*-

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'cl-lib)
(require 'ert)
(require 'skg-keymaps-and-aliases)
(require 'skg-link-edit)

(defmacro test-skg-link-edit--in (text point-after &rest body)
  "In a fresh buffer holding TEXT, point just after POINT-AFTER, run
BODY, the editor shown in no window; kill both buffers after."
  (declare (indent 2))
  `(let (( source (generate-new-buffer "test-link-source") ))
     (unwind-protect
         (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
                   ((symbol-function 'quit-window) #'ignore))
           (with-current-buffer source
             (insert ,text)
             (goto-char (point-min))
             (search-forward ,point-after)
             ,@body))
       (kill-buffer source)
       (when (get-buffer skg-link-edit--buffer-name)
         (kill-buffer skg-link-edit--buffer-name)))))

(defun test-skg-link-edit--set (name value)
  "In the editor, set field NAME to VALUE."
  (goto-char (point-min))
  (re-search-forward (format "^%s:.*$" name))
  (replace-match (format "%s: %s" name value) t t))

(ert-deftest test-skg-link-edit-shows-id-and-label-and-writes-a-new-label ()
  "The ID and the label each on a line; an edited label is written back
in place, the rest of the line untouched."
  (test-skg-link-edit--in "see [[id:abc][old label]] here" "[[id:a"
    (let (( source (current-buffer) ))
      (skg-edit-link)
      (with-current-buffer skg-link-edit--buffer-name
        (should (equal (buffer-string) "ID: abc\nLabel: old label\n"))
        (test-skg-link-edit--set "Label" "new label")
        (skg-link-edit--apply))
      (should (equal (with-current-buffer source (buffer-string))
                     "see [[id:abc][new label]] here"))
      (should-not (get-buffer skg-link-edit--buffer-name)))))

(ert-deftest test-skg-link-edit-asks-before-changing-the-id ()
  "Changing the ID asks first; refused, nothing is written and the
editor stays open; accepted, the new ID is written."
  (test-skg-link-edit--in "[[id:abc][x]]" "[[i"
    (let (( source (current-buffer) ))
      (skg-edit-link)
      (with-current-buffer skg-link-edit--buffer-name
        (test-skg-link-edit--set "ID" "xyz")
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil)))
          (should-error (skg-link-edit--apply) :type 'user-error))
        (should (equal (with-current-buffer source (buffer-string)) "[[id:abc][x]]"))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
          (skg-link-edit--apply)))
      (should (equal (with-current-buffer source (buffer-string)) "[[id:xyz][x]]")))))

(ert-deftest test-skg-link-edit-label-added-or-removed ()
  "A link without a label gets the one typed; an emptied label leaves
none; the label never asks."
  (test-skg-link-edit--in "[[id:abc]]" "[[id:"
    (skg-edit-link)
    (with-current-buffer skg-link-edit--buffer-name
      (should (equal (buffer-string) "ID: abc\nLabel: \n"))
      (test-skg-link-edit--set "Label" "named")
      (skg-link-edit--apply))
    (should (equal (buffer-string) "[[id:abc][named]]"))
    (goto-char 3)
    (skg-edit-link)
    (with-current-buffer skg-link-edit--buffer-name
      (test-skg-link-edit--set "Label" "")
      (skg-link-edit--apply))
    (should (equal (buffer-string) "[[id:abc]]"))))

(ert-deftest test-skg-link-edit-writes-through-a-read-only-buffer ()
  "The report buffer is read-only as a whole; the editor writes there."
  (test-skg-link-edit--in "** Save: [[id:abc][a]] was refused" "[[id"
    (setq buffer-read-only t)
    (skg-edit-link)
    (with-current-buffer skg-link-edit--buffer-name
      (test-skg-link-edit--set "Label" "b")
      (skg-link-edit--apply))
    (should (equal (buffer-string) "** Save: [[id:abc][b]] was refused"))))

(ert-deftest test-skg-link-edit-refuses-off-a-link-and-a-bad-id ()
  "Off a link it refuses; an ID with whitespace is refused."
  (test-skg-link-edit--in "plain [[id:abc][a]]" "pla"
    (should-error (skg-edit-link) :type 'user-error)
    (search-forward "[[id")
    (skg-edit-link)
    (with-current-buffer skg-link-edit--buffer-name
      (test-skg-link-edit--set "ID" "two words")
      (should-error (skg-link-edit--apply) :type 'user-error))))

(ert-deftest test-skg-link-edit-is-on-C-c-v-m-wherever-links-are ()
  "C-c v m: in a view it edits a link on one and metadata elsewhere;
in a report buffer and a .skg file, which have no metadata editor, it
edits the link. C-c e e is gone."
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c v m"))
              #'skg-view-metadata-or-link))
  (dolist (map (list skg-report-mode-map skg-file-minor-mode-map))
    (should (eq (lookup-key map (kbd "C-c v m")) #'skg-edit-link)))
  (dolist (map (list skg-content-view-mode-map skg-report-mode-map
                     skg-file-minor-mode-map))
    (should-not (eq (lookup-key map (kbd "C-c e e")) #'skg-edit-link))))

(ert-deftest test-skg-view-metadata-or-link-dispatches-on-point ()
  "On a link it opens the link editor; off one, the metadata editor."
  (let (( called nil ))
    (cl-letf (((symbol-function 'skg-edit-link) (lambda () (setq called 'link)))
              ((symbol-function 'skg-view-metadata) (lambda () (setq called 'metadata))))
      (with-temp-buffer
        (insert "** a title [[id:abc][x]]")
        (goto-char (point-min))
        (search-forward "a ti")
        (skg-view-metadata-or-link)
        (should (eq called 'metadata))
        (search-forward "[[id")
        (skg-view-metadata-or-link)
        (should (eq called 'link))))))

;;; test-skg-link-edit.el ends here
